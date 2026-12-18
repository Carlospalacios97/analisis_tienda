# =============================================================================
# Reseñas malas - Olist Brazilian E-Commerce
# -----------------------------------------------------------------------------
# Objetivo: entender qué provoca las reseñas malas (1-2 estrellas) y
#           priorizar los problemas por atacar.
#
#   Modelo A (datos del pedido): ¿qué pedidos están en riesgo?
#            Regresión logística + Random Forest, validación temporal.
#   Modelo B (menciones en comentarios): ¿qué motiva una mala calificación?
#            Temas (diccionario) y n-gramas -> regresión logística
#            (lasso para n-gramas) + Random Forest -> ranking de menciones.
#
# Datos:  ./datos/*.csv
# Salida: ./output/reviews_malas/ (gráficos .png y tablas .csv)
# Uso:    Rscript 02_reviews_malas.R   (desde la carpeta del proyecto)
# Requiere: tidyverse, lubridate, scales, ranger, glmnet, tidytext,
#           stopwords, Matrix, stringi
# =============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(lubridate)
  library(scales)
  library(ranger)
  library(glmnet)
  library(tidytext)
  library(Matrix)
})

options(dplyr.summarise.inform = FALSE, scipen = 999)
theme_set(theme_minimal(base_size = 11))
set.seed(2026)

dir_datos  <- "datos"
dir_salida <- file.path("output", "reviews_malas")
dir.create(dir_salida, recursive = TRUE, showWarnings = FALSE)

guardar <- function(plot, nombre, w = 9, h = 5.5) {
  ggsave(file.path(dir_salida, paste0(nombre, ".png")), plot,
         width = w, height = h, dpi = 120, bg = "white")
}
seccion <- function(titulo) {
  cat("\n", strrep("=", 78), "\n", titulo, "\n", strrep("=", 78), "\n", sep = "")
}

# Métricas para clases desbalanceadas ------------------------------------------
auc_roc <- function(y, p) {               # AUC = estadístico de Mann-Whitney
  r <- rank(p); n1 <- sum(y); n0 <- length(y) - n1
  (sum(r[y == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}
pr_auc <- function(y, p) {                # average precision
  y <- y[order(p, decreasing = TRUE)]
  sum((cumsum(y) / seq_along(y))[y == 1]) / sum(y)
}
captura_top10 <- function(y, p) {         # % de malas en el 10% de mayor riesgo
  k <- ceiling(0.1 * length(y))
  sum(y[order(p, decreasing = TRUE)][seq_len(k)]) / sum(y)
}
metricas <- function(modelo, y, p) {
  tibble(modelo = modelo, roc_auc = auc_roc(y, p), pr_auc = pr_auc(y, p),
         prevalencia = mean(y), captura_top10 = captura_top10(y, p))
}

haversine_km <- function(lat1, lon1, lat2, lon2) {
  rad <- pi / 180
  a <- sin((lat2 - lat1) * rad / 2)^2 +
    cos(lat1 * rad) * cos(lat2 * rad) * sin((lon2 - lon1) * rad / 2)^2
  2 * 6371 * asin(pmin(1, sqrt(a)))
}

# -----------------------------------------------------------------------------
# 1. Carga y tabla base (una fila por pedido con reseña)
# -----------------------------------------------------------------------------
seccion("1. CARGA Y PREPARACIÓN")

leer <- function(archivo, ...) {
  read_csv(file.path(dir_datos, archivo), show_col_types = FALSE, progress = FALSE, ...)
}
customers   <- leer("olist_customers_dataset.csv",
                    col_types = cols(customer_zip_code_prefix = col_character()))
geolocation <- leer("olist_geolocation_dataset.csv",
                    col_types = cols(geolocation_zip_code_prefix = col_character()))
orders      <- leer("olist_orders_dataset.csv")
items       <- leer("olist_order_items_dataset.csv")
payments    <- leer("olist_order_payments_dataset.csv")
reviews     <- leer("olist_order_reviews_dataset.csv")
products    <- leer("olist_products_dataset.csv")
sellers     <- leer("olist_sellers_dataset.csv",
                    col_types = cols(seller_zip_code_prefix = col_character()))
translation <- leer("product_category_name_translation.csv")

products <- products |>
  left_join(translation, by = "product_category_name") |>
  mutate(categoria = coalesce(product_category_name_english,
                              product_category_name, "sin_categoria"))

# Variable objetivo: última reseña de cada pedido; mala = 1 o 2 estrellas
review_pedido <- reviews |>
  arrange(order_id, desc(review_answer_timestamp)) |>
  distinct(order_id, .keep_all = TRUE) |>
  mutate(mala  = review_score <= 2,
         texto = str_squish(paste(coalesce(review_comment_title, ""),
                                  coalesce(review_comment_message, ""))),
         tiene_comentario = texto != "") |>
  select(order_id, review_score, mala, texto, tiene_comentario)

ped_items <- items |>
  left_join(products |> select(product_id, categoria, product_photos_qty,
                               product_description_lenght, product_weight_g),
            by = "product_id") |>
  group_by(order_id) |>
  summarise(n_items        = n(),
            n_sellers      = n_distinct(seller_id),
            precio_total   = sum(price),
            flete_total    = sum(freight_value),
            peso_total_kg  = sum(product_weight_g, na.rm = TRUE) / 1000,
            fotos_media    = mean(product_photos_qty, na.rm = TRUE),
            desc_media     = mean(product_description_lenght, na.rm = TRUE),
            limite_envio   = max(shipping_limit_date),
            categoria_ppal = categoria[which.max(price)],
            seller_ppal    = seller_id[which.max(price)])

ped_pagos <- payments |>
  group_by(order_id) |>
  summarise(tipo_pago  = payment_type[which.max(payment_value)],
            cuotas_max = max(payment_installments))

geo_cp <- geolocation |>
  filter(between(geolocation_lat, -34, 6), between(geolocation_lng, -74, -34)) |>
  group_by(cp = geolocation_zip_code_prefix) |>
  summarise(lat = median(geolocation_lat), lng = median(geolocation_lng))

dias <- function(a, b) as.numeric(difftime(a, b, units = "days"))

base <- orders |>
  inner_join(review_pedido, by = "order_id") |>
  left_join(customers, by = "customer_id") |>
  left_join(ped_items, by = "order_id") |>
  left_join(ped_pagos, by = "order_id") |>
  left_join(sellers |> select(seller_id, seller_zip_code_prefix, seller_state),
            by = c("seller_ppal" = "seller_id")) |>
  left_join(geo_cp |> rename(lat_c = lat, lng_c = lng),
            by = c("customer_zip_code_prefix" = "cp")) |>
  left_join(geo_cp |> rename(lat_s = lat, lng_s = lng),
            by = c("seller_zip_code_prefix" = "cp")) |>
  mutate(
    entregado          = order_status == "delivered" & !is.na(order_delivered_customer_date),
    dias_entrega       = dias(order_delivered_customer_date, order_purchase_timestamp),
    dias_estimados     = dias(order_estimated_delivery_date, order_purchase_timestamp),
    dias_retraso       = dias(order_delivered_customer_date, order_estimated_delivery_date),
    tarde              = dias_retraso > 0,
    dias_tarde         = pmax(dias_retraso, 0),
    dias_adelanto      = pmax(-dias_retraso, 0),
    horas_aprobacion   = as.numeric(difftime(order_approved_at, order_purchase_timestamp,
                                             units = "hours")),
    # ¿El vendedor entregó a la transportista después de su fecha límite?
    vendedor_tarde     = coalesce(order_delivered_carrier_date > limite_envio, FALSE),
    dias_transportista = dias(order_delivered_customer_date, order_delivered_carrier_date),
    multi_vendedor     = n_sellers > 1,
    ratio_flete        = flete_total / precio_total,
    mismo_estado       = customer_state == seller_state,
    distancia_km       = haversine_km(lat_c, lng_c, lat_s, lng_s)
  )

# Historial del vendedor: tasa de reseñas malas en sus pedidos ANTERIORES
# (suavizada hacia la media para vendedores con pocos pedidos). Aproximación:
# un pedido anterior pudo recibir su reseña después de la compra actual.
corte  <- as_datetime("2018-04-01")   # train: compras antes; test: desde esta fecha
p0     <- mean(base$mala[base$order_purchase_timestamp < corte])
k_suav <- 20

hist_vendedor <- items |>
  distinct(order_id, seller_id) |>
  inner_join(base |> select(order_id, order_purchase_timestamp, mala), by = "order_id") |>
  arrange(seller_id, order_purchase_timestamp) |>
  group_by(seller_id) |>
  mutate(n_prev = row_number() - 1, malas_prev = cumsum(mala) - mala) |>
  ungroup() |>
  mutate(tasa_prev = (malas_prev + k_suav * p0) / (n_prev + k_suav)) |>
  group_by(order_id) |>
  summarise(tasa_mala_vendedor    = max(tasa_prev),
            pedidos_prev_vendedor = min(n_prev))

base <- base |> left_join(hist_vendedor, by = "order_id")

cat("Pedidos con reseña:", comma(nrow(base)), "\n")
cat("Tasa de reseñas malas (1-2):", percent(mean(base$mala), 0.1), "\n")
cat("Pedidos entregados:", comma(sum(base$entregado)),
    "| no entregados:", comma(sum(!base$entregado)), "\n")

# -----------------------------------------------------------------------------
# 2. Diagnóstico descriptivo: tasa de reseñas malas por grupo
# -----------------------------------------------------------------------------
seccion("2. DIAGNÓSTICO DESCRIPTIVO")

tasa_por <- function(df, variable, etiqueta) {
  df |>
    group_by(nivel = as.character({{ variable }})) |>
    summarise(pedidos = n(), malas = sum(mala), tasa_mala = mean(mala)) |>
    mutate(variable = etiqueta, .before = 1)
}

ent <- base |> filter(entregado)

ent <- ent |>
  mutate(
    tramo_retraso = cut(dias_retraso, c(-Inf, -10, -5, 0, 5, 10, Inf),
                        labels = c("≥10 antes", "5-10 antes", "0-5 antes",
                                   "0-5 tarde", "5-10 tarde", ">10 tarde")),
    responsable = case_when(
      !tarde & !vendedor_tarde ~ "A tiempo",
      !tarde &  vendedor_tarde ~ "A tiempo (vendedor despachó tarde)",
       tarde &  vendedor_tarde ~ "Tarde: vendedor despachó tarde",
       tarde & !vendedor_tarde ~ "Tarde: vendedor a tiempo (transportista)"),
    vendedores = if_else(n_sellers >= 3, "3+", as.character(n_sellers)),
    quintil_vendedor = paste0("Q", ntile(tasa_mala_vendedor, 5))
  )

descriptivos <- bind_rows(
  base |> mutate(est = if_else(entregado, "entregado", order_status)) |>
    tasa_por(est, "Estado del pedido"),
  tasa_por(ent, tramo_retraso, "Entrega vs fecha estimada"),
  tasa_por(ent, responsable, "Responsable del retraso"),
  tasa_por(ent, vendedores, "Vendedores en el pedido"),
  tasa_por(ent, quintil_vendedor, "Quintil historial vendedor"),
  tasa_por(ent, tipo_pago, "Tipo de pago"),
  tasa_por(ent, customer_state, "Estado del cliente"),
  tasa_por(ent, categoria_ppal, "Categoría principal")
) |>
  mutate(tasa_mala = round(tasa_mala, 4))
write_csv(descriptivos, file.path(dir_salida, "tasas_descriptivas.csv"))

for (v in c("Estado del pedido", "Entrega vs fecha estimada", "Responsable del retraso",
            "Vendedores en el pedido", "Quintil historial vendedor")) {
  cat("\n--", v, "--\n")
  print(descriptivos |> filter(variable == v) |> select(-variable))
}

graf_tasa <- function(df, titulo, ordenar = TRUE) {
  df <- df |> mutate(nivel = if (ordenar) fct_reorder(nivel, tasa_mala) else fct_inorder(nivel))
  ggplot(df, aes(tasa_mala, nivel)) +
    geom_col(fill = "#C44E52") +
    geom_vline(xintercept = mean(ent$mala), linetype = "dashed", colour = "grey40") +
    geom_text(aes(label = paste0(percent(tasa_mala, 0.1), "  (n=", comma(pedidos), ")")),
              hjust = -0.05, size = 3) +
    scale_x_continuous(labels = percent, expand = expansion(mult = c(0, 0.35))) +
    labs(title = titulo, subtitle = "Línea punteada: tasa media de pedidos entregados",
         x = "% reseñas malas (1-2 estrellas)", y = NULL)
}

guardar(graf_tasa(filter(descriptivos, variable == "Entrega vs fecha estimada"),
                  "Reseñas malas según entrega vs fecha estimada", ordenar = FALSE),
        "01_tasa_por_retraso")
guardar(graf_tasa(filter(descriptivos, variable == "Responsable del retraso"),
                  "Reseñas malas según quién causó el retraso"), "02_tasa_por_responsable")
guardar(graf_tasa(filter(descriptivos, variable == "Vendedores en el pedido"),
                  "Reseñas malas según número de vendedores", ordenar = FALSE),
        "03_tasa_por_n_vendedores")
guardar(graf_tasa(filter(descriptivos, variable == "Categoría principal", pedidos >= 500),
                  "Reseñas malas por categoría (≥500 pedidos)"),
        "04_tasa_por_categoria", h = 9)
guardar(graf_tasa(filter(descriptivos, variable == "Estado del cliente"),
                  "Reseñas malas por estado del cliente"), "05_tasa_por_estado", h = 8)

# -----------------------------------------------------------------------------
# 3. Modelo A: datos del pedido (pedidos entregados)
# -----------------------------------------------------------------------------
seccion("3. MODELO A: DATOS DEL PEDIDO")

vars_num <- c("dias_entrega", "dias_estimados", "dias_retraso", "dias_tarde",
              "dias_adelanto", "horas_aprobacion", "dias_transportista",
              "n_items", "n_sellers", "precio_total", "flete_total", "ratio_flete",
              "peso_total_kg", "fotos_media", "desc_media", "cuotas_max",
              "distancia_km", "tasa_mala_vendedor", "pedidos_prev_vendedor")
vars_bin <- c("tarde", "vendedor_tarde", "multi_vendedor", "mismo_estado")
vars_cat <- c("customer_state", "categoria_ppal", "tipo_pago")

datos_a <- ent |>
  select(order_id, order_purchase_timestamp, mala, all_of(c(vars_num, vars_bin, vars_cat)))

train_a <- datos_a |> filter(order_purchase_timestamp <  corte)
test_a  <- datos_a |> filter(order_purchase_timestamp >= corte)

# Imputación (mediana / moda de train) y agrupación de categorías poco frecuentes
medianas <- map(vars_num, ~ median(train_a[[.x]][is.finite(train_a[[.x]])])) |> set_names(vars_num)
top_cat  <- train_a |> count(categoria_ppal, sort = TRUE) |> slice_head(n = 20) |> pull(categoria_ppal)
niv_est  <- sort(unique(train_a$customer_state))
cap_flete <- quantile(train_a$ratio_flete, 0.99, na.rm = TRUE)

preparar <- function(df) {
  for (v in vars_num) df[[v]][!is.finite(df[[v]])] <- medianas[[v]]
  df |>
    mutate(across(all_of(vars_bin), ~ coalesce(.x, FALSE)),
           ratio_flete    = pmin(ratio_flete, cap_flete),
           categoria_ppal = factor(if_else(categoria_ppal %in% top_cat, categoria_ppal, "otras"),
                                   levels = c("otras", top_cat)),
           customer_state = relevel(factor(customer_state, levels = niv_est), ref = "SP"),
           tipo_pago      = factor(case_when(tipo_pago %in% c("credit_card", "boleto",
                                                               "voucher", "debit_card") ~ tipo_pago,
                                             TRUE ~ "otro"),
                                   levels = c("credit_card", "boleto", "voucher",
                                              "debit_card", "otro")),
           y = as.integer(mala))
}
train_a <- preparar(train_a)
test_a  <- preparar(test_a)
cat("Train (compras < ", format(corte, "%Y-%m-%d"), "): ", comma(nrow(train_a)),
    " | Test: ", comma(nrow(test_a)), "\n", sep = "")

# 3a. Regresión logística --------------------------------------------------------
# dias_estimados se omite: dias_entrega = estimados + dias_tarde - dias_adelanto
# (sería colineal). Variables sesgadas en log1p; la tasa del vendedor por 10 pp.
form_glm <- y ~ dias_entrega + dias_tarde + dias_adelanto + tarde + vendedor_tarde +
  log1p(horas_aprobacion) + n_items + multi_vendedor + log1p(precio_total) +
  ratio_flete + log1p(peso_total_kg) + fotos_media + log1p(desc_media) + cuotas_max +
  log1p(distancia_km) + mismo_estado + I(tasa_mala_vendedor * 10) +
  log1p(pedidos_prev_vendedor) + customer_state + categoria_ppal + tipo_pago

glm_a <- glm(form_glm, data = train_a, family = binomial)
p_glm_a <- predict(glm_a, test_a, type = "response")

odds_a <- tibble(
  termino = names(coef(glm_a)),
  coef    = coef(glm_a),
  ee      = sqrt(diag(vcov(glm_a)))
) |>
  filter(termino != "(Intercept)") |>
  mutate(odds_ratio = exp(coef), ic_inf = exp(coef - 1.96 * ee), ic_sup = exp(coef + 1.96 * ee),
         p_valor = 2 * pnorm(-abs(coef / ee)),
         grupo = case_when(str_starts(termino, "customer_state") ~ "estado",
                           str_starts(termino, "categoria_ppal") ~ "categoria",
                           str_starts(termino, "tipo_pago") ~ "pago",
                           TRUE ~ "pedido")) |>
  arrange(desc(odds_ratio))
write_csv(odds_a, file.path(dir_salida, "modelo_a_odds_ratios.csv"))
cat("\nOdds ratios - variables del pedido (logística):\n")
print(odds_a |> filter(grupo == "pedido") |>
        transmute(termino, odds_ratio = round(odds_ratio, 3),
                  ic95 = paste0("[", round(ic_inf, 3), ", ", round(ic_sup, 3), "]"),
                  p_valor = signif(p_valor, 2)), n = Inf)

p_or <- odds_a |>
  filter(grupo == "pedido") |>
  mutate(termino = str_remove_all(termino, "TRUE$"),
         termino = fct_reorder(termino, odds_ratio)) |>
  ggplot(aes(odds_ratio, termino)) +
  geom_vline(xintercept = 1, linetype = "dashed", colour = "grey50") +
  geom_pointrange(aes(xmin = ic_inf, xmax = ic_sup, colour = odds_ratio > 1)) +
  scale_x_log10() +
  scale_colour_manual(values = c(`TRUE` = "#C44E52", `FALSE` = "#4C72B0"), guide = "none") +
  labs(title = "Modelo A - Regresión logística: odds ratios (IC 95%)",
       subtitle = "Rojo: aumenta el riesgo de reseña mala. Ajustado por estado, categoría y pago.",
       x = "Odds ratio (escala log)", y = NULL)
guardar(p_or, "06_modelo_a_odds_ratios", h = 6.5)

# 3b. Random Forest --------------------------------------------------------------
vars_rf_a <- c(vars_num, vars_bin, vars_cat)
peso_mala <- (1 - mean(train_a$y)) / mean(train_a$y)   # balancea las clases

rf_a <- ranger(
  x = train_a |> select(all_of(vars_rf_a)) |> mutate(across(all_of(vars_bin), as.integer)),
  y = factor(train_a$y, levels = c(0, 1), labels = c("ok", "mala")),
  probability = TRUE, num.trees = 300, min.node.size = 20,
  importance = "permutation", respect.unordered.factors = "order",
  case.weights = if_else(train_a$y == 1, peso_mala, 1), seed = 2026
)
p_rf_a <- predict(rf_a, test_a |> select(all_of(vars_rf_a)) |>
                    mutate(across(all_of(vars_bin), as.integer)))$predictions[, "mala"]

imp_a <- tibble(variable = names(rf_a$variable.importance),
                importancia = rf_a$variable.importance) |>
  arrange(desc(importancia))
write_csv(imp_a, file.path(dir_salida, "modelo_a_importancia_rf.csv"))
cat("\nImportancia por permutación (Random Forest):\n")
print(imp_a, n = Inf)

p_imp_a <- imp_a |>
  ggplot(aes(importancia, fct_reorder(variable, importancia))) +
  geom_col(fill = "#55A868") +
  labs(title = "Modelo A - Random Forest: importancia por permutación",
       x = "Pérdida de precisión al permutar la variable", y = NULL)
guardar(p_imp_a, "07_modelo_a_importancia_rf", h = 6.5)

# 3c. Evaluación en test (pedidos posteriores al corte) ----------------------
eval_a <- bind_rows(metricas("Logística", test_a$y, p_glm_a),
                    metricas("Random Forest", test_a$y, p_rf_a)) |>
  mutate(across(where(is.double), ~ round(.x, 3)))
cat("\nEvaluación en test:\n"); print(eval_a)
write_csv(eval_a, file.path(dir_salida, "modelo_a_evaluacion.csv"))

# Calibración de la logística (el RF con pesos no está calibrado por diseño)
p_cal <- tibble(p = p_glm_a, y = test_a$y) |>
  mutate(decil = ntile(p, 10)) |>
  group_by(decil) |>
  summarise(predicha = mean(p), observada = mean(y)) |>
  ggplot(aes(predicha, observada)) +
  geom_abline(linetype = "dashed", colour = "grey50") +
  geom_line(colour = "#4C72B0") + geom_point(colour = "#4C72B0", size = 2) +
  scale_x_continuous(labels = percent) + scale_y_continuous(labels = percent) +
  labs(title = "Calibración de la regresión logística (test, por deciles)",
       x = "Probabilidad predicha", y = "Tasa observada de reseñas malas")
guardar(p_cal, "08_modelo_a_calibracion", w = 6.5, h = 6)

# 3d. Escenarios: ¿cuántas reseñas malas se evitarían? ------------------------
# Logística reajustada con todos los entregados; se compara el total esperado
# de reseñas malas con el de cada escenario contrafactual.
todos_a <- bind_rows(train_a, test_a)
glm_full <- glm(form_glm, data = todos_a, family = binomial)
esperadas <- function(df) sum(predict(glm_full, df, type = "response"))
base_esp  <- esperadas(todos_a)

sin_retraso <- function(df) df |>
  mutate(dias_entrega = dias_entrega - dias_tarde, dias_tarde = 0, tarde = FALSE)
escenarios <- list(
  "Sin retrasos (todo llega en la fecha estimada)" = sin_retraso(todos_a),
  "Vendedores despachan a tiempo"                  = mutate(todos_a, vendedor_tarde = FALSE),
  "Pedidos multi-vendedor en un solo envío"        = mutate(todos_a, multi_vendedor = FALSE),
  "Todo lo anterior"                               = sin_retraso(todos_a) |>
    mutate(vendedor_tarde = FALSE, multi_vendedor = FALSE)
)
contrafactual <- imap_dfr(escenarios, ~ tibble(
  escenario = .y,
  malas_esperadas = round(esperadas(.x)),
  malas_evitadas  = round(base_esp - esperadas(.x)),
  pct_evitadas    = percent((base_esp - esperadas(.x)) / base_esp, 0.1)
))
cat("\nReseñas malas esperadas en entregados (modelo):", round(base_esp),
    "| observadas:", sum(todos_a$y), "\n")
print(contrafactual)
write_csv(contrafactual, file.path(dir_salida, "escenarios_malas_evitables.csv"))

# -----------------------------------------------------------------------------
# 4. Modelo B: menciones en los comentarios
# -----------------------------------------------------------------------------
seccion("4. MODELO B: MENCIONES EN COMENTARIOS")

limpiar <- function(x) {
  x |> str_to_lower() |> stringi::stri_trans_general("Latin-ASCII") |>
    str_replace_all("[^a-z ]", " ") |> str_squish()
}

textos <- base |>
  filter(tiene_comentario) |>
  transmute(order_id, y = as.integer(mala), entregado, tarde, multi_vendedor,
            limpio = limpiar(texto)) |>
  filter(limpio != "")
cat("Reseñas con comentario:", comma(nrow(textos)),
    "| tasa de malas entre ellas:", percent(mean(textos$y), 0.1),
    "(vs", percent(mean(base$mala), 0.1), "en total: comenta más quien está molesto)\n")

idx_train_b <- sample(nrow(textos), floor(0.7 * nrow(textos)))

# 4a. Temas por diccionario (regex sobre texto sin acentos) --------------------
temas <- c(
  no_recibido     = "nao (recebi|chegou|foi entregue|entregaram|veio)|ainda nao|aguardando|\\bcade\\b",
  retraso         = "atras|demor|fora do prazo|passou do prazo|prazo (de entrega )?(vencid|expir)",
  incompleto      = "falt|incomplet|(apenas|somente|so) (um|uma|1)\\b|(recebi|veio|chegou) (apenas|somente|so)\\b|um dos (produtos|itens)|metade",
  producto_errado = "errad|diferente|trocad|nao (era|e) o (que|produto)|nao corresponde|veio outr|outro produto",
  defecto         = "defeit|quebrad|nao funciona|danificad|estragad|rachad|amassad|avariad|riscad|rasgad",
  calidad_mala    = "(pessima|baixa|ma|horrivel) qualidade|qualidade (ruim|pessima|baixa|inferior|duvidosa|horrivel)|fragil|fraco|vagabund|mal feit|material (ruim|fraco|pessimo)",
  empaque         = "embalag|caixa",
  atencion        = "atendiment|contato|respost|respond|reclam|\\bsac\\b|suporte|e ?mail",
  devolucion      = "devol|reembols|estorn|cancel|dinheiro (de )?volta",
  nota_fiscal     = "nota fiscal",
  entrega_rapida  = "rapid|antes do prazo|chegou antes|antecipad|no prazo|dentro do prazo",
  satisfaccion    = "otim|excelent|recomend|perfeit|adorei|amei|gostei|satisfeit|parabens|maravilh|muito bom|tudo certo"
)
M_temas <- map(temas, ~ as.integer(str_detect(textos$limpio, .x))) |> as_tibble()

# Logística multivariada sobre temas
glm_temas <- glm(y ~ ., data = bind_cols(y = textos$y, M_temas)[idx_train_b, ],
                 family = binomial)
p_glm_temas <- predict(glm_temas, M_temas[-idx_train_b, ], type = "response")

# Random Forest sobre temas
rf_temas <- ranger(
  x = M_temas[idx_train_b, ],
  y = factor(textos$y[idx_train_b], levels = c(0, 1), labels = c("ok", "mala")),
  probability = TRUE, num.trees = 300, importance = "permutation", seed = 2026,
  case.weights = if_else(textos$y[idx_train_b] == 1,
                         (1 - mean(textos$y)) / mean(textos$y), 1)
)
p_rf_temas <- predict(rf_temas, M_temas[-idx_train_b, ])$predictions[, "mala"]

# Ranking de temas
coef_t <- summary(glm_temas)$coefficients
ranking_temas <- map_dfr(names(temas), function(t) {
  con <- M_temas[[t]] == 1
  tibble(tema = t, menciones = sum(con), pct_comentarios = mean(con),
         pct_mala_con = mean(textos$y[con]), pct_mala_sin = mean(textos$y[!con]))
}) |>
  mutate(lift          = pct_mala_con / pct_mala_sin,
         malas_exceso  = round(menciones * (pct_mala_con - pct_mala_sin)),
         odds_ratio    = exp(coef_t[tema, "Estimate"]),
         p_valor       = coef_t[tema, "Pr(>|z|)"],
         importancia_rf = rf_temas$variable.importance[tema],
         efecto        = if_else(odds_ratio > 1, "aumenta riesgo", "reduce riesgo")) |>
  arrange(desc(malas_exceso)) |>
  mutate(ranking = row_number(), .before = 1)
cat("\nRanking de temas (prioridad = reseñas malas en exceso = menciones x (tasa con - tasa sin)):\n")
print(ranking_temas |>
        mutate(across(c(pct_comentarios, pct_mala_con, pct_mala_sin), ~ percent(.x, 0.1)),
               across(c(lift, odds_ratio), ~ round(.x, 2)),
               importancia_rf = round(importancia_rf, 4), p_valor = signif(p_valor, 2)),
      width = Inf)
write_csv(ranking_temas, file.path(dir_salida, "ranking_temas.csv"))

p_rank_temas <- ranking_temas |>
  ggplot(aes(malas_exceso, fct_reorder(tema, malas_exceso), fill = efecto)) +
  geom_col() +
  geom_text(aes(label = paste0("OR ", round(odds_ratio, 1), " | ", comma(menciones), " menc.")),
            hjust = if_else(ranking_temas$malas_exceso >= 0, -0.05, 1.05), size = 3) +
  scale_x_continuous(expand = expansion(mult = 0.3)) +
  scale_fill_manual(values = c(`aumenta riesgo` = "#C44E52", `reduce riesgo` = "#4C72B0")) +
  labs(title = "Ranking de temas mencionados en las reseñas",
       subtitle = "Reseñas malas en exceso = menciones × (tasa de malas con el tema − sin el tema)",
       x = "Reseñas malas en exceso asociadas al tema", y = NULL, fill = NULL)
guardar(p_rank_temas, "09_ranking_temas", w = 10, h = 6)

# 4b. N-gramas (palabras y pares de palabras) --------------------------------------
negaciones <- c("nao", "sem", "nunca", "nem", "ainda", "ja", "so", "apenas",
                "antes", "mais", "muito", "pouco", "bem", "mal")
stop_pt <- setdiff(limpiar(stopwords::stopwords("pt", source = "snowball")), negaciones)

filtrado <- textos |>
  select(order_id, limpio) |>
  unnest_tokens(w, limpio) |>
  filter(!w %in% stop_pt, nchar(w) > 1) |>
  group_by(order_id) |>
  summarise(txt = paste(w, collapse = " "))

terminos <- bind_rows(
  filtrado |> unnest_tokens(termino, txt, token = "words") |> filter(!termino %in% negaciones),
  filtrado |> unnest_tokens(termino, txt, token = "ngrams", n = 2) |> filter(!is.na(termino))
) |>
  distinct(order_id, termino)

vocab <- terminos |>
  count(termino, name = "docs") |>
  filter(docs >= 50) |>
  slice_max(docs, n = 600, with_ties = FALSE) |>
  mutate(col = paste0("t", row_number()))
cat("\nVocabulario (palabras y bigramas en ≥50 reseñas):", nrow(vocab), "términos\n")

tt <- terminos |> inner_join(vocab, by = "termino")
X <- sparseMatrix(i = match(tt$order_id, textos$order_id),
                  j = match(tt$termino, vocab$termino), x = 1,
                  dims = c(nrow(textos), nrow(vocab)),
                  dimnames = list(NULL, vocab$col))
y_b <- textos$y

# Logística con lasso (selecciona menciones y estabiliza coeficientes)
cv_lasso <- cv.glmnet(X[idx_train_b, ], y_b[idx_train_b], family = "binomial",
                      alpha = 1, type.measure = "auc", nfolds = 5)
p_lasso <- as.numeric(predict(cv_lasso, X[-idx_train_b, ], s = "lambda.1se", type = "response"))
coef_lasso <- coef(cv_lasso, s = "lambda.1se")
coef_lasso <- tibble(col = rownames(coef_lasso), coef = as.numeric(coef_lasso)) |>
  filter(col != "(Intercept)")

# Random Forest sobre n-gramas. Con 600 variables la importancia por permutación
# tarda >30 min; se usa la de impureza (Gini). Su sesgo favorece a variables con
# muchos puntos de corte, y aquí no aplica porque todas son binarias (0/1).
rf_ngr <- ranger(
  x = as.matrix(X[idx_train_b, ]),
  y = factor(y_b[idx_train_b], levels = c(0, 1), labels = c("ok", "mala")),
  probability = TRUE, num.trees = 300, importance = "impurity", seed = 2026,
  case.weights = if_else(y_b[idx_train_b] == 1, (1 - mean(y_b)) / mean(y_b), 1)
)
p_rf_ngr <- predict(rf_ngr, as.matrix(X[-idx_train_b, ]))$predictions[, "mala"]

tasa_con <- as.numeric(crossprod(X, y_b)) / colSums(X)
ranking_ngr <- vocab |>
  mutate(pct_mala_con = tasa_con) |>
  left_join(coef_lasso, by = "col") |>
  mutate(odds_ratio_lasso = exp(coef),
         importancia_rf = rf_ngr$variable.importance[col],
         malas_exceso = round(docs * (pct_mala_con - mean(y_b)))) |>
  select(-col, -coef)
write_csv(ranking_ngr |> arrange(desc(importancia_rf)),
          file.path(dir_salida, "ranking_menciones_ngramas.csv"))

top_riesgo <- ranking_ngr |>
  filter(odds_ratio_lasso > 1) |>
  slice_max(importancia_rf, n = 25)
top_protec <- ranking_ngr |>
  filter(odds_ratio_lasso < 1) |>
  slice_max(importancia_rf, n = 15)
cat("\nTop 25 menciones que AUMENTAN el riesgo (orden: importancia RF; sentido: lasso):\n")
print(top_riesgo |> mutate(pct_mala_con = percent(pct_mala_con, 0.1),
                           odds_ratio_lasso = round(odds_ratio_lasso, 2),
                           importancia_rf = round(importancia_rf, 5)), n = Inf)
cat("\nTop 15 menciones que REDUCEN el riesgo:\n")
print(top_protec |> mutate(pct_mala_con = percent(pct_mala_con, 0.1),
                           odds_ratio_lasso = round(odds_ratio_lasso, 2),
                           importancia_rf = round(importancia_rf, 5)), n = Inf)

p_ngr <- bind_rows(top_riesgo, top_protec) |>
  mutate(efecto = if_else(odds_ratio_lasso > 1, "aumenta riesgo", "reduce riesgo")) |>
  ggplot(aes(importancia_rf, fct_reorder(termino, importancia_rf), fill = efecto)) +
  geom_col() +
  geom_text(aes(label = paste0(percent(pct_mala_con, 1), " malas")), hjust = -0.1, size = 2.8) +
  facet_wrap(~ efecto, scales = "free_y") +
  scale_x_continuous(expand = expansion(mult = c(0, 0.4))) +
  scale_fill_manual(values = c(`aumenta riesgo` = "#C44E52", `reduce riesgo` = "#4C72B0"),
                    guide = "none") +
  labs(title = "Menciones más relevantes (Random Forest) y su efecto (lasso)",
       subtitle = "Texto: % de reseñas malas cuando aparece la mención",
       x = "Importancia (impureza Gini)", y = NULL)
guardar(p_ngr, "10_ranking_menciones_ngramas", w = 11, h = 7.5)

# 4c. Evaluación modelo B (30% de reseñas con comentario) ---------------------
y_test_b <- y_b[-idx_train_b]
eval_b <- bind_rows(metricas("Temas - Logística", y_test_b, p_glm_temas),
                    metricas("Temas - Random Forest", y_test_b, p_rf_temas),
                    metricas("N-gramas - Lasso", y_test_b, p_lasso),
                    metricas("N-gramas - Random Forest", y_test_b, p_rf_ngr)) |>
  mutate(across(where(is.double), ~ round(.x, 3)))
cat("\nEvaluación modelo B:\n"); print(eval_b)
write_csv(eval_b, file.path(dir_salida, "modelo_b_evaluacion.csv"))

# -----------------------------------------------------------------------------
# 5. Quejas que los datos operativos no explican
# -----------------------------------------------------------------------------
seccion("5. QUEJAS SEGÚN LA SITUACIÓN DEL PEDIDO")

quejas <- bind_cols(textos, M_temas) |>
  filter(y == 1) |>
  mutate(situacion = case_when(
    !entregado                  ~ "No entregado",
    tarde                       ~ "Entregado tarde",
    multi_vendedor              ~ "A tiempo, varios vendedores",
    TRUE                        ~ "A tiempo, un vendedor")) |>
  select(situacion, all_of(names(temas))) |>
  pivot_longer(-situacion, names_to = "tema", values_to = "menciona") |>
  group_by(situacion, tema) |>
  summarise(n_malas = n(), pct = mean(menciona))
write_csv(quejas, file.path(dir_salida, "temas_por_situacion.csv"))
cat("% de reseñas malas que mencionan cada tema, por situación del pedido:\n")
print(quejas |> select(-n_malas) |>
        pivot_wider(names_from = situacion, values_from = pct) |>
        mutate(across(where(is.double), ~ percent(.x, 0.1))), width = Inf)
cat("\nReseñas malas con comentario por situación:\n")
print(quejas |> distinct(situacion, n_malas))

p_quejas <- quejas |>
  filter(!tema %in% c("satisfaccion", "entrega_rapida")) |>
  ggplot(aes(situacion, fct_reorder(tema, pct), fill = pct)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = percent(pct, 1)), size = 3.2) +
  scale_fill_gradient(low = "white", high = "#C44E52", labels = percent) +
  labs(title = "¿De qué se quejan las reseñas malas según la situación del pedido?",
       subtitle = "% de reseñas malas con comentario que mencionan cada tema",
       x = NULL, y = NULL, fill = "% menciona") +
  theme(panel.grid = element_blank())
guardar(p_quejas, "11_temas_por_situacion", w = 10, h = 6)

# -----------------------------------------------------------------------------
# 6. ¿Una reseña mala reduce la recompra?
# -----------------------------------------------------------------------------
seccion("6. RESEÑA MALA Y RECOMPRA")

# Primera compra de cada cliente (solo antes de 2018-03 para dar tiempo a volver)
recompra <- orders |>
  inner_join(customers |> select(customer_id, customer_unique_id), by = "customer_id") |>
  arrange(customer_unique_id, order_purchase_timestamp) |>
  group_by(customer_unique_id) |>
  summarise(primer_pedido = first(order_id), fecha = first(order_purchase_timestamp),
            volvio = n() > 1) |>
  filter(fecha < as_datetime("2018-03-01")) |>
  inner_join(review_pedido |> select(order_id, mala), by = c("primer_pedido" = "order_id")) |>
  group_by(primera_resena = if_else(mala, "Mala (1-2)", "No mala (3-5)")) |>
  summarise(clientes = n(), tasa_recompra = mean(volvio))
print(recompra |> mutate(tasa_recompra = percent(tasa_recompra, 0.01)))
write_csv(recompra, file.path(dir_salida, "recompra_por_primera_resena.csv"))

# -----------------------------------------------------------------------------
# 7. Resumen
# -----------------------------------------------------------------------------
seccion("7. RESUMEN")

cat("Tasa de reseñas malas: ", percent(mean(base$mala), 0.1),
    " | no entregados: ", percent(mean(base$mala[!base$entregado]), 0.1),
    " | entregados a tiempo: ", percent(mean(ent$mala[!ent$tarde]), 0.1),
    " | entregados tarde: ", percent(mean(ent$mala[ent$tarde]), 0.1), "\n", sep = "")
cat("\nModelo A (test temporal):\n"); print(eval_a)
cat("\nTop 5 variables RF modelo A:", paste(head(imp_a$variable, 5), collapse = ", "), "\n")
cat("\nEscenarios:\n"); print(contrafactual)
cat("\nTop 5 temas por reseñas malas en exceso:\n")
print(ranking_temas |> filter(efecto == "aumenta riesgo") |> slice_head(n = 5) |>
        select(tema, menciones, malas_exceso, odds_ratio))
cat("\nResultados guardados en:", normalizePath(dir_salida), "\n")
