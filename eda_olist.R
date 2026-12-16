# =============================================================================
# Análisis exploratorio de datos (EDA) - Olist Brazilian E-Commerce
# -----------------------------------------------------------------------------
# Datos:  ./datos/*.csv (9 tablas relacionales de Olist, 2016-2018)
# Salida: ./output/eda/  (gráficos .png y tablas resumen .csv)
# Uso:    Rscript eda_olist.R   (ejecutar desde la carpeta del proyecto)
# =============================================================================

suppressPackageStartupMessages({
  library(tidyverse)   # readr, dplyr, tidyr, ggplot2, forcats, stringr
  library(lubridate)
  library(janitor)
  library(scales)
  library(corrplot)
})

options(dplyr.summarise.inform = FALSE, scipen = 999)
theme_set(theme_minimal(base_size = 11))

dir_datos  <- "datos"
dir_salida <- file.path("output", "eda")
dir.create(dir_salida, recursive = TRUE, showWarnings = FALSE)

guardar <- function(plot, nombre, w = 9, h = 5.5) {
  ggsave(file.path(dir_salida, paste0(nombre, ".png")), plot,
         width = w, height = h, dpi = 120, bg = "white")
}

seccion <- function(titulo) {
  cat("\n", strrep("=", 78), "\n", titulo, "\n", strrep("=", 78), "\n", sep = "")
}

# -----------------------------------------------------------------------------
# 1. Carga de datos
# -----------------------------------------------------------------------------
seccion("1. CARGA DE DATOS")

leer <- function(archivo, ...) {
  read_csv(file.path(dir_datos, archivo), show_col_types = FALSE,
           progress = FALSE, ...)
}

# Los prefijos de código postal se leen como texto para conservar ceros iniciales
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

tablas <- list(customers = customers, geolocation = geolocation,
               orders = orders, items = items, payments = payments,
               reviews = reviews, products = products, sellers = sellers,
               translation = translation)

# -----------------------------------------------------------------------------
# 2. Estructura y calidad de los datos
# -----------------------------------------------------------------------------
seccion("2. ESTRUCTURA Y CALIDAD")

resumen_tablas <- imap_dfr(tablas, ~ tibble(
  tabla          = .y,
  filas          = nrow(.x),
  columnas       = ncol(.x),
  celdas_na      = sum(is.na(.x)),
  pct_na         = round(100 * mean(is.na(.x)), 2),
  filas_duplic   = sum(duplicated(.x))
))
print(resumen_tablas)
write_csv(resumen_tablas, file.path(dir_salida, "resumen_tablas.csv"))

for (nm in names(tablas)) {
  cat("\n--- ", nm, " ---\n", sep = "")
  glimpse(tablas[[nm]])
}

# Valores faltantes por columna
na_por_columna <- imap_dfr(tablas, function(df, nm) {
  tibble(tabla = nm, columna = names(df),
         n_na = map_int(df, ~ sum(is.na(.x))),
         pct_na = round(100 * n_na / nrow(df), 2))
}) |>
  filter(n_na > 0) |>
  arrange(desc(pct_na))
cat("\nColumnas con valores faltantes:\n")
print(na_por_columna, n = Inf)
write_csv(na_por_columna, file.path(dir_salida, "na_por_columna.csv"))

p_na <- na_por_columna |>
  mutate(etiqueta = paste(tabla, columna, sep = "$")) |>
  ggplot(aes(pct_na, fct_reorder(etiqueta, pct_na))) +
  geom_col(fill = "#4C72B0") +
  geom_text(aes(label = paste0(pct_na, "%")), hjust = -0.1, size = 3) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(title = "Porcentaje de valores faltantes por columna",
       x = "% NA", y = NULL)
guardar(p_na, "01_valores_faltantes")

# Integridad referencial entre tablas
seccion("Integridad referencial")
integridad <- tibble(
  relacion = c("orders -> customers", "items -> orders", "items -> products",
               "items -> sellers", "payments -> orders", "reviews -> orders",
               "products -> translation"),
  claves_huerfanas = c(
    sum(!orders$customer_id %in% customers$customer_id),
    sum(!items$order_id %in% orders$order_id),
    sum(!items$product_id %in% products$product_id),
    sum(!items$seller_id %in% sellers$seller_id),
    sum(!payments$order_id %in% orders$order_id),
    sum(!reviews$order_id %in% orders$order_id),
    n_distinct(products$product_category_name[
      !is.na(products$product_category_name) &
        !products$product_category_name %in% translation$product_category_name])
  )
)
print(integridad)

cat("\nPedidos sin items:  ", sum(!orders$order_id %in% items$order_id), "\n")
cat("Pedidos sin pago:   ", sum(!orders$order_id %in% payments$order_id), "\n")
cat("Pedidos sin reseña: ", sum(!orders$order_id %in% reviews$order_id), "\n")
cat("review_id duplicados:", sum(duplicated(reviews$review_id)), "\n")
cat("Clientes únicos (customer_unique_id):", n_distinct(customers$customer_unique_id),
    "de", nrow(customers), "customer_id\n")

# -----------------------------------------------------------------------------
# 3. Preparación: tipos, fechas y tabla analítica
# -----------------------------------------------------------------------------
seccion("3. PREPARACIÓN")

orders <- orders |>
  mutate(
    purchase_date    = as_date(order_purchase_timestamp),
    purchase_month   = floor_date(order_purchase_timestamp, "month"),
    purchase_wday    = wday(order_purchase_timestamp, label = TRUE, week_start = 1),
    purchase_hour    = hour(order_purchase_timestamp),
    horas_aprobacion = as.numeric(difftime(order_approved_at,
                                           order_purchase_timestamp, units = "hours")),
    dias_entrega     = as.numeric(difftime(order_delivered_customer_date,
                                           order_purchase_timestamp, units = "days")),
    dias_estimados   = as.numeric(difftime(order_estimated_delivery_date,
                                           order_purchase_timestamp, units = "days")),
    dias_retraso     = as.numeric(difftime(order_delivered_customer_date,
                                           order_estimated_delivery_date, units = "days")),
    entregado_tarde  = dias_retraso > 0
  )

products <- products |>
  left_join(translation, by = "product_category_name") |>
  mutate(
    categoria = coalesce(product_category_name_english,
                         product_category_name, "sin_categoria"),
    volumen_cm3 = product_length_cm * product_height_cm * product_width_cm
  )

# Agregados a nivel de pedido
items_pedido <- items |>
  group_by(order_id) |>
  summarise(n_items = n(), n_sellers = n_distinct(seller_id),
            precio_total = sum(price), flete_total = sum(freight_value))

pagos_pedido <- payments |>
  group_by(order_id) |>
  summarise(pago_total = sum(payment_value),
            cuotas_max = max(payment_installments),
            tipo_pago_principal = payment_type[which.max(payment_value)])

reviews_pedido <- reviews |>
  group_by(order_id) |>
  summarise(review_score = mean(review_score),
            tiene_comentario = any(!is.na(review_comment_message)))

pedidos <- orders |>
  left_join(customers, by = "customer_id") |>
  left_join(items_pedido, by = "order_id") |>
  left_join(pagos_pedido, by = "order_id") |>
  left_join(reviews_pedido, by = "order_id")

cat("Tabla analítica de pedidos:", nrow(pedidos), "filas x", ncol(pedidos), "columnas\n")
cat("Rango de fechas de compra:",
    format(min(orders$purchase_date)), "a", format(max(orders$purchase_date)), "\n")

# -----------------------------------------------------------------------------
# 4. Pedidos: estado y evolución temporal
# -----------------------------------------------------------------------------
seccion("4. PEDIDOS")

estado <- orders |> tabyl(order_status) |> arrange(desc(n)) |> adorn_pct_formatting()
print(estado)

p_estado <- orders |>
  count(order_status) |>
  ggplot(aes(n, fct_reorder(order_status, n))) +
  geom_col(fill = "#4C72B0") +
  geom_text(aes(label = comma(n)), hjust = -0.1, size = 3) +
  scale_x_log10(labels = comma, expand = expansion(mult = c(0, 0.15))) +
  labs(title = "Pedidos por estado (escala log)", x = "Pedidos", y = NULL)
guardar(p_estado, "02_pedidos_por_estado")

mensual <- pedidos |>
  group_by(purchase_month) |>
  summarise(pedidos = n(), ingresos = sum(pago_total, na.rm = TRUE))
print(mensual, n = Inf)
write_csv(mensual, file.path(dir_salida, "pedidos_mensuales.csv"))

p_mensual <- mensual |>
  ggplot(aes(purchase_month, pedidos)) +
  geom_line(colour = "#4C72B0", linewidth = 1) +
  geom_point(colour = "#4C72B0") +
  scale_y_continuous(labels = comma) +
  scale_x_datetime(date_breaks = "2 months", date_labels = "%b\n%Y") +
  labs(title = "Pedidos por mes",
       subtitle = "Nota: los extremos de la serie (2016 y sept-oct 2018) están incompletos",
       x = NULL, y = "Pedidos")
guardar(p_mensual, "03_pedidos_mensuales")

p_ingresos <- mensual |>
  ggplot(aes(purchase_month, ingresos)) +
  geom_col(fill = "#55A868") +
  scale_y_continuous(labels = label_dollar(prefix = "R$ ", big.mark = ".",
                                           decimal.mark = ",")) +
  scale_x_datetime(date_breaks = "2 months", date_labels = "%b\n%Y") +
  labs(title = "Ingresos (pagos) por mes", x = NULL, y = NULL)
guardar(p_ingresos, "04_ingresos_mensuales")

p_calor <- orders |>
  count(purchase_wday, purchase_hour) |>
  ggplot(aes(purchase_hour, fct_rev(purchase_wday), fill = n)) +
  geom_tile(colour = "white") +
  scale_fill_viridis_c(labels = comma) +
  scale_x_continuous(breaks = 0:23) +
  labs(title = "Pedidos por día de la semana y hora",
       x = "Hora del día", y = NULL, fill = "Pedidos")
guardar(p_calor, "05_mapa_calor_dia_hora", w = 10, h = 4.5)

# -----------------------------------------------------------------------------
# 5. Variables numéricas: precio, flete, pagos
# -----------------------------------------------------------------------------
seccion("5. VARIABLES NUMÉRICAS")

resumen_num <- function(df) {
  df |>
    select(where(is.numeric)) |>
    pivot_longer(everything(), names_to = "variable") |>
    group_by(variable) |>
    summarise(n = sum(!is.na(value)), na = sum(is.na(value)),
              media = mean(value, na.rm = TRUE), sd = sd(value, na.rm = TRUE),
              min = min(value, na.rm = TRUE),
              p25 = quantile(value, .25, na.rm = TRUE),
              mediana = median(value, na.rm = TRUE),
              p75 = quantile(value, .75, na.rm = TRUE),
              p99 = quantile(value, .99, na.rm = TRUE),
              max = max(value, na.rm = TRUE)) |>
    mutate(across(where(is.double), ~ round(.x, 2)))
}

desc_items    <- resumen_num(items |> select(price, freight_value))
desc_pagos    <- resumen_num(payments |> select(payment_installments, payment_value))
desc_products <- resumen_num(products |> select(-product_category_name))
desc_pedidos  <- resumen_num(pedidos |> select(n_items, precio_total, flete_total,
                                               pago_total, dias_entrega, dias_retraso,
                                               horas_aprobacion, review_score))
print(desc_items); print(desc_pagos); print(desc_products); print(desc_pedidos)
write_csv(bind_rows(items = desc_items, pagos = desc_pagos,
                    productos = desc_products, pedidos = desc_pedidos, .id = "tabla"),
          file.path(dir_salida, "estadisticos_descriptivos.csv"))

p_precio <- items |>
  select(price, freight_value) |>
  pivot_longer(everything()) |>
  ggplot(aes(value)) +
  geom_histogram(bins = 60, fill = "#4C72B0", colour = "white") +
  scale_x_log10(labels = comma) +
  facet_wrap(~ name, scales = "free",
             labeller = as_labeller(c(price = "Precio", freight_value = "Flete"))) +
  labs(title = "Distribución de precio y flete por item (escala log)",
       x = "R$", y = "Frecuencia")
guardar(p_precio, "06_distribucion_precio_flete")

# Outliers por regla IQR
outliers_iqr <- function(x) {
  q <- quantile(x, c(.25, .75), na.rm = TRUE); iqr <- diff(q)
  sum(x < q[1] - 1.5 * iqr | x > q[2] + 1.5 * iqr, na.rm = TRUE)
}
cat("\nOutliers (regla 1.5*IQR):\n")
cat("  price:         ", outliers_iqr(items$price), "\n")
cat("  freight_value: ", outliers_iqr(items$freight_value), "\n")
cat("  payment_value: ", outliers_iqr(payments$payment_value), "\n")

cat("\nRatio flete / precio (mediana):",
    round(median(items$freight_value / items$price), 3), "\n")

p_flete_precio <- items |>
  filter(price > 0) |>
  ggplot(aes(price, freight_value)) +
  geom_point(alpha = 0.05, colour = "#4C72B0") +
  geom_smooth(method = "gam", colour = "#C44E52", se = FALSE) +
  scale_x_log10(labels = comma) + scale_y_log10(labels = comma) +
  labs(title = "Precio vs flete por item (log-log)", x = "Precio (R$)", y = "Flete (R$)")
guardar(p_flete_precio, "07_precio_vs_flete")

# -----------------------------------------------------------------------------
# 6. Pagos
# -----------------------------------------------------------------------------
seccion("6. PAGOS")

tipo_pago <- payments |>
  group_by(payment_type) |>
  summarise(n = n(), valor_total = sum(payment_value),
            ticket_medio = mean(payment_value), cuotas_medias = mean(payment_installments)) |>
  mutate(pct_n = percent(n / sum(n), 0.1), pct_valor = percent(valor_total / sum(valor_total), 0.1)) |>
  arrange(desc(n))
print(tipo_pago)

p_cuotas <- payments |>
  filter(payment_type == "credit_card") |>
  count(payment_installments) |>
  ggplot(aes(factor(payment_installments), n)) +
  geom_col(fill = "#8172B2") +
  scale_y_continuous(labels = comma) +
  labs(title = "Número de cuotas en pagos con tarjeta de crédito",
       x = "Cuotas", y = "Pagos")
guardar(p_cuotas, "08_cuotas_tarjeta")

cat("\nPedidos con más de un método/registro de pago:",
    sum(table(payments$order_id) > 1), "\n")

dif_pago <- pedidos |>
  filter(!is.na(pago_total), !is.na(precio_total)) |>
  mutate(dif = pago_total - (precio_total + flete_total))
cat("Pedidos donde pago != precio + flete (|dif| > 1 R$):",
    sum(abs(dif_pago$dif) > 1), "\n")

# -----------------------------------------------------------------------------
# 7. Productos y categorías
# -----------------------------------------------------------------------------
seccion("7. PRODUCTOS Y CATEGORÍAS")

ventas_categoria <- items |>
  left_join(products |> select(product_id, categoria), by = "product_id") |>
  group_by(categoria) |>
  summarise(items = n(), pedidos = n_distinct(order_id),
            ingresos = sum(price), precio_medio = mean(price)) |>
  arrange(desc(ingresos))
print(head(ventas_categoria, 20))
write_csv(ventas_categoria, file.path(dir_salida, "ventas_por_categoria.csv"))

p_cat <- ventas_categoria |>
  slice_max(ingresos, n = 20) |>
  ggplot(aes(ingresos, fct_reorder(categoria, ingresos))) +
  geom_col(fill = "#55A868") +
  scale_x_continuous(labels = label_number(scale = 1e-3, suffix = "k")) +
  labs(title = "Top 20 categorías por ingresos", x = "Ingresos (miles de R$)", y = NULL)
guardar(p_cat, "09_top_categorias_ingresos", h = 6.5)

p_cat_precio <- items |>
  left_join(products |> select(product_id, categoria), by = "product_id") |>
  semi_join(slice_max(ventas_categoria, items, n = 15), by = "categoria") |>
  ggplot(aes(price, fct_reorder(categoria, price, median))) +
  geom_boxplot(fill = "#DD8452", outlier.alpha = 0.1) +
  scale_x_log10(labels = comma) +
  labs(title = "Distribución de precios en las 15 categorías más vendidas",
       x = "Precio (R$, log)", y = NULL)
guardar(p_cat_precio, "10_precio_por_categoria", h = 6.5)

# Correlaciones entre atributos del producto y precio medio
attr_prod <- items |>
  group_by(product_id) |>
  summarise(precio_medio = mean(price), flete_medio = mean(freight_value), ventas = n()) |>
  inner_join(products, by = "product_id") |>
  select(precio_medio, flete_medio, ventas, product_name_lenght,
         product_description_lenght, product_photos_qty, product_weight_g,
         volumen_cm3) |>
  drop_na()
cor_prod <- cor(attr_prod, method = "spearman")
print(round(cor_prod, 2))

png(file.path(dir_salida, "11_correlaciones_producto.png"),
    width = 900, height = 800, res = 120)
corrplot(cor_prod, method = "color", type = "upper", addCoef.col = "black",
         number.cex = 0.7, tl.col = "black", tl.cex = 0.8,
         title = "Correlación de Spearman - atributos de producto",
         mar = c(0, 0, 2, 0))
invisible(dev.off())

# -----------------------------------------------------------------------------
# 8. Logística y entregas
# -----------------------------------------------------------------------------
seccion("8. LOGÍSTICA Y ENTREGAS")

entregados <- pedidos |> filter(order_status == "delivered", !is.na(dias_entrega))
cat("Pedidos entregados con fecha:", nrow(entregados), "\n")
cat("Días de entrega - mediana:", round(median(entregados$dias_entrega), 1),
    "| media:", round(mean(entregados$dias_entrega), 1), "\n")
cat("% entregados después de la fecha estimada:",
    percent(mean(entregados$entregado_tarde, na.rm = TRUE), 0.1), "\n")
cat("Inconsistencias: fecha de entrega anterior a la compra:",
    sum(entregados$dias_entrega < 0), "\n")

p_entrega <- entregados |>
  filter(dias_entrega <= 60) |>
  select(Real = dias_entrega, Estimado = dias_estimados) |>
  pivot_longer(everything()) |>
  ggplot(aes(value, fill = name)) +
  geom_density(alpha = 0.5) +
  scale_fill_manual(values = c(Estimado = "#8172B2", Real = "#4C72B0")) +
  labs(title = "Tiempo de entrega real vs estimado (pedidos ≤ 60 días)",
       x = "Días desde la compra", y = "Densidad", fill = NULL)
guardar(p_entrega, "12_entrega_real_vs_estimada")

entrega_estado <- entregados |>
  group_by(customer_state) |>
  summarise(pedidos = n(), dias_mediana = median(dias_entrega),
            pct_tarde = mean(entregado_tarde, na.rm = TRUE),
            review_media = mean(review_score, na.rm = TRUE)) |>
  arrange(desc(dias_mediana))
print(entrega_estado, n = Inf)
write_csv(entrega_estado, file.path(dir_salida, "entregas_por_estado.csv"))

p_entrega_estado <- entregados |>
  ggplot(aes(dias_entrega, fct_reorder(customer_state, dias_entrega, median))) +
  geom_boxplot(fill = "#4C72B0", alpha = 0.6, outlier.shape = NA) +
  coord_cartesian(xlim = c(0, 60)) +
  labs(title = "Días de entrega por estado del cliente",
       x = "Días", y = "Estado")
guardar(p_entrega_estado, "13_entrega_por_estado", h = 7)

# -----------------------------------------------------------------------------
# 9. Reseñas y satisfacción
# -----------------------------------------------------------------------------
seccion("9. RESEÑAS")

print(reviews |> tabyl(review_score) |> adorn_pct_formatting())
cat("% reseñas con comentario:",
    percent(mean(!is.na(reviews$review_comment_message)), 0.1), "\n")

p_score <- reviews |>
  count(review_score) |>
  ggplot(aes(factor(review_score), n, fill = factor(review_score))) +
  geom_col(show.legend = FALSE) +
  scale_fill_brewer(palette = "RdYlGn") +
  scale_y_continuous(labels = comma) +
  labs(title = "Distribución de puntuaciones de reseña", x = "Puntuación", y = "Reseñas")
guardar(p_score, "14_distribucion_reviews")

# Relación retraso - satisfacción
retraso_review <- entregados |>
  filter(!is.na(review_score), !is.na(dias_retraso)) |>
  mutate(tramo_retraso = cut(dias_retraso,
                             breaks = c(-Inf, -10, -5, 0, 5, 10, Inf),
                             labels = c("≥10 antes", "5-10 antes", "0-5 antes",
                                        "0-5 tarde", "5-10 tarde", ">10 tarde"))) |>
  group_by(tramo_retraso) |>
  summarise(pedidos = n(), review_media = mean(review_score),
            pct_1_estrella = mean(review_score <= 1))
print(retraso_review)

p_retraso <- retraso_review |>
  ggplot(aes(tramo_retraso, review_media)) +
  geom_col(fill = "#C44E52") +
  geom_text(aes(label = round(review_media, 2)), vjust = -0.4, size = 3.5) +
  coord_cartesian(ylim = c(1, 5)) +
  labs(title = "Puntuación media según retraso respecto a la fecha estimada",
       x = "Entrega vs fecha estimada", y = "Review media")
guardar(p_retraso, "15_review_vs_retraso")

cat("\nCorrelación (Spearman) review_score vs:\n")
entregados |>
  select(review_score, dias_entrega, dias_retraso, n_items, n_sellers,
         precio_total, flete_total) |>
  drop_na() |>
  summarise(across(-review_score, ~ cor(.x, review_score, method = "spearman"))) |>
  pivot_longer(everything(), names_to = "variable", values_to = "rho") |>
  mutate(rho = round(rho, 3)) |>
  arrange(rho) |>
  print()

# -----------------------------------------------------------------------------
# 10. Clientes y vendedores (geografía)
# -----------------------------------------------------------------------------
seccion("10. CLIENTES Y VENDEDORES")

compras_cliente <- pedidos |> count(customer_unique_id, name = "n_pedidos")
cat("Clientes con más de un pedido:",
    percent(mean(compras_cliente$n_pedidos > 1), 0.01), "\n")
print(compras_cliente |> count(n_pedidos, name = "clientes"))

geo <- bind_rows(
  customers |> count(estado = customer_state, name = "n") |> mutate(tipo = "Clientes"),
  sellers   |> count(estado = seller_state,   name = "n") |> mutate(tipo = "Vendedores")
) |>
  group_by(tipo) |> mutate(pct = n / sum(n)) |> ungroup()

p_geo <- geo |>
  ggplot(aes(pct, fct_reorder(estado, pct, max), fill = tipo)) +
  geom_col(position = "dodge") +
  scale_x_continuous(labels = percent) +
  scale_fill_manual(values = c(Clientes = "#4C72B0", Vendedores = "#DD8452")) +
  labs(title = "Distribución de clientes y vendedores por estado",
       x = "% del total", y = "Estado", fill = NULL)
guardar(p_geo, "16_clientes_vendedores_estado", h = 7)

ventas_seller <- items |>
  group_by(seller_id) |>
  summarise(ingresos = sum(price), pedidos = n_distinct(order_id)) |>
  arrange(desc(ingresos)) |>
  mutate(pct_acum = cumsum(ingresos) / sum(ingresos))
cat("\nVendedores activos:", nrow(ventas_seller), "\n")
cat("% de vendedores que generan el 80% de los ingresos:",
    percent(which(ventas_seller$pct_acum >= 0.8)[1] / nrow(ventas_seller), 0.1), "\n")

p_pareto <- ventas_seller |>
  mutate(pct_sellers = row_number() / n()) |>
  ggplot(aes(pct_sellers, pct_acum)) +
  geom_line(colour = "#4C72B0", linewidth = 1) +
  geom_abline(linetype = "dashed", colour = "grey60") +
  scale_x_continuous(labels = percent) + scale_y_continuous(labels = percent) +
  labs(title = "Concentración de ingresos por vendedor (curva de Pareto)",
       x = "% de vendedores (ordenados por ingresos)", y = "% acumulado de ingresos")
guardar(p_pareto, "17_pareto_vendedores")

# Geolocalización: mapa de puntos de clientes (sin paquetes de mapas)
geo_cp <- geolocation |>
  filter(between(geolocation_lat, -34, 6), between(geolocation_lng, -74, -34)) |>
  group_by(geolocation_zip_code_prefix) |>
  summarise(lat = median(geolocation_lat), lng = median(geolocation_lng))
cat("\nRegistros de geolocalización fuera de Brasil (descartados):",
    nrow(geolocation) - sum(between(geolocation$geolocation_lat, -34, 6) &
                              between(geolocation$geolocation_lng, -74, -34)), "\n")

p_mapa <- customers |>
  count(customer_zip_code_prefix, name = "clientes") |>
  inner_join(geo_cp, by = c("customer_zip_code_prefix" = "geolocation_zip_code_prefix")) |>
  ggplot(aes(lng, lat, colour = clientes)) +
  geom_point(size = 0.3, alpha = 0.6) +
  scale_colour_viridis_c(trans = "log10", labels = comma) +
  coord_quickmap() +
  labs(title = "Ubicación de clientes por prefijo de código postal",
       x = "Longitud", y = "Latitud", colour = "Clientes") +
  theme(panel.grid = element_blank())
guardar(p_mapa, "18_mapa_clientes", w = 7, h = 7)

# -----------------------------------------------------------------------------
# 11. Resumen
# -----------------------------------------------------------------------------
seccion("11. RESUMEN DE INDICADORES")

kpis <- tibble(
  indicador = c("Pedidos", "Clientes únicos", "Vendedores", "Productos",
                "Ingresos totales (pagos, R$)", "Ticket medio por pedido (R$)",
                "Días de entrega (mediana)", "% entregas tarde",
                "Review media", "% clientes recurrentes"),
  valor = c(
    comma(nrow(orders)),
    comma(n_distinct(customers$customer_unique_id)),
    comma(nrow(sellers)),
    comma(nrow(products)),
    comma(sum(payments$payment_value), accuracy = 1),
    number(mean(pedidos$pago_total, na.rm = TRUE), accuracy = 0.01),
    number(median(entregados$dias_entrega), accuracy = 0.1),
    percent(mean(entregados$entregado_tarde, na.rm = TRUE), 0.1),
    number(mean(reviews$review_score), accuracy = 0.01),
    percent(mean(compras_cliente$n_pedidos > 1), 0.01)
  )
)
print(kpis)
write_csv(kpis, file.path(dir_salida, "kpis.csv"))

cat("\nGráficos y tablas guardados en:", normalizePath(dir_salida), "\n")
