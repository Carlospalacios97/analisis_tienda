# analisis_tienda
Proyecto donde se aplica un analisís completo a una base de datos de una tienda

## Datos

Se usa el dataset público **Brazilian E-Commerce Public Dataset by Olist** (Kaggle):
https://www.kaggle.com/datasets/olistbr/brazilian-ecommerce

Descarga los 9 archivos CSV y colócalos en la carpeta `datos/` (no se versionan por su tamaño).

## Scripts

| Script | Descripción |
|---|---|
| `eda_olist.R` | Análisis exploratorio: calidad de datos, pedidos, pagos, productos, entregas, reseñas y geografía. Genera gráficos y tablas en `output/eda/`. |
| `02_reviews_malas.R` | Causas de las reseñas malas (1-2 estrellas): diagnóstico descriptivo, modelo con datos del pedido (regresión logística + Random Forest), modelo con menciones de los comentarios y ranking de temas. Genera resultados en `output/reviews_malas/` (~7 min). |

## Ejecución

Requiere R ≥ 4.x con los paquetes `tidyverse`, `lubridate`, `janitor`, `scales`, `corrplot`, `ranger`, `glmnet`, `tidytext` y `stopwords`.

```bash
Rscript eda_olist.R
Rscript 02_reviews_malas.R
```
