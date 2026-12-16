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

## Ejecución

Requiere R ≥ 4.x con los paquetes `tidyverse`, `lubridate`, `janitor`, `scales` y `corrplot`.

```bash
Rscript eda_olist.R
```
