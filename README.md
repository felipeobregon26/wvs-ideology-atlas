# Atlas de psicologia politica — World Values Survey

Dashboard interactivo que compara cinco constructos de psicologia politica
(autoritarismo, dominancia social, estatismo economico, apertura migratoria
y etnocentrismo) entre paises, a partir de la World Values Survey.

## Estructura

```
scripts/01_preparar_datos.R   importacion, limpieza, indices, agregacion
dashboard.qmd                 dashboard Quarto (formato dashboard)
theme-atlas.scss              tema visual del proyecto
data/raw/                     datos crudos WVS (no versionados)
outputs/                      insumos generados para el dashboard
prototipo/                    prototipo HTML de la Fase 1
```
## Dashboard
Dashboard interactivo disponible en https://felipeobregon26.github.io/wvs-ideology-atlas/

## Reproducir

1. Descargar los datos de WVS Wave 7 (formato .sav) desde
   worldvaluessurvey.org, previo registro, y guardarlos en `data/raw/`.
2. Completar en `scripts/01_preparar_datos.R` los codigos de variable de la
   tabla `mapeo_items`, junto con `var_pais`, `var_peso` y `var_ola`,
   verificandolos contra el codebook oficial de la ola utilizada. El script
   se detiene si queda algun codigo sin confirmar.
3. Ejecutar `Rscript scripts/01_preparar_datos.R`.
4. Renderizar con `quarto render dashboard.qmd`.

## Decisiones metodologicas

Los items se reescalan a 0-100 y se invierten cuando es necesario para que
valores altos indiquen siempre mas del constructo. Los indices son medias de
items, exigiendo al menos la mitad de los items respondidos por caso. La
agregacion por pais usa el ponderador muestral oficial. La fiabilidad se
reporta con alfa de Cronbach cuando el indice tiene tres o mas items y con
correlacion inter-item cuando tiene dos. Las correlaciones entre constructos
se calculan a nivel individual, no sobre medias nacionales.

## Stack

R (tidyverse, haven, psych), Quarto dashboard, plotly, DT.
