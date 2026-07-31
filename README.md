# Reprovisión — Tablero del Establo Sausalito

Aplicación Shiny que convierte los datos normalizados del hato (salida del
pipeline DairyPlan) en un tablero de gestión para el productor: indicadores
productivos, reproductivos, de calidad de leche, evolución mensual y
comparación con la cuenca lechera.

App en línea: <https://fredtorres.shinyapps.io/sausalito3/>

```
software/
├── app.R                     ← aplicación completa (UI + servidor)
├── Output/normalized/        ← datos de entrada (CSV)
│   ├── vacas_maestro.csv         una fila por vaca adulta
│   ├── recria_maestro.csv        una fila por vaquillona
│   ├── metricas_mensuales.csv    serie mensual del establo
│   ├── kpis_hato.csv             indicadores agregados
│   └── tc_por_servicio.csv       tasa de concepción por nº de servicio
├── Output/normalized_bkp_mayo2025/   ← corte anterior, para comparar
└── www/                      ← hoja de estilos, logotipo e iconografía
```

## Módulos

**Inicio** — cinco indicadores de cabecera (vacas en ordeño, recría, DEL,
producción promedio, lactaciones), panel de alertas accionables y tres
gráficos de contexto: tendencia de producción, distribución de lactaciones y
composición del hato.

**Productivo** — indicadores de producción del mes con anillos de composición
(ordeño vs. seca, lactaciones, hato total), cada uno con su total al centro, y
una tabla de interpretación técnica que explica cada valor y su rango de
referencia.

**Calidad de leche** — lectura de la muestra del mes (grasa, proteína, células
somáticas) acompañada de una nota que traduce el resultado a lenguaje llano.

**Reproductivo** — diez indicadores en dos filas (preñez, tasa de celo, tasa
de concepción, tasa de preñez, metritis, días al primer servicio, días
abiertos, días secos, gestantes, vacías), desglose del estado reproductivo del
hato global, de las vacas en ordeño y de las secas, y su tabla de
interpretación técnica.

**Mensual** — evolución de junio 2025 a junio 2026: producción total, promedio
diario por vaca, composición del hato y días en lactación, más una tabla de
seguimiento mes a mes con semáforo por indicador.

**Comparativo** — posición del establo frente al promedio de la Cuenca Lechera
Lima Norte, en gráfico de puntos por grupo de indicador y en tabla detallada.

## Ejecución local

```r
install.packages(c("shiny","bslib","bsicons","ggplot2","dplyr",
                   "readr","DT","scales","tidyr"))
shiny::runApp()          # desde la carpeta software/
```

Los CSV se leen al iniciar desde `Output/normalized/`; para actualizar el
tablero basta con reemplazarlos por un corte más reciente y reiniciar la app.
Si falta un fichero, el módulo que depende de él se omite sin detener la
aplicación.

## Notas

* El período mostrado (junio 2026) y el de comparación (mayo 2026) están
  fijados en la interfaz; los filtros de año y mes existen y quedan operativos
  en el módulo mensual.
* Los valores de calidad de leche y los promedios de la cuenca provienen de
  reportes externos y se mantienen en el código, no en los CSV.
* La interfaz está en español y diseñada para lectura en pantalla ancha y en
  móvil.
