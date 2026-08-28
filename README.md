<div align="center">

# Reprovisión

### Inteligencia visual para la gestión de hatos lecheros

<p>
  Aplicación web que transforma registros normalizados del hato en información<br>
  clara, integrada y útil para la toma de decisiones.
</p>

<p>
  <a href="https://fredtorres.shinyapps.io/estrella1/">
    <img src="https://img.shields.io/badge/ABRIR%20APLICACIÓN-2E7D32?style=for-the-badge&amp;logo=r&amp;logoColor=white" alt="Abrir Reprovisión">
  </a>
</p>

<p>
  <img src="https://img.shields.io/badge/R-Shiny-276DC3?style=flat-square&amp;logo=r&amp;logoColor=white" alt="R Shiny">
  <img src="https://img.shields.io/badge/Aplicación-en%20línea-2E7D32?style=flat-square" alt="Aplicación en línea">
  <img src="https://img.shields.io/badge/Enfoque-ganadería%20lechera-795548?style=flat-square" alt="Ganadería lechera">
</p>

</div>

---

## Descripción

**Reprovisión** es una aplicación desarrollada en **R Shiny** que convierte los registros normalizados de un hato lechero en un tablero interactivo de gestión. Integra información productiva, reproductiva y de calidad de leche para facilitar el seguimiento del desempeño y apoyar decisiones basadas en datos.

La herramienta está orientada especialmente a sistemas lecheros con disponibilidad limitada de instrumentación digital, donde los datos suelen encontrarse dispersos en distintas fuentes o formatos.

<div align="center">

| Área de análisis | Información presentada |
|:--|:--|
| **Producción** | Indicadores productivos y desempeño general del hato |
| **Reproducción** | Indicadores reproductivos para el seguimiento técnico |
| **Calidad de leche** | Parámetros relacionados con la composición y calidad de la leche |
| **Evolución temporal** | Tendencias y cambios mensuales de los principales indicadores |
| **Comparación externa** | Contraste del desempeño con valores de referencia de la cuenca lechera |

</div>

## Objetivo

Convertir registros fragmentados del hato en inteligencia visual accesible, permitiendo al productor y al equipo técnico:

- monitorear el desempeño del sistema productivo;
- identificar tendencias y posibles áreas de mejora;
- comparar resultados entre periodos;
- contextualizar los indicadores respecto de la cuenca lechera; y
- sustentar decisiones de gestión con información integrada.

## Acceso a la aplicación

Esta versión (**V6**) corresponde al establo **LA ESTRELLA DE DON MANUEL**:

<div align="center">

### [fredtorres.shinyapps.io/estrella1](https://fredtorres.shinyapps.io/estrella1/)

<sub>La disponibilidad puede depender del servicio de alojamiento de shinyapps.io.</sub>

</div>

El despliegue del establo Sausalito (V5) sigue disponible en
[fredtorres.shinyapps.io/sausalito3](https://fredtorres.shinyapps.io/sausalito3/).

## Pipeline de datos (V6)

La aplicación se alimenta directamente de la carpeta `Datos/` (hermana de
`software/`), que contiene:

- **`Maestro.xlsx`** — maestro SOPL del establo (base principal): hoja
  `Maestro` (registro por vaca), `Histórico` (controles lecheros y calidad)
  e `Informe Resumen` (indicadores A–R y comparativo con la cuenca).
- **Reportes DairyPlan** (complemento): producción de leche, vacas secas,
  gestantes, inseminadas, mastitis, registros del rebaño por categoría,
  revisiones veterinarias, vaquillas y test de preñez.

Para regenerar las tablas normalizadas que consume `app.R`:

```bash
cd software
Rscript pipeline/run.R                                   # usa ../Datos
REPRO_DATA_DIR="/otra/carpeta" Rscript pipeline/run.R    # otra carpeta de datos
REPRO_OUT_DIR="/salida/alterna"  Rscript pipeline/run.R  # sin tocar Output/normalized
```

El pipeline (`pipeline/`: `config.R`, `utils.R`, `extract.R`, `transform.R`,
`validate.R`, `run.R`) autodetecta la fecha de referencia del reporte
DairyPlan, valida las salidas y respalda la versión anterior antes de
escribir en `Output/normalized/`:

| Archivo | Contenido |
|:--|:--|
| `vacas_maestro.csv` | Tabla maestra de vacas adultas (ordeño + secas) |
| `recria_maestro.csv` | Recría completa por categoría, con estado reproductivo |
| `kpis_hato.csv` | Indicadores del hato (productivos, reproductivos y sanitarios) |
| `metricas_mensuales.csv` | Histórico mensual + proyección de partos y secados |
| `tc_por_servicio.csv` | Distribución del servicio concepcional |
| `calidad_leche.csv` | Controles de calidad (grasa, proteína, CSS) |
| `comparativo.csv` | Establo vs. cuenca (Informe Resumen SOPL) |
| `historico_sopl.csv` | Ventana móvil de 13 meses de indicadores A–R |
| `meta.csv` | Fechas de referencia, informe y trazabilidad |

Los reportes mensuales nuevos solo requieren reemplazar los archivos de
`Datos/` (los patrones de nombre toleran el cambio de mes) y volver a
ejecutar `Rscript pipeline/run.R`.

### Un mismo código para cualquier establo

La V6 no tiene ningún establo escrito en el código:

- **Identidad de la finca** (nombre, código, localidad, propietario) se lee del
  maestro y viaja al tablero en `meta.csv`; los títulos, el panel lateral y el
  comparativo la toman de ahí.
- **Nombres de archivo**: los patrones se evalúan sobre el nombre normalizado
  (mayúsculas, sin acentos), de modo que sirven tanto para
  `VACAS SECAS - Sausalito Julio 2026.xlsx` como para
  `VACAS SECAS - LA ESTRELLA -.xlsx`.
- **Reportes de producción**: se distinguen por su estructura, no por su
  nombre, porque un establo publica dos y otro solo uno.
- **Reportes opcionales**: cuando el establo publica listas explícitas
  (*vacas a secar*, *próximas al parto*, *vaquillas próximas al parto*,
  *vacas problema*, *test de preñez*), el pipeline las usa como fuente de
  verdad; si no existen, deriva esos estados de las fechas de gestación.
- **Serie histórica**: la semilla es por establo
  (`pipeline/data/historico_seed_<código>.csv`), para que nunca se mezclen las
  series publicadas de dos fincas. Los meses sin dato quedan vacíos y los
  gráficos lo indican en su nota al pie.

## Flujo conceptual

<div align="center">

<table>
  <tr>
    <td align="center"><strong>1. Registros</strong><br><sub>Datos fragmentados del hato</sub></td>
    <td align="center">➜</td>
    <td align="center"><strong>2. Normalización</strong><br><sub>Estructuración y armonización</sub></td>
    <td align="center">➜</td>
    <td align="center"><strong>3. Visualización</strong><br><sub>Indicadores y tendencias</sub></td>
    <td align="center">➜</td>
    <td align="center"><strong>4. Gestión</strong><br><sub>Decisiones basadas en datos</sub></td>
  </tr>
</table>

</div>

## Publicación asociada

> **From Fragmented Herd Records to Visual Dairy Intelligence: A Low-Instrumentation Framework for Multidimensional Performance Analysis**

**Autores:** Fred Torres-Cruz¹˒², Eduardo Fuentes Navarro¹, Alma Betsabé Cayetano Manzo¹, Diego Villavicencio Huamán³, José Almeyda Matías³, Javier Ñaupari Vásquez¹, Carlos Alfredo Gómez Bravo¹ y Ben Aernouts².

<table>
  <tr>
    <td><strong>1</strong></td>
    <td>Universidad Nacional Agraria La Molina, Lima 15024, Perú</td>
  </tr>
  <tr>
    <td><strong>2</strong></td>
    <td>Department of Biosystems, KU Leuven, Geel Campus, Kleinhoefstraat 4, 2440 Geel, Bélgica</td>
  </tr>
  <tr>
    <td><strong>3</strong></td>
    <td>Servicio Oficial de Productividad Lechera (SOPL), Universidad Nacional Agraria La Molina, Lima, Perú</td>
  </tr>
</table>

**Autor de correspondencia:** Fred Torres-Cruz  
**Correo electrónico:** [fred.torrescruz@kuleuven.be](mailto:fred.torrescruz@kuleuven.be)

## Citación recomendada

Si utiliza Reprovisión en una investigación, publicación, informe técnico, presentación o actividad académica, cite el trabajo asociado:

```text
Torres-Cruz, F., Fuentes Navarro, E., Cayetano Manzo, A. B.,
Villavicencio Huamán, D., Almeyda Matías, J., Ñaupari Vásquez, J.,
Gómez Bravo, C. A., & Aernouts, B. From Fragmented Herd Records
to Visual Dairy Intelligence: A Low-Instrumentation Framework for
Multidimensional Performance Analysis.
```

> [!NOTE]
> La referencia deberá actualizarse cuando estén disponibles el año de publicación, la revista, el volumen, las páginas y el DOI.

## Instituciones participantes

<div align="center">

**Universidad Nacional Agraria La Molina** · **Servicio Oficial de Productividad Lechera** · **KU Leuven**

</div>

## Contacto

Para consultas académicas o técnicas relacionadas con el proyecto:

**Fred Torres-Cruz**  
[fred.torrescruz@kuleuven.be](mailto:fred.torrescruz@kuleuven.be)

---

<div align="center">
  <sub>Reprovisión · Datos del hato convertidos en información para la gestión lechera</sub>
</div>
