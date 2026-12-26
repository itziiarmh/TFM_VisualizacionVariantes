# Herramienta para la visualización de variantes genéticas

Diseño de una app de Shiny que, a partir de una única variante genética, permita mostrar un gráfico de pista del gen con información del exón/intrón en el que se sitúa la variante de estudio así como un gráfico *lollipop* (en un intervalo configurable por el usuario) haciendo uso de *gosling.js*. 

La visualización contará con la clasificación de la variante de estudio y de todas las variantes encontradas basándose en ClinVar y, además, se ejecutará VEP para predecir el impacto funcional que tienen las variantes genéticas que se encuentren en el intervalo descrito, centrándose únicamente en el transcrito MANE. 

También será posible añadir filtros en función de la categoría de la clasificación de la variante así como del estatus de revisión determinado por ClinVar y contar con información adicional haciendo uso de los *plugins* de VEP SliceAI y BLOSUM62.

## Funcionalidades principales

* ***Input*:**
  * Es posible cargar un fichero `.vcf` desde la barra lateral desplegable.
  * Introducción manual en formato genómico (`Chr Pos Ref Alt`) o en notación HGVS a nivel de transcrito codificante (por ejemplo, `NM_005228.5:c.2573T>G`).
  * Validación automática de formato y congruencia con el genoma de referencia.
  
* **Ficha resumen de la variante de estudio:** muestra clasificación en ClinVar, estatus de revisión (estrellas), cambio proteico, consecuencia e impacto, *Delta score* de **SpliceAI**, puntuación **BLOSUM62** y **distancia de Grantham**.

* **Visualización con `gosling.js`:**
  * Pista superior con la estructura de exones e intrones según sentido de hebra y numeración de exones del transcrito **MANE**.
  * Gráfico *lollipop* inferior con eje vertical organizado por clasificación en ClinVar, destacando la variante de estudio y las variantes con 3 o 4 estrellas de revisión.
  * *Tooltips* dinámicos ampliables con los *plugins* de VEP (**SpliceAI** y **BLOSUM62**).

* **Filtros dinámicos:** filtrado por número de estrellas en ClinVar, grupos de clasificación y ajuste de la ventana de visualización ($\pm$ pb, por defecto $\pm 75$ pb).

## Estructura del repositorio

* `app.R`: fichero con el código fuente de la herramienta constrída en Shiny.
* `Dockerfile`: archivo con las instrucciones para construir la imagen de la herramienta.
* `renv.lock`: fichero con el entorno (paquetes y versiones) utilizados para el correcto funcionamiento de la herramienta.
* `homo_sapiens_GRCh38.vcf`: fichero VCF de prueba para validar la carga desde la barra lateral.
* `.gitignore` / `.dockerignore`: archivos de configuración.

## Ejecución con Docker

Una vez se haya clonado el repositorio, construir la imagen con 

```bash
docker build -t visualizacion-variantes .
```

**Nota:** La primera construcción puede tardar pues se deben de instalar las dependencias de CRAN y Bioconductor.

Tras ello, ejecutar el contenedor con

```bash
docker run --rm -p 3838:3838 visualizacion-variantes
```

## Ejecución en local

Si se prefiere ejecutar directamente desde R / RStudio (requiere R $\ge$ 4.6.2 y las dependencias de sistema de Bioconductor).

## Ejemplos rápidos de prueba

* **Formato HGVS (transcrito codificante):**
  * `NM_005228.5:c.2573T>G` (gen *EGFR*, p.Leu858Arg).
  * `NM_000546.6:c.473G>A` (gen *TP53*).
* **Formato genómico:**
  * `7 55191822 T G`
  * `1 173903934 G A`
* **Archivo VCF:** desplegar la barra lateral y cargar el fichero `homo_sapiens_GRCh38.vcf` del repositorio.

## Importante

* Como se hacen consultas a APIs externas es necesario tener conexión a internet.
* Se trabaja sobre el genoma de referencia **hg38**.
