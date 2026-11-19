# Script para hacer pruebas antes de la integración en la app de Shiny

library(dplyr)

#### Leer una variante ####
# ¿Dónde descargar ficheros VCF de prueba? Esto es del todo cierto pero bueno
# https://jun2026.archive.ensembl.org/Homo_sapiens/Tools/DataSlicer

# BiocManager::install("VariantAnnotation")
library("VariantAnnotation")

vcf <- readVcf(
  file = "./homo_sapiens_GRCh38.vcf",
  genome = "hg38"
) # Fichero en crudo

# Qué variante es la dada la tengo que configurar usando la info del VCF crudo:
# El formato esperado es: "cromosoma inicio id referencia alternativa"

# Cromosoma de VCF - 
  # Tengo que repetir el número de veces de lengths el valor de Values: 
cromosoma <- rep(
  seqnames(rowRanges(vcf))@values, 
  times = seqnames(rowRanges(vcf))@lengths
) %>% as.character()

# Inicio:
inicio <- ranges(rowRanges(vcf))@start

# ID: 
ID <- ranges(rowRanges(vcf))@NAMES
# Si alguno está vacío le ponemos un punto:
ID[is.na(ID)] <- "."

# Referencia - El aminoácido que debería haber:
referencia <- ref(vcf) %>% as.character()

# Alternativa - El aminoácido que realmente hay:
alternativa <- alt(vcf) %>% unlist() %>% as.character()

# Luego:
variante <- paste0(
  cromosoma, " ", inicio, " ", ID, " ", referencia, " ", alternativa
)

# Es decir, tengo 173 variantes. La duda es, en la app los ficheros VCF van a 
# contener varias varaintes y en función de la que elijas muestras el lollipop
# o se va a dar directamente ese texto de variante y con eso hacer la búsqueda 
# en VEP? Yo creo que sería guay tener las dos opciones, leer un VCF crudo y 
# seleccionar y navegar por las variantes detectadas o introducir sólo una,
# propongo una carta abatible con las dos opciones, aunque la principal sea la
# segunda

# Para continuar probando, elijamos por ejemplo la primera únicamente
varianteEstudio <- variante[1]

# Buscar esa variante y las de su entorno (+-20pb aunque tiene que ser movible)
# en ClinVar para determinar la clasificación con una API:
# He sacado la info de construirlo en https://www.ncbi.nlm.nih.gov/clinvar/docs/ftp_primer/, 
# https://eutilities.github.io/site/Quick_Start/eu_quick/ + IA!!!!

# La cosa es que tú primero buscas con eSearch el ID de las variantes que hay en 
# el intervalo de interés y después pasas a usar eSummary para la clasificación 
# de la patogeneidad:

esearch <- POST(
  url = paste0(
    "http://eutils.ncbi.nlm.nih.gov/entrez/eutils/esearch.fcgi?db=clinvar&",
    "term=",
    (varianteEstudio %>% stringr::str_split(pattern = " "))[[1]][1], # El Cromosoma
    "[chr]+AND+", # Indicas que lo que lleva delante es el cromosma y ahora pones el intervalo de las posiciones
    (varianteEstudio %>% stringr::str_split(pattern = " "))[[1]][2] %>% as.numeric() - 20, ":",
    (varianteEstudio %>% stringr::str_split(pattern = " "))[[1]][2] %>% as.numeric() + 20,
    "[chrpos]&retmode=json"
  ),
  content_type("application/json"), 
  accept("application/json")
) %>% httr::content() %>% toJSON() %>% fromJSON()

IDsInteres <- esearch$esearchresult$idlist %>% as.vector()

# Para evitar que haya errores, aunque el objetivo es que el intervalo sea movible,
# empezará siempre en +-20pb cuando en ese intervalo haya alguna varainte, si
# estuviera vacío crecerá de 10 en 10 bases para cada lado hasta encontrar 
# alguna:

amplitudMinima <- 20
IDsInteres <- NULL

while (is.null(IDsInteres)) {
  esearch <- POST(
    url = paste0(
      "http://eutils.ncbi.nlm.nih.gov/entrez/eutils/esearch.fcgi?db=clinvar&",
      "term=",
      (varianteEstudio %>% stringr::str_split(pattern = " "))[[1]][1],
      "[chr]+AND+", 
      (varianteEstudio %>% stringr::str_split(pattern = " "))[[1]][2] %>% as.numeric() - amplitudMinima, ":",
      (varianteEstudio %>% stringr::str_split(pattern = " "))[[1]][2] %>% as.numeric() + amplitudMinima,
      "[chrpos]&retmax=100&retmode=json" # para que coja más de 20 que es lo que saca por defecto como máximo retmax=x con x el número que quieras
    ),
    content_type("application/json"), 
    accept("application/json")
  ) %>% content() %>% toJSON() %>% fromJSON()
  
  IDsInteres <- esearch$esearchresult$idlist %>% as.vector()
  
  if (is.null(IDsInteres)) amplitudMinima <- amplitudMinima + 10
  
}

# La info de los parámetros posibles en https://eutilities.github.io/site/Reference_Guide/a_reference/

# Entonces ya tengo los IDs de las variantes, ahora la info con eSummary:
esummary <- POST(
  url = paste0(
    "http://eutils.ncbi.nlm.nih.gov/entrez/eutils/esummary.fcgi?db=clinvar&",
    "id=",
    IDsInteres %>% paste0(collapse = ","), # Los UIDs separados por comas
    "&retmode=json"
  ),
  content_type("application/json"), 
  accept("application/json")
) %>% httr::content() %>% toJSON() %>% fromJSON()


# Una tabla con la info de todas neecsaria para la app:
bind_rows(lapply(esummary$result[IDsInteres], function(variante) {
  data.frame(
    ID = variante$uid,
    Titulo = variante$title,
    Clasificacion = paste(variante$germline_classification$description, collapse = ", "),
    StatusRevision = paste(variante$germline_classification$review_status, collapse = ", ")
  )
})) %>% View()

# El diccionario entre el número de estrellas y el review status de Germline classification and oncogenicity:
# Info extraída de: https://ncbi.leemina.moe/clinvar/docs/review_status/

dicc_RS_GS <- data.frame(
  GoldStart = c(
    "Cuatro", "Tres", "Dos", "Una", "Una", "Ninguna", "Ninguna", "Ninguna"
  ),
  GoldStartN = c(4, 3, 2, 1, 1, 0, 0, 0),
  ReviewStatus = c(
    "practice guideline", "reviewed by expert panel", 
    "criteria provided, multiple submitters, no conflicts",
    "criteria provided, conflicting classifications",
    "criteria provided, single submitter", "no assertion criteria provided",
    "no classification provided", "no classification for the individual variant"
  )
)

bind_rows(lapply(esummary$result[IDsInteres], function(variante) {
  data.frame(
    ID = variante$uid,
    Titulo = variante$title,
    Clasificacion = paste(variante$germline_classification$description, collapse = ", "),
    ReviewStatus = paste(variante$germline_classification$review_status, collapse = ", ")
  )
})) %>% 
  merge(
    dicc_RS_GS
  ) %>% View()

# Ahora el objetivo es pasar este fichero en crudo por VEP para hacer las 
# anotaciones. Sólo el transcrito MANE

# Hacemos la llamda a la API de VEP, aka leemos el JSON resultante en una URL 
# combinando la info de qué variante es. Extracción basada en el ejemplo de
# https://rest.ensembl.org/documentation/info/vep_region_post

library(httr)
library(jsonlite)
library(xml2)

server <- "https://rest.ensembl.org" 
ext <- "/vep/human/region?mane=1" # Añadimos ?mane=1 porque sólo el transcrito MANE, 
r <- POST(
  url = paste0(server, ext), # He sustituído paste por parte0 porque ponía sep = "" que es exactamenete el predeterminado en paste0, no?
  content_type("application/json"), 
  accept("application/json"), 
  body = paste0('{ "variants" : ["', varianteEstudio, '"] }') # Ponía . . . después de varianteEstudio pero creo que no hace falta
)

stop_for_status(r) # Esto es para ver si da fallos la API, la traducción en R

# head(fromJSON(toJSON(content(r))))
# head(data.frame(t(sapply(content(r),c))))

vep <- data.frame(t(sapply(content(r),c)))

# Si queremos extraer de VEP la posición de la proteína y el cambio de 
# aminoácido:
vep$transcript_consequences$transcript_consequences %>% unlist() %>% names() %>% unique()

data.frame(
  protein_start = as.vector(unlist(vep$transcript_consequences$transcript_consequences))[
    which(names(vep$transcript_consequences$transcript_consequences %>% unlist()) == "protein_start")
  ],
  amino_acids = as.vector(unlist(vep$transcript_consequences$transcript_consequences))[
    which(names(vep$transcript_consequences$transcript_consequences %>% unlist()) == "amino_acids")
  ],
  consequence_terms1 = as.vector(unlist(vep$transcript_consequences$transcript_consequences))[
    which(names(vep$transcript_consequences$transcript_consequences %>% unlist()) == "consequence_terms1")
  ],
  consequence_terms2 = as.vector(unlist(vep$transcript_consequences$transcript_consequences))[
    which(names(vep$transcript_consequences$transcript_consequences %>% unlist()) == "consequence_terms2")
  ]
)

#### Gene track ####
# https://appsilon.github.io/shiny.gosling/articles/GRanges.html