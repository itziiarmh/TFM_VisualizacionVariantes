#### Librerías ####
library(shiny)
library(httr)
library(jsonlite)
library(xml2)
library(VariantAnnotation)
library(shiny.gosling)
library(dplyr)
library(bslib)
#### Librerías ####

#### Definición de los visuales en JavaScript ####
# Ejemplos varios de cosas que se pueden hacer en R
# https://github.com/Appsilon/shiny.gosling/tree/main/inst/examples

# Guía de ejemplos de gosling: https://gosling-lang.org/examples/


#### Definición de los visuales en JavaScript ####

#### UI ####
ui <- page_sidebar(
    
    title = "Visualización de variantes genéticas",

    sidebar = sidebar( # Carga del fichero VCF en crudo y selección de las posibles variantes encontradas
      fileInput(
        inputId = "VCFCrudo",
        label = "Selecciona el fichero VCF con las variantes encontradas",
        accept = ".vcf",
        width = "100%",
        buttonLabel = "Buscar...",
        placeholder = "Ningún archivo seleccionado"
      ),
      selectInput(
        inputId = "varianteVCFSelect",
        label = "Elige entre las variantes halladas en el fichero VCF subido:",
        choices = NULL,
        width = "100%",
        size = 30,
        selectize = FALSE
      ),
      width = 550,
      open = "closed",
      # Me gustaría añadir un texto diciendo que en el depslegable se puede 
      # subir el fichero VCF debajo del símbolo >
    ),
    page_fillable( # Zona prinicipal
      layout_columns(
        card( # Introducir la variante de estudio
          textInput(
            inputId = "varianteEstudio",
            label = "Introduce tu variante de estudio",
            width = "100%",
            placeholder = "Formato Cromosoma Posición Referencia Alternativa"
          ),
          card( # Aquí todos los filtros
            
          ),
          col_width = c(4, 8)
        )
      ),
      card( # Aquí el gráfico lollipop
        
      )
    )
)
#### UI ####

#### Server ####
server <- function(input, output) {
  #### Zona sidebar ####
  variantesVCFCrudo <- reactive({
    req(input$VCFCrudo)
    
    vcf <- readVcf(
      file = input$VCFCrudo$datapath,
      genome = "hg38"
    ) # Fichero en crudo
    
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
    paste0(
      cromosoma, " ", inicio, " ", ID, " ", referencia, " ", alternativa
    )
    
  })
  
  observeEvent(
    input$VCFCrudo,
    updateSelectInput(
      inputId = "varianteVCFSelect",
      choices = variantesVCFCrudo()
    )
  )
  #### Zona sidebar ####
}
#### Server ####

# Run the application 
shinyApp(ui = ui, server = server)
