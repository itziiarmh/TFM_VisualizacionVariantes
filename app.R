#### Librerías ####
library(shiny)
library(httr)
library(jsonlite)
library(xml2)
library(VariantAnnotation)
library(shiny.gosling)
library(dplyr)
library(bslib)
library(shinyWidgets)
#### Librerías ####

#### Definición de los visuales en JavaScript ####
# Ejemplos varios de cosas que se pueden hacer en R
# https://github.com/Appsilon/shiny.gosling/tree/main/inst/examples

# Guía de ejemplos de gosling: https://gosling-lang.org/examples/


#### Definición de los visuales en JavaScript ####

#### UI ####
ui <- page_sidebar(
    
    title = "Visualización de variantes genéticas",
    
    #### Sidebar ####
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
    #### Sidebar ####
    
    page_fillable( # Zona prinicipal
      layout_columns(
        #### Card variante ####
        card( # Introducir la variante de estudio
          textInput(
            inputId = "varianteEstudio",
            label = "Introduce tu variante de estudio",
            width = "100%",
            placeholder = "Formato Cromosoma Posición Referencia Alternativa"
          ),
          value_box( # Información relativa a la variante de estudio
            title = "Información relativa a la variante de estudio",
            value = renderText(infoValueBox())
          ),
          tableOutput(
            outputId = "pruebas"
          )
        ),
        #### Card variante ####
        #### Card filtros ####
        card( # Aquí todos los filtros
          card_header("Filtros"),
          
          ##### Tags #####
          # Voy a usar aquí bastante tags para ir personalizando: 
          # https://shiny.posit.co/r/articles/build/tag-glossary/ + Gemini
          tags$head(
            tags$style(HTML("
            /* Para centrar los prettyCheckBoxGroup de SpaceAI y BLOSUM62 */
              #selectPlugin .shiny-options-group {
                display: flex;
                justify-content: space-evenly;
                align-items: center;
                width: 100%;
              }
              
            /* Separar el label de las opciones */
              #selectPlugin .control-label {
                margin-bottom: 18px;
              }
            
            /* Quitar el cuadrado del fondo de las estrellas y el borde: */
              #starClinVar .btn {
                background-color: transparent;
                border: none;
                box-shadow: none;
                color: #C1CDCD;
              }
            
            /* Que cuando se activen sí sean amarillas: */
              #starClinVar .btn.active,
              #starClinVar .btn:hover,
              #starClinVar .btn-check:checked + .btn {
                background-color: transparent;
                border: none;
                box-shadow: none;
                color: #FFD700;
              }
            
            /* Que sean más grandes y rellenas por dentro */
              #starClinVar .btn i {
                font-size: 1em;
                font-weight: 900;
              }
            
            /* Quitar el cuadrado del fondo de la clasificación y el borde: */
              #selectClasificacion .btn {
                background-color: transparent;
                border: none;
                box-shadow: none;
                color: #C1CDCD;
              }
            
            /* Que cuando se activen sí queden en color azul claro y rellenas: */
              #selectClasificacion .btn.active,
              #selectClasificacion .btn:hover,
              #selectClasificacion .btn-check:checked + .btn {
                background-color: transparent;
                border: none;
                box-shadow: none;
                color: #000000;
              }
            
            /* Que sean más pequeñas las letras */
              #selectClasificacion .btn {
                font-size: 0.8em;
              }
            
            /* Separar el label de las opciones */
              #selectClasificacion .btn-group-container-sw {
                margin-top: 20px;
              }
              
            "))
          ),
          ##### Tags #####
          
          fluidRow(
            # Estrellas de ClinVar: Mi idea es utilizar checkboxGroupInput pero
            # usando forma de estrella en vez de caja y que sean amarillas al pulsar.
            # He visto el cambio de color en las cajas en 
            # https://stackoverflow.com/questions/62460722/r-shiny-change-colour-of-individual-check-boxes-in-checkboxgroupinput
            # si utilizo shinyWidget y personalizo la forma con CSS, tendré estrellas
            
            checkboxGroupButtons(
              inputId = "starClinVar",
              label = "Estrellas en ClinVar:",
              justified = TRUE,
              individual = TRUE,
              width = "50%",
              choiceNames = list(
                icon("circle"), icon("star"), icon("star"), 
                icon("star"), icon("star")
              ),
              choiceValues = 0:4,
              selected = 0:4
            ),
            prettyCheckboxGroup(
              inputId = "selectPlugin",
              label = "Incluir anotaciones mediante el plugin de VEP:",
              choiceNames = c("Splice AI", "BLOSUM62"),
              choiceValues = c("SpliceAI=2", "Blosum62=1"),
              shape = "round",
              fill = TRUE,
              status = "success",
              width = "50%",
              inline = TRUE
            )
          ),
          br(),
          
          checkboxGroupButtons(
            inputId = "selectClasificacion",
            label = "Clasificación:",
            justified = TRUE,
            individual = TRUE,
            width = "100%",
            choiceNames = c(
              "Variante patogénica", "Variante probablemente patogénica", 
              "Variante de significado clínico desconocido",
              "Variante probablemente benigna", "Variante benigna"
            ),
            choiceValues = c(
              "Pathogenic", "Likely pathogenic", "Uncertain significance",
              "Likely benign", "Benign"
            ),
            selected = c(
              "Pathogenic", "Likely pathogenic", "Uncertain significance",
              "Likely benign", "Benign"
            )
          )
        ),
        col_widths = c(4, 8),
        max_height = "400px"
      ),
      #### Card filtros ####
      #### Card gráfico ####
      card( # Aquí el gráfico lollipop
        goslingOutput(
          outputId = "graficoLollipop"
        )
      )
      #### Card gráfico ####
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
  
  # Rellenar textInput en caso de que se elija mediante VCF crudo
  observeEvent(
    input$varianteVCFSelect,
    updateTextInput(
      inputId = "varianteEstudio",
      value = input$varianteVCFSelect
    )
  )
  #### Zona sidebar ####
  
  # Hay que verificar que el la variante de input tiene sentido:
  varianteInputValida <- reactive({
    
  })
  
  #### APIs ####
  # La cosa es que tú primero buscas con eSearch el ID de las variantes que hay  
  # en el intervalo de interés y después pasas a usar eSummary para la  
  # clasificación de la patogeneidad:
  
  IDs_eSearch <- reactive({
    req(input$varianteEstudio)
    
    varianteEstudio <- input$varianteEstudio %>% 
      stringr::str_split(
        pattern = " "
      )
    
    esearch <- POST(
      url = paste0(
        "http://eutils.ncbi.nlm.nih.gov/entrez/eutils/esearch.fcgi?db=clinvar&",
        "term=",
        varianteEstudio[[1]][1],
        "[chr]+AND+",
        varianteEstudio[[1]][2] %>% as.numeric() - 300, ":",
        varianteEstudio[[1]][2] %>% as.numeric() + 300,
        "[chrpos]&retmode=json"
      ),
      content_type("application/json"), 
      accept("application/json")
    ) %>% httr::content() %>% toJSON() %>% fromJSON()
    
    esearch$esearchresult$idlist %>% as.vector()
    
  })
  output$pruebas <- renderTable(VEP_VarianteInput())
  eSummary <- reactive({
    req(IDs_eSearch(), input$starClinVar, input$selectClasificacion)
    
    esummary <- POST(
      url = paste0(
        "http://eutils.ncbi.nlm.nih.gov/entrez/eutils/esummary.fcgi?db=clinvar&",
        "id=",
        IDs_eSearch() %>% paste0(collapse = ","),
        "&retmode=json"
      ),
      content_type("application/json"), 
      accept("application/json")
    ) %>% httr::content() %>% toJSON() %>% fromJSON()
    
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
    
    bind_rows(lapply(esummary$result[IDs_eSearch()], function(variante) {
      data.frame(
        ID = variante$uid,
        Titulo = variante$title,
        Clasificacion = paste(
          variante$germline_classification$description, collapse = ", "
        ),
        ReviewStatus = paste(
          variante$germline_classification$review_status, collapse = ", "
        ),
        Chr = variante$chr_sort,
        chrPos = variante$location_sort,
        molecularConsequence = paste(
          variante$molecular_consequence_list, collapse = ", "
        )
      )
    })) %>% 
      merge(
        dicc_RS_GS
      ) %>% 
      dplyr::filter(
        GoldStartN %in% input$starClinVar
      ) %>% 
      dplyr::filter(
        Clasificacion %in% input$selectClasificacion
      )
  })
  
  VEP_VarianteInput <- reactive({
    req(input$varianteEstudio)
    # https://rest.ensembl.org/documentation/info/vep_region_post
    
    if(!is.null(input$selectPlugin)) {
      url <- paste0(
        "https://rest.ensembl.org/vep/human/region?mane=1&",
        paste0(input$selectPlugin, collapse = "&")
      )
    } else {
      url <- "https://rest.ensembl.org/vep/human/region?mane=1"
    }
    
    VEP <- POST(
      url = url,
      content_type("application/json"), 
      accept("application/json"), 
      body = paste0('{ "variants" : ["', input$varianteEstudio, '"] }') 
    )
    
    VEP <- data.frame(t(sapply(content(VEP),c)))
    
    VEP <- unlist(VEP$transcript_consequences$transcript_consequences)
    
    data.frame(
      protein_start = as.vector(VEP)[which(names(VEP) == "protein_start")],
      amino_acids = as.vector(VEP)[which(names(VEP) == "amino_acids")],
      consequence_terms1 = as.vector(VEP)[
        which(names(VEP) == "consequence_terms1")
      ],
      consequence_terms2 = as.vector(VEP)[
        which(names(VEP) == "consequence_terms2")
      ]
    )
    
  })
  
  VEP <- reactive({
    req(eSummary())
    # VOY POR AQUÍ!!!
    if(!is.null(input$selectPlugin)) {
      url <- paste0(
        "https://rest.ensembl.org/vep/human/hgvs?mane=1&",
        paste0(input$selectPlugin, collapse = "&")
      )
    } else {
      url <- "https://rest.ensembl.org/vep/human/region?mane=1"
    }
    
    VEP <- POST(
      url = "https://rest.ensembl.org/vep/human/hgvs?mane=1",
      content_type("application/json"), 
      accept("application/json"), 
      body = paste0(
        '{ "hgvs_notations" : ["', 
          eSummary()$Titulo %>% paste0(collapse = "', '"), 
        '"] }'
      ) 
    )
    
    VEP <- data.frame(t(sapply(content(VEP),c)))
    
    VEP <- unlist(VEP$transcript_consequences$transcript_consequences)
    
    data.frame(
      protein_start = as.vector(VEP)[which(names(VEP) == "protein_start")],
      amino_acids = as.vector(VEP)[which(names(VEP) == "amino_acids")],
      consequence_terms1 = as.vector(VEP)[
        which(names(VEP) == "consequence_terms1")
      ],
      consequence_terms2 = as.vector(VEP)[
        which(names(VEP) == "consequence_terms2")
      ]
    )
    
  })
  #### APIs ####
  
  #### Montar el gráfico ####
  output$graficoLollipop <- renderGosling({
    
  })
  #### Montar el gráfico ####
}
#### Server ####

# Run the application 
shinyApp(ui = ui, server = server)
