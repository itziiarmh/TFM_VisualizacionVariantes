#### Librerías ####
library(shiny)
library(httr)
library(jsonlite)
library(VariantAnnotation)
library(shiny.gosling)
library(dplyr)
library(bslib)
library(shinyWidgets)
library(shinyvalidate)
library(grantham)
#### Librerías ####

#### Definición de los visuales en JavaScript ####
# Ejemplos varios de cosas que se pueden hacer en R
# https://github.com/Appsilon/shiny.gosling/tree/main/inst/examples

# Guía de ejemplos de gosling: https://gosling-lang.org/examples/
#### Definición de los visuales en JavaScript ####

#### Variables globales ####
# Basado en la clasificación que se toma para aisgnar los colores en SpadaHC
diccionarioClasifiacionVariantes <- data.frame(
  term = c(
    "Benign",
    "Benign, other",
    "Benign/Likely benign",
    "Likely benign",
    "Likely benign, other",
    "Benign/Likely benign, risk factor",
    "Uncertain significance",
    "Uncertain significance, risk factor",
    "Uncertain significance/Uncertain risk allele",
    "Likely pathogenic",
    "Pathogenic/Likely pathogenic",
    "Pathogenic/Likely pathogenic, risk factor",
    "Pathogenic",
    "Conflicting interpretations of pathogenicity",
    "Conflicting interpretations of pathogenicity, association, risk factor",
    "Conflicting interpretations of pathogenicity, risk factor",
    "Conflicting interpretations of pathogenicity, other",
    "drug response",
    "drug response, risk factor",
    "risk factor",
    "other",
    "not provided",
    "Conflicting classifications of pathogenicity, association, risk factor",
    "no classification for the single variant",
    "Conflicting classifications of pathogenicity, risk factor",
    "Conflicting classifications of pathogenicity",
    "Conflicting classifications of pathogenicity, other",
    "Pathogenic/Likely pathogenic/Pathogenic, low penetrance/Established risk allele",
    "Conflicting interpretations of pathogenicity, association",
    "Conflicting classifications of pathogenicity, association",
    "Pathogenic/Likely pathogenic, other",
    "Benign/Likely benign, other",
    "Pathogenic/Likely pathogenic, association",
    "Likely benign, drug response",
    "Benign, risk factor",
    "no classifications from unflagged records",
    "Pathogenic/Likely pathogenic/Pathogenic, low penetrance",
    "Pathogenic/Likely pathogenic/Likely pathogenic, low penetrance",
    "Benign, association",
    "Uncertain significance/VUS-high",
    "Variante de estudio sin clasificación" # Esta no está en SpadaHC peor la añado para que no se pierda en el merge
  ),
  key = c(
    "Variante benigna",
    "Variante benigna",
    "Variante probablemente benigna",
    "Variante probablemente benigna",
    "Variante probablemente benigna",
    "Otros",
    "Variante de significado clínico desconocido",
    "Variante de significado clínico desconocido",
    "Variante de significado clínico desconocido",
    "Variante probablemente patogénica",
    "Variante probablemente patogénica",
    "Variante probablemente patogénica",
    "Variante patogénica",
    "Variante con interpretaciones contradictorias",
    "Variante con interpretaciones contradictorias",
    "Variante con interpretaciones contradictorias",
    "Variante con interpretaciones contradictorias",
    "Otros",
    "Otros",
    "Otros",
    "Otros",
    "Otros",
    "Variante con interpretaciones contradictorias",
    "Otros",
    "Variante con interpretaciones contradictorias",
    "Variante con interpretaciones contradictorias",
    "Variante con interpretaciones contradictorias",
    "Variante probablemente patogénica",
    "Variante con interpretaciones contradictorias",
    "Variante con interpretaciones contradictorias",
    "Variante probablemente patogénica",
    "Variante probablemente benigna",
    "Variante probablemente patogénica",
    "Variante probablemente benigna",
    "Variante benigna",
    "Otros",
    "Variante probablemente patogénica",
    "Variante probablemente patogénica",
    "Variante benigna",
    "Variante de significado clínico desconocido",
    "Variante de estudio sin clasificación"
  ),
  altura = c(
    4, 4, 2, 2, 2, 0, 0, 0, 0, -2,
    -2, -2, -4, 0, 0, 0, 0, 0, 0, 0,
    0, 0, 0, 0, 0, 0, 0, -2, 0, 0,
    -2, 2, -2, 2, 4, 0, -2, -2, 4, 0, 0
  ),
  color = c(
    "#A2CD5A", "#A2CD5A", "#CAFF70", "#CAFF70", "#CAFF70", "#CDAF95", 
    "#FFA07A", "#FFA07A", "#FFA07A", "#FF4040",
    "#FF4040", "#FF4040", "#CD2626", "#EE9572", "#EE9572", "#EE9572", 
    "#EE9572", "#CDAF95", "#CDAF95", "#CDAF95",
    "#CDAF95", "#CDAF95", "#EE9572", "#CDAF95", "#EE9572", "#EE9572", 
    "#EE9572", "#FF4040", "#EE9572", "#EE9572",
    "#FF4040", "#CAFF70", "#FF4040", "#CAFF70", "#A2CD5A", "#CDAF95", 
    "#FF4040", "#FF4040", "#A2CD5A", "#FFA07A", "#EED2EE"
  )
)


#### Variables globales ####

#### UI ####
ui <- page_sidebar(
    
    title = "Visualización de variantes genéticas",
    use_gosling(),
    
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
      width = 400,
      open = "closed",
      # Me gustaría añadir un texto diciendo que en el depslegable se puede 
      # subir el fichero VCF debajo del símbolo >
    ),
    #### Sidebar ####
    
    # Zona prinicipal
      layout_columns(
      #### Card variante ####
      card( # Introducir la variante de estudio
        fluidRow(
          searchInput(
            inputId = "varianteEstudio",
            label = "Introduce tu variante de estudio",
            width = "75%",
            placeholder = "Genómico o HGVS a nivel transcrito codificante",
            btnSearch = icon("magnifying-glass")
          ),
          searchInput(
            inputId = "numBases",
            label = "±pb alrededor:",
            inputType = "numeric",
            value = 75,
            width = "25%",
            btnSearch = icon("magnifying-glass-chart")
          )
        ),
        textOutput(
          outputId = "tituloVarEstudio",
          inline = TRUE
        ),
        tableOutput( # Información relativa a la variante de estudio
          outputId = "infoTableVariante"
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
              margin-bottom: 30px;
            }
            
          /* Separar el label de las opciones */
            #starClinVar .btn-group-container-sw {
              margin-top: 15px;
              margin-left: 15px;
            }
          
          /* Quitar el cuadrado del fondo de las estrellas y el borde: */
            #starClinVar .btn {
              background-color: transparent;
              border-color: #C1CDCD;
              box-shadow: none;
              color: #C1CDCD;
            }
          
          /* Que cuando se activen sí sean negras: */
            #starClinVar .btn.active,
            #starClinVar .btn:hover,
            #starClinVar .btn-check:checked + .btn {
              background-color: transparent;
              border-color: #000000;
              box-shadow: none;
              color: #000000;
            }
          
          /* Quitar el cuadrado del fondo de la clasificación y el borde: */
          /* Que sean más pequeñas las letras */
            #selectClasificacion .btn {
              background-color: transparent;
              border: none;
              box-shadow: none;
              color: #C1CDCD;
              font-size: 0.9em;
            }
            
          /* Para centrar las clasificaciones y expandirlas. */
          /* Además, separar el label de las opciones */
            #selectClasificacion .btn-group-container-sw {
              display: flex !important;
              flex-wrap: wrap;
              justify-content: center;
              align-items: center;
              gap: 10px 12px;
              width: 100%;
              margin-top: 20px;
            }
            
          /* Estado activado y hover (texto negro) */
          #selectClasificacion .btn.active,
          #selectClasificacion .btn:hover,
          #selectClasificacion .btn-check:checked + .btn {
            color: #000000;
            box-shadow: none;
          }
            
          /* Refuerzo visual por colores en las variantes */
          /* 1. Variante benigna (#A2CD5A) */
          #selectClasificacion1:checked + label.btn,
          label.btn[for='selectClasificacion1']:hover {
            background-color: rgba(162, 205, 90, 0.35) !important;
          }
          
          /* 2. Variante probablemente benigna (#CAFF70) */
          #selectClasificacion2:checked + label.btn,
          label.btn[for='selectClasificacion2']:hover {
            background-color: rgba(202, 255, 112, 0.35) !important;
          }
          
          /* 3. Variante probablemente patogénica (#FF4040) */
          #selectClasificacion3:checked + label.btn,
          label.btn[for='selectClasificacion3']:hover {
            background-color: rgba(255, 64, 64, 0.35) !important;
          }
          
          /* 4. Variante patogénica (#CD2626) */
          #selectClasificacion4:checked + label.btn,
          label.btn[for='selectClasificacion4']:hover {
            background-color: rgba(205, 38, 38, 0.45) !important;
          }
          
          /* 5. Variante de significado clínico desconocido (#FFA07A) */
          #selectClasificacion5:checked + label.btn,
          label.btn[for='selectClasificacion5']:hover {
            background-color: rgba(255, 160, 122, 0.35) !important;
          }
          
          /* 6. Variante con interpretaciones contradictorias (#EE9572) */
          #selectClasificacion6:checked + label.btn,
          label.btn[for='selectClasificacion6']:hover {
            background-color: rgba(238, 149, 114, 0.45) !important;
          }
          
          /* 7. Otros (#CDAF95) */
          #selectClasificacion7:checked + label.btn,
          label.btn[for='selectClasificacion7']:hover {
            background-color: rgba(205, 175, 149, 0.35) !important;
          }
          
          
          /* Ajustes en la tabla de la info de la variante de estudio */
          /*Letra más pequeña */
          #tituloVarEstudio {
            font-size: 13px;
            font-weight: bold;
          }
          
          /*Letra más pequeña */
          #infoTableVariante table {
            font-size: 11px;
          }
          
          /*Segunda columna en negrita como en el tooltip */
          #infoTableVariante table td:nth-child(2) {
            font-weight: bold; !important;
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
            justified = FALSE,
            individual = FALSE,
            width = "55%",
            size = "lg",
            choiceNames = list(
              "☆☆☆☆", "★☆☆☆", "★★☆☆", "★★★☆", "★★★★"
            ),
            choiceValues = 0:4,
            selected = 0:4
          ),
          checkboxGroupInput(
            inputId = "selectPlugin",
            label = "Incluir anotaciones mediante el plugin de VEP:",
            choiceNames = c("Splice AI", "BLOSUM62"),
            choiceValues = c("SpliceAI", "Blosum62"),
            width = "45%",
            inline = FALSE
          )
        ),
        # br(),
        
        checkboxGroupButtons(
          inputId = "selectClasificacion",
          label = "Clasificación:",
          justified = FALSE,
          individual = TRUE,
          width = "100%",
          choices = c(
            "Variante benigna", "Variante probablemente benigna",
            "Variante probablemente patogénica", "Variante patogénica",
            "Variante de significado clínico desconocido",
            "Variante con interpretaciones contradictorias",
            "Otros"
          ),
          selected = c(
            "Variante benigna", "Variante probablemente benigna",
            "Variante de significado clínico desconocido",
            "Variante con interpretaciones contradictorias",
            "Variante probablemente patogénica", "Variante patogénica", "Otros"
          )
        )
        
      ),
      col_widths = c(5, 7),
      max_height = "400px"
    ),
    #### Card filtros ####
    #### Card gráfico ####
    card( # Aquí el gráfico lollipop
      goslingOutput(
        outputId = "graficoLollipop"
      ),
      width = "100%"
    )
    #### Card gráfico ####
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
    )  |>  as.character()
    
    # Inicio:
    inicio <- ranges(rowRanges(vcf))@start
    
    # Referencia - El aminoácido que debería haber:
    referencia <- ref(vcf)  |>  as.character()
    
    # Alternativa - El aminoácido que realmente hay:
    alternativa <- alt(vcf) |> unlist() |> as.character()
    
    # Luego:
    paste0(
      cromosoma, " ", inicio, " ", referencia, " ", alternativa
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
    updateSearchInput(
      session = getDefaultReactiveDomain(), # LA que viene por defecto en, por ejemplo, updateTextInput()
      inputId = "varianteEstudio",
      value = input$varianteVCFSelect
    )
  )
  #### Zona sidebar ####
  
  # Hay que verificar que el la variante de input tiene sentido:
  iv <- InputValidator$new()

  # Reglas de validación
  # Campo obligatorio:
  iv$add_rule("varianteEstudio", sv_required(message = "Campo obligatorio"))

  # Que sean 4 elementos si genómica o 1 si con el transcrito
  iv$add_rule("varianteEstudio", function(value) {
    partesVariante <- stringr::str_split_1(trimws(value), pattern = "\\s+")
    if (!(length(partesVariante) %in% c(1, 4))) {
      "El formato en el que ha sido introducida la variante no es válido"
    }
  }) # Lo de function lo he cogido de https://rstudio.github.io/shinyvalidate/articles/shinyvalidate.html

  # Que existe en el genoma, para tener la referencia se usa una API a VEP 
  iv$add_rule("varianteEstudio", function(value) {
    if (length(stringr::str_split_1(trimws(value), pattern = "\\s+")) == 4) { # En el caso de input en genómico
      partesVariante <- stringr::str_split_1(trimws(value), pattern = "\\s+")
      
      chr <- paste0("chr", partesVariante[1])
      pos <- partesVariante[2]
      ref <- partesVariante[3]
      
      refAPI <- httr::content(
        httr::GET(
          paste0(
            "https://rest.ensembl.org/sequence/region/human/",
            chr, ":", pos, "..", pos, ":1?content-type=text/plain"
          )
        ), 
        as = "text", 
        encoding = "UTF-8"
      )
      
      if (stringr::str_detect(string = refAPI, pattern = "error")) {
        "El cromosoma o la posición introducida no son congruentes con el genoma de referencia"
      } else {
        if (ref != refAPI) {
          "La posición introducida no corresponde con el nucleótido de referencia"
        }
      }
    }
    
    if (stringr::str_detect(value, pattern = "c.")) { # En el caso de que es con el transcrito
      # browser() # Inspirado en VEP()
      response <- httr::content(
        httr::GET(
          paste0(
            "https://rest.ensembl.org/vep/human/hgvs/",
            URLencode(value, reserved = TRUE)
          ), 
          as = "text", 
          encoding = "UTF-8"
        )
      )
      
      if (!is.null(response$error)) {
        paste0(
          "La variante de estudio no es válida → ", response$error
        )
      }
      
    }
    
  })

  # Para que sea NULL si no es válida porque rompe el renderizado el FALSE:
  varianteActiva <- reactiveVal(NULL)
  
  observeEvent(input$varianteEstudio_search, { # Observa que se toca el botón de buscar!!
    if (!iv$is_valid()) {
      iv$enable() # Muestra los avisos
      return()    # No sigo ejecutando
    }
    
    if (length(stringr::str_split_1(trimws(input$varianteEstudio), pattern = "\\s+")) == 4) { # Esto por si es genómica
      partes <- stringr::str_split_1(trimws(input$varianteEstudio), pattern = "\\s+")
      varianteActiva(
        paste0(partes[1], " ", partes[2], " . ", partes[3], " ", partes[4])
      )
    } else {
      response <- httr::content(
        httr::GET(
          paste0(
            "https://rest.ensembl.org/vep/human/hgvs/",
            URLencode(input$varianteEstudio, reserved = TRUE)
          ), 
          as = "text", 
          encoding = "UTF-8"
        )
      )
      
      response <- response[[1]]
      
      refAlt <- stringr::str_split_1(response$allele_string, pattern = "/")
      
      if (response$transcript_consequences[[1]]$strand == -1) {
        refAlt <- chartr("ACGT", "TGCA", refAlt) # Pongo el complementario porque hebra negativa!!!
      }
      
      varianteActiva(
        paste0(
          response$seq_region_name, " ", response$start, " . ", 
          refAlt[1], " ", refAlt[2]
        )
      )
    }

  })
  
  # Basándome en lo anterior, voy a verificar que el número de bases es válido (postivo) y si no lo es, +-75pb:
  basesValidas <- reactiveVal("75") # Parto de 75
  observeEvent(input$numBases_search, { # Observa que se toca el botón de buscar!!
    # browser()
    if (is.na(as.numeric(input$numBases)) | as.numeric(input$numBases) <= 0) {
      updateSearchInput(
        session = getDefaultReactiveDomain(), # La que viene por defecto en, por ejemplo, updateTextInput()
        inputId = "numBases",
        value = "75"
      )
      basesValidas("75")    # Inicializo a 75
      return()
    }
    
    basesValidas(input$numBases)
  })
  
  
  #### APIs ####
  # La cosa es que tú primero buscas con eSearch el ID de las variantes que hay  
  # en el intervalo de interés y después pasas a usar eSummary para la  
  # clasificación de la patogeneidad:
  
  IDs_eSearch <- reactive({
    req(VEPVarianteInput(), basesValidas()) # Lo hago depender de esto en vez de del input porque al renderizar se rompía en caso de error, así mantiene todo de la anterior hasta hacer las comprobaciones
    
    varianteEstudio <- VEPVarianteInput()$input[1] |> 
      stringr::str_split(
        pattern = " "
      )
    
    numBases <- as.numeric(basesValidas())
    # browser()
    esearch <- POST(
      url = paste0(
        "http://eutils.ncbi.nlm.nih.gov/entrez/eutils/esearch.fcgi?db=clinvar&",
        "term=",
        varianteEstudio[[1]][1],
        "[chr]+AND+",
        varianteEstudio[[1]][2] |> as.numeric() - numBases, ":",
        varianteEstudio[[1]][2] |> as.numeric() + numBases,
        "[chrpos]&retmax=200&retmode=json"
      ),
      content_type("application/json"), 
      accept("application/json")
    ) |> httr::content() |> toJSON() |> fromJSON()
    
    esearch$esearchresult$idlist |> as.vector()
    
  })
  
  eSummary <- reactive({
    req(IDs_eSearch())
    # browser()
    esummary <- POST(
      url = paste0(
        "http://eutils.ncbi.nlm.nih.gov/entrez/eutils/esummary.fcgi?db=clinvar&",
        "id=",
        IDs_eSearch() |> paste0(collapse = ","),
        "&retmode=json"
      ),
      content_type("application/json"), 
      accept("application/json")
    ) |> httr::content() |> toJSON() |> fromJSON()
    
    dicc_RS_GS <- data.frame(
      GoldStar = c(
        "★★★★", "★★★", "★★", "★", "★", "-", "-", "-"
      ),
      GoldStarN = c(4, 3, 2, 1, 1, 0, 0, 0),
      ReviewStatus = c(
        "practice guideline", "reviewed by expert panel", 
        "criteria provided, multiple submitters, no conflicts",
        "criteria provided, conflicting classifications",
        "criteria provided, single submitter", "no assertion criteria provided",
        "no classification provided", "no classification for the individual variant"
      )
    )
    
    esummary <- bind_rows(lapply(esummary$result[IDs_eSearch()], function(variante) {
      pos <- variante$variation_set$variation_loc |> 
        as.data.frame() |> 
        dplyr::filter(
          assembly_name == "GRCh38"
        )
      
      data.frame(
        ID = variante$uid,
        Titulo = variante$title,
        Clasificacion = paste(
          variante$germline_classification$description, collapse = ", "
        ),
        ReviewStatus = paste(
          variante$germline_classification$review_status, collapse = ", "
        ),
        chr = unlist(pos$chr),
        start = unlist(pos$start),
        stop = unlist(pos$stop),
        molecularConsequence = paste(
          variante$molecular_consequence_list, collapse = ", "
        )
      )
    })) |> 
      merge(
        dicc_RS_GS
      )
    
    if (nrow(esummary) == 0) {
      showNotification(
        "Tras filtrar, no hay variantes disponibles a mostrar además de la de estudio",
        type = "warning"
      )
    }
    
    esummary
    
  })
  
  VEPVarianteInputPte <- reactive({
    req(varianteActiva())
    # https://rest.ensembl.org/documentation/info/vep_region_post
    
    # VEPVarianteInput(NULL) # Vuelvo a inicializar siempre a NULL hasta hacer las comprobaciones
    
    url <- "https://rest.ensembl.org/vep/human/region?hgvs=1&mane=1&SpliceAI=2&Blosum62=1"
    # browser()
    VEP <- POST(
      url = url,
      content_type("application/json"), 
      accept("application/json"), 
      body = paste0('{ "variants" : ["', varianteActiva(), '"] }') 
    )
    
    VEP <- fromJSON(toJSON(httr::content(VEP)))
    
    infoTranscript <- VEP$transcript_consequences[[1]] |> 
      dplyr::filter(
        mane == "MANE_Select"
      )
    
    # Como sólo está la info de los plugin en el caso de las variantes 
    # missense, en las otras relleno con NA para que no me de error el bucle
    infoTranscript[
      setdiff(
        x = c(
          "amino_acids", "gene_symbol", "protein_start", "consequence_terms", 
          "impact", "hgvsp", "hgvsc", "blosum62", "spliceai"
        ), 
        y = names(infoTranscript)
      )
    ] <- NA
    
    cbind(
      data.frame(
        input = unlist(VEP$input)[1]
      ),
      infoTranscript |> 
        dplyr::select(
          amino_acids, gene_symbol, protein_start, consequence_terms, 
          impact, hgvsp, hgvsc, blosum62, spliceai, transcript_id # transcript_id para el tooltip de la pista de los genes
        ) |> 
        dplyr::mutate( # Esto porque en algunos hay dos y da error, por ejemplo en 22 44920488 rs114043304 A G
          consequence_terms = sapply(
            consequence_terms, paste0, collapse = ", ", USE.NAMES = FALSE
          )
        ) |> 
        dplyr::mutate_at(
          vars(
            c(
              "amino_acids", "gene_symbol", "protein_start", "transcript_id", 
              "impact", "hgvsp", "hgvsc", "blosum62"
            )
          ),
          ~ unlist(.x)
        )
    )
    
    
    
  }) # Mantengo lo que tenía de la consulta a VEP
  
  VEPVarianteInput <- reactiveVal() # Inicializo a NULL para que no se desencadene el programa
  
  observeEvent( # Si más de una opción genero un modal, si no, nada.
    VEPVarianteInputPte(), {
      if (nrow(VEPVarianteInputPte()) > 1) {
        showModal(
          modalDialog(
            title = "Variante asociada a más de un gen. Selecciona cuál deseas visualizar:",
            radioButtons(
              inputId = "genElegidoModal",
              label = "",
              choices = VEPVarianteInputPte()$gene_symbol,
              selected = VEPVarianteInputPte()$gene_symbol[1],
              width = "100%"
            ),
            footer = actionButton(
              inputId = "confirmarGenModal",
              label = "Confirmar",
              class = "btn-primary"
            ),
            size = "m",
            easyClose = FALSE # Para obligar a elegir
          )
        )
      } else {
        VEPVarianteInput(VEPVarianteInputPte())
      }
    }
  )
  
  observeEvent(
    input$confirmarGenModal, {
      # browser()
      eleccion <- input$genElegidoModal
      genElegido <- VEPVarianteInputPte() |> 
        dplyr::filter(
          gene_symbol == eleccion
        )
      VEPVarianteInput(genElegido)
      removeModal()
    }
  )
  
  infoBoxVariante <- reactive({
    req(VEPVarianteInput(), infoGosling())
    # browser()
    
    # Para saber las posibles consecuencias:
    # https://www.ensembl.org/help/articles/calculated-consequences
    
    info <- infoGosling() |> 
      dplyr::filter(
        esVarianteEstudio == TRUE
      ) |> 
      dplyr::select( # Para no coger los plugin si estuvieran
        Clasificacion, input, ReviewStatus, ID, Titulo, chr, start, stop, 
        molecularConsequence, GoldStar, gene_symbol, amino_acids, 
        protein_start, consequence_terms, impact, hgvsp, hgvsc, 
        esVarianteEstudio, altura, granthamDistance, strand
      ) |> 
      merge( # Añado la info de SpliceAI y BLOSUM62
        VEPVarianteInput() |> 
          dplyr::select(
            - input
          )
      ) |> 
      dplyr::mutate(
        Ref = ifelse(
          test = strand == -1,
          yes = chartr("ACGT", "TGCA", stringr::str_sub(input, -3, -3)), # Pongo el complementario porque hebra negativa!!!,
          no = stringr::str_sub(input, -3, -3)
        )
      ) |> 
      dplyr::mutate(
        Alt = ifelse(
          test = strand == -1,
          yes = chartr("ACGT", "TGCA", stringr::str_sub(input, -1, -1)), # Pongo el complementario porque hebra negativa!!!,
          no = stringr::str_sub(input, -1, -1)
        )
      )
    
    # ¿Qué es HGVS? https://www.sophiagenetics.com/resource/hgvs-nomenclature/
    # hgvsc habla de la posición del nucleótido afectado y el cambio que se ha producido
    # hgvsp habla de la consecuencia a nivel proteína
    hgvsc <- info |>
      dplyr::select(
        hgvsc
      ) |>
      dplyr::mutate(
        expl = stringr::str_remove(
          string = hgvsc,
          pattern = "^.*?(?=c\\.)" # Todo lo que hay delante del c.
        )
      ) |>
      dplyr::pull(
        expl
      )
      
    hgvsp <- info |>
      dplyr::select(
        hgvsp
      ) |> 
      dplyr::mutate(
        expl = ifelse(
          test = is.na(hgvsp),
          yes = "Sin cambio proteico",
          no = stringr::str_remove(
            string = hgvsp,
            pattern = "^.*?(?=p\\.)" # Todo lo que hay delante del p.
          )
        )
      ) |> 
      dplyr::pull(
        expl
      )
    
    # SpliceAI: https://github.com/Ensembl/VEP_plugins/blob/release/116/SpliceAI.pm
    
    if (nrow(info$spliceai) > 0) {
      spliceAI <- paste0(
        info$spliceai |> 
          dplyr::select(
            DS_AG, DS_AL, DS_DG, DS_DL
          ) |> unlist() |> max(),
        " con ",
        Map( # Esto de aquí: https://stackoverflow.com/questions/41684421/pasting-the-column-name-to-each-value-of-a-dataframe-in-r
          paste, 
          c("DS_AG", "DS_AL", "DS_DG", "DS_DL"),  
          info$spliceai |> 
            dplyr::select(
              DS_AG, DS_AL, DS_DG, DS_DL
            ) |> unlist(),
          sep = ": "
        ) |> paste0(collapse = "; ")
      )
    } else { # Ocurre que no hay info en, por ejemplo, 22 19971306 rs5993890 G A
      spliceAI <- "No disponible"
    }
    
    # Delta score of a variant, defined as the maximum of (DS_AG, DS_AL, DS_DG, DS_DL), 
    # ranges from 0 to 1 and can be interpreted as the probability of the variant being 
    # splice-altering.
    # Explicación de cada delta score: https://folklore.helena.bio/docs/predictors/spliceai
    
    # Explicación BLOSUM62: https://bio.libretexts.org/Bookshelves/Cell_and_Molecular_Biology/Investigations_in_Molecular_Cell_Biology_(O'Connor)/09%3A_Protein_Conservation/9.05%3A_BLOSUM62_scoring_matrix_for_amino_acid_substitutions
    # Tb https://github.com/Ensembl/VEP_plugins/blob/release/116/Blosum62.pm
    
    # En algunas variantes no viene este info por ejemplo 22 19972976 rs114971216 C T 
    # así que da error y se rompe, por eso compruebo y añado:
    if ("blosum62" %in% names(info)) {
      blosum <- info |> 
      dplyr::select(
        blosum62
      ) |> 
      dplyr::mutate(
        expl = ifelse(
          test = is.na(blosum62),
          yes = "No aplica",
          no = paste0(
            stringr::str_sub(info$granthamDistance, start = 1, end = 11),
            info$blosum62
          )
        )
      ) |> 
      dplyr::pull(
        expl
      )
    } else {
      blosum <- "No disponible"
    }
    
    tabla <- data.frame(
      nombres = c(
        "Descripción de la variante", "Clasificación", "Cambio proteico",
        "Nº estrellas ClinVar", "Consecuencia e impacto", 
        "Delta score de SpliceAI", "Puntuación BLOSUM62",
        "Distancia de Grantham"
      ),
      valores = c(
        hgvsc, info$Clasificacion, hgvsp, 
        ifelse(
          test = is.na(info$GoldStar),
          yes = "No hay revisión en ClinVar disponible",
          no = info$GoldStar
        ),
        paste0(info$consequence_terms, " - ", info$impact),
        spliceAI, blosum, info$granthamDistance
      )
    )
    
    list(
      paste0(
        "Información sobre la variante de estudio: ",
        "Gen ", info$gene_symbol, " - ", info$chr, ":", info$start, " Ref: ",
        info$Ref, " Alt: ", info$Alt
      ),
      tabla
    )
    
  })
  
  output$tituloVarEstudio <- renderText(
    infoBoxVariante()[[1]]
  )
  
  output$infoTableVariante <- renderTable(
    infoBoxVariante()[[2]],
    rownames = FALSE,
    colnames = FALSE,
    spacing = "xs",
    sanite.text.function = function(x) x
  )
  
  VEP <- reactive({
    req(eSummary(), VEPVarianteInput()) # He tenido que añadir VEPVarianteInput() 
    #  porque hay variantes en más de un gen para que coja el de la variante de etsudio, por ejemplo en 22 28742305 rs17885497 T C
    
    # https://rest.ensembl.org/documentation/info/vep_hgvs_post
    # browser()
    
    if(nrow(eSummary()) == 0) return(data.frame())
    
    url <- paste0(
      "https://rest.ensembl.org/vep/human/hgvs?hgvs=1&mane=1",
      "&SpliceAI=2&Blosum62=1"
    )
    
    variablesSelecionadas <- c(
      "amino_acids", "gene_symbol", "protein_start", "consequence_terms", 
      "impact", "hgvsp", "hgvsc", "spliceai", "blosum62", "strand"
    )
    
    eSummaryTitulo <- eSummary()$Titulo |>
      stringr::str_remove(
        pattern = "\\(.[^)]*\\)" #?regex -> El primer paréntesis
      ) |>
      stringr::str_remove(
        pattern = "\\s\\(.[^)]*\\)" # El segundo paréntesis con el espacio de delante
      )
    
    eSummaryGen <- data.frame(
      input = eSummary()$Titulo |>
        stringr::str_remove(
          pattern = "\\(.[^)]*\\)" #?regex -> El primer paréntesis
        ) |>
        stringr::str_remove(
          pattern = "\\s\\(.[^)]*\\)" # El segundo paréntesis con el espacio de delante
        ),
      gene_symbol = eSummary()$Titulo |>
        stringr::str_extract(
          pattern = "\\(.[^)]*\\)" # Lo de dentro del primer paréntesis
        ) |> 
        stringr::str_remove(
          pattern = "\\("
        ) |> 
        stringr::str_remove(
          pattern = "\\)"
        )
    )
    
    VEP <- POST(
      url = url,
      content_type("application/json"), 
      accept("application/json"), 
      body = paste0(
        '{ "hgvs_notations" : ["', 
        eSummaryTitulo |> paste0(collapse = '", "'), 
        '"] }'
      ) 
    )
    
    VEP <- fromJSON(toJSON(httr::content(VEP), auto_unbox = TRUE))
    
    data <- data.frame()
    
    if(nrow(VEP) > 0) {
      for (i in 1:nrow(VEP)) {
        infoTranscript <- VEP$transcript_consequences[[i]] |> 
          dplyr::filter(
            mane == "MANE_Select"
          ) |> 
          dplyr::filter(
            gene_symbol == VEPVarianteInput()$gene_symbol
          )
        
        # Como sólo está la info de los plugin en el caso de las variantes 
        # missense, en las otras relleno con NA para que no me de error el bucle
        infoTranscript[
          setdiff(
            x = variablesSelecionadas, 
            y = names(infoTranscript)
          )
        ] <- NA
        # browser()
        data <- rbind(
          data,
          cbind(
            data.frame(
              input = unlist(VEP$input)[i]
            ),
            infoTranscript |> 
              dplyr::select(
                all_of(variablesSelecionadas)
              ) |> 
              dplyr::mutate(
                consequence_terms = sapply(
                  consequence_terms, paste0, collapse = ", ", USE.NAMES = FALSE
                )
              ) |> 
              dplyr::mutate(
                spliceai = paste0(
                  as.vector(
                    rbind(
                      paste0(names(infoTranscript$spliceai), ":"), 
                      paste0(
                        unlist(infoTranscript$spliceai, use.names = FALSE), 
                        ";"
                      )
                    )
                  ), # Para que se intercalen: https://stackoverflow.com/questions/50516915/interlacing-two-vectors
                  collapse = " "
                )
              )
          )
        )
        
      }
    } # Para que no haga 1:0 en el for
    
    data <- merge(
      eSummaryGen,
      data
    )
    
    if (nrow(data) == 0) {
      showNotification(
        "En esta configuración, no hay variantes con el transcrito MANE a mostrar",
        type = "warning"
      )
    }
    
    data
    
  })
  
  numExon <- reactive({
    req(VEPVarianteInput())
    
    # https://rest.ensembl.org/documentation/info/lookup
    
    url <- paste0(
      "https://rest.ensembl.org/lookup/id/",
      VEPVarianteInput()$transcript_id, 
      "?expand=1&mane=1&content-type=application/json"
    ) # Sólo transcrito MANE !!
    # browser()
    numExon <- GET(
      url = url,
      content_type("application/json"), 
      accept("application/json")
    )
    
    numExon <- fromJSON(toJSON(httr::content(numExon)))
    
    data.frame( # Sí coge bien las hebras negativa sy positivas, ejemplo de positiva: NM_005228.5:c.2573T>G
      chr = paste0("chr", numExon$seq_region_name),
      start = unlist(numExon$Exon$start),
      stop = unlist(numExon$Exon$end),
      strand = ifelse(
        test = numExon$strand == "1",
        yes = "+",
        no = "-"
      ),
      gen = numExon$display_name,
      id = numExon$id,
      idExon = unlist(numExon$Exon$id),
      numExon = paste0("Exón ", 1:nrow(numExon$Exon), " de ", nrow(numExon$Exon))
    )
    
  })
  #### APIs ####
  
  #### Montar el gráfico ####
  infoGosling <- reactive({
    req(eSummary(), VEP(), VEPVarianteInput())
    # browser()
    
    if(nrow(eSummary()) == 0 | nrow(VEP()) == 0) {
      info <- data.frame()
    } else {
      info <- merge(
        eSummary() |> 
          dplyr::mutate(
            input = Titulo |>
              stringr::str_remove(
                pattern = "\\(.[^)]*\\)" #?regex -> El primer paréntesis
              ) |>
              stringr::str_remove(
                pattern = "\\s\\(.[^)]*\\)" # El segundo paréntesis con el espacio de delante
              )
          ),
        VEP()
      ) |> 
        dplyr::mutate(
          esVarianteEstudio = hgvsc == unique(VEPVarianteInput()$hgvsc)
        )
    }
    
    if (is.null(info$esVarianteEstudio)) {
      info <- VEPVarianteInput() |> 
        dplyr::mutate(
          Clasificacion = "Variante de estudio sin clasificación"
        ) |> 
        dplyr::mutate(
          chr = (stringr::str_split_1(input, pattern = " "))[1] # El cromosoma del input
        ) |> 
        dplyr::mutate(
          start = as.numeric((stringr::str_split_1(input, pattern = " "))[2]) # La posición del input
        ) |> 
        dplyr::mutate(
          stop = as.numeric((stringr::str_split_1(input, pattern = " "))[2]) + # La posición del input + el número de cosas que se encuentran en alternativa - 1
            as.numeric(stringr::str_length(
              (stringr::str_split_1(input, pattern = " "))[4]
            )) - 1
        ) |> 
        dplyr::mutate(
          esVarianteEstudio = TRUE
        )
    } else {
      if(!(TRUE %in% info$esVarianteEstudio)) {
        info <- dplyr::bind_rows(
          info |> 
            dplyr::mutate(
              start = as.numeric(start)
            ) |> 
            dplyr::mutate(
              stop = as.numeric(stop)
            ),
          VEPVarianteInput() |> 
            dplyr::mutate(
              Clasificacion = "Variante de estudio sin clasificación"
            ) |> 
            dplyr::mutate(
              chr = (stringr::str_split_1(input, pattern = " "))[1] # El cromosoma del input
            ) |> 
            dplyr::mutate(
              start = as.numeric((stringr::str_split_1(input, pattern = " "))[2]) # La posición del input
            ) |> 
            dplyr::mutate(
              stop = as.numeric((stringr::str_split_1(input, pattern = " "))[2]) + # La posición del input + el número de cosas que se encuentran en alternativa - 1
                as.numeric(stringr::str_length(
                  (stringr::str_split_1(input, pattern = " "))[4]
                )) - 1
            ) |> 
            dplyr::mutate(
              esVarianteEstudio = TRUE
            ) |> 
            dplyr::mutate(
              spliceai = paste0(
                as.vector(
                  rbind(
                    paste0(names(spliceai), ":"), 
                    paste0(
                      unlist(spliceai, use.names = FALSE), 
                      ";"
                    )
                  )
                ), # Para que se intercalen: https://stackoverflow.com/questions/50516915/interlacing-two-vectors
                collapse = " "
              )
            ) |> 
            dplyr::select(
              dplyr::any_of(names(info))
            )
        )
      } else {
        info <- info |> 
          dplyr::mutate(
            start = as.numeric(start)
          ) |> 
          dplyr::mutate(
            stop = as.numeric(stop)
          )
      }
    }
    # browser()
    
    filtroEstrellas <- as.numeric(input$starClinVar)
    filtroClasificacion <- diccionarioClasifiacionVariantes |> 
      dplyr::filter(
        key %in% input$selectClasificacion
      ) |> 
      dplyr::pull(
        term
      )
    
    info |> 
      dplyr::mutate(
        chr = paste0("chr", chr) # Gosling necesita el cromosoma con chr delante
      ) |> 
      dplyr::mutate(
        esVarianteEstudio = as.character(esVarianteEstudio)
      ) |> 
      dplyr::filter( # Filtros !!!
        esVarianteEstudio == "TRUE" |
          (GoldStarN %in% filtroEstrellas & 
             Clasificacion %in% filtroClasificacion
          )
      ) |> 
      merge(
        diccionarioClasifiacionVariantes,
        by.x = "Clasificacion",
        by.y = "term"
      ) |> 
      dplyr::rowwise() |>
      dplyr::mutate( # https://cran.r-project.org/web/packages/grantham/grantham.pdf
        granthamDistance = ifelse(
          test = stringr::str_detect(
            consequence_terms, pattern = "missense_variant" # Porque puede ser eso y más cosas
          ),
          yes = grantham_distance(
            x = as_three_letter(
              stringr::str_split_i(amino_acids, pattern = "/", i = 1) |> 
                stringr::str_split(pattern = "") |> unlist() # En caso de que haya más de una letra, que se haga un vector con las letras
            ),
            y = as_three_letter(
              stringr::str_split_i(amino_acids, pattern = "/", i = 2) |> 
                stringr::str_split(pattern = "") |> unlist()
            )
          ) |> 
            dplyr::mutate(
              expl = paste0(x," → ", y, ": ", d)
            ) |> 
            dplyr::pull(
              expl
            ) |> 
            paste0(
              collapse = ", "
            ),
          no = "No aplica"
        )
      ) |> 
      dplyr::ungroup()
    
  })
  
  output$graficoLollipop <- renderGosling({
    req(infoGosling(), numExon(), basesValidas())
    # browser()
    infoMod <- infoGosling() |> 
      dplyr::mutate(
        hgvsp = ifelse(
          test = is.na(hgvsp),
          yes = "Sin cambios",
          no = stringr::str_remove(
            string = hgvsp,
            pattern = "^.*?(?=p\\.)" # Todo lo que hay delante del p.
          )
        )
      ) |> 
      dplyr::mutate(
        GoldStar = ifelse(
          test = is.na(GoldStar),
          yes = "No hay revisión disponible",
          no = GoldStar
        )
      ) |> 
      dplyr::mutate( # Ejemplo de esto en variante 1 173903934 rs5879 G A
        destacarVariante = ifelse(
          test = GoldStar %in% c("★★★", "★★★★"),
          yes = 1,
          no = 0
        )
      )# |> 
      # dplyr::mutate(
      #   alturaLabel = altura + 0.75
      # )
    
    if ("SpliceAI" %in% input$selectPlugin) {
      for (i in 1:nrow(infoMod)) {
        infoMod$deltaScore[i] <- ifelse(
          test = is.na(
            max(
              as.numeric(
                (infoMod$spliceai[i] |>
                   stringr::str_split_1(
                     pattern = "; "
                   ) |> 
                   stringr::str_sort()
                )[5:8] |> 
                  stringr::str_extract_all(
                    pattern = "\\b0(\\.\\d+)?\\b|\\b1(\\.0+)?\\b"
                  ) |> 
                  unlist()
              )
            )
          ),
          yes = "-",
          no = paste0(
            as.character(
              max(
                as.numeric(
                  (infoMod$spliceai[i] |>
                     stringr::str_split_1(
                       pattern = "; "
                     ) |> 
                     stringr::str_sort()
                  )[5:8] |> 
                    stringr::str_extract_all(
                      pattern = "\\b0(\\.\\d+)?\\b|\\b1(\\.0+)?\\b"
                    ) |> 
                    unlist()
                )
              )
            ), " con ", 
            (infoMod$spliceai[i] |>
               stringr::str_split_1(
                 pattern = "; "
                 ) |> 
               stringr::str_sort() |> 
               stringr::str_remove_all(pattern = ";") # Se quedaba en el último un ;
            )[5:8] |> paste0(collapse = "; ")
          )
        )
      }
    }
    
    if ("Blosum62" %in% input$selectPlugin) {
      # browser()
      infoMod <- infoMod |> 
        dplyr::mutate(
          blosumChar = ifelse(
            test = is.na(blosum62),
            yes = "No aplica",
            no = paste0(
              stringr::str_sub(granthamDistance, start = 1, end = 11),
              as.character(blosum62)
            )
          )
        )
    }

    data <- json_list()
    # browser()
    for (i in 1:nrow(infoMod)) {
      data[[i]] <- as.list(infoMod[i, ])
    }
    
    # Create second track ---- <- Copiado del app.R de https://gosling.js.org/?example=RULE
    # track_2_data <- track_data(
    #   type = "json",
    #   values = json_list(
    #     json_list(c = "chr2", p = 100000, v = 0.0001),
    #     json_list(c = "chr5", p = 100000, v = 0.0004),
    #     json_list(c = "chr10", p = 100000, v = 0.0009)
    #   ),
    #   chromosomeField = "c",
    #   genomicFields = list("p")
    # )
    
    # Lees los datos
    track <- track_data(
      values = data,
      type = "json",
      chromosomeField = "chr",
      genomicFields = c("start", "stop")
    )
    
    # Pones las líneas de los puntos con las alturas:
    track_lineas <- add_single_track(
      data = track,
      mark = "bar",
      opacity = 0.75,
      x = visual_channel_x(
        field = "start", 
        type = "genomic",
        axis = "none"
      ),
      y = visual_channel_y(
        field = "altura", 
        type = "quantitative",
        domain = c(-5, 6),
        axis = "none"
      ),
      color = visual_channel_color(value = "#A6A6A6"),
      size = 2.5
    )
    
    # La variante de estudio con la barra en negro:
    # Lo he tenido que hacer así porque si hacía la distinción en visual_channel_color()
    # me lo apilaba todo en una misma línea, se liaba.
    trackLineaVarianteEstudio <- add_single_track(
      data = track,
      dataTransform = track_data_transform( # Esto es para filtrar dentro de la función
        type = "filter",
        field = "esVarianteEstudio",
        oneOf = c("TRUE")
      ),
      mark = "bar",
      opacity = 0.75,
      x = visual_channel_x(
        field = "start", 
        type = "genomic",
        axis = "none"
      ),
      y = visual_channel_y(
        field = "altura", 
        type = "quantitative",
        domain = c(-5, 6),
        axis = "none"
      ),
      color = visual_channel_color(value = "#030303"),
      size = 3.5
    )
    
    # Un label para la variante de estudio 
    trackLabelVarianteEstudio <- add_single_track(
      data = track,
      dataTransform = track_data_transform( # Esto es para filtrar dentro de la función
        type = "filter",
        field = "esVarianteEstudio",
        oneOf = c("TRUE")
      ),
      mark = "text",
      x = visual_channel_x(
        field = "start", 
        type = "genomic",
        axis = "none"
      ),
      y = visual_channel_y(
        field = "alturaLabel", 
        type = "quantitative",
        domain = c(-5, 7),
        axis = "none"
      ),
      color = visual_channel_color(value = "#030303"),
      text = "⚫"
    )
    # browser()
    
    if ("deltaScore" %in% names(infoMod)) {
      if ("blosumChar" %in% names(infoMod)) {
        # Pones los puntos con las alturas:
        track_puntos <- add_single_track(
          data = track,
          mark = "point",
          x = visual_channel_x(
            field = "start", 
            type = "genomic", 
            linkingId = "sync_gen",
            axis = "none"
          ),
          y = visual_channel_y(
            field = "altura", 
            type = "quantitative",
            domain = c(-5, 6),
            axis = "none"
          ),
          color = visual_channel_color( # Adaptado del propio ejemplo de visual_channel_color, en concreto view2_track3_color 
            field = "key",
            type = "nominal",
            domain = c(
              "Variante benigna", "Variante probablemente benigna",
              "Variante probablemente patogénica", "Variante patogénica",
              "Variante de significado clínico desconocido",
              "Variante con interpretaciones contradictorias",
              "Otros", 
              "Variante de estudio sin clasificación"
            ),
            legend = TRUE,
            range = c(
              "#A2CD5A", "#CAFF70", "#FF4040", "#CD2626",
              "#FFA07A", "#EE9572", "#CDAF95", "#EED2EE"
            )
          ),
          size = visual_channel_size(
            field = "esVarianteEstudio",
            type = "nominal",
            domain = c("TRUE", "FALSE"),
            legend = FALSE,
            range = c(20, 10)
          ),
          stroke = visual_channel_stroke(value = "#666666"), 
          strokeWidth = visual_channel_stroke_width(
            field = "destacarVariante",
            type = "quantitative",
            domain = c(0, 1),
            range = c(0, 2)
          ),
          tooltip = visual_channel_tooltips(
            visual_channel_tooltip(
              field = "input",
              type = "nominal",
              alt = "Variante"
            ),
            visual_channel_tooltip(
              field = "Clasificacion",
              type = "nominal",
              alt = "Clasificación"
            ),
            visual_channel_tooltip(
              field = "hgvsp",
              type = "nominal",
              alt = "Cambio proteico"
            ),
            visual_channel_tooltip(
              field = "GoldStar",
              type = "nominal",
              alt = "Nº estrellas ClinVar"
            ),
            visual_channel_tooltip(
              field = "consequence_terms",
              type = "nominal",
              alt = "Consecuencia"
            ),
            visual_channel_tooltip(
              field = "deltaScore",
              type = "nominal",
              alt = "Delta Score de SpliceAI"
            ),
            visual_channel_tooltip(
              field = "blosumChar",
              type = "nominal",
              alt = "Puntuación BLOSUM62"
            ),
            visual_channel_tooltip(
              field = "granthamDistance",
              type = "nominal",
              alt = "Distancia de Grantham"
            )
          )
        )
      } else {
        # Pones los puntos con las alturas:
        track_puntos <- add_single_track(
          data = track,
          mark = "point",
          x = visual_channel_x(
            field = "start", 
            type = "genomic", 
            linkingId = "sync_gen",
            axis = "none"
          ),
          y = visual_channel_y(
            field = "altura", 
            type = "quantitative",
            domain = c(-5, 6),
            axis = "none"
          ),
          color = visual_channel_color( # Adaptado del propio ejemplo de visual_channel_color, en concreto view2_track3_color 
            field = "key",
            type = "nominal",
            domain = c(
              "Variante benigna", "Variante probablemente benigna",
              "Variante probablemente patogénica", "Variante patogénica",
              "Variante de significado clínico desconocido",
              "Variante con interpretaciones contradictorias",
              "Otros", 
              "Variante de estudio sin clasificación"
            ),
            legend = TRUE,
            range = c(
              "#A2CD5A", "#CAFF70", "#FF4040", "#CD2626",
              "#FFA07A", "#EE9572", "#CDAF95", "#EED2EE"
            )
          ),
          size = visual_channel_size(
            field = "esVarianteEstudio",
            type = "nominal",
            domain = c("TRUE", "FALSE"),
            legend = FALSE,
            range = c(15, 10)
          ),
          stroke = visual_channel_stroke(value = "#666666"), 
          strokeWidth = visual_channel_stroke_width(
            field = "destacarVariante",
            type = "quantitative",
            domain = c(0, 1),
            range = c(0, 2)
          ),
          tooltip = visual_channel_tooltips(
            visual_channel_tooltip(
              field = "input",
              type = "nominal",
              alt = "Variante"
            ),
            visual_channel_tooltip(
              field = "Clasificacion",
              type = "nominal",
              alt = "Clasificación"
            ),
            visual_channel_tooltip(
              field = "hgvsp",
              type = "nominal",
              alt = "Cambio proteico"
            ),
            visual_channel_tooltip(
              field = "GoldStar",
              type = "nominal",
              alt = "Nº estrellas ClinVar"
            ),
            visual_channel_tooltip(
              field = "consequence_terms",
              type = "nominal",
              alt = "Consecuencia"
            ),
            visual_channel_tooltip(
              field = "deltaScore",
              type = "nominal",
              alt = "Delta Score de SpliceAI"
            ),
            visual_channel_tooltip(
              field = "granthamDistance",
              type = "nominal",
              alt = "Distancia de Grantham"
            )
          )
        )
      }
    } else {
      if ("blosumChar" %in% names(infoMod)) {
        # Pones los puntos con las alturas:
        track_puntos <- add_single_track(
          data = track,
          mark = "point",
          x = visual_channel_x(
            field = "start", 
            type = "genomic", 
            linkingId = "sync_gen",
            axis = "none"
          ),
          y = visual_channel_y(
            field = "altura", 
            type = "quantitative",
            domain = c(-5, 6),
            axis = "none"
          ),
          color = visual_channel_color( # Adaptado del propio ejemplo de visual_channel_color, en concreto view2_track3_color 
            field = "key",
            type = "nominal",
            domain = c(
              "Variante benigna", "Variante probablemente benigna",
              "Variante probablemente patogénica", "Variante patogénica",
              "Variante de significado clínico desconocido",
              "Variante con interpretaciones contradictorias",
              "Otros", 
              "Variante de estudio sin clasificación"
            ),
            legend = TRUE,
            range = c(
              "#A2CD5A", "#CAFF70", "#FF4040", "#CD2626",
              "#FFA07A", "#EE9572", "#CDAF95", "#EED2EE"
            )
          ),
          size = visual_channel_size(
            field = "esVarianteEstudio",
            type = "nominal",
            domain = c("TRUE", "FALSE"),
            legend = FALSE,
            range = c(15, 10)
          ),
          stroke = visual_channel_stroke(value = "#666666"), 
          strokeWidth = visual_channel_stroke_width(
            field = "destacarVariante",
            type = "quantitative",
            domain = c(0, 1),
            range = c(0, 2)
          ),
          tooltip = visual_channel_tooltips(
            visual_channel_tooltip(
              field = "input",
              type = "nominal",
              alt = "Variante"
            ),
            visual_channel_tooltip(
              field = "Clasificacion",
              type = "nominal",
              alt = "Clasificación"
            ),
            visual_channel_tooltip(
              field = "hgvsp",
              type = "nominal",
              alt = "Cambio proteico"
            ),
            visual_channel_tooltip(
              field = "GoldStar",
              type = "nominal",
              alt = "Nº estrellas ClinVar"
            ),
            visual_channel_tooltip(
              field = "consequence_terms",
              type = "nominal",
              alt = "Consecuencia"
            ),
            visual_channel_tooltip(
              field = "blosumChar",
              type = "nominal",
              alt = "Puntuación BLOSUM62"
            ),
            visual_channel_tooltip(
              field = "granthamDistance",
              type = "nominal",
              alt = "Distancia de Grantham"
            )
          )
        )
      } else {
        # Pones los puntos con las alturas:
        track_puntos <- add_single_track(
          data = track,
          mark = "point",
          x = visual_channel_x(
            field = "start", 
            type = "genomic", 
            linkingId = "sync_gen",
            axis = "none"
          ),
          y = visual_channel_y(
            field = "altura", 
            type = "quantitative",
            domain = c(-5, 6),
            axis = "none"
          ),
          color = visual_channel_color( # Adaptado del propio ejemplo de visual_channel_color, en concreto view2_track3_color 
            field = "key",
            type = "nominal",
            domain = c(
              "Variante benigna", "Variante probablemente benigna",
              "Variante probablemente patogénica", "Variante patogénica",
              "Variante de significado clínico desconocido",
              "Variante con interpretaciones contradictorias",
              "Otros", 
              "Variante de estudio sin clasificación"
            ),
            legend = TRUE,
            range = c(
              "#A2CD5A", "#CAFF70", "#FF4040", "#CD2626",
              "#FFA07A", "#EE9572", "#CDAF95", "#EED2EE"
            )
          ),
          size = visual_channel_size(
            field = "esVarianteEstudio",
            type = "nominal",
            domain = c("TRUE", "FALSE"),
            legend = FALSE,
            range = c(15, 10)
          ),
          stroke = visual_channel_stroke(value = "#666666"), 
          strokeWidth = visual_channel_stroke_width(
            field = "destacarVariante",
            type = "quantitative",
            domain = c(0, 1),
            range = c(0, 2)
          ),
          tooltip = visual_channel_tooltips(
            visual_channel_tooltip(
              field = "input",
              type = "nominal",
              alt = "Variante"
            ),
            visual_channel_tooltip(
              field = "Clasificacion",
              type = "nominal",
              alt = "Clasificación"
            ),
            visual_channel_tooltip(
              field = "hgvsp",
              type = "nominal",
              alt = "Cambio proteico"
            ),
            visual_channel_tooltip(
              field = "GoldStar",
              type = "nominal",
              alt = "Nº estrellas ClinVar"
            ),
            visual_channel_tooltip(
              field = "consequence_terms",
              type = "nominal",
              alt = "Consecuencia"
            ),
            visual_channel_tooltip(
              field = "granthamDistance",
              type = "nominal",
              alt = "Distancia de Grantham"
            )
          )
        )
      }
    }
    
    # También, añadir por encima de la pista del lollipop una con los genes,
    # La he aislado del ejemplo de aquí: https://gosling.js.org/?example=SEMANTIC_ZOOM
    
    trackGen <- track_data(
      url = "https://server.gosling-lang.org/api/v1/tileset_info/?d=gene-annotation",
      type = "beddb",
      genomicFields = list(
        list(index = 1, name = "start"),
        list(index = 2, name = "end")
      ),
      valueFields = list( # Esto para poder mostrarlo en el tooltip
        list(index = 5, name = "strand", type = "nominal"),
        list(index = 3, name = "name", type = "nominal"),
        list(index = 8, name = "geneType", type = "nominal"),
        list(index = 9, name = "geneDesc", type = "nominal")
      ),
      exonIntervalFields = list(
        list(index = 12, name = "start"),
        list(index = 13, name = "end")
      )
    )
    
    # Como quiero que aparezca exón x de X, he tenido que hacer otra API y ahora
    # configurar una pista personalizada
    dataExon <- json_list()
    # browser()
    for (i in 1:nrow(numExon())) {
      dataExon[[i]] <- as.list(numExon()[i, ])
    }
    
    trackExon <- track_data(
      values = dataExon,
      type = "json",
      chromosomeField = "chr",
      genomicFields = c("start", "stop")
    )
    
    # No voy a poner los triángulos de las direcciones ni el nombre, sólo los 
    # bloques de los exones así que uso el trozo:
    # {
    #   "dataTransform": [
    #     {"type": "filter", "field": "type", "oneOf": ["exon"]}
    #   ],
    #   "mark": "rect",
    #   "x": {"field": "start", "type": "genomic"},
    #   "size": {"value": 15},
    #   "xe": {"field": "end", "type": "genomic"}
    # }
    
    trackIntrones <- add_single_track(
      data = trackGen,
      dataTransform = track_data_transform(
        type = "filter", field = "type", oneOf = c("gene")
      ),
      mark = "rect",
      x = visual_channel_x(
        field = "start", 
        type = "genomic",
        linkingId = "sync_gen"
      ),
      xe = visual_channel_x(
        field = "end", 
        type = "genomic"
      ),
      row = visual_channel_row(
        field = "strand", 
        type = "nominal",
        domain = c("+", "-")
      ),
      color = "#7585FF",
      opacity = 0.75,
      size = 7
    )
    
    trackExones <- add_single_track( # Para que me salgan todos los exones del genoma
      data = trackGen,
      dataTransform = track_data_transform(
        type = "filter", field = "type", oneOf = c("exon")
      ),
      mark = "rect",
      x = visual_channel_x(
        field = "start", 
        type = "genomic",
        linkingId = "sync_gen"
      ),
      xe = visual_channel_x(
        field = "end", 
        type = "genomic"
      ),
      row = visual_channel_row(
        field = "strand", 
        type = "nominal",
        domain = c("+", "-")
      ),
      color = "#7585FF",
      opacity = 1,
      size = 14 
    )
    
    trackExonesInfo <- add_single_track( # Para que me salga la info del exon del gen de estudio
      data = trackExon,
      mark = "rect",
      x = visual_channel_x(
        field = "start", 
        type = "genomic", 
        linkingId = "sync_gen" # Esto lo tengo que añadir a todo lo de antes tb para que se alineen
      ),
      xe = visual_channel_x(
        field = "stop", 
        type = "genomic"
      ),
      row = visual_channel_row( # Sí que mantengo lo de las distintas líneas basándome en el sentido
        field = "strand", 
        type = "nominal",
        domain = c("+", "-")
      ),
      color = "#7585FF", # Pero lo pongo siempre en azul
      opacity = 1,
      size = 14,
      tooltip = visual_channel_tooltips(
        visual_channel_tooltip(
          field = "gen",
          type = "nominal",
          alt = "Gen"
        ),
        visual_channel_tooltip(
          field = "numExon",
          type = "nominal",
          alt = "Número de exón"
        )
      )
    )
    
    numBases <- as.numeric(basesValidas())
    
    gosling(
      component_id = "lollipop",
      composed_views = arrange_views(
        assembly = "hg38",
        responsiveSize = list(width = TRUE, height = FALSE),
        views = list(
          compose_view(
            multi = TRUE,
            layout = "linear",
            alignment = "overlay",
            static = TRUE,
            tracks = list(trackIntrones, trackExones, trackExonesInfo),
            xDomain = list(
              chromosome = infoGosling()$chr[
                infoGosling()$esVarianteEstudio == TRUE
              ],
              interval = c(
                infoGosling()$start[
                  infoGosling()$esVarianteEstudio == TRUE
                ] - numBases, # Precalculadas +-300 pb -> Aquí 20? O cuántas
                infoGosling()$start[
                  infoGosling()$esVarianteEstudio == TRUE
                ] + numBases
              )
            ),
            # centerRadius = 0,
            width = 1700,
            height = 50
          ),
          compose_view(
            multi = TRUE,
            layout = "linear",
            alignment = "overlay",
            static = TRUE,
            tracks = list(
              track_lineas, trackLineaVarianteEstudio, track_puntos
              # trackLabelVarianteEstudio
            ),
            xDomain = list(
              chromosome = infoGosling()$chr[
                infoGosling()$esVarianteEstudio == TRUE
              ],
              interval = c(
                infoGosling()$start[
                  infoGosling()$esVarianteEstudio == TRUE
                ] - numBases, # Precalculadas +-300 pb -> Aquí 20? O cuántas
                infoGosling()$start[
                  infoGosling()$esVarianteEstudio == TRUE
                ] + numBases
              )
            ),
            # centerRadius = 0,
            width = 1700,
            height = 250
          )
        ),
        arrangement = "vertical",
        listify = FALSE
      )
    )
    
  })
  #### Montar el gráfico ####
}
#### Server ####

# Run the application 
shinyApp(ui = ui, server = server)
