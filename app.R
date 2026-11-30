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
library(shinyvalidate)
library(BSgenome.Hsapiens.UCSC.hg38)
#### Librerías ####

#### Definición de los visuales en JavaScript ####
# Ejemplos varios de cosas que se pueden hacer en R
# https://github.com/Appsilon/shiny.gosling/tree/main/inst/examples

# Guía de ejemplos de gosling: https://gosling-lang.org/examples/
#### Definición de los visuales en JavaScript ####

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
      width = 550,
      open = "closed",
      # Me gustaría añadir un texto diciendo que en el depslegable se puede 
      # subir el fichero VCF debajo del símbolo >
    ),
    #### Sidebar ####
    
    # Zona prinicipal
      layout_columns(
      #### Card variante ####
      card( # Introducir la variante de estudio
        textInput(
          inputId = "varianteEstudio",
          label = "Introduce tu variante de estudio",
          width = "100%",
          placeholder = "Formato: Cromosoma Posición ID Referencia Alternativa"
        ),
        uiOutput( # Información relativa a la variante de estudio
          outputId = "infoBoxVariante"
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
    
    # ID: 
    ID <- ranges(rowRanges(vcf))@NAMES
    # Si alguno está vacío le ponemos un punto:
    ID[is.na(ID)] <- "."
    
    # Referencia - El aminoácido que debería haber:
    referencia <- ref(vcf)  |>  as.character()
    
    # Alternativa - El aminoácido que realmente hay:
    alternativa <- alt(vcf) |> unlist() |> as.character()
    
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
  
  # # Hay que verificar que el la variante de input tiene sentido:
  # iv <- InputValidator$new()
  # 
  # # Reglas de validación
  # # Campo obligatorio:
  # iv$add_rule("varianteEstudio", sv_required(message = "Campo obligarorio"))
  # 
  # # Que sean 5 elementos
  # iv$add_rule("varianteEstudio", function(value) {
  #   if (length(stringr::str_split_1(
  #     string = input$varianteEstudio,
  #     pattern = " "
  #   )) != 5) {
  #     "El formato en el que ha sido introducida la variante no es válido"
  #   }
  # })
  # # Lo de function lo he cogido de https://rstudio.github.io/shinyvalidate/articles/shinyvalidate.html
  # 
  # # Que existe en el genoma, para tener la referencia se usa el paquete BSgenome.Hsapiens.UCSC.hg38
  # iv$add_rule("varianteEstudio", function(value) {
  # 
  #   genoma <- seqinfo(BSgenome.Hsapiens.UCSC.hg38)
  # 
  #   chr <- paste0(
  #     "chr",
  #     stringr::str_split_1(
  #       string = input$varianteEstudio,
  #       pattern = " "
  #     )[1]
  #   )
  #   pos <- stringr::str_split_1(
  #     string = input$varianteEstudio,
  #     pattern = " "
  #   )[2]
  # 
  #   if (!(chr %in% seqnames(genoma))) {
  #     "El cromosoma introducido no existe en el genoma de referencia (hg38)"
  #   } else {
  #     if (pos < 1 | pos > seqlengths(genoma)[chr]) {
  #       "La posición introducida no existe en el rango del cromosoma seleccionado"
  #     }
  #   }
  # })
  # 
  # # Que se muestren los avisos en tiempo real:
  # iv$enable()
  # 
  # # Para que sea NULL si no es válida porque rompe el renderizado el FALSE:
  # varianteValida <- reactiveVal("")
  # 
  # observe({
  #   if (input$varianteEstudio != "" & iv$is_valid()) {
  #     varianteValida(input$varianteEstudio)
  #   } else {
  #     varianteValida("")
  #   }
  # })
  
  #### APIs ####
  # La cosa es que tú primero buscas con eSearch el ID de las variantes que hay  
  # en el intervalo de interés y después pasas a usar eSummary para la  
  # clasificación de la patogeneidad:
  
  IDs_eSearch <- reactive({
    req(input$varianteEstudio)
    
    varianteEstudio <- input$varianteEstudio |> 
      stringr::str_split(
        pattern = " "
      )
    
    esearch <- POST(
      url = paste0(
        "http://eutils.ncbi.nlm.nih.gov/entrez/eutils/esearch.fcgi?db=clinvar&",
        "term=",
        varianteEstudio[[1]][1],
        "[chr]+AND+",
        varianteEstudio[[1]][2] |> as.numeric() - 300, ":",
        varianteEstudio[[1]][2] |> as.numeric() + 300,
        "[chrpos]&retmode=json"
      ),
      content_type("application/json"), 
      accept("application/json")
    ) |> httr::content() |> toJSON() |> fromJSON()
    
    esearch$esearchresult$idlist |> as.vector()
    
  })
  
  eSummary <- reactive({
    req(
      IDs_eSearch(), input$starClinVar, 
      input$selectClasificacion, VEP_VarianteInput()
    )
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
        "Cuatro", "Tres", "Dos", "Una", "Una", "Cero", "Cero", "Cero"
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
    # browser()
    rbind( # Esto lo hago para que los filtros no afecten nunca a la variante de estudio
      esummary |> 
        dplyr::filter(
          GoldStarN %in% input$starClinVar
        ) |> 
        dplyr::filter(
          Clasificacion %in% input$selectClasificacion
        ),
      esummary |> 
        dplyr::filter(
          stringr::str_detect(
            string = Titulo,
            pattern = stringr::str_remove(
              string = unique(VEP_VarianteInput()$hgvsc),
              pattern = "^.*?(?=c\\.)" # Todo lo que hay delante de c.
            )
          )
        ) |> 
        dplyr::filter(
          stringr::str_detect(
            string = Titulo,
            pattern = stringr::str_remove(
              string = unique(VEP_VarianteInput()$hgvsp),
              pattern = "^.*?(?=p\\.)" # Todo lo que hay delante de p.
            )
          )
        )
    ) |> unique()
    
  })
  
  VEP_VarianteInput <- reactive({
    req(input$varianteEstudio)
    # https://rest.ensembl.org/documentation/info/vep_region_post
    
    url <- "https://rest.ensembl.org/vep/human/region?hgvs=1&mane=1&SpliceAI=2&Blosum62=1"
    # browser()
    VEP <- POST(
      url = url,
      content_type("application/json"), 
      accept("application/json"), 
      body = paste0('{ "variants" : ["', input$varianteEstudio, '"] }') 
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
          impact, hgvsp, hgvsc, blosum62, spliceai
        ) |> 
        dplyr::mutate_at(
          vars(
            c(
              "amino_acids", "gene_symbol", "protein_start", 
              "consequence_terms", "impact", "hgvsp", "hgvsc", "blosum62"
            )
          ),
          ~ unlist(.x)
        )
    )
    
  })
  
  output$infoBoxVariante <- renderUI({
    req(VEP_VarianteInput(), infoGosling())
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
        esVarianteEstudio, altura, traduccion
      ) |> 
      merge( # Añado la info de SpliceAI y BLOSUM62
        VEP_VarianteInput() |> 
          dplyr::select(
            - input
          )
      )
    
    dicClasificacion <- data.frame(
      traduccion = c(
        "Variante patogénica", "Variante probablemente patogénica", 
        "Variante de significado clínico desconocido",
        "Variante probablemente benigna", "Variante benigna",
        "Variante de estudio sin clasificación"
      ),
      Clasificacion = c(
        "Pathogenic", "Likely pathogenic", "Uncertain significance",
        "Likely benign", "Benign",
        "Variante de estudio sin clasificación"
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
        hgvsc = stringr::str_remove(
          string = hgvsc,
          pattern = "^.*?(?=c\\.)" # Todo lo que hay delante del c.
        )
      ) |> 
      dplyr::mutate(
        posiciones = stringr::str_extract_all(
          string = hgvsc,
          pattern = "\\d+" # Todos los números hay delante del c.
        ) |> unlist()
      ) |> 
      dplyr::mutate(
        expl = ifelse(
          test = stringr::str_detect(string = hgvsc, pattern = ">"),
          yes = paste0(
            "Sustitución en la posición ", posiciones[1], " del nucleótido ",
            stringr::str_extract(string = hgvsc, pattern = "([A-Za-z])(?=>)"),
            " por el nucleótido ",
            stringr::str_extract(string = hgvsc, pattern = "(?<=>)([A-Za-z])"),
            "."
          ),
          no = ifelse(
            test = (
              stringr::str_detect(string = hgvsc, pattern = "del") &
                stringr::str_detect(string = hgvsc, pattern = "ins")
            ),
            yes = paste0(
              "Los nucleótidos ", 
              stringr::str_remove(
                string = stringr::str_remove(
                  string = stringr::str_remove(
                    string = stringr::str_remove(
                      string = hgvsc, 
                      pattern = ".*(?=del)" # Borro todo lo de delante de del
                    ),
                    pattern = "del" # Borro el del
                  ),
                  pattern = "(?<=ins).*" # Borro todo lo de delante de ins
                ),
                pattern = "ins" # Borro el ins 
              ), " de la posición ", 
              posiciones |> paste0(collapse = ":"), # Si hay dos pondrá : entre ellos
              " se eliminan y se sustituyen por ",
              string = stringr::str_remove(
                string = stringr::str_remove(
                  string = hgvsc, 
                  pattern = ".*(?=ins)" # Borro todo lo de delante de ins
                ),
                pattern = "ins" # Borro el ins
              )
            ),
            no = ifelse(
              test = stringr::str_detect(string = hgvsc, pattern = "del"),
              yes = paste0(
                "Los nucleótidos ", 
                stringr::str_remove(
                  string = stringr::str_remove(
                    string = hgvsc, 
                    pattern = ".*(?=del)" # Borro todo lo de delante de del
                  ),
                  pattern = "del" # Borro el del
                ),
                " eliminados en la posición ",
                posiciones |> paste0(collapse = ":"), "."
              ),
              no = ifelse(
                test = stringr::str_detect(string = hgvsc, pattern = "ins"),
                yes = paste0(
                  "Los nucleótidos ", 
                  stringr::str_remove(
                    string = stringr::str_remove(
                      string = hgvsc, 
                      pattern = ".*(?=ins)" # Borro todo lo de delante de ins
                    ),
                    pattern = "ins" # Borro el ins
                  ),
                  " insertados en la posición ",
                  posiciones |> paste0(collapse = ":"), "."
                ),
                no = paste0(
                  "Nucleótidos de las posiciones ", 
                  posiciones |> paste0(collapse = ":"), " duplicados."
                )
              )
            )
          )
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
          no = paste0(
            "Cambio proteico ", 
            stringr::str_remove(
              string = hgvsp,
              pattern = "^.*?(?=p\\.)" # Todo lo que hay delante del p.
            )
          )
        )
      ) |> 
      dplyr::pull(
        expl
      )
    
    clasificacion <- dicClasificacion$traduccion[
      dicClasificacion$Clasificacion == info$Clasificacion
    ]
    
    clinVar <- ifelse(
      test = is.na(info$GoldStar),
      yes = "No hay revisión en ClinVar disponible",
      no = ifelse(
        test = info$GoldStar == "Una",
        yes = paste0(
          "Revisión ClinVar: ", info$GoldStar, " estrella"
        ),
        no = paste0(
          "Revisión ClinVar: ", info$GoldStar, " estrellas"
        )
      )
    )
    
    # SpliceAI: https://github.com/Ensembl/VEP_plugins/blob/release/116/SpliceAI.pm
    # browser()
    
    spliceAI <- paste0(
      "Delta score: ",
      info$spliceai |> 
        dplyr::select(
          DS_AG, DS_AL, DS_DG, DS_DL
        ) |> unlist() |> max()
    )
    # Delta score of a variant, defined as the maximum of (DS_AG, DS_AL, DS_DG, DS_DL), 
    # ranges from 0 to 1 and can be interpreted as the probability of the variant being 
    # splice-altering.
    # Explicación de cada delta score: https://folklore.helena.bio/docs/predictors/spliceai
    
    # Explicación BLOSUM62: https://bio.libretexts.org/Bookshelves/Cell_and_Molecular_Biology/Investigations_in_Molecular_Cell_Biology_(O'Connor)/09%3A_Protein_Conservation/9.05%3A_BLOSUM62_scoring_matrix_for_amino_acid_substitutions
    # Tb https://github.com/Ensembl/VEP_plugins/blob/release/116/Blosum62.pm
    blosum <- info |> 
      dplyr::select(
        blosum62
      ) |> 
      dplyr::mutate(
        expl = ifelse(
          test = is.na(blosum62),
          yes = "No aplica calcular la puntación de BLOSUM62",
          no = paste0("Puntuación BLOSUM62: ", info$blosum62)
        )
      ) |> 
      dplyr::pull(
        expl
      )
    
    
    value_box(
      title = "Información sobre la variante de estudio",
      p(
        paste0(
          "Gen ", info$gene_symbol, " - ", info$chr, ":", info$start
        )
      ),
      p(clasificacion),
      p(hgvsc),
      p(hgvsp),
      p(
        paste0(
          "Consecuencia: ", info$consequence_terms, 
          " - Impacto: ", info$impact
        )
      ),
      p(clinVar),
      p(paste0(spliceAI, " - ", blosum))
      # value = paste0(
      #   clasificacion, "\n", hgvsc, "\n", hgvsp, "\n", clinVar
      # )
      
    )
    
  })
  
  VEP <- reactive({
    req(eSummary())
    # req(nrow(eSummary()) > 0) # Por si al filtrar se queda a 0
    # https://rest.ensembl.org/documentation/info/vep_hgvs_post
    # browser()
    
    if(nrow(eSummary()) == 0) return(data.frame())
    
    if(!is.null(input$selectPlugin)) {
      url <- paste0(
        "https://rest.ensembl.org/vep/human/hgvs?hgvs=1&mane=1&",
        paste0(input$selectPlugin, collapse = "&")
      )
      
      variablesSelecionadas <- c(
        "amino_acids", "gene_symbol", "protein_start", "consequence_terms", 
        "impact", "hgvsp", "hgvsc", 
        stringr::str_sub(input$selectPlugin, end = -3) |> tolower()
      )
      
    } else {
      url <- "https://rest.ensembl.org/vep/human/hgvs?hgvs=1&mane=1"
      
      variablesSelecionadas <- c(
        "amino_acids", "gene_symbol", "protein_start", "consequence_terms", 
        "impact", "hgvsp", "hgvsc"
      )
    }
    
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
    
    VEP <- fromJSON(toJSON(httr::content(VEP)))
    
    data <- data.frame()
    
    if(nrow(VEP) > 0) {
      for (i in 1:nrow(VEP)) {
        infoTranscript <- VEP$transcript_consequences[[i]] |> 
          dplyr::filter(
            mane == "MANE_Select"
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
        if("spliceai" %in% variablesSelecionadas) {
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
                ) |> 
                dplyr::mutate_at(
                  vars(
                    variablesSelecionadas[
                      !(variablesSelecionadas %in% c("spliceai", "consequence_terms", "blosum62"))
                    ]
                  ),
                  ~ unlist(.x)
                )
            )
          )
        } else {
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
                dplyr::mutate_at(
                  vars(
                    variablesSelecionadas[
                      !(variablesSelecionadas %in% c("spliceai", "consequence_terms", "blosum62"))
                    ]
                  ),
                  ~ unlist(.x)
                )
            )
          )
          
        }
        
      }
      if ("blosum62" %in% names(data)) {
        data <- data |> 
          dplyr::mutate(
            blosum62 = purrr::map_dbl( # esto es porque había listas de NULL y si hacía unlist() se rompe porque elimina esas listas de NULL
              blosum62,
              ~ if (is.null(.x)) NA_real_ else as.numeric(.x)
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
  #### APIs ####
  
  #### Montar el gráfico ####
  # output$pruebas <- renderTable(VEP_VarianteInput())
  
  infoGosling <- reactive({
    req(eSummary(), VEP(), VEP_VarianteInput())
    # browser()
    
    if(nrow(eSummary()) == 0 | nrow(VEP()) == 0) {
      info <- data.frame()
    } else {
      info <- merge(
        eSummary() |> 
          dplyr::select(
            - GoldStarN
          ) |> 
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
          esVarianteEstudio = hgvsc == unique(VEP_VarianteInput()$hgvsc)
        )
    }
    
    if (is.null(info$esVarianteEstudio)) {
      info <- VEP_VarianteInput() |> 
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
          VEP_VarianteInput() |> 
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
    
    # # Para asignar una altura según la clasificación
    # alturasClas <- c(
    #   "Pathogenic" = -4,
    #   "Likely pathogenic" = -2,
    #   "Uncertain significance" = 0,
    #   "Likely benign" = 2,
    #   "Benign" = 4,
    #   "Variante de estudio sin clasificación" = 0
    # )
    # 
    # traduccionesClas <- c(
    #   "Pathogenic" = "Variante patogénica",
    #   "Likely pathogenic" = "Variante probablemente patogénica",
    #   "Uncertain significance" = "Variante de significado clínico desconocido",
    #   "Likely benign" = "Variante probablemente benigna",
    #   "Benign" = "Variante benigna",
    #   "Variante de estudio sin clasificación" = "Variante de estudio sin clasificación"
    # )
    
    info |> 
      dplyr::mutate(
        chr = paste0("chr", chr) # Gosling necesita el cromosoma con chr delante
      ) |> 
      dplyr::mutate(
        esVarianteEstudio = as.character(esVarianteEstudio)
      ) |> 
      merge(
        # Para asignar una altura según la clasificación
        data.frame(
          Clasificacion = c(
            "Pathogenic", "Likely pathogenic", "Uncertain significance",
            "Likely benign", "Benign", "Variante de estudio sin clasificación"
          ),
          altura = c(seq(from = -4, to = 4, by = 2), 0),
          # Ponemos negativos a los patogénicos y positivos a los benignos y
          # A la de estudio si no tiene clasificación también 0
          traduccion = c(
            "Variante patogénica", "Variante probablemente patogénica",
            "Variante de significado clínico desconocido",
            "Variante probablemente benigna", "Variante benigna",
            "Variante de estudio sin clasificación"
          )
          # Podemos la traducción tb para verla en la leyenda del lollipop
        )
      )
      # dplyr::mutate( # Si comparte dos clasificaciones, hago la media de las alturas
      #   altura = sapply(
      #     stringr::str_split_1(string = Clasificacion, pattern = "/"), 
      #     function(x) {
      #       mean(alturasClas[x])
      #     }
      #   )
      # ) |> 
      #   dplyr::mutate(# ESTO NO ESTÁ ACABADO, AHORA MISMO NO FUNCIONA!!!
      #     traduccion = sapply(
      #       stringr::str_split_1(string = Clasificacion, pattern = "/"),
      #       function(x) {
      #         stringr::str_s
      #       }
      #     ) |> 
      #       paste0(collapse = "/")
      #   )
    
  })
  
  output$graficoLollipop <- renderGosling({
    req(infoGosling())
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
      )
    
    if ("spliceai" %in% names(infoMod)) {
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
          no = as.character(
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
          )
        )
      }
    }
    
    if ("blosum62" %in% names(infoMod)) {
      infoMod <- infoMod |> 
        dplyr::mutate(
          blosumChar = ifelse(
            test = is.na(blosum62),
            yes = "No aplica",
            no = as.character(blosum62)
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
      opacity = 0.5,
      x = visual_channel_x(field = "start", type = "genomic"),
      y = visual_channel_y(
        field = "altura", 
        type = "quantitative",
        domain = c(-5, 6),
        axis = "none"
      ),
      color = visual_channel_color(value = "#838B8B")
    ) 
    # browser()
    
    if ("deltaScore" %in% names(infoMod)) {
      if ("blosumChar" %in% names(infoMod)) {
        # Pones los puntos con las alturas:
        track_puntos <- add_single_track(
          data = track,
          mark = "point",
          x = visual_channel_x(field = "start", type = "genomic"),
          y = visual_channel_y(
            field = "altura", 
            type = "quantitative",
            domain = c(-5, 6),
            axis = "none"
          ),
          color = visual_channel_color( # Adaptado del propio ejemplo de visual_channel_color, en concreto view2_track3_color 
            field = "traduccion",
            type = "nominal",
            domain = c(
              "Variante patogénica", "Variante probablemente patogénica", 
              "Variante de significado clínico desconocido",
              "Variante probablemente benigna", "Variante benigna", 
              "Variante de estudio sin clasificación"
            ),
            legend = TRUE,
            range = c(
              "#8B2323", "#EE6A50", "#FFA07A", "#CAFF70", "#A2CD5A", "#CDB5CD"
            )
          ),
          size = visual_channel_size(
            field = "esVarianteEstudio",
            type = "nominal",
            domain = c("TRUE", "FALSE"),
            legend = FALSE,
            range = c(15, 10)
          ),
          tooltip = visual_channel_tooltips(
            visual_channel_tooltip(
              field = "input",
              type = "nominal",
              alt = "Variante"
            ),
            visual_channel_tooltip(
              field = "traduccion",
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
              alt = "Delta Score"
            ),
            visual_channel_tooltip(
              field = "blosumChar",
              type = "nominal",
              alt = "Puntuación BLOSUM62"
            )
          )
          # opacity = visual_channel_opacity(
          #   field = "GoldStar",
          #   type = "nominal",
          #   domain = c(
          #     "Cuatro", "Tres", "Dos", "Una", "Cero", "No hay revisión disponible"
          #   ),
          #   range = c(seq(from = 1, to = 0.6, by = -0.1), 1)
          # )
        )
      } else {
        # Pones los puntos con las alturas:
        track_puntos <- add_single_track(
          data = track,
          mark = "point",
          x = visual_channel_x(field = "start", type = "genomic"),
          y = visual_channel_y(
            field = "altura", 
            type = "quantitative",
            domain = c(-5, 6),
            axis = "none"
          ),
          color = visual_channel_color( # Adaptado del propio ejemplo de visual_channel_color, en concreto view2_track3_color 
            field = "traduccion",
            type = "nominal",
            domain = c(
              "Variante patogénica", "Variante probablemente patogénica", 
              "Variante de significado clínico desconocido",
              "Variante probablemente benigna", "Variante benigna", 
              "Variante de estudio sin clasificación"
            ),
            legend = TRUE,
            range = c(
              "#8B2323", "#EE6A50", "#FFA07A", "#CAFF70", "#A2CD5A", "#CDB5CD"
            )
          ),
          size = visual_channel_size(
            field = "esVarianteEstudio",
            type = "nominal",
            domain = c("TRUE", "FALSE"),
            legend = FALSE,
            range = c(15, 10)
          ),
          tooltip = visual_channel_tooltips(
            visual_channel_tooltip(
              field = "input",
              type = "nominal",
              alt = "Variante"
            ),
            visual_channel_tooltip(
              field = "traduccion",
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
              alt = "Delta Score"
            )
          )
          # opacity = visual_channel_opacity(
          #   field = "GoldStar",
          #   type = "nominal",
          #   domain = c(
          #     "Cuatro", "Tres", "Dos", "Una", "Cero", "No hay revisión disponible"
          #   ),
          #   range = c(seq(from = 1, to = 0.6, by = -0.1), 1)
          # )
        )
      }
    } else {
      if ("blosumChar" %in% names(infoMod)) {
        # Pones los puntos con las alturas:
        track_puntos <- add_single_track(
          data = track,
          mark = "point",
          x = visual_channel_x(field = "start", type = "genomic"),
          y = visual_channel_y(
            field = "altura", 
            type = "quantitative",
            domain = c(-5, 6),
            axis = "none"
          ),
          color = visual_channel_color( # Adaptado del propio ejemplo de visual_channel_color, en concreto view2_track3_color 
            field = "traduccion",
            type = "nominal",
            domain = c(
              "Variante patogénica", "Variante probablemente patogénica", 
              "Variante de significado clínico desconocido",
              "Variante probablemente benigna", "Variante benigna", 
              "Variante de estudio sin clasificación"
            ),
            legend = TRUE,
            range = c(
              "#8B2323", "#EE6A50", "#FFA07A", "#CAFF70", "#A2CD5A", "#CDB5CD"
            )
          ),
          size = visual_channel_size(
            field = "esVarianteEstudio",
            type = "nominal",
            domain = c("TRUE", "FALSE"),
            legend = FALSE,
            range = c(15, 10)
          ),
          tooltip = visual_channel_tooltips(
            visual_channel_tooltip(
              field = "input",
              type = "nominal",
              alt = "Variante"
            ),
            visual_channel_tooltip(
              field = "traduccion",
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
            )
          )
          # opacity = visual_channel_opacity(
          #   field = "GoldStar",
          #   type = "nominal",
          #   domain = c(
          #     "Cuatro", "Tres", "Dos", "Una", "Cero", "No hay revisión disponible"
          #   ),
          #   range = c(seq(from = 1, to = 0.6, by = -0.1), 1)
          # )
        )
      } else {
        # Pones los puntos con las alturas:
        track_puntos <- add_single_track(
          data = track,
          mark = "point",
          x = visual_channel_x(field = "start", type = "genomic"),
          y = visual_channel_y(
            field = "altura", 
            type = "quantitative",
            domain = c(-5, 6),
            axis = "none"
          ),
          color = visual_channel_color( # Adaptado del propio ejemplo de visual_channel_color, en concreto view2_track3_color 
            field = "traduccion",
            type = "nominal",
            domain = c(
              "Variante patogénica", "Variante probablemente patogénica", 
              "Variante de significado clínico desconocido",
              "Variante probablemente benigna", "Variante benigna", 
              "Variante de estudio sin clasificación"
            ),
            legend = TRUE,
            range = c(
              "#8B2323", "#EE6A50", "#FFA07A", "#CAFF70", "#A2CD5A", "#CDB5CD"
            )
          ),
          size = visual_channel_size(
            field = "esVarianteEstudio",
            type = "nominal",
            domain = c("TRUE", "FALSE"),
            legend = FALSE,
            range = c(15, 10)
          ),
          tooltip = visual_channel_tooltips(
            visual_channel_tooltip(
              field = "input",
              type = "nominal",
              alt = "Variante"
            ),
            visual_channel_tooltip(
              field = "traduccion",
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
            )
          )
          # opacity = visual_channel_opacity(
          #   field = "GoldStar",
          #   type = "nominal",
          #   domain = c(
          #     "Cuatro", "Tres", "Dos", "Una", "Cero", "No hay revisión disponible"
          #   ),
          #   range = c(seq(from = 1, to = 0.6, by = -0.1), 1)
          # )
        )
      }
    }
    
    gosling(
      component_id = "lollipop",
      composed_views = arrange_views(
        assembly = "hg38",
        views = list(
          compose_view(
            multi = TRUE,
            layout = "linear",
            alignment = "overlay",
            tracks = list(track_lineas, track_puntos),
            xDomain = list(
              chromosome = infoGosling()$chr[
                infoGosling()$esVarianteEstudio == TRUE
              ],
              interval = c(
                infoGosling()$start[
                  infoGosling()$esVarianteEstudio == TRUE
                ] - 75, # Precalculadas +-300 pb -> Aquí 20? O cuántas
                infoGosling()$start[
                  infoGosling()$esVarianteEstudio == TRUE
                ] + 75
              )
            ),
            # centerRadius = 0,
            width = 1700,
            height = 300
          )
        ),
        listify = FALSE
      )
    )
    
  })
  #### Montar el gráfico ####
}
#### Server ####

# Run the application 
shinyApp(ui = ui, server = server)
