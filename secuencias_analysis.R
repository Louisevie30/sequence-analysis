# ============================================================
# SHINY APP: Laboratorio 1 - Análisis de Secuencias (ACTCAL)
# Elaborado por: Louisevie Renois
# Docente: Dra Karina Videgain
# ============================================================

library(shiny)
library(shinydashboard)
library(shinyWidgets)
library(DT)
library(ggplot2)
library(dplyr)
library(tidyr)
library(scales)
library(TraMineR)
library(TraMineRextras)
library(foreign)
library(cluster)
library(gmodels)
library(memisc)
library(car)
library(tidyverse)

# ============================================================
# UI
# ============================================================
ui <- dashboardPage(
  skin = "purple",
  
  dashboardHeader(
    title = "Lab 1: Análisis de Secuencias",
    titleWidth = 320
  ),
  
  dashboardSidebar(
    width = 300,
    sidebarMenu(
      menuItem("Inicio", tabName = "inicio", icon = icon("home")),
      menuItem("Carga de Datos", tabName = "data", icon = icon("database")),
      menuItem("Exploración", tabName = "exploracion", icon = icon("search")),
      menuItem("Recodificación", tabName = "recodificacion", icon = icon("edit")),
      menuItem("Análisis de Diferencia de Edad", tabName = "dif_edad", icon = icon("child")),
      menuItem("Distribución por Sexo", tabName = "sexo", icon = icon("venus-mars")),
      menuItem("Histogramas Comparativos", tabName = "histogramas", icon = icon("chart-bar")),
      menuItem("Análisis por Cohorte", tabName = "cohorte", icon = icon("users")),
      menuItem("Sub-bases de Datos", tabName = "subbases", icon = icon("table")),
      menuItem("Análisis de Secuencias (TraMineR)", tabName = "traminer", icon = icon("project-diagram"))
    ),
    
    hr(),
    
    h4("Controles", style = "padding-left: 15px;"),
    
    actionButton("load_actcal", "Cargar Base ACTCAL", 
                 icon = icon("database"), 
                 class = "btn-primary",
                 style = "margin: 15px; width: 85%;"),
    
    hr(),
    
    h5("Información", style = "padding-left: 15px; color: #aaa;"),
    p("Base: actcal (TraMineR)", style = "padding-left: 15px; color: #aaa; font-size: 12px;"),
    p("2000 casos, 24 variables", style = "padding-left: 15px; color: #aaa; font-size: 12px;")
  ),
  
  dashboardBody(
    tags$head(
      tags$style(HTML("
        .content-wrapper { background-color: #f4f6f9; }
        .box { border-top: 3px solid #605ca8; }
        .nav-tabs-custom > .nav-tabs > li.active { border-top-color: #605ca8; }
        .shiny-bound-output { height: auto !important; }
        .info-box { min-height: 80px; }
        .info-box-icon { height: 80px; line-height: 80px; }
        .info-box-content { padding-top: 15px; padding-bottom: 15px; }
      "))
    ),
    
    tabItems(
      # ============================================================
      # TAB: INICIO
      # ============================================================
      tabItem(tabName = "inicio",
              fluidRow(
                box(
                  title = "Laboratorio 1: Análisis de Secuencias", width = 12,
                  solidHeader = TRUE, status = "primary",
                  h2("Bienvenido al Análisis de la Base ACTCAL"),
                  p("Esta aplicación Shiny permite realizar el análisis completo de la base de datos ",
                    strong("actcal"), " incluida en el paquete ", strong("TraMineR"), "."),
                  br(),
                  h4("Contenido del Laboratorio:"),
                  tags$ul(
                    tags$li(strong("Carga de Datos:"), " Dimensiones y estructura de la base"),
                    tags$li(strong("Exploración:"), " Análisis de variables y valores negativos"),
                    tags$li(strong("Recodificación:"), " Creación de variables 'old', 'young' y manejo de NA"),
                    tags$li(strong("Diferencia de Edad:"), " Variable 'dif' y su distribución"),
                    tags$li(strong("Distribución por Sexo:"), " Medidas de posición por sexo"),
                    tags$li(strong("Histogramas Comparativos:"), " Edad del hijo según número de hijos"),
                    tags$li(strong("Análisis por Cohorte:"), " Variable cohorte y distribución"),
                    tags$li(strong("Sub-bases:"), " Creación de sub-conjuntos de datos"),
                    tags$li(strong("TraMineR:"), " Análisis de secuencias de actividad laboral")
                  ),
                  br(),
                  div(
                    style = "background-color: #e8eaf6; padding: 15px; border-radius: 5px;",
                    h4("Instrucciones:"),
                    p("1. Haz clic en 'Cargar Base ACTCAL' en el panel lateral"),
                    p("2. Navega por las pestañas para explorar cada análisis"),
                    p("3. Los resultados se actualizan automáticamente")
                  )
                )
              )
      ),
      
      # ============================================================
      # TAB: CARGA DE DATOS
      # ============================================================
      tabItem(tabName = "data",
              fluidRow(
                infoBoxOutput("n_casos", width = 3),
                infoBoxOutput("n_variables", width = 3),
                infoBoxOutput("n_missing", width = 3),
                infoBoxOutput("n_complete", width = 3)
              ),
              
              fluidRow(
                box(
                  title = "Vista Previa de Datos", width = 12,
                  solidHeader = TRUE, status = "primary",
                  DTOutput("data_table")
                )
              ),
              
              fluidRow(
                box(
                  title = "Estructura de Variables (Columnas 2-8)", width = 6,
                  solidHeader = TRUE, status = "info",
                  verbatimTextOutput("data_structure")
                ),
                box(
                  title = "Resumen Estadístico", width = 6,
                  solidHeader = TRUE, status = "warning",
                  verbatimTextOutput("data_summary")
                )
              )
      ),
      
      # ============================================================
      # TAB: EXPLORACIÓN
      # ============================================================
      tabItem(tabName = "exploracion",
              fluidRow(
                box(
                  title = "Análisis de Valores Negativos", width = 12,
                  solidHeader = TRUE, status = "danger",
                  p("Las variables ", strong("aoldki00"), " y ", strong("ayouki00"), 
                    " presentan valores negativos que representan:"),
                  tags$ul(
                    tags$li(strong("-3:"), " No hay datos disponibles (no hay hijos en el hogar)"),
                    tags$li(strong("-2:"), " La persona no respondió")
                  )
                )
              ),
              
              fluidRow(
                box(
                  title = "Tabla: ayouki00 (Edad del hijo más joven)", width = 6,
                  solidHeader = TRUE, status = "primary",
                  DTOutput("tabla_ayouki")
                ),
                box(
                  title = "Tabla: aoldki00 (Edad del hijo más viejo)", width = 6,
                  solidHeader = TRUE, status = "primary",
                  DTOutput("tabla_aoldki")
                )
              ),
              
              fluidRow(
                box(
                  title = "Distribución de Variables Clave", width = 12,
                  solidHeader = TRUE, status = "info",
                  selectInput("var_explore", "Seleccionar Variable:",
                              choices = c("age00", "birthy", "nbkid00", "ayouki00", "aoldki00", "sex"),
                              selected = "age00"),
                  plotOutput("explore_plot", height = "400px")
                )
              )
      ),
      
      # ============================================================
      # TAB: RECODIFICACIÓN
      # ============================================================
      tabItem(tabName = "recodificacion",
              fluidRow(
                box(
                  title = "Recodificación de Variables", width = 12,
                  solidHeader = TRUE, status = "primary",
                  p("Se crean dos nuevas variables (", strong("old"), " y ", strong("young"), 
                    ") donde los valores negativos se recodifican como ", strong("NA"), ".")
                )
              ),
              
              fluidRow(
                box(
                  title = "Variable: young (de ayouki00)", width = 6,
                  solidHeader = TRUE, status = "info",
                  h4("Tabla de recodificación:"),
                  DTOutput("tabla_young_recod"),
                  hr(),
                  h4("Distribución de young:"),
                  DTOutput("tabla_young_dist")
                ),
                box(
                  title = "Variable: old (de aoldki00)", width = 6,
                  solidHeader = TRUE, status = "info",
                  h4("Tabla de recodificación:"),
                  DTOutput("tabla_old_recod"),
                  hr(),
                  h4("Distribución de old:"),
                  DTOutput("tabla_old_dist")
                )
              ),
              
              fluidRow(
                box(
                  title = "Comparación: Original vs Recodificada", width = 12,
                  solidHeader = TRUE, status = "success",
                  plotOutput("recod_comparison", height = "500px")
                )
              )
      ),
      
      # ============================================================
      # TAB: DIFERENCIA DE EDAD
      # ============================================================
      tabItem(tabName = "dif_edad",
              fluidRow(
                box(
                  title = "Variable 'dif' = old - young", width = 12,
                  solidHeader = TRUE, status = "primary",
                  p("Diferencia de edad entre el hijo más grande y el más pequeño del hogar.")
                )
              ),
              
              fluidRow(
                valueBoxOutput("dif_mean", width = 3),
                valueBoxOutput("dif_median", width = 3),
                valueBoxOutput("dif_min", width = 3),
                valueBoxOutput("dif_max", width = 3)
              ),
              
              fluidRow(
                box(
                  title = "Distribución de 'dif' (Original)", width = 6,
                  solidHeader = TRUE, status = "warning",
                  plotOutput("dif_boxplot", height = "400px"),
                  br(),
                  h4("Tabla de frecuencias:"),
                  DTOutput("dif_tabla")
                ),
                box(
                  title = "Análisis de Ceros", width = 6,
                  solidHeader = TRUE, status = "danger",
                  p("La variable presenta muchos ceros debido a:"),
                  tags$ul(
                    tags$li("Hogares con solo 1 hijo"),
                    tags$li("Hogares con 2 hijos de la misma edad")
                  ),
                  br(),
                  h4("Tabla: dif vs nbkid00"),
                  DTOutput("dif_nbkid_tabla")
                )
              ),
              
              fluidRow(
                box(
                  title = "Variable 'dif_r' (Recodificada)", width = 12,
                  solidHeader = TRUE, status = "success",
                  p("Se recodifican como ", strong("NA"), " los casos donde dif=0 y nbkid00=1 (solo un hijo)."),
                  br(),
                  plotOutput("dif_r_boxplot", height = "400px"),
                  br(),
                  h4("Tabla de frecuencias de dif_r:"),
                  DTOutput("dif_r_tabla")
                )
              ),
              
              fluidRow(
                box(
                  title = "Diferencia de Años (2 hijos)", width = 12,
                  solidHeader = TRUE, status = "info",
                  h4("Cuando se tuvieron 2 hijos:"),
                  verbatimTextOutput("difage_2_result")
                )
              )
      ),
      
      # ============================================================
      # TAB: DISTRIBUCIÓN POR SEXO
      # ============================================================
      tabItem(tabName = "sexo",
              fluidRow(
                box(
                  title = "Medidas de Posición por Sexo (Año 2000)", width = 12,
                  solidHeader = TRUE, status = "primary",
                  DTOutput("sexo_stats")
                )
              ),
              
              fluidRow(
                box(
                  title = "Distribución de Edad por Sexo", width = 6,
                  solidHeader = TRUE, status = "info",
                  plotOutput("sexo_boxplot", height = "400px")
                ),
                box(
                  title = "Histograma de Edad por Sexo", width = 6,
                  solidHeader = TRUE, status = "warning",
                  plotOutput("sexo_histogram", height = "400px")
                )
              ),
              
              fluidRow(
                box(
                  title = "Comparación de Distribuciones", width = 12,
                  solidHeader = TRUE, status = "success",
                  plotOutput("sexo_density", height = "400px")
                )
              )
      ),
      
      # ============================================================
      # TAB: HISTOGRAMAS COMPARATIVOS
      # ============================================================
      tabItem(tabName = "histogramas",
              fluidRow(
                box(
                  title = "Histogramas Comparativos", width = 12,
                  solidHeader = TRUE, status = "primary",
                  p("Comparación de la edad del hijo según el número de hijos en el hogar.")
                )
              ),
              
              fluidRow(
                box(
                  title = "Edad del hijo (1 hijo) - Color Rojo", width = 6,
                  solidHeader = TRUE, status = "danger",
                  plotOutput("hist_1hijo", height = "450px"),
                  br(),
                  p(strong("Base:"), " actcal_h1 (", textOutput("dim_h1", inline = TRUE), " casos)")
                ),
                box(
                  title = "Edad del hijo menor (2 hijos) - Color Verde", width = 6,
                  solidHeader = TRUE, status = "success",
                  plotOutput("hist_2hijos", height = "450px"),
                  br(),
                  p(strong("Base:"), " actcal_h2 (", textOutput("dim_h2", inline = TRUE), " casos)")
                )
              ),
              
              fluidRow(
                box(
                  title = "Comparación Superpuesta", width = 12,
                  solidHeader = TRUE, status = "info",
                  plotOutput("hist_combined", height = "500px")
                )
              )
      ),
      
      # ============================================================
      # TAB: ANÁLISIS POR COHORTE
      # ============================================================
      tabItem(tabName = "cohorte",
              fluidRow(
                box(
                  title = "Creación de Variable Cohorte", width = 12,
                  solidHeader = TRUE, status = "primary",
                  p("Variable ", strong("cohorte"), " creada a partir de ", strong("birthy"), ":"),
                  tags$ul(
                    tags$li(strong("1911-1979:"), " Nacidos antes de 1980"),
                    tags$li(strong("1980 y más:"), " Nacidos en 1980 o después")
                  )
                )
              ),
              
              fluidRow(
                box(
                  title = "Tabla de Cohorte", width = 6,
                  solidHeader = TRUE, status = "info",
                  DTOutput("cohorte_tabla")
                ),
                box(
                  title = "Gráfico de Barras", width = 6,
                  solidHeader = TRUE, status = "warning",
                  plotOutput("cohorte_barras", height = "400px")
                )
              ),
              
              fluidRow(
                box(
                  title = "Número de Hijos por Cohorte (Frecuencias Absolutas)", width = 6,
                  solidHeader = TRUE, status = "success",
                  DTOutput("nbkid_cohorte_abs")
                ),
                box(
                  title = "Número de Hijos por Cohorte (Frecuencias Relativas)", width = 6,
                  solidHeader = TRUE, status = "success",
                  DTOutput("nbkid_cohorte_rel")
                )
              ),
              
              fluidRow(
                box(
                  title = "Boxplot: Número de Hijos por Cohorte", width = 12,
                  solidHeader = TRUE, status = "danger",
                  plotOutput("cohorte_boxplot", height = "450px")
                )
              )
      ),
      
      # ============================================================
      # TAB: SUB-BASES DE DATOS
      # ============================================================
      tabItem(tabName = "subbases",
              fluidRow(
                box(
                  title = "Sub-base 1: Mujeres nacidas antes de 1980", width = 6,
                  solidHeader = TRUE, status = "primary",
                  p("Filtro: ", code("sex == 'woman' & birthy < 1980")),
                  br(),
                  h4("Dimensiones:"),
                  verbatimTextOutput("sub1_dim"),
                  br(),
                  h4("Verificación (birthy):"),
                  DTOutput("sub1_birthy_tabla"),
                  br(),
                  h4("Vista previa:"),
                  DTOutput("sub1_preview")
                ),
                box(
                  title = "Sub-base 2: 13 variables (idhous00 + jan00-dec00)", width = 6,
                  solidHeader = TRUE, status = "info",
                  p("Variables: ", code("idhous00, jan00, feb00, ..., dec00")),
                  br(),
                  h4("Dimensiones:"),
                  verbatimTextOutput("sub2_dim"),
                  br(),
                  h4("Estructura:"),
                  verbatimTextOutput("sub2_str"),
                  br(),
                  h4("Vista previa:"),
                  DTOutput("sub2_preview")
                )
              )
      ),
      
      # ============================================================
      # TAB: TRAMINER - ANÁLISIS DE SECUENCIAS
      # ============================================================
      tabItem(tabName = "traminer",
              fluidRow(
                box(
                  title = "Análisis de Secuencias con TraMineR", width = 12,
                  solidHeader = TRUE, status = "primary",
                  p("Análisis de las secuencias de actividad laboral (enero a diciembre 2000).")
                )
              ),
              
              fluidRow(
                box(
                  title = "Definición del Alfabeto", width = 6,
                  solidHeader = TRUE, status = "info",
                  verbatimTextOutput("traminer_alphabet")
                ),
                box(
                  title = "Estados y Etiquetas", width = 6,
                  solidHeader = TRUE, status = "info",
                  verbatimTextOutput("traminer_states")
                )
              ),
              
              fluidRow(
                box(
                  title = "Objeto de Secuencias", width = 12,
                  solidHeader = TRUE, status = "warning",
                  verbatimTextOutput("traminer_summary")
                )
              ),
              
              fluidRow(
                box(
                  title = "Gráfico de Secuencias (muestra)", width = 12,
                  solidHeader = TRUE, status = "success",
                  plotOutput("traminer_plot", height = "600px")
                )
              ),
              
              fluidRow(
                box(
                  title = "Frecuencias de Estados", width = 6,
                  solidHeader = TRUE, status = "primary",
                  plotOutput("traminer_freq", height = "400px")
                ),
                box(
                  title = "Transiciones", width = 6,
                  solidHeader = TRUE, status = "primary",
                  plotOutput("traminer_trans", height = "400px")
                )
              )
      )
    )
  )
)

# ============================================================
# SERVER
# ============================================================
server <- function(input, output, session) {
  
  # ---------------------------------------------------------
  # REACTIVE: Carga de datos actcal
  # ---------------------------------------------------------
  actcal_data <- eventReactive(input$load_actcal, {
    data(actcal)
    df <- actcal
    
    showNotification("Base ACTCAL cargada correctamente (2000 casos, 24 variables)", 
                     type = "message", duration = 5)
    
    df
  }, ignoreNULL = FALSE)
  
  # ---------------------------------------------------------
  # REACTIVE: Datos procesados (con recodificaciones)
  # ---------------------------------------------------------
  actcal_proc <- reactive({
    req(actcal_data())
    df <- actcal_data()
    
    # Recodificación de young (de ayouki00)
    df$young <- ifelse(df$ayouki00 < 0, NA, df$ayouki00)
    
    # Recodificación de old (de aoldki00)
    df$old <- ifelse(df$aoldki00 < 0, NA, df$aoldki00)
    
    # Variable dif
    df$dif <- df$old - df$young
    
    # Recodificar nbkid00 negativos
    df$nbkid00 <- ifelse(df$nbkid00 < 0, NA, df$nbkid00)
    
    # Variable dif_r (recodificada)
    df$dif_r <- df$dif
    df$dif_r[df$dif_r == 0 & df$nbkid00 == 1] <- NA
    
    # Variable cohorte
    df$cohorte <- ifelse(df$birthy < 1980, "1911-1979", "1980 y más")
    df$cohorte <- factor(df$cohorte, levels = c("1911-1979", "1980 y más"))
    
    df
  })
  
  # ---------------------------------------------------------
  # REACTIVE: Sub-bases
  # ---------------------------------------------------------
  actcal_h1 <- reactive({
    req(actcal_proc())
    actcal_proc()[actcal_proc()$nbkid00 == 1, ]
  })
  
  actcal_h2 <- reactive({
    req(actcal_proc())
    actcal_proc()[actcal_proc()$nbkid00 == 2, ]
  })
  
  actcalM80 <- reactive({
    req(actcal_proc())
    actcal_proc()[actcal_proc()$sex == "woman" & actcal_proc()$birthy < 1980, ]
  })
  
  actcal_t13 <- reactive({
    req(actcal_proc())
    actcal_proc()[, c(1, 13:24)]
  })
  
  # ---------------------------------------------------------
  # OUTPUTS: INICIO (vacío, solo UI)
  # ---------------------------------------------------------
  
  # ---------------------------------------------------------
  # OUTPUTS: CARGA DE DATOS
  # ---------------------------------------------------------
  output$n_casos <- renderInfoBox({
    req(actcal_data())
    infoBox(
      "Casos", nrow(actcal_data()),
      icon = icon("users"), color = "aqua"
    )
  })
  
  output$n_variables <- renderInfoBox({
    req(actcal_data())
    infoBox(
      "Variables", ncol(actcal_data()),
      icon = icon("list"), color = "purple"
    )
  })
  
  output$n_missing <- renderInfoBox({
    req(actcal_data())
    n_na <- sum(is.na(actcal_data()))
    infoBox(
      "Valores NA", n_na,
      icon = icon("exclamation-circle"), color = "yellow"
    )
  })
  
  output$n_complete <- renderInfoBox({
    req(actcal_data())
    n_comp <- sum(complete.cases(actcal_data()))
    infoBox(
      "Casos Completos", n_comp,
      icon = icon("check-circle"), color = "green"
    )
  })
  
  output$data_table <- renderDT({
    req(actcal_data())
    datatable(actcal_data(), 
              options = list(pageLength = 10, scrollX = TRUE),
              rownames = FALSE)
  })
  
  output$data_structure <- renderPrint({
    req(actcal_data())
    str(actcal_data()[, 2:8])
  })
  
  output$data_summary <- renderPrint({
    req(actcal_data())
    summary(actcal_data())
  })
  
  # ---------------------------------------------------------
  # OUTPUTS: EXPLORACIÓN
  # ---------------------------------------------------------
  output$tabla_ayouki <- renderDT({
    req(actcal_data())
    tab <- table(actcal_data()$ayouki00, useNA = "ifany")
    df_tab <- as.data.frame(tab)
    colnames(df_tab) <- c("ayouki00", "Frecuencia")
    datatable(df_tab, options = list(pageLength = 15), rownames = FALSE)
  })
  
  output$tabla_aoldki <- renderDT({
    req(actcal_data())
    tab <- table(actcal_data()$aoldki00, useNA = "ifany")
    df_tab <- as.data.frame(tab)
    colnames(df_tab) <- c("aoldki00", "Frecuencia")
    datatable(df_tab, options = list(pageLength = 15), rownames = FALSE)
  })
  
  output$explore_plot <- renderPlot({
    req(actcal_data())
    df <- actcal_data()
    var <- input$var_explore
    
    if (var %in% c("sex", "nbkid00")) {
      # Variable categórica
      ggplot(df, aes_string(x = var, fill = var)) +
        geom_bar(alpha = 0.8) +
        theme_minimal() +
        labs(title = paste("Distribución de", var),
             x = var, y = "Frecuencia") +
        theme(legend.position = "none",
              plot.title = element_text(face = "bold", hjust = 0.5))
    } else {
      # Variable numérica
      ggplot(df, aes_string(x = var)) +
        geom_histogram(bins = 30, fill = "steelblue", alpha = 0.7, color = "black") +
        geom_vline(aes_string(xintercept = paste("mean(", var, ", na.rm = TRUE)")),
                   color = "red", linetype = "dashed", size = 1) +
        theme_minimal() +
        labs(title = paste("Distribución de", var),
             subtitle = "Línea roja = media",
             x = var, y = "Frecuencia") +
        theme(plot.title = element_text(face = "bold", hjust = 0.5),
              plot.subtitle = element_text(hjust = 0.5))
    }
  }, height = 400, width = 700, res = 96)
  
  # ---------------------------------------------------------
  # OUTPUTS: RECODIFICACIÓN
  # ---------------------------------------------------------
  output$tabla_young_recod <- renderDT({
    req(actcal_data())
    df <- actcal_data()
    tab <- table(df$ayouki00, ifelse(df$ayouki00 < 0, "NA", df$ayouki00), useNA = "ifany")
    df_tab <- as.data.frame.matrix(tab)
    df_tab$ayouki00_original <- rownames(df_tab)
    df_tab <- df_tab[, c(ncol(df_tab), 1:(ncol(df_tab)-1))]
    datatable(df_tab, options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE)
  })
  
  output$tabla_young_dist <- renderDT({
    req(actcal_proc())
    tab <- table(actcal_proc()$young, useNA = "ifany")
    df_tab <- as.data.frame(tab)
    colnames(df_tab) <- c("young", "Frecuencia")
    datatable(df_tab, options = list(pageLength = 15), rownames = FALSE)
  })
  
  output$tabla_old_recod <- renderDT({
    req(actcal_data())
    df <- actcal_data()
    tab <- table(df$aoldki00, ifelse(df$aoldki00 < 0, "NA", df$aoldki00), useNA = "ifany")
    df_tab <- as.data.frame.matrix(tab)
    df_tab$aoldki00_original <- rownames(df_tab)
    df_tab <- df_tab[, c(ncol(df_tab), 1:(ncol(df_tab)-1))]
    datatable(df_tab, options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE)
  })
  
  output$tabla_old_dist <- renderDT({
    req(actcal_proc())
    tab <- table(actcal_proc()$old, useNA = "ifany")
    df_tab <- as.data.frame(tab)
    colnames(df_tab) <- c("old", "Frecuencia")
    datatable(df_tab, options = list(pageLength = 15), rownames = FALSE)
  })
  
  output$recod_comparison <- renderPlot({
    req(actcal_proc())
    df <- actcal_proc()
    
    p1 <- ggplot(df, aes(x = young)) +
      geom_histogram(bins = 20, fill = "steelblue", alpha = 0.7, color = "black") +
      theme_minimal() +
      labs(title = "young (recodificada de ayouki00)", x = "Edad", y = "Frecuencia")
    
    p2 <- ggplot(df, aes(x = old)) +
      geom_histogram(bins = 20, fill = "coral", alpha = 0.7, color = "black") +
      theme_minimal() +
      labs(title = "old (recodificada de aoldki00)", x = "Edad", y = "Frecuencia")
    
    gridExtra::grid.arrange(p1, p2, ncol = 2,
                            top = grid::textGrob("Comparación: Variables Recodificadas", 
                                                 gp = grid::gpar(fontsize = 16, fontface = "bold")))
  }, height = 500, width = 900, res = 96)
  
  # ---------------------------------------------------------
  # OUTPUTS: DIFERENCIA DE EDAD
  # ---------------------------------------------------------
  output$dif_mean <- renderValueBox({
    req(actcal_proc())
    valueBox(
      round(mean(actcal_proc()$dif, na.rm = TRUE), 2), "Media",
      icon = icon("calculator"), color = "blue"
    )
  })
  
  output$dif_median <- renderValueBox({
    req(actcal_proc())
    valueBox(
      round(median(actcal_proc()$dif, na.rm = TRUE), 2), "Mediana",
      icon = icon("balance-scale"), color = "green"
    )
  })
  
  output$dif_min <- renderValueBox({
    req(actcal_proc())
    valueBox(
      min(actcal_proc()$dif, na.rm = TRUE), "Mínimo",
      icon = icon("arrow-down"), color = "yellow"
    )
  })
  
  output$dif_max <- renderValueBox({
    req(actcal_proc())
    valueBox(
      max(actcal_proc()$dif, na.rm = TRUE), "Máximo",
      icon = icon("arrow-up"), color = "red"
    )
  })
  
  output$dif_boxplot <- renderPlot({
    req(actcal_proc())
    df <- data.frame(dif = actcal_proc()$dif)
    
    ggplot(df, aes(y = dif)) +
      geom_boxplot(fill = "darkblue", alpha = 0.7, color = "black") +
      coord_flip() +
      theme_minimal() +
      labs(title = "Distribución de la diferencia de edad\nentre el hijo mayor y el menor",
           y = "Años de diferencia", x = "") +
      theme(plot.title = element_text(face = "bold", hjust = 0.5),
            axis.text.y = element_blank(),
            axis.ticks.y = element_blank())
  }, height = 400, width = 600, res = 96)
  
  output$dif_tabla <- renderDT({
    req(actcal_proc())
    tab <- table(actcal_proc()$dif, useNA = "ifany")
    df_tab <- as.data.frame(tab)
    colnames(df_tab) <- c("dif", "Frecuencia")
    datatable(df_tab, options = list(pageLength = 15), rownames = FALSE)
  })
  
  output$dif_nbkid_tabla <- renderDT({
    req(actcal_proc())
    tab <- table(actcal_proc()$dif, actcal_proc()$nbkid00, useNA = "ifany")
    df_tab <- as.data.frame.matrix(tab)
    df_tab$dif <- rownames(df_tab)
    df_tab <- df_tab[, c(ncol(df_tab), 1:(ncol(df_tab)-1))]
    datatable(df_tab, options = list(pageLength = 15, scrollX = TRUE), rownames = FALSE)
  })
  
  output$dif_r_boxplot <- renderPlot({
    req(actcal_proc())
    df <- data.frame(dif_r = actcal_proc()$dif_r)
    
    ggplot(df, aes(y = dif_r)) +
      geom_boxplot(fill = "darkgreen", alpha = 0.7, color = "black") +
      coord_flip() +
      theme_minimal() +
      labs(title = "dif_r: Diferencia de edad recodificada\n(NA cuando dif=0 y nbkid00=1)",
           y = "Años de diferencia", x = "") +
      theme(plot.title = element_text(face = "bold", hjust = 0.5),
            axis.text.y = element_blank(),
            axis.ticks.y = element_blank())
  }, height = 400, width = 600, res = 96)
  
  output$dif_r_tabla <- renderDT({
    req(actcal_proc())
    tab <- table(actcal_proc()$dif_r, useNA = "ifany")
    df_tab <- as.data.frame(tab)
    colnames(df_tab) <- c("dif_r", "Frecuencia")
    datatable(df_tab, options = list(pageLength = 15), rownames = FALSE)
  })
  
  output$difage_2_result <- renderPrint({
    req(actcal_proc())
    df <- actcal_proc()
    
    minage_2 <- min(subset(df$dif, df$nbkid00 == 2), na.rm = TRUE)
    maxage_2 <- max(subset(df$dif, df$nbkid00 == 2), na.rm = TRUE)
    difage_2 <- maxage_2 - minage_2
    
    cat("=== DIFERENCIA DE AÑOS (2 HIJOS) ===\n\n")
    cat("Edad mínima del hijo mayor:", minage_2, "años\n")
    cat("Edad máxima del hijo mayor:", maxage_2, "años\n")
    cat("Diferencia máxima:", difage_2, "años\n")
  })
  
  # ---------------------------------------------------------
  # OUTPUTS: DISTRIBUCIÓN POR SEXO
  # ---------------------------------------------------------
  output$sexo_stats <- renderDT({
    req(actcal_proc())
    
    stats <- actcal_proc() %>% 
      group_by(sex) %>% 
      summarise(
        Min = min(age00, na.rm = TRUE),
        Promedio = round(mean(age00, na.rm = TRUE), 2),
        SD = round(sd(age00, na.rm = TRUE), 2),
        `1st Qu.` = quantile(age00, 0.25, na.rm = TRUE),
        Mediana = quantile(age00, 0.50, na.rm = TRUE),
        `3rd Qu.` = quantile(age00, 0.75, na.rm = TRUE),
        Max = max(age00, na.rm = TRUE),
        `NA's` = sum(is.na(age00))
      )
    
    datatable(stats, options = list(pageLength = 10), rownames = FALSE)
  })
  
  output$sexo_boxplot <- renderPlot({
    req(actcal_proc())
    
    ggplot(actcal_proc(), aes(x = sex, y = age00, fill = sex)) +
      geom_boxplot(alpha = 0.7, color = "black") +
      scale_fill_manual(values = c("woman" = "pink", "man" = "lightblue")) +
      theme_minimal() +
      labs(title = "Distribución de Edad por Sexo (Año 2000)",
           x = "Sexo", y = "Edad") +
      theme(legend.position = "none",
            plot.title = element_text(face = "bold", hjust = 0.5))
  }, height = 400, width = 500, res = 96)
  
  output$sexo_histogram <- renderPlot({
    req(actcal_proc())
    
    ggplot(actcal_proc(), aes(x = age00, fill = sex)) +
      geom_histogram(bins = 25, alpha = 0.6, color = "black", position = "identity") +
      scale_fill_manual(values = c("woman" = "pink", "man" = "lightblue")) +
      facet_wrap(~sex, ncol = 1) +
      theme_minimal() +
      labs(title = "Histograma de Edad por Sexo",
           x = "Edad", y = "Frecuencia") +
      theme(plot.title = element_text(face = "bold", hjust = 0.5))
  }, height = 400, width = 500, res = 96)
  
  output$sexo_density <- renderPlot({
    req(actcal_proc())
    
    ggplot(actcal_proc(), aes(x = age00, fill = sex, color = sex)) +
      geom_density(alpha = 0.4, size = 1) +
      scale_fill_manual(values = c("woman" = "pink", "man" = "lightblue")) +
      scale_color_manual(values = c("woman" = "red", "man" = "blue")) +
      theme_minimal() +
      labs(title = "Densidad de Edad por Sexo",
           x = "Edad", y = "Densidad") +
      theme(plot.title = element_text(face = "bold", hjust = 0.5))
  }, height = 400, width = 700, res = 96)
  
  # ---------------------------------------------------------
  # OUTPUTS: HISTOGRAMAS COMPARATIVOS
  # ---------------------------------------------------------
  output$dim_h1 <- renderText({
    req(actcal_h1())
    nrow(actcal_h1())
  })
  
  output$dim_h2 <- renderText({
    req(actcal_h2())
    nrow(actcal_h2())
  })
  
  output$hist_1hijo <- renderPlot({
    req(actcal_h1())
    
    ggplot(actcal_h1(), aes(x = old)) +
      geom_histogram(bins = 15, fill = "red", alpha = 0.7, 
                     color = "darkred", linewidth = 0.5) +
      theme_minimal() +
      labs(title = "Edad del hijo cuando se tuvo un solo hijo",
           x = "Edad", y = "Número de casos") +
      theme(plot.title = element_text(face = "bold", hjust = 0.5, size = 14))
  }, height = 450, width = 500, res = 96)
  
  output$hist_2hijos <- renderPlot({
    req(actcal_h2())
    
    ggplot(actcal_h2(), aes(x = young)) +
      geom_histogram(bins = 15, fill = "green", alpha = 0.7, 
                     color = "darkgreen", linewidth = 0.5) +
      theme_minimal() +
      labs(title = "Edad del hijo menor cuando se tuvieron 2 hijos",
           x = "Edad", y = "Número de casos") +
      theme(plot.title = element_text(face = "bold", hjust = 0.5, size = 14))
  }, height = 450, width = 500, res = 96)
  
  output$hist_combined <- renderPlot({
    req(actcal_h1(), actcal_h2())
    
    df1 <- data.frame(edad = actcal_h1()$old, grupo = "1 hijo (old)")
    df2 <- data.frame(edad = actcal_h2()$young, grupo = "2 hijos (young)")
    df_comb <- rbind(df1, df2)
    
    ggplot(df_comb, aes(x = edad, fill = grupo)) +
      geom_histogram(bins = 20, alpha = 0.6, color = "black", position = "identity") +
      scale_fill_manual(values = c("1 hijo (old)" = "red", "2 hijos (young)" = "green")) +
      theme_minimal() +
      labs(title = "Comparación: Edad del hijo según número de hijos",
           x = "Edad", y = "Número de casos", fill = "Grupo") +
      theme(plot.title = element_text(face = "bold", hjust = 0.5, size = 14),
            legend.position = "top")
  }, height = 500, width = 800, res = 96)
  
  # ---------------------------------------------------------
  # OUTPUTS: ANÁLISIS POR COHORTE
  # ---------------------------------------------------------
  output$cohorte_tabla <- renderDT({
    req(actcal_proc())
    tab <- table(actcal_proc()$cohorte, useNA = "ifany")
    df_tab <- as.data.frame(tab)
    colnames(df_tab) <- c("Cohorte", "Frecuencia")
    df_tab$Porcentaje <- round(df_tab$Frecuencia / sum(df_tab$Frecuencia) * 100, 2)
    datatable(df_tab, options = list(pageLength = 10), rownames = FALSE)
  })
  
  output$cohorte_barras <- renderPlot({
    req(actcal_proc())
    
    ggplot(actcal_proc(), aes(x = cohorte, fill = cohorte)) +
      geom_bar(alpha = 0.8, color = "black") +
      scale_fill_manual(values = c("1911-1979" = "steelblue", "1980 y más" = "coral")) +
      geom_text(stat = "count", aes(label = ..count..), vjust = -0.5, size = 5) +
      theme_minimal() +
      labs(title = "Distribución por Cohorte",
           x = "Cohorte", y = "Frecuencia") +
      theme(legend.position = "none",
            plot.title = element_text(face = "bold", hjust = 0.5, size = 14))
  }, height = 400, width = 500, res = 96)
  
  output$nbkid_cohorte_abs <- renderDT({
    req(actcal_proc())
    tab <- table(actcal_proc()$nbkid00, actcal_proc()$cohorte, useNA = "ifany")
    df_tab <- as.data.frame.matrix(tab)
    df_tab$nbkid00 <- rownames(df_tab)
    df_tab <- df_tab[, c(ncol(df_tab), 1:(ncol(df_tab)-1))]
    datatable(df_tab, options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE)
  })
  
  output$nbkid_cohorte_rel <- renderDT({
    req(actcal_proc())
    tab <- prop.table(table(actcal_proc()$nbkid00, actcal_proc()$cohorte), margin = 2)
    df_tab <- as.data.frame.matrix(round(tab, 3))
    df_tab$nbkid00 <- rownames(df_tab)
    df_tab <- df_tab[, c(ncol(df_tab), 1:(ncol(df_tab)-1))]
    datatable(df_tab, options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE)
  })
  
  output$cohorte_boxplot <- renderPlot({
    req(actcal_proc())
    
    ggplot(actcal_proc(), aes(x = cohorte, y = nbkid00, fill = cohorte)) +
      geom_boxplot(alpha = 0.7, color = "black") +
      scale_fill_manual(values = c("1911-1979" = "steelblue", "1980 y más" = "coral")) +
      theme_minimal() +
      labs(title = "Distribución por Cohorte del Número de Hijos",
           x = "Cohorte", y = "Número de Hijos") +
      theme(legend.position = "none",
            plot.title = element_text(face = "bold", hjust = 0.5, size = 14))
  }, height = 450, width = 600, res = 96)
  
  # ---------------------------------------------------------
  # OUTPUTS: SUB-BASES
  # ---------------------------------------------------------
  output$sub1_dim <- renderPrint({
    req(actcalM80())
    cat("Dimensiones de actcalM80:\n")
    print(dim(actcalM80()))
  })
  
  output$sub1_birthy_tabla <- renderDT({
    req(actcalM80())
    tab <- table(actcalM80()$birthy, useNA = "ifany")
    df_tab <- as.data.frame(tab)
    colnames(df_tab) <- c("birthy", "Frecuencia")
    datatable(df_tab, options = list(pageLength = 10), rownames = FALSE)
  })
  
  output$sub1_preview <- renderDT({
    req(actcalM80())
    datatable(head(actcalM80(), 10), 
              options = list(pageLength = 5, scrollX = TRUE),
              rownames = FALSE)
  })
  
  output$sub2_dim <- renderPrint({
    req(actcal_t13())
    cat("Dimensiones de actcal_t13:\n")
    print(dim(actcal_t13()))
  })
  
  output$sub2_str <- renderPrint({
    req(actcal_t13())
    str(actcal_t13())
  })
  
  output$sub2_preview <- renderDT({
    req(actcal_t13())
    datatable(head(actcal_t13(), 10), 
              options = list(pageLength = 5, scrollX = TRUE),
              rownames = FALSE)
  })
  
  # ---------------------------------------------------------
  # OUTPUTS: TRAMINER - ANÁLISIS DE SECUENCIAS
  # ---------------------------------------------------------
  output$traminer_alphabet <- renderPrint({
    req(actcal_proc())
    df <- actcal_proc()
    
    # Definir secuencias (columnas jan00 a dec00)
    seq_cols <- c("jan00", "feb00", "mar00", "apr00", "may00", "jun00",
                  "jul00", "aug00", "sep00", "oct00", "nov00", "dec00")
    
    cat("Alfabeto de estados:\n")
    print(unique(unlist(df[, seq_cols])))
  })
  
  output$traminer_states <- renderPrint({
    req(actcal_proc())
    
    cat("Estados posibles en las secuencias:\n")
    cat("A = Full-time paid job (> 37 hours)\n")
    cat("B = Part-time paid job (<= 37 hours)\n")
    cat("C = Unemployed\n")
    cat("D = In school\n")
    cat("E = Inactive (home)\n")
  })
  
  output$traminer_summary <- renderPrint({
    req(actcal_proc())
    df <- actcal_proc()
    
    seq_cols <- c("jan00", "feb00", "mar00", "apr00", "may00", "jun00",
                  "jul00", "aug00", "sep00", "oct00", "nov00", "dec00")
    
    # Crear objeto de secuencias
    actcal.seq <- seqdef(df[, seq_cols])
    
    cat("=== RESUMEN DE SECUENCIAS ===\n\n")
    print(summary(actcal.seq))
    cat("\n=== ESTADÍSTICAS DE SECUENCIAS ===\n")
    print(seqstatd(actcal.seq))
  })
  
  output$traminer_plot <- renderPlot({
    req(actcal_proc())
    df <- actcal_proc()
    
    seq_cols <- c("jan00", "feb00", "mar00", "apr00", "may00", "jun00",
                  "jul00", "aug00", "sep00", "oct00", "nov00", "dec00")
    
    actcal.seq <- seqdef(df[, seq_cols])
    
    # Gráfico de secuencias (muestra de 50)
    seqiplot(actcal.seq, with.legend = "right", border = NA,
             main = "Gráfico de Secuencias de Actividad Laboral (muestra)",
             xlab = "Mes (Ene-Dic 2000)",
             ylab = "Individuos")
  }, height = 600, width = 900, res = 96)
  
  output$traminer_freq <- renderPlot({
    req(actcal_proc())
    df <- actcal_proc()
    
    seq_cols <- c("jan00", "feb00", "mar00", "apr00", "may00", "jun00",
                  "jul00", "aug00", "sep00", "oct00", "nov00", "dec00")
    
    actcal.seq <- seqdef(df[, seq_cols])
    
    seqdplot(actcal.seq, with.legend = "right", border = NA,
             main = "Distribución de Estados por Mes",
             xlab = "Mes (Ene-Dic 2000)",
             ylab = "Proporción")
  }, height = 400, width = 600, res = 96)
  
  output$traminer_trans <- renderPlot({
    req(actcal_proc())
    df <- actcal_proc()
    
    seq_cols <- c("jan00", "feb00", "mar00", "apr00", "may00", "jun00",
                  "jul00", "aug00", "sep00", "oct00", "nov00", "dec00")
    
    actcal.seq <- seqdef(df[, seq_cols])
    
    seqtrate(actcal.seq)
    
    # Gráfico de índice (frecuencias)
    seqfplot(actcal.seq, with.legend = "right", border = NA,
             main = "Secuencias más Frecuentes",
             xlab = "Mes (Ene-Dic 2000)",
             ylab = "Frecuencia")
  }, height = 400, width = 600, res = 96)
}

# ============================================================
# EJECUTAR APP
# ============================================================
shinyApp(ui = ui, server = server)
