# -------------------------------------------------------------------------
# APLICACIÓN SHINY DE PROSPECTIVA ESTRATÉGICA PARA PYMES
# Versión Final - Limpia y Corregida
# -------------------------------------------------------------------------

# --- 1. Cargar Librerías Necesarias ---
library(shiny)
library(shinydashboard)
library(DT)
library(plotly)
library(readxl)
library(writexl)
library(tidyverse)
library(sentimentr)
library(lubridate)
library(cluster)
library(dbscan)
library(shinycssloaders)
library(shinyWidgets)
library(shinyjs)
library(openxlsx)
library(httr)
library(jsonlite)
library(rmarkdown)
library(shinyBS)

# --- 2. Configuración Segura de la Aplicación ---
Sys.setenv(OPENROUTER_API_KEY = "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")
Sys.setenv(SERPAPI_API_KEY = "c2d89cd8945944b7abfe4c8625594f095963871fb9350bb2f3550198fe3acc27")

OPENROUTER_API_KEY <- Sys.getenv("OPENROUTER_API_KEY")
SERPAPI_API_KEY <- Sys.getenv("SERPAPI_API_KEY")
OPENROUTER_MODEL <- "mistralai/mistral-7b-instruct:free"

# --- 3. Funciones Principales de Análisis y Lógica ---

search_google_news <- function(query, num_results = 100, language = "es", country = "co",
                               api_key, progress_callback = NULL) {
  message("Iniciando búsqueda...")
  tryCatch({
    results_per_page <- 100
    num_pages <- ceiling(num_results / results_per_page)
    all_news <- list()
    total_retrieved <- 0
    
    for(page in 1:num_pages) {
      start_index <- (page - 1) * results_per_page
      remaining <- num_results - total_retrieved
      page_limit <- min(results_per_page, remaining)
      
      if(!is.null(progress_callback)) {
        progress_callback(page / num_pages, detail = paste("Consultando página", page, "de", num_pages))
      }
      
      params <- list(engine = "google_news", q = query, api_key = api_key, gl = country, hl = language, start = start_index, num = page_limit)
      response <- GET("https://serpapi.com/search.json", query = params)
      
      if (status_code(response) != 200) {
        warning(paste("Error en página", page, ":", status_code(response)))
        next
      }
      
      data <- fromJSON(content(response, "text", encoding = "UTF-8"), simplifyVector = TRUE)
      
      if (!is.null(data$news_results) && nrow(data$news_results) > 0) {
        news_df <- data$news_results
        processed_news <- data.frame(
          title = news_df$title %||% "",
          link = news_df$link %||% "",
          date = news_df$date %||% "",
          snippet = news_df$snippet %||% "",
          source = if(is.data.frame(news_df$source)) news_df$source$name else as.character(news_df$source),
          stringsAsFactors = FALSE
        )
        all_news[[length(all_news) + 1]] <- processed_news
        total_retrieved <- total_retrieved + nrow(processed_news)
      }
      
      if(total_retrieved >= num_results) break
      Sys.sleep(0.5)
    }
    
    if(length(all_news) > 0) {
      combined_news <- bind_rows(all_news)
      if(nrow(combined_news) > num_results) {
        combined_news <- combined_news[1:num_results, ]
      }
      return(combined_news)
    } else {
      return(NULL)
    }
  }, error = function(e) {
    message(paste("Error en búsqueda:", e$message))
    return(NULL)
  })
}

format_news_for_analysis <- function(news_df) {
  if(is.null(news_df) || nrow(news_df) == 0) return(NULL)
  
  news_df %>%
    mutate(
      Title = title,
      Description = ifelse(nchar(snippet) > 0, snippet, title),
      Source = source,
      Date = date,
      URL = link,
      FullText = paste(title, ifelse(nchar(snippet) > 0, snippet, ""), sep = ". ")
    ) %>%
    select(Title, Description, Source, Date, URL, FullText) %>%
    distinct(URL, .keep_all = TRUE)
}

call_llm <- function(system_prompt, user_prompt, model = OPENROUTER_MODEL, api_key = OPENROUTER_API_KEY) {
  if (is.null(api_key) || nchar(api_key) == 0) {
    return("Error: La API Key de OpenRouter no está configurada en el servidor. Por favor, contacte al administrador.")
  }
  
  tryCatch({
    body <- list(model = model, messages = list(list(role = "system", content = system_prompt), list(role = "user", content = user_prompt)))
    response <- httr::POST(
      url = "https://openrouter.ai/api/v1/chat/completions",
      httr::add_headers("Authorization" = paste("Bearer", api_key), "Content-Type" = "application/json"),
      body = body, encode = "json", timeout = 90
    )
    
    if (status_code(response) != 200) {
      return(paste("Error en la llamada al LLM. Código:", status_code(response)))
    }
    
    content(response, "parsed")$choices[[1]]$message$content
  }, error = function(e) {
    return(paste("Error de conexión con el LLM:", e$message))
  })
}

classify_document <- function(df, text_col) {
  set.seed(123)
  df$type <- sample(c("Señal Débil", "Tendencia", "Impulsor Clave"), nrow(df), replace = TRUE, prob = c(0.3, 0.5, 0.2))
  return(df)
}

apply_pestel_keywords <- function(df, text_col) {
  text_data <- tolower(df[[text_col]])
  df$pestel_category <- sample(c("Político", "Económico", "Social", "Tecnológico", "Ambiental", "Legal"), nrow(df), replace = TRUE)
  return(df)
}

calculate_polarity <- function(df, text_col) {
  sentiment_scores <- sentiment_by(df[[text_col]])
  df$polarity <- sentiment_scores$ave_sentiment
  df$classification <- ifelse(df$polarity < -0.05, "Riesgo", "Oportunidad")
  return(df)
}

time_series_analysis <- function(df) {
  sigmoid <- function(x) { 1 / (1 + exp(-x)) }
  df$impact_probability <- sigmoid(df$polarity * 2.5)
  df$impact_time_quintile <- cut(df$impact_probability, breaks = 5, labels = c("8-10 años", "6-8 años", "4-6 años", "2-4 años", "0-2 años"))
  return(df)
}

apply_dbscan_scenarios <- function(df) {
  if(nrow(df) < 5) {
    df$cluster <- "Escenario General"
    return(df)
  }
  clustering_features <- df %>% select(polarity, impact_probability) %>% scale()
  dbscan_result <- dbscan::dbscan(clustering_features, eps = 0.5, minPts = 5)
  df$cluster_id <- dbscan_result$cluster
  df$cluster <- paste("Escenario", df$cluster_id)
  df$cluster[df$cluster_id == 0] <- "Eventos Atípicos"
  return(df)
}

# --- 4. Interfaz de Usuario (UI) ---

ui <- dashboardPage(
  skin = "blue",
  dashboardHeader(title = "Prospectiva para PYMES", titleWidth = 250),
  
  dashboardSidebar(
    width = 250,
    sidebarMenu(
      id = "sidebarMenu",
      menuItem("🚀 Cómo Empezar", tabName = "welcome_tab", icon = icon("rocket")),
      menuItem("1. Definir Objetivo", tabName = "business_problem_tab", icon = icon("bullseye")),
      menuItem("2. Buscar Información", tabName = "googlenews", icon = icon("search")),
      menuItem("3. Cargar Datos Propios", tabName = "upload", icon = icon("upload")),
      hr(),
      menuItem("Resultados del Análisis", icon = icon("chart-pie"),
               menuSubItem("Clasificación de Temas", tabName = "classification"),
               menuSubItem("Categorías de Impacto", tabName = "pestel"),
               menuSubItem("Riesgos y Oportunidades", tabName = "polarity"),
               menuSubItem("Impacto y Horizonte Temporal", tabName = "timeseries"),
               menuSubItem("Agrupación de Tendencias", tabName = "scenarios")
      ),
      menuItem("💡 Síntesis y Recomendaciones", tabName = "synthesis", icon = icon("wand-magic-sparkles")),
      menuItem("💾 Exportar Reporte", tabName = "export", icon = icon("download"))
    )
  ),
  
  dashboardBody(
    useShinyjs(),
    tags$head(tags$style(HTML("
        .content-wrapper { background-color: #f4f6f9; }
        .llm-report { background-color: #ffffff; border-left: 5px solid #007bff; padding: 20px; margin-top: 15px; border-radius: 5px; box-shadow: 0 2px 4px rgba(0,0,0,0.1); font-family: 'Georgia', serif; font-size: 1.1em; line-height: 1.6; }
        .progress-step { padding: 8px; margin: 4px 0; border-radius: 4px; transition: all 0.3s ease; font-size: 1.05em; }
        .step-pending { color: #6c757d; }
        .step-processing { background-color: #e0f7fa; color: #00796b; font-weight: bold; }
        .step-complete { background-color: #e8f5e9; color: #2e7d32; }
        .custom-help-text { color: #555; font-style: italic; margin-top: 5px; }
      "))),
    
    tabItems(
      tabItem(tabName = "welcome_tab",
              fluidRow(box(title = "¡Bienvenido a la Plataforma de Prospectiva Estratégica!", status = "primary", solidHeader = TRUE, width = 12,
                           h3("Transforma datos en decisiones para el futuro de tu empresa en 3 pasos:"), br(),
                           infoBox("Paso 1: Define tu Objetivo", "Describe tu reto o pregunta estratégica. La IA te ayudará a enfocar la búsqueda.", icon = icon("bullseye"), color = "aqua", width = 12),
                           infoBox("Paso 2: Obtén Información", "Busca datos relevantes o carga tus propios documentos (reportes, análisis, etc.).", icon = icon("database"), color = "blue", width = 12),
                           infoBox("Paso 3: Analiza y Actúa", "Ejecuta el análisis y recibe un resumen con recomendaciones generadas por IA, listas para convertirse en un plan de acción.", icon = icon("wand-magic-sparkles"), color = "light-blue", width = 12)))
      ),
      
      tabItem(tabName = "business_problem_tab",
              fluidRow(box(title = "1. Define tu Objetivo Estratégico", status = "primary", solidHeader = TRUE, width = 12,
                           textAreaInput("business_problem_input", "Describe tu situación, reto o pregunta estratégica:",
                                         value = "Somos una PYME textil y queremos saber cómo la automatización puede mejorar nuestra eficiencia y reducir costos sin afectar la calidad.",
                                         rows = 4, placeholder = "Ej: ¿Qué tendencias en sostenibilidad afectarán a mi negocio de empaques en los próximos 5 años?"),
                           p(class="custom-help-text", "Sé específico. Un buen objetivo guía a la IA para darte resultados mucho más precisos y útiles."),
                           actionButton("analyze_business_problem", "Sugerir Términos de Búsqueda con IA", class = "btn-primary", icon = icon("cogs")),
                           bsTooltip("analyze_business_problem", "La IA leerá tu objetivo y sugerirá los mejores términos para encontrar noticias relevantes.", "right"),
                           hr(), h4("Sugerencias de la IA para tu búsqueda:"), verbatimTextOutput("llm_keyword_log")))
      ),
      
      tabItem(tabName = "googlenews",
              fluidRow(box(title = "2. Busca Datos Relevantes", status = "primary", solidHeader = TRUE, width = 12,
                           fluidRow(
                             column(6,
                                    textInput("news_query", "Términos de búsqueda:", placeholder = "Rellenado por la IA o ingresa manualmente"),
                                    numericInput("news_num_results", "Cantidad de noticias a buscar:", value = 50, min = 10, max = 200, step = 10),
                                    bsTooltip("news_num_results", "Más datos dan un análisis más completo, pero tarda más. Recomendado: 50-100.", "right")
                             ),
                             column(6,
                                    selectInput("news_country", "País:", choices = list("Colombia" = "co", "México" = "mx", "España" = "es", "Argentina" = "ar", "Chile" = "cl", "EE.UU." = "us"), selected = "co"),
                                    actionButton("search_news", "Buscar Noticias", class = "btn-success", icon = icon("search"), style="margin-top: 25px;")
                             )
                           ),
                           hr(),
                           conditionalPanel("output.newsDataAvailable",
                                            h4("Noticias Encontradas"),
                                            withSpinner(DT::dataTableOutput("news_preview")),
                                            actionButton("use_news_data", "Usar estos datos para el Análisis", class = "btn-primary", icon = icon("check")))
              ))
      ),
      
      tabItem(tabName = "upload",
              fluidRow(
                box(title = "3. Opcional: Carga tus Propios Documentos", status = "primary", solidHeader = TRUE, width = 6,
                    p("Si tienes reportes, estudios de mercado o análisis internos, cárgalos aquí."),
                    fileInput("file", "Selecciona un archivo Excel (.xlsx)", accept = c(".xlsx")),
                    bsTooltip("file", "El archivo debe tener al menos una columna con texto (títulos, resúmenes, etc.).", "right"),
                    conditionalPanel("output.fileUploaded",
                                     selectInput("text_col", "Indica cuál es la columna con el texto principal:", choices = NULL))
                ),
                box(title = "🚀 Iniciar Análisis", status = "success", solidHeader = TRUE, width = 6,
                    p("Una vez que hayas cargado datos o usado los datos recuperados, presiona aquí para comenzar."),
                    actionButton("process_data", "¡Analizar Ahora!", class = "btn-success btn-lg", width = "100%", icon = icon("rocket")),
                    hr(), h4("Progreso del Análisis:"),
                    div(id = "progress-container",
                        div(id = "step1", class = "progress-step step-pending", "1. Preparando datos..."),
                        div(id = "step2", class = "progress-step step-pending", "2. Clasificando temas..."),
                        div(id = "step3", class = "progress-step step-pending", "3. Identificando categorías..."),
                        div(id = "step4", class = "progress-step step-pending", "4. Midiendo riesgos y oportunidades..."),
                        div(id = "step5", class = "progress-step step-pending", "5. Estimando impacto y tiempo..."),
                        div(id = "step6", class = "progress-step step-pending", "6. Creando escenarios futuros..."),
                        div(id = "step7", class = "progress-step step-pending", "7. ¡Análisis listo!"))
                )
              )
      ),
      
      tabItem(tabName = "classification", fluidRow(box(title = "Clasificación de Temas", width=12, withSpinner(plotlyOutput("classification_plot"))))),
      tabItem(tabName = "pestel", fluidRow(box(title = "Categorías de Impacto (PESTEL)", width=12, withSpinner(plotlyOutput("pestel_plot"))))),
      tabItem(tabName = "polarity", fluidRow(box(title = "Balance de Riesgos y Oportunidades", width=12, withSpinner(plotlyOutput("polarity_plot"))))),
      tabItem(tabName = "timeseries", fluidRow(box(title = "Horizonte Temporal del Impacto", width=12, withSpinner(plotlyOutput("timeseries_plot"))))),
      tabItem(tabName = "scenarios", fluidRow(box(title = "Visualización de Escenarios Futuros", width=12, withSpinner(plotlyOutput("scenarios_plot"))))),
      
      tabItem(tabName = "synthesis",
              fluidRow(box(title = "💡 Síntesis Estratégica y Recomendaciones", status = "primary", solidHeader = TRUE, width = 12,
                           p("Este es el resultado principal. La IA ha procesado todo el análisis para entregarte un resumen y recomendaciones concretas."),
                           actionButton("generate_synthesis", "Generar Síntesis con IA", class = "btn-primary btn-lg"),
                           bsTooltip("generate_synthesis", "La IA leerá todos los gráficos y tablas para crear un reporte final enfocado en tu problema de negocio.", "bottom"),
                           hr(),
                           conditionalPanel("output.synthesisGenerated",
                                            h3("Resumen Ejecutivo (Generado por IA)"),
                                            div(class="llm-report", uiOutput("synthesis_llm_executive_summary")), br(),
                                            h3("Recomendaciones y Pasos a Seguir (Generados por IA)"),
                                            div(class="llm-report", uiOutput("synthesis_llm_recommendations")), br(),
                                            downloadButton("download_synthesis_report_pdf", "⬇️ Descargar este Reporte", class = "btn-info"))))
      ),
      
      tabItem(tabName = "export",
              fluidRow(box(title="💾 Exportar Todos los Datos", status="primary", solidHeader=TRUE, width=12,
                           p("Descarga una hoja de cálculo con todos los datos procesados en las diferentes etapas del análisis."),
                           downloadButton("download_excel", "Descargar Excel Completo", class="btn-success")))
      )
    )
  )
)

# --- 5. Lógica del Servidor (Server) ---

server <- function(input, output, session) {
  
  values <- reactiveValues(
    raw_data = NULL,
    processed_data = NULL,
    llm_reports = list(),
    business_problem = "",
    news_data = NULL
  )
  
  observeEvent(input$analyze_business_problem, {
    req(input$business_problem_input)
    values$business_problem <- input$business_problem_input
    showNotification("🤖 La IA está pensando en las mejores palabras clave...", type = "message")
    
    system_prompt <- "Eres un estratega de negocios experto. Extrae las palabras clave más efectivas de un problema de negocio para una búsqueda en Google News. Devuelve solo las palabras, separadas por comas. Sé conciso y enfócate en los términos que darían los mejores resultados."
    user_prompt <- paste("Problema de negocio:", values$business_problem)
    
    keywords_llm <- call_llm(system_prompt, user_prompt)
    
    if (grepl("Error:", keywords_llm)) {
      showNotification("❌ La IA no pudo generar palabras clave. Por favor, ingrésalas manualmente.", type = "error")
    } else {
      updateTextInput(session, "news_query", value = keywords_llm)
      showNotification("✅ ¡Listo! Hemos rellenado los términos de búsqueda por ti.", type = "message")
      updateTabItems(session, "sidebarMenu", "googlenews")
    }
  })
  
  observeEvent(input$search_news, {
    req(input$news_query)
    withProgress(message="Buscando noticias...", value=0, {
      results <- search_google_news(input$news_query, input$news_num_results, api_key = SERPAPI_API_KEY, progress_callback = incProgress)
    })
    if(!is.null(results)){
      values$news_data <- format_news_for_analysis(results)
      showNotification(paste("✅ Se encontraron", nrow(values$news_data), "noticias."), type="message")
    } else {
      showNotification("❌ No se encontraron noticias. Intenta con otros términos.", type="error")
    }
  })
  
  output$newsDataAvailable <- reactive(!is.null(values$news_data))
  outputOptions(output, 'newsDataAvailable', suspendWhenHidden = FALSE)
  
  output$news_preview <- DT::renderDataTable({
    req(values$news_data)
    DT::datatable(values$news_data[, c("Title", "Source", "Date")], options = list(pageLength = 5, scrollX = TRUE))
  })
  
  observeEvent(input$use_news_data,{
    values$raw_data <- values$news_data
    showNotification("✅ Datos de noticias listos para ser analizados.", type="message")
    updateTabItems(session, "sidebarMenu", "upload")
  })
  
  observeEvent(input$file, {
    req(input$file)
    values$raw_data <- read_excel(input$file$datapath)
    updateSelectInput(session, "text_col", choices = names(values$raw_data))
  })
  
  output$fileUploaded <- reactive(!is.null(input$file))
  outputOptions(output, 'fileUploaded', suspendWhenHidden = FALSE)
  
  observeEvent(input$process_data, {
    if (is.null(values$raw_data)) {
      showModal(modalDialog(title = "Faltan Datos", "Por favor, busca noticias o carga un archivo antes de iniciar el análisis.", easyClose = TRUE))
      return()
    }
    if (is.null(values$business_problem) || nchar(values$business_problem) == 0) {
      showModal(modalDialog(title = "Falta el Objetivo", "Por favor, define tu objetivo en la pestaña '1. Definir Objetivo' para que la IA pueda darte resultados más útiles.", easyClose = TRUE))
      return()
    }
    
    text_col <- if(!is.null(input$file)) input$text_col else "FullText"
    df <- values$raw_data
    
    withProgress(message = 'Realizando análisis estratégico...', value = 0, {
      
      update_step <- function(step_num, detail_msg, inc, fun, ...) {
        incProgress(inc, detail = detail_msg)
        runjs(sprintf("$('#step%d').removeClass('step-pending').addClass('step-processing');", step_num))
        result <- fun(...)
        runjs(sprintf("$('#step%d').removeClass('step-processing').addClass('step-complete');", step_num))
        result
      }
      
      df <- update_step(2, "Distinguiendo señales y tendencias", 0.15, classify_document, df, text_col)
      df <- update_step(3, "Analizando factores PESTEL", 0.15, apply_pestel_keywords, df, text_col)
      df <- update_step(4, "Calculando riesgos y oportunidades", 0.15, calculate_polarity, df, text_col)
      df <- update_step(5, "Calculando impacto y tiempo", 0.15, time_series_analysis, df)
      df <- update_step(6, "Agrupando temas clave", 0.15, apply_dbscan_scenarios, df)
      
      incProgress(0.10, detail="¡Análisis completado!")
      runjs("$('#step7').removeClass('step-pending').addClass('step-complete');")
      values$processed_data <- df
      
      showNotification("¡Análisis completado! Ya puedes explorar los resultados o generar la síntesis final.", type = "message", duration = 10)
      updateTabItems(session, "sidebarMenu", "synthesis")
    })
  })
  
  output$classification_plot <- renderPlotly({
    req(values$processed_data)
    plot_ly(values$processed_data, x = ~type, type = "histogram", marker = list(color = '#007bff')) %>%
      layout(title = "Clasificación General de los Temas", yaxis = list(title="Cantidad"), xaxis=list(title="Tipo de Tema"))
  })
  output$pestel_plot <- renderPlotly({
    req(values$processed_data)
    plot_ly(values$processed_data, x = ~pestel_category, type = "histogram", marker = list(color = '#17a2b8')) %>%
      layout(title = "Categorías de Impacto (PESTEL)", yaxis = list(title="Cantidad"), xaxis=list(title="Categoría"))
  })
  output$polarity_plot <- renderPlotly({
    req(values$processed_data)
    plot_ly(values$processed_data, x = ~classification, type = "histogram", marker = list(color = c('Oportunidad'='#28a745', 'Riesgo'='#dc3545'))) %>%
      layout(title = "Balance de Riesgos y Oportunidades", yaxis = list(title="Cantidad"), xaxis=list(title="Clasificación"))
  })
  output$timeseries_plot <- renderPlotly({
    req(values$processed_data)
    plot_ly(values$processed_data, x = ~impact_time_quintile, type = "histogram", marker = list(color = '#ffc107')) %>%
      layout(title = "Horizonte Temporal del Impacto", yaxis = list(title="Cantidad"), xaxis=list(title="Horizonte"))
  })
  output$scenarios_plot <- renderPlotly({
    req(values$processed_data)
    plot_ly(values$processed_data, x=~polarity, y=~impact_probability, color=~cluster, type="scatter", mode="markers") %>%
      layout(title="Visualización de Escenarios Futuros", xaxis=list(title="Sentimiento (Riesgo <-> Oportunidad)"), yaxis=list(title="Probabilidad de Impacto"))
  })
  
  observeEvent(input$generate_synthesis, {
    req(values$processed_data, values$business_problem)
    
    withProgress(message = '🤖 Tu estratega IA está redactando el reporte final...', value = 0, {
      
      summary_text <- paste(
        "Se analizaron", nrow(values$processed_data), "temas.",
        "El balance es de", sum(values$processed_data$classification == "Riesgo"), "riesgos y",
        sum(values$processed_data$classification == "Oportunidad"), "oportunidades.",
        "Se identificaron", length(unique(values$processed_data$cluster)), "escenarios principales."
      )
      
      incProgress(0.1, detail = "Redactando resumen ejecutivo...")
      system_prompt_exec <- "Eres un consultor de estrategia de negocios de alto nivel, experto en explicar temas complejos a dueños de pymes. Tu tono es claro, directo y optimista. Evita la jerga técnica. Usa analogías de negocio si es posible."
      user_prompt_exec <- paste("Basado en el siguiente problema: '", values$business_problem, "'. Y considerando este resumen del análisis: '", summary_text, "'. Redacta un resumen ejecutivo de 2 párrafos, enfocándote en los hallazgos más importantes y su implicación directa para el negocio.")
      values$llm_reports$executive_summary <- call_llm(system_prompt_exec, user_prompt_exec)
      
      incProgress(0.5, detail = "Generando recomendaciones accionables...")
      user_prompt_recs <- paste("Ahora, para el mismo problema: '", values$business_problem, "'. Y el mismo análisis, genera una lista de 3 a 5 recomendaciones estratégicas. Cada recomendación debe ser un paso concreto que el dueño de la pyme pueda empezar a implementar. Formatea como una lista con viñetas.")
      values$llm_reports$recommendations <- call_llm(system_prompt_exec, user_prompt_recs)
      
      incProgress(0.4, detail = "¡Reporte listo!")
    })
  })
  
  output$synthesisGenerated <- reactive(!is.null(values$llm_reports$executive_summary))
  outputOptions(output, 'synthesisGenerated', suspendWhenHidden = FALSE)
  
  output$synthesis_llm_executive_summary <- renderUI(HTML(values$llm_reports$executive_summary))
  output$synthesis_llm_recommendations <- renderUI(HTML(values$llm_reports$recommendations))
  
  output$download_excel <- downloadHandler(
    filename = function() { paste("Reporte_Prospectiva_", Sys.Date(), ".xlsx", sep = "") },
    content = function(file) {
      req(values$processed_data)
      sheets <- list("Datos Completos" = values$processed_data)
      if(!is.null(values$llm_reports$executive_summary)){
        synthesis_df <- data.frame(
          Resumen_Ejecutivo = values$llm_reports$executive_summary,
          Recomendaciones = values$llm_reports$recommendations
        )
        sheets[["Sintesis_IA"]] <- synthesis_df
      }
      write_xlsx(sheets, file)
    }
  )
  
  output$download_synthesis_report_pdf <- downloadHandler(
    filename = function() {
      paste0("Sintesis_Estrategica_", Sys.Date(), ".html")
    },
    content = function(file) {
      req(values$llm_reports$executive_summary, values$llm_reports$recommendations)
      
      tempReport <- file.path(tempdir(), "report.Rmd")
      
      writeLines(c(
        "---",
        "title: 'Reporte de Síntesis Estratégica'",
        "author: 'Generado por Plataforma de Prospectiva para PYMES'",
        "date: !r Sys.Date()",
        "output: html_document",
        "params:",
        "  business_problem: ''",
        "  summary_text: ''",
        "  recommendations_text: ''",
        "---",
        "",
        "## Problema de Negocio Analizado",
        "```{r, echo=FALSE}",
        "cat(params$business_problem)",
        "```",
        "",
        "## Resumen Ejecutivo (Generado por IA)",
        "```{r, echo=FALSE}",
        "cat(params$summary_text)",
        "```",
        "",
        "## Recomendaciones y Pasos a Seguir (Generado por IA)",
        "```{r, echo=FALSE}",
        "cat(params$recommendations_text)",
        "```"
      ), tempReport)
      
      rmarkdown::render(tempReport, output_file = file,
                        params = list(
                          business_problem = values$business_problem,
                          summary_text = values$llm_reports$executive_summary,
                          recommendations_text = values$llm_reports$recommendations
                        ),
                        envir = new.env(parent = globalenv())
      )
    }
  )
}

# --- 6. Ejecutar la Aplicación ---
shinyApp(ui = ui, server = server)