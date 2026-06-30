# =============================================================================
# 13_dashboard.R
# =============================================================================
# Script pour le dashboard interactif Shiny
# Auteur : Data Scientist Senior
# Date : 2026-06-29
# =============================================================================

# Chargement des packages nécessaires
required_packages <- c(
  "shiny",
  "shinydashboard",
  "shinydashboardPlus",
  "tidyverse",
  "lubridate",
  "ggplot2",
  "plotly",
  "DT",
  "here"
)

# Installation automatique des packages manquants
install_if_missing <- function(package) {
  if (!require(package, character.only = TRUE, quietly = TRUE)) {
    message(paste("Installation du package :", package))
    install.packages(package, repos = "https://cloud.r-project.org/")
    library(package, character.only = TRUE)
  } else {
    library(package, character.only = TRUE)
  }
}

invisible(lapply(required_packages, install_if_missing))

# =============================================================================
# DÉFINITION DE L'INTERFACE UTILISATEUR
# =============================================================================

ui <- dashboardPage(
  dashboardHeader(title = "Prévision du Taux de Chômage"),
  
  dashboardSidebar(
    sidebarMenu(
      menuItem("Vue d'ensemble", tabName = "overview", icon = icon("dashboard")),
      menuItem("Données", tabName = "data", icon = icon("database")),
      menuItem("Analyse", tabName = "analysis", icon = icon("chart-line")),
      menuItem("Modèles", tabName = "models", icon = icon("cogs")),
      menuItem("Prévisions", tabName = "forecasts", icon = icon("calendar")),
      menuItem("Comparaison", tabName = "comparison", icon = icon("balance-scale")),
      menuItem("Export", tabName = "export", icon = icon("download"))
    )
  ),
  
  dashboardBody(
    tabItems(
      # Tab: Vue d'ensemble
      tabItem(tabName = "overview",
        fluidRow(
          valueBox(
            "Taux de chômage actuel",
            textOutput("current_unemployment"),
            icon = icon("users"),
            color = "primary"
          ),
          valueBox(
            "Meilleur modèle",
            textOutput("best_model"),
            icon = icon("trophy"),
            color = "success"
          ),
          valueBox(
            "Horizon de prévision",
            "12 mois",
            icon = icon("clock"),
            color = "warning"
          ),
          valueBox(
            "Date de mise à jour",
            textOutput("update_date"),
            icon = icon("calendar"),
            color = "info"
          )
        ),
        
        fluidRow(
          box(
            title = "Évolution du taux de chômage",
            status = "primary",
            solidHeader = TRUE,
            plotlyOutput("unemployment_plot", height = "400px")
          )
        )
      ),
      
      # Tab: Données
      tabItem(tabName = "data",
        fluidRow(
          box(
            title = "Données macroéconomiques",
            status = "primary",
            solidHeader = TRUE,
            DT::dataTableOutput("data_table")
          )
        )
      ),
      
      # Tab: Analyse
      tabItem(tabName = "analysis",
        fluidRow(
          box(
            title = "Statistiques descriptives",
            status = "primary",
            solidHeader = TRUE,
            DT::dataTableOutput("descriptive_stats")
          )
        ),
        fluidRow(
          box(
            title = "Matrice de corrélation",
            status = "primary",
            solidHeader = TRUE,
            plotlyOutput("correlation_plot", height = "500px")
          )
        )
      ),
      
      # Tab: Modèles
      tabItem(tabName = "models",
        fluidRow(
          box(
            title = "Performance des modèles",
            status = "primary",
            solidHeader = TRUE,
            DT::dataTableOutput("model_metrics")
          )
        ),
        fluidRow(
          box(
            title = "Comparaison des RMSE",
            status = "primary",
            solidHeader = TRUE,
            plotlyOutput("rmse_plot", height = "400px")
          )
        )
      ),
      
      # Tab: Prévisions
      tabItem(tabName = "forecasts",
        fluidRow(
          box(
            title = "Prévisions à 12 mois",
            status = "primary",
            solidHeader = TRUE,
            plotlyOutput("forecast_plot", height = "500px")
          )
        ),
        fluidRow(
          box(
            title = "Tableau des prévisions",
            status = "primary",
            solidHeader = TRUE,
            DT::dataTableOutput("forecast_table")
          )
        )
      ),
      
      # Tab: Comparaison
      tabItem(tabName = "comparison",
        fluidRow(
          box(
            title = "Score composite des modèles",
            status = "primary",
            solidHeader = TRUE,
            plotlyOutput("composite_score_plot", height = "400px")
          )
        ),
        fluidRow(
          box(
            title = "Radar des modèles",
            status = "primary",
            solidHeader = TRUE,
            plotlyOutput("radar_plot", height = "500px")
          )
        )
      ),
      
      # Tab: Export
      tabItem(tabName = "export",
        fluidRow(
          box(
            title = "Télécharger les résultats",
            status = "primary",
            solidHeader = TRUE,
            
            downloadButton("download_csv", "Télécharger CSV", class = "btn btn-primary"),
            br(), br(),
            downloadButton("download_excel", "Télécharger Excel", class = "btn btn-success"),
            br(), br(),
            downloadButton("download_pdf", "Télécharger PDF", class = "btn btn-warning"),
            br(), br(),
            downloadButton("download_rds", "Télécharger RDS", class = "btn btn-info")
          )
        )
      )
    )
  )
)

# =============================================================================
# DÉFINITION DU SERVEUR
# =============================================================================

server <- function(input, output) {
  
  # Chargement des données
  data <- reactive({
    req(file.exists(here::here("data", "processed", "clean_data.rds")))
    readRDS(here::here("data", "processed", "clean_data.rds"))
  })
  
  # Chargement des prévisions
  forecast_data <- reactive({
    req(file.exists(here::here("outputs", "final_forecast.rds")))
    readRDS(here::here("outputs", "final_forecast.rds"))
  })
  
  # Chargement de la comparaison des modèles
  model_comparison <- reactive({
    req(file.exists(here::here("outputs", "model_comparison_report.rds")))
    readRDS(here::here("outputs", "model_comparison_report.rds"))
  })
  
  # Valeur actuelle du taux de chômage
  output$current_unemployment <- renderText({
    d <- data()
    paste0(round(tail(d$unemployment_rate, 1), 2), "%")
  })
  
  # Meilleur modèle
  output$best_model <- renderText({
    mc <- model_comparison()
    mc$best_model
  })
  
  # Date de mise à jour
  output$update_date <- renderText({
    format(Sys.Date(), "%d/%m/%Y")
  })
  
  # Graphique d'évolution du taux de chômage
  output$unemployment_plot <- renderPlotly({
    d <- data()
    
    p <- ggplot(d, aes(x = date, y = unemployment_rate)) +
      geom_line(color = "steelblue", linewidth = 1) +
      labs(
        title = "Évolution du taux de chômage",
        x = "Date",
        y = "Taux de chômage (%)"
      ) +
      theme_minimal()
    
    ggplotly(p)
  })
  
  # Tableau des données
  output$data_table <- DT::renderDataTable({
    d <- data()
    DT::datatable(d, options = list(pageLength = 10, scrollX = TRUE))
  })
  
  # Statistiques descriptives
  output$descriptive_stats <- DT::renderDataTable({
    d <- data()
    numeric_vars <- d %>% select(where(is.numeric)) %>% select(-year, -month, -quarter)
    
    stats <- numeric_vars %>%
      summarise(across(everything(), list(
        mean = ~mean(., na.rm = TRUE),
        sd = ~sd(., na.rm = TRUE),
        min = ~min(., na.rm = TRUE),
        max = ~max(., na.rm = TRUE)
      ), .names = "{col}_{fn}"))
    
    DT::datatable(stats, options = list(pageLength = 10, scrollX = TRUE))
  })
  
  # Matrice de corrélation
  output$correlation_plot <- renderPlotly({
    d <- data()
    numeric_vars <- d %>% select(where(is.numeric)) %>% select(-year, -month, -quarter)
    
    cor_matrix <- cor(numeric_vars, use = "pairwise.complete.obs")
    
    plot_ly(x = colnames(cor_matrix), y = rownames(cor_matrix), 
            z = cor_matrix, type = "heatmap", 
            colorscale = "RdBu") %>%
      layout(title = "Matrice de corrélation")
  })
  
  # Métriques des modèles
  output$model_metrics <- DT::renderDataTable({
    mc <- model_comparison()
    DT::datatable(mc$all_metrics, options = list(pageLength = 10, scrollX = TRUE))
  })
  
  # Graphique RMSE
  output$rmse_plot <- renderPlotly({
    mc <- model_comparison()
    
    p <- ggplot(mc$all_metrics, aes(x = reorder(model, rmse), y = rmse)) +
      geom_bar(stat = "identity", fill = "steelblue") +
      coord_flip() +
      labs(
        title = "Comparaison des RMSE",
        x = "Modèle",
        y = "RMSE"
      ) +
      theme_minimal()
    
    ggplotly(p)
  })
  
  # Graphique de prévision
  output$forecast_plot <- renderPlotly({
    fd <- forecast_data()
    d <- data()
    
    historical <- d %>%
      select(date, unemployment_rate) %>%
      tail(24)
    
    p <- ggplot() +
      geom_line(data = historical, aes(x = date, y = unemployment_rate, 
                                        color = "Historique"), linewidth = 1) +
      geom_line(data = fd$forecast, aes(x = date, y = forecast, 
                                        color = "Prévision"), linewidth = 1, linetype = "dashed") +
      geom_ribbon(data = fd$forecast, aes(x = date, ymin = lower_95, ymax = upper_95, 
                                         fill = "IC 95%"), alpha = 0.2) +
      labs(
        title = paste("Prévision -", fd$model),
        x = "Date",
        y = "Taux de chômage (%)",
        color = "Légende",
        fill = "Légende"
      ) +
      theme_minimal()
    
    ggplotly(p)
  })
  
  # Tableau des prévisions
  output$forecast_table <- DT::renderDataTable({
    fd <- forecast_data()
    DT::datatable(fd$forecast, options = list(pageLength = 12))
  })
  
  # Score composite
  output$composite_score_plot <- renderPlotly({
    mc <- model_comparison()
    
    p <- ggplot(mc$normalized_metrics, aes(x = reorder(model, composite_score), y = composite_score)) +
      geom_bar(stat = "identity", fill = ifelse(mc$normalized_metrics$model == mc$best_model,
                                               "darkgreen", "steelblue")) +
      coord_flip() +
      labs(
        title = "Score composite des modèles",
        x = "Modèle",
        y = "Score composite"
      ) +
      theme_minimal()
    
    ggplotly(p)
  })
  
  # Radar plot
  output$radar_plot <- renderPlotly({
    mc <- model_comparison()
    
    norm_cols <- paste0(mc$metrics_used, "_norm")
    radar_data <- mc$normalized_metrics[, c("model", norm_cols)]
    radar_long <- radar_data %>%
      pivot_longer(cols = -model, names_to = "metric", values_to = "value")
    
    plot_ly(radar_long, x = ~metric, y = ~value, color = ~model, type = "scatter", 
            mode = "lines+markers") %>%
      layout(title = "Comparaison radar des modèles",
             polar = list(radialaxis = list(visible = TRUE)))
  })
  
  # Fonctions de téléchargement
  output$download_csv <- downloadHandler(
    filename = function() {
      paste0("forecast_", Sys.Date(), ".csv")
    },
    content = function(file) {
      fd <- forecast_data()
      write_csv(fd$forecast, file)
    }
  )
  
  output$download_excel <- downloadHandler(
    filename = function() {
      paste0("forecast_", Sys.Date(), ".xlsx")
    },
    content = function(file) {
      tryCatch({
        library(writexl)
        fd <- forecast_data()
        write_xlsx(fd$forecast, file)
      }, error = function(e) {
        warning("Package writexl non disponible")
      })
    }
  )
  
  output$download_pdf <- downloadHandler(
    filename = function() {
      paste0("forecast_", Sys.Date(), ".pdf")
    },
    content = function(file) {
      tryCatch({
        library(ggplot2)
        fd <- forecast_data()
        p <- ggplot(fd$forecast, aes(x = date, y = forecast)) +
          geom_line() +
          theme_minimal()
        ggsave(file, p, device = "pdf")
      }, error = function(e) {
        warning("Erreur lors de la génération PDF")
      })
    }
  )
  
  output$download_rds <- downloadHandler(
    filename = function() {
      paste0("forecast_", Sys.Date(), ".rds")
    },
    content = function(file) {
      fd <- forecast_data()
      saveRDS(fd, file)
    }
  )
}

# =============================================================================
# LANCEMENT DE L'APPLICATION
# =============================================================================

shinyApp(ui = ui, server = server)
