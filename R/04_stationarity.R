# =============================================================================
# 04_stationarity.R
# =============================================================================
# Script pour les tests de stationnarité et diagnostics économétriques
# Auteur : Data Scientist Senior
# Date : 2026-06-29
# =============================================================================

# Chargement des packages nécessaires
required_packages <- c(
  "tidyverse",
  "lubridate",
  "tseries",
  "urca",
  "forecast",
  "lmtest",
  "sandwich",
  "vars",
  "MTS",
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
# CHARGEMENT DES DONNÉES
# =============================================================================

message("=== Chargement des données nettoyées ===")

input_path <- here::here("data", "processed", "clean_data.rds")

if (!file.exists(input_path)) {
  stop("Fichier de données nettoyées non trouvé. Exécutez d'abord 02_clean_data.R")
}

data <- readRDS(input_path)

message("Données chargées : ", nrow(data), " observations")

# Variables numériques
numeric_vars <- data %>%
  select(where(is.numeric)) %>%
  select(-year, -month, -quarter) %>%
  colnames()

message("Variables analysées : ", paste(numeric_vars, collapse = ", "))

# =============================================================================
# FONCTIONS DE TESTS DE STATIONNARITÉ
# =============================================================================

#' Test de stationnarité ADF (Augmented Dickey-Fuller)
#' @param x Vecteur numérique
#' @return Liste avec statistique de test, p-value, et interprétation
test_adf <- function(x) {
  tryCatch({
    test <- adf.test(x, alternative = "stationary")
    list(
      test = "ADF",
      statistic = test$statistic,
      p_value = test$p.value,
      interpretation = ifelse(test$p.value < 0.05, 
                              "Stationnaire (rejet de H0)",
                              "Non-stationnaire (non-rejet de H0)"),
      critical_values = c("1%" = -3.43, "5%" = -2.86, "10%" = -2.57)
    )
  }, error = function(e) {
    warning(paste("Erreur test ADF :", e$message))
    list(test = "ADF", error = e$message)
  })
}

#' Test de stationnarité KPSS
#' @param x Vecteur numérique
#' @return Liste avec statistique de test, p-value, et interprétation
test_kpss <- function(x) {
  tryCatch({
    test <- kpss.test(x, null = "Level")
    list(
      test = "KPSS",
      statistic = test$statistic,
      p_value = test$p.value,
      interpretation = ifelse(test$p.value > 0.05, 
                              "Stationnaire (non-rejet de H0)",
                              "Non-stationnaire (rejet de H0)"),
      critical_values = c("1%" = 0.739, "5%" = 0.463, "10%" = 0.347)
    )
  }, error = function(e) {
    warning(paste("Erreur test KPSS :", e$message))
    list(test = "KPSS", error = e$message)
  })
}

#' Test de stationnarité Phillips-Perron
#' @param x Vecteur numérique
#' @return Liste avec statistique de test, p-value, et interprétation
test_pp <- function(x) {
  tryCatch({
    test <- pp.test(x, alternative = "stationary")
    list(
      test = "Phillips-Perron",
      statistic = test$statistic,
      p_value = test$p.value,
      interpretation = ifelse(test$p.value < 0.05, 
                              "Stationnaire (rejet de H0)",
                              "Non-stationnaire (non-rejet de H0)")
    )
  }, error = function(e) {
    warning(paste("Erreur test Phillips-Perron :", e$message))
    list(test = "Phillips-Perron", error = e$message)
  })
}

# =============================================================================
# TESTS DE STATIONNARITÉ
# =============================================================================

message("\n=== Tests de stationnarité ===")

stationarity_results <- data.frame(
  variable = character(),
  test = character(),
  statistic = numeric(),
  p_value = numeric(),
  interpretation = character(),
  stringsAsFactors = FALSE
)

for (var in numeric_vars) {
  message(paste("\nVariable :", var))
  
  # Test ADF
  adf_result <- test_adf(data[[var]])
  if (!"error" %in% names(adf_result)) {
    message(paste("  ADF : Stat =", round(adf_result$statistic, 4), 
                  ", p-value =", round(adf_result$p_value, 4),
                  "-", adf_result$interpretation))
    stationarity_results <- rbind(stationarity_results, data.frame(
      variable = var,
      test = "ADF",
      statistic = adf_result$statistic,
      p_value = adf_result$p_value,
      interpretation = adf_result$interpretation,
      stringsAsFactors = FALSE
    ))
  }
  
  # Test KPSS
  kpss_result <- test_kpss(data[[var]])
  if (!"error" %in% names(kpss_result)) {
    message(paste("  KPSS : Stat =", round(kpss_result$statistic, 4), 
                  ", p-value =", round(kpss_result$p_value, 4),
                  "-", kpss_result$interpretation))
    stationarity_results <- rbind(stationarity_results, data.frame(
      variable = var,
      test = "KPSS",
      statistic = kpss_result$statistic,
      p_value = kpss_result$p_value,
      interpretation = kpss_result$interpretation,
      stringsAsFactors = FALSE
    ))
  }
  
  # Test Phillips-Perron
  pp_result <- test_pp(data[[var]])
  if (!"error" %in% names(pp_result)) {
    message(paste("  Phillips-Perron : Stat =", round(pp_result$statistic, 4), 
                  ", p-value =", round(pp_result$p_value, 4),
                  "-", pp_result$interpretation))
    stationarity_results <- rbind(stationarity_results, data.frame(
      variable = var,
      test = "Phillips-Perron",
      statistic = pp_result$statistic,
      p_value = pp_result$p_value,
      interpretation = pp_result$interpretation,
      stringsAsFactors = FALSE
    ))
  }
}

# Sauvegarde des résultats
write_csv(stationarity_results, here::here("outputs", "stationarity_tests.csv"))
message("\nRésultats des tests de stationnarité sauvegardés")

# =============================================================================
# TESTS D'AUTOCORRÉLATION
# =============================================================================

message("\n=== Tests d'autocorrélation ===")

#' Test de Ljung-Box (autocorrélation des résidus)
#' @param x Vecteur numérique
#' @param lag Nombre de retards
#' @return Liste avec statistique de test, p-value, et interprétation
test_ljung_box <- function(x, lag = 10) {
  tryCatch({
    test <- Box.test(x, lag = lag, type = "Ljung-Box")
    list(
      test = "Ljung-Box",
      lag = lag,
      statistic = test$statistic,
      p_value = test$p.value,
      interpretation = ifelse(test$p.value < 0.05, 
                              "Autocorrélation présente (rejet de H0)",
                              "Pas d'autocorrélation (non-rejet de H0)")
    )
  }, error = function(e) {
    warning(paste("Erreur test Ljung-Box :", e$message))
    list(test = "Ljung-Box", error = e$message)
  })
}

autocorr_results <- data.frame(
  variable = character(),
  test = character(),
  statistic = numeric(),
  p_value = numeric(),
  interpretation = character(),
  stringsAsFactors = FALSE
)

for (var in numeric_vars) {
  message(paste("\nVariable :", var))
  
  # Test Ljung-Box
  lb_result <- test_ljung_box(data[[var]], lag = 10)
  if (!"error" %in% names(lb_result)) {
    message(paste("  Ljung-Box : Stat =", round(lb_result$statistic, 4), 
                  ", p-value =", round(lb_result$p_value, 4),
                  "-", lb_result$interpretation))
    autocorr_results <- rbind(autocorr_results, data.frame(
      variable = var,
      test = "Ljung-Box",
      statistic = lb_result$statistic,
      p_value = lb_result$p_value,
      interpretation = lb_result$interpretation,
      stringsAsFactors = FALSE
    ))
  }
}

write_csv(autocorr_results, here::here("outputs", "autocorrelation_tests.csv"))
message("Résultats des tests d'autocorrélation sauvegardés")

# =============================================================================
# TESTS D'HÉTÉROSCÉDASTICITÉ
# =============================================================================

message("\n=== Tests d'hétéroscédasticité ===")

#' Test de Breusch-Godfrey (autocorrélation des erreurs)
#' @param model Modèle linéaire
#' @return Liste avec statistique de test, p-value, et interprétation
test_breusch_godfrey <- function(model) {
  tryCatch({
    test <- bgtest(model, order = 2)
    list(
      test = "Breusch-Godfrey",
      statistic = test$statistic,
      p_value = test$p.value,
      interpretation = ifelse(test$p.value < 0.05, 
                              "Autocorrélation des erreurs (rejet de H0)",
                              "Pas d'autocorrélation (non-rejet de H0)")
    )
  }, error = function(e) {
    warning(paste("Erreur test Breusch-Godfrey :", e$message))
    list(test = "Breusch-Godfrey", error = e$message)
  })
}

#' Test de Durbin-Watson
#' @param model Modèle linéaire
#' @return Liste avec statistique de test et interprétation
test_durbin_watson <- function(model) {
  tryCatch({
    test <- dwtest(model)
    list(
      test = "Durbin-Watson",
      statistic = test$statistic,
      p_value = test$p.value,
      interpretation = ifelse(test$p.value < 0.05, 
                              "Autocorrélation positive (rejet de H0)",
                              "Pas d'autocorrélation (non-rejet de H0)")
    )
  }, error = function(e) {
    warning(paste("Erreur test Durbin-Watson :", e$message))
    list(test = "Durbin-Watson", error = e$message)
  })
}

#' Test de White (hétéroscédasticité)
#' @param model Modèle linéaire
#' @return Liste avec statistique de test, p-value, et interprétation
test_white <- function(model) {
  tryCatch({
    test <- bptest(model, studentize = FALSE)
    list(
      test = "White",
      statistic = test$statistic,
      p_value = test$p.value,
      interpretation = ifelse(test$p.value < 0.05, 
                              "Hétéroscédasticité présente (rejet de H0)",
                              "Homoscédasticité (non-rejet de H0)")
    )
  }, error = function(e) {
    warning(paste("Erreur test White :", e$message))
    list(test = "White", error = e$message)
  })
}

#' Test ARCH (hétéroscédasticité conditionnelle)
#' @param x Vecteur numérique
#' @param lag Nombre de retards
#' @return Liste avec statistique de test, p-value, et interprétation
test_arch <- function(x, lag = 12) {
  tryCatch({
    test <- ArchTest(x, lags = lag, demean = TRUE)
    list(
      test = "ARCH",
      lag = lag,
      statistic = test$LM,
      p_value = test$pval,
      interpretation = ifelse(test$pval < 0.05, 
                              "Effet ARCH présent (rejet de H0)",
                              "Pas d'effet ARCH (non-rejet de H0)")
    )
  }, error = function(e) {
    warning(paste("Erreur test ARCH :", e$message))
    list(test = "ARCH", error = e$message)
  })
}

hetero_results <- data.frame(
  variable = character(),
  test = character(),
  statistic = numeric(),
  p_value = numeric(),
  interpretation = character(),
  stringsAsFactors = FALSE
)

for (var in numeric_vars) {
  message(paste("\nVariable :", var))
  
  # Création d'un modèle simple pour les tests
  x_var <- data[[var]]
  time_var <- 1:length(x_var)
  model <- lm(x_var ~ time_var)
  
  # Test Breusch-Godfrey
  bg_result <- test_breusch_godfrey(model)
  if (!"error" %in% names(bg_result)) {
    message(paste("  Breusch-Godfrey : Stat =", round(bg_result$statistic, 4), 
                  ", p-value =", round(bg_result$p_value, 4),
                  "-", bg_result$interpretation))
    hetero_results <- rbind(hetero_results, data.frame(
      variable = var,
      test = "Breusch-Godfrey",
      statistic = bg_result$statistic,
      p_value = bg_result$p_value,
      interpretation = bg_result$interpretation,
      stringsAsFactors = FALSE
    ))
  }
  
  # Test Durbin-Watson
  dw_result <- test_durbin_watson(model)
  if (!"error" %in% names(dw_result)) {
    message(paste("  Durbin-Watson : Stat =", round(dw_result$statistic, 4), 
                  ", p-value =", round(dw_result$p_value, 4),
                  "-", dw_result$interpretation))
    hetero_results <- rbind(hetero_results, data.frame(
      variable = var,
      test = "Durbin-Watson",
      statistic = dw_result$statistic,
      p_value = dw_result$p_value,
      interpretation = dw_result$interpretation,
      stringsAsFactors = FALSE
    ))
  }
  
  # Test White
  white_result <- test_white(model)
  if (!"error" %in% names(white_result)) {
    message(paste("  White : Stat =", round(white_result$statistic, 4), 
                  ", p-value =", round(white_result$p_value, 4),
                  "-", white_result$interpretation))
    hetero_results <- rbind(hetero_results, data.frame(
      variable = var,
      test = "White",
      statistic = white_result$statistic,
      p_value = white_result$p_value,
      interpretation = white_result$interpretation,
      stringsAsFactors = FALSE
    ))
  }
  
  # Test ARCH
  arch_result <- test_arch(x_var, lag = 12)
  if (!"error" %in% names(arch_result)) {
    message(paste("  ARCH : Stat =", round(arch_result$statistic, 4), 
                  ", p-value =", round(arch_result$p_value, 4),
                  "-", arch_result$interpretation))
    hetero_results <- rbind(hetero_results, data.frame(
      variable = var,
      test = "ARCH",
      statistic = arch_result$statistic,
      p_value = arch_result$p_value,
      interpretation = arch_result$interpretation,
      stringsAsFactors = FALSE
    ))
  }
}

write_csv(hetero_results, here::here("outputs", "heteroscedasticity_tests.csv"))
message("Résultats des tests d'hétéroscédasticité sauvegardés")

# =============================================================================
# TESTS DE NORMALITÉ
# =============================================================================

message("\n=== Tests de normalité ===")

#' Test de Jarque-Bera
#' @param x Vecteur numérique
#' @return Liste avec statistique de test, p-value, et interprétation
test_jarque_bera <- function(x) {
  tryCatch({
    test <- jarque.bera.test(x)
    list(
      test = "Jarque-Bera",
      statistic = test$statistic,
      p_value = test$p.value,
      interpretation = ifelse(test$p.value < 0.05, 
                              "Non-normal (rejet de H0)",
                              "Normal (non-rejet de H0)")
    )
  }, error = function(e) {
    warning(paste("Erreur test Jarque-Bera :", e$message))
    list(test = "Jarque-Bera", error = e$message)
  })
}

normality_results <- data.frame(
  variable = character(),
  test = character(),
  statistic = numeric(),
  p_value = numeric(),
  interpretation = character(),
  stringsAsFactors = FALSE
)

for (var in numeric_vars) {
  message(paste("\nVariable :", var))
  
  # Test Jarque-Bera
  jb_result <- test_jarque_bera(data[[var]])
  if (!"error" %in% names(jb_result)) {
    message(paste("  Jarque-Bera : Stat =", round(jb_result$statistic, 4), 
                  ", p-value =", round(jb_result$p_value, 4),
                  "-", jb_result$interpretation))
    normality_results <- rbind(normality_results, data.frame(
      variable = var,
      test = "Jarque-Bera",
      statistic = jb_result$statistic,
      p_value = jb_result$p_value,
      interpretation = jb_result$interpretation,
      stringsAsFactors = FALSE
    ))
  }
}

write_csv(normality_results, here::here("outputs", "normality_tests.csv"))
message("Résultats des tests de normalité sauvegardés")

# =============================================================================
# TEST DE MULTICOLINÉARITÉ (VIF)
# =============================================================================

message("\n=== Test de multicollinéarité (VIF) ===")

# Création d'un modèle avec toutes les variables
model_data <- data %>%
  select(all_of(numeric_vars)) %>%
  na.omit()

if (ncol(model_data) > 1) {
  # Modèle de régression avec le taux de chômage comme variable dépendante
  if ("unemployment_rate" %in% colnames(model_data)) {
    independent_vars <- setdiff(colnames(model_data), "unemployment_rate")
    formula <- as.formula(paste("unemployment_rate ~", 
                                 paste(independent_vars, collapse = " + ")))
    
    vif_model <- lm(formula, data = model_data)
    
    # Calcul du VIF
    vif_values <- car::vif(vif_model)
    
    vif_results <- data.frame(
      variable = names(vif_values),
      vif = as.numeric(vif_values),
      interpretation = ifelse(as.numeric(vif_values) > 10, 
                             "Multicollinéarité sévère",
                             ifelse(as.numeric(vif_values) > 5,
                                   "Multicollinéarité modérée",
                                   "Pas de multicollinéarité")),
      stringsAsFactors = FALSE
    )
    
    print(vif_results)
    write_csv(vif_results, here::here("outputs", "vif_results.csv"))
    message("Résultats VIF sauvegardés")
  }
}

# =============================================================================
# TEST DE COINTÉGRATION
# =============================================================================

message("\n=== Test de cointégration ===")

# Test de cointégration de Johansen (pour séries multivariées)
if (length(numeric_vars) >= 2) {
  tryCatch({
    # Préparation des données en format matricielle
    coint_data <- data %>%
      select(all_of(numeric_vars)) %>%
      na.omit() %>%
      as.matrix()
    
    # Test de Johansen
    johansen_test <- ca.jo(coint_data, type = "trace", ecdet = "none", K = 2)
    
    message("Test de cointégration de Johansen :")
    print(summary(johansen_test))
    
    # Sauvegarde des résultats
    johansen_summary <- summary(johansen_test)
    saveRDS(johansen_summary, here::here("outputs", "cointegration_test.rds"))
    message("Résultats du test de cointégration sauvegardés")
    
  }, error = function(e) {
    warning(paste("Erreur test de cointégration :", e$message))
  })
}

# =============================================================================
# TEST DE CAUSALITÉ DE GRANGER
# =============================================================================

message("\n=== Test de causalité de Granger ===")

#' Test de causalité de Granger
#' @param x Variable causale
#' @param y Variable effet
#' @param lag Nombre de retards
#' @return Liste avec statistique de test, p-value, et interprétation
test_granger <- function(x, y, lag = 4) {
  tryCatch({
    test <- grangertest(x, y, order = lag)
    list(
      test = "Granger",
      lag = lag,
      statistic = test$F[1],
      p_value = test[4, "Pr(>F)"],
      interpretation = ifelse(test[4, "Pr(>F)"] < 0.05, 
                              "Causalité détectée (rejet de H0)",
                              "Pas de causalité (non-rejet de H0)")
    )
  }, error = function(e) {
    warning(paste("Erreur test Granger :", e$message))
    list(test = "Granger", error = e$message)
  })
}

granger_results <- data.frame(
  cause = character(),
  effect = character(),
  statistic = numeric(),
  p_value = numeric(),
  interpretation = character(),
  stringsAsFactors = FALSE
)

# Test de causalité vers le taux de chômage
if ("unemployment_rate" %in% numeric_vars) {
  other_vars <- setdiff(numeric_vars, "unemployment_rate")
  
  for (var in other_vars) {
    message(paste("\nTest de causalité :", var, "-> unemployment_rate"))
    
    granger_result <- test_granger(data[[var]], data$unemployment_rate, lag = 4)
    if (!"error" %in% names(granger_result)) {
      message(paste("  Stat =", round(granger_result$statistic, 4), 
                    ", p-value =", round(granger_result$p_value, 4),
                    "-", granger_result$interpretation))
      granger_results <- rbind(granger_results, data.frame(
        cause = var,
        effect = "unemployment_rate",
        statistic = granger_result$statistic,
        p_value = granger_result$p_value,
        interpretation = granger_result$interpretation,
        stringsAsFactors = FALSE
      ))
    }
  }
}

write_csv(granger_results, here::here("outputs", "granger_causality.csv"))
message("Résultats des tests de causalité de Granger sauvegardés")

# =============================================================================
# SYNTHÈSE DES TESTS
# =============================================================================

message("\n=== Synthèse des tests ===")

test_summary <- list(
  stationarity = stationarity_results,
  autocorrelation = autocorr_results,
  heteroscedasticity = hetero_results,
  normality = normality_results,
  granger = granger_results,
  analysis_date = Sys.time()
)

saveRDS(test_summary, here::here("outputs", "econometric_tests_summary.rds"))
message("Synthèse des tests économétriques sauvegardée")

message("\n=== Tests économétriques terminés ===")
message("Tous les résultats ont été sauvegardés dans le répertoire outputs/")
