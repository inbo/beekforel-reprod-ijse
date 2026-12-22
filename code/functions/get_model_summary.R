library(broom)
library(dplyr)
library(knitr)
library(kableExtra)
library(MASS)
library(ggplot2)
library(DHARMa)

get_model_summary <- function(soort_naam, output_type = "table") {
  
  # 1. Data filteren op basis van soort
  if (tolower(soort_naam) == "alles") {
    df_model <- data_plot
    display_title <- "alle schubvissen"
  } else {
    if (!(soort_naam %in% unique(data_plot$soort))) {
      stop(paste("Soort", soort_naam, "niet gevonden in data_plot."))
    }
    df_model <- data_plot %>% filter(soort == soort_naam)
    display_title <- soort_naam
  }
  
  # 2. Het model fitten
  full_model <- glm(status_bin_num ~ vorklengte, 
                    data = df_model, 
                    family = binomial(link = "logit"))
  
  final_model <- stepAIC(full_model, direction = "backward", trace = 0)
  
  # --- OPTIE 1: TABEL (Coefficienten) ---
  if (output_type == "table") {
    model_results <- tidy(final_model, conf.int = TRUE, exponentiate = TRUE) %>%
      left_join(
        tidy(final_model) %>% dplyr::select(term, estimate_log_odds = estimate),
        by = "term"
      ) %>%
      dplyr::select(
        Variabele = term,
        `Log-Odds` = estimate_log_odds,
        `Odds Ratio` = estimate,
        `Std. Error` = std.error,
        `95% BI Laag` = conf.low,
        `95% BI Hoog` = conf.high,
        `p-waarde` = p.value
      )
    
    return(model_results %>%
             mutate(across(where(is.numeric), ~ round(., 5))) %>%
             mutate(`p-waarde` = ifelse(`p-waarde` < 0.001, "< 0.001", as.character(`p-waarde`))) %>%
             kable(
               caption = paste("Tabel: Coëfficiënten van het logistische regressiemodel voor", display_title, "."),
               booktabs = TRUE, align = "lcccccc"
             ) %>%
             kable_styling(bootstrap_options = c("striped", "hover", "condensed"), full_width = F))
    
    # --- OPTIE 2: PLOT (Logistische Curve) ---
  } else if (output_type == "plot") {
    pred_data <- expand.grid(
      vorklengte = seq(min(df_model$vorklengte, na.rm = TRUE), 
                       max(df_model$vorklengte, na.rm = TRUE), length.out = 200)
    )
    preds <- predict(final_model, newdata = pred_data, type = "link", se.fit = TRUE)
    pred_data <- pred_data %>%
      mutate(
        prob_levend = plogis(preds$fit),
        lower = plogis(preds$fit - 1.96 * preds$se.fit),
        upper = plogis(preds$fit + 1.96 * preds$se.fit)
      )
    
    return(ggplot(pred_data, aes(x = vorklengte, y = prob_levend)) +
             geom_ribbon(aes(ymin = lower, ymax = upper), fill = "steelblue", alpha = 0.15) +
             geom_line(color = "steelblue", linewidth = 1.2) +
             geom_rug(data = df_model, aes(y = status_bin_num), alpha = 0.2, sides = "bl") +
             scale_y_continuous(limits = c(0, 1)) +
             labs(title = paste("Probabiliteit op overleving vs vorklengte (", display_title, ")", sep=""),
                  x = "Vorklengte (mm)", y = "Kans op overleving (0 - 1)") +
             theme_minimal())
    
    # --- OPTIE 3: ASSUMPTIONS (Model Diagnostiek) ---
  } else if (output_type == "assumptions") {
    cat("\n--- 1. Overdispersie Check ---\n")
    ratio <- final_model$deviance / final_model$df.residual
    cat("Deviance / DF ratio:", round(ratio, 3), 
        "\n(Ideaal = 1.0. Waarden > 1.5 wijzen op overdispersie)\n")
    
    cat("\n--- 2. DHARMa Residuen Analyse ---\n")
    # Simuleer residuen op basis van het model
    res <- simulateResiduals(final_model)
    # Plotresiduen vs de verklarende variabele vorklengte
    plot(res)
    
    cat("\n--- 3. Cook's Distance (Invloedrijke punten) ---\n")
    # Plot Cook's Distance; punten boven de 1 zijn zorgwekkend
    plot(final_model, which = 4, main = paste("Cook's Distance -", display_title))
    
    # Optioneel: Temporal Autocorrelation als datum aanwezig is
    if ("datum_time" %in% names(df_model)) {
      cat("\n--- 4. Temporele Autocorrelatie ---\n")
      testTemporalAutocorrelation(res, time = df_model$datum)
    }
    
  } else {
    stop("output_type moet 'table', 'plot' of 'assumptions' zijn.")
  }
}

# --- Gebruik ---
# get_model_summary("blankvoorn", output_type = "assumptions")