library(dplyr)
library(ggplot2)
library(knitr)

# De aangepaste functie 'get_survival_data' met ondersteuning voor "alles"
get_survival_data <- function(soort_naam, bin_width = 100, output_type = "plot") {
  
  # 1. Bepaal de dataset op basis van de soortnaam
  if (tolower(soort_naam) == "alles") {
    df_filtered <- data_plot
    display_name <- "alle schubvissen"
  } else {
    # Controleer of de soortnaam aanwezig is
    if (!(soort_naam %in% unique(data_plot$soort))) {
      stop(paste("Soort", soort_naam, "niet gevonden in data_plot."))
    }
    df_filtered <- data_plot %>% filter(soort == soort_naam)
    display_name <- soort_naam
  }
  
  # 2. Berekeningen uitvoeren
  df_result <- df_filtered %>%
    mutate(
      is_survival = status_bin_num,
      # Het midden van de bin bepalen voor de x-as positionering
      lengte_klasse = floor(vorklengte / bin_width) * bin_width + bin_width/2
    ) %>%
    group_by(lengte_klasse) %>%
    summarise(
      n = n(),
      gem_overleving = mean(is_survival, na.rm = TRUE),
      # Binomiale standaardfout voor het 95% betrouwbaarheidsinterval
      se = sqrt((gem_overleving * (1 - gem_overleving)) / n),
      .groups = "drop"
    ) %>%
    mutate(
      Interval = paste0(lengte_klasse - bin_width/2, " - ", lengte_klasse + bin_width/2, " mm"),
      Overleving_perc = gem_overleving * 100,
      Lower = pmax(0, (gem_overleving - 1.96 * se) * 100),
      Upper = pmin(100, (gem_overleving + 1.96 * se) * 100)
    )
  
  # 3. Output genereren
  if (output_type == "table") {
    return(df_result %>%
             mutate(across(c(Overleving_perc, Lower, Upper), round, 1)) %>%
             dplyr::select(Interval, `Aantal (n)` = n, `Overleving (%)` = Overleving_perc, 
                           `95% BI Laag` = Lower, `95% BI Hoog` = Upper) %>%
             kable(caption = paste("Tabel: Overleving per", bin_width, "mm voor", display_name)))
    
  } else if (output_type == "plot") {
    return(ggplot(df_result, aes(x = lengte_klasse, y = Overleving_perc)) +
             geom_line(color = "steelblue", linewidth = 1, alpha = 0.5) +
             geom_point(aes(size = n), color = "steelblue", alpha = 0.4) +
             geom_errorbar(aes(ymin = Lower, ymax = Upper), width = bin_width/4, color = "black", linewidth = 0.7) +
             scale_size_area(max_size = 12) +
             scale_x_continuous(breaks = seq(0, max(df_result$lengte_klasse, na.rm = TRUE) + bin_width, by = bin_width)) +
             coord_cartesian(ylim = c(0, 100)) +
             labs(title = paste("Overlevingstrend voor", display_name),
                  subtitle = paste("Bin-breedte:", bin_width, "mm"),
                  x = "Vorklengte (mm)",
                  y = "Overleving (%)",
                  size = "Steekproefomvang (n)") +
             theme_minimal())
    
  } else {
    stop("output_type moet 'table' of 'plot' zijn.")
  }
}

# --- Gebruik ---
# get_survival_data("alles", bin_width = 50, output_type = "plot")