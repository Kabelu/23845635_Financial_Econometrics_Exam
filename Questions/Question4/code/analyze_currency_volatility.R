analyze_currency_volatility <- function(data, name_col, return_col,
                                        highlight_name = "SouthAfrica",
                                        suffix_to_remove = "_Cncy",
                                        title_text = "Currency Volatility Ranking (Annualized SD)") {

    # 1. Calculation: Annualized Standard Deviation by Currency
    vol_ranking <- data %>%
        group_by({{name_col}}) %>%
        summarise(Annualized_Vol = sd({{return_col}}, na.rm = TRUE) * sqrt(252)) %>%

        # Clean the names using the suffix argument
        mutate(Name_Clean = stringr::str_remove({{name_col}}, suffix_to_remove)) %>%

        arrange(desc(Annualized_Vol))

    # 2. Visualization: Volatility Bar Chart
    vol_ranking %>%
        ggplot(aes(x = reorder(Name_Clean, Annualized_Vol), y = Annualized_Vol)) +

        # Dynamic highlighting based on the highlight_name argument
        geom_bar(stat = "identity",
                 fill = ifelse(vol_ranking$Name_Clean == highlight_name, "darkred", "steelblue")) +

        coord_flip() +

        labs(title = title_text,
             subtitle = paste("Highlighted:", highlight_name),
             y = "Annualized Volatility", x = "") +

        theme_fmx() +
        scale_y_continuous(labels = scales::percent)
}