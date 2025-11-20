create_beta_boxplot <- function(am_data, fund_data, am_beta_col, fund_beta_col,
                                start_year = 2016,
                                title_text = "Comparison of 3-Year Rolling Beta Estimates Between Active Funds and The ABC Fund") {

    # 1. Data Preparation
    # We combine the datasets and filter by the start_year
    data_for_plot <- am_data %>%
        left_join(fund_data, by = c("Y")) %>%
        select(-Name) %>%
        filter(Y >= start_year)

    # 2. Plotting
    # We return the ggplot object
    data_for_plot %>% ggplot +

        # Using {{ }} to dynamically select the AM beta column
        geom_boxplot(aes(y = Y, x = {{am_beta_col}}), col = "darkslategray",
                     fill = "lightblue", width = 0.5) +

        labs(title = title_text,
             subtitle = "", y = "", x = "Rolling 3-Year Beta",
             caption = "Note:\nThe orange diamond represents The ABC Fund's 3-Year Rolling Beta.\nThe boxplots represent the Beta's of Active managers throughout repective periods") +

        # Keeping your custom theme functions exactly as requested
        theme_fmx(title.size = ggpts(30), subtitle.size = ggpts(5),
                  caption.size = ggpts(25), CustomCaption = T) +

        scale_x_continuous(breaks = seq(from = - 8.0, to = 3.0, by = 1.0)) +

        # Using {{ }} to dynamically select the Fund beta column
        geom_point(aes(y = Y, x = {{fund_beta_col}}), col = "#FF4500", size = 3,
                   shape = 18)
}
