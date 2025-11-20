calculate_rolling_3yr <- function(data, roll_col_name, include_name = FALSE) {

    # We perform the calculation first
    result_step <- data %>%
        arrange(date) %>%
        group_by(Name) %>%

        # We use {{ }} and := to dynamically name the column based on your input
        mutate({{roll_col_name}} := roll_prod(1+Returns, 36,
                                              fill = NA, align = "right")^(12/36) - 1) %>%

        group_by(date, Name) %>% filter(any(!is.na({{roll_col_name}}))) %>%
        ungroup() %>%
        mutate(Y = format(date, "%Y"))

    # We handle the 'select' logic to match your specific blocks
    if (include_name) {
        result_step %>% select(date, Y, Name, {{roll_col_name}})
    } else {
        result_step %>% select(date, Y, {{roll_col_name}})
    }
}