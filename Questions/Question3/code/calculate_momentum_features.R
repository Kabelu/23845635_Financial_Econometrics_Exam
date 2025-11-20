calculate_momentum_features <- function(data, ticker_col, date_col, return_col,
                                        mom_window = 12, mom_lag = 1, fwd_window = 3) {

    data %>%
        group_by({{ticker_col}}) %>%
        arrange({{date_col}}) %>%
        mutate(
            # 1. Calculate Rolling Return (Compounded)
            # roll_prod requires (1+R), so we add 1, multiply, then subtract 1
            Roll_Cum = RcppRoll::roll_prod(1 + {{return_col}}, n = mom_window, fill = NA, align = "right") - 1,

            # 2. Momentum Signal: Lag the cumulative return by 'mom_lag' (Standard is 1 month)
            Momentum_Signal = lag(Roll_Cum, mom_lag),

            # 3. Forward Return (for Information Coefficient)
            # We want the return of t+1...t+n relative to signal at t
            Ret_Fwd = lead(RcppRoll::roll_prod(1 + {{return_col}}, n = fwd_window, fill = NA, align = "left") - 1, 1),

            # 4. Forward Signal (for Signal Decay analysis)
            Signal_Fwd = lead(Momentum_Signal, fwd_window)
        ) %>%

        filter(!is.na(Momentum_Signal)) %>% # Remove rows where signal hasn't formed yet
        ungroup() %>%
        arrange({{ticker_col}}, {{date_col}})
}