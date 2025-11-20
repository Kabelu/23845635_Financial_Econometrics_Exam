calculate_rolling_correlations <- function(active_data, fund_data, benchmark_data, fund_name_str = "ABC_Fund", window = 36) {

    # 1. Prepare the merged dataset
    df_merged <- bind_rows(
        active_data %>% group_by(date) %>%
            summarise(active_mean = mean(Returns)) %>%

            pivot_longer(values_to = "Returns", names_to = "Name", cols = -date),

        fund_data %>% select(date, Name, Returns)
    ) %>%
        left_join(benchmark_data %>% select(date, Bench_Ret = Returns), by = "date")


    # 2. Calculate Fund Correlation
    ABC_Diff <- df_merged %>%
        filter(Name == fund_name_str) %>%
        mutate(Roll_Corr_ABC = runCor(Returns, Bench_Ret, n = window))

    # 3. Calculate Active Mean Correlation
    Active_Diff <- df_merged %>%
        filter(Name == "active_mean") %>%
        mutate(Roll_Corr_active = runCor(Returns, Bench_Ret, n = window))

    # 4. Bind and Pivot final result
    bind_rows(ABC_Diff, Active_Diff) %>%
        pivot_longer(cols = c(Roll_Corr_active, Roll_Corr_ABC),
                     names_to = "Roll_Corr", values_to = "Roll_Corr_value") %>%
        filter(!is.na(Roll_Corr_value))
}
