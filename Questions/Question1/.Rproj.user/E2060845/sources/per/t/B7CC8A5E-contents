rm(list = ls())
graphics.off()
cat('\f')

# Load Packages
pacman::p_load(pacman)
p_load("PerformanceAnalytics", "RcppRoll", "tbl2xts",
       "fmxdat", "tidyverse", "TTR")

install.packages("Texevier")
# Load data
Benchmark <- read_rds("data/Capped_SWIX.rds")
Active_Managers <- read_rds("data/Active_Managers.rds")
ABC_Fund <- read_rds("data/ABC_Fund.rds")



# Getting the 3-year Rolling returns for all the funds

## Benchmark fund
Benchmark_roll <- Benchmark %>% arrange(date) %>%
    group_by(Name) %>%

    mutate(bench_roll = roll_prod(1+Returns, 36,
                                  fill = NA, align = "right")^(12/36) - 1) %>%

    group_by(date, Name) %>% filter(any(!is.na(bench_roll))) %>%
    ungroup() %>%
    mutate(Y = format(date, "%Y")) %>% select(date, Y, bench_roll)


## Active Funds
Active_Managers_roll <- Active_Managers %>% arrange(date) %>%
    group_by(Name) %>%

    mutate(active_roll = roll_prod(1+Returns, 36,
                                  fill = NA, align = "right")^(12/36) - 1) %>%

    group_by(date, Name) %>% filter(any(!is.na(active_roll))) %>%
    ungroup() %>%
    mutate(Y = format(date, "%Y")) %>% select(date, Y, Name, active_roll)



## ABC_Fund
ABC_Fund_roll <- ABC_Fund %>% arrange(date) %>%
    group_by(Name) %>%

    mutate(ABC_roll = roll_prod(1+Returns, 36,
                                   fill = NA, align = "right")^(12/36) - 1) %>%

    group_by(date, Name) %>% filter(any(!is.na(ABC_roll))) %>%
    ungroup() %>%
    mutate(Y = format(date, "%Y")) %>% select(date, Y, ABC_roll)

# Calculating the Betas

AM_Beta <- Active_Managers_roll %>%
    left_join(Benchmark_roll, by = c("date", "Y")) %>%
    group_by(Y, Name) %>%
    summarise(AM_Beta = coef(lm(active_roll ~ bench_roll))[2])

ABC_Beta <- ABC_Fund_roll %>%
    left_join(Benchmark_roll, by = c("date", "Y")) %>%
    group_by(Y) %>%
    summarise(ABC_Beta = coef(lm(ABC_roll ~ bench_roll))[2])


# Plotting the Betas

Main_box <- AM_Beta %>% left_join(ABC_Beta, by = c("Y")) %>% select(-Name) %>%
    filter(Y >= 2016)


Main_box_plot <- Main_box %>% ggplot +

    geom_boxplot(aes(y = Y, x = AM_Beta), col = "darkslategray",
                 fill = "lightblue", width = 0.5) +

    labs(title = "Comparison of 3-Year Rolling Beta Estimates Between Active Funds and The ABC Fund",
         subtitle = "", y = "", x = "Rolling 3-Year Beta",
         caption = "Note:\nThe orange diamond represents The ABC Fund's 3-Year Rolling Beta.\nThe boxplots represent the Beta's of Active managers throughout repective periods") +

    theme_fmx(title.size = ggpts(30), subtitle.size = ggpts(5),
              caption.size = ggpts(25), CustomCaption = T) +

    scale_x_continuous(breaks = seq(from = - 8.0, to = 3.0, by = 1.0)) +

    geom_point(aes(y = Y, x = ABC_Beta), col = "#FF4500", size = 3,
               shape = 18)

Main_box_plot



# Relative performance over time

Avg_AM_ROll <- Active_Managers_roll %>% group_by(date) %>%
    summarise(active_roll_mean = mean(active_roll))


Main_Roll <- ABC_Fund_roll %>%
    left_join(Avg_AM_ROll, by = "date") %>% select(-Y) %>%
    left_join(Benchmark_roll, by = "date") %>% select(-Y) %>%
    pivot_longer(cols = -date, names_to = "Fund",
                 values_to = "Roll_Returns") %>%
    arrange(date)


Main_Roll_plot <- Main_Roll %>% ggplot() +
    geom_line(aes(x = date, y = Roll_Returns, col = Fund), size = 1) +
    fmx_cols() +
    labs(title = "Comparative Rolling 3-year returns:",
         subtitle = "ABC Fund vs Mean Active Manager return",
         x = "", x = "3-year rolling return") +

    theme(legend.position = "bottom",
          panel.grid.major = element_blank()
          ) +

    theme_fmx(title.size = ggpts(30), subtitle.size = ggpts(25),
              caption.size = ggpts(25), CustomCaption = F)

Main_Roll_plot




# --- ADDITION: Market Dispersion Analysis ---
?sd.annualized


# 1. Calculate Dispersion (Standard Deviation of Peer Returns at time t)
Market_Dispersion <- Active_Managers %>%
    group_by(date) %>%
    summarise(Dispersion = sd.annualized(Returns, scale = 12, na.rm = TRUE)) %>%
    ungroup()

# 2. Calculate ABC Alpha (Excess return over Benchmark)
ABC_Alpha <- ABC_Fund %>%
    left_join(Benchmark, by = "date", suffix = c("_fund", "_bench")) %>%
    mutate(Alpha = (1+(Returns_fund - Returns_bench))^12 - 1) %>%
    select(date, Alpha)

# 3. Combine and Analyze
Dispersion_Data <- left_join(Market_Dispersion, ABC_Alpha, by = "date")

# 4. Plotting the Insight
Dispersion_Plot <- Dispersion_Data %>%
    ggplot(aes(x = Dispersion, y = Alpha)) +
    geom_point(alpha = 0.6, color = "steelblue") +
    geom_smooth(method = "loess", color = "darkorange", se = FALSE) +
    labs(title = "Does ABC Fund outperform during high dispersion?",
         subtitle = "Regression of ABC Alpha against Peer Dispersion",
         x = "Market Dispersion (Cross-Sectional SD)",
         y = "ABC Fund Alpha (Excess Return)") +
    theme_fmx()

Dispersion_Plot




# --- ADDITION: Rolling Correlation to Benchmark ---

# Use the previously created df_merged (from Step 1)

df_merged <- bind_rows(
    Active_Managers %>% group_by(date) %>%
        summarise(active_mean = mean(Returns)) %>%

        pivot_longer(values_to = "Returns", names_to = "Name", cols = -date),

    ABC_Fund %>% select(date, Name, Returns)
) %>%
    left_join(Benchmark %>% select(date, Bench_Ret = Returns), by = "date")


ABC_Diff <- df_merged %>%
    filter(Name == "ABC_Fund") %>%
    mutate(Roll_Corr_ABC = runCor(Returns, Bench_Ret, n = 36))

Active_Diff <- df_merged %>%
    filter(Name == "active_mean") %>%
    mutate(Roll_Corr_active = runCor(Returns, Bench_Ret, n = 36))

df_merged <- bind_rows(ABC_Diff, Active_Diff) %>%
    pivot_longer(cols = c(Roll_Corr_active, Roll_Corr_ABC),
                 names_to = "Roll_Corr", values_to = "Roll_Corr_value") %>%
    filter(!is.na(Roll_Corr_value))


# Plotting Differentiation
Diff_Plot <- df_merged %>%

    ggplot(aes(x = date, y = Roll_Corr_value, colour = Roll_Corr)) +

    geom_line(size = 1) +

    labs(title = "ABC Fund Differentiation",
         subtitle = "Rolling 36-Month Correlation to Benchmark",
         y = "Correlation", x = "") +
    theme_fmx() +
    # Add a reference line (High correlation > 0.9 implies closet indexing)
    geom_hline(yintercept = 0.9, linetype = "dashed", color = "red") +
    annotate("text", x = min(df_merged$date), y = 0.92, label = "Closet Indexing Threshold", hjust=0)

Diff_Plot
