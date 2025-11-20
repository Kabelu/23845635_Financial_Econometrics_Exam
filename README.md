# Introduction

This README contains solutions to the Financial Econometrics 871 Exam
for Kabelu Kamaki of student number: 23845635. It outlines functions
created and the outputs of the respective functions per question.

# Question 1

This question looks at portfolio return comparisons between a main fund
(ABC_Fund), against various active fund manages all relative to a
benchmark fund

``` r
rm(list = ls()) # Clean your environment:
gc() # garbage collection - It can be useful to call gc after a large object has been removed, as this may prompt R to return memory to the operating system.
```

    ##           used (Mb) gc trigger (Mb) max used (Mb)
    ## Ncells  547379 29.3    1220750 65.2   686380 36.7
    ## Vcells 1043866  8.0    8388608 64.0  1876506 14.4

``` r
pacman::p_load(pacman)
p_load(tidyverse)

rm(list = ls()) #Clean the environment
list.files('/code', full.names = T, recursive = T) %>% .[grepl('.R', .)] %>% as.list() %>% walk(~source(.))

list.files('Questions/Question1/code/', full.names = T, recursive = T) %>% as.list() %>% walk(~source(.))

# Load packages
pacman::p_load(pacman)
p_load("PerformanceAnalytics", "RcppRoll", "tbl2xts",
       "fmxdat", "tidyverse", "TTR")



# Load data

Benchmark <- read_rds("data/Capped_SWIX.rds")
Active_Managers <- read_rds("data/Active_Managers.rds")
ABC_Fund <- read_rds("data/ABC_Fund.rds")
```

## Rolling Beta comparisons

In this section, the rolling 3 year beta for active managers is obtained
and compared against the rolling 3 year beta for the ABC fund

### ROlling returns

This function inputs a tidy format data frame, the name of the output
column for rolling returns, and whether the data frame has mulitple
funds, in which case, `include_name = TRUE`

``` r
# Getting the 3-year Rolling returns for all the funds

## Benchmark fund
# 1. Benchmark (Removes 'Name' in select)
Benchmark_roll <- calculate_rolling_3yr(Benchmark, bench_roll, include_name = FALSE)

# 2. Active Funds (Keeps 'Name' in select)
Active_Managers_roll <- calculate_rolling_3yr(Active_Managers, active_roll, include_name = TRUE)

# 3. ABC Fund (Removes 'Name' in select)
ABC_Fund_roll <- calculate_rolling_3yr(ABC_Fund, ABC_roll, include_name = FALSE)
```

## Beta calculation

Beta is then calculated for each date in the data frames, in this case
yearly

``` r
AM_Beta <- Active_Managers_roll %>%
    left_join(Benchmark_roll, by = c("date", "Y")) %>%
    group_by(Y, Name) %>%
    summarise(AM_Beta = coef(lm(active_roll ~ bench_roll))[2])
```

    ## `summarise()` has grouped output by 'Y'. You can override using the `.groups`
    ## argument.

``` r
ABC_Beta <- ABC_Fund_roll %>%
    left_join(Benchmark_roll, by = c("date", "Y")) %>%
    group_by(Y) %>%
    summarise(ABC_Beta = coef(lm(ABC_roll ~ bench_roll))[2])
```

### Boxplot

This function inputs the active manager Beta and ABC fund Beta data to
create a boxplot, The start year is also specified with the default
start year being 2016.

``` r
Main_box_plot <- create_beta_boxplot(
  am_data = AM_Beta, 
  fund_data = ABC_Beta, 
  am_beta_col = AM_Beta,      # The column name in the AM dataframe
  fund_beta_col = ABC_Beta,   # The column name in the Fund dataframe
  start_year = 2016
)

# View the plot
Main_box_plot
```

    ## Warning: Removed 10 rows containing non-finite outside the scale range
    ## (`stat_boxplot()`).

![](README_files/figure-markdown_github/Boxplot-1.png)

# Relative performance overtime

This function calculates the average daily return of active managers,
merges it with the ABC Fund and Benchmark datasets, and generates a line
chart comparing their rolling returns. To run it, simply provide the
three pre-calculated dataframes and specify which column contains the
active manager returns to be averaged.

``` r
Main_Roll_plot <- create_rolling_comparison_plot(
  active_mgr_data = Active_Managers_roll,
  fund_data = ABC_Fund_roll,
  benchmark_data = Benchmark_roll,
  active_col = active_roll
)

# View the plot
Main_Roll_plot
```

![](README_files/figure-markdown_github/3-Year%20rolling%20return%20plot-1.png)

# Rolling Correlation to benchmark

This function consolidates the return data, calculates the rolling
correlation of both the specific fund and the average active manager
against the benchmark over a defined window (default 36 months), and
outputs a tidy dataset ready for visualization.

``` r
df_merged <- calculate_rolling_correlations(
  active_data = Active_Managers, 
  fund_data = ABC_Fund, 
  benchmark_data = Benchmark,
  fund_name_str = "ABC_Fund",
  window = 36
)
```

Then plotted on a lineline chart visualizing the rolling correlations of
the ABC and active funds against a benchmark, including a dashed
reference line at a specific threshold (default 0.9) to visually
indicate “closet indexing” risks.

``` r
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
```

    ## Warning: Using `size` aesthetic for lines was deprecated in ggplot2 3.4.0.
    ## ℹ Please use `linewidth` instead.
    ## This warning is displayed once every 8 hours.
    ## Call `lifecycle::last_lifecycle_warnings()` to see where this warning was
    ## generated.

``` r
Diff_Plot
```

![](README_files/figure-markdown_github/Rolling%20correlation%20plot-1.png)

# Market Dispersion and performance

Then done is grouping the Active_Managers dataset by date to isolate
returns for that specific time period. It then calculates the
cross-sectional annualized standard deviation of those returns (assuming
monthly data with scale = 12) to quantify dispersion. Finally, it
ungroups the data to create a clean dataframe mapping dates to their
respective dispersion values.

``` r
# Dispersion (Annualised Standard Deviation of Active Manager Returns at time t)
Market_Dispersion <- Active_Managers %>%
    group_by(date) %>%
    summarise(Dispersion = sd.annualized(Returns, scale = 12, na.rm = TRUE)) %>%
    ungroup()
```

Merge the ABC_Fund and Benchmark datasets by date to align their return
series. It calculates the fund’s Alpha by subtracting the benchmark
return from the fund return and geometrically annualising this
difference. The result is a simplified dataframe containing only the
date and the calculated annualized excess return.

``` r
# ABC Alpha (Excess return over Benchmark)

ABC_Alpha <- ABC_Fund %>%
    left_join(Benchmark, by = "date", suffix = c("_fund", "_bench")) %>%
    mutate(Alpha = (1+(Returns_fund - Returns_bench))^12 - 1) %>%
    select(date, Alpha)
```

The dispersion and alpha datasets are then joined to create a scatter
plot visualizing the relationship between Market Dispersion (x-axis) and
ABC Fund Alpha (y-axis). It adds semi-transparent points and a LOESS
smoothing line to visually identify correlations or non-linear trends
between peer volatility and fund outperformance.

``` r
Dispersion_Data <- 
left_join(Market_Dispersion, ABC_Alpha, by = "date")

Dispersion_Plot <- left_join(Market_Dispersion, ABC_Alpha, by = "date") %>% 
    
    ggplot(aes(x = Dispersion, y = Alpha)) +
    
    geom_point(alpha = 0.6, color = "steelblue") +
    
    geom_smooth(method = "loess", color = "darkorange", se = FALSE) +
    
    labs(title = "Does ABC Fund outperform during high dispersion?",
         subtitle = "Regression of ABC Alpha against Peer Dispersion",
         x = "Market Dispersion (Cross-Sectional SD)",
         y = "ABC Fund Alpha (Excess Return)") +
    
    theme_fmx()

Dispersion_Plot
```

    ## `geom_smooth()` using formula = 'y ~ x'

    ## Warning: Removed 80 rows containing non-finite outside the scale range
    ## (`stat_smooth()`).

    ## Warning: Removed 80 rows containing missing values or values outside the scale range
    ## (`geom_point()`).

![](README_files/figure-markdown_github/Dispersion%20and%20performance%20plot-1.png)

# Question 2

This question analyses volatility and the peak to trough variations in a
year for mid, large and small caps over time.

``` r
rm(list = ls()) # Clean your environment:
gc() # garbage collection - It can be useful to call gc after a large object has been removed, as this may prompt R to return memory to the operating system.
```

    ##           used  (Mb) gc trigger  (Mb) max used  (Mb)
    ## Ncells 2365317 126.4    4049404 216.3  4049404 216.3
    ## Vcells 4154231  31.7    8388608  64.0  7386065  56.4

``` r
pacman::p_load(pacman)
p_load(tidyverse)

rm(list = ls()) #Clean the environment
list.files('/code', full.names = T, recursive = T) %>% .[grepl('.R', .)] %>% as.list() %>% walk(~source(.))

list.files('Questions/Question2/code/', full.names = T, recursive = T) %>% as.list() %>% walk(~source(.))

# Load packages
pacman::p_load(pacman)
p_load("tidyverse", "PerformanceAnalytics",
       "lubridate", "tbl2xts", "fmxdat")

# Load Data

holdrets <- read_rds("data/Hold_Rets_Sectors.rds")

# Cleaning data

df <- holdrets %>%
    filter(!is.na(Return)) %>%
    
    mutate(Year = format(date, "%Y")) %>% filter(!is.na(Group))
```

## Volatility comparisons

This function takes cleaned daily return data, groups it by Ticker and
Year to compute the annualized volatility (assuming 252 trading days),
and outputs a boxplot comparing the volatility distributions across
different categories (e.g., Market Cap sizes), highlighting outliers in
red.

``` r
g_vol <- analyze_volatility_by_group(
  data = df,
  ticker_col = Tickers,
  group_col = Group,
  year_col = Year,
  return_col = Return
)

# View the plot
g_vol
```

![](README_files/figure-markdown_github/unnamed-chunk-3-1.png)

This function then calculates the Maximum Drawdown (the largest
peak-to-trough decline) for every stock in every year using
PerformanceAnalytics. It then aggregates this data into a faceted
boxplot, splitting the view by Sector and coloring by Group (Size),
allowing you to visually compare downside risk across different market
segments over time.

``` r
g_draw <- analyze_drawdowns_by_sector(
  data = df,
  ticker_col = Tickers,
  group_col = Group,
  sector_col = Sector,
  year_col = Year,
  return_col = Return
)
```

    ## Warning: There were 1850 warnings in `summarise()`.
    ## The first warning was:
    ## ℹ In argument: `Max_Drawdown = PerformanceAnalytics::maxDrawdown(Return)`.
    ## ℹ In group 1: `Tickers = "ABG"`, `Group = "Large_Caps"`, `Sector =
    ##   "Financials"`, `Year = "2015"`.
    ## Caused by warning in `merge.zoo()`:
    ## ! Index vectors are of different classes: integer POSIXct
    ## ℹ Run `dplyr::last_dplyr_warnings()` to see the 1849 remaining warnings.

``` r
# View the plot
g_draw
```

![](README_files/figure-markdown_github/unnamed-chunk-4-1.png)

## Risk-adjusted return

High volatility is fine if returns are high. This checks whether small
Caps compensate for the risk. The function aggregates daily data to
calculate annualized return and annualized volatility for each group and
year. It then plots these points on a scatter chart to visualize the
risk-return tradeoff, labeling specific years and adding reference lines
for zero return and average volatility to help identify outperforming
periods (top-left quadrant) versus underperforming ones.

``` r
g_scatter <- create_risk_return_scatter(
  data = df,
  group_col = Group,
  year_col = Year,
  return_col = Return
)

# View the plot
g_scatter
```

![](README_files/figure-markdown_github/unnamed-chunk-5-1.png)

## Skewness and Kurtosis

This is to show the characteristics of the tails and how deviations from
the mean behave.

``` r
g_tails <- analyze_tail_risk(
  data = df,
  group_col = Group,
  return_col = Return
)

# View the plot
g_tails
```

![](README_files/figure-markdown_github/unnamed-chunk-6-1.png)

# Question 3

``` r
rm(list = ls()) # Clean your environment:
gc() # garbage collection - It can be useful to call gc after a large object has been removed, as this may prompt R to return memory to the operating system.
```

    ##           used  (Mb) gc trigger  (Mb) max used  (Mb)
    ## Ncells 2476143 132.3    4049404 216.3  4049404 216.3
    ## Vcells 7599509  58.0   19635693 149.9 19318793 147.4

``` r
pacman::p_load(pacman)
p_load(tidyverse)

rm(list = ls()) #Clean the environment

list.files('Questions/Question3/code', full.names = T, recursive = T) %>% .[grepl('.R', .)] %>% as.list() %>% walk(~source(.))

# Load packagees

pacman::p_load(pacman)
p_load("tidyverse", "PerformanceAnalytics",
       "lubridate", "tbl2xts", "fmxdat", "RcppRoll")


# Data to be used

holdrets <- read_rds("data/Hold_Rets_Sectors.rds") 
Port_holds <- read_rds("data/Fund_Holds.rds")
```

First to match the monthly returns. This function transforms a daily
return series into a monthly series. It creates a grouping variable YM
(Year-Month), compounds the daily returns within that month to get the
full monthly return, and ensures that static data (like Sector and
Group) is preserved by taking the last available value for that month.

``` r
uni_monthly <- calculate_monthly_returns(
  data = holdrets,
  date_col = date,
  ticker_col = Tickers,
  return_col = Return,
  sector_col = Sector,
  group_col = Group
)
```

Then this function constructs your strategy’s “Feature Matrix” by
calculating the Signal (compounded past returns lagged by one month to
avoid microstructure noise) and the Target (future cumulative returns),
aligning them on the same row to prepare the data for predictive
analysis or backtesting.

``` r
mom_data <- calculate_momentum_features(
  data = uni_monthly,
  ticker_col = Tickers,
  date_col = date,
  return_col = Monthly_Ret,
  mom_window = 12, # 12-month lookback
  mom_lag = 1,     # Skip most recent month
  fwd_window = 3   # 3-month holding period
)
```

## Information Coefficient

Rank correlation between Signal(t) and Return(t+1 to t+3).
“analyze_information_coefficient” assesses the predictive skill of your
factor. It calculates the Information Coefficient (IC) for each month,
which is the Spearman rank correlation between your strategy’s signal
today and the future returns. It then smooths this volatile metric using
a rolling average (default 12 months) and plots it against time. A
consistently positive IC indicates your signal effectively ranks stocks
that will outperform.

``` r
g_ic <- analyze_information_coefficient(
  data = mom_data,
  date_col = date,
  signal_col = Momentum_Signal,
  forward_ret_col = Ret_Fwd,
  min_breadth = 20,    # Require at least 20 stocks per month
  smooth_window = 12   # 12-month rolling average
)

# View the plot
g_ic
```

    ## Warning: Removed 11 rows containing missing values or values outside the scale range
    ## (`geom_line()`).

![](README_files/figure-markdown_github/unnamed-chunk-10-1.png)

We then compute the Spearman correlation between today’s momentum signal
(Momentum_Signal) and its value three months later (Signal_3M_Fwd) for
each date, then averages those correlations to measure signal
persistence. The resulting decay coefficient—printed to the
console—shows how quickly the signal’s information fades and thus how
much turnover it implies.

``` r
decay_stats <- mom_data %>%
    group_by(date) %>%
    summarise(Autocorr = cor(Momentum_Signal, Signal_Fwd, method = "spearman", use = "pairwise.complete.obs"))

avg_decay <- mean(decay_stats$Autocorr, na.rm = T)
cat("Average 3-Month Signal Autocorrelation (Decay):", round(avg_decay, 3), "\n")
```

    ## Average 3-Month Signal Autocorrelation (Decay): 0.735

## Quintile Performance

To do quintile performance stocks are grouped every month into quintiles
based on their signal strength, calculates the equal-weighted return of
each quinitle, and compounds these returns over time. It outputs a
log-scale chart, allowing to instantly verify if the strategy is
monotonic.

``` r
g_quint <- analyze_quintile_performance(
  data = mom_data,
  date_col = date,
  signal_col = Momentum_Signal,
  return_col = Monthly_Ret,
  buckets = 5
)

# View the plot
g_quint
```

![](README_files/figure-markdown_github/unnamed-chunk-12-1.png)

# Quesiton 4

``` r
rm(list = ls()) # Clean your environment:
gc() # garbage collection - It can be useful to call gc after a large object has been removed, as this may prompt R to return memory to the operating system.
```

    ##           used  (Mb) gc trigger  (Mb) max used  (Mb)
    ## Ncells 2486649 132.9    4049404 216.3  4049404 216.3
    ## Vcells 7782873  59.4   19635693 149.9 19318793 147.4

``` r
pacman::p_load(pacman)
p_load(tidyverse)

rm(list = ls()) #Clean the environment

list.files('Questions/Question4/code', full.names = T, recursive = T) %>% .[grepl('.R', .)] %>% as.list() %>% walk(~source(.))

# Load packages

p_load("tidyverse", "lubridate", "PerformanceAnalytics", 
       "tbl2xts", "fmxdat")


# Load Data

cncy <- read_rds("data/currencies.rds")
Carry <- read_rds("data/cncy_Carry.rds")
Value <- read_rds("data/cncy_value.rds")
IV <- read_rds("data/cncyIV.rds")
bbdxy <- read_rds("data/bbdxy.rds")

# Preparing currency returns
cncy_ret <- cncy %>%
    arrange(date) %>%
    group_by(Name) %>%
    mutate(Return = Price / lag(Price) - 1) %>%
    ungroup() %>%
    filter(!is.na(Return)) %>% 
    filter(date >= ymd("2015-01-01")) # Focus on "past few years"

# Prepare Dollar Index (bbdxy)
bbdxy_ret <- bbdxy %>%
    arrange(date) %>%
    mutate(Dollar_Ret = Price / lag(Price) - 1) %>%
    select(date, Dollar_Ret) %>%
    filter(!is.na(Dollar_Ret))
```

## Analysing currency volatility

``` r
g_vol <- analyze_currency_volatility(
  data = cncy_ret,
  name_col = Name,
  return_col = Return,
  highlight_name = "SouthAfrica", # Change this to highlight a different bar
  suffix_to_remove = "_Cncy"
)

# View the plot
g_vol
```

![](README_files/figure-markdown_github/unnamed-chunk-14-1.png)

# Question 5

This question seeks to construct a Global Balanced Index Fund portfolio
using a mix of traded global indexes. It is meant to be a balanced index
with the following considerations:

-   Long-only strategy;
-   When using covariance and mean forecasts, use a look-back of at
    least 10 years;
-   Do not hold any assets with less than 5 years’ returns data;
-   Apply Quarterly Rebalancing;
-   Limit exposure to Bonds and credit instruments at 25%;
-   Limit exposure to Equities at 60%;
-   Limit exposure to Commodities to 15%;
-   Limit single asset exposure to 35%

Estimation of a covariance matrix is done using data after 2010

``` r
rm(list = ls()) # Clean your environment:
gc() # garbage collection - It can be useful to call gc after a large object has been removed, as this may prompt R to return memory to the operating system.
```

    ##           used  (Mb) gc trigger  (Mb) max used  (Mb)
    ## Ncells 2496842 133.4    4049404 216.3  4049404 216.3
    ## Vcells 7948854  60.7   19635693 149.9 19318793 147.4

``` r
pacman::p_load(pacman)
p_load(tidyverse)

rm(list = ls()) #Clean the environment

list.files('Questions/Question5/code', full.names = T, recursive = T) %>% .[grepl('.R', .)] %>% as.list() %>% walk(~source(.))

# Load packages

pacman::p_load(pacman)
p_load("tidyverse", "tbl2xts", "ggplot2",
       "PerformanceAnalytics", "rportfolios", "RiskPortfolios",
       "fitHeavyTail", "quadprog", "glue")

# Data to be used


MAA <- read_rds("data/MAA.rds")
MAA <- MAA %>% filter(Ticker %in% c("LUACTRUU Index", "LUAGTRUU Index",
                                    "BCOMTR Index", "LP05TREH Index"))

msci <- read_rds("data/msci.rds") %>% 
    filter(Name %in% c("MSCI ACWI", "MSCI USA", "MSCI RE", "MSCI Jap", "MSCI China"))
```

## Portfolio construction

First the data is combined and cleaned. This function merges the msci
and MAA datasets, standardizes the timestamps, calculates monthly simple
returns, and appends a specific asset class suffix (“\_Eqty”, “\_Bond”,
etc.) to the Ticker names based on predefined rules but can be changed
as needed.

``` r
Main_df_ret <- process_asset_returns(msci, MAA)
```

Missing values in the dataset are then imputed using the
imputed_missing_returns function and but into the relevant tbl format

``` r
Main_df_ret_xts <- Main_df_ret %>%
    tbl_xts(., cols_to_xts = Ret, spread_by = Ticker)
    
Main_df_ret_impute <- impute_missing_return(Main_df_ret_xts %>% xts_tbl(),
                      impute_returns_method = "Drawn_Distribution_Collective")


# relevant data to construct portfolio as at 2010

Portf_df_ret <- Main_df_ret_impute %>% tbl_xts() %>% 
    xts_tbl() 
```

Following now are the constraints required. The function filters the
data by date to calculate the Covariance Matrix (Sigma) and Expected
Returns (mu), ensuring the matrix is positive definite. It then
constructs the constraint matrix (Amat) and vector (bvec) based on the
specified limits for single assets, bonds, equities, and commodities,
returning everything in a structured list.

``` r
# Run the function
opt_inputs <- prepare_quadprog_inputs(
  data = Portf_df_ret,
  start_date = 20100101,
  limit_single = 0.35,
  limit_bond = 0.25, 
  limit_eqty = 0.60, 
  limit_com = 0.15
)

# Extract the variables for use in your solver
Sigma <- opt_inputs$Sigma
mu    <- opt_inputs$mu
Amat  <- opt_inputs$Amat
bvec  <- opt_inputs$bvec
```

Running the opitmisation:

``` r
# meq = 1 means the first constraint (C_Sum) is an Equality
optimal_weights <- quadprog::solve.QP(Dmat = Sigma, 
                          dvec = mu, 
                          Amat = Amat, 
                          bvec = bvec, 
                          meq = 1)$solution

# Extract Weights

Assets <- colnames(Sigma)
names(optimal_weights) <- Assets

# View rounded weights
print(round(optimal_weights, 4))
```

    ## LP05TREH.Index_Bond LUAGTRUU.Index_Bond LUACTRUU.Index_Bond    BCOMTR.Index_Com 
    ##                0.00                0.25                0.00                0.15 
    ##       MSCI.Jap_Eqty       MSCI.USA_Eqty     MSCI.China_Eqty      MSCI.ACWI_Eqty 
    ##                0.00                0.35                0.00                0.25 
    ##        MSCI.RE_None 
    ##                0.00

## Rebalancing quarterly

Running a rolling optimisation, this function performs a rolling window
optimization. It iterates through data quarterly, looks back a defined
period (default 10 years) to calculate the covariance matrix, filters
out assets that don’t meet the minimum history requirement (default 5
years), dynamically builds the constraint matrix based on the assets
remaining, solves for the optimal weights, and returns a list of these
weights indexed by date.

``` r
# Run the optimization
optimization_results <- run_rolling_optimization(
  data = Main_df_ret_impute,    # Your imputed return data
  lookback_months = 120,        # 10 years
  min_history_months = 60,      # 5 years min history to be included
  limit_single = 0.35,
  limit_bond = 0.25,
  limit_eqty = 0.60,
  limit_com = 0.15
)
```

Processing the results as:

``` r
# Combine list into a data frame
Weights_Final <- do.call(rbind, optimization_results) %>%
    as.data.frame() %>%
    rownames_to_column("date") %>%
    mutate(date = as.Date(date)) %>%
    pivot_longer(-date, names_to = "Ticker", values_to = "Weight")

Weights_Final
```

    ## # A tibble: 792 × 3
    ##    date       Ticker                 Weight
    ##    <date>     <chr>                   <dbl>
    ##  1 2000-03-31 LP05TREH.Index_Bond  5.88e- 2
    ##  2 2000-03-31 LUAGTRUU.Index_Bond  1.13e- 1
    ##  3 2000-03-31 LUACTRUU.Index_Bond  7.85e- 2
    ##  4 2000-03-31 BCOMTR.Index_Com     1.5 e- 1
    ##  5 2000-03-31 MSCI.Jap_Eqty        1.30e-19
    ##  6 2000-03-31 MSCI.USA_Eqty        2.98e- 1
    ##  7 2000-03-31 MSCI.China_Eqty     -2.72e-19
    ##  8 2000-03-31 MSCI.ACWI_Eqty       2.37e- 1
    ##  9 2000-03-31 MSCI.RE_None         6.56e- 2
    ## 10 2000-06-30 LP05TREH.Index_Bond  6.22e- 2
    ## # ℹ 782 more rows

Visualising Allocations

``` r
ggplot(Weights_Final, aes(x = date, y = Weight, fill = Ticker)) +
    geom_area(color = "black", size = 0.2, alpha = 0.8) +
    theme_classic() +
    labs(title = "Quarterly Rebalanced Portfolio Allocation", 
         y = "Weight", x = "") +
    scale_y_continuous(labels = scales::percent) +
    scale_fill_brewer(palette = "Paired")
```

![](README_files/figure-markdown_github/unnamed-chunk-22-1.png)
