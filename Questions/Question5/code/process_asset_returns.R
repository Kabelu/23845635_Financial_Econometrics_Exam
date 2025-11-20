process_asset_returns <- function(msci_data, maa_data,
                                  # We define the vector inputs here with your defaults
                                  eqty_tickers = c("MSCI.Jap", "MSCI.USA", "MSCI.China", "MSCI.ACWI"),
                                  com_tickers = c("BCOMTR.Index"),
                                  bond_tickers = c("LUAGTRUU.Index", "LP05TREH.Index", "LUACTRUU.Index"),
                                  none_tickers = c("MSCI.RE")) {

    # 1. Combine data and standardise time series
    Main_df <- bind_rows(msci_data %>% rename(Ticker = Name),
                         maa_data %>% select(-Name)) %>%
        arrange(date) %>%
        tbl_xts(., cols_to_xts = Price, spread_by = Ticker) %>%
        xts_tbl() %>% pivot_longer(cols = -date,
                                   names_to = "Ticker", values_to = "Price")

    # 2. Calculate Returns and Classify using the input vectors
    Main_df %>% mutate(YM = format(date, "%Y%b")) %>%

        group_by(Ticker, YM) %>% filter(date == last(date)) %>% arrange(date) %>%

        group_by(Ticker) %>% mutate(Ret = Price/lag(Price) - 1) %>%

        filter(date > first(date)) %>% select(date, Ticker, Ret) %>%

        mutate(Instrument = case_when(
            Ticker %in% eqty_tickers ~ "Eqty",
            Ticker %in% com_tickers  ~ "Com",
            Ticker %in% bond_tickers ~ "Bond",
            Ticker %in% none_tickers ~ "None",
            TRUE ~ NA_character_),

            Ticker = paste0(Ticker, "_", Instrument)) %>% arrange(date, Instrument)
}