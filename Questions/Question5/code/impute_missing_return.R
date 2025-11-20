# Distributional draws to make returns a square matrix


impute_missing_return <- function(return_mat, impute_returns_method = "NONE") {
    # Make sure there is a date columns called date
    if(!"date" %in% colnames(return_mat)) stop ("No 'date' column provided in return_mat.
                                                Try again please.")

    # Note the use of 'any' below
    # Also note the 'return' of return_mat - which stops the function and returns return_mat
    if(impute_returns_method %in% c("NONE", "None", "none")) {
        if(any(is.na(return_mat))) warning("There are missing values in the return matrix.
                                           Consider maybe using impute returns method =
                                           'Drawn_Distribution_Own'/
                                           'Drawn_Distribution_Collective")
        return(return_mat)
    }

    if(impute_returns_method == "Average") {

        return_mat <- return_mat %>%
            pivot_longer(cols = -date, names_to = "Stocks", values_to = "Returns") %>%
            group_by(date) %>%
            mutate(Avg = mean(Returns, na.rm = T)) %>%
            mutate(Avg = coalesce(Avg, 0)) %>%  # date with no returns - set avg to zero
            ungroup() %>%
            mutate(Returns = coalesce(Returns, Avg)) %>% select(-Avg) %>%
            pivot_wider(names_from = "Stocks", values_from = "Returns")

        # That is just so much easier when tidy, note the change to longer back to wider format
        return(return_mat)
    } else

        if(impute_returns_method == "Drawn_Distribution_Own") {

            N <- nrow(return_mat)
            return_mat <- left_join(return_mat %>%
                                        pivot_longer(cols = -date, names_to = "Stocks",
                                                     values_to = "Returns"),

                                    return_mat %>%
                                        pivot_longer(cols = -date, names_to = "Stocks",
                                                     values_to = "Returns") %>%
                                        group_by(Stocks) %>%

                                        # density computes kernel density estimates
                                        # disperses the mass of the empirical distribution
                                        # function over a regular grid of at least 512 points
                                        mutate(Dens = list(density(Returns,
                                                                   na.rm = T))) %>%

                                        # Set seed to a random number that is the number of
                                        # seconds since 01-01-1970 divided by 1000 then times
                                        # that by the first term in a random ordering
                                        # of a 100 sample
                                        summarise(set.seed(as.numeric(format(Sys.time(),
                                                                             format = "%s"))/
                                                               1e3*sample(1:100)[1]),
                                                  Random_Draws = list(sample(Dens[[1]]$x,
                                                                             #Random order of above
                                                                             # size = N
                                                                             N,
                                                                             # sampling with replacement
                                                                             replace = T,
                                                                             # vector of prob weights of obtaining a value in the data(automatically normalises to sum to 1)
                                                                             prob =
                                                                                 .$Dens[[1]]$y))),
                                    # For the above, for each stock there is a random
                                    # distribution of returns at each date the stock trades at
                                    by = "Stocks") %>%
                # Random draw from sample:
                mutate(Returns = coalesce(Returns, Random_Draws[[1]][row_number()])) %>% # ask about row_number()
                select(-Random_Draws) %>% ungroup() %>%
                pivot_wider(names_from = "Stocks", values_from = "Returns")

            return(return_mat)
        } else

            if(impute_returns_method == "Drawn_Distribution_Collective") {

                NAll <- nrow(return_mat %>% pivot_longer(cols = -date, names_to = "Stocks",
                                                         values_to = "Returns"))

                return_mat <- bind_cols(return_mat %>%
                                            pivot_longer(cols = -date, names_to = "Stocks",
                                                         values_to = "Returns"),

                                        return_mat %>%
                                            pivot_longer(cols = -date, names_to = "Stocks",
                                                         values_to = "Returns") %>%

                                            mutate(Dens = list(density(Returns,
                                                                       na.rm = T))) %>%

                                            summarise(set.seed(as.numeric(format(Sys.time(),
                                                                                 format = "%s"))/
                                                                   1e3*sample(1:100)[1]),
                                                      Random_Draws = list(sample(Dens[[1]]$x,

                                                                                 NAll,

                                                                                 replace = T,

                                                                                 prob =
                                                                                     .$Dens[[1]]$y)))%>%
                                            # Unnests the list per stock into a columns
                                            unnest(Random_Draws)
                ) %>%
                    mutate(Returns = coalesce(Returns, Random_Draws)) %>%
                    select(-Random_Draws) %>%
                    pivot_wider(names_from = "Stocks", values_from = "Returns")

                return(return_mat)
            } else

                if(impute_returns_method == "Zero") {
                    warning("This is probably not the best idea but who am I to judge...")
                    return_mat[is.na(return_mat)] <- 0
                    return(return_mat)
                } else

                    stop("Please provide a valid impute_returns_method method. Options include:
                    \n'Average', 'Drawn_Distribution_Own', 'Drawn_Distribution_collective', and 'Zero'.")

    return_mat
}
