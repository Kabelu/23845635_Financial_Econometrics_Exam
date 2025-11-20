run_rolling_optimization <- function(data,
                                     lookback_months = 120,
                                     min_history_months = 60,
                                     limit_single = 0.35,
                                     limit_bond = 0.25,
                                     limit_eqty = 0.60,
                                     limit_com = 0.15) {

    # 1. Get the full return matrix
    # We convert the input data to xts format
    Full_Ret_Wide <- data %>% tbl_xts()

    # 2. Define Rebalancing Dates (Quarters)
    Rebal_Dates <- endpoints(Full_Ret_Wide, on = "quarters")

    # 3. Ensure enough data for the first calculation
    # We filter dates to ensure we have the minimum lookback period
    Rebal_Dates <- Rebal_Dates[Rebal_Dates > lookback_months]

    # 4. Initialize a list to store weights
    weights_list <- list()

    # 5. The Quarterly Loop
    for(i in Rebal_Dates) {

        # A. Define the Window
        # End date is the current rebalancing date
        date_idx <- index(Full_Ret_Wide)[i]

        # Start date is determined by the lookback_months argument
        # We find the index in the data that corresponds to the start
        # (Using 'i - lookback_months' is an approximation for months if data is monthly)

        # Subset the data for this specific window
        Subset_Data <- Full_Ret_Wide[(i - lookback_months):i, ]

        # B. Apply the History Rule
        # Count non-NA (or non-zero) observations for each asset
        valid_assets <- colSums(Subset_Data != 0) >= min_history_months

        # If we have valid assets, proceed
        if(sum(valid_assets) > 0) {

            # Subset returns to valid assets only
            R_run <- Subset_Data[, valid_assets]

            # C. Calculate Inputs for this Window
            Sigma <- cov(R_run)
            Sigma <- as.matrix(Matrix::nearPD(Sigma)$mat)
            mu <- colMeans(R_run) # Simple mean for stability

            # D. Build Dynamic Constraints (Amat/bvec) for THIS set of assets
            Assets_Run <- colnames(R_run)
            N_Run <- length(Assets_Run)

            # --- Constraint Construction ---
            C_Sum <- rep(1, N_Run)
            C_Long <- diag(N_Run)
            C_Single <- -diag(N_Run)

            # Dynamic Groups (using grepl to find suffixes)
            Group_Bond <- ifelse(grepl("_Bond", Assets_Run), -1, 0)
            Group_Eqty <- ifelse(grepl("_Eqty", Assets_Run), -1, 0)
            Group_Com  <- ifelse(grepl("_Com", Assets_Run), -1, 0)

            Amat <- cbind(C_Sum, C_Long, C_Single, Group_Bond, Group_Eqty, Group_Com)

            bvec <- c(1,
                      rep(0, N_Run),
                      rep(-limit_single, N_Run),
                      -limit_bond,
                      -limit_eqty,
                      -limit_com)

            # E. Optimize
            opt <- try(quadprog::solve.QP(Dmat = Sigma, dvec = rep(0, N_Run),
                                          Amat = Amat, bvec = bvec, meq = 1), silent = TRUE)

            # F. Store Results
            if(!inherits(opt, "try-error")) {
                # Create a full weight vector (including zero for excluded assets)
                w_full <- rep(0, ncol(Full_Ret_Wide))
                names(w_full) <- colnames(Full_Ret_Wide)

                # Assign optimized weights to the valid assets
                w_full[Assets_Run] <- opt$solution

                # Save with the date stamp
                weights_list[[as.character(date_idx)]] <- w_full
            }
        }
    }

    # Return the list of weights
    return(weights_list)
}