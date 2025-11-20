prepare_quadprog_inputs <- function(data,
                                    start_date = 20100101,
                                    limit_single = 0.35,
                                    limit_bond = 0.25,
                                    limit_eqty = 0.60,
                                    limit_com = 0.15) {

    # 1. Simple Covariance Matrix
    Sigma <- cov(data %>% filter(date >= lubridate::ymd(start_date)) %>%
                     select(-date), use = "pairwise.complete.obs")

    ## just in case - avoiding a non-positive definite matrix
    Sigma <- as.matrix(Matrix::nearPD(Sigma)$mat)


    # 2. Expected returns vector
    mu <- data %>% summarise(across(-date, ~prod(1+.)^(1/n()) - 1)) %>%
        purrr::as_vector()

    mu <- mu[colnames(Sigma)]


    # 3. Create Constraints (Amat and bvec)

    # Get the asset names from your Sigma matrix
    Assets <- colnames(Sigma)
    N <- length(Assets)

    # Create Constraint Vectors
    # For quadprog: A^T * w >= b0

    # a) Full Investment (Sum w_i = 1)
    C_Sum <- rep(1, N)

    # b) Long Only (w_i >= 0)
    C_Long <- diag(N)

    # c) Single Asset Limit (w_i <= Limit --> -w_i >= -Limit)
    C_Single <- -diag(N)

    # d) Group Constraints
    # We use grepl to find indices based on the suffixes
    Group_Bond <- ifelse(grepl("_Bond", Assets), -1, 0)
    Group_Com  <- ifelse(grepl("_Com", Assets), -1, 0)
    Group_Eqty <- ifelse(grepl("_Eqty", Assets), -1, 0)

    # 4. Combine into Amat
    Amat <- cbind(C_Sum, C_Long, C_Single, Group_Bond, Group_Com, Group_Eqty)

    # 5. Create bvec (RHS values)
    bvec <- c(1,                  # Sum = 1 (Equality)
              rep(0, N),          # w >= 0
              rep(-limit_single, N), # -w >= -Limit
              -limit_bond,        # -Sum(Bond) >= -Limit
              -limit_com,         # -Sum(Com) >= -Limit
              -limit_eqty)        # -Sum(Eqty) >= -Limit

    # Return all objects in a list
    return(list(Sigma = Sigma, mu = mu, Amat = Amat, bvec = bvec))
}