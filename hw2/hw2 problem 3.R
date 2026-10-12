two_sample_t <- function(x, y, equal_var = FALSE, alpha = 0.05) {
  # Sample summaries
  nx <- length(x);  ny <- length(y)
  mx <- mean(x);    my <- mean(y)
  vx <- var(x);     vy <- var(y)
  
  if (equal_var) {
    # Pooled two-sample t-test
    sp2    <- ((nx - 1) * vx + (ny - 1) * vy) / (nx + ny - 2)
    se     <- sqrt(sp2 * (1 / nx + 1 / ny))
    df     <- nx + ny - 2
    method <- "Pooled"
  } else {
    # Welch two-sample t-test
    se     <- sqrt(vx / nx + vy / ny)
    df     <- (vx / nx + vy / ny)^2 /
      ((vx / nx)^2 / (nx - 1) + (vy / ny)^2 / (ny - 1))
    method <- "Welch"
  }
  
  t_stat  <- (mx - my) / se
  p_value <- 2 * pt(abs(t_stat), df = df, lower.tail = FALSE)
  
  list(
    method  = method,
    t_stat  = t_stat,
    df      = df,
    p_value = p_value,
    reject  = p_value < alpha
  )
}



x_check <- c(12, 15, 14, 10, 13)
y_check <- c(9, 11, 8, 10, 7, 12, 9, 8)
# Reference calculations; compare with your own function.
t.test(x_check, y_check, var.equal = FALSE)
t.test(x_check, y_check, var.equal = TRUE)
       
two_sample_t(x_check, y_check, FALSE)
two_sample_t(x_check, y_check, TRUE)


B <- 1000
n_x <- 20
n_y <- 40
alpha <- 0.05

scenarios <- data.frame(
  scenario = c("equal_null", "unequal_null", "equal_shift", "unequal_shift"),
  mean_x = c(0, 0, 0, 0),
  mean_y = c(0, 0, 1, 1),
  sd_x   = c(1, 3, 1, 3),
  sd_y   = c(1, 1, 1, 1)
)

set.seed(2026)

n_rows <- nrow(scenarios) * B * 2
simulation_results <- data.frame(
  scenario  = character(n_rows),
  replicate = integer(n_rows),
  method    = character(n_rows),
  t_stat    = numeric(n_rows),
  df        = numeric(n_rows),
  p_value   = numeric(n_rows),
  reject    = logical(n_rows),
  stringsAsFactors = FALSE
)

row <- 1
for (s in seq_len(nrow(scenarios))) {
  for (b in seq_len(B)) {
    x <- rnorm(n_x, mean = scenarios$mean_x[s], sd = scenarios$sd_x[s])
    y <- rnorm(n_y, mean = scenarios$mean_y[s], sd = scenarios$sd_y[s])

    for (ev in c(FALSE, TRUE)) {
      res <- two_sample_t(x, y, equal_var = ev, alpha = alpha)
      
      simulation_results$scenario[row]  <- scenarios$scenario[s]
      simulation_results$replicate[row] <- b
      simulation_results$method[row]    <- res$method
      simulation_results$t_stat[row]    <- res$t_stat
      simulation_results$df[row]        <- res$df
      simulation_results$p_value[row]   <- res$p_value
      simulation_results$reject[row]    <- res$reject
      row <- row + 1
    }
  }
}

head(simulation_results, 6)
nrow(simulation_results)   # 8000

groups <- split(
  simulation_results,
  list(simulation_results$scenario, simulation_results$method),
  drop = TRUE
)

simulation_summary <- do.call(rbind, lapply(groups, function(d) {
  data.frame(
    scenario       = d$scenario[1],
    method         = d$method[1],
    mean_t         = mean(d$t_stat),
    sd_t           = sd(d$t_stat),
    rejection_rate = mean(d$reject)
  )
}))
rownames(simulation_summary) <- NULL

# Order by scenario as defined, then method
simulation_summary$scenario <- factor(simulation_summary$scenario,
                                      levels = scenarios$scenario)
simulation_summary <- simulation_summary[order(simulation_summary$scenario,
                                               simulation_summary$method), ]
rownames(simulation_summary) <- NULL

simulation_summary[, c("mean_t", "sd_t", "rejection_rate")] <-
  round(simulation_summary[, c("mean_t", "sd_t", "rejection_rate")], 3)

simulation_summary   # 8 rows

#> simulation_summary   # 8 rows
#scenario method mean_t  sd_t rejection_rate
#1    equal_null Pooled -0.018 1.024          0.038
#2    equal_null  Welch -0.019 1.038          0.044
#3  unequal_null Pooled  0.048 1.402          0.139
#4  unequal_null  Welch  0.036 1.075          0.061
#5   equal_shift Pooled -3.757 1.078          0.957
#6   equal_shift  Welch -3.768 1.116          0.956
#7 unequal_shift Pooled -2.019 1.357          0.497
#8 unequal_shift  Welch -1.542 1.048          0.282




#Short Report
#When variances are equal, both tests reject near the nominal 0.05 under the null (Pooled = 0.038, Welch = 0.044). 
#With unequal variances, the pooled test inflates the Type I error rate to 0.139 (sd_t = 1.40), while Welch stays close to nominal at 0.061. 
#When the means differ by one unit, rejection rates measure power: both methods reach about 0.96 in equal_shift, 
#but power drops in unequal_shift (Welch = 0.282, Pooled = 0.497) because the noisier x sample inflates the standard error. 
#The pooled test looks more powerful there, but that advantage is untrustworthy, since it already rejects a true null 13.9% of the time. 
#Higher power itself isnt enough to judge a test; Type I error must also be controlled. 
#With B = 1000, a rate near 0.05 has Monte Carlo error of about ±0.007, so small gaps such as 0.038 vs 0.044 reflect simulation variation, not real differences.







