library(spaMM)

n_subsamples <- 100
subsample_size <- floor(0.7 * nrow(cities.pred))
results <- list()

set.seed(123)

for (i in 1:n_subsamples) {
  print(i)
  print(Sys.time())
  rows <- sample(nrow(cities.pred), subsample_size, replace = FALSE)
  sub_data <- cities.pred[rows, ]
  
  sub_data <- sub_data[complete.cases(sub_data[, all.vars(formula)]), ]
  
  fit <- tryCatch({
    fitme(
      formula = as.numeric(total_species) ~  bio10_01_s + bio10_12_s +      #+ bio10_12_s + bio10_15_s + lat + lng +
        log_population_s + log_gdp_s + elevation + hfp +  PM2.5 + dist_to_airport_km +
        Matern(1|lng + lat) + (1|country),
      family = spaMM::negbin(),
      control.HLfit = list(algebra = "spprec", sparse_precision = TRUE),
      data = sub_data
    )
  }, error = function(e) NULL)
  
  if (!is.null(fit)) {
    results[[length(results) + 1]] <- fixef(fit)
    if (i %% 20 == 0) cat(sprintf("Subsample %d/%d (%d successful)\n", i, n_subsamples, length(results)))
  }
}


coef_df <- do.call(rbind, results)







