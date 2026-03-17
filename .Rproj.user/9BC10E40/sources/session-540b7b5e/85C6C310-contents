

mv_impute_errors<- function(multi_dataIn, smps = 'mcar', methods = c("na.approx", "na.interp", "na.interpolation", "na.locf", "na.mean"),  methodPath = NULL, errorParameter = 'rmse', errorPath = NULL, blck = 50, blckper = TRUE, missPercentFrom = 10, missPercentTo = 90, interval = 10, repetition = 10, addl_arg = NULL){
  # Input validation


  library(imputeTestbench)
  data("EuStockMarkets")
  EuStockMarkets_df <- as.data.frame(EuStockMarkets)


  multi_dataIn =EuStockMarkets_df
  smps = 'mcar'
  methods = c("na.approx", "na.interp", "na.interpolation", "na.locf", "na.mean")
  methodPath = NULL
  errorParameter = 'rmse'
  errorPath = NULL
  blck = 50
  blckper = TRUE
  missPercentFrom = 10
  missPercentTo = 90
  interval = 10
  repetition = 10
  addl_arg = NULL






  if (!is.matrix(multi_dataIn) && !is.data.frame(multi_dataIn)) {
    stop("multi_dataIn must be a matrix or data frame")
  }

  # Convert to matrix for uniform handling
  if (is.data.frame(multi_dataIn)) {
    multi_dataIn <- as.matrix(multi_dataIn)
  }

  n_series <- ncol(multi_dataIn)
  if (n_series < 1) {
    stop("multi_dataIn must have at least one column")
  }

  # Get or create column names
  cnames <- colnames(multi_dataIn)
  if (is.null(cnames)) {
    cnames <- paste0("Series_", seq_len(n_series))
  }

  # Loop over columns and apply impute_errors
  results <- lapply(seq_len(n_series), function(i) {
    series_ts <- stats::ts(multi_dataIn[, i])
    impute_errors(
      dataIn = series_ts,
      smps = smps,
      methods = methods,
      methodPath = methodPath,
      errorParameter = errorParameter,
      errorPath = errorPath,
      blck = blck,
      blckper = blckper,
      missPercentFrom = missPercentFrom,
      missPercentTo = missPercentTo,
      interval = interval,
      repetition = repetition,
      addl_arg = addl_arg
    )
  })


  # Name the list elements
  names(results) <- cnames

  # Assign a class for potential S3 methods (optional)
  class(results) <- c("mv_impute_errors", "list")

  return(results)
}



