cropzee <- function(x, y) {
  # x <- reptilia_sr
  # y <- carroyage$MED
  df  <- as.data.frame(x,         cell = T, na.rm = F)
  dfr <- as.data.frame(y, xy = T, cell = T, na.rm = F) %>% 
    select(x, y, everything()) %>% 
    left_join(df)
  dfr[is.na(dfr[[4]]), names(dfr)[5:ncol(dfr)]] <- NA
  dfr[, names(dfr)[5:ncol(dfr)]] <- apply(
    dfr[, names(dfr)[5:ncol(dfr)]] %>% as_tibble(),
    2,
    \(x) ifelse((!is.na(dfr[[4]])) & is.na(x), 0, x)
  )
  dfr[[3]] <- dfr[[4]] <- NULL
  rast(dfr)
}