cropzee2 <- function(x, y) {
  # x <- r_resample
  # y <- carroyage$MED
  df  <- as.data.frame(x,         cell = T, na.rm = F)
  dfr <- as.data.frame(y, xy = T, cell = T, na.rm = F) %>% 
    select(x, y, everything()) %>% 
    left_join(df)
  dfr[!is.na(dfr[[4]]), names(dfr)[5:ncol(dfr)]] <- apply(
    dfr[!is.na(dfr[[4]]), names(dfr)[5:ncol(dfr)]] %>% as_tibble(), 
    2, 
    \(x) ifelse(is.na(x), 0, x)
  )
  dfr[[4]][is.na(dfr[[4]])] <- 0
  dfr[dfr[[4]] == 0, names(dfr)[5:ncol(dfr)]] <- NA
  dfr$bool <- dfr[[4]] != 0
  dfr[, names(dfr)[5:ncol(dfr)]] <- apply(
    dfr[, names(dfr)[5:ncol(dfr)]], 
    2, 
    \(x) ifelse(dfr$bool & is.na(x), 0, x) %>% as.numeric()
  )
  dfr[[3]] <- dfr[[4]] <- dfr[[ncol(dfr)]] <- NULL
  rast(dfr, crs = crs(y))
}