# That File Name
tfn <- function(..., ext, separator = "_", extension_separator = ".") {
  paste(list(...), collapse = separator) %>% 
    paste0(paste0(extension_separator, ext))
}