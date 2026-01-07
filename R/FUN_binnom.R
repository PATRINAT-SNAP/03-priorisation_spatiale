binnom <- function(species_name) {
  species_name %>% 
    unlist() %>% 
    str_split(" ") %>% 
    lapply(substr, 1, 3) %>% 
    lapply(\(x) paste(x, collapse = "")) %>% 
    unlist()
}