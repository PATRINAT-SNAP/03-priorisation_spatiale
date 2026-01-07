# Numéro du code
numero <- "08"

table_enjeux <- Sapply(
  list.files(p),
  \(ENJ) {
    
    # ENJ <- "habitats_3nm"
    
    out2 <- Sapply(
      list.files(here(p, ENJ)), 
      \(FAC) {
        
        # FAC <- "ATL"
        
        out <- Sapply(
          list.files(here(p, ENJ, FAC)), 
          \(CAT) {
            
            # CAT <- "OSPAR"
            
            u <- here(p, ENJ, FAC, CAT) |> 
              list.files(pattern = "tif$") |> 
              as_tibble()
            
            cbind(ENJ, FAC, CAT, u)
            
          })
        do.call(rbind, out)
      })
    do.call(rbind, out2)
  })
table_enjeux <- do.call(rbind, table_enjeux)
row.names(table_enjeux) <- NULL

table_enjeux <- table_enjeux |> 
  separate(col = "ENJ", c("ENJ", "MN"), sep = "_")

table_enjeux <- table_enjeux[order(table_enjeux$FAC), ]

names(table_enjeux) <- c(
  "Type d'enjeu", "Carroyage", "Façade", "Catégorie", "Nom de la couche"
)

write.csv(
  table_enjeux |> 
    filter(`Type d'enjeu` == "habitats") |> 
    select(-c(`Type d'enjeu`, Carroyage)), 
  here(
    "data", 
    "raw-data", 
    tfn(numero, "table", "enjeux", "habitats", "references", ext = "csv")
  ), 
  row.names = F
)
