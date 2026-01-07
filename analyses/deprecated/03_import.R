# Liste des enjeux par Laure André
# Modifications : R Project "especes_mobiles" script "09_bilan_enjeux.R"
enjeux <- here("data", "raw-data", "bilan_enjeux") |> 
  list.files(full.names = T) |> 
  lapply(read.csv) |> 
  lapply(\(x) split(x, f = x$façade))
names(enjeux) <- here("data", "raw-data", "bilan_enjeux") |> 
  list.files() |> 
  (\(.) gsub(".csv", "", .))() |> 
  lapply(str_split, "_") |> 
  lapply(pluck, 1) |> 
  lapply(pluck, 6) |> 
  unlist()

# Carroyages de travail ---- 
# issus des couches de Laure André
carroyage <- here("data", "raw-data", "shp", "carroyage_travail") %>%
  list.files(pattern = "tif", full.names = T) %>% 
  lapply(rast)
names(carroyage) <- c("ATL", "MED")

# Espaces maritimes modifiés ----
# sources : https://sextant.ifremer.fr/Donnees/Catalogue#/metadata/98c241ce-ac23-4fd1-9b35-698b708c6e4d
# Modifications : R Project "especes_mobiles" script "espaces_maritimes.R"
em <- here("data", "raw-data", "shp", "espaces_maritimes") %>% 
  list.files(pattern = ".+qgis\\.shp", full.names = T) %>%
  lapply(st_read)
names(em) <- c("ATL", "MED")

# Couches d'enjeux ----
# Espèces mobiles ----
# Couches compilées ----
cou <- Sapply(
  list.files(here("data", "raw-data", "couches_enjeux")),
  \(enj) {
    
    Sapply(
      c("ATL", "MED"),
      \(FAC) {
        
        # FAC <- "ATL"
        all <- here("data", "raw-data", "couches_enjeux", enj, FAC) |> 
          list.files(pattern = "gestion.+tif$", full.names = T) |> 
          rast()
        
        spe <- Sapply(
          c("actinopterygii", "aves", "mammalia", "reptilia"), 
          \(cla) {
            
            # cla <- "actinopterygii"
            
            here(
              "data", "raw-data", "couches_enjeux", enj, FAC, cla
            ) |> 
              list.files(full.names = T) |> 
              rast()
            
          })
        
        return(
          list(
            tous    = all[["animalia"]], 
            hotspot = all[["animalia_qt75"]],
            classes = subset(
              all, c("actinopterygii", "aves", "mammalia", "reptilia")
            ),
            especes = spe
          )
        )
        
      })
    
  })

