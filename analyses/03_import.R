# Liste des enjeux par Laure André
# Modifications : R Project "especes_mobiles" script "09_bilan_enjeux.R"
enjeux <- here("data", "raw-data", "bilan_enjeux") |> 
  list.files(full.names = T) |> 
  lapply(read.csv)
names(enjeux[[1]])[1] <- "façade" 
enjeux <- enjeux |> lapply(\(x) split(x, f = x$façade))
names(enjeux) <- c("mobiles_02", "habitat", "mobiles_01", "sessile")
enjeux <- enjeux[sort(names(enjeux))]

# Carroyages de travail ---- 
# issus des couches de Laure André
carroyage <- here("data", "raw-data", "shp", "carroyage_travail") %>%
  list.files(pattern = "tif", full.names = T) %>% 
  lapply(rast)
names(carroyage) <- c("ATL", "MED")

cyr <- here("data", "raw-data", "shp", "carroyage_travail") %>%
  list.files(pattern = "shp", full.names = T) %>% 
  lapply(st_read)
names(cyr) <- c("ATL", "MED")

carroyage_3nm <- here(
  "data", "raw-data", "shp", "grille_carpediem_3m_cropped"
) %>%
  list.files(pattern = "tif", full.names = T) %>% 
  lapply(rast)
names(carroyage_3nm) <- c("ATL", "MED")

# Espaces maritimes modifiés ----
# sources : https://sextant.ifremer.fr/Donnees/Catalogue#/metadata/98c241ce-ac23-4fd1-9b35-698b708c6e4d
# Modifications : R Project "especes_mobiles" script "espaces_maritimes.R"
em <- here("data", "raw-data", "shp", "espaces_maritimes") %>% 
  list.files(pattern = ".+qgis\\.shp", full.names = T) %>%
  lapply(st_read)
names(em) <- c("ATL", "MED")

em_2154 <- em |> Sapply(st_transform, 2154)

# Référentiel taxonomique
# taxref <- here("data", "raw-data", "TAXREF_v17_2024", "TAXREFv17.txt") %>% 
#   fread() %>% 
#   select(LB_NOM, CD_NOM, CD_REF, CLASSE) %>% 
#   filter(!duplicated(.))
# /!\ Télécharger la version TAXREF_v17_2024 et charger le TAXREFv17.txt /!\

# Valeurs p

# Couches d'enjeux ----
# Espèces mobiles ----
# Couches compilées ----
p <- here("data", "raw-data", "couches_enjeux")

couches_enjeux <- Sapply(
  list.files(p),
  \(ENJ) {
    
    # ENJ <- "habitats"
    
    Sapply(
      list.files(here(p, ENJ)), 
      \(FAC) {
        
        # FAC <- "ATL"
        
        Sapply(
          list.files(here(p, ENJ, FAC)), 
          \(CAT) {
            
            # CAT <- "OSPAR"
            
            ll <- here(p, ENJ, FAC, CAT) |> 
              list.files(pattern = "tif$", full.names = T)
            
            out <- Reduce(c, lapply(ll, rast)) |> 
              terra::project(rast(carroyage_3nm[[FAC]]), method = "near")
            
          })
      })
  })

# couches_enjeux$sessiles_3nm <- Sapply(
#   names(couches_enjeux$sessiles_3nm), 
#   \(FAC) {
#     
#     Sapply(
#       names(couches_enjeux$sessiles_3nm[[FAC]]), 
#       \(TYP) {
#         print(TYP)
#         # TYP <- "mammalia"
#         w        <- couches_enjeux$sessiles_3nm[[FAC]][[TYP]]
#         names(w) <- gsub("\\.", " ", names(w))
#         return(w)
#       })
#   })

ce <- list_transpose(couches_enjeux)

# Valeurs pêches CEREMA ----
# path_fish <- here("data", "derived-data", "valeurs_peche_cerema")
# fish <- if (file.exists(path_fish)) {
#   
#   Sapply(
#     path_fish |> list.files(), 
#     \(FAC) {
#       
#       sr <- here(path_fish, FAC) |> 
#         list.files(pattern = "tif$", full.names = T) |> 
#         Sapply(rast)
#       names(sr) <- here(path_fish, FAC) |> 
#         list.files(pattern = "tif$") |> 
#         (\(.) (substr(., 38, nchar(.) - 30)))()
#       sr <- Sapply(
#         sr, \(x) subset(x, grep("eur2122", gsub("_", "", names(x))))
#       )
#       out <- Reduce(c, sr)
#       names(out) <- tolower(names(sr)) |> past_("mo", "eur", "2122")
#       return(out)
#       
#     })
#   
# }

# Couches des aires marines protégées (explication dans le rapport 
# espèces mobiles)
path_amp <- here("data", "derived-data", "13_aires_protegees")
amp      <- Sapply(
    c("ATL", "MED"), 
    \(FAC) {
      list.files(
        here(path_amp, FAC), 
        full.names = T, 
        pattern    = "amp_natura_2000.+gpkg$"
      ) |> 
        st_read()
    })

# 2026-04-02 Ajout du sanctuaire PELAGOS
pelagos <- here("data", "raw-data", "shp", "sanctuaire_pelagos_4326.gpkg") |> 
  st_read()
pelagos_2154 <- st_transform(pelagos, 2154)

y <- pelagos |> st_geometry() |>lapply(`[`)
geometry <- st_polygon(list(y[[1]][[1]][[1]])) |> 
  st_sfc(crs = 4326)
pelagos_no_hole <- st_sf(id = 1, geometry = geometry)
pelagos_no_hole_2154 <- st_transform(pelagos_no_hole, 2154)
pelagos_no_hole <- list(wgs84 = pelagos_no_hole, lam93 = pelagos_no_hole_2154)

# amp$MED <- rbind(amp$MED, pelagos_2154$geom) |> summarise()

# Cartes des vocations
vocations <- here("data", "raw-data", "shp", "52_vocations") |> 
  list.files(pattern = "shp$", full.names = T) |> 
  lapply(st_read)
names(vocations) <- c("MEMN", "MED", "NAMO", "SA")
# vocations <- list(
#   ATL = vocations[c("MEMN", "NAMO", "SA")], 
#   MED = vocations[c("MED")]
# )

# Zones de protection forte issues des discussions du débat en mer
# pzpf <- here("data", "raw-data", "shp", "developpement_zpf")
# zpf <- Sapply(
#   pzpf |> list.files(), 
#   \(x) {
#     here(pzpf, x) |> list.files(pattern = "shp$", full.names = T) |> st_read()
#   }
# )
# zpf <- list(
#   ATL = zpf[c("MEMN", "NAMO", "SA")], 
#   MED = zpf[c("MED")]
# )

# Zones de protection forte issues des discussions de l'UNOC 2026
em_2154 <- Sapply(em, st_transform, 2154)
em_3857 <- Sapply(em, st_transform, 3857)