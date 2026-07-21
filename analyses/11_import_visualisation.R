# courbes de niveaux
isobathes <- here("data", "raw-data", "05_isobathes") %>% 
  list.files(pattern = "shp", full.names = T) %>% 
  lapply(st_read)
names(isobathes) <-  here("data", "raw-data", "05_isobathes") %>% 
  list.files(pattern = "shp") %>% 
  gsub("\\.shp", "", .)

# Espaces maritimes modifiés manuellement
em <- here("data", "raw-data", "shp", "espaces_maritimes") %>% 
  list.files(pattern = ".+qgis\\.shp", full.names = T) %>%
  lapply(st_read)
names(em) <- c("ATL", "MED")

# Cotes mondiales
sf_use_s2(F)

cotes_mondiales <- here("data", "raw-data", "shp", "cotes_monde") %>% 
  list.files(pattern = "shp", full.names = T) %>% 
  lapply(st_read)

names(cotes_mondiales) <- c(
  "Continents", "Fleuves", "Lagunes", "L4", "Antarctique", "Antarctique"
)

facades_sf <- Sapply(
  carroyage, 
  \(x) st_crop(cotes_mondiales$Continents, ext2bbox(ext(x)))
)

# Variables graphiques ----
###########################

# optn_viridis <- if (length(ENJ) > 1) "A" else "G"
optn_viridis <- "A"

# Isobathes ####
################
isb <- do.call(rbind, isobathes[-c(3, 7)]) %>% st_transform("EPSG:4326")

isb_prj <- list(wgs84 = isb, lam93 = st_transform(isb, 2154))

# Zones maritimes ####
######################
em_prj <- list(
  wgs84 = em[[FAC]], 
  lam93 = st_transform(em[[FAC]], 2154)
)

# Côtes mondiales ####
######################
cm_prj <- list(
  wgs84 = cotes_mondiales$Continents, 
  lam93 = st_transform(cotes_mondiales$Continents, 2154)
)

# Emprises ####
###############
bb_prj  <- list(
  wgs84 = ext(carroyage[[FAC]]), 
  lam93 = ext(project(carroyage[[FAC]], "EPSG:2154"))
)

# Taille police ####
####################
font_size_leg_1 <- font_size <- 15
font_size_leg_2 <- 13

# ZPF
# source(
#   here("analyses", "25_dissolution_zones_protection_forte.R"),
#   local = ifelse(env_bl, env_ps, FALSE)
# )
# source(
#   here("analyses", "31_dissolution_zpf_filtered.R"),
#   local = env_bl
# )

# zpf_dissolved <- Sapply(zpf, summarise)

zpf <- readRDS(here("data", "raw-data", "shp", "34_zpf_unoc_dissolved.rds"))
zpf_diss <- Sapply(
  zpf, 
  \(x) {
    x_prj <- lapply(x, st_transform, ifelse(prj == "wgs84", 4326, 2154))
    x_prj <- lapply(
      x_prj, \(y) {
        z <- select(y, ncol(y))
        st_geometry(z) <- "geometry"
        return(z)
      }
    )
    do.call(rbind, x_prj) |> summarise()
  }
)

