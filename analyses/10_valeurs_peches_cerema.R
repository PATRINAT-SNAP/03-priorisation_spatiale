# Numéro du code
numero <- 10

# Production d'une grille de valeurs du coût des mailles 
# par utilisation des données de valeurs totales de pêche
# Source : CEREMA

sf::sf_use_s2(F)

fish <- here("data", "raw-data", "valeurs_peche_cerema_shp") |> 
  list.files(pattern = "shp$", full.names = T) |> 
  lapply(st_read)
names(fish) <- c("RECT_CIEM", "SACROIS")

o_buf <- em$MED |> st_transform(2154) |> st_convex_hull() |> st_buffer(10000)

fish_crop <- Sapply(
  fish, 
  \(x) {
    x_2154 <- st_transform(x, 2154)
    v <- st_intersects(x_2154, o_buf) |> lengths() > 0
    return(list(ATL = x[!v, ], MED = x[v, ]))
    
  }
)

# x <- fish_crop$RECT_CIEM_global$ATL
# names(x)
# ggplot() + 
#   geom_sf(data = x, aes(fill = m_eur_2122), col = NA)
# 
# x <- fish_crop$RECT_CIEM_global$MED
# names(x)
# ggplot() + 
#   geom_sf(data = x, aes(fill = m_eur_2122), col = NA)
# 
# x <- fish_crop$SACROIS_tonnage_global$ATL
# names(x)
# ggplot() + 
#   geom_sf(data = x, aes(fill = eur2122_mo), col = NA)
# 
# x <- fish_crop$SACROIS_tonnage_global$MED
# names(x)
# ggplot() + 
#   geom_sf(data = x, aes(fill = eur2122_mo), col = NA)

fish_sr <- Sapply(
  names(fish_crop), 
  \(VAL) {
    
    # VAL <- names(fish_crop)[1]
    
    Sapply(
      names(fish_crop[[VAL]]), 
      \(FAC) {
        
        # FAC <- "ATL"
        sf <- fish_crop[[VAL]][[FAC]]
        sr <- sf |> st_rasterize() |> rast()
        dt <- sr |> 
          crop(ext(carroyage_3nm[[FAC]])) |> 
          resample(carroyage_3nm[[FAC]], method = "near") |> 
          mask(carroyage_3nm[[FAC]]) |> 
          as.data.table(xy = T, na.rm = F)
        dt0 <- carroyage_3nm[[FAC]] |> 
          as.data.table(xy = T, na.rm = F)
        pna  <- which(is.na(dt[, 4]) |> as.vector())
        pna0 <- which(is.na(dt0[, 4]) |> as.vector())
        pna  <- pna[!(pna %in% pna0)]
        
        dt <- dt[, 1:3] |> 
          cbind(
            apply(
              dt[, 4:ncol(dt)],
              2, 
              \(x) {
                x <- as.vector(x)
                x[pna] <- 0
                return(x)
              }
            )
          )
        
        rast(dt, crs = crs(sr))
        
      })
  })

# x1 <- fish_sr$RECT_CIEM_global$ATL$m_eur_2122_m_eur_2122
# x2 <- fish_sr$RECT_CIEM_global$MED$m_eur_2122_m_eur_2122
# par(mfrow = c(1, 2))
# plot(x1)
# plot(x2)
# 
# x1 <- fish_sr$SACROIS_tonnage_global$ATL$eur2122_mo_eur2122_mo
# x2 <- fish_sr$SACROIS_tonnage_global$MED$eur2122_mo_eur2122_mo
# plot(x1)
# plot(x2)

fish_sr <- transpose(fish_sr)

# Sauvegarde ----
path <- here("data", "derived-data", "valeurs_peche_cerema")
makeMyDir(path)

Sapply(
  names(fish_sr), 
  \(FAC) {
    
    # FAC <- names(fish_sr)[1]
    
    path_fac <- here(path, FAC)
    makeMyDir(path_fac)
    
    Sapply(
      names(fish_sr[[FAC]]), 
      \(VAL) {
        
        # VAL <- names(fish_sr)[[FAC]][1]
        
        file_name <- tfn(
          "P_carroyage_3Nq_Stat2021_2022_result", 
          VAL, 
          "valeco_tonnage_global",
          FAC, 
          ext = "tif"
        )
        
        writeRaster(fish_sr[[FAC]][[VAL]], here(path_fac, file_name))
        
      })
  })