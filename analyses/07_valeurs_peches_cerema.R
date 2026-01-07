# Numéro du code
numero <- "07"

# Coûts des mailles par exploitation halieutique
halieu <- here("data", "raw-data", "valeurs_peche_cerema_shp") |> 
  list.files(pattern = "shp$", full.names = T) |> 
  lapply(st_read)
names(halieu) <- here("data", "raw-data", "valeurs_peche_cerema_shp") |> 
  list.files(pattern = "shp$") |> 
  str_split("_") |> 
  lapply(pluck, 7) |> 
  unlist()
halieu_valid <- Sapply(halieu, st_is_valid)
sf::sf_use_s2(FALSE)
halieu_crop <- Sapply(
  halieu_valid, 
  \(x) {
    o1 <- st_transform(x, 2154)
    o2 <- st_transform(em$ATL, 2154)
    u  <- st_intersects(o1, o2)
    x[lengths(u) > 0, ]
  }
)

phalieu <- here("data", "raw-data", "shp", past_(numero, "peches"))
makeMyDir(phalieu)
Sapply(
  names(halieu_crop), 
  \(x) {
    file_name <- tfn(
      numero, "valeurs", "peches", tolower(x), "cerema", ext = "gpkg"
    )
    st_write(halieu_crop[[x]], here(phalieu, file_name), quiet = T, append = F)
    return("ok")
  }
)