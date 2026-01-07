# Numéro du code
numero <- "13"

# Couches des aires marines protégées (explication dans le rapport 
# espèces mobiles)
amp <- list.files(
  here("data", "raw-data", "shp", "aires_marines_protegees"), 
  full.names = T,
  pattern = "shp$"
) |> 
  lapply(st_read)

names(amp) <- list.files(
  here("data", "raw-data", "shp", "aires_marines_protegees"), pattern = "shp$"
) |> 
  (\(.) gsub("_filtre_dissout.shp", "", .))()

amp <- Sapply(
  amp, 
  \(x) {
    # x <- amp$amp_natura_2000
    y <- x |> st_cast("POLYGON")
    v <- st_intersects(y, em_2154[["ATL"]] |> st_convex_hull())
    w <- v |> lengths() > 0
    ATL <- y[ w, ] |> summarise() |> st_crop(st_bbox(em_2154[["ATL"]]))
    MED <- y[!w, ] |> summarise() |> st_crop(st_bbox(em_2154[["MED"]]))
    list(ATL = ATL, MED = MED)
  }
)

amp <- transpose(amp)

# Sauvegarde ----
#################

Sapply(
  names(amp), 
  \(FAC) {
    
    Sapply(
      names(amp[[FAC]]), 
      \(TYP) {
        
        path <- here(
          "data", "derived-data", past_(numero, "aires", "protegees")
        )
        makeMyDir(path)
        
        path_fac <- here(path, FAC)
        makeMyDir(path_fac)
        
        file_name <- tfn("aires", "protegees", FAC, TYP, ext = "gpkg")
        
        st_write(amp[[FAC]][[TYP]], here(path_fac, file_name))
        
      })
    
  })
