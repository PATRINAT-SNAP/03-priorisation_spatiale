# Numéro du code
numero <- 33

# Conversion des vecteurs d'AMP en contours de rasters

# Conversion des couches composites et actualisées en raster

# Importation ----

path_script <- here("data", "derived-data", past_(numero, "amp", "raster"))
makeMyDir(path_script)

# Découpage de la couche ----

Sapply(
  
  # "MED",
  \(FAC) {
    
    print(FAC)
    
    pfac <- here(path_tif, FAC)
    makeMyDir(pfac)
    
    Sapply(
      list.files(here(path, FAC)), 
      \(CAT) {
        
        print(CAT)
        
        pcat <- here(pfac, CAT)
        makeMyDir(pcat)
        
        Mapply(
          \(path_file, name_layer) {
            
            # FAC <- "ATL"
            # CAT <- "DHFF"
            # path_file <- list.files(here(path, FAC, CAT), full.names = T)[[5]]
            # name_layer <- gsub("\\.gpkg", "", list.files(here(path, FAC, CAT)))[[5]]
            
            sf   <- st_read(path_file) |> st_transform(2154)
            mesh <- carroyage[[FAC]]
            mesh$habitat <- ifelse(
              st_intersects(mesh, sf) |> lengths() > 0, 1, 0
            )
            
            sr <- mesh |> 
              select(habitat) |> 
              st_rasterize() |> 
              rast()
            sr_crop <- terra::crop(sr, carroyage_3m$EPSG_2154[[FAC]])
            sr_resamp <- resample(
              sr_crop, carroyage_3m$EPSG_2154[[FAC]], method = "near"
            )
            
            sr_out <- cropzee2(sr_resamp, carroyage_3m$EPSG_2154[[FAC]])
            sr_out <- subset(sr_out, "habitat")
            names(sr_out) <- name_layer
            
            file_name <- tfn(numero, name_layer, ext = "tif")
            
            writeRaster(
              sr_out, 
              here(pcat, file_name),
              overwrite = T
            )
            
          },
          list.files(here(path, FAC, CAT), full.names = T), 
          gsub("\\.gpkg", "", list.files(here(path, FAC, CAT)))
        )
        
      })
    
  })