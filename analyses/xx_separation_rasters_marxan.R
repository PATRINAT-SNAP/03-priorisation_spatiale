DMARX <- "2026-05-05_marxan"

Sapply(
  c("ATL", "MED"),
  # c("ATL"),
  \(FAC) {
    
    # FAC <- "ATL"
    # FAC <- "MED"
    
    pmarx <- here("data", "derived-data", DMARX, FAC)
    
    Sapply(
      list.files(pmarx), 
      \(DOS) {
        
        # DOS <- "zone-zee_cost-na_targ-var0.5_prop-5p100_reps-100_proj-lam93"
        
        folders_to_iterate <- here(pmarx, DOS) |> list.files(full.names = T)
        folders_to_iterate <- folders_to_iterate[
          !grepl("cooccurrence", folders_to_iterate)
        ]
        
        u <- Sapply(
          
          folders_to_iterate, 
          
          \(path) {
            here(path, "output_derived") |> 
              list.files(pattern = "tif", full.names = T) |> 
              rast()
            
          }
        )
        
        folders_to_iterate <- here(pmarx, DOS) |> list.files()
        folders_to_iterate <- folders_to_iterate[
          !grepl("cooccurrence", folders_to_iterate)
        ]
        names(u) <- folders_to_iterate
        
        Sapply(
          names(u), 
          \(ENJ) {
            
            # Sauvegarde ----
            path <- here(
              "data", "derived-data", DMARX, FAC, DOS, ENJ, "rasters"
            )
            makeMyDir(path)
            
            Sapply(
              names(u[[ENJ]]), 
              \(RAS) {
                
                sr <- u[[ENJ]][[RAS]]
                RAS <- ifelse(ENJ == RAS, "richesses_enjeux", RAS)
                file_name <- tfn(RAS, ENJ, ext = "tif")
                writeRaster(sr, here(path, file_name), overwrite = T)
                
                
              }
            )
            
          }
        )
        
      })
    
  })











