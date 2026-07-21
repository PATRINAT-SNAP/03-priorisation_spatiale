numero <- "09"
# ce <- Sapply(ce, \(x) {names(x) <- gsub("_3nm", "", names(x)); x})

hotspots_cat <- Sapply(
  ce, 
  \(fac) {
    Sapply(
      fac, 
      \(enj) {
        out <- Reduce(c, Sapply(enj, \(cte) app(cte, sum)))
        names(out) <- names(enj)
        return(out)
      })
  })

hotspots_enj <- Sapply(
  names(hotspots_cat), 
  \(FAC) {
    out <- Sapply(
      names(hotspots_cat[[FAC]]), 
      \(ENJ) app(hotspots_cat[[FAC]][[ENJ]], sum)
    )
    out2 <- Reduce(c, out)
    names(out2) <- names(out)
    return(out2)
  })

# Sauvegarde rasters des hotspots
gDate <- Sys.Date() |> as.character()
phot <- here(
  "data", "raw-data", past_(gDate, numero, "rasters", "hotspots", "enjeux")
)
makeMyDir(phot)

phot_4326 <- here(phot, "wgs84")
makeMyDir(phot_4326)

phot_2154 <- here(phot, "lam93")
makeMyDir(phot_2154)

Sapply(
  names(hotspots_enj), 
  \(FAC) {
    
    pfac <- here(phot_4326, FAC)
    makeMyDir(pfac)
    
    Sapply(
      names(hotspots_enj[[FAC]]), 
      \(ENJ) {
        
        file_name <- tfn(tolower(FAC), "hotspots", ENJ, "4326", ext = "tif")
        file_name <- here(pfac, file_name)
        writeRaster(hotspots_enj[[FAC]][[ENJ]], filename = file_name)
        
      }
    )
    
  }
)

Sapply(
  names(hotspots_enj), 
  \(FAC) {
    
    pfac <- here(phot_2154, FAC)
    makeMyDir(pfac)
    
    Sapply(
      names(hotspots_enj[[FAC]]), 
      \(ENJ) {
        
        file_name <- tfn(tolower(FAC), "hotspots", ENJ, "2154", ext = "tif")
        file_name <- here(pfac, file_name)
        sr_2154   <- hotspots_enj[[FAC]][[ENJ]] |> project("epsg:2154")
        writeRaster(sr_2154, filename = file_name)
        
      }
    )
    
  }
)

hotspots_enj_pond <- Sapply(
  hotspots_enj, 
  \(x) {
    
    # x <- hotspots_enj$ATL
    
    out <- Sapply(
      names(x), 
      \(y) {
        # y <- "habitats_3nm"
        z <- subset(x, y)
        z/(max(values(z), na.rm = T))
      })
    
    Reduce(c, out)
  })

hotspots_fac <- Sapply(hotspots_enj, \(fac) app(fac, sum))
hotspots_fac_pond <- Sapply(hotspots_enj_pond, \(fac) app(fac, sum))

# Hotspots -----
# x11()
# par(mfrow = c(1, 3))
# plot(cou_hotspots$ATL$HIC)
# plot(cou_hotspots$ATL$OSPAR)
# plot(cou_hotspots$ATL$TOUS)

HF0 <- hotspots_enj
HF1 <- hotspots_fac

hotspots <- Mapply(c, HF0, HF1)
hotspots <- Sapply(
  hotspots,
  \(x) {
    # names(x) <- c("Habitats", "Mobiles", "Sessiles", "Tous\nenjeux")
    names(x) <- c("Habitats", "Mobiles", "Tous\nenjeux")
    x
  }
)

cou_hotspots_tb <- Sapply(
  hotspots,
  \(fac) {
    Sapply(
      names(fac), 
      \(CLA) {
        cnv <- fac[[CLA]]
        out <- as.data.table(cnv, xy = T)
        names(out)[3] <- "value"
        return(out)
      })
  })

gg_hotspots <- Sapply(
  cou_hotspots_tb, 
  \(fac) {
    Sapply(
      names(fac), 
      \(CLA) {
        tb <- fac[[CLA]]
        out <- ggplot() + 
          geom_tile(data = tb, aes(x, y, fill = value), col = NA) + 
          guides(fill = guide_colorbar(title = CLA)) +
          scale_fill_viridis_c() + 
          coord_map() + 
          theme_map()
      })
  })

require(patchwork)
# x11() ; Reduce(`+`, gg_hotspots$ATL[1:2]) / Reduce(`+`, gg_hotspots$ATL[3:4])
# x11() ; Reduce(`+`, gg_hotspots$MED[1:2]) / Reduce(`+`, gg_hotspots$MED[3:4])
