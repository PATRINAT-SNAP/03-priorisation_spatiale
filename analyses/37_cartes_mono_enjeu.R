gDate <- Sys.Date() |> as.character()
p <- here("figures", past_(gDate, "cartes", "mono-enjeu"))
makeMyDir(p)

Sapply(
  names(ce), 
  \(FAC) {
    
    pfac <- here(p, FAC)
    makeMyDir(pfac)
    
    Sapply(
      names(ce[[FAC]]), 
      \(ENJ) {
        
        penj <- here(pfac, ENJ)
        makeMyDir(penj)
        
        Sapply(
          names(ce[[FAC]][[ENJ]]), 
          \(CAT) {
            
            pcat <- here(penj, CAT)
            makeMyDir(pcat)
            
            Sapply(
              names(ce[[FAC]][[ENJ]][[CAT]]), 
              \(enj) {
                
                # FAC <- "ATL"
                # ENJ <- "habitats"
                # CAT <- "DHFF"
                
                file_name <- tfn(
                  "carte", 
                  "mono-enjeu", 
                  tolower(FAC), 
                  tolower(ENJ), 
                  tolower(CAT), 
                  enj, 
                  ext = "png"
                )
                print(file_name)
                r <- ce[[FAC]][[ENJ]][[CAT]][[enj]]
                png(filename = here(pcat, file_name))
                plot(r, main = enj)
                dev.off()
                
              }
            )
            
          }
        )
        
      }
    )
    
  }
)