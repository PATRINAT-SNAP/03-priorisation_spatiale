################################################################################
#### PARAMÉTRAGE                                                            ####
################################################################################

# Initialisation ----
#####################

Sapply(
  c("ATL", "MED"),
  \(FAC){
    
    # Façade ----
    #############
    
    # FAC <- "ATL"
    # FAC <- "MED"
    
    assign(x = "FAC", value = FAC, envir = env_ps)
    
    source(
      here("analyses", "11_import_visualisation.R"), 
      local = env_ps
    )
    
    Sapply(
      c("wgs84"), #, "lam93"), ### À AJOUTER
      \(prj) {
        
        assign(x = "prj", value = prj, envir = env_ps)
        
        
        Sapply(
          c(NA),
          \(ZPR) {
            
            # Emprise ----
            ##############
            # ZPR <- NA
            # ZPR <- amp[[FAC]]
            
            print(ZPR)
            
            assign(x = "ZPR", value = ZPR, envir = env_ps)
            
            
            
            Sapply(
              # c("mobiles", "sessiles", "habitats"),
              c("mobiles", "habitats"),
              \(ENJ) {
                
                # Sous-échantillon d'enjeux ----
                ################################
                
                # ENJ <- c("mobiles")
                # ENJ <- c("habitats")
                # ENJ <- c("sessiles")
                
                print(ENJ)
                
                assign(x = "ENJ", value = ENJ, envir = env_ps)
                
                
                source(
                  here("analysers", "24_cartes_quantiles_function.R"),
                  local = env_ps
                )
                
              })
            
          })
        
      })
    
  })