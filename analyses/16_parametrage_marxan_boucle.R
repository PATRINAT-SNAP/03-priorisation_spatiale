################################################################################
#### PARAMÉTRAGE                                                            ####
################################################################################

# Initialisation ----
#####################

Sapply(
  # c("ATL", "MED"),
  c("MED"),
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
      # c("wgs84", "lam93"), 
      c("lam93"), 
      \(prj) {
        
        assign(x = "prj", value = prj, envir = env_ps)
        
        Sapply(
          # c(NA, amp[[FAC]]), 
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
                
                Sapply(
                  # c(0.2, 0.3),
                  c(0.5),
                  \(tpu) {
                    
                    assign(x = "tpu", value = tpu, envir = env_ps)
                    
                    pour_forts_enjeux <- 5
                    
                    assign(
                      x     = "pour_forts_enjeux", 
                      value = pour_forts_enjeux, 
                      envir = env_ps
                    )
                    
                    source(
                      here("analyses", "15_marxan_parametres.R"), 
                      local = env_ps
                    )
                    
                    source(
                      here("analyses", "05_marxan_routine_bis.R"), 
                      local = env_ps
                    )
                    source(
                      # here("analyses", "06_marxan_visualisation_quart.R"), 
                      here("analyses", "35_marxan_visualisation.R"), 
                      local = env_ps
                    )
                    
                  })
                
              })
            
          })
        
      })
    
  })