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
        
        source(here("analyses", "32_zee_zpf_filtered.R"), local = env_ps)
        source(here("analyses", "29_zee_amp.R"), local = env_ps)
        
      })
    
  })
