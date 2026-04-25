# ENJEUX ----
#############

# Carte de richesse spécifique
sp_sr <- Sapply(sp_datum, \(r) terra::app(r, sum))

# Réduction de l'emprise spatiale des données ----
##################################################

# Zones de priorisation ----
############################
# zp_prj <- list(
#   wgs84 = em[[FAC]], 
#   lam93 = st_transform(em[[FAC]], 2154)
# )

# TARGET ----
#############

# Traduction en nombre de cellules à intégrer dans la réserve finale
target_tb <- Mapply(
  \(x, y, z) {
    
    # x <- target[[ENJ]]
    # y <- target_prop[[ENJ]]
    # z <- sp_datum[[ENJ]]
    
    if(!is.double(target)) {
      
      target_tb <- Mapply(
        
        \(spe, prop) {
          
          # spe  <- x[[1]]
          # prop <- y[[1]]
          
          m       <- z[[which(grepl(spe, names(z)))]]
          current <- table(as.data.frame(m))[2] |> as.numeric()
          protect <- ceiling(table(as.data.frame(m))[2] * prop) |> as.numeric()
          tibble(binomial = spe, current, prop, protect)
          
        },
        x,
        y
      )
      
      do.call(rbind, target_tb)
      
    }
    
  },
  target, 
  target_prop, 
  sp_datum
)

target_cell <- Sapply(
  target_tb, 
  \(x) {
    l           <- as.list(x$protect)
    names(l)    <- x$binomial
    l[is.na(l)] <- 0
    
    return(l)
  }
)

# Abréviation dans le nom du modèle
TGT <- if (!is.double(target)) paste0("var", tpu) else target

# Attribution des bonus/malus aux éléments de conservation

# Species Penalty Factor ----
# SPF : Species Penalty Factor / CPF : Conservation Penalty Factor
# Coût associé à la rétention d'une unité de gestion dans une réserve

SPF <- ifelse(is.double(spf), spf, "SPE")

# PARAMETRE 05 COST ----
spatRast_cost_list100 <- if (is.null(spatRast_cost_list)) NULL else {
  Sapply(
    spatRast_cost_list[unlist(lapply(spatRast_cost_list, \(x) !is.null(x)))],
    \(x) {
      # x <- spatRast_cost_list$hotspot
      x <- terra::crop(x, e)
      x/max(values(x), na.rm = T)*100
    })
}

# Abréviation dans le nom du modèle
COST <- if (is.null(spatRast_cost_list)) "NA" else {
  names(spatRast_cost_list100) |>
    toupper() |>
    substr(1, 3) |>
    paste(collapse = "+")
}

# Prise en compte du statut des cellules au sein du réseau AMP déjà existant
pa_status <- switch(
  status,
  none      = "NA",
  locked_in = "IN",
  OUT       = "OUT"
)

ZON <- switch(
  FAC,
  ATL = "Atlantique",
  MED = "Méditerranée"
)

# 3. Génération des fichiers pour Marxan ----
# Génération des fichiers pour faire fonctionner Marxan
# Fichiers d'entrées et de sorties de données pour Marxan
pmarx <- here("data", "derived-data", past_(Sys.Date(), "marxan"))
makeMyDir(pmarx)

marxan_file_logs <- Sapply(
  names(sp_datum),
  \(n) {
    paste(
      paste("Enjeux", ":", n),
      paste("Zone", ":", ZON),
      paste("Coûts", ":", COST),
      paste("Facteur de pénalité spécifique", ":", SPF),
      paste("Cible", ":", TGT),
      paste("Statuts", ":", pa_status),
      paste("Répétitions", ":", nreps_total),
      sep = "\n"
    )
  }
)

ncosts <- if (is.null(spatRast_cost_list)) "na" else {
  names(spatRast_cost_list100) |> substr(1,3) |> paste(collapse = "+")
}

marxan_file_names <- sapply(
  names(sp_datum),
  \(n) {
    paste(
      # projt,
      tolower(FAC),
      tolower(n),
      paste("zone", ifelse(is.na(ZPR), "zee", "amp"), sep = "-"),
      paste("cost", ncosts, sep = "-"),
      paste("targ", TGT, sep = "-"),
      paste("prop", paste(pour_forts_enjeux, 100, sep = "p"), sep = "-"),
      paste("reps", as.integer(nreps_total), sep = "-"),
      paste("proj", prj, sep = "-"),
      sep = "_"
    )
  })

# Préparation du dosier de sortie
fichiers_sorties <- Sapply(
  names(marxan_file_names),
  \(ntax) {
    
    # ntax <- "mobiles"
    
    f <- marxan_file_names[[ntax]]
    
    # Création du dossier correspondant à la façade
    path_fac <- here(pmarx, FAC)
    makeMyDir(path_fac)
    
    # Création du dossier correspondant aux paramètres
    p <- paste((f |> str_split("_") |> unlist())[-c(1:2)], collapse = "_")
    path_par <- here(path_fac, p)
    makeMyDir(path_par)
    
    # Création du dossier correspondant au run Marxan
    path <- here(path_par, ntax)
    makeMyDir(path, del = T)
    
    # Création des dossier données et sorties pour le run
    path_inout <- list(
      input  = here(path, "input"),
      output = here(path, "output")
    )
    lapply(path_inout, makeMyDir)
    
    # Pour les données dérivées
    path_dout <- here(path, "output_derived")
    makeMyDir(path_dout)
    
    # Pour les figures
    path_figures <- here(path, "figures")
    makeMyDir(path_figures)
    
    # Copie du logiciel Marxan
    file.copy(
      from = list.files(
        here("analyses", "Marxan"),
        pattern = "Marxan_x64$", # Sous Linux
        # pattern = "Marxan_x64.exe", # Sous Windows
        full.names = T
      ),
      to   = path
    )
    
    # Modification et copie du fichier de paramètres initiaux dans le fichier
    # de sortie.
    txt <- readLines(here("data", "raw-data", "input.dat"))
    txt[14] <- sub("[0-9]+", nreps_total, txt[14])
    
    fileConn <- file(here(path, "input.dat"))
    write(x = txt, file = fileConn)
    close(fileConn)
    
    # Rédaction des détails de la routine
    fileConn <- file(here(path, "log"))
    write(x = marxan_file_logs[[ntax]], file = fileConn)
    close(fileConn)
    
    return(path)
  }
)

# Application ----
##################

# /!\ Problème dans l'attribution du nombre de cellules à conserver avec les 
# noms des espèces : les vecteurs ne sont pas nécessairement rangés dans le 
# même ordre...


Mapply(
  \(species, dataset, speciesRichness, tgt, tgt_cell, tgt_tb, path) {
    
    # species         <- sp_names[[ENJ]]
    # dataset         <- sp_datum[[ENJ]]
    # speciesRichness <- he[[ENJ]]
    # path            <- fichiers_sorties[[ENJ]]
    # tgt             <- target[[ENJ]]
    # tgt_cell        <- target_cell[[ENJ]]
    # tgt_tb          <- target_tb[[ENJ]]
    
    # Projection identiques
    bool    <- crs(dataset) != crs(speciesRichness)
    dataset <- if (bool) project(dataset, rp) else dataset
    
    # Fichiers de sauvegarde
    path_inout <- list(
      input  = here(path, "input"),
      output = here(path, "output")
    )
    path_dout    <- here(path, "output_derived")
    path_figures <- here(path, "figures")
    
    file_name <- tfn("nombre", "mailles", "target", ext = "csv")
    write.csv(tgt_tb, here(path_dout, file_name))
    
    # Fichier pour les éléments à conserver :
    # ConsFeaFile ----
    ConsFeaFile <- conservationFeature(
      species     = species,
      target      = tgt,
      target_cell = tgt_cell,
      spf         = spf,
      path_inout  = path_inout
    ) # erreur : correspondance nom d'espèce avec un espace ou avec un "_"
    
    # Fichier d'interation unités de gestion et élément de conservation :
    # PuVSCFFile ----
    puvspr <- unitsVScf(
      spatial_raster = dataset,
      path_inout     = path_inout
    ) # erreur : correspondance nom d'espèce avec un espace ou avec un "_"
    
    # Fichier résumant les unités de gestion disponibles.
    # PlanUnFile ----
    PlanUnFile <- planningUnits(
      spatRast_data      = speciesRichness,
      spatRast_cost_list = spatRast_cost_list100,
      path_inout         = path_inout,
      path_figures       = path_figures
    )
    
    # 4. Éxecution de Marxan ----
    
    # Sous Linux : Mise en éxecutable
    # cmd <- paste("chmod u+x", here(path, "Marxan_x64"))
    # system(cmd)
    
    # exécution marxan
    setwd(path)
    system(command = here(path, "Marxan_x64")) # Sous Linux
    # system(command = here(path, "Marxan_x64.exe")) # Sous Windows
    
    # traitement fichier de sortie marxan
    rout <- outputMarxanFiles(
      spatial_raster    = speciesRichness, 
      path_inout        = path_inout,
      path_dout         = path_dout, 
      prop_forts_enjeux = pour_forts_enjeux / 100, 
      ENJ               = ENJ
    )
    
  },
  sp_names,
  sp_datum,
  he,
  target, 
  target_cell, 
  target_tb, 
  fichiers_sorties
)
