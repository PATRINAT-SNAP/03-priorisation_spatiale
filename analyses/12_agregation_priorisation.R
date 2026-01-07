# Agrégation résultats priorisation spatiale ----
#################################################

Sapply(
  c("ATL", "MED"), 
  \(FAC) {
    
    # FAC <- "ATL"
    # FAC <- "MED"
    
    assign(x = "FAC", value = FAC, envir = env_ps)
    
    source(
      here("analyses", "11_import_visualisation.R"), 
      local = env_ps
    )
    
    pmarx <- here("data", "derived-data", "marxan", FAC)
    
    Sapply(
      list.files(pmarx), 
      \(DOS) {
        
        # DOS <- "zone-amp_cost-na_targ-var0.2_reps-100_proj-lam93"
        # DOS <- "zone-amp_cost-na_targ-var0.2_reps-100_proj-wgs84"
        # DOS <- "zone-amp_cost-na_targ-var0.3_reps-100_proj-lam93"
        # DOS <- "zone-amp_cost-na_targ-var0.3_reps-100_proj-wgs84"
        # DOS <- "zone-zee_cost-na_targ-var0.2_reps-100_proj-lam93"
        # DOS <- "zone-zee_cost-na_targ-var0.2_reps-100_proj-wgs84"
        # DOS <- "zone-zee_cost-na_targ-var0.3_reps-100_proj-lam93"
        # DOS <- "zone-zee_cost-na_targ-var0.3_reps-100_proj-wgs84"
        
        list_variables <- str_split(DOS, "_") |> 
          unlist() |> 
          lapply(str_split, "-") |> 
          lapply(pluck, 1) |> 
          lapply(pluck, 2) |> 
          unlist()
        
        EMP    <- list_variables[[1]]
        COST   <- toupper(list_variables[[2]])
        TARGET <- list_variables[[3]]
        targbl <- is.na((as.numeric(TARGET)))
        target <- ifelse(targbl, TARGET, as.numeric(target))
        tpu    <- ifelse(
          targbl, as.numeric(substr(TARGET, 4, nchar(TARGET))), NA
        )
        REPS   <- list_variables[[4]]
        PRJ    <- switch(
          list_variables[[5]], 
          wgs84 = "EPSG:4326", 
          lam93 = "EPSG:2154"
        )
        prj <- list_variables[[5]]
        
        assign(x = "prj", value = prj, envir = env_ps)
        
        titre_legende <- paste0(
          "Tous Enjeux" |> paste0("\n"),
          "Zone : ", ifelse(FAC == "ATL", "Atlantique", "Méditerranée") |> 
            paste0("\n"),
          "Emprise : ", toupper(EMP) |> paste("\n"),
          "Répétitions Marxan : ", REPS |> paste0("\n"),
          "Cible : ", ifelse(grepl("var", TARGET), "Variable, ", "Fixe"), 
          ifelse(is.double(target), "", (tpu * 100) |> paste0("%")) |> 
            paste0("\n"),
          "Coût : ", ifelse(COST == "NA", "Aucun", COST) |> 
            paste0("\n"),
          "Projection : ", PRJ
        )
        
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
        
        v <- Reduce(c, Sapply(u, \(x) subset(x, "forts_enjeux")))
        names(v) <- names(u)
        
        w <- app(v, \(x) sum(x, na.rm = T)) 
        
        d <- as.data.table(w, xy = T)
        names(d)[3] <- "cooccurrence"
        d0 <- as.data.table(u[[1]][[1]], na.rm = F)
        d[, 3][which(is.na(d0 |> unlist(use.names = F)))] <- NA
        
        # x11()
        # ggplot() +
        #   geom_tile(data = d, aes(x, y, fill = value)) +
        #   scale_fill_viridis_c()
        
        sr <- rast(d, crs = crs(w), ext = ext(w))
        s2 <- sr |> as.factor() |> st_as_stars()
        names(s2) <- names(sr)
        s2[[1]] <- s2[[1]] |> as.character() |> as.numeric()
        
        s2_prj  <- list(
          wgs84 = st_transform(s2, 4326), 
          lam93 = st_transform(s2, 2154)
        )
        
        datum <- s2_prj[[prj]][zm_prj[[prj]]]
        
        
        assign(x = "titre_legende", value = titre_legende, envir = env_ps)
        
        # Graphique
        ###########
        
        # ZPF
        #####
        
        w <- zpf_filtered[[FAC]][["effectives"]] |> st_transform(4326)
        w$zpf_number <- row.names(w)
        
        v <- zpf_filtered[[FAC]][["potentielles"]] |> st_transform(4326)
        v$zpf_number <- row.names(v)
        
        plot_int <- COOC_plot_3(datum, zpf_filtered)
        
        # Sauvegarde ----
        path <- here("data", "derived-data", "marxan", FAC, DOS, "cooccurrence")
        makeMyDir(path)
        
        # Raster
        file_name <- tfn(tolower(FAC), "cooccurrence", DOS, ext = "tif")
        
        writeRaster(sr, here(path, file_name), overwrite = T)
        
        # Figure png
        file_name <- tfn(tolower(FAC), "cooccurrence", DOS, ext = "png")
        
        ggexport(
          plot_int,
          filename = here(path, file_name),
          width  = 2550,
          height = ifelse(FAC == "ATL", 2000, 1435),
          res    = 150
        )
        
        
      })
    
  })
