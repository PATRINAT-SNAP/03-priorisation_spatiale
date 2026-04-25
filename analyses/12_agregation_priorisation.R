# Agrégation résultats priorisation spatiale ----
#################################################

DMARX <- "2026-04-07_marxan"

Sapply(
  # c("ATL", "MED"),
  c("ATL"),
  \(FAC) {
    
    # FAC <- "ATL"
    # FAC <- "MED"
    
    source(here("analyses", "11_import_visualisation.R"))
    
    pmarx <- here("data", "derived-data", DMARX, FAC)
    
    Sapply(
      list.files(pmarx), 
      \(DOS) {
        
        # DOS <- "zone-zee_cost-na_targ-var0.5_prop-5p100_reps-100_proj-lam93"
        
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
        REPS   <- list_variables[[length(list_variables) - 1]]
        PRJ    <- switch(
          list_variables[[length(list_variables)]], 
          wgs84 = "EPSG:4326", 
          lam93 = "EPSG:2154"
        )
        prj <- list_variables[[length(list_variables)]]
        
        # assign(x = "prj", value = prj, envir = env_ps)
        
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
        
        datum <- s2_prj[[prj]][em_prj[[prj]]]
        
        
        # assign(x = "titre_legende", value = titre_legende, envir = env_ps)
        
        # Graphique
        ###########
        
        # ZPF
        #####
        
        # w <- zpf_filtered[[FAC]][["effectives"]] |> st_transform(4326)
        # w$zpf_number <- row.names(w)
        # 
        # v <- zpf_filtered[[FAC]][["potentielles"]] |> st_transform(4326)
        # v$zpf_number <- row.names(v)
        
        # plot_int <- COOC_plot_3(datum, zpf_filtered)
        plot_int <- COOC_plot_3(datum)
        plot_zpf <- plot_int + 
          
          # ZPF Étudiées ----
        geom_sf(
          data = zpf[[FAC]]$ETUDE, 
          col  = "black", 
          fill = NA, 
          size = 1.1
        ) +
          new_scale_color() + 
          geom_sf(
            data    = zpf[[FAC]]$ETUDE, 
            aes(col = "beige"), 
            fill    = NA
          ) +
          scale_color_manual(
            values   = "beige", 
            labels   = "Réseau de ZPF\nÉtudiées", 
            guide    = guide_legend(
              title  = NULL,
              theme  = theme(
                legend.text = element_text(family = "Arial", size = 15)
              ), 
              order  = 5
            )
          ) + 
          # ZPF Horizon UNOC ----
        geom_sf(
          data = zpf[[FAC]]$HORIZON, 
          col  = "black", 
          fill = NA, 
          size = 1.1
        ) +
          new_scale_color() + 
          geom_sf(
            data    = zpf[[FAC]]$HORIZON, 
            aes(col = "lightgreen"), 
            fill    = NA
          ) +
          scale_color_manual(
            values   = "lightgreen", 
            labels   = "Réseau de ZPF\nUNOC 2026", 
            guide    = guide_legend(
              title  = NULL,
              theme  = theme(
                legend.text = element_text(family = "Arial", size = 15)
              ), 
              order  = 6
            )
          ) +
          # ZPF Reconnues ----
        new_scale_color() + 
          geom_sf(
            data    = zpf[[FAC]]$RECONNUE, 
            aes(col = "darkgreen"), 
            fill    = NA
          ) +
          scale_color_manual(
            values   = "darkgreen", 
            labels   = "Réseau de ZPF\nExistantes", 
            guide    = guide_legend(
              title  = NULL,
              theme  = theme(
                legend.text = element_text(family = "Arial", size = 15)
              ), 
              order  = 7
            )
          )
        
        plot_amp <- plot_int +
          new_scale_color() +
          geom_sf(
            data = amp[[FAC]],
            aes(col = "darkblue"),
            fill = NA,
            linewidth = .5
          ) +
          scale_color_manual(
            values = "darkblue",
            labels = "Réseau des AMP",
            guide  = guide_legend(
              title = NULL,
              theme(legend.text = element_text(family = "Arial", size = font_size))
            )
          ) +
          new_scale_color() +
          {
            if (FAC == "MED") geom_sf(
              data = pelagos_no_hole[[prj]], 
              aes(col = "black"), 
              fill = NA, 
              size = .5
            )
          } +
          {
            if (FAC == "MED") scale_color_manual(
              values   = "black", 
              labels   = "Sanctuaire Pelagos", 
              guide    = guide_legend(
                title  = NULL,
                theme  = theme(
                  legend.text = element_text(family = "Arial", size = 15)
                ), 
                order  = 9
              )
            )
          }
        
        sorties <- list(
          COO = plot_int, 
          AMP = plot_amp, 
          ZPF = plot_zpf
        )
        
        # Sauvegarde ----
        path <- here("data", "derived-data", DMARX, FAC, DOS, "cooccurrence")
        makeMyDir(path)
        
        # Raster
        file_name <- tfn(tolower(FAC), "cooccurrence", DOS, ext = "tif")
        
        writeRaster(sr, here(path, file_name), overwrite = T)
        
        # Figure png
        Sapply(
          names(sorties), 
          \(np) {
            
            p <- sorties[[np]]
            
            file_name <- tfn(tolower(FAC), "cooccurrence", np, DOS, ext = "png")
            
            ggexport(
              p,
              filename = here(path, file_name),
              width  = 2550,
              height = ifelse(FAC == "ATL", 2000, 1435),
              res    = 150
            )
            
          }
        )
        
      })
    
  })
