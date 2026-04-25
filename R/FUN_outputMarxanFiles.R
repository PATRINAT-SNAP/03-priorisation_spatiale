outputMarxanFiles <- function(
    spatial_raster, 
    path_inout, 
    path_dout, 
    ENJ, 
    prop_forts_enjeux = 5/100, 
    progress               = F
) {

  mesh <- as.data.table(spatial_raster, cells = T, xy = T, na.rm = F)

  ##Traitement des données Marxan
  input  <- path_inout$input
  output <- path_inout$output

  ##Tables issues de l'input de Marxan
  Spec   <- fread(here(input, "ConsFeaFile.txt"))
  PU     <- fread(here(input, "PlanUnFile.txt"))
  PUvsPR <- fread(here(input, "PUvsCFFile.txt"))

  # Importation et calcul de la somme des solutions
  temp_runs <- list.files(output, pattern = "temp_r.+", full.names = T)

  # Ancien code de parallélisation ----
  # Appliquer "fread" d'un seul coup bousille la RAM, tentative avec une boucle
  # "mclapply" :
  # chunks <- split(temp_runs, ceiling(1:length(temp_runs)/1000))

  # out_chunks <- mclapply(
  #   chunks,
  #   \(fs) {
  #     # fs <- chunks[[1]]
  #     parPrint(paste0(fs[[1]], "\n", fs[[length(fs)]]))
  #     truns <- fs %>% lapply(fread, header = T, sep = ",")
  #     numbs <- rowSums(do.call(cbind, lapply(truns, select, "solution"))) %>%
  #         as.integer()
  #   },
  #   mc.cores = detectCores() - 1
  # )

  # tr <- cbind(
  #   temp_runs[[1]] %>% fread(header = T, sep = ",") %>% select(planning_unit),
  #   number = rowSums(do.call(cbind, out_chunks)) %>% as.integer()
  # )
  
  temp_rslt <- temp_runs |> 
    lapply(fread) |> 
    lapply(select, solution)
  temp_rslt <- do.call(cbind, temp_rslt)
  
  tr <- cbind(
    temp_runs[[1]] %>% fread(header = T, sep = ",") %>% select(planning_unit),
    number = rowSums(temp_rslt) %>% as.integer()
  )

  saveRDS(tr, here(path_dout, "ssoln.rds"))

  # Organisation de la table sommée dans l'ordre des planning_units
  # tr <- tr[order(tr), ]

  # Sélection des unités de planification présentes dans la table d'équivalence
  # espèces/unité de planification
  # dim(tr)
  # tr <- tr[planning_unit %in% PUvsPR$pu]
  # dim(tr)

  # Ajout des caractéristique des unités de planification
  tr <- tr %>%
    left_join(PU %>% select(cell, planning_unit = id))

  # Correspondance entre la grille initiale et la table d'irremplaçabilité
  # CBG = Contribution à la Biodiversité Globale (Léonard et al., 2023)
  sro <- mesh %>%
    left_join(dplyr::select(tr, cell, CBG = number)) %>%
    select(-cell) %>%
    rast(crs = crs(spatial_raster), ext = ext(spatial_raster))
  
  # d0 <- as.data.table(sro, xy = T, cell = T)
  # d1 <- d0 |> filter(CBG >= 90)
  # d1 <- d1[order(d1$mobiles, d1$CBG, decreasing = T), ]
  # d1$forts_enjeux <- rep(TRUE, ceiling(length(d1[[ENJ]]) * prop_forts_enjeux)) |> 
  #   c(rep(FALSE, nrow(d1) - ceiling(length(d1[[ENJ]]) * prop_forts_enjeux)))
  # cells_fe <- d1$cell[d1$forts_enjeux]
  # d0$forts_enjeux <- ifelse(d0$cell %in% cells_fe, 1, 0)
  # sro <- rast(d0 |> select(-cell), crs = crs(sro), ext = ext(sro))
  
  d <- as.data.table(sro, xy = T, cell = T)
  d <- d[order(d[[ENJ]], decreasing = T), ]
  d$forts_enjeux <- rep(TRUE, ceiling(length(d[[ENJ]]) * prop_forts_enjeux)) |>
    c(rep(FALSE, nrow(d) - ceiling(length(d[[ENJ]]) * prop_forts_enjeux)))
  # d$forts_enjeux <- (d$forts_enjeux) & (d$CBG == max(d$CBG))
  # d$forts_enjeux <- (d$forts_enjeux) & (d$CBG >= 75)
  # d$forts_enjeux <- (d$forts_enjeux) & (d$CBG >= quantile(d$CBG, .75))
  qt75 <- quantile(d$CBG[d$CBG != 0], .75)
  d$forts_enjeux <- (d$forts_enjeux) & (d$CBG >= qt75)
  d <- d[order(d$cell), ]
  d$forts_enjeux <- ifelse(d$forts_enjeux, 1, 0)
  sro <- rast(d |> select(-cell), crs = crs(sro), ext = ext(sro))
  
  # sauvegarde ----
  file_name <- tfn("marxan", "sorties", as.numeric(qt75), ext = "csv")
  write.csv(mesh, here(path_dout, file_name), row.names = F)
  
  file_name <- tfn("marxan", "sorties", as.numeric(qt75), ext = "tif")
  writeRaster(sro, here(path_dout, file_name), overwrite = T)

  return(sro)
}
