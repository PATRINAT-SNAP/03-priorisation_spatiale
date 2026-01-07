# Zones de protection forte
###########################

names(zpf$NAMO)[2] <- "categorie"

reduc <- Reduce(
  intersect, 
  list(st_zm(zpf$MEMN), zpf$NAMO, zpf$SA) |> 
    lapply(names)
)

# Sélection des ZPF existantes et proposées

# Méditerranée
zpf_med <- zpf$MED |> 
  filter(
    categorie %in% c(
      "Zones de protection fortes effectives", 
      "Zones de protection fortes proposées au CMF du 22 juillet 2024"
    )
  )
zpf_med <- split(zpf_med, f = zpf_med$categorie)
names(zpf_med) <- c("effectives", "potentielles")

# Atlantique
zpf_namo <- zpf$NAMO |> 
  filter(
    categorie %in% c(
      "Zone de protection forte reconnues par le ministère en 2022"
    )
  ) |> 
  select(all_of(reduc))
zpf_namo <- split(zpf_namo, f = zpf_namo$categorie)
names(zpf_namo) <- "effectives"

zpf_sa <- zpf$SA |> 
  filter(
    categorie %in% c(
      "Zone candidate à labellisation ZPF", 
      "Zone potentielle pour la mise en place de ZPF (fin 2025- fin 2027)"
    )
  ) |> 
  select(all_of(reduc))
zpf_sa$categorie <- "potentielles"
zpf_sa <- split(zpf_sa, f = zpf_sa$categorie)

zpf_memn <- zpf$MEMN |> 
  filter(categorie %in% c("ZPF existantes", "ZPF proposées")) |> 
  select(all_of(reduc))
zpf_memn <- split(zpf_memn, f = zpf_memn$categorie)
names(zpf_memn) <- c("effectives", "potentielles")

zpf_atl <- list(MEMN = zpf_memn, NAMO = zpf_namo, SA = zpf_sa)
zpf_atl <- transpose(zpf_atl)
zpf_atl <- Sapply(zpf_atl, \(x) x[unlist(Sapply(x, \(y) !is.null(y)))])

zpf_filtered0 <- list(ATL = zpf_atl, MED = zpf_med)
zpf_filtered <- Sapply(
  zpf_filtered0, 
  \(x) Sapply(x, \(y) if (!is.null(dim(y))){y}else{do.call(rbind, y)})
)
zpf_filtered <- Sapply(zpf_filtered, \(x) Sapply(x, \(y) st_zm(y)))

zpf_dissolved <- Sapply(
  names(zpf_filtered0),
  \(nx) {
    x <- zpf_filtered0[[nx]]
    out <- if(nx == "ATL") {
      Sapply(
        x,
        \(y) {
          do.call(rbind, Sapply(y, st_zm)) |>
            st_make_valid() |>
            st_union()
        })
    } else {
      Sapply(
        x,
        \(y) {
          st_zm(y) |>
            st_make_valid() |>
            st_union()
        })
    }
    return(out)
  })
