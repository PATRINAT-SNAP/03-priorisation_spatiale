# Nombres pour le rapport

mobile_atl <- couches_enjeux$mobiles_3nm$ATL |> 
  lapply(nlyr) |> 
  unlist() |> 
  sum()

mobile_med <- couches_enjeux$mobiles_3nm$MED |> 
  lapply(nlyr) |> 
  unlist() |> 
  sum()

sessile_atl <- couches_enjeux$sessiles_3nm$ATL |> 
  lapply(nlyr) |> 
  unlist() |> 
  sum()

sessile_med <- couches_enjeux$sessiles_3nm$MED |> 
  lapply(nlyr) |> 
  unlist() |> 
  sum()

habitat_atl <- couches_enjeux$habitats_3nm$ATL |> 
  lapply(nlyr) |> 
  unlist() |> 
  sum()

habitat_med <- couches_enjeux$habitats_3nm$MED |> 
  lapply(nlyr) |> 
  unlist() |> 
  sum()

# Toutes façades

# Habitats ----
habitats_atl_red <- Reduce(c, couches_enjeux$habitats_3nm$ATL)
habitats_med_red <- Reduce(c, couches_enjeux$habitats_3nm$MED)

names(habitats_atl_red)[2] <- "ecosystems_marins_vulnerables"
names(habitats_med_red)[2] <- "ecosystems_marins_vulnerables"

names(habitats_atl_red)[30] <- "structures_geologiques_particulieres"
names(habitats_med_red)[15] <- "structures_geologiques_particulieres"

habitats_fra <- setdiff(names(habitats_atl_red), names(habitats_med_red)) |> 
  c(
    setdiff(names(habitats_med_red), names(habitats_atl_red))
  ) |> 
  c(
    intersect(names(habitats_med_red), names(habitats_atl_red))
  )

# Espèces sessiles ----
sessiles_atl_red <- Reduce(c, couches_enjeux$sessiles_3nm$ATL)
sessiles_med_red <- Reduce(c, couches_enjeux$sessiles_3nm$MED)

sessiles_fra <- names(sessiles_atl_red) |> c(names(sessiles_med_red))
sessiles_fra <- sessiles_fra[!duplicated(sessiles_fra)] |> sort()

# Espèces mobiles ----
mobiles_atl_red <- Reduce(c, couches_enjeux$mobiles_3nm$ATL)
mobiles_med_red <- Reduce(c, couches_enjeux$mobiles_3nm$MED)

mobiles_fra <- names(mobiles_atl_red) |> c(names(mobiles_med_red))
mobiles_fra <- mobiles_fra[!duplicated(mobiles_fra)] |> sort()

mob_med_degroupe <- names(mobiles_med_red)
mob_med_degroupe <- str_split(mob_med_degroupe, " et ") |> unlist()

mobiles_fra_degroupe <- names(mobiles_atl_red) |> c(mob_med_degroupe)
mobiles_fra_degroupe <- mobiles_fra_degroupe[!duplicated(mobiles_fra_degroupe)] |> 
  sort()

# Concaténation
# Conservation des modèles groupés 
# (plusieurs espèces par modèles; espèces mobiles uniquement)
tb <- tibble(
  `Nombre d'enjeux` = c("Espèces mobiles", "Espèces sessiles", "Habitats"), 
  `Toutes façades`  = lengths(list(mobiles_fra, sessiles_fra, habitats_fra)), 
  Atlantique        = c(mobile_atl, sessile_atl, habitat_atl),
  `Méditerranée`    = c(mobile_med, sessile_med, habitat_med)
)

# Sépration des modèles groupés prise en compte de chaque espèce
# (plus d'espèces que de modèles; espèces mobiles uniquement)
tb2 <- tibble(
  `Nombre d'enjeux` = c("Espèces mobiles", "Espèces sessiles", "Habitats"), 
  `Toutes façades`  = lengths(
    list(mobiles_fra_degroupe, sessiles_fra, habitats_fra)
  ), 
  Atlantique        = c(mobile_atl, sessile_atl, habitat_atl),
  `Méditerranée`    = c(
    length(mob_med_degroupe[!duplicated(mob_med_degroupe)]), 
    sessile_med, 
    habitat_med
  )
)

# Sauvegarde
write.csv(
  tb, 
  here(
    "syntheses", 
    paste(Sys.Date(), "nombre_enjeux_priorisation.csv", sep = "_")
  ),
  row.names = F
)

write.csv(
  tb2, 
  here(
    "syntheses", 
    paste(Sys.Date(), "nombre_enjeux_priorisation_degroupe.csv", sep = "_")
  ),
  row.names = F
)
