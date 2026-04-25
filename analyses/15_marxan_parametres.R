titre_legende <- switch(
  ENJ, 
  mobiles  = "Enjeux « Espèces Mobiles »", 
  sessiles = "Enjeux « Espèces Sessiles »", 
  habitats = "Enjeux « Habitats »"
)

# Carroyage projeté ou non ----
rp <- if(prj == "wgs84") {
  rast(carroyage_3nm[[FAC]])
} else {
  carroyage_3nm[[FAC]] |> 
    terra::project("epsg:2154") |> 
    rast() 
}

# Sous-ensemble de données ----
###############################

sp_datum <- Sapply(
  ENJ, \(enj) Reduce(c, ce[[FAC]][[grep(enj, names(ce[[FAC]]))]])
)

sp_datum <- Sapply(sp_datum, \(x) subset(x, sort(names(x))))

sp_datum <- if(!is.na(ZPR)) {
  
  Sapply(
    ENJ, \(enj) {
      # enj <- "mobiles"
      sr <- sp_datum[[ENJ]] |> project(rp, method = "near")
      sv <- vect(ZPR)
      mask(sr, sv)
    })
} else {
  sp_datum
}

sp_names <- Sapply(sp_datum, names)

# Richesse spécifique
he <- hotspots_enj[[FAC]][ENJ] |> project(rp, method = "near")
he <- if (!is.na(ZPR)) mask(he, vect(ZPR)) else he

# Choix des quantité d'unités de conservation à préserver ----
##############################################################
target <- sp_names[ENJ] |> Sapply(sort)

# Ou quantités identiques pour toutes les espèces
# À mettre en commentaire si des espèces sont sélectionnées dans
# la liste ci-dessus.
# target <- 0.20

# Proportion des cellules des espèces à conserver
# Valeur unique (target proportion unique = tpu)
# tpu <- 0.2
# tpu <- 0.3 
# Valeurs associées aux espèces ciblées (target)
target_prop <- Sapply(target, \(x) rep(tpu, length(x)))

# Species Penalty Factor ----
#############################
# Choix des pénalités pour la non-présence des espèces dans la
# réserve finale

spf <- c()

# Ou quantités identiques pour toutes les espèces
# À mettre en commentaire si des espèces sont sélectionnées dans
# la liste ci-dessus.
spf <- 1000

# Coût des mailles ----
#######################

# Choix des coûts de mailles à partir

# spatRast_cost_list <- list(
#   rect_ciem = fish[[FAC]]$rect_ciem_mo_eur_2122,
#   sacrois   = fish[[FAC]]$sacrois_mo_eur_2122
# )

# - De rien, modèle "nul"
spatRast_cost_list <- NULL

# - De la variation de richesses spécifiques
# (pourcentage de variation > 0.5)
# cost_threshold <- 0.85

# Statut des mailles ----
#########################
status <- "none"

# Nombre de répétions de Marxan ----
####################################

# repetitions <- "auto"

nreps_total <- 100
# nreps_ncpus <- split(
#   1:nreps_total, ceiling((1:nreps_total)/75)
# )