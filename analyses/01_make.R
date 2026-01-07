# Ordre des codes pour la préparation du rapport
# "Hotspots d'enjeux écologiques" pour la SNAP 2030
# Partie "Priorisation Spatiale"
# UAR PatriNat 2024 - Équipe Milieux Marins

# Grégoire Maniel
# Laure André
# Thibaut de Bettignies

#####################
# Initialisation ----
#####################

# Génération des cartes de hotspots ----
########################################

# Manuel ----
#############
env_bl <- FALSE

source(here::here("analyses", "02_boot.R"))
# source(here("analyses", "13_traitement_amp.R"))
source(here("analyses", "03_import.R"))

# source(here("analyses", "08_table_enjeux.R"))
source(here("analyses", "09_hotspots.R"))
# source(here("analyses", "10_valeurs_peches_cerema.R"))

source(here("analyses", "22_cartes_quantiles.R"))
# à modifier : génération des deux projections manquante pour les vecteurs
# des réseaux d'aires marines protégées

# Boucle ----
#############

env_bl <- TRUE
env_ps <- new.env()

source(here::here("analyses", "02_boot.R"),     local = env_ps)
source(      here("analyses", "03_import.R"),   local = env_ps)
source(      here("analyses", "09_hotspots.R"), local = env_ps)

# source(here("analyses", "27_cartes_richesses_boucle.R"), local = env_ps)
source(here("analyses", "23_cartes_quantiles_boucle.R"), local = env_ps)
# source(here("analyses", "24_cartes_quantiles_function.R"), local = env_ps)

# ZPF et AMP ----
# Boucle ----
#############

env_bl <- TRUE
env_ps <- new.env()

source(here::here("analyses", "02_boot.R"),     local = env_ps)
source(      here("analyses", "03_import.R"),   local = env_ps)

source(here("analyses", "30_zee_boucles.R"), local = env_ps)

# Génération et traitement des sorties Marxan ----
##################################################

# Manuel ----
#############

env_bl <- FALSE

source(here::here("analyses", "02_boot.R"))
# source(here("analyses", "13_traitement_amp.R"))
source(here("analyses", "03_import.R"))

# source(here("analyses", "08_table_enjeux.R"))
source(here("analyses", "09_hotspots.R"))
# source(here("analyses", "10_valeurs_peches_cerema.R"))

# Génération et visualisations Marxan
source(here("analyses", "04_marxan_parametrage_manuel.R"))

source(here("analyses", "12_agregation_priorisation.R"))

# Boucle ----
#############

env_bl <- TRUE
env_ps <- new.env()

source(here::here("analyses", "02_boot.R"),     local = env_ps)
source(      here("analyses", "03_import.R"),   local = env_ps)
source(      here("analyses", "09_hotspots.R"), local = env_ps)

source(here("analyses", "16_parametrage_marxan_boucle.R"), local = env_ps)


# Agrégation des sorties Marxan ----
####################################
env_bl <- TRUE
env_ps <- new.env()

source(here::here("analyses", "02_boot.R"),     local = env_ps)
source(      here("analyses", "03_import.R"),   local = env_ps)
source(      here("analyses", "09_hotspots.R"), local = env_ps)

source(      here("analyses", "12_agregation_priorisation.R"), local = env_ps)
