# Ordre des codes pour la préparation du rapport
# "Hotspots d'enjeux écologiques" pour la SNAP 2030
# Partie "Priorisation Spatiale"
# UAR PatriNat 2024 - Équipe Milieux Marins

# Grégoire Maniel
# Laure André
# Thibaut de Bettignies



# I. Génération des cartes des figures pour le rapport --------------------

# 1. Cartes de hotspots ---------------------------------------------------

# a. Manuel ---------------------------------------------------------------



# Initialisation
env_bl <- FALSE

source(here::here("analyses", "02_boot.R"))
# source(here("analyses", "13_traitement_amp.R"))
source(here("analyses", "03_import.R"))

# source(here("analyses", "08_table_enjeux.R"))
source(here("analyses", "09_hotspots.R"))
# source(here("analyses", "10_valeurs_peches_cerema.R"))

# Traitement
# source(here("analyses", "22_cartes_quantiles.R"))
# à modifier : génération des deux projections manquante pour les vecteurs
# des réseaux d'aires marines protégées




# b. Boucle ---------------------------------------------------------------




# Initialisation
env_bl <- TRUE
env_ps <- new.env()

source(here::here("analyses", "02_boot.R"),     local = env_ps)
source(      here("analyses", "03_import.R"),   local = env_ps)
source(      here("analyses", "09_hotspots.R"), local = env_ps)

# Traitement
# source(here("analyses", "27_cartes_richesses_boucle.R"), local = env_ps)
source(here("analyses", "23_cartes_quantiles_boucle.R"), local = env_ps)
# source(here("analyses", "24_cartes_quantiles_function.R"), local = env_ps)


# 2. Cartes des ZPF et des AMP --------------------------------------------

# a. Boucle ---------------------------------------------------------------




# Initialisation
env_bl <- TRUE
env_ps <- new.env()

source(here::here("analyses", "02_boot.R"),     local = env_ps)
source(      here("analyses", "03_import.R"),   local = env_ps)

# Traitement
source(here("analyses", "30_zee_boucles.R"), local = env_ps)





# II. Génération et traitement des sorties Marxan -------------------------

# a. Manuel ---------------------------------------------------------------



# Initialisation
env_bl <- FALSE

source(here::here("analyses", "02_boot.R"))
# source(here("analyses", "13_traitement_amp.R"))
source(here("analyses", "03_import.R"))

# source(here("analyses", "08_table_enjeux.R"))
source(here("analyses", "09_hotspots.R"))
# source(here("analyses", "10_valeurs_peches_cerema.R"))

# Traitement
source(here("analyses", "04_marxan_parametrage_manuel.R"))
source(here("analyses", "12_agregation_priorisation.R"))




# b. Boucle ---------------------------------------------------------------




# Initialisation
env_bl <- TRUE
env_ps <- new.env()

source(here::here("analyses", "02_boot.R"),     local = env_ps)
source(      here("analyses", "03_import.R"),   local = env_ps)
source(      here("analyses", "09_hotspots.R"), local = env_ps)

# Traitement
source(here("analyses", "16_parametrage_marxan_boucle.R"), local = env_ps)



# III. Agrégation des sorties Marxan --------------------------------------




# Initialisation
env_bl <- TRUE
env_ps <- new.env()

source(here::here("analyses", "02_boot.R"),     local = env_ps)
source(      here("analyses", "03_import.R"),   local = env_ps)
source(      here("analyses", "09_hotspots.R"), local = env_ps)

# Traitement
source(      here("analyses", "12_agregation_priorisation.R"), local = env_ps)
