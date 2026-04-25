################################################################################
#### PARAMÉTRAGE                                                            ####
################################################################################

# Initialisation ----
#####################

# Façade ----
#############

FAC <- "ATL"
# FAC <- "MED"

# Projection ----
#################

# prj <- "wgs84"
prj <- "lam93"

source(here("analyses", "11_import_visualisation.R"))

# Emprise ----
##############
ZPR <- NA
# ZPR <- amp[[FAC]]

# Sous-échantillon d'enjeux ----
################################

# ENJ <- c("mobiles")
ENJ <- c("habitats")
# ENJ <- c("sessiles")

# Proportion des distributions à conserver ----
###############################################
# tpu <- 0.2
# tpu <- 0.3
tpu <- 0.5

# Pourcentage des mailles CBG = 100 ordonnées par richesse spécifiques à être
# considérées comme étant à forts enjeux

pour_forts_enjeux <- 5
# pour_forts_enjeux <- 10

source(here("analyses", "15_marxan_parametres.R"))
source(here("analyses", "05_marxan_routine_bis.R"))
source(here("analyses", "35_marxan_visualisation.R"))
