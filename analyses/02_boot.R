# boot data_occ_preparation

# libraries ----
libs_to_call <- list(

  "captioner",
  "cowplot", 
  "data.table",
  "devtools",
  "ggnewscale",
  "ggplot2",
  "ggpubr",
  "ggthemes",
  "ggnewscale",
  "ggrepel",
  # "ggridges",
  # "ggspatial",
  # "ggtext",
  "grid",
  # "gstat",
  # "gtable",
  "here",
  # "hrbrthemes",
  "knitr",
  # "officedown",
  "parallel",
  "patchwork",
  "purrr",
  # "RColorBrewer",
  "reshape2",
  "scales",
  "sf",
  "stars",
  "stringr",
  "terra",
  "tidyverse",
  "units",
  "vegan", 
  "viridis" 

)

# library calls
lapply(

  libs_to_call,

  function(i) {

    print(i)

    bool <- is.element(i, .packages(all.available = TRUE))

    if (!bool) install.packages(i, dependencies = T)

    library(i, character.only = TRUE)

  }
)

# remote libraries (github)
# Sys.getenv("GITHUB_PAT")
# Sys.unsetenv("GITHUB_PAT")
# Sys.getenv("GITHUB_PAT")

# remote libraries ----
# github_accounts <- as.list(
#   rep("SantanderMetGroup", 6)
# ) %>% append("adletaw")
# 
# remote_libs_to_call <- list(
#   "loadeR.java",
#   "climate4R.UDG",
#   "loadeR",
#   "transformeR",
#   "visualizeR",
#   "downscaleR",
#   "captioner"
# )

#
# mapply(
#   function(pckg, usr) {
# 
#     bool <- is.element(pckg, .packages(all.available = TRUE))
# 
#     if (!bool) {
#       path_url <- paste0(usr, "/", pckg)
#       print(path_url)
#       devtools::install_github(path_url)
#     }
# 
#     library(pckg, character.only = TRUE)
# 
#   },
#   remote_libs_to_call,
#   github_accounts,
#   SIMPLIFY = FALSE
# )

# functions
lapply(
  list.files(here("R"), full.names = T), 
  source, 
  local = ifelse(env_bl, env_ps, FALSE)
)
