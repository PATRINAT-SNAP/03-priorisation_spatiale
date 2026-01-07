# Intersection du résultat de Marxan avec le réseau des ZPF proposé
# lors du débat public en mer. 

FAC    <- "MED"
EMP    <- "zee" # amp ou zee
COST   <- "NA"
TARGET <- "var" |> paste0(tpu)
REPS   <- "100"
ENJ    <- "habitats"

my_pattern <- past_(
  paste("zone", EMP, sep = "-"),
  paste("cost", tolower(COST), sep = "-"), 
  paste("targ", tolower(TARGET), sep = "-"), 
  paste("reps", REPS, sep = "-")
)

u <- Sapply(
  
  here("data", "derived-data", "marxan", FAC, my_pattern) |> 
    list.files(pattern = REPS |> paste0("$"), full.names = T), 
  
  \(path) {
    here(path, "output_derived") |> 
      list.files(pattern = "tif", full.names = T) |> 
      rast()
    
  }
)
names(u) <- here("data", "derived-data", "marxan", FAC, my_pattern) |> 
  list.files(pattern = REPS |> paste0("$")) |> 
  str_split("_") |> 
  lapply(pluck, 2) |> 
  unlist(use.names = F)

# Masque des ZPF ----
#####################

v <- Reduce(c, Sapply(u, subset, "CBG"))
names(v) <- names(u)
v_2154 <- project(v, "epsg:2154")

w <- mask(v_2154, vect(zpf$MED))
plot(w)

# Préparation au graphique ----
###############################

source(here("analyses", "11_import_visualisation.R"))


p_marxan_clip <- Sapply(
  names(w), 
  \(noutie) {
    outie <- w[[noutie]]
    names(outie) <- "CBG"
    
    # Richesses spécifiques ----
    bool <- max(values(outie, na.rm = T)) <= 15
    e <- if (bool) {
      if(length(ENJ) == 1) {
        d <- datum
        d %>% as.factor() %>% st_as_stars()
      } else {
        d <- app(datum, \(x) sum(x, na.rm = T))
        d %>% as.factor() %>% st_as_stars()
      }
    } else  {
      if(length(ENJ) == 1) {
        d <- datum
        d |> st_as_stars()
      } else {
        d <- app(datum, \(x) sum(x, na.rm = T))
        d |> st_as_stars()
      }
    }
    
    e_prj  <- list(
      wgs84 = e, 
      lam93 = st_transform(e, 2154)
    )
    
    # Sorties Marxan ----
    #####################
    
    mo       <- outie$CBG
    # mo[mo == 0] <- NA
    i        <- mo |> 
      # as.factor() |> 
      st_as_stars()
    names(i) <- names(outie$CBG)
    i$CBG    <- i$CBG |> as.numeric()
    
    i_prj  <- list(
      wgs84 = st_transform(i, 4326), 
      lam93 = st_transform(i, 2154)
    )
    
    out <- MRX_plot_00(
      titre_legende = paste(
        "Zones de Protection Fortes", 
        "Débat Public en Mer",
        titre_legende, 
        sep = "\n"
      ),
      datum         = i_prj[[prj]][zm_prj[[prj]]]
    )
    
    return(out)
    
  }
)

# Sauvegarde ----
#################
path <- here("data", "derived-data", "marxan", FAC, my_pattern)

Sapply(
  names(p_marxan_clip), 
  \(np) {
    
    pos  <- grep(np, path |> list.files())
    path_mod <- (path |> list.files(full.names = T))[[pos]]
    path_fig <- here(path_mod, "figures")
    
    # irremplaçabilité
    file_name <- here(
      path_fig, tfn(np, "CBG", "ZPF", "Debat", "en", "mer", prj, ext = "png")
    )
    
    ggexport(
      p_marxan_clip[[np]],
      filename = file_name,
      width  = 2700,
      height = ifelse(FAC == "ATL", 2000, 1500),
      res    = 150
    )
  }
)
