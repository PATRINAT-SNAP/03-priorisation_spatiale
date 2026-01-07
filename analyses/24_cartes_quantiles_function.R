# Carte des hotspots d'enjeux
#############################

titre_legende <- switch(
  ENJ, 
  mobiles  = "Hotspots « Espèces Mobiles »", 
  sessiles = "Hotspots « Espèces Sessiles »", 
  habitats = "Hotspots « Habitats »"
)

# Couches quantiles ("hotspots") ----
cex <- app(Reduce(c, ce[[FAC]][[ENJ]]), sum)
thr <- quantile(values(cex, na.rm = T)[values(cex, na.rm = T) > 0], 0.75)
# thr <- values(cex, na.rm = T) |> 
#   as.vector() |> 
#   unique() |> 
#   sort() |> 
#   quantile(.6) |> 
#   floor()

# Découpage de la couche d'hotspots

# Tous quantiles
he_4326 <- hotspots_enj[[FAC]][ENJ]
he1     <- ifel(he_4326 >= thr, he_4326, NA)
he2     <- ifel(he_4326 < thr, he_4326, NA)

# Quantiles dans les AMP
amp_vect <- amp[[FAC]] |> st_transform(4326) |> vect()
he3      <- mask(he1, amp_vect)
# Quantiles hors des AMP
he6      <- mask(he1, amp_vect, inverse = T)

# Quantiles dans les ZPF
zpf_vect <- zpf_dissolved[[FAC]] |> 
  st_transform(4326) |> 
  vect()
he4      <- mask(he1, zpf_vect)

# Quantiles dans les AMP sans les ZPF
he7      <- mask(he3, zpf_vect, inverse = T)

he_4326 <- c(he1, he2, he3, he6, he4, he7)
names(he_4326) <- c(
  "hotspots",    # Mailles avec autant ou plus d'enjeux que le troisième 
                 # quantile de la distribution des enjeux dans la zone d'étude 
  "coldspots",   # Reste des mailles (nombre d'enjeux < au 3ème quantile)
  "amp-in",      # Hotspots dans le réseau AMP
  "amp-out",     # Hotspots hors du réseau AMP
  "zpf-in",      # Hotspots dans le réseau ZPF
  "amp-in-zpf"   # Hotspots hors du réseau AMP sans les mailles dans les zpf
)

he_2154 <- he_4326 |> project("epsg:2154", method = "near")
he_2154 <- if (!is.na(ZPR)) mask(he_2154, vect(ZPR)) else he_2154
datum   <- project(he_2154, he_4326, method = "near")

num_of_val <- values(subset(datum, 1)) |> 
  unique() |> 
  as.vector() |> 
  na.omit() |> 
  as.integer()

# Richesses spécifiques ----
bool <- length(num_of_val) <= 15
# bool <- FALSE

e <- if (bool) {
  datum |> as.factor() |> st_as_stars()
} else  {
  Reduce(
    c, 
    lapply(names(datum), \(ny)  datum[[ny]] |> st_as_stars())
  )
}

e_prj  <- list(
  wgs84 = e, 
  lam93 = st_transform(e, 2154)
)

plot_hotspots <- if (bool) {
  # RSP_plot_00(datum = e_prj[[prj]][zm_prj[[prj]]])
  datum <- e_prj[[prj]][zm_prj[[prj]]]
  HOT_plot(
    datum     = datum, 
    threshold = thr,
    datamin   = min(levels(datum$coldspots) |> as.numeric(), na.rm = T),
    datamax   = max(levels(datum$hotspots)  |> as.numeric(), na.rm = T)
  )
} else {
  HOT_plot_2(
    datum     = e_prj[[prj]][zm_prj[[prj]]], 
    threshold = thr
    
  )
}

vec_bool <- list(
  amp = c(T, F)#, zpf = c(F, T), amp_zpf = c(T, T), none = c(F, F)
)
plot_hotspots_amp <- Sapply(
  vec_bool, 
  \(x) {
    if (bool) {
      HOT_AMP_plot_2(
        datum     = e_prj[[prj]][zm_prj[[prj]]],
        threshold = thr, 
        AMP       = x[1],
        ZPF       = x[2]
      )
    } else {
      HOT_AMP_plot_3(
        datum     = e_prj[[prj]][zm_prj[[prj]]],
        threshold = thr, 
        AMP       = x[1],
        ZPF       = x[2]
      )
    }
  }
)

plot_to_save_hotspot_amp <- list(hot = plot_hotspots) |> 
  append(plot_hotspots_amp)

# Sauvegarde ----
#################
path_fig <- here("figures", paste("hotspots", "and", "amp", sep = "_"))
makeMyDir(path_fig)

path_fac <- here(path_fig, FAC)
makeMyDir(path_fac)

path_enj <- here(path_fac, ENJ)
makeMyDir(path_enj)

Sapply(
  names(plot_to_save_hotspot_amp), 
  \(nx) {
    
    # nx <- "hot"
    
    ny <- switch(
      nx, 
      hot     = "hotspots", 
      amp     = paste("hotspots", "dans", "reseau", "amp", sep = "_"), 
      zpf     = paste("hotspots", "dans", "reseau", "zpf", sep = "_"),
      amp_zpf = paste("hotspots", "dans", "reseaux", "amp", "zpf", sep = "_"),
      none    = paste(
        "hotspots", "hors", "reseau", "amp", "contours", "zpf", sep = "_"
      )
    )
    
    file_name <- here(path_enj, tfn(ny, prj, ext = "png"))
    
    ggexport(
      plot_to_save_hotspot_amp[[nx]],
      filename = file_name,
      width    = 2700,
      height   = ifelse(FAC == "ATL", 2000, 1500),
      res      = 150
    )
    
  }
)
