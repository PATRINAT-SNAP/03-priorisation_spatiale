# Carte des hotspots d'enjeux
#############################

titre_legende <- switch(
  ENJ, 
  mobiles  = "Richesses « Espèces Mobiles »", 
  sessiles = "Richesses « Espèces Sessiles »", 
  habitats = "Richesses « Habitats »"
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
datum <- hotspots_enj[[FAC]][ENJ]

# Richesses spécifiques ----
# bool <- length(num_of_val) <= 15
bool <- FALSE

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
  RSP_plot_00(datum = e_prj[[prj]][zm_prj[[prj]]])
} else {
  SPR_plot(datum = e_prj[[prj]][zm_prj[[prj]]])
}

# Sauvegarde ----
#################
path_fig <- here("figures", paste("richesses"))
makeMyDir(path_fig)

path_fac <- here(path_fig, FAC)
makeMyDir(path_fac)


file_name <- here(path_fac, tfn("richesse", "enjeux", ENJ, prj, ext = "png"))

ggexport(
  plot_hotspots,
  filename = file_name,
  width    = 2700,
  height   = ifelse(FAC == "ATL", 2000, 1500),
  res      = 150
)