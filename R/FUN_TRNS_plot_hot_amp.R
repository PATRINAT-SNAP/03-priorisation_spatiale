TRNS_plot_hot_amp <- function(datum, threshold, AMP = TRUE, ZPF = TRUE) {
  
  information_couleur <- if (AMP & ZPF) {
    "Mailles dans le réseau AMP/ZPF"
  } else if (!AMP & ZPF) {
    "Mailles dans le réseau ZPF"
  } else if (AMP & !ZPF) {
    "Mailles dans le réseau AMP"
  } else {
    "Mailles hors du réseau AMP"
  }
  
  a_point <- datum["hotspots"] |> st_as_sf()
  a_crs   <- st_crs(a_point)$input
  a_point <- if(a_crs == "WGS 84") {
    a_point |> 
      st_transform(2514) |> 
      st_union() |> 
      st_centroid() |> 
      st_transform(4326)
  } else {
    a_point |> st_union() |> st_centroid()
  }
  
  ggplot() + 
    
    # Titre Enjeux
    ##############
  
  # geom_point(data = tibble(x = 0, y = 0), aes(x, y, col = "blue")) + 
  geom_sf(data = a_point, aes(col = "blue")) +  
    scale_color_manual(
      values = "transparent", 
      labels = NULL, 
      guide = guide_legend(
        title = titre_legende |> 
          paste(
            paste("Seuil (Troisième quantile) :", threshold), 
            information_couleur, 
            sep = "\n"
          ), 
        theme = theme(
          title = element_text(
            family = "Arial", size = font_size, face = "italic"
          ), 
          legend.key = element_blank(),
          legend.key.height = unit(0, "npc")
        ),
        order = 1
      )
    ) + 
    
    ggnewscale::new_scale_color()
}