TRNS_plot <- function() {
  
  yy <- st_point(c(1, 1)) |> st_sfc(crs = 4326) |> st_sf()
  
  ggplot() + 
    
    # Titre Enjeux
    ##############
  
  # geom_point(data = tibble(x = 0, y = 0), aes(x, y, col = "blue")) + 
  geom_sf(data = yy, aes(col = "blue")) +  
    scale_color_manual(
      values = "transparent", 
      labels = NULL, 
      guide = guide_legend(
        title = titre_legende, 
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