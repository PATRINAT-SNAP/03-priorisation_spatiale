zpfVisu <- function(FAC) {
  w <- zpf_filtered[[FAC]][["effectives"]] |> st_transform(4326)
  w$zpf_number <- row.names(w)
  
  v <- zpf_filtered[[FAC]][["potentielles"]] |> st_transform(4326)
  v$zpf_number <- row.names(v)
  
  out <- geom_sf(
    data  = w, 
    aes(fill  = "lightgreen", col = "darkgreen"), 
    alpha = .5,
    linewidth  = 1
  ) + 
    scale_color_manual(
      values = "darkgreen", 
      labels = "ZPF effectives", 
      guide  = guide_legend(
        title = NULL,
        theme = theme(
          text = element_text(family = "Arial", size = font_size)
        )
      )
    ) +
    scale_fill_manual(
      values = "lightgreen", 
      labels = "ZPF effectives", 
      guide  = guide_legend(
        title = NULL, 
        theme = theme(
          text = element_text(family = "Arial", size = font_size)
        )
      )
    ) +
    new_scale_fill() +
    new_scale_color() +
    
    geom_sf(
      data  = zpf_filtered[[FAC]][["potentielles"]] |> st_transform(4326), 
      aes(fill  = "green", col = "green"), 
      alpha = .5,
      linewidth  = 1
    ) + 
    scale_color_manual(
      values = "green", 
      labels = "ZPF potentielles", 
      guide  = guide_legend(
        title = NULL,
        theme = theme(
          text = element_text(family = "Arial", size = font_size)
        )
      )
    ) +
    scale_fill_manual(
      values = "green", 
      labels = "ZPF potentielles", 
      guide  = guide_legend(
        title = NULL, 
        theme = theme(
          text = element_text(family = "Arial", size = font_size)
        )
      )
    ) +
    new_scale_fill() +
    new_scale_color()
  
  return(out)
}