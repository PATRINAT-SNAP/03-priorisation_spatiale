w <- zpf_filtered[[FAC]][["effectives"]] |> st_transform(4326)
w$zpf_number <- row.names(w)

v <- zpf_filtered[[FAC]][["potentielles"]] |> st_transform(4326)
v$zpf_number <- row.names(v)

zee_zpf <- ggplot() + 
  
  geom_sf(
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
  new_scale_color() +
  
  # Continents
  ############

geom_sf(data = facades_sf[[FAC]], col = NA, fill = "grey") +
  geom_sf(data = cm_prj[[prj]], col = NA, fill = "grey") +
  
  # Zones maritimes
  #################

geom_sf(
  data = zm_prj[[prj]], # zee[[FAC]] avant
  fill = NA,
  aes(col = factor(FID)),
  lwd = 0.2
) +
  
  scale_color_manual(
    values = "black",
    labels = "Zone Économique<br>Exclusive et<br>Mer territoriale",
    guide = guide_legend(
      title = "Limites maritimes",
      theme = theme(
        legend.title      = ggtext::element_markdown(
          family = "Arial", 
          size   = font_size
        ),
        legend.text       = ggtext::element_markdown(
          family = "Arial",
          size   = font_size
        )
      ),
      order = 3,
      override.aes = element_rect(fill = "white", color = "black")
    )
  ) +
  
  # Isobathes
  ###########

new_scale_color() +
  
  geom_sf(
    data = isb_prj[[prj]], aes(col = "grey1"), alpha = 0.5, lwd = 0.2
  ) +
  
  scale_color_manual(
    values = "grey1",
    labels = paste(
      "Isobathes",
      "-50 m,",
      "-100 m",
      "-500 m,",
      "-1000 m et",
      "-3000 m",
      sep = "<br>"
    ),
    guide = guide_legend(
      title = NULL, 
      theme = theme(
        legend.title      = ggtext::element_markdown(
          family = "Arial", 
          size   = font_size
        ),
        legend.text       = ggtext::element_markdown(
          family = "Arial",
          size   = font_size
        )
      ),
      order = 4
    )
  ) +
  
  # Labels
  ########
ggrepel::geom_label_repel(
  data = w, 
  aes(label = zpf_number, geometry = geometry),
  col = "darkgreen",
  stat = "sf_coordinates",
  force_pull = -.01
) +
  
  ggrepel::geom_label_repel(
    data = v, 
    aes(label = zpf_number, geometry = geometry), 
    col = "green3",
    stat = "sf_coordinates",
    force_pull = -.01
  ) +
  
  # Emprise
  #########

xlim(bb_prj[[prj]][1], bb_prj[[prj]][2]) + 
  ylim(bb_prj[[prj]][3], bb_prj[[prj]][4]) + 
  
  # Échelle et direction du Nord
  ##############################

ggspatial::annotation_scale(
  location   = "tl",
  pad_x      = unit(2, "cm"),
  pad_y      = unit(0.7, "cm"),
  bar_cols   = c("grey60", "white"),
  height     = unit(0.3, "cm"),
  text_cex   = 1
) +
  ggspatial::annotation_north_arrow(
    location    = "tl",
    height      = unit(1.2, "cm"),
    width       = unit(1.0, "cm"),
    pad_x       = unit(0.5, "cm"),
    # pad_y       = unit(0.5, "cm"),
    style       = ggspatial::north_arrow_orienteering(
      text_size = 9,
      fill      = c("grey40", "white"),
      line_col  = "grey20"
    )
  ) +
  
  # Thème
  #######

theme(
  panel.background  = element_rect(fill = "white"),
  # axis.text        = element_blank(),
  axis.title        = element_blank(),
  # axis.ticks       = element_blank(),
  legend.key.width  = unit(2, "cm"),
  plot.margin       = margin(),
  legend.justification = "top"
) + 
  
  # Projection
  labs(
    caption = paste(
      "Projection", ifelse(prj == "wgs84", "WGS 84", "Lambert 93")
    )
  )
print("bouh")
file_name <- here("figures", tfn("zee", "zpf", tolower(FAC), ext = "png"))

ggexport(
  zee_zpf,
  filename = file_name,
  width    = 2700,
  height   = ifelse(FAC == "ATL", 2000, 1500),
  res      = 150
)