COOC_plot_2 <- function(datum, w, v) {
  
  datum0 <- datum[datum == 0]
  datump <- datum[datum > 0]
  
  TRNS_plot() + 
    
    # Nombre d'enjeux par mailles
    #############################
  
  geom_stars(
    data     = datum0, 
    na.rm    = F, 
    aes(fill = factor(.data[[names(datum)]]))
  ) + 
    scale_fill_manual(
      values   = "lightblue",
      na.value = "transparent",
      guide     = guide_legend(
        title = NULL, 
        reverse = T, 
        theme = theme(
          legend.title = element_text(family = "Arial", size = 15),
          legend.text  = element_text(family = "Arial", size = 15)
        ),
        order = 3
      )
    ) + 
    
    # Réseau ZPF
    ############
  
  new_scale_fill() + 
    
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
    
    # Nombre d'enjeux par mailles
    #############################
  
  geom_stars(
    data     = datump, 
    na.rm    = F, 
    aes(fill = factor(.data[[names(datum)]]))
  ) + 
    scale_fill_manual(
      values   = colorRampPalette(c("yellow", "red"))(
        max(datum$cooccurrence, na.rm = T) + 1
      ),
      na.value = "transparent",
      guide     = guide_legend(
        title = "Co-occurrences\ndes mailles\nà fort enjeu*",
        reverse = T, 
        theme = theme(
          legend.title = element_text(family = "Arial", size = 15),
          legend.text  = element_text(family = "Arial", size = 15)
        ),
        order = 2
      )
    ) + 
    
    new_scale_fill() + 
    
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
            size   = font_size_leg_1
          ),
          legend.text       = ggtext::element_markdown(
            family = "Arial",
            size   = font_size_leg_1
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
            size   = font_size_leg_1
          ),
          legend.text       = ggtext::element_markdown(
            family = "Arial",
            size   = font_size_leg_1
          )
        ),
        order = 4
      )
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
    legend.justification  = "top", 
    plot.caption          = element_text(size = font_size, hjust = 0),
    plot.caption.position = "plot"
  ) + 
    labs(
      caption = paste(
        "* Une maille à fort enjeu est associée à",
        "(1) une richesse d'enjeux parmi les 2% les plus élevées et", 
        "(2) un score maximal de Contribution à la Biodiversité Globale\n",
        "(CBG = 100 dans notre cas).\n"
      ) |> 
        paste(
          "La méthodologie conduisant à cette carte (voir Maniel et al., 2025)", 
          "est complémentaire aux propositions de points chauds d'enjeux", 
          "identifiées par les gestionnaires.\n"
        ) |> 
        paste(
          "L'absence de \"maille à fort enjeu\" dans une zone donnée", 
          "n'implique pas une absence d'enjeu (espèce ou habitat)."
        )
    )
}