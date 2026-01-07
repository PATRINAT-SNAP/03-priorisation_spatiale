HOT_AMP_plot <- function(datum, threshold, AMP = T, ZPF = T) {
  
  datamax <- max(datum[["hotspots"]], na.rm = T)
  datamin <- min(datum[["coldspots"]], na.rm = T)
  
  
  optn_viridis <- "C"
  
  
  A <- amp[[FAC]] |> st_transform(st_crs(datum))
  A$col <- "col"
  
  
  
  
  TRNS_plot_hot_amp(datum, threshold, AMP, ZPF) + 
    
    # Nombre d'enjeux par mailles : Coldspots
    #############################
  
  new_scale_fill() + 
    
    geom_stars(data  = datum["coldspots"], na.rm = F) +
    
    scale_fill_viridis_c(
      option    = optn_viridis, 
      direction = -1,
      alpha     = .5, 
      limits    = c(datamin, datamax), 
      na.value  = "transparent", 
      guide     = "none"
    ) +
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    # Nombre d'enjeux par mailles : Hotspots dans les AMP
    #############################
  
  # Vecteur des AMP remplissage
  
  {
    if (AMP & !ZPF) new_scale_color()
  } +
    
    {
      if (AMP & !ZPF) geom_sf(
        data  = A, 
        # fill  = "lightblue", 
        aes(col   = col), 
        fill = NA, 
        linewidth = 1
      )
    } +
    
    {
      if (AMP & !ZPF) {
        scale_color_manual(
          values = "blue", 
          labels = "Réseau AMP", 
          guide  = guide_legend(
            title = NULL, 
            theme = theme(
              text = element_text(family = "Arial", size = 15)
            )
          )
        )
      }
    } +
    
    # Hotspots AMP in
    
    {
      if (AMP & !ZPF) new_scale_fill()
    } +
    
    {
      if (AMP & !ZPF) geom_stars(data  = datum["hotspots"], na.rm = F)
    } +
    
    {
      if (AMP & !ZPF) {
        
        scale_fill_viridis_c(
          option    = optn_viridis, 
          direction = -1,
          limits    = c(datamin, datamax), 
          labels    = function(breaks) {
            breaks[is.na(breaks)] <- "Absence de données"; breaks
          },
          na.value  = "transparent", 
          guide     = guide_colorbar(
            title     = "Nombre d'enjeux",
            draw.ulim = TRUE, 
            draw.llim = TRUE, 
            theme     = theme(
              legend.title = element_text(family = "Arial", size = 15),
              legend.text  = element_text(family = "Arial", size = 15),
              legend.key.height = unit(5, "cm")
            ),
            order = 2
          )
        )
        
      }
    } +
    
    # Vecteur des AMP contour
    
    {
      if (AMP & !ZPF) 
        # geom_sf(
        #   data  = amp[[FAC]], 
        #   col   = "blue", 
        #   fill  = NA,
        #   size  = 3
        # )
        geom_sf(
          data  = A, 
          col = "blue",
          linewidth = 1,
          fill = NA
        )
    } +
    
    {
      if (AMP & !ZPF) new_scale_color()
    } +
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    # Nombre d'enjeux par mailles : Hotspots dans les ZPF
    #############################
  
  # Hotspots dans les AMP moins les ZPF
  {
    if (!AMP & ZPF) new_scale_fill()
  } +
    
    {
      if (!AMP & ZPF) geom_stars(data  = datum["amp-in-zpf"], na.rm = F) 
    } +
    
    {
      if (!AMP & ZPF) {
        
        scale_fill_viridis_c(
          option    = optn_viridis, 
          direction = -1,
          alpha     = .5, 
          limits    = c(datamin, datamax), 
          na.value  = "transparent", 
          guide     = "none"
        )
        
      }
    } +
    
    # Hotspots hors des AMP
    {
      if (!AMP & ZPF) new_scale_fill()
    } +
    
    {
      if (!AMP & ZPF) geom_stars(data  = datum["amp-out"], na.rm = F) 
    } +
    
    {
      if (!AMP & ZPF) {
        
        scale_fill_viridis_c(
          option    = optn_viridis, 
          direction = -1,
          alpha     = .5, 
          limits    = c(datamin, datamax), 
          na.value  = "transparent", 
          guide     = "none"
        )
        
      }
    } +
    
    # Vecteur des ZPF remplissage
    
    {
      if (!AMP & ZPF) {
        
        geom_sf(
          data  = zpf_dissolved[[FAC]], 
          fill  = "lightgreen", 
          col   = "green", 
          alpha = .5,
          size  = 3
        )
      }
    } +
    
    # Hotspots dans les ZPF
    {
      if (!AMP & ZPF) new_scale_fill()
    } +
    
    {
      if (!AMP & ZPF) geom_stars(data  = datum["zpf-in"], na.rm = F) 
    } +
    
    {
      if (!AMP & ZPF) 
      {
        scale_fill_viridis_c(
          option    = optn_viridis, 
          direction = -1,
          limits    = c(datamin, datamax), 
          labels    = function(breaks) {
            breaks[is.na(breaks)] <- "Absence de données"; breaks
          },
          na.value  = "transparent", 
          guide     = guide_colorbar(
            title     = "Nombre d'enjeux",
            draw.ulim = TRUE, 
            draw.llim = TRUE, 
            theme     = theme(
              legend.title = element_text(family = "Arial", size = 15),
              legend.text  = element_text(family = "Arial", size = 15),
              legend.key.height = unit(5, "cm")
            ),
            order = 2
          )
        )
      }
    } +
    
    # Vecteur des ZPF contour
    
    {
      if (!AMP & ZPF) {
        
        geom_sf(
          data  = zpf_dissolved[[FAC]], 
          col   = "green",
          fill  = NA, 
          size  = 3
        )
      }
    } +
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    # Nombre d'enjeux par mailles : Hotspots dans les AMP et ZPF
    #############################
  
  
  # Hotspots AMP out
  
  {
    if (AMP & ZPF) geom_stars(data = datum["amp-out"], na.rm = F)
  } +
    
    {
      if (AMP & ZPF) {
        
        scale_fill_viridis_c(
          option    = optn_viridis, 
          direction = -1,
          alpha     = .5, 
          limits    = c(datamin, datamax), 
          na.value  = "transparent", 
          guide     = "none"
        )
        
      }
    } +
    
    # Vecteur des AMP remplissage
    
    {
      if (AMP & ZPF) geom_sf(
        data  = amp[[FAC]], 
        fill  = "lightblue", 
        col   = "blue", 
        alpha = .5,
        size  = 3
      )
    } +
    
    # Hotspots AMP in
    
    {
      if (AMP & ZPF) new_scale_fill()
    } +
    
    {
      if (AMP & ZPF) geom_stars(data  = datum["amp-in-zpf"], na.rm = F)
    } +
    
    {
      if (AMP & ZPF) {
        
        scale_fill_viridis_c(
          option    = optn_viridis, 
          direction = -1,
          limits    = c(datamin, datamax), 
          labels    = function(breaks) {
            breaks[is.na(breaks)] <- "Absence de données"; breaks
          },
          na.value  = "transparent", 
          guide     = guide_colorbar(
            title     = "Nombre d'enjeux",
            draw.ulim = TRUE, 
            draw.llim = TRUE, 
            theme     = theme(
              legend.title = element_text(family = "Arial", size = 15),
              legend.text  = element_text(family = "Arial", size = 15),
              legend.key.height = unit(5, "cm")
            ),
            order = 2
          )
        )
        
      }
    } +
    
    # Vecteur des AMP contour
    
    {
      if (AMP & ZPF) geom_sf(
        data  = amp[[FAC]], 
        col   = "blue", 
        fill  = NA,
        size  = 3
      )
    } +
    
    # Vecteur des ZPF remplissage
    
    {
      if (AMP & ZPF) {
        
        geom_sf(
          data  = zpf_dissolved[[FAC]], 
          fill  = "lightgreen", 
          col   = "green", 
          alpha = .5,
          size  = 3
        )
      }
    } +
    
    # Hotspots dans les ZPF
    {
      if (AMP & ZPF) new_scale_fill()
    } +
    
    {
      if (AMP & ZPF) geom_stars(data  = datum["zpf-in"], na.rm = F) 
    } +
    
    {
      if (AMP & ZPF) 
      {
        scale_fill_viridis_c(
          option    = optn_viridis, 
          direction = -1,
          limits    = c(datamin, datamax), 
          labels    = function(breaks) {
            breaks[is.na(breaks)] <- "Absence de données"; breaks
          },
          na.value  = "transparent", 
          guide     = guide_colorbar(
            title     = "Nombre d'enjeux",
            draw.ulim = TRUE, 
            draw.llim = TRUE, 
            theme     = theme(
              legend.title = element_text(family = "Arial", size = 15),
              legend.text  = element_text(family = "Arial", size = 15),
              legend.key.height = unit(5, "cm")
            ),
            order = 2
          )
        )
      }
    } +
    
    # Vecteur des ZPF contour
    
    {
      if (AMP & ZPF) {
        
        geom_sf(
          data  = zpf_dissolved[[FAC]], 
          col   = "green",
          fill  = NA, 
          size  = 3
        )
      }
    } +
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    # Nombre d'enjeux par mailles : Hotspots hors des AMP et contours des ZPF
    #############################
  
  # Hotspots dans AMP
  {
    if (!AMP & !ZPF) new_scale_fill() 
  } +
    
    {
      if (!AMP & !ZPF) geom_stars(data  = datum["amp-in-zpf"], na.rm = F)
    } +
    
    {
      if (!AMP & !ZPF) {
        scale_fill_viridis_c(
          option    = optn_viridis, 
          direction = -1,
          alpha     = .5, 
          limits    = c(datamin, datamax), 
          na.value  = "transparent", 
          guide     = "none"
        ) 
      }
    } +
    
    # ZPF dans AMP
    {
      if (!AMP & !ZPF) new_scale_fill() 
    } +
    
    {
      if (!AMP & !ZPF) geom_stars(data  = datum["zpf-in"], na.rm = F)
    } +
    
    {
      if (!AMP & !ZPF) {
        scale_fill_viridis_c(
          option    = optn_viridis, 
          direction = -1,
          alpha     = .5, 
          limits    = c(datamin, datamax), 
          na.value  = "transparent", 
          guide     = "none"
        ) 
      }
    } +
    
    # Vecteur des AMP remplissage
    
    {
      if (!AMP & !ZPF) geom_sf(
        data  = amp[[FAC]], 
        fill  = "lightblue", 
        col   = "blue", 
        alpha = .5,
        size  = 3
      )
    } +
    
    # Vecteur des ZPF remplissage
    
    {
      if (!AMP & !ZPF) {
        
        geom_sf(
          data  = zpf_dissolved[[FAC]], 
          fill  = "lightgreen", 
          col   = "green", 
          alpha = .5,
          size  = 3
        )
      }
    } +
    
    # Hotspots AMP out
    
    {
      if (!AMP & !ZPF) new_scale_fill()
    } +
    
    {
      if (!AMP & !ZPF) geom_stars(data = datum["amp-out"], na.rm = F)
    } +
    
    {
      if (!AMP & !ZPF) {
        
        scale_fill_viridis_c(
          option    = optn_viridis, 
          direction = -1,
          limits    = c(datamin, datamax), 
          labels    = function(breaks) {
            breaks[is.na(breaks)] <- "Absence de données"; breaks
          },
          na.value  = "transparent", 
          guide     = guide_colorbar(
            title     = "Nombre d'enjeux",
            draw.ulim = TRUE, 
            draw.llim = TRUE, 
            theme     = theme(
              legend.title = element_text(family = "Arial", size = 15),
              legend.text  = element_text(family = "Arial", size = 15),
              legend.key.height = unit(5, "cm")
            ),
            order = 2
          )
        )
        
      }
    } +
    
    # Vecteur des AMP contour
    
    {
      if (!AMP & !ZPF) geom_sf(
        data  = amp[[FAC]], 
        col   = "blue", 
        fill  = NA,
        size  = 3
      )
    } +
    
    # Vecteur des ZPF contour
    
    {
      if (!AMP & !ZPF) {
        
        geom_sf(
          data  = zpf_dissolved[[FAC]], 
          col   = "green",
          fill  = NA, 
          size  = 3
        )
      }
    } +
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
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
}