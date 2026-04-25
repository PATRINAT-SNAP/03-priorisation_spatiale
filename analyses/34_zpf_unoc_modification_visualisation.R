numero <- 34

# Modification et visualisation des couches ZPF issues de l'UNOC 2025
p <- here("data", "raw-data", "shp", "unoc_zpf_small")

# ZPF Études
zpf_etude <- here(p, "perimetre_etude_zpf", "2024_07_22_LMED___ZPF") |> 
  list.files(full.names = T) |>
  Sapply(st_read)
names(zpf_etude) <- here(p, "perimetre_etude_zpf", "2024_07_22_LMED___ZPF") |> 
  list.files() 
names(zpf_etude) <- gsub(".gpkg", "", names(zpf_etude))
zpf_etude <- Sapply(
  zpf_etude,
  \(x) {
    
    names(x) <- tolower(names(x))
    return(x)
    
  }
)
n <- Reduce(intersect, lapply(zpf_etude, names))
zpf_etude <- do.call(rbind, Sapply(zpf_etude, \(x) x[, n]))
zpf_etude <- zpf_etude |> 
  st_make_valid() |> 
  summarise()
zpf_etude <- list(
  ATL = st_intersection(zpf_etude, em_2154$ATL), 
  MED = st_intersection(zpf_etude, em_2154$MED)
) 

# ggplot() + 
#   geom_sf(data = zpf_etude$ATL, fill = "red") + 
#   geom_sf(data = zpf_etude$MED, fill = "blue")

# ZPF Reconnues
zpf_recon <- Sapply(
  here(p, "zpf_reconnues_encours") |> list.files(), 
  \(lvl) {
    
    lvl2_list <- here(p, "zpf_reconnues_encours", lvl) |> 
      list.files( pattern = "gpkg|shp$")
    
    out <- Sapply(
      lvl2_list, 
      \(lvl2) here(p, "zpf_reconnues_encours", lvl, lvl2) |> st_read()
    )
    
    names(out) <- gsub(".gpkg$|.shp$", "", lvl2_list)
    
    return(out)
    
  }
)

zpf_recon <- Sapply(
  zpf_recon,
  \(x) {
    
    names(x) <- tolower(names(x))
    return(x)
    
  }
)

zpf_recon <- Sapply(
  zpf_recon,
  \(x) {
    vp <- Reduce(intersect, sapply(x, names))
    do.call(rbind, Sapply(x, select, all_of(vp))) |> 
      st_make_valid()
  }
)

# ggplot() + 
#   geom_sf(data = zpf_recon$`2024_07_22_LMED___ZPF`, fill = "pink") +
#   geom_sf(data = zpf_recon$`2025_02_07_INPN___APB`, fill = "blue") +
#   geom_sf(data = zpf_recon$`2025_05_13_OFB___AMP`, fill = "green") +
#   geom_sf(data = zpf_recon$`2025_05_14_OFB___ZONES_RECONNUES_ZPF`, fill = "red") +
#   geom_sf(data = zpf_recon$`2025_06_02_NUM___PNN_MARIN`, fill = "purple") +
#   geom_sf(data = zpf_recon$`2025_07_17_NUM___ZPI_ZNI`, fill = "yellow")

zpf_recon <- do.call(
  rbind, 
  Sapply(
    zpf_recon, 
    \(x) {
      x_proj <- st_transform(x, 3857)
      st_sf(i = 1:nrow(x_proj), st_geometry(x_proj))
    }
  )
)

zpf_recon <- zpf_recon |> 
  st_make_valid() |> 
  summarise()
zpf_recon <- list(
  ATL = st_intersection(zpf_recon, em_3857$ATL), 
  MED = st_intersection(zpf_recon, em_3857$MED)
) 

# ggplot() + 
#   geom_sf(data = zpf_recon$ATL, fill = "yellow") +
#   geom_sf(data = zpf_recon$MED, fill = "red")

# ZPF horizon
zpf_horiz <- Sapply(
  here(p, "unoc_horizon_2026") |> list.files(), 
  \(lvl) {
    
    lvl2_list <- here(p, "unoc_horizon_2026", lvl) |> 
      list.files( pattern = "gpkg|shp$")
    
    out <- Sapply(
      lvl2_list, 
      \(lvl2) here(p, "unoc_horizon_2026", lvl, lvl2) |> st_read()
    )
    
    names(out) <- gsub(".gpkg$|.shp$", "", lvl2_list)
    
    return(out)
    
  }
)

zpf_horiz <- Sapply(
  zpf_horiz,
  \(x) {
    
    names(x) <- tolower(names(x))
    return(x)
    
  }
)

zpf_horiz <- Sapply(
  zpf_horiz,
  \(x) {
    x_proj <- Sapply(x, st_transform, 2154)
    vp <- Reduce(intersect, sapply(x_proj, names))
    do.call(rbind, Sapply(x_proj, select, all_of(vp))) |> 
      st_make_valid()
  }
)

zpf_horiz <- do.call(
  rbind, 
  Sapply(
    zpf_horiz, 
    \(x) {
      st_sf(i = 1:nrow(x), st_geometry(x))
    }
  )
)

zpf_horiz <- zpf_horiz |> 
  st_make_valid() |> 
  summarise()
zpf_horiz <- list(
  ATL = st_intersection(zpf_horiz, em_2154$ATL), 
  MED = st_intersection(zpf_horiz, em_2154$MED)
)

# ggplot() +
#   geom_sf(data = zpf_horiz$ATL, fill = "yellow") +
#   geom_sf(data = zpf_horiz$MED, fill = "red")

zpf <- list(
  RECONNUE = zpf_recon, 
  ETUDE    = zpf_etude, 
  HORIZON  = zpf_horiz
) |> purrr::transpose()

# Modification des collections de géometries en multipolygones
zpf$ATL$RECONNUE <- zpf$ATL$RECONNUE |> 
  st_collection_extract() |> 
  st_cast("MULTIPOLYGON") |> 
  summarise()
zpf$ATL$ETUDE <- zpf$ATL$ETUDE |> 
  st_collection_extract() |> 
  st_cast("MULTIPOLYGON") |> 
  summarise()

zpf$MED$RECONNUE <- zpf$MED$RECONNUE |> 
  st_collection_extract() |> 
  st_cast("MULTIPOLYGON") |> 
  summarise()
zpf$MED$HORIZON <- zpf$MED$HORIZON |> 
  st_collection_extract() |> 
  st_cast("MULTIPOLYGON") |> 
  summarise()

saveRDS(
  zpf, 
  file = here(
    "data", "raw-data", "shp", 
    tfn(numero, "zpf", "unoc", "dissolved", ext = "rds")
  )
)

# Visualisation ----
####################

# FAC <- "ATL"
FAC <- "MED"

# prj <- "wgs84"
prj <- "lam93"

source(here("analyses", "11_import_visualisation.R"))

zpf_plot <- ggplot() +
  
  # Zones maritimes
  #################

geom_sf(
  data = em_prj[[prj]], # zee[[FAC]] avant
  aes(col = factor(FID)),
  fill = "lightblue",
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
      order = 3
      # override.aes = element_rect(fill = "white", color = "black")
    )
  ) +
  
  
  # ZPF Étudiées ----
new_scale_color() + 
  geom_sf(
    data       = zpf[[FAC]]$ETUDE, 
    aes(fill   = "beige"), 
    col        = "black"
  ) +
  scale_fill_manual(
    values   = "beige", 
    labels   = "Réseau de ZPF Étudiées", 
    guide    = guide_legend(
      title  = NULL,
      theme  = theme(
        text = element_text(family = "Arial", size = font_size)
      )
    )
  ) + 
  # ZPF Horizon UNOC ----
new_scale_fill() + 
  geom_sf(
    data       = zpf[[FAC]]$HORIZON, 
    aes(fill   = "lightgreen"), 
    col        = "black"
  ) +
  scale_fill_manual(
    values   = "lightgreen", 
    labels   = "Réseau de ZPF Horizon UNOC 2026", 
    guide    = guide_legend(
      title  = NULL,
      theme  = theme(
        text = element_text(family = "Arial", size = font_size)
      )
    )
  ) +
  # ZPF Reconnues ----
new_scale_fill() + 
  geom_sf(
    data       = zpf[[FAC]]$RECONNUE, 
    aes(fill   = "darkgreen"), 
    col        = NA
  ) +
  scale_fill_manual(
    values   = "darkgreen", 
    labels   = "Réseau de ZPF existantes", 
    guide    = guide_legend(
      title  = NULL,
      theme  = theme(
        text = element_text(family = "Arial", size = font_size)
      )
    )
  ) +
  
  # Continents
  ############

geom_sf(data = facades_sf[[FAC]], col = NA, fill = "grey") +
  geom_sf(data = cm_prj[[prj]], col = NA, fill = "grey") +
  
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

file_name <- here("figures", tfn("zee", "zpf", tolower(FAC), ext = "png"))

ggexport(
  zpf_plot,
  filename = file_name,
  width    = 2700,
  height   = ifelse(FAC == "ATL", 2000, 1500),
  res      = 150
)