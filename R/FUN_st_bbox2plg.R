st_bbox2plg <- function(x) {
  bb <- st_bbox(x)
  plg_list <- list(
    matrix(
      c(
        bb[["xmin"]], bb[["ymin"]],
        bb[["xmin"]], bb[["ymax"]],
        bb[["xmax"]], bb[["ymax"]],
        bb[["xmax"]], bb[["ymin"]],
        bb[["xmin"]], bb[["ymin"]]
      ),
      ncol = 2, 
      byrow = T
    )
  )
  plg <- st_polygon(plg_list) |> 
    st_sfc(crs = st_crs(x)) |> 
    st_as_sf()
  
  return(plg)
}