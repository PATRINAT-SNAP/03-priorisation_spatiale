# Zones de protection forte
###########################

reduc <- Reduce(
  intersect, 
  list(st_zm(zpf$MEMN), zpf$NAMO, zpf$SA) |> 
    lapply(names)
)

l <- list(st_zm(zpf$MEMN), zpf$NAMO, zpf$SA) |> 
  lapply(\(x) select(x, all_of(reduc)))

l <- l |> lapply(st_make_valid)
l <- do.call(rbind, l)
l <- st_make_valid(l)

zpf_dissolved <- list(
  ATL =  l |> st_union(), 
  MED = zpf$MED |> st_make_valid() |> st_union()
)