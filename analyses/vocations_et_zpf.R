# Suppression des géometries Z ----
zpf <- Sapply(zpf, st_zm, drop = T)

# x11()
# ggplot() +
#   geom_sf(data = zpf$MED) +
#   geom_sf(data = zpf$MEMN, fill = "blue") +
#   geom_sf(data = zpf$NAMO, fill = "red") +
#   geom_sf(data = zpf$SA, fill = "green")

# Dissolution des géométries ----
zpf <- Sapply(zpf, \(x) x |> st_make_valid() |> summarise())

x11()
ggplot() +
  geom_sf(data = vocations$MEMN, fill = NA) + 
  geom_sf(data = vocations$NAMO, fill = NA) + 
  geom_sf(data = vocations$SA, fill = NA) + 
  geom_sf(data = vocations$MED, fill = NA) + 
  geom_sf(data = amp$ATL, fill = "lightblue", col = NA) +
  geom_sf(data = amp$MED, fill = "lightblue", col = NA) +
  geom_sf(data = zpf$MED, fill = "orange") +
  geom_sf(data = zpf$MEMN, fill = "blue") +
  geom_sf(data = zpf$NAMO, fill = "red") +
  geom_sf(data = zpf$SA, fill = "green")
