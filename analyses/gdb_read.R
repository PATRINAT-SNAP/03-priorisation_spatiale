e <- st_read(
  here("data", "raw-data", "valeurs_peche_cerema_gdb") |> 
    list.files(pattern = "gdb$", full.names = T)s
)
