p <- "/home/borea/Documents/2024-CDD_SNAP/R/03-priorisation_spatiale/data/derived-data/2026-05-05_marxan/ATL/zone-zee_cost-na_targ-var0.5_prop-5p100_reps-100_proj-lam93/cooccurrence/atl_cooccurrence_zone-zee_cost-na_targ-var0.5_prop-5p100_reps-100_proj-lam93.tif"
ra <- rast(p)
values(ra, na.rm = T) |> table()
cat("ATL")
(1829+54)/(1829+54+20482)

p <- "/home/borea/Documents/2024-CDD_SNAP/R/03-priorisation_spatiale/data/derived-data/2026-05-05_marxan/MED/zone-zee_cost-na_targ-var0.5_prop-5p100_reps-100_proj-lam93/cooccurrence/med_cooccurrence_zone-zee_cost-na_targ-var0.5_prop-5p100_reps-100_proj-lam93.tif"
rm <- rast(p)
values(rm, na.rm = T) |> table()
cat("MED")
(2251+71)/(2251+71+32753)
