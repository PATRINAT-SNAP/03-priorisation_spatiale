sf <- zpf$MED |> st_zm()

View(sf)

x11()
ggplot() + 
  geom_sf(data = sf)

class(zpf$MED)

sr <- couches_enjeux$mobiles_3nm$ATL$reptilia$`Dermochelys coriacea`
class(sr)

plot(sr_sum)
sr_agg <- terra::aggregate(sr_sum)
plot(sr_agg)

dercor <- sr
phopho <- ce$ATL$mobiles$mammalia$`Phocoena phocoena`
sra <- c(dercor, phopho)

src <- resample(sra, sr_agg, method = "near")
srb <- c(sra, sr_agg)
srb <- c(src, sr_agg)
x11()

hm <- hotspots_enj$ATL$mobiles
sf <- zpf$NAMO |> st_zm()
sv <- vect(sf)
ggplot() + geom_sf(data = sf)

hm_2154 <- project(hm, "epsg:2154")
mm <- mask(hm_2154, sv)
mm