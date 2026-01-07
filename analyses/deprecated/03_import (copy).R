# Liste des enjeux par Laure André
# Modifications : R Project "especes_mobiles" script "09_bilan_enjeux.R"
enjeux <- here("data", "raw-data", "bilan_enjeux") |> 
  list.files(full.names = T) |> 
  lapply(read.csv)
names(enjeux[[1]])[1] <- "façade" 
enjeux <- enjeux |> lapply(\(x) split(x, f = x$façade))
names(enjeux) <- c("mobiles_02", "habitat", "mobiles_01", "sessile")
enjeux <- enjeux[sort(names(enjeux))]

# Carroyages de travail ---- 
# issus des couches de Laure André
carroyage <- here("data", "raw-data", "shp", "carroyage_travail") %>%
  list.files(pattern = "tif", full.names = T) %>% 
  lapply(rast)
names(carroyage) <- c("ATL", "MED")

carroyage_3nm <- here(
  "data", "raw-data", "shp", "grille_carpediem_3m_cropped"
) %>%
  list.files(pattern = "tif", full.names = T) %>% 
  lapply(rast)
names(carroyage_3nm) <- c("ATL", "MED")

# Espaces maritimes modifiés ----
# sources : https://sextant.ifremer.fr/Donnees/Catalogue#/metadata/98c241ce-ac23-4fd1-9b35-698b708c6e4d
# Modifications : R Project "especes_mobiles" script "espaces_maritimes.R"
em <- here("data", "raw-data", "shp", "espaces_maritimes") %>% 
  list.files(pattern = ".+qgis\\.shp", full.names = T) %>%
  lapply(st_read)
names(em) <- c("ATL", "MED")

# Référentiel taxonomique
taxref <- here("data", "raw-data", "TAXREF_v17_2024", "TAXREFv17.txt") %>% 
  fread() %>% 
  select(LB_NOM, CD_NOM, CD_REF, CLASSE) %>% 
  filter(!duplicated(.))

# Valeurs p

# Couches d'enjeux ----
# Espèces mobiles ----
# Couches compilées ----
p <- here("data", "raw-data", "couches_enjeux")

couches_enjeux <- Sapply(
  list.files(p),
  \(ENJ) {
    
    # ENJ <- "habitats_3nm"
    
    Sapply(
      list.files(here(p, ENJ)), 
      \(FAC) {
        
        # FAC <- "ATL"
        
        Sapply(
          list.files(here(p, ENJ, FAC)), 
          \(CAT) {
            
            # CAT <- "OSPAR"
            
            ll <- here(p, ENJ, FAC, CAT) |> 
              list.files(pattern = "tif$", full.names = T)
            
            Reduce(c, lapply(ll, rast))
            
          })
      })
  })

ce <- list_transpose(couches_enjeux)

binomial_mob <- Sapply(
  names(mobiles), 
  \(FAC) {
    Sapply(
      names(mobiles[[FAC]]), 
      \(CLA) {
        names(mobiles[[FAC]][[CLA]])
      }
    )
  }
)

sessiles <- Sapply(
  c("ATL", "MED"),
  \(FAC) {
    
    classes <- here(p, "sessiles_3nm", FAC) |> 
      list.files()
    classes <- classes[-grep("\\.", classes)]
    
    Sapply(
      classes,
      \(cla) {
        
        # cla <- "Anthozoa"
        rout <- here(p, "sessiles_3nm", FAC, cla) |> 
          list.files(full.names = T) |> 
          lapply(rast)
        Reduce(c, rout)
        
      })
  })

binomial_ses <- Sapply(
  names(sessiles), 
  \(FAC) {
    Sapply(
      names(sessiles[[FAC]]), 
      \(CLA) {
        names(sessiles[[FAC]][[CLA]])
      }
    )
  }
)

sessiles <- Sapply(
  sessiles, 
  \(fac) {
    Sapply(
      fac,
      \(cla) {
        y <- binnom(names(cla))
        u <- names(cla)[duplicated(y)] |> 
          str_split(" ") |> 
          unlist()
        g <- u[[1]] |> substr(1, 3)
        e <- u[[2]] |> substr(1, 2) |> 
          paste0(u[[2]] |> substr(4, 4))
        y[duplicated(y)] <- paste0(g, e) 
        names(cla) <- y
        return(cla)
      })
  })

bn_ses <- Sapply(
  names(sessiles), 
  \(FAC) {
    Sapply(
      names(sessiles[[FAC]]), 
      \(CLA) {
        names(sessiles[[FAC]][[CLA]])
      }
    )
  }
)

cou <- list(mobiles = mobiles, sessiles = sessiles)
cou <- transpose(cou)

# Table taxonomie
tax_ses <- tibble(
  enjeu  = "sessile", 
  facade = Reduce(
    c, 
    Mapply(\(x, y) rep(y, sum(lengths(x))), binomial_ses, names(binomial_ses))
  ),
  classe = Reduce(
    c, 
    Sapply(
      binomial_ses, 
      \(x) {
        Reduce(
          c, 
          Mapply(\(y, z) rep(y, z), names(x), lengths(x))
        )
      }
    )
  ),
  LB = Reduce(c, Sapply(binomial_ses, \(x) Reduce(c, x))),
  CD = Reduce(c, Sapply(bn_ses, \(x) Reduce(c, x)))
)

tax_mob <- tibble(
  enjeu  = "mobile", 
  facade = Reduce(
    c, 
    Mapply(\(x, y) rep(y, sum(lengths(x))), binomial_mob, names(binomial_mob))
  ),
  classe = Reduce(
    c, 
    Sapply(
      binomial_mob, 
      \(x) {
        Reduce(
          c, 
          Mapply(\(y, z) rep(y, z), names(x), lengths(x))
        )
      }
    )
  ),
  CD = Reduce(c, Sapply(binomial_mob, \(x) Reduce(c, x)))
)
tax_mob <- tax_mob |> 
  left_join(enjeux$mobiles_02 |> select(CD = nom_code, LB = nom_binomial)) |> 
  select(all_of(names(tax_ses)))

tax <- do.call(rbind, list(tax_mob, tax_ses))

# Couches enjeux 15 janvier 2024
couches_enjeux <- Sapply(
  here("data", "raw-data", "couches_enjeux") |> list.files(full.names = T),
  readRDS
)