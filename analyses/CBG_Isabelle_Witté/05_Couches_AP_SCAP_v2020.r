
##Lancer un package: 
library(data.table)
library(sf)
library(RPostgres)

source("/home/isabelle/Data/FonctionR/ConvEncodage.r")
source("/home/isabelle/Data/FonctionR/ConexPG.r")
source("/home/isabelle/Data/FonctionR/plotG.r")

conexSIG<-ConexPG(dbname = "db_sig", host="db-sig-prod.patnat.mnhn.fr")

##Changement répertoire
PATH<-"/home/isabelle/CBG_on_demand"
setwd(PATH)

##Nom du projet en cours : 
proj <- "ALafitte"

################################################################################

##Paramètres 
anneeSup<-2000

################################################################################

##Index des outils de protection

# IndexType<-as.data.table(dbGetQuery(conexSIG, "select * from  espace_gest.ref_designation"))
# save(IndexType, file="IndexType.RData")
# load("IndexType.RData")

##Index titres champs

IndexAP<-as.data.table(dbGetQuery(conexSIG, "
select ide.*, 
typ.type,
CASE
  WHEN typ.type LIKE '%directive européenne%'
  THEN true
  ELSE false
END AS natura_2000,
CASE
  WHEN typ.cd_sinp LIKE '%ZNIEFF%'
  THEN true
  ELSE false
END AS znieff,
CASE
  WHEN snap30_terr = 'true'
  THEN true
  ELSE false
END AS obj30_terr,
CASE
  WHEN typ.snap30_mer = 'true'
  THEN true
  ELSE false
END AS obj30_mer,
CASE
  WHEN typ.pf_terrestre = 'true'
  THEN true
  ELSE false
END AS obj10_terr,
false AS obj10_mer
FROM indicateur_en.chiffres_espaces_en ide
LEFT JOIN espace_gest.ref_designation typ using(cd_mpro)
"))
# IndexAP<-rbind(IndexAP, data.table(cd_mpro="00", lb_mpro="Objectif 10% marin", cd_en="PFM", type = NA, natura_2000 = F, znieff = F, obj30_terr = F, obj30_mer = T, obj10_terr = F, obj10_mer = T))

##Mise en forme avec les désignations et regroupements
IndexAP <- melt(IndexAP, id.vars = c("cd_mpro", "lb_mpro", "cd_en", "type"), variable.name = "lb_rgpt", value.name = "rgpt", na.rm = T)
IndexAP<-rbind(IndexAP[rgpt == T, list(cd_mpro, cd_en, lb_rgpt, lb_mpro)],
               IndexAP[!duplicated(IndexAP$lb_mpro), list(cd_mpro, cd_en, lb_mpro, lb_mpro)], 
               use.names = F)

################################################################################

##Chargement de la matrice de croisements des aires protégées (Source Guillaume Grech)

tic<-Sys.time()
AP_Geom <- st_read(dsn=conexSIG, query="
select *
FROM indicateur_en.union_espaces_202403 ue
WHERE ue.territoire = 'METROP'
")
AP_Geom <- st_transform(AP_Geom, 2154)
colNoMetrop <- names(colSums(!is.na(AP_Geom))[colSums(!is.na(AP_Geom))==0])
AP_Geom <- AP_Geom[, colSums(!is.na(AP_Geom))!=0]
toc<-print(Sys.time()-tic)

##Recollement des noms de colonnes de la matrice
IndexAP[, abbr := colnames(AP_Geom)[grep("cdsig", colnames(AP_Geom))][
  match(IndexAP$cd_en, 
        toupper(tstrsplit(colnames(AP_Geom)[grep("cdsig", colnames(AP_Geom))], "cdsig_")[[2]]))]]

##Vérif
IndexAP[!duplicated(cd_en) & !is.na(abbr), list(cd_en, abbr)]
IndexAP[!duplicated(cd_en) & 
          is.na(abbr) & 
          !cd_en %in% toupper(tstrsplit(colNoMetrop[grep("cdsig", colNoMetrop)], "cdsig_")[[2]]), 
        cd_en]
colnames(AP_Geom)[grep("cdsig", colnames(AP_Geom))][!colnames(AP_Geom)[grep("cdsig", colnames(AP_Geom))] %in% c(IndexAP$abbr, colNoMetrop)]

##Corrections
IndexAP[cd_en == "Z1", abbr := "cdsig_znieff1"]
IndexAP[cd_en == "Z2", abbr := "cdsig_znieff2"]
IndexAP[cd_en == "Z1M", abbr := "cdsig_znieff1_mer"]
IndexAP[cd_en == "Z2M", abbr := "cdsig_znieff2_mer"]
IndexAP[cd_en == "RNCF", abbr := "cdsig_rncfs"]
IndexAP[cd_en == "ASPI", abbr := "cdsig_aspim"]
IndexAP[cd_en == "BIO1", abbr := "cdsig_bios_centr"]
IndexAP[cd_en == "BIO2", abbr := "cdsig_bios_tamp"]
IndexAP[cd_en == "BIO3", abbr := "cdsig_bios_trans"]
IndexAP[cd_en == "RAMS", abbr := "cdsig_ramsar"]
IndexAP[cd_en == "OSPA", abbr := "cdsig_ospar"]
IndexAP[cd_en == "GEOP", abbr := "cdsig_geoparc"]
IndexAP[cd_en == "PPRN", abbr := "cdsig_pprnn"]
IndexAP[cd_en == "PRNR", abbr := "cdsig_pprnr"]

IndexAP[!duplicated(cd_en) & 
          is.na(abbr) & 
          !cd_en %in% toupper(tstrsplit(colNoMetrop[grep("cdsig", colNoMetrop)], "cdsig_")[[2]]), 
        cd_en]

IndexAP <- IndexAP[!is.na(abbr)]

save(AP_Geom, file="AP_Geom.RData")
save(IndexAP, file="IndexAP.RData")

################################################################################




