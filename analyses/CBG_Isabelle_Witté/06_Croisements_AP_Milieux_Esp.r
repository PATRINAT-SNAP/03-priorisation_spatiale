
##Lancer un package: 
library(data.table)
library(sf)
library(terra)
library(RPostgres)
library(doParallel)
library(snowfall)
library(exactextractr)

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

##Liste espèces
load(paste0("ListeEsp_", proj, ".RData"))

##Index AP
load("IndexAP.RData")

################################################################################
##Couches SIG

Mailles<- st_read(dsn=conexSIG, query="select * FROM sig.metrop_10x10")

##Distributions d'espèces
load(paste0("INPN2_", proj, ".RData"))

##Aire protégées
load("AP_Geom.RData")
APDT <- as.data.table(st_drop_geometry(AP_Geom))

################################################################################
##Masques d'habitats

Habs<-data.table(Aquatiques="MilieuxAqua.tif",
                 Forestiers="MilieuxFor.tif",
                 Feuillus="MilieuxForF.tif",
                 Resineux="MilieuxForR.tif",
                 Ripisylves="MilieuxRipi.tif",
                 Humides="MilieuxHum.tif",
                 Littoraux="MilieuxLit.tif",
                 Ouverts="MilieuxOuv.tif",
                 PLF="MilieuxPLF.tif",
                 Prairies="MilieuxPrai.tif",
                 Rocheux="MilieuxRoc.tif"
                 )
Hab <- lapply(names(Habs), function(x) rast(paste0("/home/isabelle/SCAP/Cartes_Habitats/", Habs[[x]])))
names(Hab) <- names(Habs)
# Hab <- lapply(Hab, project, "EPSG:2154")
# Hab[["all"]] <- merge(sprc(Hab))
NHab <- names(Hab)[names(Hab) %in% colnames(ListeEsp)]

dir.create("Milieux")
  
C_Hab<-ListeEsp[Hab==T, NHab, with=F]
C_Hab<-t(C_Hab[!duplicated(C_Hab)])
NHabX <- sapply(1:ncol(C_Hab), function(x) paste(rownames(C_Hab)[C_Hab[,x]], collapse = "_"))

which(paste0(NHabX, ".tif") %in% dir(paste0(PATH, "/Milieux/")))

lapply(1:length(NHabX), function(X) writeRaster(merge(sprc(Hab[rownames(C_Hab)[C_Hab[,X]]])),
                                                paste0("Milieux/", NHabX[X], ".tif"),
                                                overwrite=TRUE))

HabX <- lapply(NHabX, function(x) rast(paste0("Milieux/", x, ".tif")))
names(HabX) <- NHabX

# save(Hab, file = "Hab.RData")
# load("Hab.RData")

################################################################################
##Surface des AP par maille

SurfAPMai <- APDT[rowSums(!is.na(APDT[, IndexAP[lb_rgpt == "obj10_terr", abbr], with=F]))!=0,
                  sum(superficie_ha), 
                  by= cdsig_maille]

save(SurfAPMai, file="SurfAPMai.RData")

################################################################################
##Combinaisons de milieux par mailles

##Nombre de croisements: 6+15+20+15+6+1
##Cas existants dans la base espèce

SHXM <- function(X){
  SurfHabXMai <- data.table(cd_sig = Mailles$cd_sig, 
                            SurfHab = exact_extract(HabX[X][[1]],
                                                    Mailles, fun = 'sum')*0.01)
  SurfHabXMai <- SurfHabXMai[SurfHab != 0]
  return(SurfHabXMai)
}

tic<-print(Sys.time())
shxm <- lapply(NHabX, function(x) SHXM(x))
names(shxm) <- NHabX
toc<-print(Sys.time()-tic)

save(shxm, file=paste0("shxm_", proj, ".RData"))
load(paste0("shxm_", proj, ".RData"))

################################################################################
##Surface des Aires protégées par combinaisons d'habitats par maille

AP <- AP_Geom[rowSums(!is.na(APDT[, IndexAP[lb_rgpt == "obj10_terr", abbr], with=F]))!=0,]
AP <- aggregate(AP[,"superficie_ha"], list(cd_sig = AP$cdsig_maille), FUN=sum, simplify=F)

SHXAPM <- function(X){
  SurfHabXAPMai <- data.table(cd_sig = AP$cd_sig, 
                              SurfHabAP = exact_extract(HabX[X][[1]],
                                                        AP, fun = 'sum')*0.01)
  SurfHabXAPMai <- SurfHabXAPMai[SurfHabAP != 0]
  return(SurfHabXAPMai)
}

tic<-print(Sys.time())
shxapm <- lapply(1:length(NHabX), function(x) SHXAPM(x))
names(shxapm) <- NHabX
toc<-print(Sys.time()-tic)

save(shxapm, file=paste0("shxapm_", proj, ".RData"))
load(paste0("shxapm_", proj, ".RData"))

################################################################################
##Surface des Milieux naturels et AP par espèce par maille

for(esp in ListeEsp[Hab==T, as.character(unique(cd_ref_esp))]){
  INPN2[cd_ref_esp == esp, c("Nhabesp", "surfhab", "surfhabap") := list(
    unique(ListeEsp[cd_ref_esp == esp, Nhabesp]),
    shxm[[unique(ListeEsp[cd_ref_esp == esp, Nhabesp])]][match(INPN2[cd_ref_esp == esp, cd_sig_maille10x10], cd_sig), SurfHab],
    shxapm[[unique(ListeEsp[cd_ref_esp == esp, Nhabesp])]][match(INPN2[cd_ref_esp == esp, cd_sig_maille10x10], cd_sig), SurfHabAP]
    )]
}

##Correction pour intégrer les taxons sans habitat avec une surface utilisable par maille équivalente à celles de l'ensemble des milieux naturels
INPN2[, surfhab := ifelse(is.na(Nhabesp),
                          shxm[["Aquatiques_Forestiers_Humides_Littoraux_Ouverts_Rocheux"]][match(INPN2$cd_sig_maille10x10, cd_sig), SurfHab], 
                          surfhab)]

##Pour les taxons avec habitats, mais sans surface de l'habitat dans la maille, on attribue aux mailles de présence sans milieu la surface minimum du milieu observée dans l'ensemble des mailles
Minsurfhab <- INPN2[, min(surfhab, na.rm=T), by=Nhabesp]
INPN2[, surfhab := ifelse(is.na(surfhab), Minsurfhab[match(INPN2$Nhabesp, Nhabesp), V1], surfhab)]

save(INPN2, file=paste0("INPN2_", proj, ".RData"))

