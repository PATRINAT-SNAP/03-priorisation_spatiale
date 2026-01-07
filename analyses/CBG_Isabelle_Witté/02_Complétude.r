
##Lancer un package: 
library(data.table)
library(sf)
library(ROracle)
library(RPostgres)

source("/home/isabelle/Data/FonctionR/RemonteeEspece.r")
source("/home/isabelle/Data/FonctionR/ConvEncodage.r")
source("/home/isabelle/Data/FonctionR/ConexOracle.r")
source("/home/isabelle/Data/FonctionR/ConexPG.r")
source("/home/isabelle/Data/FonctionR/plotG.r")

conex<-ConexPG()
conexSIG<-ConexPG(dbname = "db_sig", host="db-sig-prod.patnat.mnhn.fr")
conexO<-Conex()

##Changement répertoire
PATH<-"/home/isabelle/CBG_on_demand"
setwd(PATH)

##Nom du projet en cours : 
proj <- "ALafitte"

################################################################################

##Paramètres 
anneeSup<-2000

################################################################################

##Liste espèces SCAP
load(paste0("ListeEsp_", proj, ".RData"))

load(paste0("INPN1_", proj, ".RData"))
load(paste0("INPN2_", proj, ".RData"))

TaxRef <- as.data.table(dbGetQuery(conex, "select * FROM ref_doe.tax_especes"))

################################################################################
##Couches SIG

Mailles<-st_read(dsn=conexSIG, query="select * FROM sig.metrop_10x10")
Depart<-st_read(dsn=conexSIG, query="select * FROM sig.metrop_departement")
MaiDep <- st_intersection(Mailles[,"cd_sig"], Depart[,c("cd_sig", "nom_site")])
MaiDep$pourcent <- as.double(st_area(MaiDep)/1000/1000)
Mailles <- Mailles[Mailles$cd_sig %in% MaiDep$cd_sig,]

##Centroid des mailles et matrice de voisinage
xy <- st_centroid(Mailles)
Dxy <- st_distance(xy, xy)
rownames(Dxy)<-Mailles$cd_sig; colnames(Dxy)<-Mailles$cd_sig
Dxy[lower.tri(Dxy)] <- 0
Dxy <- as.data.table(as.table(Dxy))
setnames(Dxy, c("cd_sig_1", "cd_sig_2", "dist"))
Dxy <- Dxy[dist < 15000 & dist >0]
save(Dxy, file=paste0("Dxy_", proj, ".RData"))
# load(paste0("Dxy_", proj, ".RData"))

################################################################################

##ABDSM

VALIDATION_ABDSM <- as.data.table(dbGetQuery(conexO, "select * FROM INPN.VALIDATION_ABDSM"))
ConvEncodage(VALIDATION_ABDSM)
VALIDATION_ABDSM[, CD_REF := TaxRef[match(VALIDATION_ABDSM$CD_NOM, cd_nom), cd_ref]]
VALIDATION_ABDSM[, RANG := TaxRef[cd_ref==cd_nom][match(VALIDATION_ABDSM$CD_REF, cd_ref), rang]]
VALIDATION_ABDSM <- cbind(VALIDATION_ABDSM, RemonteeEspece(VALIDATION_ABDSM$CD_REF, VALIDATION_ABDSM$RANG, TaxRef, gn_na=T)[["bdd"]])

# VALIDATION_ABDSM <- VALIDATION_ABDSM[(year(DATE_MODIF) >= anneeSup | year(DATE_VALIDATION) >= anneeSup) | is.na(DATE_MODIF)]

REPARTITION_ABDSM<-as.data.table(dbGetQuery(conexO, "select * FROM INPN.REPARTITION_ABDSM"))
ConvEncodage(REPARTITION_ABDSM)
REPARTITION_ABDSM[, CD_REF := TaxRef[match(REPARTITION_ABDSM$CD_NOM, cd_nom), cd_ref]]
REPARTITION_ABDSM[, RANG := TaxRef[cd_ref==cd_nom][match(REPARTITION_ABDSM$CD_REF, cd_ref), rang]]
REPARTITION_ABDSM <- cbind(REPARTITION_ABDSM, RemonteeEspece(REPARTITION_ABDSM$CD_REF, REPARTITION_ABDSM$RANG, TaxRef, gn_na=T)[["bdd"]])
REPARTITION_ABDSM<-REPARTITION_ABDSM[CD_SIG %in% unique(Depart$cd_sig)]

################################################################################
#Correction par espèce (retour expert)

##Phoca vitulina
REPARTITION_ABDSM[CD_NOM == 60811 & !CD_SIG %in% paste0("INSEED", c(29,22,80,62,59)), LIBELLE_STATUT_PRESENCE := "Non reproducteur"]

##Halichoerus grypus
REPARTITION_ABDSM[CD_NOM == 60776 & !CD_SIG %in% paste0("INSEED", c(35,50,14,80)), LIBELLE_STATUT_PRESENCE := "Non reproducteur"]

##Ovis gmelinii
REPARTITION_ABDSM[CD_NOM == 61110 & !CD_SIG %in% paste0("INSEED", c("2A","2B")), LIBELLE_STATUT_PRESENCE := "Non reproducteur"]

################################################################################
##Calcul des indices de complétude

##Liste des taxons SCAP
##Nombre de mailles
ListeEsp[, nb_mai := INPN2[, length(cd_sig_maille10x10), by=cd_ref_esp][match(ListeEsp$cd_ref_esp, cd_ref_esp), V1]]
           
##Nombre de données
ListeEsp[, nb_dat := INPN1[!duplicated(id_evenement), length(id_evenement), by=cd_ref_esp][match(ListeEsp$cd_ref_esp, cd_ref_esp), V1]]

ListeEsp[is.na(nb_dat), c("nb_mai", "nb_dat") := 0]

##Indicateurs de complétude d'aires de répartition
INPN2[, MaiABDSM := NA]
for(esp in unique(ListeEsp$cd_ref_esp)){
  
  ##Filtre des données pour les espèces avec un ABDSM, on retire les données hors des départements validés
  if(ListeEsp[cd_ref_esp %in% esp, unique(group2_inpn)]=="OiseauxNicheurs"){
    
    ListeEsp[cd_ref_esp %in% esp, ValideABDSM := T]
    
  }else{if(nrow(VALIDATION_ABDSM[cd_ref_esp %in% esp])>0){
    if("Validé" %in% VALIDATION_ABDSM[cd_ref_esp %in% esp, STATUT_VAL]){
      
      MaillesInfirmees<-unique(MaiDep[MaiDep$cd_sig %in% INPN2[cd_ref_esp==esp, cd_sig_maille10x10] & !MaiDep$cd_sig.1 %in% unique(REPARTITION_ABDSM[LIBELLE_STATUT_PRESENCE %in% c("Présence certaine","Présence probable") & cd_ref_esp==esp, CD_SIG]),]$cd_sig)
      
      DepManquant<-REPARTITION_ABDSM[LIBELLE_STATUT_PRESENCE %in% c("Présence certaine","Présence probable") & cd_ref_esp==esp & !CD_SIG %in% unique(MaiDep[MaiDep$cd_sig %in% INPN2[cd_ref_esp==esp, cd_sig_maille10x10],]$cd_sig.1), CD_SIG]
      
      ListeEsp[cd_ref_esp %in% esp, MaiInvABDSM := length(MaillesInfirmees)]
      ListeEsp[cd_ref_esp %in% esp, MqtABDSM := paste(DepManquant, collapse = "|")]
      
      if(length(MaillesInfirmees)==0 & length(DepManquant)==0){
        
        ListeEsp[cd_ref_esp %in% esp, ValideABDSM := T]
        
      }else{
        
        ListeEsp[cd_ref_esp %in% esp, ValideABDSM := F]
        INPN2[cd_ref_esp == esp, MaiABDSM := ifelse(cd_sig_maille10x10 %in% MaillesInfirmees, F, T)]
        
      }}
    
    }else{
        
        ListeEsp[cd_ref_esp %in% esp, ValideABDSM := NA]
        
      }}
  
  XY<-xy[xy$cd_sig %in% INPN2[cd_ref_esp %in% esp & (is.na(MaiABDSM) | MaiABDSM == T), cd_sig_maille10x10],]
  CxH<-st_convex_hull(st_union(XY))
  
  if(nrow(XY)==0){
    ##Compte des mailles dans l'enveloppe de l'espèce par quadrant
    Q0<-nrow(XY)
    ##Compte des mailles de présence dans l'enveloppe de l'espèce par quadrant
    Q<-nrow(XY)
    
    ##Voisinage: % du nombre de mailles voisines existantes occupées par l'espèce
    ListeEsp[cd_ref_esp %in% esp, Vois := nrow(XY)]
    
  }else{
    
    ##Compte des mailles dans l'enveloppe de l'espèce par quadrant
    Q0<-sum(lengths(st_intersects(Mailles, CxH)) > 0)
    ##Compte des mailles de présence dans l'enveloppe de l'espèce par quadrant
    Q<-nrow(XY)
    
    ##Voisinage: % du nombre de mailles voisines existantes occupées par l'espèce
    for(m in XY$cd_sig){
      
      XY[XY$cd_sig==m,"Vois"]<-round(nrow(Dxy[(cd_sig_1==m | cd_sig_2 == m) & (cd_sig_1 %in% INPN2[cd_ref_esp==esp][cd_sig_maille10x10 != m, cd_sig_maille10x10] | cd_sig_2 %in% INPN2[cd_ref_esp==esp & (is.na(MaiABDSM) | MaiABDSM == T) & cd_sig_maille10x10 != m, cd_sig_maille10x10]),]) / nrow(Dxy[cd_sig_1==m | cd_sig_2 == m,])*100,0)
    }
    ListeEsp[cd_ref_esp %in% esp, Vois := median(XY$Vois)]
    
  }
  ##% du nombre de mailles occupées par rapport au nombre de mailles dans l'enveloppe
  
  ListeEsp[cd_ref_esp %in% esp, Densite := ifelse(is.na(round(Q/Q0*100,0)), 0, round(Q/Q0*100,0))]
 
  remove(MaillesInfirmees, DepManquant, XY, CxH, Q0, Q) 
}
save(ListeEsp, file=paste0("ListeEsp_", proj, ".RData"))

# par(mfcol=c(2,4)); par(mar=c(4,4,3,1))
# hist(ListeEsp[!duplicated(cd_ref_esp),nb_mai])
# hist(ListeEsp[!duplicated(cd_ref_esp) & nb_mai<500,nb_mai])
# 
# hist(ListeEsp[!duplicated(cd_ref_esp),Densite])
# hist(ListeEsp[!duplicated(cd_ref_esp) & Densite<40,Densite])
# 
# hist(ListeEsp[!duplicated(cd_ref_esp),Vois])
# 
# plot(ListeEsp[!duplicated(cd_ref_esp), NB_MAI], ListeEsp[!duplicated(cd_ref_esp), Densite])
# abline(h=50)
# plot(sort(ListeEsp[!duplicated(cd_ref_esp), Vois]))
# abline(h=quantile(ListeEsp[!duplicated(cd_ref_esp), Vois]))

################################################################################
##Bloc d'espèces suffisamment prospectées

##Fonction décroissante seuil Voisinage 1/8*2/3*100 pourcentage de voisinage minimum pour une espèce qui n'aurait que 3 mailles (au lieu de 20)
Smin<-1/8*2/3*100 #10 #1/8*2*100 #
SeuilV<-ListeEsp[, nb_mai] * ((50-Smin) / (max(ListeEsp[, nb_mai], na.rm=T) - min(ListeEsp[, nb_mai], na.rm=T))) + Smin

################################################################################
##Filtre espèces bien prospectées

ListeEsp[, BienConnue := ifelse((nb_mai>=2 & (Densite>=50 | Vois>=SeuilV)) | (nb_mai > 0 & (fr_esp %in% c("E","S")) | group2_inpn %in% c("OiseauxNicheurs", "Reptiles", "Amphibiens")), T, F)]

##Corrections manuelles connaissance
#Groupes d'espèces à ne pas prendre en compte même si bien connue : Myriapodes, Plathelminhes, Fungi
##->Mal connues
ListeEsp[group2_inpn %in%  c("Myriapodes","Plathelminthes") | cd_ref_esp %in% TaxRef[regne =="Fungi", cd_ref], BienConnue := F]

################################################################################
##Nettoyage des bases en version de travail

INPN2_InvalidesABDSM <- INPN2[MaiABDSM == F]
INPN2 <- INPN2[is.na(MaiABDSM) | MaiABDSM == T]

save(INPN2, file=paste0("INPN2_", proj, ".RData"))
save(INPN2_InvalidesABDSM, file=paste0("INPN2_InvalidesABDSM_", proj, ".RData"))

ListeEsp_Totale <- ListeEsp
ListeEsp <- ListeEsp[!duplicated(cd_ref_esp) & cd_ref_esp %in% INPN2$cd_ref_esp]

save(ListeEsp, file=paste0("ListeEsp_", proj, ".RData"))
save(ListeEsp_Totale, file=paste0("ListeEsp_Totale_", proj, ".RData"))

################################################################################

