
##Lancer un package: 
library(data.table)
library(ROracle)
library(RPostgres)

source("/home/isabelle/Data/FonctionR/RemonteeEspece.r")
source("/home/isabelle/Data/FonctionR/ConvEncodage.r")
source("/home/isabelle/Data/FonctionR/ConexOracle.r")
source("/home/isabelle/Data/FonctionR/ConexPG.r")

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
##Extraction INPN

tic<-Sys.time()
INPN<-as.data.table(dbGetQuery(conex, "
select ind.id_evenement, mai.cd_sig_maille10x10, ind.cd_nom, tax.cd_ref, tax.lb_nom_valide, tax.rang, tax.group2_inpn, ind.date_debut, ind.date_fin, ind.cd_precision_date, ind.id_jdd 
from diff_doe.diff_index ind
inner join diff_doe.diff_evenement_maille10x10 mai using(id_evenement)
inner join ref_doe.tax_especes tax using(cd_nom)
where ind.id_jdd in (select jdd.id_jdd from diff_mtd.jdd jdd where publication_inpn = 'TRUE')
and ind.id_ca in (select ca.id_ca from diff_mtd.ca ca where publication_inpn = 'TRUE')
and ind.date_debut is not null
and ind.date_fin is not null
and tax.fr in ('P','B','E','S','C','I','J')
and mai.cd_sig_maille10x10 in (select cd_sig from diff_doe.x_stations_departements xsd where xsd.cd_sig_x like '%INSEED%' and territoire in ('METROP'))
and (mai.pourcentage >= 80 or mai.rang=1)
"))
toc<-print(Sys.time()-tic)

################################################################################
##ANNEE_SUP

# summary(INPN$cd_precision_date)
# INPN[cd_precision_date==1, hist(year(date_fin) - year(date_debut))]

##Limitation Date
# nrow(INPN[year(date_fin) - year(date_debut) <= 5 & year(date_fin) >= anneeSup])
# nrow(INPN[year(date_debut) >= anneeSup])

INPN<-INPN[year(date_debut) >= anneeSup]

##______________________________________________________________________________
save(INPN, file=paste0("INPN_", proj, ".RData"))

################################################################################
##Ajout champs TaxRef

TaxRef <- as.data.table(dbGetQuery(conex, "select * FROM ref_doe.tax_especes"))

INPN[, cd_ref := TaxRef[match(INPN$cd_nom,cd_nom), cd_ref]]
INPN[, c("lb_nom_valide", "rang", "fr", "group2_inpn") := TaxRef[cd_ref==cd_nom][match(INPN$cd_ref, cd_ref),list(lb_nom_valide, rang, fr, group2_inpn)]]

################################################################################
##Restriction aux espèces et dégradation des niveaux inférieurs à l'espèce

RE<-RemonteeEspece(INPN$cd_ref, INPN$rang, TaxRef, gn_na=T); RE[2:3]
INPN[, names(RE[["bdd"]]) := RE[["bdd"]]]
INPN[is.na(rang_esp) | rang_esp=="GN", c("cd_ref_esp", "rang_esp") := list(cd_ref, TaxRef[match(INPN[is.na(rang_esp) | rang_esp=="GN", cd_ref], cd_ref), rang])]

save(INPN, file=paste0("INPN_", proj, ".RData"))
load(paste0("INPN_", proj, ".RData"))

################################################################################
##Liste d'espèces d'intérêt

##Liste espèces SCAP
SCAP<-fread("SCAP_V2.csv")
ListeEsp<- as.data.table(SCAP[, list(CD_NOM, SCAP, SCAP_NAT, DH_DO, CR_EN_VU, END, Znieff_NT, AvisExpert, End_NT_Znieff, CR_EN)])
setnames(ListeEsp, tolower(colnames(ListeEsp)))
remove(SCAP)
ListeEsp[, cd_ref := TaxRef[match(ListeEsp$cd_nom, cd_nom), cd_ref]]
ListeEsp[,c("lb_nom_valide", "rang","fr", "group2_inpn") := TaxRef[cd_ref==cd_nom][match(ListeEsp$cd_ref, cd_ref), list(lb_nom_valide, rang, fr, group2_inpn)]]

RE<-RemonteeEspece(ListeEsp$cd_ref, ListeEsp$rang, TaxRef, gn_na=T)
RE[2:3]
ListeEsp[, names(RE[["bdd"]]) := RemonteeEspece(ListeEsp$cd_ref, ListeEsp$rang, TaxRef, gn_na=T)[["bdd"]]]

##Vérification des absents
ListeEsp[!cd_ref_esp %in% INPN$cd_ref_esp, length(unique(cd_ref_esp)), by=group2_inpn]
ListeEsp <- ListeEsp[!is.na(cd_ref_esp)]

##Restriction aux espèces de la liste
INPN1<-INPN[!is.na(cd_ref_esp) & cd_ref_esp %in% ListeEsp$cd_ref_esp]
INPN1<-droplevels(INPN1)

##Identification des oiseaux nicheurs 

INPN1[group2_inpn == "Oiseaux" & id_jdd %in% c(2227, 2228), 
      group2_inpn := "OiseauxNicheurs"]

##Vérification des oiseaux absents des nicheurs
ListeEsp[!cd_ref_esp %in% INPN[!group2_inpn %in% "OiseauxNicheurs"]$cd_ref_esp & group2_inpn=="Oiseaux",]

INPN1 <- INPN1[!(cd_ref_esp %in% INPN1[group2_inpn == "OiseauxNicheurs", unique(cd_ref_esp)] & group2_inpn != "OiseauxNicheurs")]

save(INPN1, file=paste0("INPN1_", proj, ".RData"))

length(unique(INPN1$cd_ref_esp))

NbDat_JDD<-INPN1[, length(cd_ref_esp), by=id_jdd]
setnames(NbDat_JDD, "V1","NbData")
NbDat_JDD[, libelle := as.data.table(dbGetQuery(conex, "select * from diff_mtd.jdd jdd"))[match(NbDat_JDD$id_jdd, as.integer(id_jdd)), libelle]]
NbDat_JDD<-NbDat_JDD[order(NbData, decreasing=T)]
NbDat_JDD

################################################################################
##Dé-doublonnage

INPN2<-INPN1[!duplicated(INPN1[,list(cd_ref_esp, cd_sig_maille10x10)])]
INPN2<-droplevels(INPN2)

save(INPN2, file=paste0("INPN2_", proj, ".RData"))

ListeEsp[cd_ref_esp %in% INPN1[group2_inpn == "OiseauxNicheurs", unique(cd_ref_esp)], group2_inpn := "OiseauxNicheurs"]

save(ListeEsp, file=paste0("ListeEsp_", proj, ".RData"))

################################################################################
##Recherche anomalies

nrow(ListeEsp[!cd_ref_esp %in% INPN$cd_ref_esp])
#487 espèces manquantes dans l'INPN
nrow(ListeEsp[!cd_ref_esp %in% INPN1$cd_ref_esp])
#487 espèces manquantes dans INPN1
nrow(ListeEsp[!cd_ref_esp %in% INPN2$cd_ref_esp])
#487 espèces manquantes dans INPN2 (doublons de cd_ref remontés à l'espèce)

