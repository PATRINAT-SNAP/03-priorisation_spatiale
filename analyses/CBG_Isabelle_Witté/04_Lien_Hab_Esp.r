
##Lancer un package: 
library(data.table)
library(readxl) 
library(ROracle)
library(RPostgres)

source("/home/isabelle/Data/FonctionR/RemonteeEspece.r")
source("/home/isabelle/Data/FonctionR/ConvEncodage.r")
source("/home/isabelle/Data/FonctionR/ConexOracle.r")
source("/home/isabelle/Data/FonctionR/ConexPG.r")

conex<-ConexPG()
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

##Liste espèces
load(paste0("ListeEsp_", proj, ".RData"))

TaxRef <- as.data.table(dbGetQuery(conex, "select * FROM ref_doe.tax_especes"))

################################################################################

##Table de correspondance Eunis et milieux SCAP et mise en table
CRSP<-fread("/home/isabelle/SCAP/CRSP_EUNIS_MLX_V3.csv")

CRSP[MILIEUX_1=="", MILIEUX_1 := NA]
CRSP[MILIEUX_2=="", MILIEUX_2 := NA]
CRSP<-rbind(CRSP[, list(LB_CODE, LB_HAB_FR, MILIEUX_1)], 
            CRSP[, list(LB_CODE, LB_HAB_FR, MILIEUX_2)], 
            use.names=F)
CRSP<-table(CRSP$LB_CODE, CRSP$MILIEUX_1)
CRSP<-ifelse(CRSP>=1, T, F); 
CRSP<-data.table(LB_CODE=rownames(CRSP), CRSP)

################################################################################

##Table pour correspondance Eunis et milieux SCAP

# TYPO_EUNIS<-as.data.table(dbGetQuery(conexO, paste("
# select LB_CODE, LB_HAB_FR
# FROM HABITATS.TYPO_EUNIS_LV
# WHERE NIVEAU < 3
# ")))
# ConvEncodage(TYPO_EUNIS)
# 
# write.table(TYPO_EUNIS, "TYPO_EUNIS_NIV2.csv", row.names=F, fileEncoding="cp1252", sep=";")

################################################################################

##Extraction table HABREF_CORRESP_TAXON_LV

##Exploration schéma HABITAT
# aa<-dbListTables(conex, "HABITATS")
# aa<-aa[grep("LV",aa)]
# aa<-aa[grep("CRSP",aa)]
# aa<-aa[grep("EUNIS",aa)]
# aa[-grep("CRSP_EUNIS",aa)]

##Bases de lien espèces-Habitat

EspHab<-as.data.table(dbGetQuery(conexO, paste("
select eh.* , htr.CD_TYPO, htr.LB_HAB_FR, htr.CD_TABLE, te.LB_CODE
from HABITATS.HABREF_CORRESP_TAXON_LV eh
join (select hr.CD_HAB, hr.CD_TYPO, hr.LB_HAB_FR, tr.CD_TABLE 
      from HABITATS.HABREF_LV hr 
      JOIN HABITATS.TYPOREF_LV tr on hr.CD_TYPO = tr.CD_TYPO) htr 
  on eh.CD_HAB_ENTRE = htr.CD_HAB
join HABITATS.TYPO_EUNIS_LV te on eh.CD_HAB_ENTRE = te.CD_HAB
")))
ConvEncodage(EspHab)
EspHab[, cd_ref := TaxRef[match(EspHab$CD_NOM, cd_nom), cd_ref]]
EspHab[, rang := TaxRef[cd_ref==cd_nom][match(EspHab$cd_ref, cd_ref), rang]]
RE<-RemonteeEspece(EspHab$cd_ref, EspHab$rang, TaxRef, gn_na=T); RE[2:3]
EspHab[, names(RE[["bdd"]]) := RE[["bdd"]]]

EspHab[, LB_CODE_2 := tstrsplit(EspHab$LB_CODE, "\\.",keep=1)[[1]]]
EspHab[, sort(colnames(CRSP)[-1]) := CRSP[match(EspHab$LB_CODE_2, CRSP$LB_CODE), sort(colnames(CRSP)[-1]), with=F]]

EspHab<-EspHab[cd_ref_esp %in% ListeEsp$cd_ref_esp & CD_TYPO %in% c(7)]
EspHab<-EspHab[, c("cd_ref_esp", sort(colnames(CRSP)[-1])), with=F]

################################################################################
##Espèces sans lien espèce habitat

# EspSansLienEspHab<-ListeEsp[!duplicated(cd_ref_esp) & !cd_ref_esp %in% EspHab[CD_TYPO %in% c(7,22), cd_ref_esp]]
# write.table(EspSansLienEspHab, file="EspSansLienEspHab.csv", row.names=F, sep=";", fileEncoding = "cp1252")

################################################################################

##Fichier DHFF envoyé par Paul le 30 aout 2019

DHFF<-as.data.table(read_xlsx("/home/isabelle/SCAP/liens_milieux_esp_DO_DHFF.xlsx", sheet=1))
DHFF[milieu=="rocheux", milieu := "Rocheux"]

DHFF[, cd_ref := TaxRef[match(DHFF$CD_NOM, cd_nom), cd_ref]]
DHFF[, rang := TaxRef[cd_ref==cd_nom][match(DHFF$cd_ref, cd_ref), rang]]
RE<-RemonteeEspece(DHFF$cd_ref, DHFF$rang, TaxRef, gn_na=T); RE[2:3]
DHFF[, names(RE[["bdd"]]) := RE[["bdd"]]]

DHFF <- table(DHFF$cd_ref_esp, DHFF$milieu)
Ccd_ref_esp<-rownames(DHFF)
DHFF <- data.table(ifelse(DHFF > 0, T, F))
DHFF <- data.table(cd_ref_esp = Ccd_ref_esp, DHFF)
DHFF[, Urbain := F]
DHFF[, Autres := NULL]
DHFF<-DHFF[, c("cd_ref_esp", sort(colnames(CRSP)[-1])), with=F]

DHFF<-DHFF[cd_ref_esp %in% ListeEsp$cd_ref_esp]

################################################################################

##Bases des liens espèce-habitat pour la Flore (source Florian)

Flo1<-as.data.table(read_xlsx("/home/isabelle/SCAP/Relations_Flore_Habitats_Synthèse_résultats_bruts.xlsx", col_types = c("text", "text", "numeric", "numeric", "text", "text", "text", "text", "text", "numeric", "text", "text", "text", "text", "text", "text", "text"), sheet=1))
Flo2<-as.data.table(read_xlsx("/home/isabelle/SCAP/Espèces_Flore_pour_V_Boullet_VB.xlsx", sheet=1))

BaseHab_Flo<-rbind(Flo2[, list(CD_NOM, NOM_VALIDE, TYPE_RELATION, CD_EUNIS, HABITAT_EUNIS)], Flo1[, list(CD_NOM_TaxRefV11, NOM_VALIDE, TYPE_RELATION, CD_EUNIS, HABITAT_EUNIS)], use.names=F)

BaseHab_Flo[, LB_CODE_2 := tstrsplit(BaseHab_Flo$CD_EUNIS, "\\.")[[1]]]
BaseHab_Flo[, sort(colnames(CRSP)[-1]) := CRSP[match(BaseHab_Flo$LB_CODE_2, CRSP$LB_CODE), sort(colnames(CRSP)[-1]), with=F]]
BaseHab_Flo[, Autres := F]

BaseHab_Flo[, cd_ref := TaxRef[match(BaseHab_Flo$CD_NOM, cd_nom), cd_ref]]
BaseHab_Flo[, rang := TaxRef[cd_ref==cd_nom][match(BaseHab_Flo$cd_ref, cd_ref), rang]]
RE<-RemonteeEspece(BaseHab_Flo$cd_ref, BaseHab_Flo$rang, TaxRef, gn_na=T); RE[2:3]
BaseHab_Flo[, names(RE[["bdd"]]) := RE[["bdd"]]]

BaseHab_Flo <- BaseHab_Flo[cd_ref_esp %in% ListeEsp$cd_ref_esp]
BaseHab_Flo<-BaseHab_Flo[, c("cd_ref_esp", sort(colnames(CRSP)[-1])), with=F]

remove(Flo1, Flo2)

################################################################################

##Fichier Flore envoyé par Paul le 5 septembre 2019

Flore<-as.data.table(read_xls("/home/isabelle/SCAP/liste_flore_habitats_V2.xls", sheet=1))
for(Col in sort(colnames(CRSP)[-1])){
  Flore[, c(Col) := as.logical(Flore[, get(Col)])]
  Flore[is.na(get(Col)), c(Col) := F]
}
Flore[CD_REF %in% c(96443), c("Aquatiques", "Humides", "Forestiers") := list(T, F, F)]

Flore[, cd_ref := TaxRef[match(Flore$CD_NOM, cd_nom), cd_ref]]
Flore[, rang := TaxRef[cd_ref==cd_nom][match(Flore$cd_ref, cd_ref), rang]]
RE<-RemonteeEspece(Flore$cd_ref, Flore$rang, TaxRef, gn_na=T); RE[2:3]
Flore[, names(RE[["bdd"]]) := RE[["bdd"]]]

Flore <- Flore[cd_ref_esp %in% ListeEsp$cd_ref_esp]
Flore <- Flore[,c("cd_ref_esp", sort(colnames(CRSP)[-1])), with=F]

################################################################################

##Fichiers de retour des experts
DIR <- "/home/isabelle/SCAP/Retours_Experts"
RExp<-dir(DIR)

HabExp <- list()
for(rexp in RExp[grep("xls",RExp)]){
  HabExp[[rexp]]<-as.data.table(read_xls(paste0(DIR, "/",rexp), sheet=1))
  
  colnames(HabExp[[rexp]])[unlist(sapply(sort(colnames(CRSP)[-1]), function(x) grep(x, colnames(HabExp[[rexp]]))))] <- names(unlist(sapply(sort(colnames(CRSP)[-1]), function(x) grep(x, colnames(HabExp[[rexp]])))))
  HabExp[[rexp]][, sort(colnames(CRSP)[-1])[!sort(colnames(CRSP)[-1]) %in% names(unlist(sapply(sort(colnames(CRSP)[-1]), function(x) grep(x, colnames(HabExp[[rexp]])))))] := F]
  
  HabExp[[rexp]][, cd_ref := TaxRef[match(HabExp[[rexp]]$CD_NOM, cd_nom), cd_ref]]
  HabExp[[rexp]][, rang := TaxRef[cd_ref==cd_nom][match(HabExp[[rexp]]$cd_ref, cd_ref), rang]]
  RE<-RemonteeEspece(HabExp[[rexp]]$cd_ref, HabExp[[rexp]]$rang, TaxRef, gn_na=T)
  HabExp[[rexp]][, names(RE[["bdd"]]) := RE[["bdd"]]]
  
  HabExp[[rexp]] <- HabExp[[rexp]][cd_ref_esp %in% ListeEsp$cd_ref_esp]
  HabExp[[rexp]] <- HabExp[[rexp]][,c("cd_ref_esp", sort(sort(colnames(CRSP)[-1]))), with=F]
  }
HabExp<-do.call(rbind, HabExp)
HabExp[, sort(colnames(CRSP)[-1]) := as.data.table(lapply(HabExp[,-1, with=F], function(x) ifelse(x %in% c(TRUE, "oui", "X", "(x)") | !is.na(x), TRUE, FALSE)))]

##Compléments habitats
RExpC <- dir(paste0(DIR, "/Complement_Habitats_ESP"))

HabExpC<-list()
for(rexp in RExpC[grep("SSA",RExpC)]){
  HabExpC[[rexp]]<-as.data.table(read_xlsx(paste0(DIR, "/Complement_Habitats_ESP/", rexp), sheet=1))
  
  colnames(HabExpC[[rexp]])[unlist(sapply(sort(colnames(CRSP)[-1]), function(x) grep(x, colnames(HabExpC[[rexp]]))))] <- names(unlist(sapply(sort(colnames(CRSP)[-1]), function(x) grep(x, colnames(HabExpC[[rexp]])))))
  HabExpC[[rexp]][, sort(colnames(CRSP)[-1])[!sort(colnames(CRSP)[-1]) %in% names(unlist(sapply(sort(colnames(CRSP)[-1]), function(x) grep(x, colnames(HabExpC[[rexp]])))))] := F]
  
  HabExpC[[rexp]][, cd_ref := TaxRef[match(HabExpC[[rexp]]$CD_REF, cd_nom), cd_ref]]
  HabExpC[[rexp]][, rang := TaxRef[cd_ref==cd_nom][match(HabExpC[[rexp]]$cd_ref, cd_ref), rang]]
  RE<-RemonteeEspece(HabExpC[[rexp]]$cd_ref, HabExpC[[rexp]]$rang, TaxRef, gn_na=T)
  HabExpC[[rexp]][, names(RE[["bdd"]]) := RE[["bdd"]]]
 
  HabExpC[[rexp]] <- HabExpC[[rexp]][cd_ref_esp %in% ListeEsp$cd_ref_esp]
  HabExpC[[rexp]] <- HabExpC[[rexp]][,c("cd_ref_esp", sort(colnames(CRSP)[-1])), with=F]
  
}
HabExpC<-do.call(rbind, HabExpC)
sapply(HabExpC, unique)
HabExpC[, sort(colnames(CRSP)[-1]) := as.data.table(lapply(HabExpC[,-1, with=F], function(x) ifelse(x %in% c(TRUE, "oui", "X", "(x)") | !is.na(x), TRUE, FALSE)))]

##Application des habitats à la SCAP

LienEspHab <- rbind(EspHab, BaseHab_Flo, DHFF, Flore, HabExp, HabExpC)
LienEspHab <- data.table(cd_ref_esp = unique(ListeEsp$cd_ref_esp), do.call(rbind, lapply(unique(ListeEsp$cd_ref_esp), function(esp) colSums(LienEspHab[cd_ref_esp==esp, colnames(CRSP)[-1], with=F]))))
LienEspHab[, sort(colnames(CRSP)[-1]) := as.data.table(lapply(LienEspHab[,-1, with=F], function(x) ifelse(x > 0, TRUE, FALSE)))]

ListeEsp <- merge(ListeEsp, LienEspHab, by="cd_ref_esp")

##Complément Poissons et Bivalves
# sort(unique(ListeEsp$group2_inpn))
ListeEsp[group2_inpn %in% c("Poissons","Bivalves"), Aquatiques := T]

hab<-rowSums(ListeEsp[, sort(colnames(CRSP)[c(-1, -8)]), with=F])>0
ListeEsp[, Hab := hab]

ListeEsp[Hab==T, Nhabesp := sapply(1:ncol(t(ListeEsp[Hab==T, sort(colnames(CRSP)[c(-1, -8)]), with=F])), function(x) paste(rownames(t(ListeEsp[Hab==T, sort(colnames(CRSP)[c(-1, -8)]), with=F]))[t(ListeEsp[Hab==T, sort(colnames(CRSP)[c(-1, -8)]), with=F])[,x]], collapse = "_"))]

save(ListeEsp, file=paste0("ListeEsp_", proj, ".RData"))

