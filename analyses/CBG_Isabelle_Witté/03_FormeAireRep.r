
##Lancer un package: 
library(data.table)
library(sf)
library(vegan)                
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
load(paste0("INPN2_", proj, ".RData"))

################################################################################
##Couches SIG

Mailles<- st_read(dsn=conexSIG, query="select * FROM sig.metrop_10x10")
Region <- st_read(dsn=conexSIG, query="select * FROM sig.metrop_region")
Depart <- st_read(dsn=conexSIG, query="select * FROM sig.metrop_departement")
Depart[, c("cd_region", "nom_region")] <- st_drop_geometry(Region[unlist(st_intersects(st_centroid(Depart), Region)), c("cd_sig", "nom_site")])

################################################################################
##Cartes par espèces

CartesFrag<-list()
RespPatDep<-list()
RespPatReg<-list()

tic<-print(Sys.time())
for(esp in as.character(unique(ListeEsp$cd_ref_esp))){    
  
  ##Grande surface -> Petite surface
  ListeEsp[cd_ref_esp %in% esp, surf_km2 := nb_mai*100]
  
  ##______________________________________________________________________________
  ##Nombre et distribution des fragments
  
  ##Shape de l'espèce par maille
  shpEsp<-Mailles[Mailles$cd_sig %in% INPN2[cd_ref_esp == esp, cd_sig_maille10x10], "cd_sig"]
  
  ##Responsabilité patrimoniale
  EspDepReg<-st_intersection(shpEsp, Depart)
  SurfD <- tapply(st_area(EspDepReg), EspDepReg$cd_sig.1, sum)/1e6
  RespPatDep[[as.character(esp)]] <- as.data.table(st_drop_geometry(Depart))[, list(cd_sig, nom_site)][, surf := SurfD[match(Depart$cd_sig, names(SurfD))]]
  RespPatDep[[as.character(esp)]][, IR := surf/ListeEsp[cd_ref_esp %in% esp, unique(surf_km2)]*100]
  
  SurfR <- tapply(st_area(EspDepReg), EspDepReg$cd_region, sum)/1e6
  RespPatReg[[as.character(esp)]] <- as.data.table(st_drop_geometry(Region))[, list(cd_sig, nom_site)][, surf := SurfR[match(Region$cd_sig, names(SurfR))]]
  RespPatReg[[as.character(esp)]][, IR := surf/ListeEsp[cd_ref_esp %in% esp, unique(surf_km2)]*100]
  
  ##Polygones de chaque patch de population 
  Frag <- st_sf(st_cast(st_union(shpEsp), "POLYGON"))
  Frag$id_frag <- rownames(Frag)
  Frag$surf_frag <- as.double(st_area(Frag))/1e6
  Frag$peri_frag <- as.double(st_perimeter(Frag))/1e3
  
  if(nrow(Frag)==1){
    
    ListeEsp[cd_ref_esp %in% esp, nb_frag := 1]
    ListeEsp[cd_ref_esp %in% esp, surfmax_frag := surf_km2]
    ListeEsp[cd_ref_esp %in% esp, E := 0]
    ListeEsp[cd_ref_esp %in% esp, max_larg := as.double(max(st_distance(st_cast(st_cast(Frag, 'MULTIPOINT'), 'POINT'))))/1e3]
    ListeEsp[cd_ref_esp %in% esp, max_dist := 0]
    ListeEsp[cd_ref_esp %in% esp, med_dist := 0]
    
  }else{
    
    ##Description des fragments
    
    ListeEsp[cd_ref_esp %in% esp, nb_frag := nrow(Frag)]
    ListeEsp[cd_ref_esp %in% esp, surfmax_frag := max(Frag$surf_frag, na.rm=T)]
    ##Variabilité de taille entre fragments: E=0 : 1 gros fragment, E=1: plein de petits fragements
    ListeEsp[cd_ref_esp %in% esp, E := diversity(Frag$surf_frag)/log(nb_frag)]
    
    ##Distance entre fragments: Fragments proches -> Fragments éloignés
    
    DistFrag<-st_distance(Frag, Frag)
    rownames(DistFrag)<-Frag$id_frag; colnames(DistFrag)<-Frag$id_frag
    # DistFrag[lower.tri(DistFrag)] <- NA
    DistFrag <- as.data.table(as.table(DistFrag))
    setnames(DistFrag, c("id_frag_1", "id_frag_2", "dist"))
    DistFrag <- DistFrag[id_frag_1 != id_frag_2]
    
    ##Plus grande transversale de l'aire de répartition
    ListeEsp[cd_ref_esp %in% esp, max_larg := DistFrag[, max(dist)/1e3]]
    ##Plus grande distance minimale entre patchs
    ListeEsp[cd_ref_esp %in% esp, max_dist := DistFrag[, max(tapply(DistFrag$dist, DistFrag$id_frag_1, min)/1e3)]]
    ##Distance minimale moyenne entre patchs
    ListeEsp[cd_ref_esp %in% esp, med_dist := DistFrag[, median(tapply(DistFrag$dist, DistFrag$id_frag_1, min)/1e3)]]
    
    remove(DistFrag)
  }
  ##Attache des patchs aux mailles
  shpEsp$id_frag <- as.character(unlist(st_intersects(st_centroid(shpEsp), Frag)))
  shpEsp <- merge(shpEsp, st_drop_geometry(Frag), by="id_frag")
  
  INPN2[cd_ref_esp == esp, 
        c("id_frag","surf_frag", "peri_frag") := 
          st_drop_geometry(shpEsp)[match(INPN2[cd_ref_esp == esp, cd_sig_maille10x10], shpEsp$cd_sig), 
                                   c("id_frag","surf_frag", "peri_frag")]]
  
  remove(Frag, shpEsp, EspDepReg, SurfD, SurfR)
  ##______________________________________________________________________________
}
toc<-print(Sys.time()-tic)

##vérifier différences de seuils pour les 399 taxons impactés par les données invalidées

save(RespPatDep, file=paste0("RespPatDep_", proj, ".RData"))
save(RespPatReg, file=paste0("RespPatReg_", proj, ".RData"))
save(ListeEsp, file=paste0("ListeEsp_", proj, ".RData"))

################################################################################
##Catégorisation des indices de forme, seuils des catégories

ListeEsp[, Cl_Surf := cut(surf_km2, (sum(st_area(Depart))/1e6) * c(0,.01,.1,1), include.lowest=T, ordered_result=T)]

ListeEsp[, Cl_NbF := cut(nb_frag, (max(nb_frag) * c(0,.33,.66,1)), include.lowest=T, ordered_result=T)]

ListeEsp[, Cl_SFMx := cut(surfmax_frag, (max(surfmax_frag) * c(0,.33,.66,1)), include.lowest=T, ordered_result=T)]

ListeEsp[, Cl_E := cut(E, c(0,.5,1), include.lowest=T, ordered_result=T)]

ListeEsp[, Cl_MxDist := cut(max_dist, (max(max_dist) * c(0,.33,.66,1)), include.lowest=T, ordered_result=T)]

plot(ListeEsp[, list(surf_km2, nb_frag, surfmax_frag, E, max_dist)])
NbCat<-table(ListeEsp[,list(Cl_Surf, Cl_NbF)])

################################################################################
##Catégorie de sensibilité des espèces

Cat<-matrix(c(2,2,2,5,6,7,8,9,10),nrow=3, byrow=T, dimnames=list(rev(levels(ListeEsp$Cl_Surf)), levels(ListeEsp$Cl_NbF)))
IndexCat<-as.data.table(reshape2::melt(Cat))[order(Cat)]
setnames(IndexCat, c("Cl_Surf","Cl_NbF","Cat"))

##Seuils de suffisance des aires protégées
Xmin<-2; Xmax<-10; Ymin<-.02; Ymax<-1

a<-(Ymin-Ymax)/(Xmin-Xmax)
b<-Ymin-Xmin*a
IndexCat[,Seuil := a*IndexCat$Cat+b]

save(IndexCat, file=paste0("IndexCat_", proj, ".RData"))

################################################################################
##Ajout des seuils à la base SCAP

ListeEsp[, c("Cat", "Seuil") := IndexCat[match(paste(ListeEsp$Cl_Surf, ListeEsp$Cl_NbF), paste(Cl_Surf, Cl_NbF)), list(Cat, Seuil)]]

save(ListeEsp, file=paste0("ListeEsp_", proj, ".RData"))

