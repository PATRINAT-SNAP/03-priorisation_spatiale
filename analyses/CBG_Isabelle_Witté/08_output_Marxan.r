
##Lancer un package: 
library(data.table)
library(terra)
library(RPostgres)
library(sf)

source("/home/isabelle/Data/FonctionR/ConexPG.r")
# source("/home/isabelle/Data/FonctionR/plotG.r")

conexSIG<-ConexPG(dbname = "db_sig", host="db-sig-prod.patnat.mnhn.fr")

##Changement répertoire
PATH<-"/home/isabelle/CBG_on_demand"
setwd(PATH)

##Nom du projet en cours : 
proj <- "ALafitte"

################################################################################
##Couches SIG

Mailles<- st_read(dsn=conexSIG, query="select * FROM sig.metrop_10x10")
Depart <- st_read(dsn=conexSIG, query="select * FROM sig.metrop_departement")

################################################################################
################################################################################

marxan_output <- function(Proj, 
                          SHP, 
                          id_shp, 
                          Colgrad = c("skyblue","purple","red"),
                          Mlx_layer = "~/CBG_on_demand/Milieux/Forestiers_Ouverts_Aquatiques_Humides_Littoraux_Rocheux", 
                          layer_fond){
  
  require(data.table)
  require(sf)
  require(terra)
  
  ##Directories  
  path <- paste0(getwd(), "/Marxan", ifelse(!missing(Proj), paste0("_", Proj), "") )
  
  path_fig <- paste0(path, "/Figures")
  dir.create(path_fig)
  
  path_sig <- paste0(path,"/shp")
  dir.create(path_sig, recursive=T)
  
  input <- paste0(path,"/input/")
  output<- paste0(path,"/output/")
  
  load(paste0("ListeEsp_", proj, ".RData"))
  write.table(ListeEsp, paste0(path_sig, "/ListeEsp_", proj, ".csv"), sep=";", row.names=F)
  
  ##Tables issues de l'input de Marxan                                     
  Spec<-fread(paste0(input,"ConsFeaFile.csv"))
  PU<-fread(paste0(input,"PlanUnFile.csv")) 
  PUvsPR<-fread(paste0(input,"PUvsCFFile.csv"))
  
  ##______________________________________________________________________________
  
  ##Table de récap des solutions d'optimisation
  
  Soluce<-fread(paste0(output,"_ssoln.txt"))
  setnames(Soluce, c("pu_id", "CBG"))
  Soluce<-Soluce[order(Soluce$pu_id)]
  Soluce[,c('cd_sig') := PU[match(Soluce$pu_id,PU$id),list(cd_sig)]]
  
  Soluce[, Richesse := PUvsPR[, length(unique(species)), by=pu][match(Soluce$pu_id, pu),V1]]
  # Soluce[, RichSens := PUvsPR[species %in% Spec[prop>=.755, code_esp], 
  #                             length(unique(species)), 
  #                             by = pu][match(Soluce$pu_id, pu), V1]]
  
  Sols <- dir(output, pattern = "*_r")
  for(i in 1:length(Sols)){
    Soluce[, paste0("Sol", i) := fread(paste0(output, Sols[i]))[, 2]]
  }
  
  write.table(Soluce, paste0(path_sig, "/Soluce.csv"), sep=";", row.names=F)
  
  ################################################################################
  ##Ecriture du shapefile de la soluce
  
  if(!missing(SHP)){
    
    SHP <- merge(SHP, Soluce, by.x = id_shp, by.y = "cd_sig")
    
    ##Cartes de CBG en affichant uniquement les habitats
    
    jpeg(file = paste0(path_fig, "/CBG_carte.jpeg"), width=18, height=20, unit="cm", res=250)
    
    par(mar=c(0,0,3,0))
    lay<-layout(matrix(c(1,1,0,2), byrow=T, nrow=2), heights=c(.8,.2), widths=c(.4,.6))
    # layout.show(lay)
    
    plot(st_geometry(SHP), 
         col = colorRampPalette(Colgrad)(max(SHP$CBG, na.rm=T)+1)[SHP$CBG+1], 
         border=NA)
    
    if(!missing(Mlx_layer)){
      hab <- rast(Mlx_layer)
      writeRaster(hab, paste0(path_sig, "/Mlx_layer.tif"), overwrite = T)
      hab[is.na(hab)] <- 0
      image(hab, 
            col = c("white", NA), 
            add = T)
    }
    
    if(!missing(layer_fond)){
    plot(st_geometry(layer_fond), 
         border="grey35", 
         add=T)
      }
    
    par(mar=c(4,5,1,2))
    
    hi<-hist(SHP$CBG, plot=F, seq(0, max(SHP$CBG, na.rm=T), max(SHP$CBG, na.rm=T)/20))
    hist(SHP$CBG, seq(0, max(SHP$CBG, na.rm=T), max(SHP$CBG, na.rm=T)/20), 
         xlim = c(0, max(SHP$CBG, na.rm=T)), 
         main = NA, 
         xlab = "Contribution par maille (CBG)", ylab = "Fréquence", 
         col = colorRampPalette(Colgrad)(length(hi$counts)), 
         border=colorRampPalette(Colgrad)(length(hi$counts)), 
         cex=1, 
         xaxt="n", 
         20)
    axis(1, tick =F)
    
    dev.off()
  
    ##Ecriture du shapefile et métadonnées
    st_write(SHP, paste0(path_sig, "/CBG_map.shp"), append=F)
  }
  
  # Index<-data.table("Champs"= c("",
  #                               "Shapefile 'CEN_CBG'",
  #                               "", 
  #                               colnames(SHP)
  # ),
  # "Contenu"=c("",
  #             "",
  #             "",
  #             "Code de la maille 10km x 10km intersectée par le site",
  #             "Valeur de l'indice de Contribution à la Biodiversité Globale dans la maille intersectée (entre 0 et 100)",
  #             "Nombre d'espèces recensées dans la maille dans les données de l'INPN au sein d'une liste de 1590 espèces d'intérêt pour la Stratégie Nationale Aires Protégées (SNAP)",
  #             "Surface de l'intersection entre le site et la maille en m²",
  #             "Pourcentage de la surface du site recouvert par la maille"
  # ))
  
  write.table(Index, paste0(PATH, "/Marxan_", proj, "/shp/Index.csv"), sep=";", row.names=F)
  
}

marxan_output(Proj = proj, 
              SHP = Mailles[,"cd_sig"], 
              id_shp = "cd_sig", 
              Colgrad = c("skyblue","purple","red"),
              Mlx_layer = "~/CBG_on_demand/Milieux/Aquatiques_Forestiers_Humides_Littoraux_Ouverts_Rocheux.tif", 
              layer_fond = Depart)


