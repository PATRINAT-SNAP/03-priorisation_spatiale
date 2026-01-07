##Lancer un package: 
library(data.table)
library(RPostgres)
library(sf)

source("/home/isabelle/Data/FonctionR/ConexPG.r")
# source("/home/isabelle/Data/FonctionR/plotG.r")

conexSIG <- ConexPG(dbname = "db_sig", host="db-sig-prod.patnat.mnhn.fr")

##Changement répertoire
PATH <- "/home/isabelle/CBG_on_demand"
setwd(PATH)

##Nom du projet en cours : 
proj <- "ALafitte"

################################################################################

##Liste espèces SCAP
load(paste0("ListeEsp_", proj, ".RData"))

##Données distribution espèces
load(paste0("INPN2_",    proj, ".RData"))

################################################################################
##Couches SIG

Mailles    <- st_read(dsn = conexSIG, query = "select * FROM sig.metrop_10x10")
Depart     <- st_read(
  dsn   = conexSIG, 
  query = "select * FROM sig.metrop_departement"
)
MaillesHex <- Mailles[lengths(st_intersects(Mailles, Depart)) != 0,]

################################################################################
################################################################################

##Création des dossiers pour marxan et copie des fichiers de calcul de Marxan

marxan_files <- function(Proj, DirMarxan = getwd()) {
  
  ##Création des dossiers de travail
  path <- paste0(
    getwd(), "/Marxan", ifelse(!missing(Proj), paste0("_", Proj), "") 
  )
  dir.create(path, recursive = T)
  dir.create(paste0(path, "/input"))
  dir.create(paste0(path, "/output"))
  
  ##Copie des fichiers de Marxan dans le dossier de travail
  file.copy(paste0(DirMarxan, c("MarOpt_v243_Linux64", "input.dat")),
            paste0(path,      c("/MarOpt_v243_Linux64","/input.dat")), 
            copy.mode = T, overwrite = T)
  
  return(path)
}

##Adresse du répertoire MARXAN
MarPath <- marxan_files(Proj = proj, 
             DirMarxan = "/home/isabelle/Data/Marxan243/")

################################################################################

##Mise en forme tables MARXAN

##Conservation Feature File: spec.dat

cff <- function(ID, Target, Prop, SPF = 1000, Input = "Marxan"){
  require(data.table)
  
  ##Identifiant unique des taxons
  if(missing(ID)){stop(
    "ID est absent: Un identifiant unique pour chaque taxon doit être renseigné"
  )
  }else{if(!is.integer(ID)){
    ConsFeaFile<-data.table(code_esp = ID, 
                            id = as.integer(as.factor(ID)))
  }else{
    ConsFeaFile<-data.table(code_esp = ID, 
                            id = ID)
  }}

  ##Objectifs de représentation des taxons dans le réseau de sites : 
  # Prop en proportion du nombre d'occurences total (valeur entre 0 et 1); 
  # Target en nombre d'occurences, si le target est supérieur au nombre d'
  # occurences totales, l'objectif sera considéré comme non-atteint.
  
  if(!missing(Target) &  !missing(Prop)){
    stop(
      "Prop et Target sont remplis, un seul de ces paramètre est à renseigner"
    )
  }
  
  if(!missing(Prop)){
    ConsFeaFile[, prop := pmax(0, Prop)]
  }else{if(!missing(Target)){
    ConsFeaFile[, target := Target]
  }else{stop(
    "Prop et Target sont absents: au moins un de ces paramètre est à renseigner"
  )
  }}
  
  ##Pénalité si target n'est pas atteint: -1 -> 
  # défini dans le Block Definition File
  ConsFeaFile[, spf := SPF] 
  
  ##Tri et dédoublonnage
  ConsFeaFile <- ConsFeaFile[order(ID)][!duplicated(ID)]
  
  write.table(ConsFeaFile, 
              file = paste0(Input, "/ConsFeaFile.csv"), sep=";", row.names = F)
  write.table(ConsFeaFile[, list(id, prop, spf)], 
              file = paste0(Input, "/spec.dat"), 
              sep = ",", row.names = F, quote = F) 
  
  return(ConsFeaFile)
}

cff(ID = ListeEsp[!duplicated(cd_ref_esp) & BienConnue == T, cd_ref_esp],
    Prop = ListeEsp[!duplicated(cd_ref_esp) & BienConnue == T, Seuil],
    SPF = 1000, 
    Input = paste0(MarPath, "/input"))

# prop <- (Seuil-PctgCouv_ML_Esp[[Nap]][[ml]][
#   match(ConsFeaFile$id,CD_REF),reg,with=F])/100
# ]

#_______________________________________________________________________________
##Planning Unit File: pu.dat

puf <- function(ID, Cost, Status, Input = "Marxan"){
  require(data.table)
  
  if(missing(ID)){stop(
    "ID absent: Renseigner une liste d'identifiant des sites"
  )
  }else{if(!is.integer(ID)){
    PlanUnFile<-data.table(cd_sig = ID, 
                           id = as.integer(as.factor(ID)), 
                           cost = Cost, 
                           status = Status)
  }else{
    PlanUnFile<-data.table(cd_sig = ID, 
                           id = ID, 
                           cost = Cost, 
                           status = Status)
  }}
  PlanUnFile<-PlanUnFile[order(id)][!duplicated(ID)]
  
  write.table(PlanUnFile, 
              file=paste0(Input, "/PlanUnFile.csv"), sep=";", row.names = F)
  write.table(PlanUnFile[, list(id, cost, status)], 
              file=paste0(Input, "/pu.dat"), 
              sep=",", row.names = F, quote = F)
  
  return(PlanUnFile)
}

puf(ID = MaillesHex$cd_sig,
    Cost = 1, 
    Status = 0,
    Input = paste0(MarPath, "/input"))

#_______________________________________________________________________________
##Planning Unit versus Conservation Feature File: puvpsr2.dat
##Titres des colonnes de puvpsr2.dat: c('species', 'pu', 'amount')

puvcff <- function(Data, Species, PU, Amount = 1, Input = "Marxan"){
  require(data.table)
  
  cfft <- fread(paste0(Input, "/ConsFeaFile.csv"))
  puft <- fread(paste0(Input, "/PlanUnFile.csv"))
  
  PUvsCFFile <- Data[, c("species", "pu", "amount") := 
                       list(cfft[match(Data[, get(Species)], code_esp), id], 
                            puft[match(Data[, get(PU)], cd_sig), id],
                            get(Amount))]
  
  PUvsCFFile<-PUvsCFFile[!is.na(species) & !is.na(pu) & order(pu, species)]
  
  PUvsCFFile<-PUvsCFFile[order(pu, species)][!duplicated(paste(pu, species))]
  
  write.table(PUvsCFFile, 
              file = paste0(Input,"/PUvsCFFile.csv"), 
              sep = ";", row.names = F)
  write.table(PUvsCFFile[,list(species, pu, amount)], 
              file = paste0(Input,"/puvspr2.dat"), 
              sep = ",", row.names = F, quote = F) 
  
  return(PUvsCFFile)
}

puvcff(Data = INPN2,
       Species = "cd_ref_esp",
       PU = "cd_sig_maille10x10",
       Amount = "surfhab",
       Input = paste0(MarPath, "/input"))

################################################################################
################################################################################

marxan<-function(Proj, Rep = 100, Thresh = 0, PenalA = 10000, PenalB = 1){
  
  path0 <- getwd()
  ##Adresse du répertoire
  path <- paste0(
    getwd(), "/Marxan", ifelse(!missing(Proj), paste0("_", Proj), "")
  )
  setwd(path)
  
  ##Création du Input.dat 
  inputdat<-readLines(paste0(path,"/input.dat"))
  inputdat[14]<-paste0("NUMREPS ", Rep)
  inputdat[23]<-paste0("COSTTHRESH", Thresh)
  inputdat[24]<-paste0("THRESHPEN1  ", PenalA)
  inputdat[25]<-paste0("THRESHPEN2  ", PenalB)
  writeLines(inputdat, paste0(path,"/input.dat"))
  
  ##Lancement de Marxan après avoir renouvelé l'autorisation Linux
  system(paste0("chmod u+x ",path,"/MarOpt_v243_Linux64"), wait=T)
  system(paste0(path,"/MarOpt_v243_Linux64"), wait=T)
  
  setwd(path0)
}

marxan(Proj = proj, Rep = 100)


