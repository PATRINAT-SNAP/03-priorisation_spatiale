# Tableau habitats
# Réglementaire | Intitulé de l'habitat | Code s'il y a | Référence

FAC <- "ATL"
u <- couches_enjeux$habitats_3nm[[FAC]]

# Règlementation
v1 <- c(
  "Document Stratégique de Façade", 
  "Écosystèmes Marins Vulnérables",
  "Règlement Restauration",
  "Directive Habitats Faune Flore", 
  "Convention d'Oslo Paris", 
  "Document Stratégique de Façade"
)

# Catégories
v2 <- c(
  "Structures Géologiques Particulières", 
  NA,
  "Groupes de Types d'Habitats",
  "Habitats d'Intérêts Communautaires", 
  NA, 
  "Structures Géologiques Particulières"
)

# Code Règlementation
v3 <- c("DSF", "EMV", "RR", "DHFF", "OSPAR", "DSF")

# Code catégorie
v4 <- c(NA, NA, "GTH", "HIC", NA, "NA")

v5 <- lapply(u, nlyr) |> unlist(use.names = F)

v6 <- Mapply(\(x, y) rep(x, y), v1, v5) |> unlist(use.names = F)
v7 <- Mapply(\(x, y) rep(x, y), v3, v5) |> unlist(use.names = F)
v8 <- Mapply(\(x, y) rep(x, y), v2, v5) |> unlist(use.names = F)
v12 <- Mapply(\(x, y) rep(x, y), v4, v5) |> unlist(use.names = F)

# Code de l'habitat
v9 <- c(
  NA, NA, 1:5, 7, 1110, 1130, 1140, 1150, 1160, 1170, 1180, 8330, rep(NA, 14)
)

# Intitulé de l'habitat
v10 <- c(
  "Dunes hydrauliques", 
  "Écosystèmes marins vulnérables", 
  "Herbiers de phanérogames marines", 
  "Forêts de macroalgues", 
  "Bancs coquilliers", 
  "Bancs de maërl", 
  "Biocénose d’éponge, corail et coralligène", 
  # "Sources hydrothermales et suintements froids", 
  "Sédiments meubles (jusqu’à 1000 m de profondeur)", 
  "Bancs de sable à faible couverture permanente d’eau marine",
  # "1120* Herbiers à Posidonies*", 
  "Estuaires", 
  "Replats boueux ou sableux exondés à marée basse", 
  "Lagunes côtières", 
  "Grandes criques et baies peu profondes", 
  "Récifs", 
  "Structures sous-marines causées par des émissions de gaz", 
  "Grottes marines submergées ou semi-submergées", 
  "Agrégats d'éponges profonds",
  "Récifs de Lophelia pertusa", 
  "Bancs d'Ostrea edulis", 
  "Colonies de pennatules et mégafaune fouisseuse", 
  "Herbiers de Zostera", 
  "Vasières intertidales", 
  "Communautés des calcaires du littoral", 
  "Bancs de maërl", 
  "Bancs de Modiolus modiolus", 
  "Récifs de Sabellaria spinulosa", 
  "Bancs intertidaux de Mytilus edulis sur les sédiments mixtes et sableux", 
  "Habitat à Haploops", 
  "Forêts de kelp", 
  "Structures géologiques particulières"
)

# Références habitats
v11 <- c(
  "SHOM; Toison, 2024", 
  "Ifremer; Van den Belt, 2020",
  "CARPEDIEM; EUSEAMAP; EMODNET; Thomas-Sleiman et La Rivière, 2023",
  "Tempera, 2025", 
  "OSPAR 2022",
  "SHOM; Toison, 2024"
)

v11 <- Mapply(\(x, y) rep(x, y), v11, v5) |> unlist(use.names = F)

tb <- tibble(v6, v7, v8,  v12, v9, v10, v11)
names(tb) <- c(
  "Règlementation", 
  "Code Règlementation", 
  "Catégorie", 
  "Code Catégorie", 
  "Code de l'Habitat", 
  "Intitulé de l'Habitat", 
  "Référence"
)

tb <- tb[order(tb$`Règlementation`), ]

# Sauvegarde
file_name <- tfn("table", "enjeux", "habitats", tolower(FAC), ext = "csv")
write.csv(tb, here("outputs", file_name))