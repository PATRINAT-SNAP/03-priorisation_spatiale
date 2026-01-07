# Tableau habitats
# Réglementaire | Intitulé de l'habitat | Code s'il y a | Référence

FAC <- "MED"
u <- couches_enjeux$habitats_3nm[[FAC]]

# Règlementation
names(u)
v1 <- c(
  "Document Stratégique de Façade", 
  "Écosystèmes Marins Vulnérables",
  "Règlement Restauration",
  "Directive Habitats Faune Flore", 
  "Document Stratégique de Façade"
)

# Catégories
v2 <- c(
  "Structures Géologiques Particulières", 
  NA,
  "Groupes de Types d'Habitats",
  "Habitats d'Intérêts Communautaires", 
  "Structures Géologiques Particulières"
)

# Code Règlementation
v3 <- c("DSF", "EMV", "RR", "DHFF", "DSF")

# Code catégorie
v4 <- c(NA, NA, "GTH", "HIC", NA)

v5 <- lapply(u, nlyr) |> unlist(use.names = F)

v6 <- Mapply(\(x, y) rep(x, y), v1, v5) |> unlist(use.names = F)
v7 <- Mapply(\(x, y) rep(x, y), v3, v5) |> unlist(use.names = F)
v8 <- Mapply(\(x, y) rep(x, y), v2, v5) |> unlist(use.names = F)
v12 <- Mapply(\(x, y) rep(x, y), v4, v5) |> unlist(use.names = F)

# Code de l'habitat
v9 <- c(NA, NA, 1, 4:5, 7, 1110, 1120, 1130, 1140, 1150, 1160, 1170, 8330, NA)

# Intitulé de l'habitat
v10 <- c(
  "Dunes hydrauliques", 
  "Écosystèmes marins vulnérables", 
  "Herbiers de phanérogames marines", 
  "Bancs de maërl", 
  "Biocénose d’éponge, corail et coralligène", 
  "Sédiments meubles (jusqu’à 1000 m de profondeur)", 
  
  "Bancs de sable à faible couverture permanente d’eau marine",
  "Herbiers à Posidonies",
  "Estuaires", 
  "Replats boueux ou sableux exondés à marée basse", 
  "Lagunes côtières", 
  "Grandes criques et baies peu profondes", 
  "Récifs", 
  "Grottes marines submergées ou semi-submergées", 
  "Structures géologiques particulières"
)

# Références habitats
v11 <- c(
  "SHOM; Toison, 2024", 
  "Ifremer; Fabri et al., 2020a, b, c, d",
  "CARPEDIEM; EUSEAMAP; EMODNET; Thomas-Sleiman et La Rivière, 2023",
  "Tempera, 2025", 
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