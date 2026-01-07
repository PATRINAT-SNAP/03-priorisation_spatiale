# Tableau espèces sessiles : basé sur celui des mobiles

# Classe | Nom binomial | Code espèce | Nom source | Saison |
#   Type de source | Modèle | Seuil | Temps Inf. | Temps Sup. | Référence


Sapply(
  c("ATL", "MED"), 
  \(FAC) {
    
    
    u <- couches_enjeux$sessiles_3nm[[FAC]]
    
    # Classes
    v1 <- names(u)
    v2 <- lapply(u, nlyr) |> unlist(use.names = F)
    v3 <- Mapply(\(x, y) rep(x, y), v1, v2) |> unlist(use.names = F)
    
    # Nom binomial
    v4 <- lapply(u, names) |> unlist(use.names = F)
    
    # Code espèce
    v5 <- binnom(v4)
    
    # Nom source
    v6 <- "Système d'Information du Patrimoine Naturel"
    
    # Saison
    v7 <- "Saison"
    
    # Type de sources
    v8 <- "Occurrences"
    
    # Modèle
    v9 <- NA
    
    # Seuil
    v10 <- NA
    
    # Temps Inf.
    v11 <- 2014
    
    # Temps Sup.
    v12 <- 2024
    
    # Référence
    v13 <- "Référence du SINP"
    
    tb <- tibble(v3, v4, v5, v6, v7, v8, v9, v10, v11, v12, v13)
    names(tb) <- c(
      "Classe", "Nom Binomial", "Code Espèce", "Nom Source", "Saison", 
      "Type de Source", "Modèle", "Seuil", "Temps Inf.", "Temps Sup.", "Référence"
    )
    
    # Sauvegarde
    file_name <- tfn(
      "table", "enjeux", "especes", "sessiles", tolower(FAC), ext = "csv"
    )
    write.csv(tb, here("outputs", file_name))
    
    
  }
)