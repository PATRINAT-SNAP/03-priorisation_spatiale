doubleSplit <- function(vector, split1, split2) {
  vector_split <- split(vector, split1)
  vector_split <- Mapply(split, vector_split, split2)
}