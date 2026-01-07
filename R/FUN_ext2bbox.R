ext2bbox <- function(emprise, ext2bbox = TRUE) {
  if (ext2bbox) {
    as.vector(ext(emprise))[c("xmin", "ymin", "xmax", "ymax")]
  } else {
    emprise[c("xmin", "xmax", "ymin", "ymax")]
  }
}