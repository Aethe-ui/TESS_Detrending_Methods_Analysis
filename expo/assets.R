expo_asset <- function(name) {
  path <- file.path("expo/assets",paste0(name,".rds"))
  sums <- read.table("expo/assets/SHA256SUMS",colClasses="character")
  expected <- sums[[1]][sums[[2]]==path]
  if(!file.exists(path) || !identical(expected,digest::digest(file=path,algo="sha256")))
    stop("Missing or damaged display data. Restore ",path," and its SHA256SUMS file from Git.")
  readRDS(path)
}
