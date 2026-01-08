read_multiheader_csv <- function(path, header_rows = 3, id_name = "track_id") {
  raw <- read.csv(path, header = FALSE, check.names = FALSE)
  
  h <- lapply(1:header_rows, function(i) as.character(unlist(raw[i, -1])))
  names_flat <- Reduce(function(a,b) paste(a,b,sep="__"), h)
  
  df <- raw[-(1:header_rows), ]
  colnames(df) <- c(id_name, names_flat)
  
  df[[id_name]] <- as.integer(df[[id_name]])
  for (j in 2:ncol(df)) df[[j]] <- suppressWarnings(as.numeric(df[[j]]))
  df
}

features <- read_multiheader_csv("features.csv", header_rows = 3)
dim(features)
head(features[, 1:6])
sum(is.na(features[, 2]))


features <- features[!is.na(features$track_id), ]

dim(features)
head(features$track_id)
sum(is.na(features[, 2]))
