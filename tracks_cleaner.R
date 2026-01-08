read_multiheader_csv_mixed <- function(path, header_rows = 2, id_name = "track_id") {
  raw <- read.csv(path, header = FALSE, check.names = FALSE, stringsAsFactors = FALSE)
  
  h <- lapply(1:header_rows, function(i) as.character(unlist(raw[i, -1])))
  names_flat <- Reduce(function(a,b) paste(a,b,sep="__"), h)
  
  df <- raw[-(1:header_rows), ]
  colnames(df) <- c(id_name, names_flat)
  df
}

tracks_raw <- read_multiheader_csv_mixed("tracks.csv", header_rows = 2)
dim(tracks_raw)
head(tracks_raw[, c("track_id","track__listens","track__genre_top")])


tracks_raw <- tracks_raw[!is.na(tracks_raw$track_id) & tracks_raw$track_id != "", ]

tracks_small <- data.frame(
  track_id  = as.integer(tracks_raw$track_id),
  listens   = as.numeric(tracks_raw$track__listens),
  genre_top = as.character(tracks_raw$track__genre_top),
  stringsAsFactors = FALSE
)

tracks_small <- tracks_small[!is.na(tracks_small$track_id) &
                               !is.na(tracks_small$listens) &
                               !is.na(tracks_small$genre_top) &
                               tracks_small$genre_top != "", ]

cat("tracks_small:", nrow(tracks_small), "rows\n")
sum(is.na(tracks_small))
