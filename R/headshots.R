###############################################################################
# R/headshots.R — make small copies of player photos and team logos
#
# The originals are full-size photos, which makes the player charts slow to load.
# Saves 96-pixel versions in headshots/. Only new ones are downloaded each week,
# and anything that fails just keeps using the original link.
# Needs ImageMagick (the GitHub workflow installs it).
###############################################################################

suppressMessages(library(dplyr))
nfl <- readRDS("data/nflverse_joined.rds")
d   <- readRDS("data/all_seasons_combined.rds")
dir.create("headshots", showWarnings = FALSE)

used <- unique(as.character(c(d$starters$player_id, d$draft$player_id)))
urls <- unique(c(nfl$player_ids$headshot_url[nfl$player_ids$espn_id %in% used],
                 nfl$team_info$team_logo_espn))
urls <- urls[!is.na(urls) & grepl("^https?://", urls)]
key  <- tools::file_path_sans_ext(basename(urls))
todo <- !file.exists(file.path("headshots", paste0(key, ".webp")))
urls <- urls[todo]; key <- key[todo]
cat(length(urls), "new photos to fetch\n")

if (length(urls)) {
  magick <- Sys.which(c("magick", "convert")); magick <- magick[nzchar(magick)][1]
  if (is.na(magick)) stop("ImageMagick not found")
  tmp <- file.path(tempdir(), key)
  res <- curl::multi_download(urls, tmp, progress = FALSE)
  ok  <- which(res$success %in% TRUE & res$status_code == 200)
  for (i in ok) {
    out <- file.path("headshots", paste0(key[i], ".webp"))
    bad <- system2(magick, c(shQuote(paste0(tmp[i], "[0]")), "-background none -resize 96x96^ -gravity north -extent 96x96 -quality 82",
                             shQuote(out)), stdout = FALSE, stderr = FALSE)
    if (bad != 0 && file.exists(out)) file.remove(out)
  }
  cat("Saved", sum(file.exists(file.path("headshots", paste0(key, ".webp")))), "of", length(urls), "\n")
}
