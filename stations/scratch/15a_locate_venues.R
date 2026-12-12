# Commerce test rerun (his decision 2026-12-11, ticket urban-ju7.12, option 1): locate the city-facing venues that
# scratch/08 left out of the distance, and write the location columns into data-clean/commerce_reserves.csv.
# Additive only: the CSV's existing columns are left exactly as 08 wrote them (08 still reproduces the old run);
# this script (re)writes the columns rerun_* , lon, lat, in_distance_rerun. Idempotent.
# Sources opened 2026-12-12:
#  - NRCan / Surveyor General, Aboriginal Lands of Canada Legislative Boundaries (CLSS), shapefile AL_TA_CA_2_191_eng
#    (https://ftp.maps.canada.ca/pub/nrcan_rncan/vector/geobase_al_ta/shp_eng/AL_TA_CA_SHP_eng.zip), saved in data/dl_venues/.
#  - Venue points: OpenStreetMap Nominatim search results (URL and display_name kept per row; hardcoded below).
#  - Band / ownership: the source_url already in the CSV, plus the pages cited per row below.
# Rule for the parcel location: the CLSS polygon (or polygon part) that contains the venue point; else, when no venue
# point was found, the CLSS reserve whose name carries the band's name in the venue's town. Coordinates = that parcel's
# centroid (reserve centroids are what 07/08 use), except Gold Horse (no reserve in CLSS: the venue point).
.libPaths(c('/home/ral/R/library', .libPaths()))
suppressMessages({library(dplyr); library(sf)})
sf_use_s2(FALSE)
setwd("/home/ral/Projects/urban_proximity")

al_url <- "https://ftp.maps.canada.ca/pub/nrcan_rncan/vector/geobase_al_ta/shp_eng/AL_TA_CA_SHP_eng.zip"
al_shp <- "data/dl_venues/al_ta/AL_TA_CA_2_191_eng.shp"
if (!file.exists(al_shp)) {
  dir.create("data/dl_venues", showWarnings = FALSE, recursive = TRUE)
  download.file(al_url, "data/dl_venues/al_ta.zip", mode = "wb")
  unzip("data/dl_venues/al_ta.zip", exdir = "data/dl_venues/al_ta")
}
al  <- st_read(al_shp, quiet = TRUE) %>% st_transform(3347) %>% filter(ALTYPE == "Indian Reserve")
res <- readRDS("data-clean/reserves_expanded.rds") %>% st_transform(3347)
nom <- function(q) paste0("https://nominatim.openstreetmap.org/search?format=jsonv2&countrycodes=ca&q=", URLencode(q, reserved = TRUE))

# ---- Venue points found on OpenStreetMap (NA = no OSM hit for the venue; the parcel is then matched by name) ----
v <- tribble(
  ~venue_key,             ~osm_q,                                   ~vlat,      ~vlon,          ~osm_display,
  "Gold Eagle Casino",    "Gold Eagle Casino, North Battleford",    52.7576303, -108.2695883,  "Gold Eagle Casino, Highway 16 Service Road, North Battleford, Saskatchewan, S9A 3P7, Canada",
  "Northern Lights Casino","Northern Lights Casino, Prince Albert",  53.1800124, -105.7564545,  "Northern Lights Casino, Marquis Road, Prince Albert, Saskatchewan, S6V 8A4, Canada",
  "Painted Hand Casino",  "Painted Hand Casino, Yorkton",           51.2092028, -102.4909083,  "Painted Hand Casino, Broadway Street W, Yorkton, Saskatchewan, S3N 0P2, Canada",
  "Living Sky Casino",    "Living Sky Casino, Swift Current",       50.3044392, -107.7840737,  "Living Sky Casino, Battleford Trail East, Springs Valley, Swift Current, Saskatchewan, S9H 3T9, Canada",
  "Gold Horse Casino",    "Gold Horse Casino, Lloydminster",        53.2761921, -109.9774902,  "Gold Horse Casino, 3910, 41 Street, City of Lloydminster, Saskatchewan, S9V 2K8, Canada",
  "Kiinu Oasis",          "Kiinu Oasis",                            NA,         NA,            NA,
  "Swan Lake First Nation Gaming Centre #8a", "4818 Portage Avenue, Headingley", NA, NA,          NA,  # OSM returned the street only
  "Keeshkeemaquah",       "Keeshkeemaquah",                         49.9612074, -98.3230883,   "Keeshkeemaquah Conference & Gaming Centre, 5008, Crescent Road West, Portage la Prairie, Rural Municipality of Portage la Prairie, Manitoba, R1N 0Y6, Canada",
  "Club Sapp",            "Club Sapp, Swan River",                  NA,         NA,            NA,
  "Chances Cowichan",     "Chances Cowichan",                       48.7731892, -123.7007811,  "Chances Cowichan Casino, 436, Cowichan Way, Area E (Cowichan Station / Sahtlam / Glenora), Cowichan Valley Regional District, British Columbia, V9L 7P8, Canada",
  "Chances Squamish",     "Chances Squamish",                       49.6914429, -123.1450262,  "Chances Casino, Valley Drive, Hospital Hill, Northridge, Area D (Elaho/Garibaldi), Squamish-Lillooet Regional District, British Columbia, V8B 0Y3, Canada",
  "Chances Salmon Arm",   "Chances Salmon Arm",                     50.6978002, -119.2952000,  "Chances Salmon Arm, 384, Trans-Canada Highway, Salmon Arm, Columbia-Shuswap Regional District, British Columbia, V1E 1E4, Canada",
  "Hammonds Plains Entertainment", "David Paul Drive, Hammonds Plains", 44.7322097, -63.7635757, "David Paul Drive, Hammonds Plains, Halifax Regional Municipality, Halifax County, Nova Scotia, B4B 1P5, Canada")
# Parcel by name where there is no venue point (CLSS ALCODE): Roseau River 2B (rrafn.com: "2 km on Hwy #6 off the
# Perimeter"), Swan Lake 8A (CSV note: Headingley, adjacent to Winnipeg), Swan River Lot (SCO ch. 4: Swan River urban
# reserve; Club Sapp opened 5 Feb 2015, so the 2014 lot 09998, not Lot 2 (2019) nor Phase 3 (CLSS record 2026-12-03)).
by_name <- c("Kiinu Oasis" = "09732", "Swan Lake First Nation Gaming Centre #8a" = "09690", "Club Sapp" = "09998")

# ---- Locate: CLSS parcel containing the point; file CSD containing the point ----
loc <- list()
for (i in seq_len(nrow(v))) {
  k <- v$venue_key[i]
  if (!is.na(v$vlat[i])) {
    p <- st_transform(st_sfc(st_point(c(v$vlon[i], v$vlat[i])), crs = 4326), 3347)
    ja <- which(st_within(p, al, sparse = FALSE)[1, ]); jr <- which(st_within(p, res, sparse = FALSE)[1, ])
  } else { p <- NULL; ja <- which(al$ALCODE == by_name[[k]]); jr <- integer(0) }
  stopifnot(length(ja) <= 1, length(jr) <= 1)
  if (length(ja)) {
    parts <- st_cast(st_geometry(al[ja, ]), "POLYGON")
    part  <- if (is.null(p)) { stopifnot(length(parts) == 1); parts } else parts[st_within(p, parts, sparse = FALSE)[1, ]]
    cen   <- suppressWarnings(st_centroid(part)); ha <- as.numeric(st_area(part)) / 1e4
    site  <- al$NAME1[ja]; alcode <- al$ALCODE[ja]; webref <- al$WEBREF[ja]; nparts <- length(parts); cre <- al$CREDATE[ja]
  } else { cen <- p; ha <- NA; site <- NA; alcode <- NA; webref <- NA; nparts <- NA; cre <- NA }
  ll <- st_coordinates(st_transform(cen, 4326))
  csd <- if (length(jr)) res$CSDUID[jr] else NA_character_
  csd_gap <- if (length(jr)) as.numeric(st_distance(p, suppressWarnings(st_centroid(res[jr, ])))) / 1000 else NA
  venue_to_parcel <- if (!is.null(p)) as.numeric(st_distance(p, cen)) / 1000 else NA
  loc[[k]] <- data.frame(venue_key = k, clss_name = site, clss_alcode = alcode, clss_webref = webref, clss_parts = nparts,
                         clss_credate = cre, parcel_ha = round(ha, 1), lon = round(ll[1], 5), lat = round(ll[2], 5),
                         file_csduid = csd, file_csdname = if (length(jr)) res$CSDNAME[jr] else NA,
                         venue_to_csd_centroid_km = round(csd_gap, 1), venue_to_parcel_centroid_km = round(venue_to_parcel, 2))
}
loc <- bind_rows(loc) %>% left_join(v, by = "venue_key")
cat("Venue locations:\n"); print(loc %>% select(-osm_q, -osm_display, -clss_webref), row.names = FALSE, right = FALSE)

# Nekaneet: CLSS treats the Swift Current parcel and the main reserve as ONE reserve ("NEKANEET CREE NATION INDIAN
# RESERVE"); file CSD 4704802 Nekaneet Cree Nation is the main part only. Same-reserve logic as 08's "(Part)" rule.
stopifnot(loc$clss_name[loc$venue_key == "Living Sky Casino"] == "NEKANEET CREE NATION INDIAN RESERVE",
          st_intersects(al[al$NAME1 == "NEKANEET CREE NATION INDIAN RESERVE", ], res[res$CSDUID == "4704802", ], sparse = FALSE)[1, 1])

# ---- Write the rerun columns into the CSV --------------------------------------------------------------------------
com <- read.csv("data-clean/commerce_reserves.csv", colClasses = c(csduid = "character"), check.names = FALSE)
com <- com[, !grepl("^rerun_|^lon$|^lat$|^in_distance_rerun$", names(com))]
key <- c("Gold Eagle Casino (SIGA)" = "Gold Eagle Casino", "Northern Lights Casino (SIGA)" = "Northern Lights Casino",
         "Painted Hand Casino (SIGA)" = "Painted Hand Casino", "Living Sky Casino (SIGA)" = "Living Sky Casino",
         "Gold Horse Casino (SIGA)" = "Gold Horse Casino", "Kiinu Oasis Gaming Centre" = "Kiinu Oasis",
         "Swan Lake First Nation Gaming Centre #8a (Headingley VLT lounge)" = "Swan Lake First Nation Gaming Centre #8a",
         "Keeshkeemaquah Conference and Gaming Centre (VLTs + 500-seat bingo hall)" = "Keeshkeemaquah",
         "Club Sapp (VLT gaming facility)" = "Club Sapp", "Chances Cowichan" = "Chances Cowichan",
         "Chances Squamish" = "Chances Squamish", "Chances Salmon Arm" = "Chances Salmon Arm",
         "Hammonds Plains Entertainment" = "Hammonds Plains Entertainment")
stopifnot(all(names(key) %in% com$venue), sum(com$venue %in% names(key)) == 13)
L <- loc[match(key[com$venue], loc$venue_key), ]
added <- !is.na(L$venue_key)
in_file <- added & !is.na(L$file_csduid)

# Ownership / reserve-status evidence opened 2026-12-12 for rows whose CSV source does not already say it.
extra <- c(
  "Chances Salmon Arm" = "Band page (https://adamslakeband.org/about-us): 'Sxwetsmèllp IR #7 (Switsemalph) is west of the Salmon River within the City of Salmon Arm, BC.'",
  "Hammonds Plains Entertainment" = "ISC release 2017-10 (https://www.canada.ca/en/indigenous-northern-affairs/news/2017/10/government_of_canadacongratulatesacadiafirstnationforitscommunit.html): 'The Addition to Reserve represents approximately 12 acres of property located on the Hammonds Plains Road' ... 'The creation of this urban reserve'. Venue address on band page (https://acadiafirstnation.ca/3yp): '2 David Paul Drive Hammonds Plains'.")

com$in_distance_rerun <- com$in_distance | added
com$rerun_site <- ifelse(added, ifelse(is.na(L$clss_name), "no reserve in CLSS: venue point (band-owned land)", L$clss_name), "")
com$rerun_csduid <- ifelse(in_file, L$file_csduid, "")
com$rerun_location <- ifelse(!added, "", ifelse(in_file,
  sprintf("venue inside file CSD %s %s (CLSS %s); enters by csduid as in 08, plus the parcel point (venue is %.1f km from the CSD centroid)",
          L$file_csduid, L$file_csdname, L$clss_name, L$venue_to_csd_centroid_km),
  ifelse(is.na(L$clss_name), "venue point; no CLSS reserve contains it (CLSS checked 2026-12-12)",
         sprintf("parcel not in reserves_expanded: CLSS %s (ALCODE %s, %s ha%s, CLSS record created %s); point = parcel centroid%s",
                 L$clss_name, L$clss_alcode, L$parcel_ha, ifelse(L$clss_parts > 1, sprintf(", the Swift Current part of a %d-part reserve", L$clss_parts), ""),
                 L$clss_credate, ifelse(is.na(L$osm_display), " (parcel matched by name: no venue point)", sprintf(", %.2f km from the venue point", L$venue_to_parcel_centroid_km))))))
# lon/lat for every added row, in-file hosts included: for Long Plain 6 the CSD centroid is the main reserve, 17 km
# from the Portage la Prairie venue, so 15 adds the parcel point to the csduid (and reports csduid-only too).
com$lon <- ifelse(added, L$lon, NA); com$lat <- ifelse(added, L$lat, NA)
com$rerun_coord_source_url <- ifelse(added, paste0(ifelse(is.na(L$clss_name), "", paste0(al_url, " ; ", L$clss_webref)),
                                                   ifelse(is.na(L$osm_display), "", paste0(ifelse(is.na(L$clss_name), "", " ; "), nom(L$osm_q)))), "")
com$rerun_coord_source_quote <- ifelse(added, paste0(ifelse(is.na(L$clss_name), "", paste0("CLSS NAME1: '", L$clss_name, "'")),
                                                     ifelse(is.na(L$osm_display), "", paste0(ifelse(is.na(L$clss_name), "", " ; "), "OSM: '", L$osm_display, "'"))), "")
com$rerun_extra_source <- ifelse(com$venue %in% names(extra), extra[com$venue], "")
# Confidence of the LOCATION match for the rerun: venue point inside the CLSS parcel = high; parcel by band name in the
# venue's town = medium; Gold Horse (no reserve at the venue) = low. The 47 old rows keep their own match_confidence.
com$rerun_match_confidence <- ifelse(!added, com$match_confidence,
  ifelse(is.na(L$clss_name), "low", ifelse(is.na(L$osm_display), "medium", "high")))
com$in_distance_rerun[is.na(com$in_distance_rerun)] <- FALSE
write.csv(com, "data-clean/commerce_reserves.csv", row.names = FALSE, na = "")
cat("\nRows in distance: old", sum(com$in_distance), "| rerun", sum(com$in_distance_rerun), "\n")
print(com %>% filter(com$venue %in% names(key)) %>% select(venue, rerun_site, rerun_csduid, lon, lat, rerun_match_confidence), row.names = FALSE)
