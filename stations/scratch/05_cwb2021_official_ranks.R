# Station 1 scratch: rank named communities in the official CWB 2021 file (ISC open data).
# Source: open.canada.ca dataset 56578f58-a775-44ea-9cc5-9bf7c78410e6, "CSV file - 2021 (in English)".
url <- "https://data.sac-isc.gc.ca/geomatics/rest/directories/arcgisoutput/DonneesOuvertes_OpenData/CWB/CWB_2021.csv"
d <- read.csv(url, fileEncoding = "latin1", check.names = FALSE)
d$type <- trimws(d[["Community Type 2021"]]); d$cwb <- d[["CWB 2021"]]; d$name <- d[["CSD Name 2021"]]
s  <- d[!is.na(d$cwb), ]; fn <- s[s$type == "First Nations Community", ]
cat("Scored communities:", nrow(s), "| scored First Nations:", nrow(fn), "\n")
cat("Mean CWB, non-Indigenous:", round(mean(s$cwb[s$type == "Non-Indigenous Community"]), 1),
    "| First Nations:", round(mean(fn$cwb), 1), "\n")
for (n in c("Burrard Inlet 3", "Kamloops 1", "Fox Lake 162")) {
  v <- s$cwb[s$name == n]
  cat(sprintf("%-16s CWB %d | First Nations scoring higher: %d of %d | all communities scoring lower: %d of %d\n",
              n, v, sum(fn$cwb > v), nrow(fn), sum(s$cwb < v), nrow(s)))
}
