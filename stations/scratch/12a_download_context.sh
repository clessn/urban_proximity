#!/usr/bin/env bash
# Downloads for scratch/12 (riding context). Official links only; skips files already present.
# Each source in its own folder under data/dl_context/ (data/ is gitignored). Run from the project root.
# Refused to scripts on 2026-12-02 (StatCan security check, HTTP 403), so NOT used:
#   Census Profile 2021, 2013 ridings (GEONO=010):
#     https://www12.statcan.gc.ca/census-recensement/2021/dp-pd/prof/details/download-telecharger/comp/getFile.cfm?LANG=E&GEONO=010&FILETYPE=CSV
#   Geographic Attribute File 2021 (92-151):
#     https://www12.statcan.gc.ca/census-recensement/2021/geo/aip-pia/attribute-attribs/files-fichiers/2021_92-151_X.zip
#   Dissemination Geographies Relationship File 2021:
#     https://www12.statcan.gc.ca/census-recensement/2021/geo/sip-pis/dguid-idugd/files-fichiers/2021_98260004.zip
#   Index of Remoteness 2021 (17-26-0001) page: https://www150.statcan.gc.ca/n1/pub/17-26-0001/172600012020001-eng.htm
set -euo pipefail
D=data/dl_context
get() { local dir="$1" url="$2" out="$3"; mkdir -p "$D/$dir"
  if [ -s "$D/$dir/$out" ]; then echo "have $dir/$out"; return; fi
  curl -sS --fail --max-time 1200 -o "$D/$dir/$out" "$url" && echo "got  $dir/$out"; }
M=https://ftp.maps.canada.ca/pub/statcan_statcan
# NRCan mirror of StatCan products
get pmd    "$M/Services_Service/proximity_measures_mesures_proximite/proximity_measures_database_en.gdb.zip" proximity_measures_database_en.gdb.zip
get csd2016 "$M/Census_Recensement/census_subdivisions_2016/census_subdivisions_2016_en.gdb.zip" census_subdivisions_2016_en.gdb.zip
get ct     "$M/Census_Recensement/census_tracts/census_tracts_en.gdb.zip" census_tracts_en.gdb.zip
# StatCan data tables (full-table CSV download, www150)
for p in 98100010 98100015 98100266 98100057 98100103 98100058 98100104 17100143; do
  get statcan "https://www150.statcan.gc.ca/n1/tbl/csv/$p-eng.zip" "$p-eng.zip"; done
# ISC Community Well-Being Index (open.canada.ca dataset 56578f58-a775-44ea-9cc5-9bf7c78410e6)
I=https://data.sac-isc.gc.ca/geomatics/rest/directories/arcgisoutput/DonneesOuvertes_OpenData/CWB
get cwb "$I/CWB_2021.csv" CWB_2021.csv
get cwb "$I/Reference/CWB_2021_Data_Dictionary.csv" CWB_2021_Data_Dictionary.csv
get cwb "https://www.sac-isc.gc.ca/DAM/DAM-ISC-SAC/DAM-STSCRD/STAGING/texte-text/CWB_2016_DATA_1557324628212_eng.csv" CWB_2016_DATA_eng.csv
# Unzip (data only)
for z in pmd/proximity_measures_database_en.gdb.zip csd2016/census_subdivisions_2016_en.gdb.zip ct/census_tracts_en.gdb.zip; do
  d=$(dirname "$D/$z"); [ -n "$(find "$d" -maxdepth 1 -name '*.gdb' -print -quit)" ] || unzip -q -o "$D/$z" -d "$d"; done
for p in 98100010 98100015 98100266 98100057 98100103 98100058 98100104 17100143; do
  [ -s "$D/statcan/$p.csv" ] || unzip -q -o "$D/statcan/$p-eng.zip" "$p.csv" -d "$D/statcan"; done
echo done
