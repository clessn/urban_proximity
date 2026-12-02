# Outside data for the rural gap: inventory (2026-12-02)

Web inventory made for station 1 (his question: why are rural Canadians more negative toward Indigenous
peoples?). Respondents are located by 2013-order riding (FEDUID). "Opened" = page read; "snippet" =
search summary only, not verified. Statistics Canada's sites (www150, www12, geo) refuse scripts; several
pages were read through web.archive.org.

## Linking anything to 2013 ridings

- **Census Profile 2021 on the 2013 ridings** exists: open.canada.ca dataset
  `750e6035-adf8-4426-966f-4c25b12a999e`, geography file GEONO=010 (opened). Indigenous identity counts and
  income are standard content (variable list not opened).
- **Exact crosswalk:** 2021 Geographic Attribute File (92-151): one row per dissemination block with its
  population and its 2013-riding, CSD and DA codes, so any CSD/DA source can be population-weighted to
  ridings. Listed with "2021 Census – Boundary files" (`ef70dc3b-1069-4037-9bce-61f47e628a1d`, opened),
  which also has 2013-riding and FSA polygons.
- **FSA to riding:** no open official file found. Build it from FSA polygons × blocks, or use the PCCF
  (licensed through DLI; whether Laval has it is not verified).

## 1. Hunting and fishing

No province publishes hunters **by place of residence**. Public data are by wildlife management unit
(where people hunt), joined to ridings by area weighting; within-province comparisons only.

- **BC Big Game Harvest Statistics** (catalogue.data.gov.bc.ca `f2303645-…`, opened): hunters, days,
  harvest by WMU, 1976–2024, CSV, OGL-BC. Best hunting source. BC Hunter Sample Survey (`8425b848-…`):
  same by WMU with CIs, catalogue says "Access Only".
- **Ontario moose hunting activity** (open.canada.ca `deb6e8be-…`, opened): active hunters and harvest
  by WMU, 2006–2025, CSV, OGL-Ontario; deer, bear, turkey series likely similar (snippet).
- **Quebec:** harvest by hunting zone since 1971 (Données Québec `3527e0b8-…`, CC-BY), no hunter counts;
  no open zone polygons found; licence sales by zone only 2023-24 onward.
- **National Harvest Survey** (ECCC, migratory birds, opened): only national sub-provincial hunter count
  (~26 zones); unclear whether zone = where hunted or where the permit was bought (ask
  infoenp-nhsinfo@ec.gc.ca).
- **Households and the Environment Survey 2021** (StatCan, opened): households that hunted close to home,
  **1% in CMAs vs 7% outside CMAs**. A descriptive anchor, not a covariate.
- Dead ends at riding level: firearms licences (RCMP, province only; finer only by access request),
  recreational fishing (DFO, province, 2015), commercial fishing licences, e-petition e-2341 (province).
- **Harvesting conflicts just before the CES 2021:** 2020 Mi'kmaw lobster dispute (St. Marys Bay, Digby
  and Yarmouth counties, NS; likely one riding); 2020 Anishinabeg moose-hunt checkpoints in La Vérendrye
  (QC), moratorium in the April 2021 Quebec–Algonquin agreement.

## 2. Land and resource conflicts

- Open polygons (open.canada.ca, OGL, opened): **historic treaties** (`f281b150-…`), **modern treaties**
  (`be54680b-…`), Indigenous agreements (`82cad281-…`), Aboriginal Lands legislative boundaries
  (`522b07b9-…`). Usable now by overlay.
- **Specific claims** (CIRNAC Reporting Centre, Excel export, opened): per claim and First Nation, dated;
  link through ISC "First Nations Location" (`b6567c5c-…`).
- Protest events: ACLED covers Canada only from 2021; Minh Do (CJPS 56(4), 2023) coded 442 Indigenous
  acts of resistance 2010–2020 from CBC (data on request).
- Major Projects Inventory: open edition is 2025–2035 only; no Indigenous-opposition field.

## 3. Services, remoteness, Indigenous poverty

- **Community Well-Being Index** (ISC, `56578f58-…`, opened): CSD, 1981–2021, flags First Nation /
  non-Indigenous: allows the **local gap** between First Nations and neighbouring non-Indigenous
  communities.
- **Index of Remoteness 2021** (StatCan, CSD, opened; download blocked to scripts).
- **Proximity Measures Database 2021** (StatCan/CMHC, dissemination block, opened): distance to health
  care, pharmacy, childcare, grocery, schools, transit, libraries, employment. No social services.
- Open Database of Healthcare Facilities (point data, 2020); MBM poverty by CSD (98-10-0113);
  Indigenous Population Profile 2021 (CSD, no riding level).

## 4. Visible poverty and homelessness

- Point-in-time counts (Everyone Counts 2020–22): cities and regional centres only, results by region:
  not usable nationally.
- **Shelter capacity** (14-10-0353-01, CSD, 2016–2024, CSV, OGL): beds by type; absence in rural ridings
  is itself the measure.

## Recommendation (scout)

1. Census Profile on 2013 ridings + Geographic Attribute File (Indigenous share and income; crosswalk).
2. CWB (2016, 2021) + Proximity Measures + Index of Remoteness (the "fewer services, visible poverty"
   mechanism, national).
3. Hunting: BC and Ontario WMU data (within-province); access-to-information requests for licences by
   place of residence (RCMP, MELCCFP, Ontario) take months, so file early if wanted.
