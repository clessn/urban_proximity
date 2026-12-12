"""Station 4a: resolve the methods references by script (Crossref title search, then OpenAlex by DOI for citations).
Nothing typed from memory enters the file: only what this script prints. Prints DOI, title, venue, year, cited-by."""
import json, sys, time, urllib.parse, urllib.request
UA = {"User-Agent": "research-script/1.0 (academic use)"}
Q = [  # (key, title query, first-author surname expected)
 ("Rainey2014", "Arguing for a Negligible Effect", "Rainey"),
 ("HartmanHidalgo2018", "An Equivalence Approach to Balance and Placebo Tests", "Hartman"),
 ("MontgomeryNyhanTorres2018", "How Conditioning on Posttreatment Variables Can Ruin Your Experiment and What to Do about It", "Montgomery"),
 ("ArceneauxNickerson2009", "Modeling Certainty with Clustered Data: A Comparison of Methods", "Arceneaux"),
 ("SteenbergenJones2002", "Modeling Multilevel Data Structures", "Steenbergen"),
 ("Moulton1990", "An Illustration of a Pitfall in Estimating the Effects of Aggregate Variables on Micro Units", "Moulton"),
 ("CameronMiller2015", "A Practitioner's Guide to Cluster-Robust Inference", "Cameron"),
 ("AbadieEtAl2023", "When Should You Adjust Standard Errors for Clustering?", "Abadie"),
 ("SolonHaiderWooldridge2015", "What Are We Weighting For?", "Solon"),
 ("WinshipRadbill1994", "Sampling Weights and Regression Analysis", "Winship"),
 ("KingEtAl2001", "Analyzing Incomplete Political Science Data: An Alternative Algorithm for Multiple Imputation", "King"),
 ("LenzSahn2021", "Achieving Statistical Significance with Control Variables and Without Transparency", "Lenz"),
 ("Conley1999", "GMM estimation with cross sectional dependence", "Conley"),
 ("CameronGelbachMiller2011", "Robust Inference With Multiway Clustering", "Cameron"),
 ("GelmanStern2006", "The Difference Between Significant and Not Significant is not Itself Statistically Significant", "Gelman"),
 ("Holm1979", "A Simple Sequentially Rejective Multiple Test Procedure", "Holm"),
 ("Lakens2017", "Equivalence Tests: A Practical Primer for t Tests, Correlations, and Meta-Analyses", "Lakens"),
 ("Stegmueller2013", "How Many Countries for Multilevel Modeling? A Comparison of Frequentist and Bayesian Approaches", "Stegmueller"),
]
import re, urllib.error
def get(url, tries=6):
    for k in range(tries):
        try:
            with urllib.request.urlopen(urllib.request.Request(url, headers=UA), timeout=30) as r: return json.load(r)
        except urllib.error.HTTPError as e:
            if e.code == 429 and k < tries - 1: time.sleep(5 * (k + 1)); continue
            raise
norm = lambda x: re.sub(r"[^a-z0-9 ]", "", x.lower().replace("\u2019", "'")).replace("  ", " ")
for key, title, au in Q:
    try:
        u = "https://api.crossref.org/works?" + urllib.parse.urlencode({"query.bibliographic": title, "query.author": au, "rows": 5, "filter": "type:journal-article"})
        items = get(u)["message"]["items"]
        hit = None
        for it in items:
            t = (it.get("title") or [""])[0]
            if norm(title)[:28] in norm(t):
                hit = it; break
        if not hit: print(f"{key}\tUNRESOLVED\t{[ (i.get('title') or [''])[0] for i in items]}"); continue
        doi = hit["DOI"]; t = hit["title"][0]; venue = (hit.get("container-title") or [""])[0]
        yr = (hit.get("issued", {}).get("date-parts") or [[None]])[0][0]
        auth = "; ".join(f"{a.get('family','')}, {a.get('given','')}" for a in hit.get("author", []))
        vol = hit.get("volume", ""); iss = hit.get("issue", ""); pg = hit.get("page", "")
        try: oa = get("https://api.openalex.org/works/doi:" + urllib.parse.quote(doi)); cit = oa.get("cited_by_count")
        except Exception as e: cit = f"openalex error {e}"
        print(f"{key}\t{doi}\t{auth}\t{yr}\t{t}\t{venue} {vol}({iss}): {pg}\tcited_by={cit}")
    except Exception as e:
        print(f"{key}\tERROR {e}")
    time.sleep(2)
