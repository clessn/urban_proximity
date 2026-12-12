# Station 3 · Hypotheses (DRAFT, 2026-12-12)

*Draft for his stamp, not for circulation. Derived from the stamped literature section (`02c_literature.md`, stamped 2026-12-11) and the factions map (`02b_factions.md`): no new source, camp or claim. Citation keys from `02a_corpus.bib`; page numbers only where 2b or 2c already verified the passage. The hypothesis prose is AI-drafted (this project's setting), one sentence per line; everything else is notes. No data, models or results here: specifications are station 4's.*

**Outcome and sign convention (fixed for the whole file).**
- Outcome: the 3-item recognition scale (favours, deserve, colonialism; mean; 0–1; **higher = less recognition** of Indigenous disadvantage). The 4-item scale is robustness only (his decision).
- Proximity: log(km + 1) from the respondent's riding to a reserve, as in `data-clean/proximity_fed_v2.csv`.
- So "living closer goes with less recognition" = a **negative** coefficient on log distance (β < 0); "closer goes with more recognition" = β > 0. Same convention as `notes/bounds_unscored.md` and `notes/commerce_reserves.md`.
- "Well-off" = best-off quarter of scored First Nations communities on the Community Well-Being index (Q4, CWB ≥ 65); "poor" = worst-off quarter (Q1, CWB ≤ 50); cut-offs over v2's 626 scored communities.

---

## Hypotheses (prose, draft)

The quarrels in the literature give four expectations, and they cannot all hold.

**Salience.**
The threat and salience literature finds that a nearby out-group, without interaction, goes with antipathy: "the mere presence of a proximate outgroup leads to antipathy" [@Enos2014, p. 3700; see also @Quillian1995].
Reserves fit the setting this literature describes, near but bounded and segregated, "close, yet far" [@Enos2017, p. xi], and in such settings proximity may go with more conflict, not less [@Enos2016, p. 139].
That literature measures affect, policy preferences and votes, not recognition of a group's disadvantage, so the first hypothesis carries its claim to a new outcome.
If the presence of a nearby group people rarely interact with is associated with less sympathetic views of that group, then:

> **H1.** Non-Indigenous Canadians who live closer to a reserve recognise Indigenous disadvantage less than those who live farther from one.

The contact literature would expect the opposite, but it excludes proximity by rule, as "a necessary but not sufficient condition for social contact" [@PettigrewTropp2006, p. 755].
A result in the opposite direction would therefore count against H1 without counting for contact.

**Extrapolation.**
A second literature holds that people's picture of a group's conditions follows the members they happen to see [@TverskyKahneman1973]: affluent Americans' perceptions of national conditions track the conditions of their own neighbourhoods [@Thal2017, p. 401].
Disadvantage, in turn, is recognised where the structures that produce it are visible [@MoConn2018, p. 724].
On this reading, what matters is not how near a reserve is but which reserve is near.
Most Canadians who live near a reserve live near a comparatively well-off one, and few live near a poor one.
If the picture of Indigenous peoples' conditions is drawn from the communities people live near, then:

> **H2.** The association between proximity and recognition differs with the condition of the reserve: living closer to a well-off reserve goes with less recognition of Indigenous disadvantage, and living closer to a poor reserve goes with more.

**Convergence.**
The salience literature points the other way for poor reserves.
When a nearby group is mostly poor, "the boundaries of race converge with the boundaries of income" [@Enos2017, p. 69], and the category sharpens.
Enos raises the question himself, asking whether the hostility he observed would have differed had the nearby residents not been poor [@Enos2016, p. 139].
If a poor nearby group sharpens the category rather than revealing disadvantage, then:

> **H3.** Living closer to a poor reserve goes with less recognition of Indigenous disadvantage.

H3 and H2 make opposite predictions about the same comparison.

**Subtyping.**
The subtyping literature expects better-off members to leave the picture of the group untouched: the more atypical a member, the less that member is associated with the category [@RothbartJohn1985, p. 91], and high-status members of a stigmatised group are set apart as unrepresentative [@WeberCrocker1983, p. 976].
The one study on our ground fits this reading.
In Denis's Ontario town, whites recognise that remote northern reserves have few job opportunities, while assuming that people on nearby reserves "are as well off as whites" and calling them "Our Indians", set apart from northern First Nations [@Denis2015, pp. 229-230].
If well-off neighbours are treated as exceptions, then recognition of the disadvantage of Indigenous peoples as a whole should not track them:

> **H4.** Distance to a well-off reserve is not associated with recognition of Indigenous disadvantage.

H4 and H2 make opposite predictions about the well-off reserve: an association against none.

---

## Notes for him (not part of the section)

### Each hypothesis, its source and its test

All tests: non-Indigenous respondents who answered the three items (PES respondents, since the items are `pes21_ab_favors`, `pes21_ab_deserve`, `pes21_ab_col`; N = 13,297 for the scale per station 1). Controls, weights, clustering and α are station 4's choices.

| | Tension, camp, sources | Exact comparison | Expected | Counts against |
|---|---|---|---|---|
| **H1** Salience | T1 (A vs B), camp B: Enos2014 p. 3700, Enos2016 p. 139, Enos2017 p. xi; Quillian1995 (no page) | `log_dist_nearest_km`: distance to the nearest reserve of any condition, **unscored reserves included** (Kahnawake, Kanesatake count) | β_nearest < 0 | β_nearest ≥ 0, or not distinguishable from 0. A positive β is not evidence for contact (no contact measure; PettigrewTropp2006 p. 755). |
| **H2** Extrapolation | T2 (C vs subtyping), camp C: TverskyKahneman1973, Thal2017 p. 401; with MoConn2018 p. 724 (the visibility side of T3) | One model with `log_dist_cwb_q4_km` **and** `log_dist_cwb_q1_km`. **One test: both signs together**, β_Q4 < 0 **and** β_Q1 > 0; the contrast β_Q1 − β_Q4 reported alongside, not as the test. | β_Q4 < 0 and β_Q1 > 0 | Either slope in the wrong direction (then H3 or H4 has the better claim on that side). **Partial support:** one predicted sign holds and the other slope is null. A positive contrast alone is not support: β_Q4 = −.03 with β_Q1 = −.01 gives a positive contrast while matching H3. |
| **H3** Convergence | T2, camp B: Enos2017 p. 69, Enos2016 p. 139 | β_Q1, the same model as H2 | β_Q1 < 0 | β_Q1 ≥ 0, or not distinguishable from 0. |
| **H4** Subtyping | T2, camp D (subtyping): RothbartJohn1985 p. 91, WeberCrocker1983 p. 976, Denis2015 pp. 229–230 | β_Q4, the same model as H2 | β_Q4 within an equivalence band around 0 | β_Q4 outside the band, in either direction. The band (smallest association of interest) must be fixed at station 4, **before** the run; otherwise a noisy null would count as support. |

**Why these comparisons.**
- "Which reserves" = his CWB decision. Q4 against Q1 is the hook's contrast (45% within 50 km of a best-off reserve, 7% of a worst-off one). A continuous version (CWB of the nearest reserve × distance) is a station-4 robustness candidate, not a separate hypothesis.
- H2–H4 share one model, so the well-off and poor distances are each read net of the other. Their collinearity, and whether `log_dist_nearest_km` also goes in, are station-4 questions. The templates' "all rivals in one model" (H1 to H4 together) is station 5's horse race.
- **Thin cell for H3 and H2's poor side:** every riding has a distance to its nearest Q1 reserve, but few people live close to one: 7% of Canadians live within 50 km of a worst-off reserve, against 45% for a best-off one (station 1). The Q1 slope therefore rests mostly on variation at long distances. Station 4 should report how many ridings and respondents lie within 50 km of a Q1 reserve.

**Urban/rural: my proposal, for his decision.**
- H1–H4 are stated for **all non-Indigenous respondents**, because the stamped question is about non-Indigenous Canadians, not city dwellers.
- Urban (4–5 on `pes21_rural_urban`) against rural/town (1–3) as a **secondary scope comparison, with no predicted direction**. The literature gives a reason to look (Denis asks how these processes "play out in other contexts, including urban settings", Denis2015 p. 237) but no direction.
- Why not a directional urban hypothesis: the repo's original design (`R/04`, April 2026) was urban × distance to a Q4 reserve. A directional urban prediction now would come from that run, not from the literature.

**Montreal check (needed for H2, H3, H4; advisable for H1).**
- Kahnawake and Kanesatake have no CWB score. Whether greater Montreal's nearest well-off reserve is 74–92 km away (Odanak, Akwesasne) or 7–31 km away (Kahnawake) depends on how they are classified (`notes/bounds_unscored.md`). Urban Montrealers are also 6–8 points warmer than other urban Quebecers on these items (`notes/commerce_reserves.md`, §4b).
- H2, H3, H4: report the main run, the run **without the 34 Montreal-CMA ridings** (flag from scratch/08), and the two bounding scenarios of scratch/07 (A: the 12 unscored reserves as Q4; B: as Q1).
- H1: the nearest-reserve distance already counts Kahnawake and Kanesatake, so classification does not move it. Montreal still sits close to Kahnawake and is warmer, so report the run without Montreal too.
- **Proposed rule:** a result that holds with Montreal but not without it is reported as Montreal-dependent, not as support. That is for him to decide.

**T3 and T4 give no hypothesis, on purpose.**
- **T3 (information gap or position):** 2b and 2c conclude that attitude items alone cannot tell a gap from a position. A T3 hypothesis would fail the "testable with our data" bar. T3 instead governs how station 6 reads H2–H4: a pattern matching H2 fits the gap side (Thal2017, MoConn2018) and the position side alike (Bobo1999; DixonDurrheimTredoux2005, p. 706).
- **One possible T3 test, an added outcome, his call:** camp D says denial of disadvantage "varies less with contact or information than affect does" (2b, camp D). That predicts weaker proximity associations on recognition than on the Indigenous thermometer. It would bring the thermometer back as a comparison outcome, against his decision that the outcome is recognition. Not included.
- **T4 (place or selection):** the standing rival to every hypothesis. Selection on stable traits can produce any of H1–H3's associations, or flip their sign (Christensen2024, p. 1424). CES 2021 has no residential history (GoldmanHopkins2020, p. 535). Station 4 states what each test cannot rule out.

### Rival-hypotheses line

- **H1 against contact (camp A)** on the nearest-reserve slope: B predicts β_nearest < 0, contact the reverse. Only H1 is tested, since we have no contact measure.
- **H2 against H3** on the poor-reserve slope: β_Q1 > 0 (extrapolation, visibility) against β_Q1 < 0 (convergence).
- **H2 against H4** on the well-off-reserve slope: β_Q4 < 0 (extrapolation) against β_Q4 ≈ 0 (subtyping).
- The decision rules enforce this: H2 needs both signs, so a β_Q1 that supports H3 or a β_Q4 that supports H4 rules out full support for H2 on that side.
- So the paper is a horse race: camp C (H2) against camp B (H3) on poor reserves, and C against D's subtyping (H4) on well-off ones, with B's general salience claim (H1) underneath. At most one of H2/H3 can be supported on β_Q1, and at most one of H2/H4 on β_Q4.

### Disclosure (paragraph for the paper, draft)

All four hypotheses concern relationships we had already examined, in exploratory analyses of the same data, before deriving them from the literature.
Between April and December 2026, we estimated associations between these attitude items and distance to the nearest reserve, to the nearest best-off and worst-off reserves, and the condition of the nearest reserve, among urban and rural respondents, including on the three-item scale used here.
Those analyses informed the choice of the research question.
The hypotheses and their directions are drawn from the literature reviewed above, and the analysis plan was written and dated in the project repository before the tests reported below were run.
Because the data are the same, these tests are not confirmatory in the strict sense; we report every pre-specified test, whatever its result, along with checks on the classification of two unscored reserves near Montreal on which some of the exploratory patterns depended.

*(The sentence on the dated plan holds only if he takes the pre-registration proposal below.)*

**What was already looked at, by hypothesis (for him, not the paper).** Nearly every earlier run used this outcome. In `R/04` and scratch/06–08, the "resentment" scale (`dv_resentment`) is the mean of the same three items (favours, deserve, colonialism), with `na.rm = TRUE`, so respondents who answered fewer than three items are kept. scratch/11 and 12 use the stamped 3-item scale.
- **H1, nearest reserve:**
  - `R/06_interaction_diagnostics.R`: riding-level thermometer × nearest-reserve CWB (Camille).
  - scratch/10 M2: `log_dist_nearest_km`.
  - scratch/08 and 15: the "non-commerce" distance. In the East, city dwellers closer to an ordinary reserve were more negative, the direction of H1.
- **H2 and H4, well-off side:**
  - `R/04` (April): urban × Q4.
  - scratch/06 and 07: on resentment (the three items), the urban Q4 slope was −.0150 (.0068)* in v2, the direction of H2. Once Kahnawake and Kanesatake were scored Q4 (scenario A) it was +.0031 (.0072), which is H4's direction.
  - **H2's well-off half is the project's original April hypothesis.** Its direction here is drawn from camp C, but a reader who sees the git history will see that.
- **H2 and H3, poor side:** scratch/06 and 07, on resentment. The urban Q1 slope was +.0062 (.0076) in v2, null. It was +.0311 (.0053)** only under scenario B (closer goes with more recognition, H2's direction).
- **Condition of the nearest reserve:**
  - scratch/11, Test 3: CWB × distance, rural and all respondents. CWB was not associated with the scale near or far, and Q1 rested on 13 rural ridings.
  - scratch/12: CWB gap × rural on the 3-item scale. A larger gap went with less negative views in cities.

### Pre-registration (his decision)

A true pre-registration is not possible: the CES 2021 data were explored on these very relationships. **Proposal:** before any station-5 run, write the analysis plan in the repo: hypotheses, variables, models, Montreal rule, H4's equivalence band and α. Commit it with its date, and have the paper cite that commit and the Disclosure above. Do not call it a pre-registration. The only strictly confirmatory test would be a fresh sample, such as another CES wave carrying the same three items; whether any wave does is **not checked**.

### Checks run on this file

- Citation keys: all in `02a_corpus.bib`. Page numbers: only passages already verified in 2b/2c.
- Not used: Denis's "token minorities" line (its source, Hewstone and Brown, was not read) and Gilens1996 as neighbourhood evidence (Gilens finds that personal experience matters little next to the media, p. 530).
- Causal words (14's list: effect, drives, makes, comes from, because of, leads to, shapes, causes, impact), checked by grep: none in our prose. The one hit is inside the Enos2014 quote ("leads to").
