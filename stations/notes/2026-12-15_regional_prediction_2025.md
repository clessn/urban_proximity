# Dated prediction: the regional pattern in CES 2025 (written before running it)

Written 2026-12-15, after the 2025 national replication (commit d14a7ff) and **before** any regional
model is run on CES 2025. Only the Western β₄ (+.022) has been seen in 2025; no regional slope has.

Source of the prediction: the exploratory 2021 pattern (`stations/tables/t08_regional_conditions.csv`,
main run, riding clusters): Quebec −.041, British Columbia +.033, Atlantic −.015, Ontario −.003,
Prairies +.014; equal slopes rejected (F(4, 333) = 10.98).

Model: exactly the 2021 regional model in `stations/05_results.R` (β₄ × region, same controls as the
2025 replication, joint Wald test of equal slopes), run on the 2025 sample of `stations/05c_replication.R`.

Prediction, judged on these rules and nothing else:
1. Equal regional slopes are rejected (p < .05), with riding clusters and with nearest-reserve clusters.
2. Quebec's slope is negative and its 95% CI excludes zero.
3. British Columbia's slope is positive and its 95% CI excludes zero.
4. The Quebec − British Columbia difference is negative and its 95% CI excludes zero.

The pattern counts as replicated if 1–4 all hold; as partly replicated if 1 and 4 hold but 2 or 3 does
not; as not replicated otherwise. The verdict is reported as it falls, whatever it is.
