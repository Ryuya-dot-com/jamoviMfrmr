# Analyze your own ratings in jamovi

[Install jamoviMfrmr](../README.md#1-install-the-module) and open a CSV with **☰ → Open → This PC**. On the **Analyses** tab, choose **MFRM → Many-Facet Rasch Models**.

![The MFRM menu offers G-Study and D-Study and Many-Facet Rasch Models.](screenshots/analyses.png)

## Reproduce the essay example

1. [Download the simulated essay ratings](https://github.com/Ryuya-dot-com/jamoviMfrmr/raw/refs/heads/main/docs/examples/essay-ratings.csv). If the data open as text in your browser, save the file with the `.csv` extension. Open it in jamovi and choose **Analyses → MFRM → Many-Facet Rasch Models**.
2. Set **Rating format** to **One column per criterion**. Follow the **Wide CSV** column [below](#assign-the-columns). Keep **Common thresholds (RSM)** and **Marginal maximum likelihood (MML)**. Check **Specify possible rating range** and enter **0** and **3**.
3. Check **Scoring sheet**. Each row contains one rater's three scores for one essay. You should see **180 input rows**, **540 used ratings** and **0 omitted ratings**.
4. Under **Rater and panel comparisons**, leave **Rater severity (forest plot)** checked. Select **Compare rater or panel severity (A minus B)**. Enter `R01` in **Panel A** and `R02,R03` in **Panel B**.
5. Under **Maps and category curves**, check **Wright map** and **Category probability curves**. [Compare your three plots with the worked example](../README.md#3-read-the-results).

**Try reversing the comparison.** Swap the entries in panels A and B. The difference changes from +1.32 to −1.32 logits. The rater estimates stay in the same places because only the direction of the comparison changed.

The [simulation script](../tools/simulate-essays.R) uses a fixed seed and a common set of thresholds for all three criteria. It gives R01 the highest severity and Essay B the greater difficulty. The plots show the estimates from the simulated ratings.

## Assign the columns

Choose **Rating format** first. Use the wide format if each criterion has a separate score column, or the long format if each row holds one score. Select a column on the left and click the arrow next to its destination. Leave fields marked with a dash empty.

| Field | Wide CSV | Long CSV |
| --- | --- | --- |
| Rating format | One column per criterion | One rating column |
| Person ID | `Person` | `Person` |
| Rater ID | `Rater` | `Rater` |
| Essay or recording ID | `EssayID` | `EssayID` |
| Other facets (e.g. task) | `Task` | `Task` |
| Criterion ID (long format) | — | `Criterion` |
| Rating (long format) | — | `Score` |
| Criterion scores (wide format) | `Content`, `Organization`, `Language` | — |

Check **Specify possible rating range**. Both essay examples use **0** for the minimum and **3** for the maximum. For your own data, enter the full range allowed by the rubric, even if nobody used the lowest or highest score.

![Wide format with Person, Rater, EssayID, Task and three criterion scores assigned. The allowed range is 0 to 3.](screenshots/rating-setup.png)

To check missing data and overlap before fitting, select **Inspect assignments without fitting the model**. Clear it to fit the model.

For speaking tasks, try the [recording example](../inst/examples/speaking-wide.csv). Give each performance its own ID so you can identify recordings scored by more than one rater.

## Compare raters

What if the raters scored only some of the same essays? Open a **second, smaller example** with **☰ → Open → Data Library → jamoviMfrmr → Rater severity contrasts**.

![The jamoviMfrmr folder in the Data Library with Rater severity contrasts selected.](screenshots/library.png)

This example has **6 writers, 12 essays and 3 raters**. One score is missing, so the model uses 44 of 45 ratings. The same small dataset is available in [wide](../inst/examples/rubric-wide.csv) and [long](../inst/examples/rubric-long.csv) formats. On GitHub, click **Download raw file** to save either CSV.

Click any results table and expand **Rater and panel comparisons**. Panel A contains `R01` and panel B contains `R02,R03`. Check **List essays or recordings scored by both panels**. This also refreshes the saved results in jamovi's current language.

![Both panels scored essays E03 and E07.](screenshots/shared-work.png)

**Shared persons** counts the five writers scored by both panels. **Shared essays or recordings** counts the two essays that both panels scored. A writer can submit more than one essay.

![R01 has the highest severity estimate in the smaller example, followed by R03 and R02.](screenshots/severity.png)

![The estimated difference is 1.25 logits. The 95% Wald interval runs from −0.150 to 2.65 logits.](screenshots/contrast.png)

R01 again has the highest estimate. Here the **95% interval for A minus B** runs from −0.15 to 2.65 logits. It includes zero, so the direction of the difference remains uncertain. This does not establish that the raters are equally strict.

## Save scores

Open **Person scores and reference plan**. Select **Save person measure (EAP or JML)** to add an ability estimate or **Save Fair(M)** to add the expected rating at the average location of each facet. Each row for the same person gets the same score. Save the file as `.omv` to keep the data, settings and results together.

The **Person measures and fair averages** example in the Data Library uses joint maximum likelihood (JML). With JML, a person who receives only minimum or only maximum ratings has no finite ability estimate unless you fix their ability.

## Compare scoring plans

Open the [planning CSV](../inst/examples/rubric-planning.csv) and select **Analyses → MFRM → G-Study and D-Study**. You can also open **Scoring plans for a fixed rubric** in the Data Library to see the completed analysis.

1. Assign `Person`, `Rater` and `Task` to their ID fields. Move `Content`, `Organization` and `Language` to **Criterion scores**.
2. Under **Same raters across tasks?**, choose **Yes, crossed** for this example. Choose **No, nested by task** if each task uses a separate group of raters.
3. Set **Plan A** to one task and two raters. Set **Plan B** to two tasks and one rater.

Both plans give **G = 0.788** for relative comparisons. For absolute decisions, **Φ** is **0.597** for A and **0.552** for B. Φ measures dependability. It does not give a person's probability of passing.

The analysis uses complete sets of criterion scores and required IDs. It applies criterion weights as entered. To compute a weighted mean, use weights that sum to one.

## More settings

Under **Measurement model**, choose RSM for common thresholds or PCM for separate thresholds by criterion. Both support marginal maximum likelihood (MML) and JML. GMFRM also estimates discrimination by criterion and uses MML.

Use **Rating diagnostics** to inspect category use, model fit and residuals. Other sections cover rater-by-criterion bias, Wright maps and measurement precision. If the model cannot report an estimate or interval, check the status in the results.

For **table inputs**, enter the header first, separate columns with commas and separate rows with semicolons. Recode IDs containing either delimiter before entering them. The module does not support jamovi row weights.

| Setting | Example input |
| --- | --- |
| Fix abilities in RSM or PCM with JML | `Facet,Level,Anchor;Person,P02,-0.5;Person,P04,1` |
| Score everyone on a common rating plan | `Rater,Task,Criterion,Weight;R01,Essay A,Content,1;R02,Essay B,Language,3` |
| Specify fixed criterion weights | `Criterion,Weight;Content,0.5;Organization,0.3;Language,0.2` |

jamoviMfrmr uses [mfrmr 0.4.3](https://github.com/Ryuya-dot-com/mfrmr). Ryuya Komuro adapted the analyses, translations and examples from [jaspMfrmr 0.2.0](https://github.com/Ryuya-dot-com/jaspMfrmr/tree/v0.2.0).
