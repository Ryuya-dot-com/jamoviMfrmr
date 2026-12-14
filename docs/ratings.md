# Analyze your own ratings in jamovi

[Install jamoviMfrmr](../README.md#1-install-the-module) and open a CSV with **☰ → Open → This PC**. On the **Analyses** tab, choose **MFRM → Many-Facet Rasch Models**.

![The MFRM menu offers G-Study and D-Study and Many-Facet Rasch Models.](screenshots/analyses.png)

## Assign the columns

Try the [wide CSV](../inst/examples/rubric-wide.csv) or the [long CSV](../inst/examples/rubric-long.csv). Both contain the same essay ratings. On GitHub, click **Download raw file** to save a CSV.

Choose **Rating format** first. Select each column on the left and click the arrow next to its destination. Leave fields marked with a dash empty.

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

Check **Specify possible rating range**. For the essay example, enter **0** for the minimum and **3** for the maximum. For your own data, enter the full range allowed by the rubric, even if nobody used the lowest or highest score.

![Wide format with Person, Rater, EssayID, Task and three criterion scores assigned. The allowed range is 0 to 3.](screenshots/rating-setup.png)

The **Scoring sheet** table should show 6 people, 12 essays and 3 raters. One score is missing, so the model uses 44 of 45 ratings. To check missing data and overlap before fitting, select **Inspect assignments without fitting the model**. Clear it to fit the model.

For speaking tasks, try the [recording example](../inst/examples/speaking-wide.csv). Give each performance its own ID so you can identify recordings scored by more than one rater.

## Compare raters

Under **Rater and panel comparisons**, check **Compare rater or panel severity (A minus B)**. Enter `R01` in **Panel A** and `R02,R03` in **Panel B**. This compares R01 with the mean severity of R02 and R03.

![The estimated difference is 1.25 logits. The 95% Wald interval runs from −0.150 to 2.65 logits.](screenshots/contrast.png)

- **A minus B** is positive, so the model estimates that R01 scores more strictly. The 95% interval includes zero. The data leave the direction uncertain and do not establish that the raters are equally strict.
- **Shared persons** counts the five writers scored by both panels. **Shared essays or recordings** counts only the two essays that both panels scored. A writer can submit more than one essay.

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
