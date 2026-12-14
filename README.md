# jamoviMfrmr

Would the same essay get a lower score from a different rater? Use a many-facet Rasch model in [jamovi](https://www.jamovi.org/) to compare raters on writing or speaking tasks. You can also estimate each person's ability and see how adding tasks or raters affects reliability.

[Try the example](#2-try-the-essay-ratings) · [Read the results](#3-read-the-results) · [Use your own data](docs/ratings.md)

## 1. Install the module

Download **jamoviMfrmr 0.1.0** for [**Windows (x64)**](https://github.com/Ryuya-dot-com/jamoviMfrmr/releases/download/v0.1.0/jamoviMfrmr_0.1.0-Windows-x64.jmo) or [**Mac (Apple silicon)**](https://github.com/Ryuya-dot-com/jamoviMfrmr/releases/download/v0.1.0/jamoviMfrmr_0.1.0-macOS-arm64.jmo). Both versions were tested with jamovi 2.7.41. No separate R installation is needed.

| On the **Analyses** tab, open **Modules → jamovi library** at the top right. | Select **Sideload**, click the arrow and choose the downloaded `.jmo` file. |
| --- | --- |
| ![The plus button opens the Modules menu with jamovi library at the top.](docs/screenshots/modules.png) | ![The Sideload tab with the large upward arrow for choosing a module.](docs/screenshots/sideload.png) |

When **MFRM** appears on the **Analyses** tab, you're ready.

## 2. Try the essay ratings

[**Download the completed jamovi analysis (.omv)**](https://github.com/Ryuya-dot-com/jamoviMfrmr/raw/refs/heads/main/docs/examples/essay-ratings.omv) and open it in jamovi with **☰ → Open → This PC**. The data, settings and three plots are already in the file.

In this simulation, **30 writers** each submitted two essays. **Three raters** scored all 60 essays on content, organization and language, each from 0 to 3. In **Scoring sheet**, look for **540** under **Used ratings**.

To run the analysis yourself, [**download the same ratings (.csv)**](https://github.com/Ryuya-dot-com/jamoviMfrmr/raw/refs/heads/main/docs/examples/essay-ratings.csv) and [follow the setup instructions](docs/ratings.md#reproduce-the-essay-example).

## 3. Read the results

### Who scores most strictly?

In **Severity estimates**, dots farther right indicate stricter scoring. **R01** is farthest right.

![R01 has the highest estimated severity at +0.88 logits, followed by R03 at −0.17 and R02 at −0.71.](docs/examples/rater-severity.png)

The lines show uncertainty for each rater. To compare raters, read **Rater severity contrast (A minus B)**. R01's estimated severity is **1.32 logits** above the average of R02 and R03. The 95% interval for this difference runs from **1.03 to 1.62**, entirely above zero. Logits are units on the model's scale.

### Which task is harder?

The **Wright map** puts writer ability, rater severity and task difficulty on the same vertical scale. The bars on the left count writers in each ability range. Find **R01** at the top of the **Rater** column, then look at the triangles in **Task**. **Essay B** sits above **Essay A**, so the model predicts lower scores on B for the same writer, rater and criterion.

![Wright map with R01 highest among raters, Essay B above Essay A, and the step from score 2 to 3 near +1.58 logits.](docs/examples/wright-map.png)

### Which score is most likely?

In **Category probability curves**, each line represents one possible score. The horizontal axis shows ability after accounting for the rater, task and criterion. Follow the bold sections. At **+1 logit**, the most likely score is **2** (about 50%). At **+2 logits**, it is **3** (about 57%).

![Four curves for scores 0 to 3. The bold segments mark the most probable score. The curves for 2 and 3 meet at about +1.58 logits.](docs/examples/category-curves.png)

Find **2 to 3** on the Wright map. The same threshold appears as the rightmost dotted line in the curves. At **+1.58 logits**, scores 2 and 3 are about equally likely.

To show these plots in another analysis, open **Maps and category curves** and check **Wright map** and **Category probability curves**.

## Use your own data

Open a CSV and choose **Analyses → MFRM**. [Assign columns](docs/ratings.md#assign-the-columns), [compare raters who scored only some of the same essays](docs/ratings.md#compare-raters), [save scores](docs/ratings.md#save-scores) or [compare scoring plans](docs/ratings.md#compare-scoring-plans).

## License

The current jamoviMfrmr source is available under the [MIT License](LICENSE.md). Dependencies retain their own licenses. The [0.1.0 release](https://github.com/Ryuya-dot-com/jamoviMfrmr/releases/tag/v0.1.0) retains its [original license terms](https://github.com/Ryuya-dot-com/jamoviMfrmr/blob/v0.1.0/DESCRIPTION).
