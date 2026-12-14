# jamoviMfrmr

Compare how strictly different raters score essays or speaking tasks in [jamovi](https://www.jamovi.org/). You can also estimate each person's ability and see how adding tasks or raters affects reliability.

## 1. Install the module

Download **jamoviMfrmr 0.1.0** for [**Windows (x64)**](https://github.com/Ryuya-dot-com/jamoviMfrmr/releases/download/v0.1.0/jamoviMfrmr_0.1.0-Windows-x64.jmo) or [**Mac (Apple silicon)**](https://github.com/Ryuya-dot-com/jamoviMfrmr/releases/download/v0.1.0/jamoviMfrmr_0.1.0-macOS-arm64.jmo). Both versions were tested with jamovi 2.7.41. No separate R installation is needed.

| On the **Analyses** tab, open **Modules → jamovi library** at the top right. | Select **Sideload**, click the arrow and choose the downloaded `.jmo` file. |
| --- | --- |
| ![The plus button opens the Modules menu with jamovi library at the top.](docs/screenshots/modules.png) | ![The Sideload tab with the large upward arrow for choosing a module.](docs/screenshots/sideload.png) |

When **MFRM** appears on the **Analyses** tab, you're ready.

## 2. Compare three raters

Click **☰** at the top left. Choose **Open → Data Library → jamoviMfrmr → Rater severity contrasts**.

![The jamoviMfrmr folder in the Data Library with Rater severity contrasts selected.](docs/screenshots/library.png)

This example compares **R01** (panel A) with **R02 and R03** (panel B). Click any results table, expand **Rater and panel comparisons** and check **List essays or recordings scored by both panels**.

![Panel A contains R01 and panel B contains R02 and R03. The new table lists essays E03 and E07.](docs/screenshots/shared-work.png)

> If the saved results open in Japanese, checking this box refreshes the tables and plots in jamovi's current language.

## 3. Read the results

The new table shows that both panels scored essays **E03** and **E07**. Scroll to **Severity estimates**. Dots farther right indicate stricter scoring.

![R01 has the highest severity estimate, followed by R03 and R02.](docs/screenshots/severity.png)

**R01** has the highest estimate. The [95% interval for the difference between panels](docs/ratings.md#compare-raters) includes zero, so we can't conclude that R01 scores more strictly.

## Use your own data

Open a CSV and choose **Analyses → MFRM**. [See how to assign columns, save scores and compare scoring plans](docs/ratings.md).

[Release notes](https://github.com/Ryuya-dot-com/jamoviMfrmr/releases/tag/v0.1.0) · [License (GPL v2 or later)](LICENSE)
