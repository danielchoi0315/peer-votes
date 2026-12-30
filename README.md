# Peer votes and diagnostic accuracy

Can an AI system look worse at detecting disease because it raises fewer false alarms? This code scores the **same decisions twice**. First it uses the recorded diagnosis. Then it uses a majority of three other responses.

Companion to *Peer votes can obscure differences in diagnostic accuracy between artificial intelligence and clinicians*. Version 1.0.0.

## Start here

Click **Code → Download ZIP** on GitHub. Extract the download, then open a terminal in the folder containing `peer_votes.py` and `figures.R`. Python and R run independently. You can use either one.

## Run the comparison

Use Python 3.11 or later in this folder. The following commands run offline with no extra packages.

```sh
python peer_votes.py
python peer_votes.py example.csv
python -m unittest -q
```

The first command uses the paper's aggregate counts. The second uses eight invented cases. Add `--json` to either analysis for unrounded results.

| Biopsied skin lesions | Difference in percentage points |
| --- | ---: |
| Accuracy against biopsy | +10.98 |
| Agreement with the vote | −1.76 |
| Change when the vote replaces biopsy | −12.74 |

A positive difference favours AI. The adjusted interval for the vote comparison includes zero. The results do not establish a reversal of the ranking.

## Regenerate the paper figures in R

1. Install R with Cairo support. In the **R console** install ggplot2 once.

   ```r
   install.packages("ggplot2", repos = "https://cloud.r-project.org")
   ```

2. Leave [figure_inputs.zip](figure_inputs.zip) beside [figures.R](figures.R). The script reads the 20 aggregate CSVs inside it directly. In a **terminal** in the repository folder, run:

   ```sh
   Rscript --vanilla figures.R
   ```

   In RStudio you can instead open the folder as your working directory and run `source("figures.R", encoding = "UTF-8")` in the R console.

3. Open the new `figures` folder. Look for `fig1.pdf` through `fig3.pdf` and `figS1.pdf` through `figS7.pdf`. Repeating the command replaces those plots. Use `Rscript --vanilla figures.R --main` for only the three main figures.

For editable SVG and 600 dpi PNG copies, install `svglite` and `ragg` once with `install.packages(c("svglite", "ragg"))` in R. Then run `Rscript --vanilla figures.R --export` in the terminal and look in `exports`.

The reference environment used R 4.6.1, ggplot2 4.0.3, Cairo and Arial. If Arial is missing, set `Sys.setenv(PAPER_PLOT_FONT = "sans")` before sourcing the script in RStudio. Check spacing after a font change.

The plots use the study's saved estimates and confidence limits. Replotting does not recompute those intervals or rerun the simulations. The plotting script uses the supplied study summaries, independently of any CSV you score in Python.

## Try your own decisions

Keep your CSV outside this repository. Use one row per equally weighted case, one fixed AI decision and counts of at least four reader responses. Do not include names, free text or patient identifiers.

```csv
diagnosis,ai,n0,n1
0,0,1,4
1,1,2,3
```

- `diagnosis` and `ai` are class codes, not probabilities. For a binary task, 1 is positive. `n0` and `n1` count responses for each class. Add `n2` for a three-class task.
- Run `python peer_votes.py /path/to/cases.csv`. Binary input requires both clinical classes. Each response takes a turn as the individual reader and cannot vote on itself. The code averages all possible assignments. A three-way tie earns each class one third of a point.
- Optional paired 95% intervals require SciPy and a `group` column of anonymous cluster labels. Give repeated observations from one independent unit the same label. Try `python peer_votes.py example.csv --intervals`. Intervals use variation across groups, hold the responses fixed and are unadjusted. Small examples illustrate the calculation only.

## Read the output

**Clinical** and **peer** subtract the individual reader's score from the AI score. **Copy** substitutes the diagnosis for AI and scores it against the vote. The six series in Figure 3 use the three-class endoscopy rows. The two binary tasks at each hospital reuse the same lesions.

**Sensitivity** uses clinically positive cases. **Positive agreement** uses vote-positive cases. The true-positive and false-positive parts both divide by all positive votes. On biopsied skin, −11.79 points of the −14.01-point agreement gap came from negative biopsies (Figure 1d). A positive vote can reward a false alarm.

**Residual** is the observed peer gap minus the gap expected if voting errors were independent of the scored answers within each clinical class. In the 417-patient gastric series, −10.22 minus −6.54 gives −3.68 points (Figure 2c). Both explanatory analyses were post hoc.

## What is included

[paper_counts.csv](paper_counts.csv) contains 18 aggregate rows. Each records the number of cases, correct AI, reader and vote decisions, then AI and reader matches to the vote. Fractional counts average over assignments. Binary rows group by diagnosis. Three-class rows pool all diagnoses. [example.csv](example.csv) is wholly invented.

These summaries reproduce point estimates only. They cannot recover patient-level variation. The Python analysis starts from decisions. Model training and verification simulations are outside this repository. Use it to study evaluation methods, not to guide patient care.

The [Apache 2.0 licence](LICENSE) covers the original code. The clinical source data remain subject to their providers' terms. No original records, images or model weights are included. Sources include [ISIC 2018](https://challenge.isic-archive.com/data/#2018), the [ISIC reader study](https://github.com/ISIC-Research/ISIC-Study-Data/tree/9a34b78b189cf0173f4b706845b8a2699de945c1/2018_Reader_Study), [Zheng et al.](https://doi.org/10.1038/s41467-022-30459-5) and [Wang et al.](https://doi.org/10.1038/s41467-025-63812-5). We credit the ViDIR Group, Medical University of Vienna, for the Task 3 images and diagnoses used in the original study.
