# The illusion of progress in my heart rate

*Why the best model depends on how you check it.*

Contest project for the course **Multivariate Analysis and Statistical Learning**, MSc in Statistics and Data Science, University of Florence (2026/27). It tests on my own running data the thesis of D. J. Hand (2006), *Classifier technology and the illusion of progress*: the apparent superiority of sophisticated methods may be an illusion.

The slides are in [`slides_illusione_en.pdf`](slides_illusione_en.pdf).

## The question

I cut my 106 outdoor runs of 2026, recorded with a chest strap, into 16,309 windows of 20 seconds. For each window I predict the mean heart rate from speed now and in the 2 minutes before (the heart lags behind), grade, minutes from the start and weather temperature.

Four models, from simple to complex: a line on speed only, a linear model with all the predictors, k nearest neighbours (KNN) and a random forest.

## Four ways to check a model

Each validation answers a different question.

| | Validation | It asks whether the model can predict |
| --- | --- | --- |
| A | random 10-fold CV on the windows of January–June | a gap in a run it has already seen |
| B | leave one run out, January–June | a new run, a new day |
| C | train on January–June, test on July–December | a run months later |
| D | every month of July–December, retrain on the 3 months before | the same, updating the model every month |

## Results

RMSE in beats per minute:

| Validation | Line | Linear | KNN | Random forest |
| --- | --- | --- | --- | --- |
| A, random CV | 7.7 | 5.6 | 4.0 | 2.8 |
| B, new run | 7.9 | 5.8 | 6.2 | 6.1 |
| C, future | 11.3 | 9.0 | 9.5 | 9.9 |
| D, updated | 9.0 | 6.6 | 7.0 | 7.7 |

![RMSE of the four models with the four validations](img/rmse_schemi.png)

- **Random CV rewards memory, not prediction.** With random CV, and with the out-of-bag error (2.8), the forest seems to halve the error of the linear model. But windows of the same run are almost copies: each run has its own level (ICC 0.65), consecutive windows are correlated (0.83), and 49% of the 10 nearest neighbours of a window come from its own run, against 1.9% by chance. Random CV even picks KNN with k = 3 instead of 100.
- **On a new run the ranking turns over**: the linear model is the best.
- **In the future every model fails, because my heart changed.** Every model gets worse by 43–64%. During the year I got fitter: at the same easy pace my heart rate fell from 169 to 157 bpm. Half of the error of the model trained in June is this monthly shift. Retrained every month, the linear model goes back to 6.6.

![Heart rate at an easy pace by month, and mean error of each run in July–December](img/deriva.png)

**Take-home message: validate a model the way it will be used.**

## How to reproduce

Requirements: R (tested with 4.3) with the packages `randomForest`, `FNN`, `lme4` and `ggplot2`; for the slides, a LaTeX distribution with `beamer` and TikZ.

```sh
Rscript Illusione_progresso.R      # about 7 minutes, writes risultati_illusione.RData
Rscript crea_figure_slide.R        # figures in fig/ and numbers in numeri.tex
pdflatex slides_illusione_en.tex   # run it twice
```

The output of the analysis is saved in [`Illusione_progresso_output.txt`](Illusione_progresso_output.txt). File and variable names are in Italian, comments in English.

## Files

| File | Content |
| --- | --- |
| `Illusione_progresso.R` | the analysis: data, models, the four validations, why they differ |
| `crea_figure_slide.R` | figures of the slides (ggplot2) and `numeri.tex` |
| `Illusione_progresso_output.txt` | output of the analysis |
| `slides_illusione_en.tex`, `schema_validazioni.tex`, `numeri.tex`, `fig/` | slides (Beamer) |
| `slides_illusione_en.pdf` | the slides |
| `corse_2026_elenco.csv`, `corse_2026_secondi.csv` | the data |
| `estrai_corse_fit.py` | how the data were extracted from the Strava export |
| `img/` | images of this page |

## Data

- `corse_2026_elenco.csv`: one row per activity of 2026 recorded as a run (129): id, date, km, minutes, climb (m/km), weather temperature (°C) and, if excluded, why. The 106 runs kept are outdoor, recorded with the watch and the chest strap, and not trail.
- `corse_2026_secondi.csv`: one row per second of the kept runs: id, time `t` (s), heart rate `fc` (bpm), speed `vel` (m/s), altitude `alt` (m), distance `dist` (m).

The files were made from my Strava export with `estrai_corse_fit.py` (Python 3 and `fitdecode`). The raw export is not included. Positions (GPS) and activity names are left out, and the Strava activity ids are replaced by anonymous ids (`run001`, `run002`, …) in the same order, so the results do not change. Run on the raw export, the Python script writes the original ids.

## References

- Hand, D. J. (2006). Classifier technology and the illusion of progress. *Statistical Science*, 21(1), 1–14.
- Roberts, D. R. et al. (2017). Cross-validation strategies for data with temporal, spatial, hierarchical, or phylogenetic structure. *Ecography*, 40(8), 913–929.
- Breiman, L. (2001). Random forests. *Machine Learning*, 45(1), 5–32.
- Bates, D., Mächler, M., Bolker, B. and Walker, S. (2015). Fitting linear mixed-effects models using lme4. *Journal of Statistical Software*, 67(1), 1–48.

## Note

The code and the slides were developed with the help of Claude (Anthropic).
