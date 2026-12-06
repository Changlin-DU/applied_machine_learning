# Forecasting Next-Day NYC Subway Ridership

For Blog Post 10, I wanted to see if I could predict tomorrow's subway
ridership more accurately than by using the count from the same day last
week. I used daily MTA ridership estimates from January 2023 to November
2026 to compare that baseline with Lasso regression and a random forest.

## Where to find things

| If you're looking for... | Start here |
| --- | --- |
| The R scripts | [`code/`](code/) — The scripts are numbered in the order they run, from downloading the data to interpreting the random forest. |
| The original data and its source | [`data/README.md`](data/README.md) — This explains where the MTA data came from and how I prepared the training and test files. |
| How the models performed | [Test results](results/metrics/test_model_comparison.csv) — Compare all three methods on the held-out June–November 2026 period. |
| The predictions for individual days | [Daily test predictions](results/metrics/test_predictions.csv) — See the actual ridership and each model's prediction side by side. |
| What the random forest relied on | [Feature importance figure](results/figures/forest_grouped_importance.png) — See how much the forecast error increased when each group of inputs was shuffled. |

## How to run it

Open the RStudio project. If you don't already have the two packages,
install them once:

```r
install.packages(c("glmnet", "ranger"))
```

Then run this from the project root:

```r
source("run_all.R")
```

The script uses the saved MTA data if it's already in `data/raw/` and
downloads it from the official source if needed. It runs the analysis
and writes the outputs to `results/`.