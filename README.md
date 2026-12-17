# Flattery Is More Obvious, Agreement Is More Harmful

Data, code, and materials for:

Hernandez, K., Vennemeyer, D., Ye, M., & Rathje, S. *Flattery is more obvious, agreement is more harmful: Two forms of AI sycophancy have different consequences.*

Preregistration: [AsPredicted #321744](https://aspredicted.org/ei3hb5.pdf)

## The study

Participants (N = 780, Prolific, U.S.) described a real interpersonal conflict and talked about it with a chatbot for up to five messages. The chatbot either agreed with their side of the conflict (agreement condition) or praised them as a person without taking their side (praise condition). We measured how right and how certain participants felt before and after the chat, how they saw the chatbot, and how sycophantic they rated it.

## What's here

```
analysis/
  reproduce_all_numbers.R   every number in the paper and Supplement, in order
  paper_figures.R           Figures 1-2 and Figure S1
  gemma_text_ratings.R      how the chatbot replies were rated with Gemma 3 27B (needs an API key)
materials/
  agreement_vs_praise_survey.qsf   the Qualtrics survey (API keys removed)
  system_prompts.md                the two chatbot system prompts
data/
  README.md                 what each data file is
output/                     results and figures are written here
```

## How to reproduce the results

1. Put the data files in `data/` (see `data/README.md`).
2. Open R with the repository folder as the working directory and run:

```r
source("analysis/reproduce_all_numbers.R")   # prints every number and saves output/all_numbers.txt
source("analysis/paper_figures.R")           # saves the figures to output/
```

The analysis script needs `dplyr`, `tidyr`, `readr`, and `stringr`. The figure script also needs `ggplot2`, `forcats`, and `patchwork`. Both install what's missing.

Every effect is agreement minus praise. All tests are two-sided with no correction for multiple comparisons, as preregistered. The Gemma ratings were made once, and their outputs are in `data/`, so reproducing the paper does not require re-running `gemma_text_ratings.R` or an API key.

## Use of AI tools

Claude (Anthropic) helped write and debug the analysis code and helped draft and edit the manuscript. The authors checked all code and output.

## Contact

Kevin Hernandez, Carnegie Mellon University
