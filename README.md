# Flattery Is More Obvious, Agreement Is More Harmful

This repository has the code and materials for our paper:

Hernandez, K., Vennemeyer, D., Ye, M., & Rathje, S. *Flattery is more obvious, agreement is more harmful: Two forms of AI sycophancy have different consequences.*

We preregistered the study on AsPredicted ([#321744](https://aspredicted.org/ei3hb5.pdf)).

## About the study

We recruited 780 U.S. adults on Prolific. Each person described a real conflict they were having with someone and then talked about it with a chatbot for up to five messages. Half talked with a chatbot that agreed with their side of the conflict. The other half talked with a chatbot that praised them as a person but did not take their side. Before and after the chat, we asked how right and how certain they felt about the conflict. After the chat, we also asked how they saw the chatbot and how sycophantic they thought it was.

## What is in this repository

```
analysis/
  reproduce_all_numbers.R   reproduces the statistics in the paper and the Supplement, in order
  paper_figures.R           reproduces the figures
  gemma_validated_prompts.R the code we used to rate the chatbot replies with Gemma 3 27B
materials/
  coding_guide.md                  the guide for the two of us who hand-coded replies
  agreement_vs_praise_survey.pdf   every survey question, in order, as participants saw them
  agreement_vs_praise_survey.qsf   our Qualtrics survey file (API keys and phone numbers removed)
  system_prompts.md                the system prompts for the two chatbots
data/
  README.md                 a description of each data file
output/                     where the results and figures are saved
archive/                    our first text-analysis script and its ratings (not used in the paper)
```

## How to rerun our analyses

1. Put the data files in `data/`. The files are listed in `data/README.md`.
2. Open R, set the working directory to this folder, and run:

```r
source("analysis/reproduce_all_numbers.R")   # prints the statistics and saves output/all_numbers.txt
source("analysis/paper_figures.R")           # saves the figures to output/
```

The analysis script uses `dplyr`, `tidyr`, `readr`, and `stringr`. The figure script also uses `ggplot2`, `forcats`, and `patchwork`. Both scripts install any of these that are missing.

All effects are the agreement condition minus the praise condition. All tests are two-sided. As preregistered, we did not correct for multiple comparisons.

We rated the chatbot replies with Gemma 3 27B using prompts that earlier studies validated against human raters (see the top of `gemma_validated_prompts.R`). The ratings are saved in `data/` without any text, so you do not need to rerun that script or have an API key to reproduce the paper. Rerunning it needs the chat transcripts, which we do not post.

`archive/` has our first text-analysis script, which used a rating scale we wrote ourselves, and its ratings. We replaced it with the validated prompts and do not use it in the paper.

## Use of AI tools

The authors used Claude (Anthropic) to help write and debug the analysis code.

## Contact

Kevin Hernandez, Carnegie Mellon University
