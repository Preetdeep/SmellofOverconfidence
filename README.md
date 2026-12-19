# Smell of Confidence: gender, race and overconfidence

Uses the National Geographic Smell Survey (NGS) to compare how well people identify odours with how good they say their sense of smell is. The gap between self-rating and performance measures overconfidence, which the analysis compares by gender, across 84 countries, and by whether respondents report a loss of smell.

**Working title:** *Smell Of Confidence: How race mediates gender propensity for over-confidence*, Dr Preet Deep Singh, January 2022.

**Early findings (from the exploratory script).** Women identified more odours correctly than men and also rated their own sense of smell higher.

**Note.** The `abstract:` field in the Rmd still carries text from the cricket overconfidence paper; replace it before reusing the draft.

## Files
| File | What it is |
|---|---|
| `20220122DataLoading1.R` | Loads NGS, builds the overconfidence score and country-by-gender tests |
| `20220122SmellOfOverconfidence1.Rmd` / `.tex` / `.pdf` | The draft |
| `CountryWiseScoreValues*.csv` | Country-level results: all respondents, excluding those who regained their sense of smell, those who lost it, and those who never lost it |
| `Data dictionary.xlsx` | Variable definitions for the survey |

## Reproduce
Place the NGS survey file (`NGS.csv`) in the folder, install `dplyr`, `stargazer`, `bookdown`, `ARTofR`, `ggplot2` and `readr`, run the loading script, then knit the Rmd.
