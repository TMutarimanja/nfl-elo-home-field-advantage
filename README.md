# NFL Home-Field Advantage: Real, Then Gone

We used R to check whether NFL teams really win more often at home, and whether that has changed over time.

**Tools:** R, dplyr, ggplot2, logistic regression, R Markdown

![Home-field advantage by season](images/home-field-advantage-by-season.png)

## Why

People often say playing at home helps a team win. We wanted to test it properly by comparing teams of similar strength, so that a strong home team doesn't make home advantage look bigger than it is.

## What we did

1. Used FiveThirtyEight's NFL Elo ratings (a score for how strong each team is) for 5,805 games from 2000 to 2021.
2. Built a logistic regression model to predict the chance of a home win, based on the difference in team strength.
3. Trained the model on 2000–2016 and tested it on 2017–2021 to see if it works on new seasons.

## What we found

- **Team strength matters most.** Better-rated teams win much more often.
- **Home advantage was real.** When two teams were evenly matched, the home team won about **57%** of the time.
- **Then it disappeared.** It stayed near 58% until 2018, then dropped to about **50%** from 2019 to 2021, including 2020 when stadiums were empty.
- The model predicted new seasons reasonably well, better than always picking the home team.

## A mistake we fixed

Our first model measured home advantage the wrong way: it compared home games to only 61 neutral-site games. We noticed the problem, changed the model, and show both versions in the report.

## Files

- [`reports/analysis.md`](reports/analysis.md): full report with code and charts
- [`nfl-elo-analysis.Rmd`](nfl-elo-analysis.Rmd): R Markdown source
- [`data/nfl_elo.csv`](data/nfl_elo.csv): the dataset

**Data:** [FiveThirtyEight NFL Elo](https://github.com/fivethirtyeight/data/tree/master/nfl-elo) (stopped updating after 2021)

---
*Team project with Rodney Chiwanga, Computational Mathematics, M.S. Data Analytics & Visualization, Yeshiva University (Fall 2025)*
