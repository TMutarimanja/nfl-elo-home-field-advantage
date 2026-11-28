# Make the README charts.
#
# Style follows "Storytelling with Data": one takeaway title per chart, gray for
# context, one accent color for the point, no gridlines, direct labels.
# Same sample and models as nfl-elo-analysis.Rmd.
#
# Run from the repo root:  Rscript scripts/readme_charts.R

suppressMessages({
  library(dplyr)
  library(readr)
  library(ggplot2)
  library(scales)
})

accent <- "#257de0"; gray <- "#c9c9c9"; ink <- "#222222"; ink2 <- "#6b6b6b"

theme_swd <- theme_minimal(base_size = 13) +
  theme(
    panel.grid = element_blank(),
    plot.title = element_text(face = "bold", size = 17, colour = ink),
    plot.subtitle = element_text(colour = ink2, size = 12.5, margin = margin(4, 0, 14, 0)),
    plot.caption = element_text(colour = ink2, size = 10.5, hjust = 0),
    plot.title.position = "plot", plot.caption.position = "plot",
    axis.text = element_text(colour = ink2),
    axis.title = element_text(colour = ink2, size = 11.5),
    axis.title.x = element_text(hjust = 0, margin = margin(8, 0, 0, 0)),  # axis titles at the left / top
    axis.title.y = element_text(hjust = 1, margin = margin(0, 8, 0, 0)),
    plot.background = element_rect(fill = "white", colour = NA),
    plot.margin = margin(14, 18, 10, 14)
  )

games_home <- read_csv("data/nfl_elo.csv", show_col_types = FALSE, progress = FALSE) %>%
  filter(!is.na(score1), !is.na(score2), score1 != score2, season >= 2000, neutral == 0) %>%
  mutate(home_win = as.integer(score1 > score2), elo_diff = elo1_pre - elo2_pre)

# 1. Home win chance between evenly matched teams, by season ------------------
hfa <- games_home %>%
  group_by(season) %>%
  group_modify(~ {
    fit <- glm(home_win ~ elo_diff, data = .x, family = binomial)
    tibble(prob = plogis(coef(fit)[1]))
  }) %>%
  ungroup() %>%
  mutate(recent = season >= 2019)
before <- mean(hfa$prob[!hfa$recent])

p1 <- ggplot(hfa, aes(season, prob)) +
  geom_hline(yintercept = 0.5, colour = gray, linewidth = 0.6) +
  annotate("text", x = 1999.6, y = 0.493, label = "50% = no home advantage",
           hjust = 0, vjust = 1, colour = ink2, size = 3.8) +
  geom_line(data = filter(hfa, season <= 2019), colour = gray, linewidth = 1.2) +
  geom_line(data = filter(hfa, season >= 2018), aes(colour = season >= 2019), linewidth = 1.6,
            show.legend = FALSE) +
  geom_point(aes(colour = recent), size = 2.8, show.legend = FALSE) +
  scale_colour_manual(values = c(`FALSE` = gray, `TRUE` = accent)) +
  annotate("text", x = 2009, y = 0.635,
           label = sprintf("2000–2018: home team won about %.0f%%", before * 100),
           colour = ink2, size = 4.3, fontface = "bold") +
  annotate("text", x = 2021.3, y = 0.535, label = "2019–2021:\nabout 50%",
           colour = accent, size = 4.3, fontface = "bold", hjust = 1, lineheight = 0.9) +
  annotate("text", x = 2020, y = 0.465, label = "2020: empty\nstadiums",
           colour = ink2, size = 3.6, lineheight = 0.9) +
  scale_y_continuous(labels = percent_format(accuracy = 1), limits = c(0.44, 0.66),
                     breaks = c(0.5, 0.55, 0.6, 0.65)) +
  scale_x_continuous(breaks = seq(2000, 2020, 5), limits = c(1999.5, 2021.5)) +
  labs(title = "Home-field advantage held for 19 years, then disappeared",
       subtitle = "When both teams are equally strong",
       x = "Season", y = "Chance the home team wins",
       caption = "So what: forecasts built on pre-2019 data overrate home teams,\nso re-estimate home advantage every season.") +
  theme_swd +
  theme(plot.caption = element_text(face = "bold", size = 11.5, colour = ink, hjust = 0),
        plot.margin = margin(14, 18, 30, 14), plot.caption.position = "plot")

# Save, then add the source line under the "So what" caption.
png("images/home-field-advantage-by-season.png", width = 8.5, height = 5.4, units = "in", res = 150)
print(p1)
grid::grid.text("Estimated with logistic regression on Elo ratings. 5,805 games. Source: FiveThirtyEight NFL Elo.",
                x = grid::unit(14, "pt"), y = grid::unit(12, "pt"), hjust = 0,
                gp = grid::gpar(col = ink2, fontsize = 10))
invisible(dev.off())

# 2. Win chance by strength difference ------------------------------------------
m <- glm(home_win ~ elo_diff, data = games_home, family = binomial)
curve <- tibble(elo_diff = seq(-350, 350, by = 5)) %>%
  mutate(prob = predict(m, newdata = ., type = "response"))
home_edge <- plogis(coef(m)[1])

p2 <- ggplot(curve, aes(elo_diff, prob)) +
  geom_hline(yintercept = 0.5, colour = gray, linewidth = 0.6) +
  geom_vline(xintercept = 0, colour = gray, linewidth = 0.6) +
  geom_line(colour = ink2, linewidth = 1.4) +
  annotate("point", x = 0, y = home_edge, colour = accent, size = 4.5) +
  annotate("text", x = 15, y = home_edge + 0.03, hjust = 0, colour = accent, size = 4.5,
           fontface = "bold",
           label = sprintf("Equal teams: home team wins %.0f%%", home_edge * 100)) +
  annotate("text", x = 345, y = 0.92, hjust = 1, colour = ink2, size = 3.9,
           label = "Home team much stronger") +
  annotate("text", x = -345, y = 0.12, hjust = 0, colour = ink2, size = 3.9,
           label = "Away team much stronger") +
  scale_y_continuous(labels = percent_format(accuracy = 1), limits = c(0, 1),
                     breaks = c(0, 0.25, 0.5, 0.75, 1)) +
  labs(title = "The stronger team usually wins, and home teams get a head start",
       subtitle = "Elo rating = a score for how strong each team is",
       x = "Home team's Elo rating minus away team's Elo rating", y = "Chance the home team wins",
       caption = "Logistic regression on 5,805 NFL games, 2000–2021. Source: FiveThirtyEight NFL Elo.") +
  theme_swd

ggsave("images/win-probability.png", p2, width = 8.5, height = 5, dpi = 150)
cat("saved charts to images\n")
