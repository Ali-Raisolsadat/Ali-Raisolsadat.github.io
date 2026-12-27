# STAT 1910, Chapter 6: figures for the Dream speedrun slides.
# Run from the "chapter 6" folder. Writes the fig_ch6_dream_*.png files.
#
# Data: dream_luck_by_run.csv, copied from Appendix A of "Dream Investigation
# Results" (Minecraft Speedrunning Team, December 2020). One row per run:
#   item      pearl or blaze_rod
#   stream    1 to 6
#   attempts  gold ingots traded, or blazes killed
#   successes trades that gave pearls, or blazes that dropped a rod
# The histogram shows simulated players, not observed data, and says so.

# ---- prepare ----
library(tidyverse)

blue <- "#2A6FA8"; gold <- "#D9961F"; red <- "#B03A2E"
grey <- "#A7B3BF"; navy <- "#1F3A5F"

pearl_rate <- 20 / 423   # official chance of pearls in one trade
luck <- read_csv("dream_luck_by_run.csv", show_col_types = FALSE)

look <- function(size = 17) {
  theme_minimal(base_size = size) +
    theme(plot.title = element_text(face = "bold", colour = navy, size = rel(1.05)),
          plot.title.position = "plot",
          plot.caption = element_text(colour = "#4A5560", size = rel(0.72)),
          panel.grid.minor = element_blank(),
          panel.grid.major.x = element_blank(),
          axis.text = element_text(colour = "#24313D"))
}
save_fig <- function(name, plot, width = 5.4, height = 4.2) {
  ggsave(paste0("fig_ch6_dream_", name, ".png"), plot,
         width = width, height = height, dpi = 220, bg = "white")
}
pct <- function(x, digits = 1) paste0(formatC(x, format = "f", digits = digits), "%")

# ---- compare ----
# Dream compared with the game's rates
pearls <- tibble(who = c("Game's rate", "Dream"), p = 100 * c(pearl_rate, 42 / 262)) %>%
  mutate(who = fct_inorder(who))
rods <- tibble(who = c("Game's rate", "Dream"), p = 100 * c(0.5, 211 / 305)) %>%
  mutate(who = fct_inorder(who))

two_bars <- function(d, title, ylab, limits, breaks, zoom = NULL) {
  g <- ggplot(d, aes(who, p, fill = who)) +
    geom_col(width = 0.6, show.legend = FALSE) +
    geom_text(aes(label = pct(p)), vjust = -0.5, size = 6, colour = "#24313D") +
    scale_fill_manual(values = c(grey, blue)) +
    labs(title = title, x = NULL, y = ylab) + look()
  if (is.null(zoom)) {
    g + scale_y_continuous(limits = limits, breaks = breaks, labels = \(x) paste0(x, "%"),
                           expand = expansion(mult = c(0, 0.02)))
  } else {
    g + scale_y_continuous(breaks = breaks, labels = \(x) paste0(x, "%"), expand = c(0, 0)) +
      coord_cartesian(ylim = zoom)
  }
}
save_fig("pearls", two_bars(pearls, "Trades that gave pearls", "Percent of trades",
                            c(0, 20), seq(0, 20, 5)))
save_fig("rods", two_bars(rods, "Blazes that dropped a rod", "Percent of blazes",
                          c(0, 80), seq(0, 80, 20)))
save_fig("rods_cut", two_bars(rods, "Dream's blaze luck is off the charts!", "Percent of blazes",
                              NULL, seq(45, 75, 5), zoom = c(45, 73)))
save_fig("rods_full", two_bars(rods, "Blazes that dropped a rod", "Percent of blazes",
                               c(0, 100), seq(0, 100, 20)))
save_fig("pearls_squashed", two_bars(pearls, "Dream's pearl luck: nothing to see here", "Percent of trades",
                                     c(0, 100), seq(0, 100, 25)))

# ---- streams ----
# Pearls by stream: counts and percentages
by_stream <- luck %>% filter(item == "pearl") %>%
  group_by(stream) %>%
  summarise(trades = sum(attempts), pearl_trades = sum(successes), .groups = "drop") %>%
  mutate(percent = 100 * pearl_trades / trades, stream = factor(stream))
print(by_stream)

save_fig("stream_counts",
  ggplot(by_stream, aes(stream, pearl_trades)) +
    geom_col(fill = blue, width = 0.7) +
    geom_text(aes(label = pearl_trades), vjust = -0.4, size = 5.5) +
    scale_y_continuous(limits = c(0, 10.5), breaks = seq(0, 10, 2), expand = c(0, 0)) +
    labs(title = "Number of pearl trades", x = "Stream", y = "Pearl trades") + look())
save_fig("stream_percent",
  ggplot(by_stream, aes(stream, percent)) +
    geom_col(fill = blue, width = 0.7) +
    geom_hline(yintercept = 100 * pearl_rate, colour = red, linewidth = 1.1, linetype = "dashed") +
    geom_text(aes(label = paste0(round(percent), "%")), vjust = -0.4, size = 5.5) +
    scale_y_continuous(limits = c(0, 38), breaks = seq(0, 30, 10), labels = \(x) paste0(x, "%"),
                       expand = c(0, 0)) +
    labs(title = "Percent of trades that gave pearls", x = "Stream", y = "Percent of trades",
         caption = "Dashed line: the game's rate, 4.7%") + look())

# ---- running ----
# Pearl trades adding up, run by run
running <- luck %>% filter(item == "pearl") %>%
  mutate(trades = cumsum(attempts), pearl_trades = cumsum(successes)) %>%
  select(trades, pearl_trades) %>% add_row(trades = 0, pearl_trades = 0, .before = 1)
save_fig("running",
  ggplot(running, aes(trades, pearl_trades)) +
    annotate("segment", x = 0, y = 0, xend = 262, yend = 262 * pearl_rate,
             colour = "#5B6873", linewidth = 1.3, linetype = "dashed") +
    geom_line(colour = blue, linewidth = 1.4) + geom_point(colour = blue, size = 2.6) +
    annotate("text", x = 266, y = 42, label = "Dream: 42", hjust = 0, size = 6, fontface = "bold", colour = blue) +
    annotate("text", x = 266, y = 262 * pearl_rate, label = "Expected: 12.4", hjust = 0, size = 6, colour = "#4A5560") +
    scale_x_continuous(limits = c(0, 325), breaks = seq(0, 250, 50)) +
    scale_y_continuous(limits = c(0, 45), breaks = seq(0, 40, 10)) +
    labs(title = "Dream's pearl trades pulled further and further ahead",
         x = "Gold ingots traded so far", y = "Pearl trades so far",
         caption = "Each point is one run. Data: Minecraft Speedrunning Team (2020), Appendix A") + look(18),
  width = 9, height = 4.7)

# ---- honest ----
# An honest graph of the pearl rates
save_fig("honest",
  ggplot(pearls, aes(p, fct_rev(who), fill = who)) +
    geom_col(width = 0.58, show.legend = FALSE) +
    geom_text(aes(label = c("4.7%  (20 in 423)", "16.0%  (42 of 262 trades)")), hjust = -0.05, size = 6) +
    scale_fill_manual(values = c(grey, blue)) +
    scale_x_continuous(limits = c(0, 27), breaks = seq(0, 20, 5), labels = \(x) paste0(x, "%"), expand = c(0, 0)) +
    labs(title = "Dream got pearls more than 3 times as often as the game's rate",
         x = "Percent of trades that gave pearls", y = NULL,
         caption = "Six livestreams, October 2020. Data: Minecraft Speedrunning Team (2020)") +
    look(18) + theme(panel.grid.major.y = element_blank(),
                     panel.grid.major.x = element_line(colour = "#E3E8EC")),
  width = 9, height = 3.7)

# ---- simulation ----
# 10000 simulated players
set.seed(1910)
sim <- tibble(pearls = rbinom(10000, size = 262, prob = pearl_rate))
cat("Simulated: mean", mean(sim$pearls), "SD", sd(sim$pearls), "max", max(sim$pearls), "\n")
cat("Share from 6 to 19 pearl trades:", mean(sim$pearls >= 6 & sim$pearls <= 19), "\n")
save_fig("simulation",
  ggplot(sim, aes(pearls)) +
    geom_histogram(binwidth = 1, fill = grey, colour = "white") +
    annotate("segment", x = 42, xend = 42, y = 520, yend = 20, colour = blue, linewidth = 1.4,
             arrow = arrow(length = unit(0.3, "cm"), type = "closed")) +
    annotate("text", x = 42, y = 610, label = "Dream: 42", colour = blue, fontface = "bold", size = 6.5) +
    annotate("text", x = 28.5, y = 170, label = paste("Luckiest simulated\nplayer:", max(sim$pearls)),
             size = 5.3, lineheight = 0.9, colour = "#24313D") +
    scale_x_continuous(breaks = seq(0, 45, 5)) + coord_cartesian(xlim = c(0, 46)) +
    labs(title = "Pearl trades for 10000 simulated players with an unmodified game",
         x = "Pearl trades out of 262", y = "Number of players",
         caption = "Simulated data: each player makes 262 trades, each with a 20 in 423 chance of pearls") +
    look(18),
  width = 9, height = 4.7)
