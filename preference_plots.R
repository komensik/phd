# Source after creating sample. Requires dplyr, tidyr and ggplot2 (3.4+).
# No models are fitted. The script leaves sample and the regression objects intact.
library(dplyr)
library(tidyr)
library(ggplot2)

pref_plot_labels <- c(
  dpen_rev = "Death penalty",
  lwop_rev = "LWOP",
  alt_sentencing = "Alternative sentencing",
  ed_funds = "Prison education",
  post_felony_vote_rev = "Voting rights restoration",
  min_wage = "Prison minimum wage",
  jail_access_rev = "Jail voting access",
  free_calls = "Free prison phone calls"
)
pref_vote <- c("post_felony_vote_rev", "jail_access_rev")
pref_items <- names(pref_plot_labels)
pref_four <- setdiff(pref_items, pref_vote)

# Check your codebook. Higher numbers are assumed to mean more support for
# the named policy. Add a name here ONLY if its high value indicates opposition.
pref_flip <- character(0)
stopifnot(all(pref_flip %in% pref_items))
if (!is.data.frame(sample)) stop("Create the sample data frame first.")
pref_missing <- setdiff(c("impact", pref_items), names(sample))
if (length(pref_missing)) stop("Missing columns: ", paste(pref_missing, collapse = ", "))
if (!all(na.omit(sample$impact) %in% 0:1)) stop("Check impact coding.")

# Identify the observed voting scale separately for each item. Keep these
# codes separate from the original four-point responses.
pref_data <- sample %>% ungroup() %>% dplyr::select(impact, all_of(pref_items))
for (item in pref_items) {
  x <- pref_data[[item]]
  if (!is.numeric(x)) stop(item, " must be numeric. Check its value labels.")
  dk <- sample[[paste0("dk_", item)]]
  if (!is.null(dk) && any(dk == 1 & !is.na(x), na.rm = TRUE))
    stop(item, " has observed preferences for respondents coded DK. Check recoding.")
  codes <- sort(unique(as.numeric(x[!is.na(x)])))
  if (item %in% pref_vote) {
    if (length(codes) != 2L ||
        !any(vapply(list(c(0,1), c(1,2), c(1,3)), function(z) all(z == codes), logical(1))))
      stop(item, " needs two known substantive voting codes. Check DK removal.")
    message(item, " uses ", paste(codes, collapse = " and "),
            ". Verify support direction against the codebook.")
    x <- as.numeric(x == codes[2])
    if (item %in% pref_flip) x <- 1 - x
  } else {
    if (!all(codes %in% 1:4)) stop(item, " contains values outside 1, 2, 3, 4.")
    if (item %in% pref_flip) x <- 5 - x
  }
  pref_data[[item]] <- x
}

# Missingness is handled item by item, never across the entire battery.
pref_long <- pref_data %>%
  pivot_longer(all_of(pref_items), names_to = "item", values_to = "response") %>%
  filter(!is.na(impact), !is.na(response)) %>%
  mutate(
    policy = factor(item, levels = pref_items, labels = unname(pref_plot_labels)),
    group = factor(impact, levels = 0:1, labels = c("Not impacted", "Impacted")),
    binary = item %in% pref_vote,
    support = if_else(binary, response == 1, response >= 3),
    strength = if_else(binary, 1, abs(response - 2.5)),
    category = case_when(
      binary & support ~ "Support (binary)",
      binary ~ "Oppose (binary)",
      response == 1 ~ "Strongly oppose",
      response == 2 ~ "Somewhat oppose",
      response == 3 ~ "Somewhat support",
      response == 4 ~ "Strongly support"
    )
  )
if (any(table(pref_long$policy, pref_long$group) == 0))
  stop("At least one policy by impact group has no substantive responses.")

# One row per policy and group. SD is in scale units for the six ordinal items.
pref_summary <- pref_long %>%
  group_by(policy, group) %>%
  summarise(n = n(), support_pct = 100 * mean(support),
            sd_1to4 = if (first(binary)) NA_real_ else sd(response),
            .groups = "drop")

# Boxplots for the six ordered items. The white diamond marks the mean.
pref_box <- pref_long %>%
  filter(!binary) %>%
  ggplot(aes(x = response, y = group, fill = group)) +
  geom_boxplot(orientation = "y", width = .56, outlier.alpha = .25,
               colour = "#374151", linewidth = .45) +
  stat_summary(fun = mean, geom = "point", orientation = "y",
               shape = 23, fill = "white", size = 2.5) +
  facet_grid(policy ~ ., switch = "y") +
  scale_y_discrete(limits = c("Impacted", "Not impacted")) +
  scale_x_continuous(breaks = 1:4, limits = c(1,4),
                     labels = c("Strongly\noppose", "Somewhat\noppose",
                                "Somewhat\nsupport", "Strongly\nsupport"),
                     expand = expansion(add = .22)) +
  scale_fill_manual(values = c("Not impacted" = "#DEDFE2", "Impacted" = "#94BFDB")) +
  labs(x = NULL, y = NULL, caption = "Diamonds show means. Boxes show the middle 50% of responses.") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "none", strip.placement = "outside",
        strip.text.y.left = element_text(angle = 0, hjust = 0, face = "bold"),
        panel.grid.major.y = element_blank(), panel.grid.minor = element_blank())

# Diverging bars. Compute each segment's endpoints explicitly so that the
# strongest categories sit at the outer ends on BOTH sides of zero.
pref_bars <- pref_long %>%
  count(policy, group, category, support, strength, name = "freq") %>%
  group_by(policy, group) %>%
  mutate(pct = 100 * freq / sum(freq), row_y = if_else(group == "Impacted", 1, 2)) %>%
  group_by(policy, group, support) %>%
  arrange(strength, .by_group = TRUE) %>%
  mutate(edge = cumsum(pct),
         left = if_else(support, edge - pct, -edge),
         right = if_else(support, edge, pct - edge),
         ink = if_else(grepl("^Somewhat", category), "#152337", "white")) %>%
  ungroup()
stopifnot(all(abs(xtabs(pct ~ policy + group, pref_bars) - 100) < 1e-7))

pref_palette <- c("Strongly oppose" = "#A42F32", "Somewhat oppose" = "#F39C9E",
                  "Somewhat support" = "#8ABFE8", "Strongly support" = "#175F9B",
                  "Oppose (binary)" = "#B84D50", "Support (binary)" = "#3477A9")
pref_diverging <- ggplot(pref_bars) +
  geom_rect(aes(xmin = left, xmax = right, ymin = row_y - .41,
                ymax = row_y + .41, fill = category), colour = "white", linewidth = .3) +
  geom_vline(xintercept = 0, colour = "#374151", linewidth = .35) +
  geom_text(data = filter(pref_bars, pct >= 7),
            aes(x = (left + right)/2, y = row_y, colour = ink,
                label = sprintf("%.0f", pct)), size = 3.1) +
  geom_text(data = pref_summary,
            aes(x = 115, y = if_else(group == "Impacted", 1, 2),
                label = sprintf("%.1f%%", support_pct)), fontface = "bold", size = 3.2) +
  facet_grid(policy ~ ., switch = "y") +
  scale_y_continuous(breaks = c(1,2), labels = c("Impacted", "Not impacted"),
                     limits = c(.5, 2.5), expand = c(0,0)) +
  scale_x_continuous(limits = c(-106, 127), expand = c(0,0),
                     breaks = c(-100,-50,0,50,100,115),
                     labels = c("100%", "50%", "0%", "50%", "100%", "Support")) +
  scale_colour_identity() +
  scale_fill_manual(values = pref_palette, breaks = names(pref_palette)) +
  guides(fill = guide_legend(ncol = 4, byrow = TRUE)) +
  labs(x = "Opposition (left)                           Support (right)", y = NULL, fill = NULL,
       caption = paste("Each bar includes only substantive answers to that item. The right column gives total support.",
                       "Voting items are binary. Segments below 7% are shown without numbers. Percentages are rounded.",
                       sep = "\n")) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "top", legend.text = element_text(size = 9),
        legend.key.size = grid::unit(4, "mm"), strip.placement = "outside",
        strip.text.y.left = element_text(angle = 0, hjust = 0, face = "bold"),
        panel.spacing.y = grid::unit(2.6, "mm"), panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank(), axis.text.x = element_text(size = 8),
        plot.caption = element_text(hjust = 0, size = 9))

dir.create("figures", showWarnings = FALSE)
ggsave("figures/preference_diverging.pdf", pref_diverging, width = 10, height = 8.2)
ggsave("figures/preference_boxplots.pdf", pref_box, width = 9, height = 6)
