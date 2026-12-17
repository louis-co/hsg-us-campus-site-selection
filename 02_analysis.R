# =====================================================================================================
# HSG campus in the United States: suitability analysis
# Group 5, Turning Geographic Information into Business Insights, University of St.Gallen, December 2026
#
# This is the analysis behind the presentation of 9 December 2026 and sections 5 and 6 of the report.
#
# How to run it
#   1. Open HSG_US_Campus.Rproj in RStudio. This sets the working directory to the project folder.
#   2. Open this file and run it block by block from top to bottom (Ctrl/Cmd + Enter), or all at once
#      with "Source with Echo" (Ctrl/Cmd + Shift + Enter). The whole script takes about ten seconds.
#   Packages (install once): install.packages(c("dplyr", "readxl", "sf", "ggplot2", "ggrepel"))
#
# Blocks
#    0  Packages
#    1  Data
#    2  Constraint
#    3  Normalization
#    4  Weights
#    5  Suitability score
#    6  Sensitivity test 1: one weight at a time
#    7  Sensitivity tests 2 and 3: Monte Carlo
#    8  Why New York? The role of size
#    9  Further checks: population threshold, normalization, Bay Area as one unit
#   10  Maps
#   11  Charts
# =====================================================================================================


# 0  Packages ------------------------------------------------------------------------------------------

library(dplyr)     # filter, mutate, arrange
library(readxl)    # reads the AHP workbook
library(sf)        # spatial data
library(ggplot2)   # maps and charts
library(ggrepel)   # map labels that do not overlap

dir.create("output/figures", recursive = TRUE, showWarnings = FALSE)
dir.create("output/tables",  recursive = TRUE, showWarnings = FALSE)


# 1  Data ----------------------------------------------------------------------------------------------
# One row per Metropolitan Statistical Area (MSA), 387 rows. 01_prepare_data.R builds this file from the
# public raw data. Columns:
#   cbsa, name, city   Census code, full name, short name (first principal city)
#   ref_lon, ref_lat   reference point for distances: center of population of the most populous county
#   pop                inhabitants 2025 (Census Bureau)                                -> constraint C1
#   ii3                Innovation Intelligence Index (StatsAmerica)                    -> factor F1
#   lq_fin_prof        location quotient of finance and professional services (BLS)    -> factor F2
#   partner_acc        24 HSG partner universities, each counted as exp(-km / 100)     -> factor F3
#   bachelors          bachelor's degrees awarded per year, mean 2022-2024 (IPEDS)     -> factor F4
#   airport_km         km to the nearest airport with more than 10,000 boardings (FAA) -> factor F5
#   aacsb              AACSB-accredited business schools (AACSB)                       -> factor F6
#   gdp                gross domestic product 2024 in USD (BEA)                        -> factor F7
#   n_partners_200km, emp_fin_prof, emp_total   only used for descriptions and in block 9

msa <- read.csv("data/msa_dataset.csv", colClasses = c(cbsa = "character"))
nrow(msa)                                   # 387


# 2  Constraint ------------------------------------------------------------------------------------------
# C1: an MSA needs at least 1 million inhabitants. The others are excluded and get no score.

eligible <- msa %>% filter(pop >= 1e6)
nrow(eligible)                              # 56 remain, 331 are excluded


# 3  Normalization ---------------------------------------------------------------------------------------
# The seven factors have different units (index points, degrees, km, dollars). To add them up, each one
# becomes a z-score over the 56 eligible MSAs: (value - mean) / standard deviation.
# 0 = the average candidate, +1 = one standard deviation better than the average.
# Before that, two factors are transformed so that "higher is better" holds for all seven:
#   F5 airport distance is reversed (times -1), because a shorter distance is better;
#   F7 GDP is logged, because twice the GDP is not twice as attractive.

factor_names <- c(F1 = "Innovation", F2 = "Corporate ecosystem", F3 = "Partner universities",
                  F4 = "Student market", F5 = "Airport accessibility", F6 = "Academic ecosystem",
                  F7 = "Economic potential")

# Raw factor values of a set of MSAs, one column per factor (used again in blocks 8 and 9)
factor_values <- function(d) {
  x <- cbind(F1 = d$ii3,
             F2 = d$lq_fin_prof,
             F3 = d$partner_acc,
             F4 = d$bachelors,
             F5 = -d$airport_km,
             F6 = d$aacsb,
             F7 = log(d$gdp))
  rownames(x) <- d$city
  x
}

X <- factor_values(eligible)
Z <- scale(X)                               # z-scores, column by column
round(Z[c("New York", "Boston", "Los Angeles"), ], 2)

# The three leading MSAs on each factor alone
for (f in colnames(Z)) cat(f, factor_names[f], ":", names(sort(Z[, f], decreasing = TRUE))[1:3], "\n")

# Raw values quoted in the report
eligible %>% arrange(desc(partner_acc)) %>% select(city, n_partners_200km) %>% head(2)   # partners within 200 km
eligible %>% filter(city %in% c("New York", "Boston", "Los Angeles", "Washington")) %>%
  select(city, lq_fin_prof, bachelors, aacsb, gdp)
max(eligible$airport_km)                    # every eligible MSA lies within 40 km of an airport


# 4  Weights ---------------------------------------------------------------------------------------------
# Analytic Hierarchy Process (AHP). Each worksheet listed below contains a pairwise comparison
# matrix for the seven factors on Saaty's 1 to 9 scale (cells C3:I9).
#   Priorities of one matrix: divide every column by its sum, then take the mean of each row.
#   Final weights: geometric mean of the three priority vectors, rescaled so that they add up to 1.

ahp_file   <- "data/Weights_Calculation_AHP_final.xlsx"
ahp_sheets <- c("Weighting 1 - US Student", "Weighting 2 - US Student", "Weighting 3 - PHD")

matrices <- lapply(ahp_sheets, function(sheet) {
  as.matrix(read_excel(ahp_file, sheet = sheet, range = "C3:I9", col_names = names(factor_names)))
})

priorities <- sapply(matrices, function(m) rowMeans(prop.table(m, margin = 2)))   # 7 rows, 3 columns

w_ahp <- exp(rowMeans(log(priorities)))     # geometric mean of the three
w_ahp <- w_ahp / sum(w_ahp)
names(w_ahp) <- names(factor_names)
round(100 * w_ahp, 2)                       # 10.35 24.51 10.64 15.56 6.62 21.01 11.31

# Consistency ratio of each matrix (below 0.10 = judgments are consistent enough)
consistency_ratio <- function(m) {
  w          <- rowMeans(prop.table(m, margin = 2))
  lambda_max <- mean((m %*% w) / w)
  index      <- (lambda_max - 7) / (7 - 1)
  index / 1.32                              # 1.32 = random index for seven factors
}
round(sapply(matrices, consistency_ratio), 3)   # 0.008 0.002 0.089


# 5  Suitability score -----------------------------------------------------------------------------------
# Weighted linear combination: score = sum over the seven factors of (weight x z-score).

eligible$score <- as.vector(Z %*% w_ahp)
eligible$rank  <- rank(-eligible$score)

top10 <- data.frame(rank = eligible$rank, city = eligible$city, round(Z, 2), score = round(eligible$score, 2),
                    row.names = NULL) %>%
  arrange(rank) %>%
  head(10)
top10                                       # New York 2.46, Boston 1.48, Los Angeles 1.46, Washington 1.34, Chicago 1.09
write.csv(top10, "output/tables/top10.csv", row.names = FALSE)

# What is a score made of? Share of each factor in the score of an MSA, in percent
weighted_z <- sweep(Z, 2, w_ahp, "*")       # every column times its weight; the rows add up to the score
shares     <- 100 * weighted_z / eligible$score
round(shares[c("New York", "Boston", "Washington"), ])
sum(shares["New York", c("F4", "F6", "F7")])    # 84 % of New York's score comes from F4, F6 and F7


# 6  Sensitivity test 1: one weight at a time ----------------------------------------------------------
# Does the result change if one weight is somewhat different? Each of the seven weights is moved from
# -20 % to +20 % of its value in steps of 1 %. The other six weights are rescaled so that all seven
# still add up to 1. That gives 7 x 41 = 287 weight vectors.

# Rank 1 = highest score. S has one column of scores per weight vector.
ranks <- function(S) apply(-S, 2, rank, ties.method = "min")

runs  <- expand.grid(change = -20:20, factor = names(w_ahp), stringsAsFactors = FALSE)
W_oat <- matrix(NA, nrow = nrow(runs), ncol = 7, dimnames = list(NULL, names(w_ahp)))
for (i in 1:nrow(runs)) {
  f      <- runs$factor[i]
  others <- names(w_ahp) != f
  w      <- w_ahp
  w[f]      <- w_ahp[f] * (1 + runs$change[i] / 100)             # the weight that is moved
  w[others] <- w_ahp[others] * (1 - w[f]) / (1 - w_ahp[f])       # the other six, rescaled
  W_oat[i, ] <- w
}

R_oat <- ranks(Z %*% t(W_oat))              # 56 rows (MSAs), 287 columns (runs)
table(first  = eligible$city[apply(R_oat, 2, function(r) which(r == 1))])   # New York in all 287 runs
table(second = eligible$city[apply(R_oat, 2, function(r) which(r == 2))])   # Boston 254, Los Angeles 33

oat <- data.frame(city = eligible$city, best = apply(R_oat, 1, min), worst = apply(R_oat, 1, max))


# 7  Sensitivity tests 2 and 3: Monte Carlo --------------------------------------------------------------
# Does the result change if all weights are different at the same time? We draw 10,000 random weight
# vectors, score and rank the 56 MSAs with each of them, and count how often an MSA ranks first.
# Random weights that add up to 1 come from a Dirichlet distribution: draw one gamma-distributed number
# per factor and divide the seven numbers by their sum. The shape of the gamma sets where the draws lie:
#   Test 2, around the AHP weights: shape = 50 x AHP weight. The draws scatter around our weights
#           (for F2 with 24.5 %, nine of ten draws lie between 15 % and 35 %): small errors in all weights.
#   Test 3, free weights: shape = 1 for every factor. Every possible weight vector is equally likely:
#           any priorities HSG might have.

draw_weights <- function(n, shape) {
  g <- matrix(rgamma(n * 7, shape = rep(shape, each = n)), ncol = 7, dimnames = list(NULL, names(w_ahp)))
  g / rowSums(g)
}

set.seed(2026)                              # same random numbers on every run
W_around <- draw_weights(10000, shape = 50 * w_ahp)
W_free   <- draw_weights(10000, shape = rep(1, 7))
round(apply(W_around, 2, quantile, c(0.05, 0.95)), 2)    # how far the draws of test 2 move

# Share of the 10,000 draws in which an MSA ranks first or in the top five, and its range of ranks
monte_carlo <- function(W) {
  R <- ranks(Z %*% t(W))                    # 56 rows (MSAs), 10,000 columns (draws)
  data.frame(city      = eligible$city,
             first_pct = 100 * rowMeans(R == 1),
             top5_pct  = 100 * rowMeans(R <= 5),
             rank_p05  = apply(R, 1, quantile, 0.05),
             rank_p95  = apply(R, 1, quantile, 0.95))
}
mc_around <- monte_carlo(W_around)
mc_free   <- monte_carlo(W_free)
mc_around %>% arrange(desc(first_pct), desc(top5_pct)) %>% head(5)    # New York first in 99.99 %
mc_free   %>% arrange(desc(first_pct), desc(top5_pct)) %>% head(6)    # New York first in 83 %; top five: Boston 83 %, Los Angeles 81 %

# The three tests side by side for the ten leading MSAs (Table 3 of the report)
tests <- eligible %>%
  select(city, rank) %>%
  left_join(oat, by = "city") %>%
  left_join(mc_around, by = "city") %>%
  left_join(mc_free, by = "city", suffix = c("_around", "_free")) %>%
  arrange(rank) %>%
  head(10)
tests
write.csv(tests, "output/tables/weight_tests.csv", row.names = FALSE)


# 8  Why New York? The role of size ----------------------------------------------------------------------
# F4 students, F6 business schools and F7 GDP all grow with the size of a metropolitan area.

size <- c("F4", "F6", "F7")
rest <- c("F1", "F2", "F3", "F5")

round(cor(Z), 2)                            # F4-F6 0.84, F4-F7 0.78, F6-F7 0.77
sum(w_ahp[size])                            # 0.48: almost half of the AHP weight sits on these three
cor(eligible$score, log(eligible$pop))      # 0.80: the score follows population
mean(rowSums(W_free[, size]))               # 0.43 = 3/7: free weights also put much weight on size

# (a) The same model with F4, F6 and F7 per inhabitant instead of totals
per_inhabitant <- eligible %>% mutate(bachelors = bachelors / pop, aacsb = aacsb / pop, gdp = gdp / pop)
Z_pc <- scale(factor_values(per_inhabitant))
eligible$score_pc <- as.vector(Z_pc %*% w_ahp)
eligible$rank_pc  <- rank(-eligible$score_pc)
eligible %>% arrange(rank_pc) %>% select(city, rank_pc, score_pc, rank) %>% head(8)   # Boston, Salt Lake City, San Jose, Washington, San Francisco
eligible %>% filter(city == "New York") %>% select(city, rank_pc, score_pc)

# (b) Totals again, but less weight on size: the joint weight of F4, F6 and F7 goes from 0 % to 48 %
#     in steps of one point, the other four weights share the remainder. Who leads?
size_weight <- seq(0, 0.48, by = 0.01)
leader      <- character(length(size_weight))
for (i in seq_along(size_weight)) {
  w       <- w_ahp
  w[size] <- w_ahp[size] / sum(w_ahp[size]) * size_weight[i]
  w[rest] <- w_ahp[rest] / sum(w_ahp[rest]) * (1 - size_weight[i])
  leader[i] <- eligible$city[which.max(Z %*% w)]
}
data.frame(size_weight, leader) %>%
  group_by(leader) %>%
  summarise(from = min(size_weight), to = max(size_weight))     # Washington 0-15 %, Boston 16-19 %, New York 20-48 %


# 9  Further checks ----------------------------------------------------------------------------------------

# (a) Population threshold: 500,000 and 2 million instead of 1 million. z-scores are calculated again
#     over the MSAs that pass. Two of the smaller MSAs have no innovation index or location quotient
#     and cannot be scored.
for (threshold in c(5e5, 1e6, 2e6)) {
  d  <- msa %>% filter(pop >= threshold)
  Zt <- scale(factor_values(d))
  Zt <- Zt[complete.cases(Zt), ]
  s  <- sort((Zt %*% w_ahp)[, 1], decreasing = TRUE)
  cat("At least", format(threshold, big.mark = ",", scientific = FALSE), "inhabitants:", nrow(d), "MSAs pass; top five:",
      paste(names(s)[1:5], collapse = ", "), "\n")
}

# (b) Normalization: min-max (0 = lowest, 1 = highest of the 56) instead of z-scores
M <- apply(X, 2, function(x) (x - min(x)) / (max(x) - min(x)))
names(sort((M %*% w_ahp)[, 1], decreasing = TRUE))[1:5]       # same top five

# (c) Areal unit: San Francisco and San Jose are two MSAs but one region. Merged into one Bay Area:
bay      <- eligible %>% filter(city %in% c("San Francisco", "San Jose"))
us_share <- bay$emp_fin_prof[1] / bay$emp_total[1] / bay$lq_fin_prof[1]    # US job share of finance and professional services
bay_area <- data.frame(city        = "Bay Area",
                       pop         = sum(bay$pop),
                       ii3         = weighted.mean(bay$ii3, bay$pop),
                       lq_fin_prof = sum(bay$emp_fin_prof) / sum(bay$emp_total) / us_share,
                       partner_acc = max(bay$partner_acc),
                       bachelors   = sum(bay$bachelors),
                       airport_km  = min(bay$airport_km),
                       aacsb       = sum(bay$aacsb),
                       gdp         = sum(bay$gdp))
merged <- bind_rows(eligible %>% filter(!city %in% bay$city) %>% select(all_of(names(bay_area))), bay_area)
s_bay  <- sort((scale(factor_values(merged)) %*% w_ahp)[, 1], decreasing = TRUE)
round(s_bay[1:6], 2)                        # the Bay Area ranks 5th (San Francisco alone: 6th, San Jose: 11th)


# 10  Maps -------------------------------------------------------------------------------------------------
# Census cartographic boundary files 2023 (1 : 5,000,000). Contiguous United States, Albers equal-area
# projection (EPSG:5070). Alaska and Hawaii are not shown; none of their four MSAs is eligible.

states <- st_read("data/maps/cb_2023_us_state_5m.shp", quiet = TRUE) %>%
  filter(!STUSPS %in% c("AK", "HI", "PR", "VI", "GU", "MP", "AS")) %>%
  st_transform(5070)

msa_map <- st_read("data/maps/cb_2023_us_cbsa_5m.shp", quiet = TRUE) %>%
  select(cbsa = GEOID) %>%
  inner_join(msa %>% select(cbsa, name, city, pop), by = "cbsa") %>%
  filter(!grepl(", (AK|HI)$", name)) %>%
  st_transform(5070)

# The eligible MSAs with their z-scores, scores and ranks
eligible_map <- msa_map %>%
  inner_join(data.frame(cbsa = eligible$cbsa, Z, score = eligible$score, rank = eligible$rank,
                        score_pc = eligible$score_pc, rank_pc = eligible$rank_pc), by = "cbsa")

map_theme <- theme_void(base_size = 9) +
  theme(legend.position = "bottom", legend.key.width = unit(1.2, "cm"), legend.key.height = unit(0.25, "cm"),
        legend.title = element_text(size = 8), legend.text = element_text(size = 7))

# Figure 1: the constraint and the two other thresholds
msa_map$size_class <- cut(msa_map$pop, breaks = c(0, 5e5, 1e6, 2e6, Inf), right = FALSE,
                          labels = c("Below 500,000", "500,000 to 1 million", "1 to 2 million", "2 million or more"))
table(msa_map$size_class)                   # without Alaska and Hawaii

fig1 <- ggplot() +
  geom_sf(data = states, fill = "white", color = "grey60", linewidth = 0.2) +
  geom_sf(data = msa_map, aes(fill = size_class), color = "white", linewidth = 0.05) +
  geom_sf(data = states, fill = NA, color = "grey60", linewidth = 0.2) +
  scale_fill_manual(name = "Inhabitants 2025", values = c("grey88", "#6baed6", "#2171b5", "#08306b")) +
  map_theme
fig1
ggsave("output/figures/fig1_constraint.png", fig1, width = 6.3, height = 4.1, dpi = 300, bg = "white")

# Figure 2: each factor on its own (z-scores), the three leading MSAs labelled
layers <- lapply(names(factor_names), function(f) {
  layer        <- eligible_map %>% select(city)
  layer$factor <- paste(f, factor_names[f])
  layer$z      <- eligible_map[[f]]
  layer$label  <- ifelse(rank(-layer$z) <= 3, layer$city, NA)
  layer
})
factor_maps <- do.call(rbind, layers)

fig2 <- ggplot() +
  geom_sf(data = states, fill = "white", color = "grey70", linewidth = 0.1) +
  geom_sf(data = factor_maps, aes(fill = z), color = "grey40", linewidth = 0.05) +
  geom_label_repel(data = factor_maps %>% filter(!is.na(label)), aes(label = label, geometry = geometry),
                   stat = "sf_coordinates", size = 2, label.size = 0, label.padding = unit(0.08, "lines"),
                   fill = alpha("white", 0.8), min.segment.length = 0, segment.size = 0.2, seed = 1) +
  facet_wrap(~ factor, ncol = 3) +
  # colors run from -2 to +2; values beyond that get the lightest or darkest color
  scale_fill_distiller(name = "z-score (colors capped at -2 and +2)    ", palette = "Blues", direction = 1,
                       limits = c(-2, 2), oob = scales::squish) +
  map_theme +
  theme(strip.text = element_text(face = "bold", hjust = 0, margin = margin(b = 2)))
fig2
ggsave("output/figures/fig2_factors.png", fig2, width = 6.3, height = 5.2, dpi = 300, bg = "white")

# Figures 3 and 5: a score on the map, the five leading MSAs labelled with their rank
score_map <- function(score_column, rank_column) {
  top5 <- eligible_map %>% filter(.data[[rank_column]] <= 5)
  ggplot() +
    geom_sf(data = states, fill = "white", color = "grey70", linewidth = 0.2) +
    geom_sf(data = msa_map, fill = "grey92", color = NA) +                       # excluded MSAs
    geom_sf(data = eligible_map, aes(fill = .data[[score_column]]), color = "grey40", linewidth = 0.1) +
    geom_sf(data = states, fill = NA, color = "grey70", linewidth = 0.2) +
    geom_label_repel(data = top5, aes(label = paste(.data[[rank_column]], city), geometry = geometry),
                     stat = "sf_coordinates", size = 2.8, label.size = 0, fill = alpha("white", 0.8),
                     min.segment.length = 0, segment.size = 0.3, box.padding = 0.5, seed = 2) +
    scale_fill_distiller(name = "Suitability score", palette = "Blues", direction = 1) +
    map_theme
}

fig3 <- score_map("score", "rank")          # AHP weights, factors as totals
fig3
ggsave("output/figures/fig3_score_ahp.png", fig3, width = 6.3, height = 4.1, dpi = 300, bg = "white")

fig5 <- score_map("score_pc", "rank_pc")    # same weights, F4, F6 and F7 per inhabitant
fig5
ggsave("output/figures/fig5_score_per_inhabitant.png", fig5, width = 6.3, height = 4.1, dpi = 300, bg = "white")


# 11  Charts -----------------------------------------------------------------------------------------------

test_names <- c("One weight at a time (best to worst rank)",
                "Monte Carlo around the AHP weights (5th to 95th percentile)",
                "Monte Carlo, free weights (5th to 95th percentile)")
city_order <- rev(tests$city)               # rank 1 at the top of the chart

# Figure 4: range of ranks of the ten leading MSAs in the three tests
ranges <- rbind(data.frame(city = tests$city, test = test_names[1], low = tests$best,            high = tests$worst),
                data.frame(city = tests$city, test = test_names[2], low = tests$rank_p05_around, high = tests$rank_p95_around),
                data.frame(city = tests$city, test = test_names[3], low = tests$rank_p05_free,   high = tests$rank_p95_free))
ranges$city <- factor(ranges$city, levels = city_order)
ranges$test <- factor(ranges$test, levels = test_names)

fig4 <- ggplot() +
  # bars are 0.15 longer at both ends, so that a range of one rank (New York: always 1) stays visible
  geom_linerange(data = ranges, aes(y = city, xmin = low - 0.15, xmax = high + 0.15, color = test),
                 linewidth = 2.2, position = position_dodge(width = 0.7)) +
  geom_point(data = tests, aes(x = rank, y = factor(city, levels = city_order)), shape = 4, size = 2) +
  scale_color_manual(name = NULL, values = c("#6baed6", "#2171b5", "#08306b")) +
  scale_x_continuous(name = "Rank (cross = rank with the AHP weights)", breaks = c(1, 5, 10, 15, 20, 25)) +
  labs(y = NULL) +
  guides(color = guide_legend(ncol = 1, reverse = TRUE)) +      # legend in the order of the bars
  theme_bw(base_size = 9) +
  theme(legend.position = "bottom", panel.grid.minor = element_blank(), panel.grid.major.y = element_blank())
fig4
ggsave("output/figures/fig4_rank_ranges.png", fig4, width = 6.3, height = 4.2, dpi = 300, bg = "white")

# Chart from the appendix of the presentation: share of the 10,000 draws with a first or top-five rank
shares_mc <- rbind(
  data.frame(city = tests$city, draws = "Around the AHP weights", rank = "First",    share = tests$first_pct_around),
  data.frame(city = tests$city, draws = "Around the AHP weights", rank = "Top five", share = tests$top5_pct_around),
  data.frame(city = tests$city, draws = "Free weights",           rank = "First",    share = tests$first_pct_free),
  data.frame(city = tests$city, draws = "Free weights",           rank = "Top five", share = tests$top5_pct_free))
shares_mc$city <- factor(shares_mc$city, levels = city_order)

fig_mc <- ggplot(shares_mc, aes(x = share, y = city, fill = rank)) +
  geom_col(position = position_dodge(width = 0.75), width = 0.7) +
  facet_wrap(~ draws) +
  scale_fill_manual(name = NULL, values = c("First" = "#08519c", "Top five" = "#6baed6")) +
  labs(x = "Share of 10,000 weight vectors (%)", y = NULL) +
  theme_bw(base_size = 9) +
  theme(legend.position = "bottom", panel.grid.minor = element_blank(), panel.grid.major.y = element_blank())
fig_mc
ggsave("output/figures/fig_monte_carlo_shares.png", fig_mc, width = 6.3, height = 3.8, dpi = 300, bg = "white")
