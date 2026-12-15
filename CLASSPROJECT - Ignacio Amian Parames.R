# ==============================================================================
# UCLA Extension - Exploratory Data Analysis and Visualization (COM SCI X 450.2)
# Final Project: European Football Transfer Market Analysis
# Student: Ignacio Amian Parames
# ==============================================================================

# ------------------------------------------------------------------------------
# STEP 1: ENVIRONMENT SETUP & PACKAGE LOADING
# ------------------------------------------------------------------------------
# Load all required libraries at the top for full reproducibility
library(ggplot2)
library(dplyr)
library(lubridate)
library(corrplot)
library(GGally)
library(RColorBrewer)
library(viridis)
library(cluster)
library(sf)
library(spData)
library(countrycode)

# ==============================================================================
# STEP 2: DATA ACQUISITION, MERGING & AUDIT
# ==============================================================================

# 1. Import both raw CSV datasets (must be in the active working directory)
transfers_raw <- read.csv("transfers.csv", header = TRUE, stringsAsFactors = FALSE)
players_raw <- read.csv("players.csv", header = TRUE, stringsAsFactors = FALSE)

dim(transfers_raw)
dim(players_raw)

# 2. Select key player attributes from players.csv before merging
players_sub <- players_raw[, c("player_id", "country_of_citizenship", "date_of_birth",
                               "position", "sub_position", "foot", "height_in_cm")]

# 3. Combine datasets using a SQL left outer join (Lecture 6)
df_raw <- merge(x = transfers_raw,
                y = players_sub,
                by = "player_id",
                all.x = TRUE)

# 4. Inspect combined dataset structure, dimensions, and preview
dim(df_raw)
names(df_raw)
str(df_raw)
head(df_raw, 6)

# 5. Summary statistics and missingness audit
summary(df_raw)
colSums(is.na(df_raw))
round(colMeans(is.na(df_raw)) * 100, 2)  # Percentage of NAs per column

# 6. Check empty strings "" and zero fees/valuations
sum(df_raw$transfer_fee == 0, na.rm = TRUE)
sum(df_raw$market_value_in_eur == 0, na.rm = TRUE)
sum(df_raw$position == "" | is.na(df_raw$position))
sum(df_raw$foot == "" | is.na(df_raw$foot))
table(df_raw$position, useNA = "ifany")
table(df_raw$foot, useNA = "ifany")

# Audit Notes:
# - Combined raw data contains 175,165 observations and 16 variables.
# - transfer_fee has 35.12% NAs and 96,085 zero-fee deals (free agents/loans).
# - market_value_in_eur has 38.91% NAs; foot has 9,755 blank strings "".
# - height_in_cm contains implausible minimum values (e.g., 17 cm) requiring cleaning.

# ==============================================================================
# STEP 3: DATA CLEANING, NA MANAGEMENT & TRANSFORMATION PIPELINE
# ==============================================================================

# Make a working copy so df_raw remains untouched
df_clean <- df_raw

# 1. Standardize empty strings "" and "Missing" labels into proper NAs
df_clean$foot[df_clean$foot == ""] <- NA
df_clean$position[df_clean$position == "" | df_clean$position == "Missing"] <- NA
df_clean$sub_position[df_clean$sub_position == ""] <- NA
df_clean$date_of_birth[df_clean$date_of_birth == ""] <- NA
df_clean$country_of_citizenship[df_clean$country_of_citizenship == ""] <- NA

# 2. Audit and fix impossible height anomalies (e.g., min height = 17 cm)
df_clean[which(df_clean$height_in_cm < 140), c("player_name", "position", "height_in_cm")]
df_clean$height_in_cm[df_clean$height_in_cm < 140] <- NA

# 3. Parse and cast date strings into proper Date format (lubridate)
df_clean$transfer_date <- ymd(df_clean$transfer_date)
df_clean$dob <- ymd(substr(df_clean$date_of_birth, 1, 10))

# Filter out future pre-agreed placeholder transfers beyond 2026
sum(year(df_clean$transfer_date) > 2026, na.rm = TRUE)
df_clean <- df_clean[!is.na(df_clean$transfer_date) & year(df_clean$transfer_date) <= 2026, ]

# 4. Cast categorical variables into factors with clean levels (Lecture 2)
df_clean$position <- factor(df_clean$position,
                            levels = c("Attack", "Midfield", "Defender", "Goalkeeper"))
df_clean$foot <- factor(df_clean$foot,
                        levels = c("right", "left", "both"),
                        labels = c("Right", "Left", "Both"))

# 5. Missing Data Audit (Lecture 8: check if NAs in transfer_fee vary by position/height)
na_fee <- is.na(df_clean$transfer_fee)
round(prop.table(table(df_clean$position, na_fee), margin = 1), 3)
t.test(df_clean$height_in_cm ~ na_fee)

# ==============================================================================
# STEP 4: FEATURE ENGINEERING
# ==============================================================================

# 1. Calculate player age at exact moment of transfer
df_clean$age_at_transfer <- as.numeric(difftime(df_clean$transfer_date, df_clean$dob, units = "days")) / 365.25
df_clean$age_at_transfer[df_clean$age_at_transfer < 14 | df_clean$age_at_transfer > 45] <- NA

# 2. Extract temporal features: year, month, and transfer window
df_clean$transfer_year <- year(df_clean$transfer_date)
df_clean$transfer_month <- month(df_clean$transfer_date)

window_vec <- rep("Other/Mid-Season", nrow(df_clean))
window_vec[df_clean$transfer_month %in% c(6, 7, 8, 9)] <- "Summer"
window_vec[df_clean$transfer_month %in% c(1, 2)] <- "Winter"
df_clean$window <- factor(window_vec, levels = c("Summer", "Winter", "Other/Mid-Season"))
remove(window_vec)

# 3. Create transfer type indicator (Paid vs. Free/Loan vs. Undisclosed NA)
type_vec <- rep(NA, nrow(df_clean))
type_vec[!is.na(df_clean$transfer_fee) & df_clean$transfer_fee > 0] <- "Paid Transfer"
type_vec[!is.na(df_clean$transfer_fee) & df_clean$transfer_fee == 0] <- "Free / Loan (0 EUR)"
df_clean$transfer_type <- factor(type_vec, levels = c("Paid Transfer", "Free / Loan (0 EUR)"))
remove(type_vec)

# 4. Build analytical subset of complete PAID transfers with known market value
transfers_paid <- df_clean[!is.na(df_clean$transfer_fee) & df_clean$transfer_fee > 0 &
                             !is.na(df_clean$market_value_in_eur) & df_clean$market_value_in_eur > 0 &
                             !is.na(df_clean$age_at_transfer) &
                             !is.na(df_clean$position), ]

# 5. Financial & Valuation Features on transfers_paid
transfers_paid$fee_m <- transfers_paid$transfer_fee / 1e6                # Fee in Millions EUR
transfers_paid$market_val_m <- transfers_paid$market_value_in_eur / 1e6  # Market value in Millions EUR
transfers_paid$overpay_m <- transfers_paid$fee_m - transfers_paid$market_val_m
transfers_paid$fee_to_value_ratio <- transfers_paid$transfer_fee / transfers_paid$market_value_in_eur

# Binary target for Logistic Regression: 1 if club paid strictly above market value
transfers_paid$is_overpaid <- ifelse(transfers_paid$transfer_fee > transfers_paid$market_value_in_eur, 1, 0)
transfers_paid$overpaid_factor <- factor(transfers_paid$is_overpaid,
                                         levels = c(0, 1),
                                         labels = c("Fair/Discount", "Overpaid"))

# Ordered Spending Tier factor (Lecture 2 & HW2 style indexing)
tier <- c()
tier[transfers_paid$fee_m < 1] <- "Low (<1M)"
tier[transfers_paid$fee_m >= 1 & transfers_paid$fee_m < 10] <- "Medium (1M-10M)"
tier[transfers_paid$fee_m >= 10 & transfers_paid$fee_m < 30] <- "High (10M-30M)"
tier[transfers_paid$fee_m >= 30] <- "Blockbuster (30M+)"
transfers_paid$spending_tier <- factor(tier,
                                       levels = c("Low (<1M)", "Medium (1M-10M)",
                                                  "High (10M-30M)", "Blockbuster (30M+)"))
remove(tier)

# Log transformations to fix right-skewness (Lecture 4 & HW2 Q7)
transfers_paid$log_fee <- log(transfers_paid$fee_m)
transfers_paid$log_market_val <- log(transfers_paid$market_val_m)

# 6. Map major destination clubs into Europe's Big 5 Leagues dynamically
pl_clubs <- c("Chelsea", "Manchester City", "Manchester United", "Arsenal", "Liverpool",
              "Tottenham", "Newcastle", "West Ham", "Aston Villa", "Everton", "Leicester",
              "Wolves", "Brighton", "Crystal Palace", "Southampton", "Leeds", "Fulham",
              "Brentford", "Nottingham Forest", "Bournemouth")

laliga_clubs <- c("Real Madrid", "FC Barcelona", "Atlético Madrid", "Sevilla FC",
                  "Valencia", "Villarreal", "Real Sociedad", "Athletic Bilbao",
                  "Real Betis", "Celta de Vigo", "Getafe", "Espanyol", "Osasuna", "Mallorca")

seriea_clubs <- c("Juventus", "Inter", "AC Milan", "Napoli", "AS Roma", "Lazio",
                  "Atalanta", "Fiorentina", "Torino", "Bologna", "Udinese", "Sassuolo",
                  "Sampdoria", "Genoa")

bundes_clubs <- c("Bayern Munich", "Borussia Dortmund", "RB Leipzig", "Bayer Leverkusen",
                  "VfL Wolfsburg", "Borussia Mönchengladbach", "Eintracht Frankfurt",
                  "FC Schalke 04", "VfB Stuttgart", "TSG Hoffenheim", "SC Freiburg",
                  "Hertha BSC", "Werder Bremen")

ligue1_clubs <- c("Paris SG", "AS Monaco", "Olympique Lyon", "Olympique Marseille",
                  "LOSC Lille", "OGC Nice", "Stade Rennais", "RC Lens", "FC Nantes",
                  "Montpellier", "Stade Reims", "RC Strasbourg")

league_vec <- rep("Other Leagues", nrow(transfers_paid))
league_vec[transfers_paid$to_club_name %in% pl_clubs] <- "Premier League (ENG)"
league_vec[transfers_paid$to_club_name %in% laliga_clubs] <- "LaLiga (ESP)"
league_vec[transfers_paid$to_club_name %in% seriea_clubs] <- "Serie A (ITA)"
league_vec[transfers_paid$to_club_name %in% bundes_clubs] <- "Bundesliga (GER)"
league_vec[transfers_paid$to_club_name %in% ligue1_clubs] <- "Ligue 1 (FRA)"

transfers_paid$dest_league <- factor(league_vec,
                                     levels = c("Premier League (ENG)", "LaLiga (ESP)",
                                                "Serie A (ITA)", "Bundesliga (GER)",
                                                "Ligue 1 (FRA)", "Other Leagues"))
remove(pl_clubs, laliga_clubs, seriea_clubs, bundes_clubs, ligue1_clubs, league_vec)

# Binary indicator for Premier League destination (used in modeling)
transfers_paid$is_premier <- ifelse(transfers_paid$dest_league == "Premier League (ENG)", 1, 0)

# Verify updated dataset dimensions and summaries
dim(df_clean)
dim(transfers_paid)
table(transfers_paid$dest_league)
summary(transfers_paid[, c("fee_m", "market_val_m", "overpay_m", "fee_to_value_ratio",
                           "age_at_transfer", "position", "window", "spending_tier", "overpaid_factor")])

# ==============================================================================
# STEP 5: UNIVARIATE EXPLORATION (8 VISUALIZATIONS)
# ==============================================================================

# --- Plot 1: Distribution of Paid Transfer Fees (Histogram + Kernel Density) ---
hist(transfers_paid$fee_m,
     breaks = 50,
     freq = FALSE,
     col = "steelblue",
     border = "white",
     las = 1,
     main = "Inequality in the Transfer Market: Paid Transfer Fees",
     xlab = "Transfer Fee (Million EUR)",
     ylab = "Density")
lines(density(transfers_paid$fee_m), col = "darkred", lwd = 2)
abline(v = median(transfers_paid$fee_m), col = "darkgreen", lwd = 2, lty = 2)
abline(v = mean(transfers_paid$fee_m), col = "orange", lwd = 2, lty = 3)
legend("topright",
       legend = c("Kernel Density",
                  paste("Median:", round(median(transfers_paid$fee_m), 2), "M EUR"),
                  paste("Mean:", round(mean(transfers_paid$fee_m), 2), "M EUR")),
       col = c("darkred", "darkgreen", "orange"), lwd = 2, lty = c(1, 2, 3))
# Interpretation: Heavily right-skewed distribution; median fee is 1.50M EUR while
# rare superstar transfers pull the mean up to 5.05M EUR.

# --- Plot 2: Log-Transformed Fees vs. Theoretical Normal Curve (Lecture 8) ---
hist(transfers_paid$log_fee,
     breaks = 35,
     freq = FALSE,
     col = "lightblue",
     border = "white",
     las = 1,
     main = "Log(Transfer Fee) vs. Theoretical Normal Distribution",
     xlab = "Log(Transfer Fee in Million EUR)",
     ylab = "Density")
lines(density(transfers_paid$log_fee), col = "navy", lwd = 2)
curve(dnorm(x, mean = mean(transfers_paid$log_fee), sd = sd(transfers_paid$log_fee)),
      add = TRUE, col = "red", lwd = 2, lty = 2)
legend("topleft",
       legend = c("Empirical Log Density", "Theoretical Normal Curve"),
       col = c("navy", "red"), lwd = 2, lty = c(1, 2))
# Interpretation: Applying a natural log transformation normalizes the extreme right
# skew, aligning closely with a theoretical bell curve for linear modeling.

# --- Plot 3: Overpayment vs. Discount Distribution (Market Efficiency) ---
hist(transfers_paid$overpay_m[transfers_paid$overpay_m >= -20 & transfers_paid$overpay_m <= 20],
     breaks = 40,
     col = "mediumpurple3",
     border = "white",
     las = 1,
     main = "Market Efficiency: Overpayment vs. Discount (-20M to +20M)",
     xlab = "Transfer Fee minus Market Value (Million EUR)",
     ylab = "Number of Transfers")
abline(v = 0, col = "red", lwd = 2, lty = 2)
abline(v = median(transfers_paid$overpay_m), col = "gold", lwd = 2, lty = 1)
legend("topright",
       legend = c("Exact Market Value (0M)",
                  paste("Median:", round(median(transfers_paid$overpay_m), 2), "M EUR")),
       col = c("red", "gold"), lwd = 2, lty = c(2, 1))
# Interpretation: Most deals cluster tightly around fair market value (median -0.05M EUR),
# with a slight positive tail where clubs pay premiums above valuation.

# --- Plot 4: Horizontal Boxplot with Dynamic Outliers ---
top_outliers <- transfers_paid[order(transfers_paid$fee_m, decreasing = TRUE)[1:3], ]
outlier_labels <- paste0(top_outliers$player_name, " (", round(top_outliers$fee_m, 1), "M)")

boxplot(transfers_paid$fee_m,
        horizontal = TRUE,
        col = "gold",
        ylim = c(0, max(transfers_paid$fee_m) * 1.15),
        main = "Transfer Fee Outliers (Top 3 Record Deals)",
        xlab = "Transfer Fee (Million EUR)")
text(x = top_outliers$fee_m,
     y = c(1.22, 0.78, 1.22),
     labels = outlier_labels,
     cex = 0.75,
     col = "darkred",
     font = 2)
# Interpretation: Automatically highlights the top record outliers (Neymar 222M,
# Kylian Mbappe 180M, Ousmane Dembele 148M) far above the interquartile box (0.5M-5.0M).

# --- Plot 5: Market Segmentation by Financial Spending Tier ---
tier_pct <- round(prop.table(table(transfers_paid$spending_tier)) * 100, 1)
bp <- barplot(table(transfers_paid$spending_tier),
              col = viridis(4, direction = -1),
              ylim = c(0, max(table(transfers_paid$spending_tier)) * 1.20),
              las = 1,
              cex.names = 0.85,  # Shrinks x-axis labels slightly so all 4 appear
              main = "Market Tiers: Most Transfers Are Below 10M EUR",
              xlab = "Financial Spending Tier",
              ylab = "Number of Paid Transfers")
text(x = bp,
     y = table(transfers_paid$spending_tier),
     labels = paste0(table(transfers_paid$spending_tier), "\n(", tier_pct, "%)"),
     pos = 3,
     cex = 0.8)
# Interpretation: 85.8% of paid transfers cost under 10M EUR, while Blockbuster
# signings (30M+) represent only 3.1% (507 deals) of total market volume.

# --- Plot 6: Career Prime Window - Player Age at Transfer ---
hist(transfers_paid$age_at_transfer,
     breaks = 25,
     col = "darkseagreen3",
     border = "white",
     las = 1,
     main = "When Do Clubs Buy? Player Age at Transfer",
     xlab = "Player Age (Years)",
     ylab = "Number of Paid Transfers")
abline(v = mean(transfers_paid$age_at_transfer), col = "blue", lwd = 2, lty = 1)
abline(v = median(transfers_paid$age_at_transfer), col = "red", lwd = 2, lty = 2)
legend("topright",
       legend = c(paste("Mean:", round(mean(transfers_paid$age_at_transfer), 2), "yrs"),
                  paste("Median:", round(median(transfers_paid$age_at_transfer), 2), "yrs")),
       col = c("blue", "red"), lwd = 2, lty = c(1, 2))
# Interpretation: Paid transfers peak sharply between ages 21.5 and 26 (median 23.6 yrs),
# dropping steeply after age 28 when resale value diminishes.

# --- Plot 7: Transfer Volume by Field Position (ggplot2) ---
ggplot(transfers_paid, aes(x = position, fill = position)) +
  geom_bar(show.legend = FALSE) +
  geom_text(stat = "count", aes(label = after_stat(count)), vjust = -0.4, size = 3.8) +
  scale_fill_brewer(palette = "Set2") +
  ylim(0, max(table(transfers_paid$position)) * 1.12) +
  labs(title = "Paid Market Activity by Player Field Position",
       subtitle = "Attacking players drive the highest volume of paid transactions",
       x = "Field Position",
       y = "Number of Paid Transfers") +
  theme_minimal(base_size = 12)
# Interpretation: Attackers account for the largest share of paid transfers (5,692),
# whereas Goalkeepers (1,099) represent under 7% due to lower squad rotation.

# --- Plot 8: Share of Paid Transfers by Transfer Window (Pie Chart - Lecture 3) ---
win_counts <- table(transfers_paid$window)
win_pct <- round(prop.table(win_counts) * 100, 1)
win_labels <- paste0(names(win_counts), "\n(", win_pct, "%)")
pie(win_counts,
    labels = win_labels,
    col = brewer.pal(3, "Pastel1"),
    main = "Seasonality of Transfers: Summer vs. Winter Window")
# Interpretation: Nearly 70% of paid transfers occur during the Summer window,
# compared to 28.4% in the Winter mid-season window.

# ==============================================================================
# STEP 6: BIVARIATE, MULTIVARIATE & GEOSPATIAL EDA (9 VISUALIZATIONS)
# ==============================================================================

# --- Plot 9: Historical Transfer Market Inflation (2005 - 2025) ---
yearly_spend <- aggregate(fee_m ~ transfer_year,
                          data = transfers_paid[transfers_paid$transfer_year >= 2005 &
                                                  transfers_paid$transfer_year <= 2025, ],
                          FUN = sum)

par(mar = c(5, 5.5, 4, 2), mgp = c(4, 1, 0))
plot(yearly_spend$transfer_year, yearly_spend$fee_m,
     type = "b",
     pch = 19,
     lwd = 2,
     col = "navy",
     las = 1,
     main = "Total Transfer Spending Over Time (2005 - 2025)",
     xlab = "Transfer Year",
     ylab = "Total Annual Spending (Million EUR)")
abline(v = 2020, col = "red", lty = 2, lwd = 1.5)
text(x = 2019.6, y = max(yearly_spend$fee_m) * 0.9,
     labels = "COVID-19\nShock (2020)", pos = 2, col = "red", cex = 0.8, font = 2)
par(mar = c(5, 4, 4, 2), mgp = c(3, 1, 0))
# Interpretation: Annual spending surged from under 500M EUR in 2005-2010 to over
# 7B EUR in 2019, contracted sharply during COVID-19 (2020-2021), and rebounded past 12B EUR.

# --- Plot 10: Non-Linear Age Curve (Age vs. Mean Fee with Smooth Spline - Lecture 5) ---
age_curve <- aggregate(fee_m ~ round(age_at_transfer), data = transfers_paid, FUN = mean)
names(age_curve) <- c("age", "mean_fee")
age_curve <- age_curve[age_curve$age >= 17 & age_curve$age <= 35, ]

plot(age_curve$age, age_curve$mean_fee,
     pch = 19,
     col = "steelblue",
     las = 1,
     main = "The Career Value Curve: Average Transfer Fee by Age",
     xlab = "Player Age at Transfer (Years)",
     ylab = "Average Transfer Fee (Million EUR)")
lines(smooth.spline(age_curve$age, age_curve$mean_fee, spar = 0.6), col = "darkred", lwd = 2.5)
legend("topright",
       legend = c("Observed Age Average", "Smooth Spline Trend"),
       col = c("steelblue", "darkred"), pch = c(19, NA), lty = c(NA, 1), lwd = 2)
# Interpretation: Clear inverted-U curve peaking around ages 24-26 (~5.5M EUR)
# and declining steadily after age 27, motivating a quadratic age term in regression.

# --- Plot 11: Multivariate Scatterplot (Market Value vs. Fee Colored by Age) ---
ggplot(transfers_paid[transfers_paid$market_val_m <= 100 & transfers_paid$fee_m <= 120, ],
       aes(x = market_val_m, y = fee_m, color = age_at_transfer)) +
  geom_point(alpha = 0.45, size = 1.6) +
  geom_abline(intercept = 0, slope = 1, color = "red", linetype = "dashed", linewidth = 1) +
  scale_color_viridis_c(option = "C", direction = -1) +
  labs(title = "Transfer Fee vs. Estimated Market Value (Colored by Player Age)",
       subtitle = "Points above the red dashed line (y = x) represent overpaid transfers",
       x = "Estimated Market Value (Million EUR)",
       y = "Actual Transfer Fee Paid (Million EUR)",
       color = "Age (Yrs)") +
  theme_minimal(base_size = 12)
# Interpretation: Younger players (yellow/orange) frequently sit above the y = x
# line (clubs pay growth premiums), whereas older players (purple) trade at discounts.

# --- Plot 12: Big 5 European Leagues by Position (Grouped Barplot - Lecture 3) ---
big5 <- transfers_paid[transfers_paid$dest_league != "Other Leagues", ]
big5$dest_league <- droplevels(big5$dest_league)
league_pos_mean <- aggregate(fee_m ~ position + dest_league, data = big5, FUN = mean)
league_matrix <- xtabs(fee_m ~ position + dest_league, data = league_pos_mean)

par(mar = c(8.5, 4.5, 4, 2))
barplot(league_matrix,
        beside = TRUE,
        col = brewer.pal(4, "Set2"),
        las = 2,
        cex.names = 0.85,
        ylim = c(0, max(league_matrix) * 1.2),
        main = "Average Transfer Fee by Position\nAcross Europe's Big 5 Leagues",
        ylab = "Average Fee (Million EUR)")
legend("topright",
       legend = rownames(league_matrix),
       fill = brewer.pal(4, "Set2"),
       cex = 0.85)
par(mar = c(5, 4, 4, 2))
# Interpretation: Premier League clubs spend substantially more across every position,
# with average defender and goalkeeper fees exceeding attacker averages in other leagues.

# --- Plot 13: Violin + Boxplot of Fee-to-Value Ratio by Field Position (Lecture 8) ---
ggplot(transfers_paid[transfers_paid$fee_to_value_ratio <= 5, ],
       aes(x = position, y = fee_to_value_ratio, fill = position)) +
  geom_violin(alpha = 0.65, trim = FALSE) +
  geom_boxplot(width = 0.14, fill = "white", outlier.shape = NA) +
  geom_hline(yintercept = 1, color = "red", linetype = "dashed", linewidth = 0.9) +
  scale_fill_brewer(palette = "Pastel1") +
  labs(title = "Do Clubs Overpay More for Attackers? Fee-to-Value Ratio by Position",
       subtitle = "Ratio > 1.0 (above red line) indicates paying more than market valuation",
       x = "Field Position",
       y = "Fee-to-Market-Value Ratio") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "none")
# Interpretation: Attackers exhibit the highest median and upper-quartile fee-to-value
# ratio, confirming an offensive "goal-scorer premium" in transfer negotiations.

# --- Plot 14: Dual Kernel Density Curves (Summer vs. Winter - Lecture 2) ---
summer_op <- transfers_paid$overpay_m[transfers_paid$window == "Summer" &
                                        abs(transfers_paid$overpay_m) <= 15]
winter_op <- transfers_paid$overpay_m[transfers_paid$window == "Winter" &
                                        abs(transfers_paid$overpay_m) <= 15]
dens_summer <- density(summer_op)
dens_winter <- density(winter_op)

plot(dens_summer,
     col = "navy",
     lwd = 2.5,
     xlim = c(-12, 12),
     ylim = c(0, max(c(dens_summer$y, dens_winter$y)) * 1.1),
     las = 1,
     main = "Panic Buying? Overpayment Density in Summer vs. Winter",
     xlab = "Overpayment: Fee minus Market Value (Million EUR)",
     ylab = "Density")
lines(dens_winter, col = "firebrick", lwd = 2.5, lty = 2)
abline(v = 0, col = "gray30", lwd = 1.5, lty = 3)
rug(winter_op, col = rgb(0.7, 0.1, 0.1, 0.25), side = 1)
legend("topright",
       legend = c(paste0("Summer (Mean Overpay: ", round(mean(transfers_paid$overpay_m[transfers_paid$window == "Summer"]), 2), "M)"),
                  paste0("Winter (Mean Overpay: ", round(mean(transfers_paid$overpay_m[transfers_paid$window == "Winter"]), 2), "M)")),
       col = c("navy", "firebrick"), lwd = 2.5, lty = c(1, 2), cex = 0.85)
# Interpretation: Both windows center tightly near zero, though Summer transfers
# display slightly heavier right tails driven by marquee blockbuster signings.

# --- Plot 15: Ordered Cleveland Dotplot of Top 15 Spending Clubs (Lecture 1 / HW1) ---
club_spend <- aggregate(fee_m ~ to_club_name, data = transfers_paid, FUN = sum)
top15_clubs <- club_spend[order(club_spend$fee_m, decreasing = TRUE)[1:15], ]
top15_clubs <- top15_clubs[order(top15_clubs$fee_m), ]  # Ascending for bottom-to-top dotchart

dotchart(top15_clubs$fee_m,
         labels = top15_clubs$to_club_name,
         pch = 19,
         col = "darkblue",
         cex = 0.85,
         main = "Top 15 Highest-Spending Football Clubs (Cumulative Fees)",
         xlab = "Total Cumulative Transfer Spending (Million EUR)")
# Interpretation: Chelsea (~3.0B EUR), Man City, Man Utd, and PSG lead global
# cumulative spending, with 7 of the top 15 clubs belonging to the Premier League.

# --- Plot 16: Correlation Matrix Heatmap (corrplot - Lecture 6) ---
num_vars <- transfers_paid[, c("log_fee", "log_market_val", "overpay_m",
                               "fee_to_value_ratio", "age_at_transfer",
                               "height_in_cm", "transfer_year")]
cor_matrix <- cor(num_vars, use = "complete.obs")
round(cor_matrix, 2)

corrplot(cor_matrix,
         method = "ellipse",
         type = "upper",
         tl.col = "black",
         tl.cex = 0.85,
         title = "Correlation Matrix of Key Transfer & Player Metrics",
         mar = c(0, 0, 2, 0))
# Interpretation: log_fee and log_market_val show a strong positive correlation (r ~ 0.80),
# while physical height shows virtually zero correlation with transfer pricing.

# --- Plot 17: Global Talent Export Map (Choropleth World Map - Lecture 7 / HW3 Q9) ---
data("world")
nation_spend <- aggregate(fee_m ~ country_of_citizenship, data = transfers_paid, FUN = sum)
nation_spend$iso3c <- countrycode(nation_spend$country_of_citizenship,
                                  origin = "country.name",
                                  destination = "iso3c")
# Handle UK constituent nations (England, Scotland, Wales, Northern Ireland -> GBR)
uk_nations <- c("England", "Scotland", "Wales", "Northern Ireland")
uk_total <- sum(nation_spend$fee_m[nation_spend$country_of_citizenship %in% uk_nations], na.rm = TRUE)
nation_clean <- nation_spend[!is.na(nation_spend$iso3c), c("iso3c", "fee_m")]
nation_clean <- rbind(nation_clean, data.frame(iso3c = "GBR", fee_m = uk_total))
nation_clean <- aggregate(fee_m ~ iso3c, data = nation_clean, FUN = sum)

world$iso3c <- countrycode(world$iso_a2, origin = "iso2c", destination = "iso3c")
world_transfers <- merge(world, nation_clean, by = "iso3c", all.x = TRUE)

ggplot(data = world_transfers) +
  geom_sf(aes(fill = fee_m), color = "gray40", size = 0.15) +
  scale_fill_viridis_c(option = "B", direction = -1, trans = "log10", na.value = "gray92") +
  labs(title = "Global Football Talent Exports: Cumulative Transfer Value by Nationality",
       subtitle = "Log10 scale highlights Brazil, France, Spain, England, and Argentina as top exporters",
       fill = "Total Fees\n(Million EUR, Log10)") +
  theme_minimal(base_size = 11)
# Interpretation: Brazil, France, Spain, England, and Argentina dominate global
# football talent exports in cumulative transfer value.

# ==============================================================================
# STEP 7: DESCRIPTIVE STATISTICAL MODELING
# ==============================================================================

# ------------------------------------------------------------------------------
# Model 1: Multiple Linear Regression (Predicting Log Transfer Fee)
# Includes quadratic age term I(age^2) as identified in Plot 10 (Lecture 5)
# ------------------------------------------------------------------------------
m_linear <- lm(log_fee ~ log_market_val + age_at_transfer + I(age_at_transfer^2) +
                 position + window + is_premier + transfer_year,
               data = transfers_paid)

summary(m_linear)

# 4 Standard Regression Diagnostic Plots (Lecture 4 / HW3 Q6)
par(mfrow = c(2, 2), mar = c(4.5, 5, 3, 1.5))
plot(m_linear, pch = 16, cex = 0.4, col = rgb(0.2, 0.4, 0.6, 0.3), id.n = 0)
par(mfrow = c(1, 1), mar = c(5, 4, 4, 2))
# Interpretation: Model explains 70.14% of log transfer fee variance (R2 = 0.7014,
# p < 2.2e-16). Market valuation, quadratic age, attacking position, and Premier
# League destination (+0.554 log-fee premium) are all highly significant.

# ------------------------------------------------------------------------------
# Model 2: Logistic Regression (Predicting Probability of Overpaying: is_overpaid)
# ------------------------------------------------------------------------------
m_logit <- glm(is_overpaid ~ log_market_val + age_at_transfer + position +
                 window + is_premier + transfer_year,
               data = transfers_paid,
               family = binomial)

summary(m_logit)

# Convert log-odds coefficients into interpretable Odds Ratios (Lecture 6)
round(exp(coef(m_logit)), 3)

# Confusion Matrix & Classification Accuracy at 0.50 cutoff (HW3 Q8)
pred_prob <- predict(m_logit, type = "response")
pred_class <- ifelse(pred_prob >= 0.50, 1, 0)
conf_matrix <- table(Actual = transfers_paid$is_overpaid, Predicted = pred_class)
conf_matrix
round(sum(diag(conf_matrix)) / sum(conf_matrix) * 100, 2)  # Overall accuracy %
# Interpretation: Premier League buyers have 3.58x higher odds of overpaying
# (OR = 3.578, p < 2e-16), while each additional year of player age reduces
# overpayment odds by 15.3% (OR = 0.847). Overall accuracy is 64.27%.

# ------------------------------------------------------------------------------
# Model 3: K-Means Clustering (Segmenting Transfer Archetypes - Lecture 8)
# ------------------------------------------------------------------------------
set.seed(450)  # Reproducible seed
cluster_vars <- transfers_paid[, c("log_fee", "log_market_val", "age_at_transfer", "fee_to_value_ratio")]
# Cap extreme ratio outliers at 99th percentile before scaling so clusters stay balanced
cluster_vars$fee_to_value_ratio <- pmin(cluster_vars$fee_to_value_ratio,
                                        quantile(cluster_vars$fee_to_value_ratio, 0.99))
cluster_scaled <- scale(cluster_vars)

km_res <- kmeans(cluster_scaled, centers = 3, nstart = 25)
transfers_paid$cluster <- factor(km_res$cluster,
                                 labels = c("Cluster 1", "Cluster 2", "Cluster 3"))

# Profile each cluster using original unscaled metrics
aggregate(cbind(fee_m, market_val_m, overpay_m, fee_to_value_ratio, age_at_transfer) ~ cluster,
          data = transfers_paid,
          FUN = function(x) round(mean(x), 2))
table(transfers_paid$cluster)

# Visualize K-Means Clusters (Market Value vs. Fee on Log Scale)
ggplot(transfers_paid, aes(x = log_market_val, y = log_fee, color = cluster)) +
  geom_point(alpha = 0.35, size = 1.4) +
  geom_abline(intercept = 0, slope = 1, color = "black", linetype = "dashed", linewidth = 0.9) +
  scale_color_brewer(palette = "Set1") +
  labs(title = "Transfer Market Archetypes: K-Means Clustering (k = 3)",
       subtitle = "Segmentation based on fee, market value, age, and overpayment ratio",
       x = "Log(Market Value in Million EUR)",
       y = "Log(Transfer Fee in Million EUR)",
       color = "Market Segment") +
  theme_minimal(base_size = 12)
# Interpretation: K-means reveals three distinct market segments: (1) Modest/Fair-Value
# deals (N = 8,238, mean fee 0.68M), (2) Established Stars (N = 7,445, mean fee 9.96M),
# and (3) High-Premium Young Prospects (N = 756, mean age 20.7 yrs, 12.86x value ratio).