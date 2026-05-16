# =============================================
# THESIS ANALYSIS - LOADING PACKAGES
# =============================================
library(quantmod)
library(readxl)
library(dplyr)
library(lubridate)
library(ggplot2)
library(sandwich)
library(lmtest)
library(broom)
library(stargazer)
library(tidyr)


# =============================================
# LOADING BAUER-SWANSON SHOCK SERIES
# =============================================
shocks_raw <- read_excel(
  "data/monetary-policy-surprises-data.xlsx",
  sheet = "FOMC (update 2023)"
)

colnames(shocks_raw)
head(shocks_raw)


# =============================================
# CLEANING THE SHOCK SERIES
# =============================================
shocks <- shocks_raw %>%
  transmute(
    date     = as.Date(Date),
    mps_raw  = as.numeric(MPS),
    mps_orth = as.numeric(MPS_ORTH)
  ) %>%
  filter(
    date >= as.Date("2006-05-01"),
    date <= as.Date("2023-12-31")
  ) %>%
  filter(!is.na(mps_orth))

# Check the result
dim(shocks)
head(shocks)
summary(shocks)


# =============================================
# DOWNLOADING PRICE DATA FROM YAHOO FINANCE
# =============================================
start_date <- as.Date("2006-05-01")
end_date   <- as.Date("2023-12-31")

getSymbols("ITB",   src="yahoo", from=start_date, to=end_date)
getSymbols("XHB",   src="yahoo", from=start_date, to=end_date)
getSymbols("VNQ",   src="yahoo", from=start_date, to=end_date)
getSymbols("^GSPC", src="yahoo", from=start_date, to=end_date)
getSymbols("^VIX",  src="yahoo", from=start_date, to=end_date)

# Build individual dataframes first
df_ITB   <- data.frame(date = index(ITB),   ITB   = as.numeric(Ad(ITB)))
df_XHB   <- data.frame(date = index(XHB),   XHB   = as.numeric(Ad(XHB)))
df_VNQ   <- data.frame(date = index(VNQ),   VNQ   = as.numeric(Ad(VNQ)))
df_SP500 <- data.frame(date = index(GSPC),  SP500 = as.numeric(Ad(GSPC)))
df_VIX   <- data.frame(date = index(VIX),   VIX   = as.numeric(Ad(VIX)))

# Merge them all by date — only keeps days where ALL exist
prices <- df_ITB %>%
  inner_join(df_XHB,   by = "date") %>%
  inner_join(df_VNQ,   by = "date") %>%
  inner_join(df_SP500, by = "date") %>%
  inner_join(df_VIX,   by = "date")

# Check
dim(prices)
head(prices)


# =============================================
# COMPUTING DAILY LOG RETURNS
# =============================================
returns <- prices %>%
  arrange(date) %>%
  mutate(
    r_ITB   = c(NA, diff(log(ITB))),
    r_XHB   = c(NA, diff(log(XHB))),
    r_VNQ   = c(NA, diff(log(VNQ))),
    r_SP500 = c(NA, diff(log(SP500))),
    d_VIX   = c(NA, diff(VIX))
  )

# =============================================
# COMPUTING ABNORMAL RETURNS
# =============================================
returns <- returns %>%
  mutate(
    ar_ITB = r_ITB - r_SP500,
    ar_XHB = r_XHB - r_SP500,
    ar_VNQ = r_VNQ - r_SP500
  )

# =============================================
# MERGING SHOCKS WITH RETURNS ON FOMC DATES
# =============================================
event_data <- merge(shocks, returns, by = "date", all.x = TRUE)

# Check
dim(event_data)
sum(is.na(event_data$ar_ITB))
head(event_data %>% select(date, mps_orth, r_ITB, r_SP500, ar_ITB))



# =============================================
# REGRESSION 1: MAIN SPECIFICATION
# AR(ITB) = alpha + beta * MPS_orth + epsilon
# =============================================
reg1 <- lm(ar_ITB ~ mps_orth, data = event_data)
summary(reg1)
coeftest(reg1, vcov = vcovHC(reg1, type = "HC1"))

# =============================================
# REGRESSION 2: EXTENDED WINDOW (DAY 0 TO DAY +1)
# =============================================
# First, we need to get the next day's abnormal return
# and add it to the event data
returns_lead <- returns %>%
  select(date, ar_ITB_next = ar_ITB, ar_XHB_next = ar_XHB, ar_VNQ_next = ar_VNQ) %>%
  mutate(date = date - 1)  # shift back so "tomorrow's" return aligns with today's date

# But this simple shift doesn't account for weekends/holidays
# Better approach: match each FOMC date to the NEXT trading day
event_data <- event_data %>%
  arrange(date) %>%
  mutate(
    next_trading_day = sapply(date, function(d) {
      future <- returns$date[returns$date > d]
      if (length(future) > 0) return(as.character(future[1]))
      return(NA)
    }),
    next_trading_day = as.Date(next_trading_day)
  )

# Merge next-day returns
next_day <- returns %>% select(date, ar_ITB_next = ar_ITB, 
                               ar_XHB_next = ar_XHB, ar_VNQ_next = ar_VNQ)
event_data <- event_data %>%
  left_join(next_day, by = c("next_trading_day" = "date"))

# Compute cumulative abnormal returns (day 0 + day 1)
event_data <- event_data %>%
  mutate(
    car_ITB = ar_ITB + ar_ITB_next,
    car_XHB = ar_XHB + ar_XHB_next,
    car_VNQ = ar_VNQ + ar_VNQ_next
  )

reg2 <- lm(car_ITB ~ mps_orth, data = event_data)
coeftest(reg2, vcov = vcovHC(reg2, type = "HC1"))

# =============================================
# REGRESSION 3: WITH VIX CONTROL
# =============================================
reg3 <- lm(ar_ITB ~ mps_orth + d_VIX, data = event_data)
coeftest(reg3, vcov = vcovHC(reg3, type = "HC1"))

# =============================================
# REGRESSION 4: XHB (SUPPLY CHAIN BREADTH)
# =============================================
reg4 <- lm(ar_XHB ~ mps_orth, data = event_data)
coeftest(reg4, vcov = vcovHC(reg4, type = "HC1"))

# =============================================
# REGRESSION 5: VNQ (DISCOUNT RATE CHANNEL)
# =============================================
reg5 <- lm(ar_VNQ ~ mps_orth, data = event_data)
coeftest(reg5, vcov = vcovHC(reg5, type = "HC1"))

# =============================================
# REGRESSION 6: RAW SHOCKS (ROBUSTNESS)
# =============================================
reg6 <- lm(ar_ITB ~ mps_raw, data = event_data)
coeftest(reg6, vcov = vcovHC(reg6, type = "HC1"))

# =============================================
# REGRESSION 7: RAW RETURNS, NO MARKET ADJ.
# =============================================
reg7 <- lm(r_ITB ~ mps_orth, data = event_data)
coeftest(reg7, vcov = vcovHC(reg7, type = "HC1"))

# =============================================
# PRINTING MAIN RESULTS TABLE
# =============================================
cat("\n========== MAIN RESULTS ==========\n")
cat("\nReg 1 - ITB (main):\n")
print(coeftest(reg1, vcov = vcovHC(reg1, type = "HC1")))
cat("\nReg 4 - XHB:\n")
print(coeftest(reg4, vcov = vcovHC(reg4, type = "HC1")))
cat("\nReg 5 - VNQ:\n")
print(coeftest(reg5, vcov = vcovHC(reg5, type = "HC1")))


cat("\n========== ALL RESULTS ==========\n")

cat("\nReg 1 - ITB day 0:\n")
print(coeftest(reg1, vcov = vcovHC(reg1, type = "HC1")))

cat("\nReg 2 - ITB day 0 to +1:\n")
print(coeftest(reg2, vcov = vcovHC(reg2, type = "HC1")))

cat("\nReg 3 - ITB with VIX control:\n")
print(coeftest(reg3, vcov = vcovHC(reg3, type = "HC1")))

cat("\nReg 6 - ITB with raw shocks:\n")
print(coeftest(reg6, vcov = vcovHC(reg6, type = "HC1")))

cat("\nReg 7 - ITB raw returns (no market adj):\n")
print(coeftest(reg7, vcov = vcovHC(reg7, type = "HC1")))

# Also check R-squared for all
cat("\n========== R-SQUARED ==========\n")
cat("Reg 1 (ITB, main):     ", round(summary(reg1)$r.squared, 4), "\n")
cat("Reg 2 (ITB, 2-day):    ", round(summary(reg2)$r.squared, 4), "\n")
cat("Reg 3 (ITB, VIX):      ", round(summary(reg3)$r.squared, 4), "\n")
cat("Reg 4 (XHB):           ", round(summary(reg4)$r.squared, 4), "\n")
cat("Reg 5 (VNQ):           ", round(summary(reg5)$r.squared, 4), "\n")
cat("Reg 6 (raw shocks):    ", round(summary(reg6)$r.squared, 4), "\n")
cat("Reg 7 (raw returns):   ", round(summary(reg7)$r.squared, 4), "\n")


# =============================================
# REGRESSIONS 9-10: TWO-DAY WINDOW FOR XHB, VNQ
# =============================================
reg9  <- lm(car_XHB ~ mps_orth, data = event_data)
reg10 <- lm(car_VNQ ~ mps_orth, data = event_data)

# Also run raw shocks for XHB and VNQ (day 0)
reg4b <- lm(ar_XHB ~ mps_raw, data = event_data)
reg5b <- lm(ar_VNQ ~ mps_raw, data = event_data)

cat("\n========== CHANNEL COMPARISON ==========\n")

cat("\nITB 2-day (orth):\n")
print(coeftest(reg2, vcov = vcovHC(reg2, type = "HC1")))

cat("\nXHB 2-day (orth):\n")
print(coeftest(reg9, vcov = vcovHC(reg9, type = "HC1")))

cat("\nVNQ 2-day (orth):\n")
print(coeftest(reg10, vcov = vcovHC(reg10, type = "HC1")))

cat("\n========== RAW SHOCKS (DAY 0) ==========\n")

cat("\nITB raw shock:\n")
print(coeftest(reg6, vcov = vcovHC(reg6, type = "HC1")))

cat("\nXHB raw shock:\n")
print(coeftest(reg4b, vcov = vcovHC(reg4b, type = "HC1")))

cat("\nVNQ raw shock:\n")
print(coeftest(reg5b, vcov = vcovHC(reg5b, type = "HC1")))

cat("\n========== R-SQUARED ==========\n")
cat("ITB 2-day:  ", round(summary(reg2)$r.squared, 4), "\n")
cat("XHB 2-day:  ", round(summary(reg9)$r.squared, 4), "\n")
cat("VNQ 2-day:  ", round(summary(reg10)$r.squared, 4), "\n")
cat("ITB raw:    ", round(summary(reg6)$r.squared, 4), "\n")
cat("XHB raw:    ", round(summary(reg4b)$r.squared, 4), "\n")
cat("VNQ raw:    ", round(summary(reg5b)$r.squared, 4), "\n")


# =============================================
# SAVE EVERYTHING
# =============================================
saveRDS(event_data, "data/event_data_clean.rds")
save.image("data/thesis_workspace.RData")
cat("All data saved.\n")


# =============================================
# REGRESSION 8: SUB-PERIOD ANALYSIS
# =============================================
event_data <- event_data %>%
  mutate(
    period = case_when(
      date <= as.Date("2007-12-31") ~ "Pre-crisis (2006-07)",
      date <= as.Date("2009-12-31") ~ "Financial crisis (2008-09)",
      date <= as.Date("2015-12-31") ~ "Zero lower bound (2010-15)",
      date <= as.Date("2019-12-31") ~ "Normalization (2016-19)",
      TRUE                          ~ "Post-COVID (2020-23)"
    )
  )

# Run by sub-period
cat("\n========== SUB-PERIOD ANALYSIS (ITB, orth. shocks) ==========\n\n")
for (p in unique(event_data$period)) {
  sub <- event_data %>% filter(period == p)
  if (nrow(sub) >= 5) {
    reg_sub <- lm(ar_ITB ~ mps_orth, data = sub)
    cat(p, " (N =", nrow(sub), ")\n")
    print(coeftest(reg_sub, vcov = vcovHC(reg_sub, type = "HC1")))
    cat("\n")
  } else {
    cat(p, " - too few observations (N =", nrow(sub), ")\n\n")
  }
}

# =============================================
# PUBLICATION TABLE: MAIN RESULTS
# =============================================
# Table 1: Day-0 with orthogonalized shocks (ITB, XHB, VNQ)
stargazer(reg1, reg4, reg5,
          type = "text",
          title = "Table 1: Effect of Monetary Policy Shocks on Housing Sector Abnormal Returns (Day 0)",
          column.labels = c("ITB", "XHB", "VNQ"),
          dep.var.labels = "Abnormal Return",
          covariate.labels = c("MPS (orthogonalized)"),
          se = list(
            sqrt(diag(vcovHC(reg1, type = "HC1"))),
            sqrt(diag(vcovHC(reg4, type = "HC1"))),
            sqrt(diag(vcovHC(reg5, type = "HC1")))
          ),
          digits = 4,
          no.space = TRUE
)

# Table 2: Two-day window (ITB, XHB, VNQ)
stargazer(reg2, reg9, reg10,
          type = "text",
          title = "Table 2: Effect of Monetary Policy Shocks on Cumulative Abnormal Returns (Day 0 to +1)",
          column.labels = c("ITB", "XHB", "VNQ"),
          dep.var.labels = "Cumulative Abnormal Return",
          covariate.labels = c("MPS (orthogonalized)"),
          se = list(
            sqrt(diag(vcovHC(reg2, type = "HC1"))),
            sqrt(diag(vcovHC(reg9, type = "HC1"))),
            sqrt(diag(vcovHC(reg10, type = "HC1")))
          ),
          digits = 4,
          no.space = TRUE
)

# Table 3: Raw shocks day-0 (ITB, XHB, VNQ)
stargazer(reg6, reg4b, reg5b,
          type = "text",
          title = "Table 3: Effect of Raw Monetary Policy Shocks on Abnormal Returns (Day 0)",
          column.labels = c("ITB", "XHB", "VNQ"),
          dep.var.labels = "Abnormal Return",
          covariate.labels = c("MPS (raw)"),
          se = list(
            sqrt(diag(vcovHC(reg6, type = "HC1"))),
            sqrt(diag(vcovHC(reg4b, type = "HC1"))),
            sqrt(diag(vcovHC(reg5b, type = "HC1")))
          ),
          digits = 4,
          no.space = TRUE
)

# =============================================
# SCATTER PLOTS
# =============================================

# Plot 1: Main result - ITB vs orthogonalized shocks
p1 <- ggplot(event_data, aes(x = mps_orth, y = ar_ITB)) +
  geom_point(color = "#2c3e50", alpha = 0.6, size = 2) +
  geom_smooth(method = "lm", se = TRUE, color = "#e74c3c", fill = "#e74c3c", alpha = 0.15) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey50") +
  labs(
    x = "Orthogonalized Monetary Policy Surprise",
    y = "ITB Abnormal Return",
    title = "Homebuilder Equity Response to Monetary Policy Shocks",
    subtitle = "Day-0 abnormal returns (ITB minus S&P 500)"
  ) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"))

print(p1)
ggsave("output/fig1_itb_scatter.png", p1, width = 8, height = 5.5, dpi = 300)

# Plot 2: Channel comparison - all three ETFs on one plot
channel_data <- event_data %>%
  select(date, mps_orth, ar_ITB, ar_XHB, ar_VNQ) %>%
  pivot_longer(cols = c(ar_ITB, ar_XHB, ar_VNQ),
               names_to = "ETF", values_to = "abnormal_return") %>%
  mutate(ETF = case_when(
    ETF == "ar_ITB" ~ "ITB (Homebuilders)",
    ETF == "ar_XHB" ~ "XHB (Housing supply chain)",
    ETF == "ar_VNQ" ~ "VNQ (REITs)"
  ))

p2 <- ggplot(channel_data, aes(x = mps_orth, y = abnormal_return, color = ETF)) +
  geom_point(alpha = 0.4, size = 1.5) +
  geom_smooth(method = "lm", se = FALSE, linewidth = 1.1) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey50") +
  scale_color_manual(values = c(
    "ITB (Homebuilders)" = "#e74c3c",
    "XHB (Housing supply chain)" = "#f39c12",
    "VNQ (REITs)" = "#3498db"
  )) +
  labs(
    x = "Orthogonalized Monetary Policy Surprise",
    y = "Abnormal Return",
    title = "Channel Comparison: Demand vs. Discount Rate",
    subtitle = "Day-0 abnormal returns by ETF",
    color = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "bottom"
  )

print(p2)
ggsave("output/fig2_channel_comparison.png", p2, width = 8, height = 5.5, dpi = 300)

# Plot 3: Two-day CARs - channel comparison
channel_car <- event_data %>%
  select(date, mps_orth, car_ITB, car_XHB, car_VNQ) %>%
  pivot_longer(cols = c(car_ITB, car_XHB, car_VNQ),
               names_to = "ETF", values_to = "car") %>%
  mutate(ETF = case_when(
    ETF == "car_ITB" ~ "ITB (Homebuilders)",
    ETF == "car_XHB" ~ "XHB (Housing supply chain)",
    ETF == "car_VNQ" ~ "VNQ (REITs)"
  ))

p3 <- ggplot(channel_car, aes(x = mps_orth, y = car, color = ETF)) +
  geom_point(alpha = 0.4, size = 1.5) +
  geom_smooth(method = "lm", se = FALSE, linewidth = 1.1) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey50") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "grey50") +
  scale_color_manual(values = c(
    "ITB (Homebuilders)" = "#e74c3c",
    "XHB (Housing supply chain)" = "#f39c12",
    "VNQ (REITs)" = "#3498db"
  )) +
  labs(
    x = "Orthogonalized Monetary Policy Surprise",
    y = "Cumulative Abnormal Return (Day 0 to +1)",
    title = "Channel Comparison: Two-Day Response",
    subtitle = "Cumulative abnormal returns (day 0 + day 1)",
    color = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    legend.position = "bottom"
  )

print(p3)
ggsave("output/fig3_channel_comparison_2day.png", p3, width = 8, height = 5.5, dpi = 300)

# =============================================
# SAVE FINAL WORKSPACE
# =============================================
saveRDS(event_data, "data/event_data_final.rds")
save.image("data/thesis_workspace.RData")
cat("\n\nAll regressions, tables, and plots complete. Files saved.\n")


# =============================================
# SANITY CHECK 1: Are returns in the right scale?
# Log returns should be small decimals, not percentages
# =============================================
cat("========== RETURN SCALE CHECK ==========\n")
cat("ITB return - mean:", round(mean(returns$r_ITB, na.rm=TRUE), 6), "\n")
cat("ITB return - sd:  ", round(sd(returns$r_ITB, na.rm=TRUE), 6), "\n")
cat("ITB return - min: ", round(min(returns$r_ITB, na.rm=TRUE), 6), "\n")
cat("ITB return - max: ", round(max(returns$r_ITB, na.rm=TRUE), 6), "\n")
cat("\nS&P 500 return - mean:", round(mean(returns$r_SP500, na.rm=TRUE), 6), "\n")
cat("S&P 500 return - sd:  ", round(sd(returns$r_SP500, na.rm=TRUE), 6), "\n")
# Expected: means near 0.0003, SDs near 0.01-0.02, min/max around -0.10 to 0.10

# =============================================
# SANITY CHECK 2: Are shocks in the right scale?
# Should be in decimal form (e.g. 0.05 = 5 basis points)
# =============================================
cat("\n========== SHOCK SCALE CHECK ==========\n")
cat("MPS orth - mean:", round(mean(event_data$mps_orth), 6), "\n")
cat("MPS orth - sd:  ", round(sd(event_data$mps_orth), 6), "\n")
cat("MPS orth - min: ", round(min(event_data$mps_orth), 6), "\n")
cat("MPS orth - max: ", round(max(event_data$mps_orth), 6), "\n")

# =============================================
# SANITY CHECK 3: Do the dates actually match?
# Pick a known FOMC date and verify the shock + return
# =============================================
cat("\n========== DATE ALIGNMENT CHECK ==========\n")

# September 2022 FOMC (big 75bp hike) - should be around Sept 21, 2022
cat("Events around Sept 2022 FOMC:\n")
print(event_data %>% 
        filter(date >= as.Date("2022-09-15"), date <= as.Date("2022-09-25")) %>%
        select(date, mps_orth, mps_raw, r_ITB, r_SP500, ar_ITB))

# March 2020 emergency cut - should show a large easing surprise
cat("\nEvents around March 2020:\n")
print(event_data %>% 
        filter(date >= as.Date("2020-03-01"), date <= as.Date("2020-03-20")) %>%
        select(date, mps_orth, mps_raw, r_ITB, r_SP500, ar_ITB))

# =============================================
# SANITY CHECK 4: Is the abnormal return calculation correct?
# Manually verify: ar_ITB should equal r_ITB minus r_SP500
# =============================================
cat("\n========== ABNORMAL RETURN CALCULATION CHECK ==========\n")
event_data <- event_data %>%
  mutate(ar_check = round(r_ITB - r_SP500, 10) == round(ar_ITB, 10))
cat("All abnormal returns correctly computed:", all(event_data$ar_check), "\n")

# =============================================
# SANITY CHECK 5: Is the next-day alignment correct?
# The next trading day should be 1-3 days after the FOMC date
# =============================================
cat("\n========== NEXT-DAY ALIGNMENT CHECK ==========\n")
event_data <- event_data %>%
  mutate(day_gap = as.numeric(next_trading_day - date))
cat("Day gaps between FOMC date and next trading day:\n")
print(table(event_data$day_gap))
# Expected: mostly 1s (next day), some 3s (Friday to Monday), rare 4s

# =============================================
# SANITY CHECK 6: Spot check a specific event
# June 2022: SNB hiked but this is Fed data
# Dec 2015: First Fed hike after zero lower bound
# =============================================
cat("\n========== SPOT CHECK: Dec 16, 2015 (first hike) ==========\n")
print(event_data %>%
        filter(date == as.Date("2015-12-16")) %>%
        select(date, mps_orth, mps_raw, r_ITB, r_SP500, ar_ITB, car_ITB))


# =============================================
# SAVE STARGAZER TABLES TO OUTPUT FOLDER
# =============================================

# Table 1: Day-0 orthogonalized
stargazer(reg1, reg4, reg5,
          type = "text",
          title = "Table 1: Effect of Monetary Policy Shocks on Abnormal Returns (Day 0)",
          column.labels = c("ITB", "XHB", "VNQ"),
          dep.var.labels = "Abnormal Return",
          covariate.labels = c("MPS (orthogonalized)"),
          se = list(
            sqrt(diag(vcovHC(reg1, type="HC1"))),
            sqrt(diag(vcovHC(reg4, type="HC1"))),
            sqrt(diag(vcovHC(reg5, type="HC1")))
          ),
          digits = 4, no.space = TRUE,
          out = "output/table1_day0_orth.txt"
)

# Table 2: Two-day window
stargazer(reg2, reg9, reg10,
          type = "text",
          title = "Table 2: Effect of Monetary Policy Shocks on Cumulative Abnormal Returns (Day 0 to +1)",
          column.labels = c("ITB", "XHB", "VNQ"),
          dep.var.labels = "Cumulative Abnormal Return",
          covariate.labels = c("MPS (orthogonalized)"),
          se = list(
            sqrt(diag(vcovHC(reg2, type="HC1"))),
            sqrt(diag(vcovHC(reg9, type="HC1"))),
            sqrt(diag(vcovHC(reg10, type="HC1")))
          ),
          digits = 4, no.space = TRUE,
          out = "output/table2_2day_orth.txt"
)

# Table 3: Raw shocks
stargazer(reg6, reg4b, reg5b,
          type = "text",
          title = "Table 3: Effect of Raw Monetary Policy Shocks on Abnormal Returns (Day 0)",
          column.labels = c("ITB", "XHB", "VNQ"),
          dep.var.labels = "Abnormal Return",
          covariate.labels = c("MPS (raw)"),
          se = list(
            sqrt(diag(vcovHC(reg6, type="HC1"))),
            sqrt(diag(vcovHC(reg4b, type="HC1"))),
            sqrt(diag(vcovHC(reg5b, type="HC1")))
          ),
          digits = 4, no.space = TRUE,
          out = "output/table3_day0_raw.txt"
)

cat("All three tables saved to output/ folder.\n")

# Load your saved workspace if not already loaded
load("data/thesis_workspace.RData")

# Export the clean event dataset
export_data <- event_data %>%
  select(
    date,
    mps_raw,
    mps_orth,
    ITB, XHB, VNQ, SP500, VIX,
    r_ITB, r_XHB, r_VNQ, r_SP500, d_VIX,
    ar_ITB, ar_XHB, ar_VNQ,
    car_ITB, car_XHB, car_VNQ
  ) %>%
  arrange(date)

write.csv(export_data, "output/event_data_fomc.csv", row.names = FALSE)
cat("Exported", nrow(export_data), "FOMC events to output/event_data_fomc.csv\n")

# =============================================
# DESCRIPTIVE STATISTICS TABLE
# =============================================
library(dplyr)

# Load workspace if needed
# load("data/thesis_workspace.RData")

stats <- event_data %>%
  select(mps_raw, mps_orth, ar_ITB, ar_XHB, ar_VNQ, r_SP500, d_VIX) %>%
  pivot_longer(everything(), names_to = "Variable", values_to = "Value") %>%
  group_by(Variable) %>%
  summarise(
    N    = sum(!is.na(Value)),
    Mean = round(mean(Value, na.rm = TRUE), 5),
    SD   = round(sd(Value, na.rm = TRUE), 5),
    Min  = round(min(Value, na.rm = TRUE), 5),
    Max  = round(max(Value, na.rm = TRUE), 5)
  ) %>%
  mutate(Variable = case_when(
    Variable == "mps_raw"  ~ "MPS (raw)",
    Variable == "mps_orth" ~ "MPS (orthogonalized)",
    Variable == "ar_ITB"   ~ "Abnormal return ITB",
    Variable == "ar_XHB"   ~ "Abnormal return XHB",
    Variable == "ar_VNQ"   ~ "Abnormal return VNQ",
    Variable == "r_SP500"  ~ "S&P 500 return",
    Variable == "d_VIX"    ~ "VIX change"
  ))

library(scales)  # for date_breaks / date_labels

library(scales)  # for date_breaks / date_labels

# =============================================
# APPENDIX FIGURE — RAW AND ORTHOGONALIZED SHOCKS
# OVER TIME (141 FOMC events, May 2006 – Dec 2023)
# =============================================
shock_plot_data <- event_data %>%
  select(date, mps_raw, mps_orth) %>%
  pivot_longer(cols = c(mps_raw, mps_orth),
               names_to = "Shock", values_to = "value") %>%
  mutate(Shock = case_when(
    Shock == "mps_raw"  ~ "Raw MPS",
    Shock == "mps_orth" ~ "Orthogonalized MPS"
  ))

p_shocks <- ggplot(shock_plot_data,
                   aes(x = date, y = value, color = Shock)) +
  geom_hline(yintercept = 0, color = "grey50", linewidth = 0.4) +
  geom_line(linewidth = 0.5, alpha = 0.85) +
  geom_point(size = 1.2, alpha = 0.7) +
  scale_color_manual(values = c(
    "Raw MPS"            = "#2c3e50",
    "Orthogonalized MPS" = "#e74c3c"
  )) +
  scale_x_date(
    breaks = date_breaks("3 years"),
    labels = date_format("%Y")
  ) +
  labs(
    x = NULL,
    y = "Monetary policy surprise (percentage points)",
    title = "Monetary Policy Surprises Around FOMC Announcements, 2006–2023",
    color = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title      = element_text(face = "bold"),
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  )

print(p_shocks)
ggsave("output/figA4_shocks_over_time.png",
       p_shocks, width = 9, height = 5, dpi = 300)

# =============================================
# APPENDIX FIGURE — ABNORMAL RETURNS OF THREE
# HOUSING ETFs OVER TIME (141 FOMC events)
# =============================================
ar_plot_data <- event_data %>%
  select(date, ar_ITB, ar_XHB, ar_VNQ) %>%
  pivot_longer(cols = c(ar_ITB, ar_XHB, ar_VNQ),
               names_to = "ETF", values_to = "value") %>%
  mutate(ETF = case_when(
    ETF == "ar_ITB" ~ "ITB (Homebuilders)",
    ETF == "ar_XHB" ~ "XHB (Housing supply chain)",
    ETF == "ar_VNQ" ~ "VNQ (REITs)"
  ))

p_ar <- ggplot(ar_plot_data,
               aes(x = date, y = value, color = ETF)) +
  geom_hline(yintercept = 0, color = "grey50", linewidth = 0.4) +
  geom_line(linewidth = 0.5, alpha = 0.85) +
  geom_point(size = 1.2, alpha = 0.7) +
  scale_color_manual(values = c(
    "ITB (Homebuilders)"         = "#e74c3c",
    "XHB (Housing supply chain)" = "#f39c12",
    "VNQ (REITs)"                = "#3498db"
  )) +
  scale_x_date(
    breaks = date_breaks("3 years"),
    labels = date_format("%Y")
  ) +
  labs(
    x = NULL,
    y = "Abnormal return",
    title = "Day-0 Abnormal Returns of Housing Sector ETFs, 2006–2023",
    color = NULL
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title       = element_text(face = "bold"),
    legend.position  = "bottom",
    panel.grid.minor = element_blank()
  )

print(p_ar)
ggsave("output/figA5_abnormal_returns_over_time.png",
       p_ar, width = 9, height = 5, dpi = 300)

print(stats)