# ============================================================
# Financial Contagion Analysis: European Stock Markets
# Forbes & Rigobon (2002) bias-corrected correlation test
#
# Markets: Denmark (OMXC25), Germany (DAX),
#          Greece (ATH), Poland (WIG20)
# Crises:  COVID-19 (2020), Russia-Ukraine War (2022)
#
# Data source: Stooq.pl
# ============================================================

library(readr)
library(dplyr)
library(tidyr)
library(ggplot2)
library(openxlsx)

# ============================================================
# 1. DATA LOADING
# Download daily closing prices from https://stooq.pl for:
#   ^omxc25_d.csv  — Denmark (OMXC25)
#   ^dax_d.csv     — Germany (DAX)
#   ^ath_d.csv     — Greece (ATH General Index)
#   wig20_d.csv    — Poland (WIG20)
# Place the files in your working directory before running.
# ============================================================

dania  <- read.csv("^omxc25_d.csv", sep = ",")
niemcy <- read.csv("^dax_d.csv",    sep = ",")
grecja <- read.csv("^ath_d.csv",    sep = ",")
polska <- read.csv("wig20_d.csv",   sep = ",")

# Keep only date and closing price
dania  <- dania  %>% dplyr::select(Data, Zamkniecie)
niemcy <- niemcy %>% dplyr::select(Data, Zamkniecie)
grecja <- grecja %>% dplyr::select(Data, Zamkniecie)
polska <- polska %>% dplyr::select(Data, Zamkniecie)

colnames(dania)  <- c("Date", "Denmark")
colnames(niemcy) <- c("Date", "Germany")
colnames(grecja) <- c("Date", "Greece")
colnames(polska) <- c("Date", "Poland")

# Merge on common trading days
data <- dania %>%
  merge(niemcy, by = "Date") %>%
  merge(grecja, by = "Date") %>%
  merge(polska, by = "Date")

# ============================================================
# 2. RETURNS & PERIOD SPLITS
# ============================================================

data <- data %>%
  mutate(
    ret_Denmark = (Denmark / lag(Denmark)) - 1,
    ret_Germany = (Germany / lag(Germany)) - 1,
    ret_Greece  = (Greece  / lag(Greece))  - 1,
    ret_Poland  = (Poland  / lag(Poland))  - 1
  ) %>%
  drop_na()

# Four sub-periods
pre_covid  <- data %>% filter(Date <= "2020-01-01")
covid      <- data %>% filter(Date > "2020-01-01" & Date <= "2020-06-01")
pre_war    <- data %>% filter(Date >= "2020-06-01" & Date <= "2022-02-24")
war        <- data %>% filter(Date > "2022-02-24")

cat("Period sizes:\n")
cat("  Pre-COVID: ",  nrow(pre_covid), "obs\n")
cat("  COVID:     ",  nrow(covid),     "obs\n")
cat("  Pre-War:   ",  nrow(pre_war),   "obs\n")
cat("  War:       ",  nrow(war),       "obs\n\n")

# ============================================================
# 3. HELPER FUNCTIONS
# ============================================================

# Pairs to test
pairs <- list(
  c("Denmark", "Germany"),
  c("Denmark", "Greece"),
  c("Denmark", "Poland"),
  c("Germany", "Greece"),
  c("Germany", "Poland"),
  c("Greece",  "Poland")
)

ret_col <- function(market) paste0("ret_", market)

# Raw Pearson correlation between two markets in a period
raw_cor <- function(df, m1, m2) {
  cor(df[[ret_col(m1)]], df[[ret_col(m2)]])
}

# Variance of returns for a market in a period
ret_var <- function(df, market) {
  var(df[[ret_col(market)]])
}

# Forbes & Rigobon (2002) bias-corrected correlation
# Adjusts for the mechanical increase in correlation driven
# by higher variance during the crisis period.
correct_cor <- function(rho, delta) {
  rho / sqrt(1 + delta * (1 - rho^2))
}

# Forbes & Rigobon t-statistic
# Tests H0: corrected crisis correlation <= corrected pre-crisis correlation
fr_tstat <- function(n_crisis, n_pre, rho_crisis_adj, rho_pre_adj) {
  diff <- rho_crisis_adj - rho_pre_adj
  diff * sqrt((n_crisis + n_pre - 4) / (1 - diff^2))
}

# ============================================================
# 4. CONTAGION TEST FUNCTION
# ============================================================

run_contagion_test <- function(pre_df, crisis_df, label) {

  n_pre    <- nrow(pre_df)
  n_crisis <- nrow(crisis_df)
  t_crit   <- qt(0.95, n_pre + n_crisis - 4)

  results <- lapply(pairs, function(p) {
    m1 <- p[1]; m2 <- p[2]

    rho_pre    <- raw_cor(pre_df,    m1, m2)
    rho_crisis <- raw_cor(crisis_df, m1, m2)

    # Variance change for each market in the pair
    delta_m1 <- ret_var(crisis_df, m1) / ret_var(pre_df, m1) - 1
    delta_m2 <- ret_var(crisis_df, m2) / ret_var(pre_df, m2) - 1

    # Bias-corrected correlations (adjusted by each market's own variance change)
    rho_pre_adj_m1    <- correct_cor(rho_pre,    delta_m1)
    rho_crisis_adj_m1 <- correct_cor(rho_crisis, delta_m1)
    rho_pre_adj_m2    <- correct_cor(rho_pre,    delta_m2)
    rho_crisis_adj_m2 <- correct_cor(rho_crisis, delta_m2)

    t1 <- fr_tstat(n_crisis, n_pre, rho_crisis_adj_m1, rho_pre_adj_m1)
    t2 <- fr_tstat(n_crisis, n_pre, rho_crisis_adj_m2, rho_pre_adj_m2)

    data.frame(
      Pair             = paste(m1, "-", m2),
      Rho_pre          = round(rho_pre,    4),
      Rho_crisis       = round(rho_crisis, 4),
      T_stat_m1        = round(t1, 4),
      T_stat_m2        = round(t2, 4),
      T_critical       = round(t_crit, 4),
      Contagion_m1     = ifelse(t1 > t_crit, "YES", "NO"),
      Contagion_m2     = ifelse(t2 > t_crit, "YES", "NO")
    )
  })

  result_df <- do.call(rbind, results)
  cat("\n", strrep("=", 60), "\n")
  cat("CONTAGION TEST —", label, "\n")
  cat(strrep("=", 60), "\n")
  print(result_df, row.names = FALSE)
  result_df
}

# ============================================================
# 5. RUN TESTS
# ============================================================

results_covid <- run_contagion_test(pre_covid, covid,  "COVID-19 (Jan–Jun 2020)")
results_war   <- run_contagion_test(pre_war,   war,    "Russia-Ukraine War (Feb 2022+)")

# ============================================================
# 6. VISUALISATION — raw correlations across periods
# ============================================================

build_cor_table <- function(period_df, period_label) {
  do.call(rbind, lapply(pairs, function(p) {
    data.frame(
      Pair   = paste(p[1], "-", p[2]),
      Period = period_label,
      Rho    = raw_cor(period_df, p[1], p[2])
    )
  }))
}

cor_data <- rbind(
  build_cor_table(pre_covid, "Pre-COVID"),
  build_cor_table(covid,     "COVID"),
  build_cor_table(pre_war,   "Pre-War"),
  build_cor_table(war,       "War")
)

cor_data$Period <- factor(cor_data$Period,
                          levels = c("Pre-COVID", "COVID", "Pre-War", "War"))

ggplot(cor_data, aes(x = Period, y = Rho, fill = Period)) +
  geom_col() +
  facet_wrap(~ Pair, ncol = 3) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "grey40") +
  scale_fill_manual(values = c("Pre-COVID" = "#4C9BE8",
                                "COVID"     = "#E84C4C",
                                "Pre-War"   = "#4CE87A",
                                "War"       = "#E8A44C")) +
  labs(
    title    = "Pairwise Correlations Across Crisis Periods",
    subtitle = "European stock markets: Denmark, Germany, Greece, Poland",
    x        = NULL,
    y        = "Pearson Correlation",
    fill     = "Period"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    strip.text   = element_text(face = "bold"),
    legend.position = "bottom"
  )

ggsave("correlations_by_period.png", width = 10, height = 7, dpi = 150)
cat("\nPlot saved to: correlations_by_period.png\n")

# ============================================================
# 7. EXPORT RESULTS
# ============================================================

write.xlsx(
  list("COVID contagion"  = results_covid,
       "War contagion"    = results_war,
       "Raw correlations" = cor_data),
  file      = "contagion_results.xlsx",
  rowNames  = FALSE
)

cat("Results saved to: contagion_results.xlsx\n")
