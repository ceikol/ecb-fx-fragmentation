setwd("/Users/Luca/Desktop/EDHEC/2A/UNICA/Analyse de données/ECB/data")

#IMPORT################################
data_USD_EUR <- read.csv("USD-EUR.csv")
data_JPY_EUR <- read.csv("JPY-EUR.csv")
data_GBP_EUR <- read.csv("GBP-EUR.csv")
data_CNY_EUR <- read.csv("CNY-EUR.csv")
data_CHF_EUR <- read.csv("CHF-EUR.csv")
data_AUD_EUR <- read.csv("AUD-EUR.csv")


# ROBUSTNESS SAMPLE (2007–2025)
# Extended sample including the Global Financial Crisis.
# Used exclusively for robustness checks on volatility dispersion.
# Freely floating currencies only (CNY excluded).
first_date_robust <- "2007-01-01"

data_USD_EUR_r <- data_USD_EUR[data_USD_EUR$DATE >= as.Date(first_date_robust), ]
data_JPY_EUR_r <- data_JPY_EUR[data_JPY_EUR$DATE >= as.Date(first_date_robust), ]
data_GBP_EUR_r <- data_GBP_EUR[data_GBP_EUR$DATE >= as.Date(first_date_robust), ]
data_CHF_EUR_r <- data_CHF_EUR[data_CHF_EUR$DATE >= as.Date(first_date_robust), ]
data_AUD_EUR_r <- data_AUD_EUR[data_AUD_EUR$DATE >= as.Date(first_date_robust), ]

dataset_robust <- data.frame(
  DATE    = data_USD_EUR_r[[1]],
  USD_EUR = data_USD_EUR_r[[3]],
  JPY_EUR = data_JPY_EUR_r[[3]],
  GBP_EUR = data_GBP_EUR_r[[3]],
  CHF_EUR = data_CHF_EUR_r[[3]],
  AUD_EUR = data_AUD_EUR_r[[3]]
)

dataset_robust$DATE <- as.Date(dataset_robust$DATE)

# BASELINE SAMPLE (2010–2025)
# Main analysis sample.
# Start date chosen to ensure:
# (i) full data availability and consistency across currencies,
# (ii) a post-global financial crisis environment,
# (iii) comparability with the VIX-based stress indicator.
first_date <- "2010-01-01"
data_USD_EUR <- data_USD_EUR[data_USD_EUR$DATE >= as.Date(first_date), ]
data_JPY_EUR <- data_JPY_EUR[data_JPY_EUR$DATE >= as.Date(first_date), ]
data_GBP_EUR <- data_GBP_EUR[data_GBP_EUR$DATE >= as.Date(first_date), ]
data_CNY_EUR <- data_CNY_EUR[data_CNY_EUR$DATE >= as.Date(first_date), ]
data_CHF_EUR <- data_CHF_EUR[data_CHF_EUR$DATE >= as.Date(first_date), ]
data_AUD_EUR <- data_AUD_EUR[data_AUD_EUR$DATE >= as.Date(first_date), ]

dataset <- data.frame(
  DATE = data_USD_EUR[[1]],
  USD_EUR = data_USD_EUR[[3]],
  JPY_EUR = data_JPY_EUR[[3]],
  GBP_EUR = data_GBP_EUR[[3]],
  CNY_EUR = data_CNY_EUR[[3]],
  CHF_EUR = data_CHF_EUR[[3]],
  AUD_EUR = data_AUD_EUR[[3]]
)
dataset$DATE <- as.Date(dataset$DATE)

#PLOT#################################
library(ggplot2)
library(ggtext)

ggplot(dataset_norm, aes(x = DATE)) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "black", linewidth = 0.8) +
  geom_line(aes(y = USD_EUR, color = "USD/EUR"), linewidth = 0.9, group = 1) +
  geom_line(aes(y = JPY_EUR, color = "JPY/EUR"), linewidth = 0.9, group = 1) +
  geom_line(aes(y = GBP_EUR, color = "GBP/EUR"), linewidth = 0.9, group = 1) +
  geom_line(aes(y = CNY_EUR, color = "CNY/EUR"), linewidth = 0.9, group = 1) +
  geom_line(aes(y = CHF_EUR, color = "CHF/EUR"), linewidth = 0.9, group = 1) +
  geom_line(aes(y = AUD_EUR, color = "AUD/EUR"), linewidth = 0.9, group = 1) +
  scale_color_brewer(palette = "Set1") +
  labs(title = "", x = "", y = "", colour = "") +
  scale_x_date(
    date_breaks = "2 years",
    date_labels = "%Y"
  ) +
  theme_minimal() +
  theme(
    panel.border = element_rect(colour = "black", fill = NA, linewidth = 0.4),
    panel.grid.major = element_line(colour = "grey80", linewidth = 0.5),
    axis.text = element_text(color = "black"),
    legend.text = element_text(face = "bold", size = 10),
    legend.position = "bottom",
    legend.margin = margin(t = -15),
    panel.grid.minor = element_blank()
  )

#VOLATILITY INDICATOR################################
VIX_index <- read.csv("VIX_index.csv")
VIX_index <- VIX_index[ , 1:2]
VIX_index[ , 1] <- as.Date(VIX_index[ , 1], format = "%m/%d/%Y")
VIX_index <- VIX_index[VIX_index$DATE >= as.Date(first_date), ]
names(VIX_index)[2] <- "VIX"

#PLOT###
ggplot(VIX_index, aes(x = DATE)) +
  geom_line(
    aes(y = VIX, color = "VIX"),
    linewidth = 0.9,
    group = 1
  ) +
  scale_color_brewer(palette = "Set1") +
  labs(title = "", x = "", y = "", colour = "") +
  scale_x_date(
    date_breaks = "2 years",
    date_labels = "%Y"
  ) +
  theme_minimal() +
  theme(
    panel.border = element_rect(colour = "black", fill = NA, linewidth = 0.4),
    panel.grid.major = element_line(colour = "grey80", linewidth = 0.5),
    axis.text = element_text(color = "black"),
    legend.text = element_text(face = "bold", size = 10),
    legend.position = "bottom",
    legend.margin = margin(t = -15),
    panel.grid.minor = element_blank()
  )

#DETERMINATION OF STRESS PERIODS
###############################################################################
library(dplyr)

VIX_q75 <- quantile(VIX_index$VIX, 0.75, na.rm = TRUE)
VIX_index$stress <- VIX_index$VIX >= VIX_q75

stress_periods <- VIX_index %>%
  mutate(stress_nb = cumsum(stress != lag(stress, default = FALSE))) %>%
  filter(stress) %>%
  group_by(stress_nb) %>%
  summarise(start = min(DATE),end = max(DATE),.groups = "drop")

stress_periods <- stress_periods %>%
  mutate(duration = as.numeric(end - start) + 1) %>%
  filter(duration >= 30)

stress_periods <- stress_periods %>%
  arrange(start) %>%
  mutate(new_block = cumsum(c(TRUE, as.numeric(start[-1] - end[-n()]) >= 30))) %>%
  group_by(new_block) %>%
  summarise(start = min(start), end = max(end), duration = as.numeric(end - start) + 1, .groups = "drop")

#DETERMINATION OF STRESS PERIODS – ROBUSTNESS SAMPLE
###############################################################################

VIX_index_r <- VIX_index[VIX_index$DATE >= as.Date(first_date_robust), ]

VIX_q75_r <- quantile(VIX_index_r$VIX, 0.75, na.rm = TRUE)

VIX_index_r$stress <- VIX_index_r$VIX >= VIX_q75_r

stress_periods_r <- VIX_index_r %>%
  mutate(stress_nb = cumsum(stress != lag(stress, default = FALSE))) %>%
  filter(stress) %>%
  group_by(stress_nb) %>%
  summarise(start = min(DATE), end = max(DATE), .groups = "drop") %>%
  mutate(duration = as.numeric(end - start) + 1) %>%
  filter(duration >= 30)

#NORMALIZATION OF THE DATASET
###############################################################################
dataset_norm <- dataset
dataset_norm[ , -1] <- sweep(
  dataset[ , -1],
  2,
  colMeans(dataset[ , -1], na.rm = TRUE),
  FUN = "/"
)

#NORMALIZATION OF THE DATASET (robustness)
dataset_norm_robust <- dataset_robust
dataset_norm_robust[ , -1] <- sweep(
  dataset_robust[ , -1],
  2,
  colMeans(dataset_robust[ , -1], na.rm = TRUE),
  FUN = "/"
)


#PLOT###
ggplot(VIX_index, aes(x = DATE)) +
  geom_line(
    aes(y = VIX, color = "VIX"),
    linewidth = 0.9,
    group = 1) +
  ### Stress periods (background)
  geom_hline(yintercept = VIX_q75, linetype = "dashed", color = "black", linewidth = 0.9) +
  geom_rect(
    data = stress_periods,
    aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf),
    fill = "grey20",
    alpha = 0.3,
    inherit.aes = FALSE) +
  ###
  scale_color_brewer(palette = "Set1") +
  labs(title = "", x = "", y = "", colour = "") +
  scale_x_date(
    date_breaks = "2 years",
    date_labels = "%Y"
  ) +
  theme_minimal() +
  theme(
    panel.border = element_rect(colour = "black", fill = NA, linewidth = 0.4),
    panel.grid.major.y = element_line(colour = "grey80", linewidth = 0.5),
    panel.grid.major.x = element_blank(),
    axis.text = element_text(color = "black"),
    legend.text = element_text(face = "bold", size = 10),
    legend.position = "bottom",
    legend.margin = margin(t = -15),
    panel.grid.minor = element_blank()
  )


#ROLLING SD
###############################################################################
log_returns <- diff(log(as.matrix(dataset[ , -1])))
log_returns <- data.frame(
  DATE = dataset$DATE[-1],
  log_returns
)

library(TTR)
vol_12m <- apply(log_returns[ , -1], 2, runSD, n = 12)
vol_12m <- data.frame(DATE = log_returns$DATE, vol_12m)
vol_3m <- apply(log_returns[ , -1], 2, runSD, n = 3)
vol_3m <- data.frame(DATE = log_returns$DATE, vol_3m)

#ROLLING SD – ROBUSTNESS SAMPLE (2007–2025)
###############################################################################

log_returns_r <- diff(log(as.matrix(dataset_robust[ , -1])))
log_returns_r <- data.frame(
  DATE = dataset_robust$DATE[-1],
  log_returns_r
)

vol_3m_r <- apply(log_returns_r[ , -1], 2, runSD, n = 3)
vol_3m_r <- data.frame(DATE = log_returns_r$DATE, vol_3m_r)


ggplot(vol_12m, aes(x = DATE)) +
  geom_line(aes(y = USD_EUR, color = "USD/EUR"), linewidth = 0.9, group = 1) +
  geom_line(aes(y = JPY_EUR, color = "JPY/EUR"), linewidth = 0.9, group = 1) +
  geom_line(aes(y = GBP_EUR, color = "GBP/EUR"), linewidth = 0.9, group = 1) +
  geom_line(aes(y = CNY_EUR, color = "CNY/EUR"), linewidth = 0.9, group = 1) +
  geom_line(aes(y = CHF_EUR, color = "CHF/EUR"), linewidth = 0.9, group = 1) +
  geom_line(aes(y = AUD_EUR, color = "AUD/EUR"), linewidth = 0.9, group = 1) +
  scale_x_date(limits = c(vol_12m$DATE[12], NA),
               breaks = seq(
                 from = as.Date(vol_12m$DATE[12]),
                 to   = max(vol_12m$DATE),
                 by   = "2 years"),
               date_labels = "%Y") +
  ### Stress periods (background)
  geom_rect(
    data = stress_periods,
    aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf),
    fill = "grey20",
    alpha = 0.3,
    inherit.aes = FALSE) +
  ###
  scale_color_brewer(palette = "Set1") +
  labs(title = "", x = "", y = "", colour = "") +
  theme_minimal() +
  theme(
    panel.border = element_rect(colour = "black", fill = NA, linewidth = 0.4),
    panel.grid.major.y = element_line(colour = "grey80", linewidth = 0.5),
    panel.grid.major.x = element_blank(),
    axis.text = element_text(color = "black"),
    legend.text = element_text(face = "bold", size = 10),
    legend.position = "bottom",
    legend.margin = margin(t = -15),
    panel.grid.minor = element_blank()
  )

#CORRELATION: VIX AND EXCHANGE RATE
###############################################################################
#Computation of the monthly VIX index
VIX_index_m <- vol_12m %>%
  select(DATE) %>%
  mutate(prev_DATE = lag(DATE)) %>%
  rowwise() %>%
  mutate(VIX_m = ifelse(is.na(prev_DATE),
      mean(VIX_index$VIX[VIX_index$DATE <= DATE], na.rm = TRUE),
      mean(VIX_index$VIX[
          VIX_index$DATE > prev_DATE &
          VIX_index$DATE <= DATE], na.rm = TRUE))) %>%
  ungroup() %>%
  select(DATE, VIX_m)

#Regression
library(purrr)
cols_reg <- c("USD_EUR", "JPY_EUR", "GBP_EUR", "CNY_EUR", "CHF_EUR", "AUD_EUR")

results <- map_dfr(cols_reg, function(col)
  {
  model <- lm(vol_12m[[col]][12:nrow(vol_12m)] ~
      VIX_index_m$VIX_m[12:nrow(vol_12m)])
  tibble(Variable = col,
    Slope = coef(model)[2],
    R2 = summary(model)$r.squared)
  })

results <- results %>%
  mutate(Variable = gsub("_", "/", Variable))

#Scatter plot
plots <- map(cols_reg, function(col) {
  df_plot <- data.frame(
    VIX = VIX_index_m$VIX_m[12:nrow(vol_12m)],
    Y   = vol_12m[[col]][12:nrow(vol_12m)])
  
  model <- lm(Y ~ VIX, data = df_plot)
  alpha <- coef(model)[1]
  beta  <- coef(model)[2]
  R2    <- summary(model)$r.squared
  eq_label <- paste0(
    "y = ",
    round(alpha, 3), " + ",
    formatC(beta,  format = "f", digits = 4), "x\n",
    "R² = ", round(R2, 4))
  
  ggplot(df_plot, aes(x = VIX, y = Y)) +
    geom_point(alpha = 0.6, color = "black") +
    geom_smooth(method = "lm", se = FALSE, color = "red", linewidth = 1) +
    annotate("text", x = Inf, y = Inf,
      label = eq_label,
      hjust = 1.1, vjust = 1.2,
      size = 3.5) +
    labs(title = gsub("_", "/", col),
      x = "",
      y = "") +
    theme_minimal() +
    theme(
      panel.border = element_rect(colour = "black", fill = NA, linewidth = 0.4),
      panel.grid.major = element_line(colour = "grey80", linewidth = 0.5),
      axis.text = element_text(color = "black"),
      panel.grid.minor = element_blank()
    )
})

plots[[5]]

#Regression (stress periods only)
results_stress <- map_dfr(cols_reg, function(col) {
  df_plot <- data.frame(
    VIX = VIX_index_m$VIX_m[12:nrow(vol_12m)],
    Y   = vol_12m[[col]][12:nrow(vol_12m)])
  
  df_stress <- df_plot %>%
  filter(VIX >= VIX_q75)
  model <- lm(Y ~ VIX, data = df_stress)
  
  tibble(
    Variable  = gsub("_", "/", col),
    Slope     = coef(model)[2],
    R2        = summary(model)$r.squared)
})

results_stress

#Scatter plot (stress periods only)
plots_stress <- map(cols_reg, function(col) {
  df_plot <- data.frame(
    VIX = VIX_index_m$VIX_m[12:nrow(vol_12m)],
    Y   = vol_12m[[col]][12:nrow(vol_12m)]
  )

  df_stress <- df_plot %>%
  filter(VIX >= VIX_q75)
  model <- lm(Y ~ VIX, data = df_stress)
  
  alpha <- coef(model)[1]
  beta  <- coef(model)[2]
  R2    <- summary(model)$r.squared
  
  eq_label <- sprintf(
    "y = %.3f + %.4f x\nR² = %.4f",
    alpha, beta, R2)
  
  ggplot(df_stress, aes(x = VIX, y = Y)) +
    geom_point(alpha = 0.6, color = "black") +
    geom_smooth(method = "lm", se = FALSE,
                color = "red", linewidth = 1) +
    annotate(
      "text",
      x = Inf, y = Inf,
      label = eq_label,
      hjust = 1.1, vjust = 1.2,
      size = 3.5
    ) +
    labs(
      title = paste(gsub("_", "/", col), "(Stress periods)"),
      x = "VIX",
      y = gsub("_", "/", col)
    ) +
    theme_minimal(base_size = 12)
})

plots_stress[[3]]

#CROSS CURRENCY VOLATILITY 
###############################################################################
library(lubridate)

curr_cols <- c("USD_EUR", "JPY_EUR", "GBP_EUR", "CNY_EUR", "CHF_EUR", "AUD_EUR")

dispersion_fx <- data.frame(DATE = vol_3m$DATE,
  Dispersion = apply(
    vol_3m[ , curr_cols],
    1,
    sd,
    na.rm = TRUE))

dispersion_fx_robust_plot <- dispersion_fx_robust %>%
  filter(!is.na(Dispersion))

#CROSS CURRENCY VOLATILITY – ROBUSTNESS (excluding CNY)
curr_cols_r <- c("USD_EUR", "JPY_EUR", "GBP_EUR", "CHF_EUR", "AUD_EUR")
dispersion_fx_robust <- data.frame(
  DATE = vol_3m_r$DATE,
  Dispersion = apply(
    vol_3m_r[ , curr_cols_r],
    1,
    sd,
    na.rm = TRUE
  )
)



ggplot(dispersion_fx, aes(x = DATE, y = Dispersion)) +
  ### Stress periods (background)
  geom_rect(
    data = stress_periods,
    aes(xmin = start,
        xmax = end,
        ymin = -Inf, ymax = Inf),
    fill = "grey20",
    alpha = 0.3,
    inherit.aes = FALSE) +
  ####
  geom_line(color = "black", linewidth = 0.9) +
  labs(
    title = "",
    x = "", y = "") +
  scale_x_date(
    date_breaks = "2 years",
    date_labels = "%Y"
  ) +
  theme_minimal() +
  theme(
    aspect.ratio = 0.35,
    panel.border = element_rect(colour = "black", fill = NA, linewidth = 0.4),
    panel.grid.major = element_line(colour = "grey80", linewidth = 0.5),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    axis.text = element_text(color = "black")
  )

#FIGURE C3 – ROBUSTNESS: Volatility dispersion including the GFC
###############################################################################
dispersion_fx_robust_plot <- dispersion_fx_robust %>%
  dplyr::filter(!is.na(Dispersion))

ggplot(dispersion_fx_robust_plot, aes(x = DATE, y = Dispersion)) +
  geom_rect(
    data = stress_periods_r,
    aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf),
    fill = "grey20",
    alpha = 0.3,
    inherit.aes = FALSE
  ) +
  geom_line(color = "black", linewidth = 0.9) +
  labs(
    caption = "Note: Dispersion = cross-currency SD of 3-day rolling FX volatility (runSD).",
    title = "Volatility Dispersion Including the Global Financial Crisis",
    subtitle = "Freely floating currencies (USD, JPY, GBP, CHF, AUD)",
    x = "",
    y = "Cross-currency volatility dispersion"
  ) +
  scale_x_date(date_breaks = "2 years", date_labels = "%Y") +
  theme_minimal() +
  theme(
    aspect.ratio = 0.35,
    panel.border = element_rect(colour = "black", fill = NA, linewidth = 0.4),
    panel.grid.major = element_line(colour = "grey80", linewidth = 0.5),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text = element_text(color = "black"),
    plot.title = element_text(face = "bold")
  )

#ROLLING FX CORRELATIONS
###############################################################################
#Correlation matrix
curr_cols <- c("USD_EUR", "JPY_EUR", "GBP_EUR", "CNY_EUR", "CHF_EUR", "AUD_EUR")
dataset_norm__stress <- dataset_norm[VIX_index_m$VIX_m >= VIX_q75, ]
corr_matrix <- cor(dataset_norm__stress[ , curr_cols],
  use = "complete.obs")
corr_table <- round(corr_matrix, 3)
corr_table <- as.data.frame(corr_table)
colnames(corr_table) <- gsub("_EUR", "", colnames(corr_table))
rownames(corr_table) <- gsub("_EUR", "", rownames(corr_table))
corr_table

tab <- as.data.frame(corr_table)
tab <- cbind(Variable = rownames(tab), tab)
rownames(tab) <- NULL

library(flextable)
library(officer)
ft <- flextable(tab)
ft <- autofit(ft)
ft <- align(ft, align = "center", part = "all")
save_as_docx(ft, path = "table_word.docx")

#Graphs
cols <- c("USD_EUR", "JPY_EUR", "GBP_EUR", "CNY_EUR", "CHF_EUR", "AUD_EUR")
pairs <- combn(cols, 2, simplify = FALSE)

plot_pair <- function(col1, col2, data) {
  df <- data.frame(DATE = data$DATE,
    A = data[[col1]],
    B = data[[col2]])
  
  df$diff <- df$A - df$B
  
  ggplot(df, aes(x = DATE)) +
    geom_line(aes(y = A, color = col1), linewidth = 0.7) +
    geom_line(aes(y = B, color = col2), linewidth = 0.7) +
    geom_line(
      aes(y = diff, color = "Difference"),
      linewidth = 0.8) +
    scale_color_manual(
      values = c(col1 = "red", col2 = "blue", "Difference" = "black")
    ) +
    labs(title = paste(gsub("_", "/", col1), "vs", gsub("_", "/", col2)),
      x = "",
      y = "Log-returns",
      color = "") +
    theme_minimal() +
    theme(
      panel.border = element_rect(colour = "black", fill = NA, linewidth = 0.4),
      panel.grid.major.y = element_line(colour = "grey80", linewidth = 0.5),
      panel.grid.major.x = element_blank(),
      axis.text = element_text(color = "black"),
      legend.text = element_text(face = "bold", size = 10),
      legend.position = "bottom",
      legend.margin = margin(t = -15),
      panel.grid.minor = element_blank()
    )
}


plots_pairs <- map(pairs, ~ plot_pair(.x[1], .x[2], log_returns))
plots_pairs[[2]]

#CORRELATION HEATMAPS
###############################################################################
library(tidyr)

curr_cols <- c("USD_EUR", "JPY_EUR", "GBP_EUR", "CNY_EUR", "CHF_EUR", "AUD_EUR")

df <- data.frame(DATE = vol_3m$DATE,
  vol_3m[ , curr_cols],
  VIX = VIX_index_m$VIX_m)

df_low  <- df %>% filter(VIX <  VIX_q75)
df_high <- df %>% filter(VIX >= VIX_q75)
corr_low  <- cor(df_low[ , curr_cols],  use = "complete.obs")
corr_high <- cor(df_high[ , curr_cols], use = "complete.obs")


corr_to_long <- function(corr_mat, regime) {as.data.frame(corr_mat) %>%
    mutate(Currency1 = rownames(.)) %>%
    pivot_longer(-Currency1,
      names_to = "Currency2",
      values_to = "Correlation") %>%
    mutate(Regime = regime)
}

corr_long <- bind_rows(
  corr_to_long(corr_high, "High VIX"),
  corr_to_long(corr_low,  "Low VIX"))

corr_long$Regime <- factor(
  corr_long$Regime,
  levels = c("Low VIX", "High VIX"))

corr_long <- corr_long %>%
  mutate(
    Currency1 = factor(Currency1, levels = curr_cols),
    Currency2 = factor(Currency2, levels = curr_cols))

ggplot(corr_long, aes(x = Currency1, y = Currency2, fill = Correlation)) +
  geom_tile(color = "white") +
  scale_fill_gradient2(low = "blue", mid = "white", high = "red",
    midpoint = 0,
    limits = c(-1, 1)) +
  facet_wrap(~ Regime) +
  scale_x_discrete(labels = function(x) gsub("_EUR", "", x)) +
  scale_y_discrete(labels = function(x) gsub("_EUR", "", x)) +
  facet_wrap(~ Regime) +
  labs(
    title = "",
    x = "",
    y = "",
    fill = "Correlation") +
  theme_minimal(base_size = 12) +
  theme(
    axis.text.x = element_text(color = "black", angle = 90, hjust = 0, vjust = 0.5),
    axis.text.y = element_text(color = "black"),
    panel.grid = element_blank(),
    strip.text = element_text(face = "bold"))

#Matrix
corr_low_mat <- corr_long %>%
  filter(Regime == "Low VIX") %>%
  select(Currency1, Currency2, Correlation) %>%
  pivot_wider(
    names_from  = Currency2,
    values_from = Correlation)
corr_low_mat

corr_high_mat <- corr_long %>%
  filter(Regime == "High VIX") %>%
  select(Currency1, Currency2, Correlation) %>%
  pivot_wider(
    names_from  = Currency2,
    values_from = Correlation)

corr_high <- as.matrix(corr_high_mat[ , -1])
rownames(corr_high) <- corr_high_mat$Currency1
round(corr_high, 3)

#FX NETWORK
###############################################################################
library(igraph)
curr_cols <- c("USD_EUR", "JPY_EUR", "GBP_EUR", "CNY_EUR", "CHF_EUR", "AUD_EUR")

corr_mat <- cor(
  dataset_norm[, curr_cols],
  use = "complete.obs")

adjacency <- abs(corr_mat)
#adjacency <- corr_mat
diag(adjacency) <- 0

g_fx <- graph_from_adjacency_matrix(
  adjacency,
  mode = "undirected",
  weighted = TRUE,
  diag = FALSE)

V(g_fx)$name <- gsub("_EUR", "", V(g_fx)$name)

layout_hexagon <- function(n) {
  angles <- seq(0, 2 * pi, length.out = n + 1)[- (n + 1)]
  cbind(cos(angles), sin(angles))}
layout_hex <- layout_hexagon(6)

plot(
  g_fx,
  vertex.size  = 50,
  vertex.color = "gold",
  vertex.label.color = "black",
  vertex.label.cex = 0.95,
  edge.width = E(g_fx)$weight * 8,
  edge.color = "darkgrey",
  layout = layout_with_fr)

#Regime comparison
df_low  <- dataset_norm[VIX_index_m$VIX_m <  VIX_q75, curr_cols]
df_high <- dataset_norm[VIX_index_m$VIX_m >= VIX_q75, curr_cols]
corr_low  <- cor(df_low,  use = "complete.obs")
corr_high <- cor(df_high, use = "complete.obs")

make_fx_network <- function(corr_mat) {
  adj <- abs(corr_mat)
  diag(adj) <- 0
  graph_from_adjacency_matrix(adj, mode = "undirected", weighted = TRUE)}

g_low  <- make_fx_network(corr_low)
g_high <- make_fx_network(corr_high)
V(g_low)$name  <- gsub("_EUR", "", V(g_low)$name)
V(g_high)$name <- gsub("_EUR", "", V(g_high)$name)

par(mfrow = c(1, 2))
plot(g_low,
     main = "Low VIX",
     vertex.size = 48,
     vertex.color = "gold",
     vertex.label.color = "black",
     vertex.label.cex = 0.85,
     edge.width = E(g_low)$weight * 8,
     layout = layout_with_fr)
plot(g_high,
     main = "High VIX",
     vertex.size = 48,
     vertex.color = "gold",
     vertex.label.color = "black",
     vertex.label.cex = 0.85,
     edge.width = E(g_high)$weight * 8,
     layout = layout_with_fr)
par(mfrow = c(1, 1))


par(mfrow = c(1, 2))
plot(
  g_fx,
  main = "All periods",
  vertex.size = 48,
  vertex.color = "gold",
  vertex.label.color = "black",
  vertex.label.cex = 0.85,
  edge.width = E(g_low)$weight * 8,
  layout = layout_with_fr)
plot(g_high,
     main = "Stress periods",
     vertex.size = 48,
     vertex.color = "gold",
     vertex.label.color = "black",
     vertex.label.cex = 0.85,
     edge.width = E(g_high)$weight * 8,
     layout = layout_with_fr)
par(mfrow = c(1, 1))