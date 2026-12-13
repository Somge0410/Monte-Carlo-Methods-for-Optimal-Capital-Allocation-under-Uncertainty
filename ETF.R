set.seed(46)

# Historical annual parameters
cagr_annual <- 0.0668#This is a historical estimate, we have a that in a span of 10 years MSCI World grew by a factor of approximately (1 + cagr)^10.
sigma_annual <- 0.139408# This is a historical estimate of the annualized volatility of MSCI World EUR net returns.

# Convert to monthly parameters
cagr <- (1 + cagr_annual)^(1/12) - 1
sigma <- sigma_annual / sqrt(12)

mu <- log1p(cagr) + sigma^2 / 2
#simulate 30 years of monthly returns
months <- 30 * 12
N_paths <- 10000

Z <- matrix(rnorm(months * N_paths), nrow = months)

X_paths <- exp(mu - sigma^2 / 2 + sigma * Z) # We assume that returns a log_normal distributed. We want that E[log X]=log(1+cagr).


threshold <- 0.25 # Drawdown threshold for the constraint
threshold_prob <- 0.20 # Maximum allowed probability of exceeding the drawdown threshold


# Evaluate one investment fraction

evaluate <- function(f) {

  n <- ncol(X_paths)

  wealth <- rep(1, n)
  peaks <- rep(1, n)
  max_drawdown <- numeric(n)

  total_log <- 0

  for (t in seq_len(nrow(X_paths))) {

    returns <- 1 + f * (X_paths[t, ] - 1)

    wealth <- wealth * returns

    peaks <- pmax(peaks, wealth)

    max_drawdown <- pmax(
      max_drawdown,
      1 - wealth / peaks
    )

    total_log <- total_log + sum(log(returns))
  }

  c(
    growth = 12 * total_log / length(X_paths),
    risk = mean(max_drawdown >= threshold)
  )
}


# Evaluate fractions from 0% to 100%
fractions <- seq(0, 1, by = 0.01)

results_normal <- t(sapply(fractions, evaluate))

# Find fractions satisfying the risk constraint
valid <- which(results_normal[, "risk"] <= threshold_prob)

# Maximize growth among valid fractions
best <- valid[which.max(results_normal[valid, "growth"])]

cat("Optimal fraction:", fractions[best], "\n")
cat("Estimated drawdown probability:",
    results_normal[best, "risk"], "\n")

library(readxl)

data <- read_excel("historyIndex.xls",skip=7, col_names=c("date","level"))

prices <- as.numeric(data$level)
data <- data[!is.na(prices), ]
prices <- as.numeric(data$level)
X_historical <- prices[-1] / prices[-length(prices)]

# Check that everything worked
print(length(X_historical))
print(anyNA(X_historical))
print(summary(X_historical))
months <- 360
N_paths <- 10000

X_paths <- matrix(
  sample(X_historical, months * N_paths, replace = TRUE),
  nrow = months
)
#annualized historical growth rate (CAGR)
historical_cagr<- exp(12*mean(log(X_historical)))-1
#annualized historical volatility
historical_sigma<-sd(log(X_historical)) * sqrt(12)
cat("Historical CAGR:", historical_cagr, "\n")
cat("Historical volatility:", historical_sigma, "\n")   
# Evaluate fractions from 0% to 100%
fractions <- seq(0, 1, by = 0.01)

results_historical <- t(sapply(fractions, evaluate))

# Find fractions satisfying the risk constraint
valid <- which(results_historical[, "risk"] <= threshold_prob)

# Maximize growth among valid fractions
best <- valid[which.max(results_historical[valid, "growth"])]

cat("Optimal fraction:", fractions[best], "\n")
cat("Estimated drawdown probability:",
    results_historical[best, "risk"], "\n")

{
library(ggplot2)
library(patchwork)
library(scales)

df <- rbind(
  data.frame(
    fraction = fractions,
    growth = results_normal[, "growth"],
    risk = results_normal[, "risk"],
    model = "Lognormal"
  ),
  data.frame(
    fraction = fractions,
    growth = results_historical[, "growth"],
    risk = results_historical[, "risk"],
    model = "Historical bootstrap"
  )
)

# Consistent color palette
colors <- c(
  "Lognormal" = "#2563EB",
  "Historical bootstrap" = "#E86A48"
)

# Shared visual theme
theme_finance <- theme_minimal(
  base_size = 13,
  base_family = "Segoe UI"
) +
  theme(
    plot.title = element_text(
      face = "bold", size = 17,
      color = "#172033",
      margin = margin(b = 10)
    ),
    plot.subtitle = element_text(
      size = 11, color = "#64748B"
    ),
    axis.title = element_text(
      size = 11, color = "#475569"
    ),
    axis.text = element_text(
      size = 10, color = "#64748B"
    ),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.grid.major.y = element_line(
      color = "#E9EDF3", linewidth = 0.4
    ),
    legend.position = "top",
    legend.title = element_blank(),
    legend.text = element_text(size = 11),
    plot.margin = margin(15, 15, 15, 15)
  )

# Expected growth
p1 <- ggplot(df, aes(fraction, growth, color = model)) +
  geom_line(linewidth = 1.4, lineend = "round") +
  scale_color_manual(values = colors) +
  scale_x_continuous(
    labels = label_percent(),
    breaks = seq(0, 1, 0.25)
  ) +
  scale_y_continuous(
    labels = label_percent(accuracy = 0.1)
  ) +
  labs(
    title = "Long-term growth",
    subtitle = "Annualized expected logarithmic return",
    x = "Equity allocation",
    y = "Expected log return"
  ) +
  theme_finance

# Drawdown probability
p2 <- ggplot(df, aes(fraction, risk, color = model)) +
  geom_hline(
    yintercept = threshold_prob,
    linetype = "dashed",
    color = "#94A3B8",
    linewidth = 0.7
  ) +
  geom_line(linewidth = 1.4, lineend = "round") +
  scale_color_manual(values = colors) +
  scale_x_continuous(
    labels = label_percent(),
    breaks = seq(0, 1, 0.25)
  ) +
  scale_y_continuous(
    labels = label_percent(),
    limits = c(0, 1)
  ) +
  annotate(
    "text",
    x = 0.98,
    y = threshold_prob + 0.035,
    label = "Risk limit",
    hjust = 1,
    color = "#64748B",
    size = 3.5
  ) +
  labs(
    title = "Downside risk",
    subtitle = paste0(
      "Probability of a ", threshold * 100,
      "% drawdown over 30 years"
    ),
    x = "Equity allocation",
    y = "Drawdown probability"
  ) +
  theme_finance

dashboard <- (p1 + p2) +
  plot_layout(guides = "collect") +
  plot_annotation(
    title = "MSCI WORLD  /  PORTFOLIO RISK ANALYSIS",
    subtitle = "Historical bootstrap vs. lognormal simulation"
  )

print(dashboard)

# Export a high-resolution image
ggsave(
  "portfolio_analysis.png",
  plot = dashboard,
  width = 14,
  height = 6.5,
  dpi = 200,
  bg = "white",
  device = ragg::agg_png
)
}