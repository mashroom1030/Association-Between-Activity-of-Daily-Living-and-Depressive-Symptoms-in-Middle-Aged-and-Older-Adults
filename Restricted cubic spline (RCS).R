# =========================================================
# Restricted Cubic Spline Analysis
# =========================================================

# -----------------------------
# 1. Load required packages
# -----------------------------
library(dplyr)
library(readxl)
library(tidyr)
library(rms)
library(ggplot2)
library(splines)
library(showtext)

# Add font (to avoid Calibri character overlap)
font_add("Calibri", "C:/Windows/Fonts/calibri.ttf")
showtext_auto()
fonts()

# -----------------------------
# 2. Read and clean data
# -----------------------------
data <- read_excel("XXXX/XXX.xlsx")

# -----------------------------
# 3. Calculate mean ADL score
# -----------------------------
data <- data %>%
  mutate(ADLmean = rowMeans(select(., ADL_2011, ADL_2013), na.rm = TRUE))

# Add small jitter to break excessive ties at zero
data <- data %>%
  mutate(ADLmean = jitter(ADLmean, amount = 0.05))

# -----------------------------
# 4. Reshape to long format (construct survival data)
# -----------------------------
long_data <- data %>%
  pivot_longer(
    cols = c(Deptotal_2015, Depression_2015,
             Deptotal_2018, Depression_2018,
             Deptotal_2020, Depression_2020),
    names_to = c(".value", "wave"),
    names_pattern = "(Deptotal|Depression)_(\\d+)"
  ) %>%
  mutate(
    time = case_when(
      wave == "2015" ~ 4,  # Baseline to 2015
      wave == "2018" ~ 7,
      wave == "2020" ~ 9
    ),
    event = Depression
  )

# -----------------------------
# 5. Set up rms data distribution object
# -----------------------------
dd <- datadist(long_data %>% select(-剔除))
options(datadist = "dd")

# -----------------------------
# 6. Fit Cox proportional hazards model with RCS
# -----------------------------
cox_model <- cph(
  Surv(time, event) ~ rcs(ADLmean, 4) +
    Sex + Age + Education + Employment + Marital + children +
    Smoke + Drink + `Life satisfaction`,
  data = long_data,
  x = TRUE, y = TRUE, surv = TRUE
)

# -----------------------------
# 7. Extract overall and non-linear P-values
# -----------------------------
anova_res <- anova(cox_model)

p_overall <- anova_res["ADLmean", "P"]
p_nonlinear <- anova_res[" Nonlinear", "P"]

format_p <- function(p) {
  if (is.na(p)) return(NA)
  if (p < 0.001) return("<0.001")
  sprintf("%.3f", p)
}

p_label <- paste0(
  "P overall: ", format_p(p_overall),
  "\nP nonlinear: ", format_p(p_nonlinear)
)

# -----------------------------
# 8. Predict hazard ratio curve
# -----------------------------
pred <- Predict(cox_model, ADLmean, fun = exp, conf.int = 0.95)
pred_df <- as.data.frame(pred)

# -----------------------------
# 9. Plot and export PDF
# -----------------------------
p <- ggplot(pred_df, aes(x = ADLmean, y = yhat)) +
  geom_line(color = "#E64B35", size = 1) +
  geom_ribbon(aes(ymin = lower, ymax = upper),
              alpha = 0.3, fill = "#E64B35") +
  geom_hline(yintercept = 1, linetype = "dashed", color = "black") +
  labs(
    x = "Mean ADL",
    y = "Hazard Ratio (HR)",
    title = "CHARLS"
  ) +
  
  # Set x-axis starting from zero
  scale_x_continuous(
    expand = c(0, 0),
    limits = c(0, max(pred_df$ADLmean))
  ) +
  
  annotate(
    "text",
    x = (max(pred_df$ADLmean)) * 0.05,
    y = max(pred_df$upper) * 0.95,
    label = p_label,
    hjust = 0,
    size = 5,
    lineheight = 1.1
  ) +
  theme_minimal(base_size = 14) +
  theme(
    text = element_text(family = "Calibri"),
    axis.title = element_text(face = "bold"),
    axis.text = element_text(color = "black"),
    panel.grid = element_blank(),
    axis.line = element_line(color = "black"),
    plot.title = element_text(hjust = 0.5)
  )

# Display plot
p

# Save as PDF (Cairo rendering ensures correct font embedding)
ggsave(
  "XXXX/XXX.pdf",
  plot = p,
  device = cairo_pdf,
  width = 8,
  height = 6
)

# =========================================================
# End of script
# =========================================================

