# ==============================================================
# 03_analysis.R  -  Descriptive statistics, tests and regression
# ==============================================================

library(tidyverse)
library(broom)      # tidy model output
library(patchwork)  # place two plots side by side

dir.create("data",    showWarnings = FALSE)   # create the folders if missing
dir.create("figures", showWarnings = FALSE)

cars <- read_csv("data/cars_clean.csv", show_col_types = FALSE)

# ---- 1. Descriptive statistics of price -----------------------
# reusable summary: count, centre and spread of price
price_stats <- function(data) {
  data |>
    summarise(
      n      = n(),
      mean   = mean(price),
      median = median(price),
      sd     = sd(price),
      q1     = quantile(price, 0.25),   # 25 % of ads are cheaper
      q3     = quantile(price, 0.75),   # 75 % of ads are cheaper
      .groups = "drop"
    )
}

cars |> price_stats()                              # whole market
cars |> group_by(gearbox) |> price_stats()         # by gearbox
cars |> group_by(fuel) |> price_stats()            # by fuel
cars |> group_by(brand_group) |> price_stats() |>  # by brand
  arrange(desc(median)) |> print(n = Inf)

# table for the poster: whole market and each gearbox
stats_table <- bind_rows(
  cars |> price_stats() |> mutate(group = "Ensemble"),
  cars |> group_by(gearbox) |> price_stats() |> mutate(group = gearbox) |> select(-gearbox)
)
write_csv(stats_table, "data/price_stats.csv")

# group sizes (needed to judge small categories such as electric)
cars |> count(gearbox)
cars |> count(fuel)
cars |> count(brand_group, sort = TRUE) |> print(n = Inf)

# ---- 2. Are automatics newer or more powerful than manuals? ---
gearbox_profile <- cars |>
  group_by(gearbox) |>
  summarise(n              = n(),
            median_age     = median(age),
            median_mileage = median(mileage),
            median_cv      = median(horsepower))
print(gearbox_profile)    # poster: age 5 vs 8, CV 8 vs 5
write_csv(gearbox_profile, "data/gearbox_profile.csv")

# ---- 3. Correlations between the numeric variables ------------
# Spearman correlation (rank based, from -1 to 1): suits skewed prices
cars |>
  select(price, age, mileage, horsepower) |>
  cor(method = "spearman") |>
  round(2)

# p-values of the correlations quoted on the poster
tribble(~x, ~y,
        "price", "age", "price", "mileage", "price", "horsepower", "age", "mileage") |>
  pmap_dfr(\(x, y) tidy(cor.test(cars[[x]], cars[[y]],
                                 method = "spearman", exact = FALSE)) |>
             mutate(x = x, y = y, .before = 1)) |>
  select(x, y, rho = estimate, p.value)

# ---- 4. Test: do automatic and manual prices differ? ----------
# Wilcoxon rank-sum test (no normality needed); conf.int = TRUE also gives
# the typical price gap in DT (effect size), not only a p-value
wilcox.test(price ~ gearbox, data = cars, conf.int = TRUE, exact = FALSE)

# ---- 5. Regression on log(price) ------------------------------
# reference category each effect is compared with
cars_model <- cars |>
  mutate(
    gearbox     = relevel(factor(gearbox), ref = "Manuelle"),
    fuel        = relevel(factor(fuel), ref = "Essence"),
    brand_group = relevel(factor(brand_group), ref = "volkswagen"),
    km_10k      = mileage / 10000      # mileage in units of 10,000 km
  )

# log(price) so that effects read as percentages
model <- lm(log(price) ~ age + km_10k + horsepower + gearbox + fuel + brand_group,
            data = cars_model)

# coefficients converted to % change in price: (exp(b) - 1) * 100
# (the intercept's % is a baseline price, not an effect: ignore it)
results <- tidy(model, conf.int = TRUE) |>
  mutate(across(c(estimate, conf.low, conf.high),
                \(b) (exp(b) - 1) * 100,
                .names = "{.col}_pct"))

results |>
  select(term, estimate_pct, conf.low_pct, conf.high_pct, p.value) |>
  print(n = Inf)

# model fit
glance(model) |>
  select(r.squared, adj.r.squared, sigma, nobs) |>
  write_csv("data/model_fit.csv")        # poster: adjusted R2 = 0.86
glance(model)$adj.r.squared              # share of price variation explained

# ---- 6. Save the regression results (used by 04_plots.R) ------
write_csv(results, "data/regression_results.csv")

# compact table for the poster: effect in %, 95 % interval, p-value
results |>
  filter(term != "(Intercept)") |>
  transmute(term,
            effet_pct = round(estimate_pct, 1),
            ic_bas    = round(conf.low_pct, 1),
            ic_haut   = round(conf.high_pct, 1),
            p         = format.pval(p.value, digits = 2, eps = 1e-4)) |>
  write_csv("data/regression_table.csv")

# ---- 7. Which factor explains most of the price? --------------
# Type II sums of squares: what each factor explains on its own,
# the other factors being already in the model
aov2 <- car::Anova(model, type = 2)

importance <- tibble(facteur = rownames(aov2), ss = aov2$`Sum Sq`) |>
  filter(facteur != "Residuals") |>
  # divide by the total sum of squares of log(price)
  mutate(part_pct = round(100 * ss / sum(anova(model)$`Sum Sq`), 1)) |>
  arrange(desc(part_pct))
write_csv(importance, "data/importance.csv")
importance

# ---- 8. Check the model's assumptions -------------------------
diag_data <- augment(model)

# residuals vs fitted values: no pattern = linear model is reasonable
d1 <- ggplot(diag_data, aes(.fitted, .resid)) +
  geom_point(alpha = 0.3) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_smooth(se = FALSE) +
  labs(title = "Résidus vs valeurs ajustées", x = "Valeurs ajustées", y = "Résidus")

# QQ plot: points on the line = residuals are close to a normal distribution
d2 <- ggplot(diag_data, aes(sample = .std.resid)) +
  stat_qq(alpha = 0.3) + stat_qq_line() +
  labs(title = "Normalité des résidus", x = "Quantiles théoriques", y = "Quantiles observés")

ggsave("figures/09_diagnostics.pdf", d1 + d2, width = 12, height = 6, device = cairo_pdf)

# collinearity between predictors: GVIF^(1/(2*Df)) above about 2.2 is a warning sign
car::vif(model)

# ---- 9. Does the automatic premium change with age? -----------
# add an age x gearbox interaction and compare it with the first model
model_int <- update(model, . ~ . + age:gearbox)
anova(model, model_int)                              # F-test of the interaction
tidy(model_int) |> filter(str_detect(term, "age"))   # slope of age, and its change for automatics