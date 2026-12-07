library(tidyverse)
library(broom)      # tidy model output
library(patchwork)  # place two plots side by side


cars <- read_csv("data/cars_clean.csv", show_col_types = FALSE)

# reusable summary: count, centre and spread of price
price_stats <- function(data) {
  data |>
    summarise(
      n      = n(),
      mean   = mean(price),
      median = median(price),
      sd     = sd(price),
      q1     = quantile(price, 0.25),
      q3     = quantile(price, 0.75),
      .groups = "drop"
    )
}

cars |> price_stats()                                 # whole market
cars |> group_by(gearbox) |> price_stats()            # by gearbox
cars |> group_by(fuel) |> price_stats()               # by fuel
cars |> group_by(brand_group) |> price_stats() |>     # by brand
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


# are automatics older or more powerful than manuals?
gearbox_profile <- cars |>
  group_by(gearbox) |>
  summarise(n              = n(),
            median_age     = median(age),
            median_mileage = median(mileage),
            median_cv      = median(horsepower))
print(gearbox_profile)    # poster: age 5 vs 8, CV 8 vs 5
write_csv(gearbox_profile, "data/gearbox_profile.csv")

# link between the numeric variables (-1 to 1)
cars |>
  select(price, age, mileage, horsepower) |>
  cor(method = "spearman") |>
  round(2)

# significance of the Spearman correlations quoted on the poster
tribble(~x, ~y,
        "price", "age", "price", "mileage", "price", "horsepower", "age", "mileage") |>
  pmap_dfr(\(x, y) tidy(cor.test(cars[[x]], cars[[y]],
                                 method = "spearman", exact = FALSE)) |>
             mutate(x = x, y = y, .before = 1)) |>
  select(x, y, rho = estimate, p.value)



# test: do automatic and manual prices differ?
wilcox.test(price ~ gearbox, data = cars, conf.int = TRUE, exact = FALSE)

# choose the reference category each effect is compared with
cars_model <- cars |>
  mutate(
    gearbox     = relevel(factor(gearbox), ref = "Manuelle"),
    fuel        = relevel(factor(fuel), ref = "Essence"),
    brand_group = relevel(factor(brand_group), ref = "volkswagen"),
    km_10k      = mileage / 10000      # mileage per 10,000 km
  )

# regression on log(price), so effects read as percentages
model <- lm(log(price) ~ age + km_10k + horsepower + gearbox + fuel + brand_group,
            data = cars_model)

results <- tidy(model, conf.int = TRUE) |>
  mutate(across(c(estimate, conf.low, conf.high),
                \(b) (exp(b) - 1) * 100,
                .names = "{.col}_pct"))

results |>
  select(term, estimate_pct, conf.low_pct, conf.high_pct, p.value) |>
  print(n = Inf)

glance(model) |>
  select(r.squared, adj.r.squared, sigma, nobs) |>
  write_csv("data/model_fit.csv")        # poster: adj. R2 = 0.86
glance(model)$adj.r.squared              # share of price variation explained

# check the model's assumptions
diag_data <- augment(model)
d1 <- ggplot(diag_data, aes(.fitted, .resid)) +
  geom_point(alpha = 0.3) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_smooth(se = FALSE) +
  labs(title = "Résidus vs valeurs ajustées", x = "Valeurs ajustées", y = "Résidus")
d2 <- ggplot(diag_data, aes(sample = .std.resid)) +
  stat_qq(alpha = 0.3) + stat_qq_line() +
  labs(title = "Normalité des résidus", x = "Quantiles théoriques", y = "Quantiles observés")
ggsave("figures/09_diagnostics.pdf", d1 + d2, width = 12, height = 6, device = cairo_pdf)


# collinearity between age and mileage (GVIF^(1/(2*Df)) above ~2.2 is a warning sign)
car::vif(model)

# does the automatic premium change with age? (Figure 2 suggests it shrinks)
model_int <- update(model, . ~ . + age:gearbox)
anova(model, model_int)
tidy(model_int) |> filter(str_detect(term, "age"))

write_csv(results, "data/regression_results.csv")

results |>
  filter(term != "(Intercept)") |>
  transmute(term,
            effet_pct = round(estimate_pct, 1),
            ic_bas    = round(conf.low_pct, 1),
            ic_haut   = round(conf.high_pct, 1),
            p         = format.pval(p.value, digits = 2, eps = 1e-4)) |>
  write_csv("data/regression_table.csv")



aov2 <- car::Anova(model, type = 2)
importance <- tibble(facteur = rownames(aov2), ss = aov2$`Sum Sq`) |>
  filter(facteur != "Residuals") |>
  mutate(part_pct = round(100 * ss / sum(anova(model)$`Sum Sq`), 1)) |>
  arrange(desc(part_pct))
write_csv(importance, "data/importance.csv")
importance



