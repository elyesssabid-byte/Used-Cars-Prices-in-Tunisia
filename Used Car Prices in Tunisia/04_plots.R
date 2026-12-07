# ==============================================================
# 04_plots.R  -  Figures for the poster
# ==============================================================

library(tidyverse)

dir.create("figures", showWarnings = FALSE)   # create the folder if it is missing

cars       <- read_csv("data/cars_clean.csv", show_col_types = FALSE)
results    <- read_csv("data/regression_results.csv", show_col_types = FALSE)
importance <- read_csv("data/importance.csv", show_col_types = FALSE)

# ---- Common settings ------------------------------------------
theme_set(theme_minimal(base_size = 16))     # large text for an A0 poster
dt <- scales::label_number(big.mark = " ")   # 100000 -> 100 000

# save a chart as a PDF of 10 x 7 inches (cairo handles French accents)
save_plot <- function(plot, name) {
  ggsave(str_c("figures/", name, ".pdf"), plot,
         width = 10, height = 7, device = cairo_pdf)
}

# ---- 1. Distribution of prices --------------------------------
# log scale: prices are very spread out, a log axis shows the whole market
p1 <- ggplot(cars, aes(price)) +
  geom_histogram(bins = 35, fill = "steelblue", colour = "white") +
  geom_vline(xintercept = median(cars$price), linetype = "dashed") +
  scale_x_log10(labels = dt) +
  labs(title = "Distribution des prix (ligne : médiane)",
       x = "Prix en DT (échelle log)", y = "Nombre d'annonces")

# ---- 2. Price against age, by gearbox -------------------------
# on a log axis, a straight line means a constant % loss per year
p2 <- ggplot(cars, aes(age, price, colour = gearbox)) +
  geom_point(alpha = 0.3) +                # transparent points: many overlap
  geom_smooth(method = "lm") +             # fitted line and its 95 % band
  scale_y_log10(labels = dt) +
  labs(title = "Le prix baisse avec l'âge",
       x = "Âge (années)", y = "Prix en DT (échelle log)", colour = "Boîte")

# ---- 3. Gearbox compared within similar horsepower ------------
# fiscal horsepower grouped into classes; n = number of ads in each box
cars_cv <- cars |>
  mutate(cv_class = cut(horsepower, c(0, 5, 7, 10, Inf),
                        labels = c("4-5 CV", "6-7 CV", "8-10 CV", "11 CV et +")))
n_lab <- cars_cv |> count(cv_class, gearbox)

p3 <- ggplot(cars_cv, aes(cv_class, price, fill = gearbox)) +
  geom_boxplot() +
  geom_text(data = n_lab,
            aes(y = 5500, label = str_c("n=", n), group = gearbox),
            position = position_dodge(width = 0.75), size = 4) +
  scale_y_log10(labels = dt) +
  labs(title = "Boîte automatique et puissance",
       x = "Puissance fiscale", y = "Prix en DT (échelle log)", fill = "Boîte")

# ---- 4. Effects estimated by the regression -------------------
# readable labels for the coefficients we show
effect_names <- c(
  age                = "1 an de plus",
  km_10k             = "10 000 km de plus",
  horsepower         = "1 CV de plus",
  gearboxAutomatique = "Automatique (vs manuelle)",
  fuelDiesel         = "Diesel (vs essence)",
  fuelHybride        = "Hybride (vs essence)",
  fuelElectrique     = "Électrique (vs essence)"
)

# two panels: effects per unit, and gaps against a reference category
# (the two kinds of effect cannot be compared directly)
p4 <- results |>
  filter(term %in% names(effect_names)) |>
  mutate(label = fct_reorder(effect_names[term], estimate_pct),
         group = if_else(term %in% c("age", "km_10k", "horsepower"),
                         "Effet par unité", "Écart vs catégorie de référence")) |>
  ggplot(aes(estimate_pct, label)) +
  geom_vline(xintercept = 0, linetype = "dashed") +   # no effect
  geom_pointrange(aes(xmin = conf.low_pct, xmax = conf.high_pct)) +   # estimate and 95 % interval
  facet_grid(group ~ ., scales = "free_y", space = "free_y") +
  labs(title = "Effets estimés sur le prix (IC à 95 %)",
       x = "Variation du prix (%), toutes choses égales par ailleurs", y = NULL)

# ---- 5. Profile of automatic vs manual cars -------------------
# age, mileage and horsepower side by side; the median is written on each box
p5 <- cars |>
  select(gearbox, age, mileage, horsepower) |>
  pivot_longer(-gearbox, names_to = "var", values_to = "value") |>
  mutate(var = factor(var, levels = c("age", "mileage", "horsepower"),
                      labels = c("Âge (années)", "Kilométrage (km)", "Puissance fiscale (CV)"))) |>
  ggplot(aes(gearbox, value, fill = gearbox)) +
  geom_boxplot(show.legend = FALSE) +
  stat_summary(fun = median, geom = "text", aes(label = round(after_stat(y))),
               vjust = -0.8, size = 5) +
  facet_wrap(~ var, scales = "free_y") +
  labs(title = "Profil des boîtes automatiques et manuelles (médiane annotée)",
       x = "Boîte", y = NULL)

# ---- 6. Spearman correlation heatmap --------------------------
p6 <- cars |>
  select(price, age, mileage, horsepower) |>
  cor(method = "spearman") |>
  as_tibble(rownames = "var1") |>
  pivot_longer(-var1, names_to = "var2", values_to = "rho") |>
  mutate(across(c(var1, var2),
                \(x) factor(x, levels = c("price", "age", "mileage", "horsepower"),
                            labels = c("Prix", "Âge", "Km", "Puissance")))) |>
  ggplot(aes(var1, var2, fill = rho)) +
  geom_tile(colour = "white") +
  geom_text(aes(label = sprintf("%.2f", rho)), size = 6) +
  scale_fill_gradient2(low = "firebrick", mid = "white", high = "steelblue",
                       limits = c(-1, 1)) +
  labs(title = "Corrélations de Spearman", x = NULL, y = NULL, fill = expression(rho))

# ---- 7. Price against mileage ---------------------------------
p7 <- ggplot(cars, aes(mileage, price, colour = gearbox)) +
  geom_point(alpha = 0.3) +
  scale_x_continuous(labels = dt) + scale_y_log10(labels = dt) +
  labs(title = "Le prix baisse avec le kilométrage",
       x = "Kilométrage (km)", y = "Prix en DT (échelle log)", colour = "Boîte")

# ---- 8. Brand effects (reference: Volkswagen) -----------------
p8 <- results |>
  filter(str_starts(term, "brand_group")) |>
  mutate(brand = str_remove(term, "brand_group") |> str_to_title() |>
           str_replace("Other", "Autres marques")) |>
  ggplot(aes(estimate_pct, fct_reorder(brand, estimate_pct))) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_pointrange(aes(xmin = conf.low_pct, xmax = conf.high_pct)) +
  labs(title = "Effet de la marque (vs Volkswagen, IC à 95 %)",
       x = "Variation du prix (%)", y = NULL)

# ---- 10. What matters most: share of price variation ----------
# part of the variation of log(price) explained by each factor on its own
# (data/importance.csv comes from section 7 of 03_analysis.R)
factor_names <- c(age         = "Âge",
                  km_10k      = "Kilométrage",
                  horsepower  = "Puissance fiscale",
                  gearbox     = "Boîte",
                  fuel        = "Énergie",
                  brand_group = "Marque")

p10 <- importance |>
  mutate(label = factor_names[facteur]) |>
  ggplot(aes(part_pct, fct_reorder(label, part_pct))) +
  geom_col(fill = "steelblue") +
  geom_text(aes(label = str_c(part_pct, " %")), hjust = -0.1, size = 6) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.15))) +   # room for the labels
  labs(title = "Ce qui explique le prix, facteur par facteur",
       x = "Part propre de la variation du prix (%)", y = NULL)

# ---- Save all figures -----------------------------------------
save_plot(p1,  "01_distribution")
save_plot(p2,  "02_age")
save_plot(p3,  "03_boite_cv")
save_plot(p4,  "04_effets")
save_plot(p5,  "05_profil_boite")
save_plot(p6,  "06_spearman")
save_plot(p7,  "07_km")
save_plot(p8,  "08_marques")
save_plot(p10, "10_importance")   # 09 is the diagnostics figure from 03_analysis.R

# show them in the Plots pane (use the back arrow to go through them)
p1; p2; p3; p4; p5; p6; p7; p8; p10