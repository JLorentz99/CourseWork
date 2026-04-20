# Iris dataset analysis — Assignment 1
library(tidyverse)

# ---- Load & explore ---------------------------------------------------------
data(iris)
head(iris)
summary(iris)
str(iris)

# ---- Data manipulation ------------------------------------------------------
iris_summary <- iris |>
  group_by(Species) |>
  summarise(
    n                = n(),
    mean_sepal_len   = mean(Sepal.Length),
    mean_petal_len   = mean(Petal.Length),
    sd_petal_len     = sd(Petal.Length),
    petal_area_mean  = mean(Petal.Length * Petal.Width)
  )

iris_mod <- iris |>
  mutate(
    Petal.Area = Petal.Length * Petal.Width,
    Size       = if_else(Petal.Area > median(Petal.Area), "large", "small")
  )

write_csv(iris_summary, "assignment_1/results/iris_summary.csv")

# ---- Visualization ----------------------------------------------------------
p1 <- ggplot(iris_mod, aes(Sepal.Length, Petal.Length, color = Species)) +
  geom_point(size = 2, alpha = 0.8) +
  geom_smooth(method = "lm", se = FALSE) +
  labs(title = "Sepal vs petal length by species",
       x = "Sepal length (cm)", y = "Petal length (cm)") +
  theme_minimal()

ggsave("assignment_1/figures/sepal_vs_petal.png", p1, width = 7, height = 5, dpi = 300)

p2 <- ggplot(iris_mod, aes(Species, Petal.Area, fill = Species)) +
  geom_boxplot(alpha = 0.7) +
  geom_jitter(width = 0.15, alpha = 0.5) +
  labs(title = "Petal area by species", y = "Petal area (cm²)") +
  theme_minimal() +
  theme(legend.position = "none")

ggsave("assignment_1/figures/petal_area_boxplot.png", p2, width = 6, height = 5, dpi = 300)

