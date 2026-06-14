df_clean <- readRDS("data/df_clean.rds")

library(ggplot2)
library(dplyr)
library(corrplot)

numeric_df <- df_clean %>%
  select(age, bmi, children, prior_accidents, prior_claims,
          annual_checkups, history_score, charges)


cor_matrix <- cor(numeric_df)


corrplot(cor_matrix, method = "color", type = "lower",
         addCoef.col = "black", number.cex = 0.7)

mean_charges <- mean(df_clean$charges)

distribution <- ggplot(df_clean, aes(x = charges)) +
  geom_histogram(bins = 30, fill = "#6FAED9") +
  labs(
    title = "Fördelning av försäkringskostnader",
    x = "Försäkringskostnad",
    y = "Antal personer"
  ) +
  geom_vline(
    xintercept = mean_charges,
    color = "red",
    linetype = "dashed",
    linewidth = 1
  ) +
  theme_gray(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold")
  )

bmi_vs_charges <- ggplot(df_clean, aes(x = bmi, y = charges)) +
  geom_point() +
  geom_smooth() +
  labs(
    title = "Samband mellan BMI och försäkringskostnad",
    x = "BMI (Body Mass Index)",
    y = "Försäkringskostnad"
  ) +
  theme_gray(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold")
  )


smoker_vs_charges <- ggplot(df_clean, aes(x = smoker, y = charges)) +
  geom_boxplot(fill = "#6FAED9") +
  labs(
    title = "Försäkringskostnader för rökare vs icke-rökare",
    x = "Rökstatus",
    y = "Försäkringskostnad"
  ) +
  theme_gray(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold")
  )



age_vs_charges <- ggplot(df_clean, aes(x = age, y = charges)) +
  geom_point() +
  geom_smooth() +
  labs(
    title = "Samband mellan ålder och försäkringskostnad",
    x = "Ålder",
    y = "Försäkringskostnad"
  ) +
  theme_gray(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold")
  )

exercise_vs_chages <- ggplot(df_clean, aes(x = exercise_level, y = charges)) +
  geom_boxplot(
    fill = "#6FAED9"
  ) +
  labs(
    title = "Samband mellan träning och försäkringskostnad",
    x = "Tränings nivå",
    y = "Försäkringskostnad"
  )


ggsave("output/figures/distribution.png", distribution, width = 8, height = 5)

ggsave("output/figures/distribution.png", distribution, width = 8, height = 5)
ggsave("output/figures/bmi_vs_charges.png", bmi_vs_charges, width = 8, height = 5)
ggsave("output/figures/smoker_vs_charges.png", smoker_vs_charges, width = 8, height = 5)
ggsave("output/figures/age_vs_charges.png", age_vs_charges, width = 8, height = 5)
ggsave("output/figures/exercise_vs_chages.png", exercise_vs_chages, width = 8, height = 5)

