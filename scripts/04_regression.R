df_clean <- readRDS("data/df_clean.rds")

df_clean



model_1 <- lm(
  charges ~ age +
    bmi +
    smoker +
    chronic_condition,
  data=df_clean
)


model_2 <- lm(
  charges ~ .- customer_id,
  data = df_clean
)


summary_model_1 <- summary(model_1)
summary_model_2 <- summary(model_2)


model_diagnostic <- df_clean %>% 
  mutate(
    fitted_value = fitted(model_1),
    residual = resid(model_1)
  )

model_diagnostic %>% 
  select(charges, fitted_value, residual) %>% 
  slice_head(n = 10)



ggplot(model_diagnostic, aes(x = fitted_value, y = residual)) +
  geom_point(alpha = 0.5) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  labs(
    title = "Residualer mot predikterade värden",
    x = "Predikterat pris",
    y = "Residual"
  )


predict_vs_real <- ggplot(model_diagnostic, aes(x = fitted_value, y = charges)) +
  geom_point(alpha = 0.5) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "red") +
  labs(
    title = "Faktiskt pris mot predikterat pris",
    x = "Predikterat pris",
    y = "Faktiskt pris"
  )

ggsave("output/figures/predict_vs_real.png", predict_vs_real, width = 8, height = 5)












