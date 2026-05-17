library(tidyverse)

df <- read.csv("data/insurance_costs.csv")


# ---- städar datan ----
df_clean <- df |>
  rename_with(tolower) |>
  mutate(
    across(
      where(is.character) & !customer_id,
      ~ na_if(trimws(tolower(.x)), "")
    )
  )

# --- kollar så att det är rätt distinkta värden i kolumnerna ---

unique(df$region)
unique(df_clean$region)

unique(df$smoker)
unique(df_clean$smoker)

unique(df$exercise_level)
unique(df_clean$exercise_level)

unique(df$plan_type)
unique(df_clean$plan_type)


# ---- hanterar saknade värden för resternade kolumner ----

rows_with_na <- df %>%
  filter(if_any(everything(), is.na))

rows_with_na

df_clean <- na.omit(df_clean)

# --- Skapa nya kolumner

df_clean <- df_clean %>%
  mutate(
    history_score =
      prior_accidents +
      prior_claims
  )



# ---- konverterar kategoriska kolumner för analys ----

df_clean$smoker <- factor(df_clean$smoker, levels = c("no", "yes"))
df_clean$chronic_condition <- factor(df_clean$chronic_condition, levels = c("no", "yes"))
df_clean$plan_type <- factor(df_clean$plan_type, levels = c("basic", "standard", "premium"))
df_clean$exercise_level <- factor(df_clean$exercise_level, levels = c("low", "medium", "high"))

saveRDS(df_clean, "data/df_clean.rds")



