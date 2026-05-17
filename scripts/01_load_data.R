library(tidyverse)
df <- read.csv("data/insurance_costs.csv")


# Antal rader och kolumner
dim(df)


# Snabb överblick över variablerna
glimpse(df)


# datatyper

sapply(df, class)

# saknade värden 

df |> 
  summarise(across(everything(), ~sum(is.na(.))))

# andel saknade värden 

colMeans(is.na(df))

# Extremvärden
summary(df)


# unika värden 

unique(df$sex)
unique(df$region)
unique(df$smoker)
unique(df$chronic_condition)
unique(df$exercise_level)
unique(df$plan_type)
unique(df$prior_accidents)
unique(df$prior_claims)
unique(df$annual_checkups)


# checkar all rader som är NA

df_null <- df_clean |>
  filter(if_any(everything(), is.na))

# andelen av obeservationerna som har minst ett saknat värde
df |> 
  summarise(andelen = mean(if_any(everything(), is.na)))

