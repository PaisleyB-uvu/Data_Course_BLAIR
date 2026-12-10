library(tidyverse)
unicef_data <- read_csv("unicef-u5mr.csv")
unicef_tidy <- unicef_data %>%
  pivot_longer(
    cols = starts_with("U5MR."),
    names_to = "Year",
    names_prefix = "U5MR.",
    values_to = "U5MR"
  ) %>%
  mutate(Year = as.numeric(Year))
  ggplot(data = unicef_tidy, aes(x = Year, y = U5MR, group = CountryName)) +
  geom_line() +
  facet_wrap(~ Continent) +
  theme_bw() +
  labs(
    x = "Year",
    y = "U5MR"
  )
ggsave("BLAIR_Plot_1.png", width = 8, height = 6, dpi = 300)
unicef_continent_means <- unicef_tidy %>%
group_by(Continent, Year) %>%
  summarise(
    Mean_U5MR = mean(U5MR, na.rm = TRUE),
    .groups = "drop"                      
  )
ggplot(data = unicef_continent_means, aes(x = Year, y = Mean_U5MR, color = Continent, group = Continent)) +
  geom_line(linewidth = 1.5) +  
  theme_bw() +                 
  labs(
    x = "Year",
    y = "Mean_U5MR",
    color = "Continent"
  )
ggsave("BLAIR_Plot_2.png", width = 8, height = 6, dpi = 300)
mod1 <- lm(U5MR ~ Year, data = unicef_tidy)
mod2 <- lm(U5MR ~ Year + Continent, data = unicef_tidy)
mod3 <- lm(U5MR ~ Year * Continent, data = unicef_tidy)
library(broom)
model_comparison <- bind_rows(
  glance(mod1) %>% mutate(model = "mod1 (Year Only)"),
  glance(mod2) %>% mutate(model = "mod2 (Year + Continent)"),
  glance(mod3) %>% mutate(model = "mod3 (Year * Continent)")
) %>% 
  select(model, r.squared, adj.r.squared, AIC, BIC)
print(model_comparison)
unicef_predictions <- unicef_tidy %>%
  mutate(
    mod1 = predict(mod1, newdata = .),
    mod2 = predict(mod2, newdata = .),
    mod3 = predict(mod3, newdata = .)
  ) %>%
  pivot_longer(
    cols = c(mod1, mod2, mod3),
    names_to = "Model",
    values_to = "pred"
  )
ggplot(data = unicef_predictions, aes(x = Year, y = pred, color = Continent, group = Continent)) +
  geom_line(linewidth = 1.2) +
  facet_wrap(~ Model) +
  theme_bw() +
  labs(
    title = "Model predictions",
    x = "Year",
    y = "Predicted U5MR",
    color = "Continent"
  )
ecuador_2020 <- data.frame(
  CountryName = "Ecuador",
  Continent = "Americas",
  Year = 2020
)
pred_mod3 <- predict(mod3, newdata = ecuador_2020)
reality <- 13
error_mod3 <- pred_mod3 - reality
cat("Mod3 Prediction:", pred_mod3, "\n")
cat("Mod3 Error:", error_mod3, "\n\n")
mod4 <- lm(log(U5MR) ~ Year * Continent, data = unicef_tidy)
pred_mod4 <- exp(predict(mod4, newdata = ecuador_2020))
error_mod4 <- pred_mod4 - reality
bonus_table <- data.frame(
  Model = "mod4",
  Prediction = pred_mod4,
  Reality = reality
)
print(bonus_table)