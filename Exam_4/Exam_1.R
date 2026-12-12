library(tidyverse)
df <- read_csv("cleaned_covid_data.csv")
A_states <- df %>%
  filter(grepl("^A", Province_State))
ggplot(A_states, aes(x = Last_Update, y = Deaths)) +
  geom_point() +
  geom_smooth(method = "loess", se = FALSE) +
  facet_wrap(~ Province_State, scales = "free") +
  theme_minimal() +
  labs(
    title = "COVID-19 Deaths Over Time (States Starting with 'A')",
    x = "Date",
    y = "Deaths"
  )
state_max_fatality_rate <- df %>%
  group_by(Province_State) %>%
  summarize(Maximum_Fatality_Ratio = max(Case_Fatality_Ratio, na.rm = TRUE)) %>%
  arrange(desc(Maximum_Fatality_Ratio))
state_max_fatality_rate %>%
  mutate(Province_State = factor(Province_State, levels = Province_State)) %>%
  ggplot(aes(x = Province_State, y = Maximum_Fatality_Ratio)) +
  geom_col() +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5)) +
  labs(
    title = "Peak Case Fatality Ratio by State",
    x = "State",
    y = "Maximum Fatality Ratio"
  )
df %>%
  group_by(Last_Update) %>%
  summarize(Total_Deaths = sum(Deaths, na.rm = TRUE)) %>%
  ggplot(aes(x = Last_Update, y = Total_Deaths)) +
  geom_line() +
  theme_minimal() +
  labs(
    title = "Cumulative US COVID-19 Deaths Over Time",
    x = "Date",
    y = "Cumulative Deaths"
  )
