library(tidyverse)
library(readr)
file.copy("../Data/FacultySalaries_1995.csv", ".")
sal <- read_csv("FacultySalaries_1995.csv")
sal_clean <- sal %>%
  select(FedID, UnivName, State, Tier, 
         Assist = AvgAssistProfSalary, 
         Assoc = AvgAssocProfSalary, 
         Full = AvgFullProfSalary) %>%
  pivot_longer(cols = c(Assist, Assoc, Full),
               names_to = "Rank",
               values_to = "Salary") %>%
  filter(Tier != "VIIB")
ggplot(sal_clean, aes(x = Rank, y = Salary, fill = Rank)) +
  geom_boxplot() +
  facet_wrap(~ Tier) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 60, hjust = 1),
        strip.text = element_text(size = 12),
        axis.title = element_text(size = 14),
        legend.title = element_text(size = 14))
anova_mod <- aov(Salary ~ State + Tier + Rank, data = sal_clean)
file.copy("../Data/Juniper_Oils.csv", ".")
juniper <- read_csv("Juniper_Oils.csv")
chemicals <- c("alpha-pinene","para-cymene","alpha-terpineol","cedr-9-ene",
               "alpha-cedrene","beta-cedrene","cis-thujopsene","alpha-himachalene",
               "beta-chamigrene","cuparene","compound 1","alpha-chamigrene",
               "widdrol","cedrol","beta-acorenol","alpha-acorenol",
               "gamma-eudesmol","beta-eudesmol","alpha-eudesmol","cedr-8-en-13-ol",
               "cedr-8-en-15-ol","compound 2","thujopsenal")
juniper_clean <- juniper %>%
  pivot_longer(cols = all_of(chemicals),
               names_to = "ChemicalID",
               values_to = "Concentration")
head(juniper_clean)
ggplot(juniper_clean, aes(x = YearsSinceBurn, y = Concentration)) +
  geom_smooth() +
  facet_wrap(~ ChemicalID, scales = "free_y") +
  theme_minimal()
library(broom)
glm_mod <- glm(Concentration ~ YearsSinceBurn * ChemicalID, data = juniper_clean)
sig_chems <- tidy(glm_mod) %>%
  filter(p.value < 0.05) %>%
  mutate(term = str_remove(term, "ChemicalID"))
sig_chems
