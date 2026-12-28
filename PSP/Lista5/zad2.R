library(data.table)
library(ggplot2)
library(tidyr)
library(dplyr)

graphics.off()

chol = fread("chol.txt", na.strings = c("."),fill=TRUE)

# colnames(chol) = c("Grupa", "Pomiar1", "Pomiar2", "Pomiar3")

chol = chol[,.(
  Grupa = ifelse(V1 == 1, "Po zawale", "Kontrolna"), 
  Pomiar1 = V2, 
  Pomiar2 = V3, 
  Pomiar3 = V4)]

# a)

wykres_chol1 =
chol %>% 
  pivot_longer(
    cols = c(Pomiar1, Pomiar2, Pomiar3),
    names_to = "Pomiar",
    values_to = "Wartosc"
  ) %>%
  filter(!is.na(Wartosc)) %>%
  ggplot() +
  geom_boxplot(aes(x=Pomiar, y=Wartosc), fill = "salmon", color = "cornsilk3") +
  labs(
    title = "Porównanie poziomu cholesterolu u pacjentów po zawale z grupą kontrolną",
    y = "Poziom cholesterolu w mg/dl") +
  facet_wrap(~Grupa) +
  theme_bw()

wykres_chol1

mean_badana = round(mean(chol[Grupa == "Po zawale"][[2]]), 3)
mean_kontrolna = round(mean(chol[Grupa == "Kontrolna"][[2]]), 3)
sd_badana = round(sd(chol[Grupa == "Po zawale"][[2]]), 3)
sd_kontrolna = round(sd(chol[Grupa == "Kontrolna"][[2]]), 3)

n_badana = sum(chol[,Grupa] == "Po zawale")
n_kontrolna = sum(chol[,Grupa] == "Kontrolna")

T = (mean_badana-mean_kontrolna)/(sqrt(sd_badana^2/n_badana + sd_kontrolna^2/n_kontrolna))

a = sd_badana^2/n_badana
b = sd_kontrolna^2/n_kontrolna

nu = (a+b)^2/(a^2/(n_badana-1) + b^2/(n_kontrolna-1))
