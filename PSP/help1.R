library(data.table)
library(ggplot2)
library(xtable)

grades = fread("grades.TXT")
grades = grades[, -1] # usuwa kolumne
setnames(grades, c("SrOcen", "IQ", "Plec", "Psych")) # ustawia nazwy kolumn

# grades[, PlecPelna := ifelse(Plec == "M", "Mezczyzna", "Kobieta")]
# dodaje PlecPelna
# grades[, .(SrOcen, IQ, PlecPelna = ifelse(Plec == "M", "Mezczyzna", "Kobieta"), Psych)]
# nowa tabela grupowana po Psych

# grades[SrOcen > 9 & Plec == "F, .(SrOcen, IQ, Plec, Psych)]
# filtrowanie tabeli

grades[, WysokaSrednia := SrOcen > 9]

#grades[, .(SrIQ = mean(IQ, na.rm = T), SrPsych = mean(Psych)), by = c("Plec")]
# srednia z IQ, Psych w zaleznosci od Plci

grades[, .(SrIQ = mean(IQ, na.rm = T), SrPsych = mean(Psych)), by = c("Plec", "WysokaSrednia")]

