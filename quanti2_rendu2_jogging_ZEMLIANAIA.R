library("dplyr")
library("janitor")
library("questionr")
library("rio")
library("tidyverse")
library("lmtest") 
library("tidymodels")
library("dotwhisker") 
library("ggplot2")
library("ggmosaic")
library("DescTools")
library("broom")
library("FactoMineR")
library("GDAtools")
library("explor")  

BNPS <- readRDS("C:/rdocs/BNPS.rds")

# creer la sous-population des coureurs 
str(BNPS$bin010)
freq(BNPS$bin010)

BNPSj <- BNPS %>% 
  filter(bin010 == "Oui")

# variables des caracteristiques socio-demographiques 

freq(BNPSj$SEXE)
freq(BNPSj$AGE5)  
freq(BNPSj$DIPL2) # bac et sup ou inf au bac
freq(BNPSj$enfant)
freq(BNPSj$PCS3)
freq(BNPS$P6_Q1)
  ## Recoding BNPSj$P6_Q1 into BNPSj$couple
  BNPSj$couple <- BNPSj$P6_Q1 |>
  fct_recode(
    "Divorcé(e) ou Veuf, veuve" = "Divorcé(e)",
    "En couple" = "En couple, Marié(e)",
    "En couple" = "En couple, titulaire d'un PACS",
    NULL = "REFUS (NE PAS CITER)",
    "Divorcé(e) ou Veuf, veuve" = "Veuf ou veuve",
    "En couple"= "Avec un(e) conjoint(e), hors PACS"
    )
freq(BNPSj$couple)

# variables des caracteristiques de la pratique de sport

freq(BNPSj$P3_Q8_010)
  ## Recoding BNPSj$P3_Q8_010 into BNPSj$niveau_sportif
  BNPSj$niveau_sportif <- BNPSj$P3_Q8_010 |>
  fct_recode(
    "1 niveau" = "1",
    "2 niveau" = "2",
    "3 niveau" = "3",
    "4-5 niveau" = "4",
    "4-5 niveau" = "5"
    )
freq(BNPSj$niveau_sportif)

freq(BNPSj$P3_Q7_010)
  ## Recoding BNPSj$P3_Q7_010 into BNPSj$age_debut
  BNPSj$age_debut <- BNPSj$P3_Q7_010 |>
  fct_recode(
    "début à 15 - 19 ans" = "15 - 19 ans",
    "début à 20 - 29 ans" = "20 - 29 ans",
    "début à 30 - 39 ans" = "30 - 39 ans",
    "début à 40 - 49 ans" = "40 - 49 ans",
    "début à 50 ans et plus" = "50 - 59 ans",
    "début à 50 ans et plus" = "60 - 69 ans",
    "début à 50 ans et plus" = "70 ans et plus",
    "début à moins de 15 ans" = "Moins de 15 ans"
    )
freq(BNPSj$age_debut)

## Recoding BNPSj$age_debut
BNPSj$age_debut <- BNPSj$age_debut |>
  fct_recode(
    "Début à 15 - 19 ans" = "début à 15 - 19 ans",
    "Début à 20 - 29 ans" = "début à 20 - 29 ans",
    "Début à 30 - 39 ans" = "début à 30 - 39 ans",
    "Début à 40 - 49 ans" = "début à 40 - 49 ans",
    "Début à 50 ans et plus" = "début à 50 ans et plus",
    "Début à moins de 15 ans" = "début à moins de 15 ans"
  ) |>
  fct_na_value_to_level("Age de début manquant")


freq(BNPSj$P3_Q6_010_R1)
freq(BNPSj$P3_Q6_010_R2)
freq(BNPSj$P3_Q6_010_R3)
freq(BNPSj$P3_Q6_010_R4)
freq(BNPSj$P3_Q6_010_R8)
  # Nouvelle variable pratique_avec
  BNPSj$pratique_avec <- NA
  BNPSj$pratique_avec[BNPSj$P3_Q6_010_R1 == "Seul(e)"] <- "Seul(e)"
  BNPSj$pratique_avec[BNPSj$P3_Q6_010_R2 == "En famille"] <- "En famille"
  BNPSj$pratique_avec[BNPSj$P3_Q6_010_R3 == "En couple"] <- "En couple"
  BNPSj$pratique_avec[BNPSj$P3_Q6_010_R4 == "Avec des amis"] <- "Avec des amis"
  BNPSj$pratique_avec <- factor( BNPSj$pratique_avec,
  levels = c("Seul(e)", "En famille", "En couple", "Avec des amis")
    )
freq(BNPSj$pratique_avec)

  BNPSj$pratique_avec <- as.character(BNPSj$pratique_avec)
  BNPSj$pratique_avec[is.na(BNPSj$pratique_avec)] <- "Autres"
  BNPSj$pratique_avec <- factor(
    BNPSj$pratique_avec,
    levels = c("Seul(e)", "En famille", "En couple", "Avec des amis", "Autres")
    )
freq(BNPSj$pratique_avec)
  
freq(BNPSj$P3_Q4_1_010)

  BNPSj$pratique_autonomie <- ifelse(
  !is.na(BNPSj$P3_Q4_1_010),
  BNPSj$P3_Q4_1_010,
  BNPSj$P3_Q4_2_010
    )
  BNPSj$pratique_autonomie <- factor(BNPSj$pratique_autonomie)
freq(BNPSj$pratique_autonomie)
## Recoding BNPSj$pratique_autonomie into BNPSj$pratique_autonomie_new
BNPSj$pratique_autonomie_new <- BNPSj$pratique_autonomie |>
  fct_recode(
    "Avec une application" = "Avec une application (comme par exemple Zwift, Strava, Garmin Connect,Trainingpeaks, etc).",
    "Dans un centre de fitness" = "Dans une structure commerciale comme un centre de remise en forme, de fitness, de gym, à la salle.",
    "Par tutoriel sur Internet" = "En suivant les instructions d'un youtubeur (ex. Tibo Inshape.), ou en vous aidant d'un tutoriel sur Internet",
    "En suivant des cours en ligne" = "En suivant, en direct ou différé, des cours assurés via Internet ou la télévision",
    NULL = "Non réponse"
  )
freq(BNPSj$pratique_autonomie_new)
## Recoding BNPSj$pratique_autonomie_new
BNPSj$pratique_autonomie_new <- BNPSj$pratique_autonomie_new |>
  fct_recode(
    "Dans un club de fitness" = "Dans un club, une association",
    "Dans un club de fitness" = "Dans un centre de fitness",
    "Par tutoriel sur Internet" = "En suivant des cours en ligne"
  )
freq(BNPSj$pratique_autonomie_new)
## Recoding BNPSj$pratique_autonomie_new into BNPSj$autonom
BNPSj$autonom <- BNPSj$pratique_autonomie_new |>
  fct_na_value_to_level("Manquant")


freq(BNPSj$freqen3)

freq(BNPSj$P3_Q2B_010)
       ## Recoding BNPSj$P3_Q2B_010 into BNPSj$intens
BNPSj$intens <- BNPSj$P3_Q2B_010 |>
  fct_na_value_to_level("Intensité non-précisée")
freq(BNPSj$intens)

freq(BNPSj$P3_Q2_010)
## Recoding BNPSj$P3_Q2_010 into BNPSj$freq_periode
BNPSj$freq_periode <- BNPSj$P3_Q2_010 |>
  fct_recode(
    "A certaines périodes, e.g. les vacances" = "Seulement pendant les vacances",
    "A certaines périodes, e.g. les vacances" = "Uniquement à certaines périodes"
  ) |>
  fct_na_value_to_level("Période non-précisée")
freq(BNPSj$freq_periode)



# ACM 1

BNPS_ACM_1 <- BNPSj[, c("niveau_sportif", "age_debut", "pratique_avec",
                        "autonom", "freqen3", "intens", 
                        "freq_periode", "SEXE", "AGE5", "PCS3", "DIPL2", "enfant", "couple")]
BNPS_ACM_1 <- BNPS_ACM_1 %>%
  lapply(as.character) %>%  
  lapply(as.factor) %>%
  data.frame()


getindexcat(BNPS_ACM_1)

colnames(BNPS_ACM_1)

res_mca1 <- MCA(
  BNPS_ACM_1,
  quali.sup = c(8:13), # Numéros des variables supplémentaires (dans la liste des variables de la base (colnames(BNPS_ACM_1))
  row.w     = as.numeric(BNPSj$POND), # Pondération d’enquête
  excl      = c(5, 12, 19, 25, 30), # nos "modalités sup des var act".
  ncp       = 5                # Nombre max d’axes calculés
)

explor(res_mca1)

# qui sont les personnens qui ne repondent pas ?
table(BNPSj$freq_periode, BNPSj$intens)
table(BNPSj$freq_periode, BNPSj$pratique_autonomie_new, useNA = "ifany")


age_age <- table(BNPS_ACM_1$age_debut, BNPS_ACM_1$AGE5)
copie(age_age)
autonom_age <- table(BNPS_ACM_1$autonom, BNPS_ACM_1$AGE5)
copie(autonom_age)
age_sexe <- table(BNPS_ACM_1$age_debut, BNPS_ACM_1$SEXE)
copie(age_sexe)
age_diplome <- table(BNPS_ACM_1$age_debut, BNPS_ACM_1$DIPL2)
copie(age_diplome)
age_csp <- table(BNPS_ACM_1$age_debut, BNPS_ACM_1$PCS3)
copie(age_csp)

age_freq3 <- table(BNPS_ACM_1$age_debut, BNPS_ACM_1$freqen3)
copie(age_freq3)

age_intens <- table(BNPS_ACM_1$age_debut, BNPS_ACM_1$intens)
copie(age_intens)


freq(BNPSj$P3_Q1BIS_010)
table(BNPSj$age_debut, BNPSj$P3_Q1BIS_010)

## Recoding BNPSj$P3_Q1BIS_010 into BNPSj$freqan
BNPSj$freqan <- BNPSj$P3_Q1BIS_010 |>
  fct_recode(
    "Moins de 5 fois" = "1",
    "Moins de 10 fois" = "10",
    "Moins de 50 fois" = "12",
    "Moins de 50 fois" = "15",
    "Moins de 50 fois" = "17",
    "Moins de 5 fois" = "2",
    "Moins de 50 fois" = "24",
    "Moins de 5 fois" = "3",
    "Moins de 50 fois" = "34",
    "Plus de 50 fois" = "350",
    "Plus de 50 fois" = "365",
    "Moins de 5 fois" = "4",
    "Moins de 5 fois" = "5",
    "Plus de 50 fois" = "52",
    "Moins de 10 fois" = "6",
    "Moins de 10 fois" = "7",
    "Moins de 10 fois" = "8",
    "Moins de 10 fois" = "9"
  )
age_freq <- table(BNPSj$age_debut, BNPSj$freqan)
copie(age_freq)

BNPSj %>%
  filter(age_debut == "Age de début manquant") %>%
  select(acti1, acti2, acti3, acti4)

age_freq_percent <- rprop(age_freq)
copie(age_freq_percent)




# CAH 

res_mca2 <- MCA(
  BNPS_ACM_1,
  quali.sup = c(8:13), 
  row.w     = as.numeric(BNPSj$POND), 
  excl      = c(5, 12, 19, 25, 30),
  ncp       = 3
)
modif.rate(res_mca2)
CAH1 <- HCPC(res_mca2)
CAH1$data.clust$clust %>% freq()
BNPSj$classes <- CAH1$data.clust$clust
chi2 <- chisq.test(table(BNPSj$classes, BNPSj$age_debut))
print(chi2)
chi2$stdres
CAH1$desc.var$category

# ACM 2

BNPS_ACM_2 <- BNPS_ACM_1 %>%
  mutate(POND = BNPSj$POND) %>%   # добавляем вес в базу
  filter(
    age_debut       != "Age de début manquant",
    freq_periode    != "Période non-précisée",
    intens          != "Intensité non-précisée",
    pratique_avec   != "Autres",
    autonom         != "Manquant"
  ) %>%
  droplevels()

getindexcat(BNPS_ACM_2)


colnames(BNPS_ACM_2)

BNPS_ACM_2 <- BNPS_ACM_1 %>%
  mutate(POND = as.numeric(as.character(BNPSj$POND))) %>%
  filter(
    age_debut       != "Age de début manquant",
    freq_periode    != "Période non-précisée",
    intens          != "Intensité non-précisée",
    pratique_avec   != "Autres",
    autonom         != "Manquant"
  ) %>%
  droplevels()


res_mca11 <- MCA(
  BNPS_ACM_2 %>% select(-POND),
  quali.sup = 8:13,
  row.w     = BNPS_ACM_2$POND,
  ncp       = 5)

explor(res_mca11)

# CAH 2

res_mca11 <- MCA(
  BNPS_ACM_2 %>% select(-POND),
  quali.sup = 8:13,
  row.w     = BNPS_ACM_2$POND,
  ncp       = 3)
modif.rate(res_mca11)
CAH2 <- HCPC(res_mca11)
CAH2$data.clust$clust %>% freq()
copie(freq(CAH2$data.clust$clust))
CAH2$desc.var$category
copie(CAH2$desc.var$category)
