############################################################
# LIVRABLE 2 – Préparation de la base BARONUM 2024
# Projet : Consommation numérique des jeunes
# Membres : Paul Berthelot – Vivian Miccolis – Angelo Fontana
############################################################

## 0. PRÉLIMINAIRES ----

## 0.1 Nettoyage de l’environnement ----
rm(list = ls())
graphics.off()

## 0.2 Options générales ----
options(stringsAsFactors = FALSE)

## 0.3 Chargement des packages ----
library(dplyr)
library(labelled)
library(questionr)

## 1. CHARGEMENT DE LA BASE DE DONNÉES ----

## 1.1 Importation de la base BARONUM 2024 ----
library(readr)
BARONUM_2024 <- read_delim(
  "BARONUM 2024.csv",
  delim = ";",
  escape_double = FALSE,
  trim_ws = TRUE
)
View(BARONUM_2024)

## 1.2 Vérification de la base ----
dim(BARONUM_2024)
str(BARONUM_2024)

## 1.3 Création de la base de travail ----
baronum <- BARONUM_2024



# 2. Preparation des variables socio-demographiques ----

## 2.1 Verification des variables socio-demographiques ----
# (On verifie que les variables existent bien dans la base baronum)
names(baronum) # Verification visuelle si besoin

## 2.2 Variable SEXE ----

# Affichage des valeurs prises par la variable SEXE
table(baronum$SEXE, useNA = "ifany")

# Factorisation directe (variable deja en toutes lettres)
baronum$SEXE_f <- factor(baronum$SEXE)

# Verification des modalites
levels(baronum$SEXE_f)

# Labellisation de la nouvelle variable
var_label(baronum$SEXE_f) <- "Sexe"

# Verification finale
table(baronum$SEXE_f, useNA = "ifany")



## 2.3 Variable AGE6FUZ (tranches d'age) ----
table(baronum$AGE6FUZ) # Affichage des valeurs prises par AGE6FUZ

# Factorisation directe (modalites deja explicites)
baronum$AGE6FUZ_f <- factor(baronum$AGE6FUZ)
levels(baronum$AGE6FUZ_f) # Affichage des levels
var_label(baronum$AGE6FUZ_f) <- "Tranche d'age (6 postes)"

table(baronum$AGE6FUZ_f, useNA = "ifany") # Verification

## 2.4 Variable DIPL5 (diplome) ----
table(baronum$DIPL5) # Affichage des valeurs prises par DIPL5

# Factorisation (modalites souvent deja explicites)
baronum$DIPL5_f <- factor(baronum$DIPL5)
levels(baronum$DIPL5_f) # Affichage des levels

var_label(baronum$DIPL5_f) <- "Niveau de diplome (5 postes)"

table(baronum$DIPL5_f, useNA = "ifany") # Verification

## 2.5 Variable REVTOT7 (revenu du menage) ----
table(baronum$REVTOT7) # Affichage des valeurs prises par REVTOT7

baronum$REVTOT7_f <- factor(baronum$REVTOT7)
levels(baronum$REVTOT7_f) # Affichage des levels
var_label(baronum$REVTOT7_f) <- "Revenu du menage (7 postes)"

table(baronum$REVTOT7_f, useNA = "ifany") # Verification

## 2.6 Variable PCS8EGO (PCS enquete) ----
table(baronum$PCS8EGO) # Affichage des valeurs prises par PCS8EGO

# PCS peut etre codee numeriquement avec labels : on privilegie to_factor("l")
baronum$PCS8EGO_f <- to_factor(baronum$PCS8EGO, "l")
var_label(baronum$PCS8EGO_f) <- "PCS de l'enquete (8 postes)"

table(baronum$PCS8EGO_f, useNA = "ifany") # Verification

## 2.7 Variable REGION ----
table(baronum$REGION) # Affichage des valeurs prises par REGION

baronum$REGION_f <- factor(baronum$REGION)
levels(baronum$REGION_f) # Affichage des levels
var_label(baronum$REGION_f) <- "Region"

table(baronum$REGION_f, useNA = "ifany") # Verification

## 2.8 Variable AGGLO5 (taille d'agglomeration) ----
table(baronum$AGGLO5) # Affichage des valeurs prises par AGGLO5

baronum$AGGLO5_f <- factor(baronum$AGGLO5)
levels(baronum$AGGLO5_f) # Affichage des levels
var_label(baronum$AGGLO5_f) <- "Taille d'agglomeration (5 postes)"

table(baronum$AGGLO5_f, useNA = "ifany") # Verification

## 2.9 Tri a plat (effectifs et pourcentages) des variables socio-demo factorisees ----
describe(baronum$SEXE_f)
describe(baronum$AGE6FUZ_f)
describe(baronum$DIPL5_f)
describe(baronum$REVTOT7_f)
describe(baronum$PCS8EGO_f)
describe(baronum$REGION_f)
describe(baronum$AGGLO5_f)



# 3. Preparation des variables d'interet ----

## 3.1 Variable RESOC ----
table(baronum$RESOC, useNA = "ifany") # Affichage des valeurs prises

# Factorisation directe
baronum$RESOC_f <- factor(baronum$RESOC)

# Affichage des levels
levels(baronum$RESOC_f)

# Correction des libelles (problemes d'encodage)
levels(baronum$RESOC_f) <- c(
  "Plusieurs fois par jour",
  "Tous les jours ou presque",
  "1 a 2 fois par semaine",
  "Plus rarement",
  "Jamais",
  "Non reponse"
)

# Labellisation de la variable
var_label(baronum$RESOC_f) <- "Frequence de consultation des reseaux sociaux et plateformes video"

# Verification finale
table(baronum$RESOC_f, useNA = "ifany")

# Tri a plat
describe(baronum$RESOC_f)

## 3.2 Variable TYPMUS ----
table(baronum$TYPMUS, useNA = "ifany") # Affichage des valeurs prises par TYPMUS

# Factorisation directe
baronum$TYPMUS_f <- factor(baronum$TYPMUS)

# Verification des levels
levels(baronum$TYPMUS_f)

# Correction des libelles (si encodage ou libelles trop longs)
levels(baronum$TYPMUS_f) <- c(
  "Radio (poste / autoradio)",
  "Radio via site/appli - en direct",
  "Radio via site/appli - a la demande / replay",
  "Plateforme (Spotify, Deezer, Apple Music, YouTube...)",
  "N'ecoute jamais ce type de contenu",
  "Non reponse"
)

# Labellisation
var_label(baronum$TYPMUS_f) <- "Mode principal d'ecoute de musique (radio / numerique)"

# Verification finale
table(baronum$TYPMUS_f, useNA = "ifany")

# Tri a plat
describe(baronum$TYPMUS_f)

## 3.3 Variable ACHANET2 ----
table(baronum$ACHANET2, useNA = "ifany") # Achat en ligne : livres ou musique

baronum$ACHANET2_f <- factor(baronum$ACHANET2)
levels(baronum$ACHANET2_f)

# Correction des libelles (optionnel)
levels(baronum$ACHANET2_f) <- c("Oui", "Non", "Non reponse")

var_label(baronum$ACHANET2_f) <- "Achat en ligne (12 derniers mois) : livres ou musique"

table(baronum$ACHANET2_f, useNA = "ifany")
describe(baronum$ACHANET2_f)

## 3.4 Variable WEBTARIF ----
table(baronum$WEBTARIF, useNA = "ifany") # Tarif mensuel abonnement internet

baronum$WEBTARIF_f <- factor(baronum$WEBTARIF)
levels(baronum$WEBTARIF_f)

# Correction des libelles (si encodage euro)
levels(baronum$WEBTARIF_f) <- c(
  "0 a 9,99 EUR",
  "10 a 19,99 EUR",
  "20 a 29,99 EUR",
  "30 a 39,99 EUR",
  "40 a 49,99 EUR",
  "50 a 59,99 EUR",
  "60 EUR ou plus",
  "Non reponse"
)

var_label(baronum$WEBTARIF_f) <- "Tarif mensuel de l'abonnement Internet"

table(baronum$WEBTARIF_f, useNA = "ifany")
describe(baronum$WEBTARIF_f)

## 3.5 Variable FREQACHA ----
table(baronum$FREQACHA, useNA = "ifany") # Frequence des achats en ligne

baronum$FREQACHA_f <- factor(baronum$FREQACHA)
levels(baronum$FREQACHA_f)

# Correction des libelles
levels(baronum$FREQACHA_f) <- c(
  "Une a deux fois par semaine",
  "Tous les mois",
  "Plusieurs fois par an",
  "Une fois par an",
  "Jamais",
  "Non reponse"
)

var_label(baronum$FREQACHA_f) <- "Frequence des achats en ligne (et livraisons)"

table(baronum$FREQACHA_f, useNA = "ifany")
describe(baronum$FREQACHA_f)


# 4. Creation de la base finale ----

## a. Creation de la base finale BF ----
BF <- select(baronum,
             SEXE_f, AGE6FUZ_f, DIPL5_f, REVTOT7_f, PCS8EGO_f, REGION_f, AGGLO5_f,
             RESOC_f, TYPMUS_f, ACHANET2_f, FREQACHA_f, WEBTARIF_f)

## b. Verification du nombre d'observations et de variables ----
dim(BF) # Doit conserver 4066 observations
describe(BF) # Verification des types et valeurs prises


# 5. Sauvegarde de la base finale ----

## Sauvegarde de la base finale dans le RProject ----
save(BF, file = "BF_BARONUM2024.RData")
