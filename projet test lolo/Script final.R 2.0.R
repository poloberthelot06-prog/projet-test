############################################################
# HLESQN6 - Methodologie quantitative 2
# Livrable 4 - Script d'analyses
# Auteurs : Paul Berthelot, Angelo Fontana, Vivian Miccolis
# Sujet : Les jeunes et la consommation numerique
# Base : BARONUM 2024
############################################################

# 0. Prealable ----

## Chargement des extensions ----
# install.packages(c("dplyr", "labelled", "questionr", "gtsummary", "forcats",
#                    "broom", "broom.helpers", "car", "parameters", "GGally"))
library(dplyr)
library(labelled)
library(questionr)
library(gtsummary)
library(forcats)
library(GGally)

## Theme gtsummary en francais ----
theme_gtsummary_language("fr", decimal.mark = ",", big.mark = " ")

## Chargement de la base ----
load("BF_BARONUM2024.RData")

describe(BF)


# 1. Nettoyage ----

## Recoder les "Non reponse" en NA ----
BF$RESOC_f    <- fct_recode(BF$RESOC_f,    NULL = "Non reponse")
BF$TYPMUS_f   <- fct_recode(BF$TYPMUS_f,   NULL = "Non reponse")
BF$ACHANET2_f <- fct_recode(BF$ACHANET2_f, NULL = "Non reponse")
BF$FREQACHA_f <- fct_recode(BF$FREQACHA_f, NULL = "Non reponse")
BF$WEBTARIF_f <- fct_recode(BF$WEBTARIF_f, NULL = "Non reponse")
BF$REVTOT7_f  <- fct_recode(BF$REVTOT7_f,  NULL = "Non reponse")

describe(BF$ACHANET2_f)
describe(BF$RESOC_f)
describe(BF$REVTOT7_f)

## Nettoyage des caracteres speciaux pour tbl_summary() ----
# tbl_summary() ne supporte pas les caracteres Latin-1
# On renomme les modalites avec des caracteres simples

BF$DIPL5_f <- factor(BF$DIPL5_f,
                     labels = c("12-17 ans", "BAC", "BEPC", "Non diplome", "Diplome du superieur"))
var_label(BF$DIPL5_f) <- "Niveau de diplome"

BF$REVTOT7_f <- factor(BF$REVTOT7_f,
                       labels = c("Moins de 900 EUR", "De 3100 a 3999 EUR", "De 2300 a 3099 EUR",
                                  "4000 EUR et plus", "De 1500 a 2299 EUR", "De 900 a 1499 EUR"))
var_label(BF$REVTOT7_f) <- "Revenu du menage"

BF$PCS8EGO_f <- factor(BF$PCS8EGO_f,
                       labels = c("Cadre et prof. sup.", "Agri., artisan, commercant",
                                  "Employe", "Profession Intermediaire", "Retraite",
                                  "Autre inactif", "Ouvrier", "Personne au foyer"))
var_label(BF$PCS8EGO_f) <- "PCS"

BF$AGGLO5_f <- factor(BF$AGGLO5_f,
                      labels = c("2000 a 19999 hab.", "20000 a 99999 hab.",
                                 "100000 hab. et plus", "Communes rurales",
                                 "Agglomeration parisienne"))
var_label(BF$AGGLO5_f) <- "Taille d agglomeration"

levels(BF$DIPL5_f)
levels(BF$REVTOT7_f)
levels(BF$PCS8EGO_f)
levels(BF$AGGLO5_f)


# 2. Analyses univariees ----

## a. Variables socio-demographiques ----
freq(BF$SEXE_f,    total = TRUE, digits = 1)
freq(BF$AGE6FUZ_f, total = TRUE, digits = 1)
freq(BF$DIPL5_f,   total = TRUE, digits = 1)
freq(BF$REVTOT7_f, total = TRUE, digits = 1)
freq(BF$PCS8EGO_f, total = TRUE, sort = "dec", digits = 1)
freq(BF$AGGLO5_f,  total = TRUE, digits = 1)

## Tableau recapitulatif socio-demo (pour le 4 pages) ----
BF %>%
  tbl_summary(
    include = c(SEXE_f, AGE6FUZ_f, DIPL5_f, REVTOT7_f, PCS8EGO_f, AGGLO5_f),
    statistic = all_categorical() ~ "{p} [{n}]",
    digits = list(all_categorical() ~ c(1, 0))
  )

## b. Variables d'interet ----
freq(BF$RESOC_f,    total = TRUE, digits = 1)
freq(BF$TYPMUS_f,   total = TRUE, sort = "dec", digits = 1)
freq(BF$ACHANET2_f, total = TRUE, digits = 1)
freq(BF$FREQACHA_f, total = TRUE, digits = 1)
freq(BF$WEBTARIF_f, total = TRUE, digits = 1)

## Tableau recapitulatif variables d'interet (pour le 4 pages) ----
BF %>%
  tbl_summary(
    include = c(RESOC_f, TYPMUS_f, ACHANET2_f, FREQACHA_f, WEBTARIF_f),
    statistic = all_categorical() ~ "{p} [{n}]",
    digits = list(all_categorical() ~ c(1, 0))
  )

## c. Graphiques univaries ----

### Graphique 1 : Frequence de consultation des reseaux sociaux ----
tab_resoc <- table(BF$RESOC_f)
barplot(
  tab_resoc,
  main      = "Frequence de consultation des reseaux sociaux",
  xlab      = "",
  ylab      = "Effectif",
  col       = "steelblue",
  las       = 2,
  cex.names = 0.7
)

### Graphique 2 : Mode principal d'ecoute musicale ----
tab_typmus <- table(BF$TYPMUS_f)
barplot(
  sort(tab_typmus, decreasing = TRUE),
  main      = "Mode principal d'ecoute de contenus musicaux",
  xlab      = "",
  ylab      = "Effectif",
  col       = "coral",
  las       = 2,
  cex.names = 0.6
)

### Graphique 3 : Achat en ligne de livres ou musique ----
tab_achanet <- table(BF$ACHANET2_f)
pie(
  tab_achanet,
  labels = paste0(names(tab_achanet), "\n(", round(prop.table(tab_achanet)*100, 1), "%)"),
  main   = "Achat en ligne de livres ou musique (12 derniers mois)",
  col    = c("steelblue", "coral")
)


# 3. Analyses bivariees ----
# Convention : variable a expliquer en COLONNE, variable explicative en LIGNE
# Pourcentages en LIGNE avec lprop()

## H1 : Le niveau de diplome influence-t-il la diversite des usages ? ----
# Variables d'interet : RESOC_f, TYPMUS_f / Variable explicative : DIPL5_f

tab_h1a <- table(BF$DIPL5_f, BF$RESOC_f)
lprop(tab_h1a, digits = 1)
chisq.test(tab_h1a)

tab_h1b <- table(BF$DIPL5_f, BF$TYPMUS_f)
lprop(tab_h1b, digits = 1)
chisq.test(tab_h1b)

### Tableau H1 (pour le 4 pages) ----
BF %>%
  select(RESOC_f, DIPL5_f) %>%
  tbl_summary(
    by      = RESOC_f,
    percent = "row",
    missing = "no",
    digits  = list(all_categorical() ~ c(0, 1))
  ) %>%
  add_overall(last = TRUE) %>%
  add_p()

## H2 : Le revenu joue-t-il sur la consommation numerique payante ? ----
# Variables d'interet : ACHANET2_f, FREQACHA_f, WEBTARIF_f
# Variable explicative : REVTOT7_f

tab_h2a <- table(BF$REVTOT7_f, BF$ACHANET2_f)
lprop(tab_h2a, digits = 1)
chisq.test(tab_h2a)

tab_h2b <- table(BF$REVTOT7_f, BF$FREQACHA_f)
lprop(tab_h2b, digits = 1)
chisq.test(tab_h2b)

tab_h2c <- table(BF$REVTOT7_f, BF$WEBTARIF_f)
lprop(tab_h2c, digits = 1)
chisq.test(tab_h2c)

### Tableau H2 (pour le 4 pages) ----
BF %>%
  select(ACHANET2_f, FREQACHA_f, WEBTARIF_f, REVTOT7_f) %>%
  tbl_summary(
    by      = ACHANET2_f,
    percent = "row",
    missing = "no",
    digits  = list(all_categorical() ~ c(0, 1))
  ) %>%
  add_overall(last = TRUE) %>%
  add_p()

## H3 : Le genre influence-t-il les pratiques numeriques ? ----
# Variables d'interet : RESOC_f, TYPMUS_f, ACHANET2_f
# Variable explicative : SEXE_f

tab_h3a <- table(BF$SEXE_f, BF$RESOC_f)
lprop(tab_h3a, digits = 1)
chisq.test(tab_h3a)

tab_h3b <- table(BF$SEXE_f, BF$TYPMUS_f)
lprop(tab_h3b, digits = 1)
chisq.test(tab_h3b)

tab_h3c <- table(BF$SEXE_f, BF$ACHANET2_f)
lprop(tab_h3c, digits = 1)
chisq.test(tab_h3c)

### Tableau H3 (pour le 4 pages) ----
BF %>%
  select(RESOC_f, TYPMUS_f, ACHANET2_f, SEXE_f) %>%
  tbl_summary(
    by      = SEXE_f,
    percent = "row",
    missing = "no",
    digits  = list(all_categorical() ~ c(0, 1))
  ) %>%
  add_overall(last = TRUE) %>%
  add_p()

## Tableau general : toutes variables explicatives x ACHANET2_f ----
BF %>%
  select(ACHANET2_f, SEXE_f, AGE6FUZ_f, DIPL5_f, REVTOT7_f, PCS8EGO_f) %>%
  tbl_summary(
    by      = ACHANET2_f,
    percent = "row",
    missing = "no",
    digits  = list(all_categorical() ~ c(0, 1))
  ) %>%
  add_overall(last = TRUE) %>%
  add_p()


# 4. Regression logistique binomiale ----
# Variable a expliquer : ACHANET2_f (Oui / Non)
# On estime la probabilite d'avoir achete en ligne

## a. Preparation de la variable a expliquer ----
describe(BF$ACHANET2_f)

# On met "Non" en 1er level pour que R estime la probabilite "Oui"
BF$ACHANET2_f <- BF$ACHANET2_f %>%
  fct_relevel("Non", "Oui")
var_label(BF$ACHANET2_f) <- "Achat en ligne livres ou musique"
describe(BF$ACHANET2_f)
# 2 levels : Non | Oui -> R estime la probabilite d'etre "Oui"

## b. Modalites de reference ----
# On choisit les modalites avec les probabilites d'achat les plus faibles

### AGE6FUZ_f -> "70 ans et plus" en reference ----
BF$AGE6FUZ_f <- factor(BF$AGE6FUZ_f,
                       levels = c("70 ans et plus", "12-17 ans", "18-24 ans",
                                  "25-39 ans", "40-59 ans", "60-69 ans"))
var_label(BF$AGE6FUZ_f) <- "Tranche d age"

### DIPL5_f -> "Non diplome" en reference ----
# Suppression de la modalite "12-17 ans" (redondante avec AGE6FUZ_f)
BF$DIPL5_f <- fct_recode(BF$DIPL5_f, NULL = "12-17 ans")
BF$DIPL5_f <- fct_relevel(BF$DIPL5_f, "Non diplome")
var_label(BF$DIPL5_f) <- "Niveau de diplome"

### REVTOT7_f -> "Moins de 900 EUR" en reference ----
BF$REVTOT7_f <- fct_relevel(
  BF$REVTOT7_f,
  "Moins de 900 EUR", "De 900 a 1499 EUR", "De 1500 a 2299 EUR",
  "De 2300 a 3099 EUR", "De 3100 a 3999 EUR", "4000 EUR et plus"
)
var_label(BF$REVTOT7_f) <- "Revenu du menage"

### PCS8EGO_f -> "Retraite" en reference ----
BF$PCS8EGO_f <- fct_relevel(BF$PCS8EGO_f, "Retraite")
var_label(BF$PCS8EGO_f) <- "PCS"

### SEXE_f -> "Femme" deja en 1er level ----
levels(BF$SEXE_f)

# Verifications
levels(BF$AGE6FUZ_f)
levels(BF$DIPL5_f)
levels(BF$REVTOT7_f)
levels(BF$PCS8EGO_f)

## c. Verification bivariee avant regression ----
BF %>%
  select(ACHANET2_f, SEXE_f, AGE6FUZ_f, DIPL5_f, REVTOT7_f, PCS8EGO_f) %>%
  tbl_summary(
    by        = ACHANET2_f,
    percent   = "row",
    statistic = all_categorical() ~ "{p} [{n}]",
    digits    = all_categorical() ~ c(1, 0),
    missing   = "no"
  ) %>%
  add_overall(last = TRUE) %>%
  add_p()

## d. Estimation du modele complet ----
# Creation d'une base sans NA pour permettre la selection pas a pas
BF_achanet <- BF %>%
  select(ACHANET2_f, SEXE_f, AGE6FUZ_f, DIPL5_f, REVTOT7_f, PCS8EGO_f) %>%
  na.omit()

REG_ACHANET <- glm(
  ACHANET2_f ~ SEXE_f + AGE6FUZ_f + DIPL5_f + REVTOT7_f + PCS8EGO_f,
  family = binomial(),
  data   = BF_achanet
)

summary(REG_ACHANET)

## e. Selection descendante pas a pas ----
# Permet de ne garder que les variables significatives dans le modele
REG_ACHANET_select <- step(REG_ACHANET)
summary(REG_ACHANET_select)

## f. Tableau des Odds-Ratios - modele final (pour le 4 pages) ----
REG_ACHANET_select %>%
  tbl_regression(
    intercept                     = TRUE,
    exponentiate                  = TRUE,
    add_estimate_to_reference_row = TRUE
  ) %>%
  add_global_p(keep = TRUE)

# Lecture :
# OR > 1 -> augmente la probabilite d'acheter en ligne vs la reference
# OR < 1 -> diminue la probabilite d'acheter en ligne vs la reference
# p < 0,05 -> effet statistiquement significatif

## g. Representation graphique des odds-ratios ----
ggcoef_model(REG_ACHANET_select, exponentiate = TRUE)

## h. Regression complementaire : consultation quotidienne des reseaux sociaux ----

### Recodage de RESOC_f en binaire ----
BF$RESOC_bin <- fct_recode(
  BF$RESOC_f,
  "Quotidiennement" = "Plusieurs fois par jour",
  "Quotidiennement" = "Tous les jours ou presque",
  "Moins souvent"   = "1 a 2 fois par semaine",
  "Moins souvent"   = "Plus rarement",
  "Moins souvent"   = "Jamais"
)
var_label(BF$RESOC_bin) <- "Consultation quotidienne reseaux sociaux"

describe(BF$RESOC_bin)

# "Moins souvent" en reference -> R estime la probabilite "Quotidiennement"
BF$RESOC_bin <- BF$RESOC_bin %>%
  fct_relevel("Moins souvent", "Quotidiennement")

### Estimation du modele complet ----
# Creation d'une base sans NA pour permettre la selection pas a pas
BF_resoc <- BF %>%
  select(RESOC_bin, SEXE_f, AGE6FUZ_f, DIPL5_f, REVTOT7_f) %>%
  na.omit()

REG_RESOC <- glm(
  RESOC_bin ~ SEXE_f + AGE6FUZ_f + DIPL5_f + REVTOT7_f,
  family = binomial(),
  data   = BF_resoc
)

### Selection descendante pas a pas ----
REG_RESOC_select <- step(REG_RESOC)
summary(REG_RESOC_select)

### Tableau des Odds-Ratios - modele final ----
REG_RESOC_select %>%
  tbl_regression(
    intercept                     = TRUE,
    exponentiate                  = TRUE,
    add_estimate_to_reference_row = TRUE
  ) %>%
  add_global_p(keep = TRUE)

### Representation graphique des odds-ratios ----
ggcoef_model(REG_RESOC_select, exponentiate = TRUE)


# 5. Graphiques bivaries ----

## Graphique 4 : Achat en ligne selon le revenu ----
tab_g4 <- lprop(table(BF$REVTOT7_f, BF$ACHANET2_f), digits = 1)
barplot(
  t(tab_g4[, 1:2]),
  beside      = TRUE,
  legend.text = c("Non", "Oui"),
  args.legend = list(x = "topright"),
  main        = "Achat en ligne de biens culturels selon le revenu mensuel",
  xlab        = "",
  ylab        = "Pourcentage (%)",
  col         = c("steelblue", "coral"),
  las         = 2,
  cex.names   = 0.6
)

## Graphique 5 : Reseaux sociaux selon le diplome ----
tab_g5 <- lprop(table(BF$DIPL5_f, BF$RESOC_f), digits = 1)
barplot(
  t(tab_g5),
  beside    = TRUE,
  main      = "Consultation des reseaux sociaux selon le niveau de diplome",
  xlab      = "",
  ylab      = "Pourcentage (%)",
  col       = c("steelblue","lightblue","coral","lightyellow","grey"),
  las       = 2,
  cex.names = 0.6
)
legend(
  "topright",
  legend = colnames(tab_g5),
  fill   = c("steelblue","lightblue","coral","lightyellow","grey"),
  cex    = 0.65
)