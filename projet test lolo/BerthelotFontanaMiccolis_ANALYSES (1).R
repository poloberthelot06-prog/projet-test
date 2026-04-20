################################################################################
# HLESQN6 - Méthodologie quantitative 2
# Livrable 4 – Script d'analyses
# Auteurs : Paul Berthelot, Angelo Fontana, Vivian Miccolis
# Sujet : Les jeunes et la consommation numérique
# Base : BARONUM 2024
################################################################################

# ==============================================================================
# PRÉLIMINAIRES
# ==============================================================================

rm(list = ls())
graphics.off()

# Installation des packages (à exécuter une seule fois, décommenter si besoin)
# install.packages(c("dplyr", "labelled", "questionr", "gtsummary", "forcats"))

# Chargement des packages
library(dplyr)
library(labelled)
library(questionr)
library(gtsummary)
library(forcats)

# ==============================================================================
# 0. CHARGEMENT DE LA BASE FINALE (issue du Livrable 2)
# ==============================================================================

load("BF_BARONUM2024.RData")

describe(BF)

# ==============================================================================
# 1. NETTOYAGE : recoder les "Non reponse" en NA
# ==============================================================================
# Les variables contiennent des modalités "Non reponse" qu'il faut passer en NA
# pour qu'elles soient exclues des analyses

BF$RESOC_f    <- fct_recode(BF$RESOC_f,    NULL = "Non reponse")
BF$TYPMUS_f   <- fct_recode(BF$TYPMUS_f,   NULL = "Non reponse")
BF$ACHANET2_f <- fct_recode(BF$ACHANET2_f, NULL = "Non reponse")
BF$FREQACHA_f <- fct_recode(BF$FREQACHA_f, NULL = "Non reponse")
BF$WEBTARIF_f <- fct_recode(BF$WEBTARIF_f, NULL = "Non reponse")

# Pour REVTOT7_f : le "Non réponse" est encodé avec des caractères spéciaux
# On utilise levels() pour voir le nom exact et on le recode
levels(BF$REVTOT7_f)
# Repérer la modalité "Non réponse" et la passer en NA :
BF$REVTOT7_f <- fct_recode(BF$REVTOT7_f, NULL = levels(BF$REVTOT7_f)[2])
# (le [2] correspond à "Non réponse" d'après le describe — à vérifier)

# Vérification après nettoyage
describe(BF$ACHANET2_f)   # doit afficher : 2 levels : Oui | Non
describe(BF$RESOC_f)      # doit afficher : 5 levels sans "Non reponse"
describe(BF$REVTOT7_f)    # doit afficher : 6 levels sans "Non réponse"

# Nettoyage des caracteres speciaux pour tbl_summary()
BF$DIPL5_f <- factor(BF$DIPL5_f,
                     labels = c("12-17 ans", "BAC", "BEPC", "Non diplome", "Diplome du superieur"))

BF$REVTOT7_f <- factor(BF$REVTOT7_f,
                       labels = c("Moins de 900 EUR", "De 3100 a 3999 EUR", "De 2300 a 3099 EUR",
                                  "4000 EUR et plus", "De 1500 a 2299 EUR", "De 900 a 1499 EUR"))

BF$PCS8EGO_f <- factor(BF$PCS8EGO_f,
                       labels = c("Cadre et prof. sup.", "Agri., artisan, commercant",
                                  "Employe", "Profession Intermediaire", "Retraite",
                                  "Autre inactif", "Ouvrier", "Personne au foyer"))

BF$AGGLO5_f <- factor(BF$AGGLO5_f,
                      labels = c("2000 a 19999 hab.", "20000 a 99999 hab.",
                                 "100000 hab. et plus", "Communes rurales",
                                 "Agglomeration parisienne"))

# ==============================================================================
# 2. ANALYSES UNIVARIÉES (tris à plat)
# ==============================================================================

# ------------------------------------------------------------------------------
# 2.1 Variables socio-démographiques
# ------------------------------------------------------------------------------

freq(BF$SEXE_f,    total = TRUE, digits = 1)
freq(BF$AGE6FUZ_f, total = TRUE, digits = 1)
freq(BF$DIPL5_f,   total = TRUE, digits = 1)
freq(BF$REVTOT7_f, total = TRUE, digits = 1)
freq(BF$PCS8EGO_f, total = TRUE, sort = "dec", digits = 1)
freq(BF$AGGLO5_f,  total = TRUE, digits = 1)

## Tableau récapitulatif (pour le 4 pages)
BF %>%
  tbl_summary(
    include = c(SEXE_f, AGE6FUZ_f, DIPL5_f, REVTOT7_f, PCS8EGO_f, AGGLO5_f)
  )

# ------------------------------------------------------------------------------
# 2.2 Variables d'intérêt
# ------------------------------------------------------------------------------

freq(BF$RESOC_f,    total = TRUE, digits = 1)
freq(BF$TYPMUS_f,   total = TRUE, sort = "dec", digits = 1)
freq(BF$ACHANET2_f, total = TRUE, digits = 1)
freq(BF$FREQACHA_f, total = TRUE, digits = 1)
freq(BF$WEBTARIF_f, total = TRUE, digits = 1)

## Tableau récapitulatif (pour le 4 pages)
BF %>%
  tbl_summary(
    include = c(RESOC_f, TYPMUS_f, ACHANET2_f, FREQACHA_f, WEBTARIF_f)
  )

# ------------------------------------------------------------------------------
# 2.3 Graphiques univariés
# ------------------------------------------------------------------------------

## Graphique 1 : Frequence de consultation des reseaux sociaux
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

## Graphique 2 : Mode principal d'ecoute musicale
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

## Graphique 3 : Achat en ligne de livres ou musique
tab_achanet <- table(BF$ACHANET2_f)
pie(
  tab_achanet,
  labels = paste0(names(tab_achanet), "\n(", round(prop.table(tab_achanet)*100, 1), "%)"),
  main   = "Achat en ligne de livres ou musique (12 derniers mois)",
  col    = c("steelblue", "coral")
)

# ==============================================================================
# 3. ANALYSES BIVARIÉES (tris croisés + test du Khi²)
# ==============================================================================
# Convention : variable à expliquer en COLONNE, variable explicative en LIGNE
# Pourcentages en LIGNE avec lprop()

# ------------------------------------------------------------------------------
# 3.1 H1 : Le niveau de diplôme influence-t-il la diversité des usages ?
# Variables d'intérêt : RESOC_f, TYPMUS_f
# Variable explicative : DIPL5_f
# ------------------------------------------------------------------------------

tab_h1a <- table(BF$DIPL5_f, BF$RESOC_f)
lprop(tab_h1a, digits = 1)
chisq.test(tab_h1a)

tab_h1b <- table(BF$DIPL5_f, BF$TYPMUS_f)
lprop(tab_h1b, digits = 1)
chisq.test(tab_h1b)

## Tableau pour le 4 pages (H1)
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

# ------------------------------------------------------------------------------
# 3.2 H2 : Le revenu joue-t-il sur la consommation numérique payante ?
# Variables d'intérêt : ACHANET2_f, FREQACHA_f, WEBTARIF_f
# Variable explicative : REVTOT7_f
# ------------------------------------------------------------------------------

tab_h2a <- table(BF$REVTOT7_f, BF$ACHANET2_f)
lprop(tab_h2a, digits = 1)
chisq.test(tab_h2a)

tab_h2b <- table(BF$REVTOT7_f, BF$FREQACHA_f)
lprop(tab_h2b, digits = 1)
chisq.test(tab_h2b)

tab_h2c <- table(BF$REVTOT7_f, BF$WEBTARIF_f)
lprop(tab_h2c, digits = 1)
chisq.test(tab_h2c)

## Tableau pour le 4 pages (H2)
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

# ------------------------------------------------------------------------------
# 3.3 H3 : Le genre influence-t-il les pratiques numériques ?
# Variables d'intérêt : RESOC_f, TYPMUS_f, ACHANET2_f
# Variable explicative : SEXE_f
# ------------------------------------------------------------------------------

tab_h3a <- table(BF$SEXE_f, BF$RESOC_f)
lprop(tab_h3a, digits = 1)
chisq.test(tab_h3a)

tab_h3b <- table(BF$SEXE_f, BF$TYPMUS_f)
lprop(tab_h3b, digits = 1)
chisq.test(tab_h3b)

tab_h3c <- table(BF$SEXE_f, BF$ACHANET2_f)
lprop(tab_h3c, digits = 1)
chisq.test(tab_h3c)

## Tableau pour le 4 pages (H3)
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

# ------------------------------------------------------------------------------
# 3.4 Tableau général : toutes variables explicatives × ACHANET2_f
# ------------------------------------------------------------------------------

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

# ==============================================================================
# 4. RÉGRESSION LOGISTIQUE BINOMIALE
# ==============================================================================
# Variable à expliquer : ACHANET2_f (Oui / Non)
# On estime la probabilité d'avoir acheté en ligne

# ------------------------------------------------------------------------------
# 4.1 Préparation de la variable à expliquer
# ------------------------------------------------------------------------------

describe(BF$ACHANET2_f)
# → doit avoir 2 levels après nettoyage : Oui | Non

# On met "Non" en 1er level pour que R estime la probabilité "Oui"
BF$ACHANET2_f <- fct_relevel(BF$ACHANET2_f, "Non", "Oui")
describe(BF$ACHANET2_f)
# → 2 levels : Non | Oui ✓

# ------------------------------------------------------------------------------
# 4.2 Modalités de référence (méthode 3 du cours : probabilités les plus faibles)
# ------------------------------------------------------------------------------

## AGE6FUZ_f → "70 ans et plus" en référence
BF$AGE6FUZ_f <- fct_relevel(
  BF$AGE6FUZ_f,
  "70 ans et plus", "12-17 ans", "18-24 ans", "25-39 ans", "40-59 ans", "60-69 ans"
)

## DIPL5_f → voir levels exacts avec : levels(BF$DIPL5_f)
## puis mettre "Non diplômé" en référence :
levels(BF$DIPL5_f)
BF$DIPL5_f <- fct_relevel(BF$DIPL5_f, levels(BF$DIPL5_f)[grep("Non", levels(BF$DIPL5_f))])

## REVTOT7_f → "Moins de 900 €" en référence
levels(BF$REVTOT7_f)
BF$REVTOT7_f <- fct_relevel(BF$REVTOT7_f, levels(BF$REVTOT7_f)[grep("Moins", levels(BF$REVTOT7_f))])

## PCS8EGO_f → "Retraité" en référence
levels(BF$PCS8EGO_f)
BF$PCS8EGO_f <- fct_relevel(BF$PCS8EGO_f, levels(BF$PCS8EGO_f)[grep("Retrait", levels(BF$PCS8EGO_f))])

## SEXE_f → "Femme" déjà en 1er level (référence par défaut)
levels(BF$SEXE_f)

# Vérifications finales
levels(BF$AGE6FUZ_f)
levels(BF$DIPL5_f)
levels(BF$REVTOT7_f)
levels(BF$PCS8EGO_f)

# ------------------------------------------------------------------------------
# 4.3 Vérification bivariée avant régression
# ------------------------------------------------------------------------------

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

# Si une variable n'est PAS significative (p > 0,05) → la retirer du modèle

# Suppression de la modalite "12-17 ans" de DIPL5_f
# (redondante avec AGE6FUZ_f et cause une erreur dans la regression)
BF$DIPL5_f <- fct_recode(BF$DIPL5_f, NULL = "12-17 ans")

# ------------------------------------------------------------------------------
# 4.4 Estimation du modèle
# ------------------------------------------------------------------------------

REG_ACHANET <- glm(
  ACHANET2_f ~ SEXE_f + AGE6FUZ_f + DIPL5_f + REVTOT7_f + PCS8EGO_f,
  family = binomial(),
  data   = BF
)

summary(REG_ACHANET)

# ------------------------------------------------------------------------------
# 4.5 Tableau des Odds-Ratios (pour le 4 pages)
# ------------------------------------------------------------------------------

REG_ACHANET %>%
  tbl_regression(
    intercept                     = TRUE,
    exponentiate                  = TRUE,
    add_estimate_to_reference_row = TRUE
  ) %>%
  add_global_p(keep = TRUE)

# Lecture :
# OR > 1 → augmente la probabilité d'acheter en ligne vs la référence
# OR < 1 → diminue la probabilité d'acheter en ligne vs la référence
# p < 0,05 → effet statistiquement significatif

# ------------------------------------------------------------------------------
# 4.6 Régression complémentaire : consultation quotidienne des réseaux sociaux
# ------------------------------------------------------------------------------

## Recodage de RESOC_f en binaire
BF$RESOC_bin <- fct_recode(
  BF$RESOC_f,
  "Quotidiennement" = "Plusieurs fois par jour",
  "Quotidiennement" = "Tous les jours ou presque",
  "Moins souvent"   = "1 a 2 fois par semaine",
  "Moins souvent"   = "Plus rarement",
  "Moins souvent"   = "Jamais"
)

describe(BF$RESOC_bin)

## "Moins souvent" en référence → R estime la probabilité "Quotidiennement"
BF$RESOC_bin <- fct_relevel(BF$RESOC_bin, "Moins souvent", "Quotidiennement")

## Modèle
REG_RESOC <- glm(
  RESOC_bin ~ SEXE_f + AGE6FUZ_f + DIPL5_f + REVTOT7_f,
  family = binomial(),
  data   = BF
)

REG_RESOC %>%
  tbl_regression(
    intercept                     = TRUE,
    exponentiate                  = TRUE,
    add_estimate_to_reference_row = TRUE
  ) %>%
  add_global_p(keep = TRUE)

# ==============================================================================
# 5. GRAPHIQUES POUR LE 4 PAGES
# ==============================================================================

## Graphique 4 : Achat en ligne selon le revenu
tab_g4 <- lprop(table(BF$REVTOT7_f, BF$ACHANET2_f), digits = 1)
barplot(
  t(tab_g4[, 1:2]),
  beside      = TRUE,
  legend.text = c("Oui", "Non"),
  args.legend = list(x = "topright"),
  main        = "Achat en ligne de biens culturels selon le revenu mensuel",
  xlab        = "",
  ylab        = "Pourcentage (%)",
  col         = c("steelblue", "coral"),
  las         = 2,
  cex.names   = 0.6
)

## Graphique 5 : Réseaux sociaux selon le diplôme
tab_g5 <- lprop(table(BF$DIPL5_f, BF$RESOC_f), digits = 1)
barplot(
  t(tab_g5),
  beside    = TRUE,
  main      = "Consultation des réseaux sociaux selon le niveau de diplôme",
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

# ==============================================================================
# FIN DU SCRIPT
# ==============================================================================
