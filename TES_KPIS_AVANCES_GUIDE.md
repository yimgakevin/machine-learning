# Guide d'Implémentation — KPIs Avancés pour Essais Cliniques TES

## 📋 Vue d'ensemble

Ce document décrit l'intégration des **5 onglets de KPIs avancés** pour le suivi des essais d'efficacité thérapeutique (TES) dans Shiny.

**Nouveaux modules créés :**
- `R/mod_tes_kpis_avances.R` — Interface utilisateur complète (5 onglets)
- `R/utils_tes_advanced.R` — Calculs statistiques spécialisés

---

## 🎯 Les 5 Onglets de KPIs

### **Onglet 1 : Inclusion & Baseline** 📋
Monitoring de l'équilibre initial entre les groupes et gravité de base.

**KPIs clés :**
- **Total inclus** — Nombre cumulatif de patients
- **Équilibre des bras** — Ratio d'allocation réel (ex: 1:1:1:1) avec indicateur statut
- **Couverture géographique** — Nombre de sites/aires de santé impliqués
- **Ratio sexe** — M:F distribution

**Visualisations :**
- Tableau d'équilibre par bras (N, %, statut)
- Tableau de gravité (parasitémie J0, Hb J0 par bras)
- Graphique répartition par site
- Tableau sites avec couverture %

**Calculs associés :**
```r
# Dans utils_tes_advanced.R
check_arm_balance(data, tolerance = 0.2)
calculate_baseline_severity(data)
calculate_geographic_coverage(data)
```

---

### **Onglet 2 : Efficacité** 📈
Analyse épidémiologique et comparaison d'efficacité entre bras.

**KPIs clés :**
- **Personne-temps total** — Somme mois de suivi (gère sorties précoces)
- **Densité d'incidence** — Cas/100 personne-mois (métrique clé)
- **RRR (Réduction Risque Relatif)** — vs Placebo par médicament
- **Délai médian 1er épisode** — Temps avant 50% de cohorte touche (K-M)

**Visualisations :**
- Tableau densité d'incidence par bras (N cas, PM, incidence/100PM)
- Tableau RRR vs Placebo (RRR %, IC 95%)
- **Courbe Kaplan-Meier** — Survie sans accès palustre par bras

**Calculs associés :**
```r
calculate_incidence_density(data)
calculate_rrr(data, placebo_arm = "Placebo")
calculate_kaplan_meier(data)
```

---

### **Onglet 3 : Observance & Sécurité** 💊
Rigueur du suivi quotidien et profil de tolérance.

**KPIs clés :**
- **TCT (Taux Complétude Traitement)** — % doses administrées vs prévues (28j standard)
- **Indice densité surveillance** — Visites effectives/prévues (%)
- **AE (Adverse Events)** — Total événements indésirables par bras
- **SAE (Serious AE)** — Événements graves requérant vigilance

**Visualisations :**
- Graphique TCT par bras (barplot, % complétude)
- Graphique indice surveillance par bras (barplot, %)
- Tableau AE/SAE détaillé (types d'AE, fréquence, bras)

**Calculs associés :**
```r
calculate_treatment_completion(data)
calculate_surveillance_density(data)
# AE agrégés depuis data
```

---

### **Onglet 4 : Attrition** 📉
Analyse détaillée de la dynamique de cohorte et des sorties.

**KPIs clés :**
- **Taux de rétention** — % complétude finale de cohorte
- **Churn rate mensuel** — À quel mois perd-on le plus d'enfants ?
- **Censure différentielle** — Détecte biais d'attrition (Test χ²)
- **LTFU (Lost to Follow-up)** — Perdus de vue totaux

**Visualisations :**
- Graphique **churn mensuel** (ligne par bras) — Identifie pics attrition
- Graphique **taille cohorte** (effectifs restants) — Courbes décroissantes
- Graphique **typologie des sorties** (stacked bar) :
  - Échecs thérapeutiques (cas graves)
  - Perdus de vue (LTFU)
  - Retraits de consentement

**Calculs associés :**
```r
calculate_retention(data)
calculate_monthly_churn(data)
analyze_differential_censoring(data)  # Retourne test χ² + p-value
analyze_dropout_types(data)
```

---

### **Onglet 5 : Paramètres Cliniques** 🧬
Suivi des marqueurs biologiques clés (parasitémie, hémoglobine).

**KPIs clés :**
- **Parasitémie baseline** — Charge parasitaire moyenne J0
- **Hb baseline** — Hémoglobine moyenne J0
- **Gain d'Hb** — Différence Hb(M12) - Hb(J0), indicateur impact prévention sur anémie
- **Parasitemia clearance** — % clairance J3 (efficacité schizonticide)

**Visualisations :**
- Graphique **parasitémie longitudinale** (courbes J0 → M12, échelle log)
- Graphique **hémoglobine longitudinale** (courbes gain Hb)
- Tableau récapitulatif (Parasitémie J0, Hb J0/M12, Gain, Clairance J3)

**Calculs associés :**
```r
calculate_parasitemia_trajectory(data)
calculate_hemoglobin_gain(data)
```

---

## 🔧 Intégration dans l'Application

### **Étape 1 : Charger les modules dans `app_server.R`**

```r
# Dans mod_authentification_server ou mod_application_principale_server

# ← Après autres modules TES
mod_tes_kpis_avances_server(
  id = "tes_kpis",
  reactive_data = reactive_tes_data  # Fonction réactive retournant data frame TES
)
```

### **Étape 2 : Ajouter l'UI dans l'onglet TES** 

Dans `mod_tes.R`, ajouter après les KPIs basiques :

```r
# ── Onglet KPIs Avancés ───────────────────────────────────────────────
shiny::tabPanel(
  shiny::tagList(shiny::icon("chart-line"), " KPIs Avancés"),
  mod_tes_kpis_avances_ui(ns("tes_kpis"))
),
```

### **Étape 3 : Préparer les données d'étude**

Votre `data.frame` TES doit contenir les colonnes suivantes (celles utilisées dans les calculs) :

#### **Colonnes obligatoires :**
```
bras_traitement          — Nom du bras (AL, ASAQ, DHP, Placebo, etc.)
site                     — Site/Centre de santé
sexe                     — M ou F
premier_episode          — 1 si accès palustre survenu, 0 sinon
mois_suivi               — Durée de suivi en mois
statut_final             — ACPR, ETF, LCF, LPF, LTFU, Retrait, etc.
```

#### **Colonnes optionnelles (pour complétude maximale) :**
```
parasitemie_j0           — Parasitémie initiale (parasites/µL)
hemoglobine_j0           — Hémoglobine J0 (g/dL)
hemoglobine_m12          — Hémoglobine à 12 mois
dosages_administrees     — Nombre de doses prises (0-28)
visites_effectuees       — Nombre de visites complétées (0-9)
delai_premier_episode    — Jours avant 1er accès (pour K-M)
raison_sortie            — Échec thérapeutique, LTFU, Retrait consentement
nombre_ae                — Total AE non graves
nombre_sae               — Total AE graves
parasitemie_m3, m6, m12  — Parasitémie à M3, M6, M12 (pour trajectory)
date_sortie              — Date de sortie d'étude
```

### **Étape 4 : Structurer les données**

```r
# Exemple minimal pour tester
tes_data <- data.frame(
  bras_traitement = rep(c("AL", "ASAQ", "DHP", "Placebo"), each = 50),
  site = sample(c("Site A", "Site B", "Site C"), 200, replace = TRUE),
  sexe = sample(c("M", "F"), 200, replace = TRUE),
  premier_episode = sample(c(0, 1), 200, replace = TRUE, prob = c(0.6, 0.4)),
  mois_suivi = runif(200, min = 1, max = 12),
  statut_final = sample(c("ACPR", "LTFU", "Retrait"), 200, replace = TRUE),
  parasitemie_j0 = rnorm(200, 50000, 15000),
  hemoglobine_j0 = rnorm(200, 9.5, 1.0),
  hemoglobine_m12 = rnorm(200, 11.5, 1.0),
  doses_administrees = sample(20:28, 200, replace = TRUE),
  visites_effectuees = sample(7:9, 200, replace = TRUE)
)

# Créer fonction réactive
reactive_tes_data <- reactive({
  # Charger depuis DB ou CSV selon votre implémentation
  tes_data
})
```

---

## 📊 Utilisation Directe des Utilitaires

Si vous travaillez en dehors de Shiny ou pour un rapport automatisé :

```r
source("R/utils_tes_advanced.R")

# Charger données
tes_data <- read.csv("data/tes_study.csv")

# === ONGLET 1 : Baseline ===
balance <- check_arm_balance(tes_data)
print(balance$distribution)  # Voir distribution

severity <- calculate_baseline_severity(tes_data)
geo <- calculate_geographic_coverage(tes_data)

# === ONGLET 2 : Efficacité ===
incidence <- calculate_incidence_density(tes_data)
rrr <- calculate_rrr(tes_data, placebo_arm = "Placebo")
km <- calculate_kaplan_meier(tes_data)

# === ONGLET 3 : Observance ===
tct <- calculate_treatment_completion(tes_data)
surveillance <- calculate_surveillance_density(tes_data)

# === ONGLET 4 : Attrition ===
retention <- calculate_retention(tes_data)
censuring <- analyze_differential_censoring(tes_data)
print(censuring$interpretation)  # "Censure équilibrée" ou "DIFFÉRENTIELLE"

# === ONGLET 5 : Clinique ===
para_traj <- calculate_parasitemia_trajectory(tes_data)
hb_gain <- calculate_hemoglobin_gain(tes_data)

# === RAPPORT COMPLET ===
rapport <- summarize_tes_study(tes_data)
```

---

## 🔍 Formules Clés

### **Densité d'Incidence**
```
Densité = (Nombre de nouveaux cas) / (Somme des mois de suivi)
Unités : cas / personne-mois ou cas / 100 personne-mois
```

### **Réduction du Risque Relatif (RRR)**
```
RRR = [(Inc. Placebo - Inc. Traitement) / Inc. Placebo] × 100
Exemple : RRR = 85% → le traitement réduit le risque de 85%
```

### **Kaplan-Meier : Délai Médian**
```
Temps où S(t) = 0.5 (50% sans événement)
Utile pour comparer bras de manière robuste
```

### **Taux Complétude (TCT)**
```
TCT = (Doses administrées / Doses prévues) × 100
Standard : 28 doses (1/jour × 28 jours)
```

### **Gain d'Hémoglobine**
```
Gain = Hb(M12) - Hb(J0)
Indicateur d'impact de la prévention sur l'anémie
Attendu > 2.0 g/dL si efficace
```

---

## ⚠️ Points Importants

1. **Sortie précoce** : L'utilisation de "personne-temps" (mois_suivi) gère automatiquement les perdus de vue en début d'étude sans biaiser les résultats.

2. **Censure différentielle** : Le test χ² compare l'attrition entre bras. **p < 0.05** = différence significative (potentiel biais).

3. **Kaplan-Meier** : Supposé non-paramétrique, robuste aux données manquantes si censure non-informative.

4. **Échelle log parasitémie** : La parasitémie décroît exponentiellement → utiliser échelle logarithmique pour visualiser (déjà implémenté dans plotly).

5. **Données manquantes** : Tous les calculs utilisent `na.rm = TRUE` pour gérer les valeurs manquantes sans échouer.

---

## 📦 Dépendances R

```r
# Packages requis (vérifier DESCRIPTION)
library(shiny)
library(bs4Dash)
library(plotly)
library(dplyr)
library(tidyr)
library(survival)  # Pour Kaplan-Meier
library(lubridate) # Pour gestion dates
```

---

## 🎬 Exemple d'Appel Complet dans Shiny

```r
# Dans server principal
mod_tes_kpis_avances_server(
  id = "tes_kpis",
  reactive_data = reactive({
    # Récupérer les données filtrées de la base
    con <- pool::poolCheckout(db_pool)
    on.exit(pool::poolReturn(con), add = TRUE)
    
    query <- "SELECT * FROM tes_patients WHERE date_inclusion >= ? AND date_inclusion <= ?"
    DBI::dbGetQuery(
      con,
      query,
      params = list(
        input$date_range[1],
        input$date_range[2]
      )
    )
  })
)
```

---

## ✅ Checklist Implémentation

- [ ] Copier `R/mod_tes_kpis_avances.R` ✓
- [ ] Copier `R/utils_tes_advanced.R` ✓
- [ ] Modifier `R/mod_tes.R` pour intégrer UI
- [ ] Modifier server TES pour appeler le module
- [ ] Préparer/valider structure data (colonnes requises)
- [ ] Tester avec données d'exemple
- [ ] Valider formules KPI vs protocole OMS
- [ ] Déployer en production

---

## 📞 Support & Maintenance

Si une fonction ne retourne pas de résultat attendu :

1. Vérifier que les colonnes attendues existent dans `data`
2. Vérifier qu'il n'y a pas de NA excessifs
3. Tester la fonction isolément avec `head(data)` pour déboguer
4. Consulter la doc de la fonction avec `?function_name`

---

**Dernière mise à jour :** Mars 2026  
**Version :** 1.0 (Production)
