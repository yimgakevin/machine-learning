# =============================================================================
# R/i18n_dict_dom_supp4.R
# COMPLÉMENT 4 au dictionnaire DOM FR→EN
#
# Écran de connexion : libellés accentués (le dictionnaire de base a été
# extrait d'une version sans accents de R/auth_pages.R), et libellés ajoutés
# par le suivi de cohorte TES (KPI, calendrier, retards) et la source
# « Données importées » de Cas-Témoin.
# =============================================================================

I18N_DOM_FR_EN <- c(I18N_DOM_FR_EN, c(
  # ── Écran de connexion ──
  "DSAMID / SANTÉ PUBLIQUE" = "DSAMID / PUBLIC HEALTH",
  "Une veille épidémiologique plus rapide, plus sûre." =
    "Faster, safer epidemiological surveillance.",
  "Analysez, anticipez et coordonnez la réponse au paludisme depuis une plateforme sécurisée." =
    "Analyze, anticipate and coordinate the malaria response from a secure platform.",
  "Données et analyses centralisées" = "Centralized data and analyses",
  "Accès sécurisé par profil utilisateur" = "Secure role-based access",
  "Aide à la décision en temps réel" = "Real-time decision support",
  "ESPACE SÉCURISÉ" = "SECURE AREA",
  "Connectez-vous pour accéder à votre espace de surveillance." =
    "Sign in to access your surveillance workspace.",
  "Vous n'avez pas encore d'accès ?" = "Don't have access yet?",
  "Comptes de démonstration" = "Demo accounts",
  "Connexion chiffrée et accès journalisé" = "Encrypted sign-in and logged access",

  # ── Cas-Témoin : source « Données importées » ──
  "Jeu de données cas-témoins" = "Case-control dataset",
  "Choisir un fichier" = "Choose a file",
  "Une ligne par sujet, une colonne « statut » valant « cas » ou « temoin » ; les autres colonnes sont les variables d'exposition." =
    "One row per subject and a « statut » column valued « cas » (case) or « temoin » (control); the other columns are the exposure variables.",
  "Format incompatible" = "Incompatible format",
  "Fichier illisible" = "Unreadable file",

  # ── TES : suivi de cohorte ──
  "Actifs" = "Active",
  "Échecs (ETF + LCF + LPF)" = "Failures (ETF + LCF + LPF)",
  "Parasitémie J3 positive" = "Positive parasitemia at D3",
  "Classification terminée" = "Classification completed",
  "Aucune issue" = "No outcome",
  "Non classé" = "Unclassified",
  "Aucun patient dans la cohorte." = "No patient in the cohort.",
  "Aucune visite en retard dans la cohorte." = "No late visit in the cohort.",
  "Visites en retard" = "Late visits",
  "Retards" = "Late",
  "Dernière visite" = "Last visit",
  "retard" = "Late",
  "Critère d'échec précoce (ETF) non classé :" =
    "Unclassified early treatment failure (ETF) criterion:",
  " Aucun échec précoce (ETF) signalé dans la cohorte." =
    "No early treatment failure (ETF) reported in the cohort."
))
