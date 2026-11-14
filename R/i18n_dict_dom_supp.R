# =============================================================================
# R/i18n_dict_dom_supp.R
# COMPLÉMENT au dictionnaire DOM FR→EN
#
# Chaînes des pages Connexion / Inscription (mod_authentification) et
# messages dynamiques non captés par l'extraction automatique.
# Charger APRÈS i18n_dict_dom.R (ordre alphabétique des sources le garantit).
# =============================================================================

I18N_DOM_FR_EN <- c(I18N_DOM_FR_EN, c(
  # ── Page de connexion (hero) ──
  "DSAMID / SANTE PUBLIQUE" = "DSAMID / PUBLIC HEALTH",
  "Une veille epidemiologique plus rapide, plus sure." =
    "Faster, safer epidemiological surveillance.",
  "Analysez, anticipez et coordonnez la reponse au paludisme depuis une plateforme securisee." =
    "Analyze, anticipate and coordinate the malaria response from a secure platform.",
  "Donnees et analyses centralisees" = "Centralized data and analyses",
  "Acces securise par profil utilisateur" = "Secure role-based access",
  "Aide a la decision en temps reel" = "Real-time decision support",
  "ESPACE SECURISE" = "SECURE AREA",
  "Connectez-vous pour acceder a votre espace de surveillance." =
    "Sign in to access your surveillance workspace.",
  "Mot de passe oublie ?" = "Forgot your password?",
  "Se souvenir de moi" = "Remember me",
  "Aide" = "Help",
  "Aide à la Navigation" = "Navigation Guide",
  "Se connecter" = "Sign in",
  "Vous n'avez pas encore d'acces ?" = "Don't have access yet?",
  "Demander un acces" = "Request access",
  "Comptes de demonstration" = "Demo accounts",
  "Connexion chiffree et acces journalise" =
    "Encrypted sign-in and logged access",
  "Connexion réussie" = "Sign-in successful",

  # ── Page d'inscription (landing) ──
  "Rejoignez la plateforme de veille paludisme." =
    "Join the malaria surveillance platform.",
  "Créez votre accès en moins d'une minute : surveillance en temps réel, analyses expertes et aide à la décision, dans un espace sécurisé." =
    "Create your account in under a minute: real-time surveillance, expert analyses and decision support, in a secure workspace.",
  "Tableaux de bord temps réel et KPIs personnalisables" =
    "Real-time dashboards and customizable KPIs",
  "Prévisions INLA, XGBoost et séries temporelles" =
    "INLA, XGBoost and time-series forecasts",
  "Cartographie GADM et hotspots spatiaux" =
    "GADM mapping and spatial hotspots",
  "Données chiffrées, accès journalisé, conformité" =
    "Encrypted data, logged access, compliance",
  "CREATION DE COMPTE" = "ACCOUNT CREATION",
  "Créer votre accès" = "Create your account",
  "Rôle attribué : observateur (lecture). Un administrateur peut élever vos droits." =
    "Assigned role: observer (read-only). An administrator can elevate your rights.",
  "Organisation (optionnel)" = "Organization (optional)",
  "E-mail professionnel" = "Professional e-mail",
  "Ex. Dr Amina Nkosi" = "e.g. Dr. Amina Nkosi",
  "Ex. PNLP / OMS / Université" = "e.g. NMP / WHO / University",
  "Ressaisissez le mot de passe" = "Re-enter the password",
  "Créer mon compte" = "Create my account",
  "Déjà inscrit ?" = "Already registered?",
  "Inscription enregistrée" = "Registration saved",
  "Inscription refusée" = "Registration rejected",

  # ── Formulaire legacy (page connexion historique) ──
  " Nom d'utilisateur" = " Username",
  "Entrez votre identifiant" = "Enter your username",
  "Entrez votre mot de passe" = "Enter your password",
  " Connexion" = " Sign in",
  " Mot de passe oublié ?" = " Forgot your password?",
  " Demander un accès" = " Request access",
  "Comptes de démonstration :" = "Demo accounts:",
  "admin / admin123 (Administrateur)" = "admin / admin123 (Administrator)",
  "analyste / analyste123 (Analyste)" = "analyste / analyste123 (Analyst)",
  "viewer / viewer123 (Lecture seule)" = "viewer / viewer123 (Read-only)",
  "Administrateur" = "Administrator",
  "Analyste Épidémiologiste" = "Epidemiologist Analyst",
  "Observateur" = "Observer",
  "Superviseur Régional" = "Regional Supervisor",

  # ── Chaînes composées / module Import ──
  "Import de données" = "Data import",
  "Parcourir..." = "Browse...",
  # Harmonisation avec le dict serveur (menu) : permet le retour FR correct
  "Analyses" = "Analytics",
  # Libellés shinyWidgets (EN par défaut) : la clé FR donne le sens EN,
  # le dict inverse offre le FR en mode français
  "Sélectionner tout" = "Select All",
  "Tout désélectionner" = "Deselect All",
  "Année en cours" = "Current year",
  "Année précédente" = "Previous year",
  "Année de référence" = "Reference year",
  "Données simulées" = "Simulated data",
  "Données importées" = "Imported data",
  # Module Import (onglets + boutons)
  "Aperçu" = "Preview",
  "Reconnaissance" = "Recognition",
  "Analyser le fichier" = "Analyze file",
  "Compatibilité" = "Compatibility",
  "Correspondance manuelle" = "Manual mapping",
  "Résultats" = "Results",
  "Validation" = "Validation",

  # ── Sélecteur de langue ──
  "Langue" = "Language",
  "Français" = "Français"
))
