# Runbook de déploiement — Malaria AI Decision System

**Rédigé le** 2026-12-19 (passe production P0). Chaque procédure indique si elle a été
**exécutée et vérifiée** sur le poste de développement (Windows 11, R 4.5.2, renv) ou si
elle reste **à valider** sur la cible de déploiement.

---

## 1. Ce qu'on déploie

| Élément | Fait établi |
|---|---|
| Application | Shiny, point d'entrée `app.R` (qui source `R/`), package `malariaAISystem` 1.0.0 |
| Runtime | R **4.5.2** (figé dans `renv.lock`), 97 packages en `Imports`, restaurés par renv |
| Base | un seul fichier DuckDB (9 Mo actuellement : 13 tables, 6 910 lignes) |
| Concurrence | plusieurs sessions Shiny par processus ; **une** connexion DuckDB, partagée entre les sessions |
| Calculs lourds | 2 workers `future` par processus (`R/run_app.R:116`) ; limite DuckDB 512 Mo (`R/db_utils.R:29`) |
| Journal | sortie standard uniquement (`logger::log_*`) : à rediriger vers un fichier par le lanceur |
| Port | fixé au lancement — aucune valeur codée dans l'application |
| API JSON (optionnelle) | `api/plumber_api.R`, lancée par `Rscript api/run_api.R` sur `127.0.0.1:8080` ; CORS `*` pour le frontend React (`frontend/`) |

`app.R` lit `DESCRIPTION`, `R/` et `www/` **relativement au répertoire courant** : le
lancement se fait toujours depuis la racine du projet.

**Comportement connu (test du 19/12/2026).** Une session n'affiche de données
qu'après un import ou le bouton de démonstration réalisé *dans cette session* :
les données déjà en base ne sont pas reprises à la connexion, et après un
rechargement de page tout apparaît vide. À corriger avant ouverture aux
utilisateurs (`docs/AUDIT_EXPERT.md`, §11.4, D1).

## 2. Variables d'environnement (les seules lues par le code)

| Variable | Effet | En production |
|---|---|---|
| `MALARIA_DB_PATH` | chemin de la base DuckDB. Sinon : config golem, puis `<répertoire courant>/data/malaria.duckdb` (`R/app_config.R:33`) | **définir**, chemin absolu |
| `MALARIA_ENABLE_DEMO=1` | crée les 4 comptes de démonstration et affiche la carte « Données de démonstration » (`R/db_utils.R:1567`, `R/mod_admin.R:15`) | **ne pas définir** |
| `MALARIA_DEMO_AUTOLOAD=1` | précharge les CSV de démonstration au démarrage (`R/app_server.R:48`) | **ne pas définir** |
| `GOLEM_CONFIG_ACTIVE` | section lue dans `inst/golem-config.yml` | laisser par défaut |
| `APP_USER` | identifiant porté dans le journal serveur | optionnel |
| `MALARIA_SMTP_HOST` | serveur SMTP (repli si la configuration de session est vide) | optionnel |
| `MALARIA_SMTP_PORT` | port SMTP (587 par défaut ; 465 imposé en mode SSL) | optionnel |
| `MALARIA_SMTP_USER` / `MALARIA_SMTP_PASS` | identifiants SMTP (laisser vides pour un relais local sans authentification) | optionnel |
| `MALARIA_SMTP_FROM` | expéditeur (par défaut : utilisateur SMTP) | optionnel |
| `MALARIA_SMTP_SECURITE` | `starttls` (défaut), `ssl` ou `aucune` | optionnel |

## 3. Installation et vérification avant mise en service

```bash
cd <racine du projet>
Rscript -e "renv::restore()"                     # R 4.5.2 requis
```

Trois contrôles, tous reproductibles sur le poste de développement :

| Contrôle | Commande | Attendu |
|---|---|---|
| Package installable et conforme | `R CMD build . --no-build-vignettes` puis `R CMD check <tar.gz> --no-manual --no-build-vignettes --no-tests --no-examples` | **0 ERROR** (4 WARNINGs, 3 NOTEs connus : caractères non-ASCII dans les sources, pages Rd manquantes, vignettes) |
| Batterie de tests | `MALARIA_MODULE_SMOKE=1` + `pkgload::load_all(".")` + `testthat::test_dir("tests/testthat")` | voir l'état des tests dans `docs/AUDIT_EXPERT.md` |
| Démarrage | §4 | HTTP 200 sur `/` |

> Le check doit être lancé dans la **locale native** ou, mieux, après correction de
> tout identifiant non-ASCII : en locale C, un identifiant accentué fait échouer
> `R CMD INSTALL` (garde-fou permanent : `tests/testthat/test-ascii-identifiants.R`).

## 4. Lancement

Commande validée sur le poste de développement (HTTP 200) :

```bash
cd <racine du projet>
Rscript -e "shiny::runApp('app.R', port = 3839, host = '127.0.0.1', launch.browser = FALSE)"
```

- `host = '127.0.0.1'` quand un reverse proxy est sur la même machine (§6) ;
  `0.0.0.0` uniquement pour un réseau local sans proxy, en connaissance de cause
  (aucun chiffrement).
- Démarrage : comptez **20 à 30 s** (découverte des dépendances par renv à chaque
  démarrage : 12 à 18 s, puis chargement des 97 fichiers de `R/`).
- Rediriger la sortie : `... >> logs/shiny.log 2>&1`. Le journal de sécurité est en
  mémoire (200 événements, perdus au redémarrage) — les accès, refus et créations de
  comptes ne se lisent que dans ce flux.

### 4.1 API JSON Plumber (optionnelle)

```bash
cd <racine du projet>
Rscript api/run_api.R   # http://127.0.0.1:8080 — documentation Swagger : /__docs__/
```

- Lit la même base DuckDB (`MALARIA_DB_PATH` ou `data/malaria.duckdb`).
- Endpoints : `/api/health`, `/api/summary`, `/api/cas`, `/api/epidemio/incidence`,
  `/api/epidemio/rt`, `/api/epidemio/farrington`, `/api/districts`, `/api/alertes`,
  `/api/etudes/tes`, `/api/comparaison`, `/api/inter_annees`.
- Répond avec `Access-Control-Allow-Origin: *` : ne pas l'exposer publiquement sans
  reverse proxy ni authentification.
- Prérequis `plumber` (>= 1.2.0), `swagger` et `webutils`, présents dans `renv.lock`.

### 4.2 Envoi d'e-mails : notifications, rapports et résultats (`mailR` / Java)

Tous les e-mails passent par `envoyer_email()` (`R/utils_email.R`), qui s'appuie sur
`mailR` et requiert Java (`rJava`). Sur le poste de développement : JRE Temurin 21
installé et `JAVA_HOME` défini (repli `~/.Renviron`). En production, installer un
JRE 21 et définir `JAVA_HOME` dans l'environnement du service ; sans Java, seule la
messagerie e-mail est indisponible, le reste de l'application fonctionne.

- **Où configurer le SMTP** : onglet « Alertes & Notifications » (Email) ou section
  « Configuration SMTP » de l'onglet « Rapports ». La configuration est partagée
  pour la session (`rv_global$smtp_config`) ; à défaut, les variables
  `MALARIA_SMTP_*` du §2 sont utilisées. Le mot de passe n'est pas persisté.
- **Sécurité** : `STARTTLS` (port 587, défaut), `SSL/TLS` (port 465 imposé) ou
  `Aucune` (relais local). L'authentification est activée automatiquement si un
  utilisateur/mot de passe est renseigné ; un relais local sans authentification
  fonctionne avec les deux champs vides.
- **Envoi direct depuis « Rapports »** : renseigner les destinataires (un par ligne
  ou séparés par des virgules), puis « Envoyer le rapport par e-mail » (le rapport
  `docx`/`html`/`pptx` doit d'abord être préparé ; il part en pièce jointe avec un
  récapitulatif HTML) ou « Envoyer les résultats par e-mail » (corps HTML : KPI,
  comparaison de périodes, top districts, alertes ; les valeurs manquantes restent
  « N/D »). Les destinataires et le choix du format sont validés avant tout envoi.
- **Alertes** : « Envoyer les alertes maintenant » envoie l'e-mail d'alerte en
  arrière-plan (worker) et journalise le statut par canal. « Tester l'email » envoie
  un vrai message de test aux destinataires saisis et affiche succès ou erreur SMTP.
- **Vérifié sur ce poste** : envoi réel contre un serveur SMTP local de test
  (`127.0.0.1:2525`, avec et sans authentification) : message HTML UTF-8, accents,
  pièce jointe, multi-destinataires, erreurs de connexion explicites ; envoi
  `SSL/TLS` contrôlé sur port 465. L'envoi vers un fournisseur externe
  (Gmail/Outlook) reste à confirmer avec vos identifiants et votre réseau.

## 5. Supervision et redémarrage automatique

Un plantage du processus arrête le service jusqu'à intervention : le superviseur doit
le relancer. **À valider sur la cible.**

**Linux — `/etc/systemd/system/malaria-shiny.service`**

```ini
[Unit]
Description=Malaria AI Decision System (Shiny)
After=network.target

[Service]
Type=simple
User=malaria
WorkingDirectory=/opt/malaria_shiny
Environment=MALARIA_DB_PATH=/var/lib/malaria/malaria.duckdb
ExecStart=/opt/R/4.5.2/bin/Rscript -e "shiny::runApp('app.R', host='127.0.0.1', port=3839, launch.browser=FALSE)"
Restart=always
RestartSec=5
TimeoutStopSec=30
StandardOutput=append:/var/log/malaria/shiny.log
StandardError=append:/var/log/malaria/shiny.log

[Install]
WantedBy=multi-user.target
```

**Windows — Planificateur de tâches** : déclencheur « Au démarrage du système »,
action pointant sur `Rscript.exe` avec les arguments ci-dessus, champ « Commencer
dans » = racine du projet ; paramètres « Exécuter même si l'utilisateur n'est pas
connecté » et « Redémarrer en cas d'échec : toutes les minutes » ; désactiver
« Arrêter la tâche si elle s'exécute plus de ».

Sondes : `GET /` doit répondre 200 ; l'application n'expose pas d'URL de santé dédiée.
Dimensionner pour 1 processus × (1 thread R + 2 workers) et 512 Mo DuckDB.

## 6. HTTPS — reverse proxy

Aucune transaction n'est chiffrée par l'application : les mots de passe circulent en
clair sur le réseau sans HTTPS. **Configuration non testée sur ce poste** (ni nginx
ni Caddy installés).

```nginx
location / {
    proxy_pass http://127.0.0.1:3839;
    proxy_http_version 1.1;
    proxy_set_header Upgrade $http_upgrade;          # WebSocket Shiny
    proxy_set_header Connection "upgrade";
    proxy_set_header Host $host;
    proxy_set_header X-Forwarded-Proto $scheme;      # voir ci-dessous
    proxy_read_timeout 3600s;                        # calculs longs
    client_max_body_size 110m;                       # imports : 100 Mo (R/run_app.R:138)
}
```

`X-Forwarded-Proto: https` est indispensable : c'est lui qui fait porter l'attribut
`Secure` au cookie de reconnexion « Se souvenir de moi » (`R/utils.R:586`). Sans lui,
le cookie reste valide sur une connexion non chiffrée. Ce cookie est par ailleurs
`HttpOnly` et `SameSite=Lax`.

## 7. Sauvegarde, restauration, rotation

Outil : `scripts/backup_duckdb.R` — autonome (duckdb + DBI uniquement), testé
automatiquement (`tests/testthat/test-backup-restore.R`).

**Sauvegarde à froid.** DuckDB interdit à un second processus d'ouvrir une base déjà
ouverte en écriture : l'application doit être **arrêtée**. La sauvegarde n'est publiée
qu'après avoir été restaurée en temporaire et comparée à la source, colonne par
colonne (nombre de lignes et somme des hachages) ; un dossier sans `manifest.csv`
n'est jamais une sauvegarne valide.

```bash
# 1. arrêter le service, 2. sauvegarder, 3. relancer
Rscript scripts/backup_duckdb.R backup --db data/malaria.duckdb --out data/backups --keep 14
Rscript scripts/backup_duckdb.R verify --backup data/backups/2026-12-19_182622 --db data/malaria.duckdb
```

- Durée sur la base actuelle : **~20 s** lors de la répétition du 19/12, dont 12 à 18 s
  de démarrage de R (vérifications renv au démarrage depuis lors désactivées dans
  `.Rprofile`) ; à rechronométrer sur la cible.
- `--keep N` ne supprime que les sauvegardes créées par le script au-delà de N ; les
  autres dossiers du répertoire ne sont jamais touchés. `--keep 0` désactive la rotation.
- La rotation n'est pas une copie hors site : répliquer `data/backups` vers une autre
  machine (RPO visé : 24 h avec une sauvegarde quotidienne).

**Planification.** Toutes les nuits, service arrêté pendant l'opération :

```bash
#!/usr/bin/env bash
set -euo pipefail
systemctl stop malaria-shiny
trap 'systemctl start malaria-shiny' EXIT
cd /opt/malaria_shiny
Rscript scripts/backup_duckdb.R backup --db /var/lib/malaria/malaria.duckdb \
    --out /var/backups/malaria --keep 14
```

**Restauration.** Exercice réel du 2026-12-19 sur une copie de la base : 13 tables,
6 910 lignes, 11 index retrouvés à l'identique.

1. Arrêter le service.
2. Écarter la base endommagée **et son `.wal`** :
   `mv data/malaria.duckdb data/malaria.duckdb.avant-restauration-$(date +%F)`
3. `Rscript scripts/backup_duckdb.R restore --backup <dossier> --to data/malaria.duckdb`
   (ajouter `--force` pour écraser ; le script refuse sinon et supprime lui-même un
   `.wal` résiduel, qui serait rejoué sur la base restaurée).
4. Relancer, se connecter, comparer les compteurs de la carte Santé (Admin) au manifeste.

Ne pas copier le fichier `.duckdb` à la main pendant que l'application tourne : un
journal `.wal` non rejoué rendrait la copie incohérente. Le fichier
`data/malaria.duckdb.bak_20260930_1033` est une telle copie brute, non vérifiée.

Une sauvegarde **à chaud** (bouton dans l'application) n'existe pas : elle nécessiterait
un export depuis le processus de l'application lui-même.

## 8. Mise à jour

1. Sauvegarde à froid (§7).
2. `git pull` sur la racine, puis `Rscript -e "renv::restore()"`.
3. Check R et batterie de tests (§3).
4. Relancer ; recette : connexion, import d'un jeu, tableau de bord, un rapport.

## 9. Comptes — à faire avant l'ouverture

**Bloquant.** La base actuelle ne contient que les 4 comptes de démonstration créés par
`seed_comptes_demo()` (`R/db_utils.R:1567`), avec leurs mots de passe par défaut. Or
l'application ne possède **aucune fonction** pour changer un mot de passe, désactiver
ou supprimer un compte (`R/db_utils.R` ne définit que `creer_utilisateur`,
`lister_utilisateurs`, `verifier_utilisateur_db`).

- Créer les comptes réels (Admin → « Nouvel Utilisateur »).
- Retirer les comptes de démonstration *hors application*, base fermée :
  `DELETE FROM utilisateurs WHERE identifiant IN ('admin','analyste','supervisor','viewer') ;`
  ou remplacer leur mot de passe par `hasher_mdp('<nouveau>')` dans la même requête.
- Invalider les jetons « Se souvenir de moi » de développement :
  `DELETE FROM sessions_tokens ;` (7 jetons actifs à la date de ce runbook).

Connexion protégée par verrouillage progressif (`verrouillages_connexion`,
`enregistrer_echec_connexion`). Les droits par rôle sont vérifiés côté serveur
(`verifier_droits`).

## 10. État réel des fichiers Docker

`Dockerfile` et `docker-compose.yml` (mars 2026) **ne peuvent pas construire en
l'état**. À corriger avant tout usage :

| Défaut | Où | Conséquence |
|---|---|---|
| `COPY app/ ./app/`, `COPY man/ ./man/` | `Dockerfile:38-39` | répertoires inexistants : construction arrêtée |
| Image R 4.3.0 | `Dockerfile:6` | le lock fige R 4.5.2 |
| `remotes::install_deps(dependencies = TRUE)` | `Dockerfile:43` | installe les dernières versions de CRAN et tous les `Suggests` (dont INLA, non-CRAN) : échec et builds non reproductibles |
| `DUCKDB_PATH` | `Dockerfile:56` | le code lit `MALARIA_DB_PATH` : la base ouverte n'est pas celle du volume |
| Démarrage par `malariaAISystem::run_app()` | `Dockerfile:65` | ne sert pas `www/` ni `gadm_cache/`, relatifs à `app.R` |
| `./python_api`, `./models`, `./nginx`, `./monitoring` | `docker-compose.yml:38-111` | répertoires inexistants ; Postgres, Redis, Prometheus, Grafana ne sont utilisés par aucun code |

Le chemin valide sans Docker : §3 et §4. Si la conteneurisation est retenue, partir
de `rocker/r-ver:4.5.2`, restaurer par `renv::restore()` **verrouillé**, copier
`app.R` + `R/` + `www/` + `gadm_cache/` + `DESCRIPTION` + `NAMESPACE`, poser
`MALARIA_DB_PATH`, lancer `shiny::runApp('app.R', …)`, et réduire compose à ce seul
service.

## 11. Checklist de mise en production

- [ ] R 4.5.2, `renv::restore()` propre, check R à 0 ERROR sur la révision déployée
- [ ] Batterie de tests au vert (voir état dans `docs/AUDIT_EXPERT.md`)
- [ ] `MALARIA_DB_PATH` absolu ; ni `MALARIA_ENABLE_DEMO` ni `MALARIA_DEMO_AUTOLOAD`
- [ ] Comptes réels créés ; comptes de démonstration retirés ou avec mot de passe changé ; `sessions_tokens` vidé
- [ ] Défauts D1 à D6 du test de bout en bout (`docs/AUDIT_EXPERT.md`, §11.4) corrigés ou explicitement acceptés
- [ ] Processus sous superviseur avec redémarrage automatique ; journal dans un fichier
- [ ] HTTPS obligatoire, `X-Forwarded-Proto` transmis, WebSockets et corps ≤ 110 Mo
- [ ] Sauvegarde nocturne planifiée, rotation réglée, copie hors site
- [ ] Restauration exercée une fois sur la cible, chronométrée
- [ ] Recette bout-en-bout sur des données réelles volumineuses, plusieurs utilisateurs simultanés
- [x] Pilote V2 retiré (code `R/v2/`, `app_v2.R`, `shiny_v2.css`, `tailwind_v2.css`) — seul le chargement Shiny principal est maintenu
