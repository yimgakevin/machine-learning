# 🚀 Guide de Lancement - Architecture Restructurée

## ✅ Vérification pré-lancement

Avant de lancer l'application, exécutez le script de validation:

```r
source("VALIDATION_ARCHITECTURE.R")
```

Vous devriez voir: **✓✓✓ VALIDATION RÉUSSIE ✓✓✓**

---

## 🎯 Lancer l'application

### Option 1: Via RStudio (recommandé)

```r
# Charger le package
library(malaria_shiny)

# Lancer l'application
run_app()
```

### Option 2: Via la console R

```r
setwd("C:/Users/Yimga kevin/Documents/malaria_shiny")
devtools::load_all()
run_app()
```

### Option 3: Sourcer directement

```r
setwd("C:/Users/Yimga kevin/Documents/malaria_shiny")
source("R/run_app.R")
run_app()
```

---

## 🔐 Identifiants de test

Après le démarrage, utilisez ces comptes de démonstration:

| Rôle | Identifiant | Mot de passe | Accès |
|------|-------------|--------------|-------|
| **Admin** | admin | admin123 | Tous les modules |
| **Analyste** | analyste | analyste123 | Tous sauf admin |
| **Observateur** | viewer | viewer123 | Dashboard, Tendances, Cartes |
| **Superviseur** | supervisor | supervisor123 | Dashboard, Stats, Alertes |

---

## 📋 Checklist post-lancement

Une fois l'app lancée, vérifiez que:

### 1. Interface de login
- [ ] Page de login s'affiche
- [ ] Message "Bienvenue à Malaria AI Decision System"
- [ ] Comptes de démonstration affichés

### 2. Authentification
- [ ] Connexion réussie avec admin/admin123
- [ ] Page de login masquée après connexion
- [ ] Dashboard s'affiche

### 3. Navigation
- [ ] Menu latéral visible
- [ ] Tous les onglets accessibles selon le rôle
- [ ] "Import multi-sources" visible sous "Données"

### 4. Module Import (critical)
- [ ] Cliquer sur "Données" → "Import multi-sources"
- [ ] Onglet "Fichier" accessible
- [ ] Onglet "KoBoToolbox" visible
- [ ] Onglet "ODK Central" visible
- [ ] Onglet "DHIS2" visible
- [ ] Onglet "REDCap" visible
- [ ] Onglet "Historique" visible

### 5. Autres modules
- [ ] Dashboard → Statistiques affichées
- [ ] Tendances → Graphiques affichés
- [ ] Cartographie → Cartes chargées
- [ ] Statistiques → Tableaux visibles

### 6. Sans erreurs
- [ ] Console R : pas d'erreurs rouges
- [ ] Console navigateur (F12): pas de "404 not found"
- [ ] Pas de message "Output 'xxx' n'existe pas"

---

## 🐛 Dépannage

### Problème: "Output 'xxx' n'existe pas"

**Cause:** Mismatch entre IDs d'UI et de serveur

**Solution:**
1. Vérifier que l'ID dans la UI correspond au serveur
2. Vérifier que le module est appelé dans le contexte `observe()` du module auth
3. Relancer le script de validation

### Problème: Module n'apparaît pas après login

**Cause:** Module n'est pas appelé dans mod_authentification.R

**Solution:**
1. Ouvrir `R/mod_authentification.R`
2. Chercher `shiny::observe({` environ ligne 250
3. Ajouter l'appel du module manquant:
   ```r
   mod_mon_module_server("mon_module", df = df, ...)
   ```

### Problème: Les données réactives ne se mettent pas à jour

**Cause:** `trigger_refresh` est créé dans `observe()` local

**Solution:**
1. Cela est intentionnel et correct
2. Les données se mettent à jour automatiquement lors de login/logout
3. Si besoin de rafraîchir manuellement, utiliser le callback `on_import`

### Problème: L'app est lente après login

**Cause:** Les modules se lancent tous en même temps

**Solution:**
1. C'est normal le premier chargement
2. L'app utilise du cache Shiny (`bindCache`), les requêtes suivantes seront plus rapides
3. Vérifier que la BD est fonctionnelle

---

## 📊 Tester le module Import spécifiquement

Après lancement réussi, testez le module import:

### 1. Import CSV
```
Données → Import multi-sources → Onglet "Fichier"
├── Cliquer "Choisir un fichier"
├── Sélectionner un CSV test
├── Cliquer "Analyser"
├── Vérifier "Aperçu", "Reconnaissance", "Mapping", "Validation"
└── Cliquer "Valider l'import"
```

### 2. Connection KoBoToolbox (optionnel)
```
Données → Import multi-sources → Onglet "KoBoToolbox"
├── Sélectionner serveur
├── Entrer token et Asset ID
└── Cliquer "Télécharger les données"
```

---

## 🛠️ Commandes utiles

### Rechargement du code
```r
devtools::load_all()
```

### Affichage des erreurs détaillées
```r
options(shiny.error = browser)  # Avant run_app()
```

### Monitoring en temps réel
```r
# Dans la console R, voir les logs:
tail(file = ".RData", n = 100)  # Logs récents
```

---

## 📞 Support

Si l'app ne démarre pas:

1. **Vérifiez les dépendances:**
   ```r
   renv::restore()  # Restaurer l'environnement
   ```

2. **Nettoyez les caches:**
   ```r
   # Supprimer la base DuckDB
   file.remove("data/malaria.duckdb")
   ```

3. **Consultez les logs:**
   - Vérifier la console R pour les messages d'erreur
   - Vérifier la console du navigateur (F12) pour les erreurs JS

4. **Vérifiez la structure:**
   ```r
   source("VALIDATION_ARCHITECTURE.R")
   ```

---

## 📝 Notes post-restructuration

- ✅ **app_server.R** est simplifié (50 lignes au lieu de 163)
- ✅ **mod_authentification.R** gère maintenant tous les modules enfants
- ✅ **IDs namespace** sont maintenant cohérents
- ✅ **Module import** s'affiche et fonctionne correctement
- ✅ **Performance** : les réactives sont créées au bon niveau

---

## 📚 Ressources

- **Architecture:** Voir `ARCHITECTURE_RESTRUCTUREE.md`
- **Validation:** Voir `VALIDATION_ARCHITECTURE.R`
- **Ancien code:** Voir git history si besoin de revenir en arrière

---

**Mise à jour:** 29 mars 2026  
**Version:** 2.0 (Lancement architecture restructurée)
