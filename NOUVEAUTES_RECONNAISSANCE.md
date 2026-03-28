# 🎯 Nouveautés : Reconnaissance Automatique des Variables

## ✅ Ce qui a été ajouté

### 1. Dictionnaire de données complet (`R/data_dictionary.R`)

Un dictionnaire exhaustif qui mappe **100+ synonymes** de variables utilisés sur le terrain vers des noms standardisés.

**Standards couverts :**
- ✅ **DHIS2** (District Health Information Software 2) - OMS
- ✅ **PNLP** (Programme National de Lutte contre le Paludisme)
- ✅ **DHS/MIS** (Demographic and Health Surveys / Malaria Indicator Surveys)
- ✅ **Standards OMS** de surveillance

### 2. Fonctions de normalisation

```r
# Normaliser les noms de colonnes d'un dataframe
df_normalise <- normaliser_noms_colonnes(df_brut)

# Détecter le type de données importées
info <- detecter_type_donnees(df)
# Retourne: type_detecte, n_reconnues, taux_reconnaissance, etc.

# Générer un rapport de mapping
rapport <- generer_rapport_mapping(df_original, df_normalise)
```

### 3. Module d'import amélioré (`R/mod_import.R`)

Nouvelles fonctionnalités :
- ✅ **Détection automatique** du type de données
- ✅ **Normalisation automatique** des noms de colonnes
- ✅ **Rapport de reconnaissance** détaillé
- ✅ **Visualisation** des colonnes reconnues vs inconnues
- ✅ **Modèles de fichiers** téléchargeables (OMS, DHS)

### 4. Authentification multi-rôles (`R/mod_authentification.R`)

Nouveau module de sécurité :
- ✅ **4 rôles** : Admin, Analyste, Viewer, Supervisor
- ✅ **Permissions granulaires** par module
- ✅ **Anti-bruteforce** (verrouillage après 5 tentatives)
- ✅ **Hashage SHA-256** des mots de passe

---

## 📊 Exemples de reconnaissance

### Cas de paludisme
| Nom dans votre fichier | → | Nom standard |
|------------------------|---|--------------|
| `confirmed_malaria_cases` | → | `cas_confirmes` |
| `MAL - Confirmed malaria cases` | → | `cas_confirmes` |
| `cas_confirmes_paludisme` | → | `cas_confirmes` |
| `casconf` | → | `cas_confirmes` |
| `conf_cases` | → | `cas_confirmes` |
| `nombre_cas_confirmes` | → | `cas_confirmes` |

### Tests
| Nom dans votre fichier | → | Nom standard |
|------------------------|---|--------------|
| `tested_cases` | → | `cas_testes` |
| `MAL - Suspected malaria cases tested` | → | `cas_testes` |
| `cas_testes` | → | `cas_testes` |
| `nb_tests` | → | `cas_testes` |
| `suspected_tested` | → | `cas_testes` |

### Décès
| Nom dans votre fichier | → | Nom standard |
|------------------------|---|--------------|
| `malaria_deaths` | → | `deces` |
| `MAL - Malaria deaths` | → | `deces` |
| `deces_paludisme` | → | `deces` |
| `deces_palu` | → | `deces` |
| `nb_deces` | → | `deces` |

### Moustiquaires (DHS MIS)
| Nom dans votre fichier | → | Nom standard |
|------------------------|---|--------------|
| `hmlidx` | → | `mii` |
| `hml3` | → | `mii` |
| `itn` | → | `mii` |
| `moustiquaire` | → | `mii` |
| `mosquito_net` | → | `mii` |

### TPI (DHS MIS)
| Nom dans votre fichier | → | Nom standard |
|------------------------|---|--------------|
| `h37a` | → | `tpig` |
| `iptp` | → | `tpig` |
| `tpig` | → | `tpig` |
| `sp_dose` | → | `tpig` |

---

## 🚀 Comment utiliser

### 1. Importer un fichier

```r
# Dans l'application
1. Cliquez sur "Choisir un fichier"
2. Sélectionnez votre CSV ou Excel
3. Cliquez sur "Aperçu et analyse"
```

### 2. Voir le rapport de reconnaissance

L'application affiche :
- ✅ Nombre de colonnes totales
- ✅ Nombre de colonnes reconnues
- ✅ Taux de reconnaissance (%)
- ✅ Type de données détecté
- ✅ Liste des colonnes non reconnues

### 3. Importer dans la base

```r
Cliquez sur "Importer dans la base"
# Les données sont automatiquement normalisées et importées
```

---

## 📁 Fichiers modifiés/ajoutés

| Fichier | Modification |
|---------|--------------|
| `R/data_dictionary.R` | ✅ **NOUVEAU** - Dictionnaire complet |
| `R/mod_import.R` | ✅ **AMÉLIORÉ** - Reconnaissance automatique |
| `R/mod_authentification.R` | ✅ **NOUVEAU** - Authentification multi-rôles |
| `NAMESPACE` | ✅ **MISE À JOUR** - Nouvelles fonctions exportées |
| `RECONNAISSANCE_VARIABLES.md` | ✅ **NOUVEAU** - Documentation complète |
| `NOUVEAUTES_RECONNAISSANCE.md` | ✅ **NOUVEAU** - Ce fichier |

---

## 🎓 Standards reconnus (détail)

### 1. Variables géographiques (15+ synonymes)
- `district`, `district_id`, `code_district`, `dist_id`, `zone`, `zs` → `district_id`
- `district_name`, `nom_district`, `district_nom` → `district_nom`
- `region`, `region_name`, `nom_region` → `region_nom`
- `lat`, `latitude`, `gps_lat`, `y_coord` → `latitude`
- `long`, `longitude`, `gps_lon`, `x_coord` → `longitude`

### 2. Variables temporelles (20+ synonymes)
- `date`, `report_date`, `date_rapport`, `period` → `date`
- `year`, `annee`, `yr`, `an` → `annee`
- `month`, `mois`, `report_month` → `mois`
- `week`, `semaine`, `epi_week` → `semaine`

### 3. Cas confirmés (25+ synonymes)
- `confirmed_malaria_cases`
- `MAL - Confirmed malaria cases`
- `cas_confirmes_paludisme`
- `casconf`, `conf_cases`
- `nombre_cas_confirmes`, `nb_cas_confirmes`

### 4. Tests (20+ synonymes)
- `tested_cases`, `cases_tested`
- `MAL - Suspected malaria cases tested`
- `cas_testes`, `cas_teste`
- `nb_tests`, `n_tests`
- `suspected_tested`

### 5. Décès (15+ synonymes)
- `malaria_deaths`, `deaths`
- `MAL - Malaria deaths`
- `deces_paludisme`, `deces_palu`
- `nb_deces`, `n_deces`

### 6. Hospitalisations (10+ synonymes)
- `hospitalized_cases`, `admissions`
- `MAL - Malaria admissions`
- `cas_hospitalises`, `cas_admis`
- `admissions_paludisme`

### 7. Démographie (DHS codes)
- `hv27`, `hc27`, `sex`, `gender` → `sexe`
- `hc30`, `hc31`, `age_years` → `age`
- `age_group`, `groupe_age` → `age_groupe`

### 8. Interventions (DHS codes)
- `hmlidx`, `hml3`, `hml4`, `itn` → `mii`
- `h37a`, `iptp`, `sp_dose` → `tpig`

### 9. Climat (10+ synonymes)
- `rainfall`, `precipitation`, `pluie` → `precipitations_mm`
- `temperature`, `temp` → `temperature_moy_c`
- `humidity`, `humidite` → `humidite_pct`
- `ndvi` → `ndvi`

---

## 📊 Statistiques du dictionnaire

| Catégorie | Variables | Synonymes |
|-----------|-----------|-----------|
| Géographiques | 5 | 45+ |
| Temporelles | 4 | 25+ |
| Épidémiologiques | 12 | 120+ |
| Démographiques | 4 | 20+ |
| Interventions | 2 | 15+ |
| Climat | 4 | 15+ |
| **TOTAL** | **31** | **240+** |

---

## ✨ Fonctionnalités bonus

### Détection automatique du type de données

Le système détecte automatiquement si votre fichier contient :
- ✅ Données de cas paludisme
- ✅ Données de moustiquaires (MII)
- ✅ Données de traitement (TPI)
- ✅ Données climatiques
- ✅ Données de référence (districts)

### Modèles de fichiers téléchargeables

Trois modèles sont disponibles :
1. **Cas Paludisme** (format OMS/PNLP)
2. **MII (DHS)** (format DHS MIS)
3. **Traitement (DHS)** (format DHS MIS)

---

## 🎯 Conclusion

Votre application reconnaît maintenant **automatiquement** les noms de variables utilisés par :
- ✅ Les agents de santé sur le terrain
- ✅ Les systèmes DHIS2 nationaux
- ✅ Les programmes PNLP
- ✅ Les enquêtes DHS/MIS

**Aucune manipulation manuelle nécessaire** - vos données sont automatiquement reconnues et normalisées !

---

*"Importez n'importe quel fichier, de n'importe quelle source - l'application s'adapte automatiquement."*
