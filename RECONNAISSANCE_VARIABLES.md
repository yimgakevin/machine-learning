# 🎯 Reconnaissance Automatique des Variables de Terrain

## 📋 Vue d'ensemble

Le **Malaria AI Decision System** intègre un système de reconnaissance automatique des noms de variables utilisés sur le terrain par :

- ✅ **DHIS2** (District Health Information Software 2) - OMS
- ✅ **PNLP** (Programme National de Lutte contre le Paludisme) - Pays francophones
- ✅ **DHS/MIS** (Demographic and Health Surveys / Malaria Indicator Surveys)
- ✅ **Standards OMS** de surveillance du paludisme

---

## 🔍 Comment ça marche

### 1. Détection automatique

Quand vous importez un fichier, le système :

1. **Analyse les noms de colonnes** du fichier
2. **Compare** avec le dictionnaire de 100+ synonymes
3. **Normalise** automatiquement vers les noms standards
4. **Affiche** un rapport de reconnaissance

### 2. Exemple de reconnaissance

| Nom dans votre fichier | Nom standardisé | Source |
|------------------------|-----------------|--------|
| `confirmed_malaria_cases` | `cas_confirmes` | DHIS2 |
| `MAL - Confirmed malaria cases` | `cas_confirmes` | DHIS2 |
| `cas_confirmes_paludisme` | `cas_confirmes` | PNLP |
| `casconf` | `cas_confirmes` | Abréviation terrain |
| `conf_cases` | `cas_confirmes` | Abréviation anglaise |

---

## 📚 Standards reconnus

### DHIS2 (OMS)

Le DHIS2 utilise des conventions de nommage standardisées :

```
MAL - Confirmed malaria cases        → cas_confirmes
MAL - Suspected malaria cases tested → cas_testes
MAL - Malaria deaths                 → deces
MAL - RDT done                       → cas_testes_rdt
MAL - Microscopy done                → cas_testes_micro
MAL - Malaria admissions             → cas_hospitalises
```

### PNLP (Programme National de Lutte contre le Paludisme)

Variables utilisées dans les pays francophones :

```
cas_confirme, casconfirme, casconf        → cas_confirmes
cas_testes, cas_teste, nbre_test          → cas_testes
deces, deces_paludisme, deces_palu        → deces
cas_moins_5_ans, cas_m5, cas_u5           → cas_confirmes_u5
cas_femme_enceinte, cas_fe, cas_enceintes → cas_confirmes_fe
```

### DHS/MIS (Enquêtes démographiques)

Codes standards des enquêtes DHS/MIS :

#### Moustiquaires (Net)
```
hmlidx  → Numéro de désignation de la moustiquaire
hml3    → Moustiquaire observée par l'enquêteur
hml4    → Mois depuis l'obtention de la moustiquaire
hml5    → Moustiquaire imprégnée lors de l'achat
```

#### Traitement de la fièvre
```
h32a    → Fièvre/toux : hôpital public
h32b    → Fièvre/toux : centre de santé public
h32c    → Fièvre/toux : clinique publique
h32z    → Fièvre/toux : traitement médical
```

#### Médicaments antipaludiques
```
h37a    → SP/Fansidar pris pour la fièvre (TPI)
h37b    → Chloroquine prise pour la fièvre
h37c    → ACT pris pour la fièvre
```

#### Démographie
```
hc27    → Sexe
hc30    → Mois de naissance
hc31    → Année de naissance
```

---

## 🎨 Formats de noms reconnus

Le système reconnaît automatiquement les variations :

### 1. Variations de casse
```
CasConfirmes, CAS_CONFIRMES, cas_confirmes → cas_confirmes
```

### 2. Variations d'espaces
```
"cas confirmes", "cas_confirmes", "cas.confirmes" → cas_confirmes
```

### 3. Variations d'accents
```
"cas_confirmés", "cas_confirmes" → cas_confirmes
```

### 4. Préfixes et suffixes
```
"total_cas_confirmes", "nb_cas_confirmes", "n_cas_confirmes" → cas_confirmes
```

---

## 📊 Dictionnaire complet

### Variables géographiques
| Standard | Synonymes reconnus |
|----------|-------------------|
| `district_id` | district, districtid, code_district, dist_id, id_district, zone, zs, zone_sante |
| `district_nom` | district_name, nom_district, districtname, nom_dist |
| `region_nom` | region, region_name, nom_region, reg, code_region |
| `latitude` | lat, latitud, lat_gps, gps_lat, y_coord, ycoord |
| `longitude` | long, longitud, lon, lng, lon_gps, gps_lon, x_coord |

### Variables temporelles
| Standard | Synonymes reconnus |
|----------|-------------------|
| `date` | date_report, report_date, date_rapport, date_reporting, period, periode |
| `annee` | year, yr, an, year_report, annee_rapport |
| `mois` | month, mois_rapport, report_month |
| `semaine` | week, semaine, epi_week, semaine_epi, week_number |

### Variables épidémiologiques
| Standard | Synonymes reconnus |
|----------|-------------------|
| `cas_confirmes` | confirmed_malaria_cases, mal_confirmed_cases, malaria_confirmed, MAL - Confirmed malaria cases, cas_paludisme_confirmes, cas_confirme, casconf, conf_cases |
| `cas_confirmes_u5` | confirmed_malaria_u5, malaria_confirmed_under5, cas_confirmes_moins5, cas_moins_5_ans, cas_u5, u5_confirmed |
| `cas_confirmes_5plus` | confirmed_malaria_5plus, cas_confirmes_5_et_plus, cas_5_plus, cas_5plus, 5plus_confirmed |
| `cas_confirmes_fe` | confirmed_malaria_pw, malaria_confirmed_pregnant, cas_confirmes_femme_enceinte, cas_fe, pw_confirmed |
| `cas_testes` | tested_cases, cases_tested, malaria_tested, nombre_tests, nb_tests, suspected_cases_tested, MAL - Suspected malaria cases tested |
| `cas_testes_rdt` | rdt_tests, tests_rdt, rdt_done, tdr_realises, tests_tdr, MAL - RDT done |
| `cas_testes_micro` | microscopy_tests, tests_microscopie, micro_done, micro_realises, MAL - Microscopy done |
| `tpr` | test_positivity_rate, positivity_rate, taux_positivite, taux_de_positivite, spr, slide_positivity_rate |
| `deces` | deaths, malaria_deaths, deces_paludisme, deces_palu, mortalite_paludisme, MAL - Malaria deaths |
| `deces_u5` | deaths_u5, malaria_deaths_u5, deaths_under5, deces_moins5, deces_moins_5_ans |
| `deces_fe` | deaths_pw, malaria_deaths_pw, deaths_pregnant, deces_femmes_enceintes |
| `cas_hospitalises` | hospitalized_cases, admissions, malaria_admissions, cas_admis, admissions_paludisme, MAL - Malaria admissions |
| `guerisons` | recovered, cured, recoveries, gueris, cas_gueris |

### Variables démographiques
| Standard | Synonymes reconnus |
|----------|-------------------|
| `sexe` | sex, gender, genre, sex_code, hv27, hc27, m_f, mf |
| `age` | age_years, age_in_years, age_yrs, age_ans, patient_age, hc30, hc31 |
| `age_mois` | age_months, age_in_months, age_mth, age_en_mois |
| `age_groupe` | age_group, agegroup, groupe_age, age_category, categorie_age, age_cat, tranche_age |

### Variables d'intervention
| Standard | Synonymes reconnus |
|----------|-------------------|
| `mii` | itn, llin, moustiquaire, mosquito_net, bed_net, moustiquaire_impregnee, hmlidx, hml3, hml4 |
| `tpig` | iptp, ipt, tpi, intermittent_preventive_treatment, traitement_preventif_intermittent, sp_dose, fansidar_dose, h37a |

### Variables climatiques
| Standard | Synonymes reconnus |
|----------|-------------------|
| `precipitations_mm` | rainfall, precipitation, rain, pluie, precip_mm, rain_mm |
| `temperature_moy_c` | temperature, temp, temperature_avg, temperature_moyenne, temp_moy, temperature_mean, temp_c |
| `humidite_pct` | humidity, humidite, humidity_percent, humidite_pourcent, relative_humidity, humidite_relative, rh |
| `ndvi` | vegetation_index, indice_vegetation, normalized_difference_vegetation_index |

---

## 🚀 Utilisation

### Import automatique

1. Cliquez sur **"Choisir un fichier"**
2. Sélectionnez votre fichier CSV ou Excel
3. Cliquez sur **"Aperçu et analyse"**
4. Le système détecte automatiquement :
   - Le type de données
   - Les colonnes reconnues
   - Le taux de reconnaissance

### Exemple de rapport

```
✅ Fichier analysé
   1,250 lignes, 15 colonnes
   Type détecté: cas_paludisme
   12/15 colonnes reconnues (80%)

✅ Colonnes reconnues:
   - date → date
   - district_id → district_id  
   - Confirmed_cases → cas_confirmes
   - tested → cas_testes
   - Deaths → deces

⚠️ Colonnes inconnues:
   - notes
   - agent_saisie
   - validation_date
```

---

## 📝 Ajouter de nouveaux synonymes

Pour ajouter de nouveaux synonymes, modifiez le fichier `R/data_dictionary.R` :

```r
cas_confirmes = list(
  standard = "cas_confirmes",
  synonyms = c(
    # Ajoutez vos synonymes ici
    "votre_nom_terrain",
    "autre_nom_utilise"
  ),
  description = "...",
  source = "Votre source"
)
```

---

## 🎓 Références

- [DHIS2 Malaria Metadata](https://docs.dhis2.org/en/implement/health/malaria/malaria-hmis/design.html)
- [DHS Malaria Indicator Survey](https://www.dhsprogram.com/topics/malaria.cfm)
- [WHO Malaria Surveillance](https://www.who.int/malaria/areas/surveillance/en/)
- [PNLP Guidelines](https://www.who.int/malaria/publications/atoz/maf-guidelines/en/)

---

**Vos données terrain seront automatiquement reconnues et normalisées !** 🎉
