# Archive documentaire — NutriAnalyse Pro

Ce dossier conserve les rapports de statut, audits, notes d'intégration et
guides historiques produits pendant la construction de l'application. Ce sont
des **instantanés datés**, pas de la documentation de référence : ils peuvent
décrire des fichiers supprimés, des packages retirés ou des décisions depuis
révisées.

La documentation maintenue reste à la racine de `nutrianalyse/` :

- [README.md](../../README.md) — guide de référence ;
- [ARCHITECTURE.md](../../ARCHITECTURE.md) — découpage et conventions ;
- [INSTRUCTIONS_LANCEMENT.md](../../INSTRUCTIONS_LANCEMENT.md) — lancement ;
- [SECURITY_GUIDE.md](../../SECURITY_GUIDE.md) et
  [SECURITY_CHECKLIST.md](../../SECURITY_CHECKLIST.md) — sécurité ;
- [ADVANCED_MODULES_README.md](../../ADVANCED_MODULES_README.md) — modules
  avancés ;
- [ZSCORE_EXPERT_GUIDE.md](../../ZSCORE_EXPERT_GUIDE.md) et
  [ZSCORE_USER_MANUAL.md](../../ZSCORE_USER_MANUAL.md) — z-scores OMS ;
- [API_SETUP_INSTRUCTIONS.md](../../API_SETUP_INSTRUCTIONS.md) — clé Gemini.

## Contenu archivé

| Document | Sujet |
|---|---|
| `AUDIT_EXPERT_23_MARS_2026.md` | Audit expert du 23 mars 2026 |
| `BUGFIX_REPORT.md` | Correctifs ponctuels |
| `CARTOGRAPHY_FINALIZATION_CHECKLIST.md` | Finalisation cartographique |
| `DOCUMENTATION_COMPLETE_NUTRIANALYSE_PRO_V2.md` | Documentation fonctionnelle v2 |
| `FINAL_STATUS.md` | Statut de fin de lot |
| `FINAL_SUMMARY_COMPLETION.md` | Synthèse de complétion |
| `FIX_RDIM_VARIABLE_TYPES.md` | Correction des types R-DIM |
| `IMPLEMENTATION_SUMMARY.md` | Journal d'implémentation |
| `INTÉGRATION_GADM_COMPLETE.md` | Intégration GADM (version complète) |
| `INTEGRATION_CARTO.md` | Intégration cartographique |
| `INTEGRATION_GADM_WORLDWIDE.md` | Cartographie GADM mondiale |
| `INTEGRATION_GUIDE.md` | Guide d'intégration générique |
| `INTEGRATION_NIVEAU3.md` | Intégration du niveau 3 (agents) |
| `LEARNING_PATH.md` | Parcours d'apprentissage personnel |
| `NIVEAU_3_AGENTS_AVANCES.md` | Conception des agents avancés |
| `QUALITY_ASSURANCE_CERTIFICATION.md` | Assurance qualité |
| `README_v2.md` | Documentation historique de la v2 initiale |
| `RESUME_EXECUTIF_NIVEAU3.md` | Résumé exécutif niveau 3 |
| `STATUS_REPORT_21_MARS_2026.md` | Rapport de statut du 21 mars 2026 |
| `VERIFICATION_NIVEAU3.md` | Vérification du niveau 3 |

## Documents retirés de l'arborescence

- `app_v2_no_plotly_advanced.R` et `test_app_simple.R` : anciens points d'entrée
  concurrents. Le seul point d'entrée supporté est désormais
  [`app.R`](../../app.R), qui source l'orchestrateur interne `app_v2_final.R`.
  Les copies locales sont conservées hors dépôt dans `_archive/`
  (`_archive/` est ignoré par Git) ; l'historique Git garde les versions
  précédentes.
