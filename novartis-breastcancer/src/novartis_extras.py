#!/usr/bin/env python3
# -*- coding: utf-8 -*-
"""novartis_extras.py — familles prior-art pour ml_maxsearch (compétition Novartis).

Leçons tirées des gagnants CIBMTR 2025 (métrique jumelle : C-index stratifié) et
des codebases publiques qui tournent déjà sur cette compétition :

1. two_stage_v2 — le PILIER des gagnants CIBMTR (1re/2e/3e/4e/5e/6e/9e places) :
   classifieur P(événement<tau) × régresseur du temps sur les ÉVÉNEMENTS SEULS,
   3 cibles au choix (log-temps, proba KM, hasard cumulé Nelson-Aalen), fusion
   p_event × (1 - cible) par loi de puissance. L'ancien two_stage régressait avec
   les censures tardives pondérées (w_cens) ; les gagnants régressent sur les
   événements seuls — cible plus propre, pas de poids arbitraire.
2. catboost_aft — SurvivalAft de CatBoost avec labels d'INTERVALLES (même biais
   inductif que xgb_aft mais implementation différente ; ameye/sanyaoluameye :
   0.6231 vs 0.60 pour Cox). Prédiction = temps attendu -> risque = -pred.
3. ridge_prior — Cox ridge "tiré" vers les directions de risque publiées de la
   littérature HR+/HER2- (hengck23/Sitraka_Forler : 0.590 -> 0.624 sous shift
   registre->essai, bat le Cox resamplé 50/50). Le prior n'est PAS un remplaçant
   du fitting : c'est une pénalité L2 SOFT vers les signes cliniques (pénalise
   |b_j - signe_j * s| au lieu de |b_j|), le data fitting garde le contrôle.
4. tabpfn_evt — TabPFN v2 en classifieur "progressé avant J365/J730" (le notebook
   public à 0.72 et ajuarez93 l'utilisent). OPTIONNEL : exige les poids du modèle
   (token ou Kaggle Model attaché) ; skip silencieux sinon (renvoie des scores
   constants -> la famille sera filtrée par nunique>1 au pire, ou absente).
5. lit_prior (v4) — score littérature ZÉRO-entraînement : somme des log-HR PUBLIÉS
   (RIBANNA/RIBECCA) sur les colonnes lit__* construites par le moteur. Aucun
   fitting : l'ancre la plus hors-domaine du pool (indépendante de l'OOF compétition,
   insensible au shift registre->essai). 'wmode'='sign' n'utilise que les DIRECTIONS
   publiées (±1), robuste si les magnitudes sont mal calibrées entre populations.

Chaque kind renvoie une liste de scores de RISQUE (plus grand = progression plus
précoce), même convention que ml_maxsearch.fit_predict.
"""
import numpy as np

# ---------------------------------------------------------------- prior clinique
# Signes publiés du risque de progression précoce dans le cancer du sein HR+/HER2-
# métastatique (grade élevé, charge métastatique, ECOG dégradé, rechute précoce...).
# Mappés sur les colonnes RÉELLES de la compétition, avec DOUBLE nomenclature :
# Xr (préfixe STATIC__) et panel compact Xc (noms bruts + agrégats ECOG__ECOG__*).
CLINICAL_PRIOR_EXACT = {
    'STAGEINIT': +1.0,          # AJCC initial plus élevé = risque haut
    'STAGEBSL': +1.0,           # AJCC baseline plus élevé = risque haut
    'STAGEINITDAY': -0.3,       # diagnostic initial plus ANCIEN (jour très négatif) = indolent
    'HISTGRAD': +1.0,           # grade histologique élevé = risque haut
    'META': +1.0,               # maladie métastatique baseline = risque haut
    'LOC': +0.3,                # maladie localement avancée = risque un peu haut
    'METALOC1': +0.2, 'METALOC2': +0.2,   # sites métastatiques atteints = charge
    'METALOC3': +0.2, 'METALOC4': +0.2,
    'METALOC5': +0.2, 'METALOC6': +0.2,
    'MENOSTAT': -0.3,           # post-ménopause (2) : signe ambigu, prior doux
    'THERAPY1': +0.3,           # fulvestrant (SERD) = population plus avancée
    'THERAPY4': +0.3,           # chimio baseline = maladie agressive
}
# agrégats ECOG : last/max élevés = dégradation ; half_delta > 0 = empire en cours
CLINICAL_PRIOR_ECOG_AGG = {'MAX': +1.0, 'LAST': +1.0, 'HALF_DELTA': +1.0, 'FIRST': +0.5}

def prior_for_column(col):
    u = str(col).upper()
    base = u.replace('STATIC__', '', 1) if u.startswith('STATIC__') else u
    if base in CLINICAL_PRIOR_EXACT:
        return CLINICAL_PRIOR_EXACT[base]
    if base.startswith('ECOG__'):
        agg = base.split('__')[-1]
        return CLINICAL_PRIOR_ECOG_AGG.get(agg, 0.0)
    return 0.0

def build_prior_vector(columns, scale=1.0):
    '''Vecteur prior aligné sur les colonnes ; 0 = pas d'opinion (pénalité standard).
    Matche Xr (STATIC__*) ET le panel compact Xc (noms bruts + ECOG__ECOG__agg).'''
    return np.array([prior_for_column(c) for c in columns]) * scale

# ---------------------------------------------------------------- 1. two_stage_v2
def two_stage_v2_predict(Xtr, Ttr, Etr, Xtes, seed, hp, xgb, lgb=None, stats=None):
    '''Two-stage CIBMTR v2 : classifieur × régresseur (événements seuls), 3 cibles.

    Cibles du régresseur (au choix via hp['tgt']) :
      'logt' : log1p(temps) sur les événements seuls — recette 2e place gunesevitan ;
      'km'   : -S_KM(t_i) sur les événements seuls — "Kaplan-Meier transformed" ;
      'na'   : hasard cumulé Nelson-Aalen H(t_i) sur les événements seuls — 3e cible
               de la 2e place, jamais testée dans le moteur jusqu'ici.
    HONNÊTE (revue 25/12) : sur les événements seuls, log1p(t), -S_KM(t) et H_NA(t) sont
    des transformations MONOTONES du même ordre temporel — elles changent la GÉOMÉTRIE
    de la perte squared-error (échelle / pondération implicite des événements), pas
    l'INFORMATION. La diversité réelle du two-stage vient du couple classifieur ×
    régresseur et des familles de modèles (que le pool a par ailleurs). Les 3 cibles
    restent un choix d'échelle utile à tuner, pas « trois sources indépendantes ».
    Fusion : risk = p_event^alpha * rang01(-temps) — rang par pli, pas z-score,
    exactement la recette des gagnants (rang = invariante d'échelle, robuste aux
    distributions différentes des cibles).
    '''
    import xgboost as xgb_
    tau = hp.get('tau', 730)
    # --- classifieur P(evenement < tau), censures AVANT tau exclues
    keep = ~((Ttr <= tau) & (Etr == 0))
    p = dict(objective='binary:logistic',          # OBLIGATOIRE : sans lui XGB fait une
             seed=seed, eta=hp.get('eta_cls', 0.03), max_depth=hp.get('max_depth', 2),  # regression constante (bug
             subsample=0.7, colsample_bytree=0.3, min_child_weight=10, reg_lambda=5.0,  # responsable de C=0 par pli)
             tree_method='hist')
    by = xgb_.train(p, xgb_.DMatrix(Xtr.values[keep],
                     label=((Ttr[keep] <= tau) & (Etr[keep] == 1)).astype(float)),
                    hp.get('rounds', 200))
    # --- régresseur sur les EVENEMENTS SEULS, cible au choix
    tgt = hp.get('tgt', 'logt')
    mfit = Etr == 1
    if tgt == 'logt':
        y_r = np.log1p(Ttr); y_r_fit = y_r[mfit]
    elif tgt == 'km':
        S = km_curve_(Ttr[mfit], Etr[mfit])       # KM sur les événements seuls = S(t)
        y_r_fit = -np.array([S(t) for t in Ttr[mfit]])
    else:  # 'na' : Nelson-Aalen
        H = nelson_aalen_(Ttr[mfit], Etr[mfit])
        y_r_fit = np.array([H(t) for t in Ttr[mfit]])
    pe = dict(objective='reg:squarederror',        # explicite : cible continue
              seed=seed, eta=hp.get('eta_reg', 0.03), max_depth=hp.get('max_depth', 2),
              subsample=0.7, colsample_bytree=0.3, min_child_weight=10,
              reg_lambda=5.0, tree_method='hist')
    be = xgb_.train(pe, xgb_.DMatrix(Xtr.values[mfit], label=y_r_fit), hp.get('rounds', 200))
    out = []
    for x in Xtes:
        pv = by.predict(xgb_.DMatrix(x.values))
        tv = be.predict(xgb_.DMatrix(x.values))
        pv = np.clip(pv, 1e-6, 1.0 - 1e-6)   # pv**alpha fractionnaire : pv<0 -> NaN (bug C=0/pli)
        # rang01 INVERSE du temps prédit : temps court = rang haut = risque haut
        r = stats.rankdata(-tv) / (len(tv) + 1.0)
        out.append(pv ** hp.get('alpha', 1.0) * r)
    return out

# petits utilitaires KM / NA locaux (sans dépendance au moteur)
def km_curve_(T, E):
    T = np.asarray(T, float); E = np.asarray(E, int)
    ut = np.unique(T); S = 1.0
    times, surv = [0.0], [1.0]
    for t in ut:
        d = ((T == t) & (E == 1)).sum(); n_ = (T >= t).sum()
        if d > 0: S *= 1 - d / n_
        times.append(t); surv.append(S)
    ts_, sv = np.array(times), np.array(surv)
    return lambda t: float(sv[np.searchsorted(ts_, t, side='right') - 1])

def nelson_aalen_(T, E):
    T = np.asarray(T, float); E = np.asarray(E, int)
    ut = np.unique(T[E == 1])
    H = 0.0; times, haz = [0.0], [0.0]
    for t in ut:
        d = ((T == t) & (E == 1)).sum(); n_ = (T >= t).sum()
        if n_ > 0: H += d / n_
        times.append(t); haz.append(H)
    ts_, hs = np.array(times), np.array(haz)
    return lambda t: float(hs[np.searchsorted(ts_, t, side='right') - 1])

# ---------------------------------------------------------------- 2. catboost_aft
def catboost_aft_predict(Xtr, Ttr, Etr, Xtes, seed, hp):
    '''CatBoost SurvivalAft, labels d'intervalles [t, t] événement / [t, +inf) censure.

    Prédiction = temps attendu (grand = progression LENTE) -> risque = -pred.
    Remplace avantageusement catboost_cox (même biais que xgb_cox, 0.60 chez ameye ;
    SurvivalAft 0.6231). NB : CatBoost accepte +inf en borne sup, l'avertissement
    "Got unsafe target value = inf" est bénin (géré en interne par la loss).
    '''
    from catboost import CatBoostRegressor
    import pandas as pd
    lo = np.asarray(Ttr, float)
    up = np.where(Etr == 1, Ttr, np.inf)
    m = CatBoostRegressor(loss_function='SurvivalAft',
                          depth=hp.get('depth', 4),
                          learning_rate=hp.get('learning_rate', 0.03),
                          iterations=hp.get('rounds', 350),
                          random_seed=seed, verbose=0, allow_writing_files=False,
                          l2_leaf_reg=hp.get('l2_leaf_reg', 10.0),
                          bootstrap_type='Bernoulli', subsample=hp.get('subsample', 0.7),
                          rsm=hp.get('rsm', 0.5))
    m.fit(Xtr.fillna(-9999).values, np.column_stack([lo, up]))
    return [-m.predict(x.fillna(-9999).values) for x in Xtes]

# ---------------------------------------------------------------- 3. ridge_prior
def ridge_prior_predict(Xtr, Ttr,Etr, Xtes, seed, hp, cox_fit_prior, d2_rank_gauss):
    '''Cox ridge "tiré" vers les signes cliniques publiés (prior L2 soft).

    Pénalité : l2 * ||b - prior||^2 au lieu de l2 * ||b||^2 — le fitting peut
    s'écarter du prior avec assez de signal, mais à n≈1146 avec 425 features le
    prior oriente les directions peu informatives. hengck23 : CV registre
    0.629->0.640 et surtout SOUS SHIFT (scorer les patientes qu'un essai
    refuserait) 0.590->0.624. C'est le modèle le plus "trial-friendly" du pool :
    il répond au problème ST1 exactement comme la littérature le documente.
    '''
    import pandas as pd
    # d2 etend la matrice avec les indicateurs isna : la liste ISNA est FIGEE sur le
    # train (sinon le test a ses propres isna -> colonnes desalignees : 798 vs 790,
    # bug de broadcast). Le prior est construit sur la matrice POST-d2, padded de
    # zeros sur les colonnes indicatrices.
    ISNA_ = [c for c in Xtr.columns if Xtr[c].isna().mean() > 0.02]   # FIGE train
    def _d2(Xdf):
        Zp = []
        for c in Xdf.columns:                     # colonnes dans l'ordre de Xtr
            v = Xdf[c].values
            from scipy import stats as _st
            rr = _st.rankdata(np.where(np.isnan(v), np.nanmedian(v), v), method='average') / (len(v) + 1.0)
            g_ = _st.norm.ppf(np.clip(rr, 1e-6, 1 - 1e-6)); g_[np.isnan(v)] = 0.0
            Zp.append(g_)
        Z = np.column_stack(Zp)
        I = Xdf.reindex(columns=ISNA_).notna().astype(float).values if ISNA_ else np.zeros((len(Xdf), 0))
        return np.column_stack([Z, I])
    d2_out = _d2(Xtr)
    Ztr_raw = d2_out
    n_base = len(Xtr.columns)
    prior_full = np.zeros(d2_out.shape[1])
    prior_full[:n_base] = build_prior_vector(Xtr.columns) * hp.get('mu_prior', 3.0)
    mu = Ztr_raw.mean(0); sd = Ztr_raw.std(0); sd[sd == 0] = 1
    Ztr = (Ztr_raw - mu) / sd
    prior = prior_full / sd              # le prior vit dans l'unite des Z standardises
    b = cox_fit_prior(Ztr, Ttr, Etr, l2=hp.get('l2', 1000.0), prior=prior)
    out = []
    for x in Xtes:
        Zte = (_d2(x) - mu) / sd
        out.append(Zte @ b)
    return out

# ---------------------------------------------------------------- 4. tabpfn_evt (optionnel)
def tabpfn_available():
    try:
        import tabpfn  # noqa
        from tabpfn import TabPFNClassifier  # noqa
        import os, glob as _g
        if os.environ.get('TABPFN_TOKEN') or os.environ.get('TABPFN_MODEL_PATH'):
            return True
        # Kaggle : Kaggle Model / dataset attache (poids) — on pose l'env var nous-memes,
        # sinon le moteur skip TabPFN meme avec le Model attache (l'env du kernel n'est
        # herite que si la cellule d'install a tourne AVANT le lancement du script).
        hits = sorted(_g.glob('/kaggle/input/*tabpfn*') + _g.glob('/kaggle/input/**/*tabpfn*', recursive=True))
        model_hits = [h for h in hits if not h.endswith('.whl')]
        if model_hits:
            os.environ.setdefault('TABPFN_MODEL_PATH', model_hits[0])
            return True
        return False
    except ImportError:
        return False

def tabpfn_evt_predict(Xtr, Ttr, Etr, Xtes, seed, hp):
    '''TabPFN v2 : classifieur "progressé avant tau" (J365 ou J730) sur panel COMPACT.

    Le notebook public à 0.72 public l'utilise avec TabPFN v2 en offline wheel
    (Apache 2.0) + Kaggle Model. Exige TABPFN_TOKEN (local) ou les poids attachés
    (Kaggle) ; sinon lève ici et la famille est skippée proprement.
    NOTE : Xtr/Xtes doivent être le panel COMPACT (Xc) — le routing est fait en amont
    par cv_oof/fit_members_on (moteur), PAS ici (revue 25/12 : le docstring disait
    "compact" mais le moteur passait Xr).
    '''
    from tabpfn import TabPFNClassifier
    tau = hp.get('tau', 730)
    keep = ~((Ttr <= tau) & (Etr == 0))
    y = ((Ttr[keep] <= tau) & (Etr[keep] == 1)).astype(int)
    m = TabPFNClassifier(n_estimators=2, ignore_pretraining_limits=True)
    m.fit(Xtr.values[keep], y)
    return [m.predict_proba(x.values)[:, 1] for x in Xtes]

# ---------------------------------------------------------------- 5. lit_prior (v4)
# Poids publiés RIBANNA/RIBECCA (mêmes valeurs que le moteur). Le moteur INJECTE les
# poids réellement chargés (factor_weights.csv attaché) dans LIT_W_ACTIVE au
# démarrage — repli ci-dessous si jamais le module est utilisé seul.
LIT_FALLBACK_EXTRAS = {'tfi_le_12m': 0.8066, 'grade_3_4': 0.368, 'age_over_65': -0.4429,
                       'pretreated_advanced': 0.8065, 'dfi_ge_5y': -0.4308,
                       'ecog_ge_1': 0.1739, 'premenopausal': 0.1393, 'bmi_minus_25': -0.0293}
LIT_W_ACTIVE = None      # renseigné par ml_maxsearch (source unique des poids)

def lit_prior_predict(Xtr, Ttr, Etr, Xtes, seed, hp):
    '''Score littérature ZÉRO-entraînement : somme pondérée des log-HR publiés sur
    les colonnes lit__* (construites par le moteur, mapping identique au notebook
    WIN cellule 32). hp['wmode']=='sign' n'utilise que les directions publiées.
    Aucun fitting — ancre hors-domaine pour le hill-climb : les poids prennent tout
    ou rien, jamais de fuite de l'OOF compétition vers le score.'''
    cols = [c for c in Xtr.columns if str(c).startswith('lit__')]
    if not cols:
        return [np.zeros(len(x)) for x in Xtes]
    W = LIT_W_ACTIVE or LIT_FALLBACK_EXTRAS
    w = np.array([float(W.get(str(c)[5:], 0.0)) for c in cols])   # 'lit__' = 5 caractères
    if hp.get('wmode', 'raw') == 'sign':
        w = np.sign(w)
    def _s(X):
        return np.asarray(X.reindex(columns=cols).fillna(0.0).values @ w, float)
    return [_s(x) for x in Xtes]
