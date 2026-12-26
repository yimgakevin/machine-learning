#!/usr/bin/env python3
# -*- coding: utf-8 -*-
"""ml_maxsearch.py — moteur de recherche long-run pour la compétition Novartis.

Exécutable par l'utilisateur, localement ou sur Kaggle, pendant des sessions
répétées (heures -> semaines). REPRISE AUTOMATIQUE : chaque trial Optuna et
chaque OOF est caché sur disque (SQLite + npz, adressé par contenu) ; relancer
la même commande reprend là où le run s'était arrêté et ajoute du budget.

Ce qui est cherché (recettes des gagnants CIBMTR 2025 + revue indépendante du
code, voir README_maxsearch.md) :
  1. TPE/Optuna par famille (10 familles : xgb cox/aft, lgb ranker, catboost
     cox, ipcw, dhazard, ridge/lasso cox, pseudo-observations, two_stage CIBMTR),
     puis RECONFIRMATION anti-winner's-curse : top-K par famille ré-estimé en
     repeats-final répétitions, règle 1-SE intra-famille, config la plus sobre.
  2. Fusion deux-cibles AUTHENTIQUE du 1er place CIBMTR :
     res = (1 - y^a) * x^b + y   (x = rang de précocité de l'ensemble,
     y = P(événement<tau) pondéré IPCW), tunée sur les OOF en cache.
  3. Hill-climbing Caruana (AVEC remplacement, BOOTSTRAP des plis) + stacking
     non-négatif (Wey) + moyennes ; membres z-scorés (même échelle).
  4. Sélection HONNÊTE : 1-SE Nadeau-Bengio vs baseline cox+aft du notebook ;
     à égalité le plus simple gagne, rien ne remplace la baseline sans preuve.
  5. Fit final multi-seed des membres UTILES seulement + double soumission
     (hedge 50/50 ST1 + variante ST1-safe pure), audit direction + déciles.
  6. --hours borne TOUS les stages (coupe propre, état sauvé, reprise).

Le masquage §11 (colonnes toujours absentes en ST1) est FIGÉ sur une règle de
noms (QRSINTERV/PRINTERV) INDÉPENDANTE du test : la matrice et les clés de
cache survivent au rerun (test mock remplacé par ~920 patientes).

Usage :
    python ml_maxsearch.py --quick                       # smoke test (~10 min)
    python ml_maxsearch.py --trials 150 --hours 10       # une session de recherche
    python ml_maxsearch.py --stage ensemble              # rafine l'ensemble
    python ml_maxsearch.py --stage final                 # fige et soumet
    python ml_maxsearch.py --stage all --trials 300 --hours 200
Kaggle : voir README_maxsearch.md (reprise multi-sessions via dataset d'output ;
au rerun ne JAMAIS lancer --stage all — voir README).
"""
import os, sys, glob, json, time, math, hashlib, argparse, warnings
warnings.filterwarnings('ignore')
import numpy as np
import pandas as pd
from scipy import stats
from scipy.optimize import minimize
import xgboost as xgb
import lightgbm as lgb
import optuna
from optuna.samplers import TPESampler
optuna.logging.set_verbosity(optuna.logging.WARNING)

# ---------------------------------------------------------------- CLI
ap = argparse.ArgumentParser()
ap.add_argument('--stage', default='all', choices=['all', 'search', 'fuse', 'ensemble', 'final', 'report'])
ap.add_argument('--trials', type=int, default=60, help='trials Optuna PAR FAMILLE (search)')
ap.add_argument('--hours', type=float, default=8.0, help='budget temps GLOBAL, tous stages (0 = illimité)')
ap.add_argument('--topk-confirm', type=int, default=5, help='top-K par famille reconfirmé en repeats-final (1-SE intra-famille)')
ap.add_argument('--repeats-search', type=int, default=2, help='repetitions de CV pendant la recherche')
ap.add_argument('--repeats-final', type=int, default=4, help='repetitions pour la confirmation/ensemble/final')
ap.add_argument('--seeds-final', type=int, default=20, help='seeds du fit final par membre')
ap.add_argument('--fusion-trials', type=int, default=400, help='trials Optuna de la fusion 2-cibles (OOF cache, tres rapide)')
ap.add_argument('--cache', default=None, help='repertoire cache/reprise (defaut ./mx_cache ou $MX_CACHE)')
ap.add_argument('--seed-cache', default=None, help='cache lecture-seule a copier au demarrage (reprise Kaggle)')
ap.add_argument('--quick', action='store_true', help='smoke test : tout petit budget')
ap.add_argument('--force', action='store_true', help='refait les stages done (purge aussi les studies Optuna correspondantes)')
A = ap.parse_args()
if A.quick:
    A.trials, A.hours, A.repeats_search, A.repeats_final = 2, 0.5, 1, 2
    A.topk_confirm, A.fusion_trials, A.seeds_final = 2, 30, 2

T0 = time.time()
def LOG(*a):
    print(f'[{time.strftime("%H:%M:%S")}|{time.time()-T0:7.0f}s]', *a, flush=True)

def out_of_time():
    return bool(A.hours) and (time.time() - T0) / 3600 > A.hours

# ---------------------------------------------------------------- chemins donnees
def find_data_root():
    cand = []
    env = os.environ.get('NOVARTIS_DATA')
    if env: cand.append(env)
    cand += ['/kaggle/input/competitions/novartis-breastcancer', './work/real']
    for base in glob.glob('/kaggle/input/*'):
        cand.append(base)
        cand += glob.glob(os.path.join(base, '*'))
    hits = [c for c in cand if c and os.path.isfile(os.path.join(c, 'train.csv'))
            and os.path.isfile(os.path.join(c, 'test.csv'))]
    if not hits:
        hits = [os.path.dirname(h) for h in glob.glob('/kaggle/input/**/train.csv', recursive=True)
                if os.path.isfile(os.path.join(os.path.dirname(h), 'test.csv'))]
    if not hits:
        raise FileNotFoundError('train.csv/test.csv introuvables (NOVARTIS_DATA ou /kaggle/input)')
    hits.sort(key=lambda c: -(os.path.isfile(os.path.join(c, 'sample_submission.csv'))
                              + os.path.isdir(os.path.join(c, 'train')) + os.path.isdir(os.path.join(c, 'test'))))
    return hits[0]

ROOT = find_data_root()
TRAIN_DIR, TEST_DIR = os.path.join(ROOT, 'train'), os.path.join(ROOT, 'test')
TRAIN_CSV, TEST_CSV = os.path.join(ROOT, 'train.csv'), os.path.join(ROOT, 'test.csv')
SAMPLE_SUB = os.path.join(ROOT, 'sample_submission.csv')
OUT_DIR = '/kaggle/working' if os.path.isdir('/kaggle/working') else './out'
CACHE = A.cache or os.environ.get('MX_CACHE') or os.path.join(OUT_DIR, 'mx_cache')
SEED_CACHE = A.seed_cache or os.environ.get('MX_SEED_CACHE')
os.makedirs(CACHE, exist_ok=True)
os.makedirs(OUT_DIR, exist_ok=True)
if SEED_CACHE and os.path.isdir(SEED_CACHE) and SEED_CACHE != CACHE:
    ncopy = 0
    for f in glob.glob(os.path.join(SEED_CACHE, '*')):
        dst = os.path.join(CACHE, os.path.basename(f))
        if not os.path.exists(dst):
            os.replace(f, dst) if os.path.dirname(f) == os.path.dirname(CACHE) else __import__('shutil').copy2(f, dst)
            ncopy += 1
    LOG(f'cache de reprise : {ncopy} fichiers copies de {SEED_CACHE} vers {CACHE}')

ID, EVT, TIME, DOM = 'USUBJID', 'PROGRESS', 'PROGRESSDAY', 'STUDYTYPE'
LANDMARK, SEED, N_SPLITS = 99, 42, 5
CODE_VER = 'v4'        # v4 : facteurs littérature lit__* (FEAT_VER change aussi) + famille lit_prior
PROTO_SUFFIX = ('__N_ROWS', '__N_EARLY', '__N_LATE', '__FIRSTDAY', '__LASTDAY', '__SPAN')
STATE_F = os.path.join(CACHE, 'state.json')

def load_state():
    return json.load(open(STATE_F)) if os.path.exists(STATE_F) else {'done': {}}
def save_state(st):
    json.dump(st, open(STATE_F, 'w'), indent=1)

# ---------------------------------------------------------------- outils (identiques au notebook)
def c_index(T, E, risk):
    '''C-index de Harrell officiel (identique lifelines concordance_index(T, -pred, E)).'''
    T = np.asarray(T, float); E = np.asarray(E, int); r = np.asarray(risk, float)
    tlt = T[:, None] < T[None, :]
    teq = (T[:, None] == T[None, :]) & (E[:, None] == 1) & (E[None, :] == 0)
    comp = (tlt | teq) & (E[:, None] == 1)
    conc = (r[:, None] > r[None, :]) * 1.0 + 0.5 * (r[:, None] == r[None, :])
    return float((conc * comp).sum() / comp.sum())

def nb_se(diffs, n_train, n_test):
    diffs = np.asarray(diffs, float); J = len(diffs)
    return float(np.sqrt((1.0 / J + n_test / n_train) * diffs.var(ddof=1)))

def zs(v):
    v = np.asarray(v, float); return (v - v.mean()) / (v.std() + 1e-12)

def km_curve(T, E):
    T = np.asarray(T, float); E = np.asarray(E, int)
    ut = np.unique(T); S = 1.0; times, surv = [0.0], [1.0]
    for t in ut:
        d = ((T == t) & (E == 1)).sum(); n_ = (T >= t).sum()
        if d > 0: S *= 1 - d / n_
        times.append(t); surv.append(S)
    return np.array(times), np.array(surv)

def make_splits(T, E, n_rep, n_spl=N_SPLITS, seed=SEED):
    strat = E * 3 + pd.qcut(pd.Series(T).rank(method='first'), 3, labels=False, duplicates='drop').values
    from sklearn.model_selection import StratifiedKFold
    return [list(StratifiedKFold(n_spl, shuffle=True, random_state=seed + r).split(np.zeros(len(T)), strat))
            for r in range(n_rep)]

def cox_fit(Z, T_, E_, l2=1e-2, prior=None):
    '''Cox-L2 ; si prior fourni (vecteur non nul), penalise ||b - prior||^2 au lieu de
    ||b||^2 : le fitting peut s'ecarter des signes cliniques avec assez de signal
    (prior L2 SOFT, hengck23 : ridge tire vers les signes publies, 0.590->0.624
    sous shift registre->essai).'''
    p0 = prior if prior is not None else np.zeros(Z.shape[1])
    o = np.argsort(T_, kind='stable'); Z, T_, E_ = Z[o], T_[o], E_[o]
    first = np.searchsorted(T_, T_, side='left')
    rcs = lambda a: np.cumsum(a[::-1], axis=0)[::-1]
    def nll(b):
        eta = Z @ b; m = eta.max(); w = np.exp(eta - m); S0 = rcs(w)[first]; S1 = rcs(w[:, None] * Z)[first]
        d = b - p0
        ll = (E_ * (eta - m - np.log(S0))).sum(); g = -(E_[:, None] * (Z - S1 / S0[:, None])).sum(0) + 2 * l2 * d
        return -ll + l2 * d @ d, g
    return minimize(nll, np.zeros(Z.shape[1]), jac=True, method='L-BFGS-B').x

# ---------------------------------------------------------------- construction des features (identique au notebook)
def read_tables(folder):
    tabs = {}
    for f in sorted(glob.glob(os.path.join(folder, '**', '*.csv'), recursive=True)):
        tabs[os.path.splitext(os.path.basename(f))[0].upper()] = pd.read_csv(f, low_memory=False)
    return tabs

def find_day_col(df):
    c = [c for c in df.columns if c.upper().endswith('DAY') and c != ID
         and pd.api.types.is_numeric_dtype(df[c])]
    return c[0] if c else None

tr_static = pd.read_csv(TRAIN_CSV, low_memory=False); te_static = pd.read_csv(TEST_CSV, low_memory=False)
tr_tabs, te_tabs = read_tables(TRAIN_DIR), read_tables(TEST_DIR)

def build_cat_maps(frames):
    maps = {}
    for key, dfs in frames.items():
        cols = set().union(*[set(d.columns) for d in dfs])
        for c in cols:
            vals = pd.concat([d[c] for d in dfs if c in d.columns]).dropna()
            if not pd.api.types.is_numeric_dtype(vals):
                maps[(key, c)] = {v: i for i, v in enumerate(sorted(vals.astype(str).unique()))}
    return maps
frames = {'STATIC': [tr_static]}
frames.update({k: [tr_tabs[k]] for k in tr_tabs})
CAT_MAPS = build_cat_maps(frames)

def schema_of(name, df, max_num=60, max_cat=15):
    dc = find_day_col(df)
    if dc is not None: df = df[df[dc] <= LANDMARK]
    day_like = [c for c in df.columns if c.upper().endswith('DAY')]
    num = [c for c in df.columns if c != ID and c not in day_like and pd.api.types.is_numeric_dtype(df[c])]
    num = sorted(num, key=lambda c: df[c].notna().mean(), reverse=True)[:max_num]
    cat = [c for c in df.columns if c != ID and c not in day_like and c not in num
           and (name, c) in CAT_MAPS and df[c].nunique() <= 30][:max_cat]
    return num, cat
SCHEMA = {k: schema_of(k, v) for k, v in tr_tabs.items()}

def static_features(df):
    X = df.set_index(ID).drop(columns=[c for c in [EVT, TIME, DOM] if c in df.columns])
    X = X.drop(columns=[c for c in X.columns if 'PROGRESS' in c.upper()])
    for c in X.columns:
        if ('STATIC', c) in CAT_MAPS: X[c] = X[c].astype(str).where(X[c].notna()).map(CAT_MAPS[('STATIC', c)])
    X.columns = [f'STATIC__{c}' for c in X.columns]
    return X.apply(pd.to_numeric, errors='coerce')

def agg_table(name, df, max_num=60, max_cat=15):
    if ID not in df.columns or len(df) == 0: return pd.DataFrame()
    df = df.copy(); dc = find_day_col(df)
    if dc is not None: df = df[df[dc] <= LANDMARK].sort_values([ID, dc])
    num, cat = SCHEMA.get(name, schema_of(name, df))
    num = [c for c in num if c in df.columns]; cat = [c for c in cat if c in df.columns]
    out = [df.groupby(ID).size().rename(f'{name}__N_ROWS')]
    if num:
        g = df.groupby(ID)[num].agg(['first', 'last', 'mean', 'std', 'min', 'max'])
        g.columns = [f'{name}__{a}__{b}' for a, b in g.columns]; out.append(g)
        if dc is not None:
            early = df[df[dc] < 50].groupby(ID)[num].mean(); late = df[df[dc] >= 50].groupby(ID)[num].mean()
            d = late.sub(early, fill_value=np.nan).reindex(columns=num); d.columns = [f'{name}__{c}__half_delta' for c in num]
            out.append(d)
    for c in cat:
        code_ = df[c].astype(str).where(df[c].notna()).map(CAT_MAPS[(name, c)])
        tmp = pd.DataFrame({ID: df[ID].values, 'v': code_.values})
        out.append(tmp.groupby(ID)['v'].last().rename(f'{name}__{c}__lastcode'))
        out.append(tmp.groupby(ID)['v'].nunique().rename(f'{name}__{c}__nuniq'))
    return pd.concat(out, axis=1)

def fe_table(name, df, max_slope=20):
    if ID not in df.columns or len(df) == 0: return pd.DataFrame()
    df = df.copy(); dc = find_day_col(df)
    if dc is None: return pd.DataFrame()
    df = df[df[dc] <= LANDMARK]
    if len(df) == 0: return pd.DataFrame()
    num, _ = SCHEMA.get(name, (None, None))
    if num is None:
        day_like = [c for c in df.columns if c.upper().endswith('DAY')]
        num = [c for c in df.columns if c != ID and c not in day_like and pd.api.types.is_numeric_dtype(df[c])]
        num = sorted(num, key=lambda c: df[c].notna().mean(), reverse=True)[:max_slope]
    num = [c for c in num if c in df.columns][:max_slope]
    out = []
    for c in num:
        s = df[[ID, dc, c]].dropna(subset=[c])
        if len(s) < 2: continue
        s = s.assign(_dv=s[dc] * s[c], _dd=s[dc] ** 2)
        g = s.groupby(ID)
        cnt = g.size(); sd = g[dc].sum(); sv = g[c].sum()
        sdv = g['_dv'].sum(); sdd = g['_dd'].sum()
        denom = cnt * sdd - sd ** 2
        slope = (cnt * sdv - sd * sv) / denom
        slope[(denom <= 1e-9) | (cnt < 2)] = np.nan
        out.append(slope.rename(f'{name}__{c}__slope'))
    g = df.groupby(ID)[dc]
    out += [g.min().rename(f'{name}__FIRSTDAY'), g.max().rename(f'{name}__LASTDAY'),
            (g.max() - g.min()).rename(f'{name}__SPAN')]
    out += [df[df[dc] < 50].groupby(ID).size().rename(f'{name}__N_EARLY'),
            df[df[dc] >= 50].groupby(ID).size().rename(f'{name}__N_LATE')]
    return pd.concat(out, axis=1)

def build_X(static_df, tabs, fe=True):
    ids = static_df[ID].tolist()
    parts = [static_features(static_df)] + [agg_table(k, v) for k, v in tabs.items()]
    if fe: parts += [fe_table(k, v) for k, v in tabs.items()]
    X = pd.concat([p for p in parts if len(p) and p.shape[1]], axis=1).reindex(ids)
    for c in [c for c in X.columns if c.endswith(('__N_ROWS', '__N_EARLY', '__N_LATE'))]:
        X[c] = X[c].fillna(0)
    return X.astype(float)

# ---------------------------------------------------------------- facteurs littérature (v4)
# LE levier des données externes RIBANNA/RIBECCA, jusqu'ici réservé au notebook WIN
# (cellule 32) : 8 facteurs de risque PUBLIÉS (log-HR), mappés sur les colonnes
# réelles de la compétition — ZÉRO ajustement sur la compétition. Ils entrent dans
# la matrice comme colonnes lit__* -> FEAT_VER change -> nouvelle branche de cache
# (propre, cf. même mécanique que le masquage §11 revu du 25/12).
LIT_KNOWN = '/kaggle/input/datasets/dariushafshar/ribociclib-pfs-evidence-87-published-estimates/factor_weights.csv'
LIT_FALLBACK = {'tfi_le_12m': 0.8066, 'grade_3_4': 0.368, 'age_over_65': -0.4429,
                'pretreated_advanced': 0.8065, 'dfi_ge_5y': -0.4308, 'ecog_ge_1': 0.1739,
                'premenopausal': 0.1393, 'bmi_minus_25': -0.0293}   # = factor_weights.csv

def lit_weights():
    '''Poids littérature : factor_weights.csv attaché (chemin exact Kaggle, puis scan
    récursif /kaggle/input, puis NOVARTIS_EXT local) ; repli embarqué sinon (mêmes
    valeurs publiées — le CSV n'apporte que la traçabilité PMID/DOI).'''
    cands = [LIT_KNOWN] + sorted(glob.glob('/kaggle/input/**/factor_weights.csv', recursive=True))
    cands += [os.path.join(r, 'factor_weights.csv') for r in
              os.environ.get('NOVARTIS_EXT', '').split(os.pathsep) if r]
    for f in cands:
        try:
            if not (f and os.path.isfile(f)): continue
            fw = pd.read_csv(f)
            if {'factor', 'weight_log_hr'} <= set(fw.columns):
                W = dict(LIT_FALLBACK)
                W.update({str(r.factor): float(r.weight_log_hr) for r in fw.itertuples()})
                LOG(f'littérature : poids depuis {f} ({len(fw)} facteurs)')
                return W
        except Exception:
            continue
    LOG('littérature : factor_weights.csv absent -> repli embarqué (mêmes log-HR publiés)')
    return dict(LIT_FALLBACK)

def lit_factor_frame(static_df, tabs):
    '''8 facteurs publiés -> colonnes lit__* (index USUBJID). Mapping IDENTIQUE à la
    cellule « Données externes » du notebook WIN ; facteur non constructible = 0
    (neutre). Zéro entraînement, zéro fuite : tout vient de la littérature.'''
    s = static_df.set_index(ID); idx = s.index
    num = lambda v: pd.to_numeric(v, errors='coerce')
    def gc(*names):
        for nm in names:
            if nm in s.columns: return s[nm]
        return None
    recurrent = ((num(gc('STAGEINIT')).fillna(8) < 8) if gc('STAGEINIT') is not None
                 else pd.Series(False, index=idx))   # stade initial < IV = récidive
    X = pd.DataFrame(index=idx)
    g_ = gc('HISTGRAD')
    X['lit__grade_3_4'] = num(g_).isin([3, 4]).astype(float) if g_ is not None else 0.0
    a = gc('AGEGROUP')
    X['lit__age_over_65'] = (num(a).map({1: 0., 2: 0., 3: .5, 4: 1., 5: 1.}).fillna(.5)
                             if a is not None else 0.0)
    # premenopausal : MENOSTAT==1 OU THERAPY5==1 — chaque colonne est INDÉPENDAMMENT
    # optionnelle (THERAPY5 peut n'exister qu'au test) : ne jamais appeler .fillna()
    # sur un None == 1 (booléen nu) — bug attrapé par le test unitaire v4.
    _mp = [((num(c) == 1)).fillna(False) for c in (gc('MENOSTAT'), gc('THERAPY5'))
           if c is not None]
    if _mp:
        _pre = _mp[0]
        for _p in _mp[1:]:
            _pre = _pre | _p
        X['lit__premenopausal'] = _pre.astype(float)
    else:
        X['lit__premenopausal'] = 0.0
    d = gc('STAGEINITDAY')
    X['lit__dfi_ge_5y'] = ((recurrent & (num(d) <= -1826)).fillna(False).astype(float)
                           if d is not None else 0.0)
    X['lit__pretreated_advanced'] = 0.0; X['lit__tfi_le_12m'] = 0.0
    med = tabs.get('PRIORMED')
    if med is not None and ID in med.columns:
        ps, pe = med.get('PTMEDSET'), med.get('PTMEDENDDAY')
        if ps is not None:
            pretx = med.loc[pd.to_numeric(med[ps.name], errors='coerce') == 3, ID].unique()
            X['lit__pretreated_advanced'] = pd.Series(idx.isin(pretx), index=idx).astype(float)
        if ps is not None and pe is not None and d is not None:
            adj = med[pd.to_numeric(med[ps.name], errors='coerce').isin([1, 2])
                      & pd.to_numeric(med[pe.name], errors='coerce').notna()]
            if len(adj):
                last_end = adj.groupby(ID)[pe.name].max().reindex(idx)
                X['lit__tfi_le_12m'] = (recurrent & last_end.between(-365, 0)).fillna(False).astype(float)
    e = tabs.get('ECOG')
    if e is not None and ID in e.columns and 'ECOG' in e.columns and 'ECOGDAY' in e.columns:
        k = (e.assign(_k=e['ECOGDAY'].abs()).sort_values([ID, '_k'])
              .drop_duplicates(ID).set_index(ID)['ECOG'])
        X['lit__ecog_ge_1'] = (pd.to_numeric(k.reindex(idx)) >= 1).fillna(False).astype(float)
    else:
        X['lit__ecog_ge_1'] = 0.0
    v = tabs.get('VS')
    if v is not None and ID in v.columns and all(c in v.columns for c in ('WEIGHT', 'HEIGHT', 'VSTESTDAY')):
        def first_vs(colname):
            d2 = v[v[colname].notna()].copy(); d2['_k'] = d2['VSTESTDAY'].abs()
            return pd.to_numeric(d2.sort_values([ID, '_k']).drop_duplicates(ID)
                                 .set_index(ID)[colname].reindex(idx), errors='coerce')
        bmi = first_vs('WEIGHT') / (first_vs('HEIGHT') / 100.0) ** 2
        X['lit__bmi_minus_25'] = (bmi - 25).clip(-10, 10).fillna(0.0)
    else:
        X['lit__bmi_minus_25'] = 0.0
    return X.astype(float)

LOG(f'donnees : {ROOT} | train {tr_static.shape} | test {te_static.shape}')
# verrou anti-rerun : au rerun Kaggle le test mock (6) est remplace par ~920 patientes ;
# y lancer --stage all relancerait toute la recherche sous un domaine shift. Autorise
# UNIQUEMENT en interactif (petit test visible). Le stage final, lui, doit tourner au rerun.
if A.stage == 'all' and len(te_static) > 50:
    sys.exit('REFUS : --stage all avec un test > 50 patientes (rerun Kaggle ?). '
             'Au rerun, lancez UNIQUEMENT --stage final --seed-cache <cache attache>.')
X_all = build_X(tr_static, tr_tabs, fe=True)
# facteurs littérature : injectés AVANT le filtre keep (une lit__* constante en train
# est sans information -> filtree normalement ; les poids restent litteraires)
LIT_W = lit_weights()
try:                                        # source unique des poids pour novartis_extras
    import novartis_extras as _nx; _nx.LIT_W_ACTIVE = LIT_W
except Exception:
    pass
X_all = pd.concat([X_all, lit_factor_frame(tr_static, tr_tabs)], axis=1)
keep = [c for c in X_all.columns if X_all[c].notna().mean() >= 0.05 and X_all[c].nunique(dropna=True) > 1]
Xb = X_all[keep].copy()
Xb_test = pd.concat([build_X(te_static, te_tabs, fe=True),
                    lit_factor_frame(te_static, te_tabs)], axis=1).reindex(columns=Xb.columns)
T = tr_static[TIME].values.astype(float); E = tr_static[EVT].values.astype(int); n = len(T)

# deduplication rho>0.999 (§8) + colonnes ST1-absentes (§11) — identique au notebook
def dedup_rho(Xdf, thresh=0.999):
    Rk = Xdf.rank().apply(lambda s: s.fillna(s.mean()))
    corr = Rk.corr(method='spearman')
    cols = list(Xdf.columns); drop = set()
    for i in range(len(cols)):
        if cols[i] in drop: continue
        for j in range(i + 1, len(cols)):
            if cols[j] in drop or abs(corr.iloc[i, j]) <= thresh: continue
            drop.add(cols[j] if Xdf[cols[i]].notna().mean() >= Xdf[cols[j]].notna().mean() else cols[i])
    return sorted(drop)
dup_drop = dedup_rho(Xb)
# Masquage §11 FIGÉ SUR RÈGLE DE NOMS (pas sur le test visible !) : SEULES QRSINTERV et
# PRINTERV sont déclarées « always missing for STUDYTYPE = 1 » par la description
# officielle — vérifié sur le mock (couverture 1.0 en ST1 pour QTINTERV/QTCFTIME/RRINTERV/
# EGHEARTRAT, 0.0 pour QRS/PR). QTINTERV (QT non corrigé, surveillance ribociclib) est
# présent dans les DEUX strates : le masquer perdait du signal ST2 sans aucun bénéfice
# ST1. QRSDUR/PRDUR/QTDUR n'existent pas dans le schéma (ancienne règle bruitée).
# NB : ce changement modifie FEAT_VER -> cache OOF à reconstruire (fait AVANT la grosse
# session, cf. revue du 25/12).
SHIFT_RULE = ('QRSINTERV', 'PRINTERV')
def is_shift_col(c):
    u = c.upper()
    return any(u == m or u.startswith(m + '__') or f'__{m}' in u or u.replace('__', '').startswith(m)
               for m in SHIFT_RULE)
shift_cols = sorted({c for c in Xb.columns if is_shift_col(c)})
Xr = Xb.drop(columns=sorted(set(dup_drop) | set(shift_cols))).copy()
Xr_test = Xb_test.reindex(columns=Xr.columns)
PROTO = [c for c in Xr.columns if c.endswith(PROTO_SUFFIX)]
Xr_st1 = Xr.drop(columns=PROTO); Xr_test_st1 = Xr_test.reindex(columns=Xr_st1.columns)
FEAT_VER = hashlib.sha1(('|'.join(Xr.columns)).encode()).hexdigest()[:10]
_nlit = len([c for c in Xr.columns if c.startswith('lit__')])
LOG(f'matrice : {n} patientes x {Xr.shape[1]} features | FE actif | dedup {len(dup_drop)} + ST1-abs(regle noms) {len(shift_cols)} | version {FEAT_VER}')
LOG(f'littérature : {_nlit}/8 colonnes lit__* conservées (log-HR publiés, jamais ajustés)')

# ---------------------------------------------------------------- panel clinique COMPACT (leçon ajuarez93)
# ~123 features cliniques : le transfert registre->essai est MEILLEUR avec un panel
# compact (v3 compact : OOF 0.6318, public 0.70 vs v2 400 agregats : OOF 0.6322,
# public 0.68 — a OOF egal, +0.02 public). Les agregats de visites « decrivent le
# systeme de soin, pas la patiente » : ils ne transferent pas d'un registre vers un essai.
# Le panel complet (Xr) reste la matrice ST2 ; le compact (Xc) alimente la strate ST1
# de la soumission B et sert de garde-fou de selection (vue proxy-essai). Les derivees
# ECOG/VS/QoL viennent des agregats DEJA construits dans Xr (meme fenetre J0-J99).
CLINICAL_BASE_COLS = ['STAGEINIT', 'STAGEBSL', 'STAGEINITDAY', 'META', 'LOC',
                      'METALOC1', 'METALOC2', 'METALOC3', 'METALOC4', 'METALOC5', 'METALOC6',
                      'HISTGRAD', 'MENOSTAT', 'AGEGROUP', 'RECSTATUS1', 'RECSTATUS2', 'RECSTATUS3',
                      'THERAPY1', 'THERAPY2', 'THERAPY3', 'THERAPY4',
                      'AEACNRIB', 'SAECOUNT', 'CTCCOUNT']
CLINICAL_PREFIXES = ('ECOG__', 'VS__', 'QS1__', 'QS2__')
# TRAJ_SUFFIX (revue 25/12, point 1) : la citation d'ajuarez93 visait « visit counts,
# TRENDS and missingness describe the care setting » — slope/half_delta/std/min sont
# exactement des trends : ils dependent du nombre et du calendrier de visites autant
# que les comptages. L'ancien compact gardait 40/105 features de trajectoire : le bras
# B ne testait pas l'hypothese annoncee. STRICT = etats cliniques (last/mean/max) seuls.
TRAJ_SUFFIX = ('__slope', '__half_delta', '__std', '__min')
COMPACT_EXCLUDE = PROTO_SUFFIX + TRAJ_SUFFIX
def compact_from(Xfull, static_df):
    _st = static_df.set_index(ID)
    base = _st[[c for c in CLINICAL_BASE_COLS if c in _st.columns]].apply(pd.to_numeric, errors='coerce')
    deriv = Xfull.reindex(_st.index)[[c for c in Xfull.columns
                                       if c.startswith(CLINICAL_PREFIXES)
                                       and not c.endswith(COMPACT_EXCLUDE)]]
    out = pd.concat([base, deriv], axis=1).astype(float)
    return out.reindex(static_df[ID].values)
Xc = compact_from(Xr, tr_static)
Xc = Xc.loc[:, [c for c in Xc.columns if Xc[c].notna().mean() >= 0.05 and Xc[c].nunique(dropna=True) > 1]]
Xc_test = compact_from(Xr_test, te_static).reindex(columns=Xc.columns)
PANEL_VER = hashlib.sha1(('|'.join(Xc.columns)).encode()).hexdigest()[:10]
LOG(f'panel compact : {Xc.shape[1]} features cliniques | version {PANEL_VER} | '
    f'strate ST1 = soumission B + vue proxy-essai')

# patientes "trial-eligibles" (proxy d'essai, hengck23/Hossein Ahmadi) : ECOG baseline <= 1.
# EOG lu depuis tr_tabs (deja charge par read_tables) : AUCUN chemin en dur — un montage
# Kaggle atypique ne peut pas casser le script avant le search (bug revue 25/12).
_ec = tr_tabs.get('ECOG')
if _ec is not None:
    _ec = _ec[_ec['ECOGDAY'] <= LANDMARK].sort_values(['USUBJID', 'ECOGDAY'])
    _ecog_bsl = _ec.groupby('USUBJID')['ECOG'].first().reindex(tr_static[ID])
    TRIAL_ELIGIBLE = ((_ecog_bsl <= 1).fillna(False).values)   # manquant -> non eligible (conservateur)
else:
    TRIAL_ELIGIBLE = np.zeros(n, dtype=bool)                   # table absente : vue proxy desactivee
LOG(f'proxy-essai : {int(TRIAL_ELIGIBLE.sum())} patientes ECOG<=1 sur {n} '
    f'(vue de selection secondaire, non gate)' if _ec is not None else
    'proxy-essai : table ECOG absente, vue desactivee')
def trial_eligible_mask():
    return TRIAL_ELIGIBLE.copy()

# ---------------------------------------------------------------- folds + cache OOF
_FOLD_RTE_MEMO = {}
def get_folds(nrep):
    '''Folds pour n'importe quel nombre de repetitions (memo + construit a la demande).'''
    if nrep not in _FOLD_RTE_MEMO:
        _FOLD_RTE_MEMO[nrep] = [(r, tr, te) for r, folds in enumerate(make_splits(T, E, nrep))
                                for tr, te in folds]
    return _FOLD_RTE_MEMO[nrep]

def fold_ver(nrep):
    return hashlib.sha1(json.dumps([[int(a) for a in tr] for _, tr, _ in get_folds(nrep)]).encode()).hexdigest()[:8]

def oof_key(fam, cfg, nrep):
    return hashlib.sha1(f'{CODE_VER}|{fam}|{json.dumps(cfg, sort_keys=True)}|{fold_ver(nrep)}|{FEAT_VER}'.encode()).hexdigest()[:16]

def cv_oof(fam, kind, cfg, nrep, Xdf=None):
    '''OOF d'une config sur nrep repetitions (cache disque). Renvoie (oof (nrep,n), fold_c).'''
    if Xdf is None:
        # TabPFN tourne sur le panel COMPACT (docstring novartis_extras) : 425 features
        # CPU/GPU serait 4x plus lent sans gain documente — ajuarez93/notebook 0.72
        # l'utilisent sur panel clinique.
        Xdf = Xc if kind == 'tabpfn_evt' else Xr
    key = oof_key(fam, cfg, nrep) + (f'|{hashlib.sha1("|".join(Xdf.columns).encode()).hexdigest()[:6]}' if Xdf is not Xr else '')
    f = os.path.join(CACHE, f'oof_{key}.npz')
    if os.path.exists(f):
        d = np.load(f, allow_pickle=True)
        if d['oof'].shape[0] == nrep:      # le cache DOIT matcher le nrep demande
            return d['oof'], d['fold_c']
    FR = get_folds(nrep)
    oof = np.zeros((nrep, n)); fold_c = np.zeros(len(FR))
    for i, (r, tr, te) in enumerate(FR):
        seed = SEED + 100 * r + i % N_SPLITS
        pr = fit_predict(Xdf.iloc[tr], T[tr], E[tr], [Xdf.iloc[te]], kind, seed, cfg)[0]
        oof[r, te] = zs(pr)
        fold_c[i] = c_index(T[te], E[te], oof[r, te])
    np.savez(f, oof=oof, fold_c=fold_c, fam=fam, cfg=json.dumps(cfg))
    return oof, fold_c

# ---------------------------------------------------------------- familles de modeles (reprises et etendues)
XGB_COMMON = dict(tree_method='hist', nthread=-1, verbosity=0)

# ---------------------------------------------------------------- pseudo-observations : jackknife vectorise EXACT
_PO_CACHE = {}
def po_matrix(Ttr, Etr):
    '''PO jackknife de S(h) (Perme & Andersen) sur 8 horizons (quantiles d'evenements).
    Version vectorisee O((n+m) log m) — le LOO naive serait O(n^2) et ingérable.
    Cache memoire : la matrice ne depend QUE du pli (Ttr, Etr), pas des hyperparametres.'''
    key = (np.asarray(Ttr).tobytes(), np.asarray(Etr).tobytes())
    if key in _PO_CACHE: return _PO_CACHE[key]
    T = np.asarray(Ttr, float); E = np.asarray(Etr, int); n = len(T)
    if E.sum() < 10: return None
    H = np.quantile(T[E == 1], np.linspace(0.1, 0.9, 8))
    ev_all = np.unique(T[E == 1])
    PO = np.zeros((n, len(H)))
    for jj, h in enumerate(H):
        tj = ev_all[ev_all <= h]
        if len(tj) == 0: PO[:, jj] = 1.0; continue
        dj = np.array([((T == t) & (E == 1)).sum() for t in tj], float)
        nj = np.array([(T >= t).sum() for t in tj], float)
        f = 1.0 - dj / nj
        if (f <= 0).any():           # un facteur KM nul -> S(h)=0 pour tous les LOO aussi
            PO[:, jj] = 0.0; continue
        f1 = np.where(nj > 1, 1.0 - dj / (nj - 1.0), 1.0)   # facteurs a risque retracte de 1
        cumf, cumf1 = np.cumprod(f), np.cumprod(f1)          # S(x) et A(x) aux temps d'evenement
        S_h, A_h = cumf[-1], cumf1[-1]
        x, e = T, E
        k = np.searchsorted(tj, x, side='right')             # nb d'evenements <= x
        S_x = np.where(k > 0, cumf[np.maximum(k - 1, 0)], 1.0)
        A_x = np.where(k > 0, cumf1[np.maximum(k - 1, 0)], 1.0)
        S_loo = np.full(n, A_h)                              # cas T_i > h (tous les risques retractes)
        cens = (e == 0) & (x < h)                            # censurees avant h
        S_loo[cens] = A_x[cens] * S_h / S_x[cens]
        eve = (e == 1) & (x <= h)                            # EVENEMENT a h inclus : formule dediee
        jstar = np.clip(np.searchsorted(tj, x, side='left'), 0, len(tj) - 1)   # clip : hors-evenements ignorés
        dstar, nstar = dj[jstar], nj[jstar]
        fstar = np.where(nstar > 1, 1.0 - (dstar - 1.0) / (nstar - 1.0), 1.0)
        A_pre = np.where(jstar > 0, cumf1[np.maximum(jstar - 1, 0)], 1.0)   # produit STRICTEMENT avant x
        S_loo[eve] = A_pre[eve] * fstar[eve] * S_h / S_x[eve]
        PO[:, jj] = n * S_h - (n - 1) * S_loo    # PO brutes : peuvent sortir de [0,1] (informatif)
    _PO_CACHE[key] = PO
    return PO

def fit_predict(Xtr, Ttr, Etr, Xtes, kind, seed, hp=None):
    '''Entraine un modele de survie -> score de RISQUE sur chaque Xtes (plus grand = plus precoce).'''
    hp = hp or {}
    if kind == 'xgb_cox':
        y = np.where(Etr == 1, Ttr, -Ttr)
        d = xgb.DMatrix(Xtr, label=y)
        p = dict(XGB_COMMON, objective='survival:cox', seed=seed, eta=hp.get('eta', 0.02),
                 max_depth=hp.get('max_depth', 2), subsample=hp.get('subsample', 0.7),
                 colsample_bytree=hp.get('colsample_bytree', 0.3), min_child_weight=hp.get('min_child_weight', 10),
                 reg_lambda=hp.get('reg_lambda', 5.0))
        bst = xgb.train(p, d, hp.get('rounds', 300))
        return [np.log(np.clip(bst.predict(xgb.DMatrix(x)), 1e-12, None)) for x in Xtes]
    if kind == 'xgb_aft':
        d = xgb.DMatrix(Xtr)
        d.set_float_info('label_lower_bound', Ttr)
        d.set_float_info('label_upper_bound', np.where(Etr == 1, Ttr, np.inf))
        p = dict(XGB_COMMON, objective='survival:aft', seed=seed, eta=hp.get('eta', 0.05),
                 max_depth=hp.get('max_depth', 2), subsample=hp.get('subsample', 0.7),
                 colsample_bytree=hp.get('colsample_bytree', 0.3), min_child_weight=hp.get('min_child_weight', 10),
                 reg_lambda=hp.get('reg_lambda', 5.0),
                 aft_loss_distribution=hp.get('dist', 'normal'), aft_loss_distribution_scale=hp.get('scale', 1.0),
                 base_score=float(np.median(Ttr)))
        bst = xgb.train(p, d, hp.get('rounds', 300))
        return [-np.log(np.clip(bst.predict(xgb.DMatrix(x)), 1e-6, None)) for x in Xtes]
    if kind == 'lgb_rank':
        rg = np.random.default_rng(seed); Xa = Xtr.values; ev = np.where(Etr == 1)[0]
        rows, labels, qid = [], [], []
        for i in ev:
            at_risk = np.where(Ttr > Ttr[i])[0]
            if len(at_risk) == 0: continue
            js = rg.choice(at_risk, size=min(hp.get('n_pairs', 12), len(at_risk)), replace=False)
            idx = np.r_[i, js]
            rows.append(Xa[idx]); labels.append(np.r_[1, np.zeros(len(js))]); qid.append(len(idx))
        ds = lgb.Dataset(np.vstack(rows), label=np.concatenate(labels), group=qid)
        bst = lgb.train(dict(objective='lambdarank', num_leaves=hp.get('num_leaves', 8),
                            learning_rate=hp.get('learning_rate', 0.05), min_data_in_leaf=hp.get('min_data_in_leaf', 15),
                            feature_fraction=hp.get('feature_fraction', 0.5), bagging_fraction=hp.get('bagging_fraction', 0.7),
                            bagging_freq=1, verbosity=-1, seed=seed, label_gain=list(range(2))), ds, hp.get('rounds', 300))
        return [bst.predict(x.values, num_iteration=hp.get('rounds', 300)) for x in Xtes]
    if kind == 'catboost_cox':
        from catboost import CatBoostRegressor
        y = np.where(Etr == 1, Ttr, -Ttr)
        m = CatBoostRegressor(loss_function='Cox', depth=hp.get('depth', 4),
                              learning_rate=hp.get('learning_rate', 0.03), iterations=hp.get('rounds', 350),
                              random_seed=seed, verbose=0, allow_writing_files=False,
                              l2_leaf_reg=hp.get('l2_leaf_reg', 10.0), bootstrap_type='Bernoulli',
                              subsample=hp.get('subsample', 0.7), rsm=hp.get('rsm', 0.5))
        m.fit(Xtr.fillna(-9999).values, y)
        return [m.predict(x.fillna(-9999).values) for x in Xtes]
    if kind == 'ipcw':
        horizons = hp.get('horizons', (180, 365, 540, 730))
        ts_ = np.sort(Ttr); G = 1.0; Gt = {}
        for t in np.unique(Ttr):
            d = ((Ttr == t) & (Etr == 0)).sum(); nrisk = (Ttr >= t).sum()
            if d > 0: G *= (1 - d / nrisk)
            Gt[t] = G
        def Gat(x):
            ks = [k for k in Gt if k <= x]
            return Gt[max(ks)] if ks else 1.0
        out_te = [np.zeros(len(x)) for x in Xtes]
        for h in horizons:
            Gh = Gat(h)
            y_bin = ((Ttr <= h) & (Etr == 1)).astype(float)
            wts = np.where(y_bin == 1, 1.0 / max(Gh, 1e-3), 1.0)
            keep = ~((Ttr <= h) & (Etr == 0))
            ds = lgb.Dataset(Xtr.values[keep], label=y_bin[keep], weight=wts[keep])
            bst = lgb.train(dict(objective='binary', num_leaves=hp.get('num_leaves', 15),
                                learning_rate=hp.get('learning_rate', 0.03), min_data_in_leaf=hp.get('min_data_in_leaf', 20),
                                feature_fraction=hp.get('feature_fraction', 0.5), bagging_fraction=hp.get('bagging_fraction', 0.7),
                                bagging_freq=1, verbosity=-1, seed=seed), ds, hp.get('rounds', 300))
            for k, x in enumerate(Xtes):
                out_te[k] = out_te[k] + bst.predict(x.values) / len(horizons)
        return out_te
    if kind == 'dhazard':
        if Etr.sum() < 5: return [np.zeros(len(x)) for x in Xtes]
        nb_ = hp.get('n_bins', 8)
        edges = np.unique(np.quantile(Ttr[Etr == 1], np.linspace(0, 1, nb_ + 1)))
        starts, ends = edges[:-1], np.r_[edges[1:], np.inf]
        rows, ys, bid = [], [], []
        for b, (s0, s1) in enumerate(zip(starts, ends)):
            at_r = (Ttr >= s0).astype(bool)
            if at_r.sum() == 0: continue
            lab = ((Ttr >= s0) & (Ttr < s1) & (Etr == 1)).astype(int)
            rows.append(Xtr.values[at_r]); ys.append(lab[at_r]); bid.append(np.full(int(at_r.sum()), b))
        Xa = np.column_stack([np.vstack(rows), np.concatenate(bid)])
        ds = lgb.Dataset(Xa, label=np.concatenate(ys))
        bst = lgb.train(dict(objective='binary', num_leaves=hp.get('num_leaves', 15),
                            learning_rate=hp.get('learning_rate', 0.05), min_data_in_leaf=hp.get('min_data_in_leaf', 20),
                            feature_fraction=hp.get('feature_fraction', 0.5), bagging_fraction=hp.get('bagging_fraction', 0.7),
                            bagging_freq=1, verbosity=-1, seed=seed), ds, hp.get('rounds', 300))
        out = []
        for x in Xtes:
            acc = np.zeros(len(x))
            for b in range(len(starts)):
                acc += bst.predict(np.column_stack([x.values, np.full(len(x), b)]))
            out.append(acc)
        return out
    if kind == 'ridge_v2':
        ISNA = [c for c in Xtr.columns if Xtr[c].isna().mean() > 0.02]
        def d2(Xdf):
            Zp = []
            for c in Xdf.columns:
                v = Xdf[c].values
                rr = stats.rankdata(np.where(np.isnan(v), np.nanmedian(v), v), method='average') / (len(v) + 1.0)
                g = stats.norm.ppf(np.clip(rr, 1e-6, 1 - 1e-6)); g[np.isnan(v)] = 0.0
                Zp.append(g)
            Z = np.column_stack(Zp)
            I = Xdf.reindex(columns=ISNA).notna().astype(float).values if ISNA else np.zeros((len(Xdf), 0))
            return np.column_stack([Z, I])
        Ztr = d2(Xtr); mu = Ztr.mean(0); sd = Ztr.std(0); sd[sd == 0] = 1
        Ztr = (Ztr - mu) / sd
        b = cox_fit(Ztr, Ttr, Etr, l2=hp.get('l2', 1000.0))
        return [(d2(x) - mu) / sd @ b for x in Xtes]
    if kind == 'cox_l1':
        mu, sd = Xtr.mean(), Xtr.std().replace(0, 1)
        Ztr = ((Xtr.fillna(mu) - mu) / sd).values
        alpha = hp.get('alpha', 0.01)
        o = np.argsort(Ttr, kind='stable'); Z, Tt, Ee = Ztr[o], Ttr[o], Etr[o]
        first = np.searchsorted(Tt, Tt, side='left')
        rcs = lambda a: np.cumsum(a[::-1], axis=0)[::-1]
        b = np.zeros(Z.shape[1]); step = 0.05
        for _ in range(120):
            eta = Z @ b; m = eta.max(); w = np.exp(eta - m)
            S0 = rcs(w)[first]; S1 = rcs(w[:, None] * Z)[first]
            g = -(Ee[:, None] * (Z - S1 / S0[:, None])).sum(0) / Ee.sum()
            z = b - step * g
            b = np.sign(z) * np.maximum(np.abs(z) - alpha * step, 0)
        return [((x.fillna(mu) - mu) / sd).values @ b for x in Xtes]
    if kind == 'po':
        # pseudo-observations (Perme & Andersen ; Zhao & Feng DNNSurv) : PO jackknife
        # de S(t_h) sur 8 horizons, regressees squared-loss par LGBM. Biais inductif
        # RADICALEMENT different : aucune vraisemblance de survie, censure traitee en amont.
        PO = po_matrix(Ttr, Etr)
        if PO is None: return [np.zeros(len(x)) for x in Xtes]
        risk = -PO.mean(axis=1)                                # survie moyenne basse = risque haut
        ds = lgb.Dataset(Xtr.values, label=risk)
        bst = lgb.train(dict(objective='regression', num_leaves=hp.get('num_leaves', 15),
                            learning_rate=hp.get('learning_rate', 0.05), min_data_in_leaf=hp.get('min_data_in_leaf', 20),
                            feature_fraction=0.5, bagging_fraction=0.7, bagging_freq=1, verbosity=-1, seed=seed), ds, 300)
        return [bst.predict(x.values) for x in Xtes]
    if kind == 'two_stage':
        # recette CIBMTR 2e place (gunesevitan) + 1er place : classifieur P(evenement)
        # x regressseur du temps (cible transformee au choix), fusion loi de puissance.
        tau = hp.get('tau', 730)
        keep = ~((Ttr <= tau) & (Etr == 0))
        p = dict(XGB_COMMON, objective='binary:logistic', eta=hp.get('eta_cls', 0.05), seed=seed,
                 max_depth=hp.get('max_depth', 2), subsample=0.7, colsample_bytree=0.3,
                 min_child_weight=10, reg_lambda=5.0)
        by = xgb.train(p, xgb.DMatrix(Xtr.values[keep], label=((Ttr[keep] <= tau) & (Etr[keep] == 1)).astype(float)),
                       hp.get('rounds', 200))
        tgt = hp.get('tgt', 'rank')                            # cible du regressseur
        if tgt == 'rank':
            o = np.argsort(Ttr[Etr == 1]); rr = np.empty(o.size); rr[o] = np.linspace(0, 1, o.size)
            y_r = np.zeros(len(Ttr)); y_r[Etr == 1] = rr
            mfit = ~((Ttr > tau) & (Etr == 0))
            w = np.where(Etr == 1, 1.0, hp.get('w_cens', 0.4))  # censures tardives : poids reduit (1er place)
        elif tgt == 'logt':
            y_r = np.log1p(Ttr); mfit = Etr == 1; w = None     # evenements seuls (2e place)
        else:
            cv_km = km_curve(Ttr, Etr)
            y_r = -np.array([km_at(cv_km, t) for t in Ttr]); mfit = Etr == 1; w = None
        pe = dict(XGB_COMMON, objective='reg:squarederror', eta=hp.get('eta_reg', 0.05), seed=seed,
                  max_depth=hp.get('max_depth', 2), subsample=0.7, colsample_bytree=0.3,
                  min_child_weight=10, reg_lambda=5.0)
        dm = xgb.DMatrix(Xtr.values[mfit], label=y_r[mfit])
        if w is not None: dm.set_float_info('weight', w[mfit])
        be = xgb.train(pe, dm, hp.get('rounds', 200))
        aexp = hp.get('alpha', 1.0)
        out = []
        for x in Xtes:
            yv = by.predict(xgb.DMatrix(x.values))
            tv = be.predict(xgb.DMatrix(x.values))
            out.append(yv ** aexp * (tv.max() - tv + 1e-9) / (tv.max() - tv.min() + 1e-9))
        return out
    if kind == 'two_stage_v2':
        # PILIER des gagnants CIBMTR (1re-6e/9e) : regresseur sur les EVENEMENTS SEULS,
        # 3 cibles (logt / km / nelson-aalen), fusion p_event^a * rang01(-temps).
        import novartis_extras as nx
        return nx.two_stage_v2_predict(Xtr, Ttr, Etr, Xtes, seed, hp, xgb, stats=stats)
    if kind == 'catboost_aft':
        # SurvivalAft a labels d'intervalles (ameye : 0.6231 vs 0.60 pour Cox) ;
        # biais different de xgb_cox malgre la meme famille AFT.
        import novartis_extras as nx
        return nx.catboost_aft_predict(Xtr, Ttr, Etr, Xtes, seed, hp)
    if kind == 'ridge_prior':
        # Cox ridge tire vers les signes cliniques publies (prior L2 soft) — le modele
        # le plus trial-friendly du pool (hengck23 : 0.590->0.624 sous shift).
        import novartis_extras as nx
        def d2_rank_gauss(Xdf):
            ISNA_ = [c for c in Xdf.columns if Xdf[c].isna().mean() > 0.02]
            Zp = []
            for c in Xdf.columns:
                v = Xdf[c].values
                rr = stats.rankdata(np.where(np.isnan(v), np.nanmedian(v), v), method='average') / (len(v) + 1.0)
                g_ = stats.norm.ppf(np.clip(rr, 1e-6, 1 - 1e-6)); g_[np.isnan(v)] = 0.0
                Zp.append(g_)
            Z = np.column_stack(Zp)
            I = Xdf.reindex(columns=ISNA_).notna().astype(float).values if ISNA_ else np.zeros((len(Xdf), 0))
            return np.column_stack([Z, I])
        return nx.ridge_prior_predict(Xtr, Ttr, Etr, Xtes, seed, hp, cox_fit, d2_rank_gauss)
    if kind == 'tabpfn_evt':
        # TabPFN v2 classifieur "progressé < tau" (notebook public 0.72) — OPTIONNEL :
        # exige TABPFN_TOKEN (local) ou les poids attaches (Kaggle Model) ; sinon skip.
        import novartis_extras as nx
        return nx.tabpfn_evt_predict(Xtr, Ttr, Etr, Xtes, seed, hp)
    if kind == 'lit_prior':
        # score littérature ZÉRO-entraînement : somme des log-HR publiés sur les
        # colonnes lit__* (ancre hors-domaine pour l'ensemble ; 'sign' = directions
        # publiées seules, robuste à un calibrage inter-populations approximatif).
        import novartis_extras as nx
        return nx.lit_prior_predict(Xtr, Ttr, Etr, Xtes, seed, hp)
    raise ValueError(kind)

def km_at(curve, t):
    times, surv = curve
    return float(surv[np.searchsorted(times, t, side='right') - 1])

FAMILIES = {
    'xgb_cox':      dict(kind='xgb_cox', space=lambda t: {
        'eta': t.suggest_float('eta', 0.005, 0.08, log=True),
        'max_depth': t.suggest_int('max_depth', 2, 5),
        'subsample': t.suggest_float('subsample', 0.5, 1.0),
        'colsample_bytree': t.suggest_float('colsample_bytree', 0.15, 0.7),
        'min_child_weight': t.suggest_float('min_child_weight', 1, 50, log=True),
        'reg_lambda': t.suggest_float('reg_lambda', 0.5, 30, log=True),
        'rounds': t.suggest_int('rounds', 150, 600)}),
    'xgb_aft':      dict(kind='xgb_aft', space=lambda t: {
        'eta': t.suggest_float('eta', 0.005, 0.08, log=True),
        'max_depth': t.suggest_int('max_depth', 2, 5),
        'colsample_bytree': t.suggest_float('colsample_bytree', 0.15, 0.7),
        'reg_lambda': t.suggest_float('reg_lambda', 0.5, 30, log=True),
        'dist': t.suggest_categorical('dist', ['normal', 'logistic', 'extreme']),
        'scale': t.suggest_float('scale', 0.3, 3.0, log=True),
        'rounds': t.suggest_int('rounds', 150, 600)}),
    'lgb_rank':     dict(kind='lgb_rank', space=lambda t: {
        'num_leaves': t.suggest_int('num_leaves', 4, 63),
        'learning_rate': t.suggest_float('learning_rate', 0.01, 0.15, log=True),
        'min_data_in_leaf': t.suggest_int('min_data_in_leaf', 5, 60),
        'feature_fraction': t.suggest_float('feature_fraction', 0.2, 0.9),
        'n_pairs': t.suggest_int('n_pairs', 4, 32),
        'rounds': t.suggest_int('rounds', 150, 600)}),
    'catboost_cox': dict(kind='catboost_cox', space=lambda t: {
        'depth': t.suggest_int('depth', 2, 8),
        'learning_rate': t.suggest_float('learning_rate', 0.01, 0.12, log=True),
        'l2_leaf_reg': t.suggest_float('l2_leaf_reg', 1, 30, log=True),
        'subsample': t.suggest_float('subsample', 0.5, 0.95),
        'rsm': t.suggest_float('rsm', 0.2, 0.9),
        'rounds': t.suggest_int('rounds', 150, 600)}),
    'ipcw':         dict(kind='ipcw', space=lambda t: {
        'num_leaves': t.suggest_int('num_leaves', 8, 63),
        'learning_rate': t.suggest_float('learning_rate', 0.01, 0.12, log=True),
        'min_data_in_leaf': t.suggest_int('min_data_in_leaf', 5, 60),
        'feature_fraction': t.suggest_float('feature_fraction', 0.2, 0.9),
        'rounds': t.suggest_int('rounds', 150, 600)}),
    'dhazard':      dict(kind='dhazard', space=lambda t: {
        'num_leaves': t.suggest_int('num_leaves', 8, 63),
        'learning_rate': t.suggest_float('learning_rate', 0.01, 0.12, log=True),
        'min_data_in_leaf': t.suggest_int('min_data_in_leaf', 5, 60),
        'n_bins': t.suggest_int('n_bins', 4, 24),
        'feature_fraction': t.suggest_float('feature_fraction', 0.2, 0.9),
        'rounds': t.suggest_int('rounds', 150, 600)}),
    'ridge_v2':     dict(kind='ridge_v2', space=lambda t: {
        'l2': t.suggest_float('l2', 10, 10000, log=True)}),
    'cox_l1':       dict(kind='cox_l1', space=lambda t: {
        'alpha': t.suggest_float('alpha', 0.0005, 0.05, log=True)}),
    'po':           dict(kind='po', space=lambda t: {
        'num_leaves': t.suggest_int('num_leaves', 8, 31),
        'learning_rate': t.suggest_float('learning_rate', 0.01, 0.12, log=True)}),
    'two_stage':    dict(kind='two_stage', space=lambda t: {
        'tgt': t.suggest_categorical('tgt', ['rank', 'logt', 'km']),
        'alpha': t.suggest_float('alpha', 0.25, 3.0, log=True),
        'tau': t.suggest_categorical('tau', [540, 730, 999]),
        'eta_cls': t.suggest_float('eta_cls', 0.01, 0.1, log=True),
        'eta_reg': t.suggest_float('eta_reg', 0.01, 0.1, log=True),
        'w_cens': t.suggest_float('w_cens', 0.1, 1.0),
        'max_depth': t.suggest_int('max_depth', 2, 4),
        'rounds': t.suggest_int('rounds', 150, 500)}),
    # ---- familles prior-art (gagnants CIBMTR 2025 + codebases Novartis) ----
    'two_stage_v2': dict(kind='two_stage_v2', space=lambda t: {
        'tgt': t.suggest_categorical('tgt', ['logt', 'km', 'na']),
        'alpha': t.suggest_float('alpha', 0.25, 3.0, log=True),
        'tau': t.suggest_categorical('tau', [365, 540, 730, 999]),
        'eta_cls': t.suggest_float('eta_cls', 0.01, 0.1, log=True),
        'eta_reg': t.suggest_float('eta_reg', 0.01, 0.1, log=True),
        'max_depth': t.suggest_int('max_depth', 2, 4),
        'rounds': t.suggest_int('rounds', 150, 500)}),
    'cat_aft':      dict(kind='catboost_aft', space=lambda t: {
        'depth': t.suggest_int('depth', 2, 8),
        'learning_rate': t.suggest_float('learning_rate', 0.01, 0.12, log=True),
        'l2_leaf_reg': t.suggest_float('l2_leaf_reg', 1, 30, log=True),
        'subsample': t.suggest_float('subsample', 0.5, 0.95),
        'rsm': t.suggest_float('rsm', 0.2, 0.9),
        'rounds': t.suggest_int('rounds', 150, 600)}),
    'ridge_prior':  dict(kind='ridge_prior', space=lambda t: {
        'l2': t.suggest_float('l2', 10, 10000, log=True),
        'mu_prior': t.suggest_float('mu_prior', 0.5, 10.0, log=True)}),
    'tabpfn_evt':   dict(kind='tabpfn_evt', space=lambda t: {
        'tau': t.suggest_categorical('tau', [365, 730])}),
    'lit_prior':    dict(kind='lit_prior', space=lambda t: {
        'wmode': t.suggest_categorical('wmode', ['raw', 'sign'])}),
}

# ---------------------------------------------------------------- STAGE 1 : recherche TPE + reconfirmation top-K
def open_study(name):
    return optuna.create_study(direction='maximize', sampler=TPESampler(seed=SEED),
                               storage=f'sqlite:///{os.path.join(CACHE, name)}.db',
                               study_name=name, load_if_exists=True)

def stage_search(state):
    nrep = A.repeats_search
    LOG(f'STAGE SEARCH : {len(FAMILIES)} familles x {A.trials} trials, CV {nrep}x{N_SPLITS} '
        f'+ reconfirmation top-{A.topk_confirm} en {A.repeats_final}x{N_SPLITS}')
    for fam, spec in FAMILIES.items():
        if fam == 'tabpfn_evt':
            import novartis_extras as nx
            if not nx.tabpfn_available():
                LOG('  [tabpfn_evt] poids/token absents : famille sautee (reprendre sur Kaggle avec le Model attache)')
                continue
        study_name = f'{CODE_VER}_{fam}_{nrep}rep_{FEAT_VER}'
        if A.force and os.path.exists(os.path.join(CACHE, f'{study_name}.db')):
            os.remove(os.path.join(CACHE, f'{study_name}.db'))       # --force purge l'etude, pas le cache OOF
        def objective(trial):
            cfg = spec['space'](trial)
            oof, fc = cv_oof(fam, spec['kind'], cfg, nrep)
            return float(fc.mean())
        def budget_check(study, trial):
            if out_of_time(): study.stop()
        study = open_study(study_name)
        n_have = len([t for t in study.trials if t.state.name == 'COMPLETE'])
        if n_have < A.trials:
            # sampler deterministe : seed fixe par famille => reprise reproductible
            study.sampler = TPESampler(seed=SEED + n_have)
            study.optimize(objective, n_trials=A.trials - n_have, callbacks=[budget_check],
                           gc_after_trial=True, show_progress_bar=False)
        # ---- reconfirmation anti-winner's-curse : top-K du study, ré-estimés en
        # repeats-final répétées, sélection 1-SE intra-famille, plus sobre gagne.
        done_trials = sorted([t for t in study.trials if t.state.name == 'COMPLETE'],
                              key=lambda t: -t.value)[:A.topk_confirm]
        if not done_trials:
            # famille indisponible en pratique (ex. TabPFN declare present mais echoue
            # au fit) : on la saute proprement au lieu de crasher sur argmax(vide).
            LOG(f'  [{fam}] aucun trial COMPLETE — famille sautee (erreur systematique ?)')
            continue
        ntr = np.mean([len(tr) for _, tr, _ in get_folds(A.repeats_final)])
        nte = np.mean([len(te) for _, _, te in get_folds(A.repeats_final)])
        best_name, best_C, best_se, table = None, -np.inf, None, []
        for t in done_trials:
            oof, fc = cv_oof(fam, spec['kind'], t.params, A.repeats_final)
            table.append({'cfg': t.params, 'c_search': round(t.value, 4), 'c_conf': round(float(fc.mean()), 4)})
        Cs = np.array([row['c_conf'] for row in table])
        best_i = int(np.argmax(Cs)); best_C = float(Cs[best_i])
        se = nb_se_of_config = None
        if len(table) > 1:
            # 1-SE autour du meilleur CONFIRME ; a egalite (dans le seuil), la config
            # la plus SIMPLE (moins de rounds / feuilles) gagne.
            FRf = get_folds(A.repeats_final)
            fcs = {i: [c_index(T[te], E[te],
                               cv_oof(fam, spec['kind'], row['cfg'], A.repeats_final)[0][r, te])
                       for r, tr, te in FRf] for i, row in enumerate(table)}
            diffs = {j: np.array(fcs[best_i]) - np.array(fcs[j]) for j in range(len(table)) if j != best_i}
            ses = {j: nb_se(diffs[j], ntr, nte) for j in diffs}
            elig = [j for j in diffs if Cs[best_i] - Cs[j] <= ses[j]]
            if elig:
                def complexity(cfg):
                    return sum(float(cfg.get(k, 0)) for k in ('rounds', 'num_leaves', 'n_bins', 'max_depth', 'n_pairs')) \
                           + 3 * len(cfg)
                j_sob = min(elig, key=lambda j: complexity(table[j]['cfg']))
                if j_sob != best_i:
                    best_i = j_sob
                    LOG(f'  [{fam}] 1-SE intra-famille : config plus simple retenue '
                        f'(C {Cs[best_i]:.4f} vs best {best_C:.4f})')
        row = table[best_i]
        LOG(f'  [{fam}] {len(study.trials)} trials -> retenu C_conf={row["c_conf"]:.4f} '
            f'(search {row["c_search"]:.4f}) params={ {k: round(v, 4) if isinstance(v, float) else v for k, v in row["cfg"].items()} }')
        state['done'][f'search_{fam}'] = {'cfg': row['cfg'], 'c': row['c_conf'], 'c_search': row['c_search'],
                                           # compté APRÈS optimize (revue 25/12) : manifeste fidèle
                                           'trials': len([t for t in study.trials if t.state.name == 'COMPLETE'])}
        save_state(state)                    # sauvegarde PAR FAMILLE : coupure budget = rien de perdu
        if out_of_time():
            LOG(f'  budget --hours atteint apres {fam} — reprendre avec la meme commande')
            return state
    return state

# ---------------------------------------------------------------- STAGE 2 : fusion 2-cibles (sur OOF en cache)
def stage_fuse(state):
    # membres = vainqueurs reconfirmes de chaque famille + configs EDA de reference.
    # Fusion AUTHENTIQUE du 1er place CIBMTR : res = (1 - y^a)*x^b + y, ou
    # x = rang01 de precocite de l'ensemble, y = P(evenement<tau) IPCW-pour les censures.
    nrep = A.repeats_final
    members = []
    for fam, spec in FAMILIES.items():
        d = state['done'].get(f'search_{fam}')
        if not d: continue
        members.append((f'{fam}_best', spec['kind'], d['cfg']))
    members.append(('cox_eda', 'xgb_cox', {'eta': 0.02, 'max_depth': 2, 'rounds': 300}))
    members.append(('aft_eda', 'xgb_aft', {'dist': 'normal', 'rounds': 300}))
    # TabPFN v2 (notebook public 0.72) : diversite NN tabulaire, membre d'ensemble OPTIONNEL.
    # DOUBLE garde (revue 25/12, point 3) : lib presente ET famille reellement recherchee avec
    # au moins un trial COMPLETE — sinon (poids casses, trials en echec) le fuse l'ajoutait quand
    # meme et crashait en fin de session au cv_oof.
    import novartis_extras as nx
    if nx.tabpfn_available() and state['done'].get('search_tabpfn_evt'):
        members.append(('tabpfn_evt', 'tabpfn_evt', {'tau': 730}))
        LOG('  TabPFN disponible et recherche : ajoute au pool (tau=730)')
    else:
        LOG('  TabPFN indisponible ou famille non recherchee : NON ajoute au pool')
    LOG(f'STAGE FUSE : {len(members)} membres sur CV {nrep}x{N_SPLITS} + fusion Optuna {A.fusion_trials} trials')
    OOF = {}
    for name, kind, cfg in members:
        try:
            OOF[name] = cv_oof(name, kind, cfg, nrep)[0]
        except Exception as e:
            # filet de securite (revue 25/12) : un membre qui echoue au fuse (ex. poids
            # TabPFN invalides alors que le search avait reussi) est SKIP, pas crash.
            members = [m for m in members if m[0] != name]
            LOG(f'  OOF {name} : ECHEC ({type(e).__name__}) -> membre retire du pool')
            continue
        LOG(f'  OOF {name} : C={np.mean([c_index(T[te], E[te], OOF[name][r, te]) for r, tr, te in get_folds(nrep)]):.4f}')
    if out_of_time(): return state, OOF, None
    # y = P(evenement avant tau) : LGBM binaire, poids IPCW 1/G(t) sur les evenements,
    # lignes censurees avant tau exclues (classification de survie standard).
    tau = 730
    ev_oof = np.zeros((nrep, n))
    for i, (r, tr, te) in enumerate(get_folds(nrep)):
        G = ipcw_weights_km(T[tr], E[tr], tau)          # G(t_i-) pour chaque patiente
        keepm = ~((T[tr] <= tau) & (E[tr] == 0))
        y_bin = ((T[tr] <= tau) & (E[tr] == 1)).astype(float)
        wts = np.where(y_bin == 1, 1.0 / np.maximum(G, 1e-3), 1.0)
        ds = lgb.Dataset(Xr.values[tr][keepm], label=y_bin[keepm], weight=wts[keepm])
        bst = lgb.train(dict(objective='binary', num_leaves=15, learning_rate=0.05,
                            min_data_in_leaf=20, feature_fraction=0.5, bagging_fraction=0.7,
                            bagging_freq=1, verbosity=-1, seed=SEED + r), ds, 300)
        ev_oof[r, te] = bst.predict(Xr.values[te])
    ens_mean = sum(zs(w.mean(0)) for w in OOF.values()) / len(OOF)   # membres z-scores
    x_rank = stats.rankdata(ens_mean) / n                              # rang01 de precocite
    pev = np.clip(ev_oof.mean(0), 1e-3, 1 - 1e-3)
    def fuse_formula(x, y, a, b):
        return (1 - y ** a) * x ** b + y                             # 1er place CIBMTR
    def fused_trial(trial):
        a = trial.suggest_float('a', 0.25, 3.0, log=True)
        b = trial.suggest_float('b', 0.25, 3.0, log=True)
        sc = fuse_formula(x_rank, pev, a, b)
        fcs = [c_index(T[te], E[te], sc[te]) for r, tr, te in get_folds(nrep)]
        return float(np.mean(fcs))
    study_name = f'{CODE_VER}_fusion_{nrep}rep_{FEAT_VER}'
    if A.force and os.path.exists(os.path.join(CACHE, 'fusion.db')): os.remove(os.path.join(CACHE, 'fusion.db'))
    study = optuna.create_study(direction='maximize', sampler=TPESampler(seed=SEED),
                                storage=f'sqlite:///{CACHE}/fusion.db', study_name=study_name, load_if_exists=True)
    n_have = len([t for t in study.trials if t.state.name == 'COMPLETE'])
    if n_have < A.fusion_trials:
        study.optimize(fused_trial, n_trials=A.fusion_trials - n_have)
    bp = study.best_params
    LOG(f'  fusion : best C={study.best_value:.4f} params={bp} (formule (1-y^a)*x^b+y)')
    state['done']['fusion'] = {'params': bp, 'c': study.best_value,
                               'members': [m[0] for m in members],
                               'pev': ev_oof.mean(0).tolist()}
    save_state(state)
    return state, OOF, ev_oof.mean(0)

def ipcw_weights_km(Ttr, Etr, tau):
    '''G(t-) = produit KM de la censure, evalue AVANT le temps de chaque evenement.'''
    ts = np.sort(np.unique(Ttr))
    G = 1.0; Gmap = {0.0: 1.0}; prev = 1.0
    for t in ts:
        d0 = ((Ttr == t) & (Etr == 0)).sum(); nrisk = (Ttr >= t).sum()
        if d0 > 0 and nrisk > 0:
            G = G * (1 - d0 / nrisk)
        Gmap[float(t)] = G
    out = np.ones(len(Ttr))
    for i, t in enumerate(Ttr):
        ks = [k for k in Gmap if k < t]
        out[i] = Gmap[max(ks)] if ks else 1.0
    return out

# ---------------------------------------------------------------- candidats d'ensemble (partages par ensemble-stage et final-stage)
def comparable_pairs(Tv, Ev, max_pairs=200_000, seed=0):
    '''Paires (i, j) comparables pour le C-index : i evenement, j a risque apres T_i.
    Sous-echantillonne si > max_pairs (le surrogate n'en a pas besoin de plus).'''
    Tv = np.asarray(Tv, float); Ev = np.asarray(Ev, int)
    ev = np.where(Ev == 1)[0]
    ii, jj = [], []
    for i in ev:
        atr = np.where((Tv > Tv[i]))[0]
        if len(atr): ii.append(np.full(len(atr), i)); jj.append(atr)
    if not ii: return np.array([]), np.array([])
    ii, jj = np.concatenate(ii), np.concatenate(jj)
    if len(ii) > max_pairs:
        rng = np.random.default_rng(seed)
        sel = rng.choice(len(ii), size=max_pairs, replace=False)
        ii, jj = ii[sel], jj[sel]
    return ii, jj

def build_candidates(OOF, pev, fusion_params):
    '''Construit les scores OOF de tous les candidats a partir des OOF des membres.
    Tous les membres sont z-scores (meme echelle) AVANT toute composition.'''
    names = list(OOF.keys())
    cand = {nm: zs(OOF[nm].mean(0)) for nm in names}
    bcox = 'cox_eda' if 'cox_eda' in names else names[0]
    baft = 'aft_eda' if 'aft_eda' in names else names[1]
    cand[f'BASE_{bcox}+{baft}'] = (cand[bcox] + cand[baft]) / 2
    cand['MEAN_ALL'] = sum(cand[nm] for nm in names) / len(names)
    if fusion_params is not None and pev is not None:
        x_rank = stats.rankdata(cand['MEAN_ALL']) / n
        yv = np.clip(np.asarray(pev), 1e-3, 1 - 1e-3)
        cand['FUSED'] = (1 - yv ** fusion_params['a']) * x_rank ** fusion_params['b'] + yv
    return cand, bcox, baft

# ---------------------------------------------------------------- STAGE 3 : hill climbing + stacking (Caruana / Wey)
def stage_ensemble(state, OOF, pev):
    nrep = A.repeats_final
    FR = get_folds(nrep)
    names = list(OOF.keys())
    n_tr = np.mean([len(tr) for _, tr, _ in FR]); n_te = np.mean([len(te) for _, _, te in FR])
    cand, bcox, baft = build_candidates(OOF, pev, state['done'].get('fusion', {}).get('params'))
    # ---- VUE PROXY-ESSAI (2e vue de selection, lecon hengck23 / Hossein Ahmadi) :
    # scorer les patientes "trial-eligibles" (ECOG<=1 & THERAPY2) avec les scores OOF
    # (aucun refit : on regarde comment chaque candidat classe les eligibles entre elles,
    # vs la baseline). Un candidat qui gagne en CV random mais pas sur cette vue
    # transferera mal registre->essai : indicateur affiche, la decision reste 1-SE random.
    proxy_ids = trial_eligible_mask()
    if proxy_ids.sum() >= 100:
        base_oof = cand[f'BASE_{bcox}+{baft}']
        LOG(f'  [vue proxy-essai] {int(proxy_ids.sum())} patientes eligibles ECOG<=1 '
            f'(un gain CV-only y est un signal d alarme pour le transfert ST1)')
        proxy_rows = []
        for nm in list(cand.keys()):
            if nm.startswith('_'): continue
            cp = c_index(T[proxy_ids], E[proxy_ids], cand[nm][proxy_ids])
            proxy_rows.append({'candidat': nm, 'C_proxy': round(cp, 4),
                               'd_vs_base_proxy': round(cp - c_index(T[proxy_ids], E[proxy_ids], base_oof[proxy_ids]), 4)})
        df_proxy = pd.DataFrame(proxy_rows).sort_values('C_proxy', ascending=False)
        LOG('\n' + df_proxy.round(4).to_string(index=False))
        state['done']['ensemble_proxy_view'] = df_proxy.to_dict('records')
    # hill climbing AVEC remplacement (Caruana 2004) ; chaque bag = BOOTSTRAP des plis
    # (tirage AVEC remplacement, taille = nb de plis) — pas un sous-echantillon 25%.
    rng = np.random.default_rng(SEED)
    w_counts = np.zeros(len(names))
    for _bag in range(20):
        folds_bag = rng.choice(len(FR), size=len(FR), replace=True)
        def c_on_folds(score_vec):
            return np.mean([c_index(T[FR[f][2]], E[FR[f][2]], score_vec[FR[f][2]]) for f in folds_bag])
        m_z = {nm: zs(OOF[nm].mean(0)) for nm in names}      # membres z-scores
        best_first = max(names, key=lambda nm: c_on_folds(m_z[nm]))
        sc_ = m_z[best_first].copy(); cnt = 1; w_counts[names.index(best_first)] += 1
        while cnt < 25:
            best_add, best_c = None, c_on_folds(sc_ / cnt)
            for nm in names:
                cval = c_on_folds((sc_ + m_z[nm]) / (cnt + 1))
                if cval > best_c + 1e-4: best_c, best_add = cval, nm
            if best_add is None: break
            sc_ += m_z[best_add]; cnt += 1; w_counts[names.index(best_add)] += 1
    # candidat = composition par POIDS FIXES (w_counts), exactement celle que le fit
    # final appliquera : on evalue ce qu'on soumettra, pas la moyenne des chemins gloutons.
    wsum = w_counts.sum() or 1.0
    cand['HILL_CLIMB'] = sum(w_counts[i] * zs(OOF[nm].mean(0)) for i, nm in enumerate(names)) / wsum
    LOG('  hill-climb (20 bags bootstrap, avec remplacement) poids : '
        + str({names[i]: int(w_counts[i]) for i in range(len(names)) if w_counts[i] > 0}))
    # stacking non negatif (Wey 2015) : le C-index est CONSTANT PAR MORCEAUX (gradient
    # nul -> SLSQP fige sur l'uniforme, verifie sur smoke). On optimise donc un
    # SURROGATE LISSE du C-index (paires comparables vues par une sigmoide),
    # puis on evalue le C exact des poids obtenus.
    Zm = np.column_stack([zs(OOF[nm].mean(0)) for nm in names])
    ii, jj = comparable_pairs(T, E)                     # evenement i avant j : s_i doit etre > s_j
    def smooth_obj(w):
        s = Zm @ w
        return -1.0 / (1.0 + np.exp(-10.0 * (s[ii] - s[jj]))).mean()   # -taux de concordance lisse
    # candidats de poids : uniforme + demarrages SLSQP (surrogate) + poids du hill-climb ;
    # on garde celui au meilleur C EXACT (le surrogate guide, le C tranche).
    starts = [np.full(len(names), 1 / len(names))]
    for x0 in ([0.7, *([0.3 / (len(names) - 1)] * (len(names) - 1))],
               [0.3 / len(names)] * len(names)):
        r_ = minimize(smooth_obj, np.asarray(x0), method='SLSQP',
                      bounds=[(0, 1)] * len(names), constraints={'type': 'eq', 'fun': lambda w: w.sum() - 1},
                      options={'maxiter': 300, 'ftol': 1e-10})
        starts.append(r_.x)
    hc_norm = w_counts / (w_counts.sum() or 1.0)
    starts.append(hc_norm)
    best_w, best_c = starts[0], -np.inf
    for w in starts:
        c_ = c_index(T, E, Zm @ w)
        if c_ > best_c: best_c, best_w = c_, w
    cand['STACK_W'] = Zm @ best_w
    LOG(f'  stacking Wey (surrogate lisse -> C exact) : C={best_c:.4f} '
        f'poids={ {nm: round(w, 3) for nm, w in zip(names, best_w) if w > 1e-6} }')
    # selection finale : 1-SE Nadeau-Bengio vs baseline EDA, puis plus simple a 1 SE du meilleur
    fold_c = {nm: np.array([c_index(T[te], E[te], cand[nm][te]) for r, tr, te in FR]) for nm in cand}
    base_c = fold_c[f'BASE_{bcox}+{baft}']
    rows = [{'candidat': nm, 'C': fold_c[nm].mean(),
             'delta_vs_base': (fold_c[nm] - base_c).mean(),
             'se_nb_base': nb_se(fold_c[nm] - base_c, n_tr, n_te)} for nm in cand]
    df = pd.DataFrame(rows).sort_values('C', ascending=False).reset_index(drop=True)
    se_best = nb_se(fold_c[df.iloc[0]['candidat']] - fold_c[df.iloc[1]['candidat']], n_tr, n_te)
    elig = df[df['C'] >= df.iloc[0]['C'] - se_best].copy()
    simp = {'BASE': 0, 'MEAN': 1, 'FUSED': 2, 'HILL': 3, 'STACK': 4}
    elig['_s'] = elig['candidat'].map(lambda nm: next((v for k, v in simp.items() if nm.startswith(k)), 5))
    chosen = elig.sort_values('_s').iloc[0]['candidat']
    if chosen != f'BASE_{bcox}+{baft}':
        d = fold_c[chosen] - base_c
        if d.mean() <= nb_se(d, n_tr, n_te):
            chosen = f'BASE_{bcox}+{baft}'
            LOG('  le plus simple a 1-SE ne bat pas la baseline au-dela du bruit -> BASELINE retenue')
    df['retenu'] = df['candidat'] == chosen
    LOG(df.round(4).to_string(index=False))
    # ---- SONDE GROUPÉE registre→essai (Sitraka_Forler / Hossein Ahmadi) : la vraie
    # simulation du shift. La vue tranche ci-dessus classe les éligibles ENTRE ELLES
    # avec des modèles OOF qui les ont VUES à l'entraînement ; ici on entraîne sur les
    # patientes qu'un essai refuserait (ECOG>1/inconnu, n~187) et on score les éligibles
    # (n~959). ~len(names) fits sur 187 lignes = quelques secondes. Révèle quelles
    # compositions transfèrent, pas lesquelles optimisent le registre.
    elig_m = trial_eligible_mask(); inel_m = ~elig_m
    if inel_m.sum() >= 60 and elig_m.sum() >= 200:
        in_ix, el_ix = np.where(inel_m)[0], np.where(elig_m)[0]
        gs = {}
        for nm in names:
            _, kind, cfg = member_spec(nm, state)
            # TabPFN -> Xc (meme routing que cv_oof/fit_members_on, revue 25/12)
            X_in, X_el = (Xc, Xc) if kind == 'tabpfn_evt' else (Xr, Xr)
            gs[nm] = zs(fit_predict(X_in.iloc[in_ix], T[in_ix], E[in_ix], [X_el.iloc[el_ix]],
                                    kind, SEED + 77, cfg)[0])
        g_base = (gs[bcox] + gs[baft]) / 2
        c_g = lambda sc: c_index(T[el_ix], E[el_ix], sc)
        g_cand = {f'BASE_{bcox}+{baft}': g_base,
                  'MEAN_ALL': sum(gs[nm] for nm in names) / len(names),
                  'HILL_CLIMB': sum(w_counts[i] * gs[nm] for i, nm in enumerate(names)) / wsum,
                  'STACK_W': sum(best_w[i] * gs[nm] for i, nm in enumerate(names))}
        fp = state['done'].get('fusion', {}).get('params')
        if fp:
            tau = 730
            G = ipcw_weights_km(T[in_ix], E[in_ix], tau)
            keepm = ~((T[in_ix] <= tau) & (E[in_ix] == 0))
            y_bin = ((T[in_ix] <= tau) & (E[in_ix] == 1)).astype(float)
            wts = np.where(y_bin == 1, 1.0 / np.maximum(G, 1e-3), 1.0)
            ds = lgb.Dataset(Xr.values[in_ix][keepm], label=y_bin[keepm], weight=wts[keepm])
            bst = lgb.train(dict(objective='binary', num_leaves=15, learning_rate=0.05,
                                min_data_in_leaf=20, feature_fraction=0.5, bagging_fraction=0.7,
                                bagging_freq=1, verbosity=-1, seed=SEED), ds, 300)
            yv = np.clip(bst.predict(Xr.values[el_ix]), 1e-3, 1 - 1e-3)
            x_rank = stats.rankdata(g_cand['MEAN_ALL']) / len(el_ix)
            g_cand['FUSED'] = (1 - yv ** fp['a']) * x_rank ** fp['b'] + yv
        df_g = pd.DataFrame([{'candidat': nm, 'C_groupe': c_g(sc), 'd_vs_base': c_g(sc) - c_g(g_base)}
                             for nm, sc in g_cand.items()]).sort_values('C_groupe', ascending=False)
        LOG(f'  [sonde groupée] train {len(in_ix)} non-éligibles -> score {len(el_ix)} éligibles :')
        LOG(df_g.round(4).to_string(index=False))
        # seuil d'alerte SE-based (revue 25/12 : 0.01 en dur ne tenait pas compte du
        # bruit a n=187 train ; approximation binomiale sur paires comparables, non-iid
        # assumée — c'est un diagnostic, pas un test formel)
        ii_e, jj_e = comparable_pairs(T[el_ix], E[el_ix])
        c_gb = c_g(g_base)
        se_bin = max((c_gb * (1 - c_gb) / max(len(ii_e), 1)) ** 0.5, 1e-4)
        if chosen in g_cand and c_g(g_cand[chosen]) < c_gb - se_bin:
            LOG(f'  [ALERTE transfert] le retenu ({chosen}) PERD {c_gb - c_g(g_cand[chosen]):+.4f} '
                f'vs baseline sur la sonde groupée (SE~{se_bin:.4f}) : profil « gain CV-only » — la '
                'soumission B (compact) est le bras qui couvre ce risque. NB n=187 : part du gap = '
                'taille d échantillon, pas seulement shift (Sitraka_Forler le notait lui-même).')
        state['done']['ensemble_grouped_probe'] = df_g.to_dict('records')
    state['done']['ensemble'] = {'chosen': chosen, 'bcox': bcox, 'baft': baft, 'members': names,
                                 'table': df.to_dict('records'),
                                 'hill_w': {names[i]: float(w_counts[i]) for i in range(len(names))},
                                 'stack_w': {nm: float(w) for nm, w in zip(names, best_w)}}
    save_state(state)
    return state

# ---------------------------------------------------------------- STAGE 4 : fit final multi-seed + double soumission
def member_spec(nm, state):
    '''Retrouve (famille, kind, cfg) d'un membre a partir de son nom + state.'''
    if nm.endswith('_best'):
        fam = nm[:-5]
        return fam, FAMILIES[fam]['kind'], state['done'][f'search_{fam}']['cfg']
    return nm, {'cox_eda': 'xgb_cox', 'aft_eda': 'xgb_aft'}[nm], {}

def fit_members_on(nm_list, Xdf, Xte_df, n_seeds, state):
    '''Refit multi-seed de chaque membre sur TOUT le train ; renvoie {nm: scores test z-moyennes}.
    TabPFN membre -> toujours Xc/Xc_test (panel compact, cf. docstring) quelle que soit
    la matrice du bras en cours (full/safe/compact).'''
    out = {}
    for nm in nm_list:
        _, kind, cfg = member_spec(nm, state)
        X_m, Xte_m = (Xc, Xc_test) if kind == 'tabpfn_evt' else (Xdf, Xte_df)
        acc = np.zeros(len(Xte_m))
        for s in range(n_seeds):
            pr = fit_predict(X_m, T, E, [Xte_m], kind, SEED + 3000 + s, cfg)[0]
            acc += zs(pr)
        out[nm] = acc / n_seeds
        LOG(f'  [final] {nm} ({kind}) x{n_seeds} seeds -> scores test prets')
    return out

def needed_members(chosen, names, ens_d):
    '''Membres reellement utiles pour le candidat choisi — on ne refitte QUE ceux-la.'''
    if chosen.startswith('BASE_'):
        return [ens_d['bcox'], ens_d['baft']]
    if chosen in ('MEAN_ALL', 'FUSED'):
        return list(names)
    if chosen == 'HILL_CLIMB':
        return [k for k, v in ens_d['hill_w'].items() if v > 0]
    if chosen == 'STACK_W':
        return [k for k, v in ens_d['stack_w'].items() if v > 1e-6]
    return [chosen]

def stage_final(state):
    nrep = A.repeats_final
    ens = state['done'].get('ensemble')
    assert ens, 'stage ensemble manquant — lancez --stage all'
    chosen, names = ens['chosen'], ens['members']
    need = needed_members(chosen, names, ens)
    LOG(f'STAGE FINAL : candidat {chosen} | membres utiles {len(need)}/{len(names)} | '
        f'fit {A.seeds_final} seeds | confirmation {nrep}x{N_SPLITS}')
    # OOF de confirmation (cache) pour l'audit du candidat
    OOF = {}
    for nm in names:
        fam, kind, cfg = member_spec(nm, state)
        OOF[nm] = cv_oof(nm, kind, cfg, nrep)[0]
    pev = np.array(state['done'].get('fusion', {}).get('pev', [0.5] * n)) \
        if state['done'].get('fusion', {}).get('pev') else None
    cand, bcox, baft = build_candidates(OOF, pev, state['done'].get('fusion', {}).get('params'))
    ens_d = state['done']['ensemble']
    if chosen == 'HILL_CLIMB':
        wsum = sum(ens_d['hill_w'].values()) or 1.0
        sel_oof = sum(ens_d['hill_w'][k] * zs(OOF[k].mean(0)) for k in names if ens_d['hill_w'][k] > 0) / wsum
    elif chosen == 'STACK_W':
        sel_oof = sum(ens_d['stack_w'][k] * zs(OOF[k].mean(0)) for k in names if ens_d['stack_w'][k] > 1e-6)
    elif chosen.startswith('BASE_'):
        sel_oof = cand[f'BASE_{bcox}+{baft}']
    else:
        sel_oof = cand[chosen]
    cand[chosen] = sel_oof                      # pour l'audit ci-dessous
    # scores test : refit multi-seed des membres UTILES seulement.
    # - full (Xr) : strate ST2 + base du hedge ST1 — seeds complets.
    # - compact (Xc, ~105 features cliniques) : strate ST1 de la soumission B — lecon
    #   ajuarez93 (OOF egal, +0.02 public avec le compact : les agregats de visites
    #   "decrivent le systeme de soin, pas la patiente").
    # - ST1-safe (sans protocolaires) : hedge A.
    # Les deux bras hedge sont des assurances : 10 seeds suffisent a les stabiliser
    # (le rang du membre converge bien avant 40 seeds) — sinon need x 40 x 3 matrices
    # = 960 fits plein-train, ce qui annulait l'economie du fit selectif (revue 25/12).
    seeds_hedge = max(3, min(A.seeds_final, 10))
    te_full = fit_members_on(need, Xr, Xr_test, A.seeds_final, state)
    te_compact = fit_members_on(need, Xc, Xc_test, seeds_hedge, state)
    te_safe = fit_members_on(need, Xr_st1, Xr_test_st1, seeds_hedge, state)
    LOG(f'  [final] cout : {len(need)} membres x ({A.seeds_final}+{seeds_hedge}+{seeds_hedge}) seeds '
        f'(full+2 hedges) = {len(need) * (A.seeds_final + 2 * seeds_hedge)} fits')

    def compose(nm, te_scores, pev_te=None):
        if nm.startswith('BASE_'):
            return (te_scores[ens['bcox']] + te_scores[ens['baft']]) / 2
        if nm == 'MEAN_ALL':
            return sum(te_scores[k] for k in names) / len(names)
        if nm == 'FUSED':
            fp = state['done']['fusion']['params']
            ens_te = sum(te_scores[k] for k in names) / len(names)
            x_rank = stats.rankdata(ens_te) / len(ens_te)
            yv = np.clip(pev_te, 1e-3, 1 - 1e-3)
            return (1 - yv ** fp['a']) * x_rank ** fp['b'] + yv
        if nm == 'HILL_CLIMB':
            wsum = sum(ens['hill_w'].values()) or 1.0
            return sum(ens['hill_w'][k] * te_scores[k] for k in names if ens['hill_w'][k] > 0) / wsum
        if nm == 'STACK_W':
            return sum(ens['stack_w'][k] * te_scores[k] for k in names if ens['stack_w'][k] > 1e-6)
        return te_scores[nm]
    # P(evenement<tau) IPCW refitte sur TOUT le train, applique au test (full + ST1-safe + compact)
    pev_te, pev_te_safe, pev_te_compact = None, None, None
    if chosen == 'FUSED':
        tau = 730
        for Xdf, Xte_df, slot in [(Xr, Xr_test, 'full'), (Xr_st1, Xr_test_st1, 'safe'), (Xc, Xc_test, 'compact')]:
            G = ipcw_weights_km(T, E, tau)
            keepm = ~((T <= tau) & (E == 0))
            y_bin = ((T <= tau) & (E == 1)).astype(float)
            wts = np.where(y_bin == 1, 1.0 / np.maximum(G, 1e-3), 1.0)
            ds = lgb.Dataset(Xdf.values[keepm], label=y_bin[keepm], weight=wts[keepm])
            bst = lgb.train(dict(objective='binary', num_leaves=15, learning_rate=0.05,
                                min_data_in_leaf=20, feature_fraction=0.5, bagging_fraction=0.7,
                                bagging_freq=1, verbosity=-1, seed=SEED), ds, 300)
            if slot == 'full': pev_te = bst.predict(Xte_df.values)
            elif slot == 'safe': pev_te_safe = bst.predict(Xte_df.values)
            else: pev_te_compact = bst.predict(Xte_df.values)
        LOG(f'  P(evenement<{tau}) IPCW refitte sur tout le train (full + ST1-safe + compact)')
    sc_test = compose(chosen, te_full, pev_te)
    sc_test_st1 = compose(chosen, te_safe, pev_te_safe)
    # soumission B : la strate ST1 prend le modele COMPACT (Xc) — la variante
    # la plus documentee pour le transfert registre->essai (ajuarez93 v3).
    sc_test_compact = compose(chosen, te_compact, pev_te_compact)
    # audit : direction + pas de NaN (l'OOF du candidat sur les memes folds)
    sel_oof = cand[chosen]
    c_pos = c_index(T, E, sel_oof)
    rho = stats.spearmanr(sel_oof[E == 1], T[E == 1]).statistic
    LOG(f'[audit] C OOF candidat = {c_pos:.4f} | Spearman(score, temps | evenements) = {rho:.3f} (doit etre < 0)')
    assert rho < 0, 'direction inversee'
    assert not np.isnan(sc_test).any() and not np.isnan(sc_test_st1).any()
    assert not np.isnan(sc_test_compact).any(), 'NaN dans les scores du panel compact'
    # soumission A (hedge 50/50 complet x sans-proto sur ST1) + B (strate ST1 = modele
    # COMPACT, lecon ajuarez93 : a OOF egal le clinique compact transfere mieux, +0.02 public).
    sub = pd.read_csv(SAMPLE_SUB); id_col, pred_col = sub.columns[0], sub.columns[1]
    is_st1 = te_static.set_index(ID)[DOM].astype(str).isin(['1', '1.0']).reindex(Xr_test.index).fillna(False) \
        if DOM in te_static.columns else pd.Series(False, index=Xr_test.index)
    s_te = pd.Series(sc_test, index=Xr_test.index)
    s_st1 = pd.Series(sc_test_st1, index=Xr_test.index)
    s_a = pd.Series(np.where(is_st1.values, 0.5 * (s_st1.values + s_te.values), s_te.values), index=Xr_test.index)
    s_compact = pd.Series(sc_test_compact, index=Xr_test.index)
    s_b = pd.Series(np.where(is_st1.values, s_compact.values, s_te.values), index=Xr_test.index)
    for name, svals in [('submission.csv', s_a), ('submission_st1safe.csv', s_b)]:
        out = sub.copy()
        out[pred_col] = svals.reindex(out[id_col]).values if out[id_col].isin(svals.index).all() else svals.values
        assert out[pred_col].notna().all()
        path = os.path.join(OUT_DIR, name)
        out.to_csv(path, index=False)
        LOG(f'  soumission ecrite : {path} {out.shape} (ST1 : {int(is_st1.sum())} patientes)')
    state['done']['final'] = {'chosen': chosen, 'c_oof': c_pos, 'seeds': A.seeds_final,
                              'spearman': float(rho), 'when': time.strftime('%Y-%m-%d %H:%M')}
    save_state(state)
    LOG('manifeste complet : ' + os.path.join(CACHE, 'state.json'))
    return state

# ---------------------------------------------------------------- main
if __name__ == '__main__':
    st = load_state()
    if A.stage == 'report':
        print(json.dumps(st, indent=1)[:6000]); sys.exit(0)
    stages = ['search', 'fuse', 'ensemble', 'final'] if A.stage == 'all' else [A.stage]
    if A.force:
        # purge les stages done concernes (les caches OOF adreses par contenu restent valides).
        # ATTENTION mapping : stage 'fuse' sauve sa cle d'etat sous 'fusion' (sinon --force
        # --stage fuse purgait une cle inexistante et le stage restait saute — bug revue 25/12).
        KEY = {'fuse': 'fusion'}
        for s in stages:
            st['done'].pop(KEY.get(s, s), None)
            if s == 'search':
                for fam in FAMILIES: st['done'].pop(f'search_{fam}', None)
        save_state(st)
    if 'search' in stages:
        missing = [fam for fam in FAMILIES if f'search_{fam}' not in st['done']]
        if not missing and not A.force:
            LOG('search deja fait (state.json) — ignore ; --force pour refaire')
            stages = [s for s in stages if s != 'search']
    if 'search' in stages:
        st = stage_search(st)
    pev = None
    OOF = None
    if 'fuse' in stages:
        st, OOF, pev = stage_fuse(st)
    if 'ensemble' in stages:
        if OOF is None:
            nrep = A.repeats_final
            OOF = {}
            for fam, spec in FAMILIES.items():
                d = st['done'].get(f'search_{fam}')
                if d: OOF[f'{fam}_best'] = cv_oof(f'{fam}_best', spec['kind'], d['cfg'], nrep)[0]
            for nm, kind in [('cox_eda', 'xgb_cox'), ('aft_eda', 'xgb_aft')]:
                OOF[nm] = cv_oof(nm, kind, {}, nrep)[0]
            if st['done'].get('fusion', {}).get('pev'):
                pev = np.array(st['done']['fusion']['pev'])
        if out_of_time() and 'final' in stages:
            LOG('budget --hours atteint avant ensemble/final — reprendre avec --stage ensemble')
            stages = [s for s in stages if s not in ('ensemble', 'final')]
        if 'ensemble' in stages:          # re-conditionné : le filtre budget ci-dessus doit s'appliquer
            st = stage_ensemble(st, OOF, pev)
    if 'final' in stages:
        st = stage_final(st)
    LOG('TERMINE. Etapes done : ' + ', '.join(st['done'].keys()))

