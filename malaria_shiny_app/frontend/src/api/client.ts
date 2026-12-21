/** Client API — fichiers JSON statiques servis par Vite depuis public/api/ */

const BASE = "/api";

async function fetchJson<T>(url: string): Promise<T> {
  const res = await fetch(`${BASE}${url}`);
  if (!res.ok) throw new Error(`API error ${res.status}: ${url}`);
  return res.json();
}

// ── Types ───────────────────────────────────────────────────────────────────

export interface Summary {
  cas: number;
  deces: number;
  hop: number;
  tpr: number | null;
  districts: number;
  periode: string;
  n_observations: number;
}

export interface CasRow {
  date: string;
  district_id: string;
  district_nom: string;
  region_nom: string;
  cas_confirmes: number;
  cas_testes: number;
  cas_hospitalises: number;
  deces: number;
  tpr: number | null;
  sexe: string;
  age_groupe: string;
}

export interface IncidencePoint {
  periode: string;
  valeur: number;
}

export interface RtPoint {
  t_end: number;
  Rt_mean: number;
  Rt_lower: number;
  Rt_upper: number;
  Rt_median: number;
  date: string;
}

export interface FarringtonPoint {
  semaine: number;
  observes: number;
  attendus: number;
  seuil: number;
  alerte: boolean;
  p_value: number | null;
}

export interface DistrictRow {
  district_nom: string;
  region_nom: string;
  cas: number;
  tests: number;
  deces: number;
  hop: number;
}

export interface Comparaison {
  periode_cur: string;
  periode_prec: string;
  cur: { cas: number; deces: number; hop: number };
  prec: { cas: number; deces: number; hop: number };
  cas_change: number | null;
  deces_change: number | null;
  hop_change: number | null;
}

export interface InterAnneesPoint {
  annee: number;
  semaine: number;
  cas: number;
}

export interface Alerte {
  date: string;
  district_nom: string;
  cas_confirmes: number;
  deces: number;
  niveau: string;
}

// ── Endpoints (fichiers JSON statiques servis par Vite) ─────────────────────

export const api = {
  summary: () => fetchJson<Summary>("/summary.json"),
  cas: () => fetchJson<CasRow[]>("/cas.json"),
  incidence: () => fetchJson<IncidencePoint[]>("/incidence.json"),
  rt: () => fetchJson<RtPoint[]>("/rt.json"),
  farrington: () => fetchJson<FarringtonPoint[]>("/farrington.json"),
  districts: () => fetchJson<DistrictRow[]>("/districts.json"),
  alertes: () => fetchJson<Alerte[]>("/alertes.json"),
  comparaison: () => fetchJson<Comparaison>("/comparaison.json"),
  interAnnees: () => fetchJson<InterAnneesPoint[]>("/inter_annees.json"),
};
