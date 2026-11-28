import { useEffect, useState } from "react";
import {
  Activity,
  TrendingUp,
  TrendingDown,
  Bug,
  HeartPulse,
  Hospital,
  TestTube,
  AlertTriangle,
  Loader2,
  MapPin,
  FileText,
  BarChart3,
  PieChart,
  Calculator,
  Microscope,
  Database,
  Settings,
  ExternalLink,
  FlaskConical,
  LineChart as LineChartIcon,
  Scale,
  ClipboardList,
  ShieldAlert,
} from "lucide-react";
import {
  ResponsiveContainer,
  LineChart,
  Line,
  XAxis,
  YAxis,
  CartesianGrid,
  Tooltip,
  Legend,
  BarChart,
  Bar,
  AreaChart,
  Area,
  ReferenceLine,
} from "recharts";
import { api } from "./api/client";
import type {
  Summary,
  IncidencePoint,
  Comparaison,
  InterAnneesPoint,
  DistrictRow,
  Alerte,
  RtPoint,
  FarringtonPoint,
} from "./api/client";

// ── Hook générique ───────────────────────────────────────────────────────────
function useApi<T>(fetcher: () => Promise<T>, deps: unknown[] = []) {
  const [data, setData] = useState<T | null>(null);
  const [loading, setLoading] = useState(true);
  const [error, setError] = useState<string | null>(null);
  useEffect(() => {
    let cancelled = false;
    setLoading(true);
    fetcher()
      .then((d) => { if (!cancelled) { setData(d); setLoading(false); } })
      .catch((e) => { if (!cancelled) { setError(e.message); setLoading(false); } });
    return () => { cancelled = true; };
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, deps);
  return { data, loading, error };
}

// ── Navigation vers les modules Shiny ────────────────────────────────────────
const shinyModules = [
  { label: "Épidémiologie", icon: Activity, href: "http://127.0.0.1:3839/#shiny-tab-epidemio", desc: "Rt, canal OMS, Farrington, CUSUM" },
  { label: "TES", icon: FlaskConical, href: "http://127.0.0.1:3839/#shiny-tab-tes", desc: "Protocole OMS 2009.3, ITT/per-protocole" },
  { label: "TES KPIs", icon: LineChartIcon, href: "http://127.0.0.1:3839/#shiny-tab-tes_kpis", desc: "Kaplan-Meier, log-rank, observance" },
  { label: "Cas-Témoin", icon: Scale, href: "http://127.0.0.1:3839/#shiny-tab-cas_temoin", desc: "OR, Forest plot, ROC, E-value" },
  { label: "Longitudinales", icon: BarChart3, href: "http://127.0.0.1:3839/#shiny-tab-longitudinales", desc: "Incidence Poisson, IRR" },
  { label: "Transversales", icon: PieChart, href: "http://127.0.0.1:3839/#shiny-tab-transversales", desc: "Prévalence, DEFF" },
  { label: "Cartographie", icon: MapPin, href: "http://127.0.0.1:3839/#shiny-tab-carte_interactive", desc: "Carte interactive, INLA" },
  { label: "Prédictions ML", icon: Microscope, href: "http://127.0.0.1:3839/#shiny-tab-ml_predictions", desc: "RandomForest, XGBoost" },
  { label: "Rapports", icon: FileText, href: "http://127.0.0.1:3839/#shiny-tab-rapports", desc: "Word, PPTX, HTML" },
  { label: "Données", icon: Database, href: "http://127.0.0.1:3839/#shiny-tab-import", desc: "Import, qualité, audit" },
  { label: "Admin", icon: Settings, href: "http://127.0.0.1:3839/#shiny-tab-admin", desc: "Utilisateurs, logs" },
];

function Sidebar({ onNavigate }: { onNavigate: () => void }) {
  return (
    <aside className="fixed inset-y-0 left-0 w-64 bg-slate-900 text-white flex flex-col z-50">
      <div className="p-4 border-b border-slate-700">
        <div className="flex items-center gap-3">
          <div className="w-9 h-9 bg-red-600 rounded-lg flex items-center justify-center">
            <Activity className="w-5 h-5 text-white" />
          </div>
          <div>
            <h1 className="text-sm font-bold">Malaria AI</h1>
            <p className="text-xs text-slate-400">Decision System</p>
          </div>
        </div>
      </div>
      <nav className="flex-1 overflow-y-auto p-3 space-y-1">
        <p className="text-xs font-semibold text-slate-500 uppercase tracking-wider px-2 py-2">
          Dashboard React
        </p>
        <a href="#" className="flex items-center gap-3 px-3 py-2 rounded-lg bg-slate-800 text-white">
          <Activity className="w-4 h-4" />
          <span className="text-sm">Vue d'ensemble</span>
        </a>
        <p className="text-xs font-semibold text-slate-500 uppercase tracking-wider px-2 py-2 mt-4">
          Modules Shiny
        </p>
        {shinyModules.map((m) => (
          <a
            key={m.label}
            href={m.href}
            target="_blank"
            rel="noopener noreferrer"
            className="flex items-center gap-3 px-3 py-2 rounded-lg hover:bg-slate-800 group"
          >
            <m.icon className="w-4 h-4 text-slate-400 group-hover:text-blue-400" />
            <div className="flex-1">
              <span className="text-sm text-slate-200">{m.label}</span>
              <p className="text-xs text-slate-500">{m.desc}</p>
            </div>
            <ExternalLink className="w-3 h-3 text-slate-600 opacity-0 group-hover:opacity-100" />
          </a>
        ))}
      </nav>
    </aside>
  );
}

// ── Composants UI ────────────────────────────────────────────────────────────
function KpiCard({ label, value, icon: Icon, change, color }: {
  label: string; value: string | number; icon: React.ElementType;
  change?: number | null; color: string;
}) {
  const ch = change === undefined || change === null || Number.isNaN(change) ? null : change;
  return (
    <div className="bg-white rounded-2xl shadow-sm border border-gray-100 p-6 hover:shadow-md transition-shadow">
      <div className="flex items-center justify-between">
        <div className="w-12 h-12 rounded-xl flex items-center justify-center"
             style={{ backgroundColor: `${color}15` }}>
          <Icon className="w-6 h-6" style={{ color }} />
        </div>
        {ch !== null && (
          <div className="flex items-center gap-1">
            {ch > 0 ? <TrendingUp className="w-4 h-4 text-red-500" />
             : ch < 0 ? <TrendingDown className="w-4 h-4 text-green-500" /> : null}
            <span className={`text-sm font-medium ${ch > 0 ? "text-red-500" : ch < 0 ? "text-green-600" : "text-gray-400"}`}>
              {ch > 0 ? "+" : ""}{ch}%
            </span>
          </div>
        )}
      </div>
      <p className="mt-4 text-3xl font-bold text-gray-900">{value}</p>
      <p className="text-sm text-gray-500 mt-1">{label}</p>
    </div>
  );
}

function Section({ title, icon: Icon, children }: {
  title: string; icon: React.ElementType; children: React.ReactNode;
}) {
  return (
    <div className="bg-white rounded-2xl shadow-sm border border-gray-100 p-6">
      <h3 className="font-semibold text-gray-900 mb-4 flex items-center gap-2">
        <Icon className="w-5 h-5 text-blue-600" />
        {title}
      </h3>
      {children}
    </div>
  );
}

function LoadingSpinner() {
  return (
    <div className="flex items-center justify-center py-12">
      <Loader2 className="w-8 h-8 text-blue-500 animate-spin" />
    </div>
  );
}

// ── App principale ───────────────────────────────────────────────────────────

export default function App() {
  const { data: summary } = useApi<Summary>(api.summary);
  const { data: comparaison } = useApi<Comparaison>(api.comparaison);
  const { data: incidence } = useApi<IncidencePoint[]>(() => api.incidence());
  const { data: rt } = useApi<RtPoint[]>(() => api.rt());
  const { data: farrington } = useApi<FarringtonPoint[]>(() => api.farrington());
  const { data: interAnnees } = useApi<InterAnneesPoint[]>(() => api.interAnnees());
  const { data: districts } = useApi<DistrictRow[]>(() => api.districts());
  const { data: alertes } = useApi<Alerte[]>(() => api.alertes());

  return (
    <div className="min-h-screen bg-gray-50">
      <Sidebar />

      {/* Header */}
      <header className="sticky top-0 z-40 bg-white border-b border-gray-200" style={{ marginLeft: "16rem" }}>
        <div className="px-6 py-4 flex items-center justify-between">
          <div>
            <h1 className="text-lg font-bold text-gray-900">Vue d'ensemble</h1>
            <p className="text-xs text-gray-500">Données en temps réel depuis R Plumber API</p>
          </div>
          <span className="inline-flex items-center gap-1.5 px-3 py-1 rounded-full bg-green-50 text-green-700 text-xs font-medium">
            <span className="w-2 h-2 bg-green-500 rounded-full animate-pulse" />
            API connectée
          </span>
        </div>
      </header>

      <main className="p-6 space-y-8" style={{ marginLeft: "16rem" }}>
        {/* ── KPIs ──────────────────────────────────────────────────────── */}
        {summary && (
          <div className="grid grid-cols-1 sm:grid-cols-2 lg:grid-cols-4 gap-6">
            <KpiCard label="Cas confirmés" value={summary.cas.toLocaleString()}
              icon={Bug} color="#ef4444" change={comparaison?.cas_change} />
            <KpiCard label="Décès" value={summary.deces.toLocaleString()}
              icon={HeartPulse} color="#f97316" change={comparaison?.deces_change} />
            <KpiCard label="Hospitalisations" value={summary.hop.toLocaleString()}
              icon={Hospital} color="#3b82f6" change={comparaison?.hop_change} />
            <KpiCard label="TPR (%)" value={summary.tpr !== null ? `${summary.tpr}%` : "N/D"}
              icon={TestTube} color="#10b981" />
          </div>
        )}

        {/* ── Résumé directionnel WER ────────────────────────────────────── */}
        {comparaison && comparaison.cas_change !== null && (
          <div className={`rounded-2xl p-6 border ${
            (comparaison.cas_change ?? 0) > 10 ? "bg-red-50 border-red-200"
            : (comparaison.cas_change ?? 0) < -10 ? "bg-green-50 border-green-200"
            : "bg-yellow-50 border-yellow-200"}`}>
            <h3 className="font-semibold text-gray-900 flex items-center gap-2">
              <FileText className="w-5 h-5" /> Résumé exécutif directionnel (standard WER OMS)
            </h3>
            <p className="mt-2 text-gray-700">
              {comparaison.cas_change > 10 ? "Les cas confirmés sont en HAUSSE SIGNIFICATIVE"
               : comparaison.cas_change > 0 ? "Les cas sont en légère hausse"
               : comparaison.cas_change < -10 ? "Les cas sont en BAISSE SIGNIFICATIVE"
               : "Les cas sont STABLE"}
              {" "}({comparaison.cas_change > 0 ? "+" : ""}{comparaison.cas_change ?? "—"}% vs période précédente).
            </p>
            <p className="text-sm text-gray-500 mt-1">
              Courant : {comparaison.periode_cur} | Précédent : {comparaison.periode_prec}
            </p>
          </div>
        )}

        {/* ── Incidence hebdomadaire ─────────────────────────────────────── */}
        <Section title="Incidence hebdomadaire des cas confirmés" icon={Activity}>
          {incidence ? (
            <ResponsiveContainer width="100%" height={320}>
              <AreaChart data={incidence}>
                <defs>
                  <linearGradient id="colorCas" x1="0" y1="0" x2="0" y2="1">
                    <stop offset="5%" stopColor="#ef4444" stopOpacity={0.15} />
                    <stop offset="95%" stopColor="#ef4444" stopOpacity={0} />
                  </linearGradient>
                </defs>
                <CartesianGrid strokeDasharray="3 3" stroke="#f0f0f0" />
                <XAxis dataKey="periode" tick={{ fontSize: 11 }} />
                <YAxis tick={{ fontSize: 11 }} />
                <Tooltip />
                <Area type="monotone" dataKey="valeur" stroke="#ef4444"
                      strokeWidth={2} fill="url(#colorCas)" />
              </AreaChart>
            </ResponsiveContainer>
          ) : <LoadingSpinner />}
        </Section>

        {/* ── Rt (Cori et al. 2013) ──────────────────────────────────────── */}
        {rt && rt.length > 0 && (
          <Section title="Nombre de reproduction effectif Rt (Cori et al. 2013)" icon={TrendingUp}>
            <ResponsiveContainer width="100%" height={320}>
              <LineChart data={rt}>
                <CartesianGrid strokeDasharray="3 3" stroke="#f0f0f0" />
                <XAxis dataKey="date" tick={{ fontSize: 11 }} />
                <YAxis tick={{ fontSize: 11 }} domain={[0, "auto"]} />
                <Tooltip />
                <ReferenceLine y={1} stroke="#ef4444" strokeDasharray="4 4"
                              label={{ value: "Rt = 1", position: "right", fontSize: 11 }} />
                <Line type="monotone" dataKey="Rt_mean" stroke="#3b82f6" strokeWidth={2}
                      dot={false} name="Rt" />
                <Line type="monotone" dataKey="Rt_lower" stroke="#93c5fd" strokeWidth={1}
                      dot={false} name="IC inf" />
                <Line type="monotone" dataKey="Rt_upper" stroke="#93c5fd" strokeWidth={1}
                      dot={false} name="IC sup" />
                <Legend />
              </LineChart>
            </ResponsiveContainer>
          </Section>
        )}

        {/* ── Farrington (détection d'épidémies) ─────────────────────────── */}
        {farrington && farrington.length > 0 && (
          <Section title="Détection Farrington (GLM OMS) — seuil 97.5%" icon={ShieldAlert}>
            <ResponsiveContainer width="100%" height={320}>
              <BarChart data={farrington}>
                <CartesianGrid strokeDasharray="3 3" stroke="#f0f0f0" />
                <XAxis dataKey="semaine" tick={{ fontSize: 11 }} />
                <YAxis tick={{ fontSize: 11 }} />
                <Tooltip />
                <Bar dataKey="observes" name="Observés" fill="#3b82f6" radius={[4, 4, 0, 0]} />
                <Line type="monotone" dataKey="seuil" stroke="#ef4444" strokeWidth={2}
                      dot={false} name="Seuil 97.5%" />
                <Line type="monotone" dataKey="attendus" stroke="#10b981" strokeWidth={1.5}
                      dot={false} name="Attendus" />
                <Legend />
              </BarChart>
            </ResponsiveContainer>
          </Section>
        )}

        {/* ── Comparaison inter-années ───────────────────────────────────── */}
        {interAnnees && interAnnees.length > 0 && (
          <Section title="Comparaison inter-années (3 dernières années)" icon={LineChartIcon}>
            <ResponsiveContainer width="100%" height={320}>
              <LineChart data={interAnnees}>
                <CartesianGrid strokeDasharray="3 3" stroke="#f0f0f0" />
                <XAxis dataKey="semaine" tick={{ fontSize: 11 }} />
                <YAxis tick={{ fontSize: 11 }} />
                <Tooltip />
                <Legend />
                {[...new Set(interAnnees.map((d) => d.annee))].map((annee, idx) => (
                  <Line key={annee}
                    dataKey="cas" data={interAnnees.filter((d) => d.annee === annee)}
                    name={String(annee)} stroke={["#3b82f6", "#f97316", "#ef4444"][idx % 3]}
                    strokeWidth={2} dot={false} />
                ))}
              </LineChart>
            </ResponsiveContainer>
          </Section>
        )}

        {/* ── Top districts ──────────────────────────────────────────────── */}
        {districts && districts.length > 0 && (
          <Section title="Top districts — cas confirmés" icon={MapPin}>
            <ResponsiveContainer width="100%" height={Math.max(280, districts.length * 45)}>
              <BarChart data={districts} layout="vertical">
                <CartesianGrid strokeDasharray="3 3" stroke="#f0f0f0" />
                <XAxis type="number" tick={{ fontSize: 11 }} />
                <YAxis type="category" dataKey="district_nom" tick={{ fontSize: 11 }} width={140} />
                <Tooltip />
                <Bar dataKey="cas" fill="#ef4444" radius={[0, 4, 4, 0]} />
              </BarChart>
            </ResponsiveContainer>
          </Section>
        )}

        {/* ── Alertes ────────────────────────────────────────────────────── */}
        {alertes && alertes.length > 0 && (
          <Section title="Alertes épidémiologiques" icon={AlertTriangle}>
            <div className="grid grid-cols-1 sm:grid-cols-2 gap-3">
              {alertes.slice(0, 10).map((a, i) => (
                <div key={i} className={`p-4 rounded-xl border ${
                  a.niveau === "critique" ? "bg-red-50 border-red-200"
                  : "bg-orange-50 border-orange-200"}`}>
                  <div className="flex items-center justify-between">
                    <div className="flex items-center gap-2">
                      <MapPin className="w-4 h-4 text-gray-400" />
                      <span className="font-medium text-gray-900">{a.district_nom}</span>
                    </div>
                    <span className={`px-2.5 py-0.5 rounded-full text-xs font-medium ${
                      a.niveau === "critique" ? "bg-red-100 text-red-700"
                      : "bg-orange-100 text-orange-700"}`}>
                      {a.niveau}
                    </span>
                  </div>
                  <p className="text-sm text-gray-600 mt-1">
                    {a.cas_confirmes} cas — {a.deces} décès ({a.date})
                  </p>
                </div>
              ))}
            </div>
          </Section>
        )}
      </main>
    </div>
  );
}
