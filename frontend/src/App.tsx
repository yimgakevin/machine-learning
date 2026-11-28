import { useEffect, useState } from "react";
import {
  Activity,
  TrendingUp,
  TrendingDown,
  Users,
  HeartPulse,
  Hospital,
  TestTube,
  AlertTriangle,
  Loader2,
  Bug,
  MapPin,
  FileText,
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
} from "recharts";
import { api } from "./api/client";
import type {
  Summary,
  IncidencePoint,
  Comparaison,
  InterAnneesPoint,
  DistrictRow,
  Alerte,
} from "./api/client";

// ── Hook générique de fetching ──────────────────────────────────────────────
function useApi<T>(fetcher: () => Promise<T>, deps: unknown[] = []) {
  const [data, setData] = useState<T | null>(null);
  const [loading, setLoading] = useState(true);
  const [error, setError] = useState<string | null>(null);

  useEffect(() => {
    let cancelled = false;
    setLoading(true);
    fetcher()
      .then((d) => {
        if (!cancelled) {
          setData(d);
          setLoading(false);
        }
      })
      .catch((e) => {
        if (!cancelled) {
          setError(e.message);
          setLoading(false);
        }
      });
    return () => {
      cancelled = true;
    };
    // eslint-disable-next-line react-hooks/exhaustive-deps
  }, deps);

  return { data, loading, error };
}

// ── Composants UI ────────────────────────────────────────────────────────────

function KpiCard({
  label,
  value,
  icon: Icon,
  change,
  color,
}: {
  label: string;
  value: string | number;
  icon: React.ElementType;
  change?: number | null;
  color: string;
}) {
  const changeDisplay =
    change === undefined || change === null || Number.isNaN(change)
      ? null
      : change;

  return (
    <div className="bg-white rounded-2xl shadow-sm border border-gray-100 p-6 hover:shadow-md transition-shadow">
      <div className="flex items-center justify-between">
        <div
          className="w-12 h-12 rounded-xl flex items-center justify-center"
          style={{ backgroundColor: `${color}15` }}
        >
          <Icon className="w-6 h-6" style={{ color }} />
        </div>
        {changeDisplay !== null && (
          <div className="flex items-center gap-1">
            {changeDisplay > 0 ? (
              <TrendingUp className="w-4 h-4 text-red-500" />
            ) : changeDisplay < 0 ? (
              <TrendingDown className="w-4 h-4 text-green-500" />
            ) : null}
            <span
              className={`text-sm font-medium ${
                changeDisplay > 0
                  ? "text-red-500"
                  : changeDisplay < 0
                    ? "text-green-600"
                    : "text-gray-400"
              }`}
            >
              {changeDisplay > 0 ? "+" : ""}
              {changeDisplay}%
            </span>
          </div>
        )}
      </div>
      <p className="mt-4 text-3xl font-bold text-gray-900">{value}</p>
      <p className="text-sm text-gray-500 mt-1">{label}</p>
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

// ── Page principale ──────────────────────────────────────────────────────────

export default function App() {
  const { data: summary, loading: loadingSummary } = useApi<Summary>(
    api.summary
  );
  const { data: comparaison } = useApi<Comparaison>(api.comparaison);
  const { data: incidence } = useApi<IncidencePoint[]>(
    () => api.incidence("week"),
    []
  );
  const { data: interAnnees } = useApi<InterAnneesPoint[]>(
    () => api.interAnnees(3),
    []
  );
  const { data: districts } = useApi<DistrictRow[]>(api.districts);
  const { data: alertes } = useApi<Alerte[]>(api.alertes);

  return (
    <div className="min-h-screen bg-gray-50">
      {/* ── Header ────────────────────────────────────────────────────────── */}
      <header className="bg-white border-b border-gray-200 sticky top-0 z-40">
        <div className="max-w-7xl mx-auto px-4 sm:px-6 lg:px-8 py-4 flex items-center justify-between">
          <div className="flex items-center gap-3">
            <div className="w-10 h-10 bg-red-600 rounded-xl flex items-center justify-center">
              <Activity className="w-6 h-6 text-white" />
            </div>
            <div>
              <h1 className="text-lg font-bold text-gray-900">
                Malaria AI Decision System
              </h1>
              <p className="text-xs text-gray-500">
                Surveillance épidémiologique — Rang mondial
              </p>
            </div>
          </div>
          <div className="flex items-center gap-3">
            <span className="inline-flex items-center gap-1.5 px-3 py-1 rounded-full bg-green-50 text-green-700 text-xs font-medium">
              <span className="w-2 h-2 bg-green-500 rounded-full animate-pulse" />
              API connectée
            </span>
          </div>
        </div>
      </header>

      <main className="max-w-7xl mx-auto px-4 sm:px-6 lg:px-8 py-8 space-y-8">
        {/* ── KPIs avec comparaison de périodes ──────────────────────────── */}
        {loadingSummary ? (
          <LoadingSpinner />
        ) : summary ? (
          <div className="grid grid-cols-1 sm:grid-cols-2 lg:grid-cols-4 gap-6">
            <KpiCard
              label="Cas confirmés"
              value={summary.cas.toLocaleString()}
              icon={Bug}
              color="#ef4444"
              change={comparaison?.cas_change}
            />
            <KpiCard
              label="Décès"
              value={summary.deces.toLocaleString()}
              icon={HeartPulse}
              color="#f97316"
              change={comparaison?.deces_change}
            />
            <KpiCard
              label="Hospitalisations"
              value={summary.hop.toLocaleString()}
              icon={Hospital}
              color="#3b82f6"
              change={comparaison?.hop_change}
            />
            <KpiCard
              label="TPR (%)"
              value={summary.tpr !== null ? `${summary.tpr}%` : "N/D"}
              icon={TestTube}
              color="#10b981"
            />
          </div>
        ) : null}

        {/* ── Résumé exécutif directionnel ──────────────────────────────── */}
        {comparaison && comparaison.cas_change !== null && (
          <div
            className={`rounded-2xl p-6 ${
              (comparaison.cas_change ?? 0) > 10
                ? "bg-red-50 border-red-200"
                : (comparaison.cas_change ?? 0) < -10
                  ? "bg-green-50 border-green-200"
                  : "bg-yellow-50 border-yellow-200"
            } border`}
          >
            <h3 className="font-semibold text-gray-900 flex items-center gap-2">
              <FileText className="w-5 h-5" />
              Résumé exécutif directionnel (standard WER OMS)
            </h3>
            <p className="mt-2 text-gray-700">
              {comparaison.cas_change > 10
                ? "Les cas confirmés sont en HAUSSE SIGNIFICATIVE"
                : comparaison.cas_change > 0
                  ? "Les cas sont en légère hausse"
                  : comparaison.cas_change < -10
                    ? "Les cas sont en BAISSE SIGNIFICATIVE"
                    : "Les cas sont STABLE"}{" "}
              ({comparaison.cas_change > 0 ? "+" : ""}
              {comparaison.cas_change ?? "—"}% vs période précédente).
            </p>
            <p className="text-sm text-gray-500 mt-1">
              Période courante : {comparaison.periode_cur} | Précédente :{" "}
              {comparaison.periode_prec}
            </p>
          </div>
        )}

        {/* ── Courbe d'incidence ────────────────────────────────────────── */}
        <div className="bg-white rounded-2xl shadow-sm border border-gray-100 p-6">
          <h3 className="font-semibold text-gray-900 mb-4">
            Incidence hebdomadaire des cas confirmés
          </h3>
          {incidence ? (
            <ResponsiveContainer width="100%" height={350}>
              <LineChart data={incidence}>
                <CartesianGrid strokeDasharray="3 3" stroke="#f0f0f0" />
                <XAxis dataKey="periode" tick={{ fontSize: 12 }} />
                <YAxis tick={{ fontSize: 12 }} />
                <Tooltip />
                <Line
                  type="monotone"
                  dataKey="valeur"
                  stroke="#ef4444"
                  strokeWidth={2}
                  dot={false}
                />
              </LineChart>
            </ResponsiveContainer>
          ) : (
            <LoadingSpinner />
          )}
        </div>

        {/* ── Comparaison inter-années ───────────────────────────────────── */}
        {interAnnees && interAnnees.length > 0 && (
          <div className="bg-white rounded-2xl shadow-sm border border-gray-100 p-6">
            <h3 className="font-semibold text-gray-900 mb-4">
              Comparaison inter-années (3 dernières années)
            </h3>
            <ResponsiveContainer width="100%" height={350}>
              <LineChart data={interAnnees}>
                <CartesianGrid strokeDasharray="3 3" stroke="#f0f0f0" />
                <XAxis dataKey="semaine" tick={{ fontSize: 12 }} />
                <YAxis tick={{ fontSize: 12 }} />
                <Tooltip />
                <Legend />
                {[...new Set(interAnnees.map((d) => d.annee))].map(
                  (annee, idx) => (
                    <Line
                      key={annee}
                      dataKey="cas"
                      data={interAnnees.filter((d) => d.annee === annee)}
                      name={String(annee)}
                      stroke={
                        ["#3b82f6", "#f97316", "#ef4444"][idx % 3]
                      }
                      strokeWidth={2}
                      dot={false}
                    />
                  )
                )}
              </LineChart>
            </ResponsiveContainer>
          </div>
        )}

        {/* ── Districts top 10 ──────────────────────────────────────────── */}
        {districts && districts.length > 0 && (
          <div className="bg-white rounded-2xl shadow-sm border border-gray-100 p-6">
            <h3 className="font-semibold text-gray-900 mb-4">
              Top 10 districts — cas confirmés
            </h3>
            <ResponsiveContainer width="100%" height={400}>
              <BarChart
                data={districts.slice(0, 10)}
                layout="vertical"
              >
                <CartesianGrid strokeDasharray="3 3" stroke="#f0f0f0" />
                <XAxis type="number" tick={{ fontSize: 12 }} />
                <YAxis
                  type="category"
                  dataKey="district_nom"
                  tick={{ fontSize: 12 }}
                  width={140}
                />
                <Tooltip />
                <Bar dataKey="cas" fill="#ef4444" radius={[0, 4, 4, 0]} />
              </BarChart>
            </ResponsiveContainer>
          </div>
        )}

        {/* ── Alertes ────────────────────────────────────────────────────── */}
        {alertes && alertes.length > 0 && (
          <div className="bg-white rounded-2xl shadow-sm border border-gray-100 p-6">
            <h3 className="font-semibold text-gray-900 mb-4 flex items-center gap-2">
              <AlertTriangle className="w-5 h-5 text-orange-500" />
              Alertes épidémiologiques
            </h3>
            <div className="space-y-3">
              {alertes.slice(0, 10).map((a, i) => (
                <div
                  key={i}
                  className={`p-4 rounded-xl border ${
                    a.niveau === "critique"
                      ? "bg-red-50 border-red-200"
                      : "bg-orange-50 border-orange-200"
                  }`}
                >
                  <div className="flex items-center justify-between">
                    <div className="flex items-center gap-2">
                      <MapPin className="w-4 h-4 text-gray-400" />
                      <span className="font-medium text-gray-900">
                        {a.district_nom}
                      </span>
                    </div>
                    <span
                      className={`px-2.5 py-0.5 rounded-full text-xs font-medium ${
                        a.niveau === "critique"
                          ? "bg-red-100 text-red-700"
                          : "bg-orange-100 text-orange-700"
                      }`}
                    >
                      {a.niveau}
                    </span>
                  </div>
                  <p className="text-sm text-gray-600 mt-1">
                    {a.cas_confirmes} cas — {a.deces} décès ({a.date})
                  </p>
                </div>
              ))}
            </div>
          </div>
        )}
      </main>

      <footer className="border-t border-gray-200 mt-12 py-6">
        <div className="max-w-7xl mx-auto px-4 text-center text-sm text-gray-500">
          Malaria AI Decision System — React + R Plumber + DuckDB
        </div>
      </footer>
    </div>
  );
}
