use crate::analytics::resumen::{fmt_num, normalizar_dia_sem, DIAS_ORDEN};
use crate::models::*;
use serde::{Deserialize, Serialize};
use serde_json::json;
use std::collections::{BTreeSet, HashMap, HashSet};
use std::time::Instant;

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct EvaluacionesRequest {
    pub filters: FilterState,
    pub tipo_conteo: String, // "todos" | "Conteo de Fases" | "Conteo de Flores"
    pub metrica: String,     // "cumplimiento" | "prog_dia" | "Total_Org_Pl" | ...
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct EvalKpis {
    pub semana: i32,
    pub tot_jornales: usize,
    pub tot_jornales_prog: usize,
    pub n_dias_act: usize,
    pub jorn_dia: f64,
    pub tot_plantas: f64,
    pub tot_plantas_prog: f64,
    pub plantas_pct: Option<f64>,
    pub valv_eval: usize,
    pub valv_prog: usize,
    pub valv_cumpl: usize,
    pub n_puntos: usize,
    pub n_puntos_prog: f64,
    pub puntos_pct: Option<f64>,
    pub pl_valv: f64,
    pub pl_jornal: f64,
    pub pl_jornal_prog: Option<f64>,
    pub pl_jornal_flores: Option<f64>,
    pub pl_jornal_fases: Option<f64>,
    pub cumpl_pct: Option<f64>,
    pub n_a_tiempo: usize,
    pub n_fuera_fecha: usize,
    pub n_faltante: usize,
    pub n_no_prog: usize,
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct EvalStageMetrics {
    pub org_pl: Option<f64>,
    pub floral_pl: Option<f64>,
    pub fruto_pl: Option<f64>,
    pub botones_pl: Option<f64>,
    pub flores_pl: Option<f64>,
    pub pequenas_pl: Option<f64>,
    pub verdes_pl: Option<f64>,
    pub fase1_pl: Option<f64>,
    pub fase2_pl: Option<f64>,
    pub cremas_pl: Option<f64>,
    pub maduras_pl: Option<f64>,
    pub cosech_pl: Option<f64>,
    pub yemas_pl: Option<f64>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct EvalDiarioRow {
    pub dia: String,
    pub color: String,
    pub jornales: usize,
    pub jornales_prog: usize,
    pub plantas: f64,
    pub plantas_prog: f64,
    pub valvulas: usize,
    pub valv_prog: usize,
    pub puntos_eval: usize,
    pub puntos_prog: f64,
    pub pl_jornal: f64,
    pub pl_jornal_prog: Option<f64>,
    pub cumpl_pct: Option<f64>,
    pub frec_acum_pct: f64,
    #[serde(flatten)]
    pub stages: EvalStageMetrics,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct EvalResumenConteoRow {
    pub categoria: String,
    pub jornales: usize,
    pub jornales_prog: usize,
    pub plantas: f64,
    pub plantas_prog: f64,
    pub valvulas: usize,
    pub valv_prog: usize,
    pub puntos_eval: usize,
    pub puntos_prog: f64,
    pub pl_jornal: f64,
    pub pl_jornal_prog: Option<f64>,
    pub cumpl_pct: Option<f64>,
    #[serde(flatten)]
    pub stages: EvalStageMetrics,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct EvalCorrelacionPoint {
    pub label: String,
    pub organos_pl: f64,
    pub pl_jornal: f64,
    pub avance_pts_pct: Option<f64>,
    pub plantas: f64,
    pub jornales: usize,
    pub puntos_eval: usize,
    pub puntos_prog: f64,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct EvalPersonalRow {
    pub dni: String,
    pub evaluador: String,
    pub modulos: String,
    pub jornales: usize,
    pub puntos_eval: usize,
    pub plantas: f64,
    pub pl_jornal: f64,
    pub org_pl: Option<f64>,
    pub err_auditoria: usize,
    pub err_fuera_fecha: usize,
    pub err_faltante: usize,
    pub total_errores: usize,
    pub tasa_error_pct: f64,
    pub estado: String,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct EvaluacionesViewResponse {
    pub kpis: EvalKpis,
    pub resumen_conteo: Vec<EvalResumenConteoRow>,
    pub diario: Vec<EvalDiarioRow>,
    pub correlacion: Vec<EvalCorrelacionPoint>,
    pub correlacion_eje: String,
    pub correlacion_r: Option<f64>,
    pub correlacion_r2: Option<f64>,
    pub correlacion_slope: Option<f64>,
    pub correlacion_intercept: Option<f64>,
    pub top_evaluadores: Vec<EvalPersonalRow>,
    pub top_errores: Vec<EvalPersonalRow>,
    pub map_payload: MapPayload,
    pub compute_ms: u128,
}

/// Paleta oficial de programación de Conteo (idéntica a ACP Conteo Rust / Excel de Programación)
pub fn color_dia_prog(dia: &str) -> &'static str {
    match dia {
        "Lunes" => "#34A853",
        "Martes" => "#FBBC04",
        "Miércoles" => "#EA4335",
        "Jueves" => "#4285F4",
        "Viernes" => "#F1F5F9",
        "Sábado" => "#A855F7",
        _ => "#94A3B8",
    }
}

fn match_opt(list: &[String], val: &Option<String>) -> bool {
    if list.is_empty() {
        return true;
    }
    val.as_ref().map(|v| list.iter().any(|x| x == v)).unwrap_or(false)
}

fn match_row(
    f: &FilterState,
    prog: &Option<String>,
    modu: &Option<String>,
    tur: &Option<String>,
    valv: &Option<String>,
    var: &Option<String>,
) -> bool {
    match_opt(&f.programas, prog)
        && match_opt(&f.modulos, modu)
        && match_opt(&f.turnos, tur)
        && match_opt(&f.valvulas, valv)
        && match_opt(&f.variedades, var)
}

fn interp_emerald(val: f64, vmin: f64, vmax: f64) -> String {
    let span = (vmax - vmin).max(1e-6);
    let t = ((val - vmin) / span).clamp(0.0, 1.0);
    let (r, g, b) = if t <= 0.5 {
        let u = t * 2.0;
        (
            (236.0 + (52.0 - 236.0) * u) as u8,
            (253.0 + (211.0 - 253.0) * u) as u8,
            (245.0 + (153.0 - 245.0) * u) as u8,
        )
    } else {
        let u = (t - 0.5) * 2.0;
        (
            (52.0 + (6.0 - 52.0) * u) as u8,
            (211.0 + (95.0 - 211.0) * u) as u8,
            (153.0 + (70.0 - 153.0) * u) as u8,
        )
    };
    format!("#{:02X}{:02X}{:02X}", r, g, b)
}

fn parse_muestras_from_text(s: &str) -> Option<f64> {
    let up = s.to_uppercase();
    if let Some(idx) = up.find("DE ") {
        let rest = up[idx + 3..].trim();
        let num_str: String = rest.chars().take_while(|c| c.is_ascii_digit() || *c == '.').collect();
        if let Ok(v) = num_str.parse::<f64>() {
            if v > 0.0 {
                return Some(v);
            }
        }
    }
    None
}

fn plantas_prog_row(r: &ProgConteoRow) -> f64 {
    let pts = r.puntos_prog.unwrap_or(0.0).max(0.0);
    if pts <= 0.0 {
        return 0.0;
    }
    let m = r
        .muestras_prog
        .filter(|v| v.is_finite() && *v > 0.0)
        .or_else(|| r.muestra_prog.as_deref().and_then(parse_muestras_from_text))
        .unwrap_or(4.0);
    pts * m
}

#[derive(Default)]
struct StageAcc {
    pl_fl: f64,
    pl_fa: f64,
    botones: f64,
    flores: f64,
    total_floral: f64,
    pequenas: f64,
    verdes: f64,
    fase1: f64,
    fase2: f64,
    cremas: f64,
    maduras: f64,
    cosech: f64,
    yemas: f64,
    org_fl_sum: f64,
    org_fl_n: usize,
    org_fa_sum: f64,
    org_fa_n: usize,
}

impl StageAcc {
    fn add_row(&mut self, r: &EvalConteoRow) {
        let pl = r.plantas_eval.unwrap_or(1.0).max(1.0);
        let is_fl = r.tipo_eval.as_deref() == Some("Conteo de Flores");
        let is_fa = r.tipo_eval.as_deref() == Some("Conteo de Fases");
        if is_fl {
            self.pl_fl += pl;
            self.botones += r.botones_n.unwrap_or(0.0);
            self.flores += r.flores_n.unwrap_or(0.0);
            self.total_floral += r.total_floral_n.unwrap_or(0.0);
            if let Some(o) = r.org_pl.filter(|v| v.is_finite()) {
                self.org_fl_sum += o;
                self.org_fl_n += 1;
            }
        }
        if is_fa {
            self.pl_fa += pl;
            self.pequenas += r.pequenas_n.unwrap_or(0.0);
            self.verdes += r.verdes_n.unwrap_or(0.0);
            self.fase1 += r.fase1_n.unwrap_or(0.0);
            self.fase2 += r.fase2_n.unwrap_or(0.0);
            self.cremas += r.cremas_n.unwrap_or(0.0);
            self.maduras += r.maduras_n.unwrap_or(0.0);
            self.cosech += r.cosech_n.unwrap_or(0.0);
            self.yemas += r.yemas_n.unwrap_or(0.0);
            if let Some(o) = r.org_pl.filter(|v| v.is_finite()) {
                self.org_fa_sum += o;
                self.org_fa_n += 1;
            }
        }
    }

    fn to_metrics(&self) -> EvalStageMetrics {
        let div_fl = |v: f64| if self.pl_fl > 0.0 { Some(v / self.pl_fl) } else { None };
        let div_fa = |v: f64| if self.pl_fa > 0.0 { Some(v / self.pl_fa) } else { None };
        let floral_pl = div_fl(self.total_floral);
        let fruto_tot = self.pequenas + self.verdes + self.fase1 + self.fase2 + self.cremas + self.maduras;
        let fruto_pl = div_fa(fruto_tot);
        let org_pl = if self.org_fl_n == 0 && self.org_fa_n == 0 {
            match (floral_pl, fruto_pl) {
                (Some(a), Some(b)) => Some(a + b),
                (Some(a), None) => Some(a),
                (None, Some(b)) => Some(b),
                (None, None) => None,
            }
        } else {
            let a = if self.org_fl_n > 0 { self.org_fl_sum / self.org_fl_n as f64 } else { 0.0 };
            let b = if self.org_fa_n > 0 { self.org_fa_sum / self.org_fa_n as f64 } else { 0.0 };
            Some(a + b)
        };
        EvalStageMetrics {
            org_pl,
            floral_pl,
            fruto_pl,
            botones_pl: div_fl(self.botones),
            flores_pl: div_fl(self.flores),
            pequenas_pl: div_fa(self.pequenas),
            verdes_pl: div_fa(self.verdes),
            fase1_pl: div_fa(self.fase1),
            fase2_pl: div_fa(self.fase2),
            cremas_pl: div_fa(self.cremas),
            maduras_pl: div_fa(self.maduras),
            cosech_pl: div_fa(self.cosech),
            yemas_pl: div_fa(self.yemas),
        }
    }
}

fn clean_opt_str(s: &Option<String>) -> Option<String> {
    s.as_deref()
        .map(str::trim)
        .filter(|v| !v.is_empty() && !v.eq_ignore_ascii_case("na") && *v != "-")
        .map(|v| v.to_string())
}

fn join_set_limit(set: &BTreeSet<String>, max_items: usize) -> String {
    if set.is_empty() {
        return "—".to_string();
    }
    let vec: Vec<&str> = set.iter().map(|s| s.as_str()).collect();
    if vec.len() <= max_items {
        vec.join(", ")
    } else {
        format!("{} (+{})", vec[..max_items].join(", "), vec.len() - max_items)
    }
}

fn compute_pearson(pts: &[(f64, f64)]) -> (Option<f64>, Option<f64>, Option<f64>, Option<f64>) {
    let n = pts.len() as f64;
    if pts.len() < 3 {
        return (None, None, None, None);
    }
    let mx = pts.iter().map(|(x, _)| *x).sum::<f64>() / n;
    let my = pts.iter().map(|(_, y)| *y).sum::<f64>() / n;
    let mut sxx = 0.0;
    let mut syy = 0.0;
    let mut sxy = 0.0;
    for &(x, y) in pts {
        let dx = x - mx;
        let dy = y - my;
        sxx += dx * dx;
        syy += dy * dy;
        sxy += dx * dy;
    }
    if sxx <= 1e-12 || syy <= 1e-12 {
        return (None, None, None, None);
    }
    let r = (sxy / (sxx * syy).sqrt()).clamp(-1.0, 1.0);
    let r2 = r * r;
    let slope = sxy / sxx;
    let intercept = my - slope * mx;
    (Some(r), Some(r2), Some(slope), Some(intercept))
}

pub fn compute_evaluaciones_view(
    bundle: &DashboardBundle,
    req: &EvaluacionesRequest,
) -> EvaluacionesViewResponse {
    let t0 = Instant::now();
    let f = &req.filters;
    let sem = f.semana.or(bundle.meta.semana_actual).unwrap_or(1);
    let tipo = req.tipo_conteo.as_str();
    let met = req.metrica.as_str();

    // Filtrar evaluaciones y programaciones de la semana
    let eval_f: Vec<&EvalConteoRow> = bundle
        .eval_conteo
        .iter()
        .filter(|r| r.semana == Some(sem))
        .filter(|r| tipo == "todos" || r.tipo_eval.as_deref() == Some(tipo))
        .filter(|r| match_row(f, &r.programa, &r.modulo, &r.turno, &r.codigo_norm, &r.variedad))
        .collect();

    let prog_f: Vec<&ProgConteoRow> = bundle
        .prog_conteo
        .iter()
        .filter(|r| r.semana == Some(sem))
        .filter(|r| tipo == "todos" || r.labor.as_deref() == Some(tipo))
        .filter(|r| match_row(f, &r.programa, &r.modulo, &r.turno, &r.codigo_norm, &r.variedad))
        .collect();

    // KPIs globales, resumen por tipo y resumen diario
    let mut jornales_all: HashSet<(String, String)> = HashSet::new();
    let mut jornales_fl: HashSet<(String, String)> = HashSet::new();
    let mut jornales_fa: HashSet<(String, String)> = HashSet::new();
    let mut plantas_fl = 0.0_f64;
    let mut plantas_fa = 0.0_f64;
    let mut valv_eval_set: HashSet<String> = HashSet::new();
    let mut tot_plantas = 0.0_f64;

    #[derive(Default)]
    struct DiaAgg {
        jornales: HashSet<(String, String)>,
        jornales_prog: HashSet<(String, String)>,
        plantas: f64,
        plantas_prog: f64,
        valvulas: HashSet<String>,
        valv_prog: HashSet<String>,
        puntos_eval: usize,
        puntos_prog: f64,
        stages: StageAcc,
    }
    let mut dia_map: HashMap<&str, DiaAgg> = HashMap::new();

    #[derive(Default)]
    struct TipoAgg {
        jornales: HashSet<(String, String)>,
        jornales_prog: HashSet<(String, String)>,
        plantas: f64,
        plantas_prog: f64,
        valvulas: HashSet<String>,
        valv_prog: HashSet<String>,
        puntos_eval: usize,
        puntos_prog: f64,
        stages: StageAcc,
    }
    let mut tipo_map: HashMap<&'static str, TipoAgg> = HashMap::new();
    let mut total_stages = StageAcc::default();

    for r in &eval_f {
        let key_j = (
            r.dni.clone().unwrap_or_default(),
            r.fecha.clone().unwrap_or_default(),
        );
        jornales_all.insert(key_j.clone());
        let pl = r.plantas_eval.unwrap_or(0.0);
        tot_plantas += pl;
        total_stages.add_row(r);
        if let Some(c) = &r.codigo_norm {
            valv_eval_set.insert(c.clone());
        }

        let is_fl = r.tipo_eval.as_deref() == Some("Conteo de Flores");
        let is_fa = r.tipo_eval.as_deref() == Some("Conteo de Fases");
        if is_fl {
            jornales_fl.insert(key_j.clone());
            plantas_fl += pl;
        } else if is_fa {
            jornales_fa.insert(key_j.clone());
            plantas_fa += pl;
        }
        let t_key = if is_fl {
            "Conteo de Flores"
        } else if is_fa {
            "Conteo de Fases"
        } else {
            "Otro"
        };
        let ta = tipo_map.entry(t_key).or_default();
        ta.jornales.insert(key_j.clone());
        ta.plantas += pl;
        ta.puntos_eval += 1;
        ta.stages.add_row(r);
        if let Some(c) = &r.codigo_norm {
            ta.valvulas.insert(c.clone());
        }

        if let Some(d) = normalizar_dia_sem(r.dia.as_deref()) {
            let e = dia_map.entry(d).or_default();
            e.jornales.insert(key_j);
            e.plantas += pl;
            e.puntos_eval += 1;
            e.stages.add_row(r);
            if let Some(c) = &r.codigo_norm {
                e.valvulas.insert(c.clone());
            }
        }
    }

    let mut valv_prog_set: HashSet<String> = HashSet::new();
    let mut jornales_prog_all: HashSet<(String, String)> = HashSet::new();
    let mut tot_puntos_prog = 0.0_f64;
    let mut tot_plantas_prog = 0.0_f64;

    for r in &prog_f {
        let pts_p = r.puntos_prog.unwrap_or(0.0).max(0.0);
        let pl_p = plantas_prog_row(r);
        tot_puntos_prog += pts_p;
        tot_plantas_prog += pl_p;

        if let Some(c) = &r.codigo_norm {
            valv_prog_set.insert(c.clone());
        }
        let j_pers = clean_opt_str(&r.dni_prog)
            .or_else(|| clean_opt_str(&r.trabajador))
            .unwrap_or_default();
        let d_norm = normalizar_dia_sem(r.dia_prog.as_deref());
        let j_day = d_norm
            .map(|s| s.to_string())
            .or_else(|| r.fecha_prog.clone())
            .unwrap_or_default();
        if !j_pers.is_empty() && !j_day.is_empty() {
            jornales_prog_all.insert((j_pers.clone(), j_day.clone()));
        }

        let t_key = match r.labor.as_deref() {
            Some("Conteo de Flores") => "Conteo de Flores",
            Some("Conteo de Fases") => "Conteo de Fases",
            _ => "Otro",
        };
        let ta = tipo_map.entry(t_key).or_default();
        ta.puntos_prog += pts_p;
        ta.plantas_prog += pl_p;
        if let Some(c) = &r.codigo_norm {
            ta.valv_prog.insert(c.clone());
        }
        if !j_pers.is_empty() && !j_day.is_empty() {
            ta.jornales_prog.insert((j_pers.clone(), j_day.clone()));
        }

        if let Some(d) = d_norm {
            let e = dia_map.entry(d).or_default();
            e.puntos_prog += pts_p;
            e.plantas_prog += pl_p;
            if let Some(c) = &r.codigo_norm {
                e.valv_prog.insert(c.clone());
            }
            if !j_pers.is_empty() {
                e.jornales_prog.insert((j_pers, d.to_string()));
            }
        }
    }

    let valv_cumpl = valv_eval_set.intersection(&valv_prog_set).count();
    let tot_jornales = jornales_all.len();
    let tot_jornales_prog = jornales_prog_all.len();

    let mut diario: Vec<EvalDiarioRow> = Vec::new();
    let mut acum_j = 0usize;
    let sum_j_dias: usize = DIAS_ORDEN
        .iter()
        .filter_map(|&d| dia_map.get(d).map(|a| a.jornales.len()))
        .sum();
    for &d in &DIAS_ORDEN {
        if let Some(agg) = dia_map.get(d) {
            if agg.jornales.is_empty() && agg.valv_prog.is_empty() {
                continue;
            }
            let j = agg.jornales.len();
            let jp = agg.jornales_prog.len();
            acum_j += j;
            let frec_acum = if sum_j_dias > 0 {
                (acum_j as f64 / sum_j_dias as f64) * 100.0
            } else {
                0.0
            };
            diario.push(EvalDiarioRow {
                dia: d.to_string(),
                color: color_dia_prog(d).to_string(),
                jornales: j,
                jornales_prog: jp,
                plantas: agg.plantas,
                plantas_prog: agg.plantas_prog,
                valvulas: agg.valvulas.len(),
                valv_prog: agg.valv_prog.len(),
                puntos_eval: agg.puntos_eval,
                puntos_prog: agg.puntos_prog,
                pl_jornal: if j > 0 { agg.plantas / j as f64 } else { 0.0 },
                pl_jornal_prog: if jp > 0 && agg.plantas_prog > 0.0 {
                    Some(agg.plantas_prog / jp as f64)
                } else {
                    None
                },
                cumpl_pct: if agg.puntos_prog > 0.0 {
                    Some((agg.puntos_eval as f64 / agg.puntos_prog) * 100.0)
                } else if !agg.valv_prog.is_empty() {
                    Some((agg.valvulas.len() as f64 / agg.valv_prog.len() as f64) * 100.0)
                } else {
                    None
                },
                frec_acum_pct: frec_acum,
                stages: agg.stages.to_metrics(),
            });
        }
    }

    // Resumen de Conteo (por Tipo + Total)
    let mut resumen_conteo: Vec<EvalResumenConteoRow> = Vec::new();
    for &cat in &["Conteo de Fases", "Conteo de Flores"] {
        if let Some(ta) = tipo_map.get(cat) {
            if ta.puntos_eval == 0 && ta.puntos_prog <= 0.0 {
                continue;
            }
            let j = ta.jornales.len();
            let jp = ta.jornales_prog.len();
            let vc = ta.valvulas.intersection(&ta.valv_prog).count();
            resumen_conteo.push(EvalResumenConteoRow {
                categoria: cat.to_string(),
                jornales: j,
                jornales_prog: jp,
                plantas: ta.plantas,
                plantas_prog: ta.plantas_prog,
                valvulas: ta.valvulas.len(),
                valv_prog: ta.valv_prog.len(),
                puntos_eval: ta.puntos_eval,
                puntos_prog: ta.puntos_prog,
                pl_jornal: if j > 0 { ta.plantas / j as f64 } else { 0.0 },
                pl_jornal_prog: if jp > 0 && ta.plantas_prog > 0.0 {
                    Some(ta.plantas_prog / jp as f64)
                } else {
                    None
                },
                cumpl_pct: if !ta.valv_prog.is_empty() {
                    Some(((vc as f64 / ta.valv_prog.len() as f64) * 100.0).min(100.0))
                } else {
                    None
                },
                stages: ta.stages.to_metrics(),
            });
        }
    }
    if !resumen_conteo.is_empty() {
        resumen_conteo.push(EvalResumenConteoRow {
            categoria: "Total General".to_string(),
            jornales: tot_jornales,
            jornales_prog: tot_jornales_prog,
            plantas: tot_plantas,
            plantas_prog: tot_plantas_prog,
            valvulas: valv_eval_set.len(),
            valv_prog: valv_prog_set.len(),
            puntos_eval: eval_f.len(),
            puntos_prog: tot_puntos_prog,
            pl_jornal: if tot_jornales > 0 {
                tot_plantas / tot_jornales as f64
            } else {
                0.0
            },
            pl_jornal_prog: if tot_jornales_prog > 0 && tot_plantas_prog > 0.0 {
                Some(tot_plantas_prog / tot_jornales_prog as f64)
            } else {
                None
            },
            cumpl_pct: if !valv_prog_set.is_empty() {
                Some(((valv_cumpl as f64 / valv_prog_set.len() as f64) * 100.0).min(100.0))
            } else {
                None
            },
            stages: total_stages.to_metrics(),
        });
    }

    // Correlación Órganos/Planta vs Avance en Conteos (por Módulo, o por Día si hay < 3 módulos)
    #[derive(Default)]
    struct CorrAgg {
        jornales: HashSet<(String, String)>,
        plantas: f64,
        puntos_eval: usize,
        puntos_prog: f64,
        stages: StageAcc,
    }
    let mut corr_mod: HashMap<String, CorrAgg> = HashMap::new();
    for r in &eval_f {
        let Some(m) = r.modulo.as_ref().filter(|s| !s.trim().is_empty()) else {
            continue;
        };
        let e = corr_mod.entry(format!("M{}", m.trim())).or_default();
        e.jornales.insert((
            r.dni.clone().unwrap_or_default(),
            r.fecha.clone().unwrap_or_default(),
        ));
        e.plantas += r.plantas_eval.unwrap_or(0.0);
        e.puntos_eval += 1;
        e.stages.add_row(r);
    }
    for r in &prog_f {
        let Some(m) = r.modulo.as_ref().filter(|s| !s.trim().is_empty()) else {
            continue;
        };
        if let Some(e) = corr_mod.get_mut(&format!("M{}", m.trim())) {
            e.puntos_prog += r.puntos_prog.unwrap_or(0.0).max(0.0);
        }
    }

    let mut correlacion: Vec<EvalCorrelacionPoint> = Vec::new();
    let correlacion_eje: String;
    let mod_valid_count = corr_mod
        .values()
        .filter(|a| !a.jornales.is_empty() && a.stages.to_metrics().org_pl.is_some())
        .count();

    if mod_valid_count >= 3 {
        correlacion_eje = "Módulo".to_string();
        let mut keys: Vec<String> = corr_mod.keys().cloned().collect();
        keys.sort();
        for k in keys {
            let a = &corr_mod[&k];
            let j = a.jornales.len();
            if j == 0 {
                continue;
            }
            if let Some(org) = a.stages.to_metrics().org_pl {
                correlacion.push(EvalCorrelacionPoint {
                    label: k,
                    organos_pl: org,
                    pl_jornal: a.plantas / j as f64,
                    avance_pts_pct: if a.puntos_prog > 0.0 {
                        Some((a.puntos_eval as f64 / a.puntos_prog) * 100.0)
                    } else {
                        None
                    },
                    plantas: a.plantas,
                    jornales: j,
                    puntos_eval: a.puntos_eval,
                    puntos_prog: a.puntos_prog,
                });
            }
        }
    } else {
        correlacion_eje = "Día".to_string();
        for d in &diario {
            if d.jornales == 0 {
                continue;
            }
            if let Some(org) = d.stages.org_pl {
                correlacion.push(EvalCorrelacionPoint {
                    label: d.dia.clone(),
                    organos_pl: org,
                    pl_jornal: d.pl_jornal,
                    avance_pts_pct: if d.puntos_prog > 0.0 {
                        Some((d.puntos_eval as f64 / d.puntos_prog) * 100.0)
                    } else {
                        None
                    },
                    plantas: d.plantas,
                    jornales: d.jornales,
                    puntos_eval: d.puntos_eval,
                    puntos_prog: d.puntos_prog,
                });
            }
        }
    }
    let xy_pairs: Vec<(f64, f64)> = correlacion
        .iter()
        .map(|p| (p.organos_pl, p.pl_jornal))
        .collect();
    let (correlacion_r, correlacion_r2, correlacion_slope, correlacion_intercept) =
        compute_pearson(&xy_pairs);

    // Agregación por válvula para el mapa de Conteo
    #[derive(Default)]
    struct EvalValv {
        n_puntos: usize,
        plantas: f64,
        dia_eval: Option<String>,
        fecha_sub_max: Option<String>,
        evaluadores: BTreeSet<String>,
        sum_metric: HashMap<&'static str, (f64, usize)>,
        org_fl: (f64, usize),
        org_fa: (f64, usize),
    }
    let mut eval_v: HashMap<String, EvalValv> = HashMap::new();
    for r in &eval_f {
        let Some(cod) = r.codigo_norm.as_ref() else {
            continue;
        };
        let e = eval_v.entry(cod.clone()).or_default();
        e.n_puntos += 1;
        e.plantas += r.plantas_eval.unwrap_or(0.0);
        if let Some(nom) = clean_opt_str(&r.nombres).or_else(|| clean_opt_str(&r.dni)) {
            e.evaluadores.insert(nom);
        }
        if e.dia_eval.is_none() {
            e.dia_eval = normalizar_dia_sem(r.dia.as_deref()).map(|s| s.to_string());
        }
        if let Some(fs) = &r.fecha_subida_dt {
            if e.fecha_sub_max.as_ref().map_or(true, |cur| fs > cur) {
                e.fecha_sub_max = Some(fs.clone());
            }
        }
        let is_fl = r.tipo_eval.as_deref() == Some("Conteo de Flores");
        let is_fa = r.tipo_eval.as_deref() == Some("Conteo de Fases");
        let mut add = |k: &'static str, v: Option<f64>| {
            if let Some(val) = v {
                if val.is_finite() {
                    let s = e.sum_metric.entry(k).or_insert((0.0, 0));
                    s.0 += val;
                    s.1 += 1;
                }
            }
        };
        if is_fl {
            add("Botones_n", r.botones_n);
            add("Flores_n", r.flores_n);
            add("Total_Floral_n", r.total_floral_n);
            if let Some(o) = r.org_pl {
                e.org_fl.0 += o;
                e.org_fl.1 += 1;
            }
        }
        if is_fa {
            add("Pequenas_n", r.pequenas_n);
            add("Verdes_n", r.verdes_n);
            add("Fase1_n", r.fase1_n);
            add("Fase2_n", r.fase2_n);
            add("Cremas_n", r.cremas_n);
            add("Maduras_n", r.maduras_n);
            add("Cosech_n", r.cosech_n);
            add("Yemas_n", r.yemas_n);
            if let Some(o) = r.org_pl {
                e.org_fa.0 += o;
                e.org_fa.1 += 1;
            }
        }
    }

    #[derive(Default)]
    struct ProgValv {
        dia_prog: Option<String>,
        fecha_prog: Option<String>,
        tiene_equipo: bool,
        equipos: BTreeSet<String>,
        lideres: BTreeSet<String>,
        trabajadores: BTreeSet<String>,
        puntos_prog: f64,
        plantas_prog: f64,
    }
    let mut prog_v: HashMap<String, ProgValv> = HashMap::new();
    for r in &prog_f {
        let Some(cod) = r.codigo_norm.as_ref() else {
            continue;
        };
        let e = prog_v.entry(cod.clone()).or_default();
        if e.dia_prog.is_none() {
            e.dia_prog = normalizar_dia_sem(r.dia_prog.as_deref()).map(|s| s.to_string());
        }
        if e.fecha_prog.is_none() {
            e.fecha_prog = r.fecha_prog.clone();
        }
        if r.tiene_equipo.unwrap_or(false) {
            e.tiene_equipo = true;
        }
        if let Some(eq) = clean_opt_str(&r.equipo) {
            e.equipos.insert(eq);
        }
        if let Some(lid) = clean_opt_str(&r.lider_modulo) {
            e.lideres.insert(lid);
        }
        if let Some(tr) = clean_opt_str(&r.trabajador).or_else(|| clean_opt_str(&r.dni_prog)) {
            e.trabajadores.insert(tr);
        }
        e.puntos_prog += r.puntos_prog.unwrap_or(0.0).max(0.0);
        e.plantas_prog += plantas_prog_row(r);
    }

    // Válvulas activas según filtros globales
    let mut ids_activos: HashSet<String> = HashSet::new();
    for m in &bundle.kmz_meta {
        if m.es_valvula
            && match_row(f, &m.programa, &m.modulo, &m.turno, &m.codigo_norm, &m.variedad)
        {
            if let Some(c) = &m.codigo_norm {
                ids_activos.insert(c.clone());
            }
        }
    }

    let get_num_metric = |ev: &EvalValv, m_name: &str| -> Option<f64> {
        if m_name == "n_puntos" {
            return Some(ev.n_puntos as f64);
        }
        if m_name == "Total_Org_Pl" {
            if ev.org_fl.1 == 0 && ev.org_fa.1 == 0 {
                return None;
            }
            let a = if ev.org_fl.1 > 0 { ev.org_fl.0 / ev.org_fl.1 as f64 } else { 0.0 };
            let b = if ev.org_fa.1 > 0 { ev.org_fa.0 / ev.org_fa.1 as f64 } else { 0.0 };
            return Some(a + b);
        }
        ev.sum_metric
            .get(m_name)
            .filter(|&&(_, n)| n > 0)
            .map(|&(s, n)| s / n as f64)
    };

    let mut vmin = f64::INFINITY;
    let mut vmax = f64::NEG_INFINITY;
    let is_numeric = met != "cumplimiento" && met != "prog_dia";
    if is_numeric {
        for (cod, ev) in &eval_v {
            if ids_activos.contains(cod) {
                if let Some(v) = get_num_metric(ev, met) {
                    vmin = vmin.min(v);
                    vmax = vmax.max(v);
                }
            }
        }
        if !vmin.is_finite() {
            vmin = 0.0;
            vmax = 100.0;
        }
        if (vmax - vmin).abs() < 1e-6 {
            vmax = vmin + 1.0;
        }
    }

    let mut styles: HashMap<String, MapStyleEntry> = HashMap::new();
    let mut focus_idxs: Vec<String> = Vec::new();
    let mut any_dim = false;
    let mut n_a_tiempo = 0usize;
    let mut n_fuera_fecha = 0usize;
    let mut n_faltante = 0usize;
    let mut n_no_prog = 0usize;

    for m in &bundle.kmz_meta {
        let cod = m.codigo_norm.as_deref().unwrap_or("");
        let dim = m.es_valvula && !ids_activos.contains(cod);
        if dim {
            any_dim = true;
        } else if m.es_valvula {
            focus_idxs.push(m.idx.to_string());
        }

        let ev = eval_v.get(cod);
        let pr = prog_v.get(cod);
        let ev_ok = ev.map_or(false, |x| x.n_puntos > 0);
        let pr_ok = pr.and_then(|x| x.dia_prog.as_ref()).is_some();

        // Contadores operativos de cumplimiento (sobre válvulas activas)
        if m.es_valvula && !dim {
            let fuera_dia = ev.and_then(|x| x.dia_eval.as_deref())
                != pr.and_then(|x| x.dia_prog.as_deref());
            let fuera_hora = match (
                ev.and_then(|x| x.fecha_sub_max.as_deref()),
                pr.and_then(|x| x.fecha_prog.as_deref()),
            ) {
                (Some(fs), Some(fp)) => {
                    let lim = if pr.map_or(false, |x| x.tiene_equipo) {
                        "17:30:00"
                    } else {
                        "18:30:00"
                    };
                    let dl = format!("{}T{}", fp, lim);
                    fs > dl.as_str()
                }
                _ => false,
            };
            if ev_ok && pr_ok && (fuera_dia || fuera_hora) {
                n_fuera_fecha += 1;
            } else if ev_ok && pr_ok {
                n_a_tiempo += 1;
            } else if !ev_ok && pr_ok {
                n_faltante += 1;
            } else if ev_ok && !pr_ok {
                n_no_prog += 1;
            }
        }

        let build_meta_tooltip = |ev: Option<&EvalValv>, pr: Option<&ProgValv>| -> String {
            let eval_names = ev
                .filter(|x| !x.evaluadores.is_empty())
                .map(|x| join_set_limit(&x.evaluadores, 2))
                .or_else(|| {
                    pr.filter(|p| !p.trabajadores.is_empty())
                        .map(|p| join_set_limit(&p.trabajadores, 2))
                })
                .unwrap_or_else(|| "—".to_string());
            let lider_txt = pr
                .map(|p| join_set_limit(&p.lideres, 2))
                .unwrap_or_else(|| "—".to_string());
            let equipo_txt = pr
                .map(|p| {
                    if !p.equipos.is_empty() {
                        join_set_limit(&p.equipos, 2)
                    } else if p.tiene_equipo {
                        "Sí".to_string()
                    } else {
                        "No".to_string()
                    }
                })
                .unwrap_or_else(|| "—".to_string());
            let pts_ev = ev.map(|x| x.n_puntos).unwrap_or(0);
            let pts_pr = pr.map(|p| p.puntos_prog).unwrap_or(0.0);
            let pl_ev = ev.map(|x| x.plantas).unwrap_or(0.0);
            let pl_pr = pr.map(|p| p.plantas_prog).unwrap_or(0.0);
            format!(
                "<div style='font-size:11px;color:#E2E8F0;margin-top:4px;line-height:1.45;'>\
                 <div><b>Evaluador:</b> {}</div>\
                 <div><b>Líder:</b> {} · <b>Equipo:</b> {}</div>\
                 <div><b>Puntos:</b> {} / {} · <b>Plantas:</b> {} / {}</div>\
                 </div>",
                eval_names,
                lider_txt,
                equipo_txt,
                pts_ev,
                fmt_num(pts_pr, 0),
                fmt_num(pl_ev, 0),
                fmt_num(pl_pr, 0)
            )
        };

        let (fill, op, hide, extra_html) = if !m.es_valvula || dim {
            ("#E2E8F0".to_string(), 0.0, true, String::new())
        } else if met == "cumplimiento" {
            let fuera_dia = ev.and_then(|x| x.dia_eval.as_deref())
                != pr.and_then(|x| x.dia_prog.as_deref());
            let fuera_hora = match (
                ev.and_then(|x| x.fecha_sub_max.as_deref()),
                pr.and_then(|x| x.fecha_prog.as_deref()),
            ) {
                (Some(fs), Some(fp)) => {
                    let lim = if pr.map_or(false, |x| x.tiene_equipo) {
                        "17:30:00"
                    } else {
                        "18:30:00"
                    };
                    let dl = format!("{}T{}", fp, lim);
                    fs > dl.as_str()
                }
                _ => false,
            };
            let (est, col, hide_poly) = if ev_ok && pr_ok && (fuera_dia || fuera_hora) {
                ("Fuera de Fecha", "#F59E0B", false)
            } else if ev_ok && pr_ok {
                ("A Tiempo", "#10B981", false)
            } else if !ev_ok && pr_ok {
                ("Faltante", "#EF4444", false)
            } else if ev_ok && !pr_ok {
                ("No Programada", "#3B82F6", false)
            } else {
                ("Sin Registro", "#CBD5E1", true)
            };
            let op_v = if hide_poly { 0.0 } else { 0.84 };
            let dia_info = format!(
                "<div style='font-size:11px;color:#CBD5E1;margin-top:2px;'>Prog: {} · Eval: {}</div>",
                pr.and_then(|x| x.dia_prog.as_deref()).unwrap_or("—"),
                ev.and_then(|x| x.dia_eval.as_deref()).unwrap_or("—")
            );
            let det = if hide_poly {
                String::new()
            } else {
                format!(
                    "<div style='margin-top:3px;'><b>Estado:</b> {}</div>{}{}",
                    est,
                    dia_info,
                    build_meta_tooltip(ev, pr)
                )
            };
            (col.to_string(), op_v, hide_poly, det)
        } else if met == "prog_dia" {
            if let Some(dp) = pr.and_then(|x| x.dia_prog.as_deref()) {
                let col = color_dia_prog(dp);
                let op_v = if dp == "Viernes" { 0.88 } else { 0.84 };
                let det = format!(
                    "<div style='margin-top:3px;'><b>Programado:</b> {} · <b>Eval:</b> {}</div>{}",
                    dp,
                    ev.and_then(|x| x.dia_eval.as_deref()).unwrap_or("—"),
                    build_meta_tooltip(ev, pr)
                );
                (col.to_string(), op_v, false, det)
            } else {
                ("#CBD5E1".to_string(), 0.0, true, String::new())
            }
        } else {
            // Métricas numéricas: quitar polígono a válvulas no evaluadas
            if let Some(val) = ev.and_then(|x| get_num_metric(x, met)) {
                (
                    interp_emerald(val, vmin, vmax),
                    0.84,
                    false,
                    format!(
                        "<div style='margin-top:3px;'><b>{}:</b> {}</div>{}",
                        met,
                        fmt_num(val, 1),
                        build_meta_tooltip(ev, pr)
                    ),
                )
            } else {
                ("#CBD5E1".to_string(), 0.0, true, String::new())
            }
        };

        let html = format!(
            "<div style='font-weight:700;'>{} · {}</div><div style='color:#94A3B8;font-size:11px;'>{} · M{}</div>{}",
            cod,
            m.variedad.as_deref().unwrap_or("—"),
            m.breeder.as_deref().unwrap_or("—"),
            m.modulo.as_deref().unwrap_or("—"),
            extra_html
        );

        styles.insert(
            m.idx.to_string(),
            MapStyleEntry {
                fill,
                op,
                dim,
                hide,
                cells: None,
                html,
            },
        );
    }

    let n_dias_act = diario.iter().filter(|d| d.jornales > 0).count();
    let kpis = EvalKpis {
        semana: sem,
        tot_jornales,
        tot_jornales_prog,
        n_dias_act,
        jorn_dia: if n_dias_act > 0 {
            tot_jornales as f64 / n_dias_act as f64
        } else {
            0.0
        },
        tot_plantas,
        tot_plantas_prog,
        plantas_pct: if tot_plantas_prog > 0.0 {
            Some((tot_plantas / tot_plantas_prog) * 100.0)
        } else {
            None
        },
        valv_eval: valv_eval_set.len(),
        valv_prog: valv_prog_set.len(),
        valv_cumpl,
        n_puntos: eval_f.len(),
        n_puntos_prog: tot_puntos_prog,
        puntos_pct: if tot_puntos_prog > 0.0 {
            Some((eval_f.len() as f64 / tot_puntos_prog) * 100.0)
        } else {
            None
        },
        pl_valv: if !valv_eval_set.is_empty() {
            tot_plantas / valv_eval_set.len() as f64
        } else {
            0.0
        },
        pl_jornal: if tot_jornales > 0 {
            tot_plantas / tot_jornales as f64
        } else {
            0.0
        },
        pl_jornal_prog: if tot_jornales_prog > 0 && tot_plantas_prog > 0.0 {
            Some(tot_plantas_prog / tot_jornales_prog as f64)
        } else {
            None
        },
        pl_jornal_flores: if !jornales_fl.is_empty() {
            Some(plantas_fl / jornales_fl.len() as f64)
        } else {
            None
        },
        pl_jornal_fases: if !jornales_fa.is_empty() {
            Some(plantas_fa / jornales_fa.len() as f64)
        } else {
            None
        },
        cumpl_pct: if !valv_prog_set.is_empty() {
            Some(((valv_cumpl as f64 / valv_prog_set.len() as f64) * 100.0).min(100.0))
        } else {
            None
        },
        n_a_tiempo,
        n_fuera_fecha,
        n_faltante,
        n_no_prog,
    };

    let legend = if met == "cumplimiento" {
        json!({
            "type": "days",
            "title": format!("Cumplimiento Conteo · S{}", sem),
            "items": [
                { "label": "A Tiempo", "color": "#10B981" },
                { "label": "Fuera de Fecha", "color": "#F59E0B" },
                { "label": "Faltante", "color": "#EF4444" },
                { "label": "No Programada", "color": "#3B82F6" }
            ]
        })
    } else if met == "prog_dia" {
        let items: Vec<_> = DIAS_ORDEN
            .iter()
            .map(|&d| {
                json!({
                    "label": d,
                    "color": color_dia_prog(d),
                    "border": if d == "Viernes" { "#64748B" } else { "" }
                })
            })
            .collect();
        json!({ "type": "days", "title": format!("Programación · S{}", sem), "items": items })
    } else {
        json!({
            "type": "scale",
            "title": format!("{} · S{}", met, sem),
            "colors": ["#ECFDF5", "#34D399", "#065F46"],
            "min": fmt_num(vmin, 1),
            "max": fmt_num(vmax, 1)
        })
    };

    // =========================================================================
    // INDICADORES DE PERSONAL: MEJORES EVALUADORES & PERSONAL CON MÁS ERRORES
    // =========================================================================
    #[derive(Default)]
    struct PersAcc {
        dni: String,
        nombre: String,
        modulos: BTreeSet<String>,
        jornales: HashSet<String>,
        puntos_eval: usize,
        plantas: f64,
        org_sum: f64,
        org_n: usize,
        aud_keys: HashSet<String>,
        ff_keys: HashSet<String>,
        falt_keys: HashSet<String>,
    }

    let mut pers_map: HashMap<String, PersAcc> = HashMap::new();
    let touch_pers = |map: &mut HashMap<String, PersAcc>,
                      dni_opt: Option<&str>,
                      nom_opt: Option<&str>,
                      mod_opt: Option<&str>|
     -> Option<String> {
        let d = dni_opt.unwrap_or("").trim();
        let n = nom_opt.unwrap_or("").trim();
        let key = if !d.is_empty() && !d.eq_ignore_ascii_case("NA") {
            d.to_string()
        } else if !n.is_empty() && !n.eq_ignore_ascii_case("NA") {
            n.to_uppercase()
        } else {
            return None;
        };
        let e = map.entry(key.clone()).or_insert_with(|| PersAcc {
            dni: d.to_string(),
            nombre: if !n.is_empty() { n.to_string() } else { d.to_string() },
            ..Default::default()
        });
        if e.nombre == e.dni && !n.is_empty() {
            e.nombre = n.to_string();
        }
        if let Some(m) = mod_opt {
            let mt = m.trim();
            if !mt.is_empty() && !mt.eq_ignore_ascii_case("NA") {
                e.modulos.insert(mt.to_string());
            }
        }
        Some(key)
    };

    // 1. Acumular productividad y Fuera de Fecha desde `eval_f`
    for r in &eval_f {
        let Some(k) = touch_pers(
            &mut pers_map,
            r.dni.as_deref(),
            r.nombres.as_deref(),
            r.modulo.as_deref(),
        ) else {
            continue;
        };
        let e = pers_map.get_mut(&k).unwrap();
        e.puntos_eval += 1;
        e.plantas += r.plantas_eval.unwrap_or(0.0).max(0.0);
        if let Some(o) = r.org_pl {
            if o.is_finite() {
                e.org_sum += o;
                e.org_n += 1;
            }
        }
        if let Some(day_k) = r
            .fecha
            .as_deref()
            .filter(|s| !s.trim().is_empty())
            .or_else(|| normalizar_dia_sem(r.dia.as_deref()))
        {
            e.jornales.insert(day_k.to_string());
        }

        // Chequear Fuera de Fecha contra prog_v
        if let Some(cod) = r.codigo_norm.as_deref() {
            if let Some(pr) = prog_v.get(cod) {
                if pr.dia_prog.is_some() {
                    let d_ev = normalizar_dia_sem(r.dia.as_deref());
                    let fuera_dia = d_ev != pr.dia_prog.as_deref();
                    let fuera_hora = match (r.fecha_subida_dt.as_deref(), pr.fecha_prog.as_deref()) {
                        (Some(fs), Some(fp)) => {
                            let lim = if pr.tiene_equipo { "17:30:00" } else { "18:30:00" };
                            let dl = format!("{}T{}", fp, lim);
                            fs > dl.as_str()
                        }
                        _ => false,
                    };
                    if fuera_dia || fuera_hora {
                        let lab = r.tipo_eval.as_deref().unwrap_or("");
                        e.ff_keys.insert(format!("{}|{}", cod, lab));
                    }
                }
            }
        }
    }

    // 2. Acumular Faltantes desde `prog_f` (válvulas programadas sin ejecución en `eval_v`)
    for r in &prog_f {
        let Some(cod) = r.codigo_norm.as_deref() else {
            continue;
        };
        if !ids_activos.contains(cod) {
            continue;
        }
        let ev_ok = eval_v.get(cod).map_or(false, |x| x.n_puntos > 0);
        if !ev_ok {
            if let Some(k) = touch_pers(
                &mut pers_map,
                r.dni_prog.as_deref(),
                r.trabajador.as_deref(),
                r.modulo.as_deref(),
            ) {
                let lab = r.labor.as_deref().unwrap_or("");
                pers_map
                    .get_mut(&k)
                    .unwrap()
                    .falt_keys
                    .insert(format!("{}|{}", cod, lab));
            }
        }
    }

    // 3. Acumular errores auditados de Conteo Rust (`bundle.eval_errores`) para la semana/filtros activos
    for er in &bundle.eval_errores {
        if er.semana_num != Some(sem) {
            continue;
        }
        let dni_s = er.dni.as_deref().unwrap_or("").trim();
        let cat_s = er.categoria_error.as_deref().unwrap_or("").trim();
        let cat_low = cat_s.to_lowercase();
        if dni_s.to_uppercase().starts_with("LIDER:") || cat_low.contains("restauraci") {
            continue;
        }
        // Filtrar por módulo / variedad / tipo_conteo si están activos
        if !match_opt(&f.modulos, &er.modulo) || !match_opt(&f.variedades, &er.variedad) {
            continue;
        }
        if tipo != "todos" {
            let lab_er = er.labor.as_deref().unwrap_or("").to_lowercase();
            let wants_fl = tipo.to_lowercase().contains("flor");
            if wants_fl != lab_er.contains("flor") {
                continue;
            }
        }
        let Some(k) = touch_pers(
            &mut pers_map,
            er.dni.as_deref(),
            er.nombres.as_deref(),
            er.modulo.as_deref(),
        ) else {
            continue;
        };
        let e = pers_map.get_mut(&k).unwrap();
        let dedup_k = format!(
            "{}|{}|{}|{}|{}|{}",
            er.modulo.as_deref().unwrap_or(""),
            er.turno.unwrap_or(0),
            er.valvula.unwrap_or(0),
            er.punto.unwrap_or(0),
            er.labor.as_deref().unwrap_or(""),
            cat_low
        );
        if cat_low.contains("fuera") {
            let cod_k = format!(
                "M{}-T{}-V{}|{}",
                er.modulo.as_deref().unwrap_or(""),
                er.turno.unwrap_or(0),
                er.valvula.unwrap_or(0),
                er.labor.as_deref().unwrap_or("")
            );
            e.ff_keys.insert(cod_k);
        } else if cat_low.contains("faltante") || cat_low.contains("secuencia") {
            e.falt_keys.insert(dedup_k);
        } else {
            e.aud_keys.insert(dedup_k);
        }
    }

    let mut personal_all: Vec<EvalPersonalRow> = pers_map
        .into_values()
        .map(|a| {
            let j = a.jornales.len();
            let err_aud = a.aud_keys.len();
            let err_ff = a.ff_keys.len();
            let err_falt = a.falt_keys.len();
            let tot_err = err_aud + err_ff + err_falt;
            let tasa = if a.puntos_eval > 0 {
                ((tot_err as f64 / a.puntos_eval as f64) * 1000.0).round() / 10.0
            } else if tot_err > 0 {
                100.0
            } else {
                0.0
            };
            let estado = if tot_err == 0 {
                "Excelente"
            } else if tasa <= 10.0 {
                "Aceptable"
            } else if tasa <= 25.0 {
                "Observar"
            } else {
                "Crítico"
            };
            EvalPersonalRow {
                dni: a.dni,
                evaluador: a.nombre,
                modulos: a.modulos.into_iter().collect::<Vec<_>>().join(", "),
                jornales: j,
                puntos_eval: a.puntos_eval,
                plantas: a.plantas,
                pl_jornal: if j > 0 { a.plantas / j as f64 } else { 0.0 },
                org_pl: if a.org_n > 0 {
                    Some(a.org_sum / a.org_n as f64)
                } else {
                    None
                },
                err_auditoria: err_aud,
                err_fuera_fecha: err_ff,
                err_faltante: err_falt,
                total_errores: tot_err,
                tasa_error_pct: tasa,
                estado: estado.to_string(),
            }
        })
        .collect();

    // Ranking 1: Personal que MÁS errores comete (mayor total_errores -> mayor tasa_error_pct)
    let mut top_errores: Vec<EvalPersonalRow> = personal_all
        .iter()
        .filter(|r| r.total_errores > 0)
        .cloned()
        .collect();
    top_errores.sort_by(|a, b| {
        b.total_errores
            .cmp(&a.total_errores)
            .then_with(|| {
                b.tasa_error_pct
                    .partial_cmp(&a.tasa_error_pct)
                    .unwrap_or(std::cmp::Ordering::Equal)
            })
            .then_with(|| b.puntos_eval.cmp(&a.puntos_eval))
    });

    // Ranking 2: Personas que MEJOR cuentan (prioriza >= 3 puntos, menor tasa de error, mayor plantas/jornal y puntos)
    personal_all.retain(|r| r.puntos_eval > 0);
    let mut top_evaluadores = personal_all;
    top_evaluadores.sort_by(|a, b| {
        let a_min = if a.puntos_eval >= 3 { 0 } else { 1 };
        let b_min = if b.puntos_eval >= 3 { 0 } else { 1 };
        a_min
            .cmp(&b_min)
            .then_with(|| {
                a.tasa_error_pct
                    .partial_cmp(&b.tasa_error_pct)
                    .unwrap_or(std::cmp::Ordering::Equal)
            })
            .then_with(|| {
                b.pl_jornal
                    .partial_cmp(&a.pl_jornal)
                    .unwrap_or(std::cmp::Ordering::Equal)
            })
            .then_with(|| b.puntos_eval.cmp(&a.puntos_eval))
    });

    EvaluacionesViewResponse {
        kpis,
        resumen_conteo,
        diario,
        correlacion,
        correlacion_eje,
        correlacion_r,
        correlacion_r2,
        correlacion_slope,
        correlacion_intercept,
        top_evaluadores,
        top_errores,
        map_payload: MapPayload {
            use_cells: false,
            styles,
            legend,
            focus_idxs: if any_dim { focus_idxs } else { Vec::new() },
            group_overlay: None,
        },
        compute_ms: t0.elapsed().as_millis(),
    }
}
