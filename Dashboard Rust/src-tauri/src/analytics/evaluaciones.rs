use crate::analytics::resumen::{color_dia, fmt_num, normalizar_dia_sem, DIAS_ORDEN};
use crate::models::*;
use serde::{Deserialize, Serialize};
use serde_json::json;
use std::collections::{HashMap, HashSet};
use std::time::Instant;

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct EvaluacionesRequest {
    pub filters: FilterState,
    pub tipo_conteo: String, // "todos" | "Conteo de Fases" | "Conteo de Flores"
    pub metrica: String,     // "cumplimiento" | "prog_dia" | "Total_Org_Pl" | ...
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct EvalKpis {
    pub semana: i32,
    pub tot_jornales: usize,
    pub n_dias_act: usize,
    pub jorn_dia: f64,
    pub tot_plantas: f64,
    pub valv_eval: usize,
    pub valv_prog: usize,
    pub valv_cumpl: usize,
    pub n_puntos: usize,
    pub pl_valv: f64,
    pub pl_jornal: f64,
    pub cumpl_pct: Option<f64>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct EvalDiarioRow {
    pub dia: String,
    pub color: String,
    pub jornales: usize,
    pub plantas: f64,
    pub valvulas: usize,
    pub pl_jornal: f64,
    pub frec_acum_pct: f64,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct EvaluacionesViewResponse {
    pub kpis: EvalKpis,
    pub diario: Vec<EvalDiarioRow>,
    pub map_payload: MapPayload,
    pub compute_ms: u128,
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

    // KPIs y resumen diario
    let mut jornales_all: HashSet<(String, String)> = HashSet::new();
    let mut valv_eval_set: HashSet<String> = HashSet::new();
    let mut tot_plantas = 0.0_f64;

    struct DiaAgg {
        jornales: HashSet<(String, String)>,
        plantas: f64,
        valvulas: HashSet<String>,
    }
    let mut dia_map: HashMap<&str, DiaAgg> = HashMap::new();

    for r in &eval_f {
        let key_j = (
            r.dni.clone().unwrap_or_default(),
            r.fecha.clone().unwrap_or_default(),
        );
        jornales_all.insert(key_j.clone());
        let pl = r.plantas_eval.unwrap_or(0.0);
        tot_plantas += pl;
        if let Some(c) = &r.codigo_norm {
            valv_eval_set.insert(c.clone());
        }
        if let Some(d) = normalizar_dia_sem(r.dia.as_deref()) {
            let e = dia_map.entry(d).or_insert_with(|| DiaAgg {
                jornales: HashSet::new(),
                plantas: 0.0,
                valvulas: HashSet::new(),
            });
            e.jornales.insert(key_j);
            e.plantas += pl;
            if let Some(c) = &r.codigo_norm {
                e.valvulas.insert(c.clone());
            }
        }
    }

    let mut valv_prog_set: HashSet<String> = HashSet::new();
    for r in &prog_f {
        if let Some(c) = &r.codigo_norm {
            valv_prog_set.insert(c.clone());
        }
    }

    let valv_cumpl = valv_eval_set.intersection(&valv_prog_set).count();
    let tot_jornales = jornales_all.len();

    let mut diario: Vec<EvalDiarioRow> = Vec::new();
    let mut acum_j = 0usize;
    let sum_j_dias: usize = DIAS_ORDEN
        .iter()
        .filter_map(|&d| dia_map.get(d).map(|a| a.jornales.len()))
        .sum();
    for &d in &DIAS_ORDEN {
        if let Some(agg) = dia_map.get(d) {
            let j = agg.jornales.len();
            acum_j += j;
            let frec_acum = if sum_j_dias > 0 {
                (acum_j as f64 / sum_j_dias as f64) * 100.0
            } else {
                0.0
            };
            diario.push(EvalDiarioRow {
                dia: d.to_string(),
                color: color_dia(d).to_string(),
                jornales: j,
                plantas: agg.plantas,
                valvulas: agg.valvulas.len(),
                pl_jornal: if j > 0 { agg.plantas / j as f64 } else { 0.0 },
                frec_acum_pct: frec_acum,
            });
        }
    }

    let n_dias_act = diario.len();
    let kpis = EvalKpis {
        semana: sem,
        tot_jornales,
        n_dias_act,
        jorn_dia: if n_dias_act > 0 { tot_jornales as f64 / n_dias_act as f64 } else { 0.0 },
        tot_plantas,
        valv_eval: valv_eval_set.len(),
        valv_prog: valv_prog_set.len(),
        valv_cumpl,
        n_puntos: eval_f.len(),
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
        cumpl_pct: if !valv_prog_set.is_empty() {
            Some(((valv_cumpl as f64 / valv_prog_set.len() as f64) * 100.0).min(100.0))
        } else {
            None
        },
    };

    // Agregación por válvula para el mapa de Conteo
    #[derive(Default)]
    struct EvalValv {
        n_puntos: usize,
        plantas: f64,
        dia_eval: Option<String>,
        fecha_sub_max: Option<String>,
        sum_metric: HashMap<&'static str, (f64, usize)>,
        org_fl: (f64, usize),
        org_fa: (f64, usize),
    }
    let mut eval_v: HashMap<String, EvalValv> = HashMap::new();
    for r in &eval_f {
        let Some(cod) = r.codigo_norm.as_ref() else { continue };
        let e = eval_v.entry(cod.clone()).or_default();
        e.n_puntos += 1;
        e.plantas += r.plantas_eval.unwrap_or(0.0);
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

    struct ProgValv {
        dia_prog: Option<String>,
        fecha_prog: Option<String>,
        tiene_equipo: bool,
    }
    let mut prog_v: HashMap<String, ProgValv> = HashMap::new();
    for r in &prog_f {
        let Some(cod) = r.codigo_norm.as_ref() else { continue };
        let e = prog_v.entry(cod.clone()).or_insert(ProgValv {
            dia_prog: normalizar_dia_sem(r.dia_prog.as_deref()).map(|s| s.to_string()),
            fecha_prog: r.fecha_prog.clone(),
            tiene_equipo: r.tiene_equipo.unwrap_or(false),
        });
        if r.tiene_equipo.unwrap_or(false) {
            e.tiene_equipo = true;
        }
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

        let (fill, op, extra_html) = if !m.es_valvula || dim {
            ("#E2E8F0".to_string(), 0.16, String::new())
        } else if met == "cumplimiento" {
            let fuera_dia = ev.and_then(|x| x.dia_eval.as_deref()) != pr.and_then(|x| x.dia_prog.as_deref());
            let fuera_hora = match (ev.and_then(|x| x.fecha_sub_max.as_deref()), pr.and_then(|x| x.fecha_prog.as_deref())) {
                (Some(fs), Some(fp)) => {
                    let lim = if pr.map_or(false, |x| x.tiene_equipo) { "17:30:00" } else { "18:30:00" };
                    let dl = format!("{}T{}", fp, lim);
                    fs > dl.as_str()
                }
                _ => false,
            };
            let (est, col) = if ev_ok && pr_ok && (fuera_dia || fuera_hora) {
                ("Fuera de Fecha", "#F59E0B")
            } else if ev_ok && pr_ok {
                ("A Tiempo", "#10B981")
            } else if !ev_ok && pr_ok {
                ("Faltante", "#EF4444")
            } else if ev_ok && !pr_ok {
                ("No Programada", "#3B82F6")
            } else {
                ("Sin Registro", "#CBD5E1")
            };
            let op_v = if est == "Sin Registro" { 0.16 } else { 0.82 };
            let det = format!(
                "<div style='margin-top:3px;'><b>Estado:</b> {}</div>{}",
                est,
                ev.map(|x| format!(
                    "<div style='font-size:11px;color:#CBD5E1;'>Eval: {} · {} pts · {} pl</div>",
                    x.dia_eval.as_deref().unwrap_or("—"),
                    x.n_puntos,
                    fmt_num(x.plantas, 0)
                ))
                .unwrap_or_default()
            );
            (col.to_string(), op_v, det)
        } else if met == "prog_dia" {
            if let Some(dp) = pr.and_then(|x| x.dia_prog.as_deref()) {
                (
                    color_dia(dp).to_string(),
                    0.82,
                    format!("<div style='margin-top:3px;'><b>Programado:</b> {}</div>", dp),
                )
            } else {
                ("#CBD5E1".to_string(), 0.16, "<div style='margin-top:3px;'>Sin programación</div>".to_string())
            }
        } else {
            if let Some(val) = ev.and_then(|x| get_num_metric(x, met)) {
                (
                    interp_emerald(val, vmin, vmax),
                    0.84,
                    format!("<div style='margin-top:3px;'><b>{}:</b> {}</div>", met, fmt_num(val, 1)),
                )
            } else {
                ("#CBD5E1".to_string(), 0.16, "<div style='margin-top:3px;'>Sin evaluación</div>".to_string())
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
                cells: None,
                html,
            },
        );
    }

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
            .map(|&d| json!({ "label": d, "color": color_dia(d) }))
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

    EvaluacionesViewResponse {
        kpis,
        diario,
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
