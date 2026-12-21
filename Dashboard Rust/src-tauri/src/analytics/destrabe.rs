use crate::analytics::resumen::orden_semana_campana;
use crate::models::*;
use serde::{Deserialize, Serialize};
use std::collections::{BTreeMap, HashMap, HashSet};
use std::time::Instant;

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct DestrabeRequest {
    pub filters: FilterState,
    pub nivel: String,
    #[serde(default)]
    pub fase_maduracion: String, // "VERDE" | "FASE1" | "VERDE_F1" | "TODAS"
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct DestrabeRow {
    pub breeder: String,
    pub modulo: String,
    pub turno: String,
    pub variedad: String,
    pub proy_s_kg: f64,
    pub proy_s1_kg: f64,
    pub real_s1_kg: f64,
    pub var_proy_vs_reals1_pct: Option<f64>,
    pub error_turno_s1_pct: Option<f64>,
    pub error_hermanos_s1_pct: Option<f64>,
    pub verde_pl: Option<f64>,
    pub avanzada_s1: Option<f64>,
    pub ratio_verde_avanz: Option<f64>,
    pub salto_avanz_pct: Option<f64>,
    pub score: i32,
    pub nivel: String,
    pub nivel_label: String,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HermanoModuloItem {
    pub modulo: String,
    pub error_pct: f64,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct TurnoEvolPoint {
    pub semana: i32,
    pub label: String,
    pub kg: Option<f64>,
    pub verde_pl: Option<f64>,
    pub avanzada_pl: Option<f64>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct TurnoMaduracionPoint {
    pub semana: i32,
    pub label: String,
    pub verde: Option<f64>,
    pub fase1: Option<f64>,
    pub verde_f1: Option<f64>,
    pub t_ventana: Option<f64>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct TurnoReforecastBar {
    pub label: String,
    pub kg: f64,
    pub color: String,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct TurnoUnicoData {
    pub modulo: String,
    pub turno: String,
    pub zona_clima: String,
    pub fase_maduracion: String,
    pub evol: Vec<TurnoEvolPoint>,
    pub maduracion: Vec<TurnoMaduracionPoint>,
    pub reforecast: Vec<TurnoReforecastBar>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct DestrabeKpis {
    pub n_roja_nuevo: usize,
    pub n_roja_cola: usize,
    pub n_ambar: usize,
    pub n_azul: usize,
    pub verde_avg: Option<f64>,
    pub score_avg: Option<f64>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct DestrabeViewResponse {
    pub semana: i32,
    pub kpis: DestrabeKpis,
    pub filas: Vec<DestrabeRow>,
    pub hermanos: Vec<HermanoModuloItem>,
    pub turno_unico: Option<TurnoUnicoData>,
    pub mostrar_comportamiento: bool,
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

pub fn compute_destrabe_rows(bundle: &DashboardBundle, f: &FilterState, sem: i32) -> Vec<DestrabeRow> {
    let s_prev = sem - 1;

    let mut proy_s: HashMap<(String, String, String), (String, f64)> = HashMap::new();
    let mut proy_s1: HashMap<(String, String, String), f64> = HashMap::new();
    let mut mod_p_s1: HashMap<String, f64> = HashMap::new();
    for r in &bundle.proyecciones {
        if r.campana != Some(2026) {
            continue;
        }
        if !match_row(f, &r.programa, &r.modulo, &r.turno, &None, &r.variedad) {
            continue;
        }
        let (Some(mo), Some(tu), Some(va)) = (&r.modulo, &r.turno, &r.variedad) else {
            continue;
        };
        let kg = r.kg_proy.unwrap_or(0.0);
        if r.semana == Some(sem) {
            let e = proy_s
                .entry((mo.clone(), tu.clone(), va.clone()))
                .or_insert_with(|| (r.breeder.clone().unwrap_or_default(), 0.0));
            e.1 += kg;
        } else if r.semana == Some(s_prev) {
            *proy_s1.entry((mo.clone(), tu.clone(), va.clone())).or_insert(0.0) += kg;
            *mod_p_s1.entry(mo.clone()).or_insert(0.0) += kg;
        }
    }

    let mut real_s1: HashMap<(String, String, String), f64> = HashMap::new();
    let mut mod_r_s1: HashMap<String, f64> = HashMap::new();
    for r in &bundle.cosecha {
        if r.campana == Some(2026)
            && r.semana == Some(s_prev)
            && match_row(f, &r.programa, &r.modulo, &r.turno, &r.codigo_norm, &r.variedad)
        {
            if let (Some(mo), Some(tu), Some(va)) = (&r.modulo, &r.turno, &r.variedad) {
                let kg = r.kg_total.unwrap_or(0.0);
                *real_s1.entry((mo.clone(), tu.clone(), va.clone())).or_insert(0.0) += kg;
                *mod_r_s1.entry(mo.clone()).or_insert(0.0) += kg;
            }
        }
    }

    let mut err_mod_s1: HashMap<String, f64> = HashMap::new();
    for (mo, p_m) in &mod_p_s1 {
        if *p_m > 0.0 {
            let r_m = mod_r_s1.get(mo).copied().unwrap_or(0.0);
            err_mod_s1.insert(mo.clone(), ((r_m - *p_m) / *p_m) * 100.0);
        }
    }

    let mut sems_cnt: Vec<i32> = bundle
        .conteo
        .iter()
        .filter(|r| {
            r.campana == Some(2026)
                && r.semana.unwrap_or(999) <= sem
                && match_row(f, &r.programa, &r.modulo, &r.turno, &r.codigo_norm, &r.variedad)
        })
        .filter_map(|r| r.semana)
        .collect::<HashSet<_>>()
        .into_iter()
        .collect();
    sems_cnt.sort_by(|a, b| b.cmp(a));
    let s_c1 = sems_cnt.first().copied();
    let s_c2 = sems_cnt.get(1).copied();

    let mut cnt_1: HashMap<(String, String), (f64, f64, usize)> = HashMap::new();
    let mut cnt_2: HashMap<(String, String), (f64, usize)> = HashMap::new();
    for r in &bundle.conteo {
        if r.campana != Some(2026)
            || !match_row(f, &r.programa, &r.modulo, &r.turno, &r.codigo_norm, &r.variedad)
        {
            continue;
        }
        let (Some(mo), Some(tu)) = (&r.modulo, &r.turno) else {
            continue;
        };
        let av = r.fase1_pl.unwrap_or(0.0)
            + r.fase2_pl.unwrap_or(0.0)
            + r.crema_pl.unwrap_or(0.0)
            + r.madura_pl.unwrap_or(0.0);
        if r.semana == s_c1 {
            let e = cnt_1.entry((mo.clone(), tu.clone())).or_insert((0.0, 0.0, 0));
            e.0 += r.verde_pl.unwrap_or(0.0);
            e.1 += av;
            e.2 += 1;
        } else if r.semana == s_c2 {
            let e = cnt_2.entry((mo.clone(), tu.clone())).or_insert((0.0, 0));
            e.0 += av;
            e.1 += 1;
        }
    }

    let mut rows: Vec<DestrabeRow> = proy_s
        .into_iter()
        .map(|((mo, tu, va), (brd, p_s))| {
            let p_s1 = proy_s1.get(&(mo.clone(), tu.clone(), va.clone())).copied().unwrap_or(0.0);
            let r_s1 = real_s1.get(&(mo.clone(), tu.clone(), va.clone())).copied().unwrap_or(0.0);
            let var_proy = if r_s1 > 50.0 {
                Some(((p_s - r_s1) / r_s1) * 100.0)
            } else {
                None
            };
            let err_tur = if p_s1 > 50.0 {
                Some(((r_s1 - p_s1) / p_s1) * 100.0)
            } else {
                None
            };
            let err_her = err_mod_s1.get(&mo).copied();

            let (verde_pl, avanzada_s1) = cnt_1
                .get(&(mo.clone(), tu.clone()))
                .map(|&(v, a, n)| (Some(v / n as f64), Some(a / n as f64)))
                .unwrap_or((None, None));
            let avanzada_s2 = cnt_2
                .get(&(mo.clone(), tu.clone()))
                .map(|&(a, n)| a / n as f64);

            let ratio = match (verde_pl, avanzada_s1) {
                (Some(v), Some(a)) if a > 0.5 => Some(v / a),
                (Some(v), _) if v > 0.0 => Some(v),
                (Some(_), _) => Some(0.0),
                _ => None,
            };
            let salto = match (avanzada_s1, avanzada_s2) {
                (Some(a1), Some(a2)) if a2 > 1.0 => Some(((a1 - a2) / a2) * 100.0),
                _ => None,
            };

            let pts_verde = match (verde_pl, ratio.unwrap_or(0.0)) {
                (Some(v), r) if v >= 150.0 && r >= 4.0 => 30,
                (Some(v), r) if v >= 100.0 && r >= 2.5 => 18,
                _ => 0,
            };
            let pts_caida = match var_proy {
                Some(vp) if vp <= -25.0 => 25,
                Some(vp) if vp <= -10.0 => 12,
                _ => 0,
            };
            let pts_salto = match salto {
                Some(sa) if sa >= 35.0 => 25,
                Some(sa) if sa >= 15.0 => 12,
                _ => 0,
            };
            let pts_hermano = match err_her {
                Some(eh) if eh >= 20.0 => 20,
                Some(eh) if eh >= 10.0 => 10,
                _ => 0,
            };
            let score = (pts_verde + pts_caida + pts_salto + pts_hermano).min(100);
            let es_sobreproy = var_proy.map_or(false, |vp| vp >= 30.0)
                && verde_pl.unwrap_or(0.0) < 100.0
                && err_her.unwrap_or(0.0) <= -10.0;

            let (nivel, nivel_label) = if score >= 55 && err_tur.unwrap_or(0.0) >= 35.0 {
                ("ROJA_COLA", "Roja — Cola")
            } else if score >= 55 {
                ("ROJA_NUEVO", "Roja — Destrabe Nuevo")
            } else if score >= 30 {
                ("AMBAR", "Ámbar")
            } else if es_sobreproy {
                ("AZUL_SOBREPROY", "Azul — Sobreproyección")
            } else {
                ("NORMAL", "Normal")
            };

            DestrabeRow {
                breeder: brd,
                modulo: mo,
                turno: tu,
                variedad: va,
                proy_s_kg: p_s,
                proy_s1_kg: p_s1,
                real_s1_kg: r_s1,
                var_proy_vs_reals1_pct: var_proy,
                error_turno_s1_pct: err_tur,
                error_hermanos_s1_pct: err_her,
                verde_pl,
                avanzada_s1,
                ratio_verde_avanz: ratio,
                salto_avanz_pct: salto,
                score,
                nivel: nivel.to_string(),
                nivel_label: nivel_label.to_string(),
            }
        })
        .collect();

    rows.sort_by(|a, b| {
        b.score
            .cmp(&a.score)
            .then_with(|| {
                b.verde_pl
                    .unwrap_or(0.0)
                    .partial_cmp(&a.verde_pl.unwrap_or(0.0))
                    .unwrap_or(std::cmp::Ordering::Equal)
            })
    });
    rows
}

fn compute_turno_unico(
    bundle: &DashboardBundle,
    modulo: &str,
    turno: &str,
    sem: i32,
    fase_mad: &str,
) -> TurnoUnicoData {
    // 1. Evolución semanal (Últimas 12 semanas) de Fruto Verde, Avanzada y Kg Cosechados del turno
    let mut cnt_t: HashMap<i32, (f64, f64, usize)> = HashMap::new();
    for r in &bundle.conteo {
        if r.campana == Some(2026)
            && r.modulo.as_deref() == Some(modulo)
            && r.turno.as_deref() == Some(turno)
        {
            if let Some(sw) = r.semana {
                if sw >= 20 {
                    let av = r.fase1_pl.unwrap_or(0.0)
                        + r.fase2_pl.unwrap_or(0.0)
                        + r.crema_pl.unwrap_or(0.0)
                        + r.madura_pl.unwrap_or(0.0);
                    let e = cnt_t.entry(sw).or_insert((0.0, 0.0, 0));
                    e.0 += r.verde_pl.unwrap_or(0.0);
                    e.1 += av;
                    e.2 += 1;
                }
            }
        }
    }
    let mut cos_t: HashMap<i32, f64> = HashMap::new();
    for r in &bundle.cosecha {
        if r.campana == Some(2026)
            && r.modulo.as_deref() == Some(modulo)
            && r.turno.as_deref() == Some(turno)
        {
            if let Some(sw) = r.semana {
                if sw >= 20 {
                    *cos_t.entry(sw).or_insert(0.0) += r.kg_total.unwrap_or(0.0);
                }
            }
        }
    }
    let mut sems: Vec<i32> = cnt_t
        .keys()
        .chain(cos_t.keys())
        .copied()
        .collect::<HashSet<_>>()
        .into_iter()
        .collect();
    sems.sort_by_key(|&sw| orden_semana_campana(sw));
    if sems.len() > 12 {
        sems = sems.split_off(sems.len() - 12);
    }
    let evol: Vec<TurnoEvolPoint> = sems
        .into_iter()
        .map(|sw| {
            let (v, a) = cnt_t
                .get(&sw)
                .map(|&(sv, sa, n)| (Some(sv / n as f64), Some(sa / n as f64)))
                .unwrap_or((None, None));
            TurnoEvolPoint {
                semana: sw,
                label: format!("S{}", sw),
                kg: cos_t.get(&sw).copied(),
                verde_pl: v,
                avanzada_pl: a,
            }
        })
        .collect();

    // 2. Maduración (VERDE / INICIO FASE 1) vs Temperatura promedio de ventana (s+1..s+3)
    let m_base = modulo.split('.').next().unwrap_or(modulo);
    let m_num = m_base.parse::<i32>().unwrap_or(0);
    let zona_clima = if matches!(m_num, 1 | 2 | 3 | 4 | 5 | 13 | 14) {
        "Filtrado 7"
    } else {
        "Filtrado 9"
    };

    let mut t_zona: HashMap<i32, (f64, usize)> = HashMap::new();
    for r in &bundle.clima {
        if r.zona.as_deref() == Some(zona_clima) && r.variable.as_deref() == Some("Temperatura promedio") {
            if let (Some(sw), Some(val)) = (r.semana, r.valor) {
                let e = t_zona.entry(sw).or_insert((0.0, 0));
                e.0 += val;
                e.1 += 1;
            }
        }
    }

    let mut mad_acc: BTreeMap<i32, ((f64, usize), (f64, usize))> = BTreeMap::new();
    for r in &bundle.curvas_maduracion {
        if r.campaign != Some(2026) {
            continue;
        }
        let mr = r.modulo_raw.as_deref().unwrap_or("");
        if mr != m_base && mr != modulo {
            continue;
        }
        let (Some(sw), Some(days)) = (r.trial_start_week, r.sojourn_days) else {
            continue;
        };
        if !days.is_finite() {
            continue;
        }
        let st = r.state.as_deref().unwrap_or("").trim().to_uppercase();
        if st == "VERDE" {
            let e = mad_acc.entry(sw).or_insert(((0.0, 0), (0.0, 0)));
            (e.0).0 += days;
            (e.0).1 += 1;
        } else if st == "INICIO FASE 1" {
            let e = mad_acc.entry(sw).or_insert(((0.0, 0), (0.0, 0)));
            (e.1).0 += days;
            (e.1).1 += 1;
        }
    }

    let maduracion: Vec<TurnoMaduracionPoint> = mad_acc
        .into_iter()
        .map(|(sw, ((sv, nv), (sf, nf)))| {
            let verde = if nv > 0 { Some((sv / nv as f64 * 10.0).round() / 10.0) } else { None };
            let fase1 = if nf > 0 { Some((sf / nf as f64 * 10.0).round() / 10.0) } else { None };
            let verde_f1 = match (verde, fase1) {
                (Some(a), Some(b)) => Some(((a + b) * 10.0).round() / 10.0),
                _ => None,
            };
            let mut ts = Vec::new();
            for w in (sw + 1)..=(sw + 3) {
                if let Some(&(sum_t, cnt_t)) = t_zona.get(&w) {
                    if cnt_t > 0 {
                        ts.push(sum_t / cnt_t as f64);
                    }
                }
            }
            let t_ventana = if !ts.is_empty() {
                Some(((ts.iter().sum::<f64>() / ts.len() as f64) * 10.0).round() / 10.0)
            } else {
                None
            };
            TurnoMaduracionPoint {
                semana: sw,
                label: format!("S{}", sw),
                verde,
                fase1,
                verde_f1,
                t_ventana,
            }
        })
        .collect();

    // 3. Re-Forecast (Real S-1, Proy S, Ajuste S, Real S)
    let real_s1: f64 = bundle
        .cosecha
        .iter()
        .filter(|r| {
            r.campana == Some(2026)
                && r.semana == Some(sem - 1)
                && r.modulo.as_deref() == Some(modulo)
                && r.turno.as_deref() == Some(turno)
        })
        .map(|r| r.kg_total.unwrap_or(0.0))
        .sum();
    let proy_s: f64 = bundle
        .proyecciones
        .iter()
        .filter(|r| {
            r.campana == Some(2026)
                && r.semana == Some(sem)
                && r.modulo.as_deref() == Some(modulo)
                && r.turno.as_deref() == Some(turno)
        })
        .map(|r| r.kg_proy.unwrap_or(0.0))
        .sum();
    let real_s: f64 = bundle
        .cosecha
        .iter()
        .filter(|r| {
            r.campana == Some(2026)
                && r.semana == Some(sem)
                && r.modulo.as_deref() == Some(modulo)
                && r.turno.as_deref() == Some(turno)
        })
        .map(|r| r.kg_total.unwrap_or(0.0))
        .sum();

    let mut latest_aj: Option<(String, String)> = None;
    for r in &bundle.ajustes_ediciones {
        if r.campana == Some(2026)
            && r.semana == Some(sem)
            && r.modulo.as_deref() == Some(modulo)
            && r.turno.as_deref() == Some(turno)
        {
            if let Some(eid) = &r.escenario_id {
                let fe = r.fecha_ajuste_esc.clone().unwrap_or_default();
                if latest_aj.as_ref().map_or(true, |(_, cf)| fe > *cf) {
                    latest_aj = Some((eid.clone(), fe));
                }
            }
        }
    }
    let aj_kg = if let Some((ult_id, _)) = latest_aj {
        let pend: f64 = bundle
            .ajustes_ediciones
            .iter()
            .filter(|r| {
                r.campana == Some(2026)
                    && r.semana == Some(sem)
                    && r.modulo.as_deref() == Some(modulo)
                    && r.turno.as_deref() == Some(turno)
                    && r.escenario_id.as_deref() == Some(ult_id.as_str())
            })
            .map(|r| r.kg_editado.unwrap_or(0.0))
            .sum();
        real_s + pend
    } else {
        0.0
    };

    let reforecast = vec![
        TurnoReforecastBar { label: format!("Real S{}", sem - 1), kg: real_s1, color: "#64748B".into() },
        TurnoReforecastBar { label: format!("Proy. S{}", sem), kg: proy_s, color: "#3B82F6".into() },
        TurnoReforecastBar { label: format!("Ajuste S{}", sem), kg: aj_kg, color: "#10B981".into() },
        TurnoReforecastBar { label: format!("Real S{}", sem), kg: real_s, color: "#0F172A".into() },
    ];

    TurnoUnicoData {
        modulo: modulo.to_string(),
        turno: turno.to_string(),
        zona_clima: zona_clima.to_string(),
        fase_maduracion: if fase_mad.is_empty() { "VERDE_F1".into() } else { fase_mad.to_string() },
        evol,
        maduracion,
        reforecast,
    }
}

pub fn compute_destrabe_view(bundle: &DashboardBundle, req: &DestrabeRequest) -> DestrabeViewResponse {
    let t0 = Instant::now();
    let f = &req.filters;
    let sem = f.semana.or(bundle.meta.semana_actual).unwrap_or(1);

    let all_rows = compute_destrabe_rows(bundle, f, sem);

    let n_roja_nuevo = all_rows.iter().filter(|r| r.nivel == "ROJA_NUEVO").count();
    let n_roja_cola = all_rows.iter().filter(|r| r.nivel == "ROJA_COLA").count();
    let n_ambar = all_rows.iter().filter(|r| r.nivel == "AMBAR").count();
    let n_azul = all_rows.iter().filter(|r| r.nivel == "AZUL_SOBREPROY").count();

    let v_vals: Vec<f64> = all_rows.iter().filter_map(|r| r.verde_pl).collect();
    let verde_avg = if !v_vals.is_empty() {
        Some(v_vals.iter().sum::<f64>() / v_vals.len() as f64)
    } else {
        None
    };
    let score_avg = if !all_rows.is_empty() {
        Some(all_rows.iter().map(|r| r.score as f64).sum::<f64>() / all_rows.len() as f64)
    } else {
        None
    };

    let kpis = DestrabeKpis {
        n_roja_nuevo,
        n_roja_cola,
        n_ambar,
        n_azul,
        verde_avg,
        score_avg,
    };

    let mut her_map: HashMap<String, f64> = HashMap::new();
    for r in &all_rows {
        if let Some(eh) = r.error_hermanos_s1_pct {
            her_map.entry(r.modulo.clone()).or_insert(eh);
        }
    }
    let mut hermanos: Vec<HermanoModuloItem> = her_map
        .into_iter()
        .map(|(modulo, error_pct)| HermanoModuloItem { modulo, error_pct })
        .collect();
    hermanos.sort_by(|a, b| {
        a.error_pct
            .partial_cmp(&b.error_pct)
            .unwrap_or(std::cmp::Ordering::Equal)
    });

    // Solo activar gráficos 3 y 4 cuando se selecciona exactamente 1 Módulo y 1 Turno
    let turno_unico = if f.modulos.len() == 1 && f.turnos.len() == 1 {
        Some(compute_turno_unico(
            bundle,
            &f.modulos[0],
            &f.turnos[0],
            sem,
            &req.fase_maduracion,
        ))
    } else {
        None
    };

    let mostrar_comportamiento = f.modulos.len() == 1 || !f.turnos.is_empty();

    let filas = if req.nivel == "todas" || req.nivel.is_empty() {
        all_rows
    } else {
        all_rows.into_iter().filter(|r| r.nivel == req.nivel).collect()
    };

    DestrabeViewResponse {
        semana: sem,
        kpis,
        filas,
        hermanos,
        turno_unico,
        mostrar_comportamiento,
        compute_ms: t0.elapsed().as_millis(),
    }
}
