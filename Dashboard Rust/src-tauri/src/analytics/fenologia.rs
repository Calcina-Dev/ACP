use crate::analytics::resumen::{
    color_dia, modulo_sort_key, normalizar_dia_sem, orden_semana_campana, DIAS_ORDEN,
};
use crate::models::*;
use serde::{Deserialize, Serialize};
use std::collections::{HashMap, HashSet};
use std::time::Instant;

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct FenologiaRequest {
    pub filters: FilterState,
    pub unidad: String,        // "kgha" | "kg"
    pub hm_metrica: String,    // "rendimiento" | "frecuencia" | "floral" | "fruto"
    pub clima_zona: String,    // "Filtrado 9" | "Filtrado 7"
    pub clima_modo: String,    // "delta" | "valor"
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct FenologiaKpis {
    pub semana: i32,
    pub flor_avg: Option<f64>,
    pub flor_sem: Option<i32>,
    pub flor_prev_sem: Option<i32>,
    pub flor_delta_pct: Option<f64>,
    pub mad_avg: Option<f64>,
    pub temp_avg: Option<f64>,
    pub anom_avg: Option<f64>,
    pub rend_actual: Option<f64>,
    pub rend_prev: Option<f64>,
    pub rend_delta_pct: Option<f64>,
    pub frec_val: Option<f64>,
    pub frec_obj: Option<f64>,
    pub lag_sem: i32,
    pub corr_empalme: Option<f64>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct EvolucionPoint {
    pub semana: i32,
    pub label: String,
    pub val_real: Option<f64>,
    pub val_aj: Option<f64>,
    pub val_proy: Option<f64>,
    pub flor: Option<f64>,
    pub fruto: Option<f64>,
    pub frec: Option<f64>,
    pub temp: Option<f64>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct DonaDiaItem {
    pub dia: String,
    pub kg: f64,
    pub color: String,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct HeatmapData {
    pub x_labels: Vec<String>,
    pub y_labels: Vec<String>,
    pub z_matrix: Vec<Vec<Option<f64>>>,
    pub unit: String,
    pub metric: String,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct FenologiaViewResponse {
    pub kpis: FenologiaKpis,
    pub evolucion: Vec<EvolucionPoint>,
    pub dona_dias: Vec<DonaDiaItem>,
    pub hm_operativo: HeatmapData,
    pub hm_clima: HeatmapData,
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

fn pearson_corr(xs: &[f64], ys: &[f64]) -> Option<f64> {
    if xs.len() < 3 || xs.len() != ys.len() {
        return None;
    }
    let n = xs.len() as f64;
    let mx = xs.iter().sum::<f64>() / n;
    let my = ys.iter().sum::<f64>() / n;
    let mut num = 0.0;
    let mut dx2 = 0.0;
    let mut dy2 = 0.0;
    for (&x, &y) in xs.iter().zip(ys.iter()) {
        let dx = x - mx;
        let dy = y - my;
        num += dx * dy;
        dx2 += dx * dx;
        dy2 += dy * dy;
    }
    let den = (dx2 * dy2).sqrt();
    if den > 1e-9 {
        Some(num / den)
    } else {
        None
    }
}

pub fn compute_fenologia_view(
    bundle: &DashboardBundle,
    req: &FenologiaRequest,
) -> FenologiaViewResponse {
    let t0 = Instant::now();
    let f = &req.filters;
    let sem = f.semana.or(bundle.meta.semana_actual).unwrap_or(1);
    let sem_actual_global = bundle.meta.semana_actual.unwrap_or(sem);
    let is_kgha = req.unidad != "kg";

    // Área total activa (válvulas únicas)
    let mut ha_scope_map: HashMap<String, f64> = HashMap::new();
    let mut ha_kmz_mod: HashMap<String, f64> = HashMap::new();
    for m in &bundle.kmz_meta {
        if !m.es_valvula {
            continue;
        }
        if !match_row(f, &m.programa, &m.modulo, &m.turno, &m.codigo_norm, &m.variedad) {
            continue;
        }
        if let Some(c) = &m.codigo_norm {
            let ha = m.area_ha.unwrap_or(0.0);
            if !ha_scope_map.contains_key(c) {
                ha_scope_map.insert(c.clone(), ha);
                if let Some(mo) = &m.modulo {
                    *ha_kmz_mod.entry(mo.clone()).or_insert(0.0) += ha;
                }
            }
        }
    }
    let ha_scope: f64 = ha_scope_map.values().sum();

    // Conteo floral & fruto filtrado por semana (2026)
    let mut cnt_sem_acc: HashMap<i32, (f64, f64, usize)> = HashMap::new();
    for r in &bundle.conteo {
        if r.campana == Some(2026)
            && match_row(f, &r.programa, &r.modulo, &r.turno, &r.codigo_norm, &r.variedad)
        {
            if let Some(sw) = r.semana {
                let e = cnt_sem_acc.entry(sw).or_insert((0.0, 0.0, 0));
                e.0 += r.total_floral_pl.unwrap_or(0.0);
                e.1 += r.total_fruto_pl.unwrap_or(0.0);
                e.2 += 1;
            }
        }
    }
    let cnt_sem_avg: HashMap<i32, (f64, f64)> = cnt_sem_acc
        .into_iter()
        .filter(|(_, (_, _, n))| *n > 0)
        .map(|(sw, (fl, fr, n))| (sw, (fl / n as f64, fr / n as f64)))
        .collect();

    let mut sems_cnt_le: Vec<i32> = cnt_sem_avg.keys().copied().filter(|&sw| sw <= sem).collect();
    sems_cnt_le.sort_by(|a, b| b.cmp(a));
    let flor_sem = sems_cnt_le.first().copied();
    let flor_prev_sem = sems_cnt_le.get(1).copied();
    let flor_avg = flor_sem.and_then(|s| cnt_sem_avg.get(&s).map(|x| x.0));
    let flor_prev = flor_prev_sem.and_then(|s| cnt_sem_avg.get(&s).map(|x| x.0));
    let flor_delta_pct = match (flor_avg, flor_prev) {
        (Some(u), Some(p)) if p > 0.0 => Some(((u - p) / p) * 100.0),
        _ => None,
    };

    // Maduración promedio
    let mad_vals: Vec<f64> = bundle
        .maduracion_dias
        .iter()
        .filter(|r| match_row(f, &r.programa, &r.modulo, &None, &None, &r.variedad))
        .filter_map(|r| r.dias_maduracion)
        .filter(|v| v.is_finite() && *v > 0.0)
        .collect();
    let mad_avg = if !mad_vals.is_empty() {
        Some(mad_vals.iter().sum::<f64>() / mad_vals.len() as f64)
    } else {
        None
    };

    // Clima promedio en semana seleccionada (o última disponible)
    let use_sem_clima = if bundle
        .clima
        .iter()
        .any(|r| r.semana == Some(sem) && r.variable.as_deref() == Some("Temperatura promedio"))
    {
        sem
    } else {
        bundle
            .clima
            .iter()
            .filter(|r| r.variable.as_deref() == Some("Temperatura promedio"))
            .filter_map(|r| r.semana)
            .max()
            .unwrap_or(sem)
    };
    let mut t_sum = 0.0;
    let mut a_sum = 0.0;
    let mut t_n = 0;
    for r in &bundle.clima {
        if r.semana == Some(use_sem_clima) && r.variable.as_deref() == Some("Temperatura promedio") {
            if let Some(v) = r.valor {
                t_sum += v;
                a_sum += r.delta_hist.unwrap_or(0.0);
                t_n += 1;
            }
        }
    }
    let temp_avg = if t_n > 0 { Some(t_sum / t_n as f64) } else { None };
    let anom_avg = if t_n > 0 { Some(a_sum / t_n as f64) } else { None };

    // Cosecha 2026 por semana (Kg y Ha única) + Conciliación Ha recorrida
    let mut cos_kg_sem: HashMap<i32, f64> = HashMap::new();
    let mut cos_ha_valv: HashMap<(i32, String), f64> = HashMap::new();
    for r in &bundle.cosecha {
        if r.campana == Some(2026)
            && match_row(f, &r.programa, &r.modulo, &r.turno, &r.codigo_norm, &r.variedad)
        {
            if let Some(sw) = r.semana {
                *cos_kg_sem.entry(sw).or_insert(0.0) += r.kg_total.unwrap_or(0.0);
                if let (Some(cod), Some(ha)) = (&r.codigo_norm, r.area_ha) {
                    if ha > 0.0 {
                        let e = cos_ha_valv.entry((sw, cod.clone())).or_insert(0.0);
                        if ha > *e {
                            *e = ha;
                        }
                    }
                }
            }
        }
    }
    let mut cos_ha_unq_sem: HashMap<i32, f64> = HashMap::new();
    for ((sw, _), ha) in cos_ha_valv {
        *cos_ha_unq_sem.entry(sw).or_insert(0.0) += ha;
    }

    let mut conc_sem_ha: HashMap<i32, f64> = HashMap::new();
    let mut conc_sem_kg: HashMap<i32, f64> = HashMap::new();
    for r in &bundle.conciliacion {
        if r.campana == Some(2026)
            && match_row(f, &r.programa, &r.modulo, &r.turno, &r.codigo_norm, &r.variedad)
        {
            if let Some(sw) = r.semana {
                *conc_sem_ha.entry(sw).or_insert(0.0) += r.ha_ruta.unwrap_or(0.0);
                *conc_sem_kg.entry(sw).or_insert(0.0) += r.kg_sap.unwrap_or(0.0);
            }
        }
    }

    let calc_rend_sem = |sw: i32, usar_ruta: bool| -> Option<f64> {
        if usar_ruta {
            let hr = conc_sem_ha.get(&sw).copied().unwrap_or(0.0);
            let kr = conc_sem_kg.get(&sw).copied().unwrap_or(0.0);
            if hr > 0.0 && kr > 0.0 {
                return Some(kr / hr);
            }
        }
        let kg = cos_kg_sem.get(&sw).copied().unwrap_or(0.0);
        if kg <= 0.0 {
            return None;
        }
        let ha_u = cos_ha_unq_sem.get(&sw).copied().unwrap_or(0.0);
        let den = if ha_u > 0.0 { ha_u } else { ha_scope };
        if den > 0.0 {
            Some(kg / den)
        } else {
            None
        }
    };

    let rend_actual = calc_rend_sem(sem, true);
    let rend_prev = calc_rend_sem(sem - 1, false);
    let rend_delta_pct = match (rend_actual, rend_prev) {
        (Some(a), Some(b)) if b > 0.0 => Some(((a - b) / b) * 100.0),
        _ => None,
    };

    // Frecuencia actual y objetivo
    let mut frec_sem_acc: HashMap<i32, (f64, usize)> = HashMap::new();
    for r in &bundle.frecuencia {
        if match_row(f, &r.programa, &r.modulo, &r.turno, &r.codigo_norm, &r.variedad) {
            if let (Some(sw), Some(fd)) = (r.semana, r.frec_dias) {
                let e = frec_sem_acc.entry(sw).or_insert((0.0, 0));
                e.0 += fd;
                e.1 += 1;
            }
        }
    }
    let frec_sem_avg: HashMap<i32, f64> = frec_sem_acc
        .into_iter()
        .filter(|(_, (_, n))| *n > 0)
        .map(|(sw, (s, n))| (sw, s / n as f64))
        .collect();
    let frec_val = frec_sem_avg
        .keys()
        .copied()
        .filter(|&sw| sw <= sem)
        .max()
        .and_then(|sw| frec_sem_avg.get(&sw).copied());

    let fobj_vals: Vec<f64> = bundle
        .frecuencia_obj
        .iter()
        .filter(|r| match_row(f, &r.programa, &r.modulo, &None, &None, &r.variedad))
        .filter_map(|r| r.frec_obj)
        .filter(|v| v.is_finite() && *v > 0.0)
        .collect();
    let frec_obj = if !fobj_vals.is_empty() {
        Some(fobj_vals.iter().sum::<f64>() / fobj_vals.len() as f64)
    } else {
        None
    };

    // Empalme (lag en semanas basado en maduración media, correlacionando floral(t-lag) vs cosecha(t))
    let lag_sem = mad_avg.map(|d| (d / 7.0).round() as i32).unwrap_or(8).clamp(4, 14);
    let mut xs = Vec::new();
    let mut ys = Vec::new();
    for (&sw, &(fl, _)) in &cnt_sem_avg {
        let target_sw = sw + lag_sem;
        if let Some(r_kg) = cos_kg_sem.get(&target_sw) {
            if *r_kg > 0.0 && fl > 0.0 {
                xs.push(fl);
                ys.push(*r_kg);
            }
        }
    }
    let corr_empalme = pearson_corr(&xs, &ys);

    let kpis = FenologiaKpis {
        semana: sem,
        flor_avg,
        flor_sem,
        flor_prev_sem,
        flor_delta_pct,
        mad_avg,
        temp_avg,
        anom_avg,
        rend_actual,
        rend_prev,
        rend_delta_pct,
        frec_val,
        frec_obj,
        lag_sem,
        corr_empalme,
    };

    // Evolución semanal (semanas >= 20 hasta sem_actual_global + 4)
    let mut proy_sem: HashMap<i32, f64> = HashMap::new();
    for r in &bundle.proyecciones {
        if r.campana == Some(2026)
            && match_row(f, &r.programa, &r.modulo, &r.turno, &None, &r.variedad)
        {
            if let Some(sw) = r.semana {
                *proy_sem.entry(sw).or_insert(0.0) += r.kg_proy.unwrap_or(0.0);
            }
        }
    }

    // Último ajuste por semana desde ajustes_valvula
    let mut aj_by_sem_esc: HashMap<(i32, String), (String, f64, f64)> = HashMap::new();
    for r in &bundle.ajustes_valvula {
        if r.campana == Some(2026)
            && match_row(f, &r.programa, &r.modulo, &r.turno, &r.codigo_norm, &r.variedad)
        {
            if let (Some(sw), Some(eid)) = (r.semana, &r.escenario_id) {
                let fe = r.fecha_ajuste_esc.clone().unwrap_or_default();
                let e = aj_by_sem_esc.entry((sw, eid.clone())).or_insert((fe.clone(), 0.0, 0.0));
                if fe > e.0 {
                    e.0 = fe;
                }
                e.1 += r.kg_asignado.unwrap_or(0.0);
                e.2 += r.ha_asignada.unwrap_or(0.0);
            }
        }
    }
    let mut aj_sem: HashMap<i32, (f64, f64)> = HashMap::new();
    let mut aj_best_fe: HashMap<i32, String> = HashMap::new();
    for ((sw, _), (fe, kg_p, ha_p)) in aj_by_sem_esc {
        if aj_best_fe.get(&sw).map_or(true, |cur| fe > *cur) {
            aj_best_fe.insert(sw, fe);
            aj_sem.insert(sw, (kg_p, ha_p));
        }
    }

    // Clima promedio por semana
    let mut clima_sem_acc: HashMap<i32, (f64, usize)> = HashMap::new();
    for r in &bundle.clima {
        if r.variable.as_deref() == Some("Temperatura promedio") {
            if let (Some(sw), Some(v)) = (r.semana, r.valor) {
                let e = clima_sem_acc.entry(sw).or_insert((0.0, 0));
                e.0 += v;
                e.1 += 1;
            }
        }
    }

    // Conteo desplazado por lag_sem
    let mut cnt_shifted: HashMap<i32, (f64, f64)> = HashMap::new();
    for (&sw, &(fl, fr)) in &cnt_sem_avg {
        cnt_shifted.insert(sw + lag_sem, (fl, fr));
    }

    let mut all_sems: HashSet<i32> = HashSet::new();
    all_sems.extend(cos_kg_sem.keys().copied());
    all_sems.extend(proy_sem.keys().copied());
    all_sems.extend(aj_sem.keys().copied());
    all_sems.extend(cnt_shifted.keys().copied());

    let mut sems_sorted: Vec<i32> = all_sems
        .into_iter()
        .filter(|&sw| sw >= 20 && sw <= sem_actual_global + 4)
        .collect();
    sems_sorted.sort_by_key(|&sw| orden_semana_campana(sw));

    let evolucion: Vec<EvolucionPoint> = sems_sorted
        .into_iter()
        .map(|sw| {
            let kg_r = cos_kg_sem.get(&sw).copied().unwrap_or(0.0);
            let ha_u = cos_ha_unq_sem.get(&sw).copied().unwrap_or(0.0);
            let ha_area = if ha_u > 0.0 { ha_u } else { ha_scope };
            let ha_rec = conc_sem_ha.get(&sw).copied().unwrap_or(0.0);
            let ha_den = if sw == sem && ha_rec > 0.0 { ha_rec } else { ha_area };
            let val_real = if kg_r > 0.0 {
                if is_kgha {
                    if ha_den > 0.0 { Some(kg_r / ha_den) } else { None }
                } else {
                    Some(kg_r / 1000.0)
                }
            } else {
                None
            };

            let val_aj = aj_sem.get(&sw).and_then(|&(kg_p, ha_p)| {
                if kg_p <= 0.0 {
                    return None;
                }
                let es_parcial = kg_r > 0.0 && ha_scope > 0.0 && ha_p < 0.75 * ha_scope;
                let kg_tot = if es_parcial { kg_r + kg_p } else { kg_p };
                let ha_tot = if ha_scope > 0.0 {
                    ha_scope
                } else if ha_p > 0.0 {
                    ha_p
                } else {
                    ha_area
                };
                if is_kgha {
                    if ha_tot > 0.0 { Some(kg_tot / ha_tot) } else { None }
                } else {
                    Some(kg_tot / 1000.0)
                }
            });

            let val_proy = proy_sem.get(&sw).and_then(|&kp| {
                if kp <= 0.0 {
                    return None;
                }
                if is_kgha {
                    if ha_scope > 0.0 { Some(kp / ha_scope) } else { None }
                } else {
                    Some(kp / 1000.0)
                }
            });

            let (flor, fruto) = cnt_shifted
                .get(&sw)
                .map(|&(a, b)| (Some(a), Some(b)))
                .unwrap_or((None, None));
            let frec = frec_sem_avg.get(&sw).copied();
            let temp = clima_sem_acc.get(&sw).map(|&(s, n)| s / n as f64);

            EvolucionPoint {
                semana: sw,
                label: format!("S{}", sw),
                val_real,
                val_aj,
                val_proy,
                flor,
                fruto,
                frec,
                temp,
            }
        })
        .collect();

    // Dona distribución diaria (Lun-Sáb)
    let mut dia_kg: HashMap<&str, f64> = HashMap::new();
    for r in &bundle.conciliacion {
        if r.campana == Some(2026)
            && r.semana == Some(sem)
            && match_row(f, &r.programa, &r.modulo, &r.turno, &r.codigo_norm, &r.variedad)
        {
            if let Some(d) = normalizar_dia_sem(r.dia_real.as_deref()) {
                *dia_kg.entry(d).or_insert(0.0) += r.kg_sap.unwrap_or(0.0);
            }
        }
    }
    let dona_dias: Vec<DonaDiaItem> = DIAS_ORDEN
        .iter()
        .filter_map(|&d| {
            let kg = dia_kg.get(d).copied().unwrap_or(0.0);
            if kg > 0.0 {
                Some(DonaDiaItem {
                    dia: d.to_string(),
                    kg,
                    color: color_dia(d).to_string(),
                })
            } else {
                None
            }
        })
        .collect();

    // Mapa de Calor Operativo (Últimas 12 semanas × Módulos)
    let met = req.hm_metrica.as_str();
    let mut hm_vals: HashMap<(String, i32), f64> = HashMap::new();
    let hm_unit = match met {
        "frecuencia" => {
            let mut acc: HashMap<(String, i32), (f64, usize)> = HashMap::new();
            for r in &bundle.frecuencia {
                if match_row(f, &r.programa, &r.modulo, &r.turno, &r.codigo_norm, &r.variedad) {
                    if let (Some(mo), Some(sw), Some(v)) = (&r.modulo, r.semana, r.frec_dias) {
                        if sw >= 20 {
                            let e = acc.entry((mo.clone(), sw)).or_insert((0.0, 0));
                            e.0 += v;
                            e.1 += 1;
                        }
                    }
                }
            }
            for (k, (s, n)) in acc {
                hm_vals.insert(k, s / n as f64);
            }
            "días"
        }
        "floral" | "fruto" => {
            let is_fl = met == "floral";
            let mut acc: HashMap<(String, i32), (f64, usize)> = HashMap::new();
            for r in &bundle.conteo {
                if r.campana == Some(2026)
                    && match_row(f, &r.programa, &r.modulo, &r.turno, &r.codigo_norm, &r.variedad)
                {
                    if let (Some(mo), Some(sw)) = (&r.modulo, r.semana) {
                        if sw >= 20 {
                            let v = if is_fl { r.total_floral_pl } else { r.total_fruto_pl };
                            if let Some(val) = v {
                                let e = acc.entry((mo.clone(), sw)).or_insert((0.0, 0));
                                e.0 += val;
                                e.1 += 1;
                            }
                        }
                    }
                }
            }
            for (k, (s, n)) in acc {
                hm_vals.insert(k, s / n as f64);
            }
            if is_fl { "org/pl" } else { "frut/pl" }
        }
        _ => {
            // Rendimiento Real (Kg/ha)
            let mut kg_ms: HashMap<(String, i32), f64> = HashMap::new();
            let mut ha_msv: HashMap<(String, i32, String), f64> = HashMap::new();
            for r in &bundle.cosecha {
                if r.campana == Some(2026)
                    && match_row(f, &r.programa, &r.modulo, &r.turno, &r.codigo_norm, &r.variedad)
                {
                    if let (Some(mo), Some(sw)) = (&r.modulo, r.semana) {
                        if sw >= 20 {
                            *kg_ms.entry((mo.clone(), sw)).or_insert(0.0) += r.kg_total.unwrap_or(0.0);
                            if let (Some(cod), Some(ha)) = (&r.codigo_norm, r.area_ha) {
                                if ha > 0.0 {
                                    let e = ha_msv.entry((mo.clone(), sw, cod.clone())).or_insert(0.0);
                                    if ha > *e {
                                        *e = ha;
                                    }
                                }
                            }
                        }
                    }
                }
            }
            let mut ha_ms: HashMap<(String, i32), f64> = HashMap::new();
            for ((mo, sw, _), ha) in ha_msv {
                *ha_ms.entry((mo, sw)).or_insert(0.0) += ha;
            }
            for ((mo, sw), kg) in kg_ms {
                let ha_u = ha_ms.get(&(mo.clone(), sw)).copied().unwrap_or(0.0);
                let ha = if ha_u > 0.0 {
                    ha_u
                } else {
                    ha_kmz_mod.get(&mo).copied().unwrap_or(0.0)
                };
                if ha > 0.0 && kg > 0.0 {
                    hm_vals.insert((mo, sw), kg / ha);
                }
            }
            "Kg/ha"
        }
    };

    let mut hm_sems: Vec<i32> = hm_vals.keys().map(|(_, sw)| *sw).collect::<HashSet<_>>().into_iter().collect();
    hm_sems.sort_by_key(|&sw| orden_semana_campana(sw));
    if hm_sems.len() > 12 {
        hm_sems = hm_sems.split_off(hm_sems.len() - 12);
    }
    let mut hm_mods: Vec<String> = hm_vals.keys().map(|(mo, _)| mo.clone()).collect::<HashSet<_>>().into_iter().collect();
    hm_mods.sort_by_key(|m| modulo_sort_key(m));
    hm_mods.reverse(); // Igual que rev(ordenar_modulos_acp)

    let z_op: Vec<Vec<Option<f64>>> = hm_mods
        .iter()
        .map(|mo| hm_sems.iter().map(|&sw| hm_vals.get(&(mo.clone(), sw)).copied()).collect())
        .collect();

    let hm_operativo = HeatmapData {
        x_labels: hm_sems.iter().map(|s| format!("S{}", s)).collect(),
        y_labels: hm_mods,
        z_matrix: z_op,
        unit: hm_unit.to_string(),
        metric: met.to_string(),
    };

    // Mapa de Calor de Temperaturas (F7 / F9)
    let es_delta = req.clima_modo == "delta";
    let mut cl_vals: HashMap<(&str, i32), f64> = HashMap::new();
    let mut cl_sems_set: HashSet<i32> = HashSet::new();
    for r in &bundle.clima {
        if r.zona.as_deref() != Some(req.clima_zona.as_str()) {
            continue;
        }
        let Some(sw) = r.semana else { continue };
        if sw < 20 {
            continue;
        }
        let Some(var) = r.variable.as_deref() else { continue };
        let low = var.to_lowercase();
        if !low.contains("temp") {
            continue;
        }
        let var_corta = if low.contains("máx") || low.contains("max") {
            "T. Máxima (°C)"
        } else if low.contains("mín") || low.contains("min") {
            "T. Mínima (°C)"
        } else {
            "T. Promedio (°C)"
        };
        let v = if es_delta { r.delta_hist } else { r.valor };
        if let Some(val) = v {
            cl_vals.insert((var_corta, sw), val);
            cl_sems_set.insert(sw);
        }
    }
    let mut cl_sems: Vec<i32> = cl_sems_set.into_iter().collect();
    cl_sems.sort_by_key(|&sw| orden_semana_campana(sw));
    if cl_sems.len() > 12 {
        cl_sems = cl_sems.split_off(cl_sems.len() - 12);
    }
    let cl_rows = ["T. Mínima (°C)", "T. Promedio (°C)", "T. Máxima (°C)"];
    let z_cl: Vec<Vec<Option<f64>>> = cl_rows
        .iter()
        .map(|&vr| cl_sems.iter().map(|&sw| cl_vals.get(&(vr, sw)).copied()).collect())
        .collect();

    let hm_clima = HeatmapData {
        x_labels: cl_sems.iter().map(|s| format!("S{}", s)).collect(),
        y_labels: cl_rows.iter().map(|s| s.to_string()).collect(),
        z_matrix: z_cl,
        unit: if es_delta { "Δ °C".to_string() } else { "°C".to_string() },
        metric: req.clima_modo.clone(),
    };

    FenologiaViewResponse {
        kpis,
        evolucion,
        dona_dias,
        hm_operativo,
        hm_clima,
        compute_ms: t0.elapsed().as_millis(),
    }
}
