use crate::analytics::resumen::{dia_index, etiqueta_programa_comercial, normalizar_dia_sem};
use crate::models::*;
use serde::{Deserialize, Serialize};
use std::collections::{HashMap, HashSet};
use std::time::Instant;

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct EscenariosRequest {
    pub filters: FilterState,
    #[serde(default)]
    pub group_by: Vec<String>, // e.g. ["Programa"], ["Modulo"], ["Modulo", "Variedad"]
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct EscenarioComparativoRow {
    pub escenario_id: String,
    pub escenario_nombre: String,
    pub fecha: String,
    pub dia_desde: Option<String>,
    pub proy_t: f64,
    pub real_prev_t: f64,
    pub real_t: f64,
    pub pend_t: f64,
    pub total_aj_t: f64,
    pub delta_vs_proy_pct: Option<f64>,
    pub delta_vs_real_pct: Option<f64>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ResumenAgrupadoRow {
    pub etiqueta: String,
    pub proy_t: f64,
    pub real_t: f64,
    pub real_1ra_t: f64,
    pub real_2da_t: f64,
    pub ultimo_ajuste_t: Option<f64>,
    pub ult_aj_1ra_t: Option<f64>,
    pub ult_aj_2da_t: Option<f64>,
    pub delta_proy_pct: Option<f64>,
    pub delta_real_pct: Option<f64>,
    pub area_ha: f64,
    pub area_pct: f64,
    pub ha_recorrida: f64,
    pub ha_rec_1ra: f64,
    pub ha_rec_2da: f64,
    pub ha_aj_1ra: f64,
    pub ha_aj_2da: f64,
    pub pct_termino: Option<f64>,
    pub pct_avance_1ra: Option<f64>,
    pub pct_avance_2da: Option<f64>,
    pub frec_d: Option<f64>,
    pub floral_pl: Option<f64>,
    pub fruto_pl: Option<f64>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct EscenariosViewResponse {
    pub semana: i32,
    pub group_label: String,
    pub proy_t: f64,
    pub real_t: f64,
    pub escenarios: Vec<EscenarioComparativoRow>,
    pub resumen_agrupado: Vec<ResumenAgrupadoRow>,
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

fn build_group_key(
    dims: &[String],
    prog: &Option<String>,
    brd: &Option<String>,
    modu: &Option<String>,
    tur: &Option<String>,
    var: &Option<String>,
) -> String {
    dims.iter()
        .map(|d| match d.as_str() {
            "Programa" => prog.as_deref().map(etiqueta_programa_comercial).unwrap_or_else(|| "—".into()),
            "Breeder" => brd.clone().unwrap_or_else(|| "—".into()),
            "Modulo" => modu.as_deref().map(|m| format!("M{}", m)).unwrap_or_else(|| "—".into()),
            "Turno" => tur.as_deref().map(|t| format!("T{}", t)).unwrap_or_else(|| "—".into()),
            "Variedad" => var.clone().unwrap_or_else(|| "—".into()),
            _ => "—".into(),
        })
        .collect::<Vec<_>>()
        .join(" · ")
}

fn norm_ts_key(s: &str) -> String {
    let t = s.trim().replace(' ', "T");
    t.split('.').next().unwrap_or(&t).to_string()
}

fn format_short_fecha(s: &str) -> String {
    let t = s.trim();
    if t.len() >= 16 && (t.as_bytes()[10] == b'T' || t.as_bytes()[10] == b' ') {
        format!("{}/{} {}", &t[8..10], &t[5..7], &t[11..16])
    } else {
        t.to_string()
    }
}

pub fn compute_escenarios_view(
    bundle: &DashboardBundle,
    req: &EscenariosRequest,
) -> EscenariosViewResponse {
    let t0 = Instant::now();
    let f = &req.filters;
    let sem = f.semana.or(bundle.meta.semana_actual).unwrap_or(1);
    let dims: Vec<String> = if req.group_by.is_empty() {
        vec!["Programa".to_string()]
    } else {
        req.group_by.clone()
    };
    let group_label = dims
        .iter()
        .map(|d| if d == "Programa" { "Programa Comercial" } else { d.as_str() })
        .collect::<Vec<_>>()
        .join(" + ");

    // Totales semana (Proyección y Real)
    let proy_kg: f64 = bundle
        .proyecciones
        .iter()
        .filter(|r| r.campana == Some(2026) && r.semana == Some(sem))
        .filter(|r| match_row(f, &r.programa, &r.modulo, &r.turno, &None, &r.variedad))
        .map(|r| r.kg_proy.unwrap_or(0.0))
        .sum();
    let proy_t = proy_kg / 1000.0;

    let mut kg_dias = [0.0_f64; 6];
    let mut real_conc_kg = 0.0_f64;
    for r in &bundle.conciliacion {
        if r.campana == Some(2026)
            && r.semana == Some(sem)
            && match_row(f, &r.programa, &r.modulo, &r.turno, &r.codigo_norm, &r.variedad)
        {
            kg_dias[0] += r.kg_lun.unwrap_or(0.0);
            kg_dias[1] += r.kg_mar.unwrap_or(0.0);
            kg_dias[2] += r.kg_mie.unwrap_or(0.0);
            kg_dias[3] += r.kg_jue.unwrap_or(0.0);
            kg_dias[4] += r.kg_vie.unwrap_or(0.0);
            kg_dias[5] += r.kg_sab.unwrap_or(0.0);
            real_conc_kg += r.kg_sap.unwrap_or(0.0);
        }
    }
    let real_kg = if real_conc_kg > 0.0 {
        real_conc_kg
    } else {
        bundle
            .cosecha
            .iter()
            .filter(|r| r.campana == Some(2026) && r.semana == Some(sem))
            .filter(|r| match_row(f, &r.programa, &r.modulo, &r.turno, &r.codigo_norm, &r.variedad))
            .map(|r| r.kg_total.unwrap_or(0.0))
            .sum()
    };
    let real_t = real_kg / 1000.0;

    // 1. Escenarios guardados de la semana
    struct EscAgg {
        nombre: String,
        fecha_raw: String,
        primer_dia_idx: Option<usize>,
        min_dia_idx: Option<usize>,
        kg_pend: f64,
    }
    let mut esc_map: HashMap<String, EscAgg> = HashMap::new();
    for r in &bundle.ajustes_ediciones {
        if r.campana != Some(2026) || r.semana != Some(sem) {
            continue;
        }
        if !match_row(f, &r.programa, &r.modulo, &r.turno, &None, &r.variedad) {
            continue;
        }
        let Some(eid) = r.escenario_id.clone() else { continue };
        let nombre = r.escenario_nombre.clone().unwrap_or_else(|| eid.clone());
        let fe = norm_ts_key(r.fecha_ajuste_esc.as_deref().unwrap_or_default());
        let d_desde = normalizar_dia_sem(r.dia_desde_esc.as_deref()).and_then(dia_index);
        let d_asig = normalizar_dia_sem(r.dia_asignado.as_deref()).and_then(dia_index);
        let e = esc_map.entry(eid).or_insert(EscAgg {
            nombre,
            fecha_raw: fe.clone(),
            primer_dia_idx: d_desde,
            min_dia_idx: d_asig,
            kg_pend: 0.0,
        });
        if fe > e.fecha_raw {
            e.fecha_raw = fe;
        }
        if e.primer_dia_idx.is_none() {
            e.primer_dia_idx = d_desde;
        }
        if let Some(di) = d_asig {
            e.min_dia_idx = Some(e.min_dia_idx.map_or(di, |cur| cur.min(di)));
        }
        e.kg_pend += r.kg_editado.unwrap_or(0.0);
    }

    let sum_kg_dias: f64 = kg_dias.iter().sum();
    let mut esc_with_raw: Vec<(String, usize, EscenarioComparativoRow)> = esc_map
        .into_iter()
        .map(|(eid, agg)| {
            let p_idx = agg.primer_dia_idx.or(agg.min_dia_idx).unwrap_or(0);
            let mut kg_prev: f64 = (0..p_idx).map(|i| kg_dias[i]).sum();
            if sum_kg_dias == 0.0 && p_idx > 0 {
                kg_prev = real_conc_kg;
            }
            let real_prev_t = kg_prev / 1000.0;
            let total_aj_t = (kg_prev + agg.kg_pend) / 1000.0;
            let pend_t = agg.kg_pend / 1000.0;
            let dia_desde = crate::analytics::resumen::DIAS_ORDEN
                .get(p_idx)
                .map(|s| (*s).to_string());
            let delta_proy = if proy_t > 0.0 {
                Some(((total_aj_t - proy_t) / proy_t) * 100.0)
            } else {
                None
            };
            let delta_real = if real_t > 0.0 {
                Some(((total_aj_t - real_t) / real_t) * 100.0)
            } else {
                None
            };
            (
                agg.fecha_raw.clone(),
                p_idx,
                EscenarioComparativoRow {
                    escenario_id: eid,
                    escenario_nombre: agg.nombre,
                    fecha: format_short_fecha(&agg.fecha_raw),
                    dia_desde,
                    proy_t,
                    real_prev_t,
                    real_t,
                    pend_t,
                    total_aj_t,
                    delta_vs_proy_pct: delta_proy,
                    delta_vs_real_pct: delta_real,
                },
            )
        })
        .collect();

    esc_with_raw.sort_by(|a, b| b.0.cmp(&a.0));
    let ult_esc_id_pidx = esc_with_raw.first().map(|(_, p_idx, row)| (row.escenario_id.clone(), *p_idx));
    let escenarios: Vec<EscenarioComparativoRow> = esc_with_raw.into_iter().map(|(_, _, r)| r).collect();

    // 2. Resumen agrupado por dimensiones seleccionadas
    let mut keys: HashSet<String> = HashSet::new();
    let mut proy_g: HashMap<String, f64> = HashMap::new();
    for r in &bundle.proyecciones {
        if r.campana == Some(2026)
            && r.semana == Some(sem)
            && match_row(f, &r.programa, &r.modulo, &r.turno, &None, &r.variedad)
        {
            let k = build_group_key(&dims, &r.programa, &r.breeder, &r.modulo, &r.turno, &r.variedad);
            *proy_g.entry(k.clone()).or_insert(0.0) += r.kg_proy.unwrap_or(0.0) / 1000.0;
            keys.insert(k);
        }
    }

    // Pre-indexar ruta_pasadas por válvula para separar 1ª y 2ª Pasada (ha y proporción de kg)
    // cod -> (ha_1ra, kg_1ra, ha_2da, kg_2da)
    let mut pas_valv: HashMap<String, (f64, f64, f64, f64)> = HashMap::new();
    for r in &bundle.ruta_pasadas {
        if r.campana == Some(2026) && r.semana == Some(sem) {
            if let Some(cod) = &r.codigo_norm {
                let e = pas_valv.entry(cod.clone()).or_insert((0.0, 0.0, 0.0, 0.0));
                if r.num_pasada == Some(2) {
                    e.2 += r.ha_ruta.unwrap_or(0.0);
                    e.3 += r.kg_ruta.unwrap_or(0.0);
                } else {
                    e.0 += r.ha_ruta.unwrap_or(0.0);
                    e.1 += r.kg_ruta.unwrap_or(0.0);
                }
            }
        }
    }

    let mut real_g: HashMap<String, f64> = HashMap::new();
    let mut real_1ra_g: HashMap<String, f64> = HashMap::new();
    let mut real_2da_g: HashMap<String, f64> = HashMap::new();
    let mut ha_rec_g: HashMap<String, f64> = HashMap::new();
    let mut ha_rec_1ra_g: HashMap<String, f64> = HashMap::new();
    let mut ha_rec_2da_g: HashMap<String, f64> = HashMap::new();
    let mut real_prev_g: HashMap<String, f64> = HashMap::new();
    let mut real_prev_1ra_g: HashMap<String, f64> = HashMap::new();
    let mut real_prev_2da_g: HashMap<String, f64> = HashMap::new();
    let p_idx_ult = ult_esc_id_pidx.as_ref().map(|x| x.1).unwrap_or(0);

    for r in &bundle.conciliacion {
        if r.campana == Some(2026)
            && r.semana == Some(sem)
            && match_row(f, &r.programa, &r.modulo, &r.turno, &r.codigo_norm, &r.variedad)
        {
            let k = build_group_key(&dims, &r.programa, &r.breeder, &r.modulo, &r.turno, &r.variedad);
            let kg_sap_t = r.kg_sap.unwrap_or(0.0) / 1000.0;
            let ha_r = r.ha_ruta.unwrap_or(0.0);
            *real_g.entry(k.clone()).or_insert(0.0) += kg_sap_t;
            *ha_rec_g.entry(k.clone()).or_insert(0.0) += ha_r;

            let d_arr = [
                r.kg_lun.unwrap_or(0.0),
                r.kg_mar.unwrap_or(0.0),
                r.kg_mie.unwrap_or(0.0),
                r.kg_jue.unwrap_or(0.0),
                r.kg_vie.unwrap_or(0.0),
                r.kg_sab.unwrap_or(0.0),
            ];
            let prev_k_t: f64 = (0..p_idx_ult).map(|i| d_arr[i]).sum::<f64>() / 1000.0;
            *real_prev_g.entry(k.clone()).or_insert(0.0) += prev_k_t;

            // Separar 1ª vs 2ª pasada para esta válvula
            let (ha1, ha2, frac2) = if let Some(cod) = &r.codigo_norm {
                if let Some(&(h1, k1, h2, k2)) = pas_valv.get(cod) {
                    let f2 = if k1 + k2 > 0.0 {
                        k2 / (k1 + k2)
                    } else if h1 + h2 > 0.0 {
                        (h2 * 0.6) / (h1 + h2 * 0.6)
                    } else {
                        0.0
                    };
                    (h1, h2, f2.clamp(0.0, 1.0))
                } else {
                    (ha_r, 0.0, 0.0)
                }
            } else {
                (ha_r, 0.0, 0.0)
            };

            *ha_rec_1ra_g.entry(k.clone()).or_insert(0.0) += ha1;
            *ha_rec_2da_g.entry(k.clone()).or_insert(0.0) += ha2;
            *real_1ra_g.entry(k.clone()).or_insert(0.0) += kg_sap_t * (1.0 - frac2);
            *real_2da_g.entry(k.clone()).or_insert(0.0) += kg_sap_t * frac2;
            *real_prev_1ra_g.entry(k.clone()).or_insert(0.0) += prev_k_t * (1.0 - frac2);
            *real_prev_2da_g.entry(k.clone()).or_insert(0.0) += prev_k_t * frac2;
            keys.insert(k);
        }
    }

    // Si no hubo conciliación SAP, usar cosecha (como 1ª pasada)
    if real_g.values().sum::<f64>() == 0.0 {
        for r in &bundle.cosecha {
            if r.campana == Some(2026)
                && r.semana == Some(sem)
                && match_row(f, &r.programa, &r.modulo, &r.turno, &r.codigo_norm, &r.variedad)
            {
                let k = build_group_key(&dims, &r.programa, &r.breeder, &r.modulo, &r.turno, &r.variedad);
                let kt = r.kg_total.unwrap_or(0.0) / 1000.0;
                *real_g.entry(k.clone()).or_insert(0.0) += kt;
                *real_1ra_g.entry(k.clone()).or_insert(0.0) += kt;
                keys.insert(k);
            }
        }
    }

    let mut pend_g: HashMap<String, f64> = HashMap::new();
    let mut pend_1ra_g: HashMap<String, f64> = HashMap::new();
    let mut pend_2da_g: HashMap<String, f64> = HashMap::new();
    let mut ha_aj_1ra_g: HashMap<String, f64> = HashMap::new();
    let mut ha_aj_2da_g: HashMap<String, f64> = HashMap::new();

    if let Some((ref ult_id, p_idx)) = ult_esc_id_pidx {
        for r in &bundle.ajustes_ediciones {
            if r.campana == Some(2026)
                && r.semana == Some(sem)
                && r.escenario_id.as_deref() == Some(ult_id.as_str())
                && match_row(f, &r.programa, &r.modulo, &r.turno, &None, &r.variedad)
            {
                let k = build_group_key(&dims, &r.programa, &r.breeder, &r.modulo, &r.turno, &r.variedad);
                *pend_g.entry(k.clone()).or_insert(0.0) += r.kg_editado.unwrap_or(0.0) / 1000.0;
                keys.insert(k);
            }
        }
        for r in &bundle.ajustes_valvula {
            if r.campana == Some(2026)
                && r.semana == Some(sem)
                && r.escenario_id.as_deref() == Some(ult_id.as_str())
                && match_row(f, &r.programa, &r.modulo, &r.turno, &r.codigo_norm, &r.variedad)
            {
                let d_ok = normalizar_dia_sem(r.dia_asignado.as_deref())
                    .and_then(dia_index)
                    .map_or(true, |idx| idx >= p_idx);
                if !d_ok {
                    continue;
                }
                let k = build_group_key(&dims, &r.programa, &r.breeder, &r.modulo, &r.turno, &r.variedad);
                let kg_t = r.kg_asignado.unwrap_or(0.0) / 1000.0;
                let ha_a = r.ha_asignada.unwrap_or(0.0);
                if r.num_pasada == Some(2) {
                    *pend_2da_g.entry(k.clone()).or_insert(0.0) += kg_t;
                    *ha_aj_2da_g.entry(k.clone()).or_insert(0.0) += ha_a;
                } else {
                    *pend_1ra_g.entry(k.clone()).or_insert(0.0) += kg_t;
                    *ha_aj_1ra_g.entry(k.clone()).or_insert(0.0) += ha_a;
                }
                keys.insert(k);
            }
        }
    }

    // Área KMZ por grupo (válvulas únicas)
    let mut seen_kmz: HashSet<String> = HashSet::new();
    let mut area_g: HashMap<String, f64> = HashMap::new();
    for m in &bundle.kmz_meta {
        if m.es_valvula
            && match_row(f, &m.programa, &m.modulo, &m.turno, &m.codigo_norm, &m.variedad)
        {
            if let Some(c) = &m.codigo_norm {
                if seen_kmz.insert(c.clone()) {
                    let k = build_group_key(&dims, &m.programa, &m.breeder, &m.modulo, &m.turno, &m.variedad);
                    *area_g.entry(k).or_insert(0.0) += m.area_ha.unwrap_or(0.0);
                }
            }
        }
    }

    // Conteo floral/fruto más reciente <= sem por grupo
    let max_sem_cnt = bundle
        .conteo
        .iter()
        .filter(|r| r.campana == Some(2026) && r.semana.unwrap_or(999) <= sem)
        .filter_map(|r| r.semana)
        .max();
    let mut cnt_g: HashMap<String, (f64, f64, usize)> = HashMap::new();
    if let Some(us) = max_sem_cnt {
        for r in &bundle.conteo {
            if r.campana == Some(2026)
                && r.semana == Some(us)
                && match_row(f, &r.programa, &r.modulo, &r.turno, &r.codigo_norm, &r.variedad)
            {
                let k = build_group_key(&dims, &r.programa, &r.breeder, &r.modulo, &r.turno, &r.variedad);
                let e = cnt_g.entry(k).or_insert((0.0, 0.0, 0));
                e.0 += r.total_floral_pl.unwrap_or(0.0);
                e.1 += r.total_fruto_pl.unwrap_or(0.0);
                e.2 += 1;
            }
        }
    }

    // Frecuencia más reciente <= sem por grupo
    let mut frec_g: HashMap<String, (f64, usize)> = HashMap::new();
    for r in &bundle.frecuencia {
        if r.semana == Some(sem)
            && match_row(f, &r.programa, &r.modulo, &r.turno, &r.codigo_norm, &r.variedad)
        {
            if let Some(fd) = r.frec_dias {
                let k = build_group_key(&dims, &r.programa, &r.breeder, &r.modulo, &r.turno, &r.variedad);
                let e = frec_g.entry(k).or_insert((0.0, 0));
                e.0 += fd;
                e.1 += 1;
            }
        }
    }

    let tiene_esc = ult_esc_id_pidx.is_some();
    let mut rows: Vec<ResumenAgrupadoRow> = keys
        .into_iter()
        .map(|k| {
            let pt = proy_g.get(&k).copied().unwrap_or(0.0);
            let rt = real_g.get(&k).copied().unwrap_or(0.0);
            let r1 = real_1ra_g.get(&k).copied().unwrap_or(0.0);
            let r2 = real_2da_g.get(&k).copied().unwrap_or(0.0);
            let rp_tot = real_prev_g.get(&k).copied().unwrap_or(0.0);
            let rp1 = real_prev_1ra_g.get(&k).copied().unwrap_or(0.0);
            let rp2 = real_prev_2da_g.get(&k).copied().unwrap_or(0.0);
            let p_tot = pend_g.get(&k).copied().unwrap_or(0.0);
            let p1_raw = pend_1ra_g.get(&k).copied().unwrap_or(0.0);
            let p2_raw = pend_2da_g.get(&k).copied().unwrap_or(0.0);

            let ua = if tiene_esc { Some(rp_tot + p_tot) } else { None };
            let (ua1, ua2) = if let Some(u_tot) = ua {
                if p1_raw + p2_raw > 0.0 {
                    let frac2_p = p2_raw / (p1_raw + p2_raw);
                    let p2_sc = p_tot * frac2_p;
                    let p1_sc = p_tot - p2_sc;
                    (Some((rp1 + p1_sc).max(0.0)), Some((rp2 + p2_sc).max(0.0)))
                } else {
                    (Some((u_tot - rp2).max(0.0)), Some(rp2))
                }
            } else {
                (None, None)
            };

            let dp = ua.and_then(|u| if pt > 0.0 { Some(((u - pt) / pt) * 100.0) } else { None });
            let dr = ua.and_then(|u| if rt > 0.0 { Some(((u - rt) / rt) * 100.0) } else { None });
            let ah = area_g.get(&k).copied().unwrap_or(0.0);
            let hr = ha_rec_g.get(&k).copied().unwrap_or(0.0);
            let hr1 = ha_rec_1ra_g.get(&k).copied().unwrap_or(0.0);
            let hr2 = ha_rec_2da_g.get(&k).copied().unwrap_or(0.0);
            let ha_aj1 = ha_aj_1ra_g.get(&k).copied().unwrap_or(0.0);
            let ha_aj2 = ha_aj_2da_g.get(&k).copied().unwrap_or(0.0);
            let pct_t = if ah > 0.0 { Some(((hr / ah) * 100.0).min(100.0)) } else { None };
            let pct_1 = if ah > 0.0 { Some(((hr1 / ah) * 100.0).min(100.0)) } else { None };
            let pct_2 = if ah > 0.0 && (hr2 > 0.0 || ha_aj2 > 0.0 || r2 > 0.0 || ua2.unwrap_or(0.0) > 0.0) {
                Some(((hr2 / ah) * 100.0).min(100.0))
            } else {
                None
            };
            let (fl, fr) = cnt_g
                .get(&k)
                .map(|&(a, b, n)| (Some(a / n as f64), Some(b / n as f64)))
                .unwrap_or((None, None));
            let fd = frec_g.get(&k).map(|&(s, n)| s / n as f64);

            ResumenAgrupadoRow {
                etiqueta: k,
                proy_t: pt,
                real_t: rt,
                real_1ra_t: r1,
                real_2da_t: r2,
                ultimo_ajuste_t: ua,
                ult_aj_1ra_t: ua1,
                ult_aj_2da_t: ua2,
                delta_proy_pct: dp,
                delta_real_pct: dr,
                area_ha: ah,
                area_pct: 0.0,
                ha_recorrida: hr,
                ha_rec_1ra: hr1,
                ha_rec_2da: hr2,
                ha_aj_1ra: ha_aj1,
                ha_aj_2da: ha_aj2,
                pct_termino: pct_t,
                pct_avance_1ra: pct_1,
                pct_avance_2da: pct_2,
                frec_d: fd,
                floral_pl: fl,
                fruto_pl: fr,
            }
        })
        .collect();

    let tot_area: f64 = rows.iter().map(|r| r.area_ha).sum();
    if tot_area > 0.0 {
        for r in &mut rows {
            r.area_pct = (r.area_ha / tot_area) * 100.0;
        }
    }
    rows.sort_by(|a, b| {
        b.ultimo_ajuste_t
            .unwrap_or(0.0)
            .partial_cmp(&a.ultimo_ajuste_t.unwrap_or(0.0))
            .unwrap_or(std::cmp::Ordering::Equal)
            .then_with(|| b.proy_t.partial_cmp(&a.proy_t).unwrap_or(std::cmp::Ordering::Equal))
    });

    EscenariosViewResponse {
        semana: sem,
        group_label,
        proy_t,
        real_t,
        escenarios,
        resumen_agrupado: rows,
        compute_ms: t0.elapsed().as_millis(),
    }
}
