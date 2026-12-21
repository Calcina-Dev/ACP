use std::collections::{HashMap, HashSet};

use chrono::Local;

use crate::engines::ajuste::build_detalle_view;
use crate::engines::destrabe::compute_destrabe_all;
use crate::engines::floral::compute_factores_florales;
use crate::engines::rutas_concil::norm_codigo_kmz_str;
use crate::models::{
    AjusteValvula, AutoAjusteRequest, AutoAjusteResult, BundleRoot, EdicionManual, UserState,
};
use crate::norm::{
    calcular_factor_frecuencia, dia_index, limpiar_variedad, modulo_base_str,
    normalizar_modulo_acp, normalizar_sector_acp, orden_semana_campana, turno_base_str,
    DIAS_SEMANA,
};

type KeyMTV = (String, String, String);

fn round1(v: f64) -> f64 {
    (v * 10.0).round() / 10.0
}
fn round2(v: f64) -> f64 {
    (v * 100.0).round() / 100.0
}

fn median(mut vals: Vec<f64>) -> Option<f64> {
    if vals.is_empty() {
        return None;
    }
    vals.sort_by(|a, b| a.partial_cmp(b).unwrap_or(std::cmp::Ordering::Equal));
    let n = vals.len();
    if n % 2 == 1 {
        Some(vals[n / 2])
    } else {
        Some((vals[n / 2 - 1] + vals[n / 2]) / 2.0)
    }
}

fn desplazar_dia_frecuencia(dia_base: usize, frec: i32, d_ini: usize, d_fin: usize) -> usize {
    let idx1 = (dia_base as i32) + 1; // 1..=6
    let desp = frec - 7;
    let target = (idx1 + desp).clamp(1, (d_fin as i32) + 1);
    let clamped = target.clamp((d_ini as i32) + 1, (d_fin as i32) + 1);
    (clamped - 1) as usize
}

/// Port exacto de `calcular_frecuencias_valvula_2semanas` (app.R) sobre `df_hist_oficial_wide`
#[allow(dead_code)]
struct ValvFrec2S {
    dias_frecuencia: i32,
    frec_s1_exacta: f64,
    dia_proy: usize, // 0..=5
    modulo: String,
    turno: String,
    variedad: String,
    kg_s1: f64,
}

fn compute_frecuencias_valvula_2sem(
    bundle: &BundleRoot,
    camp: &str,
    sem_act: i32,
) -> HashMap<(String, String), ValvFrec2S> {
    let ord_sel = orden_semana_campana(sem_act);
    let mut sems_set: HashSet<i32> = HashSet::new();
    for h in &bundle.hist_oficial {
        if h.campana.is_empty() || h.campana == camp {
            sems_set.insert(h.semana);
        }
    }
    let mut prev_sems: Vec<(i32, i32)> = sems_set
        .into_iter()
        .map(|s| (orden_semana_campana(s), s))
        .filter(|&(o, _)| o < ord_sel)
        .collect();
    prev_sems.sort_by(|a, b| b.0.cmp(&a.0));
    if prev_sems.is_empty() {
        return HashMap::new();
    }
    let sem_s1 = prev_sems[0].1;
    let sem_s2 = prev_sems.get(1).map(|x| x.1);

    // Extraer (dia_min, dia_max, kg) por (codigo_norm, variedad) para S-1 y S-2
    let extract = |target_sem: i32| -> HashMap<(String, String), (i32, i32, f64, String, String)> {
        let mut map: HashMap<(String, String), (i32, i32, f64, String, String)> = HashMap::new();
        for h in &bundle.hist_oficial {
            if h.semana != target_sem || (!h.campana.is_empty() && h.campana != camp) {
                continue;
            }
            let cn = norm_codigo_kmz_str(&h.codigo_valv, &h.modulo, &h.turno, "");
            if cn.is_empty() {
                continue;
            }
            let kgs = [
                h.kg_lunes,
                h.kg_martes,
                h.kg_miercoles,
                h.kg_jueves,
                h.kg_viernes,
                h.kg_sabado,
            ];
            let mut dmin = 99i32;
            let mut dmax = 0i32;
            let mut sumk = 0.0;
            for (i, &k) in kgs.iter().enumerate() {
                if k > 0.0 {
                    let d1 = (i as i32) + 1;
                    if d1 < dmin {
                        dmin = d1;
                    }
                    if d1 > dmax {
                        dmax = d1;
                    }
                    sumk += k;
                }
            }
            if dmax == 0 {
                continue;
            }
            let m = normalizar_modulo_acp(&h.modulo, &h.turno, camp);
            let t = turno_base_str(&h.turno);
            let v = limpiar_variedad(&h.variedad);
            let e = map.entry((cn, v)).or_insert((dmin, dmax, 0.0, m, t));
            if dmin < e.0 {
                e.0 = dmin;
            }
            if dmax > e.1 {
                e.1 = dmax;
            }
            e.2 += sumk;
        }
        map
    };

    let w_s1 = extract(sem_s1);
    let w_s2 = sem_s2.map(extract).unwrap_or_default();

    struct RawJ {
        cn: String,
        m: String,
        t: String,
        v: String,
        dmax_s1: i32,
        kg_s1: f64,
        intervalo: Option<f64>,
        tiene_2s: bool,
    }
    let mut joined = Vec::with_capacity(w_s1.len());
    let mut turno_acc: HashMap<KeyMTV, (f64, f64)> = HashMap::new();
    let mut mv_acc: HashMap<(String, String), Vec<f64>> = HashMap::new();
    let mut var_acc: HashMap<String, Vec<f64>> = HashMap::new();

    for ((cn, v), (dmin1, dmax1, kg1, m, t)) in w_s1 {
        let dmax2 = w_s2.get(&(cn.clone(), v.clone())).map(|x| x.1);
        let int_p1 = dmax2.map(|d2| ((7 - d2) + dmin1) as f64);
        let int_p2 = if dmax1 - dmin1 >= 3 {
            Some((dmax1 - dmin1) as f64)
        } else {
            None
        };
        let intervalo = if v == "ROCIO" {
            int_p1.or(int_p2)
        } else {
            match (int_p1, int_p2) {
                (Some(a), Some(b)) => Some(round1((a + b) / 2.0)),
                (None, Some(b)) => Some(b),
                (Some(a), None) => Some(a),
                (None, None) => None,
            }
        };
        let tiene_2s = intervalo.map(|x| (2.0..=18.0).contains(&x)).unwrap_or(false);
        if tiene_2s {
            let iv = intervalo.unwrap();
            let w = kg1.max(1.0);
            let te = turno_acc.entry((m.clone(), t.clone(), v.clone())).or_insert((0.0, 0.0));
            te.0 += iv * w;
            te.1 += w;
            mv_acc.entry((m.clone(), v.clone())).or_default().push(iv);
            var_acc.entry(v.clone()).or_default().push(iv);
        }
        joined.push(RawJ {
            cn,
            m,
            t,
            v,
            dmax_s1: dmax1,
            kg_s1: kg1,
            intervalo,
            tiene_2s,
        });
    }

    let mut out = HashMap::new();
    for r in joined {
        let fb_t = turno_acc
            .get(&(r.m.clone(), r.t.clone(), r.v.clone()))
            .and_then(|&(n, d)| if d > 0.0 { Some(round1(n / d)) } else { None });
        let fb_mv = mv_acc
            .get(&(r.m.clone(), r.v.clone()))
            .and_then(|vs| median(vs.clone()).map(round1));
        let fb_v = var_acc
            .get(&r.v)
            .and_then(|vs| median(vs.clone()).map(round1));
        let std_f = if r.v == "ROCIO" { 4.0 } else { 7.0 };
        let frec_s1 = if r.tiene_2s {
            r.intervalo.unwrap()
        } else {
            fb_t.or(fb_mv).or(fb_v).unwrap_or(std_f)
        };
        let dias_frec = frec_s1.round() as i32;
        let wday_proy = (r.dmax_s1 + dias_frec - 7).clamp(1, 6);
        out.insert(
            (r.cn, r.v.clone()),
            ValvFrec2S {
                dias_frecuencia: dias_frec,
                frec_s1_exacta: frec_s1,
                dia_proy: (wday_proy - 1) as usize,
                modulo: r.m,
                turno: r.t,
                variedad: r.v,
                kg_s1: r.kg_s1,
            },
        );
    }
    out
}

/// Motor de Ajuste Automático a nivel VÁLVULA — port 1:1 de `ejecutar_ajuste_semana` (app.R líneas 17195–18810)
pub fn run_auto_ajuste(
    bundle: &BundleRoot,
    state: &mut UserState,
    req: &AutoAjusteRequest,
) -> AutoAjusteResult {
    let d_ini = dia_index(&req.dia_desde).unwrap_or(1);
    let d_fin = dia_index(&req.dia_hasta).unwrap_or(4).max(d_ini);
    let camp = &req.filters.campana;
    let sem = req.filters.semana;
    let sem_ant = sem - 1;
    let modo_manual = state.modo_frecuencia.eq_ignore_ascii_case("manual");
    let umbral_prop = (state.umbral_avance / 100.0).clamp(0.05, 0.90);
    let omitir_techo = state.omitir_techo_destrabe;
    let now_str = Local::now().format("%Y-%m-%d %H:%M:%S").to_string();

    // 0. Universo base filtrado para conocer qué turnos están activos y su sector/proyección
    let mut f_base = req.filters.clone();
    f_base.modo_vista = "real".to_string();
    f_base.agrupar_por.clear();
    let det_real = build_detalle_view(bundle, state, &f_base);

    let keys_filtrados: HashSet<KeyMTV> = det_real
        .rows
        .iter()
        .map(|r| (r.modulo.clone(), r.turno.clone(), r.variedad.clone()))
        .collect();
    let mut sector_u: HashMap<KeyMTV, String> = HashMap::new();
    let mut proy_turno: HashMap<KeyMTV, f64> = HashMap::new();
    let mut ha_real_2da_map: HashMap<KeyMTV, f64> = HashMap::new();
    for r in &det_real.rows {
        let k = (r.modulo.clone(), r.turno.clone(), r.variedad.clone());
        sector_u.insert(k.clone(), r.sector.clone());
        proy_turno.insert(k.clone(), r.proyeccion_kg);
        ha_real_2da_map.insert(k, r.ha_real_2da);
    }

    // 1. Frecuencias 2 semanas (S-2 -> S-1) por válvula + fallbacks por turno y mod×var
    let frec_2s_map = compute_frecuencias_valvula_2sem(bundle, camp, sem);
    let mut frec_med_turno_s1: HashMap<KeyMTV, Vec<f64>> = HashMap::new();
    let mut frec_med_mv_s1: HashMap<(String, String), Vec<f64>> = HashMap::new();
    for vf in frec_2s_map.values() {
        frec_med_turno_s1
            .entry((vf.modulo.clone(), vf.turno.clone(), vf.variedad.clone()))
            .or_default()
            .push(vf.frec_s1_exacta);
        frec_med_mv_s1
            .entry((vf.modulo.clone(), vf.variedad.clone()))
            .or_default()
            .push(vf.frec_s1_exacta);
    }

    let mut frec_manual_mv: HashMap<(String, String), i32> = HashMap::new();
    for f in &state.frecuencias_mv {
        frec_manual_mv.insert(
            (f.modulo.trim().to_string(), limpiar_variedad(&f.variedad)),
            f.frecuencia_dias.round() as i32,
        );
    }
    let mut pct_rocio_map: HashMap<String, (f64, f64)> = HashMap::new();
    for r in &state.porcentajes_rocio {
        pct_rocio_map.insert(
            r.modulo.trim().to_string(),
            (r.pct_pasada_lun, r.pct_pasada_mar),
        );
    }

    // 2. S-1 por válvula (`valv_7d_map`), `turno_dia_habitual` y `rend_ant_turno` desde `hist_oficial` (app.R líneas 17204-17305)
    struct ValvAntInfo {
        dia_7d: usize,
        dia_ultimo: usize,
        kg_total: f64,
        ha_total: f64,
    }
    let mut valv_7d_map: HashMap<String, ValvAntInfo> = HashMap::new();
    let mut turno_dia_kg: HashMap<(String, String, usize), f64> = HashMap::new();
    // Para rend_ant_turno: consolidar por (M, T, V, cn) aislando 1ª pasada para ROCIO
    let mut ant_valv_kg_dias: HashMap<(KeyMTV, String), ([f64; 6], f64)> = HashMap::new();

    for h in &bundle.hist_oficial {
        if h.semana != sem_ant || (!h.campana.is_empty() && h.campana != *camp) {
            continue;
        }
        let cn = norm_codigo_kmz_str(&h.codigo_valv, &h.modulo, &h.turno, "");
        if cn.is_empty() {
            continue;
        }
        let kgs = [
            h.kg_lunes,
            h.kg_martes,
            h.kg_miercoles,
            h.kg_jueves,
            h.kg_viernes,
            h.kg_sabado,
        ];
        let sum_k: f64 = kgs.iter().sum();
        if sum_k <= 0.0 {
            continue;
        }
        let mut best_d = 0usize;
        let mut best_v = -1.0;
        let mut last_d = 0usize;
        for (i, &k) in kgs.iter().enumerate() {
            if k > best_v {
                best_v = k;
                best_d = i;
            }
            if k > 0.0 {
                last_d = i;
            }
        }
        let m = normalizar_modulo_acp(&h.modulo, &h.turno, camp);
        let t = turno_base_str(&h.turno);
        let v = limpiar_variedad(&h.variedad);
        let ha_v = if h.ha_total_sem > 0.0 { h.ha_total_sem } else { h.area_ha };

        valv_7d_map
            .entry(cn.clone())
            .and_modify(|e| {
                if sum_k > e.kg_total {
                    e.dia_7d = best_d;
                    e.kg_total = sum_k;
                    e.ha_total = ha_v;
                }
                if last_d > e.dia_ultimo {
                    e.dia_ultimo = last_d;
                }
            })
            .or_insert(ValvAntInfo {
                dia_7d: best_d,
                dia_ultimo: last_d,
                kg_total: sum_k,
                ha_total: ha_v,
            });

        *turno_dia_kg.entry((m.clone(), t.clone(), best_d)).or_insert(0.0) += sum_k;

        let ae = ant_valv_kg_dias
            .entry(((m, t, v), cn))
            .or_insert(([0.0; 6], ha_v));
        for i in 0..6 {
            ae.0[i] += kgs[i];
        }
        if ha_v > ae.1 {
            ae.1 = ha_v;
        }
    }

    let mut turno_dia_habitual: HashMap<(String, String), usize> = HashMap::new();
    let mut best_td: HashMap<(String, String), (usize, f64)> = HashMap::new();
    for ((m, t, d), kg) in turno_dia_kg {
        let e = best_td.entry((m, t)).or_insert((d, kg));
        if kg > e.1 {
            *e = (d, kg);
        }
    }
    for (k, (d, _)) in best_td {
        turno_dia_habitual.insert(k, d);
    }

    // Áreas oficiales por turno desde df_valvulas
    let mut area_oficial_turno: HashMap<KeyMTV, f64> = HashMap::new();
    for v in &bundle.valvulas {
        let m = normalizar_modulo_acp(&v.modulo, &v.turno, camp);
        let t = turno_base_str(&v.turno);
        let var = limpiar_variedad(&v.variedad);
        *area_oficial_turno.entry((m, t, var)).or_insert(0.0) += v.area;
    }

    // rend_ant_turno: (kg_ant, ha_ant, rend_ant, ultimo_dia_ant)
    let mut rend_ant_acc: HashMap<KeyMTV, (f64, f64, Option<usize>)> = HashMap::new();
    for ((k, _cn), (kgs, ha_v)) in ant_valv_kg_dias {
        let kg_valv = if k.2 == "ROCIO" {
            // Para ROCIO, aislar exclusivamente la 1ª Pasada de S-1 (d1 y d1 + 1)
            if let Some(d1) = (0..6).find(|&i| kgs[i] > 0.0) {
                kgs[d1] + if d1 + 1 < 6 { kgs[d1 + 1] } else { 0.0 }
            } else {
                0.0
            }
        } else {
            kgs.iter().sum()
        };
        let ult_v = (0..6).rev().find(|&i| kgs[i] > 0.0);
        let e = rend_ant_acc.entry(k).or_insert((0.0, 0.0, None));
        e.0 += kg_valv;
        e.1 += ha_v;
        if let Some(uv) = ult_v {
            e.2 = Some(e.2.map(|p| p.max(uv)).unwrap_or(uv));
        }
    }
    let mut rend_ant_turno: HashMap<KeyMTV, (f64, f64, f64, Option<usize>)> = HashMap::new();
    for (k, (kg_a, ha_a, ult)) in rend_ant_acc {
        let area_of = area_oficial_turno
            .get(&k)
            .copied()
            .filter(|&a| a > 0.0)
            .unwrap_or(ha_a);
        let rend = if area_of > 0.0 { kg_a / area_of } else { 0.0 };
        rend_ant_turno.insert(k, (kg_a, ha_a, rend, ult));
    }

    // 3. Rutas de campo semana actual (S) y Rectificaciones S-1 / S (app.R líneas 17340-17456)
    let mut rc_ha_prev: HashMap<String, f64> = HashMap::new();
    let mut rc_ha_lun: HashMap<String, f64> = HashMap::new();
    let mut rc_ha_mar: HashMap<String, f64> = HashMap::new();
    let mut rc_dia_sem: HashMap<String, usize> = HashMap::new();
    let mut valvs_con_2da_rc: HashSet<String> = HashSet::new();
    let mut rectif_ant_map: HashMap<String, usize> = HashMap::new();
    let mut rectif_martes_ids: HashSet<String> = HashSet::new();

    for r in &bundle.rutas {
        if r.campana != *camp {
            continue;
        }
        let raw_c = if !r.codigo_norm.trim().is_empty() { &r.codigo_norm } else { &r.codigo };
        let cn = norm_codigo_kmz_str(raw_c, &r.modulo, &r.turno, "");
        if cn.is_empty() {
            continue;
        }
        let hd = [r.ha_lunes, r.ha_martes, r.ha_miercoles, r.ha_jueves, r.ha_viernes, r.ha_sabado];
        if r.tipo_registro.eq_ignore_ascii_case("rectificacion") {
            if r.semana == sem_ant {
                if let Some(d_last) = (0..6).rev().find(|&i| hd[i] > 0.0) {
                    rectif_ant_map.insert(cn, d_last);
                }
            } else if r.semana == sem && hd[1] > 0.0 {
                rectif_martes_ids.insert(cn);
            }
            continue;
        }
        if r.semana != sem {
            continue;
        }
        if r.num_pasada == 2 {
            if r.ha_total_prog > 0.0 || r.kg_total_prog > 0.0 {
                valvs_con_2da_rc.insert(cn);
            }
            continue;
        }
        // Pasada 1
        let ha_prev: f64 = (0..d_ini).map(|d| hd[d]).sum();
        *rc_ha_prev.entry(cn.clone()).or_insert(0.0) += ha_prev;
        *rc_ha_lun.entry(cn.clone()).or_insert(0.0) += hd[0];
        *rc_ha_mar.entry(cn.clone()).or_insert(0.0) += hd[1];
        if let Some((best_d, _)) = hd
            .iter()
            .enumerate()
            .filter(|(_, &v)| v > 0.0)
            .max_by(|a, b| a.1.partial_cmp(b.1).unwrap_or(std::cmp::Ordering::Equal))
        {
            rc_dia_sem.entry(cn).or_insert(best_d);
        }
    }

    // 4. SAP semana actual por válvula (solo días previos a d_ini) y por turno (app.R líneas 17460-17506)
    let mut sap_ha_prev: HashMap<String, f64> = HashMap::new();
    let mut sap_kg_prev: HashMap<String, f64> = HashMap::new();
    let mut sap_ha_lun: HashMap<String, f64> = HashMap::new();
    let mut sap_kg_lun: HashMap<String, f64> = HashMap::new();
    let mut sap_ha_mar: HashMap<String, f64> = HashMap::new();
    let mut sap_kg_mar: HashMap<String, f64> = HashMap::new();

    for h in &bundle.hist_oficial {
        if h.semana != sem || (!h.campana.is_empty() && h.campana != *camp) {
            continue;
        }
        let cn = norm_codigo_kmz_str(&h.codigo_valv, &h.modulo, &h.turno, "");
        if cn.is_empty() {
            continue;
        }
        let hd = [h.ha_lunes, h.ha_martes, h.ha_miercoles, h.ha_jueves, h.ha_viernes, h.ha_sabado];
        let kd = [h.kg_lunes, h.kg_martes, h.kg_miercoles, h.kg_jueves, h.kg_viernes, h.kg_sabado];
        *sap_ha_prev.entry(cn.clone()).or_insert(0.0) += (0..d_ini).map(|d| hd[d]).sum::<f64>();
        *sap_kg_prev.entry(cn.clone()).or_insert(0.0) += (0..d_ini).map(|d| kd[d]).sum::<f64>();
        *sap_ha_lun.entry(cn.clone()).or_insert(0.0) += hd[0];
        *sap_kg_lun.entry(cn.clone()).or_insert(0.0) += kd[0];
        *sap_ha_mar.entry(cn.clone()).or_insert(0.0) += hd[1];
        *sap_kg_mar.entry(cn).or_insert(0.0) += kd[1];
    }

    // kg_real_turno desde df_cosecha (días < d_ini)
    let mut kg_real_turno: HashMap<KeyMTV, (f64, f64, f64)> = HashMap::new(); // (kg_prev, kg_lun, kg_mar)
    for c in &bundle.cosecha {
        if c.campana != *camp || c.semana != sem || c.es_testblock || c.kg_total <= 0.0 {
            continue;
        }
        let m = normalizar_modulo_acp(&c.modulo, &c.turno, camp);
        let t = turno_base_str(&c.turno);
        let v = limpiar_variedad(&c.variedad);
        let d_idx = if c.wday_idx >= 1 && c.wday_idx <= 6 {
            (c.wday_idx - 1) as usize
        } else {
            dia_index(&c.dia_sem).unwrap_or(0)
        };
        let e = kg_real_turno.entry((m, t, v)).or_insert((0.0, 0.0, 0.0));
        if d_idx < d_ini {
            e.0 += c.kg_total;
        }
        if d_idx == 0 {
            e.1 += c.kg_total;
        } else if d_idx == 1 {
            e.2 += c.kg_total;
        }
    }

    // 5. Factores florales y Alertas Destrabe
    let florales = compute_factores_florales(bundle, state, camp, sem);
    let mut floral_map: HashMap<KeyMTV, (f64, String)> = HashMap::new();
    for f in florales {
        floral_map.insert((f.modulo, f.turno, f.variedad), (f.factor_floral, f.tipo_efecto));
    }
    let dest_all = compute_destrabe_all(bundle, camp, sem);
    let mut dest_map = HashMap::new();
    for d in dest_all {
        dest_map.insert((d.mod_base.clone(), d.tur_base.clone(), d.var_base.clone()), d);
    }

    // 6. Construir `valvulas_calc` (app.R líneas 17529-17661)
    #[allow(dead_code)]
    struct ValvCalc {
        id: String,
        codigo: String,
        cn: String,
        sector: String,
        modulo: String,
        turno: String,
        variedad: String,
        area: f64,
        frec_dias: i32,
        frec_ant: f64,
        pct_lun: f64,
        pct_mar: f64,
        ha_prog: f64,
        kg_prog: f64,
        ha_lunes_rc: f64,
        ha_martes_rc: f64,
        kg_lunes_valv: f64,
        kg_martes_valv: f64,
        ha_faltante: f64,
        dia_7d: Option<usize>,
        kg_total_ant: f64,
        dia_asig: usize,
        dias_interv: f64,
        tiene_ciclo_previo: bool,
        ha_fresca: f64,
        kg_fresca: f64,
    }

    let mut valvs: Vec<ValvCalc> = Vec::new();
    for v in &bundle.valvulas {
        let m = normalizar_modulo_acp(&v.modulo, &v.turno, camp);
        let t = turno_base_str(&v.turno);
        let var = limpiar_variedad(&v.variedad);
        let k = (m.clone(), t.clone(), var.clone());
        if !keys_filtrados.contains(&k) || v.area <= 0.0 {
            continue;
        }
        let cn = norm_codigo_kmz_str(
            if !v.codigo_norm.is_empty() { &v.codigo_norm } else { &v.codigo },
            &v.modulo,
            &v.turno,
            &v.valvula,
        );
        let std_f = if var == "ROCIO" { 4.0 } else { 7.0 };
        let vf2 = frec_2s_map.get(&(cn.clone(), var.clone()));
        let fm_turno = frec_med_turno_s1
            .get(&k)
            .map(|xs| round1(xs.iter().sum::<f64>() / xs.len().max(1) as f64));
        let fm_mv = frec_med_mv_s1
            .get(&(m.clone(), var.clone()))
            .and_then(|xs| median(xs.clone()).map(round1));
        let frec_ant = vf2
            .map(|x| x.frec_s1_exacta)
            .or(fm_turno)
            .or(fm_mv)
            .unwrap_or(std_f);

        let frec_man = frec_manual_mv.get(&(m.clone(), var.clone())).copied();
        let frec_dias = if modo_manual {
            frec_man.unwrap_or(std_f as i32)
        } else {
            vf2.map(|x| x.dias_frecuencia)
                .or(frec_man)
                .unwrap_or(std_f as i32)
        };
        let dia_auto_valv = if modo_manual { None } else { vf2.map(|x| x.dia_proy) };

        let (pct_lun, pct_mar) = pct_rocio_map.get(&m).copied().unwrap_or((60.0, 60.0));

        let kg_prev_s = *sap_kg_prev.get(&cn).unwrap_or(&0.0);
        let ha_prev_r = *rc_ha_prev.get(&cn).unwrap_or(&0.0);
        let ha_prev_s = *sap_ha_prev.get(&cn).unwrap_or(&0.0);
        let ha_prog = if kg_prev_s > 0.0 && ha_prev_r > 0.0 {
            v.area.min(ha_prev_r)
        } else if kg_prev_s > 0.0 && ha_prev_s > 0.0 {
            v.area.min(ha_prev_s)
        } else if kg_prev_s > 0.0 {
            v.area
        } else {
            0.0
        };
        let kg_prog = if ha_prog > 0.0 && kg_prev_s > 0.0 { kg_prev_s } else { 0.0 };
        let kg_lun_s = *sap_kg_lun.get(&cn).unwrap_or(&0.0);
        let kg_mar_s = *sap_kg_mar.get(&cn).unwrap_or(&0.0);
        let ha_lun_rc = if kg_lun_s > 0.0 {
            rc_ha_lun.get(&cn).copied().unwrap_or(0.0).max(sap_ha_lun.get(&cn).copied().unwrap_or(0.0))
        } else {
            0.0
        };
        let ha_mar_rc = if kg_mar_s > 0.0 {
            rc_ha_mar.get(&cn).copied().unwrap_or(0.0).max(sap_ha_mar.get(&cn).copied().unwrap_or(0.0))
        } else {
            0.0
        };
        let ha_faltante = (v.area - ha_prog.min(v.area)).max(0.0);

        let ant = valv_7d_map.get(&cn);
        let dia_rect_ant = rectif_ant_map.get(&cn).copied();
        let dia_7d = dia_rect_ant.or_else(|| ant.map(|a| a.dia_7d));
        let dia_ultimo_ant = ant.map(|a| a.dia_ultimo);
        let kg_total_ant = ant.map(|a| a.kg_total).unwrap_or(0.0);
        let dia_hab = turno_dia_habitual.get(&(m.clone(), t.clone())).copied();
        let dia_base_ant = dia_7d.or(dia_hab);
        let dia_ruta_sem = rc_dia_sem.get(&cn).copied();

        let dia_natural = if let Some(dr) = dia_ruta_sem {
            dr
        } else if var == "ROCIO" {
            d_ini
        } else if let Some(dr_ant) = dia_rect_ant {
            desplazar_dia_frecuencia(dr_ant, frec_dias, 0, 5)
        } else if let Some(db) = dia_base_ant {
            desplazar_dia_frecuencia(db, frec_dias, 0, 5)
        } else if let Some(da) = dia_auto_valv {
            da
        } else {
            d_ini
        };
        let dia_asig = dia_natural.clamp(d_ini, d_fin);

        let dia_ant_ref = if var == "ROCIO" {
            dia_rect_ant.or(dia_ultimo_ant).or(dia_7d).or(dia_hab)
        } else {
            dia_rect_ant.or(dia_7d).or(dia_hab)
        };
        let dias_interv = if modo_manual {
            frec_dias as f64
        } else if let Some(da) = dia_ant_ref {
            ((7 - (da as i32 + 1)) + (dia_asig as i32 + 1)) as f64
        } else {
            frec_dias as f64
        };

        let ha_act = ha_prog.max(ha_lun_rc + ha_mar_rc);
        let kg_act = kg_prog.max(kg_lun_s + kg_mar_s);
        let es_fresca = kg_total_ant > 0.0 && dia_7d.is_some() && ha_act > 0.0;

        valvs.push(ValvCalc {
            id: v.id.clone(),
            codigo: v.codigo.clone(),
            cn,
            sector: normalizar_sector_acp(&v.sector, &m),
            modulo: m,
            turno: t,
            variedad: var,
            area: v.area,
            frec_dias,
            frec_ant,
            pct_lun,
            pct_mar,
            ha_prog: ha_prog.min(v.area),
            kg_prog,
            ha_lunes_rc: ha_lun_rc,
            ha_martes_rc: ha_mar_rc,
            kg_lunes_valv: kg_lun_s,
            kg_martes_valv: kg_mar_s,
            ha_faltante,
            dia_7d,
            kg_total_ant,
            dia_asig,
            dias_interv,
            tiene_ciclo_previo: dia_7d.is_some() || dia_auto_valv.is_some() || dia_ruta_sem.is_some(),
            ha_fresca: if es_fresca { ha_act } else { 0.0 },
            kg_fresca: if es_fresca { kg_act } else { 0.0 },
        });
    }

    // 7. Ediciones manuales existentes a conservar (para descontar hectáreas ya asignadas manualmente)
    let mut man_ha_turno: HashMap<KeyMTV, (f64, f64)> = HashMap::new(); // (ha_1ra, ha_2da)
    let mut locked_manual: HashSet<(KeyMTV, usize)> = HashSet::new();
    for ed in &state.ediciones_manuales {
        if ed.campana != *camp || ed.semana != sem || !ed.tipo_edicion.eq_ignore_ascii_case("manual") || ed.valor <= 0.0 {
            continue;
        }
        let m = normalizar_modulo_acp(&ed.modulo, &ed.turno, camp);
        let t = turno_base_str(&ed.turno);
        let v = limpiar_variedad(&ed.variedad);
        let k = (m, t, v);
        if let Some(di) = dia_index(&ed.campo) {
            if !(req.modo_reajuste && keys_filtrados.contains(&k) && di >= d_ini && di <= d_fin) {
                locked_manual.insert((k.clone(), di));
                let e = man_ha_turno.entry(k).or_insert((0.0, 0.0));
                e.0 += ed.ha_asignada_1ra;
                e.1 += ed.ha_asignada_2da;
            }
        }
    }

    // 8. Consolidar métricas por turno (`rend_turno`, app.R líneas 17785-18157)
    struct TurnoAcc {
        ha_prog: f64,
        ha_lun: f64,
        ha_mar: f64,
        ha_falt: f64,
        area_tot: f64,
        frec_num: f64,
        frec_ant_num_kg: f64,
        frec_ant_den_kg: f64,
        frec_ant_num_ar: f64,
        ha_fresca: f64,
        kg_fresca: f64,
    }
    let mut t_acc: HashMap<KeyMTV, TurnoAcc> = HashMap::new();
    for vc in &valvs {
        let k = (vc.modulo.clone(), vc.turno.clone(), vc.variedad.clone());
        let e = t_acc.entry(k).or_insert(TurnoAcc {
            ha_prog: 0.0,
            ha_lun: 0.0,
            ha_mar: 0.0,
            ha_falt: 0.0,
            area_tot: 0.0,
            frec_num: 0.0,
            frec_ant_num_kg: 0.0,
            frec_ant_den_kg: 0.0,
            frec_ant_num_ar: 0.0,
            ha_fresca: 0.0,
            kg_fresca: 0.0,
        });
        e.ha_prog += vc.ha_prog;
        e.ha_lun += vc.ha_lunes_rc;
        e.ha_mar += vc.ha_martes_rc;
        e.ha_falt += vc.ha_faltante;
        e.area_tot += vc.area;
        e.frec_num += vc.dias_interv * vc.area;
        let w_kg = vc.kg_total_ant.max(1.0);
        if vc.kg_total_ant > 0.0 {
            e.frec_ant_num_kg += vc.frec_ant * w_kg;
            e.frec_ant_den_kg += w_kg;
        }
        e.frec_ant_num_ar += vc.frec_ant * vc.area;
        e.ha_fresca += vc.ha_fresca;
        e.kg_fresca += vc.kg_fresca;
    }

    #[allow(dead_code)]
    struct TurnoRule {
        esta_proy: bool,
        semana_ant_no_fin: bool,
        turno_completo_lun_mar: bool,
        turno_completo_1ra: bool,
        turno_completo_2da: bool,
        ha_falt_neto_1ra: f64,
        ha_falt_neto_2da: f64,
        tiene_cos_act: bool,
        cosecho_lun: bool,
        cosecho_mar: bool,
        kg_lun_real: f64,
        kg_mar_real: f64,
        kg_real_sem: f64,
        ha_prog_turno: f64,
        rend_aplicar: f64,
        rend_ant: f64,
        rend_proy: f64,
        rend_sem_act: f64,
        rend_lun_turno: Option<f64>,
        rend_mar_turno: Option<f64>,
        factor_floral: f64,
        tipo_floral: String,
        es_sobreproy: bool,
        ratio_verde: Option<f64>,
        motivo: String,
    }

    let mut turno_rules: HashMap<KeyMTV, TurnoRule> = HashMap::new();
    for (k, acc) in t_acc {
        let proy_kg = *proy_turno.get(&k).unwrap_or(&0.0);
        let esta_proy = proy_kg > 0.0;
        let (kg_real_sem, kg_lun_real, kg_mar_real) = kg_real_turno.get(&k).copied().unwrap_or((0.0, 0.0, 0.0));
        let (_, ha_ant, rend_ant, ult_d_ant) = rend_ant_turno.get(&k).copied().unwrap_or((0.0, 0.0, 0.0, None));
        let (ha_man_1, ha_man_2) = man_ha_turno.get(&k).copied().unwrap_or((0.0, 0.0));
        let ha_real_2da = *ha_real_2da_map.get(&k).unwrap_or(&0.0);

        let ha_falt_neto_1ra = (acc.area_tot - acc.ha_prog - ha_man_1).max(0.0);
        let turno_completo_1ra = ha_falt_neto_1ra <= 0.05;
        let ha_falt_neto_2da = (acc.area_tot - ha_real_2da - ha_man_2).max(0.0);
        let turno_completo_2da = ha_falt_neto_2da <= 0.05;

        let rend_proy = if acc.area_tot > 0.0 && proy_kg > 0.0 {
            proy_kg / acc.area_tot
        } else {
            0.0
        };
        let std_f = if k.2 == "ROCIO" { 4.0 } else { 7.0 };
        let frec_sem = if acc.area_tot > 0.0 { round1(acc.frec_num / acc.area_tot) } else { std_f };
        let frec_ant = if acc.frec_ant_den_kg > 0.0 {
            round1(acc.frec_ant_num_kg / acc.frec_ant_den_kg)
        } else if acc.area_tot > 0.0 {
            round1(acc.frec_ant_num_ar / acc.area_tot)
        } else {
            std_f
        };
        let frec_base = if rend_ant > 0.0 { frec_ant } else { std_f };
        let (factor_frec, _) = calcular_factor_frecuencia(round1(frec_sem - frec_base), frec_base, state.elasticidad_frec);

        let es_remanente = acc.ha_prog == 0.0
            && kg_real_sem > 0.0
            && ((kg_real_sem / proy_kg.max(1.0)) < 0.15 || (kg_real_sem / acc.area_tot.max(0.1)) < 50.0);
        let cosecho_lun = kg_lun_real > 0.0;
        let cosecho_mar = kg_mar_real > 0.0;
        let tiene_cos_act = !es_remanente && (kg_real_sem > 0.0 || cosecho_lun || cosecho_mar);

        let ha_rec_turno = if kg_real_sem > 0.0 && acc.ha_prog > 0.0 {
            acc.ha_prog
        } else if kg_real_sem > 0.0 {
            round2((kg_real_sem / rend_proy.max(1.0)).min(acc.area_tot))
        } else {
            0.0
        };
        let prop_avance = if acc.area_tot > 0.0 { (ha_rec_turno / acc.area_tot).min(1.0) } else { 0.0 };

        let semana_ant_no_fin = ha_ant > 0.0
            && ha_ant < 0.95 * acc.area_tot
            && matches!(ult_d_ant, Some(4) | Some(5))
            && (cosecho_lun || cosecho_mar);
        let turno_completo_lun_mar = !semana_ant_no_fin
            && tiene_cos_act
            && (acc.ha_falt <= 0.05 || (acc.area_tot - ha_rec_turno) <= 0.05);

        let kg_lm = kg_lun_real + kg_mar_real;
        let ha_lm = (if kg_lun_real > 0.0 { if acc.ha_lun > 0.0 { acc.ha_lun } else { acc.area_tot } } else { 0.0 })
            + (if kg_mar_real > 0.0 { if acc.ha_mar > 0.0 { acc.ha_mar } else { acc.area_tot } } else { 0.0 });
        let rend_sem_bruto = if kg_real_sem > 0.0 && ha_rec_turno > 0.0 {
            kg_real_sem / ha_rec_turno
        } else if kg_lm > 0.0 && ha_lm > 0.0 {
            kg_lm / ha_lm
        } else {
            0.0
        };
        let rend_sem_act = if rend_sem_bruto > 0.0 {
            rend_sem_bruto
        } else if rend_ant > 0.0 {
            rend_ant
        } else {
            rend_proy
        };
        let rend_lun_turno = if kg_lun_real > 0.0 && acc.ha_lun > 0.0 {
            Some(kg_lun_real / acc.ha_lun)
        } else if kg_lun_real > 0.0 && acc.area_tot > 0.0 {
            Some(kg_lun_real / acc.area_tot)
        } else {
            None
        };
        let rend_mar_turno = if kg_mar_real > 0.0 && acc.ha_mar > 0.0 {
            Some(kg_mar_real / acc.ha_mar)
        } else if kg_mar_real > 0.0 && acc.area_tot > 0.0 {
            Some(kg_mar_real / acc.area_tot)
        } else {
            None
        };

        let rend_fresco = if acc.ha_fresca > 0.0 { acc.kg_fresca / acc.ha_fresca } else { 0.0 };
        let prop_fresca = if acc.area_tot > 0.0 { (acc.ha_fresca / acc.area_tot).min(1.0) } else { 0.0 };
        let tiene_fresca = acc.ha_fresca > 0.0 && acc.kg_fresca > 0.0;

        let (factor_floral, tipo_floral) = floral_map
            .get(&k)
            .cloned()
            .unwrap_or((1.0, "Neutro".to_string()));
        let mb = modulo_base_str(&k.0);
        let dest = dest_map.get(&(mb, k.1.clone(), k.2.clone()));
        let nivel_dest = dest.map(|d| d.nivel_alerta.as_str()).unwrap_or("NORMAL");
        let es_cola = dest.map(|d| d.es_cola_destrabe).unwrap_or(false);
        let es_sobreproy = dest.map(|d| d.es_sobreproy).unwrap_or(false);
        let score_dest = dest.map(|d| d.score_efectivo).unwrap_or(0);
        let delta_avanz = dest.and_then(|d| d.delta_avanz_conteo);
        let ratio_verde = dest.and_then(|d| d.ratio_verde);
        let kg_ref_dest = dest.map(|d| d.kg_reforecast_1).unwrap_or(0.0);
        let rend_ref_s1 = if kg_ref_dest > 0.0 && acc.area_tot > 0.0 { kg_ref_dest / acc.area_tot } else { 0.0 };

        let es_ciclo_corto = k.2 == "ROCIO";
        let rend_base_turno = if turno_completo_lun_mar && es_ciclo_corto {
            rend_sem_act
        } else if semana_ant_no_fin && tiene_fresca && prop_fresca > umbral_prop {
            rend_fresco
        } else if semana_ant_no_fin {
            if rend_ant > 0.0 { rend_ant } else { rend_proy }
        } else if !tiene_cos_act {
            if rend_ant > 0.0 { rend_ant } else { rend_proy }
        } else if prop_avance > umbral_prop {
            rend_sem_act
        } else {
            if rend_ant > 0.0 { rend_ant } else { rend_proy }
        };

        let factor_techo = if !omitir_techo {
            1.25
        } else if nivel_dest == "ROJA" && es_cola {
            1.35
        } else if nivel_dest == "ROJA" {
            1.60
        } else if nivel_dest == "AMBAR" {
            1.40
        } else {
            1.25
        };
        let en_prot_dest = omitir_techo && matches!(nivel_dest, "ROJA" | "AMBAR");
        let rend_tope_dest = if nivel_dest == "ROJA" && es_cola && rend_ant > 0.0 {
            rend_ant.min((factor_techo * rend_proy).max(0.80 * rend_ant).max(1.10 * rend_ref_s1))
        } else if nivel_dest == "AMBAR" && rend_ant > 0.0 {
            (factor_techo * rend_proy).max(0.75 * rend_ant)
        } else {
            factor_techo * rend_proy
        };

        let usa_base_s1 = (rend_base_turno - rend_ant).abs() < 1e-6 && rend_ant > 0.0;
        let muestra_peq = tiene_cos_act && !semana_ant_no_fin && prop_avance >= 0.05 && prop_avance <= umbral_prop && rend_sem_bruto > 0.0;
        let veto_castigo = usa_base_s1 && muestra_peq && factor_floral < 1.0 && rend_sem_bruto >= 0.95 * rend_ant;
        let veto_premio = usa_base_s1 && muestra_peq && factor_floral > 1.0 && rend_sem_bruto <= 0.80 * rend_ant;
        let veto_conteo = omitir_techo && usa_base_s1 && factor_floral < 1.0 && en_prot_dest && delta_avanz.map(|d| d >= 15.0).unwrap_or(false);
        let suav_sp = omitir_techo && usa_base_s1 && es_sobreproy && factor_floral < 0.85 && delta_avanz.map(|d| d >= 0.0).unwrap_or(false) && rend_ref_s1 >= 0.95 * rend_ant;
        let freno_sp = omitir_techo && es_sobreproy && usa_base_s1;

        let factor_fl_ef = if veto_castigo || veto_premio || veto_conteo {
            1.0
        } else if suav_sp {
            0.85
        } else if freno_sp {
            factor_floral.min(1.0)
        } else {
            factor_floral
        };

        let rend_s1_fl = round2(rend_ant * factor_fl_ef * factor_frec);
        let excede_25 = usa_base_s1 && esta_proy && rend_proy > 0.0 && !en_prot_dest && !freno_sp && rend_s1_fl > 1.25 * rend_proy;
        let tope_dest_ap = usa_base_s1 && esta_proy && rend_proy > 0.0 && en_prot_dest && rend_s1_fl > rend_tope_dest;

        let rend_con_fl = if semana_ant_no_fin && tiene_fresca && prop_fresca > umbral_prop {
            round2(rend_base_turno)
        } else if tiene_cos_act && prop_avance > umbral_prop {
            round2(rend_base_turno)
        } else if freno_sp {
            round2(rend_ant.min(rend_base_turno * factor_fl_ef * factor_frec))
        } else if excede_25 {
            round2(rend_proy)
        } else if tope_dest_ap {
            round2(rend_tope_dest)
        } else {
            round2(rend_base_turno * factor_fl_ef * factor_frec)
        };

        let rend_aplicar = if !esta_proy || (turno_completo_lun_mar && !es_ciclo_corto) {
            0.0
        } else {
            rend_con_fl
        };

        let motivo = if !esta_proy {
            "No proyectado".to_string()
        } else if turno_completo_lun_mar && !es_ciclo_corto {
            "Cerró 100% en Lun/Mar".to_string()
        } else if semana_ant_no_fin && !(tiene_fresca && prop_fresca > umbral_prop) {
            format!("Cierre S-1 incompleta (Rend S-1: {:.0} kg/ha)", rend_aplicar)
        } else if tiene_cos_act && prop_avance > umbral_prop {
            format!("Avance >{:.0}% (Rend act sem: {:.0} kg/ha)", state.umbral_avance, rend_sem_act)
        } else if excede_25 {
            format!("Sin avance previo (Rend proy: {:.0} kg/ha) • >+25% Proy", rend_proy)
        } else if suav_sp {
            format!(
                "Sobreproyección (Score {}) • Conteo estable ({:+.0}%): castigo atenuado a -15% ({:.1} kg/ha)",
                score_dest,
                delta_avanz.unwrap_or(0.0),
                rend_aplicar
            )
        } else if freno_sp {
            format!("Sobreproyección (Score {}): tope <= S-1 ({:.1} kg/ha)", score_dest, rend_aplicar)
        } else if tope_dest_ap {
            format!("Destrabe {} (Score {}): tope {:.0} kg/ha", nivel_dest, score_dest, rend_aplicar)
        } else {
            format!("Ajuste automático ({:.0} kg/ha) • {}", rend_aplicar, tipo_floral)
        };

        turno_rules.insert(
            k,
            TurnoRule {
                esta_proy,
                semana_ant_no_fin,
                turno_completo_lun_mar,
                turno_completo_1ra,
                turno_completo_2da,
                ha_falt_neto_1ra,
                ha_falt_neto_2da,
                tiene_cos_act,
                cosecho_lun,
                cosecho_mar,
                kg_lun_real,
                kg_mar_real,
                kg_real_sem,
                ha_prog_turno: acc.ha_prog,
                rend_aplicar,
                rend_ant,
                rend_proy,
                rend_sem_act,
                rend_lun_turno,
                rend_mar_turno,
                factor_floral,
                tipo_floral,
                es_sobreproy,
                ratio_verde,
                motivo,
            },
        );
    }

    // 9. Generar registros por válvula (Componentes 1, 2, 3A, 3B — app.R líneas 18253-18500)
    struct RegValv {
        id: String,
        codigo: String,
        sector: String,
        modulo: String,
        turno: String,
        variedad: String,
        dia: usize,
        kg: f64,
        ha: f64,
        num_pasada: i32,
        motivo: String,
    }
    let mut regs: Vec<RegValv> = Vec::new();
    let mut reg_mar_info: HashMap<String, (f64, f64)> = HashMap::new(); // cn -> (ha_mar_reg, kg_mar_reg)
    let mut ha_2da_ya_asig: HashMap<KeyMTV, f64> = HashMap::new();

    // Agrupar índices de válvulas por turno
    let mut valvs_by_t: HashMap<KeyMTV, Vec<usize>> = HashMap::new();
    for (idx, vc) in valvs.iter().enumerate() {
        valvs_by_t
            .entry((vc.modulo.clone(), vc.turno.clone(), vc.variedad.clone()))
            .or_default()
            .push(idx);
    }

    for (k, idxs) in &valvs_by_t {
        let tr = match turno_rules.get(k) {
            Some(r) if r.esta_proy => r,
            _ => continue,
        };
        let sec_vis = sector_u.get(k).cloned().unwrap_or_else(|| valvs[idxs[0]].sector.clone());
        let es_rocio = k.2 == "ROCIO";

        // Precalcular campos por válvula en el turno (Lunes/Martes cierre y 2da pasada)
        #[allow(dead_code)]
        struct VExt {
            idx: usize,
            valv_cos_lun: bool,
            valv_cos_mar: bool,
            valv_cerro_lm: bool,
            valv_tiene_2da: bool,
            ha_cos_lun: f64,
            ha_cos_mar: f64,
            ha_cerrada_lm: f64,
            rend_valv_lun: f64,
            rend_valv_mar: f64,
        }
        let mut exts = Vec::with_capacity(idxs.len());
        for &idx in idxs {
            let vc = &valvs[idx];
            let no_s1 = vc.dia_7d.is_none() || vc.kg_total_ant <= 0.0;
            let valv_cos_lun = vc.ha_lunes_rc > 0.0 || (tr.semana_ant_no_fin && tr.cosecho_lun && no_s1 && vc.ha_prog == 0.0);
            let valv_cos_mar = vc.ha_martes_rc > 0.0 || (tr.semana_ant_no_fin && !tr.cosecho_lun && tr.cosecho_mar && no_s1 && vc.ha_prog == 0.0);
            let valv_cerro_lm = tr.semana_ant_no_fin && no_s1 && (valv_cos_lun || valv_cos_mar);
            let valv_tiene_2da = valvs_con_2da_rc.contains(&vc.cn);

            let ha_cos_lun = if tr.kg_lun_real <= 0.0 && vc.kg_lunes_valv <= 0.0 {
                0.0
            } else if vc.ha_lunes_rc > 0.0 {
                vc.ha_lunes_rc
            } else if valv_cos_lun {
                vc.area
            } else if !tr.semana_ant_no_fin && tr.cosecho_lun && !tr.cosecho_mar && tr.ha_prog_turno == 0.0 {
                vc.area
            } else if !tr.semana_ant_no_fin && tr.cosecho_lun && tr.cosecho_mar && tr.ha_prog_turno == 0.0 {
                round2(vc.area * (tr.kg_lun_real / tr.kg_real_sem.max(1.0)))
            } else if !tr.semana_ant_no_fin && tr.turno_completo_lun_mar && !tr.cosecho_mar && tr.ha_prog_turno == 0.0 {
                vc.area
            } else {
                0.0
            };
            let ha_cos_mar = if tr.kg_mar_real <= 0.0 && vc.kg_martes_valv <= 0.0 {
                0.0
            } else if vc.ha_martes_rc > 0.0 {
                vc.ha_martes_rc
            } else if valv_cos_mar {
                vc.area
            } else if !tr.semana_ant_no_fin && !tr.cosecho_lun && tr.cosecho_mar && tr.ha_prog_turno == 0.0 {
                vc.area
            } else if !tr.semana_ant_no_fin && tr.cosecho_lun && tr.cosecho_mar && tr.ha_prog_turno == 0.0 {
                round2(vc.area * (tr.kg_mar_real / tr.kg_real_sem.max(1.0)))
            } else {
                0.0
            };
            let ha_cerrada_lm = vc.area.min(ha_cos_lun + ha_cos_mar);
            let rend_valv_lun = if vc.kg_lunes_valv > 0.0 && ha_cos_lun > 0.0 {
                round2(vc.kg_lunes_valv / ha_cos_lun)
            } else if let Some(rl) = tr.rend_lun_turno {
                round2(rl)
            } else if tr.rend_sem_act > 0.0 {
                round2(tr.rend_sem_act)
            } else {
                round2(tr.rend_proy)
            };
            let rend_valv_mar = if vc.kg_martes_valv > 0.0 && ha_cos_mar > 0.0 {
                round2(vc.kg_martes_valv / ha_cos_mar)
            } else if let Some(rm) = tr.rend_mar_turno {
                round2(rm)
            } else if tr.rend_sem_act > 0.0 {
                round2(tr.rend_sem_act)
            } else {
                round2(tr.rend_proy)
            };
            exts.push(VExt {
                idx,
                valv_cos_lun,
                valv_cos_mar,
                valv_cerro_lm,
                valv_tiene_2da,
                ha_cos_lun,
                ha_cos_mar,
                ha_cerrada_lm,
                rend_valv_lun,
                rend_valv_mar,
            });
        }

        // Componente 1: PASADA REGULAR (app.R líneas 18253-18326)
        if !tr.turno_completo_lun_mar && !tr.turno_completo_1ra {
            let mut ha_regs: Vec<(usize, f64, usize)> = Vec::new();
            for ex in &exts {
                let vc = &valvs[ex.idx];
                let ha_r = if tr.semana_ant_no_fin && ex.valv_cerro_lm && ex.ha_cerrada_lm >= 0.90 * vc.area {
                    0.0
                } else if tr.semana_ant_no_fin && ex.valv_cerro_lm {
                    (vc.area - ex.ha_cerrada_lm).max(0.0)
                } else if tr.semana_ant_no_fin || tr.tiene_cos_act {
                    vc.ha_faltante
                } else {
                    vc.area
                };
                let dia_r = if es_rocio {
                    d_ini
                } else if tr.semana_ant_no_fin && vc.tiene_ciclo_previo {
                    vc.dia_asig
                } else if tr.semana_ant_no_fin {
                    d_ini
                } else if tr.tiene_cos_act && vc.ha_prog > 0.0 && vc.ha_faltante > 0.02 {
                    d_ini
                } else {
                    vc.dia_asig
                };
                ha_regs.push((ex.idx, ha_r, dia_r.clamp(d_ini, d_fin)));
            }
            let tot_ha: f64 = ha_regs.iter().map(|x| x.1).sum();
            let scale = if tot_ha > tr.ha_falt_neto_1ra && tot_ha > 0.0 {
                tr.ha_falt_neto_1ra / tot_ha
            } else {
                1.0
            };
            for (pos, (idx, ha_r, dia_r)) in ha_regs.into_iter().enumerate() {
                let vc = &valvs[idx];
                let ex = &exts[pos];
                let ha_final = round2(ha_r * scale);
                if ha_final <= 0.0 {
                    continue;
                }
                let rend_v = if tr.semana_ant_no_fin && ex.valv_cerro_lm {
                    round2((if tr.rend_ant > 0.0 { tr.rend_ant } else { tr.rend_proy }) * tr.factor_floral)
                } else {
                    tr.rend_aplicar
                };
                let kg_final = round2(ha_final * rend_v);
                if kg_final <= 0.0 {
                    continue;
                }
                if dia_r == 1 {
                    let me = reg_mar_info.entry(vc.cn.clone()).or_insert((0.0, 0.0));
                    me.0 += ha_final;
                    me.1 += kg_final;
                }
                regs.push(RegValv {
                    id: vc.id.clone(),
                    codigo: vc.codigo.clone(),
                    sector: sec_vis.clone(),
                    modulo: vc.modulo.clone(),
                    turno: vc.turno.clone(),
                    variedad: vc.variedad.clone(),
                    dia: dia_r,
                    kg: kg_final,
                    ha: ha_final,
                    num_pasada: 1,
                    motivo: tr.motivo.clone(),
                });
            }
        }

        // Componentes 2, 3A y 3B: 2da pasada exclusiva de ROCIO (app.R líneas 18331-18474)
        if es_rocio && !tr.turno_completo_2da {
            // 3A: 2da pasada de cosecha del Lunes -> Jueves (idx 3), o Martes->Viernes si rectif Martes
            if !tr.semana_ant_no_fin {
                let lun_cands: Vec<&VExt> = exts
                    .iter()
                    .filter(|ex| ex.ha_cos_lun > 0.0 && !ex.valv_tiene_2da)
                    .collect();
                let tot_2l: f64 = lun_cands.iter().map(|ex| ex.ha_cos_lun).sum();
                let sc_l = if tot_2l > tr.ha_falt_neto_2da && tot_2l > 0.0 {
                    tr.ha_falt_neto_2da / tot_2l
                } else {
                    1.0
                };
                for ex in lun_cands {
                    let vc = &valvs[ex.idx];
                    let dia_2da = if rectif_martes_ids.contains(&vc.cn) { 4 } else { 3 };
                    if dia_2da < d_ini || dia_2da > d_fin {
                        continue;
                    }
                    let ha_2 = round2(ex.ha_cos_lun * sc_l);
                    let pct = vc.pct_lun / 100.0;
                    let kg_2 = round2(ha_2 * round2(ex.rend_valv_lun * pct));
                    if kg_2 > 0.0 && ha_2 > 0.0 {
                        *ha_2da_ya_asig.entry(k.clone()).or_insert(0.0) += ha_2;
                        regs.push(RegValv {
                            id: vc.id.clone(),
                            codigo: vc.codigo.clone(),
                            sector: sec_vis.clone(),
                            modulo: vc.modulo.clone(),
                            turno: vc.turno.clone(),
                            variedad: vc.variedad.clone(),
                            dia: dia_2da,
                            kg: kg_2,
                            ha: ha_2,
                            num_pasada: 2,
                            motivo: format!("2da pasada Rocío (Rend Lunes: {:.0} kg/ha • {:.0}% sin floración)", ex.rend_valv_lun, vc.pct_lun),
                        });
                    }
                }

                // 3B: 2da pasada de cosecha del Martes (real o programada) -> Viernes (idx 4)
                if d_fin >= 4 {
                    let ya_asig = *ha_2da_ya_asig.get(k).unwrap_or(&0.0);
                    let cupo = (tr.ha_falt_neto_2da - ya_asig).max(0.0);
                    if cupo > 0.05 {
                        let mar_cands: Vec<(&VExt, f64, f64)> = exts
                            .iter()
                            .filter_map(|ex| {
                                if ex.valv_tiene_2da {
                                    return None;
                                }
                                let vc = &valvs[ex.idx];
                                let (ha_m_reg, kg_m_reg) = reg_mar_info.get(&vc.cn).copied().unwrap_or((0.0, 0.0));
                                let rend_m_reg = if ha_m_reg > 0.0 { kg_m_reg / ha_m_reg } else { 0.0 };
                                let ha_base = if ex.ha_cos_mar > 0.0 { ex.ha_cos_mar } else { ha_m_reg };
                                if ha_base <= 0.0 {
                                    return None;
                                }
                                // Regla app.R línea 18452: evitar 2da pasada sintética si Sobreproyección o Ratio Verde <= 1.20
                                if ex.ha_cos_mar == 0.0
                                    && omitir_techo
                                    && (tr.es_sobreproy || tr.ratio_verde.unwrap_or(99.0) <= 1.20)
                                {
                                    return None;
                                }
                                let rend_base = if ex.ha_cos_mar > 0.0 {
                                    ex.rend_valv_mar
                                } else if rend_m_reg > 0.0 {
                                    rend_m_reg
                                } else {
                                    tr.rend_aplicar
                                };
                                Some((ex, ha_base, rend_base))
                            })
                            .collect();
                        let tot_2m: f64 = mar_cands.iter().map(|x| x.1).sum();
                        let sc_m = if tot_2m > cupo && tot_2m > 0.0 { cupo / tot_2m } else { 1.0 };
                        for (ex, ha_base, rend_base) in mar_cands {
                            if 4 < d_ini || 4 > d_fin {
                                continue;
                            }
                            let vc = &valvs[ex.idx];
                            let ha_2 = round2(ha_base * sc_m);
                            let pct = vc.pct_mar / 100.0;
                            let kg_2 = round2(ha_2 * round2(rend_base * pct));
                            if kg_2 > 0.0 && ha_2 > 0.0 {
                                regs.push(RegValv {
                                    id: vc.id.clone(),
                                    codigo: vc.codigo.clone(),
                                    sector: sec_vis.clone(),
                                    modulo: vc.modulo.clone(),
                                    turno: vc.turno.clone(),
                                    variedad: vc.variedad.clone(),
                                    dia: 4,
                                    kg: kg_2,
                                    ha: ha_2,
                                    num_pasada: 2,
                                    motivo: format!("2da pasada Rocío (Rend Martes: {:.0} kg/ha • {:.0}% sin floración)", rend_base, vc.pct_mar),
                                });
                            }
                        }
                    }
                }
            }
        }
    }

    // 10. Limpiar ediciones automáticas y ajuste_valvulas previos del alcance (filtros + rango [Desde, Hasta])
    state.ediciones_manuales.retain(|ed| {
        if ed.campana != *camp || ed.semana != sem {
            return true;
        }
        let m = normalizar_modulo_acp(&ed.modulo, &ed.turno, camp);
        let t = turno_base_str(&ed.turno);
        let v = limpiar_variedad(&ed.variedad);
        if !keys_filtrados.contains(&(m, t, v)) {
            return true;
        }
        if let Some(di) = dia_index(&ed.campo) {
            if di < d_ini || di > d_fin {
                return true;
            }
        }
        if !req.sobreescribir_manuales && ed.tipo_edicion.eq_ignore_ascii_case("manual") {
            return true;
        }
        false
    });
    state.ajuste_valvulas.retain(|av| {
        if av.campana != *camp || av.semana != sem {
            return true;
        }
        let m = normalizar_modulo_acp(&av.modulo, &av.turno, camp);
        let t = turno_base_str(&av.turno);
        let v = limpiar_variedad(&av.variedad);
        if !keys_filtrados.contains(&(m, t, v)) {
            return true;
        }
        if let Some(di) = dia_index(&av.dia_asignado) {
            if di < d_ini || di > d_fin {
                return true;
            }
        }
        false
    });

    // 11. Guardar `ajuste_valvulas` y consolidar `auto_ediciones` por (Sector, Módulo, Turno, Variedad, Día)
    type CellKey = (String, String, String, String, usize);
    let mut cell_agg: HashMap<CellKey, (f64, f64, f64, f64, f64, String)> = HashMap::new();
    for r in regs {
        let k_mtv = (r.modulo.clone(), r.turno.clone(), r.variedad.clone());
        if locked_manual.contains(&(k_mtv, r.dia)) {
            continue;
        }
        state.ajuste_valvulas.push(AjusteValvula {
            campana: camp.clone(),
            semana: sem,
            id: r.id,
            codigo: r.codigo,
            sector: r.sector.clone(),
            modulo: r.modulo.clone(),
            turno: r.turno.clone(),
            variedad: r.variedad.clone(),
            dia_asignado: DIAS_SEMANA[r.dia].to_string(),
            kg_asignado: r.kg,
            ha_asignada: r.ha,
            num_pasada: r.num_pasada,
            motivo_ajuste: r.motivo.clone(),
        });
        let ck = (r.sector, r.modulo, r.turno, r.variedad, r.dia);
        let e = cell_agg.entry(ck).or_insert((0.0, 0.0, 0.0, 0.0, 0.0, r.motivo));
        e.0 += r.kg;
        if r.num_pasada == 2 {
            e.3 += r.ha;
            e.4 += r.kg;
        } else {
            e.1 += r.ha;
            e.2 += r.kg;
        }
    }

    let mut turnos_set: HashSet<KeyMTV> = HashSet::new();
    let mut celdas_escritas = 0usize;
    let mut total_kg = 0.0;
    for ((sec, m, t, v, d), (kg_tot, ha1, kg1, ha2, kg2, mot)) in cell_agg {
        let val = round2(kg_tot);
        if val <= 0.0 {
            continue;
        }
        state.ediciones_manuales.push(EdicionManual {
            campana: camp.clone(),
            semana: sem,
            sector: sec,
            modulo: m.clone(),
            turno: t.clone(),
            variedad: v.clone(),
            campo: DIAS_SEMANA[d].to_string(),
            valor: val,
            fecha_edicion: now_str.clone(),
            tipo_edicion: "auto".to_string(),
            ha_asignada: round2(ha1 + ha2),
            ha_asignada_1ra: round2(ha1),
            kg_asignado_1ra: round2(kg1),
            ha_asignada_2da: round2(ha2),
            kg_asignado_2da: round2(kg2),
            motivo_ajuste: mot,
        });
        turnos_set.insert((m, t, v));
        celdas_escritas += 1;
        total_kg += val;
    }

    let accion = if req.modo_reajuste { "Reajuste" } else { "Ajuste automático" };
    AutoAjusteResult {
        turnos_ajustados: turnos_set.len(),
        celdas_escritas,
        total_kg_proyectado_dias: round1(total_kg),
        mensaje: format!(
            "{} aplicado ({} → {}): {} turnos, {} celdas, {:.0} kg proyectados.",
            accion, req.dia_desde, req.dia_hasta, turnos_set.len(), celdas_escritas, total_kg
        ),
    }
}
