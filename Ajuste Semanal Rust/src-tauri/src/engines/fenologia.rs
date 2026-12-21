use std::collections::{HashMap, HashSet};

use crate::engines::ajuste::build_detalle_view;
use crate::engines::floral::compute_factores_florales;
use crate::engines::rutas_concil::norm_codigo_kmz_str;
use crate::models::{
    BundleRoot, FenologiaCardsDto, FenologiaGrupoSerie, FenologiaSerieRow, FenologiaViewResponse,
    FilterState, FrecuenciaHeatmapRow, UserState,
};
use crate::norm::{
    calcular_factor_frecuencia, clasificar_programa_comercial, cumple_filtro_breeder,
    expandir_grupos_modulos, inferir_tipo_modulo, limpiar_variedad, modulo_base_str,
    normalizar_modulo_acp, orden_semana_campana, turno_base_str,
};

pub fn build_fenologia_view(
    bundle: &BundleRoot,
    state: &UserState,
    filters: &FilterState,
) -> FenologiaViewResponse {
    let camp = &filters.campana;
    let es_2026 = camp.contains("2026") || camp.starts_with("26");
    let mods_grupo = expandir_grupos_modulos(&filters.grupo);

    let filter_mtv = |m: &str, t: &str, v: &str, tipo_raw: &str| -> bool {
        let tipo = inferir_tipo_modulo(m, tipo_raw);
        let prog = clasificar_programa_comercial(v, &tipo, m);
        if !cumple_filtro_breeder(&prog, &filters.breeder) {
            return false;
        }
        let mb = modulo_base_str(m);
        if !mods_grupo.is_empty() && !mods_grupo.contains(m) && !mods_grupo.contains(&mb) {
            return false;
        }
        if !filters.modulo.is_empty()
            && !filters
                .modulo
                .iter()
                .any(|x| x == m || modulo_base_str(x) == mb)
        {
            return false;
        }
        if !filters.turno.is_empty() && !filters.turno.iter().any(|x| turno_base_str(x) == t) {
            return false;
        }
        if !filters.variedad.is_empty()
            && !filters.variedad.iter().any(|x| limpiar_variedad(x) == v)
        {
            return false;
        }
        true
    };

    // Cosecha semanal + desglose diario de S-1 para la dona compacta + series por agrupar_por (6 dimensiones)
    let dims = &filters.agrupar_por;
    let has_dim = |d: &str| dims.is_empty() || dims.iter().any(|x| x.eq_ignore_ascii_case(d));
    let grp_sec = has_dim("Sector");
    let grp_mod = has_dim("Módulo") || has_dim("Modulo");
    let grp_tur = has_dim("Turno");
    let grp_var = has_dim("Variedad");
    let grp_tip = has_dim("Tipo");
    let grp_brd = has_dim("Breeder");
    let grp_key = |sec: &str, m: &str, t: &str, v: &str, tipo_raw: &str| -> String {
        let mut parts = Vec::new();
        let tipo = inferir_tipo_modulo(m, tipo_raw);
        let prog = clasificar_programa_comercial(v, &tipo, m);
        if grp_sec && !sec.is_empty() { parts.push(format!("S{}", sec)); }
        if grp_mod { parts.push(format!("M{}", m)); }
        if grp_tur { parts.push(format!("T{}", t)); }
        if grp_var { parts.push(v.to_string()); }
        if grp_tip { parts.push(tipo); }
        if grp_brd { parts.push(prog.replace("Kg ", "")); }
        if parts.is_empty() { "Consolidado".to_string() } else { parts.join(" · ") }
    };

    // Área oficial por grupo desde df_valvulas
    let mut area_grp: HashMap<String, f64> = HashMap::new();
    for v in &bundle.valvulas {
        let m = normalizar_modulo_acp(&v.modulo, &v.turno, camp);
        let t = turno_base_str(&v.turno);
        let var = limpiar_variedad(&v.variedad);
        if !filter_mtv(&m, &t, &var, "") {
            continue;
        }
        *area_grp.entry(grp_key(&v.sector, &m, &t, &var, "")).or_insert(0.0) += v.area;
    }

    let mut cos_sem: HashMap<i32, (f64, f64)> = HashMap::new();
    let mut cos_grp_sem: HashMap<String, HashMap<i32, (f64, f64)>> = HashMap::new();
    let mut sems: HashSet<i32> = HashSet::new();
    let mut s1_dias = [0.0f64; 6];
    let sem_previa = filters.semana - 1;
    for c in &bundle.cosecha {
        if c.campana != *camp || c.es_testblock {
            continue;
        }
        let m = normalizar_modulo_acp(&c.modulo, &c.turno, camp);
        let t = turno_base_str(&c.turno);
        let v = limpiar_variedad(&c.variedad);
        if !filter_mtv(&m, &t, &v, &c.tipo_cosecha) {
            continue;
        }
        let e = cos_sem.entry(c.semana).or_insert((0.0, 0.0));
        e.0 += c.kg_total;
        e.1 += c.area;
        let gk = grp_key(&c.sector, &m, &t, &v, &c.tipo_cosecha);
        let ge = cos_grp_sem.entry(gk).or_default().entry(c.semana).or_insert((0.0, 0.0));
        ge.0 += c.kg_total;
        ge.1 += c.area;
        sems.insert(c.semana);
        if c.semana == sem_previa {
            let idx = if c.wday_idx >= 1 && c.wday_idx <= 6 {
                (c.wday_idx - 1) as usize
            } else {
                0
            };
            s1_dias[idx] += c.kg_total;
        }
    }
    for d in 0..6 {
        s1_dias[d] = (s1_dias[d] * 10.0).round() / 10.0;
    }

    // Rendimiento ajustado de la semana actual (para el punto/traza punteada verde "Ajustada")
    let mut f_aj = filters.clone();
    f_aj.modo_vista = "ajustado".to_string();
    f_aj.agrupar_por.clear();
    let det_aj = build_detalle_view(bundle, state, &f_aj);
    let area_cat_total = det_aj.kpis.area_total_ha;
    let rend_aj_sem_actual = if area_cat_total > 0.0 && det_aj.kpis.ajustado_total_kg > 0.0 {
        Some((det_aj.kpis.ajustado_total_kg / area_cat_total * 10.0).round() / 10.0)
    } else {
        None
    };

    // Proyección oficial por semana (solo S actual y S+1, 1:1 con app.R líneas 20175-20231)
    let sem_next = if filters.semana >= 52 { 1 } else { filters.semana + 1 };
    let mut proy_sem: HashMap<i32, f64> = HashMap::new();
    for p in &bundle.proyecciones {
        if p.campana != *camp {
            continue;
        }
        let m = normalizar_modulo_acp(&p.modulo, &p.turno, camp);
        let t = turno_base_str(&p.turno);
        let v = limpiar_variedad(&p.variedad);
        if !filter_mtv(&m, &t, &v, "") {
            continue;
        }
        *proy_sem.entry(p.semana).or_insert(0.0) += p.proyeccion;
        if p.semana == filters.semana || p.semana == sem_next {
            sems.insert(p.semana);
        }
    }

    // Desglose 1ª Pasada vs 2ª Pasada en Semana Previa (S-1) desde hist_oficial (1:1 con app.R líneas 21170-21206)
    let mut s1_p1_dias = [0.0f64; 6];
    let mut s1_p2_dias = [0.0f64; 6];
    let mut s1_valv_kg: HashMap<(String, String), [f64; 6]> = HashMap::new();
    if es_2026 && !bundle.hist_oficial.is_empty() {
        for h in &bundle.hist_oficial {
            if h.semana != sem_previa {
                continue;
            }
            if !h.campana.is_empty() && h.campana != *camp {
                continue;
            }
            let m = normalizar_modulo_acp(&h.modulo, &h.turno, camp);
            let t = turno_base_str(&h.turno);
            let v = limpiar_variedad(&h.variedad);
            if !filter_mtv(&m, &t, &v, "") {
                continue;
            }
            let cn = norm_codigo_kmz_str(&h.codigo_valv, &m, &t, "");
            let kgs = [
                h.kg_lunes,
                h.kg_martes,
                h.kg_miercoles,
                h.kg_jueves,
                h.kg_viernes,
                h.kg_sabado,
            ];
            let entry = s1_valv_kg.entry((cn, v)).or_insert([0.0; 6]);
            for d in 0..6 {
                entry[d] += kgs[d];
            }
        }
    }
    for ((_, var), kgs) in &s1_valv_kg {
        if var == "ROCIO" {
            if let Some(d1) = (0..6).find(|&d| kgs[d] > 0.0) {
                for d in 0..6 {
                    if kgs[d] > 0.0 {
                        if d <= d1 + 1 {
                            s1_p1_dias[d] += kgs[d];
                        } else {
                            s1_p2_dias[d] += kgs[d];
                        }
                    }
                }
            }
        } else {
            for d in 0..6 {
                s1_p1_dias[d] += kgs[d];
            }
        }
    }
    let s1_p1_tot_kg: f64 = s1_p1_dias.iter().sum();
    let s1_p2_tot_kg: f64 = s1_p2_dias.iter().sum();
    if s1_p1_tot_kg <= 0.0 && s1_p2_tot_kg <= 0.0 {
        s1_p1_dias = s1_dias;
    }
    let s1_has_2da = s1_p2_tot_kg > 1.0;
    let s1_area_den = if area_cat_total > 0.0 {
        area_cat_total
    } else {
        cos_sem.get(&sem_previa).map(|x| x.1).unwrap_or(0.0)
    };
    let s1_p1_kg_final: f64 = s1_p1_dias.iter().sum();
    let s1_p1_rend = if s1_area_den > 0.0 && s1_p1_kg_final > 0.0 {
        (s1_p1_kg_final / s1_area_den * 10.0).round() / 10.0
    } else {
        0.0
    };
    let s1_p2_rend = if s1_area_den > 0.0 && s1_p2_tot_kg > 0.0 {
        (s1_p2_tot_kg / s1_area_den * 10.0).round() / 10.0
    } else {
        0.0
    };
    for d in 0..6 {
        s1_p1_dias[d] = (s1_p1_dias[d] * 10.0).round() / 10.0;
        s1_p2_dias[d] = (s1_p2_dias[d] * 10.0).round() / 10.0;
    }

    // Factores florales (para obtener el desfase promedio en semanas y desplazar Conteo Floral al eje de cosecha)
    let factores_florales: Vec<_> = compute_factores_florales(bundle, state, camp, filters.semana)
        .into_iter()
        .filter(|f| filter_mtv(&f.modulo, &f.turno, &f.variedad, ""))
        .collect();
    let avg_dias_mad_shift = if !factores_florales.is_empty() {
        factores_florales.iter().map(|f| f.dias_maduracion).sum::<f64>() / factores_florales.len() as f64
    } else {
        56.0
    };
    let shift_sems = (avg_dias_mad_shift / 7.0).round() as i32;

    // Conteo floral/fruto semanal desplazado al eje de Semana de Cosecha (+shift_sems, 1:1 con app.R)
    let mut cnt_sem: HashMap<i32, (f64, f64, f64, f64, f64, f64, f64)> = HashMap::new();
    for r in &bundle.conteo_floral {
        if r.campana != *camp {
            continue;
        }
        let m = normalizar_modulo_acp(&r.modulo, &r.turno, camp);
        let t = turno_base_str(&r.turno);
        let v = limpiar_variedad(&r.variedad);
        if !filter_mtv(&m, &t, &v, "") {
            continue;
        }
        let mut sem_cos = r.semana + shift_sems;
        if sem_cos > 52 {
            sem_cos -= 52;
        }
        // Limitar eje futuro a como máximo S_actual + 4 semanas (como app.R)
        let ord_act = orden_semana_campana(filters.semana);
        let ord_c = orden_semana_campana(sem_cos);
        if ord_c > ord_act + 5 {
            continue;
        }
        let e = cnt_sem
            .entry(sem_cos)
            .or_insert((0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0));
        e.0 += r.boton;
        e.1 += r.flor;
        e.2 += r.verde;
        e.3 += r.fase1 + r.fase2;
        e.4 += r.crema + r.madura;
        e.5 += r.muestra_f;
        e.6 += r.muestra_c;
        if ord_c >= orden_semana_campana(20) {
            sems.insert(sem_cos);
        }
    }

    // =========================================================================
    // MATRIZ SEMANAL DE FRECUENCIA DE COSECHA (port de `frecuencia_campana_data` app.R líneas 22157-22439)
    // =========================================================================
    // Eventos por válvula (Codigo_Valv, Variedad) -> Vec<(dia_abs, semana, modulo, turno, kg)>
    let mut ev_valv: HashMap<(String, String), Vec<(i32, i32, String, String, f64)>> = HashMap::new();
    if es_2026 && !bundle.hist_oficial.is_empty() {
        for h in &bundle.hist_oficial {
            if !h.campana.is_empty() && h.campana != *camp {
                continue;
            }
            let m = normalizar_modulo_acp(&h.modulo, &h.turno, camp);
            let t = turno_base_str(&h.turno);
            let v = limpiar_variedad(&h.variedad);
            if !filter_mtv(&m, &t, &v, "") {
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
            let entry = ev_valv.entry((cn, v)).or_default();
            for (d, &kg) in kgs.iter().enumerate() {
                if kg > 0.0 {
                    let dia_abs = (h.semana - 1) * 7 + (d as i32 + 1);
                    entry.push((dia_abs, h.semana, m.clone(), t.clone(), kg));
                }
            }
        }
    } else {
        for c in &bundle.cosecha {
            if c.campana != *camp || c.es_testblock || c.kg_total <= 0.0 {
                continue;
            }
            let m = normalizar_modulo_acp(&c.modulo, &c.turno, camp);
            let t = turno_base_str(&c.turno);
            let v = limpiar_variedad(&c.variedad);
            if !filter_mtv(&m, &t, &v, &c.tipo_cosecha) {
                continue;
            }
            let cn = format!("M{}-T{}-V{}", m, t, turno_base_str(&c.valvula));
            let d = if c.wday_idx >= 1 && c.wday_idx <= 6 {
                c.wday_idx
            } else {
                1
            };
            let dia_abs = (c.semana - 1) * 7 + d;
            ev_valv
                .entry((cn, v))
                .or_default()
                .push((dia_abs, c.semana, m, t, c.kg_total));
        }
    }

    // Colapsar días consecutivos de la misma pasada (>1 día = nueva pasada) y calcular diff_days (2..=35)
    // Acumular media ponderada por Kg para: (a) serie semanal global, (b) heatmap por Turno × Semana
    let mut frec_sem_acc: HashMap<i32, (f64, f64)> = HashMap::new(); // sem -> (sum(diff*kg), sum(kg))
    let mut heat_acc: HashMap<(String, String, String, i32), (f64, f64)> = HashMap::new();
    let mut heat_sems: HashSet<i32> = HashSet::new();

    for ((_cn, var), mut evs) in ev_valv {
        if evs.len() < 2 {
            continue;
        }
        evs.sort_by_key(|x| x.0);
        // Agrupar días consecutivos
        let mut pasadas: Vec<(i32, i32, i32, String, String, f64)> = Vec::new();
        for (dia_abs, sem, m, t, kg) in evs {
            if let Some(last) = pasadas.last_mut() {
                if dia_abs - last.1 <= 1 {
                    last.1 = dia_abs;
                    last.5 += kg;
                    continue;
                }
            }
            pasadas.push((dia_abs, dia_abs, sem, m, t, kg));
        }
        let mut seen_sem_rocio: HashSet<i32> = HashSet::new();
        for i in 1..pasadas.len() {
            let diff = pasadas[i].0 - pasadas[i - 1].1;
            if !(2..=35).contains(&diff) {
                continue;
            }
            let sem = pasadas[i].2;
            if var == "ROCIO" && !seen_sem_rocio.insert(sem) {
                continue; // Solo 1ª pasada para Rocío
            }
            let kg = pasadas[i].5.max(1.0);
            let e = frec_sem_acc.entry(sem).or_insert((0.0, 0.0));
            e.0 += diff as f64 * kg;
            e.1 += kg;

            let hk = (pasadas[i].3.clone(), pasadas[i].4.clone(), var.clone(), sem);
            let he = heat_acc.entry(hk).or_insert((0.0, 0.0));
            he.0 += diff as f64 * kg;
            he.1 += kg;
            heat_sems.insert(sem);
        }
    }

    let mut frecuencia_semanas: Vec<i32> = heat_sems.into_iter().collect();
    frecuencia_semanas.sort_by_key(|&s| orden_semana_campana(s));

    let mut heat_by_turno: HashMap<(String, String, String), HashMap<i32, f64>> = HashMap::new();
    for ((m, t, v, s), (num, den)) in heat_acc {
        if den > 0.0 {
            let val = ((num / den) * 10.0).round() / 10.0;
            heat_by_turno.entry((m, t, v)).or_default().insert(s, val);
        }
    }
    let mut frecuencia_heatmap: Vec<FrecuenciaHeatmapRow> = heat_by_turno
        .into_iter()
        .map(|((m, t, v), vals)| {
            let avg = if vals.is_empty() {
                0.0
            } else {
                (vals.values().sum::<f64>() / vals.len() as f64 * 10.0).round() / 10.0
            };
            FrecuenciaHeatmapRow {
                turno_key: format!("M{} · T{} · {}", m, t, v),
                modulo: m,
                turno: t,
                variedad: v,
                valores: vals,
                promedio: avg,
            }
        })
        .collect();
    frecuencia_heatmap.sort_by(|a, b| {
        let ma = modulo_base_str(&a.modulo).parse::<i32>().unwrap_or(99);
        let mb = modulo_base_str(&b.modulo).parse::<i32>().unwrap_or(99);
        let ta = a.turno.parse::<i32>().unwrap_or(99);
        let tb = b.turno.parse::<i32>().unwrap_or(99);
        ma.cmp(&mb)
            .then_with(|| a.modulo.cmp(&b.modulo))
            .then_with(|| ta.cmp(&tb))
            .then_with(|| a.variedad.cmp(&b.variedad))
    });

    let mut semanas: Vec<i32> = sems.into_iter().collect();
    semanas.sort_by_key(|&s| orden_semana_campana(s));

    let ha_rec_sem_actual = det_aj.kpis.ha_recorrida;
    let kg_real_sem_actual = det_aj.kpis.real_comercial_kg;
    let ord_sem_actual = orden_semana_campana(filters.semana);

    let serie: Vec<FenologiaSerieRow> = semanas
        .into_iter()
        .map(|s| {
            let (kg_raw, area_raw) = cos_sem.get(&s).copied().unwrap_or((0.0, 0.0));
            let kg = if s == filters.semana && kg_real_sem_actual > 0.0 {
                kg_real_sem_actual
            } else {
                kg_raw
            };
            let (bot, fl, ver, f12, cm, mf, mc) =
                cnt_sem.get(&s).copied().unwrap_or((0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0));
            let mf_div = if mf > 0.0 { mf } else { 1.0 };
            let mc_div = if mc > 0.0 { mc } else { mf_div };
            let frec_d = frec_sem_acc.get(&s).and_then(|&(n, d)| {
                if d > 0.0 {
                    Some((n / d * 10.0).round() / 10.0)
                } else {
                    None
                }
            });
            // 1:1 con app.R líneas 20010-20024:
            // - Semanas históricas (< sem_sel): dividir por área oficial consolidada (`area_cat_total`), NO por sum(c.area) diaria.
            // - Semana actual (sem_sel): dividir por Ha_Recorrida si > 0, sino por area_cat_total.
            // - Semanas futuras (> sem_sel): 0.0 (no graficar cosecha real).
            let ord_s = orden_semana_campana(s);
            let rend_real = if ord_s > ord_sem_actual {
                0.0
            } else if s == filters.semana {
                let den = if ha_rec_sem_actual > 0.0 {
                    ha_rec_sem_actual
                } else if area_cat_total > 0.0 {
                    area_cat_total
                } else {
                    area_raw
                };
                if den > 0.0 && kg > 0.0 {
                    (kg / den * 10.0).round() / 10.0
                } else {
                    0.0
                }
            } else {
                let den = if area_cat_total > 0.0 { area_cat_total } else { area_raw };
                if den > 0.0 && kg > 0.0 {
                    (kg / den * 10.0).round() / 10.0
                } else {
                    0.0
                }
            };
            let rend_aj = if s == filters.semana {
                rend_aj_sem_actual
            } else {
                None
            };
            let pk = *proy_sem.get(&s).unwrap_or(&0.0);
            let rend_p = if pk > 0.0 && (s == filters.semana || s == sem_next) {
                let den = if area_cat_total > 0.0 { area_cat_total } else { area_raw };
                if den > 0.0 {
                    Some((pk / den * 10.0).round() / 10.0)
                } else {
                    None
                }
            } else {
                None
            };
            FenologiaSerieRow {
                semana: s,
                kg_total: if ord_s > ord_sem_actual { 0.0 } else { (kg * 10.0).round() / 10.0 },
                area_ha: if area_cat_total > 0.0 {
                    (area_cat_total * 100.0).round() / 100.0
                } else {
                    (area_raw * 100.0).round() / 100.0
                },
                rend_kg_ha: rend_real,
                boton_pl: if mf > 0.0 { (bot / mf_div * 100.0).round() / 100.0 } else { 0.0 },
                flor_pl: if mf > 0.0 { (fl / mf_div * 100.0).round() / 100.0 } else { 0.0 },
                carga_floral_pl: if mf > 0.0 {
                    ((bot + fl) / mf_div * 100.0).round() / 100.0
                } else {
                    0.0
                },
                verde_pl: if mc > 0.0 || mf > 0.0 {
                    (ver / mc_div * 100.0).round() / 100.0
                } else {
                    0.0
                },
                fase12_pl: if mc > 0.0 || mf > 0.0 {
                    (f12 / mc_div * 100.0).round() / 100.0
                } else {
                    0.0
                },
                crema_madura_pl: if mc > 0.0 || mf > 0.0 {
                    (cm / mc_div * 100.0).round() / 100.0
                } else {
                    0.0
                },
                frecuencia_dias: frec_d,
                rend_ajustado: rend_aj,
                proyeccion_kg: (pk * 10.0).round() / 10.0,
                rend_proy: rend_p,
            }
        })
        .collect();

    // Construir series agrupadas según `filters.agrupar_por`
    let mut series_agrupadas: Vec<FenologiaGrupoSerie> = cos_grp_sem
        .into_iter()
        .map(|(label, smap)| {
            let mut ks: Vec<i32> = smap.keys().copied().collect();
            ks.sort_by_key(|&s| orden_semana_campana(s));
            let a_cat = area_grp.get(&label).copied().unwrap_or(0.0);
            let mut kg_v = Vec::with_capacity(ks.len());
            let mut rend_v = Vec::with_capacity(ks.len());
            for &s in &ks {
                let (kg, ar) = smap.get(&s).copied().unwrap_or((0.0, 0.0));
                let den = if a_cat > 0.0 { a_cat } else { ar };
                kg_v.push((kg * 10.0).round() / 10.0);
                rend_v.push(if den > 0.0 { (kg / den * 10.0).round() / 10.0 } else { 0.0 });
            }
            FenologiaGrupoSerie { label, semanas: ks, kg: kg_v, rend: rend_v }
        })
        .collect();
    // Ordenar series por volumen descendente si hay >25 grupos (para mostrar top 25 más relevantes) o alfabético si <=25
    if series_agrupadas.len() > 25 {
        series_agrupadas.sort_by(|a, b| {
            let sa: f64 = a.kg.iter().sum();
            let sb: f64 = b.kg.iter().sum();
            sb.partial_cmp(&sa).unwrap_or(std::cmp::Ordering::Equal)
        });
    } else {
        series_agrupadas.sort_by(|a, b| a.label.cmp(&b.label));
    }

    // Tarjetas derechas (1:1 con app.R: Rendimiento S-1 por Día, Factor Floral S, Rendimiento Aplicado S)
    let turno_label = if filters.turno.len() == 1 {
        format!("Turno: {}", filters.turno[0])
    } else if filters.modulo.len() == 1 {
        format!("Módulo {}", filters.modulo[0])
    } else {
        "Todos los turnos".to_string()
    };

    let (floral_impacto_pct, floral_pendiente_pct, floral_sem_origen, floral_dias_mad, floral_calibrado, floral_tipo_efecto) =
        if !factores_florales.is_empty() {
            let n = factores_florales.len() as f64;
            let avg_fac = factores_florales.iter().map(|f| f.factor_floral).sum::<f64>() / n;
            let avg_delta = factores_florales.iter().map(|f| f.delta_floral_pct).sum::<f64>() / n;
            let avg_dias = factores_florales.iter().map(|f| f.dias_maduracion).sum::<f64>() / n;
            let sem_o = factores_florales[0].sem_flor;
            let cal = factores_florales.iter().any(|f| f.es_personalizado);
            let imp = ((avg_fac - 1.0) * 1000.0).round() / 10.0;
            let tip = if imp > 0.5 {
                "Premio Floral".to_string()
            } else if imp < -0.5 {
                "Castigo Floral".to_string()
            } else {
                "Floral Neutro".to_string()
            };
            (imp, (avg_delta * 10.0).round() / 10.0, sem_o, avg_dias.round(), cal, tip)
        } else {
            (0.0, 0.0, filters.semana - 8, 56.0, false, "Floral Neutro".to_string())
        };

    // Rendimiento aplicado 1ª pasada S vs S-1 + Frecuencia
    let kg_aj_1ra_tot: f64 = det_aj.rows.iter().map(|r| r.kg_aj_1ra).sum();
    let ha_aj_1ra_tot: f64 = det_aj.rows.iter().map(|r| r.ha_aj_1ra).sum();
    let rend_aplicado_s = if ha_aj_1ra_tot > 0.0 && kg_aj_1ra_tot > 0.0 {
        (kg_aj_1ra_tot / ha_aj_1ra_tot * 10.0).round() / 10.0
    } else {
        rend_aj_sem_actual.unwrap_or(0.0)
    };
    let rend_base_s1 = s1_p1_rend;
    let delta_vs_s1_pct = if rend_base_s1 > 0.0 && rend_aplicado_s > 0.0 {
        ((rend_aplicado_s - rend_base_s1) / rend_base_s1 * 1000.0).round() / 10.0
    } else {
        0.0
    };

    let frec_s1 = frec_sem_acc
        .get(&sem_previa)
        .and_then(|&(n, d)| if d > 0.0 { Some((n / d * 10.0).round() / 10.0) } else { None })
        .unwrap_or(if s1_has_2da { 4.0 } else { 7.0 });
    let frec_s = frec_sem_acc
        .get(&filters.semana)
        .and_then(|&(n, d)| if d > 0.0 { Some((n / d * 10.0).round() / 10.0) } else { None })
        .unwrap_or(frec_s1);
    let (_, delta_frec_pct) = calcular_factor_frecuencia(
        ((frec_s - frec_s1) * 10.0).round() / 10.0,
        frec_s1,
        state.elasticidad_frec,
    );

    let cards = FenologiaCardsDto {
        turno_label,
        s1_has_2da,
        s1_p1_dias,
        s1_p1_rend,
        s1_p2_dias,
        s1_p2_rend,
        s1_area_ha: (s1_area_den * 100.0).round() / 100.0,
        floral_impacto_pct,
        floral_pendiente_pct,
        floral_sem_origen,
        floral_dias_mad,
        floral_calibrado,
        floral_tipo_efecto,
        rend_aplicado_s,
        rend_base_s1,
        delta_vs_s1_pct,
        frec_s1,
        frec_s,
        delta_frec_pct: (delta_frec_pct * 10.0).round() / 10.0,
        pasada_lbl: if s1_has_2da || ha_aj_1ra_tot > 0.0 {
            "1ª pas".to_string()
        } else {
            "cierre".to_string()
        },
    };

    FenologiaViewResponse {
        serie,
        series_agrupadas,
        factores_florales,
        clima: bundle.clima.clone(),
        s1_dias,
        sem_previa,
        frecuencia_semanas,
        frecuencia_heatmap,
        cards,
    }
}
