use std::collections::{HashMap, HashSet};

use chrono::Local;

use crate::engines::destrabe::compute_destrabe_all;
use crate::engines::floral::compute_factores_florales;
use crate::engines::rutas_concil::{build_codigo_kmz, conciliar_semana};
use crate::models::{
    AutoAjusteRequest, AutoAjusteResult, BundleRoot, ComparativoAuditKpis,
    ComparativoAuditRow, ComparativoSemanaRow, ComparativoViewResponse, DetalleKpis,
    DetalleTurnoRow, DetalleViewResponse, DiaResumenRow, EdicionManual, EscenarioMetaDto,
    FilterState, ModuloCompRow, ResumenGroupRow, ResumenViewResponse, UserState,
};
use crate::norm::{
    calcular_factor_frecuencia, clasificar_programa_comercial, cumple_filtro_breeder, dia_index,
    expandir_grupos_modulos, formatear_var_resumen, inferir_tipo_modulo, limpiar_variedad,
    modulo_base_str, normalizar_modulo_acp, normalizar_sector_acp, orden_programa_idx,
    orden_semana_campana, orden_variedad_idx, turno_base_str, DIAS_SEMANA,
};

type KeyMTV = (String, String, String); // (modulo_norm, turno_base, variedad_clean)

const DIAS_ABREV: [&str; 6] = ["Lun", "Mar", "Mié", "Jue", "Vie", "Sáb"];

fn round1(v: f64) -> f64 {
    (v * 10.0).round() / 10.0
}
fn round2(v: f64) -> f64 {
    (v * 100.0).round() / 100.0
}

fn matches_filters(
    modulo: &str,
    turno: &str,
    variedad: &str,
    programa: &str,
    filters: &FilterState,
    mods_grupo: &HashSet<String>,
) -> bool {
    if !cumple_filtro_breeder(programa, &filters.breeder) {
        return false;
    }
    let mb = modulo_base_str(modulo);
    if !mods_grupo.is_empty() && !mods_grupo.contains(modulo) && !mods_grupo.contains(&mb) {
        return false;
    }
    if !filters.modulo.is_empty()
        && !filters
            .modulo
            .iter()
            .any(|m| m == modulo || modulo_base_str(m) == mb)
    {
        return false;
    }
    if !filters.turno.is_empty() && !filters.turno.iter().any(|t| turno_base_str(t) == turno) {
        return false;
    }
    if !filters.variedad.is_empty()
        && !filters
            .variedad
            .iter()
            .any(|v| limpiar_variedad(v) == variedad)
    {
        return false;
    }
    true
}

fn build_tratamiento_map(bundle: &BundleRoot, camp: &str) -> HashMap<String, String> {
    let mut map = HashMap::new();
    let es_2026 = camp.contains("2026") || camp.starts_with("26");
    let camp_2d = if camp.len() >= 2 { &camp[camp.len() - 2..] } else { camp };
    for tr in &bundle.tratamientos {
        let tc = tr.campana.trim();
        let match_camp = tc == camp || tc.starts_with(&format!("{}/", camp_2d)) || tc.starts_with(&format!("{}-", camp_2d));
        if !match_camp {
            continue;
        }
        let m_raw = tr.modulo.trim();
        let m_clean = m_raw.strip_suffix(".0").unwrap_or(m_raw);
        let m = if es_2026 && (m_clean == "13.1" || m_clean == "13.2") {
            "13".to_string()
        } else if es_2026 && (m_clean == "14.1" || m_clean == "14.2") {
            "14".to_string()
        } else {
            m_clean.to_string()
        };
        let t_norm = if tr.tratamiento.to_lowercase().contains("org") {
            "Orgánico".to_string()
        } else if tr.tratamiento.to_lowercase().contains("conv") {
            "Convencional".to_string()
        } else {
            tr.tratamiento.trim().to_string()
        };
        if !m.is_empty() && !t_norm.is_empty() {
            map.entry(m).or_insert(t_norm);
        }
    }
    map
}

/// Calcula frecuencia real promedio (dÃ­as) por turno desde S-2 y S-1 (motor 2 semanas de app.R)
fn compute_frecuencias_2semanas(
    bundle: &BundleRoot,
    camp: &str,
    sem: i32,
) -> HashMap<KeyMTV, (f64, f64)> {
    let mut dias_s1: HashMap<KeyMTV, HashSet<i32>> = HashMap::new();
    let mut dias_s2: HashMap<KeyMTV, HashSet<i32>> = HashMap::new();

    for c in &bundle.cosecha {
        if c.campana != camp || c.es_testblock || c.kg_total <= 0.0 {
            continue;
        }
        if c.semana != sem - 1 && c.semana != sem - 2 {
            continue;
        }
        let m = normalizar_modulo_acp(&c.modulo, &c.turno, camp);
        let t = turno_base_str(&c.turno);
        let v = limpiar_variedad(&c.variedad);
        let d = if c.wday_idx >= 1 && c.wday_idx <= 6 {
            c.wday_idx
        } else {
            dia_index(&c.dia_sem).map(|i| (i + 1) as i32).unwrap_or(1)
        };
        if c.semana == sem - 1 {
            dias_s1.entry((m, t, v)).or_default().insert(d);
        } else {
            dias_s2.entry((m, t, v)).or_default().insert(d);
        }
    }

    let mut out = HashMap::new();
    for (k, s1_set) in &dias_s1 {
        let std_f = if k.2 == "ROCIO" { 4.0 } else { 7.0 };
        let mean_s1 = s1_set.iter().sum::<i32>() as f64 / s1_set.len().max(1) as f64;
        let frec_s1 = if let Some(s2_set) = dias_s2.get(k) {
            let mean_s2 = s2_set.iter().sum::<i32>() as f64 / s2_set.len().max(1) as f64;
            let gap = (7.0 + mean_s1 - mean_s2).clamp(3.0, 12.0);
            round1(gap)
        } else {
            std_f
        };
        out.insert(k.clone(), (std_f, frec_s1));
    }
    out
}

fn format_rango_dias(indices: &[usize]) -> String {
    if indices.is_empty() {
        return String::new();
    }
    let min_i = *indices.iter().min().unwrap();
    let max_i = *indices.iter().max().unwrap();
    if min_i == max_i {
        DIAS_ABREV[min_i].to_string()
    } else {
        format!("{}-{}", DIAS_ABREV[min_i], DIAS_ABREV[max_i])
    }
}

/// NÃºcleo de Detalle Semanal (port 1:1 de `universo_base` + `universo_completo` + KPIs en app.R)
pub fn build_detalle_view_with_edits(
    bundle: &BundleRoot,
    state: &UserState,
    filters: &FilterState,
    ediciones_override: Option<(&[EdicionManual], Option<&str>, Option<&str>)>,
) -> DetalleViewResponse {
    let camp = &filters.campana;
    let sem = filters.semana;
    let mods_grupo = expandir_grupos_modulos(&filters.grupo);
    let modo_real = filters.modo_vista.eq_ignore_ascii_case("real");

    let trat_map = build_tratamiento_map(bundle, camp);

    // 1. Ãreas por turno desde df_valvulas
    let mut area_map: HashMap<KeyMTV, f64> = HashMap::new();
    let mut sector_map: HashMap<KeyMTV, String> = HashMap::new();
    for v in &bundle.valvulas {
        let m = normalizar_modulo_acp(&v.modulo, &v.turno, camp);
        let t = turno_base_str(&v.turno);
        let var = limpiar_variedad(&v.variedad);
        let key = (m.clone(), t, var);
        *area_map.entry(key.clone()).or_insert(0.0) += v.area;
        sector_map
            .entry(key)
            .or_insert_with(|| normalizar_sector_acp(&v.sector, &m));
    }

    // 2. ProyecciÃ³n semanal S
    let mut proy_map: HashMap<KeyMTV, f64> = HashMap::new();
    for p in &bundle.proyecciones {
        if p.campana != *camp || p.semana != sem {
            continue;
        }
        let m = normalizar_modulo_acp(&p.modulo, &p.turno, camp);
        let t = turno_base_str(&p.turno);
        let var = limpiar_variedad(&p.variedad);
        let key = (m.clone(), t, var);
        *proy_map.entry(key.clone()).or_insert(0.0) += p.proyeccion;
        sector_map
            .entry(key)
            .or_insert_with(|| normalizar_sector_acp(&p.sector, &m));
    }

    // 3. ReconciliaciÃ³n Campo vs SAP (idÃ©ntico a `obtener_cosecha_conciliada_semana` en app.R)
    let concil_list = conciliar_semana(bundle, camp, sem, "Todas");
    let mut sap_dias: HashMap<KeyMTV, [f64; 6]> = HashMap::new();
    let mut ha_rc_1ra_map: HashMap<KeyMTV, f64> = HashMap::new();
    let mut ha_rc_2da_map: HashMap<KeyMTV, f64> = HashMap::new();
    let mut ha_ruta_dias: HashMap<KeyMTV, [f64; 6]> = HashMap::new();
    let mut kg_real_1ra_map: HashMap<KeyMTV, f64> = HashMap::new();
    let mut kg_real_2da_map: HashMap<KeyMTV, f64> = HashMap::new();
    let mut kg_sin_ruta = 0.0;
    let mut kg_desfase_reasig = 0.0;

    if !concil_list.is_empty() {
        for cv in &concil_list {
            let tipo = trat_map
                .get(&cv.modulo)
                .cloned()
                .unwrap_or_else(|| inferir_tipo_modulo(&cv.modulo, ""));
            let prog = clasificar_programa_comercial(&cv.variedad, &tipo, &cv.modulo);
            if matches_filters(&cv.modulo, &cv.turno, &cv.variedad, &prog, filters, &mods_grupo) {
                kg_sin_ruta += cv.kg_sin_ruta;
                kg_desfase_reasig += cv.kg_desfase;
            }

            let key = (cv.modulo.clone(), cv.turno.clone(), cv.variedad.clone());
            sector_map
                .entry(key.clone())
                .or_insert_with(|| cv.sector.clone());

            let hd = ha_ruta_dias.entry(key.clone()).or_insert([0.0; 6]);
            for d in 0..6 {
                hd[d] += cv.ha_rc[d];
            }

            if !cv.es_valido_operativo {
                continue;
            }
            let sd = sap_dias.entry(key.clone()).or_insert([0.0; 6]);
            for d in 0..6 {
                sd[d] += cv.kg_rec[d];
            }
            *kg_real_1ra_map.entry(key.clone()).or_insert(0.0) += cv.kg_rec_1ra;
            *kg_real_2da_map.entry(key.clone()).or_insert(0.0) += cv.kg_rec_2da;

            // Solo contar Ha reales para los dÃ­as con kilos SAP (regla operativa ACP, app.R lÃ­neas 7567-7580)
            let mut h1 = 0.0;
            let mut h2 = 0.0;
            for d in 0..6 {
                if cv.kg_rec[d] > 0.0 {
                    h1 += cv.ha_rc_1ra[d];
                    h2 += cv.ha_rc_2da[d];
                }
            }
            *ha_rc_1ra_map.entry(key.clone()).or_insert(0.0) += h1;
            *ha_rc_2da_map.entry(key).or_insert(0.0) += h2;
        }
    }

    // 4. Testblock (separado, 0 cuando hay filtro de grupo/mÃ³dulo/turno) y S-1 de df_cosecha
    let filtro_mod_tur_activo =
        !filters.grupo.is_empty() || !filters.modulo.is_empty() || !filters.turno.is_empty();
    let mut kg_testblock = 0.0;
    let mut kg_s1_map: HashMap<KeyMTV, f64> = HashMap::new();
    let mut tipo_map: HashMap<KeyMTV, String> = HashMap::new();

    for c in &bundle.cosecha {
        if c.campana != *camp {
            continue;
        }
        if c.semana == sem && c.es_testblock {
            if !filtro_mod_tur_activo {
                let var = limpiar_variedad(&c.variedad);
                if filters.variedad.is_empty()
                    || filters
                        .variedad
                        .iter()
                        .any(|v| limpiar_variedad(v) == var)
                {
                    kg_testblock += c.kg_total;
                }
            }
            continue;
        }
        if c.es_testblock {
            continue;
        }
        let m = normalizar_modulo_acp(&c.modulo, &c.turno, camp);
        let t = turno_base_str(&c.turno);
        let var = limpiar_variedad(&c.variedad);
        let key = (m.clone(), t, var);
        if !c.tipo_cosecha.trim().is_empty() {
            tipo_map
                .entry(key.clone())
                .or_insert_with(|| c.tipo_cosecha.clone());
        }
        sector_map
            .entry(key.clone())
            .or_insert_with(|| normalizar_sector_acp(&c.sector, &m));

        if c.semana == sem - 1 {
            *kg_s1_map.entry(key).or_insert(0.0) += c.kg_total;
        } else if c.semana == sem && concil_list.is_empty() {
            // Fallback si no hubo conciliaciÃ³n (campaÃ±as histÃ³ricas sin rutas)
            let d_idx = if c.wday_idx >= 1 && c.wday_idx <= 6 {
                (c.wday_idx - 1) as usize
            } else {
                dia_index(&c.dia_sem).unwrap_or(0)
            };
            sap_dias.entry(key).or_insert([0.0; 6])[d_idx] += c.kg_total;
        }
    }

    // 5. Ediciones manuales / automÃ¡ticas para (camp, sem) y rango [dia_desde, dia_hasta]
    let (ed_slice, d_desde_ov, d_hasta_ov) = if let Some((sl, dd, dh)) = ediciones_override {
        (sl, dd, dh)
    } else if !filters.escenario_id.is_empty() && filters.escenario_id != "__actual__" {
        if let Some(esc) = state
            .escenarios
            .iter()
            .find(|e| e.id_escenario == filters.escenario_id)
        {
            (
                esc.ediciones.as_slice(),
                Some(esc.dia_desde.as_str()),
                Some(esc.dia_hasta.as_str()),
            )
        } else {
            (state.ediciones_manuales.as_slice(), None, None)
        }
    } else {
        (state.ediciones_manuales.as_slice(), None, None)
    };

    let d_desde_str = d_desde_ov
        .filter(|s| !s.is_empty())
        .unwrap_or(filters.dia_desde.as_str());
    let d_hasta_str = d_hasta_ov
        .filter(|s| !s.is_empty())
        .unwrap_or(filters.dia_hasta.as_str());

    let mut ed_map: HashMap<(KeyMTV, usize), &EdicionManual> = HashMap::new();
    let mut ed_dias_presentes: HashSet<usize> = HashSet::new();
    for ed in ed_slice {
        if ed.campana != *camp || ed.semana != sem {
            continue;
        }
        if let Some(d_idx) = dia_index(&ed.campo) {
            let m = normalizar_modulo_acp(&ed.modulo, &ed.turno, camp);
            let t = turno_base_str(&ed.turno);
            let var = limpiar_variedad(&ed.variedad);
            ed_map.insert(((m, t, var), d_idx), ed);
            if ed.valor > 0.0 {
                ed_dias_presentes.insert(d_idx);
            }
        }
    }

    // Rango de ajuste activo [idx_ini..=idx_fin] (regla Vista Ajustado Pura de app.R lÃ­neas 7757-7780)
    let has_ediciones = !ed_dias_presentes.is_empty();
    let (idx_ini, idx_fin) = if let (Some(i), Some(f)) = (dia_index(d_desde_str), dia_index(d_hasta_str)) {
        (i, f.max(i))
    } else if has_ediciones {
        let mn = *ed_dias_presentes.iter().min().unwrap();
        let mx = *ed_dias_presentes.iter().max().unwrap();
        (mn, mx)
    } else {
        (6, 5) // rango vacÃ­o si no hay ediciones ni rango explÃ­cito -> no borra SAP
    };
    let aplicar_limpieza_rango = !modo_real && has_ediciones && idx_ini <= idx_fin;

    // 6. Factores florales, Frecuencias 2 semanas y Alertas Destrabe
    let florales = compute_factores_florales(bundle, state, camp, sem);
    let mut floral_map: HashMap<KeyMTV, (f64, String)> = HashMap::new();
    for f in florales {
        floral_map.insert((f.modulo, f.turno, f.variedad), (f.factor_floral, f.tipo_efecto));
    }
    let frec_2s = compute_frecuencias_2semanas(bundle, camp, sem);
    let destrabe_rows = compute_destrabe_all(bundle, camp, sem);
    let mut dest_map: HashMap<KeyMTV, (String, i32)> = HashMap::new();
    for d in destrabe_rows {
        dest_map.insert((d.mod_base, d.tur_base, d.var_base), (d.subtipo_alerta, d.score_efectivo));
    }
    let mut frec_mv_map: HashMap<(String, String), f64> = HashMap::new();
    for f in &state.frecuencias_mv {
        frec_mv_map.insert(
            (f.modulo.trim().to_string(), limpiar_variedad(&f.variedad)),
            f.frecuencia_dias,
        );
    }

    // 7. Universo de claves (proy + sap + ediciones)
    let mut all_keys: HashSet<KeyMTV> = HashSet::new();
    for k in proy_map.keys() {
        all_keys.insert(k.clone());
    }
    for k in sap_dias.keys() {
        all_keys.insert(k.clone());
    }
    for (k, _) in ed_map.keys() {
        all_keys.insert(k.clone());
    }

    let mut rows = Vec::new();
    let mut kpis = DetalleKpis {
        proyeccion_total_kg: 0.0,
        real_sap_total_kg: 0.0,
        real_comercial_kg: 0.0,
        ajustado_total_kg: 0.0,
        diff_vs_proy_kg: 0.0,
        diff_real_proy_kg: 0.0,
        cumplimiento_pct: 0.0,
        real_cump_pct: 0.0,
        area_total_ha: 0.0,
        ha_recorrida: 0.0,
        ha_ajustada: 0.0,
        avance_area_pct: 0.0,
        kg_testblock: round1(kg_testblock),
        kg_sin_ruta: round1(kg_sin_ruta),
        kg_desfase_reasig: round1(kg_desfase_reasig),
        kg_real_1ra: 0.0,
        kg_real_2da: 0.0,
        rend_real_1ra: None,
        rend_real_2da: None,
        kg_real_prev_aj: 0.0,
        kg_aj_neto: 0.0,
        kg_aj_1ra: 0.0,
        kg_aj_2da: 0.0,
        lbl_real_dias: String::new(),
        lbl_aj_dias: String::new(),
        num_turnos: 0,
        dias_totales: [0.0; 6],
    };

    let mut tot_ha_real_1ra = 0.0;
    let mut tot_ha_real_2da = 0.0;
    let mut dias_con_aj_set: HashSet<usize> = HashSet::new();
    let mut dias_vis_sum_aj = [0.0; 6];

    for key in all_keys {
        let (ref modulo, ref turno, ref variedad) = key;
        let tipo_raw = trat_map
            .get(modulo)
            .map(|s| s.as_str())
            .or_else(|| tipo_map.get(&key).map(|s| s.as_str()))
            .unwrap_or("");
        let tipo = inferir_tipo_modulo(modulo, tipo_raw);
        let programa = clasificar_programa_comercial(variedad, &tipo, modulo);

        if !matches_filters(modulo, turno, variedad, &programa, filters, &mods_grupo) {
            continue;
        }

        let sector = sector_map
            .get(&key)
            .cloned()
            .unwrap_or_else(|| normalizar_sector_acp("", modulo));
        let area_ha = round2(*area_map.get(&key).unwrap_or(&0.0));
        let proy_kg = round2(*proy_map.get(&key).unwrap_or(&0.0));
        let kg_s1 = round2(*kg_s1_map.get(&key).unwrap_or(&0.0));
        let sap = sap_dias.get(&key).copied().unwrap_or([0.0; 6]);
        let ruta_d = ha_ruta_dias.get(&key).copied().unwrap_or([0.0; 6]);
        let total_sap: f64 = sap.iter().sum();

        let mut dias_aj = [0.0; 6];
        let mut dias_vis = [0.0; 6];
        let mut dias_orig = [
            "none".to_string(),
            "none".to_string(),
            "none".to_string(),
            "none".to_string(),
            "none".to_string(),
            "none".to_string(),
        ];
        let mut motivo_ultimo = String::new();
        let mut ha_aj_tot_ed = 0.0;
        let mut ha_aj_1ra_ed = 0.0;
        let mut kg_aj_1ra_ed = 0.0;
        let mut ha_aj_2da_ed = 0.0;
        let mut kg_aj_2da_ed = 0.0;
        let mut dias_kg_1ra = [0.0f64; 6];
        let mut dias_ha_1ra = [0.0f64; 6];
        let mut dias_kg_2da = [0.0f64; 6];
        let mut dias_ha_2da = [0.0f64; 6];
        let mut tiene_dias_aj = false;
        let mut tiene_manual = false;
        let es_rocio = variedad == "ROCIO";

        for d in 0..6 {
            let en_rango = aplicar_limpieza_rango && d >= idx_ini && d <= idx_fin;
            let ed_opt = ed_map.get(&(key.clone(), d));
            let ed_aplica = ed_opt.map(|ed| {
                ed.tipo_edicion.eq_ignore_ascii_case("manual") || !aplicar_limpieza_rango || en_rango
            }).unwrap_or(false);

            // Valor en modo Ajustado (Pura: días dentro de [Desde, Hasta] solo toman edición; fuera conservan SAP)
            if ed_aplica {
                if let Some(ed) = ed_opt {
                    dias_aj[d] = round2(ed.valor);
                    if ed.valor > 0.0 {
                        tiene_dias_aj = true;
                        dias_con_aj_set.insert(d);
                        ha_aj_tot_ed += ed.ha_asignada;
                        if es_rocio {
                            let k1 = ed.kg_asignado_1ra;
                            let h1 = ed.ha_asignada_1ra;
                            let k2 = ed.kg_asignado_2da;
                            let h2 = ed.ha_asignada_2da;
                            if k1 > 0.0 || k2 > 0.0 {
                                dias_kg_1ra[d] = round2(k1);
                                dias_ha_1ra[d] = round2(h1);
                                dias_kg_2da[d] = round2(k2);
                                dias_ha_2da[d] = round2(h2);
                            } else {
                                dias_kg_1ra[d] = round2(ed.valor);
                                dias_ha_1ra[d] = round2(ed.ha_asignada);
                            }
                            ha_aj_1ra_ed += h1;
                            kg_aj_1ra_ed += k1;
                            ha_aj_2da_ed += h2;
                            kg_aj_2da_ed += k2;
                        } else {
                            let h1 = if ed.ha_asignada_1ra > 0.0 { ed.ha_asignada_1ra } else { ed.ha_asignada };
                            let k1 = if ed.kg_asignado_1ra > 0.0 { ed.kg_asignado_1ra } else { ed.valor };
                            dias_kg_1ra[d] = round2(k1);
                            dias_ha_1ra[d] = round2(h1);
                            ha_aj_1ra_ed += h1;
                            kg_aj_1ra_ed += k1;
                        }
                    }
                    if ed.tipo_edicion.eq_ignore_ascii_case("manual") {
                        tiene_manual = true;
                    }
                    if !ed.motivo_ajuste.trim().is_empty() {
                        motivo_ultimo = ed.motivo_ajuste.clone();
                    }
                }
            } else if !en_rango && sap[d] > 0.0 {
                dias_aj[d] = round2(sap[d]);
                dias_kg_1ra[d] = round2(sap[d]);
                dias_ha_1ra[d] = round2(ruta_d[d]);
            }

            if modo_real {
                if sap[d] > 0.0 {
                    dias_vis[d] = round2(sap[d]);
                    dias_orig[d] = "sap".to_string();
                } else if ruta_d[d] > 0.0 {
                    dias_vis[d] = 0.0;
                    dias_orig[d] = "ruta".to_string();
                }
            } else if ed_aplica {
                if let Some(ed) = ed_opt {
                    dias_vis[d] = round2(ed.valor);
                    dias_orig[d] = if ed.tipo_edicion.eq_ignore_ascii_case("manual") {
                        "manual".to_string()
                    } else if ed.motivo_ajuste.contains("2da pasada") {
                        "auto_ciclo".to_string()
                    } else {
                        "auto".to_string()
                    };
                }
            } else if !en_rango && sap[d] > 0.0 {
                dias_vis[d] = round2(sap[d]);
                dias_orig[d] = "sap".to_string();
            } else if !en_rango && ruta_d[d] > 0.0 {
                dias_vis[d] = 0.0;
                dias_orig[d] = "ruta".to_string();
            }
            dias_vis_sum_aj[d] += dias_aj[d];
        }

        let total_aj: f64 = dias_aj.iter().sum();
        if proy_kg <= 0.0 && total_aj <= 0.0 && total_sap <= 0.0 {
            continue;
        }

        let rend_proy = if area_ha > 0.0 && proy_kg > 0.0 {
            round2(proy_kg / area_ha)
        } else {
            0.0
        };

        // Ha Real 1Âª / 2Âª Pasada (regla ACP: si no hay kg SAP, Ha real = 0)
        let ha_rc_1 = *ha_rc_1ra_map.get(&key).unwrap_or(&0.0);
        let ha_rc_2 = *ha_rc_2da_map.get(&key).unwrap_or(&0.0);
        let ha_real_1ra = if total_sap <= 0.0 {
            0.0
        } else if ha_rc_1 > 0.0 {
            round2(ha_rc_1.min(area_ha.max(ha_rc_1)))
        } else if rend_proy > 0.0 {
            round2((total_sap / rend_proy).min(area_ha))
        } else {
            0.0
        };
        let ha_real_2da = if total_sap <= 0.0 || !es_rocio || ha_rc_2 <= 0.0 {
            0.0
        } else {
            round2(ha_rc_2.min(area_ha.max(ha_rc_2)))
        };
        let ha_recorrida = round2(ha_real_1ra + ha_real_2da);

        let kg_real_2da = if let Some(&k2) = kg_real_2da_map.get(&key) {
            round2(k2.min(total_sap))
        } else if es_rocio && ha_real_2da > 0.0 && ha_recorrida > 0.0 {
            round2(total_sap * (ha_real_2da / ha_recorrida))
        } else {
            0.0
        };
        let kg_real_1ra = round2((total_sap - kg_real_2da).max(0.0));

        let kgha_real_1ra = if ha_real_1ra > 0.0 && kg_real_1ra > 0.0 {
            Some(round2(kg_real_1ra / ha_real_1ra))
        } else {
            None
        };
        let kgha_real_2da = if ha_real_2da > 0.0 && kg_real_2da > 0.0 {
            Some(round2(kg_real_2da / ha_real_2da))
        } else {
            None
        };

        // Ha Aj. 1Âª / 2Âª Pasada & Kg Aj. 1Âª / 2Âª Pasada (app.R lÃ­neas 7988-8041)
        let kg_sap_en_aj: f64 = (0..6)
            .filter(|&d| dias_orig[d] == "sap")
            .map(|d| dias_aj[d])
            .sum();
        let kg_aj_neto_row = (total_aj - kg_sap_en_aj).max(0.0);

        let ha_aj_1ra = if modo_real || !tiene_dias_aj {
            0.0
        } else if !es_rocio && ha_aj_tot_ed > 0.0 {
            round2(ha_aj_tot_ed.min(area_ha.max(ha_aj_tot_ed)))
        } else if ha_aj_1ra_ed > 0.0 {
            round2(ha_aj_1ra_ed.min(area_ha.max(ha_aj_1ra_ed)))
        } else if es_rocio && ha_aj_2da_ed > 0.0 {
            0.0
        } else if ha_real_1ra > 0.0 {
            round2((area_ha - ha_real_1ra).max(0.0))
        } else if total_aj > 0.0 {
            area_ha
        } else {
            0.0
        };

        let ha_aj_2da = if modo_real || !es_rocio || !tiene_dias_aj {
            0.0
        } else if ha_aj_2da_ed > 0.0 {
            round2(ha_aj_2da_ed.min(area_ha.max(ha_aj_2da_ed)))
        } else if ha_aj_tot_ed > ha_aj_1ra {
            round2((ha_aj_tot_ed - ha_aj_1ra).min(area_ha))
        } else {
            0.0
        };

        let kg_aj_1ra = if modo_real || !tiene_dias_aj {
            0.0
        } else if !es_rocio {
            round2(kg_aj_neto_row)
        } else if kg_aj_1ra_ed + kg_aj_2da_ed > 0.0 {
            round2(kg_aj_neto_row * (kg_aj_1ra_ed / (kg_aj_1ra_ed + kg_aj_2da_ed)))
        } else if ha_aj_1ra > 0.0 && ha_aj_2da > 0.0 {
            round2(kg_aj_neto_row * (ha_aj_1ra / (ha_aj_1ra + ha_aj_2da * 0.6)))
        } else if ha_aj_2da > 0.0 && ha_aj_1ra <= 0.0 {
            0.0
        } else {
            round2(kg_aj_neto_row)
        };
        let kg_aj_2da = if modo_real || !es_rocio || !tiene_dias_aj {
            0.0
        } else {
            round2((kg_aj_neto_row - kg_aj_1ra).max(0.0))
        };

        let kgha_aj_1ra = if ha_aj_1ra > 0.0 && kg_aj_1ra > 0.0 {
            Some(round2(kg_aj_1ra / ha_aj_1ra))
        } else {
            None
        };
        let kgha_aj_2da = if es_rocio && ha_aj_2da > 0.0 && kg_aj_2da > 0.0 {
            Some(round2(kg_aj_2da / ha_aj_2da))
        } else {
            None
        };

        let avance_ha_pct = if area_ha > 0.0 {
            round1((ha_real_1ra / area_ha).min(1.0) * 100.0)
        } else {
            0.0
        };
        let rend_s1 = if area_ha > 0.0 && kg_s1 > 0.0 {
            round1(kg_s1 / area_ha)
        } else {
            0.0
        };
        let rend_real = if ha_recorrida > 0.0 && total_sap > 0.0 {
            round1(total_sap / ha_recorrida)
        } else {
            0.0
        };
        let rend_ajustado = if area_ha > 0.0 && total_aj > 0.0 {
            round1(total_aj / area_ha)
        } else {
            0.0
        };

        let (factor_floral, tipo_efecto_floral) = floral_map
            .get(&key)
            .cloned()
            .unwrap_or((1.0, "Neutro".to_string()));

        let frec_std = if es_rocio { 4.0 } else { 7.0 };
        let frec_obj = *frec_mv_map
            .get(&(modulo.clone(), variedad.clone()))
            .unwrap_or(&frec_std);
        let frec_s1 = frec_2s.get(&key).map(|x| x.1).unwrap_or(frec_std);
        let frec_sem = if state.modo_frecuencia.eq_ignore_ascii_case("manual") {
            frec_obj
        } else {
            frec_std
        };
        let frec_base = if rend_s1 > 0.0 { frec_s1 } else { frec_std };
        let (factor_frecuencia, _) =
            calcular_factor_frecuencia(frec_sem - frec_base, frec_base, state.elasticidad_frec);

        let mb = modulo_base_str(modulo);
        let (alerta_destrabe, score_destrabe) = dest_map
            .get(&(mb, turno.clone(), variedad.clone()))
            .cloned()
            .unwrap_or(("NORMAL".to_string(), 0));

        let tot_activo = if modo_real { total_sap } else { total_aj };
        let diff_kg = round2(tot_activo - proy_kg);
        let cump_pct = if proy_kg > 0.0 {
            round1(tot_activo / proy_kg * 100.0)
        } else {
            0.0
        };

        let motivo_final = if modo_real {
            "-".to_string()
        } else if tiene_manual {
            if motivo_ultimo.is_empty() {
                "Edición manual".to_string()
            } else {
                motivo_ultimo
            }
        } else if !motivo_ultimo.is_empty() {
            motivo_ultimo
        } else if tiene_dias_aj {
            format!("Ajuste automático • {}", tipo_efecto_floral)
        } else {
            "-".to_string()
        };

        // Acumular KPIs
        kpis.proyeccion_total_kg += proy_kg;
        kpis.real_comercial_kg += total_sap;
        kpis.ajustado_total_kg += total_aj;
        kpis.area_total_ha += area_ha;
        kpis.ha_recorrida += ha_recorrida;
        kpis.ha_ajustada += ha_aj_1ra + ha_aj_2da;
        kpis.kg_real_1ra += kg_real_1ra;
        kpis.kg_real_2da += kg_real_2da;
        tot_ha_real_1ra += ha_real_1ra;
        tot_ha_real_2da += ha_real_2da;
        kpis.kg_aj_1ra += kg_aj_1ra;
        kpis.kg_aj_2da += kg_aj_2da;
        for d in 0..6 {
            kpis.dias_totales[d] += dias_vis[d];
        }

        rows.push(DetalleTurnoRow {
            key: format!("{}|{}|{}", modulo, turno, variedad),
            sector,
            modulo: modulo.clone(),
            turno: turno.clone(),
            variedad: variedad.clone(),
            var_resumen: formatear_var_resumen(variedad, &tipo),
            tipo,
            programa,
            area_ha,
            proyeccion_kg: proy_kg,
            kg_s1,
            rend_s1,
            rend_proy,
            lunes: dias_vis[0],
            martes: dias_vis[1],
            miercoles: dias_vis[2],
            jueves: dias_vis[3],
            viernes: dias_vis[4],
            sabado: dias_vis[5],
            lunes_origen: dias_orig[0].clone(),
            martes_origen: dias_orig[1].clone(),
            miercoles_origen: dias_orig[2].clone(),
            jueves_origen: dias_orig[3].clone(),
            viernes_origen: dias_orig[4].clone(),
            sabado_origen: dias_orig[5].clone(),
            total_sap_kg: round2(total_sap),
            total_ajustado_kg: round2(total_aj),
            diff_vs_proy_kg: diff_kg,
            cumplimiento_pct: cump_pct,
            ha_recorrida,
            ha_real_1ra,
            ha_real_2da,
            ha_aj_1ra,
            ha_aj_2da,
            kg_real_1ra,
            kg_real_2da,
            kg_aj_1ra,
            kg_aj_2da,
            kgha_real_1ra,
            kgha_real_2da,
            kgha_aj_1ra,
            kgha_aj_2da,
            avance_ha_pct,
            rend_real,
            rend_ajustado,
            factor_floral,
            tipo_efecto_floral,
            factor_frecuencia: (factor_frecuencia * 1000.0).round() / 1000.0,
            alerta_destrabe,
            score_destrabe,
            motivo_ajuste: motivo_final,
            dias_kg_1ra,
            dias_ha_1ra,
            dias_kg_2da,
            dias_ha_2da,
        });
    }

    // Ordenar exactamente como app.R (Sector, MÃ³dulo, Turno, Variedad)
    rows.sort_by(|a, b| {
        let sa = a.sector.parse::<i32>().unwrap_or(99);
        let sb = b.sector.parse::<i32>().unwrap_or(99);
        let ma = modulo_base_str(&a.modulo).parse::<i32>().unwrap_or(99);
        let mb = modulo_base_str(&b.modulo).parse::<i32>().unwrap_or(99);
        let ta = a.turno.parse::<i32>().unwrap_or(99);
        let tb = b.turno.parse::<i32>().unwrap_or(99);
        sa.cmp(&sb)
            .then_with(|| ma.cmp(&mb))
            .then_with(|| a.modulo.cmp(&b.modulo))
            .then_with(|| ta.cmp(&tb))
            .then_with(|| a.variedad.cmp(&b.variedad))
    });

    // KPIs finales (1:1 con app.R lÃ­neas 8620-8830)
    kpis.num_turnos = rows.len();
    kpis.proyeccion_total_kg = round1(kpis.proyeccion_total_kg);
    kpis.real_comercial_kg = round1(kpis.real_comercial_kg);
    kpis.real_sap_total_kg = round1(kpis.real_comercial_kg + kpis.kg_testblock + kpis.kg_sin_ruta);
    kpis.ajustado_total_kg = round1(kpis.ajustado_total_kg);
    kpis.area_total_ha = round2(kpis.area_total_ha);
    kpis.ha_recorrida = round2(kpis.ha_recorrida);
    kpis.ha_ajustada = round2(kpis.ha_ajustada);
    kpis.kg_real_1ra = round1(kpis.kg_real_1ra);
    kpis.kg_real_2da = round1(kpis.kg_real_2da);
    kpis.rend_real_1ra = if tot_ha_real_1ra > 0.0 && kpis.kg_real_1ra > 0.0 {
        Some(round1(kpis.kg_real_1ra / tot_ha_real_1ra))
    } else {
        None
    };
    kpis.rend_real_2da = if tot_ha_real_2da > 0.0 && kpis.kg_real_2da > 0.0 {
        Some(round1(kpis.kg_real_2da / tot_ha_real_2da))
    } else {
        None
    };
    kpis.kg_aj_1ra = round1(kpis.kg_aj_1ra);
    kpis.kg_aj_2da = round1(kpis.kg_aj_2da);

    if !dias_con_aj_set.is_empty() {
        let mut aj_idx: Vec<usize> = dias_con_aj_set.into_iter().collect();
        aj_idx.sort();
        let first_aj = aj_idx[0];
        let prev_idx: Vec<usize> = (0..first_aj).collect();
        kpis.lbl_real_dias = format_rango_dias(&prev_idx);
        kpis.lbl_aj_dias = format_rango_dias(&aj_idx);
        kpis.kg_real_prev_aj = round1(prev_idx.iter().map(|&d| dias_vis_sum_aj[d]).sum());
        kpis.kg_aj_neto = round1(aj_idx.iter().map(|&d| dias_vis_sum_aj[d]).sum());
        kpis.kg_aj_1ra = round1((kpis.kg_aj_neto - kpis.kg_aj_2da).max(0.0));
    }

    kpis.diff_vs_proy_kg = round1(kpis.ajustado_total_kg - kpis.proyeccion_total_kg);
    kpis.diff_real_proy_kg = round1(kpis.real_comercial_kg - kpis.proyeccion_total_kg);
    kpis.cumplimiento_pct = if kpis.proyeccion_total_kg > 0.0 {
        round1(kpis.ajustado_total_kg / kpis.proyeccion_total_kg * 100.0)
    } else {
        0.0
    };
    kpis.real_cump_pct = if kpis.proyeccion_total_kg > 0.0 {
        round1(kpis.real_comercial_kg / kpis.proyeccion_total_kg * 100.0)
    } else {
        0.0
    };
    kpis.avance_area_pct = if kpis.area_total_ha > 0.0 {
        round1(kpis.ha_recorrida / kpis.area_total_ha * 100.0)
    } else {
        0.0
    };
    for d in 0..6 {
        kpis.dias_totales[d] = round1(kpis.dias_totales[d]);
    }

    // Agrupación dinámica solo si `filters.agrupar_por` omite alguna de las 6 dimensiones de turno
    let necesita_agrupar = if filters.agrupar_por.is_empty() {
        false
    } else {
        let has_d = |d: &str| filters.agrupar_por.iter().any(|x| x.eq_ignore_ascii_case(d));
        !(has_d("Sector")
            && (has_d("Módulo") || has_d("Modulo"))
            && has_d("Turno")
            && has_d("Variedad")
            && has_d("Tipo")
            && has_d("Breeder"))
    };
    let rows = if necesita_agrupar {
        agrupar_detalle_rows(rows, &filters.agrupar_por)
    } else {
        rows
    };

    DetalleViewResponse { kpis, rows }
}

fn agrupar_detalle_rows(rows: Vec<DetalleTurnoRow>, dims: &[String]) -> Vec<DetalleTurnoRow> {
    let has = |d: &str| dims.iter().any(|x| x.eq_ignore_ascii_case(d));
    let use_sec = has("Sector");
    let use_mod = has("Módulo") || has("Modulo");
    let use_tur = has("Turno");
    let use_var = has("Variedad");
    let use_tip = has("Tipo");
    let use_brd = has("Breeder");

    let mut map: HashMap<String, DetalleTurnoRow> = HashMap::new();
    for r in rows {
        let sec = if use_sec { r.sector.clone() } else { "—".to_string() };
        let m = if use_mod { r.modulo.clone() } else { "—".to_string() };
        let t = if use_tur { r.turno.clone() } else { "—".to_string() };
        let v = if use_var { r.variedad.clone() } else { "—".to_string() };
        let tip = if use_tip { r.tipo.clone() } else { "—".to_string() };
        let brd = if use_brd { r.programa.clone() } else { "—".to_string() };
        let gkey = format!("{}|{}|{}|{}|{}|{}", sec, m, t, v, tip, brd);

        let e = map.entry(gkey.clone()).or_insert_with(|| DetalleTurnoRow {
            key: gkey,
            sector: sec,
            modulo: m,
            turno: t,
            variedad: v,
            var_resumen: r.var_resumen.clone(),
            tipo: tip,
            programa: brd,
            area_ha: 0.0,
            proyeccion_kg: 0.0,
            kg_s1: 0.0,
            rend_s1: 0.0,
            rend_proy: 0.0,
            lunes: 0.0,
            martes: 0.0,
            miercoles: 0.0,
            jueves: 0.0,
            viernes: 0.0,
            sabado: 0.0,
            lunes_origen: r.lunes_origen.clone(),
            martes_origen: r.martes_origen.clone(),
            miercoles_origen: r.miercoles_origen.clone(),
            jueves_origen: r.jueves_origen.clone(),
            viernes_origen: r.viernes_origen.clone(),
            sabado_origen: r.sabado_origen.clone(),
            total_sap_kg: 0.0,
            total_ajustado_kg: 0.0,
            diff_vs_proy_kg: 0.0,
            cumplimiento_pct: 0.0,
            ha_recorrida: 0.0,
            ha_real_1ra: 0.0,
            ha_real_2da: 0.0,
            ha_aj_1ra: 0.0,
            ha_aj_2da: 0.0,
            kg_real_1ra: 0.0,
            kg_real_2da: 0.0,
            kg_aj_1ra: 0.0,
            kg_aj_2da: 0.0,
            kgha_real_1ra: None,
            kgha_real_2da: None,
            kgha_aj_1ra: None,
            kgha_aj_2da: None,
            avance_ha_pct: 0.0,
            rend_real: 0.0,
            rend_ajustado: 0.0,
            factor_floral: 1.0,
            tipo_efecto_floral: "Neutro".to_string(),
            factor_frecuencia: 1.0,
            alerta_destrabe: "NORMAL".to_string(),
            score_destrabe: 0,
            motivo_ajuste: "Consolidado".to_string(),
            dias_kg_1ra: [0.0; 6],
            dias_ha_1ra: [0.0; 6],
            dias_kg_2da: [0.0; 6],
            dias_ha_2da: [0.0; 6],
        });
        e.area_ha += r.area_ha;
        e.proyeccion_kg += r.proyeccion_kg;
        e.kg_s1 += r.kg_s1;
        e.lunes += r.lunes;
        e.martes += r.martes;
        e.miercoles += r.miercoles;
        e.jueves += r.jueves;
        e.viernes += r.viernes;
        e.sabado += r.sabado;
        for d in 0..6 {
            e.dias_kg_1ra[d] += r.dias_kg_1ra[d];
            e.dias_ha_1ra[d] += r.dias_ha_1ra[d];
            e.dias_kg_2da[d] += r.dias_kg_2da[d];
            e.dias_ha_2da[d] += r.dias_ha_2da[d];
        }
        e.total_sap_kg += r.total_sap_kg;
        e.total_ajustado_kg += r.total_ajustado_kg;
        e.ha_recorrida += r.ha_recorrida;
        e.ha_real_1ra += r.ha_real_1ra;
        e.ha_real_2da += r.ha_real_2da;
        e.ha_aj_1ra += r.ha_aj_1ra;
        e.ha_aj_2da += r.ha_aj_2da;
        e.kg_real_1ra += r.kg_real_1ra;
        e.kg_real_2da += r.kg_real_2da;
        e.kg_aj_1ra += r.kg_aj_1ra;
        e.kg_aj_2da += r.kg_aj_2da;
    }

    let mut out: Vec<DetalleTurnoRow> = map
        .into_values()
        .map(|mut r| {
            r.area_ha = round2(r.area_ha);
            r.proyeccion_kg = round2(r.proyeccion_kg);
            r.lunes = round2(r.lunes);
            r.martes = round2(r.martes);
            r.miercoles = round2(r.miercoles);
            r.jueves = round2(r.jueves);
            r.viernes = round2(r.viernes);
            r.sabado = round2(r.sabado);
            r.total_sap_kg = round2(r.total_sap_kg);
            r.total_ajustado_kg = round2(r.total_ajustado_kg);
            r.diff_vs_proy_kg = round2(r.total_ajustado_kg - r.proyeccion_kg);
            r.cumplimiento_pct = if r.proyeccion_kg > 0.0 {
                round1(r.total_ajustado_kg / r.proyeccion_kg * 100.0)
            } else {
                0.0
            };
            r.rend_proy = if r.area_ha > 0.0 { round2(r.proyeccion_kg / r.area_ha) } else { 0.0 };
            r.kgha_real_1ra = if r.ha_real_1ra > 0.0 && r.kg_real_1ra > 0.0 { Some(round2(r.kg_real_1ra / r.ha_real_1ra)) } else { None };
            r.kgha_real_2da = if r.ha_real_2da > 0.0 && r.kg_real_2da > 0.0 { Some(round2(r.kg_real_2da / r.ha_real_2da)) } else { None };
            r.kgha_aj_1ra = if r.ha_aj_1ra > 0.0 && r.kg_aj_1ra > 0.0 { Some(round2(r.kg_aj_1ra / r.ha_aj_1ra)) } else { None };
            r.kgha_aj_2da = if r.ha_aj_2da > 0.0 && r.kg_aj_2da > 0.0 { Some(round2(r.kg_aj_2da / r.ha_aj_2da)) } else { None };
            r.avance_ha_pct = if r.area_ha > 0.0 { round1((r.ha_real_1ra / r.area_ha).min(1.0) * 100.0) } else { 0.0 };
            r
        })
        .collect();
    out.sort_by(|a, b| a.modulo.cmp(&b.modulo).then_with(|| a.turno.cmp(&b.turno)).then_with(|| a.variedad.cmp(&b.variedad)));
    out
}

pub fn build_detalle_view(
    bundle: &BundleRoot,
    state: &UserState,
    filters: &FilterState,
) -> DetalleViewResponse {
    build_detalle_view_with_edits(bundle, state, filters, None)
}

pub fn run_auto_ajuste(
    bundle: &BundleRoot,
    state: &mut UserState,
    req: &AutoAjusteRequest,
) -> AutoAjusteResult {
    crate::engines::auto_ajuste::run_auto_ajuste(bundle, state, req)
}

fn aggregate_group<F>(
    rows: &[DetalleTurnoRow],
    real_rows: &HashMap<String, [f64; 6]>,
    key_fn: F,
) -> Vec<ResumenGroupRow>
where
    F: Fn(&DetalleTurnoRow) -> String,
{
    let mut map: HashMap<String, ResumenGroupRow> = HashMap::new();
    for r in rows {
        let lbl = key_fn(r);
        let e = map.entry(lbl.clone()).or_insert_with(|| ResumenGroupRow {
            label: lbl,
            area_ha: 0.0,
            proyeccion_kg: 0.0,
            real_sap_kg: 0.0,
            ajustado_kg: 0.0,
            diff_kg: 0.0,
            cumplimiento_pct: 0.0,
            rend_proy: 0.0,
            rend_ajustado: 0.0,
            dias: [0.0; 6],
            real_dias: [0.0; 6],
            delta_real_aj_kg: 0.0,
        });
        e.area_ha += r.area_ha;
        e.proyeccion_kg += r.proyeccion_kg;
        e.real_sap_kg += r.total_sap_kg;
        e.ajustado_kg += r.total_ajustado_kg;
        e.dias[0] += r.lunes;
        e.dias[1] += r.martes;
        e.dias[2] += r.miercoles;
        e.dias[3] += r.jueves;
        e.dias[4] += r.viernes;
        e.dias[5] += r.sabado;
        if let Some(rd) = real_rows.get(&r.key) {
            for i in 0..6 {
                e.real_dias[i] += rd[i];
            }
        }
    }

    map.into_values()
        .map(|mut g| {
            g.area_ha = round2(g.area_ha);
            g.proyeccion_kg = round1(g.proyeccion_kg);
            g.real_sap_kg = round1(g.real_sap_kg);
            g.ajustado_kg = round1(g.ajustado_kg);
            g.diff_kg = round1(g.ajustado_kg - g.proyeccion_kg);
            g.delta_real_aj_kg = round1(g.real_sap_kg - g.ajustado_kg);
            g.cumplimiento_pct = if g.proyeccion_kg > 0.0 {
                round1(g.ajustado_kg / g.proyeccion_kg * 100.0)
            } else {
                0.0
            };
            g.rend_proy = if g.area_ha > 0.0 { round1(g.proyeccion_kg / g.area_ha) } else { 0.0 };
            g.rend_ajustado = if g.area_ha > 0.0 { round1(g.ajustado_kg / g.area_ha) } else { 0.0 };
            for d in 0..6 {
                g.dias[d] = round1(g.dias[d]);
                g.real_dias[d] = round1(g.real_dias[d]);
            }
            g
        })
        .collect()
}

pub fn build_resumen_view(
    bundle: &BundleRoot,
    state: &UserState,
    filters: &FilterState,
) -> ResumenViewResponse {
    let mut f_aj = filters.clone();
    f_aj.modo_vista = "ajustado".to_string();
    f_aj.agrupar_por.clear();
    let det = build_detalle_view(bundle, state, &f_aj);

    let mut f_real = filters.clone();
    f_real.modo_vista = "real".to_string();
    f_real.agrupar_por.clear();
    let det_real = build_detalle_view(bundle, state, &f_real);
    let mut real_map: HashMap<String, [f64; 6]> = HashMap::new();
    for r in &det_real.rows {
        real_map.insert(r.key.clone(), [r.lunes, r.martes, r.miercoles, r.jueves, r.viernes, r.sabado]);
    }

    let mut por_variedad = aggregate_group(&det.rows, &real_map, |r| r.var_resumen.clone());
    por_variedad.sort_by(|a, b| {
        orden_variedad_idx(&a.label)
            .cmp(&orden_variedad_idx(&b.label))
            .then_with(|| a.label.cmp(&b.label))
    });

    let mut por_modulo = aggregate_group(&det.rows, &real_map, |r| format!("Módulo {}", r.modulo));
    por_modulo.sort_by(|a, b| {
        let ma = modulo_base_str(&a.label).parse::<i32>().unwrap_or(99);
        let mb = modulo_base_str(&b.label).parse::<i32>().unwrap_or(99);
        ma.cmp(&mb).then_with(|| a.label.cmp(&b.label))
    });

    let mut por_modulo_variedad =
        aggregate_group(&det.rows, &real_map, |r| format!("M{} · {}", r.modulo, r.var_resumen));
    por_modulo_variedad.sort_by(|a, b| {
        let ma = modulo_base_str(&a.label).parse::<i32>().unwrap_or(99);
        let mb = modulo_base_str(&b.label).parse::<i32>().unwrap_or(99);
        ma.cmp(&mb).then_with(|| a.label.cmp(&b.label))
    });

    let mut por_programa = aggregate_group(&det.rows, &real_map, |r| r.programa.clone());
    por_programa.sort_by(|a, b| {
        orden_programa_idx(&a.label)
            .cmp(&orden_programa_idx(&b.label))
            .then_with(|| a.label.cmp(&b.label))
    });

    let mut sap_d = [0.0; 6];
    let mut aj_d = [0.0; 6];
    for r in &det.rows {
        let vals = [r.lunes, r.martes, r.miercoles, r.jueves, r.viernes, r.sabado];
        let origs = [
            &r.lunes_origen,
            &r.martes_origen,
            &r.miercoles_origen,
            &r.jueves_origen,
            &r.viernes_origen,
            &r.sabado_origen,
        ];
        for i in 0..6 {
            if origs[i] == "sap" {
                sap_d[i] += vals[i];
            } else if origs[i] == "manual" || origs[i] == "auto" || origs[i] == "auto_ciclo" {
                aj_d[i] += vals[i];
            }
        }
    }
    let tot_sem: f64 = (0..6).map(|i| sap_d[i] + aj_d[i]).sum();
    let por_dia: Vec<DiaResumenRow> = (0..6)
        .map(|i| {
            let tot = sap_d[i] + aj_d[i];
            DiaResumenRow {
                dia: DIAS_SEMANA[i].to_string(),
                sap_kg: round1(sap_d[i]),
                ajustado_kg: round1(aj_d[i]),
                total_kg: round1(tot),
                pct_semana: if tot_sem > 0.0 { round1(tot / tot_sem * 100.0) } else { 0.0 },
            }
        })
        .collect();

    ResumenViewResponse {
        kpis: det.kpis,
        por_variedad,
        por_modulo,
        por_modulo_variedad,
        por_programa,
        por_dia,
    }
}

pub fn build_comparativo_view(
    bundle: &BundleRoot,
    state: &UserState,
    filters: &FilterState,
) -> ComparativoViewResponse {
    let camp = &filters.campana;
    let sem_sel = filters.semana;
    let mods_grupo = expandir_grupos_modulos(&filters.grupo);

    let mut proy_sem: HashMap<i32, f64> = HashMap::new();
    let mut real_sem: HashMap<i32, f64> = HashMap::new();
    let mut area_sem: HashMap<i32, f64> = HashMap::new();
    let mut semanas_set: HashSet<i32> = HashSet::new();

    for p in &bundle.proyecciones {
        if p.campana != *camp {
            continue;
        }
        let m = normalizar_modulo_acp(&p.modulo, &p.turno, camp);
        let t = turno_base_str(&p.turno);
        let v = limpiar_variedad(&p.variedad);
        let tipo = inferir_tipo_modulo(&m, "");
        let prog = clasificar_programa_comercial(&v, &tipo, &m);
        if !matches_filters(&m, &t, &v, &prog, filters, &mods_grupo) {
            continue;
        }
        *proy_sem.entry(p.semana).or_insert(0.0) += p.proyeccion;
        semanas_set.insert(p.semana);
    }

    let mut mod_s2: HashMap<String, f64> = HashMap::new();
    let mut mod_s1: HashMap<String, f64> = HashMap::new();
    let mut mod_s_real: HashMap<String, f64> = HashMap::new();

    for c in &bundle.cosecha {
        if c.campana != *camp || c.es_testblock {
            continue;
        }
        let m = normalizar_modulo_acp(&c.modulo, &c.turno, camp);
        let t = turno_base_str(&c.turno);
        let v = limpiar_variedad(&c.variedad);
        let tipo = inferir_tipo_modulo(&m, &c.tipo_cosecha);
        let prog = clasificar_programa_comercial(&v, &tipo, &m);
        if !matches_filters(&m, &t, &v, &prog, filters, &mods_grupo) {
            continue;
        }
        *real_sem.entry(c.semana).or_insert(0.0) += c.kg_total;
        *area_sem.entry(c.semana).or_insert(0.0) += c.area;
        semanas_set.insert(c.semana);

        if c.semana == sem_sel - 2 {
            *mod_s2.entry(m.clone()).or_insert(0.0) += c.kg_total;
        } else if c.semana == sem_sel - 1 {
            *mod_s1.entry(m.clone()).or_insert(0.0) += c.kg_total;
        } else if c.semana == sem_sel {
            *mod_s_real.entry(m.clone()).or_insert(0.0) += c.kg_total;
        }
    }

    let mut f_aj = filters.clone();
    f_aj.modo_vista = "ajustado".to_string();
    f_aj.agrupar_por.clear();
    let det_actual = build_detalle_view(bundle, state, &f_aj);

    let mut semanas: Vec<i32> = semanas_set.into_iter().collect();
    semanas.sort_by_key(|&s| orden_semana_campana(s));

    let serie_semanal: Vec<ComparativoSemanaRow> = semanas
        .into_iter()
        .map(|s| {
            let p = round1(*proy_sem.get(&s).unwrap_or(&0.0));
            let r = round1(*real_sem.get(&s).unwrap_or(&0.0));
            let aj = if s == sem_sel { det_actual.kpis.ajustado_total_kg } else { r };
            let area = round2(*area_sem.get(&s).unwrap_or(&0.0));
            let diff_pct = if p > 0.0 && r > 0.0 { round1((r - p) / p * 100.0) } else { 0.0 };
            let rend = if area > 0.0 { round1(r / area) } else { 0.0 };
            ComparativoSemanaRow {
                semana: s,
                proyeccion_kg: p,
                real_sap_kg: r,
                ajustado_kg: aj,
                diff_real_proy_pct: diff_pct,
                rend_real: rend,
                area_ha: area,
            }
        })
        .collect();

    let mut mod_proy_s: HashMap<String, f64> = HashMap::new();
    let mut mod_aj_s: HashMap<String, f64> = HashMap::new();
    let mut all_mods: HashSet<String> = HashSet::new();
    for r in &det_actual.rows {
        *mod_proy_s.entry(r.modulo.clone()).or_insert(0.0) += r.proyeccion_kg;
        *mod_aj_s.entry(r.modulo.clone()).or_insert(0.0) += r.total_ajustado_kg;
        all_mods.insert(r.modulo.clone());
    }
    for m in mod_s1.keys() {
        all_mods.insert(m.clone());
    }

    let mut por_modulo_s_vs_s1: Vec<ModuloCompRow> = all_mods
        .into_iter()
        .map(|m| {
            let k2 = round1(*mod_s2.get(&m).unwrap_or(&0.0));
            let k1 = round1(*mod_s1.get(&m).unwrap_or(&0.0));
            let ps = round1(*mod_proy_s.get(&m).unwrap_or(&0.0));
            let rs = round1(*mod_s_real.get(&m).unwrap_or(&0.0));
            let ajs = round1(*mod_aj_s.get(&m).unwrap_or(&0.0));
            let vs_s1 = if k1 > 0.0 { round1((ajs - k1) / k1 * 100.0) } else { 0.0 };
            let vs_proy = if ps > 0.0 { round1((ajs - ps) / ps * 100.0) } else { 0.0 };
            ModuloCompRow {
                modulo: m,
                kg_s2: k2,
                kg_s1: k1,
                proy_s: ps,
                real_s: rs,
                ajustado_s: ajs,
                var_vs_s1_pct: vs_s1,
                var_vs_proy_pct: vs_proy,
            }
        })
        .collect();
    por_modulo_s_vs_s1.sort_by(|a, b| {
        let ma = modulo_base_str(&a.modulo).parse::<i32>().unwrap_or(99);
        let mb = modulo_base_str(&b.modulo).parse::<i32>().unwrap_or(99);
        ma.cmp(&mb).then_with(|| a.modulo.cmp(&b.modulo))
    });

    // Multi-escenario (si enfoque_comp == "vs_escenarios" y hay escenarios_comp seleccionados)
    let mut esc_det_maps: Vec<(String, HashMap<String, f64>)> = Vec::new();
    for eid in &filters.escenarios_comp {
        let mut fe = f_aj.clone();
        fe.escenario_id = eid.clone();
        let de = build_detalle_view(bundle, state, &fe);
        let lbl = if eid == "__actual__" {
            "Ajuste en Curso".to_string()
        } else {
            state
                .escenarios
                .iter()
                .find(|x| &x.id_escenario == eid)
                .map(|x| x.nombre.clone())
                .unwrap_or_else(|| eid.clone())
        };
        let mut m = HashMap::new();
        for r in de.rows {
            m.insert(r.key, r.total_ajustado_kg);
        }
        esc_det_maps.push((lbl, m));
    }

    // AuditorÃ­a por Turno y Pasada (1Âª y 2Âª Pasada)
    let f_pas = filters.pasada.as_str();
    let f_term = filters.termino_comp.as_str();
    let f_crit = filters.criterio_comp.as_str();
    let mut auditoria = Vec::new();
    let mut ak = ComparativoAuditKpis::default();

    for r in &det_actual.rows {
        let mut build_row = |es_2da: bool| {
            let kg_aj = if es_2da { r.kg_aj_2da } else { r.total_ajustado_kg - r.kg_aj_2da };
            let kg_re = if es_2da { r.kg_real_2da } else { r.kg_real_1ra };
            let ha_c = if es_2da { r.ha_real_2da } else { r.ha_real_1ra };
            let ha_a = if es_2da { r.ha_aj_2da } else { r.ha_aj_1ra };
            let kg_pr = if es_2da { 0.0 } else { r.proyeccion_kg };
            if es_2da && kg_aj <= 0.0 && kg_re <= 0.0 && ha_c <= 0.0 && ha_a <= 0.0 {
                return;
            }
            let pct_t = if es_2da {
                None
            } else if kg_re <= 0.0 {
                Some(0.0)
            } else if r.area_ha > 0.0 {
                Some(round1((ha_c / r.area_ha).min(1.0) * 100.0))
            } else {
                Some(0.0)
            };

            // Filtro % TÃ©rmino
            match f_term {
                "100" if pct_t.unwrap_or(0.0) < 98.0 => return,
                "parcial" if !(pct_t.unwrap_or(0.0) > 0.0 && pct_t.unwrap_or(0.0) < 98.0) => return,
                "0" if pct_t.unwrap_or(0.0) > 0.0 => return,
                _ => {}
            }

            let diff = round1(kg_re - kg_aj);
            let desvio = if kg_aj > 0.0 {
                Some(round1(diff / kg_aj * 100.0))
            } else if kg_re > 0.0 {
                Some(100.0)
            } else {
                None
            };

            // Filtro Criterio
            match f_crit {
                "sobre" if diff <= 0.0 => return,
                "bajo" if diff >= 0.0 => return,
                "critico" if desvio.map(|x| x.abs()).unwrap_or(0.0) < 20.0 => return,
                _ => {}
            }

            let rend_aj = if es_2da { r.kgha_aj_2da } else { r.kgha_aj_1ra };
            let rend_re = if es_2da { r.kgha_real_2da } else { r.kgha_real_1ra };
            let delta_r = match (rend_aj, rend_re) {
                (Some(a), Some(b)) => Some(round1(a - b)),
                _ => None,
            };

            let mut esc_kg = HashMap::new();
            for (lbl, map_e) in &esc_det_maps {
                esc_kg.insert(lbl.clone(), round1(*map_e.get(&r.key).unwrap_or(&0.0)));
            }

            ak.kg_proy_oficial += kg_pr;
            ak.kg_ajustado += kg_aj;
            ak.kg_real += kg_re;

            auditoria.push(ComparativoAuditRow {
                turno_label: if es_2da {
                    format!("M{}-T{} ({}) 2ª Pas", r.modulo, r.turno, r.variedad)
                } else {
                    format!("M{}-T{} ({})", r.modulo, r.turno, r.variedad)
                },
                sector: r.sector.clone(),
                modulo: r.modulo.clone(),
                turno: r.turno.clone(),
                variedad: r.variedad.clone(),
                tipo: r.tipo.clone(),
                breeder: r.programa.clone(),
                pasada: if es_2da { "2ª Pasada".to_string() } else { "1ª Pasada".to_string() },
                area_ha: r.area_ha,
                ha_campo: ha_c,
                ha_ajustada: ha_a,
                pct_termino: pct_t,
                kg_proy_oficial: round1(kg_pr),
                kg_ajustado: round1(kg_aj),
                kg_real: round1(kg_re),
                diferencia_kg: diff,
                pct_desvio: desvio,
                rend_ajustado: rend_aj,
                rend_real: rend_re,
                delta_rend: delta_r,
                motivo_ajuste: r.motivo_ajuste.clone(),
                escenarios_kg: esc_kg,
            });
        };

        if f_pas != "2" {
            build_row(false);
        }
        if f_pas != "1" && (r.variedad == "ROCIO" || r.ha_real_2da > 0.0 || r.ha_aj_2da > 0.0) {
            build_row(true);
        }
    }

    // Agrupar auditoría según `filters.agrupar_por` si se desmarcó Turno / Módulo / Variedad
    if !filters.agrupar_por.is_empty() {
        let has_d = |d: &str| filters.agrupar_por.iter().any(|x| x.eq_ignore_ascii_case(d));
        let u_mod = has_d("Módulo") || has_d("Modulo");
        let u_tur = has_d("Turno");
        let u_var = has_d("Variedad");
        if !(u_mod && u_tur && u_var) {
            let mut gmap: HashMap<String, ComparativoAuditRow> = HashMap::new();
            for row in auditoria {
                let m = if u_mod { row.modulo.clone() } else { "—".to_string() };
                let t = if u_tur { row.turno.clone() } else { "—".to_string() };
                let v = if u_var { row.variedad.clone() } else { "—".to_string() };
                let mut lbl_parts = Vec::new();
                if u_mod { lbl_parts.push(format!("M{}", m)); }
                if u_tur { lbl_parts.push(format!("T{}", t)); }
                if u_var { lbl_parts.push(format!("({})", v)); }
                let lbl = if lbl_parts.is_empty() { "Consolidado".to_string() } else { lbl_parts.join(" ") };
                let gk = format!("{}|{}", lbl, row.pasada);
                let e = gmap.entry(gk).or_insert_with(|| ComparativoAuditRow {
                    turno_label: lbl,
                    sector: row.sector.clone(),
                    modulo: m,
                    turno: t,
                    variedad: v,
                    tipo: row.tipo.clone(),
                    breeder: row.breeder.clone(),
                    pasada: row.pasada.clone(),
                    area_ha: 0.0,
                    ha_campo: 0.0,
                    ha_ajustada: 0.0,
                    pct_termino: None,
                    kg_proy_oficial: 0.0,
                    kg_ajustado: 0.0,
                    kg_real: 0.0,
                    diferencia_kg: 0.0,
                    pct_desvio: None,
                    rend_ajustado: None,
                    rend_real: None,
                    delta_rend: None,
                    motivo_ajuste: "Consolidado por dimensiones".to_string(),
                    escenarios_kg: HashMap::new(),
                });
                e.area_ha += row.area_ha;
                e.ha_campo += row.ha_campo;
                e.ha_ajustada += row.ha_ajustada;
                e.kg_proy_oficial += row.kg_proy_oficial;
                e.kg_ajustado += row.kg_ajustado;
                e.kg_real += row.kg_real;
                for (ek, ev) in row.escenarios_kg {
                    *e.escenarios_kg.entry(ek).or_insert(0.0) += ev;
                }
            }
            auditoria = gmap
                .into_values()
                .map(|mut r| {
                    r.area_ha = round2(r.area_ha);
                    r.ha_campo = round2(r.ha_campo);
                    r.ha_ajustada = round2(r.ha_ajustada);
                    r.kg_proy_oficial = round1(r.kg_proy_oficial);
                    r.kg_ajustado = round1(r.kg_ajustado);
                    r.kg_real = round1(r.kg_real);
                    r.diferencia_kg = round1(r.kg_real - r.kg_ajustado);
                    r.pct_desvio = if r.kg_ajustado > 0.0 {
                        Some(round1(r.diferencia_kg / r.kg_ajustado * 100.0))
                    } else {
                        None
                    };
                    r.pct_termino = if r.area_ha > 0.0 {
                        Some(round1((r.ha_campo / r.area_ha * 100.0).min(100.0)))
                    } else {
                        None
                    };
                    r.rend_ajustado = if r.ha_ajustada > 0.0 {
                        Some(round1(r.kg_ajustado / r.ha_ajustada))
                    } else if r.area_ha > 0.0 && r.kg_ajustado > 0.0 {
                        Some(round1(r.kg_ajustado / r.area_ha))
                    } else {
                        None
                    };
                    r.rend_real = if r.ha_campo > 0.0 {
                        Some(round1(r.kg_real / r.ha_campo))
                    } else {
                        None
                    };
                    r
                })
                .collect();
            auditoria.sort_by(|a, b| a.turno_label.cmp(&b.turno_label).then_with(|| a.pasada.cmp(&b.pasada)));
        }
    }

    ak.kg_proy_oficial = round1(ak.kg_proy_oficial);
    ak.kg_ajustado = round1(ak.kg_ajustado);
    ak.kg_real = round1(ak.kg_real);
    ak.diff_real_aj = round1(ak.kg_real - ak.kg_ajustado);
    ak.desvio_pct = if ak.kg_ajustado > 0.0 {
        round1(ak.diff_real_aj / ak.kg_ajustado * 100.0)
    } else {
        0.0
    };
    ak.precision_pct = (100.0 - ak.desvio_pct.abs()).clamp(0.0, 100.0);
    ak.num_filas = auditoria.len();

    let escenarios: Vec<EscenarioMetaDto> = state
        .escenarios
        .iter()
        .map(|e| EscenarioMetaDto {
            id_escenario: e.id_escenario.clone(),
            nombre: e.nombre.clone(),
            descripcion: e.descripcion.clone(),
            campana: e.campana.clone(),
            semana: e.semana,
            dia_desde: e.dia_desde.clone(),
            dia_hasta: e.dia_hasta.clone(),
            total_kg_ajustados: e.total_kg_ajustados,
            total_kg_real_prev: e.total_kg_real_prev,
            cosecha_ajustada_tot: e.cosecha_ajustada_tot,
            num_turnos: e.num_turnos,
            fecha_creacion: e.fecha_creacion.clone(),
            fecha_modificacion: e.fecha_modificacion.clone(),
        })
        .collect();

    ComparativoViewResponse {
        serie_semanal,
        escenarios,
        por_modulo_s_vs_s1,
        auditoria,
        audit_kpis: ak,
    }
}

/// CalibraciÃ³n automÃ¡tica de dÃ­as de maduraciÃ³n por turno (Pearson 35..120 dÃ­as, app.R lÃ­neas 1281-1438)
pub fn calibrar_maduracion_auto(bundle: &BundleRoot, state: &mut UserState, camp: &str) -> (usize, f64) {
    let mut cos_turno: HashMap<KeyMTV, HashMap<i32, f64>> = HashMap::new();
    for c in &bundle.cosecha {
        if c.campana != camp || c.es_testblock || c.kg_total <= 0.0 {
            continue;
        }
        let m = normalizar_modulo_acp(&c.modulo, &c.turno, camp);
        let t = turno_base_str(&c.turno);
        let v = limpiar_variedad(&c.variedad);
        *cos_turno.entry((m, t, v)).or_default().entry(c.semana).or_insert(0.0) += c.kg_total;
    }

    let mut flor_turno: HashMap<KeyMTV, HashMap<i32, f64>> = HashMap::new();
    for r in &bundle.conteo_floral {
        if r.campana != camp || r.carga_floral <= 0.0 {
            continue;
        }
        let m = normalizar_modulo_acp(&r.modulo, &r.turno, camp);
        let t = turno_base_str(&r.turno);
        let v = limpiar_variedad(&r.variedad);
        flor_turno.entry((m, t, v)).or_default().insert(r.semana, r.carga_floral);
    }

    let now_str = Local::now().format("%Y-%m-%d").to_string();
    let mut calibrados = Vec::new();
    let mut sum_corr = 0.0;

    for (k, c_map) in &cos_turno {
        let f_map = match flor_turno.get(k) {
            Some(m) if m.len() >= 4 => m,
            _ => continue,
        };
        if c_map.len() < 4 {
            continue;
        }
        let mut best_days = 63.0;
        let mut best_r = -2.0;

        for lag_sem in 5..=17 {
            let mut xs = Vec::new();
            let mut ys = Vec::new();
            for (&s_cos, &kg) in c_map {
                let s_fl = s_cos - lag_sem;
                if let Some(&cf) = f_map.get(&s_fl) {
                    xs.push(cf);
                    ys.push(kg);
                }
            }
            if xs.len() < 4 {
                continue;
            }
            let n = xs.len() as f64;
            let mx = xs.iter().sum::<f64>() / n;
            let my = ys.iter().sum::<f64>() / n;
            let mut num = 0.0;
            let mut dx = 0.0;
            let mut dy = 0.0;
            for i in 0..xs.len() {
                let a = xs[i] - mx;
                let b = ys[i] - my;
                num += a * b;
                dx += a * a;
                dy += b * b;
            }
            if dx > 0.0 && dy > 0.0 {
                let r = num / (dx.sqrt() * dy.sqrt());
                if r > best_r {
                    best_r = r;
                    best_days = (lag_sem * 7) as f64;
                }
            }
        }
        if best_r > 0.0 {
            sum_corr += best_r;
            calibrados.push(crate::models::MaduracionTurno {
                modulo: k.0.clone(),
                turno: k.1.clone(),
                variedad: k.2.clone(),
                dias_maduracion: best_days,
                correlacion: (best_r * 1000.0).round() / 1000.0,
                fecha_calibracion: now_str.clone(),
            });
        }
    }

    let n = calibrados.len();
    let avg_r = if n > 0 { (sum_corr / n as f64 * 1000.0).round() / 1000.0 } else { 0.0 };
    if n > 0 {
        state.maduracion_turno = calibrados;
    }
    (n, avg_r)
}

/// Actualiza frecuencias manuales MÃ³dulo Ã— Variedad en base al histÃ³rico de las Ãºltimas 2 semanas
pub fn actualizar_frecuencias_historico(bundle: &BundleRoot, state: &mut UserState, camp: &str, sem: i32) -> usize {
    let f2 = compute_frecuencias_2semanas(bundle, camp, sem);
    let mut by_mv: HashMap<(String, String), Vec<f64>> = HashMap::new();
    for ((m, _t, v), (_std, f_s1)) in f2 {
        by_mv.entry((m, v)).or_default().push(f_s1);
    }
    let mut out = Vec::new();
    for ((m, v), mut vals) in by_mv {
        vals.sort_by(|a, b| a.partial_cmp(b).unwrap_or(std::cmp::Ordering::Equal));
        let med = vals[vals.len() / 2].round().clamp(1.0, 15.0);
        out.push(crate::models::FrecuenciaMV {
            modulo: m,
            variedad: v,
            frecuencia_dias: med,
        });
    }
    out.sort_by(|a, b| {
        let ma = modulo_base_str(&a.modulo).parse::<i32>().unwrap_or(99);
        let mb = modulo_base_str(&b.modulo).parse::<i32>().unwrap_or(99);
        ma.cmp(&mb).then_with(|| a.variedad.cmp(&b.variedad))
    });
    let n = out.len();
    if n > 0 {
        state.frecuencias_mv = out;
    }
    n
}

#[allow(dead_code)]
fn _unused_kmz_helper(m: &str, t: &str, v: &str) -> String {
    build_codigo_kmz(m, t, v)
}
