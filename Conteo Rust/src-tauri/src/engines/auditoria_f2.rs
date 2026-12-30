use chrono::Datelike;
use serde::Serialize;
use std::collections::{HashMap, HashSet};

use crate::models::{CensoPlantaRango, ConteoBdRow, KpiCard, ProgramacionRow};
use crate::norm::{generar_clave_conteo_bd, normalizar_variedad_clave, now_lima, quantile_type7};

#[derive(Debug, Clone, Serialize)]
pub struct ErrorDigitacionRow {
    pub row_id: usize,
    pub semana: String,
    pub fecha: String,
    pub dni: String,
    pub nombres: String,
    pub modulo: String,
    pub turno: i32,
    pub valvula: i32,
    pub variedad: String,
    pub punto: i32,
    pub labor: String,
    pub muestra: f64,
    pub total_organos: f64,
    pub org_por_planta: f64,
    pub categoria: String,
    pub tipo_error: String,
    pub detalle: String,
    pub severidad: String,
    pub observacion: String,
}

#[derive(Debug, Clone, Serialize)]
pub struct MalaEvaluacionRow {
    pub semana: String,
    pub semana_num: i32,
    pub fecha: String,
    pub modulo: String,
    pub turno: i32,
    pub valvula: i32,
    pub variedad: String,
    pub labor: String,
    pub dni: String,
    pub nombres: String,
    pub puntos: usize,
    pub detalle_puntos: String,
    pub prom_actual: f64,
    pub prom_anterior: f64,
    pub prom_hist_4sem: f64,
    pub sem_anterior: i32,
    pub var_pct: f64,
    pub var_dir_pct: Option<f64>,
    pub peer_med_pct: f64,
    pub exceso_pct: f64,
    pub direccion: String,
    pub severidad: String,
    pub detalle: String,
    pub row_ids: Vec<usize>,
}

#[derive(Debug, Clone, Serialize)]
pub struct DuplicidadRow {
    pub row_id: usize,
    pub semana: String,
    pub fecha: String,
    pub modulo: String,
    pub turno: i32,
    pub valvula: i32,
    pub punto: i32,
    pub variedad: String,
    pub labor: String,
    pub dni: String,
    pub nombres: String,
    pub total_organos: f64,
    pub repeticiones: usize,
    pub dictamen: String,
    pub accion_requerida: String,
    pub severidad: String,
}

#[derive(Debug, Clone, Serialize)]
pub struct UmbralEmpiricoRow {
    pub estadio: String,
    pub n_ref: usize,
    pub cv_p50: f64,
    pub cv_p85: f64,
    pub cv_p90: f64,
    pub cv_p95: f64,
    pub sd_p50: f64,
    pub sd_p85: f64,
    pub sd_p90: f64,
    pub sd_p95: f64,
}

#[derive(Debug, Clone, Serialize)]
pub struct PlantasTotalesRow {
    pub row_id: usize,
    pub semana: String,
    pub fecha: String,
    pub dni: String,
    pub nombres: String,
    pub modulo: String,
    pub turno: i32,
    pub valvula: i32,
    pub variedad: String,
    pub punto: i32,
    pub labor: String,
    pub plantas_productivas: f64,
    pub plantas_no_productivas: f64,
    pub suma_plantas: f64,
    pub min_censo: f64,
    pub max_censo: f64,
    pub n_lineas: usize,
    pub desviacion: f64,
    pub tipo_alerta: String,
    pub severidad: String,
    pub detalle: String,
    pub observacion: String,
}

#[derive(Debug, Clone, Serialize)]
pub struct ConcurrenciaRow {
    pub semana: String,
    pub fecha: String,
    pub dni: String,
    pub nombres: String,
    pub modulo: String,
    pub labor: String,
    pub estadio: String,
    pub valor_repetido: f64,
    pub n_valvulas: usize,
    pub n_puntos: usize,
    pub valvulas_detalle: String,
    pub severidad: String,
    pub detalle: String,
    pub first_modulo: String,
    pub first_turno: i32,
    pub first_valvula: i32,
    pub first_row_id: usize,
    pub row_ids: Vec<usize>,
}

#[derive(Debug, Clone, Serialize)]
pub struct CosechableNoProgRow {
    pub row_id: usize,
    pub semana: String,
    pub dia: String,
    pub fecha: String,
    pub dni: String,
    pub nombres: String,
    pub modulo: String,
    pub turno: i32,
    pub valvula: i32,
    pub variedad: String,
    pub punto: i32,
    pub labor: String,
    pub bayas_cosechables: f64,
    pub severidad: String,
    pub detalle: String,
    pub observacion: String,
}

#[derive(Debug, Clone, Serialize)]
pub struct AuditoriaF2Payload {
    pub labor: String,
    pub kpis: Vec<KpiCard>,
    pub digitacion: Vec<ErrorDigitacionRow>,
    pub mala_eval: Vec<MalaEvaluacionRow>,
    pub duplicidad: Vec<DuplicidadRow>,
    pub plantas_totales: Vec<PlantasTotalesRow>,
    pub concurrencia: Vec<ConcurrenciaRow>,
    pub cosechables_no_prog: Vec<CosechableNoProgRow>,
    pub cosechables_config_count: usize,
    pub umbrales_dispersion: Vec<UmbralEmpiricoRow>,
}

#[derive(Debug, Clone, Serialize, Default)]
pub struct TendenciaPunto {
    pub semana: i32,
    pub label: String,
    pub org_por_planta: f64,
    pub total_organos: f64,
    pub muestra: f64,
    pub puntos: usize,
    pub botones: f64,
    pub flores: f64,
    pub yemas: f64,
    pub bayas_peq: f64,
    pub bayas_verdes: f64,
    pub fase_1: f64,
    pub fase_2: f64,
    pub bayas_cremas: f64,
    pub bayas_maduras: f64,
    pub bayas_cosechables: f64,
    pub plantas_prod: f64,
    pub plantas_noprod: f64,
}

#[derive(Debug, Clone, Serialize, Default)]
pub struct TendenciaPuntoPorPto {
    pub semana: i32,
    pub label: String,
    pub punto: i32,
    pub org_por_planta: f64,
    pub botones: f64,
    pub flores: f64,
    pub yemas: f64,
    pub bayas_peq: f64,
    pub bayas_verdes: f64,
    pub fase_1: f64,
    pub fase_2: f64,
    pub bayas_cremas: f64,
    pub bayas_maduras: f64,
    pub bayas_cosechables: f64,
    pub plantas_prod: f64,
    pub plantas_noprod: f64,
}

#[derive(Debug, Clone, Serialize)]
pub struct ModalTendenciaPayload {
    pub modulo: String,
    pub turno: i32,
    pub valvula: i32,
    pub variedad: String,
    pub labor: String,
    pub serie_semanal: Vec<TendenciaPunto>,
    pub serie_por_punto: Vec<TendenciaPuntoPorPto>,
    pub filas_actuales: Vec<ConteoBdRow>,
}

/// Total órganos según fórmula oficial ACP:
/// - Flores: Botones Florales + Flores
/// - Fases: Botones + Flores + Bayas Peq + Bayas Grandes + Fase 1 + Fase 2 + Cremas + Maduras
pub fn calcular_total_organos_acp(r: &ConteoBdRow, es_flores: bool) -> f64 {
    if es_flores {
        r.botones_florales.unwrap_or(0.0) + r.flores.unwrap_or(0.0)
    } else {
        r.botones_florales.unwrap_or(0.0)
            + r.flores.unwrap_or(0.0)
            + r.bayas_pequenas.unwrap_or(0.0)
            + r.bayas_grandes_verdes.unwrap_or(0.0)
            + r.fase_1.unwrap_or(0.0)
            + r.fase_2.unwrap_or(0.0)
            + r.bayas_cremas.unwrap_or(0.0)
            + r.bayas_maduras.unwrap_or(0.0)
    }
}

pub fn extraer_muestra_acp(r: &ConteoBdRow, es_flores: bool) -> f64 {
    if let Some(m) = r.muestra {
        if m > 0.0 {
            return m;
        }
    }
    let alt = if es_flores { &r.mflores } else { &r.mfases };
    if let Some(ref s) = alt {
        if let Ok(v) = s.trim().parse::<f64>() {
            if v > 0.0 {
                return v;
            }
        }
    }
    r.total_plantas.filter(|&v| v > 0.0).unwrap_or(1.0)
}

fn estadio_valores(r: &ConteoBdRow, es_flores: bool) -> Vec<(&'static str, f64)> {
    if es_flores {
        vec![
            ("Botones Florales", r.botones_florales.unwrap_or(0.0)),
            ("Flores", r.flores.unwrap_or(0.0)),
            ("Yemas Hinchadas", r.yemas_hinchadas.unwrap_or(0.0)),
        ]
    } else {
        vec![
            ("Bayas Pequeñas", r.bayas_pequenas.unwrap_or(0.0)),
            ("Bayas Grandes Verdes", r.bayas_grandes_verdes.unwrap_or(0.0)),
            ("Fase 1", r.fase_1.unwrap_or(0.0)),
            ("Fase 2", r.fase_2.unwrap_or(0.0)),
            ("Bayas Cremas", r.bayas_cremas.unwrap_or(0.0)),
            ("Bayas Maduras", r.bayas_maduras.unwrap_or(0.0)),
            ("Bayas Cosechables", r.bayas_cosechables.unwrap_or(0.0)),
        ]
    }
}

fn mean_sd(vals: &[f64]) -> (f64, f64) {
    let n = vals.len() as f64;
    if n < 2.0 {
        return (vals.first().copied().unwrap_or(0.0), 0.0);
    }
    let mean = vals.iter().sum::<f64>() / n;
    let var = vals.iter().map(|v| (v - mean).powi(2)).sum::<f64>() / (n - 1.0);
    (mean, var.sqrt())
}

fn median_slice(vals: &[f64]) -> f64 {
    let mut v: Vec<f64> = vals.iter().copied().filter(|x| x.is_finite()).collect();
    if v.is_empty() {
        return 0.0;
    }
    v.sort_by(|a, b| a.partial_cmp(b).unwrap_or(std::cmp::Ordering::Equal));
    quantile_type7(&v, 0.50).unwrap_or(0.0)
}

fn r1(x: f64) -> f64 {
    (x * 10.0).round() / 10.0
}

#[derive(Debug, Clone)]
struct LimitesDisp {
    cv_p85: f64,
    cv_p90: f64,
    cv_p95: f64,
    sd_p85: f64,
    sd_p90: f64,
    sd_p95: f64,
}

/// Calcula baseline empírico de dispersión 2026 estratificado por (estadio, mues_grp) con n_ref >= 20
/// y respaldo global por estadio (paridad 1:1 con `calcular_baseline_dispersion_2026` en Conteo R).
fn calcular_baseline_dispersion_estratificado(
    df_hist: &[ConteoBdRow],
    es_flores: bool,
) -> (HashMap<(String, i32), LimitesDisp>, HashMap<String, UmbralEmpiricoRow>) {
    let min_media = if es_flores { 1.0 } else { 2.0 };
    type GrpKey = (i32, i32, String, i32, i32, String, &'static str, i32);
    let mut groups: HashMap<GrpKey, Vec<f64>> = HashMap::new();
    let mut seen_ptos: HashSet<(i32, i32, String, i32, i32, String, i32)> = HashSet::new();

    let anio_fallback = now_lima().date().year();
    for r in df_hist {
        if r.es_flores() != es_flores {
            continue;
        }
        let Some(sem) = r.semana_num() else { continue };
        let anio = r.anio.unwrap_or(anio_fallback);
        let mod_s = r.modulo_norm();
        let (Some(tur), Some(val), Some(pto)) = (r.turno, r.valvula, r.punto) else {
            continue;
        };
        let var_k = normalizar_variedad_clave(r.variedad.as_deref().unwrap_or(""));
        if pto < 1 || !seen_ptos.insert((anio, sem, mod_s.clone(), tur, val, var_k.clone(), pto)) {
            continue;
        }
        let mues = extraer_muestra_acp(r, es_flores).max(1.0);
        let mues_grp = mues.round() as i32;
        for (est, v) in estadio_valores(r, es_flores) {
            groups
                .entry((anio, sem, mod_s.clone(), tur, val, var_k.clone(), est, mues_grp))
                .or_default()
                .push(v / mues);
        }
    }

    let mut by_est_mues: HashMap<(&'static str, i32), (Vec<f64>, Vec<f64>)> = HashMap::new();
    let mut by_est: HashMap<&'static str, (Vec<f64>, Vec<f64>)> = HashMap::new();
    for ((_, _, _, _, _, _, est, mues_grp), vals) in groups {
        if vals.len() < 2 {
            continue;
        }
        let (media, sd) = mean_sd(&vals);
        if media.is_finite() && sd.is_finite() && media >= min_media {
            let cv = 100.0 * sd / media;
            let em = by_est_mues.entry((est, mues_grp)).or_default();
            em.0.push(cv);
            em.1.push(sd);
            let eg = by_est.entry(est).or_default();
            eg.0.push(cv);
            eg.1.push(sd);
        }
    }

    let mut ref_est_mues: HashMap<(String, i32), LimitesDisp> = HashMap::new();
    for ((est, mgrp), (mut cvs, mut sds)) in by_est_mues {
        if cvs.len() < 20 {
            continue;
        }
        cvs.sort_by(|a, b| a.partial_cmp(b).unwrap_or(std::cmp::Ordering::Equal));
        sds.sort_by(|a, b| a.partial_cmp(b).unwrap_or(std::cmp::Ordering::Equal));
        ref_est_mues.insert(
            (est.to_string(), mgrp),
            LimitesDisp {
                cv_p85: quantile_type7(&cvs, 0.85).unwrap_or(0.0),
                cv_p90: quantile_type7(&cvs, 0.90).unwrap_or(0.0),
                cv_p95: quantile_type7(&cvs, 0.95).unwrap_or(0.0),
                sd_p85: quantile_type7(&sds, 0.85).unwrap_or(0.0),
                sd_p90: quantile_type7(&sds, 0.90).unwrap_or(0.0),
                sd_p95: quantile_type7(&sds, 0.95).unwrap_or(0.0),
            },
        );
    }

    let mut ref_est = HashMap::new();
    for (est, (mut cvs, mut sds)) in by_est {
        if cvs.len() < 10 {
            continue;
        }
        cvs.sort_by(|a, b| a.partial_cmp(b).unwrap_or(std::cmp::Ordering::Equal));
        sds.sort_by(|a, b| a.partial_cmp(b).unwrap_or(std::cmp::Ordering::Equal));
        ref_est.insert(
            est.to_string(),
            UmbralEmpiricoRow {
                estadio: est.to_string(),
                n_ref: cvs.len(),
                cv_p50: r1(quantile_type7(&cvs, 0.50).unwrap_or(0.0)),
                cv_p85: r1(quantile_type7(&cvs, 0.85).unwrap_or(0.0)),
                cv_p90: r1(quantile_type7(&cvs, 0.90).unwrap_or(0.0)),
                cv_p95: r1(quantile_type7(&cvs, 0.95).unwrap_or(0.0)),
                sd_p50: r1(quantile_type7(&sds, 0.50).unwrap_or(0.0)),
                sd_p85: r1(quantile_type7(&sds, 0.85).unwrap_or(0.0)),
                sd_p90: r1(quantile_type7(&sds, 0.90).unwrap_or(0.0)),
                sd_p95: r1(quantile_type7(&sds, 0.95).unwrap_or(0.0)),
            },
        );
    }

    // Baseline empírico adicional a nivel de MISMA VÁLVULA para Plantas Productivas y Plantas No Productivas (solo Fases)
    if !es_flores {
        type PlValvGrpKey = (i32, i32, String, i32, i32, String, &'static str);
        let mut pl_groups: HashMap<PlValvGrpKey, Vec<f64>> = HashMap::new();
        let mut seen_pl_ptos: HashSet<(i32, i32, String, i32, i32, String, i32)> = HashSet::new();
        for r in df_hist {
            if r.es_flores() {
                continue;
            }
            let Some(sem) = r.semana_num() else { continue };
            let anio = r.anio.unwrap_or(anio_fallback);
            let mod_s = r.modulo_norm();
            let (Some(tur), Some(val), Some(pto)) = (r.turno, r.valvula, r.punto) else {
                continue;
            };
            let var_k = normalizar_variedad_clave(r.variedad.as_deref().unwrap_or(""));
            if pto < 1 || !seen_pl_ptos.insert((anio, sem, mod_s.clone(), tur, val, var_k.clone(), pto)) {
                continue;
            }
            let pp = r.plantas_productivas.unwrap_or(0.0);
            let pnp = r.plantas_no_productivas.unwrap_or(0.0);
            pl_groups
                .entry((anio, sem, mod_s.clone(), tur, val, var_k.clone(), "Plantas Productivas"))
                .or_default()
                .push(pp);
            pl_groups
                .entry((anio, sem, mod_s, tur, val, var_k, "Plantas No Productivas"))
                .or_default()
                .push(pnp);
        }
        let mut by_pl_est: HashMap<&'static str, (Vec<f64>, Vec<f64>)> = HashMap::new();
        for ((_, _, _, _, _, _, est), vals) in pl_groups {
            if vals.len() < 2 {
                continue;
            }
            let (media, sd) = mean_sd(&vals);
            if media.is_finite() && sd.is_finite() && media >= 5.0 {
                let cv = 100.0 * sd / media;
                let e = by_pl_est.entry(est).or_default();
                e.0.push(cv);
                e.1.push(sd);
            }
        }
        for (est, (mut cvs, mut sds)) in by_pl_est {
            if cvs.len() < 10 {
                continue;
            }
            cvs.sort_by(|a, b| a.partial_cmp(b).unwrap_or(std::cmp::Ordering::Equal));
            sds.sort_by(|a, b| a.partial_cmp(b).unwrap_or(std::cmp::Ordering::Equal));
            ref_est.insert(
                est.to_string(),
                UmbralEmpiricoRow {
                    estadio: est.to_string(),
                    n_ref: cvs.len(),
                    cv_p50: r1(quantile_type7(&cvs, 0.50).unwrap_or(0.0)),
                    cv_p85: r1(quantile_type7(&cvs, 0.85).unwrap_or(0.0)),
                    cv_p90: r1(quantile_type7(&cvs, 0.90).unwrap_or(0.0)),
                    cv_p95: r1(quantile_type7(&cvs, 0.95).unwrap_or(0.0)),
                    sd_p50: r1(quantile_type7(&sds, 0.50).unwrap_or(0.0)),
                    sd_p85: r1(quantile_type7(&sds, 0.85).unwrap_or(0.0)),
                    sd_p90: r1(quantile_type7(&sds, 0.90).unwrap_or(0.0)),
                    sd_p95: r1(quantile_type7(&sds, 0.95).unwrap_or(0.0)),
                },
            );
        }
    }

    (ref_est_mues, ref_est)
}

/// Calcula baseline empírico de dispersión 2026 (CV y SD P50/P85/P90/P95 por estadio).
pub fn calcular_baseline_dispersion_2026(
    df_hist: &[ConteoBdRow],
    es_flores: bool,
) -> HashMap<String, UmbralEmpiricoRow> {
    calcular_baseline_dispersion_estratificado(df_hist, es_flores).1
}

/// 1. Errores de Digitación (paridad 1:1 con `identificar_errores_digitacion` en `programaciones_engine.R:2803`).
pub fn identificar_errores_digitacion(
    datos: &[ConteoBdRow],
    df_hist: &[ConteoBdRow],
    es_flores: bool,
    baseline: &HashMap<String, UmbralEmpiricoRow>,
) -> Vec<ErrorDigitacionRow> {
    let sub: Vec<&ConteoBdRow> = datos
        .iter()
        .filter(|r| {
            if r.es_flores() != es_flores {
                return false;
            }
            if let Some(ref obs) = r.observacion {
                let lo = obs.to_lowercase();
                if lo.contains("validado correcto (digitaci") || lo.trim() == "validado correcto" {
                    return false;
                }
            }
            true
        })
        .collect();

    if sub.is_empty() {
        return Vec::new();
    }

    let anio_fallback = now_lima().date().year();
    let df_ref = if !df_hist.is_empty() { df_hist } else { datos };
    let (ref_est_mues, ref_est_calc) = calcular_baseline_dispersion_estratificado(df_ref, es_flores);
    let ref_est = if !ref_est_calc.is_empty() {
        &ref_est_calc
    } else {
        baseline
    };

    // Pool de puntos del lote actual + puntos pares de la misma semana en histórico (deduplicado con prioridad lote actual)
    // Incluye variedad normalizada para soportar válvulas multi-variedad (ej. M12-T17-V59).
    type PtoKey = (i32, i32, String, i32, i32, String, i32);
    type ValvKey = (i32, i32, String, i32, i32, String);
    let mut sems_activas: HashSet<(i32, i32)> = HashSet::new();
    let mut seen_pool: HashSet<PtoKey> = HashSet::new();
    let mut pool_entries: Vec<(ValvKey, i32, i32, Vec<(&'static str, f64)>)> = Vec::new();

    for r in &sub {
        let Some(sem) = r.semana_num() else { continue };
        let anio = r.anio.unwrap_or(anio_fallback);
        sems_activas.insert((anio, sem));
        let (Some(tur), Some(val), Some(pto)) = (r.turno, r.valvula, r.punto) else {
            continue;
        };
        if pto < 1 {
            continue;
        }
        let mod_s = r.modulo_norm();
        let var_k = normalizar_variedad_clave(r.variedad.as_deref().unwrap_or(""));
        if seen_pool.insert((anio, sem, mod_s.clone(), tur, val, var_k.clone(), pto)) {
            let mues = extraer_muestra_acp(r, es_flores).max(1.0);
            let mues_grp = mues.round() as i32;
            let ests: Vec<(&'static str, f64)> = estadio_valores(r, es_flores)
                .into_iter()
                .map(|(e, v)| (e, v / mues))
                .collect();
            pool_entries.push(((anio, sem, mod_s, tur, val, var_k), pto, mues_grp, ests));
        }
    }
    for r in df_hist {
        if r.es_flores() != es_flores {
            continue;
        }
        let Some(sem) = r.semana_num() else { continue };
        let anio = r.anio.unwrap_or(anio_fallback);
        if !sems_activas.contains(&(anio, sem)) {
            continue;
        }
        let (Some(tur), Some(val), Some(pto)) = (r.turno, r.valvula, r.punto) else {
            continue;
        };
        if pto < 1 {
            continue;
        }
        let mod_s = r.modulo_norm();
        let var_k = normalizar_variedad_clave(r.variedad.as_deref().unwrap_or(""));
        if seen_pool.insert((anio, sem, mod_s.clone(), tur, val, var_k.clone(), pto)) {
            let mues = extraer_muestra_acp(r, es_flores).max(1.0);
            let mues_grp = mues.round() as i32;
            let ests: Vec<(&'static str, f64)> = estadio_valores(r, es_flores)
                .into_iter()
                .map(|(e, v)| (e, v / mues))
                .collect();
            pool_entries.push(((anio, sem, mod_s, tur, val, var_k), pto, mues_grp, ests));
        }
    }

    // Agrupar por (Año, Semana, Módulo, Turno, Válvula, Estadio)
    let mut valv_est: HashMap<(ValvKey, &'static str), Vec<(i32, i32, f64)>> = HashMap::new();
    for (vk, pto, mgrp, ests) in pool_entries {
        for (est, val_pl) in ests {
            valv_est.entry((vk.clone(), est)).or_default().push((pto, mgrp, val_pl));
        }
    }

    let min_media_eval = if es_flores { 1.5 } else { 2.5 };
    let min_rango_eval = if es_flores { 2.0 } else { 4.0 };

    // Alertas por (ValvKey, Punto) — aislando el punto atípico cuando n >= 3 (ratio >= 1.6)
    let mut alertas_pto: HashMap<(ValvKey, i32), Vec<(u8, String)>> = HashMap::new();

    for ((vk, est), mut pts) in valv_est {
        if pts.len() < 2 {
            continue;
        }
        pts.sort_by_key(|x| x.0);
        let vals: Vec<f64> = pts.iter().map(|x| x.2).collect();
        let (media, sd) = mean_sd(&vals);
        if !media.is_finite() || !sd.is_finite() || media < min_media_eval {
            continue;
        }
        let min_v = vals.iter().copied().fold(f64::INFINITY, f64::min);
        let max_v = vals.iter().copied().fold(f64::NEG_INFINITY, f64::max);
        let rango = max_v - min_v;
        if rango < min_rango_eval {
            continue;
        }
        let cv = if media > 0.0 { 100.0 * sd / media } else { 0.0 };

        let mgrps: Vec<f64> = pts.iter().map(|x| x.1 as f64).collect();
        let mgrp_med = median_slice(&mgrps).round() as i32;

        let lim = if let Some(lm) = ref_est_mues.get(&(est.to_string(), mgrp_med)) {
            lm.clone()
        } else if let Some(lg) = ref_est.get(est) {
            LimitesDisp {
                cv_p85: lg.cv_p85,
                cv_p90: lg.cv_p90,
                cv_p95: lg.cv_p95,
                sd_p85: lg.sd_p85,
                sd_p90: lg.sd_p90,
                sd_p95: lg.sd_p95,
            }
        } else {
            continue;
        };

        let mut es_regla_cv_extremo = false;
        let sev_rank: u8 = if cv > lim.cv_p95 && sd > lim.sd_p95 {
            3
        } else if cv > lim.cv_p90 && sd > lim.sd_p90 {
            2
        } else if cv > lim.cv_p85 && sd > lim.sd_p85 {
            1
        } else if cv > lim.cv_p95 && (min_v == 0.0 || (cv >= 75.0 && rango >= min_rango_eval * 1.5)) {
            // Dispersión relativa extrema o punto en 0 (ej. P1: 0 vs P2: 46, P3: 58) en semanas de volumen moderado
            // donde la SD absoluta queda por debajo de SD P85 de pico de campaña.
            es_regla_cv_extremo = true;
            1
        } else {
            0
        };
        if sev_rank == 0 {
            continue;
        }

        // Aislamiento de punto atípico si n >= 3 (paridad exacta programaciones_engine.R:2994-3001)
        let n_i = pts.len();
        let mut ptos_flag: Vec<i32> = pts.iter().map(|x| x.0).collect();
        let mut tag_atip = String::new();
        if n_i >= 3 {
            let zero_idxs: Vec<usize> = (0..n_i).filter(|&j| vals[j] == 0.0).collect();
            if zero_idxs.len() == 1 {
                let culprit_pto = pts[zero_idxs[0]].0;
                ptos_flag = vec![culprit_pto];
                tag_atip = format!(" · Atípico: P{}", culprit_pto);
            } else {
                let mut dists: Vec<(usize, f64)> = (0..n_i)
                    .map(|j| {
                        let others: Vec<f64> = vals
                            .iter()
                            .enumerate()
                            .filter(|&(idx, _)| idx != j)
                            .map(|(_, &v)| v)
                            .collect();
                        (j, (vals[j] - median_slice(&others)).abs())
                    })
                    .collect();
                dists.sort_by(|a, b| b.1.partial_cmp(&a.1).unwrap_or(std::cmp::Ordering::Equal));
                if dists.len() >= 2
                    && dists[0].1 > 0.0
                    && (dists[1].1 == 0.0 || (dists[0].1 / dists[1].1) >= 1.6)
                {
                    let culprit_pto = pts[dists[0].0].0;
                    ptos_flag = vec![culprit_pto];
                    tag_atip = format!(" · Atípico: P{}", culprit_pto);
                }
            }
        }

        let _ = (es_regla_cv_extremo, lim, cv, sd, rango);
        let det_ptos = pts
            .iter()
            .map(|(p, _, v)| format!("P{}: {:.1}", p, v))
            .collect::<Vec<_>>()
            .join(" | ");
        let accion_pto = if tag_atip.is_empty() {
            "Verificar conteo".to_string()
        } else {
            tag_atip.replace(" · Atípico: ", "Revisar ")
        };
        let msg_est = format!("{} ({} /pl.) · {}", est, det_ptos, accion_pto);

        for p_f in ptos_flag {
            alertas_pto
                .entry((vk.clone(), p_f))
                .or_default()
                .push((sev_rank, msg_est.clone()));
        }
    }

    let mut out = Vec::new();
    for r in sub {
        // A. Dato vacío (mismas columnas obligatorias que Conteo R)
        let mut col_vacia: Option<&'static str> = None;
        if r.fecha.as_deref().unwrap_or("").trim().is_empty() {
            col_vacia = Some("Fecha");
        } else if r.dni.as_deref().unwrap_or("").trim().is_empty() {
            col_vacia = Some("DNI");
        } else if r.nombres.as_deref().unwrap_or("").trim().is_empty() {
            col_vacia = Some("Nombres");
        } else if r.modulo_norm().is_empty() {
            col_vacia = Some("Modulo");
        } else if r.turno.is_none() {
            col_vacia = Some("Turno");
        } else if r.valvula.is_none() {
            col_vacia = Some("Valvula");
        } else if r.variedad.as_deref().unwrap_or("").trim().is_empty() {
            col_vacia = Some("VARIEDAD");
        } else if r.punto.is_none() {
            col_vacia = Some("Punto");
        } else if es_flores {
            if r.botones_florales.is_none() {
                col_vacia = Some("Botones Florales");
            } else if r.flores.is_none() {
                col_vacia = Some("Flores");
            }
        } else if r.bayas_pequenas.is_none() {
            col_vacia = Some("Bayas Pequeñas");
        } else if r.bayas_grandes_verdes.is_none() {
            col_vacia = Some("Bayas Grandes Verdes");
        } else if r.fase_1.is_none() {
            col_vacia = Some("Fase 1");
        } else if r.fase_2.is_none() {
            col_vacia = Some("Fase 2");
        } else if r.bayas_cremas.is_none() {
            col_vacia = Some("Bayas Cremas");
        } else if r.bayas_maduras.is_none() {
            col_vacia = Some("Bayas Maduras");
        }

        // B. DNI 8 dígitos + órganos + plantas
        let dni_digits: String = r
            .dni
            .as_deref()
            .unwrap_or("")
            .chars()
            .filter(|c| c.is_ascii_digit())
            .collect();
        let dni_inv = dni_digits.len() != 8;

        let tot = calcular_total_organos_acp(r, es_flores);
        let mues = extraer_muestra_acp(r, es_flores).max(1.0);
        let org_pl = r1(tot / mues);
        let org_cero = tot == 0.0;
        let outlier = if es_flores { org_pl > 150.0 } else { org_pl > 400.0 };
        let plant_cero = !es_flores && r.total_plantas.map(|tp| tp == 0.0).unwrap_or(false);

        // C. Dispersión entre muestras por punto
        let mut disp_rank: u8 = 0;
        let mut disp_msg = String::new();
        if let (Some(sem), Some(tur), Some(val), Some(pto)) =
            (r.semana_num(), r.turno, r.valvula, r.punto)
        {
            let var_k = normalizar_variedad_clave(r.variedad.as_deref().unwrap_or(""));
            let vk = (r.anio.unwrap_or(anio_fallback), sem, r.modulo_norm(), tur, val, var_k);
            if let Some(list) = alertas_pto.get(&(vk, pto)) {
                let mut sorted = list.clone();
                sorted.sort_by(|a, b| b.0.cmp(&a.0));
                disp_rank = sorted[0].0;
                let head2: Vec<String> = sorted.iter().take(2).map(|x| x.1.clone()).collect();
                let extra = if sorted.len() > 2 {
                    format!(" (+{} est.)", sorted.len() - 2)
                } else {
                    String::new()
                };
                disp_msg = format!("Mucha diferencia entre puntos en {}{}", head2.join(" ; "), extra);
            }
        }

        let vacio = col_vacia.is_some();
        let disp_any = disp_rank > 0;
        if !(vacio || dni_inv || outlier || plant_cero || org_cero || disp_any) {
            continue;
        }

        // Prioridad exacta de `Tipo de Inconsistencia`, `Categoría` y `Severidad` (programaciones_engine.R:3080-3102)
        let detalle = if let Some(cv) = col_vacia {
            format!("Dato vacío (columna '{}' sin valor obligatorio)", cv)
        } else if dni_inv {
            "DNI con longitud inválida (≠ 8 dígitos)".to_string()
        } else if outlier {
            format!("Valor atípico extremo (TOTAL ÓRGANOS = {:.1})", r1(tot))
        } else if plant_cero {
            "Total de plantas en 0 (Inconsistencia de planta)".to_string()
        } else if org_cero {
            "Sin órganos registrados (TOTAL ÓRGANOS = 0)".to_string()
        } else {
            disp_msg
        };

        let categoria = if vacio {
            "Dato Vacío"
        } else if disp_any {
            "Dispersión entre Muestras (Campaña 2026)"
        } else if dni_inv || plant_cero {
            "Digitación"
        } else {
            "Valor Atípico"
        };

        let severidad = if disp_rank == 3 || outlier || plant_cero {
            "Alta (Error)"
        } else if vacio || disp_rank == 2 {
            "Media"
        } else if disp_rank == 1 {
            "Observación"
        } else {
            "Baja"
        };

        out.push(ErrorDigitacionRow {
            row_id: r.row_id.unwrap_or(0),
            semana: r.semana.clone().unwrap_or_default(),
            fecha: r.fecha.clone().unwrap_or_default(),
            dni: r.dni.clone().unwrap_or_default(),
            nombres: r.nombres.clone().unwrap_or_default(),
            modulo: r.modulo_norm(),
            turno: r.turno.unwrap_or(0),
            valvula: r.valvula.unwrap_or(0),
            variedad: r.variedad.clone().unwrap_or_default(),
            punto: r.punto.unwrap_or(0),
            labor: r.labor_norm().to_string(),
            muestra: mues,
            total_organos: r1(tot),
            org_por_planta: org_pl,
            categoria: categoria.to_string(),
            tipo_error: categoria.to_string(),
            detalle,
            severidad: severidad.to_string(),
            observacion: r.observacion.clone().unwrap_or_default(),
        });
    }

    out.sort_by(|a, b| {
        let ord = |s: &str| match s {
            "Alta (Error)" => 0,
            "Media" => 1,
            "Observación" => 2,
            _ => 3,
        };
        ord(&a.severidad)
            .cmp(&ord(&b.severidad))
            .then_with(|| a.modulo.cmp(&b.modulo))
            .then_with(|| a.turno.cmp(&b.turno))
            .then_with(|| a.valvula.cmp(&b.valvula))
    });
    out
}

#[derive(Debug, Clone)]
struct LimitesMala {
    exc_p85: f64,
    exc_p90: f64,
    exc_p95: f64,
    dif_p85: f64,
    dif_p90: f64,
    dif_p95: f64,
}

/// 2. Mala Evaluación — paridad 1:1 con `calcular_baseline_mala_eval_2026` + `identificar_mala_evaluacion`
/// en `programaciones_engine.R:3115-3450` (percentiles direccionales P85/P90/P95 + doble candado exceso & dif_abs).
pub fn identificar_mala_evaluacion(
    datos: &[ConteoBdRow],
    df_hist: &[ConteoBdRow],
    es_flores: bool,
    umbral_pct: f64,
) -> Vec<MalaEvaluacionRow> {
    let min_diff_abs = if es_flores { 1.5 } else { 5.0 };
    let min_vol_ref = if es_flores { 2.0 } else { 5.0 };
    let anio_fallback = now_lima().date().year();

    // 1. Filtrar lote actual (excluyendo ya validados en Mala Evaluación)
    let sub_cur: Vec<&ConteoBdRow> = datos
        .iter()
        .filter(|r| {
            if r.es_flores() != es_flores {
                return false;
            }
            if let Some(ref obs) = r.observacion {
                let lo = obs.to_lowercase();
                if lo.contains("validado correcto (mala") || lo.trim() == "validado correcto" {
                    return false;
                }
            }
            true
        })
        .collect();
    if sub_cur.is_empty() {
        return Vec::new();
    }

    // 2. Combinar actual + histórico deduplicando mismo (Año, Semana, Modulo, Turno, Valvula, Variedad, Punto)
    type PtoKey = (i32, i32, String, i32, i32, String, i32);
    type SKey = (String, i32, i32, String, i32, i32);
    type VKey = (String, i32, i32, String);

    let mut seen_pts: HashSet<PtoKey> = HashSet::new();
    let mut hist_agg: HashMap<SKey, (f64, f64, String)> = HashMap::new();

    for r in sub_cur
        .iter()
        .copied()
        .chain(df_hist.iter().filter(|r| r.es_flores() == es_flores))
    {
        let Some(sem) = r.semana_num() else { continue };
        let anio = r.anio.unwrap_or(anio_fallback);
        let (Some(tur), Some(val)) = (r.turno, r.valvula) else { continue };
        let mod_s = r.modulo_norm();
        let pto = r.punto.unwrap_or(0);
        let var_k = normalizar_variedad_clave(r.variedad.as_deref().unwrap_or(""));
        if !seen_pts.insert((anio, sem, mod_s.clone(), tur, val, var_k.clone(), pto)) {
            continue;
        }
        let tot = calcular_total_organos_acp(r, es_flores);
        let mues = extraer_muestra_acp(r, es_flores).max(1.0);
        let var_u = r
            .variedad
            .as_deref()
            .unwrap_or("")
            .trim()
            .to_uppercase();
        let entry = hist_agg
            .entry((mod_s, tur, val, var_k, anio, sem))
            .or_insert_with(|| (0.0, 0.0, String::new()));
        entry.0 += tot;
        entry.1 += mues;
        if entry.2.is_empty() && !var_u.is_empty() {
            entry.2 = var_u;
        }
    }

    // Series semanales ordenadas por válvula + variedad
    let mut by_valv: HashMap<VKey, Vec<(i32, i32, f64, String)>> = HashMap::new();
    for ((m, t, v, vk, anio, sem), (s_org, s_mues, var)) in &hist_agg {
        let prom = if *s_mues > 0.0 {
            r1(s_org / s_mues)
        } else {
            0.0
        };
        by_valv
            .entry((m.clone(), *t, *v, vk.clone()))
            .or_default()
            .push((*anio, *sem, prom, var.clone()));
    }
    for vec in by_valv.values_mut() {
        vec.sort_by_key(|x| (x.0, x.1));
    }

    // 3. Baseline empírico inter-semanal (calcular_baseline_mala_eval_2026)
    struct TransRow {
        anio: i32,
        sem: i32,
        var: String,
        dif_abs: f64,
        var_sym: f64,
    }
    let mut trans: Vec<TransRow> = Vec::new();
    let mut peer_var_vals: HashMap<(i32, i32, String), Vec<f64>> = HashMap::new();
    let mut peer_sem_vals: HashMap<(i32, i32), Vec<f64>> = HashMap::new();

    for series in by_valv.values() {
        for w in series.windows(2) {
            let (_a_prev, _s_prev, p_prev, _) = &w[0];
            let (a_cur, s_cur, p_cur, var) = &w[1];
            let max_p = p_cur.max(*p_prev);
            if max_p < min_vol_ref {
                continue;
            }
            let dif_abs = (p_cur - p_prev).abs();
            let var_sym = 100.0 * (p_cur - p_prev) / max_p;
            if !var.is_empty() {
                peer_var_vals
                    .entry((*a_cur, *s_cur, var.clone()))
                    .or_default()
                    .push(var_sym);
            }
            peer_sem_vals.entry((*a_cur, *s_cur)).or_default().push(var_sym);
            trans.push(TransRow {
                anio: *a_cur,
                sem: *s_cur,
                var: var.clone(),
                dif_abs,
                var_sym,
            });
        }
    }

    let peer_var_med: HashMap<(i32, i32, String), f64> = peer_var_vals
        .into_iter()
        .filter(|(_, v)| v.len() >= 5)
        .map(|(k, v)| (k, median_slice(&v)))
        .collect();
    let peer_sem_med: HashMap<(i32, i32), f64> = peer_sem_vals
        .into_iter()
        .map(|(k, v)| (k, median_slice(&v)))
        .collect();

    let mut by_var_dir: HashMap<(String, &'static str), (Vec<f64>, Vec<f64>)> = HashMap::new();
    let mut by_dir: HashMap<&'static str, (Vec<f64>, Vec<f64>)> = HashMap::new();
    for tr in &trans {
        let peer_med = peer_var_med
            .get(&(tr.anio, tr.sem, tr.var.clone()))
            .or_else(|| peer_sem_med.get(&(tr.anio, tr.sem)))
            .copied()
            .unwrap_or(0.0);
        let exc = (tr.var_sym - peer_med).abs();
        let dir = if tr.var_sym < peer_med { "Caida" } else { "Subida" };
        if !tr.var.is_empty() {
            let e = by_var_dir.entry((tr.var.clone(), dir)).or_default();
            e.0.push(exc);
            e.1.push(tr.dif_abs);
        }
        let eg = by_dir.entry(dir).or_default();
        eg.0.push(exc);
        eg.1.push(tr.dif_abs);
    }

    let mk_lim = |mut excs: Vec<f64>, mut difs: Vec<f64>| -> LimitesMala {
        excs.sort_by(|a, b| a.partial_cmp(b).unwrap_or(std::cmp::Ordering::Equal));
        difs.sort_by(|a, b| a.partial_cmp(b).unwrap_or(std::cmp::Ordering::Equal));
        LimitesMala {
            exc_p85: quantile_type7(&excs, 0.85).unwrap_or(0.0),
            exc_p90: quantile_type7(&excs, 0.90).unwrap_or(0.0),
            exc_p95: quantile_type7(&excs, 0.95).unwrap_or(0.0),
            dif_p85: quantile_type7(&difs, 0.85).unwrap_or(0.0),
            dif_p90: quantile_type7(&difs, 0.90).unwrap_or(0.0),
            dif_p95: quantile_type7(&difs, 0.95).unwrap_or(0.0),
        }
    };

    let ref_var_dir: HashMap<(String, &'static str), LimitesMala> = by_var_dir
        .into_iter()
        .filter(|(_, (e, _))| e.len() >= 25)
        .map(|(k, (e, d))| (k, mk_lim(e, d)))
        .collect();
    let ref_dir: HashMap<&'static str, LimitesMala> = by_dir
        .into_iter()
        .map(|(k, (e, d))| (k, mk_lim(e, d)))
        .collect();
    let has_baseline = trans.len() >= 10 && !ref_dir.is_empty();

    // 4. Agrupar lote actual filtrado por (Modulo, Turno, Valvula, Variedad, Año, Semana)
    let mut cur_grp: HashMap<SKey, Vec<&ConteoBdRow>> = HashMap::new();
    for r in sub_cur {
        let Some(sem) = r.semana_num() else { continue };
        let (Some(tur), Some(val)) = (r.turno, r.valvula) else { continue };
        let var_k = normalizar_variedad_clave(r.variedad.as_deref().unwrap_or(""));
        cur_grp
            .entry((r.modulo_norm(), tur, val, var_k, r.anio.unwrap_or(anio_fallback), sem))
            .or_default()
            .push(r);
    }

    let modo_sens = if umbral_pct <= 25.0 {
        "alto"
    } else if umbral_pct > 35.0 {
        "estricto"
    } else {
        "normal"
    };

    let mut out = Vec::new();
    for ((m, t, v, vk, anio, sem), rows) in cur_grp {
        let Some(series) = by_valv.get(&(m.clone(), t, v, vk)) else {
            continue;
        };
        let prevs: Vec<&(i32, i32, f64, String)> = series
            .iter()
            .filter(|(ay, sy, _, _)| *ay < anio || (*ay == anio && *sy < sem))
            .collect();
        if prevs.is_empty() {
            continue;
        }
        let last_prev = prevs[prevs.len() - 1];
        let sem_prev = last_prev.1;
        let prom_prev_r = last_prev.2;
        let last4: Vec<f64> = prevs.iter().rev().take(4).map(|x| x.2).collect();
        let prom_hist_4sem = r1(last4.iter().sum::<f64>() / last4.len().max(1) as f64);

        let sum_org: f64 = rows.iter().map(|r| calcular_total_organos_acp(r, es_flores)).sum();
        let sum_mues: f64 = rows.iter().map(|r| extraer_muestra_acp(r, es_flores)).sum();
        let prom_actual = if sum_mues > 0.0 {
            r1(sum_org / sum_mues)
        } else {
            0.0
        };
        let dif_abs = (prom_actual - prom_prev_r).abs();
        let max_p = prom_actual.max(prom_prev_r);
        if max_p <= 0.0 || dif_abs < min_diff_abs {
            continue;
        }

        let var_sym = 100.0 * (prom_actual - prom_prev_r) / max_p;
        let var_max_pct = r1((dif_abs / max_p) * 100.0);
        let var_dir_pct = if prom_prev_r > 0.0 {
            Some(r1(((prom_actual - prom_prev_r) / prom_prev_r) * 100.0))
        } else {
            None
        };
        let variedad = rows
            .iter()
            .find_map(|r| r.variedad.as_deref().map(|s| s.trim().to_uppercase()).filter(|s| !s.is_empty()))
            .unwrap_or_default();

        let (flagged, sev_lbl, dir_lbl, peer_med, exceso, detalle) = if has_baseline {
            let peer_med = peer_var_med
                .get(&(anio, sem, variedad.clone()))
                .or_else(|| peer_sem_med.get(&(anio, sem)))
                .copied()
                .unwrap_or(0.0);
            let exc = (var_sym - peer_med).abs();
            let dir_k = if var_sym < peer_med { "Caida" } else { "Subida" };
            let Some(lim) = ref_var_dir
                .get(&(variedad.clone(), dir_k))
                .or_else(|| ref_dir.get(dir_k))
            else {
                continue;
            };
            let sev_rank: u8 = match modo_sens {
                "estricto" => {
                    if exc > lim.exc_p95 && dif_abs > lim.dif_p95 { 2 } else { 0 }
                }
                "alto" => {
                    if exc > lim.exc_p90 && dif_abs > lim.dif_p90 {
                        2
                    } else if exc > lim.exc_p85 && dif_abs > lim.dif_p85 {
                        1
                    } else {
                        0
                    }
                }
                _ => {
                    if exc > lim.exc_p95 && dif_abs > lim.dif_p95 {
                        2
                    } else if exc > lim.exc_p90 && dif_abs > lim.dif_p90 {
                        1
                    } else {
                        0
                    }
                }
            };
            if sev_rank == 0 {
                (false, "", "", peer_med, exc, String::new())
            } else {
                let dir_txt = if dir_k == "Caida" { "Caída anómala" } else { "Salto anómalo" };
                let (p_lbl, lim_exc_uso) = match (sev_rank, modo_sens) {
                    (2, "alto") => ("P90", lim.exc_p90),
                    (2, _) => ("P95", lim.exc_p95),
                    (_, "alto") => ("P85", lim.exc_p85),
                    _ => ("P90", lim.exc_p90),
                };
                let var_txt = var_dir_pct
                    .map(|vp| format!("{:+.1}%", vp))
                    .unwrap_or_else(|| "Nuevo registro vs 0".to_string());
                let det = format!(
                    "{} vs S{} ({:.1} → {:.1} órg./pl. · {} | pares {:+.0}% · Exc. {:.0}% > {} {:.0}%)",
                    dir_txt, sem_prev, prom_prev_r, prom_actual, var_txt, peer_med, exc, p_lbl, lim_exc_uso
                );
                let sv = if sev_rank == 2 { "Alta (Error)" } else { "Media" };
                (true, sv, dir_txt, peer_med, exc, det)
            }
        } else if var_max_pct >= umbral_pct {
            let dir_txt = if prom_actual < prom_prev_r { "Caída brusca" } else { "Salto atípico" };
            let var_txt = var_dir_pct
                .map(|vp| format!("{:+.1}%", vp))
                .unwrap_or_else(|| "Nuevo registro vs 0".to_string());
            let det = format!(
                "{} vs S{} ({:.1} → {:.1} órg./pl. · {} | Δ {:.1}%)",
                dir_txt, sem_prev, prom_prev_r, prom_actual, var_txt, var_max_pct
            );
            (true, "Alta (Error)", dir_txt, 0.0, var_max_pct, det)
        } else {
            (false, "", "", 0.0, 0.0, String::new())
        };

        if !flagged {
            continue;
        }

        let mut ptos: Vec<i32> = rows.iter().filter_map(|r| r.punto).collect();
        ptos.sort_unstable();
        ptos.dedup();
        let det_ptos = ptos
            .iter()
            .map(|p| format!("P{}", p))
            .collect::<Vec<_>>()
            .join(", ");
        let mut dnis: Vec<String> = rows
            .iter()
            .filter_map(|r| r.dni.clone())
            .collect::<HashSet<_>>()
            .into_iter()
            .collect();
        dnis.sort();
        let mut noms: Vec<String> = rows
            .iter()
            .filter_map(|r| r.nombres.clone())
            .collect::<HashSet<_>>()
            .into_iter()
            .collect();
        noms.sort();

        out.push(MalaEvaluacionRow {
            semana: format!("Sem {}", sem),
            semana_num: sem,
            fecha: rows.iter().filter_map(|r| r.fecha.clone()).max().unwrap_or_default(),
            modulo: m,
            turno: t,
            valvula: v,
            variedad,
            labor: if es_flores { "Conteo de Flores" } else { "Conteo de Fases" }.to_string(),
            dni: dnis.join(" / "),
            nombres: noms.join(" / "),
            puntos: rows.len(),
            detalle_puntos: det_ptos,
            prom_actual,
            prom_anterior: prom_prev_r,
            prom_hist_4sem,
            sem_anterior: sem_prev,
            var_pct: r1(var_sym),
            var_dir_pct,
            peer_med_pct: r1(peer_med),
            exceso_pct: r1(exceso),
            direccion: dir_lbl.to_string(),
            severidad: sev_lbl.to_string(),
            detalle,
            row_ids: rows.iter().filter_map(|r| r.row_id).collect(),
        });
    }

    out.sort_by(|a, b| {
        b.exceso_pct
            .partial_cmp(&a.exceso_pct)
            .unwrap_or(std::cmp::Ordering::Equal)
    });
    out
}

/// 3. Duplicidad (Matriz exacta de 4 reglas ACP).
/// Incluye `variedad` normalizada en la clave porque existen válvulas con doble/triple variedad
/// (ej. M12-T17-V59: MADEIRA / MEGAGEM / MEGAEARLY), cada una con sus propios P1, P2, etc.
pub fn identificar_duplicidad(datos: &[ConteoBdRow], es_flores: bool) -> Vec<DuplicidadRow> {
    type DupKey = (String, String, i32, i32, String, i32);
    let mut groups: HashMap<DupKey, Vec<&ConteoBdRow>> = HashMap::new();

    for r in datos {
        if r.es_flores() != es_flores {
            continue;
        }
        let k = (
            r.fecha.clone().unwrap_or_default(),
            r.modulo_norm(),
            r.turno.unwrap_or(0),
            r.valvula.unwrap_or(0),
            normalizar_variedad_clave(r.variedad.as_deref().unwrap_or("")),
            r.punto.unwrap_or(0),
        );
        groups.entry(k).or_default().push(r);
    }

    let fp_row = |r: &ConteoBdRow| -> String {
        if es_flores {
            format!(
                "{}_{}_{}_{}",
                r.botones_florales.unwrap_or(0.0),
                r.flores.unwrap_or(0.0),
                r.bayas_pequenas.unwrap_or(0.0),
                r.bayas_grandes_verdes.unwrap_or(0.0)
            )
        } else {
            format!(
                "{}_{}_{}_{}_{}_{}",
                r.fase_1.unwrap_or(0.0),
                r.fase_2.unwrap_or(0.0),
                r.bayas_cremas.unwrap_or(0.0),
                r.bayas_maduras.unwrap_or(0.0),
                r.bayas_cosechables.unwrap_or(0.0),
                r.yemas_hinchadas.unwrap_or(0.0)
            )
        }
    };

    let mut out = Vec::new();
    for (_k, rows) in groups {
        if rows.len() <= 1 {
            continue;
        }
        let n_dnis: HashSet<&str> = rows.iter().filter_map(|r| r.dni.as_deref()).collect();
        let n_fps: HashSet<String> = rows.iter().map(|r| fp_row(r)).collect();

        let (dictamen, accion, sev) = match (n_dnis.len(), n_fps.len()) {
            (1, 1) => (
                "Se elimina (Mismo evaluador - mismos datos)",
                "Eliminar reenvío idéntico",
                "Baja",
            ),
            (1, _) => (
                "Se observa (Mismo evaluador - diferentes datos)",
                "Auditar registros divergentes en campo",
                "Alta",
            ),
            (_, 1) => (
                "Se observa y se reporta evaluador no programado (Mismos datos - diferente evaluador)",
                "Reportar evaluador no programado",
                "Crítica",
            ),
            _ => (
                "Se observa (Diferentes evaluador - diferentes datos)",
                "Auditar registros divergentes en campo",
                "Alta",
            ),
        };

        for r in &rows {
            out.push(DuplicidadRow {
                row_id: r.row_id.unwrap_or(0),
                semana: r.semana.clone().unwrap_or_default(),
                fecha: r.fecha.clone().unwrap_or_default(),
                modulo: r.modulo_norm(),
                turno: r.turno.unwrap_or(0),
                valvula: r.valvula.unwrap_or(0),
                punto: r.punto.unwrap_or(0),
                variedad: r.variedad.clone().unwrap_or_default(),
                labor: r.labor_norm().to_string(),
                dni: r.dni.clone().unwrap_or_default(),
                nombres: r.nombres.clone().unwrap_or_default(),
                total_organos: calcular_total_organos_acp(r, es_flores),
                repeticiones: rows.len(),
                dictamen: dictamen.to_string(),
                accion_requerida: accion.to_string(),
                severidad: sev.to_string(),
            });
        }
    }

    out.sort_by(|a, b| {
        b.repeticiones
            .cmp(&a.repeticiones)
            .then_with(|| a.fecha.cmp(&b.fecha))
            .then_with(|| a.modulo.cmp(&b.modulo))
            .then_with(|| a.turno.cmp(&b.turno))
            .then_with(|| a.valvula.cmp(&b.valvula))
            .then_with(|| a.variedad.cmp(&b.variedad))
            .then_with(|| a.punto.cmp(&b.punto))
    });
    out
}

/// 4. Plantas — combina en Conteo de Fases:
/// (A) Rango Censo Final 2026: `Plantas Productivas + Plantas No Productivas` dentro de `[min_censo, max_censo]`.
/// (B) Dispersión dentro de la misma válvula-variedad para `Plantas Productivas` y `Plantas No Productivas`.
pub fn identificar_plantas_totales(
    datos: &[ConteoBdRow],
    df_hist: &[ConteoBdRow],
    censo: &HashMap<(String, i32, i32, String), CensoPlantaRango>,
    baseline: &HashMap<String, UmbralEmpiricoRow>,
    es_flores: bool,
) -> Vec<PlantasTotalesRow> {
    if es_flores {
        return Vec::new();
    }

    let sub: Vec<&ConteoBdRow> = datos
        .iter()
        .filter(|r| {
            if r.es_flores() {
                return false;
            }
            if let Some(ref obs) = r.observacion {
                let lo = obs.to_lowercase();
                if lo.contains("validado correcto (plantas") || lo.trim() == "validado correcto" {
                    return false;
                }
            }
            true
        })
        .collect();
    if sub.is_empty() {
        return Vec::new();
    }

    let anio_fallback = now_lima().date().year();
    type PtoKey = (i32, i32, String, i32, i32, String, i32);
    type ValvKey = (i32, i32, String, i32, i32, String);
    let mut sems_activas: HashSet<(i32, i32)> = HashSet::new();
    let mut seen_pl_pool: HashSet<PtoKey> = HashSet::new();
    let mut valv_pl: HashMap<(ValvKey, &'static str), Vec<(i32, f64)>> = HashMap::new();

    for r in &sub {
        if let Some(sem) = r.semana_num() {
            sems_activas.insert((r.anio.unwrap_or(anio_fallback), sem));
        }
    }

    let mut push_pl_row = |r: &ConteoBdRow| {
        let Some(sem) = r.semana_num() else { return };
        let anio = r.anio.unwrap_or(anio_fallback);
        if !sems_activas.contains(&(anio, sem)) {
            return;
        }
        let (Some(tur), Some(val), Some(pto)) = (r.turno, r.valvula, r.punto) else {
            return;
        };
        if pto < 1 {
            return;
        }
        let mod_s = r.modulo_norm();
        let var_k = normalizar_variedad_clave(r.variedad.as_deref().unwrap_or(""));
        if !seen_pl_pool.insert((anio, sem, mod_s.clone(), tur, val, var_k.clone(), pto)) {
            return;
        }
        let vk = (anio, sem, mod_s, tur, val, var_k);
        valv_pl
            .entry((vk.clone(), "Plantas Productivas"))
            .or_default()
            .push((pto, r.plantas_productivas.unwrap_or(0.0)));
        valv_pl
            .entry((vk, "Plantas No Productivas"))
            .or_default()
            .push((pto, r.plantas_no_productivas.unwrap_or(0.0)));
    };

    for r in &sub {
        push_pl_row(r);
    }
    for r in df_hist {
        if !r.es_flores() {
            push_pl_row(r);
        }
    }

    let mut disp_alertas: HashMap<(ValvKey, i32), Vec<(u8, &'static str, String)>> = HashMap::new();
    for ((vk, est_lbl), mut pts) in valv_pl {
        if pts.len() < 2 {
            continue;
        }
        pts.sort_by_key(|x| x.0);
        let vals: Vec<f64> = pts.iter().map(|x| x.1).collect();
        let (media, sd) = mean_sd(&vals);
        if !media.is_finite() || !sd.is_finite() || media < 5.0 {
            continue;
        }
        let min_v = vals.iter().copied().fold(f64::INFINITY, f64::min);
        let max_v = vals.iter().copied().fold(f64::NEG_INFINITY, f64::max);
        let rango = max_v - min_v;
        if rango < 10.0 {
            continue;
        }
        let cv = if media > 0.0 { 100.0 * sd / media } else { 0.0 };
        let Some(lg) = baseline.get(est_lbl) else {
            continue;
        };

        let mut es_cv_extremo = false;
        let sev_rank: u8 = if cv > lg.cv_p95 && sd > lg.sd_p95 {
            3
        } else if cv > lg.cv_p90 && sd > lg.sd_p90 {
            2
        } else if cv > lg.cv_p85 && sd > lg.sd_p85 {
            1
        } else if cv > lg.cv_p95 && (min_v == 0.0 || (cv >= 75.0 && rango >= 20.0)) {
            es_cv_extremo = true;
            1
        } else {
            0
        };
        if sev_rank == 0 {
            continue;
        }

        let n_i = pts.len();
        let mut ptos_flag: Vec<i32> = pts.iter().map(|x| x.0).collect();
        let mut tag_atip = String::new();
        if n_i >= 3 {
            let zero_idxs: Vec<usize> = (0..n_i).filter(|&j| vals[j] == 0.0).collect();
            if zero_idxs.len() == 1 {
                let culprit_pto = pts[zero_idxs[0]].0;
                ptos_flag = vec![culprit_pto];
                tag_atip = format!(" · Atípico: P{}", culprit_pto);
            } else {
                let mut dists: Vec<(usize, f64)> = (0..n_i)
                    .map(|j| {
                        let others: Vec<f64> = vals
                            .iter()
                            .enumerate()
                            .filter(|&(idx, _)| idx != j)
                            .map(|(_, &v)| v)
                            .collect();
                        (j, (vals[j] - median_slice(&others)).abs())
                    })
                    .collect();
                dists.sort_by(|a, b| b.1.partial_cmp(&a.1).unwrap_or(std::cmp::Ordering::Equal));
                if dists.len() >= 2
                    && dists[0].1 > 0.0
                    && (dists[1].1 == 0.0 || (dists[0].1 / dists[1].1) >= 1.6)
                {
                    let culprit_pto = pts[dists[0].0].0;
                    ptos_flag = vec![culprit_pto];
                    tag_atip = format!(" · Atípico: P{}", culprit_pto);
                }
            }
        }

        let _ = (es_cv_extremo, lg, cv, sd, rango);
        let det_ptos = pts
            .iter()
            .map(|(p, v)| format!("P{}: {:.0}", p, v))
            .collect::<Vec<_>>()
            .join(" | ");
        let accion_pto = if tag_atip.is_empty() {
            "Verificar conteo".to_string()
        } else {
            tag_atip.replace(" · Atípico: ", "Revisar ")
        };
        let msg = format!("{} ({} pl.) · {}", est_lbl, det_ptos, accion_pto);

        for p_f in ptos_flag {
            disp_alertas
                .entry((vk.clone(), p_f))
                .or_default()
                .push((sev_rank, est_lbl, msg.clone()));
        }
    }

    let mut out = Vec::new();
    for r in sub {
        let (Some(tur), Some(val)) = (r.turno, r.valvula) else {
            continue;
        };
        let mod_s = r.modulo_norm();
        let var_raw = r.variedad.as_deref().unwrap_or("").trim().to_uppercase();
        let var_k = normalizar_variedad_clave(&var_raw);
        let rng_opt = censo.get(&(mod_s.clone(), tur, val, var_k.clone()));

        let pp = r.plantas_productivas.unwrap_or(0.0);
        let pnp = r.plantas_no_productivas.unwrap_or(0.0);
        let suma = pp + pnp;

        let (censo_err, desv, censo_sev, censo_msg) = if let Some(rng) = rng_opt {
            if suma < rng.min_plantas || suma > rng.max_plantas {
                let d = if suma > rng.max_plantas {
                    suma - rng.max_plantas
                } else {
                    suma - rng.min_plantas
                };
                let sv: u8 = if d.abs() >= 15.0 || suma <= 0.0 { 3 } else { 2 };
                let dir_txt = if d > 0.0 {
                    format!("+{:.0} sobre máx.", d)
                } else {
                    format!("{:.0} bajo mín.", d)
                };
                let msg = format!(
                    "Total {:.0} pl. (Prod: {:.0} + No Prod: {:.0}) fuera de Censo [{:.0} – {:.0}] ({})",
                    suma, pp, pnp, rng.min_plantas, rng.max_plantas, dir_txt
                );
                (true, d, sv, msg)
            } else {
                (false, 0.0, 0, String::new())
            }
        } else {
            (false, 0.0, 0, String::new())
        };

        let mut disp_sev: u8 = 0;
        let mut disp_msgs: Vec<String> = Vec::new();
        let mut disp_tags: Vec<&'static str> = Vec::new();
        if let (Some(sem), Some(pto)) = (r.semana_num(), r.punto) {
            let vk = (r.anio.unwrap_or(anio_fallback), sem, mod_s.clone(), tur, val, var_k);
            if let Some(list) = disp_alertas.get(&(vk, pto)) {
                let mut sorted = list.clone();
                sorted.sort_by(|a, b| b.0.cmp(&a.0));
                disp_sev = sorted[0].0;
                for (_, tag, m) in sorted {
                    if !disp_tags.contains(&tag) {
                        disp_tags.push(tag);
                    }
                    disp_msgs.push(m);
                }
            }
        }
        let disp_err = disp_sev > 0;
        if !censo_err && !disp_err {
            continue;
        }

        let max_sev = censo_sev.max(disp_sev);
        let sev_str = match max_sev {
            3 => "Alta (Error)",
            2 => "Media",
            _ => "Observación",
        };
        let tipo_alerta = match (censo_err, disp_err) {
            (true, true) => format!("Rango Censo + {}", disp_tags.join(", ")),
            (true, false) => "Rango Censo".to_string(),
            (false, true) => disp_tags.join(", "),
            (false, false) => String::new(),
        };
        let detalle = match (censo_err, disp_err) {
            (true, true) => format!("{} ; Diferencia entre puntos en {}", censo_msg, disp_msgs.join(" ; ")),
            (true, false) => censo_msg,
            (false, true) => format!("Mucha diferencia entre puntos en {}", disp_msgs.join(" ; ")),
            (false, false) => String::new(),
        };

        out.push(PlantasTotalesRow {
            row_id: r.row_id.unwrap_or(0),
            semana: r.semana.clone().unwrap_or_default(),
            fecha: r.fecha.clone().unwrap_or_default(),
            dni: r.dni.clone().unwrap_or_default(),
            nombres: r.nombres.clone().unwrap_or_default(),
            modulo: mod_s,
            turno: tur,
            valvula: val,
            variedad: if var_raw.is_empty() {
                rng_opt.map(|x| x.variedad.clone()).unwrap_or_default()
            } else {
                var_raw
            },
            punto: r.punto.unwrap_or(0),
            labor: r.labor_norm().to_string(),
            plantas_productivas: pp,
            plantas_no_productivas: pnp,
            suma_plantas: suma,
            min_censo: rng_opt.map(|x| x.min_plantas).unwrap_or(0.0),
            max_censo: rng_opt.map(|x| x.max_plantas).unwrap_or(0.0),
            n_lineas: rng_opt.map(|x| x.n_lineas).unwrap_or(0),
            desviacion: desv,
            tipo_alerta,
            severidad: sev_str.to_string(),
            detalle,
            observacion: r.observacion.clone().unwrap_or_default(),
        });
    }

    out.sort_by(|a, b| {
        let ord = |s: &str| match s {
            "Alta (Error)" => 0,
            "Media" => 1,
            "Observación" => 2,
            _ => 3,
        };
        ord(&a.severidad)
            .cmp(&ord(&b.severidad))
            .then_with(|| {
                b.desviacion
                    .abs()
                    .partial_cmp(&a.desviacion.abs())
                    .unwrap_or(std::cmp::Ordering::Equal)
            })
            .then_with(|| a.modulo.cmp(&b.modulo))
            .then_with(|| a.turno.cmp(&b.turno))
            .then_with(|| a.valvula.cmp(&b.valvula))
            .then_with(|| a.punto.cmp(&b.punto))
    });
    out
}

/// 5. Concurrencia de Datos — detecta cuando un mismo evaluador, en un mismo día y estadio,
/// registra el mismo valor positivo (> 0) en más de 3 válvulas distintas (`n_valvulas > 3`).
pub fn identificar_concurrencia_datos(
    datos: &[ConteoBdRow],
    es_flores: bool,
) -> Vec<ConcurrenciaRow> {
    // Clave: (Fecha, DNI, Estadio, Valor_entero_o_dec10)
    type ConcKey = (String, String, &'static str, i64);
    struct ConcAcc {
        semana: String,
        nombres: String,
        valor: f64,
        valvulas: HashSet<(String, i32, i32)>,
        modulos: HashSet<String>,
        n_puntos: usize,
        first_ref: Option<(String, i32, i32, usize)>,
        row_ids: Vec<usize>,
    }

    let mut groups: HashMap<ConcKey, ConcAcc> = HashMap::new();
    let labor_lbl = if es_flores {
        "Conteo de Flores"
    } else {
        "Conteo de Fases"
    };

    for r in datos {
        if r.es_flores() != es_flores {
            continue;
        }
        if let Some(ref obs) = r.observacion {
            let lo = obs.to_lowercase();
            if lo.contains("validado correcto (concurrencia") || lo.trim() == "validado correcto" {
                continue;
            }
        }
        let fecha = r.fecha.as_deref().unwrap_or("").trim().to_string();
        let dni = r.dni.as_deref().unwrap_or("").trim().to_string();
        let (Some(tur), Some(val)) = (r.turno, r.valvula) else {
            continue;
        };
        if fecha.is_empty() || dni.is_empty() {
            continue;
        }
        let mod_s = r.modulo_norm();
        if mod_s.is_empty() {
            continue;
        }
        let nom = r.nombres.as_deref().unwrap_or("").trim().to_string();
        let sem = r.semana.as_deref().unwrap_or("").trim().to_string();
        let rid = r.row_id.unwrap_or(0);

        for (est, v) in estadio_valores(r, es_flores) {
            if !v.is_finite() || v <= 0.0 {
                continue;
            }
            let v_key = (v * 10.0).round() as i64;
            let acc = groups
                .entry((fecha.clone(), dni.clone(), est, v_key))
                .or_insert_with(|| ConcAcc {
                    semana: sem.clone(),
                    nombres: nom.clone(),
                    valor: v,
                    valvulas: HashSet::new(),
                    modulos: HashSet::new(),
                    n_puntos: 0,
                    first_ref: None,
                    row_ids: Vec::new(),
                });
            if acc.nombres.is_empty() && !nom.is_empty() {
                acc.nombres = nom.clone();
            }
            acc.valvulas.insert((mod_s.clone(), tur, val));
            acc.modulos.insert(mod_s.clone());
            acc.n_puntos += 1;
            if acc.first_ref.is_none() && rid > 0 {
                acc.first_ref = Some((mod_s.clone(), tur, val, rid));
            }
            if rid > 0 {
                acc.row_ids.push(rid);
            }
        }
    }

    let mut out = Vec::new();
    for ((fecha, dni, est, _), acc) in groups {
        let n_valv = acc.valvulas.len();
        if n_valv <= 3 {
            continue;
        }
        let mut valvs_vec: Vec<(String, i32, i32)> = acc.valvulas.into_iter().collect();
        valvs_vec.sort_by(|a, b| {
            crate::norm::modulo_sort_key(&a.0)
                .partial_cmp(&crate::norm::modulo_sort_key(&b.0))
                .unwrap_or(std::cmp::Ordering::Equal)
                .then_with(|| a.1.cmp(&b.1))
                .then_with(|| a.2.cmp(&b.2))
        });
        let valvs_str = valvs_vec
            .iter()
            .map(|(m, t, v)| format!("M{}-T{}-V{}", m, t, v))
            .collect::<Vec<_>>()
            .join(", ");

        let mut mods_vec: Vec<String> = acc.modulos.into_iter().collect();
        mods_vec.sort_by(|a, b| {
            crate::norm::modulo_sort_key(a)
                .partial_cmp(&crate::norm::modulo_sort_key(b))
                .unwrap_or(std::cmp::Ordering::Equal)
        });
        let mod_str = mods_vec.join(", ");

        let sev = if n_valv >= 8 {
            "Alta (Error)"
        } else if n_valv >= 5 {
            "Media"
        } else {
            "Observación"
        };

        let val_txt = if (acc.valor - acc.valor.round()).abs() < 1e-6 {
            format!("{:.0}", acc.valor)
        } else {
            format!("{:.1}", acc.valor)
        };
        let detalle = format!(
            "{}: valor {} repetido en {} válvulas ({} ptos) · {}",
            est, val_txt, n_valv, acc.n_puntos, valvs_str
        );

        let (fm, ft, fv, frid) = acc.first_ref.unwrap_or_else(|| {
            let first = valvs_vec.first().cloned().unwrap_or_default();
            (first.0, first.1, first.2, 0)
        });

        out.push(ConcurrenciaRow {
            semana: acc.semana,
            fecha,
            dni,
            nombres: acc.nombres,
            modulo: mod_str,
            labor: labor_lbl.to_string(),
            estadio: est.to_string(),
            valor_repetido: acc.valor,
            n_valvulas: n_valv,
            n_puntos: acc.n_puntos,
            valvulas_detalle: valvs_str,
            severidad: sev.to_string(),
            detalle,
            first_modulo: fm,
            first_turno: ft,
            first_valvula: fv,
            first_row_id: frid,
            row_ids: acc.row_ids,
        });
    }

    out.sort_by(|a, b| {
        b.n_valvulas
            .cmp(&a.n_valvulas)
            .then_with(|| b.n_puntos.cmp(&a.n_puntos))
            .then_with(|| a.nombres.cmp(&b.nombres))
            .then_with(|| a.estadio.cmp(&b.estadio))
    });
    out
}

/// 6. Bayas Cosechables No Programadas — detecta en Conteo de Fases registros con
/// `Bayas Cosechables > 0` cuando la válvula-variedad NO fue marcada para evaluar
/// bayas cosechables en esa semana y día.
pub fn identificar_cosechables_no_prog(
    datos: &[ConteoBdRow],
    cosechables_set: &HashSet<(i32, String, String, i32, i32, String)>,
    es_flores: bool,
) -> Vec<CosechableNoProgRow> {
    if es_flores {
        return Vec::new();
    }
    let mut out = Vec::new();
    for r in datos {
        if r.es_flores() {
            continue;
        }
        let bc = r.bayas_cosechables.unwrap_or(0.0);
        if !bc.is_finite() || bc <= 0.0 {
            continue;
        }
        if let Some(ref obs) = r.observacion {
            let lo = obs.to_lowercase();
            if lo.contains("validado correcto (bayas cosechables")
                || lo.contains("validado correcto (cosechable")
                || lo.trim() == "validado correcto"
            {
                continue;
            }
        }
        let (Some(sem), Some(tur), Some(val)) = (r.semana_num(), r.turno, r.valvula) else {
            continue;
        };
        let mod_s = r.modulo_norm();
        let var_raw = r.variedad.as_deref().unwrap_or("").trim().to_uppercase();
        let var_k = normalizar_variedad_clave(&var_raw);
        let dia_norm = r
            .dia
            .as_deref()
            .and_then(crate::norm::normalizar_dia_es)
            .or_else(|| {
                r.fecha.as_deref().and_then(|f| {
                    chrono::NaiveDate::parse_from_str(f.trim(), "%Y-%m-%d")
                        .ok()
                        .map(|d| crate::norm::num_a_dia_es(d.weekday().number_from_monday()))
                })
            })
            .unwrap_or("Sin Día")
            .to_string();

        if cosechables_set.contains(&(sem, dia_norm.clone(), mod_s.clone(), tur, val, var_k)) {
            continue;
        }

        let sev = if bc >= 10.0 { "Alta (Error)" } else { "Media" };
        let detalle = format!(
            "Bayas Cosechables = {:.0} sin programación para {} (M{}-T{}-V{} {})",
            bc, dia_norm, mod_s, tur, val, var_raw
        );
        out.push(CosechableNoProgRow {
            row_id: r.row_id.unwrap_or(0),
            semana: r.semana.clone().unwrap_or_default(),
            dia: dia_norm,
            fecha: r.fecha.clone().unwrap_or_default(),
            dni: r.dni.clone().unwrap_or_default(),
            nombres: r.nombres.clone().unwrap_or_default(),
            modulo: mod_s,
            turno: tur,
            valvula: val,
            variedad: var_raw,
            punto: r.punto.unwrap_or(0),
            labor: r.labor_norm().to_string(),
            bayas_cosechables: bc,
            severidad: sev.to_string(),
            detalle,
            observacion: r.observacion.clone().unwrap_or_default(),
        });
    }

    out.sort_by(|a, b| {
        b.bayas_cosechables
            .partial_cmp(&a.bayas_cosechables)
            .unwrap_or(std::cmp::Ordering::Equal)
            .then_with(|| a.modulo.cmp(&b.modulo))
            .then_with(|| a.turno.cmp(&b.turno))
            .then_with(|| a.valvula.cmp(&b.valvula))
            .then_with(|| a.punto.cmp(&b.punto))
    });
    out
}

/// Ejecuta la Auditoría Fase 2 completa para una labor ("Conteo de Flores" o "Conteo de Fases").
pub fn calcular_auditoria_f2(
    datos: &[ConteoBdRow],
    df_hist: &[ConteoBdRow],
    prog: &[ProgramacionRow],
    es_flores: bool,
    umbral_mala_eval: f64,
    censo: &HashMap<(String, i32, i32, String), CensoPlantaRango>,
    cosechables_set: &HashSet<(i32, String, String, i32, i32, String)>,
) -> AuditoriaF2Payload {
    let baseline = calcular_baseline_dispersion_2026(df_hist, es_flores);
    calcular_auditoria_f2_con_baseline(
        datos,
        df_hist,
        prog,
        es_flores,
        umbral_mala_eval,
        &baseline,
        censo,
        cosechables_set,
    )
}

/// Variante optimizada que reutiliza el baseline de dispersión ya cacheado en `AppState`.
#[allow(clippy::too_many_arguments)]
pub fn calcular_auditoria_f2_con_baseline(
    datos: &[ConteoBdRow],
    df_hist: &[ConteoBdRow],
    _prog: &[ProgramacionRow],
    es_flores: bool,
    umbral_mala_eval: f64,
    baseline: &HashMap<String, UmbralEmpiricoRow>,
    censo: &HashMap<(String, i32, i32, String), CensoPlantaRango>,
    cosechables_set: &HashSet<(i32, String, String, i32, i32, String)>,
) -> AuditoriaF2Payload {
    let digitacion = identificar_errores_digitacion(datos, df_hist, es_flores, baseline);
    let mala_eval = identificar_mala_evaluacion(datos, df_hist, es_flores, umbral_mala_eval);
    let duplicidad = identificar_duplicidad(datos, es_flores);
    let plantas_totales = identificar_plantas_totales(datos, df_hist, censo, baseline, es_flores);
    let concurrencia = identificar_concurrencia_datos(datos, es_flores);
    let cosechables_no_prog = identificar_cosechables_no_prog(datos, cosechables_set, es_flores);
    let sems_en_vista: HashSet<i32> = datos.iter().filter_map(|r| r.semana_num()).collect();
    let cosechables_config_count = if sems_en_vista.is_empty() {
        cosechables_set.len()
    } else {
        cosechables_set
            .iter()
            .filter(|(s, _, _, _, _, _)| sems_en_vista.contains(s))
            .count()
    };

    let mut umbrales_dispersion: Vec<UmbralEmpiricoRow> = baseline.values().cloned().collect();
    umbrales_dispersion.sort_by(|a, b| a.estadio.cmp(&b.estadio));

    let n_total_labor = datos.iter().filter(|r| r.es_flores() == es_flores).count();
    let labor_lbl = if es_flores {
        "Conteo de Flores"
    } else {
        "Conteo de Fases"
    };

    let mut kpis = vec![
        KpiCard {
            label: format!("Registros {}", if es_flores { "Flores" } else { "Fases" }),
            value: n_total_labor.to_string(),
            sub: "Puntos auditados en vista".into(),
            tone: "neutral".into(),
        },
        KpiCard {
            label: "Digitación".into(),
            value: digitacion.len().to_string(),
            sub: "Dispersión 2026 / formato".into(),
            tone: if digitacion.is_empty() { "success" } else { "danger" }.into(),
        },
        KpiCard {
            label: "Mala Evaluación".into(),
            value: mala_eval.len().to_string(),
            sub: format!("Peer Benchmark 2026 (sens. {:.0}%)", umbral_mala_eval),
            tone: if mala_eval.is_empty() { "success" } else { "warn" }.into(),
        },
        KpiCard {
            label: "Duplicidad".into(),
            value: duplicidad.len().to_string(),
            sub: "Matriz 4 reglas ACP".into(),
            tone: if duplicidad.is_empty() { "success" } else { "warn" }.into(),
        },
    ];
    if !es_flores {
        kpis.push(KpiCard {
            label: "Plantas".into(),
            value: plantas_totales.len().to_string(),
            sub: "Censo 2026 / Dispersión Pl.".into(),
            tone: if plantas_totales.is_empty() { "success" } else { "danger" }.into(),
        });
        kpis.push(KpiCard {
            label: "Cosech. No Prog.".into(),
            value: cosechables_no_prog.len().to_string(),
            sub: format!("{} válv. habilitadas en sem.", cosechables_config_count),
            tone: if cosechables_no_prog.is_empty() { "success" } else { "danger" }.into(),
        });
    }
    kpis.push(KpiCard {
        label: "Concurrencia".into(),
        value: concurrencia.len().to_string(),
        sub: "Mismo valor en >3 válvulas".into(),
        tone: if concurrencia.is_empty() { "success" } else { "warn" }.into(),
    });

    AuditoriaF2Payload {
        labor: labor_lbl.to_string(),
        kpis,
        digitacion,
        mala_eval,
        duplicidad,
        plantas_totales,
        concurrencia,
        cosechables_no_prog,
        cosechables_config_count,
        umbrales_dispersion,
    }
}

#[derive(Default)]
struct StageSums {
    org: f64,
    mues: f64,
    n: usize,
    bot: f64,
    flo: f64,
    yem: f64,
    bp: f64,
    bg: f64,
    f1: f64,
    f2: f64,
    cr: f64,
    ma: f64,
    co: f64,
    pp: f64,
    pnp: f64,
}

impl StageSums {
    fn add(&mut self, r: &ConteoBdRow, es_flores: bool) {
        self.org += calcular_total_organos_acp(r, es_flores);
        self.mues += extraer_muestra_acp(r, es_flores).max(1.0);
        self.n += 1;
        self.bot += r.botones_florales.unwrap_or(0.0);
        self.flo += r.flores.unwrap_or(0.0);
        self.yem += r.yemas_hinchadas.unwrap_or(0.0);
        self.bp += r.bayas_pequenas.unwrap_or(0.0);
        self.bg += r.bayas_grandes_verdes.unwrap_or(0.0);
        self.f1 += r.fase_1.unwrap_or(0.0);
        self.f2 += r.fase_2.unwrap_or(0.0);
        self.cr += r.bayas_cremas.unwrap_or(0.0);
        self.ma += r.bayas_maduras.unwrap_or(0.0);
        self.co += r.bayas_cosechables.unwrap_or(0.0);
        self.pp += r.plantas_productivas.unwrap_or(0.0);
        self.pnp += r.plantas_no_productivas.unwrap_or(0.0);
    }
}

/// Construye el payload del modal de tendencia histórica (agrupada + por punto P1/P2/P3 + por estadio)
/// con paridad 1:1 respecto a `construir_serie_historica_valvula` en Conteo R.
#[allow(clippy::too_many_arguments)]
pub fn calcular_modal_tendencia(
    datos_actuales: &[ConteoBdRow],
    df_hist: &[ConteoBdRow],
    modulo: &str,
    turno: i32,
    valvula: i32,
    es_flores: bool,
    row_ids_scope: Option<&[usize]>,
    por_turno: bool,
    variedad_scope: Option<&str>,
) -> ModalTendenciaPayload {
    let mut por_sem: HashMap<i32, StageSums> = HashMap::new();
    let mut por_sem_pto: HashMap<(i32, i32), StageSums> = HashMap::new();
    let var_scope_key: Option<String> = variedad_scope
        .map(normalizar_variedad_clave)
        .filter(|s| !s.is_empty());
    let mut variedad = variedad_scope
        .map(|s| s.trim().to_uppercase())
        .filter(|s| !s.is_empty())
        .unwrap_or_default();

    let match_var = |r: &ConteoBdRow| -> bool {
        match &var_scope_key {
            Some(vk) => normalizar_variedad_clave(r.variedad.as_deref().unwrap_or("")) == *vk,
            None => true,
        }
    };

    let actuales_keys: HashSet<String> = datos_actuales
        .iter()
        .filter(|r| {
            r.es_flores() == es_flores
                && r.modulo_norm() == modulo
                && r.turno == Some(turno)
                && r.valvula == Some(valvula)
                && match_var(r)
        })
        .map(generar_clave_conteo_bd)
        .collect();

    let merged_iter = df_hist
        .iter()
        .filter(|r| {
            r.es_flores() == es_flores
                && r.modulo_norm() == modulo
                && r.turno == Some(turno)
                && r.valvula == Some(valvula)
                && match_var(r)
                && !actuales_keys.contains(&generar_clave_conteo_bd(r))
        })
        .chain(datos_actuales.iter().filter(|r| {
            r.es_flores() == es_flores
                && r.modulo_norm() == modulo
                && r.turno == Some(turno)
                && r.valvula == Some(valvula)
                && match_var(r)
        }));

    for r in merged_iter {
        if variedad.is_empty() {
            if let Some(ref v) = r.variedad {
                if !v.trim().is_empty() {
                    variedad = v.trim().to_uppercase();
                }
            }
        }
        let Some(sem) = r.semana_num() else { continue };
        por_sem.entry(sem).or_default().add(r, es_flores);
        if let Some(pto) = r.punto {
            if pto >= 1 {
                por_sem_pto.entry((sem, pto)).or_default().add(r, es_flores);
            }
        }
    }

    let mut serie_semanal: Vec<TendenciaPunto> = por_sem
        .into_iter()
        .map(|(sem, s)| {
            let m = s.mues.max(1.0);
            let n_f = (s.n.max(1)) as f64;
            TendenciaPunto {
                semana: sem,
                label: format!("S{}", sem),
                org_por_planta: r1(s.org / m),
                total_organos: r1(s.org),
                muestra: r1(s.mues),
                puntos: s.n,
                botones: r1(s.bot / m),
                flores: r1(s.flo / m),
                yemas: r1(s.yem / m),
                bayas_peq: r1(s.bp / m),
                bayas_verdes: r1(s.bg / m),
                fase_1: r1(s.f1 / m),
                fase_2: r1(s.f2 / m),
                bayas_cremas: r1(s.cr / m),
                bayas_maduras: r1(s.ma / m),
                bayas_cosechables: r1(s.co / m),
                plantas_prod: r1(s.pp / n_f),
                plantas_noprod: r1(s.pnp / n_f),
            }
        })
        .collect();
    serie_semanal.sort_by_key(|p| p.semana);

    let mut serie_por_punto: Vec<TendenciaPuntoPorPto> = por_sem_pto
        .into_iter()
        .map(|((sem, pto), s)| {
            let m = s.mues.max(1.0);
            let n_f = (s.n.max(1)) as f64;
            TendenciaPuntoPorPto {
                semana: sem,
                label: format!("S{}", sem),
                punto: pto,
                org_por_planta: r1(s.org / m),
                botones: r1(s.bot / m),
                flores: r1(s.flo / m),
                yemas: r1(s.yem / m),
                bayas_peq: r1(s.bp / m),
                bayas_verdes: r1(s.bg / m),
                fase_1: r1(s.f1 / m),
                fase_2: r1(s.f2 / m),
                bayas_cremas: r1(s.cr / m),
                bayas_maduras: r1(s.ma / m),
                bayas_cosechables: r1(s.co / m),
                plantas_prod: r1(s.pp / n_f),
                plantas_noprod: r1(s.pnp / n_f),
            }
        })
        .collect();
    serie_por_punto.sort_by_key(|p| (p.semana, p.punto));

    let mut filas_actuales: Vec<ConteoBdRow> = if let Some(ids) = row_ids_scope.filter(|v| !v.is_empty()) {
        let id_set: HashSet<usize> = ids.iter().copied().collect();
        datos_actuales
            .iter()
            .filter(|r| r.row_id.map(|id| id_set.contains(&id)).unwrap_or(false))
            .cloned()
            .collect()
    } else if por_turno {
        datos_actuales
            .iter()
            .filter(|r| {
                r.es_flores() == es_flores
                    && r.modulo_norm() == modulo
                    && r.turno == Some(turno)
            })
            .cloned()
            .collect()
    } else {
        datos_actuales
            .iter()
            .filter(|r| {
                r.es_flores() == es_flores
                    && r.modulo_norm() == modulo
                    && r.turno == Some(turno)
                    && r.valvula == Some(valvula)
                    && match_var(r)
            })
            .cloned()
            .collect()
    };
    if row_ids_scope.is_some() || por_turno {
        filas_actuales.sort_by(|a, b| {
            crate::norm::modulo_sort_key(&a.modulo_norm())
                .partial_cmp(&crate::norm::modulo_sort_key(&b.modulo_norm()))
                .unwrap_or(std::cmp::Ordering::Equal)
                .then_with(|| a.turno.unwrap_or(0).cmp(&b.turno.unwrap_or(0)))
                .then_with(|| a.valvula.unwrap_or(0).cmp(&b.valvula.unwrap_or(0)))
                .then_with(|| a.punto.unwrap_or(0).cmp(&b.punto.unwrap_or(0)))
        });
    }

    ModalTendenciaPayload {
        modulo: modulo.to_string(),
        turno,
        valvula,
        variedad,
        labor: if es_flores { "Conteo de Flores" } else { "Conteo de Fases" }.to_string(),
        serie_semanal,
        serie_por_punto,
        filas_actuales,
    }
}
