use std::collections::{HashMap, HashSet};

use crate::models::{BundleRoot, FloralFactorRow, UserState};
use crate::norm::{limpiar_variedad, normalizar_modulo_acp, turno_base_str};

pub fn compute_factores_florales(
    bundle: &BundleRoot,
    state: &UserState,
    campana: &str,
    sem_cosecha: i32,
) -> Vec<FloralFactorRow> {
    let sens = (state.sensibilidad_floral / 100.0).max(0.0);

    // Mapas de maduración (Turno y Módulo-Variedad)
    let mut mad_mv: HashMap<(String, String), f64> = HashMap::new();
    for m in &state.maduracion_mv {
        if m.dias_maduracion > 0.0 {
            mad_mv.insert(
                (m.modulo.trim().to_string(), limpiar_variedad(&m.variedad)),
                m.dias_maduracion,
            );
        }
    }
    let mut mad_turno: HashMap<(String, String, String), f64> = HashMap::new();
    for m in &state.maduracion_turno {
        if m.dias_maduracion > 0.0 {
            mad_turno.insert(
                (
                    m.modulo.trim().to_string(),
                    turno_base_str(&m.turno),
                    limpiar_variedad(&m.variedad),
                ),
                m.dias_maduracion,
            );
        }
    }

    // Agregación por (Modulo, Turno, Variedad, Semana) y fallback (Modulo, Variedad, Semana)
    let mut sum_turno: HashMap<(String, String, String, i32), (f64, f64, f64, usize)> =
        HashMap::new();
    let mut sum_mod: HashMap<(String, String, i32), (f64, f64, f64, usize)> = HashMap::new();
    let mut combos: HashSet<(String, String, String)> = HashSet::new();

    for r in &bundle.conteo_floral {
        if r.campana != campana {
            continue;
        }
        let m_norm = normalizar_modulo_acp(&r.modulo, &r.turno, campana);
        let t_norm = turno_base_str(&r.turno);
        let v_norm = limpiar_variedad(&r.variedad);
        let org = r.boton + r.flor;

        combos.insert((m_norm.clone(), t_norm.clone(), v_norm.clone()));

        let e_t = sum_turno
            .entry((m_norm.clone(), t_norm, v_norm.clone(), r.semana))
            .or_insert((0.0, 0.0, 0.0, 0));
        e_t.0 += org;
        e_t.1 += r.muestra_f;
        e_t.2 += r.carga_floral;
        e_t.3 += 1;

        let e_m = sum_mod
            .entry((m_norm, v_norm, r.semana))
            .or_insert((0.0, 0.0, 0.0, 0));
        e_m.0 += org;
        e_m.1 += r.muestra_f;
        e_m.2 += r.carga_floral;
        e_m.3 += 1;
    }

    let carga_from = |acc: &(f64, f64, f64, usize)| -> f64 {
        if acc.1 > 0.0 {
            acc.0 / acc.1
        } else if acc.3 > 0 {
            acc.2 / acc.3 as f64
        } else {
            0.0
        }
    };

    let mut out = Vec::new();
    for (m, t, v) in combos {
        let mad_t = mad_turno.get(&(m.clone(), t.clone(), v.clone())).copied();
        let mad_m = mad_mv.get(&(m.clone(), v.clone())).copied();
        let dias_mad = mad_t.or(mad_m).unwrap_or(45.0);
        let es_pers = mad_t.is_some();

        let sem_shift = (dias_mad / 7.0).round() as i32;
        let sem_flor = sem_cosecha - sem_shift;
        let sem_flor_ant = sem_flor - 1;

        let ct = sum_turno.get(&(m.clone(), t.clone(), v.clone(), sem_flor)).map(carga_from);
        let ct_ant = sum_turno.get(&(m.clone(), t.clone(), v.clone(), sem_flor_ant)).map(carga_from);
        let cm = sum_mod.get(&(m.clone(), v.clone(), sem_flor)).map(carga_from);
        let cm_ant = sum_mod.get(&(m.clone(), v.clone(), sem_flor_ant)).map(carga_from);

        let (nivel_dato, carga_origen, carga_anterior) = if ct.is_some() && ct_ant.is_some() {
            ("Turno", ct, ct_ant)
        } else if cm.is_some() && cm_ant.is_some() {
            ("Módulo", cm, cm_ant)
        } else {
            ("Sin Dato", None, None)
        };

        let delta_floral_pct = match (carga_origen, carga_anterior) {
            (Some(co), Some(ca)) if ca > 0.0 => (co - ca) / ca,
            _ => 0.0,
        };
        let ajuste_floral_pct = (delta_floral_pct * sens).clamp(-0.40, 0.40);
        let factor_floral = ((1.0 + ajuste_floral_pct) * 10000.0).round() / 10000.0;
        let tipo_efecto = if delta_floral_pct > 0.005 {
            "Premio"
        } else if delta_floral_pct < -0.005 {
            "Castigo"
        } else {
            "Neutro"
        };

        out.push(FloralFactorRow {
            modulo: m,
            turno: t,
            variedad: v,
            dias_maduracion: dias_mad,
            es_personalizado: es_pers,
            sem_flor,
            sem_flor_ant,
            nivel_dato: nivel_dato.to_string(),
            carga_origen: carga_origen.map(|x| (x * 100.0).round() / 100.0),
            carga_anterior: carga_anterior.map(|x| (x * 100.0).round() / 100.0),
            delta_floral_pct: (delta_floral_pct * 10000.0).round() / 100.0,
            ajuste_floral_pct: (ajuste_floral_pct * 10000.0).round() / 100.0,
            factor_floral,
            tipo_efecto: tipo_efecto.to_string(),
        });
    }

    out.sort_by(|a, b| {
        a.modulo
            .cmp(&b.modulo)
            .then_with(|| a.turno.cmp(&b.turno))
            .then_with(|| a.variedad.cmp(&b.variedad))
    });
    out
}
