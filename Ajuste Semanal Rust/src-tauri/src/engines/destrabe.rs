use std::collections::{HashMap, HashSet};

use crate::models::{
    BundleRoot, DestrabeDiagnosticoDto, DestrabeEvolRow, DestrabeKpis, DestrabeMadRow,
    DestrabeRow, DestrabeViewResponse, FilterState,
};
use crate::norm::{
    clasificar_programa_comercial, cumple_filtro_breeder, expandir_grupos_modulos,
    limpiar_variedad, modulo_base_num, modulo_base_str, turno_base_str,
};

type KeyMTV = (String, String, String); // (mod_base, tur_base, var_base)

pub fn compute_destrabe_all(bundle: &BundleRoot, campana: &str, sem_sel: i32) -> Vec<DestrabeRow> {
    let mut cos_s: HashMap<KeyMTV, f64> = HashMap::new();
    let mut cos_s1: HashMap<KeyMTV, f64> = HashMap::new();
    let mut cos_s2: HashMap<KeyMTV, f64> = HashMap::new();
    let mut tipo_map: HashMap<(String, String), String> = HashMap::new();

    for r in &bundle.cosecha {
        if r.campana != campana || r.es_testblock {
            continue;
        }
        let mb = modulo_base_str(&r.modulo);
        let tb = turno_base_str(&r.turno);
        let vb = limpiar_variedad(&r.variedad);
        if mb.is_empty() || tb.is_empty() {
            continue;
        }
        if !r.tipo_cosecha.trim().is_empty() {
            tipo_map
                .entry((mb.clone(), vb.clone()))
                .or_insert_with(|| r.tipo_cosecha.clone());
        }
        let key = (mb, tb, vb);
        if r.semana == sem_sel {
            *cos_s.entry(key).or_insert(0.0) += r.kg_total;
        } else if r.semana == sem_sel - 1 {
            *cos_s1.entry(key).or_insert(0.0) += r.kg_total;
        } else if r.semana == sem_sel - 2 {
            *cos_s2.entry(key).or_insert(0.0) += r.kg_total;
        }
    }

    let mut proy_s: HashMap<KeyMTV, f64> = HashMap::new();
    let mut proy_s1: HashMap<KeyMTV, f64> = HashMap::new();
    for r in &bundle.proyecciones {
        if r.campana != campana {
            continue;
        }
        let mb = modulo_base_str(&r.modulo);
        let tb = turno_base_str(&r.turno);
        let vb = limpiar_variedad(&r.variedad);
        if mb.is_empty() || tb.is_empty() {
            continue;
        }
        let key = (mb, tb, vb);
        if r.semana == sem_sel {
            *proy_s.entry(key).or_insert(0.0) += r.proyeccion;
        } else if r.semana == sem_sel - 1 {
            *proy_s1.entry(key).or_insert(0.0) += r.proyeccion;
        }
    }

    // Conteo fruta S (Conteo S-2) y S+1 (Conteo S-1)
    let mut fruta_s_acc: HashMap<KeyMTV, (f64, f64, f64, usize)> = HashMap::new(); // (verdes, f12, avanz, n)
    let mut fruta_next_acc: HashMap<KeyMTV, (f64, f64, f64, usize)> = HashMap::new(); // (verdes_s1, avanz_s1, kg_sem1, n)

    for r in &bundle.conteo_fruta {
        if r.campana != campana {
            continue;
        }
        let mb = modulo_base_str(&r.modulo);
        let tb = turno_base_str(&r.turno);
        let vb = limpiar_variedad(&r.variedad);
        if mb.is_empty() || tb.is_empty() {
            continue;
        }
        let key = (mb, tb, vb);
        let f12 = r.fase1_pl + r.fase2_pl;
        let avanz = f12 + r.cremas_pl + r.maduras_pl;
        if r.semana == sem_sel {
            let e = fruta_s_acc.entry(key).or_insert((0.0, 0.0, 0.0, 0));
            e.0 += r.verdes_pl;
            e.1 += f12;
            e.2 += avanz;
            e.3 += 1;
        } else if r.semana == sem_sel + 1 {
            let e = fruta_next_acc.entry(key).or_insert((0.0, 0.0, 0.0, 0));
            e.0 += r.verdes_pl;
            e.1 += avanz;
            e.2 += r.kg_sem1;
            e.3 += 1;
        }
    }

    // Sesgo hermanos S-1
    let mut err_s1: HashMap<KeyMTV, f64> = HashMap::new();
    let mut grp_err_sum: HashMap<(String, String), (f64, usize)> = HashMap::new();
    for (k, &p1) in &proy_s1 {
        let r1 = *cos_s1.get(k).unwrap_or(&0.0);
        if p1 > 200.0 && r1 > 0.0 {
            let e = (r1 - p1) / p1 * 100.0;
            err_s1.insert(k.clone(), e);
            let g = grp_err_sum.entry((k.0.clone(), k.2.clone())).or_insert((0.0, 0));
            g.0 += e;
            g.1 += 1;
        }
    }

    // Universo de claves
    let mut all_keys: HashSet<KeyMTV> = HashSet::new();
    for k in proy_s.keys() {
        all_keys.insert(k.clone());
    }
    for k in cos_s1.keys() {
        all_keys.insert(k.clone());
    }

    let mut rows = Vec::new();
    for key in all_keys {
        let kg_proy_s = (*proy_s.get(&key).unwrap_or(&0.0) * 10.0).round() / 10.0;
        let kg_real_s1 = (*cos_s1.get(&key).unwrap_or(&0.0) * 10.0).round() / 10.0;
        if kg_proy_s <= 0.0 && kg_real_s1 <= 0.0 {
            continue;
        }
        let kg_real_s2 = (*cos_s2.get(&key).unwrap_or(&0.0) * 10.0).round() / 10.0;
        let kg_real_s = (*cos_s.get(&key).unwrap_or(&0.0) * 10.0).round() / 10.0;

        let (mb, tb, vb) = &key;
        let tipo_base = tipo_map
            .get(&(mb.clone(), vb.clone()))
            .cloned()
            .unwrap_or_else(|| {
                if matches!(modulo_base_num(mb), Some(5 | 6 | 7)) {
                    "Convencional".to_string()
                } else {
                    "Orgánico".to_string()
                }
            });
        let programa = clasificar_programa_comercial(vb, &tipo_base, mb);

        let (verdes_pl, f12_pl, avanz_s2) = match fruta_s_acc.get(&key) {
            Some(&(v, f, a, n)) if n > 0 => (
                Some((v / n as f64 * 10.0).round() / 10.0),
                Some((f / n as f64 * 10.0).round() / 10.0),
                Some((a / n as f64 * 10.0).round() / 10.0),
            ),
            _ => (None, None, None),
        };
        let (verdes_s1, avanz_s1, kg_reforecast_1) = match fruta_next_acc.get(&key) {
            Some(&(v, a, kg, n)) if n > 0 => (
                Some((v / n as f64 * 10.0).round() / 10.0),
                Some((a / n as f64 * 10.0).round() / 10.0),
                (kg * 10.0).round() / 10.0,
            ),
            _ => (None, None, 0.0),
        };

        let ratio_verde = match (verdes_pl, f12_pl) {
            (Some(v), Some(f)) if f > 0.0 => Some((v / f * 100.0).round() / 100.0),
            _ => None,
        };
        let delta_proy_vs_s1_pct = if kg_real_s1 > 100.0 && kg_proy_s > 0.0 {
            Some(((kg_proy_s - kg_real_s1) / kg_real_s1 * 1000.0).round() / 10.0)
        } else {
            None
        };
        let delta_real_s1_s2_pct = if kg_real_s2 > 100.0 && kg_real_s1 > 0.0 {
            Some(((kg_real_s1 - kg_real_s2) / kg_real_s2 * 1000.0).round() / 10.0)
        } else {
            None
        };
        let delta_avanz_conteo = match (avanz_s1, avanz_s2) {
            (Some(a1), Some(a2)) if a2 > 0.0 => Some(((a1 - a2) / a2 * 1000.0).round() / 10.0),
            _ => None,
        };
        let delta_verdes_conteo = match (verdes_s1, verdes_pl) {
            (Some(v1), Some(v2)) if v2 > 0.0 => Some(((v1 - v2) / v2 * 1000.0).round() / 10.0),
            _ => None,
        };

        let err_s1_val = err_s1.get(&key).copied().map(|x| (x * 10.0).round() / 10.0);
        let sesgo_hermanos_s1 = match (err_s1.get(&key), grp_err_sum.get(&(mb.clone(), vb.clone()))) {
            (Some(&own), Some(&(sum_e, n))) if n > 1 => {
                Some(((sum_e - own) / (n - 1) as f64 * 10.0).round() / 10.0)
            }
            _ => None,
        };

        // Score Riesgo Destrabe (0..100)
        let pts_verde = match (ratio_verde, verdes_pl) {
            (Some(rv), Some(vp)) if rv >= 4.0 && vp >= 150.0 => 30,
            (Some(rv), Some(vp)) if rv >= 3.0 && vp >= 120.0 => 15,
            _ => 0,
        };
        let d_s1_s2 = delta_real_s1_s2_pct.unwrap_or(0.0);
        let pts_inercia = match delta_proy_vs_s1_pct {
            Some(dp) if dp <= -15.0 && d_s1_s2 >= -15.0 => 25,
            Some(dp) if dp <= -10.0 && d_s1_s2 >= -15.0 => 12,
            _ => 0,
        };
        let pts_hermanos = match sesgo_hermanos_s1 {
            Some(sh) if sh >= 20.0 => 25,
            Some(sh) if sh >= 10.0 => 12,
            _ => 0,
        };
        let pts_conteo = match delta_avanz_conteo {
            Some(dc) if dc >= 35.0 => 20,
            Some(dc) if dc >= 15.0 => 10,
            _ => 0,
        };
        let score_riesgo = pts_verde + pts_inercia + pts_hermanos + pts_conteo;

        // Score Sobreproyección (0..100)
        let pts_sp_verde = if ratio_verde.map(|r| r <= 1.8).unwrap_or(false)
            || verdes_pl.map(|v| v < 80.0).unwrap_or(false)
        {
            25
        } else if ratio_verde.map(|r| r <= 2.5).unwrap_or(false) {
            12
        } else {
            0
        };
        let pts_sp_salto = match delta_proy_vs_s1_pct {
            Some(dp) if dp >= 25.0 => 25,
            Some(dp) if dp >= 15.0 => 15,
            _ => 0,
        };
        let pts_sp_herm = match sesgo_hermanos_s1 {
            Some(sh) if sh <= -20.0 => 25,
            Some(sh) if sh <= -10.0 => 12,
            _ => 0,
        };
        let pts_sp_conteo = if delta_avanz_conteo.map(|dc| dc <= -25.0).unwrap_or(false)
            || (err_s1_val.map(|e| e >= 20.0).unwrap_or(false)
                && delta_proy_vs_s1_pct.map(|dp| dp >= 20.0).unwrap_or(false))
        {
            25
        } else if delta_avanz_conteo.map(|dc| dc <= -12.0).unwrap_or(false) {
            12
        } else {
            0
        };
        let score_sobreproy = (pts_sp_verde + pts_sp_salto + pts_sp_herm + pts_sp_conteo).min(100);
        let es_sobreproy = score_sobreproy >= 50 && score_sobreproy > score_riesgo;

        let nivel_alerta = if es_sobreproy {
            "SOBREPROY"
        } else if score_riesgo >= 55 {
            "ROJA"
        } else if score_riesgo >= 30 {
            "AMBAR"
        } else {
            "NORMAL"
        };

        let es_cola_destrabe = nivel_alerta == "ROJA"
            && (err_s1_val.map(|e| e >= 20.0).unwrap_or(false)
                || delta_verdes_conteo.map(|dv| dv <= -30.0).unwrap_or(false));

        let subtipo_alerta = match nivel_alerta {
            "SOBREPROY" => "AZUL_SOBREPROY",
            "ROJA" if es_cola_destrabe => "ROJA_COLA",
            "ROJA" => "ROJA_NUEVO",
            "AMBAR" => "AMBAR",
            _ => "NORMAL",
        };
        let score_efectivo = if es_sobreproy { score_sobreproy } else { score_riesgo };

        let mut partes = Vec::new();
        if es_sobreproy {
            if let Some(dp) = delta_proy_vs_s1_pct {
                if dp >= 15.0 { partes.push(format!("Proy salta {:+.0}% vs S-1", dp)); }
            }
            if let Some(rv) = ratio_verde {
                if rv <= 2.5 { partes.push(format!("Bajo Verde {:.1}x", rv)); }
            }
            if let Some(sh) = sesgo_hermanos_s1 {
                if sh <= -10.0 { partes.push(format!("Hermanos {:+.0}%", sh)); }
            }
            if let Some(dc) = delta_avanz_conteo {
                if dc <= -12.0 { partes.push(format!("Conteo cae {:.0}%", dc)); }
            }
            if err_s1_val.map(|e| e >= 20.0).unwrap_or(false)
                && delta_proy_vs_s1_pct.map(|dp| dp >= 20.0).unwrap_or(false)
            {
                partes.push("Posible doble conteo post-destrabe".to_string());
            }
        } else {
            if es_cola_destrabe {
                let mut raz = Vec::new();
                if let Some(e1) = err_s1_val {
                    if e1 >= 20.0 { raz.push(format!("S-1 ya {:+.0}%", e1)); }
                }
                if let Some(dv) = delta_verdes_conteo {
                    if dv <= -30.0 { raz.push(format!("Verdes {:.0}%", dv)); }
                }
                partes.push(format!("Cola ({})", raz.join(", ")));
            }
            if let Some(rv) = ratio_verde {
                if rv >= 3.0 { partes.push(format!("Stock Verde {:.1}x", rv)); }
            }
            if let Some(dp) = delta_proy_vs_s1_pct {
                if dp <= -10.0 { partes.push(format!("Caída Proy {:.0}% vs S-1", dp)); }
            }
            if let Some(sh) = sesgo_hermanos_s1 {
                if sh >= 10.0 { partes.push(format!("Hermanos {:+.0}%", sh)); }
            }
            if let Some(dc) = delta_avanz_conteo {
                if dc >= 15.0 { partes.push(format!("Salto Conteo {:+.0}%", dc)); }
            }
        }
        let diagnostico = if es_sobreproy {
            format!("Sobreproyección: {}", partes.join(" • "))
        } else if partes.is_empty() {
            "Sin anomalías".to_string()
        } else {
            partes.join(" • ")
        };

        rows.push(DestrabeRow {
            turno_key: format!("M{}-T{} ({})", mb, tb, vb),
            mod_base: mb.clone(),
            tur_base: tb.clone(),
            var_base: vb.clone(),
            tipo_base,
            programa,
            kg_proy_s,
            kg_real_s1,
            kg_real_s2,
            kg_real_s,
            kg_reforecast_1,
            verdes_pl,
            f12_pl,
            ratio_verde,
            delta_proy_vs_s1_pct,
            delta_real_s1_s2_pct,
            delta_avanz_conteo,
            delta_verdes_conteo,
            err_s1_pct: err_s1_val,
            sesgo_hermanos_s1,
            score_riesgo,
            score_sobreproy,
            score_efectivo,
            nivel_alerta: nivel_alerta.to_string(),
            subtipo_alerta: subtipo_alerta.to_string(),
            es_cola_destrabe,
            es_sobreproy,
            diagnostico,
        });
    }

    rows.sort_by(|a, b| {
        b.score_efectivo
            .cmp(&a.score_efectivo)
            .then_with(|| b.kg_proy_s.partial_cmp(&a.kg_proy_s).unwrap_or(std::cmp::Ordering::Equal))
    });
    rows
}

pub fn build_destrabe_view(bundle: &BundleRoot, filters: &FilterState) -> DestrabeViewResponse {
    let all = compute_destrabe_all(bundle, &filters.campana, filters.semana);
    let mods_grupo = expandir_grupos_modulos(&filters.grupo);

    let rows: Vec<DestrabeRow> = all
        .into_iter()
        .filter(|r| {
            if !cumple_filtro_breeder(&r.programa, &filters.breeder) {
                return false;
            }
            if !mods_grupo.is_empty() && !mods_grupo.contains(&r.mod_base) {
                return false;
            }
            if !filters.modulo.is_empty()
                && !filters.modulo.iter().any(|m| modulo_base_str(m) == r.mod_base)
            {
                return false;
            }
            if !filters.turno.is_empty()
                && !filters.turno.iter().any(|t| turno_base_str(t) == r.tur_base)
            {
                return false;
            }
            if !filters.variedad.is_empty()
                && !filters.variedad.iter().any(|v| limpiar_variedad(v) == r.var_base)
            {
                return false;
            }
            true
        })
        .collect();

    let mut roja_nuevo = 0;
    let mut roja_cola = 0;
    let mut ambar = 0;
    let mut sobreproy = 0;
    let mut normal = 0;
    let mut kg_proy_en_alerta = 0.0;

    for r in &rows {
        match r.subtipo_alerta.as_str() {
            "ROJA_NUEVO" => {
                roja_nuevo += 1;
                kg_proy_en_alerta += r.kg_proy_s;
            }
            "ROJA_COLA" => {
                roja_cola += 1;
                kg_proy_en_alerta += r.kg_proy_s;
            }
            "AMBAR" => {
                ambar += 1;
                kg_proy_en_alerta += r.kg_proy_s;
            }
            "AZUL_SOBREPROY" => {
                sobreproy += 1;
                kg_proy_en_alerta += r.kg_proy_s;
            }
            _ => normal += 1,
        }
    }

    let sel_row = if !filters.turno_destrabe.trim().is_empty() {
        rows.iter()
            .find(|r| r.turno_key == filters.turno_destrabe)
            .or_else(|| rows.first())
    } else {
        rows.first()
    };

    let diagnostico = if let Some(r) = sel_row {
        let m_sel = &r.mod_base;
        let t_sel = &r.tur_base;
        let v_sel = &r.var_base;

        let mut fr_sem: HashMap<i32, (f64, f64, f64, f64, usize)> = HashMap::new();
        for cf in &bundle.conteo_fruta {
            if cf.campana != filters.campana {
                continue;
            }
            if modulo_base_str(&cf.modulo) == *m_sel
                && turno_base_str(&cf.turno) == *t_sel
                && limpiar_variedad(&cf.variedad) == *v_sel
            {
                let e = fr_sem.entry(cf.semana).or_insert((0.0, 0.0, 0.0, 0.0, 0));
                e.0 += cf.fase1_pl;
                e.1 += cf.fase2_pl;
                e.2 += cf.cremas_pl + cf.maduras_pl;
                e.3 += cf.verdes_pl;
                e.4 += 1;
            }
        }
        let mut pr_sem: HashMap<i32, f64> = HashMap::new();
        for p in &bundle.proyecciones {
            if p.campana != filters.campana || p.semana < 40 {
                continue;
            }
            if modulo_base_str(&p.modulo) == *m_sel
                && turno_base_str(&p.turno) == *t_sel
                && limpiar_variedad(&p.variedad) == *v_sel
            {
                *pr_sem.entry(p.semana).or_insert(0.0) += p.proyeccion;
            }
        }
        let mut cs_sem: HashMap<i32, f64> = HashMap::new();
        for c in &bundle.cosecha {
            if c.campana != filters.campana || c.es_testblock || c.semana < 40 {
                continue;
            }
            if modulo_base_str(&c.modulo) == *m_sel
                && turno_base_str(&c.turno) == *t_sel
                && limpiar_variedad(&c.variedad) == *v_sel
            {
                *cs_sem.entry(c.semana).or_insert(0.0) += c.kg_total;
            }
        }
        let mut sems_ev: std::collections::BTreeSet<i32> = std::collections::BTreeSet::new();
        for &s in fr_sem.keys().chain(pr_sem.keys()).chain(cs_sem.keys()) {
            sems_ev.insert(s);
        }
        let evolucion: Vec<DestrabeEvolRow> = sems_ev
            .into_iter()
            .map(|s| {
                let (f1, f2, cm, ve, n) = fr_sem.get(&s).copied().unwrap_or((0.0, 0.0, 0.0, 0.0, 0));
                let div = n.max(1) as f64;
                DestrabeEvolRow {
                    semana: s,
                    fase1: (f1 / div * 10.0).round() / 10.0,
                    fase2: (f2 / div * 10.0).round() / 10.0,
                    crema_mad: (cm / div * 10.0).round() / 10.0,
                    verdes: (ve / div * 10.0).round() / 10.0,
                    kg_proy: pr_sem.get(&s).copied().unwrap_or(0.0).round(),
                    kg_real: cs_sem.get(&s).copied().unwrap_or(0.0).round(),
                }
            })
            .collect();

        let m_num = m_sel.parse::<i32>().unwrap_or(0);
        let zona_clima = if matches!(m_num, 1..=5 | 13 | 14) {
            "Filtrado 7".to_string()
        } else {
            "Filtrado 9".to_string()
        };
        let mut t_zona: HashMap<i32, f64> = HashMap::new();
        for cl in &bundle.clima {
            if cl.zona == zona_clima && cl.variable.eq_ignore_ascii_case("Temperatura promedio") {
                t_zona.insert(cl.semana, cl.valor);
            }
        }
        let mut mad_acc: HashMap<i32, (Vec<f64>, Vec<f64>)> = HashMap::new();
        for cm in &bundle.curvas_maduracion {
            if cm.campaign == 2026 && cm.module.trim() == m_sel.as_str() {
                let e = mad_acc.entry(cm.trial_start_week).or_default();
                if cm.state == "VERDE" {
                    e.0.push(cm.sojourn_days);
                } else if cm.state == "INICIO FASE 1" {
                    e.1.push(cm.sojourn_days);
                }
            }
        }
        let mut mad_wks: Vec<i32> = mad_acc.keys().copied().collect();
        mad_wks.sort();
        let maduracion: Vec<DestrabeMadRow> = mad_wks
            .into_iter()
            .map(|w| {
                let (vs, fs) = mad_acc.get(&w).unwrap();
                let verde = if !vs.is_empty() {
                    Some((vs.iter().sum::<f64>() / vs.len() as f64 * 10.0).round() / 10.0)
                } else {
                    None
                };
                let fase1 = if !fs.is_empty() {
                    Some((fs.iter().sum::<f64>() / fs.len() as f64 * 10.0).round() / 10.0)
                } else {
                    None
                };
                let verde_f1 = match (verde, fase1) {
                    (Some(a), Some(b)) => Some(((a + b) * 10.0).round() / 10.0),
                    _ => None,
                };
                let t_vals: Vec<f64> = (w + 1..=w + 3)
                    .filter_map(|sw| t_zona.get(&sw).copied())
                    .collect();
                let temp_prom = if !t_vals.is_empty() {
                    Some((t_vals.iter().sum::<f64>() / t_vals.len() as f64 * 10.0).round() / 10.0)
                } else {
                    None
                };
                DestrabeMadRow {
                    trial_start_week: w,
                    verde,
                    fase1,
                    verde_f1,
                    temp_prom,
                }
            })
            .collect();

        DestrabeDiagnosticoDto {
            turno_key: r.turno_key.clone(),
            modulo: m_sel.clone(),
            zona_clima,
            evolucion,
            maduracion,
            reforecast: [r.kg_real_s1, r.kg_proy_s, r.kg_reforecast_1, r.kg_real_s],
        }
    } else {
        DestrabeDiagnosticoDto::default()
    };

    DestrabeViewResponse {
        kpis: DestrabeKpis {
            total_turnos: rows.len(),
            roja_nuevo,
            roja_cola,
            ambar,
            sobreproy,
            normal,
            kg_proy_en_alerta: (kg_proy_en_alerta * 10.0).round() / 10.0,
        },
        rows,
        diagnostico,
    }
}
