use serde::Serialize;
use std::collections::{HashMap, HashSet};

use crate::engines::auditoria_f2::{
    calcular_total_organos_acp, ConcurrenciaRow, CosechableNoProgRow, DuplicidadRow,
    ErrorDigitacionRow, MalaEvaluacionRow, PlantasTotalesRow,
};
use crate::engines::validacion_f1::{FaltanteRow, FueraFechaRow};
use crate::models::{ConteoBdRow, KpiCard, MasterFilters, ProgramacionRow, RegistroErrorRow};

#[derive(Debug, Clone, Serialize)]
pub struct ResumenEvaluadorRow {
    pub dni: String,
    pub evaluador: String,
    pub modulos: String,
    pub puntos_evaluados: usize,
    pub total_organos: f64,
    pub err_digitacion: usize,
    pub err_mala_eval: usize,
    pub err_duplicidad: usize,
    pub err_fuera_fecha: usize,
    pub err_faltante: usize,
    pub err_ubicacion: usize,
    pub err_plantas_totales: usize,
    pub err_concurrencia: usize,
    pub err_cosechables: usize,
    pub err_registro_hist: usize,
    pub total_errores: usize,
    pub tasa_error_pct: f64,
    pub estado: String,
}

#[derive(Debug, Clone, Serialize)]
pub struct RankingEvaluadorRow {
    pub posicion: usize,
    pub dni: String,
    pub evaluador: String,
    pub modulos: String,
    pub puntos_flores: usize,
    pub puntos_fases: usize,
    pub total_puntos: usize,
    pub total_organos: f64,
    pub prom_organos_pto: f64,
}

#[derive(Debug, Clone, Serialize)]
pub struct EvaluadoresPayload {
    pub kpis: Vec<KpiCard>,
    pub resumen: Vec<ResumenEvaluadorRow>,
    pub ranking: Vec<RankingEvaluadorRow>,
    pub registro_originales: Vec<RegistroErrorRow>,
}

#[allow(clippy::too_many_arguments)]
pub fn calcular_evaluadores(
    datos: &[ConteoBdRow],
    _prog: &[ProgramacionRow],
    dig: &[ErrorDigitacionRow],
    mala: &[MalaEvaluacionRow],
    dup: &[DuplicidadRow],
    plantas_tot: &[PlantasTotalesRow],
    concurrencia: &[ConcurrenciaRow],
    cosech_no_prog: &[CosechableNoProgRow],
    ff: &[FueraFechaRow],
    faltante: &[FaltanteRow],
    registro_errores: &[RegistroErrorRow],
    filters: &MasterFilters,
) -> EvaluadoresPayload {
    let sem_filtro = filters.semana;
    struct Acc {
        dni: String,
        nombre: String,
        modulos: HashSet<String>,
        pts_flores: usize,
        pts_fases: usize,
        tot_organos: f64,
        // Conjuntos deduplicados que combinan errores vivos + historial inmutable (`registro_errores`)
        // para que los errores ya corregidos sigan reflejándose en el Consolidado de Errores del evaluador.
        dig_keys: HashSet<String>,
        mala_keys: HashSet<String>,
        dup_keys: HashSet<String>,
        ff_keys: HashSet<String>,
        falt_keys: HashSet<String>,
        ubic_keys: HashSet<String>,
        pt_keys: HashSet<String>,
        conc_keys: HashSet<String>,
        cosech_keys: HashSet<String>,
        err_hist: usize,
    }

    let mut map: HashMap<String, Acc> = HashMap::new();
    fn get_or_insert<'a>(map: &'a mut HashMap<String, Acc>, dni: &str, nom: &str, m: &str) -> &'a mut Acc {
        let key = if dni.is_empty() { nom.to_string() } else { dni.to_string() };
        let e = map.entry(key).or_insert_with(|| Acc {
            dni: dni.to_string(),
            nombre: if nom.is_empty() { dni.to_string() } else { nom.to_string() },
            modulos: HashSet::new(),
            pts_flores: 0,
            pts_fases: 0,
            tot_organos: 0.0,
            dig_keys: HashSet::new(),
            mala_keys: HashSet::new(),
            dup_keys: HashSet::new(),
            ff_keys: HashSet::new(),
            falt_keys: HashSet::new(),
            ubic_keys: HashSet::new(),
            pt_keys: HashSet::new(),
            conc_keys: HashSet::new(),
            cosech_keys: HashSet::new(),
            err_hist: 0,
        });
        if e.nombre.is_empty() && !nom.is_empty() {
            e.nombre = nom.to_string();
        }
        if !m.is_empty() {
            e.modulos.insert(m.to_string());
        }
        e
    }

    let lab_key = |s: &str| -> &'static str {
        if s.to_lowercase().contains("flor") { "FL" } else { "FA" }
    };

    for r in datos {
        let dni = r.dni.as_deref().unwrap_or("");
        let nom = r.nombres.as_deref().unwrap_or("");
        let m = r.modulo_norm();
        let e = get_or_insert(&mut map, dni, nom, &m);
        if r.es_flores() {
            e.pts_flores += 1;
        } else {
            e.pts_fases += 1;
        }
        e.tot_organos += calcular_total_organos_acp(r, r.es_flores());
    }

    for d in dig {
        let e = get_or_insert(&mut map, &d.dni, &d.nombres, &d.modulo);
        e.dig_keys.insert(format!(
            "{}|{}|{}|{}|{}",
            d.modulo,
            d.turno,
            d.valvula,
            d.punto,
            lab_key(&d.labor)
        ));
    }
    for m in mala {
        for dni_part in m.dni.split('/') {
            let d = dni_part.trim();
            if !d.is_empty() && d != "-" {
                let e = get_or_insert(&mut map, d, &m.nombres, &m.modulo);
                e.mala_keys.insert(format!(
                    "{}|{}|{}|{}",
                    m.modulo,
                    m.turno,
                    m.valvula,
                    lab_key(&m.labor)
                ));
            }
        }
    }
    for d in dup {
        let e = get_or_insert(&mut map, &d.dni, &d.nombres, &d.modulo);
        e.dup_keys.insert(format!(
            "{}|{}|{}|{}|{}|{}",
            d.modulo,
            d.turno,
            d.valvula,
            crate::norm::normalizar_variedad_clave(&d.variedad),
            d.punto,
            lab_key(&d.labor)
        ));
    }
    for pt in plantas_tot {
        let e = get_or_insert(&mut map, &pt.dni, &pt.nombres, &pt.modulo);
        e.pt_keys.insert(format!(
            "{}|{}|{}|{}|{}",
            pt.modulo,
            pt.turno,
            pt.valvula,
            crate::norm::normalizar_variedad_clave(&pt.variedad),
            pt.punto
        ));
    }
    for c in concurrencia {
        let e = get_or_insert(&mut map, &c.dni, &c.nombres, &c.first_modulo);
        e.conc_keys.insert(format!(
            "{}|{}|{}|{:.0}",
            c.fecha,
            lab_key(&c.labor),
            c.estadio,
            c.valor_repetido
        ));
    }
    for cs in cosech_no_prog {
        let e = get_or_insert(&mut map, &cs.dni, &cs.nombres, &cs.modulo);
        e.cosech_keys.insert(format!(
            "{}|{}|{}|{}|{}",
            cs.modulo,
            cs.turno,
            cs.valvula,
            crate::norm::normalizar_variedad_clave(&cs.variedad),
            cs.punto
        ));
    }
    for f in ff {
        let e = get_or_insert(&mut map, &f.dni, &f.nombres, &f.modulo);
        e.ff_keys.insert(format!(
            "{}|{}|{}|{}",
            f.modulo,
            f.turno,
            f.valvula,
            lab_key(&f.labor)
        ));
    }
    for ft in faltante {
        let e = get_or_insert(&mut map, &ft.dni_programado, &ft.evaluador_programado, &ft.modulo);
        e.falt_keys.insert(format!(
            "{}|{}|{}|{}|{}",
            ft.modulo,
            ft.turno,
            ft.valvula,
            crate::norm::normalizar_variedad_clave(&ft.variedad),
            lab_key(&ft.labor)
        ));
    }

    let dia_filtro_norm = filters
        .dia
        .as_deref()
        .and_then(|d| crate::norm::normalizar_dia_es(d))
        .map(|s| s.to_lowercase());
    let mod_filtro_norm = filters
        .modulo
        .as_deref()
        .map(|m| m.trim().to_string())
        .filter(|s| !s.is_empty() && !s.eq_ignore_ascii_case("todos"));
    let var_filtro_key = filters
        .variedad
        .as_deref()
        .map(crate::norm::normalizar_variedad_clave)
        .filter(|s| !s.is_empty());
    let trab_filtro_low = filters
        .trabajador
        .as_deref()
        .map(|t| t.trim().to_lowercase())
        .filter(|s| !s.is_empty() && s != "todos");
    let trab_dni_only: Option<String> = trab_filtro_low.as_ref().map(|t| {
        t.split('-')
            .next()
            .unwrap_or(t)
            .trim()
            .to_string()
    });
    let lab_filtro_low = filters
        .labor
        .as_deref()
        .map(|l| l.trim().to_lowercase())
        .filter(|s| !s.is_empty() && s != "todas" && s != "todos");

    let reg_match_filters = |r: &RegistroErrorRow| -> bool {
        if let Some(s) = sem_filtro {
            if r.semana_num != Some(s) {
                return false;
            }
        }
        if let Some(ref df) = dia_filtro_norm {
            let rd = crate::norm::extraer_solo_fecha(&r.fecha).map(|d| {
                use chrono::Datelike;
                match d.weekday() {
                    chrono::Weekday::Mon => "lunes",
                    chrono::Weekday::Tue => "martes",
                    chrono::Weekday::Wed => "miércoles",
                    chrono::Weekday::Thu => "jueves",
                    chrono::Weekday::Fri => "viernes",
                    chrono::Weekday::Sat => "sábado",
                    chrono::Weekday::Sun => "domingo",
                }
            });
            if rd != Some(df.as_str()) {
                return false;
            }
        }
        if let Some(ref mf) = mod_filtro_norm {
            let rm = crate::norm::normalizar_modulo_acp(&r.modulo, r.turno);
            let mf_n = crate::norm::normalizar_modulo_acp(mf, None);
            if rm != mf_n && r.modulo.trim() != mf.as_str() {
                return false;
            }
        }
        if let Some(tf) = filters.turno {
            if r.turno != Some(tf) {
                return false;
            }
        }
        if let Some(vf) = filters.valvula {
            if r.valvula != Some(vf) {
                return false;
            }
        }
        if let Some(ref vk) = var_filtro_key {
            if crate::norm::normalizar_variedad_clave(&r.variedad) != *vk {
                return false;
            }
        }
        if let Some(ref tl) = trab_filtro_low {
            let d_ok = trab_dni_only
                .as_deref()
                .map(|d| !d.is_empty() && r.dni.trim().eq_ignore_ascii_case(d))
                .unwrap_or(false);
            let n_ok = r.nombres.to_lowercase().contains(tl)
                || format!("{} - {}", r.dni.trim(), r.nombres.trim())
                    .to_lowercase()
                    .contains(tl);
            if !d_ok && !n_ok {
                return false;
            }
        }
        if let Some(ref lf) = lab_filtro_low {
            let wants_fl = lf.contains("flor");
            let is_fl = r.labor.to_lowercase().contains("flor");
            if wants_fl != is_fl {
                return false;
            }
        }
        true
    };

    let mut reg_filtrado: Vec<RegistroErrorRow> = crate::data_store::deduplicar_registro_errores(
        registro_errores
            .iter()
            .filter(|r| reg_match_filters(r))
            .cloned()
            .collect(),
    );
    let mut seen_reg: HashSet<String> = HashSet::new();
    let cat_bucket = |s: &str| -> &'static str {
        let low = s.to_lowercase();
        if low.contains("digitaci") {
            "DIG"
        } else if low.contains("mala eval") {
            "MALA"
        } else if low.contains("duplic") {
            "DUP"
        } else if low.contains("plantas") || low.contains("censo") {
            "PT"
        } else if low.contains("concurrencia") {
            "CONC"
        } else if low.contains("cosechable") {
            "COS"
        } else if low.contains("fuera") {
            "FF"
        } else if low.contains("faltante") || low.contains("secuencia") {
            "FALT"
        } else {
            "OTRO"
        }
    };
    for re in &reg_filtrado {
        // Ignorar eventos de líderes (LIDER:...) o restauraciones al consolidar por evaluador
        if re.dni.to_uppercase().starts_with("LIDER:") {
            continue;
        }
        let cat_low = re.categoria_error.to_lowercase();
        if cat_low.contains("restauraci") {
            continue;
        }
        let e = get_or_insert(&mut map, &re.dni, &re.nombres, &re.modulo);
        e.err_hist += 1;
        let t = re.turno.unwrap_or(0);
        let v = re.valvula.unwrap_or(0);
        let pto = re.punto.unwrap_or(0);
        let lk = lab_key(&re.labor);
        let b = cat_bucket(&re.categoria_error);
        let pto_k = if matches!(b, "DIG" | "DUP" | "PT" | "COS") { pto } else { 0 };
        if b == "DUP" || b == "PT" || b == "COS" {
            let vk = crate::norm::normalizar_variedad_clave(&re.variedad);
            seen_reg.insert(format!("{}|{}|{}|{}|{}|{}|{}|{}", re.dni.trim(), re.modulo.trim(), t, v, vk, pto_k, lk, b));
        } else if b == "CONC" {
            seen_reg.insert(format!("{}|{}|{}|{}|CONC", re.dni.trim(), re.fecha.trim(), lk, re.valores_originales.trim()));
        } else {
            seen_reg.insert(format!("{}|{}|{}|{}|{}|{}|{}", re.dni.trim(), re.modulo.trim(), t, v, pto_k, lk, b));
        }
        if cat_low.contains("digitaci") {
            e.dig_keys.insert(format!("{}|{}|{}|{}|{}", re.modulo, t, v, pto, lk));
        } else if cat_low.contains("mala eval") {
            e.mala_keys.insert(format!("{}|{}|{}|{}", re.modulo, t, v, lk));
        } else if cat_low.contains("duplic") {
            e.dup_keys.insert(format!(
                "{}|{}|{}|{}|{}|{}",
                re.modulo,
                t,
                v,
                crate::norm::normalizar_variedad_clave(&re.variedad),
                pto,
                lk
            ));
        } else if cat_low.contains("fuera") {
            e.ff_keys.insert(format!("{}|{}|{}|{}", re.modulo, t, v, lk));
        } else if cat_low.contains("faltante") || cat_low.contains("secuencia") {
            e.falt_keys.insert(format!(
                "{}|{}|{}|{}|{}",
                re.modulo,
                t,
                v,
                crate::norm::normalizar_variedad_clave(&re.variedad),
                lk
            ));
        } else if cat_low.contains("plantas") || cat_low.contains("censo") {
            e.pt_keys.insert(format!(
                "{}|{}|{}|{}|{}",
                re.modulo,
                t,
                v,
                crate::norm::normalizar_variedad_clave(&re.variedad),
                pto
            ));
        } else if cat_low.contains("concurrencia") {
            e.conc_keys.insert(format!("{}|{}|{}", re.fecha.trim(), lk, re.valores_originales.trim()));
        } else if cat_low.contains("cosechable") {
            e.cosech_keys.insert(format!(
                "{}|{}|{}|{}|{}",
                re.modulo,
                t,
                v,
                crate::norm::normalizar_variedad_clave(&re.variedad),
                pto
            ));
        } else if cat_low.contains("ubicaci") || cat_low.contains("envío") || cat_low.contains("envio") {
            e.ubic_keys.insert(format!("{}|{}|{}|{}|{}", re.modulo, t, v, pto, lk));
        }
    }

    // Agregar errores activos pendientes al listado de `registro_originales` para que UI y Excel cuadren 1:1 con Consolidado
    let ts_now = crate::norm::now_lima().format("%Y-%m-%d %H:%M:%S").to_string();
    for d in dig {
        let k = format!("{}|{}|{}|{}|{}|{}|DIG", d.dni.trim(), d.modulo.trim(), d.turno, d.valvula, d.punto, lab_key(&d.labor));
        if seen_reg.insert(k) {
            reg_filtrado.push(RegistroErrorRow {
                id_error: String::new(),
                fecha_hora_registro: ts_now.clone(),
                semana_num: sem_filtro,
                semana: d.semana.clone(),
                fecha: d.fecha.clone(),
                dni: d.dni.clone(),
                nombres: d.nombres.clone(),
                modulo: d.modulo.clone(),
                turno: Some(d.turno),
                valvula: Some(d.valvula),
                variedad: d.variedad.clone(),
                punto: Some(d.punto),
                labor: d.labor.clone(),
                categoria_error: "Error de Digitación".to_string(),
                severidad: d.severidad.clone(),
                detalle_error_original: d.detalle.clone(),
                valores_originales: format!("Muestra: {:.0} | Total: {:.0} ({:.1}/pl)", d.muestra, d.total_organos, d.org_por_planta),
                valores_corregidos: "Pendiente de revisión".to_string(),
                observacion_datos: String::new(),
                estado_error: "Pendiente de revisión (activo)".to_string(),
            });
        }
    }
    for m in mala {
        for dni_part in m.dni.split('/') {
            let dp = dni_part.trim();
            if dp.is_empty() || dp == "-" { continue; }
            let k = format!("{}|{}|{}|{}|0|{}|MALA", dp, m.modulo.trim(), m.turno, m.valvula, lab_key(&m.labor));
            if seen_reg.insert(k) {
                reg_filtrado.push(RegistroErrorRow {
                    id_error: String::new(),
                    fecha_hora_registro: ts_now.clone(),
                    semana_num: sem_filtro,
                    semana: m.semana.clone(),
                    fecha: m.fecha.clone(),
                    dni: dp.to_string(),
                    nombres: m.nombres.clone(),
                    modulo: m.modulo.clone(),
                    turno: Some(m.turno),
                    valvula: Some(m.valvula),
                    variedad: m.variedad.clone(),
                    punto: None,
                    labor: m.labor.clone(),
                    categoria_error: "Mala Evaluación".to_string(),
                    severidad: m.severidad.clone(),
                    detalle_error_original: m.detalle.clone(),
                    valores_originales: format!("Actual: {:.1}/pl vs Ant: {:.1}/pl", m.prom_actual, m.prom_anterior),
                    valores_corregidos: "Pendiente de revisión".to_string(),
                    observacion_datos: String::new(),
                    estado_error: "Pendiente de revisión (activo)".to_string(),
                });
            }
        }
    }
    for d in dup {
        let vk = crate::norm::normalizar_variedad_clave(&d.variedad);
        let k = format!("{}|{}|{}|{}|{}|{}|{}|DUP", d.dni.trim(), d.modulo.trim(), d.turno, d.valvula, vk, d.punto, lab_key(&d.labor));
        if seen_reg.insert(k) {
            reg_filtrado.push(RegistroErrorRow {
                id_error: String::new(),
                fecha_hora_registro: ts_now.clone(),
                semana_num: sem_filtro,
                semana: d.semana.clone(),
                fecha: d.fecha.clone(),
                dni: d.dni.clone(),
                nombres: d.nombres.clone(),
                modulo: d.modulo.clone(),
                turno: Some(d.turno),
                valvula: Some(d.valvula),
                variedad: d.variedad.clone(),
                punto: Some(d.punto),
                labor: d.labor.clone(),
                categoria_error: "Duplicidad".to_string(),
                severidad: d.severidad.clone(),
                detalle_error_original: d.dictamen.clone(),
                valores_originales: format!("Total: {:.0} ({} repeticiones)", d.total_organos, d.repeticiones),
                valores_corregidos: "Pendiente de revisión".to_string(),
                observacion_datos: String::new(),
                estado_error: "Pendiente de revisión (activo)".to_string(),
            });
        }
    }
    for pt in plantas_tot {
        let vk = crate::norm::normalizar_variedad_clave(&pt.variedad);
        let k = format!("{}|{}|{}|{}|{}|{}|{}|PT", pt.dni.trim(), pt.modulo.trim(), pt.turno, pt.valvula, vk, pt.punto, lab_key(&pt.labor));
        if seen_reg.insert(k) {
            reg_filtrado.push(RegistroErrorRow {
                id_error: String::new(),
                fecha_hora_registro: ts_now.clone(),
                semana_num: sem_filtro,
                semana: pt.semana.clone(),
                fecha: pt.fecha.clone(),
                dni: pt.dni.clone(),
                nombres: pt.nombres.clone(),
                modulo: pt.modulo.clone(),
                turno: Some(pt.turno),
                valvula: Some(pt.valvula),
                variedad: pt.variedad.clone(),
                punto: Some(pt.punto),
                labor: pt.labor.clone(),
                categoria_error: "Plantas".to_string(),
                severidad: pt.severidad.clone(),
                detalle_error_original: pt.detalle.clone(),
                valores_originales: format!("Prod: {:.0} | No Prod: {:.0} | Total: {:.0} (Censo {:.0}–{:.0})", pt.plantas_productivas, pt.plantas_no_productivas, pt.suma_plantas, pt.min_censo, pt.max_censo),
                valores_corregidos: "Pendiente de revisión".to_string(),
                observacion_datos: String::new(),
                estado_error: "Pendiente de revisión (activo)".to_string(),
            });
        }
    }
    for c in concurrencia {
        let val_orig_c = format!("{}: valor {:.0} en {} válvulas ({} ptos)", c.estadio, c.valor_repetido, c.n_valvulas, c.n_puntos);
        let k = format!("{}|{}|{}|{}|CONC", c.dni.trim(), c.fecha.trim(), lab_key(&c.labor), val_orig_c);
        if seen_reg.insert(k) {
            reg_filtrado.push(RegistroErrorRow {
                id_error: String::new(),
                fecha_hora_registro: ts_now.clone(),
                semana_num: sem_filtro,
                semana: c.semana.clone(),
                fecha: c.fecha.clone(),
                dni: c.dni.clone(),
                nombres: c.nombres.clone(),
                modulo: c.modulo.clone(),
                turno: None,
                valvula: None,
                variedad: String::new(),
                punto: None,
                labor: c.labor.clone(),
                categoria_error: "Concurrencia de Datos".to_string(),
                severidad: c.severidad.clone(),
                detalle_error_original: c.detalle.clone(),
                valores_originales: val_orig_c,
                valores_corregidos: "Pendiente de revisión".to_string(),
                observacion_datos: String::new(),
                estado_error: "Pendiente de revisión (activo)".to_string(),
            });
        }
    }
    for cs in cosech_no_prog {
        let vk = crate::norm::normalizar_variedad_clave(&cs.variedad);
        let k = format!("{}|{}|{}|{}|{}|{}|{}|COS", cs.dni.trim(), cs.modulo.trim(), cs.turno, cs.valvula, vk, cs.punto, lab_key(&cs.labor));
        if seen_reg.insert(k) {
            reg_filtrado.push(RegistroErrorRow {
                id_error: String::new(),
                fecha_hora_registro: ts_now.clone(),
                semana_num: sem_filtro,
                semana: cs.semana.clone(),
                fecha: cs.fecha.clone(),
                dni: cs.dni.clone(),
                nombres: cs.nombres.clone(),
                modulo: cs.modulo.clone(),
                turno: Some(cs.turno),
                valvula: Some(cs.valvula),
                variedad: cs.variedad.clone(),
                punto: Some(cs.punto),
                labor: cs.labor.clone(),
                categoria_error: "Bayas Cosechables No Programadas".to_string(),
                severidad: cs.severidad.clone(),
                detalle_error_original: cs.detalle.clone(),
                valores_originales: format!("Bayas Cosechables: {:.0} ({})", cs.bayas_cosechables, cs.dia),
                valores_corregidos: "Pendiente de revisión".to_string(),
                observacion_datos: String::new(),
                estado_error: "Pendiente de revisión (activo)".to_string(),
            });
        }
    }
    for f in ff {
        let k = format!("{}|{}|{}|{}|0|{}|FF", f.dni.trim(), f.modulo.trim(), f.turno, f.valvula, lab_key(&f.labor));
        if seen_reg.insert(k) {
            reg_filtrado.push(RegistroErrorRow {
                id_error: String::new(),
                fecha_hora_registro: ts_now.clone(),
                semana_num: sem_filtro,
                semana: f.semana.clone(),
                fecha: f.fecha_eval.clone(),
                dni: f.dni.clone(),
                nombres: f.nombres.clone(),
                modulo: f.modulo.clone(),
                turno: Some(f.turno),
                valvula: Some(f.valvula),
                variedad: f.variedad.clone(),
                punto: None,
                labor: f.labor.clone(),
                categoria_error: "Fuera de Fecha".to_string(),
                severidad: "Media".to_string(),
                detalle_error_original: format!("{} ({})", f.motivo, f.retraso_txt),
                valores_originales: format!("Prog: {} | Subida: {}", f.fecha_programada, f.fecha_subida),
                valores_corregidos: "No aplica (retraso de subida)".to_string(),
                observacion_datos: "Fuera de fecha".to_string(),
                estado_error: "Detectado en auditoría".to_string(),
            });
        }
    }
    for ft in faltante {
        let vk = crate::norm::normalizar_variedad_clave(&ft.variedad);
        let k = format!(
            "{}|{}|{}|{}|{}|{}|FALT",
            ft.dni_programado.trim(),
            ft.modulo.trim(),
            ft.turno,
            ft.valvula,
            vk,
            lab_key(&ft.labor)
        );
        if seen_reg.insert(k) {
            let cat_lbl = if ft.estado.to_lowercase().contains("secuencia") {
                "Secuencia Incompleta".to_string()
            } else {
                format!("Faltante ({})", ft.estado)
            };
            reg_filtrado.push(RegistroErrorRow {
                id_error: String::new(),
                fecha_hora_registro: ts_now.clone(),
                semana_num: sem_filtro,
                semana: ft.semana.clone(),
                fecha: ft.fecha_programada.clone(),
                dni: ft.dni_programado.clone(),
                nombres: ft.evaluador_programado.clone(),
                modulo: ft.modulo.clone(),
                turno: Some(ft.turno),
                valvula: Some(ft.valvula),
                variedad: ft.variedad.clone(),
                punto: None,
                labor: ft.labor.clone(),
                categoria_error: cat_lbl,
                severidad: if ft.estado.to_lowercase().contains("no ejecutada") {
                    "Alta (Error)".to_string()
                } else {
                    "Media".to_string()
                },
                detalle_error_original: format!(
                    "{} · Prog: {} ptos, Ejec: {} ptos, Falt: {} ptos",
                    ft.estado, ft.pts_programados, ft.pts_ejecutados, ft.pts_faltantes
                ),
                valores_originales: format!(
                    "Prog: {} | Ejec: {} | Falt: {}",
                    ft.pts_programados, ft.pts_ejecutados, ft.pts_faltantes
                ),
                valores_corregidos: "Pendiente de revisión".to_string(),
                observacion_datos: ft.estado.clone(),
                estado_error: "Pendiente de revisión (activo)".to_string(),
            });
        }
    }
    // Filtrar filas internas (LIDER / Restauración) para que el listado en pantalla coincida 1:1 con Consolidado
    reg_filtrado.retain(|r| {
        !r.dni.to_uppercase().starts_with("LIDER:")
            && !r.categoria_error.to_lowercase().contains("restauraci")
    });

    let mut resumen: Vec<ResumenEvaluadorRow> = Vec::with_capacity(map.len());
    let mut ranking: Vec<RankingEvaluadorRow> = Vec::with_capacity(map.len());

    for acc in map.into_values() {
        let mut mods: Vec<String> = acc.modulos.into_iter().collect();
        mods.sort();
        let mod_str = mods.join(", ");
        let total_pts = acc.pts_flores + acc.pts_fases;
        let err_dig = acc.dig_keys.len();
        let err_mala = acc.mala_keys.len();
        let err_dup = acc.dup_keys.len();
        let err_ff = acc.ff_keys.len();
        let err_falt = acc.falt_keys.len();
        let err_ubic = acc.ubic_keys.len();
        let err_pt = acc.pt_keys.len();
        let err_conc = acc.conc_keys.len();
        let err_cos = acc.cosech_keys.len();
        let total_err = err_dig + err_mala + err_dup + err_ff + err_falt + err_ubic + err_pt + err_conc + err_cos;
        let tasa = if total_pts > 0 {
            ((total_err as f64 / total_pts as f64) * 1000.0).round() / 10.0
        } else {
            0.0
        };
        let estado = if total_err == 0 {
            "Sin incidencias"
        } else if tasa <= 10.0 {
            "Aceptable"
        } else if tasa <= 25.0 {
            "Observar"
        } else {
            "Crítico"
        };

        resumen.push(ResumenEvaluadorRow {
            dni: acc.dni.clone(),
            evaluador: acc.nombre.clone(),
            modulos: mod_str.clone(),
            puntos_evaluados: total_pts,
            total_organos: acc.tot_organos.round(),
            err_digitacion: err_dig,
            err_mala_eval: err_mala,
            err_duplicidad: err_dup,
            err_fuera_fecha: err_ff,
            err_faltante: err_falt,
            err_ubicacion: err_ubic,
            err_plantas_totales: err_pt,
            err_concurrencia: err_conc,
            err_cosechables: err_cos,
            err_registro_hist: acc.err_hist,
            total_errores: total_err,
            tasa_error_pct: tasa,
            estado: estado.to_string(),
        });

        ranking.push(RankingEvaluadorRow {
            posicion: 0,
            dni: acc.dni,
            evaluador: acc.nombre,
            modulos: mod_str,
            puntos_flores: acc.pts_flores,
            puntos_fases: acc.pts_fases,
            total_puntos: total_pts,
            total_organos: acc.tot_organos.round(),
            prom_organos_pto: if total_pts > 0 {
                (acc.tot_organos / total_pts as f64 * 10.0).round() / 10.0
            } else {
                0.0
            },
        });
    }

    resumen.sort_by(|a, b| {
        b.tasa_error_pct
            .partial_cmp(&a.tasa_error_pct)
            .unwrap_or(std::cmp::Ordering::Equal)
            .then_with(|| b.total_errores.cmp(&a.total_errores))
            .then_with(|| b.puntos_evaluados.cmp(&a.puntos_evaluados))
    });

    ranking.sort_by(|a, b| {
        b.total_organos
            .partial_cmp(&a.total_organos)
            .unwrap_or(std::cmp::Ordering::Equal)
    });
    for (i, r) in ranking.iter_mut().enumerate() {
        r.posicion = i + 1;
    }

    let n_evals = resumen.len();
    let n_sin_err = resumen.iter().filter(|r| r.total_errores == 0).count();
    let total_err_sum: usize = resumen.iter().map(|r| r.total_errores).sum();

    let kpis = vec![
        KpiCard {
            label: "Evaluadores Activos".into(),
            value: n_evals.to_string(),
            sub: format!("{} sin incidencias", n_sin_err),
            tone: "neutral".into(),
        },
        KpiCard {
            label: "Total Incidencias".into(),
            value: total_err_sum.to_string(),
            sub: "Digitación + Mala Eval + Dup + FF".into(),
            tone: if total_err_sum == 0 { "success" } else { "warn" }.into(),
        },
        KpiCard {
            label: "Registro Inmutable".into(),
            value: reg_filtrado.len().to_string(),
            sub: "Errores originales auditados".into(),
            tone: "accent".into(),
        },
    ];

    EvaluadoresPayload {
        kpis,
        resumen,
        ranking,
        registro_originales: reg_filtrado,
    }
}
