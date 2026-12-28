use anyhow::{anyhow, Result};
use serde::{Deserialize, Serialize};
use std::collections::HashSet;

use crate::data_store::AppState;
use crate::engines::auditoria_f2::calcular_auditoria_f2_con_baseline;
use crate::engines::validacion_f1::calcular_validacion_f1;
use crate::io::sync::ruta_excel_activo_cfg;
use crate::io::xlsx_writer::{volcar_lote_a_excel_bd, volcar_lote_a_excel_bd_con_borrados};
use crate::models::{ConteoBdRow, MasterFilters, RegistroBorradoRow, RegistroErrorRow};
use crate::norm::{generar_clave_conteo_bd, generar_id_error_unico, now_lima};
use crate::storage::{download_graph_share_file, upload_graph_share_file};

#[derive(Debug, Clone, Deserialize)]
pub struct RowPatch {
    pub row_id: usize,
    pub fecha: Option<String>,
    pub modulo: Option<String>,
    pub turno: Option<i32>,
    pub valvula: Option<i32>,
    pub variedad: Option<String>,
    pub dni: Option<String>,
    pub punto: Option<i32>,
    pub botones_florales: Option<f64>,
    pub flores: Option<f64>,
    pub bayas_pequenas: Option<f64>,
    pub bayas_grandes_verdes: Option<f64>,
    pub fase_1: Option<f64>,
    pub fase_2: Option<f64>,
    pub bayas_cremas: Option<f64>,
    pub bayas_maduras: Option<f64>,
    pub bayas_cosechables: Option<f64>,
    pub yemas_hinchadas: Option<f64>,
    pub plantas_productivas: Option<f64>,
    pub plantas_no_productivas: Option<f64>,
    pub muestra: Option<f64>,
    pub observacion: Option<String>,
    pub categoria_error: Option<String>,
}

#[derive(Debug, Clone, Deserialize)]
pub struct NewConteoRow {
    pub fecha: String,
    pub modulo: String,
    pub turno: i32,
    pub valvula: i32,
    pub variedad: String,
    pub punto: i32,
    pub es_flores: bool,
    pub dni: String,
    pub nombres: String,
    pub muestra: f64,
    pub botones_florales: Option<f64>,
    pub flores: Option<f64>,
    pub yemas_hinchadas: Option<f64>,
    pub bayas_pequenas: Option<f64>,
    pub bayas_grandes_verdes: Option<f64>,
    pub fase_1: Option<f64>,
    pub fase_2: Option<f64>,
    pub bayas_cremas: Option<f64>,
    pub bayas_maduras: Option<f64>,
    pub bayas_cosechables: Option<f64>,
    pub plantas_productivas: Option<f64>,
    pub plantas_no_productivas: Option<f64>,
    pub observacion: Option<String>,
}

/// Agrega un nuevo punto faltante directamente a `bd_hist`, persiste `.json.gz` e incrementa `cambios_sin_volcar`.
pub fn agregar_fila_bd(state: &mut AppState, nuevo: NewConteoRow) -> Result<ConteoBdRow> {
    use chrono::Datelike;
    let d_parsed = crate::norm::extraer_solo_fecha(&nuevo.fecha)
        .ok_or_else(|| anyhow!("Fecha inválida: '{}'. Usa formato YYYY-MM-DD.", nuevo.fecha))?;
    let anio = d_parsed.year();
    let sem_num = d_parsed.iso_week().week() as i32;
    let dia_es = match d_parsed.weekday() {
        chrono::Weekday::Mon => "lunes",
        chrono::Weekday::Tue => "martes",
        chrono::Weekday::Wed => "miércoles",
        chrono::Weekday::Thu => "jueves",
        chrono::Weekday::Fri => "viernes",
        chrono::Weekday::Sat => "sábado",
        chrono::Weekday::Sun => "domingo",
    };
    let mod_norm = crate::norm::normalizar_modulo_acp(&nuevo.modulo, Some(nuevo.turno));
    let var_up = nuevo.variedad.trim().to_uppercase();
    let labor_str = if nuevo.es_flores {
        "Conteo de Flores"
    } else {
        "Conteo de Fases"
    };
    let dni_clean = nuevo.dni.trim().to_string();
    let nom_clean = if nuevo.nombres.trim().is_empty() {
        state
            .master_dni
            .get(&dni_clean)
            .map(|d| d.nombre_completo.clone())
            .unwrap_or_else(|| dni_clean.clone())
    } else {
        nuevo.nombres.trim().to_string()
    };
    let ts_now = now_lima().format("%Y-%m-%d %H:%M:%S").to_string();
    let total_organos = if nuevo.es_flores {
        nuevo.botones_florales.unwrap_or(0.0) + nuevo.flores.unwrap_or(0.0)
    } else {
        nuevo.bayas_pequenas.unwrap_or(0.0)
            + nuevo.bayas_grandes_verdes.unwrap_or(0.0)
            + nuevo.fase_1.unwrap_or(0.0)
            + nuevo.fase_2.unwrap_or(0.0)
            + nuevo.bayas_cremas.unwrap_or(0.0)
            + nuevo.bayas_maduras.unwrap_or(0.0)
    };
    let total_plantas = if nuevo.es_flores {
        None
    } else {
        Some(nuevo.plantas_productivas.unwrap_or(0.0) + nuevo.plantas_no_productivas.unwrap_or(0.0))
    };
    let row_id = state.next_row_id;
    state.next_row_id += 1;

    let row = ConteoBdRow {
        anio: Some(anio),
        semana: Some(format!("Sem {}", sem_num)),
        dia: Some(dia_es.to_string()),
        fecha: Some(d_parsed.format("%Y-%m-%d").to_string()),
        evaluacion_fecha: Some(ts_now.clone()),
        fecha_subida: Some(ts_now),
        dni: Some(dni_clean),
        nombres: Some(nom_clean),
        modulo: Some(mod_norm.clone()),
        turno: Some(nuevo.turno),
        valvula: Some(nuevo.valvula),
        variedad: Some(var_up.clone()),
        punto: Some(nuevo.punto),
        tipo_evaluacion: Some(labor_str.to_string()),
        botones_florales: if nuevo.es_flores { Some(nuevo.botones_florales.unwrap_or(0.0)) } else { None },
        flores: if nuevo.es_flores { Some(nuevo.flores.unwrap_or(0.0)) } else { None },
        yemas_hinchadas: if nuevo.es_flores { Some(nuevo.yemas_hinchadas.unwrap_or(0.0)) } else { None },
        bayas_pequenas: if !nuevo.es_flores { Some(nuevo.bayas_pequenas.unwrap_or(0.0)) } else { None },
        bayas_grandes_verdes: if !nuevo.es_flores { Some(nuevo.bayas_grandes_verdes.unwrap_or(0.0)) } else { None },
        fase_1: if !nuevo.es_flores { Some(nuevo.fase_1.unwrap_or(0.0)) } else { None },
        fase_2: if !nuevo.es_flores { Some(nuevo.fase_2.unwrap_or(0.0)) } else { None },
        bayas_cremas: if !nuevo.es_flores { Some(nuevo.bayas_cremas.unwrap_or(0.0)) } else { None },
        bayas_maduras: if !nuevo.es_flores { Some(nuevo.bayas_maduras.unwrap_or(0.0)) } else { None },
        bayas_cosechables: if !nuevo.es_flores { Some(nuevo.bayas_cosechables.unwrap_or(0.0)) } else { None },
        plantas_productivas: if !nuevo.es_flores { Some(nuevo.plantas_productivas.unwrap_or(0.0)) } else { None },
        plantas_no_productivas: if !nuevo.es_flores { Some(nuevo.plantas_no_productivas.unwrap_or(0.0)) } else { None },
        muestra: Some(nuevo.muestra),
        observacion: nuevo.observacion.filter(|s| !s.trim().is_empty()),
        total_organos: Some(total_organos),
        total_plantas,
        mflores: None,
        mfases: None,
        concatenar: Some(format!("{}-{}-{}", mod_norm, nuevo.turno, nuevo.valvula)),
        estado: Some("OK".to_string()),
        row_id: Some(row_id),
        origen_lote: Some(false),
    };

    let ts_reg = row.fecha_subida.clone().unwrap_or_default();
    let reg_err = RegistroErrorRow {
        id_error: generar_id_error_unico(
            sem_num,
            &mod_norm,
            nuevo.turno,
            nuevo.valvula,
            nuevo.punto,
            labor_str,
            row.dni.as_deref().unwrap_or(""),
            "Faltante",
        ),
        fecha_hora_registro: ts_reg,
        semana_num: Some(sem_num),
        semana: format!("Sem {}", sem_num),
        fecha: d_parsed.format("%Y-%m-%d").to_string(),
        dni: row.dni.clone().unwrap_or_default(),
        nombres: row.nombres.clone().unwrap_or_default(),
        modulo: mod_norm,
        turno: Some(nuevo.turno),
        valvula: Some(nuevo.valvula),
        variedad: var_up,
        punto: Some(nuevo.punto),
        labor: labor_str.to_string(),
        categoria_error: "Faltante (Agregado manualmente)".to_string(),
        severidad: "Media".to_string(),
        detalle_error_original: format!(
            "Punto faltante P{} en M{}-T{}-V{} ({})",
            nuevo.punto,
            row.modulo.as_deref().unwrap_or(""),
            nuevo.turno,
            nuevo.valvula,
            labor_str
        ),
        valores_originales: format!("Punto P{} no enviado", nuevo.punto),
        valores_corregidos: resumir_organos(&row),
        observacion_datos: row
            .observacion
            .clone()
            .unwrap_or_else(|| "Agregado manualmente (punto faltante)".to_string()),
        estado_error: "Corregido".to_string(),
    };

    state.bd_hist.push(row.clone());
    state.registro_errores.push(reg_err);
    state.cambios_sin_volcar += 1;
    state.invalidate_baselines();
    state.persist_bd()?;
    state.persist_errores()?;
    Ok(row)
}

#[derive(Debug, Clone, Serialize)]
pub struct ConsolidacionResponse {
    pub ok: bool,
    pub entorno: String,
    pub n_agregadas: usize,
    pub n_reemplazadas: usize,
    pub n_omitidas: usize,
    pub total_acumulado: usize,
    pub excel_actualizado: bool,
    pub mensaje: String,
}

fn resumir_organos(r: &ConteoBdRow) -> String {
    if r.es_flores() {
        format!(
            "Botones: {:.0} | Flores: {:.0} | Yemas: {:.0} | Muestra: {:.0} | Total: {:.0}",
            r.botones_florales.unwrap_or(0.0),
            r.flores.unwrap_or(0.0),
            r.yemas_hinchadas.unwrap_or(0.0),
            r.muestra.unwrap_or(0.0),
            r.total_organos.unwrap_or(0.0)
        )
    } else {
        let pl_t = r.plantas_productivas.unwrap_or(0.0) + r.plantas_no_productivas.unwrap_or(0.0);
        format!(
            "B.Peq: {:.0} | B.Gr: {:.0} | F1: {:.0} | F2: {:.0} | Cremas: {:.0} | Maduras: {:.0} | Cosech: {:.0} | Plantas: {:.0} | Muestra: {:.0} | Total: {:.0}",
            r.bayas_pequenas.unwrap_or(0.0),
            r.bayas_grandes_verdes.unwrap_or(0.0),
            r.fase_1.unwrap_or(0.0),
            r.fase_2.unwrap_or(0.0),
            r.bayas_cremas.unwrap_or(0.0),
            r.bayas_maduras.unwrap_or(0.0),
            r.bayas_cosechables.unwrap_or(0.0),
            pl_t,
            r.muestra.unwrap_or(0.0),
            r.total_organos.unwrap_or(0.0)
        )
    }
}

/// Upsert 1:1 con `registrar_lote_errores_originales` de `programaciones_engine.R:3811-3857`.
/// Preserva siempre `valores_originales` y `detalle_error_original` de la 1ra detección.
pub fn registrar_lote_errores_originales(
    state: &mut AppState,
    nuevos: Vec<RegistroErrorRow>,
    es_correccion: bool,
    guardar_disco: bool,
) -> Result<()> {
    if nuevos.is_empty() {
        return Ok(());
    }
    let mut seen_batch: HashSet<String> = HashSet::new();
    for item in nuevos {
        if item.id_error.trim().is_empty() || !seen_batch.insert(item.id_error.clone()) {
            continue;
        }
        if let Some(existing) = state
            .registro_errores
            .iter_mut()
            .find(|e| e.id_error == item.id_error)
        {
            if es_correccion {
                existing.valores_corregidos = item.valores_corregidos;
                existing.observacion_datos = item.observacion_datos;
                existing.estado_error = "Corregido en auditoría".to_string();
                existing.fecha_hora_registro = item.fecha_hora_registro;
            } else if existing.estado_error != "Corregido en auditoría" {
                existing.detalle_error_original = item.detalle_error_original;
            }
        } else {
            state.registro_errores.push(item);
        }
    }
    if guardar_disco {
        state.persist_errores()?;
    }
    Ok(())
}

fn apply_patch_to_row(r: &mut ConteoBdRow, p: &RowPatch) {
    if let Some(ref v) = p.fecha { r.fecha = Some(v.clone()); }
    if let Some(ref v) = p.modulo { r.modulo = Some(v.clone()); }
    if let Some(v) = p.turno { r.turno = Some(v); }
    if let Some(v) = p.valvula { r.valvula = Some(v); }
    if let Some(ref v) = p.variedad { r.variedad = Some(v.trim().to_uppercase()); }
    if let Some(ref v) = p.dni {
        let digits: String = v.chars().filter(|c| c.is_ascii_digit()).collect();
        if !digits.is_empty() {
            r.dni = Some(digits);
        }
    }
    if let Some(v) = p.punto { r.punto = Some(v); }
    if let Some(v) = p.botones_florales { r.botones_florales = Some(v); }
    if let Some(v) = p.flores { r.flores = Some(v); }
    if let Some(v) = p.bayas_pequenas { r.bayas_pequenas = Some(v); }
    if let Some(v) = p.bayas_grandes_verdes { r.bayas_grandes_verdes = Some(v); }
    if let Some(v) = p.fase_1 { r.fase_1 = Some(v); }
    if let Some(v) = p.fase_2 { r.fase_2 = Some(v); }
    if let Some(v) = p.bayas_cremas { r.bayas_cremas = Some(v); }
    if let Some(v) = p.bayas_maduras { r.bayas_maduras = Some(v); }
    if let Some(v) = p.bayas_cosechables { r.bayas_cosechables = Some(v); }
    if let Some(v) = p.yemas_hinchadas { r.yemas_hinchadas = Some(v); }
    if let Some(v) = p.plantas_productivas { r.plantas_productivas = Some(v); }
    if let Some(v) = p.plantas_no_productivas { r.plantas_no_productivas = Some(v); }
    if let Some(v) = p.muestra { r.muestra = Some(v); }
    if let Some(ref v) = p.observacion { r.observacion = Some(v.clone()); }
    r.recalcular_derivados();
}

/// Edita una fila (en `lote_subido` o `bd_hist`), registra el error original inmutable y persiste `.json.gz`.
/// - Si se edita `Módulo`, `Turno`, `Válvula`, `Punto` o `Variedad`, se clasifica automáticamente como
///   `"Error de Ubicación / Envío"` (cuenta como error del evaluador en Consolidado de Errores).
/// - Si cambia la clave BD (`old_key != new_key`), se guarda `old_key` en `papelera_borrados` para:
///   1) eliminar la fila vieja del Excel maestro al pulsar "Guardar en Excel" (si estaba en `bd_hist`), y
///   2) omitirla automáticamente si se vuelve a subir el reporte original sin corregir desde el servidor.
pub fn editar_fila_bd(state: &mut AppState, patch: RowPatch) -> Result<ConteoBdRow> {
    let mut updated_row: Option<(ConteoBdRow, ConteoBdRow, String, bool)> = None;

    for r in state.lote_subido.iter_mut() {
        if r.row_id == Some(patch.row_id) {
            let old_snapshot = r.clone();
            let orig_resumen = resumir_organos(r);
            apply_patch_to_row(r, &patch);
            updated_row = Some((old_snapshot, r.clone(), orig_resumen, false));
            break;
        }
    }
    if updated_row.is_none() {
        for r in state.bd_hist.iter_mut() {
            if r.row_id == Some(patch.row_id) {
                let old_snapshot = r.clone();
                let orig_resumen = resumir_organos(r);
                apply_patch_to_row(r, &patch);
                updated_row = Some((old_snapshot, r.clone(), orig_resumen, true));
                break;
            }
        }
    }

    let Some((old_snap, row_new, val_orig_org, edited_hist)) = updated_row else {
        return Err(anyhow!("No se encontró la fila con row_id={}", patch.row_id));
    };

    let old_key = generar_clave_conteo_bd(&old_snap);
    let new_key = generar_clave_conteo_bd(&row_new);
    let cambio_ubicacion = old_snap.modulo_norm() != row_new.modulo_norm()
        || old_snap.turno != row_new.turno
        || old_snap.valvula != row_new.valvula
        || old_snap.punto != row_new.punto
        || old_snap.variedad.as_deref().unwrap_or("").trim().to_uppercase()
            != row_new.variedad.as_deref().unwrap_or("").trim().to_uppercase();

    if old_key != new_key {
        let ts_now = now_lima().format("%Y-%m-%d %H:%M:%S").to_string();
        let id_b = format!(
            "DEL_{}_{}",
            chrono::Utc::now().timestamp_millis(),
            state.papelera_borrados.len() + 1
        );
        state.papelera_borrados.push(RegistroBorradoRow {
            id_borrado: id_b,
            fecha_borrado: ts_now,
            motivo: format!(
                "Cambio de clave en edición (M{}-T{}-V{} P{} → M{}-T{}-V{} P{})",
                old_snap.modulo_norm(),
                old_snap.turno.unwrap_or(0),
                old_snap.valvula.unwrap_or(0),
                old_snap.punto.unwrap_or(0),
                row_new.modulo_norm(),
                row_new.turno.unwrap_or(0),
                row_new.valvula.unwrap_or(0),
                row_new.punto.unwrap_or(0)
            ),
            clave_bd: old_key,
            sincronizado_excel: !edited_hist,
            registro: old_snap.clone(),
        });
        let _ = state.persist_papelera();
    }

    // Registrar en historial inmutable de errores
    let cat_raw = patch
        .categoria_error
        .clone()
        .unwrap_or_else(|| "Edición Auditoría".to_string());
    let cat = if cambio_ubicacion {
        "Error de Ubicación / Envío".to_string()
    } else if cat_raw.trim().eq_ignore_ascii_case("digitación")
        || cat_raw.trim().eq_ignore_ascii_case("digitacion")
    {
        "Error de Digitación".to_string()
    } else {
        cat_raw
    };
    let sem_n = row_new.semana_num().unwrap_or(0);
    let id_err = generar_id_error_unico(
        sem_n,
        &row_new.modulo_norm(),
        row_new.turno.unwrap_or(0),
        row_new.valvula.unwrap_or(0),
        row_new.punto.unwrap_or(0),
        row_new.labor_norm(),
        row_new.dni.as_deref().unwrap_or(""),
        &cat,
    );
    let es_plantas_cat = cat.to_lowercase().contains("plantas");
    let es_cosech_cat = cat.to_lowercase().contains("cosechable");
    let fmt_plantas = |r: &ConteoBdRow| -> String {
        let pp = r.plantas_productivas.unwrap_or(0.0);
        let pnp = r.plantas_no_productivas.unwrap_or(0.0);
        format!("Prod: {:.0} | No Prod: {:.0} | Total: {:.0}", pp, pnp, pp + pnp)
    };
    let val_orig = if cambio_ubicacion {
        format!(
            "M{}-T{}-V{} P{} ({}) | {}",
            old_snap.modulo_norm(),
            old_snap.turno.unwrap_or(0),
            old_snap.valvula.unwrap_or(0),
            old_snap.punto.unwrap_or(0),
            old_snap.variedad.as_deref().unwrap_or(""),
            val_orig_org
        )
    } else if es_plantas_cat {
        fmt_plantas(&old_snap)
    } else if es_cosech_cat {
        format!("Bayas Cosechables: {:.0}", old_snap.bayas_cosechables.unwrap_or(0.0))
    } else {
        val_orig_org
    };
    let val_corr = if cambio_ubicacion {
        format!(
            "M{}-T{}-V{} P{} ({}) | {}",
            row_new.modulo_norm(),
            row_new.turno.unwrap_or(0),
            row_new.valvula.unwrap_or(0),
            row_new.punto.unwrap_or(0),
            row_new.variedad.as_deref().unwrap_or(""),
            resumir_organos(&row_new)
        )
    } else if es_plantas_cat {
        fmt_plantas(&row_new)
    } else if es_cosech_cat {
        format!("Bayas Cosechables: {:.0}", row_new.bayas_cosechables.unwrap_or(0.0))
    } else {
        resumir_organos(&row_new)
    };
    let ts = now_lima().format("%Y-%m-%d %H:%M:%S").to_string();

    let entry = RegistroErrorRow {
        id_error: id_err,
        fecha_hora_registro: ts,
        semana_num: Some(sem_n),
        semana: row_new.semana.clone().unwrap_or_default(),
        fecha: row_new.fecha.clone().unwrap_or_default(),
        dni: row_new.dni.clone().unwrap_or_default(),
        nombres: row_new.nombres.clone().unwrap_or_default(),
        modulo: row_new.modulo_norm(),
        turno: row_new.turno,
        valvula: row_new.valvula,
        variedad: row_new.variedad.clone().unwrap_or_default(),
        punto: row_new.punto,
        labor: row_new.labor_norm().to_string(),
        categoria_error: cat,
        severidad: "Media".to_string(),
        detalle_error_original: if cambio_ubicacion {
            "Error de envío: ubicación/punto corregido en auditoría".to_string()
        } else {
            "Corrección aplicada en auditoría".to_string()
        },
        valores_originales: val_orig,
        valores_corregidos: val_corr,
        observacion_datos: row_new.observacion.clone().unwrap_or_default(),
        estado_error: "Corregido en auditoría".to_string(),
    };

    // Persistir inmediatamente si editó `bd_hist` o si hubo error de ubicación/envío
    registrar_lote_errores_originales(state, vec![entry], true, false)?;
    // Si se corrigió un Error de Digitación, retirar del log los puntos pares NO editados de esa misma válvula
    let prev_len = state.registro_errores.len();
    state.registro_errores =
        crate::data_store::deduplicar_registro_errores(std::mem::take(&mut state.registro_errores));
    if edited_hist || cambio_ubicacion || state.registro_errores.len() != prev_len {
        state.persist_errores()?;
    }

    if edited_hist {
        state.cambios_sin_volcar += 1;
        state.invalidate_baselines();
        state.persist_bd()?;
    }
    Ok(row_new)
}

/// Marca una o más filas como "Validado correcto (Digitación)" o "Validado correcto (Mala Evaluación)"
/// y retira del log `registro_errores` los errores NO corregidos de esa válvula/categoría (paridad `app.R:8594-8614`).
pub fn validar_como_correcto_bd(
    state: &mut AppState,
    row_ids: &[usize],
    tipo_validacion: &str,
) -> Result<usize> {
    let target: HashSet<usize> = row_ids.iter().copied().collect();
    let tl = tipo_validacion.to_lowercase();
    let (tag, cat_match) = if tl.contains("mala") {
        ("Validado correcto (Mala Evaluación)", "mala")
    } else if tl.contains("concurrencia") {
        ("Validado correcto (Concurrencia de Datos)", "concurrencia")
    } else if tl.contains("plantas") || tl.contains("censo") {
        ("Validado correcto (Plantas)", "plantas")
    } else if tl.contains("cosechable") {
        ("Validado correcto (Bayas Cosechables)", "cosechable")
    } else {
        ("Validado correcto (Digitación)", "digitaci")
    };
    let mut updated = 0usize;
    let mut touched_hist = false;
    let mut valv_keys_to_prune: HashSet<(Option<i32>, String, Option<i32>, Option<i32>, bool)> =
        HashSet::new();
    let mut conc_keys_to_prune: HashSet<(Option<i32>, String, String, bool)> = HashSet::new();

    for r in state.lote_subido.iter_mut() {
        if r.row_id.map(|id| target.contains(&id)).unwrap_or(false) {
            let cur = r.observacion.clone().unwrap_or_default();
            if !cur.to_lowercase().contains(&tag.to_lowercase()) {
                r.observacion = Some(if cur.trim().is_empty() {
                    tag.to_string()
                } else {
                    format!("{} | {}", cur.trim(), tag)
                });
            }
            valv_keys_to_prune.insert((r.semana_num(), r.modulo_norm(), r.turno, r.valvula, r.es_flores()));
            conc_keys_to_prune.insert((
                r.semana_num(),
                r.fecha.as_deref().unwrap_or("").trim().to_string(),
                r.dni.as_deref().unwrap_or("").trim().to_string(),
                r.es_flores(),
            ));
            updated += 1;
        }
    }
    for r in state.bd_hist.iter_mut() {
        if r.row_id.map(|id| target.contains(&id)).unwrap_or(false) {
            let cur = r.observacion.clone().unwrap_or_default();
            if !cur.to_lowercase().contains(&tag.to_lowercase()) {
                r.observacion = Some(if cur.trim().is_empty() {
                    tag.to_string()
                } else {
                    format!("{} | {}", cur.trim(), tag)
                });
            }
            valv_keys_to_prune.insert((r.semana_num(), r.modulo_norm(), r.turno, r.valvula, r.es_flores()));
            conc_keys_to_prune.insert((
                r.semana_num(),
                r.fecha.as_deref().unwrap_or("").trim().to_string(),
                r.dni.as_deref().unwrap_or("").trim().to_string(),
                r.es_flores(),
            ));
            updated += 1;
            touched_hist = true;
        }
    }

    // Retirar del log de errores los registros NO corregidos de esta válvula/categoría
    let before_reg = state.registro_errores.len();
    state.registro_errores.retain(|re| {
        let es_correg = re.estado_error.to_lowercase().contains("corregido");
        if es_correg {
            return true;
        }
        let cat_ok = re.categoria_error.to_lowercase().contains(cat_match);
        if !cat_ok {
            return true;
        }
        let re_fl = re.labor.to_lowercase().contains("flor");
        if cat_match == "concurrencia" {
            let ck = (re.semana_num, re.fecha.trim().to_string(), re.dni.trim().to_string(), re_fl);
            return !conc_keys_to_prune.contains(&ck);
        }
        let k = (re.semana_num, re.modulo.trim().to_string(), re.turno, re.valvula, re_fl);
        !valv_keys_to_prune.contains(&k)
    });
    if state.registro_errores.len() != before_reg {
        state.persist_errores()?;
    }

    if touched_hist {
        state.cambios_sin_volcar += updated;
        state.invalidate_baselines();
        state.persist_bd()?;
    }
    Ok(updated)
}

/// Vuelca los cambios acumulados de Fase 2 (`bd_hist` modificado + borrados pendientes) al Excel maestro (Local o SharePoint).
pub fn volcar_cambios_bd_a_excel(state: &mut AppState, filas_a_volcar: &[ConteoBdRow]) -> Result<String> {
    let claves_pendientes: HashSet<String> = state
        .papelera_borrados
        .iter()
        .filter(|b| !b.sincronizado_excel)
        .map(|b| b.clave_bd.clone())
        .collect();

    if filas_a_volcar.is_empty() && claves_pendientes.is_empty() {
        return Err(anyhow!("No hay registros ni borrados pendientes para volcar a Excel."));
    }
    if let Some(ruta_xl) = ruta_excel_activo_cfg(&state.config, state.es_prod) {
        let res = volcar_lote_a_excel_bd_con_borrados(&ruta_xl, filas_a_volcar, true, &claves_pendientes)?;
        state.cambios_sin_volcar = 0;
        if !claves_pendientes.is_empty() {
            for b in &mut state.papelera_borrados {
                if claves_pendientes.contains(&b.clave_bd) {
                    b.sincronizado_excel = true;
                }
            }
            let _ = state.persist_papelera();
        }
        return Ok(format!(
            "Excel {} actualizado (+{} nuevas, ~{} reemplazadas, -{} eliminadas)",
            ruta_xl.file_name().and_then(|s| s.to_str()).unwrap_or(""),
            res.n_agregadas,
            res.n_reemplazadas,
            res.n_eliminadas
        ));
    }
    let xl_spec = &state.config.env_sources(state.es_prod).excel_bd;
    if xl_spec.detected_provider == "sharepoint" && !xl_spec.remote_url.is_empty() {
        let tok = state
            .ms_access_token()
            .ok_or_else(|| anyhow!("Inicia sesión con Microsoft para guardar en SharePoint."))?;
        let tmp_sp = std::env::temp_dir().join(format!(
            "conteo_sp_f2_{}.xlsx",
            chrono::Utc::now().timestamp_millis()
        ));
        let bytes = download_graph_share_file(&xl_spec.remote_url, &tok)?;
        std::fs::write(&tmp_sp, bytes)?;
        let res = volcar_lote_a_excel_bd_con_borrados(&tmp_sp, filas_a_volcar, true, &claves_pendientes)?;
        let updated = std::fs::read(&tmp_sp)?;
        let _ = std::fs::remove_file(&tmp_sp);
        let up_msg = upload_graph_share_file(&xl_spec.remote_url, &updated, &tok)?;
        state.cambios_sin_volcar = 0;
        if !claves_pendientes.is_empty() {
            for b in &mut state.papelera_borrados {
                if claves_pendientes.contains(&b.clave_bd) {
                    b.sincronizado_excel = true;
                }
            }
            let _ = state.persist_papelera();
        }
        return Ok(format!(
            "SharePoint actualizado (+{} nuevas, ~{} reemplazadas, -{} eliminadas · {})",
            res.n_agregadas, res.n_reemplazadas, res.n_eliminadas, up_msg
        ));
    }
    Err(anyhow!(
        "No hay archivo Excel maestro local accesible ni URL de SharePoint configurada."
    ))
}

/// Elimina una o más filas por `row_id` (en `lote_subido` y/o `bd_hist`), guarda copia completa recuperable
/// en `papelera_borrados` (para sincronizar el borrado con Excel y poder restaurar) y registra en `registro_errores`.
pub fn eliminar_filas_bd(state: &mut AppState, row_ids: &[usize]) -> Result<usize> {
    let target: HashSet<usize> = row_ids.iter().copied().collect();
    let ts = now_lima().format("%Y-%m-%d %H:%M:%S").to_string();
    let ts_ms = chrono::Utc::now().timestamp_millis();

    let mut nuevas_papelera: Vec<RegistroBorradoRow> = Vec::new();
    let mut seq = state.papelera_borrados.len();

    for (from_hist, r) in state
        .lote_subido
        .iter()
        .map(|r| (false, r))
        .chain(state.bd_hist.iter().map(|r| (true, r)))
    {
        if r.row_id.map(|id| target.contains(&id)).unwrap_or(false) {
            seq += 1;
            let sem_n = r.semana_num().unwrap_or(0);
            let id_err = generar_id_error_unico(
                sem_n,
                &r.modulo_norm(),
                r.turno.unwrap_or(0),
                r.valvula.unwrap_or(0),
                r.punto.unwrap_or(0),
                r.labor_norm(),
                r.dni.as_deref().unwrap_or(""),
                "Eliminación Auditoría",
            );
            state.registro_errores.push(RegistroErrorRow {
                id_error: id_err,
                fecha_hora_registro: ts.clone(),
                semana_num: Some(sem_n),
                semana: r.semana.clone().unwrap_or_default(),
                fecha: r.fecha.clone().unwrap_or_default(),
                dni: r.dni.clone().unwrap_or_default(),
                nombres: r.nombres.clone().unwrap_or_default(),
                modulo: r.modulo_norm(),
                turno: r.turno,
                valvula: r.valvula,
                variedad: r.variedad.clone().unwrap_or_default(),
                punto: r.punto,
                labor: r.labor_norm().to_string(),
                categoria_error: "Eliminación Auditoría".to_string(),
                severidad: "Media".to_string(),
                detalle_error_original: "Registro eliminado en auditoría (copia guardada en Papelera)".to_string(),
                valores_originales: resumir_organos(r),
                valores_corregidos: "ELIMINADO".to_string(),
                observacion_datos: r.observacion.clone().unwrap_or_default(),
                estado_error: "Eliminado".to_string(),
            });
            nuevas_papelera.push(RegistroBorradoRow {
                id_borrado: format!("DEL_{}_{}", ts_ms, seq),
                fecha_borrado: ts.clone(),
                motivo: if from_hist {
                    "Eliminado de BD en auditoría".to_string()
                } else {
                    "Eliminado de lote antes de consolidar".to_string()
                },
                clave_bd: generar_clave_conteo_bd(r),
                // Si venía de `bd_hist`, marcar pendiente de sincronizar borrado en Excel maestro
                sincronizado_excel: !from_hist,
                registro: r.clone(),
            });
        }
    }

    let before_lote = state.lote_subido.len();
    let before_hist = state.bd_hist.len();
    state
        .lote_subido
        .retain(|r| r.row_id.map(|id| !target.contains(&id)).unwrap_or(true));
    state
        .bd_hist
        .retain(|r| r.row_id.map(|id| !target.contains(&id)).unwrap_or(true));
    let removed_lote = before_lote.saturating_sub(state.lote_subido.len());
    let removed_hist = before_hist.saturating_sub(state.bd_hist.len());
    let removed = removed_lote + removed_hist;
    if !nuevas_papelera.is_empty() {
        state.papelera_borrados.extend(nuevas_papelera);
        state.persist_papelera()?;
    }
    if removed_hist > 0 {
        state.cambios_sin_volcar += removed_hist;
        state.invalidate_baselines();
        state.persist_bd()?;
    }
    if removed > 0 {
        state.persist_errores()?;
    }
    Ok(removed)
}

/// Restaura un registro desde `papelera_borrados` de vuelta a `bd_hist` y registra la restauración en `registro_errores`.
pub fn restaurar_borrado_bd(state: &mut AppState, id_borrado: &str) -> Result<ConteoBdRow> {
    let pos = state
        .papelera_borrados
        .iter()
        .position(|b| b.id_borrado == id_borrado)
        .ok_or_else(|| anyhow!("No se encontró el registro borrado '{}'", id_borrado))?;

    let item = state.papelera_borrados.remove(pos);
    let mut restored = item.registro;
    let new_id = state.next_row_id;
    state.next_row_id += 1;
    restored.row_id = Some(new_id);
    restored.origen_lote = Some(false);

    // Evitar duplicado si ya existe misma clave en bd_hist
    let key_res = generar_clave_conteo_bd(&restored);
    state.bd_hist.retain(|r| generar_clave_conteo_bd(r) != key_res);
    state.bd_hist.push(restored.clone());

    let ts = now_lima().format("%Y-%m-%d %H:%M:%S").to_string();
    let sem_n = restored.semana_num().unwrap_or(0);
    state.registro_errores.push(RegistroErrorRow {
        id_error: format!("REST_{}_{}", chrono::Utc::now().timestamp_millis(), new_id),
        fecha_hora_registro: ts,
        semana_num: Some(sem_n),
        semana: restored.semana.clone().unwrap_or_default(),
        fecha: restored.fecha.clone().unwrap_or_default(),
        dni: restored.dni.clone().unwrap_or_default(),
        nombres: restored.nombres.clone().unwrap_or_default(),
        modulo: restored.modulo_norm(),
        turno: restored.turno,
        valvula: restored.valvula,
        variedad: restored.variedad.clone().unwrap_or_default(),
        punto: restored.punto,
        labor: restored.labor_norm().to_string(),
        categoria_error: "Restauración Papelera".to_string(),
        severidad: "Baja".to_string(),
        detalle_error_original: format!("Registro recuperado desde Papelera (borrado el {})", item.fecha_borrado),
        valores_originales: "ELIMINADO".to_string(),
        valores_corregidos: resumir_organos(&restored),
        observacion_datos: restored.observacion.clone().unwrap_or_default(),
        estado_error: "Restaurado".to_string(),
    });

    state.cambios_sin_volcar += 1;
    state.invalidate_baselines();
    state.persist_bd()?;
    state.persist_papelera()?;
    state.persist_errores()?;
    Ok(restored)
}

/// Consolida `lote_subido` en la BD local `.json.gz`:
/// 1) Estampa "Fuera de fecha" en Observación (`marcar_fuera_fecha_en_bd`)
/// 2) Captura todos los errores originales del lote (Fuera de Fecha, Mala Programación Líder, Digitación, Mala Evaluación, Duplicidad) en `registro_errores`
/// 3) Actualiza `bd_hist` + `.json.gz` y opcionalmente vuelca al Excel Maestro (Local / SharePoint).
pub fn consolidar_lote(
    state: &mut AppState,
    reemplazar_duplicados: bool,
    volcar_excel_g: bool,
) -> Result<ConsolidacionResponse> {
    if state.lote_subido.is_empty() {
        return Err(anyhow!("No hay un reporte semanal cargado para consolidar."));
    }

    let mut lote = state.lote_subido.clone();
    let sem_lote = lote.iter().filter_map(|r| r.semana_num()).max();
    let f_lote = MasterFilters {
        semana: sem_lote,
        ..Default::default()
    };
    let prog_sem = state.filtrar_prog(&f_lote);
    let f1_lote = calcular_validacion_f1(
        &lote,
        &prog_sem,
        &state.prog_bundle.data,
        &f_lote,
        &state.kmz_valvulas,
        &state.master_dni,
    );

    // 1. Estampar "Fuera de fecha" en Observación de las filas del lote que lo ameriten
    let ff_keys: HashSet<(String, String, i32, i32, String)> = f1_lote
        .fuera_fecha
        .iter()
        .map(|ff| {
            (
                ff.fecha_eval.clone(),
                ff.modulo.clone(),
                ff.turno,
                ff.valvula,
                ff.labor.clone(),
            )
        })
        .collect();
    if !ff_keys.is_empty() {
        for r in &mut lote {
            let k = (
                r.fecha.clone().unwrap_or_default(),
                r.modulo_norm(),
                r.turno.unwrap_or(0),
                r.valvula.unwrap_or(0),
                r.labor_norm().to_string(),
            );
            if ff_keys.contains(&k) {
                let cur = r.observacion.clone().unwrap_or_default();
                if !cur.to_lowercase().contains("fuera de fecha") {
                    r.observacion = Some(if cur.trim().is_empty() {
                        "Fuera de fecha".to_string()
                    } else {
                        format!("{} | Fuera de fecha", cur.trim())
                    });
                }
            }
        }
    }

    // 2. Capturar todos los errores originales del lote en `registro_errores` (paridad `capturar_errores_originales_lote` + `app.R:4761`)
    let ts = now_lima().format("%Y-%m-%d %H:%M:%S").to_string();
    let mut err_lote: Vec<RegistroErrorRow> = Vec::new();

    // 2A. Fuera de Fecha
    for ff in &f1_lote.fuera_fecha {
        let sem_n = sem_lote.unwrap_or(0);
        err_lote.push(RegistroErrorRow {
            id_error: generar_id_error_unico(
                sem_n,
                &ff.modulo,
                ff.turno,
                ff.valvula,
                0,
                &ff.labor,
                &ff.dni,
                "Fuera de Fecha",
            ),
            fecha_hora_registro: ts.clone(),
            semana_num: Some(sem_n),
            semana: ff.semana.clone(),
            fecha: ff.fecha_eval.clone(),
            dni: ff.dni.clone(),
            nombres: ff.nombres.clone(),
            modulo: ff.modulo.clone(),
            turno: Some(ff.turno),
            valvula: Some(ff.valvula),
            variedad: ff.variedad.clone(),
            punto: None,
            labor: ff.labor.clone(),
            categoria_error: "Fuera de Fecha".to_string(),
            severidad: "Media".to_string(),
            detalle_error_original: format!("{} ({:.1}h retraso)", ff.motivo, ff.retraso_horas),
            valores_originales: format!("Prog: {} | Subida: {}", ff.fecha_programada, ff.fecha_subida),
            valores_corregidos: String::new(),
            observacion_datos: "Fuera de fecha".to_string(),
            estado_error: "Detectado originalmente".to_string(),
        });
    }

    // 2B. Eval. No Asignado -> Mala Programación (Líder)
    for ena in &f1_lote.eval_no_asignado {
        let sem_n = sem_lote.unwrap_or(0);
        let lider_nom = if !ena.lider_modulo.trim().is_empty()
            && !matches!(
                ena.lider_modulo.trim().to_lowercase().as_str(),
                "no asignado" | "no especificado"
            )
        {
            ena.lider_modulo.trim().to_string()
        } else {
            prog_sem
                .iter()
                .find(|p| {
                    p.modulo.as_deref() == Some(ena.modulo.as_str())
                        && p.turno == Some(ena.turno)
                        && p.valvula == Some(ena.valvula)
                        && p.labor.as_deref() == Some(ena.labor.as_str())
                })
                .or_else(|| {
                    prog_sem.iter().find(|p| {
                        p.modulo.as_deref() == Some(ena.modulo.as_str())
                            && p.turno == Some(ena.turno)
                            && p.valvula == Some(ena.valvula)
                    })
                })
                .or_else(|| {
                    prog_sem.iter().find(|p| p.modulo.as_deref() == Some(ena.modulo.as_str()))
                })
                .and_then(|p| p.lider_modulo.clone())
                .filter(|s| !s.trim().is_empty())
                .unwrap_or_else(|| "No asignado".to_string())
        };
        let lider_key = format!("LIDER_{}", lider_nom.replace(' ', "_"));
        err_lote.push(RegistroErrorRow {
            id_error: generar_id_error_unico(
                sem_n,
                &ena.modulo,
                ena.turno,
                ena.valvula,
                ena.punto,
                &ena.labor,
                &lider_key,
                "Mala Programación (Líder)",
            ),
            fecha_hora_registro: ts.clone(),
            semana_num: Some(sem_n),
            semana: ena.semana.clone(),
            fecha: ena.fecha.clone(),
            dni: format!("LIDER:{}", lider_nom),
            nombres: format!("LÍDER: {}", lider_nom),
            modulo: ena.modulo.clone(),
            turno: Some(ena.turno),
            valvula: Some(ena.valvula),
            variedad: ena.variedad.clone(),
            punto: Some(ena.punto),
            labor: ena.labor.clone(),
            categoria_error: "Mala Programación (Líder)".to_string(),
            severidad: "Media".to_string(),
            detalle_error_original: format!(
                "Evaluador no asignado · Evaluó: {} (DNI {})",
                ena.nombre_ejecutor, ena.dni_ejecutor
            ),
            valores_originales: format!("Programado a: {}", ena.nombre_programado),
            valores_corregidos: format!("Ejecutado por: {}", ena.nombre_ejecutor),
            observacion_datos: "Mala programación (Líder)".to_string(),
            estado_error: "Registrado al consolidar (Líder)".to_string(),
        });
    }

    // 2C. Errores originales Fase 2 del lote (Digitación, Mala Evaluación, Duplicidad, Plantas Totales, Concurrencia, Cosechables)
    let cosech_set = state.cosechables_prog_set();
    for es_fl in [true, false] {
        let base = state.get_baseline(es_fl);
        let f2 = calcular_auditoria_f2_con_baseline(&lote, &state.bd_hist, &prog_sem, es_fl, 30.0, &base, &state.censo_plantas, &cosech_set);
        let lab_str = if es_fl { "Conteo de Flores" } else { "Conteo de Fases" };
        let sem_n = sem_lote.unwrap_or(0);
        for d in f2.digitacion {
            err_lote.push(RegistroErrorRow {
                id_error: generar_id_error_unico(sem_n, &d.modulo, d.turno, d.valvula, d.punto, lab_str, &d.dni, "Error de Digitación"),
                fecha_hora_registro: ts.clone(),
                semana_num: Some(sem_n),
                semana: d.semana,
                fecha: d.fecha,
                dni: d.dni,
                nombres: d.nombres,
                modulo: d.modulo,
                turno: Some(d.turno),
                valvula: Some(d.valvula),
                variedad: d.variedad,
                punto: Some(d.punto),
                labor: lab_str.to_string(),
                categoria_error: "Error de Digitación".to_string(),
                severidad: d.severidad,
                detalle_error_original: d.detalle,
                valores_originales: format!("Muestra: {:.0} | Total: {:.0} ({:.1}/pl)", d.muestra, d.total_organos, d.org_por_planta),
                valores_corregidos: String::new(),
                observacion_datos: String::new(),
                estado_error: "Detectado originalmente".to_string(),
            });
        }
        for m in f2.mala_eval {
            err_lote.push(RegistroErrorRow {
                id_error: generar_id_error_unico(sem_n, &m.modulo, m.turno, m.valvula, 0, lab_str, &m.dni, "Mala Evaluación"),
                fecha_hora_registro: ts.clone(),
                semana_num: Some(sem_n),
                semana: m.semana,
                fecha: m.fecha,
                dni: m.dni,
                nombres: m.nombres,
                modulo: m.modulo,
                turno: Some(m.turno),
                valvula: Some(m.valvula),
                variedad: m.variedad,
                punto: None,
                labor: lab_str.to_string(),
                categoria_error: "Mala Evaluación".to_string(),
                severidad: m.severidad,
                detalle_error_original: m.detalle,
                valores_originales: format!("Actual: {:.1}/pl vs Ant: {:.1}/pl (Exceso: {:.1} pp)", m.prom_actual, m.prom_anterior, m.exceso_pct),
                valores_corregidos: String::new(),
                observacion_datos: String::new(),
                estado_error: "Detectado originalmente".to_string(),
            });
        }
        for dup in f2.duplicidad {
            err_lote.push(RegistroErrorRow {
                id_error: generar_id_error_unico(sem_n, &dup.modulo, dup.turno, dup.valvula, dup.punto, lab_str, &dup.dni, "Duplicidad"),
                fecha_hora_registro: ts.clone(),
                semana_num: Some(sem_n),
                semana: dup.semana,
                fecha: dup.fecha,
                dni: dup.dni,
                nombres: dup.nombres,
                modulo: dup.modulo,
                turno: Some(dup.turno),
                valvula: Some(dup.valvula),
                variedad: dup.variedad,
                punto: Some(dup.punto),
                labor: lab_str.to_string(),
                categoria_error: "Duplicidad".to_string(),
                severidad: dup.severidad,
                detalle_error_original: dup.dictamen,
                valores_originales: format!("Total: {:.0} ({} repeticiones)", dup.total_organos, dup.repeticiones),
                valores_corregidos: String::new(),
                observacion_datos: String::new(),
                estado_error: "Detectado originalmente".to_string(),
            });
        }
        for pt in f2.plantas_totales {
            err_lote.push(RegistroErrorRow {
                id_error: generar_id_error_unico(sem_n, &pt.modulo, pt.turno, pt.valvula, pt.punto, lab_str, &pt.dni, "Plantas Totales"),
                fecha_hora_registro: ts.clone(),
                semana_num: Some(sem_n),
                semana: pt.semana,
                fecha: pt.fecha,
                dni: pt.dni,
                nombres: pt.nombres,
                modulo: pt.modulo,
                turno: Some(pt.turno),
                valvula: Some(pt.valvula),
                variedad: pt.variedad,
                punto: Some(pt.punto),
                labor: lab_str.to_string(),
                categoria_error: "Plantas".to_string(),
                severidad: pt.severidad,
                detalle_error_original: pt.detalle,
                valores_originales: format!("Prod: {:.0} | No Prod: {:.0} | Total: {:.0} (Censo {:.0}–{:.0})", pt.plantas_productivas, pt.plantas_no_productivas, pt.suma_plantas, pt.min_censo, pt.max_censo),
                valores_corregidos: String::new(),
                observacion_datos: String::new(),
                estado_error: "Detectado originalmente".to_string(),
            });
        }
        for c in f2.concurrencia {
            err_lote.push(RegistroErrorRow {
                id_error: format!(
                    "CONC_S{}_{}_{}_{}_{:.0}",
                    sem_n,
                    c.fecha,
                    c.dni,
                    c.estadio.replace(' ', "_"),
                    c.valor_repetido
                ),
                fecha_hora_registro: ts.clone(),
                semana_num: Some(sem_n),
                semana: c.semana,
                fecha: c.fecha,
                dni: c.dni,
                nombres: c.nombres,
                modulo: c.modulo,
                turno: None,
                valvula: None,
                variedad: String::new(),
                punto: None,
                labor: lab_str.to_string(),
                categoria_error: "Concurrencia de Datos".to_string(),
                severidad: c.severidad,
                detalle_error_original: c.detalle,
                valores_originales: format!("{}: valor {:.0} en {} válvulas ({} ptos)", c.estadio, c.valor_repetido, c.n_valvulas, c.n_puntos),
                valores_corregidos: String::new(),
                observacion_datos: String::new(),
                estado_error: "Detectado originalmente".to_string(),
            });
        }
        for cs in f2.cosechables_no_prog {
            err_lote.push(RegistroErrorRow {
                id_error: generar_id_error_unico(sem_n, &cs.modulo, cs.turno, cs.valvula, cs.punto, lab_str, &cs.dni, "Bayas Cosechables No Programadas"),
                fecha_hora_registro: ts.clone(),
                semana_num: Some(sem_n),
                semana: cs.semana,
                fecha: cs.fecha,
                dni: cs.dni,
                nombres: cs.nombres,
                modulo: cs.modulo,
                turno: Some(cs.turno),
                valvula: Some(cs.valvula),
                variedad: cs.variedad,
                punto: Some(cs.punto),
                labor: lab_str.to_string(),
                categoria_error: "Bayas Cosechables No Programadas".to_string(),
                severidad: cs.severidad,
                detalle_error_original: cs.detalle,
                valores_originales: format!("Bayas Cosechables: {:.0} ({})", cs.bayas_cosechables, cs.dia),
                valores_corregidos: String::new(),
                observacion_datos: String::new(),
                estado_error: "Detectado originalmente".to_string(),
            });
        }
    }

    registrar_lote_errores_originales(state, err_lote, false, true)?;
    if !state.registro_errores.is_empty() {
        state.persist_errores()?;
    }
    // Preservar etiquetas "Validado correcto (...)" ya existentes en bd_hist
    // al reemplazar registros duplicados durante la consolidación.
    let mut prev_val_tags: std::collections::HashMap<String, Vec<String>> =
        std::collections::HashMap::new();
    for old_r in &state.bd_hist {
        if let Some(ref obs) = old_r.observacion {
            let tags: Vec<String> = obs
                .split('|')
                .map(|p| p.trim())
                .filter(|p| p.to_lowercase().contains("validado correcto"))
                .map(|p| p.to_string())
                .collect();
            if !tags.is_empty() {
                prev_val_tags
                    .entry(generar_clave_conteo_bd(old_r))
                    .or_default()
                    .extend(tags);
            }
        }
    }
    if !prev_val_tags.is_empty() {
        for r in &mut lote {
            let k = generar_clave_conteo_bd(r);
            if let Some(tags) = prev_val_tags.get(&k) {
                let mut cur = r.observacion.clone().unwrap_or_default();
                let mut changed = false;
                for t in tags {
                    if !cur.to_lowercase().contains(&t.to_lowercase()) {
                        if cur.trim().is_empty() {
                            cur = t.clone();
                        } else {
                            cur = format!("{} | {}", cur.trim(), t);
                        }
                        changed = true;
                    }
                }
                if changed {
                    r.observacion = Some(cur);
                }
            }
        }
    }

    let mut existing_keys: HashSet<String> = state
        .bd_hist
        .iter()
        .map(generar_clave_conteo_bd)
        .collect();

    let mut n_agregadas = 0usize;
    let mut n_reemplazadas = 0usize;
    let mut n_omitidas = 0usize;

    let mut keys_to_replace: HashSet<String> = HashSet::new();
    let mut nuevas_para_bd: Vec<ConteoBdRow> = Vec::new();

    for mut r in lote.clone() {
        let k = generar_clave_conteo_bd(&r);
        r.origen_lote = Some(false);
        if existing_keys.contains(&k) {
            if reemplazar_duplicados {
                keys_to_replace.insert(k);
                nuevas_para_bd.push(r);
                n_reemplazadas += 1;
            } else {
                n_omitidas += 1;
            }
        } else {
            existing_keys.insert(k);
            nuevas_para_bd.push(r);
            n_agregadas += 1;
        }
    }

    if !keys_to_replace.is_empty() {
        state
            .bd_hist
            .retain(|r| !keys_to_replace.contains(&generar_clave_conteo_bd(r)));
    }
    state.bd_hist.extend(nuevas_para_bd);
    state.invalidate_baselines();
    state.persist_bd()?;

    let mut excel_actualizado = false;
    let mut msg_xl = String::new();
    if volcar_excel_g {
        if let Some(ruta_xl) = ruta_excel_activo_cfg(&state.config, state.es_prod) {
            match volcar_lote_a_excel_bd(&ruta_xl, &lote, reemplazar_duplicados) {
                Ok(res_xl) => {
                    excel_actualizado = true;
                    msg_xl = format!(
                        " · Excel {} actualizado (+{} / ~{})",
                        ruta_xl.file_name().and_then(|s| s.to_str()).unwrap_or(""),
                        res_xl.n_agregadas,
                        res_xl.n_reemplazadas
                    );
                }
                Err(e) => {
                    msg_xl = format!(" · Aviso Excel local: {}", e);
                }
            }
        } else {
            // Fallback nube: si Excel BD está en SharePoint y hay sesión Microsoft, descargar -> actualizar -> subir vía Graph
            let xl_spec = &state.config.env_sources(state.es_prod).excel_bd;
            if xl_spec.detected_provider == "sharepoint" && !xl_spec.remote_url.is_empty() {
                if let Some(tok) = state.ms_access_token() {
                    let tmp_sp = std::env::temp_dir().join(format!(
                        "conteo_sp_bd_{}.xlsx",
                        chrono::Utc::now().timestamp_millis()
                    ));
                    match download_graph_share_file(&xl_spec.remote_url, &tok)
                        .and_then(|bytes| {
                            std::fs::write(&tmp_sp, bytes)?;
                            let res_xl = volcar_lote_a_excel_bd(&tmp_sp, &lote, reemplazar_duplicados)?;
                            let updated = std::fs::read(&tmp_sp)?;
                            let _ = std::fs::remove_file(&tmp_sp);
                            let up_msg = upload_graph_share_file(&xl_spec.remote_url, &updated, &tok)?;
                            Ok((res_xl, up_msg))
                        }) {
                        Ok((res_xl, up_msg)) => {
                            excel_actualizado = true;
                            msg_xl = format!(
                                " · SharePoint actualizado (+{} / ~{}, {})",
                                res_xl.n_agregadas, res_xl.n_reemplazadas, up_msg
                            );
                        }
                        Err(e) => {
                            let _ = std::fs::remove_file(&tmp_sp);
                            msg_xl = format!(" · Aviso SharePoint: {}", e);
                        }
                    }
                } else {
                    msg_xl = " · Aviso: sin ruta local ni sesión Microsoft para volcar a SharePoint.".to_string();
                }
            } else {
                msg_xl = " · Aviso: archivo Excel BD no accesible localmente en esta PC (guardado en caché local).".to_string();
            }
        }
    }

    state.lote_subido.clear();
    state.lote_info = None;

    let entorno = if state.es_prod { "PRODUCCIÓN" } else { "TEST" }.to_string();
    Ok(ConsolidacionResponse {
        ok: true,
        entorno: entorno.clone(),
        n_agregadas,
        n_reemplazadas,
        n_omitidas,
        total_acumulado: state.bd_hist.len(),
        excel_actualizado,
        mensaje: format!(
            "Consolidación {} completada: +{} nuevas, ~{} reemplazadas, {} omitidas{}",
            entorno, n_agregadas, n_reemplazadas, n_omitidas, msg_xl
        ),
    })
}
