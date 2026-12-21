use anyhow::{anyhow, Context, Result};
use calamine::{open_workbook_auto, Data, Reader};
use chrono::Datelike;
use std::path::Path;

use crate::models::ConteoBdRow;
use crate::norm::{extraer_solo_fecha, normalizar_modulo_acp, now_lima, num_a_dia_es};

fn data_to_string(d: &Data) -> String {
    match d {
        Data::Empty => String::new(),
        Data::String(s) => s.trim().to_string(),
        Data::Float(f) => {
            if (f - f.round()).abs() < 1e-6 {
                (f.round() as i64).to_string()
            } else {
                format!("{}", f)
            }
        }
        Data::Int(i) => i.to_string(),
        Data::Bool(b) => if *b { "TRUE" } else { "FALSE" }.to_string(),
        Data::DateTime(dt) => {
            let serial = dt.as_f64();
            if let Some(date) = extraer_solo_fecha(&serial.to_string()) {
                date.format("%Y-%m-%d").to_string()
            } else {
                serial.to_string()
            }
        }
        Data::DateTimeIso(s) => s.trim().to_string(),
        Data::DurationIso(s) => s.trim().to_string(),
        Data::Error(_) => String::new(),
    }
}

fn data_to_f64(d: &Data) -> Option<f64> {
    match d {
        Data::Float(f) if f.is_finite() => Some(*f),
        Data::Int(i) => Some(*i as f64),
        Data::String(s) => s.trim().replace(',', ".").parse::<f64>().ok().filter(|v| v.is_finite()),
        _ => None,
    }
}

fn find_col(headers: &[String], pred: impl Fn(&str) -> bool) -> Option<usize> {
    headers.iter().position(|h| pred(&h.trim().to_lowercase()))
}

/// Lee un archivo de reporte de conteo (.xlsx/.xls) o la hoja "BD" y lo mapea al esquema de 34 columnas.
pub fn leer_y_mapear_excel_conteo(path: &Path, hoja_preferida: Option<&str>) -> Result<Vec<ConteoBdRow>> {
    Ok(leer_y_mapear_excel_conteo_con_filas(path, hoja_preferida)?
        .into_iter()
        .map(|(_, r)| r)
        .collect())
}

/// Igual que `leer_y_mapear_excel_conteo`, pero conserva el número de fila real 1-based en Excel para escrituras quirúrgicas seguras.
pub fn leer_y_mapear_excel_conteo_con_filas(
    path: &Path,
    hoja_preferida: Option<&str>,
) -> Result<Vec<(u32, ConteoBdRow)>> {
    let mut wb = open_workbook_auto(path)
        .with_context(|| format!("No se pudo abrir el Excel {}", path.display()))?;
    let sheet_names = wb.sheet_names().to_vec();
    if sheet_names.is_empty() {
        return Err(anyhow!("El archivo Excel no contiene hojas."));
    }

    let target_sheet = if let Some(pref) = hoja_preferida {
        sheet_names
            .iter()
            .find(|s| s.eq_ignore_ascii_case(pref))
            .cloned()
            .unwrap_or_else(|| sheet_names[0].clone())
    } else if let Some(bd) = sheet_names.iter().find(|s| s.eq_ignore_ascii_case("BD")) {
        bd.clone()
    } else {
        sheet_names[0].clone()
    };

    let range = wb
        .worksheet_range(&target_sheet)
        .with_context(|| format!("No se pudo leer la hoja '{}'", target_sheet))?;

    let start_row_0based = range.start().map(|(r, _)| r).unwrap_or(0);
    let rows: Vec<&[Data]> = range.rows().collect();
    if rows.is_empty() {
        return Ok(Vec::new());
    }

    // Detectar fila de encabezado (primeras 15 filas con DNI / Modulo / Valvula / Fecha)
    let mut header_idx = 0usize;
    for (i, row) in rows.iter().take(15).enumerate() {
        let joined: String = row
            .iter()
            .map(data_to_string)
            .collect::<Vec<_>>()
            .join(" ")
            .to_lowercase();
        let hits = [
            joined.contains("dni"),
            joined.contains("modulo") || joined.contains("módulo"),
            joined.contains("valv") || joined.contains("válv"),
            joined.contains("fecha"),
            joined.contains("variedad"),
        ]
        .iter()
        .filter(|&&b| b)
        .count();
        if hits >= 3 {
            header_idx = i;
            break;
        }
    }

    let headers: Vec<String> = rows[header_idx].iter().map(data_to_string).collect();

    let col_feval = find_col(&headers, |h| h == "fecha de evaluación" || h == "fecha de evaluacion")
        .or_else(|| find_col(&headers, |h| h == "fecha"))
        .or_else(|| find_col(&headers, |h| h.starts_with("fecha") && h.contains("eval")));
    let col_freg = find_col(&headers, |h| h == "fecha de registro" || h == "evaluación fecha" || h == "evaluacion fecha")
        .or_else(|| find_col(&headers, |h| (h.starts_with("fecha") && h.contains("reg")) || (h.contains("evaluaci") && h.contains("fecha"))));
    let col_fsub = find_col(&headers, |h| h.starts_with("fecha") && h.contains("sub"));
    let col_dni = find_col(&headers, |h| h.starts_with("dni"));
    let col_nom = find_col(&headers, |h| h.starts_with("nom"));
    let col_mod = find_col(&headers, |h| h.starts_with("modul") || h.starts_with("módul"));
    let col_tur = find_col(&headers, |h| h.starts_with("turno"));
    let col_val = find_col(&headers, |h| h.starts_with("valv") || h.starts_with("válv"));
    let col_var = find_col(&headers, |h| h.starts_with("varie"));
    let col_pto = find_col(&headers, |h| h.starts_with("punto"));
    let col_eval = find_col(&headers, |h| {
        (h.starts_with("evalua") || h.starts_with("labor") || (h.contains("tipo") && h.contains("eval")))
            && !h.contains("fecha")
    });

    let col_bot = find_col(&headers, |h| h.contains("boton") || h.contains("botón"));
    let col_flo = find_col(&headers, |h| h == "flor" || h == "flores");
    let col_bpeq = find_col(&headers, |h| h.contains("peque"));
    let col_bgra = find_col(&headers, |h| h.contains("grande") || h.contains("verde"));
    let col_f1 = find_col(&headers, |h| h.contains("fase 1") || h.contains("fase1"));
    let col_f2 = find_col(&headers, |h| h.contains("fase 2") || h.contains("fase2"));
    let col_bcrem = find_col(&headers, |h| h.contains("crema"));
    let col_bmad = find_col(&headers, |h| h.contains("madur"));
    let col_bcos = find_col(&headers, |h| h.contains("cosech"));
    let col_yem = find_col(&headers, |h| h.contains("yema"));
    let col_prod = find_col(&headers, |h| h.contains("plant") && h.contains("prod") && !h.contains("no"));
    let col_noprod = find_col(&headers, |h| h.contains("plant") && h.contains("no") && h.contains("prod"));
    let col_mues = find_col(&headers, |h| h.contains("muestra"));
    let col_obs = find_col(&headers, |h| h.contains("observa"));

    let mut out = Vec::with_capacity(rows.len().saturating_sub(header_idx + 1));
    let anio_fallback = now_lima().date().year();

    for (offset, row) in rows.iter().skip(header_idx + 1).enumerate() {
        let excel_row_1based = start_row_0based + (header_idx + 1 + offset) as u32 + 1;
        let get_str = |c: Option<usize>| -> String {
            c.and_then(|idx| row.get(idx))
                .map(data_to_string)
                .unwrap_or_default()
        };
        let get_num = |c: Option<usize>| -> f64 {
            c.and_then(|idx| row.get(idx))
                .and_then(data_to_f64)
                .unwrap_or(0.0)
        };

        let eval_raw = get_str(col_eval);
        let eval_low = eval_raw.to_lowercase();
        let tipo_eval = if eval_low.contains("fase") {
            "Conteo de Fases".to_string()
        } else if eval_low.contains("flor") {
            "Conteo de Flores".to_string()
        } else {
            continue;
        };

        let feval_raw = get_str(col_feval);
        let feval_d = extraer_solo_fecha(&feval_raw);
        let anio = feval_d.map(|d| d.year()).unwrap_or(anio_fallback);
        let sem_num = feval_d.map(|d| d.iso_week().week() as i32);
        let semana = sem_num.map(|s| format!("Sem {}", s));
        let dia = feval_d.map(|d| num_a_dia_es(d.weekday().num_days_from_monday() + 1).to_lowercase());
        let fecha_iso = feval_d.map(|d| d.format("%Y-%m-%d").to_string());

        let f_reg = {
            let s = get_str(col_freg);
            if s.is_empty() { feval_raw.clone() } else { s }
        };
        let f_sub = {
            let s = get_str(col_fsub);
            if s.is_empty() { feval_raw.clone() } else { s }
        };

        let dni_digits: String = get_str(col_dni).chars().filter(|c| c.is_ascii_digit()).collect();
        let dni = if dni_digits.is_empty() { None } else { Some(dni_digits) };
        let nombres = {
            let s = get_str(col_nom);
            if s.is_empty() { None } else { Some(s) }
        };

        let tur = col_tur.and_then(|i| row.get(i)).and_then(data_to_f64).map(|v| v.round() as i32);
        let val = col_val.and_then(|i| row.get(i)).and_then(data_to_f64).map(|v| v.round() as i32);
        let pto = col_pto.and_then(|i| row.get(i)).and_then(data_to_f64).map(|v| v.round() as i32).or(Some(1));
        let mod_raw = get_str(col_mod);
        let mod_norm = normalizar_modulo_acp(&mod_raw, tur);
        let variedad = {
            let s = get_str(col_var).to_uppercase();
            if s.is_empty() { None } else { Some(s) }
        };
        let obs = {
            let s = get_str(col_obs);
            if s.is_empty() { None } else { Some(s) }
        };

        let mut rec = ConteoBdRow {
            anio: Some(anio),
            semana,
            dia,
            fecha: fecha_iso,
            evaluacion_fecha: Some(f_reg),
            fecha_subida: Some(f_sub),
            dni,
            nombres,
            modulo: if mod_norm.is_empty() { None } else { Some(mod_norm) },
            turno: tur,
            valvula: val,
            variedad,
            punto: pto,
            tipo_evaluacion: Some(tipo_eval),
            botones_florales: Some(get_num(col_bot)),
            flores: Some(get_num(col_flo)),
            bayas_pequenas: Some(get_num(col_bpeq)),
            bayas_grandes_verdes: Some(get_num(col_bgra)),
            fase_1: Some(get_num(col_f1)),
            fase_2: Some(get_num(col_f2)),
            bayas_cremas: Some(get_num(col_bcrem)),
            bayas_maduras: Some(get_num(col_bmad)),
            bayas_cosechables: Some(get_num(col_bcos)),
            yemas_hinchadas: Some(get_num(col_yem)),
            plantas_productivas: Some(get_num(col_prod)),
            plantas_no_productivas: Some(get_num(col_noprod)),
            muestra: Some(get_num(col_mues)),
            observacion: obs,
            total_organos: None,
            total_plantas: None,
            mflores: None,
            mfases: None,
            concatenar: None,
            estado: Some("Cerrado".to_string()),
            row_id: None,
            origen_lote: Some(true),
        };
        rec.recalcular_derivados();
        out.push((excel_row_1based, rec));
    }

    Ok(out)
}
