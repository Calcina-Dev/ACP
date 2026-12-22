use anyhow::{anyhow, Context, Result};
use rust_xlsxwriter::{Format, Workbook};
use serde_json::Value;
use std::collections::{HashMap, HashSet};
use std::fs;
use std::path::Path;

use crate::io::xlsx_reader::leer_y_mapear_excel_conteo_con_filas;
use crate::models::ConteoBdRow;
use crate::norm::generar_clave_conteo_bd;

/// Exporta una tabla genérica (encabezados + filas JSON) a un archivo .xlsx nuevo.
pub fn exportar_tabla_xlsx(path: &Path, sheet_name: &str, headers: &[String], rows: &[Vec<Value>]) -> Result<()> {
    let mut wb = Workbook::new();
    let ws = wb.add_worksheet();
    let clean_sheet: String = sheet_name
        .chars()
        .filter(|c| !matches!(c, '\\' | '/' | '?' | '*' | '[' | ']' | ':'))
        .take(31)
        .collect();
    ws.set_name(if clean_sheet.is_empty() { "Datos" } else { &clean_sheet })?;

    let hdr_fmt = Format::new().set_bold();
    for (c, h) in headers.iter().enumerate() {
        ws.write_string_with_format(0, c as u16, h, &hdr_fmt)?;
    }

    for (r_idx, row) in rows.iter().enumerate() {
        let r = (r_idx + 1) as u32;
        for (c_idx, val) in row.iter().enumerate() {
            let c = c_idx as u16;
            match val {
                Value::Null => {}
                Value::Bool(b) => {
                    ws.write_boolean(r, c, *b)?;
                }
                Value::Number(n) => {
                    if let Some(f) = n.as_f64() {
                        ws.write_number(r, c, f)?;
                    } else {
                        ws.write_string(r, c, &n.to_string())?;
                    }
                }
                Value::String(s) => {
                    ws.write_string(r, c, s)?;
                }
                other => {
                    ws.write_string(r, c, &other.to_string())?;
                }
            }
        }
    }

    wb.save(path).with_context(|| format!("Error guardando Excel {}", path.display()))?;
    Ok(())
}

/// Exporta múltiples hojas en un solo libro Excel (.xlsx) con encabezados en negrita.
pub fn exportar_multi_hojas_xlsx(
    path: &Path,
    sheets: &[(&str, Vec<String>, Vec<Vec<Value>>)],
) -> Result<()> {
    let mut wb = Workbook::new();
    let hdr_fmt = Format::new().set_bold();

    for (sheet_name, headers, rows) in sheets {
        let ws = wb.add_worksheet();
        let clean_sheet: String = sheet_name
            .chars()
            .filter(|c| !matches!(c, '\\' | '/' | '?' | '*' | '[' | ']' | ':'))
            .take(31)
            .collect();
        ws.set_name(if clean_sheet.is_empty() { "Hoja" } else { &clean_sheet })?;

        for (c, h) in headers.iter().enumerate() {
            ws.write_string_with_format(0, c as u16, h, &hdr_fmt)?;
        }
        for (r_idx, row) in rows.iter().enumerate() {
            let r = (r_idx + 1) as u32;
            for (c_idx, val) in row.iter().enumerate() {
                let c = c_idx as u16;
                match val {
                    Value::Null => {}
                    Value::Bool(b) => {
                        ws.write_boolean(r, c, *b)?;
                    }
                    Value::Number(n) => {
                        if let Some(f) = n.as_f64() {
                            ws.write_number(r, c, f)?;
                        } else {
                            ws.write_string(r, c, &n.to_string())?;
                        }
                    }
                    Value::String(s) => {
                        ws.write_string(r, c, s)?;
                    }
                    other => {
                        ws.write_string(r, c, &other.to_string())?;
                    }
                }
            }
        }
    }

    wb.save(path).with_context(|| format!("Error guardando Excel {}", path.display()))?;
    Ok(())
}

/// Exporta una tabla genérica a CSV UTF-8 con BOM (compatible con Excel en español).
pub fn exportar_tabla_csv(path: &Path, headers: &[String], rows: &[Vec<Value>]) -> Result<()> {
    let mut out = String::from("\u{FEFF}");
    let esc = |s: &str| -> String {
        if s.contains(',') || s.contains('"') || s.contains('\n') || s.contains('\r') {
            format!("\"{}\"", s.replace('"', "\"\""))
        } else {
            s.to_string()
        }
    };
    out.push_str(&headers.iter().map(|h| esc(h)).collect::<Vec<_>>().join(","));
    out.push('\n');

    for row in rows {
        let line: Vec<String> = row
            .iter()
            .map(|v| match v {
                Value::Null => String::new(),
                Value::String(s) => esc(s),
                Value::Number(n) => n.to_string(),
                Value::Bool(b) => if *b { "TRUE" } else { "FALSE" }.to_string(),
                other => esc(&other.to_string()),
            })
            .collect();
        out.push_str(&line.join(","));
        out.push('\n');
    }

    fs::write(path, out.as_bytes()).with_context(|| format!("Error guardando CSV {}", path.display()))?;
    Ok(())
}

fn escribir_fila_bd_umya(ws: &mut umya_spreadsheet::Worksheet, row_1based: u32, r: &ConteoBdRow) {
    let set_str = |ws: &mut umya_spreadsheet::Worksheet, col: u32, v: &Option<String>| {
        ws.get_cell_mut((col, row_1based))
            .set_value(v.as_deref().unwrap_or(""));
    };
    let set_i32 = |ws: &mut umya_spreadsheet::Worksheet, col: u32, v: Option<i32>| {
        if let Some(n) = v {
            ws.get_cell_mut((col, row_1based)).set_value_number(n);
        } else {
            ws.get_cell_mut((col, row_1based)).set_value("");
        }
    };
    let set_f64 = |ws: &mut umya_spreadsheet::Worksheet, col: u32, v: Option<f64>| {
        if let Some(n) = v {
            ws.get_cell_mut((col, row_1based)).set_value_number(n);
        } else {
            ws.get_cell_mut((col, row_1based)).set_value("");
        }
    };

    set_i32(ws, 1, r.anio);
    set_str(ws, 2, &r.semana);
    set_str(ws, 3, &r.dia);
    set_str(ws, 4, &r.fecha);
    set_str(ws, 5, &r.evaluacion_fecha);
    set_str(ws, 6, &r.fecha_subida);
    if let Some(ref d) = r.dni {
        if let Ok(n) = d.parse::<f64>() {
            ws.get_cell_mut((7, row_1based)).set_value_number(n);
        } else {
            ws.get_cell_mut((7, row_1based)).set_value(d);
        }
    }
    set_str(ws, 8, &r.nombres);
    if let Some(ref m) = r.modulo {
        if let Ok(n) = m.parse::<f64>() {
            ws.get_cell_mut((9, row_1based)).set_value_number(n);
        } else {
            ws.get_cell_mut((9, row_1based)).set_value(m);
        }
    }
    set_i32(ws, 10, r.turno);
    set_i32(ws, 11, r.valvula);
    set_str(ws, 12, &r.variedad);
    set_i32(ws, 13, r.punto);
    set_str(ws, 14, &r.tipo_evaluacion);
    set_f64(ws, 15, r.botones_florales);
    set_f64(ws, 16, r.flores);
    set_f64(ws, 17, r.bayas_pequenas);
    set_f64(ws, 18, r.bayas_grandes_verdes);
    set_f64(ws, 19, r.fase_1);
    set_f64(ws, 20, r.fase_2);
    set_f64(ws, 21, r.bayas_cremas);
    set_f64(ws, 22, r.bayas_maduras);
    set_f64(ws, 23, r.bayas_cosechables);
    set_f64(ws, 24, r.yemas_hinchadas);
    set_f64(ws, 25, r.plantas_productivas);
    set_f64(ws, 26, r.plantas_no_productivas);
    set_f64(ws, 27, r.muestra);
    set_str(ws, 28, &r.observacion);
    set_f64(ws, 29, r.total_organos);
    set_f64(ws, 30, r.total_plantas);
    set_str(ws, 31, &r.mflores);
    set_str(ws, 32, &r.mfases);
    set_str(ws, 33, &r.concatenar);
    set_str(ws, 34, &r.estado);
}

#[derive(Debug, Clone)]
pub struct VolcadoExcelResult {
    pub n_agregadas: usize,
    pub n_reemplazadas: usize,
    pub n_eliminadas: usize,
    pub n_omitidas: usize,
    pub total_acumulado: usize,
}

/// Actualiza la hoja "BD" de un libro Excel existente preservando el resto de hojas (copia temporal + reemplazo atómico).
pub fn volcar_lote_a_excel_bd(
    ruta_destino: &Path,
    lote: &[ConteoBdRow],
    reemplazar_duplicados: bool,
) -> Result<VolcadoExcelResult> {
    let empty_del: HashSet<String> = HashSet::new();
    volcar_lote_a_excel_bd_con_borrados(ruta_destino, lote, reemplazar_duplicados, &empty_del)
}

/// Actualiza la hoja "BD" (inserta nuevas, reemplaza existentes y sincroniza borrados eliminando filas cuyas claves estén en `claves_a_eliminar`).
pub fn volcar_lote_a_excel_bd_con_borrados(
    ruta_destino: &Path,
    lote: &[ConteoBdRow],
    reemplazar_duplicados: bool,
    claves_a_eliminar: &HashSet<String>,
) -> Result<VolcadoExcelResult> {
    if !ruta_destino.exists() {
        return Err(anyhow!("No se encontró el libro Excel destino: {}", ruta_destino.display()));
    }
    if lote.is_empty() && claves_a_eliminar.is_empty() {
        return Err(anyhow!("No hay registros ni borrados pendientes para volcar."));
    }

    // 1. Copia temporal local + respaldo de seguridad antes de modificar el archivo destino
    let ts_ms = chrono::Utc::now().timestamp_millis();
    let backup_dir = std::env::temp_dir().join("acp_conteo_backups");
    let _ = fs::create_dir_all(&backup_dir);
    let fname = ruta_destino
        .file_name()
        .and_then(|s| s.to_str())
        .unwrap_or("Conteo_de_Fruta.xlsx");
    let _ = fs::copy(ruta_destino, backup_dir.join(format!("bak_{}_{}", ts_ms, fname)));

    let tmp_path = std::env::temp_dir().join(format!("conteo_bd_tmp_{}.xlsx", ts_ms));
    fs::copy(ruta_destino, &tmp_path)
        .with_context(|| format!("No se pudo copiar {} a temporal", ruta_destino.display()))?;

    // 2. Leer claves existentes con su número de fila real 1-based en Excel (evita sobrescribir filas incorrectas)
    let existentes = leer_y_mapear_excel_conteo_con_filas(&tmp_path, Some("BD"))?;
    let mut key_to_excel_row: HashMap<String, u32> = HashMap::with_capacity(existentes.len());
    for (excel_row_1based, r) in &existentes {
        key_to_excel_row
            .entry(generar_clave_conteo_bd(r))
            .or_insert(*excel_row_1based);
    }

    // Deduplicar lote conservando la última ocurrencia
    let mut lote_dedup: Vec<&ConteoBdRow> = Vec::new();
    let mut seen_idx: HashMap<String, usize> = HashMap::new();
    for r in lote {
        let k = generar_clave_conteo_bd(r);
        if let Some(&pos) = seen_idx.get(&k) {
            lote_dedup[pos] = r;
        } else {
            seen_idx.insert(k, lote_dedup.len());
            lote_dedup.push(r);
        }
    }

    let mut nuevas: Vec<&ConteoBdRow> = Vec::new();
    let mut a_reemplazar: Vec<(u32, &ConteoBdRow)> = Vec::new();
    let mut n_omitidas = 0usize;
    let mut claves_en_lote: HashSet<String> = HashSet::with_capacity(lote_dedup.len());

    for r in lote_dedup {
        let k = generar_clave_conteo_bd(r);
        claves_en_lote.insert(k.clone());
        if let Some(&excel_row) = key_to_excel_row.get(&k) {
            if reemplazar_duplicados {
                a_reemplazar.push((excel_row, r));
            } else {
                n_omitidas += 1;
            }
        } else {
            nuevas.push(r);
        }
    }

    // Identificar filas en Excel que deben eliminarse (clave canónica en `claves_a_eliminar` y NO presente en `lote`)
    let claves_del_norm: HashSet<String> = claves_a_eliminar
        .iter()
        .map(|k| crate::norm::normalizar_clave_conteo_bd_str(k))
        .collect();
    let mut filas_a_eliminar: Vec<u32> = Vec::new();
    if !claves_del_norm.is_empty() {
        for (excel_row_1based, r) in &existentes {
            let k = generar_clave_conteo_bd(r);
            if claves_del_norm.contains(&k) && !claves_en_lote.contains(&k) {
                filas_a_eliminar.push(*excel_row_1based);
            }
        }
        // Orden descendente estricto
        filas_a_eliminar.sort_unstable_by(|a, b| b.cmp(a));
        filas_a_eliminar.dedup();
    }

    if nuevas.is_empty() && a_reemplazar.is_empty() && filas_a_eliminar.is_empty() {
        let _ = fs::remove_file(&tmp_path);
        return Ok(VolcadoExcelResult {
            n_agregadas: 0,
            n_reemplazadas: 0,
            n_eliminadas: 0,
            n_omitidas,
            total_acumulado: existentes.len(),
        });
    }

    // 3. Abrir con umya-spreadsheet y modificar solo la hoja BD
    let mut book = umya_spreadsheet::reader::xlsx::read(&tmp_path)
        .map_err(|e| anyhow!("Error abriendo libro con umya-spreadsheet: {:?}", e))?;
    let ws = book
        .get_sheet_by_name_mut("BD")
        .ok_or_else(|| anyhow!("La hoja 'BD' no existe en el libro destino."))?;

    // Mapa fila 1-based -> ConteoBdRow para borrado O(1) por intercambio con la última fila
    // (evita `ws.remove_row` que escanea 3.7M celdas en libros de 110k+ filas y congelaba la app).
    let mut row_map: HashMap<u32, ConteoBdRow> = existentes.iter().cloned().collect();

    let mut max_row = ws.get_highest_row();
    for (row_num, r) in &a_reemplazar {
        escribir_fila_bd_umya(ws, *row_num, r);
        row_map.insert(*row_num, (*r).clone());
    }
    for r in &nuevas {
        max_row += 1;
        escribir_fila_bd_umya(ws, max_row, r);
        row_map.insert(max_row, (*r).clone());
    }
    // Eliminar filas borradas en O(1) por fila: intercambiar con `max_row` y limpiar las 34 celdas de `max_row`
    for &row_num in &filas_a_eliminar {
        while max_row > 1 && !row_map.contains_key(&max_row) {
            max_row -= 1;
        }
        if row_num > max_row || max_row <= 1 {
            continue;
        }
        if row_num < max_row {
            if let Some(last_row_data) = row_map.remove(&max_row) {
                escribir_fila_bd_umya(ws, row_num, &last_row_data);
                row_map.insert(row_num, last_row_data);
            }
        } else {
            row_map.remove(&row_num);
        }
        for col in 1u32..=34u32 {
            ws.get_cell_value_mut((col, max_row)).set_value("");
        }
        max_row = max_row.saturating_sub(1);
    }

    umya_spreadsheet::writer::xlsx::write(&book, &tmp_path)
        .map_err(|e| anyhow!("Error guardando libro modificado: {:?}", e))?;

    // 4. Sobrescribir destino
    fs::copy(&tmp_path, ruta_destino).with_context(|| {
        format!(
            "No se pudo sobrescribir {} (¿está abierto en Excel?)",
            ruta_destino.display()
        )
    })?;
    let _ = fs::remove_file(&tmp_path);

    let n_eliminadas = filas_a_eliminar.len();
    Ok(VolcadoExcelResult {
        n_agregadas: nuevas.len(),
        n_reemplazadas: a_reemplazar.len(),
        n_eliminadas,
        n_omitidas,
        total_acumulado: (existentes.len() + nuevas.len()).saturating_sub(n_eliminadas),
    })
}
