use anyhow::{Context, Result};
use chrono::{Duration, NaiveDate};
use quick_xml::events::Event;
use quick_xml::Reader;
use std::collections::{HashMap, HashSet};
use std::fs::File;
use std::io::Read;
use std::path::Path;
use zip::ZipArchive;

use crate::models::{DniInfo, ProgramacionRow};
use crate::norm::{
    calcular_lunes_semana_iso, clasificar_color_dia, limpiar_modulo_texto, normalizar_dia_es,
    normalizar_modulo_acp, obtener_semana_en_curso_lima, parsear_muestra_programacion,
};

#[derive(Debug, Clone)]
struct ParsedCell {
    row: u32,
    col: u32,
    text: Option<String>,
    num: Option<f64>,
    fill_rgb: Option<String>,
}

/// Convierte referencia de columna Excel ("A" -> 1, "Z" -> 26, "AA" -> 27).
fn col_letters_to_idx(letters: &str) -> u32 {
    let mut acc: u32 = 0;
    for b in letters.bytes() {
        if b.is_ascii_alphabetic() {
            acc = acc * 26 + ((b.to_ascii_uppercase() - b'A') as u32 + 1);
        }
    }
    acc
}

/// Separa "AB12" en (col=28, row=12).
fn parse_cell_ref(r: &str) -> Option<(u32, u32)> {
    let split = r.find(|c: char| c.is_ascii_digit())?;
    let col = col_letters_to_idx(&r[..split]);
    let row = r[split..].parse::<u32>().ok()?;
    Some((col, row))
}

fn read_zip_string(archive: &mut ZipArchive<File>, entry_name: &str) -> Option<String> {
    let mut f = archive.by_name(entry_name).ok()?;
    let mut s = String::new();
    f.read_to_string(&mut s).ok()?;
    Some(s)
}

/// Parsea `xl/sharedStrings.xml` devolviendo el vector de strings compartidos.
fn parse_shared_strings(xml: &str) -> Vec<String> {
    let mut reader = Reader::from_str(xml);
    reader.config_mut().trim_text(false);
    let mut buf = Vec::new();
    let mut out = Vec::new();
    let mut in_si = false;
    let mut in_t = false;
    let mut cur = String::new();

    loop {
        match reader.read_event_into(&mut buf) {
            Ok(Event::Start(ref e)) => match e.local_name().as_ref() {
                b"si" => {
                    in_si = true;
                    cur.clear();
                }
                b"t" if in_si => {
                    in_t = true;
                }
                _ => {}
            },
            Ok(Event::Text(e)) if in_si && in_t => {
                if let Ok(t) = e.unescape() {
                    cur.push_str(&t);
                }
            }
            Ok(Event::End(ref e)) => match e.local_name().as_ref() {
                b"t" => in_t = false,
                b"si" => {
                    in_si = false;
                    out.push(cur.clone());
                }
                _ => {}
            },
            Ok(Event::Eof) | Err(_) => break,
            _ => {}
        }
        buf.clear();
    }
    out
}

/// Parsea `xl/styles.xml` devolviendo un mapa `style_idx (xf) -> Option<fill_rgb>` (ej. "FF34A853").
fn parse_style_fill_rgbs(xml: &str) -> Vec<Option<String>> {
    let mut reader = Reader::from_str(xml);
    reader.config_mut().trim_text(true);
    let mut buf = Vec::new();

    let mut fills: Vec<Option<String>> = Vec::new();
    let mut xf_fill_ids: Vec<usize> = Vec::new();

    let mut in_fills = false;
    let mut in_fill = false;
    let mut cur_fill_rgb: Option<String> = None;
    let mut in_cell_xfs = false;

    loop {
        match reader.read_event_into(&mut buf) {
            Ok(Event::Start(ref e)) => match e.local_name().as_ref() {
                b"fills" => in_fills = true,
                b"fill" if in_fills => {
                    in_fill = true;
                    cur_fill_rgb = None;
                }
                b"fgColor" if in_fill => {
                    let mut rgb: Option<String> = None;
                    let mut theme: Option<String> = None;
                    let mut tint: Option<String> = None;
                    for attr in e.attributes().flatten() {
                        match attr.key.local_name().as_ref() {
                            b"rgb" => rgb = attr.unescape_value().ok().map(|v| v.to_string()),
                            b"theme" => theme = attr.unescape_value().ok().map(|v| v.to_string()),
                            b"tint" => tint = attr.unescape_value().ok().map(|v| v.to_string()),
                            _ => {}
                        }
                    }
                    if let Some(r) = rgb {
                        cur_fill_rgb = Some(r);
                    } else if let Some(th) = theme {
                        let t_round = tint
                            .and_then(|s| s.parse::<f64>().ok())
                            .map(|v| format!("{:.2}", v))
                            .unwrap_or_else(|| "0.00".to_string());
                        cur_fill_rgb = Some(format!("THEME:{}:{}", th, t_round));
                    }
                }
                b"cellXfs" => in_cell_xfs = true,
                b"xf" if in_cell_xfs => {
                    let mut fid = 0usize;
                    for attr in e.attributes().flatten() {
                        if attr.key.local_name().as_ref() == b"fillId" {
                            if let Ok(v) = attr.unescape_value() {
                                fid = v.parse::<usize>().unwrap_or(0);
                            }
                        }
                    }
                    xf_fill_ids.push(fid);
                }
                _ => {}
            },
            Ok(Event::Empty(ref e)) => match e.local_name().as_ref() {
                b"fgColor" if in_fill => {
                    let mut rgb: Option<String> = None;
                    let mut theme: Option<String> = None;
                    let mut tint: Option<String> = None;
                    for attr in e.attributes().flatten() {
                        match attr.key.local_name().as_ref() {
                            b"rgb" => rgb = attr.unescape_value().ok().map(|v| v.to_string()),
                            b"theme" => theme = attr.unescape_value().ok().map(|v| v.to_string()),
                            b"tint" => tint = attr.unescape_value().ok().map(|v| v.to_string()),
                            _ => {}
                        }
                    }
                    if let Some(r) = rgb {
                        cur_fill_rgb = Some(r);
                    } else if let Some(th) = theme {
                        let t_round = tint
                            .and_then(|s| s.parse::<f64>().ok())
                            .map(|v| format!("{:.2}", v))
                            .unwrap_or_else(|| "0.00".to_string());
                        cur_fill_rgb = Some(format!("THEME:{}:{}", th, t_round));
                    }
                }
                b"fill" if in_fills => {
                    fills.push(None);
                }
                b"xf" if in_cell_xfs => {
                    let mut fid = 0usize;
                    for attr in e.attributes().flatten() {
                        if attr.key.local_name().as_ref() == b"fillId" {
                            if let Ok(v) = attr.unescape_value() {
                                fid = v.parse::<usize>().unwrap_or(0);
                            }
                        }
                    }
                    xf_fill_ids.push(fid);
                }
                _ => {}
            },
            Ok(Event::End(ref e)) => match e.local_name().as_ref() {
                b"fill" if in_fills => {
                    fills.push(cur_fill_rgb.take());
                    in_fill = false;
                }
                b"fills" => in_fills = false,
                b"cellXfs" => in_cell_xfs = false,
                _ => {}
            },
            Ok(Event::Eof) | Err(_) => break,
            _ => {}
        }
        buf.clear();
    }

    xf_fill_ids
        .into_iter()
        .map(|fid| fills.get(fid).cloned().flatten())
        .collect()
}

/// Mapea nombre de hoja -> ruta XML dentro del ZIP (`xl/worksheets/sheetN.xml`).
fn parse_workbook_sheets(wb_xml: &str, rels_xml: &str) -> Vec<(String, String)> {
    let mut rid_to_target: HashMap<String, String> = HashMap::new();
    {
        let mut reader = Reader::from_str(rels_xml);
        let mut buf = Vec::new();
        loop {
            match reader.read_event_into(&mut buf) {
                Ok(Event::Empty(ref e)) | Ok(Event::Start(ref e))
                    if e.local_name().as_ref() == b"Relationship" =>
                {
                    let mut id = String::new();
                    let mut target = String::new();
                    for attr in e.attributes().flatten() {
                        match attr.key.local_name().as_ref() {
                            b"Id" => id = attr.unescape_value().unwrap_or_default().to_string(),
                            b"Target" => {
                                target = attr.unescape_value().unwrap_or_default().to_string()
                            }
                            _ => {}
                        }
                    }
                    if !id.is_empty() && !target.is_empty() {
                        rid_to_target.insert(id, target);
                    }
                }
                Ok(Event::Eof) | Err(_) => break,
                _ => {}
            }
            buf.clear();
        }
    }

    let mut sheets = Vec::new();
    let mut reader = Reader::from_str(wb_xml);
    let mut buf = Vec::new();
    loop {
        match reader.read_event_into(&mut buf) {
            Ok(Event::Empty(ref e)) | Ok(Event::Start(ref e))
                if e.local_name().as_ref() == b"sheet" =>
            {
                let mut name = String::new();
                let mut rid = String::new();
                for attr in e.attributes().flatten() {
                    let key_bytes = attr.key.as_ref();
                    if key_bytes == b"name" {
                        name = attr.unescape_value().unwrap_or_default().to_string();
                    } else if key_bytes == b"r:id" || attr.key.local_name().as_ref() == b"id" {
                        rid = attr.unescape_value().unwrap_or_default().to_string();
                    }
                }
                if let Some(tgt) = rid_to_target.get(&rid) {
                    let clean = tgt.trim_start_matches('/').trim_start_matches("xl/");
                    sheets.push((name, format!("xl/{}", clean)));
                }
            }
            Ok(Event::Eof) | Err(_) => break,
            _ => {}
        }
        buf.clear();
    }
    sheets
}

/// Parsea una hoja XML extrayendo celdas (texto, número, fill_rgb) y conjunto de filas ocultas.
fn parse_worksheet_cells(
    xml: &str,
    shared_strings: &[String],
    style_rgbs: &[Option<String>],
) -> (Vec<ParsedCell>, HashSet<u32>) {
    let mut reader = Reader::from_str(xml);
    reader.config_mut().trim_text(false);
    let mut buf = Vec::new();

    let mut cells = Vec::new();
    let mut hidden_rows = HashSet::new();

    let mut cur_row: u32 = 0;
    let mut cur_col: u32 = 0;
    let mut cur_type = String::new();
    let mut cur_style: usize = 0;
    let mut in_c = false;
    let mut in_v = false;
    let mut in_is_t = false;
    let mut cur_val = String::new();

    loop {
        match reader.read_event_into(&mut buf) {
            Ok(Event::Start(ref e)) => match e.local_name().as_ref() {
                b"row" => {
                    let mut r_num = 0u32;
                    let mut is_hid = false;
                    for attr in e.attributes().flatten() {
                        match attr.key.local_name().as_ref() {
                            b"r" => {
                                r_num = attr
                                    .unescape_value()
                                    .unwrap_or_default()
                                    .parse::<u32>()
                                    .unwrap_or(0);
                            }
                            b"hidden" => {
                                let v = attr.unescape_value().unwrap_or_default();
                                if v == "1" || v.eq_ignore_ascii_case("true") {
                                    is_hid = true;
                                }
                            }
                            _ => {}
                        }
                    }
                    cur_row = r_num;
                    if is_hid && r_num > 0 {
                        hidden_rows.insert(r_num);
                    }
                }
                b"c" => {
                    in_c = true;
                    cur_type.clear();
                    cur_style = 0;
                    cur_val.clear();
                    cur_col = 0;
                    for attr in e.attributes().flatten() {
                        match attr.key.local_name().as_ref() {
                            b"r" => {
                                let r_str = attr.unescape_value().unwrap_or_default();
                                if let Some((c, r)) = parse_cell_ref(&r_str) {
                                    cur_col = c;
                                    cur_row = r;
                                }
                            }
                            b"t" => {
                                cur_type = attr.unescape_value().unwrap_or_default().to_string();
                            }
                            b"s" => {
                                cur_style = attr
                                    .unescape_value()
                                    .unwrap_or_default()
                                    .parse::<usize>()
                                    .unwrap_or(0);
                            }
                            _ => {}
                        }
                    }
                }
                b"v" if in_c => {
                    in_v = true;
                    cur_val.clear();
                }
                b"t" if in_c && cur_type == "inlineStr" => {
                    in_is_t = true;
                }
                _ => {}
            },
            Ok(Event::Empty(ref e)) => match e.local_name().as_ref() {
                b"row" => {
                    let mut r_num = 0u32;
                    let mut is_hid = false;
                    for attr in e.attributes().flatten() {
                        match attr.key.local_name().as_ref() {
                            b"r" => {
                                r_num = attr
                                    .unescape_value()
                                    .unwrap_or_default()
                                    .parse::<u32>()
                                    .unwrap_or(0);
                            }
                            b"hidden" => {
                                let v = attr.unescape_value().unwrap_or_default();
                                if v == "1" || v.eq_ignore_ascii_case("true") {
                                    is_hid = true;
                                }
                            }
                            _ => {}
                        }
                    }
                    if is_hid && r_num > 0 {
                        hidden_rows.insert(r_num);
                    }
                }
                b"c" => {
                    let mut c_col = 0u32;
                    let mut c_row = cur_row;
                    let mut c_style = 0usize;
                    for attr in e.attributes().flatten() {
                        match attr.key.local_name().as_ref() {
                            b"r" => {
                                let r_str = attr.unescape_value().unwrap_or_default();
                                if let Some((c, r)) = parse_cell_ref(&r_str) {
                                    c_col = c;
                                    c_row = r;
                                }
                            }
                            b"s" => {
                                c_style = attr
                                    .unescape_value()
                                    .unwrap_or_default()
                                    .parse::<usize>()
                                    .unwrap_or(0);
                            }
                            _ => {}
                        }
                    }
                    let fill_rgb = style_rgbs.get(c_style).cloned().flatten();
                    if c_col > 0 && c_row > 0 && fill_rgb.is_some() {
                        cells.push(ParsedCell {
                            row: c_row,
                            col: c_col,
                            text: None,
                            num: None,
                            fill_rgb,
                        });
                    }
                }
                _ => {}
            },
            Ok(Event::Text(e)) if in_c && (in_v || in_is_t) => {
                if let Ok(t) = e.unescape() {
                    cur_val.push_str(&t);
                }
            }
            Ok(Event::End(ref e)) => match e.local_name().as_ref() {
                b"v" => in_v = false,
                b"t" => in_is_t = false,
                b"c" if in_c => {
                    in_c = false;
                    let fill_rgb = style_rgbs.get(cur_style).cloned().flatten();
                    let (text, num) = match cur_type.as_str() {
                        "s" => {
                            let idx = cur_val.trim().parse::<usize>().ok();
                            let s = idx.and_then(|i| shared_strings.get(i).cloned());
                            (s, None)
                        }
                        "str" | "inlineStr" => {
                            let s = if cur_val.is_empty() {
                                None
                            } else {
                                Some(cur_val.clone())
                            };
                            (s, None)
                        }
                        "b" => (Some(cur_val.clone()), None),
                        "e" => (None, None),
                        _ => {
                            if let Ok(n) = cur_val.trim().parse::<f64>() {
                                (None, Some(n))
                            } else if !cur_val.trim().is_empty() {
                                (Some(cur_val.clone()), None)
                            } else {
                                (None, None)
                            }
                        }
                    };
                    if cur_col > 0 && cur_row > 0 && (text.is_some() || num.is_some() || fill_rgb.is_some()) {
                        cells.push(ParsedCell {
                            row: cur_row,
                            col: cur_col,
                            text,
                            num,
                            fill_rgb,
                        });
                    }
                }
                _ => {}
            },
            Ok(Event::Eof) | Err(_) => break,
            _ => {}
        }
        buf.clear();
    }

    (cells, hidden_rows)
}

/// Extrae catálogo de DNI de una hoja "DNI" ya parseada.
fn extraer_dni_desde_celdas(cells: &[ParsedCell]) -> HashMap<String, DniInfo> {
    let mut by_row: HashMap<u32, HashMap<u32, &ParsedCell>> = HashMap::new();
    for c in cells {
        by_row.entry(c.row).or_default().insert(c.col, c);
    }
    let Some(header_row) = by_row.get(&1) else {
        return HashMap::new();
    };
    let mut col_d = 1u32;
    let mut col_n = 2u32;
    let mut col_eq: Option<u32> = None;
    let mut col_cg: Option<u32> = None;
    let mut col_md: Option<u32> = None;

    for (&col, cell) in header_row {
        let h = cell.text.as_deref().unwrap_or("").trim().to_lowercase();
        if h.starts_with("dni") {
            col_d = col;
        } else if h.contains("evalua") || h.contains("nombre") || h.contains("personal") || h.contains("trabajador") {
            col_n = col;
        } else if h.starts_with("equipo") {
            col_eq = Some(col);
        } else if h.contains("cargo") {
            col_cg = Some(col);
        } else if h.contains("modulo") || h.contains("módulo") {
            col_md = Some(col);
        }
    }

    let cell_to_str = |c: Option<&&ParsedCell>| -> String {
        match c {
            Some(cell) => {
                if let Some(n) = cell.num {
                    (n.round() as i64).to_string()
                } else {
                    cell.text.as_deref().unwrap_or("").trim().to_string()
                }
            }
            None => String::new(),
        }
    };

    let mut out = HashMap::new();
    let mut rows: Vec<u32> = by_row.keys().copied().filter(|&r| r > 1).collect();
    rows.sort_unstable();
    for r in rows {
        let cols = &by_row[&r];
        let dni = cell_to_str(cols.get(&col_d));
        let nombre = cell_to_str(cols.get(&col_n));
        if dni.is_empty() || nombre.is_empty() {
            continue;
        }
        let eq_raw = col_eq.map(|c| cell_to_str(cols.get(&c))).unwrap_or_default();
        let tiene_eq = eq_raw.to_lowercase().starts_with("si") || eq_raw.to_lowercase().starts_with("sí");
        let cargo = col_cg
            .map(|c| cell_to_str(cols.get(&c)))
            .filter(|s| !s.is_empty())
            .unwrap_or_else(|| "Evaluador".to_string());
        let mod_asig = col_md.map(|c| cell_to_str(cols.get(&c))).unwrap_or_default();

        out.entry(dni.clone()).or_insert(DniInfo {
            dni,
            nombre_completo: nombre,
            cargo,
            modulo_asignado: mod_asig,
            equipo: if tiene_eq { "Si".to_string() } else { "No".to_string() },
            tiene_equipo: tiene_eq,
        });
    }
    out
}

/// Extrae únicamente la hoja `DNI` de un libro de programación `.xlsx` para conocer `Tiene_Equipo` y nombres.
pub fn leer_master_dni_desde_xlsx(path: &Path) -> HashMap<String, DniInfo> {
    let Ok(file) = File::open(path) else {
        return HashMap::new();
    };
    let Ok(mut archive) = ZipArchive::new(file) else {
        return HashMap::new();
    };
    let Some(wb_xml) = read_zip_string(&mut archive, "xl/workbook.xml") else {
        return HashMap::new();
    };
    let Some(rels_xml) = read_zip_string(&mut archive, "xl/_rels/workbook.xml.rels") else {
        return HashMap::new();
    };
    let shared_strings = read_zip_string(&mut archive, "xl/sharedStrings.xml")
        .map(|s| parse_shared_strings(&s))
        .unwrap_or_default();
    let style_rgbs = read_zip_string(&mut archive, "xl/styles.xml")
        .map(|s| parse_style_fill_rgbs(&s))
        .unwrap_or_default();
    let sheets = parse_workbook_sheets(&wb_xml, &rels_xml);
    if let Some((_, dni_path)) = sheets.iter().find(|(nm, _)| nm.eq_ignore_ascii_case("DNI")) {
        if let Some(xml) = read_zip_string(&mut archive, dni_path) {
            let (dni_cells, _) = parse_worksheet_cells(&xml, &shared_strings, &style_rgbs);
            return extraer_dni_desde_celdas(&dni_cells);
        }
    }
    HashMap::new()
}

/// Reemplazo nativo en Rust de `parse_archivo_programacion_con_colores` (`tidyxl` + filas ocultas).
pub fn parse_archivo_programacion_con_colores(
    path: &Path,
    semana_override: Option<i32>,
    master_dni: Option<&HashMap<String, DniInfo>>,
) -> Result<Vec<ProgramacionRow>> {
    let file = File::open(path).with_context(|| format!("No se pudo abrir {}", path.display()))?;
    let mut archive = ZipArchive::new(file).context("Archivo .xlsx inválido (ZIP)")?;

    let wb_xml = read_zip_string(&mut archive, "xl/workbook.xml")
        .context("Falta xl/workbook.xml")?;
    let rels_xml = read_zip_string(&mut archive, "xl/_rels/workbook.xml.rels")
        .context("Falta xl/_rels/workbook.xml.rels")?;
    let shared_strings = read_zip_string(&mut archive, "xl/sharedStrings.xml")
        .map(|s| parse_shared_strings(&s))
        .unwrap_or_default();
    let style_rgbs = read_zip_string(&mut archive, "xl/styles.xml")
        .map(|s| parse_style_fill_rgbs(&s))
        .unwrap_or_default();

    let sheets = parse_workbook_sheets(&wb_xml, &rels_xml);
    if sheets.is_empty() {
        return Ok(Vec::new());
    }

    // 1. Extraer DNI local si existe hoja "DNI"
    let mut dni_lookup: HashMap<String, DniInfo> = HashMap::new();
    if let Some(m) = master_dni {
        for (k, v) in m {
            dni_lookup.insert(k.clone(), v.clone());
        }
    }
    if let Some((_, dni_path)) = sheets.iter().find(|(nm, _)| nm.eq_ignore_ascii_case("DNI")) {
        if let Some(xml) = read_zip_string(&mut archive, dni_path) {
            let (dni_cells, _) = parse_worksheet_cells(&xml, &shared_strings, &style_rgbs);
            let local_dni = extraer_dni_desde_celdas(&dni_cells);
            for (k, v) in local_dni {
                dni_lookup.insert(k, v); // local tiene prioridad igual que bind_rows(local, master)
            }
        }
    }

    // 2. Determinar semana
    let file_name = path
        .file_name()
        .and_then(|s| s.to_str())
        .unwrap_or("");
    let sem_val = semana_override.unwrap_or_else(|| {
        let digits: String = file_name.chars().filter(|c| c.is_ascii_digit()).collect();
        digits
            .parse::<i32>()
            .ok()
            .filter(|&v| (1..=53).contains(&v))
            .unwrap_or_else(obtener_semana_en_curso_lima)
    });
    let fecha_lunes = calcular_lunes_semana_iso(sem_val, None);
    let origen = if file_name.to_uppercase().contains("SEMANA_ACTUAL") {
        "OneDrive (Semana Actual)"
    } else {
        "Red G: (Histórico)"
    };

    let mut out_rows: Vec<ProgramacionRow> = Vec::new();

    for (sh_name, sh_path) in &sheets {
        let sh_up = sh_name.to_uppercase();
        if !(sh_up.starts_with("MOD") || sh_up.contains("TEST")) {
            continue;
        }
        let Some(xml) = read_zip_string(&mut archive, sh_path) else {
            continue;
        };
        let (cells, hidden_rows) = parse_worksheet_cells(&xml, &shared_strings, &style_rgbs);
        if cells.is_empty() {
            continue;
        }

        // Extraer leyenda de días (filas 3..=12, cols 1..=4) y columna "LIDER DE TURNO" por día (ej. D4="LIDER DE TURNO", D5=DNI del líder de Lunes)
        let col_lider_turno = cells
            .iter()
            .filter(|c| (3..=6).contains(&c.row) && (1..=6).contains(&c.col))
            .find_map(|c| {
                let txt = c.text.as_deref()?;
                let norm: String = txt
                    .chars()
                    .map(|ch| match ch {
                        'í' | 'Í' => 'I',
                        _ => ch.to_ascii_uppercase(),
                    })
                    .collect();
                if norm.contains("LIDER") && norm.contains("TURNO") {
                    Some(c.col)
                } else {
                    None
                }
            })
            .unwrap_or(4);

        let mut leyenda: HashMap<String, (&'static str, NaiveDate)> = HashMap::new();
        let mut lider_por_dia: HashMap<&'static str, String> = HashMap::new();
        for c in &cells {
            if (3..=12).contains(&c.row) && (1..=4).contains(&c.col) {
                if let Some(ref txt) = c.text {
                    if let Some(dia_norm) = normalizar_dia_es(txt) {
                        let offset = match dia_norm {
                            "Lunes" => 0,
                            "Martes" => 1,
                            "Miércoles" => 2,
                            "Jueves" => 3,
                            "Viernes" => 4,
                            "Sábado" => 5,
                            _ => 0,
                        };
                        if let Some(ref rgb) = c.fill_rgb {
                            leyenda.entry(rgb.clone()).or_insert((
                                dia_norm,
                                fecha_lunes + Duration::days(offset),
                            ));
                        }
                        // Leer LIDER DE TURNO asignado a este día (misma fila, col D / col_lider_turno)
                        if let Some(lt_cell) = cells.iter().find(|x| x.row == c.row && x.col == col_lider_turno) {
                            let lt_raw = if let Some(n) = lt_cell.num {
                                if n > 0.0 { (n.round() as i64).to_string() } else { String::new() }
                            } else {
                                lt_cell.text.as_deref().unwrap_or("").trim().to_string()
                            };
                            if !lt_raw.is_empty() && !matches!(lt_raw.as_str(), "0" | "-" | "--" | "N/A" | "NA") {
                                let resolved = dni_lookup
                                    .get(&lt_raw)
                                    .map(|d| d.nombre_completo.clone())
                                    .filter(|s| !s.trim().is_empty())
                                    .unwrap_or(lt_raw);
                                lider_por_dia.insert(dia_norm, resolved);
                            }
                        }
                    }
                }
            }
        }

        // Encabezado estático B2 ya no se usa como fallback (solo LIDER DE TURNO de col. D); se conserva referencia por claridad
        let _lider_modulo = cells
            .iter()
            .filter(|c| c.row <= 3)
            .find_map(|c| {
                let txt = c.text.as_deref()?;
                let norm: String = txt
                    .chars()
                    .map(|ch| match ch {
                        'í' | 'Í' => 'I',
                        _ => ch.to_ascii_uppercase(),
                    })
                    .collect();
                if !norm.contains("LIDER") {
                    return None;
                }
                let after_colon = txt
                    .split_once(':')
                    .map(|(_, r)| r.trim())
                    .unwrap_or_else(|| {
                        // Sin ":", quitar la palabra LIDER / LÍDER
                        let mut s = txt.trim();
                        for prefix in ["LIDER", "LÍDER", "Lider", "Líder", "lider", "líder"] {
                            if let Some(rest) = s.strip_prefix(prefix) {
                                s = rest.trim();
                                break;
                            }
                        }
                        s
                    });
                if !after_colon.is_empty() {
                    return Some(after_colon.to_string());
                }
                // Si el nombre está en la celda adyacente derecha (ej. B2="LIDER:", C2="NORA")
                cells
                    .iter()
                    .find(|adj| adj.row == c.row && adj.col == c.col + 1)
                    .and_then(|adj| adj.text.as_deref())
                    .map(|s| s.trim())
                    .filter(|s| !s.is_empty())
                    .map(|s| s.to_string())
            })
            .unwrap_or_else(|| "No especificado".to_string());

        // Detectar fila de encabezados (row 2..=5 que empiece con "mod" o "mód")
        let header_row = cells
            .iter()
            .filter(|c| (2..=5).contains(&c.row))
            .find(|c| {
                let t = c.text.as_deref().unwrap_or("").trim().to_lowercase();
                t.starts_with("mod") || t.starts_with("mód")
            })
            .map(|c| c.row)
            .unwrap_or(3);

        let mut col_mod = None;
        let mut col_tur = None;
        let mut col_valv = None;
        let mut col_var = None;
        let mut col_flores = None;
        let mut col_fases = None;
        let mut col_florac = None;
        let mut col_pesos = None;
        let mut col_inducc = None;
        let mut col_m_flores = None;
        let mut col_m_fases = None;

        for c in cells.iter().filter(|c| c.row == header_row) {
            let h = c.text.as_deref().unwrap_or("").trim().to_lowercase();
            if col_mod.is_none() && (h.starts_with("módulo") || h.starts_with("modulo") || h.starts_with("mod")) {
                col_mod = Some(c.col);
            } else if col_tur.is_none() && (h.starts_with("turno") || h == "tur") {
                col_tur = Some(c.col);
            } else if col_valv.is_none() && (h.starts_with("válvula") || h.starts_with("valvula") || h == "valv") {
                col_valv = Some(c.col);
            } else if col_var.is_none() && (h.starts_with("variedad") || h == "var") {
                col_var = Some(c.col);
            } else if col_flores.is_none() && h.contains("conteo") && h.contains("flor") {
                col_flores = Some(c.col);
            } else if col_fases.is_none() && h.contains("conteo") && h.contains("fase") {
                col_fases = Some(c.col);
            } else if col_florac.is_none() && (h.starts_with("floración") || h.starts_with("floracion")) {
                col_florac = Some(c.col);
            } else if col_pesos.is_none() && h.starts_with("peso") {
                col_pesos = Some(c.col);
            } else if col_inducc.is_none() && (h.contains("inducción") || h.contains("induccion")) {
                col_inducc = Some(c.col);
            } else if col_m_flores.is_none() && (h.starts_with("m. flor") || h.starts_with("m flor") || h.starts_with("m.flor") || h.starts_with("mflor")) {
                col_m_flores = Some(c.col);
            } else if col_m_fases.is_none() && (h.starts_with("m. fase") || h.starts_with("m fase") || h.starts_with("m.fase") || h.starts_with("mfase")) {
                col_m_fases = Some(c.col);
            }
        }

        let (Some(c_valv), Some(c_mod)) = (col_valv, col_mod) else {
            continue;
        };

        // Indexar celdas por (row, col) excluyendo header y filas ocultas
        let mut by_row: HashMap<u32, HashMap<u32, &ParsedCell>> = HashMap::new();
        for c in &cells {
            if c.row > header_row && !hidden_rows.contains(&c.row) {
                by_row.entry(c.row).or_default().insert(c.col, c);
            }
        }

        let mut lab_cols: Vec<(&'static str, u32)> = Vec::new();
        if let Some(c) = col_flores { lab_cols.push(("Conteo de Flores", c)); }
        if let Some(c) = col_fases { lab_cols.push(("Conteo de Fases", c)); }
        if let Some(c) = col_florac { lab_cols.push(("Floración", c)); }
        if let Some(c) = col_pesos { lab_cols.push(("Pesos", c)); }
        if let Some(c) = col_inducc { lab_cols.push(("Inducción Floral", c)); }

        let mut row_nums: Vec<u32> = by_row.keys().copied().collect();
        row_nums.sort_unstable();

        for r in row_nums {
            let rmap = &by_row[&r];
            let valv_num = rmap.get(&c_valv).and_then(|c| c.num).filter(|&v| v > 0.0);
            let Some(valv_f) = valv_num else { continue };
            let valvula = valv_f.round() as i32;

            let mod_raw = rmap.get(&c_mod).and_then(|c| {
                if let Some(ref s) = c.text {
                    Some(s.clone())
                } else {
                    c.num.map(|n| (n.round() as i64).to_string())
                }
            });
            let Some(mod_clean) = mod_raw.as_deref().and_then(limpiar_modulo_texto) else {
                continue;
            };
            let turno = col_tur
                .and_then(|ct| rmap.get(&ct))
                .and_then(|c| c.num)
                .map(|n| n.round() as i32);
            let modulo_norm = normalizar_modulo_acp(&mod_clean, turno);
            let variedad = col_var
                .and_then(|cv| rmap.get(&cv))
                .and_then(|c| c.text.clone());

            let m_flores_txt = col_m_flores
                .and_then(|cm| rmap.get(&cm))
                .and_then(|c| c.text.as_deref());
            let m_fases_txt = col_m_fases
                .and_then(|cm| rmap.get(&cm))
                .and_then(|c| c.text.as_deref());

            for &(lab_name, c_idx) in &lab_cols {
                let Some(cell_lab) = rmap.get(&c_idx) else {
                    continue;
                };
                let dni_val = if let Some(n) = cell_lab.num {
                    (n.round() as i64).to_string()
                } else {
                    cell_lab.text.as_deref().unwrap_or("").trim().to_string()
                };
                if dni_val.is_empty()
                    || matches!(dni_val.as_str(), "0" | "-" | "--" | "N/A" | "NA")
                {
                    continue;
                }

                let (dia_prog, fecha_prog) = cell_lab
                    .fill_rgb
                    .as_ref()
                    .and_then(|rgb| leyenda.get(rgb).copied())
                    .unwrap_or_else(|| {
                        let (d, f, _) =
                            clasificar_color_dia(cell_lab.fill_rgb.as_deref(), fecha_lunes);
                        (d, f)
                    });

                let m_txt_raw = match lab_name {
                    "Conteo de Flores" => m_flores_txt,
                    "Conteo de Fases" => m_fases_txt,
                    _ => None,
                };
                let (pts, mues, txt_clean) = parsear_muestra_programacion(m_txt_raw);
                let muestra_str = txt_clean.unwrap_or_else(|| {
                    pts.map(|p| format!("{} pts", p))
                        .unwrap_or_else(|| "Sin definir".to_string())
                });

                let dni_info = dni_lookup.get(&dni_val);
                let trabajador = dni_info
                    .map(|d| d.nombre_completo.clone())
                    .unwrap_or_else(|| dni_val.clone());
                let cargo = dni_info.map(|d| d.cargo.clone());
                let equipo = dni_info
                    .map(|d| d.equipo.clone())
                    .unwrap_or_else(|| "No".to_string());
                let tiene_equipo = dni_info.map(|d| d.tiene_equipo).unwrap_or(false);

                // Usar EXCLUSIVAMENTE el LIDER DE TURNO asignado al día (columna D de la leyenda).
                // Si ese día no tiene Líder de Turno en col. D, NO se usa el encabezado estático B2: se marca como "Sin líder de turno".
                let lider_row = lider_por_dia
                    .get(dia_prog)
                    .cloned()
                    .unwrap_or_else(|| "Sin líder de turno".to_string());

                out_rows.push(ProgramacionRow {
                    semana: Some(format!("Sem {}", sem_val)),
                    semana_num: Some(sem_val),
                    hoja: Some(sh_name.clone()),
                    modulo: Some(modulo_norm.clone()),
                    turno,
                    valvula: Some(valvula),
                    variedad: variedad.clone(),
                    labor: Some(lab_name.to_string()),
                    puntos_programados: pts,
                    muestras_programadas: mues,
                    muestra_programada: Some(muestra_str),
                    dni_o_codigo: Some(dni_val),
                    dia_programado: Some(dia_prog.to_string()),
                    fecha_programada: Some(fecha_prog.format("%Y-%m-%d").to_string()),
                    fill_rgb: cell_lab.fill_rgb.clone(),
                    lider_modulo: Some(lider_row),
                    origen: Some(origen.to_string()),
                    cargo,
                    equipo: Some(equipo),
                    tiene_equipo: Some(tiene_equipo),
                    trabajador: Some(trabajador),
                });
            }
        }
    }

    Ok(out_rows)
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::path::PathBuf;

    #[test]
    fn poc_parse_programaciones_semana_actual_con_colores() {
        let p = PathBuf::from("D:/ACP/conteo/PROGRAMACIONES_SEMANA_ACTUAL.xlsx");
        if !p.exists() {
            return;
        }
        let rows = parse_archivo_programacion_con_colores(&p, Some(48), None).unwrap();
        println!("PoC Programaciones: {} filas extraídas", rows.len());
        let mut por_hoja: HashMap<String, usize> = HashMap::new();
        for r in &rows {
            *por_hoja.entry(r.hoja.clone().unwrap_or_default()).or_insert(0) += 1;
        }
        println!("Por hoja: {:?}", por_hoja);
        assert!(rows.len() > 100, "Se esperaban >100 filas de programación");
        let mut por_dia: HashMap<String, usize> = HashMap::new();
        for r in &rows {
            *por_dia
                .entry(r.dia_programado.clone().unwrap_or_default())
                .or_insert(0) += 1;
        }
        println!("Distribución por día: {:?}", por_dia);
        // 526 filas reales válidas (R extraía 32 filas fantasma adicionales de NBSP \u00A0 en MOD 13 Inducción)
        assert!(rows.len() >= 400, "Debe extraer >= 400 filas válidas (obtenidas: {})", rows.len());
        assert!(rows.iter().all(|r| !r.dni_o_codigo.as_deref().unwrap_or("").trim().is_empty()));
    }
}
