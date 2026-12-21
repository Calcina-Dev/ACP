use anyhow::Result;
use std::collections::HashMap;
use std::fs;
use std::path::{Path, PathBuf};

use crate::config::AppConfig;
use crate::io::prog_color_parser::parse_archivo_programacion_con_colores;
use crate::models::{DniInfo, ProgMetaRow, ProgramacionRow, ProgramacionesBundle};
use crate::norm::obtener_semana_en_curso_lima;
use crate::storage::{fetch_source_to_file, resolve_local_excel_bd};

pub fn tiene_excel_local(cfg: &AppConfig, es_prod: bool) -> bool {
    resolve_local_excel_bd(cfg, es_prod).is_some()
}

pub fn ruta_excel_activo_cfg(cfg: &AppConfig, es_prod: bool) -> Option<PathBuf> {
    resolve_local_excel_bd(cfg, es_prod)
}

/// Sincroniza la Programación Semana Actual (desde carpeta local/sincronizada, OneDrive, Google Drive o SharePoint)
/// y los archivos históricos de Programaciones desde la carpeta configurada.
pub fn sincronizar_programaciones(
    cfg: &AppConfig,
    es_prod: bool,
    bundle_actual: &ProgramacionesBundle,
    ruta_prog_cache_local: &Path,
    forzar_descarga: bool,
    ms_access_token: Option<&str>,
) -> Result<(ProgramacionesBundle, String)> {
    let mut notas = Vec::new();
    let sem_actual = obtener_semana_en_curso_lima();
    let env_src = cfg.env_sources(es_prod);

    if forzar_descarga || !ruta_prog_cache_local.exists() {
        match fetch_source_to_file(&env_src.prog_semana_actual, ruta_prog_cache_local, ms_access_token) {
            Ok((sz, origen)) => {
                notas.push(format!("Prog. semanal cargada desde {} ({:.1} KB)", origen, sz as f64 / 1024.0));
            }
            Err(e) => notas.push(format!("Aviso Prog. semanal: {}", e)),
        }
    }

    let mut nuevas_filas: Vec<ProgramacionRow> = bundle_actual
        .data
        .iter()
        .filter(|r| r.semana_num != Some(sem_actual))
        .cloned()
        .collect();

    let master_dni: HashMap<String, DniInfo> = HashMap::new();

    if ruta_prog_cache_local.exists() {
        let rows_od = parse_archivo_programacion_con_colores(
            ruta_prog_cache_local,
            Some(sem_actual),
            Some(&master_dni),
        )?;
        notas.push(format!("Sem {} parseada ({} filas)", sem_actual, rows_od.len()));
        nuevas_filas.extend(rows_od);
    }

    // Revisar históricos en carpeta local/sincronizada si está configurada y accesible en esta PC
    let mut meta_map: HashMap<i32, ProgMetaRow> = bundle_actual
        .metadatos
        .iter()
        .filter_map(|m| m.semana_num.map(|s| (s, m.clone())))
        .collect();

    let dir_hist_str = env_src.carpeta_programaciones.local_path.trim();
    if !dir_hist_str.is_empty() {
        let dir_hist = Path::new(dir_hist_str);
        if dir_hist.is_dir() {
            if let Ok(entries) = fs::read_dir(dir_hist) {
                for entry in entries.flatten() {
                    let p = entry.path();
                    let fname = p.file_name().and_then(|s| s.to_str()).unwrap_or("");
                    if !fname.to_lowercase().ends_with(".xlsx") || fname.starts_with("~$") {
                        continue;
                    }
                    if !fname.to_uppercase().contains("PROGRAMACION") {
                        continue;
                    }
                    let digits: String = fname.chars().filter(|c| c.is_ascii_digit()).collect();
                    let Ok(sem_f) = digits.parse::<i32>() else {
                        continue;
                    };
                    if sem_f == sem_actual || !(1..=53).contains(&sem_f) {
                        continue;
                    }
                    let md = fs::metadata(&p).ok();
                    let size_f = md.as_ref().map(|m| m.len() as f64).unwrap_or(0.0);
                    let prev_size = meta_map.get(&sem_f).and_then(|m| m.size).unwrap_or(-1.0);
                    if (size_f - prev_size).abs() > 1.0 {
                        if let Ok(rows_h) = parse_archivo_programacion_con_colores(&p, Some(sem_f), None) {
                            nuevas_filas.retain(|r| r.semana_num != Some(sem_f));
                            notas.push(format!("Histórico Sem {} actualizado ({} filas)", sem_f, rows_h.len()));
                            nuevas_filas.extend(rows_h);
                            meta_map.insert(
                                sem_f,
                                ProgMetaRow {
                                    semana_num: Some(sem_f),
                                    archivo: Some(fname.to_string()),
                                    mtime: Some(chrono::Utc::now().timestamp() as f64),
                                    size: Some(size_f),
                                },
                            );
                        }
                    }
                }
            }
        }
    }

    let mut metadatos: Vec<ProgMetaRow> = meta_map.into_values().collect();
    metadatos.sort_by_key(|m| m.semana_num.unwrap_or(0));

    let bundle_out = ProgramacionesBundle {
        data: nuevas_filas,
        metadatos,
        resumen: bundle_actual.resumen.clone(),
    };
    Ok((bundle_out, notas.join(" · ")))
}
