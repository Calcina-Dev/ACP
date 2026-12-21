use crate::analytics::{destrabe, escenarios, evaluaciones, fenologia, resumen};
use crate::export_excel;
use crate::models::*;
use flate2::read::GzDecoder;
use serde::Serialize;
use std::collections::{HashMap, HashSet};
use std::fs::{self, File};
use std::io::{BufReader, Read, Write};
use std::path::{Path, PathBuf};
use std::sync::RwLock;
use std::time::{Duration, Instant, SystemTime};

pub const DRIVE_BUNDLE_ID: &str = "1LAcCJBwpXIbSNvqc90weco25YMCOYzn5";
pub const GOOGLE_SHEETS_RUTAS_URL: &str = "https://script.google.com/macros/s/AKfycby6wa7fNcT-ofGLceojaX_HraGwZrJj4GzLyEZHTg-hQ8OrfzMjf-kUOHYz8PLfXKdubA/exec";

#[derive(Debug, Clone, Serialize)]
pub struct BundleStatus {
    pub loaded: bool,
    pub source_path: Option<String>,
    pub source_mode: String, // "local" | "drive_cache" | "drive_live" | "none"
    pub fecha_actualizacion: Option<String>,
    pub load_ms: u128,
    pub error: Option<String>,
}

#[derive(Debug, Clone, Serialize)]
pub struct SyncRutasResult {
    pub ok: bool,
    pub semana: i32,
    pub n_pasadas: usize,
    pub n_valvulas: usize,
    pub message: String,
}

#[derive(Debug, Clone, Serialize)]
pub struct LiveUpdateStatus {
    pub updated: bool,
    pub bundle_reloaded: bool,
    pub scenarios_reloaded: bool,
    pub message: String,
}

struct InnerStore {
    bundle: Option<DashboardBundle>,
    source_path: Option<String>,
    source_mode: String,
    load_ms: u128,
    last_error: Option<String>,
    bundle_mtime: Option<SystemTime>,
    rust_state_mtime: Option<SystemTime>,
    r_state_mtime: Option<SystemTime>,
}

pub struct AppState {
    inner: RwLock<InnerStore>,
}

// ==============================================================================
// UTILIDADES DE NORMALIZACIÓN (1:1 con Dashboard General/R/utils_normalizacion.R)
// ==============================================================================

fn limpiar_variedad_acp(raw: &str) -> String {
    let v = raw.trim().to_uppercase();
    let v = v.split_whitespace().collect::<Vec<_>>().join(" ");
    if v.is_empty() {
        return "SIN VARIEDAD".to_string();
    }
    if v.starts_with("SEKOYA POP") || v.starts_with("SEKOYAPOP") {
        "SEKOYA POP".to_string()
    } else if v.starts_with("SEKOYA BEAUTY") || v.starts_with("SEKOYABEAUTY") {
        "SEKOYA BEAUTY".to_string()
    } else if v.starts_with("ATLAS") {
        "ATLAS BLUE".to_string()
    } else if v.starts_with("ROCIO") || v.starts_with("ROCÍO") {
        "ROCIO".to_string()
    } else if v.starts_with("MAGICA") || v.starts_with("MÁGICA") {
        "MAGICA".to_string()
    } else if v.starts_with("TEST") {
        "TEST BLOCK".to_string()
    } else {
        v
    }
}

fn extraer_turno_num(turno: &str) -> Option<i32> {
    let digits: String = turno.chars().filter(|c| c.is_ascii_digit()).collect();
    if digits.is_empty() {
        None
    } else {
        digits.parse::<i32>().ok()
    }
}

fn normalizar_modulo_desagregado(modulo: &str, turno: &str) -> String {
    let mut m = modulo.trim().to_uppercase();
    if let Some(rest) = m.strip_prefix('M') {
        m = rest.to_string();
    }
    if let Some(rest) = m.strip_suffix(".0") {
        m = rest.to_string();
    }
    let m = m.trim();
    let t_num = extraer_turno_num(turno);
    match (m, t_num) {
        ("9", Some(t)) if (1..=11).contains(&t) => "9.2".to_string(),
        ("9", Some(t)) if t >= 12 => "9.1".to_string(),
        ("11", Some(t)) if (1..=12).contains(&t) => "11.1".to_string(),
        ("11", Some(t)) if t >= 13 => "11.2".to_string(),
        ("13", Some(t)) if (1..=9).contains(&t) => "13.1".to_string(),
        ("13", Some(t)) if t >= 10 => "13.2".to_string(),
        ("14", Some(t)) if (1..=8).contains(&t) => "14.1".to_string(),
        ("14", Some(t)) if t >= 9 => "14.2".to_string(),
        _ => m.to_string(),
    }
}

fn homologar_codigo_mapa_acp(codigo_norm: &str) -> String {
    match codigo_norm {
        "M12-T8-V25" => "M12-T5-V25".to_string(),
        "M11.2-T21-V100" | "M11.2-T23-V100" | "M11-T21-V100" | "M11-T23-V100" => {
            "M11.2-T24-V100".to_string()
        }
        "M11.2-T21-V101" | "M11.2-T23-V101" | "M11-T21-V101" | "M11-T23-V101" => {
            "M11.2-T24-V91".to_string()
        }
        "M11.2-T21-V104" | "M11-T21-V104" => "M11.2-T24-V104".to_string(),
        "M11.2-T23-V90" | "M11-T23-V90" => "M11.2-T24-V90".to_string(),
        "M11.2-T23-V91" | "M11-T23-V91" => "M11.2-T24-V91".to_string(),
        "M12-T17-V67" | "M12-T18-V67" => "M12-T19-V67".to_string(),
        "M12-T17-V68" | "M12-T18-V68" => "M12-T19-V68".to_string(),
        "M12-T17-V71" | "M12-T18-V71" => "M12-T20-V71".to_string(),
        "M11.2-T24-V102" => "M11.2-T24-V92".to_string(),
        "M11.2-T24-V101" => "M11.2-T24-V91".to_string(),
        "M11.2-T13-V93" => "M11.2-T13-V82".to_string(),
        "M6-T6-V51" => "M6-T6-V50".to_string(),
        other => other.to_string(),
    }
}

/// Parsea un código de válvula (ej. "S1-M11-T14-V20", "M13-T1-V5", "10-17-V49") y devuelve
/// (modulo_desagregado, turno_str, valvula_str, codigo_norm_homologado).
fn norm_codigo_valvula_full(
    raw_codigo: &str,
    modulo_hint: &str,
    turno_hint: &str,
) -> (String, String, String, String) {
    let mut s = raw_codigo.trim().to_uppercase().replace('_', "-");
    // Quitar prefijo de sector "S01-" o "S1-"
    if let Some(rest) = s.strip_prefix('S') {
        if let Some(dash) = rest.find('-') {
            if !rest[..dash].is_empty() && rest[..dash].chars().all(|c| c.is_ascii_digit()) {
                s = rest[dash + 1..].to_string();
            }
        }
    }
    let parts: Vec<&str> = s.split('-').filter(|p| !p.is_empty()).collect();
    let (m_raw, t_raw, v_raw) = if parts.len() >= 3 {
        let p0 = parts[0].trim_start_matches('M');
        let p1 = parts[1].trim_start_matches('T');
        let p2 = parts[2]
            .trim_start_matches('V')
            .trim_start_matches('L');
        (p0.to_string(), p1.to_string(), p2.to_string())
    } else {
        (modulo_hint.trim().to_string(), turno_hint.trim().to_string(), String::new())
    };

    let t_clean = extraer_turno_num(&t_raw)
        .or_else(|| extraer_turno_num(turno_hint))
        .map(|n| n.to_string())
        .unwrap_or_else(|| t_raw.trim().to_string());
    let v_clean = extraer_turno_num(&v_raw)
        .map(|n| n.to_string())
        .unwrap_or_else(|| v_raw.trim().to_string());
    let m_src = if !m_raw.is_empty() {
        m_raw.as_str()
    } else {
        modulo_hint
    };
    let m_desag = normalizar_modulo_desagregado(m_src, &t_clean);

    let cod_norm = if !m_desag.is_empty() && !t_clean.is_empty() && !v_clean.is_empty() {
        homologar_codigo_mapa_acp(&format!("M{}-T{}-V{}", m_desag, t_clean, v_clean))
    } else {
        homologar_codigo_mapa_acp(&s)
    };

    // Extraer turno final desde cod_norm por si homologación cambió el turno (ej. M12-T8-V25 -> M12-T5-V25)
    let turno_final = cod_norm
        .split('-')
        .nth(1)
        .and_then(|p| p.strip_prefix('T'))
        .map(|x| x.to_string())
        .unwrap_or(t_clean);

    (m_desag, turno_final, v_clean, cod_norm)
}

fn clasificar_programa_y_breeder(variedad: &str, modulo: &str) -> (Option<String>, Option<String>) {
    let v = limpiar_variedad_acp(variedad);
    let m_base: i32 = modulo
        .split('.')
        .next()
        .unwrap_or("")
        .chars()
        .filter(|c| c.is_ascii_digit())
        .collect::<String>()
        .parse()
        .unwrap_or(0);
    let es_conv = matches!(m_base, 5 | 6 | 7);

    let programa = match v.as_str() {
        "MADEIRA" | "MALIBU" | "MANILA" => "Kg Planasa".to_string(),
        "ATLAS BLUE" | "TEST BLOCK" => "Kg vivero varios (Test Block)".to_string(),
        "MAGICA" => {
            if es_conv {
                "Kg Convencional OZ Blue".to_string()
            } else {
                "Kg Orgánico OZ Blue".to_string()
            }
        }
        "SEKOYA POP" => {
            if es_conv {
                "Kg Convencional North Bay".to_string()
            } else {
                "Kg Orgánico North Bay".to_string()
            }
        }
        "SEKOYA BEAUTY" => "Kg Orgánico North Bay".to_string(),
        "BILOXI" | "VENTURA" => "Kg Orgánico ACP".to_string(),
        "IMPERIAL" => {
            if es_conv {
                "Kg Convencional Hortifrut".to_string()
            } else {
                "Kg Orgánico Hortifrut".to_string()
            }
        }
        "ROCIO" | "MILAGROS" | "VARIEDADES" => "Kg Orgánico Hortifrut".to_string(),
        "SIN VARIEDAD" => "Sin Clasificar".to_string(),
        other => {
            if es_conv {
                format!("Kg Convencional {}", other)
            } else {
                format!("Kg Orgánico {}", other)
            }
        }
    };

    let breeder = match v.as_str() {
        "MADEIRA" | "MALIBU" | "MANILA" => "Planasa".to_string(),
        "ATLAS BLUE" | "TEST BLOCK" => "Test Block".to_string(),
        "MAGICA" => "OZ Blue".to_string(),
        "SEKOYA POP" | "SEKOYA BEAUTY" => "North Bay".to_string(),
        "BILOXI" | "VENTURA" => "ACP".to_string(),
        "ROCIO" | "IMPERIAL" | "MILAGROS" | "VARIEDADES" => "Hortifrut".to_string(),
        _ => "Otros".to_string(),
    };

    (Some(breeder), Some(programa))
}

fn normalizar_fecha_iso(raw: &str) -> String {
    let trimmed = raw.trim();
    if trimmed.is_empty() {
        return String::new();
    }
    let replaced = trimmed.replace(' ', "T");
    replaced.split('.').next().unwrap_or(&replaced).to_string()
}

fn file_mtime(path: &Path) -> Option<SystemTime> {
    fs::metadata(path).and_then(|m| m.modified()).ok()
}

fn pick_newest_existing(candidates: &[PathBuf]) -> Option<PathBuf> {
    candidates
        .iter()
        .filter(|p| p.exists())
        .max_by_key(|p| file_mtime(p).unwrap_or(SystemTime::UNIX_EPOCH))
        .cloned()
}

fn resolve_arandano_root() -> Option<PathBuf> {
    let sub = PathBuf::from("Proyecciones Agrícolas ACP - General").join("3.- Arándano");
    let mut cands: Vec<PathBuf> = Vec::new();
    if let Ok(custom) = std::env::var("ACP_ARANDANO_ROOT") {
        let trimmed = custom.trim();
        if !trimmed.is_empty() {
            cands.push(PathBuf::from(trimmed));
        }
    }
    for var in ["OneDriveCommercial", "OneDrive"] {
        if let Ok(od) = std::env::var(var) {
            let trimmed = od.trim();
            if !trimmed.is_empty() {
                cands.push(PathBuf::from(trimmed).join(&sub));
            }
        }
    }
    if let Ok(up) = std::env::var("USERPROFILE") {
        let up_path = PathBuf::from(up.trim());
        cands.push(up_path.join("OneDrive - AGRICOLA CERRO PRIETO S.A").join(&sub));
        cands.push(up_path.join("AGRICOLA CERRO PRIETO S.A").join(&sub));
        if let Ok(entries) = fs::read_dir(&up_path) {
            for entry in entries.flatten() {
                let p = entry.path();
                if p.is_dir() {
                    if let Some(name) = p.file_name().and_then(|n| n.to_str()) {
                        if name.to_ascii_lowercase().contains("onedrive") {
                            cands.push(p.join(&sub));
                        }
                    }
                }
            }
        }
    }
    cands.into_iter().find(|p| p.exists())
}

fn shared_proyectos_r_dir() -> Option<PathBuf> {
    resolve_arandano_root().map(|r| r.join("Proyectos R"))
}

fn rust_state_candidates() -> Vec<PathBuf> {
    let mut v = Vec::new();
    if let Some(proy_r) = shared_proyectos_r_dir() {
        v.push(proy_r.join("estado_apps").join("AJUSTE_user_state.json"));
    }
    v.push(PathBuf::from(r"D:\ACP\Ajuste Semanal Rust\data\user_state.json"));
    v
}

fn r_state_candidates() -> Vec<PathBuf> {
    let mut v = Vec::new();
    if let Some(proy_r) = shared_proyectos_r_dir() {
        v.push(proy_r.join("estado_apps").join("AJUSTE_escenarios_r.json"));
    }
    v.push(PathBuf::from(r"D:\ACP\Actualizacion Semanal\escenarios_ajuste_semanal.json"));
    v
}

impl AppState {
    pub fn init_default() -> Self {
        let state = Self {
            inner: RwLock::new(InnerStore {
                bundle: None,
                source_path: None,
                source_mode: "none".to_string(),
                load_ms: 0,
                last_error: None,
                bundle_mtime: None,
                rust_state_mtime: None,
                r_state_mtime: None,
            }),
        };
        let _ = state.reload(false);
        state
    }

    fn offline_cache_path() -> PathBuf {
        let base = dirs::cache_dir()
            .or_else(dirs::data_local_dir)
            .unwrap_or_else(|| PathBuf::from("."));
        base.join("ACP_Dashboard_Rust").join("MASTER_dashboard_rust.json.gz")
    }

    fn local_candidate_paths() -> Vec<PathBuf> {
        let mut v = Vec::new();
        if let Some(proy_r) = shared_proyectos_r_dir() {
            v.push(proy_r.join("MASTER_dashboard_rust.json.gz"));
        }
        v.extend([
            PathBuf::from(r"d:\ACP\Dashboard Rust\data\MASTER_dashboard_rust.json.gz"),
            PathBuf::from(r"d:\ACP\Actualizacion data maestra\MASTER_dashboard_rust.json.gz"),
            PathBuf::from("data/MASTER_dashboard_rust.json.gz"),
        ]);
        v
    }

    fn is_valid_gzip(path: &Path) -> bool {
        let Ok(mut f) = File::open(path) else { return false };
        let mut magic = [0u8; 2];
        f.read_exact(&mut magic).is_ok() && magic == [0x1f, 0x8b]
    }

    fn download_from_drive_to_cache() -> Result<PathBuf, String> {
        let cache_path = Self::offline_cache_path();
        if let Some(parent) = cache_path.parent() {
            fs::create_dir_all(parent).map_err(|e| format!("Error creando carpeta caché: {}", e))?;
        }
        let tmp_path = cache_path.with_extension("gz.tmp");

        let url = format!(
            "https://drive.usercontent.google.com/download?id={}&export=download&confirm=t",
            DRIVE_BUNDLE_ID
        );

        let agent = ureq::AgentBuilder::new()
            .timeout_connect(Duration::from_secs(20))
            .timeout_read(Duration::from_secs(120))
            .build();

        let resp = agent
            .get(&url)
            .set("User-Agent", "ACP-Dashboard-Rust/0.1")
            .call()
            .map_err(|e| format!("Error descargando de Google Drive: {}", e))?;

        let mut reader = resp.into_reader();
        let mut out = File::create(&tmp_path).map_err(|e| format!("Error creando archivo temporal: {}", e))?;
        let mut buf = [0u8; 32768];
        let mut total_bytes: usize = 0;
        loop {
            let n = reader.read(&mut buf).map_err(|e| format!("Error leyendo descarga: {}", e))?;
            if n == 0 {
                break;
            }
            out.write_all(&buf[..n]).map_err(|e| format!("Error escribiendo caché: {}", e))?;
            total_bytes += n;
        }
        drop(out);

        if total_bytes < 10_000 || !Self::is_valid_gzip(&tmp_path) {
            let _ = fs::remove_file(&tmp_path);
            return Err("El archivo descargado de Google Drive no es un .json.gz válido (verifica permisos de compartir).".to_string());
        }

        fs::rename(&tmp_path, &cache_path).or_else(|_| {
            fs::copy(&tmp_path, &cache_path)?;
            let _ = fs::remove_file(&tmp_path);
            Ok::<_, std::io::Error>(())
        }).map_err(|e| format!("Error guardando caché offline: {}", e))?;

        Ok(cache_path)
    }

    /// Fusiona escenarios en vivo guardados tanto en Ajuste Semanal Rust (`AJUSTE_user_state.json`)
    /// como en Ajuste Semanal R (`AJUSTE_escenarios_r.json`), poblando `ajustes_ediciones` y `ajustes_valvula`
    /// con normalización de módulos desagregados (9.1–14.2), códigos homologados y fechas ISO.
    fn merge_live_scenarios(bundle: &mut DashboardBundle) -> (Option<SystemTime>, Option<SystemTime>) {
        let rust_path = pick_newest_existing(&rust_state_candidates());
        let r_path = pick_newest_existing(&r_state_candidates());
        let rust_mtime = rust_path.as_deref().and_then(file_mtime);
        let r_mtime = r_path.as_deref().and_then(file_mtime);

        // Recopilar escenarios por id_escenario desde ambas fuentes (si un ID está en ambas, gana la fecha más reciente)
        let mut live_by_id: HashMap<String, (String, serde_json::Value)> = HashMap::new();
        for path_opt in [&rust_path, &r_path] {
            let Some(path) = path_opt else { continue };
            let Ok(txt) = fs::read_to_string(path) else { continue };
            let Ok(val) = serde_json::from_str::<serde_json::Value>(&txt) else { continue };
            let Some(esc_arr) = val.get("escenarios").and_then(|v| v.as_array()) else { continue };
            for esc in esc_arr {
                let esc_id = esc
                    .get("id_escenario")
                    .and_then(|v| v.as_str())
                    .unwrap_or("")
                    .trim()
                    .to_string();
                if esc_id.is_empty() {
                    continue;
                }
                let fecha_iso = normalizar_fecha_iso(
                    esc.get("fecha_creacion")
                        .and_then(|v| v.as_str())
                        .unwrap_or(""),
                );
                let should_insert = match live_by_id.get(&esc_id) {
                    None => true,
                    Some((cur_f, _)) => fecha_iso >= *cur_f,
                };
                if should_insert {
                    live_by_id.insert(esc_id, (fecha_iso, esc.clone()));
                }
            }
        }

        if live_by_id.is_empty() {
            return (rust_mtime, r_mtime);
        }

        // Mapa (modulo_desag, turno, variedad) -> (Breeder, Programa) desde bundle.catalogo
        let mut cat_map: HashMap<(String, String, String), (Option<String>, Option<String>)> =
            HashMap::new();
        for c in &bundle.catalogo {
            let m = c.modulo.clone().unwrap_or_default().trim().to_string();
            let t = c.turno.clone().unwrap_or_default().trim().to_string();
            let v = limpiar_variedad_acp(c.variedad.as_deref().unwrap_or(""));
            if !m.is_empty() && !v.is_empty() {
                cat_map
                    .entry((m, t, v))
                    .or_insert_with(|| (c.breeder.clone(), c.programa.clone()));
            }
        }

        // Reemplazar en el bundle los escenarios que existan en los archivos en vivo (para reflejar ediciones/actualizaciones)
        let live_ids: HashSet<String> = live_by_id.keys().cloned().collect();
        bundle.ajustes_ediciones.retain(|r| {
            r.escenario_id
                .as_ref()
                .map_or(true, |id| !live_ids.contains(id))
        });
        bundle.ajustes_valvula.retain(|r| {
            r.escenario_id
                .as_ref()
                .map_or(true, |id| !live_ids.contains(id))
        });

        let parse_i32_val = |v: Option<&serde_json::Value>, def: i32| -> i32 {
            match v {
                Some(serde_json::Value::Number(n)) => n.as_i64().map(|x| x as i32).unwrap_or(def),
                Some(serde_json::Value::String(s)) => s.trim().parse::<i32>().unwrap_or(def),
                _ => def,
            }
        };

        for (esc_id, (fecha_iso, esc)) in live_by_id {
            let esc_nom = esc
                .get("nombre")
                .and_then(|v| v.as_str())
                .unwrap_or(&esc_id)
                .to_string();
            let dia_desde = esc
                .get("dia_desde")
                .and_then(|v| v.as_str())
                .unwrap_or("Martes")
                .to_string();
            let camp_def = parse_i32_val(esc.get("campana"), 2026);
            let sem_def = parse_i32_val(esc.get("semana"), 0);

            if let Some(eds) = esc.get("ediciones").and_then(|v| v.as_array()) {
                for ed in eds {
                    let kg = ed.get("valor").and_then(|v| v.as_f64()).unwrap_or(0.0);
                    if kg <= 0.0 {
                        continue;
                    }
                    let m_raw = ed.get("modulo").and_then(|v| v.as_str()).unwrap_or("");
                    let t_raw = ed.get("turno").and_then(|v| v.as_str()).unwrap_or("");
                    let t_clean = extraer_turno_num(t_raw)
                        .map(|n| n.to_string())
                        .unwrap_or_else(|| t_raw.trim().to_string());
                    let m_desag = normalizar_modulo_desagregado(m_raw, &t_clean);
                    let v_clean = limpiar_variedad_acp(
                        ed.get("variedad").and_then(|v| v.as_str()).unwrap_or(""),
                    );
                    let dia = ed
                        .get("campo")
                        .and_then(|v| v.as_str())
                        .unwrap_or("")
                        .trim()
                        .to_string();
                    let sem = parse_i32_val(ed.get("semana"), sem_def);
                    let camp = parse_i32_val(ed.get("campana"), camp_def);

                    let (brd, prog) = cat_map
                        .get(&(m_desag.clone(), t_clean.clone(), v_clean.clone()))
                        .cloned()
                        .unwrap_or_else(|| clasificar_programa_y_breeder(&v_clean, &m_desag));

                    bundle.ajustes_ediciones.push(AjusteEdicionRow {
                        escenario_id: Some(esc_id.clone()),
                        escenario_nombre: Some(esc_nom.clone()),
                        dia_desde_esc: Some(dia_desde.clone()),
                        fecha_ajuste_esc: Some(fecha_iso.clone()),
                        campana: Some(camp),
                        semana: Some(sem),
                        modulo: Some(m_desag),
                        turno: Some(t_clean),
                        variedad: Some(v_clean),
                        breeder: brd,
                        programa: prog,
                        dia_asignado: Some(dia),
                        kg_editado: Some(kg),
                    });
                }
            }

            if let Some(valvs) = esc.get("valvulas").and_then(|v| v.as_array()) {
                for vd in valvs {
                    let kg = vd.get("kg_asignado").and_then(|v| v.as_f64()).unwrap_or(0.0);
                    let ha = vd.get("ha_asignada").and_then(|v| v.as_f64()).unwrap_or(0.0);
                    if kg <= 0.0 && ha <= 0.0 {
                        continue;
                    }
                    let cod_raw = vd.get("codigo").and_then(|v| v.as_str()).unwrap_or("");
                    let m_raw = vd.get("modulo").and_then(|v| v.as_str()).unwrap_or("");
                    let t_raw = vd.get("turno").and_then(|v| v.as_str()).unwrap_or("");
                    let (m_desag, t_clean, v_num, cod_norm) =
                        norm_codigo_valvula_full(cod_raw, m_raw, t_raw);
                    let var_clean = limpiar_variedad_acp(
                        vd.get("variedad").and_then(|v| v.as_str()).unwrap_or(""),
                    );
                    let dia = vd
                        .get("dia_asignado")
                        .and_then(|v| v.as_str())
                        .unwrap_or("")
                        .trim()
                        .to_string();
                    let sem = parse_i32_val(vd.get("semana"), sem_def);
                    let camp = parse_i32_val(vd.get("campana"), camp_def);
                    let num_pas = parse_i32_val(vd.get("num_pasada"), 1).max(1);

                    let (brd, prog) = cat_map
                        .get(&(m_desag.clone(), t_clean.clone(), var_clean.clone()))
                        .cloned()
                        .unwrap_or_else(|| clasificar_programa_y_breeder(&var_clean, &m_desag));

                    bundle.ajustes_valvula.push(AjusteValvulaRow {
                        escenario_id: Some(esc_id.clone()),
                        escenario_nombre: Some(esc_nom.clone()),
                        fecha_ajuste_esc: Some(fecha_iso.clone()),
                        campana: Some(camp),
                        semana: Some(sem),
                        modulo: Some(m_desag),
                        turno: Some(t_clean),
                        valvula: if v_num.is_empty() { None } else { Some(v_num) },
                        codigo_norm: if cod_norm.is_empty() { None } else { Some(cod_norm) },
                        variedad: Some(var_clean),
                        breeder: brd,
                        programa: prog,
                        dia_asignado: Some(dia),
                        num_pasada: Some(num_pas),
                        kg_asignado: Some(kg),
                        ha_asignada: Some(ha),
                    });
                }
            }
        }

        // Reconciliar ajustes_valvula contra ajustes_ediciones para escenarios en vivo:
        // garantiza que ediciones manuales en un turno/día reflejen exactamente sus kilos en el mapa y badges diarios.
        let mut ed_by_key: HashMap<(String, i32, String, String, String, String), (f64, String, String, Option<String>, Option<String>)> = HashMap::new();
        for r in &bundle.ajustes_ediciones {
            let Some(eid) = r.escenario_id.as_ref().filter(|id| live_ids.contains(*id)) else { continue };
            let Some(sem) = r.semana else { continue };
            let Some(dia_n) = crate::analytics::resumen::normalizar_dia_sem(r.dia_asignado.as_deref()) else { continue };
            let m = r.modulo.clone().unwrap_or_default();
            let t = r.turno.clone().unwrap_or_default();
            let v = r.variedad.clone().unwrap_or_default();
            let key = (eid.clone(), sem, m, t, v, dia_n.to_string());
            let e = ed_by_key.entry(key).or_insert((
                0.0,
                r.escenario_nombre.clone().unwrap_or_else(|| eid.clone()),
                r.fecha_ajuste_esc.clone().unwrap_or_default(),
                r.breeder.clone(),
                r.programa.clone(),
            ));
            e.0 += r.kg_editado.unwrap_or(0.0);
        }

        let mut valv_kg_by_key: HashMap<(String, i32, String, String, String, String), f64> = HashMap::new();
        for r in &bundle.ajustes_valvula {
            let Some(eid) = r.escenario_id.as_ref().filter(|id| live_ids.contains(*id)) else { continue };
            let Some(sem) = r.semana else { continue };
            let Some(dia_n) = crate::analytics::resumen::normalizar_dia_sem(r.dia_asignado.as_deref()) else { continue };
            let key = (
                eid.clone(),
                sem,
                r.modulo.clone().unwrap_or_default(),
                r.turno.clone().unwrap_or_default(),
                r.variedad.clone().unwrap_or_default(),
                dia_n.to_string(),
            );
            *valv_kg_by_key.entry(key).or_insert(0.0) += r.kg_asignado.unwrap_or(0.0);
        }

        // 1) Reescalar válvulas existentes cuando el total del turno/día difiere de ajustes_ediciones
        for r in &mut bundle.ajustes_valvula {
            let Some(eid) = r.escenario_id.as_ref().filter(|id| live_ids.contains(*id)) else { continue };
            let Some(sem) = r.semana else { continue };
            let Some(dia_n) = crate::analytics::resumen::normalizar_dia_sem(r.dia_asignado.as_deref()) else { continue };
            let key = (
                eid.clone(),
                sem,
                r.modulo.clone().unwrap_or_default(),
                r.turno.clone().unwrap_or_default(),
                r.variedad.clone().unwrap_or_default(),
                dia_n.to_string(),
            );
            if let (Some((kg_ed, _, _, _, _)), Some(&kg_v_tot)) = (ed_by_key.get(&key), valv_kg_by_key.get(&key)) {
                if *kg_ed > 0.0 && kg_v_tot > 0.0 && (*kg_ed - kg_v_tot).abs() > 1.0 {
                    let factor = *kg_ed / kg_v_tot;
                    let kg_new = (r.kg_asignado.unwrap_or(0.0) * factor * 100.0).round() / 100.0;
                    r.kg_asignado = Some(kg_new);
                }
            }
        }

        // 2) Turnos editados en un día sin filas de válvulas en ese día: distribuir por área KMZ del turno
        let mut kmz_mtv: HashMap<(String, String, String), Vec<(String, String, f64)>> = HashMap::new();
        let mut seen_kmz_v: HashSet<String> = HashSet::new();
        for m in &bundle.kmz_meta {
            if !m.es_valvula {
                continue;
            }
            let Some(cod) = m.codigo_norm.clone() else { continue };
            if !seen_kmz_v.insert(cod.clone()) {
                continue;
            }
            let mo = m.modulo.clone().unwrap_or_default();
            let tu = m.turno.clone().unwrap_or_default();
            let va = limpiar_variedad_acp(m.variedad.as_deref().unwrap_or(""));
            let vn = m.valvula.clone().unwrap_or_default();
            let area = m.area_ha.unwrap_or(0.0).max(0.01);
            kmz_mtv.entry((mo, tu, va)).or_default().push((cod, vn, area));
        }

        for (key, (kg_ed, esc_nom, fecha_iso, brd, prog)) in ed_by_key {
            if kg_ed <= 0.0 {
                continue;
            }
            if valv_kg_by_key.get(&key).copied().unwrap_or(0.0) > 0.0 {
                continue;
            }
            let (eid, sem, mo, tu, va, dia_n) = key;
            if let Some(valvs_t) = kmz_mtv.get(&(mo.clone(), tu.clone(), va.clone())) {
                let area_tot: f64 = valvs_t.iter().map(|x| x.2).sum();
                if area_tot > 0.0 {
                    for (cod, vn, area) in valvs_t {
                        let frac = *area / area_tot;
                        bundle.ajustes_valvula.push(AjusteValvulaRow {
                            escenario_id: Some(eid.clone()),
                            escenario_nombre: Some(esc_nom.clone()),
                            fecha_ajuste_esc: Some(fecha_iso.clone()),
                            campana: Some(2026),
                            semana: Some(sem),
                            modulo: Some(mo.clone()),
                            turno: Some(tu.clone()),
                            valvula: if vn.is_empty() { None } else { Some(vn.clone()) },
                            codigo_norm: Some(cod.clone()),
                            variedad: Some(va.clone()),
                            breeder: brd.clone(),
                            programa: prog.clone(),
                            dia_asignado: Some(dia_n.clone()),
                            num_pasada: Some(1),
                            kg_asignado: Some((kg_ed * frac * 100.0).round() / 100.0),
                            ha_asignada: Some((*area * 100.0).round() / 100.0),
                        });
                    }
                }
            }
        }

        (rust_mtime, r_mtime)
    }

    fn cron_status_candidates() -> Vec<PathBuf> {
        let mut v = Vec::new();
        if let Some(proy_r) = shared_proyectos_r_dir() {
            v.push(proy_r.join("estado_apps").join("CRON_data_maestra_status.json"));
        }
        v.push(PathBuf::from(r"D:\ACP\Actualizacion data maestra\cron_status.json"));
        v
    }

    fn apply_cron_status(meta: &mut BundleMeta) {
        let Some(p) = pick_newest_existing(&Self::cron_status_candidates()) else {
            return;
        };
        let Ok(txt) = fs::read_to_string(&p) else { return };
        let clean = txt.trim_start_matches('\u{feff}');
        let Ok(val) = serde_json::from_str::<serde_json::Value>(clean) else { return };
        meta.cron_ultima_corrida = val
            .get("ultima_corrida")
            .and_then(|v| v.as_str())
            .map(|s| s.to_string());
        meta.cron_estado = val
            .get("estado")
            .and_then(|v| v.as_str())
            .map(|s| s.to_string());
        meta.cron_horario = val
            .get("horario")
            .and_then(|v| v.as_str())
            .map(|s| s.to_string());
    }

    fn load_from_path(&self, path: &Path, mode: &str, t0: Instant) -> Result<BundleStatus, String> {
        let file = File::open(path).map_err(|e| format!("Error abriendo {:?}: {}", path, e))?;
        let gz = GzDecoder::new(BufReader::new(file));
        let mut bundle: DashboardBundle = serde_json::from_reader(gz)
            .map_err(|e| format!("Error parseando JSON.gz: {}", e))?;
        let (rust_mtime, r_mtime) = Self::merge_live_scenarios(&mut bundle);
        Self::apply_cron_status(&mut bundle.meta);
        let b_mtime = file_mtime(path);

        let elapsed = t0.elapsed().as_millis();
        let fecha = bundle.meta.fecha_actualizacion.clone();
        let src_str = path.to_string_lossy().to_string();

        if let Ok(mut g) = self.inner.write() {
            g.bundle = Some(bundle);
            g.source_path = Some(src_str.clone());
            g.source_mode = mode.to_string();
            g.load_ms = elapsed;
            g.last_error = None;
            g.bundle_mtime = b_mtime;
            g.rust_state_mtime = rust_mtime;
            g.r_state_mtime = r_mtime;
        }

        Ok(BundleStatus {
            loaded: true,
            source_path: Some(src_str),
            source_mode: mode.to_string(),
            fecha_actualizacion: fecha,
            load_ms: elapsed,
            error: None,
        })
    }

    pub fn reload(&self, force_cloud: bool) -> Result<BundleStatus, String> {
        let t0 = Instant::now();
        let cache_path = Self::offline_cache_path();

        if force_cloud {
            match Self::download_from_drive_to_cache() {
                Ok(p) => return self.load_from_path(&p, "drive_live", t0),
                Err(cloud_err) => {
                    if cache_path.exists() && Self::is_valid_gzip(&cache_path) {
                        let mut st = self.load_from_path(&cache_path, "drive_cache", t0)?;
                        st.error = Some(format!("Sin conexión (usando caché offline): {}", cloud_err));
                        return Ok(st);
                    }
                    if let Ok(mut g) = self.inner.write() {
                        g.last_error = Some(cloud_err.clone());
                    }
                    return Err(cloud_err);
                }
            }
        }

        // 1. Prioridad: archivo local / G: MÁS RECIENTE (toma automáticamente la última corrida de Data Maestra)
        let valid_locals: Vec<PathBuf> = Self::local_candidate_paths()
            .into_iter()
            .filter(|p| p.exists() && Self::is_valid_gzip(p))
            .collect();
        if let Some(local_p) = pick_newest_existing(&valid_locals) {
            return self.load_from_path(&local_p, "local", t0);
        }

        // 2. Caché offline ya descargado previamente
        if cache_path.exists() && Self::is_valid_gzip(&cache_path) {
            return self.load_from_path(&cache_path, "drive_cache", t0);
        }

        // 3. Primera vez sin archivo local: descargar de Google Drive
        match Self::download_from_drive_to_cache() {
            Ok(p) => self.load_from_path(&p, "drive_live", t0),
            Err(e) => {
                if let Ok(mut g) = self.inner.write() {
                    g.last_error = Some(e.clone());
                }
                Ok(BundleStatus {
                    loaded: false,
                    source_path: None,
                    source_mode: "none".to_string(),
                    fecha_actualizacion: None,
                    load_ms: t0.elapsed().as_millis(),
                    error: Some(e),
                })
            }
        }
    }

    /// Revisa en <1 ms si cambiaron `MASTER_dashboard_rust.json.gz` (Data Maestra) o los escenarios
    /// guardados en Rust (`AJUSTE_user_state.json`) o R (`AJUSTE_escenarios_r.json`) y recarga automáticamente.
    pub fn check_live_updates(&self) -> Result<LiveUpdateStatus, String> {
        let valid_locals: Vec<PathBuf> = Self::local_candidate_paths()
            .into_iter()
            .filter(|p| p.exists() && Self::is_valid_gzip(p))
            .collect();
        let newest_bundle = pick_newest_existing(&valid_locals);
        let cur_bundle_mtime = newest_bundle.as_deref().and_then(file_mtime);
        let cur_rust_mtime = pick_newest_existing(&rust_state_candidates())
            .as_deref()
            .and_then(file_mtime);
        let cur_r_mtime = pick_newest_existing(&r_state_candidates())
            .as_deref()
            .and_then(file_mtime);

        let (prev_b, prev_rust, prev_r) = {
            let g = self.inner.read().map_err(|_| "Lock error".to_string())?;
            (g.bundle_mtime, g.rust_state_mtime, g.r_state_mtime)
        };

        if cur_bundle_mtime.is_some() && cur_bundle_mtime != prev_b {
            self.reload(false)?;
            return Ok(LiveUpdateStatus {
                updated: true,
                bundle_reloaded: true,
                scenarios_reloaded: true,
                message: "Data Maestra y escenarios actualizados automáticamente".to_string(),
            });
        }

        if cur_rust_mtime != prev_rust || cur_r_mtime != prev_r {
            let mut g = self.inner.write().map_err(|_| "Lock error".to_string())?;
            if let Some(bundle) = g.bundle.as_mut() {
                let (rm, rm_r) = Self::merge_live_scenarios(bundle);
                g.rust_state_mtime = rm;
                g.r_state_mtime = rm_r;
                return Ok(LiveUpdateStatus {
                    updated: true,
                    bundle_reloaded: false,
                    scenarios_reloaded: true,
                    message: "Escenarios de Ajuste Semanal actualizados".to_string(),
                });
            }
        }

        Ok(LiveUpdateStatus {
            updated: false,
            bundle_reloaded: false,
            scenarios_reloaded: false,
            message: String::new(),
        })
    }

    /// Sincroniza en tiempo real la Ruta de Cosecha desde Google Sheets para la semana indicada,
    /// actualizando `ruta_pasadas` y `conciliacion` (preservando los kilos SAP de Data Maestra).
    pub fn sync_rutas_sheets(&self, semana_opt: Option<i32>) -> Result<SyncRutasResult, String> {
        let semana = {
            let g = self.inner.read().map_err(|_| "Lock error".to_string())?;
            let b = g.bundle.as_ref().ok_or_else(|| "Bundle no cargado".to_string())?;
            semana_opt.or(b.meta.semana_actual).unwrap_or(1)
        };

        let url = format!("{}?campana=2026&semana={}", GOOGLE_SHEETS_RUTAS_URL, semana);
        let agent = ureq::AgentBuilder::new()
            .timeout_connect(Duration::from_secs(12))
            .timeout_read(Duration::from_secs(20))
            .build();
        let resp = agent
            .get(&url)
            .set("User-Agent", "ACP-Dashboard-Rust/0.1")
            .call()
            .map_err(|e| format!("Sin conexión a Google Sheets de Rutas: {}", e))?;
        let body = resp
            .into_string()
            .map_err(|e| format!("Error leyendo respuesta de Sheets: {}", e))?;
        let trimmed = body.trim();
        if trimmed.is_empty() || trimmed == "[]" || trimmed == "null" {
            return Ok(SyncRutasResult {
                ok: true,
                semana,
                n_pasadas: 0,
                n_valvulas: 0,
                message: format!("Google Sheets sin rutas registradas para S{}", semana),
            });
        }
        let rows_json: Vec<serde_json::Map<String, serde_json::Value>> =
            serde_json::from_str(trimmed)
                .map_err(|e| format!("Error parseando JSON de Google Sheets: {}", e))?;
        if rows_json.is_empty() {
            return Ok(SyncRutasResult {
                ok: true,
                semana,
                n_pasadas: 0,
                n_valvulas: 0,
                message: format!("Google Sheets sin rutas registradas para S{}", semana),
            });
        }

        let get_str = |obj: &serde_json::Map<String, serde_json::Value>, pats: &[&str], def: &str| -> String {
            for (k, v) in obj {
                let kl = k.to_lowercase();
                if pats.iter().any(|p| kl.contains(p)) {
                    let s = match v {
                        serde_json::Value::String(x) => x.trim().to_string(),
                        serde_json::Value::Number(n) => n.to_string(),
                        _ => String::new(),
                    };
                    if !s.is_empty() {
                        return s;
                    }
                }
            }
            def.to_string()
        };
        let get_f64 = |obj: &serde_json::Map<String, serde_json::Value>, pats: &[&str], def: f64| -> f64 {
            for (k, v) in obj {
                let kl = k.to_lowercase();
                if pats.iter().any(|p| kl.contains(p)) {
                    if let Some(n) = v.as_f64() {
                        return n;
                    }
                    if let Some(s) = v.as_str() {
                        if let Ok(n) = s.trim().replace(',', ".").parse::<f64>() {
                            return n;
                        }
                    }
                }
            }
            def
        };

        struct SheetClean {
            tipo_reg: String,
            num_pas: i32,
            ver_num: i64,
            fecha_hora: String,
            row_ord: usize,
            modulo: String,
            turno: String,
            valvula: String,
            codigo_norm: String,
            variedad: String,
            area_sheet: f64,
            pcts: [f64; 6],
            kgs: [f64; 6],
            cells_str: String,
        }

        let mut cleaned: Vec<SheetClean> = Vec::with_capacity(rows_json.len());
        for (ord, obj) in rows_json.iter().enumerate() {
            let cod_raw = get_str(obj, &["codigo_valvula", "codigo"], "");
            if cod_raw.is_empty() {
                continue;
            }
            let sem_v = get_f64(obj, &["semana"], semana as f64).round() as i32;
            if sem_v != semana {
                continue;
            }
            let camp_v = get_str(obj, &["campa"], "2026");
            if !camp_v.contains("2026") {
                continue;
            }
            let modo_raw = get_str(obj, &["modo"], "Proyeccion").to_lowercase();
            let tipo_reg = if modo_raw.contains("rectif") {
                "Rectificacion"
            } else if modo_raw.contains("cosecha") && !modo_raw.contains("oficial") {
                "CosechaCampo"
            } else {
                continue; // Solo CosechaCampo y Rectificacion (1:1 con data_loader.R)
            };

            let num_pas = (get_f64(obj, &["pasada"], 1.0).round() as i32).max(1);
            let ver_raw = get_str(obj, &["version"], "");
            let ver_num: i64 = ver_raw
                .chars()
                .filter(|c| c.is_ascii_digit())
                .collect::<String>()
                .parse()
                .unwrap_or(0);
            let fecha_hora = get_str(obj, &["fecha"], "");
            let var_norm = limpiar_variedad_acp(&get_str(obj, &["variedad"], ""));
            let area_sheet = (get_f64(obj, &["area_fisica", "area"], 0.0) * 100.0).round() / 100.0;
            let (m_desag, t_clean, v_num, cod_norm) = norm_codigo_valvula_full(&cod_raw, "", "");
            if cod_norm.is_empty() {
                continue;
            }
            let pcts = [
                get_f64(obj, &["pct_lun", "pct lun"], 0.0),
                get_f64(obj, &["pct_mar", "pct mar"], 0.0),
                get_f64(obj, &["pct_mie", "pct mie", "pct_mié"], 0.0),
                get_f64(obj, &["pct_jue", "pct jue"], 0.0),
                get_f64(obj, &["pct_vie", "pct vie"], 0.0),
                get_f64(obj, &["pct_sab", "pct sab", "pct_sáb"], 0.0),
            ];
            let kgs = [
                get_f64(obj, &["kg_lun", "kg lun"], 0.0),
                get_f64(obj, &["kg_mar", "kg mar"], 0.0),
                get_f64(obj, &["kg_mie", "kg mie", "kg_mié"], 0.0),
                get_f64(obj, &["kg_jue", "kg jue"], 0.0),
                get_f64(obj, &["kg_vie", "kg vie"], 0.0),
                get_f64(obj, &["kg_sab", "kg sab", "kg_sáb"], 0.0),
            ];
            let cells_str = get_str(obj, &["cells_str", "cells"], "");

            cleaned.push(SheetClean {
                tipo_reg: tipo_reg.to_string(),
                num_pas,
                ver_num,
                fecha_hora,
                row_ord: ord,
                modulo: m_desag,
                turno: t_clean,
                valvula: v_num,
                codigo_norm: cod_norm,
                variedad: var_norm,
                area_sheet,
                pcts,
                kgs,
                cells_str,
            });
        }

        cleaned.sort_by(|a, b| {
            a.ver_num
                .cmp(&b.ver_num)
                .then_with(|| a.fecha_hora.cmp(&b.fecha_hora))
                .then_with(|| a.row_ord.cmp(&b.row_ord))
        });

        let mut dedup: HashMap<(String, i32, String, String, i64), SheetClean> = HashMap::new();
        for c in cleaned {
            let key = (
                c.tipo_reg.clone(),
                c.num_pas,
                c.codigo_norm.clone(),
                c.variedad.clone(),
                (c.area_sheet * 100.0).round() as i64,
            );
            dedup.insert(key, c);
        }

        let mut g = self.inner.write().map_err(|_| "Lock error".to_string())?;
        let bundle = g.bundle.as_mut().ok_or_else(|| "Bundle no cargado".to_string())?;

        // Mapa de kmz_meta por codigo_norm para área y atributos de catálogo
        let mut kmz_by_cod: HashMap<String, &KmzMetaRow> = HashMap::new();
        for m in &bundle.kmz_meta {
            if m.es_valvula {
                if let Some(c) = &m.codigo_norm {
                    kmz_by_cod.entry(c.clone()).or_insert(m);
                }
            }
        }

        // Conservar cells_str previo del bundle en caso el sheet no envíe cells_str
        let mut prev_cells: HashMap<(i32, String), String> = HashMap::new();
        for r in &bundle.ruta_pasadas {
            if r.campana == Some(2026) && r.semana == Some(semana) {
                if let (Some(np), Some(cn), Some(cs)) = (r.num_pasada, &r.codigo_norm, &r.cells_str) {
                    if !cs.trim().is_empty() {
                        prev_cells.insert((np, cn.clone()), cs.clone());
                    }
                }
            }
        }

        // Agregar por (num_pasada, codigo_norm) y por codigo_norm total
        struct PasAgg {
            ha_ruta: f64,
            kg_ruta: f64,
            ha_dias: [f64; 6],
            kg_dias: [f64; 6],
            cells_str: Option<String>,
        }
        struct ValvAgg {
            ha_ruta: f64,
            ha_dias: [f64; 6],
            area_ref: f64,
            modulo: String,
            turno: String,
            valvula: String,
            variedad: String,
        }

        let mut pas_map: HashMap<(i32, String), PasAgg> = HashMap::new();
        let mut valv_map: HashMap<String, ValvAgg> = HashMap::new();

        for c in dedup.into_values() {
            let area_kmz = kmz_by_cod
                .get(&c.codigo_norm)
                .and_then(|m| m.area_ha)
                .unwrap_or(0.0);
            let area_use = if c.area_sheet > 0.0 {
                c.area_sheet
            } else {
                area_kmz
            };
            let mut ha_d = [0.0_f64; 6];
            for i in 0..6 {
                ha_d[i] = ((area_use * (c.pcts[i] / 100.0)) * 100.0).round() / 100.0;
            }
            let ha_tot: f64 = (ha_d.iter().sum::<f64>() * 100.0).round() / 100.0;
            let kg_tot: f64 = (c.kgs.iter().sum::<f64>() * 100.0).round() / 100.0;
            if ha_tot <= 0.0 {
                continue;
            }

            let cs = if !c.cells_str.trim().is_empty() {
                Some(c.cells_str.clone())
            } else {
                prev_cells.get(&(c.num_pas, c.codigo_norm.clone())).cloned()
            };

            let pe = pas_map
                .entry((c.num_pas, c.codigo_norm.clone()))
                .or_insert(PasAgg {
                    ha_ruta: 0.0,
                    kg_ruta: 0.0,
                    ha_dias: [0.0; 6],
                    kg_dias: [0.0; 6],
                    cells_str: None,
                });
            pe.ha_ruta += ha_tot;
            pe.kg_ruta += kg_tot;
            for i in 0..6 {
                pe.ha_dias[i] += ha_d[i];
                pe.kg_dias[i] += c.kgs[i];
            }
            if cs.is_some() {
                pe.cells_str = cs;
            }

            let ve = valv_map.entry(c.codigo_norm.clone()).or_insert(ValvAgg {
                ha_ruta: 0.0,
                ha_dias: [0.0; 6],
                area_ref: if area_kmz > 0.0 { area_kmz } else { area_use },
                modulo: c.modulo.clone(),
                turno: c.turno.clone(),
                valvula: c.valvula.clone(),
                variedad: c.variedad.clone(),
            });
            ve.ha_ruta += ha_tot;
            for i in 0..6 {
                ve.ha_dias[i] += ha_d[i];
            }
            if area_use > ve.area_ref {
                ve.area_ref = area_use;
            }
        }

        let max_dia_from_ha = |ha_dias: &[f64; 6]| -> Option<String> {
            let mut best_i = None;
            let mut best_v = 0.0_f64;
            for (i, &v) in ha_dias.iter().enumerate() {
                if v > best_v {
                    best_v = v;
                    best_i = Some(i);
                }
            }
            best_i.map(|i| resumen::DIAS_ORDEN[i].to_string())
        };

        // 1. Reemplazar ruta_pasadas para (2026, semana)
        let n_pasadas = pas_map.len();
        let n_valvulas = valv_map.len();
        if n_pasadas > 0 {
            bundle
                .ruta_pasadas
                .retain(|r| !(r.campana == Some(2026) && r.semana == Some(semana)));
            for ((num_pas, cod_norm), pa) in pas_map {
                bundle.ruta_pasadas.push(RutaPasadaRow {
                    campana: Some(2026),
                    semana: Some(semana),
                    num_pasada: Some(num_pas),
                    codigo_norm: Some(cod_norm),
                    ha_ruta: Some((pa.ha_ruta * 100.0).round() / 100.0),
                    kg_ruta: Some((pa.kg_ruta * 100.0).round() / 100.0),
                    dia_ruta: max_dia_from_ha(&pa.ha_dias),
                    cells_str: pa.cells_str,
                    kg_dias: Some(pa.kg_dias),
                    ha_dias: Some(pa.ha_dias),
                });
            }

            // 2. Actualizar conciliacion para (2026, semana) preservando kilos SAP
            let mut seen_conc: HashSet<String> = HashSet::new();
            // Eliminar filas antiguas "Solo Ruta (Sin SAP)" de esta semana para reconstruir limpio desde Sheets
            bundle.conciliacion.retain(|r| {
                if r.campana == Some(2026) && r.semana == Some(semana) {
                    r.kg_sap.unwrap_or(0.0) > 0.0
                } else {
                    true
                }
            });

            for r in &mut bundle.conciliacion {
                if r.campana == Some(2026) && r.semana == Some(semana) {
                    if let Some(cod) = &r.codigo_norm {
                        seen_conc.insert(cod.clone());
                        let kg_sap = r.kg_sap.unwrap_or(0.0);
                        if let Some(va) = valv_map.get(cod) {
                            let ha_r = (va.ha_ruta * 100.0).round() / 100.0;
                            let dia_r = max_dia_from_ha(&va.ha_dias);
                            let area_ref = r
                                .area_ref
                                .filter(|&a| a > 0.0)
                                .unwrap_or(va.area_ref);
                            let av_pct = if area_ref > 0.0 && ha_r > 0.0 {
                                ((ha_r / area_ref) * 100.0).min(100.0)
                            } else if ha_r > 0.0 {
                                100.0
                            } else {
                                0.0
                            };
                            let rend = if kg_sap > 0.0 && ha_r > 0.0 {
                                Some(kg_sap / ha_r)
                            } else if kg_sap > 0.0 && area_ref > 0.0 {
                                Some(kg_sap / area_ref)
                            } else {
                                None
                            };
                            r.ha_ruta = Some(ha_r);
                            r.area_ref = if area_ref > 0.0 { Some(area_ref) } else { r.area_ref };
                            r.avance_pct = Some(av_pct);
                            r.rend_sap_ruta = rend;
                            r.dia_ruta = dia_r.clone();
                            r.dia_real = dia_r.or_else(|| r.dia_sap.clone());
                            r.estado_conciliacion = Some(if kg_sap > 0.0 && ha_r > 0.0 {
                                "Conciliado".to_string()
                            } else if kg_sap > 0.0 {
                                "Solo SAP (Sin Ruta)".to_string()
                            } else {
                                "Solo Ruta (Sin SAP)".to_string()
                            });
                        } else {
                            // Tenía SAP pero ya no está en Sheets
                            r.ha_ruta = Some(0.0);
                            r.avance_pct = Some(0.0);
                            r.dia_ruta = None;
                            r.dia_real = r.dia_sap.clone();
                            r.estado_conciliacion = Some("Solo SAP (Sin Ruta)".to_string());
                        }
                    }
                }
            }

            // Insertar válvulas que están en Sheets pero aún no tienen SAP ("Solo Ruta (Sin SAP)")
            for (cod, va) in valv_map {
                if seen_conc.contains(&cod) {
                    continue;
                }
                let kmz_hit = kmz_by_cod.get(&cod).copied();
                let modu = kmz_hit
                    .and_then(|m| m.modulo.clone())
                    .filter(|s| !s.is_empty())
                    .unwrap_or(va.modulo);
                let tur = kmz_hit
                    .and_then(|m| m.turno.clone())
                    .filter(|s| !s.is_empty())
                    .unwrap_or(va.turno);
                let val = kmz_hit
                    .and_then(|m| m.valvula.clone())
                    .filter(|s| !s.is_empty())
                    .unwrap_or(va.valvula);
                let var = kmz_hit
                    .and_then(|m| m.variedad.clone())
                    .filter(|s| !s.is_empty())
                    .unwrap_or(va.variedad);
                let (brd_fb, prog_fb) = clasificar_programa_y_breeder(&var, &modu);
                let brd = kmz_hit.and_then(|m| m.breeder.clone()).or(brd_fb);
                let prog = kmz_hit.and_then(|m| m.programa.clone()).or(prog_fb);
                let ha_r = (va.ha_ruta * 100.0).round() / 100.0;
                let area_ref = kmz_hit
                    .and_then(|m| m.area_ha)
                    .filter(|&a| a > 0.0)
                    .unwrap_or(va.area_ref);
                let av_pct = if area_ref > 0.0 {
                    ((ha_r / area_ref) * 100.0).min(100.0)
                } else {
                    100.0
                };
                let dia_r = max_dia_from_ha(&va.ha_dias);

                bundle.conciliacion.push(ConciliacionRow {
                    campana: Some(2026),
                    semana: Some(semana),
                    codigo_norm: Some(cod),
                    modulo: Some(modu),
                    turno: Some(tur),
                    valvula: if val.is_empty() { None } else { Some(val) },
                    variedad: Some(var),
                    breeder: brd,
                    programa: prog,
                    kg_sap: Some(0.0),
                    kg_lun: Some(0.0),
                    kg_mar: Some(0.0),
                    kg_mie: Some(0.0),
                    kg_jue: Some(0.0),
                    kg_vie: Some(0.0),
                    kg_sab: Some(0.0),
                    ha_ruta: Some(ha_r),
                    area_ref: if area_ref > 0.0 { Some(area_ref) } else { None },
                    avance_pct: Some(av_pct),
                    rend_sap_ruta: None,
                    dia_ruta: dia_r.clone(),
                    dia_sap: None,
                    dia_real: dia_r,
                    estado_conciliacion: Some("Solo Ruta (Sin SAP)".to_string()),
                });
            }
        }

        Ok(SyncRutasResult {
            ok: true,
            semana,
            n_pasadas,
            n_valvulas,
            message: format!(
                "Ruta de Cosecha S{} sincronizada desde Google Sheets ({} válvulas)",
                semana, n_valvulas
            ),
        })
    }

    pub fn status(&self) -> Result<BundleStatus, String> {
        let g = self.inner.read().map_err(|_| "Lock error".to_string())?;
        Ok(BundleStatus {
            loaded: g.bundle.is_some(),
            source_path: g.source_path.clone(),
            source_mode: g.source_mode.clone(),
            fecha_actualizacion: g.bundle.as_ref().and_then(|b| b.meta.fecha_actualizacion.clone()),
            load_ms: g.load_ms,
            error: g.last_error.clone(),
        })
    }

    pub fn bootstrap(&self) -> Result<DashboardBootstrap, String> {
        let g = self.inner.read().map_err(|_| "Lock error".to_string())?;
        let bundle = g.bundle.as_ref().ok_or_else(|| {
            g.last_error.clone().unwrap_or_else(|| "Bundle no cargado".to_string())
        })?;
        let options = resumen::compute_cascade_options(bundle, &FilterState::default());
        Ok(DashboardBootstrap {
            meta: bundle.meta.clone(),
            kmz_benchmark: bundle.kmz_benchmark.clone(),
            options,
            load_ms: g.load_ms,
        })
    }

    pub fn cascade_options(&self, filters: &FilterState) -> Result<CascadeOptions, String> {
        let g = self.inner.read().map_err(|_| "Lock error".to_string())?;
        let bundle = g.bundle.as_ref().ok_or_else(|| "Bundle no cargado".to_string())?;
        Ok(resumen::compute_cascade_options(bundle, filters))
    }

    pub fn resumen_view(&self, req: &ResumenRequest) -> Result<ResumenViewResponse, String> {
        let g = self.inner.read().map_err(|_| "Lock error".to_string())?;
        let bundle = g.bundle.as_ref().ok_or_else(|| "Bundle no cargado".to_string())?;
        Ok(resumen::compute_resumen_view(bundle, req))
    }

    pub fn valvula_detail(&self, filters: &FilterState, codigo_norm: &str) -> Result<ValvulaDetail, String> {
        let g = self.inner.read().map_err(|_| "Lock error".to_string())?;
        let bundle = g.bundle.as_ref().ok_or_else(|| "Bundle no cargado".to_string())?;
        resumen::compute_valvula_detail(bundle, filters, codigo_norm)
    }

    pub fn fenologia_view(&self, req: &fenologia::FenologiaRequest) -> Result<fenologia::FenologiaViewResponse, String> {
        let g = self.inner.read().map_err(|_| "Lock error".to_string())?;
        let bundle = g.bundle.as_ref().ok_or_else(|| "Bundle no cargado".to_string())?;
        Ok(fenologia::compute_fenologia_view(bundle, req))
    }

    pub fn escenarios_view(&self, req: &escenarios::EscenariosRequest) -> Result<escenarios::EscenariosViewResponse, String> {
        let g = self.inner.read().map_err(|_| "Lock error".to_string())?;
        let bundle = g.bundle.as_ref().ok_or_else(|| "Bundle no cargado".to_string())?;
        Ok(escenarios::compute_escenarios_view(bundle, req))
    }

    pub fn destrabe_view(&self, req: &destrabe::DestrabeRequest) -> Result<destrabe::DestrabeViewResponse, String> {
        let g = self.inner.read().map_err(|_| "Lock error".to_string())?;
        let bundle = g.bundle.as_ref().ok_or_else(|| "Bundle no cargado".to_string())?;
        Ok(destrabe::compute_destrabe_view(bundle, req))
    }

    pub fn evaluaciones_view(&self, req: &evaluaciones::EvaluacionesRequest) -> Result<evaluaciones::EvaluacionesViewResponse, String> {
        let g = self.inner.read().map_err(|_| "Lock error".to_string())?;
        let bundle = g.bundle.as_ref().ok_or_else(|| "Bundle no cargado".to_string())?;
        Ok(evaluaciones::compute_evaluaciones_view(bundle, req))
    }

    pub fn export_excel(&self, filters: &FilterState, group_by: &[String]) -> Result<String, String> {
        let g = self.inner.read().map_err(|_| "Lock error".to_string())?;
        let bundle = g.bundle.as_ref().ok_or_else(|| "Bundle no cargado".to_string())?;
        export_excel::export_executive_excel(bundle, filters, group_by)
    }
}
