use std::collections::{HashMap, HashSet};
use std::fs::{self, File};
use std::io::BufReader;
use std::path::PathBuf;
use std::process::Command;
use std::sync::Mutex;

use anyhow::{Context, Result};
use chrono::{Datelike, Local};
use flate2::read::GzDecoder;

use crate::engines::{ajuste, destrabe, fenologia, rutas_concil};
use crate::models::{
    AutoAjusteRequest, AutoAjusteResult, BootstrapResponse, BundleRoot, ComparativoViewResponse,
    ConciliacionViewResponse, DestrabeViewResponse, DetalleViewResponse, EditCellRequest,
    EditKgHaRequest, EdicionManual, Escenario, EscenarioMetaDto, FenologiaViewResponse,
    FilterCatalogRow, FilterState, ParametrosDto, ResumenViewResponse, RutaRow, RutaViewResponse,
    UserState, ValvulaRow,
};
use crate::norm::{
    clasificar_programa_comercial, dia_index, grupos_modulos_lista, inferir_tipo_modulo,
    limpiar_variedad, modulo_base_str, normalizar_modulo_acp, orden_semana_campana,
    turno_base_str,
};

struct InnerStore {
    bundle: BundleRoot,
    state: UserState,
    bundle_path: PathBuf,
    state_path: PathBuf,
}

pub struct AppState {
    inner: Mutex<InnerStore>,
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

fn find_bundle_path() -> PathBuf {
    let mut candidates = Vec::new();
    if let Some(proy_r) = shared_proyectos_r_dir() {
        candidates.push(proy_r.join("MASTER_ajuste_semanal.json.gz"));
    }
    candidates.extend([
        PathBuf::from("D:/ACP/Actualizacion data maestra/MASTER_ajuste_semanal.json.gz"),
        PathBuf::from("D:/ACP/Ajuste Semanal Rust/data/MASTER_ajuste_semanal.json.gz"),
        PathBuf::from("data/MASTER_ajuste_semanal.json.gz"),
        PathBuf::from("../data/MASTER_ajuste_semanal.json.gz"),
    ]);
    if let Ok(exe) = std::env::current_exe() {
        if let Some(dir) = exe.parent() {
            candidates.push(dir.join("MASTER_ajuste_semanal.json.gz"));
            candidates.push(dir.join("../data/MASTER_ajuste_semanal.json.gz"));
        }
    }
    // Elegir el archivo existente más reciente (para tomar automáticamente el generado por actualizar_data_maestra.R)
    candidates
        .into_iter()
        .filter(|p| p.exists())
        .max_by_key(|p| {
            fs::metadata(p)
                .and_then(|m| m.modified())
                .unwrap_or(std::time::SystemTime::UNIX_EPOCH)
        })
        .unwrap_or_else(|| PathBuf::from("D:/ACP/Ajuste Semanal Rust/data/MASTER_ajuste_semanal.json.gz"))
}

fn load_bundle_from_disk(path: &PathBuf) -> Result<BundleRoot> {
    let file = File::open(path).with_context(|| format!("No se pudo abrir {}", path.display()))?;
    let gz = GzDecoder::new(BufReader::new(file));
    let root: BundleRoot = serde_json::from_reader(gz)
        .with_context(|| format!("Error al parsear JSON en {}", path.display()))?;
    Ok(root)
}

const GOOGLE_SHEETS_RUTAS_URL: &str = "https://script.google.com/macros/s/AKfycby6wa7fNcT-ofGLceojaX_HraGwZrJj4GzLyEZHTg-hQ8OrfzMjf-kUOHYz8PLfXKdubA/exec";

fn state_path_for(bundle_path: &PathBuf) -> PathBuf {
    if let Some(proy_r) = shared_proyectos_r_dir() {
        let shared_dir = proy_r.join("estado_apps");
        if shared_dir.exists() {
            return shared_dir.join("AJUSTE_user_state.json");
        }
    }
    bundle_path
        .parent()
        .map(|d| d.join("user_state.json"))
        .unwrap_or_else(|| PathBuf::from("D:/ACP/Ajuste Semanal Rust/data/user_state.json"))
}

fn merge_user_states(existing: &UserState, bundle_init: &UserState) -> UserState {
    let mut merged = existing.clone();
    let existing_ids: HashSet<String> = merged
        .escenarios
        .iter()
        .map(|e| e.id_escenario.clone())
        .collect();
    for esc in &bundle_init.escenarios {
        if !existing_ids.contains(&esc.id_escenario) {
            merged.escenarios.push(esc.clone());
        }
    }
    merged.escenarios.sort_by(|a, b| b.fecha_creacion.cmp(&a.fecha_creacion));
    if merged.ediciones_manuales.is_empty() && !bundle_init.ediciones_manuales.is_empty() {
        merged.ediciones_manuales = bundle_init.ediciones_manuales.clone();
    }
    if merged.frecuencias_mv.is_empty() {
        merged.frecuencias_mv = bundle_init.frecuencias_mv.clone();
    }
    if merged.maduracion_mv.is_empty() {
        merged.maduracion_mv = bundle_init.maduracion_mv.clone();
    }
    if merged.porcentajes_rocio.is_empty() {
        merged.porcentajes_rocio = bundle_init.porcentajes_rocio.clone();
    }
    merged
}

fn load_or_init_state(state_path: &PathBuf, _bundle_path: &PathBuf, initial: &UserState) -> UserState {
    let local_fallback = PathBuf::from("D:/ACP/Ajuste Semanal Rust/data/user_state.json");
    let src_opt = if state_path.exists() {
        Some(state_path.clone())
    } else if local_fallback.exists() {
        Some(local_fallback)
    } else {
        None
    };
    if let Some(src) = src_opt {
        if let Ok(txt) = fs::read_to_string(&src) {
            if let Ok(existing) = serde_json::from_str::<UserState>(&txt) {
                let merged = merge_user_states(&existing, initial);
                let _ = save_state_disk(state_path, &merged);
                return merged;
            }
        }
    }
    let _ = save_state_disk(state_path, initial);
    initial.clone()
}

fn save_state_disk(state_path: &PathBuf, state: &UserState) -> Result<()> {
    if let Some(parent) = state_path.parent() {
        fs::create_dir_all(parent)?;
    }
    let json = serde_json::to_string_pretty(state)?;
    fs::write(state_path, &json)?;
    // Mantener copia espejo local en D:\ACP\Ajuste Semanal Rust\data\user_state.json
    let local_mirror = PathBuf::from("D:/ACP/Ajuste Semanal Rust/data/user_state.json");
    if local_mirror != *state_path {
        if let Some(p) = local_mirror.parent() {
            let _ = fs::create_dir_all(p);
        }
        let _ = fs::write(&local_mirror, &json);
    }
    Ok(())
}

impl AppState {
    pub fn init_default() -> Self {
        let bundle_path = find_bundle_path();
        let state_path = state_path_for(&bundle_path);
        let bundle = load_bundle_from_disk(&bundle_path).unwrap_or_default();
        let state = load_or_init_state(&state_path, &bundle_path, &bundle.state_inicial);

        Self {
            inner: Mutex::new(InnerStore {
                bundle,
                state,
                bundle_path,
                state_path,
            }),
        }
    }

    pub fn reload_from_rdata(&self) -> Result<String, String> {
        let script = PathBuf::from("D:/ACP/Ajuste Semanal Rust/scripts/exportar_bundle_ajuste.R");
        let rscript_candidates = [
            "C:\\Users\\cmendozac\\AppData\\Local\\Programs\\R\\R-4.6.1\\bin\\Rscript.exe",
            "Rscript",
        ];
        if script.exists() {
            let mut ran = false;
            for rbin in rscript_candidates {
                if let Ok(status) = Command::new(rbin).arg(&script).status() {
                    if status.success() {
                        ran = true;
                        break;
                    }
                }
            }
            if !ran {
                return Err("No se pudo ejecutar Rscript para regenerar el bundle.".to_string());
            }
        }
        let mut guard = self.inner.lock().map_err(|e| e.to_string())?;
        let new_bundle =
            load_bundle_from_disk(&guard.bundle_path).map_err(|e| format!("{:#}", e))?;
        let gen = new_bundle.meta.generado_en.clone();
        // Conservar y fusionar escenarios, ediciones y parámetros guardados en Rust (nunca sobrescribir)
        guard.state = merge_user_states(&guard.state, &new_bundle.state_inicial);
        let sp = guard.state_path.clone();
        let _ = save_state_disk(&sp, &guard.state);
        guard.bundle = new_bundle;
        Ok(format!("Datos recargados correctamente ({}) • Escenarios preservados", gen))
    }

    /// Conexión en tiempo real con Google Sheets Webhook para Rutas de Cosecha Campo (1:1 con app.R líneas 2058–2200)
    pub fn sync_rutas_en_vivo(&self, campana: &str, semana: i32) -> Result<String, String> {
        let camp_q = if campana.trim().is_empty() { "2026" } else { campana.trim() };
        let url = format!("{}?campana={}&semana={}", GOOGLE_SHEETS_RUTAS_URL, camp_q, semana);
        let agent = ureq::AgentBuilder::new()
            .timeout(std::time::Duration::from_secs(15))
            .build();
        let resp = agent
            .get(&url)
            .call()
            .map_err(|e| format!("Sin conexión a Google Sheets de Rutas: {}", e))?;
        let body = resp
            .into_string()
            .map_err(|e| format!("Error leyendo respuesta de Rutas: {}", e))?;
        let trimmed = body.trim();
        if trimmed.is_empty() || trimmed == "[]" || trimmed == "null" {
            return Ok(format!("Google Sheets sin rutas registradas para S{}", semana));
        }
        let rows_json: Vec<serde_json::Map<String, serde_json::Value>> =
            serde_json::from_str(trimmed)
                .map_err(|e| format!("Error parseando JSON de Google Sheets: {}", e))?;
        if rows_json.is_empty() {
            return Ok(format!("Google Sheets sin rutas registradas para S{}", semana));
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
            camp: String,
            sem: i32,
            tipo_reg: String,
            num_pas: i32,
            ver_num: i64,
            fecha_hora: String,
            row_ord: usize,
            codigo_norm: String,
            variedad_norm: String,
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
            let camp_v = get_str(obj, &["campa"], camp_q);
            let modo_raw = get_str(obj, &["modo"], "Proyeccion").to_lowercase();
            let tipo_reg = if modo_raw.contains("rectif") {
                "Rectificacion"
            } else if modo_raw.contains("cosecha") {
                if modo_raw.contains("oficial") { "CosechaOficial" } else { "CosechaCampo" }
            } else {
                "Proyeccion"
            }
            .to_string();
            let num_pas = (get_f64(obj, &["pasada"], 1.0).round() as i32).max(1);
            let ver_raw = get_str(obj, &["version"], "");
            let ver_num: i64 = ver_raw
                .chars()
                .filter(|c| c.is_ascii_digit())
                .collect::<String>()
                .parse()
                .unwrap_or(0);
            let fecha_hora = get_str(obj, &["fecha"], "");
            let var_norm = limpiar_variedad(&get_str(obj, &["variedad"], ""));
            let area_sheet = (get_f64(obj, &["area_fisica", "area"], 0.0) * 100.0).round() / 100.0;
            let cn = rutas_concil::norm_codigo_kmz_str(&cod_raw, "", "", "");
            if cn.is_empty() {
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
                camp: camp_v,
                sem: sem_v,
                tipo_reg,
                num_pas,
                ver_num,
                fecha_hora,
                row_ord: ord,
                codigo_norm: cn,
                variedad_norm: var_norm,
                area_sheet,
                pcts,
                kgs,
                cells_str,
            });
        }

        // Deduplicar conservando la versión más reciente por (Camp, Sem, Tipo, Pasada, codigo_norm, variedad, area)
        cleaned.sort_by(|a, b| {
            a.ver_num
                .cmp(&b.ver_num)
                .then_with(|| a.fecha_hora.cmp(&b.fecha_hora))
                .then_with(|| a.row_ord.cmp(&b.row_ord))
        });
        let mut dedup: HashMap<(String, i32, String, i32, String, String, i64), SheetClean> = HashMap::new();
        for c in cleaned {
            let key = (
                c.camp.clone(),
                c.sem,
                c.tipo_reg.clone(),
                c.num_pas,
                c.codigo_norm.clone(),
                c.variedad_norm.clone(),
                (c.area_sheet * 100.0).round() as i64,
            );
            dedup.insert(key, c);
        }

        let mut guard = self.inner.lock().map_err(|e| e.to_string())?;
        let mut prev_cells: HashMap<(String, i32, String), String> = HashMap::new();
        for r in &guard.bundle.rutas {
            if r.campana == camp_q && r.semana == semana && !r.cells_str.trim().is_empty() {
                let cn = rutas_concil::norm_codigo_kmz_str(
                    if !r.codigo_norm.is_empty() { &r.codigo_norm } else { &r.codigo },
                    &r.modulo,
                    &r.turno,
                    "",
                );
                prev_cells.insert((cn, r.num_pasada, r.tipo_registro.clone()), r.cells_str.clone());
            }
        }

        let mut valv_by_cn: HashMap<String, Vec<&ValvulaRow>> = HashMap::new();
        for v in &guard.bundle.valvulas {
            let cn = rutas_concil::norm_codigo_kmz_str(
                if !v.codigo_norm.is_empty() { &v.codigo_norm } else { &v.codigo },
                &v.modulo,
                &v.turno,
                &v.valvula,
            );
            valv_by_cn.entry(cn).or_default().push(v);
        }

        let mut nuevas_rutas: Vec<RutaRow> = Vec::new();
        for c in dedup.into_values() {
            let matched: Vec<&ValvulaRow> = match valv_by_cn.get(&c.codigo_norm) {
                Some(list) if list.len() > 1 => {
                    let exact: Vec<&ValvulaRow> = list
                        .iter()
                        .copied()
                        .filter(|v| {
                            limpiar_variedad(&v.variedad) == c.variedad_norm
                                && ((v.area - c.area_sheet).abs() < 0.03)
                        })
                        .collect();
                    if !exact.is_empty() {
                        exact
                    } else {
                        let by_var: Vec<&ValvulaRow> = list
                            .iter()
                            .copied()
                            .filter(|v| limpiar_variedad(&v.variedad) == c.variedad_norm)
                            .collect();
                        if !by_var.is_empty() { by_var } else { vec![list[0]] }
                    }
                }
                Some(list) if !list.is_empty() => vec![list[0]],
                _ => Vec::new(),
            };
            for v in matched {
                let ha_d = [
                    (v.area * (c.pcts[0] / 100.0) * 100.0).round() / 100.0,
                    (v.area * (c.pcts[1] / 100.0) * 100.0).round() / 100.0,
                    (v.area * (c.pcts[2] / 100.0) * 100.0).round() / 100.0,
                    (v.area * (c.pcts[3] / 100.0) * 100.0).round() / 100.0,
                    (v.area * (c.pcts[4] / 100.0) * 100.0).round() / 100.0,
                    (v.area * (c.pcts[5] / 100.0) * 100.0).round() / 100.0,
                ];
                let ha_tot = (ha_d.iter().sum::<f64>() * 100.0).round() / 100.0;
                let kg_tot = (c.kgs.iter().sum::<f64>() * 100.0).round() / 100.0;
                let cs = if !c.cells_str.is_empty() {
                    c.cells_str.clone()
                } else {
                    prev_cells
                        .get(&(c.codigo_norm.clone(), c.num_pas, c.tipo_reg.clone()))
                        .cloned()
                        .unwrap_or_default()
                };
                nuevas_rutas.push(RutaRow {
                    campana: c.camp.clone(),
                    semana: c.sem,
                    tipo_registro: c.tipo_reg.clone(),
                    id: v.id.clone(),
                    codigo: v.codigo.clone(),
                    codigo_norm: c.codigo_norm.clone(),
                    sector: v.sector.clone(),
                    modulo: v.modulo.clone(),
                    turno: v.turno.clone(),
                    variedad: limpiar_variedad(&v.variedad),
                    area: v.area,
                    num_pasada: c.num_pas,
                    ha_lunes: ha_d[0],
                    ha_martes: ha_d[1],
                    ha_miercoles: ha_d[2],
                    ha_jueves: ha_d[3],
                    ha_viernes: ha_d[4],
                    ha_sabado: ha_d[5],
                    ha_total_prog: ha_tot,
                    kg_lunes: c.kgs[0],
                    kg_martes: c.kgs[1],
                    kg_miercoles: c.kgs[2],
                    kg_jueves: c.kgs[3],
                    kg_viernes: c.kgs[4],
                    kg_sabado: c.kgs[5],
                    kg_total_prog: kg_tot,
                    cells_str: cs,
                });
            }
        }

        let n = nuevas_rutas.len();
        if n > 0 {
            guard.bundle.rutas.retain(|r| !(r.campana == camp_q && r.semana == semana));
            guard.bundle.rutas.extend(nuevas_rutas);
        }
        Ok(format!("Rutas sincronizadas en vivo desde Google Sheets (S{}: {} registros)", semana, n))
    }

    pub fn bootstrap(&self) -> Result<BootstrapResponse, String> {
        let guard = self.inner.lock().map_err(|e| e.to_string())?;
        let b = &guard.bundle;
        let st = &guard.state;

        let mut camp_sems: HashMap<String, HashSet<i32>> = HashMap::new();
        let mut camp_mods: HashMap<String, HashSet<String>> = HashMap::new();
        let mut turnos_set: HashSet<String> = HashSet::new();
        let mut vars_set: HashSet<String> = HashSet::new();
        let mut cat_set: HashSet<(String, String, String, String, String, String)> = HashSet::new();

        // Mapa módulo -> grupo (desde grupos_modulos_lista)
        let mut mod_to_grupo: HashMap<String, String> = HashMap::new();
        for (gname, mods) in grupos_modulos_lista() {
            for mm in mods {
                mod_to_grupo.insert(mm.to_string(), gname.to_string());
                mod_to_grupo.insert(modulo_base_str(mm), gname.to_string());
            }
        }
        for p in &b.proyecciones {
            camp_sems.entry(p.campana.clone()).or_default().insert(p.semana);
            let mn = normalizar_modulo_acp(&p.modulo, &p.turno, &p.campana);
            let tb = turno_base_str(&p.turno);
            let vb = limpiar_variedad(&p.variedad);
            if !mn.is_empty() {
                camp_mods.entry(p.campana.clone()).or_default().insert(mn.clone());
                let tipo = inferir_tipo_modulo(&mn, "");
                let prog = clasificar_programa_comercial(&vb, &tipo, &mn);
                let gr = mod_to_grupo
                    .get(&mn)
                    .or_else(|| mod_to_grupo.get(&modulo_base_str(&mn)))
                    .cloned()
                    .unwrap_or_default();
                cat_set.insert((p.campana.clone(), prog, gr, mn, tb.clone(), vb.clone()));
            }
            turnos_set.insert(tb);
            vars_set.insert(vb);
        }
        for c in &b.cosecha {
            if !c.es_testblock {
                camp_sems.entry(c.campana.clone()).or_default().insert(c.semana);
                let mn = normalizar_modulo_acp(&c.modulo, &c.turno, &c.campana);
                let tb = turno_base_str(&c.turno);
                let vb = limpiar_variedad(&c.variedad);
                if !mn.is_empty() {
                    camp_mods.entry(c.campana.clone()).or_default().insert(mn.clone());
                    let tipo = inferir_tipo_modulo(&mn, &c.tipo_cosecha);
                    let prog = clasificar_programa_comercial(&vb, &tipo, &mn);
                    let gr = mod_to_grupo
                        .get(&mn)
                        .or_else(|| mod_to_grupo.get(&modulo_base_str(&mn)))
                        .cloned()
                        .unwrap_or_default();
                    cat_set.insert((c.campana.clone(), prog, gr, mn, tb.clone(), vb.clone()));
                }
                turnos_set.insert(tb);
                vars_set.insert(vb);
            }
        }
        let mut filter_catalog: Vec<FilterCatalogRow> = cat_set
            .into_iter()
            .map(|(campana, breeder, grupo, modulo, turno, variedad)| FilterCatalogRow {
                campana,
                breeder,
                grupo,
                modulo,
                turno,
                variedad,
            })
            .collect();
        filter_catalog.sort_by(|a, b| {
            a.campana
                .cmp(&b.campana)
                .then_with(|| a.modulo.cmp(&b.modulo))
                .then_with(|| a.turno.parse::<i32>().unwrap_or(999).cmp(&b.turno.parse::<i32>().unwrap_or(999)))
                .then_with(|| a.variedad.cmp(&b.variedad))
        });

        let mut campanas: Vec<String> = camp_sems.keys().cloned().collect();
        campanas.sort();
        campanas.reverse();

        let mut semanas_por_campana: HashMap<String, Vec<i32>> = HashMap::new();
        for (c, sset) in camp_sems {
            let mut v: Vec<i32> = sset.into_iter().collect();
            v.sort_by_key(|&s| orden_semana_campana(s));
            semanas_por_campana.insert(c, v);
        }

        let default_campana = if campanas.iter().any(|c| c == "2026") {
            "2026".to_string()
        } else {
            campanas.first().cloned().unwrap_or_else(|| "2026".to_string())
        };

        // Regla exacta de app.R: para campaña activa (2026), usar siempre la semana ISO actual (Sys.Date())
        let sem_hoy = Local::now().iso_week().week() as i32;
        if default_campana.contains("2026") || default_campana.starts_with("26") {
            let entry = semanas_por_campana.entry(default_campana.clone()).or_default();
            if !entry.contains(&sem_hoy) {
                entry.push(sem_hoy);
                entry.sort_by_key(|&s| orden_semana_campana(s));
            }
        }
        let default_semana = if default_campana.contains("2026") || default_campana.starts_with("26") {
            sem_hoy
        } else {
            semanas_por_campana
                .get(&default_campana)
                .and_then(|v| v.last().copied())
                .unwrap_or(sem_hoy)
        };

        let mut modulos_por_campana: HashMap<String, Vec<String>> = HashMap::new();
        for (c, mset) in camp_mods {
            let mut v: Vec<String> = mset.into_iter().filter(|s| !s.is_empty()).collect();
            v.sort_by(|a, b| {
                let ma = modulo_base_str(a).parse::<i32>().unwrap_or(99);
                let mb = modulo_base_str(b).parse::<i32>().unwrap_or(99);
                ma.cmp(&mb).then_with(|| a.cmp(b))
            });
            modulos_por_campana.insert(c, v);
        }
        let modulos = modulos_por_campana
            .get(&default_campana)
            .cloned()
            .unwrap_or_default();

        let mut turnos: Vec<String> = turnos_set.into_iter().filter(|s| !s.is_empty()).collect();
        turnos.sort_by_key(|t| t.parse::<i32>().unwrap_or(999));

        let mut variedades: Vec<String> = vars_set.into_iter().filter(|s| !s.is_empty()).collect();
        variedades.sort();

        let grupos: Vec<String> = grupos_modulos_lista()
            .into_iter()
            .map(|(n, _)| n.to_string())
            .collect();

        let breeders = vec![
            "North Bay".to_string(),
            "Hortifrut".to_string(),
            "OZ Blue".to_string(),
            "Planasa".to_string(),
            "ACP".to_string(),
            "Test Block".to_string(),
        ];
        let programas = vec![
            "Kg Convencional North Bay".to_string(),
            "Kg Orgánico North Bay".to_string(),
            "Kg Convencional Hortifrut".to_string(),
            "Kg Orgánico Hortifrut".to_string(),
            "Kg Convencional OZ Blue".to_string(),
            "Kg Orgánico OZ Blue".to_string(),
            "Kg Planasa".to_string(),
            "Kg Orgánico ACP".to_string(),
            "Kg vivero varios (Test Block)".to_string(),
        ];

        let escenarios = st
            .escenarios
            .iter()
            .map(|e| EscenarioMetaDto {
                id_escenario: e.id_escenario.clone(),
                nombre: e.nombre.clone(),
                descripcion: e.descripcion.clone(),
                campana: e.campana.clone(),
                semana: e.semana,
                dia_desde: e.dia_desde.clone(),
                dia_hasta: e.dia_hasta.clone(),
                total_kg_ajustados: e.total_kg_ajustados,
                total_kg_real_prev: e.total_kg_real_prev,
                cosecha_ajustada_tot: e.cosecha_ajustada_tot,
                num_turnos: e.num_turnos,
                fecha_creacion: e.fecha_creacion.clone(),
                fecha_modificacion: e.fecha_modificacion.clone(),
            })
            .collect();

        Ok(BootstrapResponse {
            meta: b.meta.clone(),
            campanas,
            semanas_por_campana,
            default_campana,
            default_semana,
            modulos,
            modulos_por_campana,
            turnos,
            variedades,
            grupos,
            breeders,
            programas,
            filter_catalog,
            parametros: ParametrosDto {
                modo_frecuencia: st.modo_frecuencia.clone(),
                sensibilidad_floral: st.sensibilidad_floral,
                umbral_avance: st.umbral_avance,
                elasticidad_frec: st.elasticidad_frec,
                omitir_techo_destrabe: st.omitir_techo_destrabe,
                frecuencias_mv: st.frecuencias_mv.clone(),
                maduracion_mv: st.maduracion_mv.clone(),
                maduracion_turno: st.maduracion_turno.clone(),
                porcentajes_rocio: st.porcentajes_rocio.clone(),
            },
            escenarios,
        })
    }

    pub fn get_detalle(&self, filters: &FilterState) -> Result<DetalleViewResponse, String> {
        let guard = self.inner.lock().map_err(|e| e.to_string())?;
        Ok(ajuste::build_detalle_view(&guard.bundle, &guard.state, filters))
    }

    pub fn edit_cell(&self, req: &EditCellRequest) -> Result<String, String> {
        let mut guard = self.inner.lock().map_err(|e| e.to_string())?;
        let d_idx = dia_index(&req.dia).ok_or_else(|| format!("Día inválido: {}", req.dia))?;
        let m_norm = normalizar_modulo_acp(&req.modulo, &req.turno, &req.campana);
        let t_norm = turno_base_str(&req.turno);
        let v_norm = limpiar_variedad(&req.variedad);

        // Conservar la otra pasada del mismo día si se edita/borra solo 1ª o solo 2ª pasada
        let mut prev_k1 = 0.0f64;
        let mut prev_h1 = 0.0f64;
        let mut prev_k2 = 0.0f64;
        let mut prev_h2 = 0.0f64;
        let mut prev_mot = String::new();
        for ed in &guard.state.ediciones_manuales {
            let em = normalizar_modulo_acp(&ed.modulo, &ed.turno, &ed.campana);
            let et = turno_base_str(&ed.turno);
            let ev = limpiar_variedad(&ed.variedad);
            let ed_i = dia_index(&ed.campo);
            if ed.campana == req.campana
                && ed.semana == req.semana
                && em == m_norm
                && et == t_norm
                && ev == v_norm
                && ed_i == Some(d_idx)
            {
                if ed.kg_asignado_1ra > 0.0 || ed.kg_asignado_2da > 0.0 {
                    prev_k1 = ed.kg_asignado_1ra;
                    prev_h1 = ed.ha_asignada_1ra;
                    prev_k2 = ed.kg_asignado_2da;
                    prev_h2 = ed.ha_asignada_2da;
                } else {
                    prev_k1 = ed.valor;
                    prev_h1 = ed.ha_asignada;
                }
                prev_mot = ed.motivo_ajuste.clone();
                break;
            }
        }

        guard.state.ediciones_manuales.retain(|ed| {
            let em = normalizar_modulo_acp(&ed.modulo, &ed.turno, &ed.campana);
            let et = turno_base_str(&ed.turno);
            let ev = limpiar_variedad(&ed.variedad);
            let ed_i = dia_index(&ed.campo);
            !(ed.campana == req.campana
                && ed.semana == req.semana
                && em == m_norm
                && et == t_norm
                && ev == v_norm
                && ed_i == Some(d_idx))
        });

        let (new_k1, new_h1, new_k2, new_h2, keep) = match (req.valor, req.pasada) {
            (Some(val), Some(2)) => {
                let v2 = (val.max(0.0) * 100.0).round() / 100.0;
                let h2 = (req.ha_asignada.unwrap_or(prev_h2).max(0.0) * 100.0).round() / 100.0;
                (prev_k1, prev_h1, v2, h2, true)
            }
            (Some(val), Some(1)) => {
                let v1 = (val.max(0.0) * 100.0).round() / 100.0;
                let h1 = (req.ha_asignada.unwrap_or(prev_h1).max(0.0) * 100.0).round() / 100.0;
                (v1, h1, prev_k2, prev_h2, true)
            }
            (Some(val), None) => {
                let v1 = (val.max(0.0) * 100.0).round() / 100.0;
                let h1 = (req.ha_asignada.unwrap_or(prev_h1).max(0.0) * 100.0).round() / 100.0;
                (v1, h1, prev_k2, prev_h2, true)
            }
            (None, Some(2)) => (prev_k1, prev_h1, 0.0, 0.0, prev_k1 > 0.0),
            (None, Some(1)) => (0.0, 0.0, prev_k2, prev_h2, prev_k2 > 0.0),
            (None, None) => (0.0, 0.0, 0.0, 0.0, false),
            _ => (0.0, 0.0, 0.0, 0.0, false),
        };

        let tot_val = ((new_k1 + new_k2) * 100.0).round() / 100.0;
        let tot_ha = ((new_h1 + new_h2) * 100.0).round() / 100.0;

        if keep && (tot_val > 0.0 || req.valor.is_some()) {
            let now_str = Local::now().format("%Y-%m-%d %H:%M:%S").to_string();
            guard.state.ediciones_manuales.push(EdicionManual {
                campana: req.campana.clone(),
                semana: req.semana,
                sector: req.sector.clone(),
                modulo: m_norm,
                turno: t_norm,
                variedad: v_norm,
                campo: req.dia.clone(),
                valor: tot_val,
                fecha_edicion: now_str,
                tipo_edicion: "manual".to_string(),
                ha_asignada: tot_ha,
                ha_asignada_1ra: new_h1,
                kg_asignado_1ra: new_k1,
                ha_asignada_2da: new_h2,
                kg_asignado_2da: new_k2,
                motivo_ajuste: req
                    .motivo
                    .clone()
                    .filter(|s| !s.trim().is_empty())
                    .unwrap_or_else(|| {
                        if !prev_mot.is_empty() {
                            prev_mot
                        } else {
                            "Edición manual del usuario".to_string()
                        }
                    }),
            });
        }

        let sp = guard.state_path.clone();
        save_state_disk(&sp, &guard.state).map_err(|e| e.to_string())?;
        Ok("Celda actualizada".to_string())
    }

    /// Botón directo "2ª Pasada": proyecta únicamente la 2ª pasada (Lunes->Jueves y Martes->Viernes)
    /// para los turnos ROCIO filtrados, respetando los % de Rocío configurados y SIN tocar la 1ª pasada existente.
    pub fn run_segunda_pasada(&self, req: &AutoAjusteRequest) -> Result<AutoAjusteResult, String> {
        let mut guard = self.inner.lock().map_err(|e| e.to_string())?;
        let d_ini = dia_index(&req.dia_desde).unwrap_or(1);
        let d_fin = dia_index(&req.dia_hasta).unwrap_or(5).max(d_ini);

        let mut f_cur = req.filters.clone();
        f_cur.modo_vista = "ajustado".to_string();
        f_cur.agrupar_por.clear();
        let det = ajuste::build_detalle_view(&guard.bundle, &guard.state, &f_cur);

        let mut pct_map: HashMap<String, (f64, f64)> = HashMap::new();
        for pr in &guard.state.porcentajes_rocio {
            pct_map.insert(modulo_base_str(&pr.modulo), (pr.pct_pasada_lun, pr.pct_pasada_mar));
        }

        let now_str = Local::now().format("%Y-%m-%d %H:%M:%S").to_string();
        let dias_nom = ["Lunes", "Martes", "Miércoles", "Jueves", "Viernes", "Sábado"];
        let mut turnos_set: HashSet<String> = HashSet::new();
        let mut celdas_escritas = 0usize;
        let mut tot_kg = 0.0f64;

        for row in &det.rows {
            if limpiar_variedad(&row.variedad) != "ROCIO" {
                continue;
            }
            let mb = modulo_base_str(&row.modulo);
            let (pct_lun, pct_mar) = pct_map.get(&mb).copied().unwrap_or((60.0, 60.0));
            let m_norm = normalizar_modulo_acp(&row.modulo, &row.turno, &req.filters.campana);
            let t_norm = turno_base_str(&row.turno);
            let v_norm = limpiar_variedad(&row.variedad);

            // (src_idx, dst_idx, pct, src_lbl)
            let pairs = [
                (0usize, 3usize, pct_lun, "Lunes"),
                (1usize, 4usize, pct_mar, "Martes"),
            ];
            for (src_i, dst_i, pct, src_lbl) in pairs {
                if dst_i < d_ini || dst_i > d_fin {
                    continue;
                }
                let kg_src = if row.dias_kg_1ra[src_i] > 0.0 {
                    row.dias_kg_1ra[src_i]
                } else if src_i == 0 {
                    row.lunes
                } else {
                    row.martes
                };
                if kg_src <= 0.0 {
                    continue;
                }
                let ha_src = if row.dias_ha_1ra[src_i] > 0.0 {
                    row.dias_ha_1ra[src_i]
                } else if src_i == 0 && row.ha_real_1ra > 0.0 {
                    row.ha_real_1ra
                } else if src_i == 1 && row.ha_aj_1ra > 0.0 {
                    row.ha_aj_1ra
                } else {
                    row.area_ha
                };
                if ha_src <= 0.0 {
                    continue;
                }
                let rend_src = kg_src / ha_src;
                let rend_2da = (rend_src * (pct / 100.0) * 100.0).round() / 100.0;
                let kg_2da = (ha_src * rend_2da * 100.0).round() / 100.0;
                if kg_2da <= 0.0 {
                    continue;
                }
                let ha_2da = (ha_src * 100.0).round() / 100.0;

                // Preservar cualquier 1ª pasada existente en el día destino (ej. Jueves o Viernes)
                let mut prev_k1 = 0.0f64;
                let mut prev_h1 = 0.0f64;
                let mut prev_mot = String::new();
                for ed in &guard.state.ediciones_manuales {
                    let em = normalizar_modulo_acp(&ed.modulo, &ed.turno, &ed.campana);
                    let et = turno_base_str(&ed.turno);
                    let ev = limpiar_variedad(&ed.variedad);
                    if ed.campana == req.filters.campana
                        && ed.semana == req.filters.semana
                        && em == m_norm
                        && et == t_norm
                        && ev == v_norm
                        && dia_index(&ed.campo) == Some(dst_i)
                    {
                        if ed.kg_asignado_1ra > 0.0 || ed.kg_asignado_2da > 0.0 {
                            prev_k1 = ed.kg_asignado_1ra;
                            prev_h1 = ed.ha_asignada_1ra;
                        } else if !ed.motivo_ajuste.contains("2da pasada") {
                            prev_k1 = ed.valor;
                            prev_h1 = ed.ha_asignada;
                        }
                        prev_mot = ed.motivo_ajuste.clone();
                        break;
                    }
                }

                guard.state.ediciones_manuales.retain(|ed| {
                    let em = normalizar_modulo_acp(&ed.modulo, &ed.turno, &ed.campana);
                    let et = turno_base_str(&ed.turno);
                    let ev = limpiar_variedad(&ed.variedad);
                    !(ed.campana == req.filters.campana
                        && ed.semana == req.filters.semana
                        && em == m_norm
                        && et == t_norm
                        && ev == v_norm
                        && dia_index(&ed.campo) == Some(dst_i))
                });

                let mot_2 = format!(
                    "2da pasada Rocío (Rend {}: {:.0} kg/ha • {:.0}% sin floración)",
                    src_lbl, rend_src, pct
                );
                let mot_final = if prev_k1 > 0.0 && !prev_mot.is_empty() && !prev_mot.contains("2da pasada") {
                    format!("{} + {}", prev_mot, mot_2)
                } else {
                    mot_2
                };

                guard.state.ediciones_manuales.push(EdicionManual {
                    campana: req.filters.campana.clone(),
                    semana: req.filters.semana,
                    sector: row.sector.clone(),
                    modulo: m_norm.clone(),
                    turno: t_norm.clone(),
                    variedad: v_norm.clone(),
                    campo: dias_nom[dst_i].to_string(),
                    valor: ((prev_k1 + kg_2da) * 100.0).round() / 100.0,
                    fecha_edicion: now_str.clone(),
                    tipo_edicion: "automatico".to_string(),
                    ha_asignada: ((prev_h1 + ha_2da) * 100.0).round() / 100.0,
                    ha_asignada_1ra: prev_h1,
                    kg_asignado_1ra: prev_k1,
                    ha_asignada_2da: ha_2da,
                    kg_asignado_2da: kg_2da,
                    motivo_ajuste: mot_final,
                });

                turnos_set.insert(row.key.clone());
                celdas_escritas += 1;
                tot_kg += kg_2da;
            }
        }

        let sp = guard.state_path.clone();
        save_state_disk(&sp, &guard.state).map_err(|e| e.to_string())?;
        let msg = if celdas_escritas > 0 {
            format!(
                "2ª Pasada aplicada: {} turnos, {} celdas ({:.1} kg)",
                turnos_set.len(),
                celdas_escritas,
                tot_kg
            )
        } else {
            "No hay turnos Rocío elegibles con Lunes/Martes en el rango seleccionado.".to_string()
        };
        Ok(AutoAjusteResult {
            turnos_ajustados: turnos_set.len(),
            celdas_escritas,
            total_kg_proyectado_dias: (tot_kg * 10.0).round() / 10.0,
            mensaje: msg,
        })
    }

    pub fn edit_kgha_turno(&self, req: &EditKgHaRequest) -> Result<String, String> {
        let mut guard = self.inner.lock().map_err(|e| e.to_string())?;
        let m_norm = normalizar_modulo_acp(&req.modulo, &req.turno, &req.campana);
        let t_norm = turno_base_str(&req.turno);
        let v_norm = limpiar_variedad(&req.variedad);
        let d_ini = dia_index(&req.dia_desde).unwrap_or(1);
        let d_fin = dia_index(&req.dia_hasta).unwrap_or(5).max(d_ini);

        let mut f = FilterState {
            campana: req.campana.clone(),
            semana: req.semana,
            modulo: vec![m_norm.clone()],
            turno: vec![t_norm.clone()],
            variedad: vec![v_norm.clone()],
            modo_vista: "ajustado".to_string(),
            dia_desde: req.dia_desde.clone(),
            dia_hasta: req.dia_hasta.clone(),
            ..Default::default()
        };
        let det = ajuste::build_detalle_view(&guard.bundle, &guard.state, &f);
        let row = det
            .rows
            .first()
            .ok_or_else(|| "Turno no encontrado".to_string())?;

        let ha_target = if req.pasada == 2 {
            if row.ha_aj_2da > 0.0 { row.ha_aj_2da } else { row.area_ha }
        } else {
            if row.ha_aj_1ra > 0.0 { row.ha_aj_1ra } else { (row.area_ha - row.ha_real_1ra).max(row.area_ha) }
        };
        let kg_total_nuevo = ((req.kgha_nuevo.max(0.0) * ha_target) * 100.0).round() / 100.0;

        // Buscar días ya ajustados dentro del rango para repartir proporcionalmente
        let mut dias_peso: Vec<(usize, f64)> = Vec::new();
        for ed in &guard.state.ediciones_manuales {
            if ed.campana == req.campana && ed.semana == req.semana {
                let em = normalizar_modulo_acp(&ed.modulo, &ed.turno, &ed.campana);
                let et = turno_base_str(&ed.turno);
                let ev = limpiar_variedad(&ed.variedad);
                if em == m_norm && et == t_norm && ev == v_norm {
                    if let Some(di) = dia_index(&ed.campo) {
                        if di >= d_ini && di <= d_fin && ed.valor > 0.0 {
                            dias_peso.push((di, ed.valor));
                        }
                    }
                }
            }
        }
        if dias_peso.is_empty() {
            dias_peso.push((d_ini, 1.0));
        }
        let sum_p: f64 = dias_peso.iter().map(|x| x.1).sum();

        let dias_set: HashSet<usize> = dias_peso.iter().map(|x| x.0).collect();
        guard.state.ediciones_manuales.retain(|ed| {
            let em = normalizar_modulo_acp(&ed.modulo, &ed.turno, &ed.campana);
            let et = turno_base_str(&ed.turno);
            let ev = limpiar_variedad(&ed.variedad);
            let di = dia_index(&ed.campo);
            !(ed.campana == req.campana
                && ed.semana == req.semana
                && em == m_norm
                && et == t_norm
                && ev == v_norm
                && di.map(|d| dias_set.contains(&d)).unwrap_or(false))
        });

        let now_str = Local::now().format("%Y-%m-%d %H:%M:%S").to_string();
        let mot = format!("Ajuste manual Kg/Ha ({}ª Pas: {:.1} kg/ha)", req.pasada, req.kgha_nuevo);
        for (di, w) in dias_peso {
            let prop = if sum_p > 0.0 { w / sum_p } else { 1.0 };
            let kg_d = ((kg_total_nuevo * prop) * 100.0).round() / 100.0;
            let ha_d = ((ha_target * prop) * 100.0).round() / 100.0;
            guard.state.ediciones_manuales.push(EdicionManual {
                campana: req.campana.clone(),
                semana: req.semana,
                sector: req.sector.clone(),
                modulo: m_norm.clone(),
                turno: t_norm.clone(),
                variedad: v_norm.clone(),
                campo: crate::norm::DIAS_SEMANA[di].to_string(),
                valor: kg_d,
                fecha_edicion: now_str.clone(),
                tipo_edicion: "manual".to_string(),
                ha_asignada: ha_d,
                ha_asignada_1ra: if req.pasada == 1 { ha_d } else { 0.0 },
                kg_asignado_1ra: if req.pasada == 1 { kg_d } else { 0.0 },
                ha_asignada_2da: if req.pasada == 2 { ha_d } else { 0.0 },
                kg_asignado_2da: if req.pasada == 2 { kg_d } else { 0.0 },
                motivo_ajuste: mot.clone(),
            });
        }
        let _ = &mut f;
        let sp = guard.state_path.clone();
        save_state_disk(&sp, &guard.state).map_err(|e| e.to_string())?;
        Ok(format!("Kg/Ha actualizado ({:.1} kg/ha -> {:.0} kg)", req.kgha_nuevo, kg_total_nuevo))
    }

    pub fn calibrar_maduracion(&self, campana: &str) -> Result<String, String> {
        let mut guard = self.inner.lock().map_err(|e| e.to_string())?;
        let inner = &mut *guard;
        let (n, avg_r) = ajuste::calibrar_maduracion_auto(&inner.bundle, &mut inner.state, campana);
        save_state_disk(&inner.state_path, &inner.state).map_err(|e| e.to_string())?;
        Ok(format!("Calibrados {} turnos automáticamente (r promedio = {:.3})", n, avg_r))
    }

    pub fn limpiar_maduracion_turnos(&self) -> Result<String, String> {
        let mut guard = self.inner.lock().map_err(|e| e.to_string())?;
        let n = guard.state.maduracion_turno.len();
        guard.state.maduracion_turno.clear();
        let sp = guard.state_path.clone();
        save_state_disk(&sp, &guard.state).map_err(|e| e.to_string())?;
        Ok(format!("Se limpiaron {} calibraciones por turno", n))
    }

    pub fn actualizar_frecuencias_hist(&self, campana: &str, semana: i32) -> Result<String, String> {
        let mut guard = self.inner.lock().map_err(|e| e.to_string())?;
        let inner = &mut *guard;
        let n = ajuste::actualizar_frecuencias_historico(&inner.bundle, &mut inner.state, campana, semana);
        save_state_disk(&inner.state_path, &inner.state).map_err(|e| e.to_string())?;
        Ok(format!("Actualizadas {} combinaciones Módulo×Variedad desde el histórico S-2/S-1", n))
    }

    fn filtered_mtv_keys(
        bundle: &BundleRoot,
        state: &UserState,
        filters: &FilterState,
    ) -> HashSet<(String, String, String)> {
        let mut f_scope = filters.clone();
        f_scope.agrupar_por.clear();
        let det = ajuste::build_detalle_view(bundle, state, &f_scope);
        det.rows
            .into_iter()
            .map(|r| {
                (
                    normalizar_modulo_acp(&r.modulo, &r.turno, &filters.campana),
                    turno_base_str(&r.turno),
                    limpiar_variedad(&r.variedad),
                )
            })
            .collect()
    }

    pub fn clear_ediciones_semana(&self, filters: &FilterState) -> Result<String, String> {
        let mut guard = self.inner.lock().map_err(|e| e.to_string())?;
        let keys = Self::filtered_mtv_keys(&guard.bundle, &guard.state, filters);
        let campana = &filters.campana;
        let semana = filters.semana;
        let before = guard.state.ediciones_manuales.len();
        guard.state.ediciones_manuales.retain(|ed| {
            if ed.campana != *campana || ed.semana != semana {
                return true;
            }
            let k = (
                normalizar_modulo_acp(&ed.modulo, &ed.turno, &ed.campana),
                turno_base_str(&ed.turno),
                limpiar_variedad(&ed.variedad),
            );
            !keys.contains(&k)
        });
        guard.state.ajuste_valvulas.retain(|av| {
            if av.campana != *campana || av.semana != semana {
                return true;
            }
            let k = (
                normalizar_modulo_acp(&av.modulo, &av.turno, &av.campana),
                turno_base_str(&av.turno),
                limpiar_variedad(&av.variedad),
            );
            !keys.contains(&k)
        });
        let removed = before - guard.state.ediciones_manuales.len();
        let sp = guard.state_path.clone();
        save_state_disk(&sp, &guard.state).map_err(|e| e.to_string())?;
        Ok(format!("Se limpiaron {} ediciones filtradas de S{}", removed, semana))
    }

    pub fn clear_tipo_semana(&self, filters: &FilterState, tipo: &str) -> Result<String, String> {
        let mut guard = self.inner.lock().map_err(|e| e.to_string())?;
        let keys = Self::filtered_mtv_keys(&guard.bundle, &guard.state, filters);
        let campana = &filters.campana;
        let semana = filters.semana;
        let d_ini = dia_index(&filters.dia_desde).unwrap_or(0);
        let d_fin = dia_index(&filters.dia_hasta).unwrap_or(5).max(d_ini);
        let es_auto = tipo.eq_ignore_ascii_case("auto") || tipo.eq_ignore_ascii_case("automatico");
        let before = guard.state.ediciones_manuales.len();
        guard.state.ediciones_manuales.retain(|ed| {
            if ed.campana != *campana || ed.semana != semana {
                return true;
            }
            if let Some(di) = dia_index(&ed.campo) {
                if di < d_ini || di > d_fin {
                    return true;
                }
            }
            let k = (
                normalizar_modulo_acp(&ed.modulo, &ed.turno, &ed.campana),
                turno_base_str(&ed.turno),
                limpiar_variedad(&ed.variedad),
            );
            if !keys.contains(&k) {
                return true;
            }
            if es_auto {
                !(ed.tipo_edicion.eq_ignore_ascii_case("auto")
                    || ed.tipo_edicion.eq_ignore_ascii_case("automatico"))
            } else {
                !ed.tipo_edicion.eq_ignore_ascii_case(tipo)
            }
        });
        if es_auto {
            guard.state.ajuste_valvulas.retain(|av| {
                if av.campana != *campana || av.semana != semana {
                    return true;
                }
                if let Some(di) = dia_index(&av.dia_asignado) {
                    if di < d_ini || di > d_fin {
                        return true;
                    }
                }
                let k = (
                    normalizar_modulo_acp(&av.modulo, &av.turno, &av.campana),
                    turno_base_str(&av.turno),
                    limpiar_variedad(&av.variedad),
                );
                !keys.contains(&k)
            });
        }
        let removed = before - guard.state.ediciones_manuales.len();
        let sp = guard.state_path.clone();
        save_state_disk(&sp, &guard.state).map_err(|e| e.to_string())?;
        Ok(format!(
            "Se eliminaron {} ajustes ({}) en {}–{} de los filtros actuales (S{})",
            removed, tipo, filters.dia_desde, filters.dia_hasta, semana
        ))
    }

    pub fn clear_dia_semana(&self, filters: &FilterState, dia: &str) -> Result<String, String> {
        let target_idx = dia_index(dia).ok_or_else(|| format!("Día inválido: {}", dia))?;
        let mut guard = self.inner.lock().map_err(|e| e.to_string())?;
        let keys = Self::filtered_mtv_keys(&guard.bundle, &guard.state, filters);
        let campana = &filters.campana;
        let semana = filters.semana;
        let before = guard.state.ediciones_manuales.len();
        guard.state.ediciones_manuales.retain(|ed| {
            if ed.campana != *campana || ed.semana != semana || dia_index(&ed.campo) != Some(target_idx) {
                return true;
            }
            let k = (
                normalizar_modulo_acp(&ed.modulo, &ed.turno, &ed.campana),
                turno_base_str(&ed.turno),
                limpiar_variedad(&ed.variedad),
            );
            !keys.contains(&k)
        });
        guard.state.ajuste_valvulas.retain(|av| {
            if av.campana != *campana || av.semana != semana || dia_index(&av.dia_asignado) != Some(target_idx) {
                return true;
            }
            let k = (
                normalizar_modulo_acp(&av.modulo, &av.turno, &av.campana),
                turno_base_str(&av.turno),
                limpiar_variedad(&av.variedad),
            );
            !keys.contains(&k)
        });
        let removed = before - guard.state.ediciones_manuales.len();
        let sp = guard.state_path.clone();
        save_state_disk(&sp, &guard.state).map_err(|e| e.to_string())?;
        Ok(format!(
            "Se eliminaron {} ajustes de {} en los filtros actuales (S{})",
            removed, dia, semana
        ))
    }

    pub fn run_auto_ajuste(&self, req: &AutoAjusteRequest) -> Result<AutoAjusteResult, String> {
        let mut guard = self.inner.lock().map_err(|e| e.to_string())?;
        let inner = &mut *guard;
        let res = ajuste::run_auto_ajuste(&inner.bundle, &mut inner.state, req);
        save_state_disk(&inner.state_path, &inner.state).map_err(|e| e.to_string())?;
        Ok(res)
    }

    pub fn update_parametros(&self, p: &ParametrosDto) -> Result<String, String> {
        let mut guard = self.inner.lock().map_err(|e| e.to_string())?;
        guard.state.modo_frecuencia = p.modo_frecuencia.clone();
        guard.state.sensibilidad_floral = p.sensibilidad_floral.clamp(0.0, 200.0);
        guard.state.umbral_avance = p.umbral_avance.clamp(5.0, 90.0);
        guard.state.elasticidad_frec = p.elasticidad_frec.clamp(0.0, 150.0);
        guard.state.omitir_techo_destrabe = p.omitir_techo_destrabe;
        if !p.frecuencias_mv.is_empty() {
            guard.state.frecuencias_mv = p.frecuencias_mv.clone();
        }
        if !p.maduracion_mv.is_empty() {
            guard.state.maduracion_mv = p.maduracion_mv.clone();
        }
        if !p.porcentajes_rocio.is_empty() {
            guard.state.porcentajes_rocio = p.porcentajes_rocio.clone();
        }
        let sp = guard.state_path.clone();
        save_state_disk(&sp, &guard.state).map_err(|e| e.to_string())?;
        Ok("Parámetros guardados".to_string())
    }

    pub fn save_escenario(
        &self,
        nombre: String,
        descripcion: String,
        filters: &FilterState,
        dia_desde: String,
        dia_hasta: String,
    ) -> Result<EscenarioMetaDto, String> {
        let mut guard = self.inner.lock().map_err(|e| e.to_string())?;
        let det = ajuste::build_detalle_view(&guard.bundle, &guard.state, filters);
        let now_str = Local::now().format("%Y-%m-%d %H:%M:%S").to_string();
        let id = format!("ESC_{}", Local::now().format("%Y%m%d_%H%M%S"));

        let ediciones_sem: Vec<EdicionManual> = guard
            .state
            .ediciones_manuales
            .iter()
            .filter(|e| e.campana == filters.campana && e.semana == filters.semana)
            .cloned()
            .collect();

        let tot_aj_celdas: f64 = ediciones_sem.iter().map(|e| e.valor).sum();
        let valvulas_sem = guard
            .state
            .ajuste_valvulas
            .iter()
            .filter(|v| v.campana == filters.campana && v.semana == filters.semana)
            .cloned()
            .collect();
        let esc = Escenario {
            id_escenario: id.clone(),
            nombre: nombre.clone(),
            descripcion: descripcion.clone(),
            campana: filters.campana.clone(),
            semana: filters.semana,
            dia_desde: dia_desde.clone(),
            dia_hasta: dia_hasta.clone(),
            total_kg_ajustados: (tot_aj_celdas * 10.0).round() / 10.0,
            total_kg_real_prev: det.kpis.real_sap_total_kg,
            cosecha_ajustada_tot: det.kpis.ajustado_total_kg,
            num_turnos: det.kpis.num_turnos as i32,
            fecha_creacion: now_str.clone(),
            fecha_modificacion: now_str.clone(),
            ediciones: ediciones_sem,
            valvulas: valvulas_sem,
        };

        let meta = EscenarioMetaDto {
            id_escenario: esc.id_escenario.clone(),
            nombre: esc.nombre.clone(),
            descripcion: esc.descripcion.clone(),
            campana: esc.campana.clone(),
            semana: esc.semana,
            dia_desde: esc.dia_desde.clone(),
            dia_hasta: esc.dia_hasta.clone(),
            total_kg_ajustados: esc.total_kg_ajustados,
            total_kg_real_prev: esc.total_kg_real_prev,
            cosecha_ajustada_tot: esc.cosecha_ajustada_tot,
            num_turnos: esc.num_turnos,
            fecha_creacion: esc.fecha_creacion.clone(),
            fecha_modificacion: esc.fecha_modificacion.clone(),
        };

        guard.state.escenarios.insert(0, esc);
        let sp = guard.state_path.clone();
        save_state_disk(&sp, &guard.state).map_err(|e| e.to_string())?;
        Ok(meta)
    }

    pub fn load_escenario(&self, id_escenario: &str) -> Result<String, String> {
        let mut guard = self.inner.lock().map_err(|e| e.to_string())?;
        let esc = guard
            .state
            .escenarios
            .iter()
            .find(|e| e.id_escenario == id_escenario)
            .cloned()
            .ok_or_else(|| format!("Escenario no encontrado: {}", id_escenario))?;

        guard
            .state
            .ediciones_manuales
            .retain(|ed| !(ed.campana == esc.campana && ed.semana == esc.semana));
        guard.state.ediciones_manuales.extend(esc.ediciones.clone());
        if !esc.valvulas.is_empty() {
            guard
                .state
                .ajuste_valvulas
                .retain(|av| !(av.campana == esc.campana && av.semana == esc.semana));
            guard.state.ajuste_valvulas.extend(esc.valvulas.clone());
        }

        let sp = guard.state_path.clone();
        save_state_disk(&sp, &guard.state).map_err(|e| e.to_string())?;
        Ok(format!(
            "Escenario '{}' cargado ({} ediciones en S{})",
            esc.nombre,
            esc.ediciones.len(),
            esc.semana
        ))
    }

    pub fn delete_escenario(&self, id_escenario: &str) -> Result<String, String> {
        let mut guard = self.inner.lock().map_err(|e| e.to_string())?;
        guard
            .state
            .escenarios
            .retain(|e| e.id_escenario != id_escenario);
        let sp = guard.state_path.clone();
        save_state_disk(&sp, &guard.state).map_err(|e| e.to_string())?;
        Ok("Escenario eliminado".to_string())
    }

    pub fn get_resumen(&self, filters: &FilterState) -> Result<ResumenViewResponse, String> {
        let guard = self.inner.lock().map_err(|e| e.to_string())?;
        Ok(ajuste::build_resumen_view(&guard.bundle, &guard.state, filters))
    }

    pub fn get_comparativo(&self, filters: &FilterState) -> Result<ComparativoViewResponse, String> {
        let guard = self.inner.lock().map_err(|e| e.to_string())?;
        Ok(ajuste::build_comparativo_view(&guard.bundle, &guard.state, filters))
    }

    pub fn get_fenologia(&self, filters: &FilterState) -> Result<FenologiaViewResponse, String> {
        let guard = self.inner.lock().map_err(|e| e.to_string())?;
        Ok(fenologia::build_fenologia_view(&guard.bundle, &guard.state, filters))
    }

    pub fn get_rutas(&self, filters: &FilterState) -> Result<RutaViewResponse, String> {
        let guard = self.inner.lock().map_err(|e| e.to_string())?;
        Ok(rutas_concil::build_rutas_and_conciliacion(&guard.bundle, &guard.state, filters).0)
    }

    pub fn get_conciliacion(&self, filters: &FilterState) -> Result<ConciliacionViewResponse, String> {
        let guard = self.inner.lock().map_err(|e| e.to_string())?;
        Ok(rutas_concil::build_rutas_and_conciliacion(&guard.bundle, &guard.state, filters).1)
    }

    pub fn get_destrabe(&self, filters: &FilterState) -> Result<DestrabeViewResponse, String> {
        let guard = self.inner.lock().map_err(|e| e.to_string())?;
        Ok(destrabe::build_destrabe_view(&guard.bundle, filters))
    }
}
