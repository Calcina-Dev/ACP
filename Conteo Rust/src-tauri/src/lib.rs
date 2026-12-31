pub mod auth;
pub mod config;
pub mod data_store;
pub mod engines;
pub mod io;
pub mod models;
pub mod norm;
pub mod storage;
pub mod updater;

use base64::Engine as _;
use serde::Serialize;
use serde_json::Value;
use std::collections::{BTreeSet, HashSet};
use std::fs;
use std::path::PathBuf;
use tauri::State;

use crate::auth::{
    clear_saved_session, login_microsoft_interactive, try_refresh_session, AuthStatusPayload,
};
use crate::config::{parse_source_input, save_app_config, AppConfig, ParsedSourceInfo};
use crate::data_store::{load_json_gz, AppState, SharedState};
use crate::storage::{validate_config_connections, ConnectionValidationReport};
use crate::engines::auditoria_f2::{
    calcular_auditoria_f2_con_baseline, calcular_modal_tendencia, AuditoriaF2Payload,
    ModalTendenciaPayload,
};
use crate::engines::comparar_prod::{comparar_test_vs_prod, CompararProdPayload};
use crate::engines::edicion::{
    agregar_fila_bd, consolidar_lote, editar_fila_bd, eliminar_filas_bd, restaurar_borrado_bd,
    validar_como_correcto_bd, volcar_cambios_bd_a_excel, ConsolidacionResponse, NewConteoRow,
    RowPatch,
};
use crate::engines::evaluadores::{calcular_evaluadores, EvaluadoresPayload};
use crate::engines::mapa::{calcular_mapa_payload, MapaPayload};
use crate::engines::validacion_f1::{calcular_validacion_f1_con_exec_global, ValidacionF1Payload};
use crate::io::sync::sincronizar_programaciones;
use crate::io::xlsx_reader::leer_y_mapear_excel_conteo;
use crate::io::xlsx_writer::{exportar_tabla_csv, exportar_tabla_xlsx};
use crate::models::{
    BootPayload, ConteoBdRow, FilterOptionsPayload, KpiCard, LoteInfo, MasterFilters,
    ProgramacionRow,
};
use crate::norm::{formatear_tamano_archivo, generar_clave_conteo_bd};

#[derive(Debug, Clone, Serialize)]
pub struct DatosTabPayload {
    pub kpis: Vec<KpiCard>,
    pub total_rows: usize,
    pub page: usize,
    pub page_size: usize,
    pub rows: Vec<ConteoBdRow>,
}

#[derive(Debug, Clone, Serialize)]
pub struct ProgramacionTabPayload {
    pub kpis: Vec<KpiCard>,
    pub total_rows: usize,
    pub page: usize,
    pub page_size: usize,
    pub rows: Vec<ProgramacionRow>,
}

#[derive(Debug, Clone, Serialize)]
pub struct SyncResponse {
    pub ok: bool,
    pub total_prog: usize,
    pub mensaje: String,
    pub boot: BootPayload,
}

#[tauri::command]
fn get_app_config(state: State<SharedState>) -> Result<AppConfig, String> {
    let st = state.read().map_err(|e| e.to_string())?;
    Ok(st.config.clone())
}

#[tauri::command]
fn parse_source_url(input: String) -> ParsedSourceInfo {
    parse_source_input(&input)
}

#[tauri::command]
fn pick_local_file(title: Option<String>) -> Option<String> {
    let mut dlg = rfd::FileDialog::new().add_filter("Excel (*.xlsx, *.xls)", &["xlsx", "xls"]);
    if let Some(t) = title {
        dlg = dlg.set_title(&t);
    }
    dlg.pick_file().map(|p| p.to_string_lossy().to_string())
}

#[derive(Debug, Clone, Serialize)]
pub struct ConteoFolderScan {
    pub folder_exists: bool,
    pub excel_prod: Option<String>,
    pub excel_test: Option<String>,
    pub xlsx_count: usize,
}

#[tauri::command]
fn inspect_conteo_folder(folder_path: String) -> ConteoFolderScan {
    let p = PathBuf::from(folder_path.trim());
    if !p.is_dir() {
        return ConteoFolderScan {
            folder_exists: false,
            excel_prod: None,
            excel_test: None,
            xlsx_count: 0,
        };
    }
    let mut excel_prod = None;
    let mut excel_test = None;
    let mut xlsx_count = 0usize;
    if let Ok(rd) = fs::read_dir(&p) {
        for entry in rd.flatten() {
            let ep = entry.path();
            if !ep.is_file() {
                continue;
            }
            let fname = ep.file_name().and_then(|s| s.to_str()).unwrap_or("");
            let low = fname.to_lowercase();
            if !low.ends_with(".xlsx") || fname.starts_with("~$") {
                continue;
            }
            xlsx_count += 1;
            if low.contains("conteo") && low.contains("test") {
                excel_test = Some(ep.to_string_lossy().to_string());
            } else if low.contains("conteo") && !low.contains("test") {
                excel_prod = Some(ep.to_string_lossy().to_string());
            }
        }
    }
    ConteoFolderScan {
        folder_exists: true,
        excel_prod,
        excel_test,
        xlsx_count,
    }
}

#[tauri::command]
fn pick_local_folder(title: Option<String>) -> Option<String> {
    let mut dlg = rfd::FileDialog::new();
    if let Some(t) = title {
        dlg = dlg.set_title(&t);
    }
    dlg.pick_folder().map(|p| p.to_string_lossy().to_string())
}

#[tauri::command]
async fn validate_connections(
    state: State<'_, SharedState>,
    cfg: AppConfig,
    es_prod: bool,
) -> Result<ConnectionValidationReport, String> {
    let mut c = cfg;
    c.normalize_all();
    let tok = {
        let st = state.read().map_err(|e| e.to_string())?;
        st.ms_access_token()
    };
    tauri::async_runtime::spawn_blocking(move || {
        validate_config_connections(&c, es_prod, tok.as_deref())
    })
    .await
    .map_err(|e| e.to_string())
}

#[tauri::command]
fn save_app_config_cmd(
    state: State<SharedState>,
    mut cfg: AppConfig,
    marcar_configurado: Option<bool>,
) -> Result<BootPayload, String> {
    cfg.normalize_all();
    if marcar_configurado.unwrap_or(true) {
        cfg.is_configured = true;
    }
    save_app_config(&cfg).map_err(|e| e.to_string())?;

    let mut st = state.write().map_err(|e| e.to_string())?;
    let nuevo_es_prod = matches!(
        cfg.entorno_default.trim().to_lowercase().as_str(),
        "produccion" | "prod"
    );
    let nuevo_dir = if !cfg.local_data_dir.trim().is_empty() {
        let p = PathBuf::from(cfg.local_data_dir.trim());
        let _ = std::fs::create_dir_all(&p);
        if p.is_dir() { p } else { st.data_dir.clone() }
    } else {
        st.data_dir.clone()
    };
    let must_reload = nuevo_es_prod != st.es_prod || nuevo_dir != st.data_dir;
    st.config = cfg;
    st.es_prod = nuevo_es_prod;
    st.data_dir = nuevo_dir;
    if must_reload {
        st.reload_from_disk();
    }
    Ok(st.boot_payload())
}

#[tauri::command]
async fn get_auth_status(state: State<'_, SharedState>) -> Result<AuthStatusPayload, String> {
    let (auth_cfg, saved_opt) = {
        let st = state.read().map_err(|e| e.to_string())?;
        (st.config.microsoft_auth.clone(), st.ms_session.clone())
    };
    if !auth_cfg.enabled {
        return Ok(AuthStatusPayload {
            auth_enabled: false,
            authenticated: true,
            user_name: "Acceso Local".to_string(),
            user_email: String::new(),
            expires_in_secs: 0,
            allowed_domain: auth_cfg.allowed_domain,
        });
    }
    if let Some(sess) = saved_opt {
        if sess.is_valid() {
            return Ok(sess.to_status(&auth_cfg));
        }
        // Intentar refresh silencioso fuera del RwLock
        let cfg_clone = auth_cfg.clone();
        let sess_clone = sess.clone();
        let refreshed = tauri::async_runtime::spawn_blocking(move || {
            try_refresh_session(&cfg_clone, &sess_clone)
        })
        .await
        .map_err(|e| e.to_string())?;
        if let Ok(new_sess) = refreshed {
            let status = new_sess.to_status(&auth_cfg);
            let mut st = state.write().map_err(|e| e.to_string())?;
            st.ms_session = Some(new_sess);
            return Ok(status);
        }
    }
    Ok(AuthStatusPayload {
        auth_enabled: true,
        authenticated: false,
        user_name: String::new(),
        user_email: String::new(),
        expires_in_secs: 0,
        allowed_domain: auth_cfg.allowed_domain,
    })
}

#[tauri::command]
async fn ms_login_interactive_cmd(
    state: State<'_, SharedState>,
) -> Result<AuthStatusPayload, String> {
    let auth_cfg = {
        let st = state.read().map_err(|e| e.to_string())?;
        st.config.microsoft_auth.clone()
    };
    let cfg_clone = auth_cfg.clone();
    let sess = tauri::async_runtime::spawn_blocking(move || login_microsoft_interactive(&cfg_clone))
        .await
        .map_err(|e| e.to_string())?
        .map_err(|e| e.to_string())?;
    let status = sess.to_status(&auth_cfg);
    let mut st = state.write().map_err(|e| e.to_string())?;
    st.ms_session = Some(sess);
    Ok(status)
}

#[tauri::command]
fn ms_logout(state: State<SharedState>) -> Result<AuthStatusPayload, String> {
    clear_saved_session();
    let mut st = state.write().map_err(|e| e.to_string())?;
    st.ms_session = None;
    Ok(AuthStatusPayload {
        auth_enabled: st.config.microsoft_auth.enabled,
        authenticated: false,
        user_name: String::new(),
        user_email: String::new(),
        expires_in_secs: 0,
        allowed_domain: st.config.microsoft_auth.allowed_domain.clone(),
    })
}

#[tauri::command]
fn get_boot_info(state: State<SharedState>) -> Result<BootPayload, String> {
    let st = state.read().map_err(|e| e.to_string())?;
    Ok(st.boot_payload())
}

#[tauri::command]
fn get_filter_options(
    state: State<SharedState>,
    semana: Option<i32>,
    modulo: Option<String>,
    turno: Option<i32>,
) -> Result<FilterOptionsPayload, String> {
    let st = state.read().map_err(|e| e.to_string())?;
    Ok(st.filter_options(semana, modulo.as_deref(), turno))
}

#[tauri::command]
fn get_datos_tab(
    state: State<SharedState>,
    filters: MasterFilters,
    page: Option<usize>,
    page_size: Option<usize>,
    search: Option<String>,
) -> Result<DatosTabPayload, String> {
    let st = state.read().map_err(|e| e.to_string())?;
    let mut rows = st.filtrar_bd(&filters);

    if let Some(q) = search.as_deref().map(|s| s.trim().to_lowercase()).filter(|s| !s.is_empty()) {
        rows.retain(|r| {
            r.nombres.as_deref().unwrap_or("").to_lowercase().contains(&q)
                || r.dni.as_deref().unwrap_or("").contains(&q)
                || r.variedad.as_deref().unwrap_or("").to_lowercase().contains(&q)
                || r.modulo_norm().to_lowercase().contains(&q)
                || r.observacion.as_deref().unwrap_or("").to_lowercase().contains(&q)
                || r.fecha.as_deref().unwrap_or("").contains(&q)
        });
    }

    let n_total = rows.len();
    let n_flores = rows.iter().filter(|r| r.es_flores()).count();
    let n_fases = n_total.saturating_sub(n_flores);
    let mut valvs: HashSet<(String, i32, i32)> = HashSet::new();
    let mut evals: HashSet<String> = HashSet::new();
    let mut tot_org = 0.0;
    for r in &rows {
        valvs.insert((r.modulo_norm(), r.turno.unwrap_or(0), r.valvula.unwrap_or(0)));
        if let Some(ref d) = r.dni {
            evals.insert(d.clone());
        }
        tot_org += r.total_organos.unwrap_or(0.0);
    }

    let kpis = vec![
        KpiCard {
            label: "Registros".into(),
            value: n_total.to_string(),
            sub: format!("{} Flores · {} Fases", n_flores, n_fases),
            tone: "neutral".into(),
        },
        KpiCard {
            label: "Válvulas Únicas".into(),
            value: valvs.len().to_string(),
            sub: "Evaluadas en filtro".into(),
            tone: "accent".into(),
        },
        KpiCard {
            label: "Evaluadores".into(),
            value: evals.len().to_string(),
            sub: "DNIs activos".into(),
            tone: "neutral".into(),
        },
        KpiCard {
            label: "Total Órganos".into(),
            value: format!("{:.0}", tot_org),
            sub: "Suma oficial 8 estadios".into(),
            tone: "success".into(),
        },
    ];

    let ps = page_size.unwrap_or(100).clamp(20, 500);
    let pg = page.unwrap_or(1).max(1);
    let start = (pg - 1) * ps;
    let slice = if start < rows.len() {
        rows[start..(start + ps).min(rows.len())].to_vec()
    } else {
        Vec::new()
    };

    Ok(DatosTabPayload {
        kpis,
        total_rows: n_total,
        page: pg,
        page_size: ps,
        rows: slice,
    })
}

#[tauri::command]
fn get_validacion_f1(
    state: State<SharedState>,
    filters: MasterFilters,
) -> Result<ValidacionF1Payload, String> {
    let st = state.read().map_err(|e| e.to_string())?;
    let datos = st.filtrar_bd(&filters);
    let datos_global = if filters.trabajador.is_some() {
        let mut f_no_trab = filters.clone();
        f_no_trab.trabajador = None;
        st.filtrar_bd(&f_no_trab)
    } else {
        datos.clone()
    };
    let prog = st.filtrar_prog(&filters);
    Ok(calcular_validacion_f1_con_exec_global(
        &datos,
        &datos_global,
        &prog,
        &st.prog_bundle.data,
        &filters,
        &st.kmz_valvulas,
        &st.master_dni,
    ))
}

#[tauri::command]
fn get_auditoria_f2(
    state: State<SharedState>,
    filters: MasterFilters,
    labor: String,
) -> Result<AuditoriaF2Payload, String> {
    let st = state.read().map_err(|e| e.to_string())?;
    let datos = st.filtrar_bd(&filters);
    let prog = st.filtrar_prog(&filters);
    let es_flores = labor.to_lowercase().contains("flor");
    let umbral = filters.umbral_mala_eval.unwrap_or(30.0);
    let baseline = st.get_baseline(es_flores);
    let cosech_set = st.cosechables_prog_set();
    Ok(calcular_auditoria_f2_con_baseline(
        &datos,
        &st.bd_hist,
        &prog,
        es_flores,
        umbral,
        &baseline,
        &st.censo_plantas,
        &cosech_set,
    ))
}

#[tauri::command]
fn get_cosechables_prog(
    state: State<SharedState>,
    semana: Option<i32>,
) -> Result<crate::models::CosechableProgPayload, String> {
    use chrono::Datelike;
    use std::collections::{HashMap, HashSet};

    let st = state.read().map_err(|e| e.to_string())?;
    let sem = semana.unwrap_or_else(crate::norm::obtener_semana_en_curso_lima);
    let cosech_set = st.cosechables_prog_set();

    let seleccionados: Vec<crate::models::CosechableProgItem> = st
        .cosechables_prog
        .iter()
        .filter(|it| it.semana == sem)
        .cloned()
        .collect();

    // Detectar qué válvulas tienen datos de Bayas Cosechables > 0 en esta semana por día
    let mut con_datos_dia: HashSet<(String, String, i32, i32, String)> = HashSet::new();
    let mut all_bd_dia: Vec<(String, String, i32, i32, String, String)> = Vec::new();
    for r in st.bd_hist.iter().chain(st.lote_subido.iter()) {
        if r.es_flores() || r.semana_num() != Some(sem) {
            continue;
        }
        let (Some(tur), Some(val)) = (r.turno, r.valvula) else { continue };
        let mod_s = r.modulo_norm();
        let var_raw = r.variedad.as_deref().unwrap_or("").trim().to_uppercase();
        let var_k = crate::norm::normalizar_variedad_clave(&var_raw);
        let dia_n = r
            .dia
            .as_deref()
            .and_then(crate::norm::normalizar_dia_es)
            .or_else(|| {
                r.fecha.as_deref().and_then(|f| {
                    chrono::NaiveDate::parse_from_str(f.trim(), "%Y-%m-%d")
                        .ok()
                        .map(|d| crate::norm::num_a_dia_es(d.weekday().number_from_monday()))
                })
            })
            .unwrap_or("Lunes")
            .to_string();
        if r.bayas_cosechables.unwrap_or(0.0) > 0.0 {
            con_datos_dia.insert((dia_n.clone(), mod_s.clone(), tur, val, var_k.clone()));
            all_bd_dia.push((dia_n, mod_s, tur, val, var_raw, var_k));
        }
    }

    let dias = ["Lunes", "Martes", "Miércoles", "Jueves", "Viernes", "Sábado"];
    let mut candidatos_por_dia: HashMap<String, Vec<crate::models::CosechableCandidato>> = HashMap::new();
    let mut seen_dia: HashMap<String, HashSet<(String, i32, i32, String)>> = HashMap::new();
    for d in dias {
        candidatos_por_dia.insert(d.to_string(), Vec::new());
        seen_dia.insert(d.to_string(), HashSet::new());
    }

    // 1. Válvulas programadas en la semana por día (desde prog_bundle)
    for p in &st.prog_bundle.data {
        if p.semana_num != Some(sem) {
            continue;
        }
        let (Some(tur), Some(val)) = (p.turno, p.valvula) else { continue };
        let Some(dia_n) = p.dia_programado.as_deref().and_then(crate::norm::normalizar_dia_es) else {
            continue;
        };
        let mod_s = crate::norm::normalizar_modulo_acp(p.modulo.as_deref().unwrap_or(""), p.turno);
        let var_raw = p.variedad.as_deref().unwrap_or("").trim().to_uppercase();
        let var_k = crate::norm::normalizar_variedad_clave(&var_raw);
        if seen_dia.entry(dia_n.to_string()).or_default().insert((mod_s.clone(), tur, val, var_k.clone())) {
            let prog_cos = cosech_set.contains(&(sem, dia_n.to_string(), mod_s.clone(), tur, val, var_k.clone()));
            let has_dat = con_datos_dia.contains(&(dia_n.to_string(), mod_s.clone(), tur, val, var_k.clone()));
            candidatos_por_dia.entry(dia_n.to_string()).or_default().push(crate::models::CosechableCandidato {
                modulo: mod_s,
                turno: tur,
                valvula: val,
                variedad: var_raw,
                variedad_clave: var_k,
                programada_cosechable: prog_cos,
                tiene_datos_cosechables: has_dat,
            });
        }
    }

    // 2. Incluir también válvulas ya seleccionadas manualmente o con datos cosechables > 0 ese día
    for it in &seleccionados {
        let dia_n = crate::norm::normalizar_dia_es(&it.dia).unwrap_or("Lunes").to_string();
        let mod_s = crate::norm::normalizar_modulo_acp(&it.modulo, Some(it.turno));
        let var_raw = it.variedad.trim().to_uppercase();
        let var_k = crate::norm::normalizar_variedad_clave(&var_raw);
        if seen_dia.entry(dia_n.clone()).or_default().insert((mod_s.clone(), it.turno, it.valvula, var_k.clone())) {
            let has_dat = con_datos_dia.contains(&(dia_n.clone(), mod_s.clone(), it.turno, it.valvula, var_k.clone()));
            candidatos_por_dia.entry(dia_n).or_default().push(crate::models::CosechableCandidato {
                modulo: mod_s,
                turno: it.turno,
                valvula: it.valvula,
                variedad: var_raw,
                variedad_clave: var_k,
                programada_cosechable: true,
                tiene_datos_cosechables: has_dat,
            });
        }
    }
    for (dia_n, mod_s, tur, val, var_raw, var_k) in all_bd_dia {
        if seen_dia.entry(dia_n.clone()).or_default().insert((mod_s.clone(), tur, val, var_k.clone())) {
            let prog_cos = cosech_set.contains(&(sem, dia_n.clone(), mod_s.clone(), tur, val, var_k.clone()));
            candidatos_por_dia.entry(dia_n).or_default().push(crate::models::CosechableCandidato {
                modulo: mod_s,
                turno: tur,
                valvula: val,
                variedad: var_raw,
                variedad_clave: var_k,
                programada_cosechable: prog_cos,
                tiene_datos_cosechables: true,
            });
        }
    }

    for list in candidatos_por_dia.values_mut() {
        list.sort_by(|a, b| {
            crate::norm::modulo_sort_key(&a.modulo)
                .partial_cmp(&crate::norm::modulo_sort_key(&b.modulo))
                .unwrap_or(std::cmp::Ordering::Equal)
                .then_with(|| a.turno.cmp(&b.turno))
                .then_with(|| a.valvula.cmp(&b.valvula))
                .then_with(|| a.variedad.cmp(&b.variedad))
        });
    }

    // Catálogo completo de válvulas (desde Censo 2026) para agregar cualquier válvula manualmente
    let mut catalogo_valvulas: Vec<crate::models::CosechableCandidato> = st
        .censo_plantas
        .values()
        .map(|c| crate::models::CosechableCandidato {
            modulo: c.modulo.clone(),
            turno: c.turno,
            valvula: c.valvula,
            variedad: c.variedad.clone(),
            variedad_clave: c.variedad_clave.clone(),
            programada_cosechable: false,
            tiene_datos_cosechables: false,
        })
        .collect();
    catalogo_valvulas.sort_by(|a, b| {
        crate::norm::modulo_sort_key(&a.modulo)
            .partial_cmp(&crate::norm::modulo_sort_key(&b.modulo))
            .unwrap_or(std::cmp::Ordering::Equal)
            .then_with(|| a.turno.cmp(&b.turno))
            .then_with(|| a.valvula.cmp(&b.valvula))
            .then_with(|| a.variedad.cmp(&b.variedad))
    });

    Ok(crate::models::CosechableProgPayload {
        semana: sem,
        seleccionados,
        candidatos_por_dia,
        catalogo_valvulas,
    })
}

#[tauri::command]
fn save_cosechables_prog(
    state: State<SharedState>,
    semana: i32,
    items: Vec<crate::models::CosechableProgItem>,
) -> Result<usize, String> {
    let mut st = state.write().map_err(|e| e.to_string())?;
    st.cosechables_prog.retain(|it| it.semana != semana);
    let mut seen: std::collections::HashSet<(String, String, i32, i32, String)> =
        std::collections::HashSet::new();
    let mut added = 0usize;
    for mut it in items {
        it.semana = semana;
        it.dia = crate::norm::normalizar_dia_es(&it.dia)
            .unwrap_or(it.dia.trim())
            .to_string();
        it.modulo = crate::norm::normalizar_modulo_acp(&it.modulo, Some(it.turno));
        it.variedad = it.variedad.trim().to_uppercase();
        let var_k = crate::norm::normalizar_variedad_clave(&it.variedad);
        if seen.insert((it.dia.clone(), it.modulo.clone(), it.turno, it.valvula, var_k)) {
            st.cosechables_prog.push(it);
            added += 1;
        }
    }
    st.persist_cosechables_prog().map_err(|e| e.to_string())?;
    Ok(added)
}

#[tauri::command]
#[allow(clippy::too_many_arguments)]
fn get_modal_tendencia(
    state: State<SharedState>,
    filters: MasterFilters,
    modulo: String,
    turno: i32,
    valvula: i32,
    es_flores: bool,
    row_ids_scope: Option<Vec<usize>>,
    por_turno: Option<bool>,
    variedad: Option<String>,
) -> Result<ModalTendenciaPayload, String> {
    let st = state.read().map_err(|e| e.to_string())?;
    let mut f_modal = filters;
    if row_ids_scope.is_none() {
        f_modal.trabajador = None;
    }
    let datos = st.filtrar_bd(&f_modal);
    Ok(calcular_modal_tendencia(
        &datos,
        &st.bd_hist,
        &modulo,
        turno,
        valvula,
        es_flores,
        row_ids_scope.as_deref(),
        por_turno.unwrap_or(false),
        variedad.as_deref(),
    ))
}

#[tauri::command]
fn get_evaluadores(
    state: State<SharedState>,
    filters: MasterFilters,
) -> Result<EvaluadoresPayload, String> {
    let st = state.read().map_err(|e| e.to_string())?;
    let datos = st.filtrar_bd(&filters);
    let datos_global = if filters.trabajador.is_some() {
        let mut f_no_trab = filters.clone();
        f_no_trab.trabajador = None;
        st.filtrar_bd(&f_no_trab)
    } else {
        datos.clone()
    };
    let prog = st.filtrar_prog(&filters);
    let umbral = filters.umbral_mala_eval.unwrap_or(30.0);

    let f1 = calcular_validacion_f1_con_exec_global(
        &datos,
        &datos_global,
        &prog,
        &st.prog_bundle.data,
        &filters,
        &st.kmz_valvulas,
        &st.master_dni,
    );
    let base_fl = st.get_baseline(true);
    let base_fa = st.get_baseline(false);
    let cosech_set = st.cosechables_prog_set();
    let f2_fl = calcular_auditoria_f2_con_baseline(&datos, &st.bd_hist, &prog, true, umbral, &base_fl, &st.censo_plantas, &cosech_set);
    let f2_fa = calcular_auditoria_f2_con_baseline(&datos, &st.bd_hist, &prog, false, umbral, &base_fa, &st.censo_plantas, &cosech_set);

    let mut dig = f2_fl.digitacion;
    dig.extend(f2_fa.digitacion);
    let mut mala = f2_fl.mala_eval;
    mala.extend(f2_fa.mala_eval);
    let mut dup = f2_fl.duplicidad;
    dup.extend(f2_fa.duplicidad);
    let plantas_tot = f2_fa.plantas_totales;
    let mut conc = f2_fl.concurrencia;
    conc.extend(f2_fa.concurrencia);
    let cosech_no_prog = f2_fa.cosechables_no_prog;

    Ok(calcular_evaluadores(
        &datos,
        &prog,
        &dig,
        &mala,
        &dup,
        &plantas_tot,
        &conc,
        &cosech_no_prog,
        &f1.fuera_fecha,
        &f1.faltante,
        &st.registro_errores,
        &filters,
    ))
}

#[tauri::command]
fn get_programacion_tab(
    state: State<SharedState>,
    filters: MasterFilters,
    page: Option<usize>,
    page_size: Option<usize>,
    search: Option<String>,
) -> Result<ProgramacionTabPayload, String> {
    let st = state.read().map_err(|e| e.to_string())?;
    let mut rows = st.filtrar_prog(&filters);

    if let Some(q) = search.as_deref().map(|s| s.trim().to_lowercase()).filter(|s| !s.is_empty()) {
        rows.retain(|r| {
            r.trabajador.as_deref().unwrap_or("").to_lowercase().contains(&q)
                || r.dni_o_codigo.as_deref().unwrap_or("").contains(&q)
                || r.variedad.as_deref().unwrap_or("").to_lowercase().contains(&q)
                || r.modulo.as_deref().unwrap_or("").to_lowercase().contains(&q)
                || r.labor.as_deref().unwrap_or("").to_lowercase().contains(&q)
                || r.dia_programado.as_deref().unwrap_or("").to_lowercase().contains(&q)
        });
    }

    let n_total = rows.len();
    let evals: HashSet<&str> = rows.iter().filter_map(|r| r.dni_o_codigo.as_deref()).collect();
    let tot_pts: i32 = rows.iter().map(|r| r.puntos_programados.unwrap_or(0)).sum();
    let n_conteo = rows
        .iter()
        .filter(|r| {
            let l = r.labor.as_deref().unwrap_or("").to_lowercase();
            l.contains("conteo de flores") || l.contains("conteo de fases")
        })
        .count();

    let kpis = vec![
        KpiCard {
            label: "Asignaciones".into(),
            value: n_total.to_string(),
            sub: format!("{} de Conteo (Flores/Fases)", n_conteo),
            tone: "neutral".into(),
        },
        KpiCard {
            label: "Puntos Programados".into(),
            value: tot_pts.to_string(),
            sub: "Suma de puntos en vista".into(),
            tone: "accent".into(),
        },
        KpiCard {
            label: "Personal Asignado".into(),
            value: evals.len().to_string(),
            sub: "Evaluadores programados".into(),
            tone: "success".into(),
        },
    ];

    let ps = page_size.unwrap_or(100).clamp(20, 500);
    let pg = page.unwrap_or(1).max(1);
    let start = (pg - 1) * ps;
    let slice = if start < rows.len() {
        rows[start..(start + ps).min(rows.len())].to_vec()
    } else {
        Vec::new()
    };

    Ok(ProgramacionTabPayload {
        kpis,
        total_rows: n_total,
        page: pg,
        page_size: ps,
        rows: slice,
    })
}

#[tauri::command]
fn get_mapa_data(
    state: State<SharedState>,
    filters: MasterFilters,
    mapa_labor: Option<String>,
) -> Result<MapaPayload, String> {
    let st = state.read().map_err(|e| e.to_string())?;
    let datos = st.filtrar_bd(&filters);
    let prog = st.filtrar_prog(&filters);
    Ok(calcular_mapa_payload(
        &datos,
        &prog,
        &st.catalogo_valvulas,
        &filters,
        &st.kmz_valvulas,
        &st.master_dni,
        mapa_labor.as_deref(),
    ))
}

#[tauri::command]
fn get_comparar_prod(
    state: State<SharedState>,
    semana: Option<i32>,
) -> Result<CompararProdPayload, String> {
    let mut st = state.write().map_err(|e| e.to_string())?;
    if st.bd_prod_ref.is_none() {
        let p = st.data_dir.join("conteo_bd_produccion.json.gz");
        let prod: Vec<ConteoBdRow> = load_json_gz(&p).unwrap_or_default();
        st.bd_prod_ref = Some(prod);
    }
    let test_all = st.dataset_activo(false);
    let prod_ref = st.bd_prod_ref.as_deref().unwrap_or(&[]);
    Ok(comparar_test_vs_prod(&test_all, prod_ref, semana))
}

#[tauri::command]
fn upload_reporte_excel(
    state: State<SharedState>,
    nombre_archivo: String,
    base64_bytes: String,
) -> Result<LoteInfo, String> {
    let bytes = base64::engine::general_purpose::STANDARD
        .decode(base64_bytes.trim())
        .map_err(|e| format!("Error decodificando archivo base64: {}", e))?;
    let sz_txt = formatear_tamano_archivo(bytes.len() as u64);

    let ext = PathBuf::from(&nombre_archivo)
        .extension()
        .and_then(|s| s.to_str())
        .unwrap_or("xlsx")
        .to_string();
    let tmp_path = std::env::temp_dir().join(format!(
        "conteo_upload_{}.{}",
        chrono::Utc::now().timestamp_millis(),
        ext
    ));
    fs::write(&tmp_path, &bytes).map_err(|e| e.to_string())?;
    let parsed = leer_y_mapear_excel_conteo(&tmp_path, None).map_err(|e| e.to_string())?;
    let _ = fs::remove_file(&tmp_path);

    let mut st = state.write().map_err(|e| e.to_string())?;
    let mut existing_obs_by_key: std::collections::HashMap<String, Option<String>> =
        std::collections::HashMap::with_capacity(st.bd_hist.len());
    for hr in &st.bd_hist {
        existing_obs_by_key.insert(generar_clave_conteo_bd(hr), hr.observacion.clone());
    }
    // Claves canónicas originales de registros ya editados/reemplazados o eliminados en Papelera:
    // si el reporte del servidor vuelve a traer el envío malo original (en cualquier formato de fecha), se omite automáticamente.
    let claves_ya_corregidas: HashSet<String> = st
        .papelera_borrados
        .iter()
        .flat_map(|b| {
            [
                crate::norm::normalizar_clave_conteo_bd_str(&b.clave_bd),
                generar_clave_conteo_bd(&b.registro),
            ]
        })
        .collect();
    // Puntos que ya fueron editados/corregidos en sitio (misma clave en `bd_hist`, registrados como "Corregido" en `registro_errores`):
    // si el reporte acumulado semanal vuelve a traer la fila cruda sin editar, se omite para no revertir la corrección.
    let puntos_editados_bd: HashSet<(Option<i32>, String, Option<i32>, Option<i32>, String, Option<i32>, bool)> = st
        .registro_errores
        .iter()
        .filter(|re| re.estado_error.to_lowercase().contains("corregido"))
        .map(|re| {
            (
                re.semana_num,
                crate::norm::normalizar_modulo_acp(&re.modulo, re.turno),
                re.turno,
                re.valvula,
                crate::norm::normalizar_variedad_clave(&re.variedad),
                re.punto,
                re.labor.to_lowercase().contains("flor"),
            )
        })
        .collect();

    let mut filtradas: Vec<ConteoBdRow> = Vec::with_capacity(parsed.len());
    let mut n_nuevas = 0usize;
    let mut n_dup = 0usize;
    let mut n_omitidas_edit = 0usize;
    let mut sems = BTreeSet::new();

    for mut r in parsed {
        let k = generar_clave_conteo_bd(&r);
        if claves_ya_corregidas.contains(&k) {
            n_omitidas_edit += 1;
            continue;
        }
        if let Some(old_obs_opt) = existing_obs_by_key.get(&k) {
            let pt_key = (
                r.semana_num(),
                r.modulo_norm(),
                r.turno,
                r.valvula,
                crate::norm::normalizar_variedad_clave(r.variedad.as_deref().unwrap_or("")),
                r.punto,
                r.es_flores(),
            );
            // Si este punto ya fue editado/corregido en bd_hist, omitir la fila cruda del reporte acumulado
            if puntos_editados_bd.contains(&pt_key) {
                n_omitidas_edit += 1;
                continue;
            }
            // Preservar etiquetas "Validado correcto (...)" ya aprobadas en bd_hist para que no reaparezcan errores cerrados
            if let Some(ref old_obs) = old_obs_opt {
                let val_tags: Vec<String> = old_obs
                    .split('|')
                    .map(|p| p.trim())
                    .filter(|p| p.to_lowercase().contains("validado correcto"))
                    .map(|p| p.to_string())
                    .collect();
                if !val_tags.is_empty() {
                    let mut cur = r.observacion.clone().unwrap_or_default();
                    for t in val_tags {
                        if !cur.to_lowercase().contains(&t.to_lowercase()) {
                            cur = if cur.trim().is_empty() {
                                t
                            } else {
                                format!("{} | {}", cur.trim(), t)
                            };
                        }
                    }
                    r.observacion = Some(cur);
                }
            }
            n_dup += 1;
        } else {
            n_nuevas += 1;
        }
        r.row_id = Some(st.next_row_id);
        st.next_row_id += 1;
        r.origen_lote = Some(true);
        if let Some(s) = r.semana_num() {
            sems.insert(s);
        }
        filtradas.push(r);
    }

    let info = LoteInfo {
        nombre_archivo,
        tamano_texto: sz_txt,
        filas_totales: filtradas.len(),
        filas_nuevas: n_nuevas,
        filas_duplicadas: n_dup,
        filas_omitidas_editadas: n_omitidas_edit,
        semanas: sems.into_iter().collect(),
    };
    st.lote_subido = filtradas;
    st.lote_info = Some(info.clone());
    Ok(info)
}

#[tauri::command]
fn limpiar_lote_subido(state: State<SharedState>) -> Result<BootPayload, String> {
    let mut st = state.write().map_err(|e| e.to_string())?;
    st.lote_subido.clear();
    st.lote_info = None;
    Ok(st.boot_payload())
}

#[tauri::command]
async fn sincronizar_onedrive_y_red(
    state: State<'_, SharedState>,
    forzar_descarga: Option<bool>,
) -> Result<SyncResponse, String> {
    let (cfg, es_prod, bundle_prev, ruta_od, tok) = {
        let st = state.read().map_err(|e| e.to_string())?;
        (
            st.config.clone(),
            st.es_prod,
            st.prog_bundle.clone(),
            st.data_dir.join("PROGRAMACIONES_SEMANA_ACTUAL.xlsx"),
            st.ms_access_token(),
        )
    };
    let force = forzar_descarga.unwrap_or(true);
    let (nuevo_bundle, msg, nuevo_bd_opt) = tauri::async_runtime::spawn_blocking(move || {
        let (bundle_res, mut m) = sincronizar_programaciones(
            &cfg,
            es_prod,
            &bundle_prev,
            &ruta_od,
            force,
            tok.as_deref(),
        )?;

        // Sincronizar también la hoja BD desde el Excel Maestro configurado (Local / Google Drive / SharePoint)
        let mut bd_refreshed: Option<Vec<ConteoBdRow>> = None;
        let xl_spec = &cfg.env_sources(es_prod).excel_bd;
        let tmp_bd = std::env::temp_dir().join(format!(
            "conteo_sync_bd_{}.xlsx",
            chrono::Utc::now().timestamp_millis()
        ));
        match crate::storage::fetch_source_to_file(xl_spec, &tmp_bd, tok.as_deref()) {
            Ok((_sz, origen)) => {
                match leer_y_mapear_excel_conteo(&tmp_bd, Some("BD")) {
                    Ok(rows_bd) if !rows_bd.is_empty() => {
                        m.push_str(&format!(" · BD actualizada desde {} ({} filas)", origen, rows_bd.len()));
                        bd_refreshed = Some(rows_bd);
                    }
                    Ok(_) => {}
                    Err(e) => m.push_str(&format!(" · Aviso BD: {}", e)),
                }
                let _ = fs::remove_file(&tmp_bd);
            }
            Err(e) => {
                m.push_str(&format!(" · Aviso Excel BD: {}", e));
            }
        }

        Ok::<_, anyhow::Error>((bundle_res, m, bd_refreshed))
    })
    .await
    .map_err(|e| e.to_string())?
    .map_err(|e| e.to_string())?;

    let mut st = state.write().map_err(|e| e.to_string())?;
    st.prog_bundle = nuevo_bundle;
    let prog_od_path = st.data_dir.join("PROGRAMACIONES_SEMANA_ACTUAL.xlsx");
    let new_dni = crate::io::prog_color_parser::leer_master_dni_desde_xlsx(&prog_od_path);
    if !new_dni.is_empty() {
        st.master_dni = new_dni;
    }
    st.persist_prog().map_err(|e| e.to_string())?;

    if let Some(mut new_bd) = nuevo_bd_opt {
        // Preservar etiquetas "Validado correcto (...)" que existan localmente en bd_hist
        // y que aún no se hayan reflejado en el Excel remoto (evita pérdida al sincronizar).
        let mut local_val_tags: std::collections::HashMap<String, Vec<String>> =
            std::collections::HashMap::new();
        for old_r in &st.bd_hist {
            if let Some(ref obs) = old_r.observacion {
                let tags: Vec<String> = obs
                    .split('|')
                    .map(|p| p.trim())
                    .filter(|p| p.to_lowercase().contains("validado correcto"))
                    .map(|p| p.to_string())
                    .collect();
                if !tags.is_empty() {
                    local_val_tags
                        .entry(generar_clave_conteo_bd(old_r))
                        .or_default()
                        .extend(tags);
                }
            }
        }
        if !local_val_tags.is_empty() {
            for r in &mut new_bd {
                let k = generar_clave_conteo_bd(r);
                if let Some(tags) = local_val_tags.get(&k) {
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

        // Excluir filas que estén en `papelera_borrados` pendientes de sincronizar borrado en Excel
        let del_pend: HashSet<String> = st
            .papelera_borrados
            .iter()
            .filter(|b| !b.sincronizado_excel)
            .flat_map(|b| {
                [
                    crate::norm::normalizar_clave_conteo_bd_str(&b.clave_bd),
                    generar_clave_conteo_bd(&b.registro),
                ]
            })
            .collect();
        if !del_pend.is_empty() {
            new_bd.retain(|r| !del_pend.contains(&generar_clave_conteo_bd(r)));
        }
        let mut nid = 1usize;
        for r in &mut new_bd {
            r.row_id = Some(nid);
            r.origen_lote = Some(false);
            nid += 1;
        }
        st.bd_hist = new_bd;
        st.next_row_id = nid;
        st.invalidate_baselines();
        st.persist_bd().map_err(|e| e.to_string())?;
    }

    Ok(SyncResponse {
        ok: true,
        total_prog: st.prog_bundle.data.len(),
        mensaje: msg,
        boot: st.boot_payload(),
    })
}

#[derive(Debug, Clone, Serialize)]
pub struct RefreshTestInfo {
    pub origen_disponible: bool,
    pub origen_nombre: String,
    pub origen_detalle: String,
    pub destino_excel: String,
    pub destino_cache: String,
    pub fecha_default_corte: String,
    pub fecha_max_corte: String,
    pub etiqueta_dia_anterior: String,
}

#[tauri::command]
fn get_refresh_test_info(state: State<SharedState>) -> Result<RefreshTestInfo, String> {
    let st = state.read().map_err(|e| e.to_string())?;
    let prod_spec = &st.config.prod.excel_bd;
    let test_spec = &st.config.test.excel_bd;

    let (origen_disponible, origen_nombre, origen_detalle) =
        if !prod_spec.local_path.trim().is_empty() && PathBuf::from(prod_spec.local_path.trim()).is_file() {
            let p = PathBuf::from(prod_spec.local_path.trim());
            let fname = p
                .file_name()
                .and_then(|s| s.to_str())
                .unwrap_or("Conteo_de_Fruta_2026.xlsx")
                .to_string();
            let det = if let Ok(md) = fs::metadata(&p) {
                let sz = formatear_tamano_archivo(md.len());
                let mt = md
                    .modified()
                    .ok()
                    .map(|t| {
                        let dt: chrono::DateTime<chrono::Local> = t.into();
                        dt.format("%d/%m/%Y %H:%M").to_string()
                    })
                    .unwrap_or_default();
                format!("Modificado: {} · {}", mt, sz)
            } else {
                "Archivo local accesible".to_string()
            };
            (true, fname, det)
        } else if !prod_spec.remote_url.trim().is_empty() {
            (
                true,
                "Conteo_de_Fruta_2026.xlsx".to_string(),
                format!("Origen remoto ({})", prod_spec.detected_provider),
            )
        } else {
            (
                false,
                "Conteo_de_Fruta_2026.xlsx".to_string(),
                "No detectado localmente ni con URL remota en Configuración".to_string(),
            )
        };

    let destino_excel = PathBuf::from(test_spec.local_path.trim())
        .file_name()
        .and_then(|s| s.to_str())
        .unwrap_or("Conteo_de_Fruta_test.xlsx")
        .to_string();

    let hoy_lima = crate::norm::now_lima().date();
    let mut fechas: Vec<chrono::NaiveDate> = st
        .bd_prod_ref
        .as_deref()
        .unwrap_or(&st.bd_hist)
        .iter()
        .filter_map(|r| r.fecha.as_deref().and_then(crate::norm::extraer_solo_fecha))
        .collect();
    fechas.sort();
    fechas.dedup();

    let (fecha_def, fecha_max, etiqueta_dia_ant) = if let Some(&f_max) = fechas.last() {
        let f_prev = fechas
            .iter()
            .rev()
            .find(|&&d| d < f_max)
            .copied()
            .unwrap_or_else(|| f_max - chrono::Duration::days(1));
        use chrono::Datelike;
        let nom_prev = crate::norm::num_a_dia_es(f_prev.weekday().num_days_from_monday() + 1);
        let nom_max = crate::norm::num_a_dia_es(f_max.weekday().num_days_from_monday() + 1);
        (
            f_prev,
            hoy_lima.max(f_max),
            format!(
                "Hasta el día anterior ({} {} · excluye {} {})",
                nom_prev,
                f_prev.format("%d/%m"),
                nom_max,
                f_max.format("%d/%m")
            ),
        )
    } else {
        (
            hoy_lima - chrono::Duration::days(2),
            hoy_lima,
            "Hasta el día anterior al último registrado".to_string(),
        )
    };

    Ok(RefreshTestInfo {
        origen_disponible,
        origen_nombre,
        origen_detalle,
        destino_excel,
        destino_cache: "conteo_bd_test.json.gz".to_string(),
        fecha_default_corte: fecha_def.format("%Y-%m-%d").to_string(),
        fecha_max_corte: fecha_max.format("%Y-%m-%d").to_string(),
        etiqueta_dia_anterior: etiqueta_dia_ant,
    })
}

#[tauri::command]
async fn actualizar_test_desde_prod(
    state: State<'_, SharedState>,
    modo_corte: Option<String>,
    fecha_corte: Option<String>,
) -> Result<BootPayload, String> {
    let (es_prod, cfg, data_dir, tok) = {
        let st = state.read().map_err(|e| e.to_string())?;
        (
            st.es_prod,
            st.config.clone(),
            st.data_dir.clone(),
            st.ms_access_token(),
        )
    };
    if es_prod {
        return Err("Esta acción solo está disponible en entorno TEST.".to_string());
    }

    // Leer en vivo el Excel Maestro de PRODUCCIÓN (G:, OneDrive Sync, Google Drive URL o SharePoint)
    // con fallback a `conteo_bd_produccion.json.gz` solo si el Excel maestro no está accesible.
    let mut prod_rows: Vec<ConteoBdRow> = tauri::async_runtime::spawn_blocking(move || {
        let prod_xl_spec = &cfg.prod.excel_bd;
        let tmp_prod = std::env::temp_dir().join(format!(
            "conteo_prod_refresh_{}.xlsx",
            chrono::Utc::now().timestamp_millis()
        ));
        if let Ok((_sz, _orig)) =
            crate::storage::fetch_source_to_file(prod_xl_spec, &tmp_prod, tok.as_deref())
        {
            let parsed = leer_y_mapear_excel_conteo(&tmp_prod, Some("BD"));
            let _ = fs::remove_file(&tmp_prod);
            if let Ok(rows) = parsed {
                if !rows.is_empty() {
                    // Actualizar también el espejo local de producción para Comparar Prod
                    let _ = crate::data_store::save_json_gz(
                        &data_dir.join("conteo_bd_produccion.json.gz"),
                        &rows,
                    );
                    return Ok(rows);
                }
            }
        }
        let p_prod = data_dir.join("conteo_bd_produccion.json.gz");
        load_json_gz(&p_prod)
    })
    .await
    .map_err(|e| e.to_string())?
    .map_err(|e| e.to_string())?;

    // 3 modos de corte paridad 1:1 con Conteo R: completo | dia_anterior | fecha_personalizada
    let modo = modo_corte.unwrap_or_else(|| "completo".to_string());
    let limite_fecha: Option<chrono::NaiveDate> = match modo.as_str() {
        "dia_anterior" => {
            let mut fechas: Vec<chrono::NaiveDate> = prod_rows
                .iter()
                .filter_map(|r| r.fecha.as_deref().and_then(crate::norm::extraer_solo_fecha))
                .collect();
            fechas.sort();
            fechas.dedup();
            fechas.last().map(|&f_max| {
                fechas
                    .iter()
                    .rev()
                    .find(|&&d| d < f_max)
                    .copied()
                    .unwrap_or_else(|| f_max - chrono::Duration::days(1))
            })
        }
        "fecha_personalizada" => fecha_corte
            .as_deref()
            .and_then(crate::norm::extraer_solo_fecha),
        _ => None,
    };
    if let Some(lim) = limite_fecha {
        prod_rows.retain(|r| {
            r.fecha
                .as_deref()
                .and_then(crate::norm::extraer_solo_fecha)
                .map(|d| d <= lim)
                .unwrap_or(true)
        });
    }

    let mut nid = 1usize;
    for r in &mut prod_rows {
        r.row_id = Some(nid);
        r.origen_lote = Some(false);
        nid += 1;
    }

    let mut st = state.write().map_err(|e| e.to_string())?;
    st.bd_hist = prod_rows;
    st.next_row_id = nid;
    st.bd_prod_ref = Some(st.bd_hist.clone());
    st.cambios_sin_volcar = 0;
    st.registro_errores.clear();
    st.invalidate_baselines();
    st.persist_bd().map_err(|e| e.to_string())?;
    let _ = st.persist_errores();
    Ok(st.boot_payload())
}

#[tauri::command]
fn validar_como_correcto(
    state: State<SharedState>,
    row_ids: Vec<usize>,
    tipo_validacion: String,
) -> Result<usize, String> {
    let mut st = state.write().map_err(|e| e.to_string())?;
    validar_como_correcto_bd(&mut st, &row_ids, &tipo_validacion).map_err(|e| e.to_string())
}

#[tauri::command]
async fn volcar_cambios_excel(
    state: State<'_, SharedState>,
    filters: MasterFilters,
) -> Result<String, String> {
    // Volcar siempre la SEMANA COMPLETA (todos los días, módulos, turnos y evaluadores)
    // para evitar que un sub-filtro activo (p. ej. Día = Martes) omita validaciones o ediciones de otros días (p. ej. Miércoles).
    let week_filters = MasterFilters {
        semana: filters.semana,
        ..Default::default()
    };
    let (filas, ruta_xl_opt, claves_pendientes) = {
        let st = state.read().map_err(|e| e.to_string())?;
        let filas = st.filtrar_bd(&week_filters);
        let ruta_xl = crate::io::sync::ruta_excel_activo_cfg(&st.config, st.es_prod);
        let claves: HashSet<String> = st
            .papelera_borrados
            .iter()
            .filter(|b| !b.sincronizado_excel)
            .map(|b| b.clave_bd.clone())
            .collect();
        (filas, ruta_xl, claves)
    };

    if filas.is_empty() && claves_pendientes.is_empty() {
        return Err("No hay registros ni borrados pendientes para volcar a Excel.".to_string());
    }

    if let Some(ruta_xl) = ruta_xl_opt {
        let claves_for_io = claves_pendientes.clone();
        let filas_for_io = filas.clone();
        let msg = tauri::async_runtime::spawn_blocking(move || {
            let res = crate::io::xlsx_writer::volcar_lote_a_excel_bd_con_borrados(
                &ruta_xl,
                &filas_for_io,
                true,
                &claves_for_io,
            )
            .map_err(|e| e.to_string())?;
            Ok::<String, String>(format!(
                "Excel {} actualizado (+{} nuevas, ~{} reemplazadas, -{} eliminadas)",
                ruta_xl.file_name().and_then(|s| s.to_str()).unwrap_or(""),
                res.n_agregadas,
                res.n_reemplazadas,
                res.n_eliminadas
            ))
        })
        .await
        .map_err(|e| e.to_string())??;

        let mut st = state.write().map_err(|e| e.to_string())?;
        // Asegurar que cualquier fila volcada desde lote_subido también quede reflejada en bd_hist y disco (.json.gz)
        if !st.lote_subido.is_empty() {
            let mut lote_map: std::collections::HashMap<String, ConteoBdRow> =
                std::collections::HashMap::new();
            for lr in &filas {
                lote_map.insert(generar_clave_conteo_bd(lr), lr.clone());
            }
            let mut seen_hist: HashSet<String> = HashSet::new();
            for hr in &mut st.bd_hist {
                let k = generar_clave_conteo_bd(hr);
                if let Some(updated) = lote_map.get(&k) {
                    let keep_id = hr.row_id;
                    *hr = updated.clone();
                    hr.row_id = keep_id;
                    hr.origen_lote = Some(false);
                }
                seen_hist.insert(k);
            }
            for (k, mut lr) in lote_map {
                if !seen_hist.contains(&k) {
                    lr.row_id = Some(st.next_row_id);
                    st.next_row_id += 1;
                    lr.origen_lote = Some(false);
                    st.bd_hist.push(lr);
                }
            }
            st.invalidate_baselines();
        }
        st.cambios_sin_volcar = 0;
        let _ = st.persist_bd();
        if !claves_pendientes.is_empty() {
            for b in &mut st.papelera_borrados {
                if claves_pendientes.contains(&b.clave_bd) {
                    b.sincronizado_excel = true;
                }
            }
            let _ = st.persist_papelera();
        }
        return Ok(msg);
    }

    let mut st = state.write().map_err(|e| e.to_string())?;
    let res = volcar_cambios_bd_a_excel(&mut st, &filas).map_err(|e| e.to_string())?;
    let _ = st.persist_bd();
    Ok(res)
}

#[tauri::command]
async fn copiar_imagen_portapapeles(png_base64: String) -> Result<(), String> {
    tauri::async_runtime::spawn_blocking(move || {
        let raw_b64 = png_base64
            .strip_prefix("data:image/png;base64,")
            .unwrap_or(&png_base64)
            .trim();
        let bytes = base64::engine::general_purpose::STANDARD
            .decode(raw_b64)
            .map_err(|e| format!("Error decodificando PNG: {}", e))?;

        let tmp_png = std::env::temp_dir().join(format!(
            "acp_clip_{}.png",
            chrono::Utc::now().timestamp_millis()
        ));
        fs::write(&tmp_png, &bytes).map_err(|e| format!("Error escribiendo PNG temporal: {}", e))?;

        #[cfg(target_os = "windows")]
        {
            use std::os::windows::process::CommandExt;
            const CREATE_NO_WINDOW: u32 = 0x08000000;
            let path_esc = tmp_png.to_string_lossy().replace('\'', "''");
            let ps_script = format!(
                "Add-Type -AssemblyName System.Windows.Forms; \
                 Add-Type -AssemblyName System.Drawing; \
                 $img = [System.Drawing.Image]::FromFile('{}'); \
                 [System.Windows.Forms.Clipboard]::SetImage($img); \
                 $img.Dispose()",
                path_esc
            );
            let out = std::process::Command::new("powershell.exe")
                .args(["-NoProfile", "-NonInteractive", "-STA", "-Command", &ps_script])
                .creation_flags(CREATE_NO_WINDOW)
                .output()
                .map_err(|e| format!("Error ejecutando portapapeles Windows: {}", e))?;
            let _ = fs::remove_file(&tmp_png);
            if !out.status.success() {
                let stderr = String::from_utf8_lossy(&out.stderr);
                return Err(format!("No se pudo copiar al portapapeles: {}", stderr.trim()));
            }
            Ok(())
        }
        #[cfg(not(target_os = "windows"))]
        {
            let _ = fs::remove_file(&tmp_png);
            Err("Copiado nativo solo disponible en Windows.".to_string())
        }
    })
    .await
    .map_err(|e| e.to_string())?
}

#[tauri::command]
fn editar_fila(state: State<SharedState>, patch: RowPatch) -> Result<ConteoBdRow, String> {
    let mut st = state.write().map_err(|e| e.to_string())?;
    editar_fila_bd(&mut st, patch).map_err(|e| e.to_string())
}

#[tauri::command]
fn agregar_fila(state: State<SharedState>, nuevo: NewConteoRow) -> Result<ConteoBdRow, String> {
    let mut st = state.write().map_err(|e| e.to_string())?;
    agregar_fila_bd(&mut st, nuevo).map_err(|e| e.to_string())
}

#[tauri::command]
fn eliminar_filas(state: State<SharedState>, row_ids: Vec<usize>) -> Result<usize, String> {
    let mut st = state.write().map_err(|e| e.to_string())?;
    eliminar_filas_bd(&mut st, &row_ids).map_err(|e| e.to_string())
}

#[tauri::command]
fn get_papelera_borrados(
    state: State<SharedState>,
    semana: Option<i32>,
) -> Result<Vec<crate::models::RegistroBorradoRow>, String> {
    let st = state.read().map_err(|e| e.to_string())?;
    let mut out: Vec<crate::models::RegistroBorradoRow> = st
        .papelera_borrados
        .iter()
        .filter(|b| semana.map(|s| b.registro.semana_num() == Some(s)).unwrap_or(true))
        .cloned()
        .collect();
    out.reverse();
    Ok(out)
}

#[tauri::command]
fn restaurar_borrado(
    state: State<SharedState>,
    id_borrado: String,
) -> Result<ConteoBdRow, String> {
    let mut st = state.write().map_err(|e| e.to_string())?;
    restaurar_borrado_bd(&mut st, &id_borrado).map_err(|e| e.to_string())
}

#[tauri::command]
fn consolidar_lote_activo(
    state: State<SharedState>,
    reemplazar_duplicados: bool,
    volcar_excel_g: bool,
) -> Result<ConsolidacionResponse, String> {
    let mut st = state.write().map_err(|e| e.to_string())?;
    consolidar_lote(&mut st, reemplazar_duplicados, volcar_excel_g).map_err(|e| e.to_string())
}

#[tauri::command]
fn exportar_reporte_evaluadores_xlsx(
    state: State<SharedState>,
    filters: MasterFilters,
) -> Result<String, String> {
    let st = state.read().map_err(|e| e.to_string())?;
    let datos = st.filtrar_bd(&filters);
    let datos_global = if filters.trabajador.is_some() {
        let mut f_no_trab = filters.clone();
        f_no_trab.trabajador = None;
        st.filtrar_bd(&f_no_trab)
    } else {
        datos.clone()
    };
    let prog = st.filtrar_prog(&filters);
    let umbral = filters.umbral_mala_eval.unwrap_or(30.0);

    let f1 = calcular_validacion_f1_con_exec_global(
        &datos,
        &datos_global,
        &prog,
        &st.prog_bundle.data,
        &filters,
        &st.kmz_valvulas,
        &st.master_dni,
    );
    let base_fl = st.get_baseline(true);
    let base_fa = st.get_baseline(false);
    let cosech_set = st.cosechables_prog_set();
    let f2_fl = calcular_auditoria_f2_con_baseline(&datos, &st.bd_hist, &prog, true, umbral, &base_fl, &st.censo_plantas, &cosech_set);
    let f2_fa = calcular_auditoria_f2_con_baseline(&datos, &st.bd_hist, &prog, false, umbral, &base_fa, &st.censo_plantas, &cosech_set);

    let mut dig = f2_fl.digitacion;
    dig.extend(f2_fa.digitacion);
    let mut mala = f2_fl.mala_eval;
    mala.extend(f2_fa.mala_eval);
    let mut dup = f2_fl.duplicidad;
    dup.extend(f2_fa.duplicidad);
    let plantas_tot = f2_fa.plantas_totales;
    let mut conc = f2_fl.concurrencia;
    conc.extend(f2_fa.concurrencia);
    let cosech_no_prog = f2_fa.cosechables_no_prog;

    let ev = calcular_evaluadores(
        &datos,
        &prog,
        &dig,
        &mala,
        &dup,
        &plantas_tot,
        &conc,
        &cosech_no_prog,
        &f1.fuera_fecha,
        &f1.faltante,
        &st.registro_errores,
        &filters,
    );

    let sem_lbl = filters
        .semana
        .map(|s| format!("Sem{}", s))
        .unwrap_or_else(|| "Todas".to_string());
    let default_name = format!("Reporte_Evaluadores_Ranking_{}.xlsx", sem_lbl);

    let Some(path) = rfd::FileDialog::new()
        .set_title("Guardar Reporte de Evaluadores y Ranking (Excel)")
        .set_file_name(&default_name)
        .add_filter("Excel (.xlsx)", &["xlsx"])
        .save_file()
    else {
        return Ok(String::new());
    };

    let h_cons: Vec<String> = vec![
        "DNI", "Evaluador", "Módulos", "Ptos Evaluados", "Total Órganos",
        "Error Digitación", "Mala Evaluación", "Duplicidad", "Plantas", "Concurrencia",
        "Cosech. No Prog.", "Fuera de Fecha", "Falt. / Sec.", "Ubicación / Envío", "Total Errores", "Tasa Error %", "Estado",
    ]
    .into_iter()
    .map(String::from)
    .collect();
    let r_cons: Vec<Vec<serde_json::Value>> = ev
        .resumen
        .iter()
        .map(|r| {
            vec![
                serde_json::Value::String(r.dni.clone()),
                serde_json::Value::String(r.evaluador.clone()),
                serde_json::Value::String(r.modulos.clone()),
                serde_json::json!(r.puntos_evaluados),
                serde_json::json!(r.total_organos),
                serde_json::json!(r.err_digitacion),
                serde_json::json!(r.err_mala_eval),
                serde_json::json!(r.err_duplicidad),
                serde_json::json!(r.err_plantas_totales),
                serde_json::json!(r.err_concurrencia),
                serde_json::json!(r.err_cosechables),
                serde_json::json!(r.err_fuera_fecha),
                serde_json::json!(r.err_faltante),
                serde_json::json!(r.err_ubicacion),
                serde_json::json!(r.total_errores),
                serde_json::json!(r.tasa_error_pct),
                serde_json::Value::String(r.estado.clone()),
            ]
        })
        .collect();

    let h_rank: Vec<String> = vec![
        "#", "DNI", "Evaluador", "Módulos", "Ptos Flores", "Ptos Fases",
        "Total Puntos", "Total Órganos", "Prom. Órg/Pto",
    ]
    .into_iter()
    .map(String::from)
    .collect();
    let r_rank: Vec<Vec<serde_json::Value>> = ev
        .ranking
        .iter()
        .map(|r| {
            vec![
                serde_json::json!(r.posicion),
                serde_json::Value::String(r.dni.clone()),
                serde_json::Value::String(r.evaluador.clone()),
                serde_json::Value::String(r.modulos.clone()),
                serde_json::json!(r.puntos_flores),
                serde_json::json!(r.puntos_fases),
                serde_json::json!(r.total_puntos),
                serde_json::json!(r.total_organos),
                serde_json::json!(r.prom_organos_pto),
            ]
        })
        .collect();

    let h_det: Vec<String> = vec![
        "Fecha/Hora Registro", "Semana", "Fecha Eval.", "DNI", "Evaluador",
        "Módulo", "Turno", "Válvula", "Variedad", "Punto", "Labor",
        "Categoría Error", "Severidad", "Detalle Original",
        "Valores Originales", "Valores Corregidos", "Observación", "Acción / Estado",
    ]
    .into_iter()
    .map(String::from)
    .collect();
    let mut det_limpio: Vec<crate::models::RegistroErrorRow> =
        crate::data_store::deduplicar_registro_errores(ev.registro_originales)
            .into_iter()
            .filter(|r| {
                !r.dni.to_uppercase().starts_with("LIDER:")
                    && !r.categoria_error.to_lowercase().contains("restauraci")
            })
            .collect();

    // Garantizar paridad 1:1 entre `Detalle Errores y Acciones` y `Total Errores` de `Consolidado Errores`:
    // agregar cualquier error activo (dig, mala, dup, ff) que aún esté pendiente de revisar/corregir.
    let lab_k = |s: &str| -> &'static str {
        if s.to_lowercase().contains("flor") { "FL" } else { "FA" }
    };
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
        } else {
            "OTRO"
        }
    };
    let mut seen_det: HashSet<String> = HashSet::new();
    for r in &det_limpio {
        let b = cat_bucket(&r.categoria_error);
        let pto_k = if matches!(b, "DIG" | "DUP" | "PT" | "COS") { r.punto.unwrap_or(0) } else { 0 };
        if b == "DUP" || b == "PT" || b == "COS" {
            let vk = crate::norm::normalizar_variedad_clave(&r.variedad);
            seen_det.insert(format!(
                "{}|{}|{}|{}|{}|{}|{}|{}",
                r.dni.trim(),
                r.modulo.trim(),
                r.turno.unwrap_or(0),
                r.valvula.unwrap_or(0),
                vk,
                pto_k,
                lab_k(&r.labor),
                b
            ));
        } else if b == "CONC" {
            seen_det.insert(format!(
                "{}|{}|{}|{}|CONC",
                r.dni.trim(),
                r.fecha.trim(),
                lab_k(&r.labor),
                r.valores_originales.trim()
            ));
        } else {
            seen_det.insert(format!(
                "{}|{}|{}|{}|{}|{}|{}",
                r.dni.trim(),
                r.modulo.trim(),
                r.turno.unwrap_or(0),
                r.valvula.unwrap_or(0),
                pto_k,
                lab_k(&r.labor),
                b
            ));
        }
    }
    let ts_now = crate::norm::now_lima().format("%Y-%m-%d %H:%M:%S").to_string();
    for d in &dig {
        let k = format!("{}|{}|{}|{}|{}|{}|DIG", d.dni.trim(), d.modulo.trim(), d.turno, d.valvula, d.punto, lab_k(&d.labor));
        if seen_det.insert(k) {
            det_limpio.push(crate::models::RegistroErrorRow {
                id_error: String::new(),
                fecha_hora_registro: ts_now.clone(),
                semana_num: filters.semana,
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
    for m in &mala {
        for dni_part in m.dni.split('/') {
            let dp = dni_part.trim();
            if dp.is_empty() || dp == "-" { continue; }
            let k = format!("{}|{}|{}|{}|0|{}|MALA", dp, m.modulo.trim(), m.turno, m.valvula, lab_k(&m.labor));
            if seen_det.insert(k) {
                det_limpio.push(crate::models::RegistroErrorRow {
                    id_error: String::new(),
                    fecha_hora_registro: ts_now.clone(),
                    semana_num: filters.semana,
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
    for d in &dup {
        let vk = crate::norm::normalizar_variedad_clave(&d.variedad);
        let k = format!("{}|{}|{}|{}|{}|{}|{}|DUP", d.dni.trim(), d.modulo.trim(), d.turno, d.valvula, vk, d.punto, lab_k(&d.labor));
        if seen_det.insert(k) {
            det_limpio.push(crate::models::RegistroErrorRow {
                id_error: String::new(),
                fecha_hora_registro: ts_now.clone(),
                semana_num: filters.semana,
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
    for pt in &plantas_tot {
        let vk = crate::norm::normalizar_variedad_clave(&pt.variedad);
        let k = format!("{}|{}|{}|{}|{}|{}|{}|PT", pt.dni.trim(), pt.modulo.trim(), pt.turno, pt.valvula, vk, pt.punto, lab_k(&pt.labor));
        if seen_det.insert(k) {
            det_limpio.push(crate::models::RegistroErrorRow {
                id_error: String::new(),
                fecha_hora_registro: ts_now.clone(),
                semana_num: filters.semana,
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
    for c in &conc {
        let val_orig_c = format!("{}: valor {:.0} en {} válvulas ({} ptos)", c.estadio, c.valor_repetido, c.n_valvulas, c.n_puntos);
        let k = format!("{}|{}|{}|{}|CONC", c.dni.trim(), c.fecha.trim(), lab_k(&c.labor), val_orig_c);
        if seen_det.insert(k) {
            det_limpio.push(crate::models::RegistroErrorRow {
                id_error: String::new(),
                fecha_hora_registro: ts_now.clone(),
                semana_num: filters.semana,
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
    for cs in &cosech_no_prog {
        let vk = crate::norm::normalizar_variedad_clave(&cs.variedad);
        let k = format!("{}|{}|{}|{}|{}|{}|{}|COS", cs.dni.trim(), cs.modulo.trim(), cs.turno, cs.valvula, vk, cs.punto, lab_k(&cs.labor));
        if seen_det.insert(k) {
            det_limpio.push(crate::models::RegistroErrorRow {
                id_error: String::new(),
                fecha_hora_registro: ts_now.clone(),
                semana_num: filters.semana,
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
    for f in &f1.fuera_fecha {
        let k = format!("{}|{}|{}|{}|0|{}|FF", f.dni.trim(), f.modulo.trim(), f.turno, f.valvula, lab_k(&f.labor));
        if seen_det.insert(k) {
            det_limpio.push(crate::models::RegistroErrorRow {
                id_error: String::new(),
                fecha_hora_registro: ts_now.clone(),
                semana_num: filters.semana,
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

    let r_det: Vec<Vec<serde_json::Value>> = det_limpio
        .iter()
        .map(|r| {
            let val_corr_txt = if !r.valores_corregidos.trim().is_empty() {
                r.valores_corregidos.clone()
            } else {
                let cat_l = r.categoria_error.to_lowercase();
                if cat_l.contains("fuera") {
                    "No aplica (retraso de subida)".to_string()
                } else if cat_l.contains("mala programaci") {
                    "No aplica (error de programación)".to_string()
                } else {
                    "Sin edición (punto par / revisado)".to_string()
                }
            };
            vec![
                serde_json::Value::String(r.fecha_hora_registro.clone()),
                serde_json::Value::String(r.semana.clone()),
                serde_json::Value::String(r.fecha.clone()),
                serde_json::Value::String(r.dni.clone()),
                serde_json::Value::String(r.nombres.clone()),
                serde_json::Value::String(r.modulo.clone()),
                r.turno.map(|v| serde_json::json!(v)).unwrap_or(serde_json::Value::Null),
                r.valvula.map(|v| serde_json::json!(v)).unwrap_or(serde_json::Value::Null),
                serde_json::Value::String(r.variedad.clone()),
                r.punto.map(|v| serde_json::json!(v)).unwrap_or(serde_json::Value::Null),
                serde_json::Value::String(r.labor.clone()),
                serde_json::Value::String(r.categoria_error.clone()),
                serde_json::Value::String(r.severidad.clone()),
                serde_json::Value::String(r.detalle_error_original.clone()),
                serde_json::Value::String(r.valores_originales.clone()),
                serde_json::Value::String(val_corr_txt),
                serde_json::Value::String(r.observacion_datos.clone()),
                serde_json::Value::String(r.estado_error.clone()),
            ]
        })
        .collect();

    let sheets = vec![
        ("Consolidado Errores", h_cons, r_cons),
        ("Ranking Productividad", h_rank, r_rank),
        ("Detalle Errores y Acciones", h_det, r_det),
    ];
    crate::io::xlsx_writer::exportar_multi_hojas_xlsx(&path, &sheets).map_err(|e| e.to_string())?;
    Ok(path.to_string_lossy().to_string())
}

#[tauri::command]
fn exportar_vista_completa(
    state: State<SharedState>,
    vista: String,
    formato: String,
    filters: MasterFilters,
    search: Option<String>,
) -> Result<String, String> {
    let st = state.read().map_err(|e| e.to_string())?;
    let q_opt = search
        .as_deref()
        .map(|s| s.trim().to_lowercase())
        .filter(|s| !s.is_empty());

    let (nombre_base, headers, rows): (String, Vec<String>, Vec<Vec<Value>>) =
        if vista.eq_ignore_ascii_case("programacion") {
            let mut progs = st.filtrar_prog(&filters);
            if let Some(ref q) = q_opt {
                progs.retain(|r| {
                    r.trabajador.as_deref().unwrap_or("").to_lowercase().contains(q)
                        || r.dni_o_codigo.as_deref().unwrap_or("").contains(q)
                        || r.variedad.as_deref().unwrap_or("").to_lowercase().contains(q)
                        || r.modulo.as_deref().unwrap_or("").to_lowercase().contains(q)
                        || r.labor.as_deref().unwrap_or("").to_lowercase().contains(q)
                        || r.dia_programado.as_deref().unwrap_or("").to_lowercase().contains(q)
                });
            }
            let h = vec![
                "Semana", "Día", "Fecha Prog.", "Módulo", "Turno", "Válvula", "Variedad",
                "Labor", "DNI", "Trabajador", "Puntos Prog.", "Muestra", "Líder Módulo", "Origen",
            ]
            .into_iter()
            .map(String::from)
            .collect();
            let r = progs
                .into_iter()
                .map(|p| {
                    vec![
                        Value::String(p.semana.unwrap_or_default()),
                        Value::String(p.dia_programado.unwrap_or_default()),
                        Value::String(p.fecha_programada.unwrap_or_default()),
                        Value::String(p.modulo.unwrap_or_default()),
                        p.turno.map(Value::from).unwrap_or(Value::Null),
                        p.valvula.map(Value::from).unwrap_or(Value::Null),
                        Value::String(p.variedad.unwrap_or_default()),
                        Value::String(p.labor.unwrap_or_default()),
                        Value::String(p.dni_o_codigo.unwrap_or_default()),
                        Value::String(p.trabajador.unwrap_or_default()),
                        p.puntos_programados.map(Value::from).unwrap_or(Value::Null),
                        Value::String(p.muestra_programada.unwrap_or_default()),
                        Value::String(p.lider_modulo.unwrap_or_default()),
                        Value::String(p.origen.unwrap_or_default()),
                    ]
                })
                .collect();
            ("Programacion_Completa".to_string(), h, r)
        } else {
            let mut datos = st.filtrar_bd(&filters);
            if let Some(ref q) = q_opt {
                datos.retain(|r| {
                    r.nombres.as_deref().unwrap_or("").to_lowercase().contains(q)
                        || r.dni.as_deref().unwrap_or("").contains(q)
                        || r.variedad.as_deref().unwrap_or("").to_lowercase().contains(q)
                        || r.modulo_norm().to_lowercase().contains(q)
                        || r.observacion.as_deref().unwrap_or("").to_lowercase().contains(q)
                        || r.fecha.as_deref().unwrap_or("").contains(q)
                });
            }
            let h = vec![
                "Año", "Semana", "Día", "Fecha", "Evaluación Fecha", "Fecha Subida", "DNI",
                "Nombres", "Módulo", "Turno", "Válvula", "Variedad", "Punto", "Tipo Evaluación",
                "Botones Florales", "Flores", "Bayas Pequeñas", "Bayas Grandes Verdes",
                "Fase 1", "Fase 2", "Bayas Cremas", "Bayas Maduras", "Bayas Cosechables",
                "Yemas Hinchadas", "Plantas Prod.", "Plantas No Prod.", "Muestra",
                "Observación", "Total Órganos", "Total Plantas",
            ]
            .into_iter()
            .map(String::from)
            .collect();
            let r = datos
                .into_iter()
                .map(|d| {
                    vec![
                        d.anio.map(Value::from).unwrap_or(Value::Null),
                        Value::String(d.semana.unwrap_or_default()),
                        Value::String(d.dia.unwrap_or_default()),
                        Value::String(d.fecha.unwrap_or_default()),
                        Value::String(d.evaluacion_fecha.unwrap_or_default()),
                        Value::String(d.fecha_subida.unwrap_or_default()),
                        Value::String(d.dni.unwrap_or_default()),
                        Value::String(d.nombres.unwrap_or_default()),
                        Value::String(d.modulo.unwrap_or_default()),
                        d.turno.map(Value::from).unwrap_or(Value::Null),
                        d.valvula.map(Value::from).unwrap_or(Value::Null),
                        Value::String(d.variedad.unwrap_or_default()),
                        d.punto.map(Value::from).unwrap_or(Value::Null),
                        Value::String(d.tipo_evaluacion.unwrap_or_default()),
                        d.botones_florales.map(Value::from).unwrap_or(Value::Null),
                        d.flores.map(Value::from).unwrap_or(Value::Null),
                        d.bayas_pequenas.map(Value::from).unwrap_or(Value::Null),
                        d.bayas_grandes_verdes.map(Value::from).unwrap_or(Value::Null),
                        d.fase_1.map(Value::from).unwrap_or(Value::Null),
                        d.fase_2.map(Value::from).unwrap_or(Value::Null),
                        d.bayas_cremas.map(Value::from).unwrap_or(Value::Null),
                        d.bayas_maduras.map(Value::from).unwrap_or(Value::Null),
                        d.bayas_cosechables.map(Value::from).unwrap_or(Value::Null),
                        d.yemas_hinchadas.map(Value::from).unwrap_or(Value::Null),
                        d.plantas_productivas.map(Value::from).unwrap_or(Value::Null),
                        d.plantas_no_productivas.map(Value::from).unwrap_or(Value::Null),
                        d.muestra.map(Value::from).unwrap_or(Value::Null),
                        Value::String(d.observacion.unwrap_or_default()),
                        d.total_organos.map(Value::from).unwrap_or(Value::Null),
                        d.total_plantas.map(Value::from).unwrap_or(Value::Null),
                    ]
                })
                .collect();
            ("Datos_Conteo_Completo".to_string(), h, r)
        };

    exportar_tabla(formato, nombre_base, headers, rows)
}

#[tauri::command]
fn exportar_tabla(
    formato: String,
    nombre_base: String,
    headers: Vec<String>,
    rows: Vec<Vec<Value>>,
) -> Result<String, String> {
    let out_dir = dirs::download_dir()
        .or_else(dirs::desktop_dir)
        .unwrap_or_else(|| PathBuf::from(r"D:\ACP\Conteo Rust"));
    let ts = chrono::Utc::now().format("%Y%m%d_%H%M%S");
    let clean: String = nombre_base
        .chars()
        .map(|c| if c.is_ascii_alphanumeric() || c == '_' || c == '-' { c } else { '_' })
        .collect();
    if formato.eq_ignore_ascii_case("csv") {
        let p = out_dir.join(format!("{}_{}.csv", clean, ts));
        exportar_tabla_csv(&p, &headers, &rows).map_err(|e| e.to_string())?;
        Ok(p.to_string_lossy().to_string())
    } else {
        let p = out_dir.join(format!("{}_{}.xlsx", clean, ts));
        exportar_tabla_xlsx(&p, &clean, &headers, &rows).map_err(|e| e.to_string())?;
        Ok(p.to_string_lossy().to_string())
    }
}

#[tauri::command]
async fn check_github_update(repo: Option<String>) -> Result<crate::updater::UpdateCheckInfo, String> {
    tauri::async_runtime::spawn_blocking(move || {
        crate::updater::check_latest_github_release(repo.as_deref())
    })
    .await
    .map_err(|e| e.to_string())?
    .map_err(|e| e.to_string())
}

#[tauri::command]
async fn download_and_apply_update(app: tauri::AppHandle, download_url: String) -> Result<String, String> {
    tauri::async_runtime::spawn_blocking(move || {
        crate::updater::download_and_schedule_swap(&download_url)
    })
    .await
    .map_err(|e| e.to_string())?
    .map_err(|e| e.to_string())?;
    app.exit(0);
    Ok("Actualización iniciada".to_string())
}

#[cfg_attr(mobile, tauri::mobile_entry_point)]
pub fn run() {
    let initial_state = AppState::load_initial();
    tauri::Builder::default()
        .manage(SharedState::new(initial_state))
        .invoke_handler(tauri::generate_handler![
            get_app_config,
            save_app_config_cmd,
            parse_source_url,
            pick_local_file,
            pick_local_folder,
            inspect_conteo_folder,
            validate_connections,
            get_auth_status,
            ms_login_interactive_cmd,
            ms_logout,
            get_boot_info,
            get_filter_options,
            get_datos_tab,
            get_validacion_f1,
            get_auditoria_f2,
            get_cosechables_prog,
            save_cosechables_prog,
            get_modal_tendencia,
            get_evaluadores,
            get_programacion_tab,
            get_mapa_data,
            get_comparar_prod,
            upload_reporte_excel,
            limpiar_lote_subido,
            sincronizar_onedrive_y_red,
            get_refresh_test_info,
            actualizar_test_desde_prod,
            editar_fila,
            agregar_fila,
            eliminar_filas,
            get_papelera_borrados,
            restaurar_borrado,
            validar_como_correcto,
            volcar_cambios_excel,
            copiar_imagen_portapapeles,
            consolidar_lote_activo,
            exportar_tabla,
            exportar_vista_completa,
            exportar_reporte_evaluadores_xlsx,
            check_github_update,
            download_and_apply_update,
        ])
        .run(tauri::generate_context!())
        .expect("error while running tauri application");
}

#[cfg(test)]
mod integration_tests {
    use super::*;
    use std::time::Instant;

    #[test]
    fn test_real_bundle_end_to_end_performance() {
        let t0 = Instant::now();
        let st = AppState::load_initial();
        let load_ms = t0.elapsed().as_millis();
        println!(
            "Bundle real cargado en {} ms: {} BD, {} Prog, {} Catálogo",
            load_ms,
            st.bd_hist.len(),
            st.prog_bundle.data.len(),
            st.catalogo_valvulas.len()
        );
        assert!(st.bd_hist.len() > 100_000, "Se esperaban >100k filas BD");
        assert!(st.prog_bundle.data.len() > 10_000, "Se esperaban >10k filas Prog");

        let boot = st.boot_payload();
        let sem = boot.semanas_disponibles.first().copied();
        let filters = MasterFilters {
            semana: sem,
            ..Default::default()
        };

        let t1 = Instant::now();
        let datos = st.filtrar_bd(&filters);
        let prog = st.filtrar_prog(&filters);
        let f1 = calcular_validacion_f1(&datos, &prog, &st.prog_bundle.data, &filters, &st.kmz_valvulas, &st.master_dni);
        let base_fl = st.get_baseline(true);
        let base_fa = st.get_baseline(false);
        let cosech_set = st.cosechables_prog_set();
        let f2_fl = calcular_auditoria_f2_con_baseline(&datos, &st.bd_hist, &prog, true, 30.0, &base_fl, &st.censo_plantas, &cosech_set);
        let f2_fa = calcular_auditoria_f2_con_baseline(&datos, &st.bd_hist, &prog, false, 30.0, &base_fa, &st.censo_plantas, &cosech_set);
        let mapa = calcular_mapa_payload(
            &datos,
            &prog,
            &st.catalogo_valvulas,
            &filters,
            &st.kmz_valvulas,
            &st.master_dni,
            None,
        );
        let calc_ms = t1.elapsed().as_millis();

        println!(
            "Semana {:?} calculada en {} ms | Datos: {} | F1 Falt: {}, FF: {} | F2 Flores Dig: {}, Mala: {} | F2 Fases Dig: {}, Mala: {} | Mapa valvs: {}",
            sem,
            calc_ms,
            datos.len(),
            f1.faltante.len(),
            f1.fuera_fecha.len(),
            f2_fl.digitacion.len(),
            f2_fl.mala_eval.len(),
            f2_fa.digitacion.len(),
            f2_fa.mala_eval.len(),
            mapa.valvulas.len()
        );
    }
}
