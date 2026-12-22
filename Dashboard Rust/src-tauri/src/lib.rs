pub mod analytics;
pub mod data_store;
pub mod export_excel;
pub mod models;
pub mod updater;

use analytics::destrabe::{DestrabeRequest, DestrabeViewResponse};
use analytics::escenarios::{EscenariosRequest, EscenariosViewResponse};
use analytics::evaluaciones::{EvaluacionesRequest, EvaluacionesViewResponse};
use analytics::fenologia::{FenologiaRequest, FenologiaViewResponse};
use data_store::{AppState, BundleStatus, LiveUpdateStatus, SyncRutasResult};
use models::{
    CascadeOptions, DashboardBootstrap, FilterState, ResumenRequest, ResumenViewResponse,
    ValvulaDetail,
};
use tauri::State;

#[tauri::command]
fn get_bundle_status(state: State<'_, AppState>) -> Result<BundleStatus, String> {
    state.status()
}

#[tauri::command]
fn get_bootstrap(state: State<'_, AppState>) -> Result<DashboardBootstrap, String> {
    state.bootstrap()
}

#[tauri::command]
fn reload_data(state: State<'_, AppState>, force_cloud: Option<bool>) -> Result<BundleStatus, String> {
    state.reload(force_cloud.unwrap_or(false))
}

#[tauri::command]
fn sync_rutas_sheets(state: State<'_, AppState>, semana: Option<i32>) -> Result<SyncRutasResult, String> {
    state.sync_rutas_sheets(semana)
}

#[tauri::command]
fn check_live_updates(state: State<'_, AppState>) -> Result<LiveUpdateStatus, String> {
    state.check_live_updates()
}

#[tauri::command]
fn get_cascade_options(
    state: State<'_, AppState>,
    filters: FilterState,
) -> Result<CascadeOptions, String> {
    state.cascade_options(&filters)
}

#[tauri::command]
fn get_resumen_view(
    state: State<'_, AppState>,
    req: ResumenRequest,
) -> Result<ResumenViewResponse, String> {
    state.resumen_view(&req)
}

#[tauri::command]
fn get_valvula_detail(
    state: State<'_, AppState>,
    filters: FilterState,
    codigo_norm: String,
) -> Result<ValvulaDetail, String> {
    state.valvula_detail(&filters, &codigo_norm)
}

#[tauri::command]
fn get_fenologia_view(
    state: State<'_, AppState>,
    req: FenologiaRequest,
) -> Result<FenologiaViewResponse, String> {
    state.fenologia_view(&req)
}

#[tauri::command]
fn get_escenarios_view(
    state: State<'_, AppState>,
    req: EscenariosRequest,
) -> Result<EscenariosViewResponse, String> {
    state.escenarios_view(&req)
}

#[tauri::command]
fn get_destrabe_view(
    state: State<'_, AppState>,
    req: DestrabeRequest,
) -> Result<DestrabeViewResponse, String> {
    state.destrabe_view(&req)
}

#[tauri::command]
fn get_evaluaciones_view(
    state: State<'_, AppState>,
    req: EvaluacionesRequest,
) -> Result<EvaluacionesViewResponse, String> {
    state.evaluaciones_view(&req)
}

#[tauri::command]
fn export_excel_gerencial(
    state: State<'_, AppState>,
    filters: FilterState,
    group_by: Vec<String>,
) -> Result<String, String> {
    state.export_excel(&filters, &group_by)
}

#[tauri::command]
fn save_png_downloads(prefix: String, base64_png: String) -> Result<String, String> {
    export_excel::save_png_to_downloads(&prefix, &base64_png)
}

#[tauri::command]
fn get_app_version() -> String {
    env!("CARGO_PKG_VERSION").to_string()
}

#[tauri::command]
async fn check_github_update(
    repo: Option<String>,
) -> Result<crate::updater::UpdateCheckInfo, String> {
    tauri::async_runtime::spawn_blocking(move || {
        crate::updater::check_latest_github_release(repo.as_deref())
    })
    .await
    .map_err(|e| e.to_string())?
    .map_err(|e| e.to_string())
}

#[tauri::command]
async fn download_and_apply_update(
    app: tauri::AppHandle,
    download_url: String,
) -> Result<String, String> {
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
    let app_state = AppState::init_default();

    tauri::Builder::default()
        .manage(app_state)
        .invoke_handler(tauri::generate_handler![
            get_bundle_status,
            get_bootstrap,
            reload_data,
            sync_rutas_sheets,
            check_live_updates,
            get_cascade_options,
            get_resumen_view,
            get_valvula_detail,
            get_fenologia_view,
            get_escenarios_view,
            get_destrabe_view,
            get_evaluaciones_view,
            export_excel_gerencial,
            save_png_downloads,
            get_app_version,
            check_github_update,
            download_and_apply_update
        ])
        .run(tauri::generate_context!())
        .expect("error al iniciar ACP Dashboard Rust");
}
