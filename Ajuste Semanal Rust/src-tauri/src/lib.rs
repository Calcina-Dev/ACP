pub mod data_store;
pub mod engines;
pub mod export_excel;
pub mod models;
pub mod norm;

use data_store::AppState;
use models::{
    AutoAjusteRequest, AutoAjusteResult, BootstrapResponse, ComparativoViewResponse,
    ConciliacionViewResponse, DestrabeViewResponse, DetalleViewResponse, EditCellRequest,
    EditKgHaRequest, EscenarioMetaDto, FenologiaViewResponse, FilterState, ParametrosDto,
    ResumenViewResponse, RutaViewResponse,
};
use tauri::State;

#[tauri::command]
fn get_bootstrap(state: State<'_, AppState>) -> Result<BootstrapResponse, String> {
    state.bootstrap()
}

#[tauri::command]
fn reload_from_rdata(state: State<'_, AppState>) -> Result<String, String> {
    state.reload_from_rdata()
}

#[tauri::command]
fn sync_rutas_en_vivo(
    state: State<'_, AppState>,
    campana: String,
    semana: i32,
) -> Result<String, String> {
    state.sync_rutas_en_vivo(&campana, semana)
}

#[tauri::command]
fn get_detalle_view(
    state: State<'_, AppState>,
    filters: FilterState,
) -> Result<DetalleViewResponse, String> {
    state.get_detalle(&filters)
}

#[tauri::command]
fn edit_cell_value(
    state: State<'_, AppState>,
    req: EditCellRequest,
) -> Result<String, String> {
    state.edit_cell(&req)
}

#[tauri::command]
fn edit_kgha_turno(
    state: State<'_, AppState>,
    req: EditKgHaRequest,
) -> Result<String, String> {
    state.edit_kgha_turno(&req)
}

#[tauri::command]
fn calibrar_maduracion_auto(
    state: State<'_, AppState>,
    campana: String,
) -> Result<String, String> {
    state.calibrar_maduracion(&campana)
}

#[tauri::command]
fn limpiar_maduracion_turnos(state: State<'_, AppState>) -> Result<String, String> {
    state.limpiar_maduracion_turnos()
}

#[tauri::command]
fn actualizar_frecuencias_historico(
    state: State<'_, AppState>,
    campana: String,
    semana: i32,
) -> Result<String, String> {
    state.actualizar_frecuencias_hist(&campana, semana)
}

#[tauri::command]
fn clear_ediciones_semana(
    state: State<'_, AppState>,
    filters: FilterState,
) -> Result<String, String> {
    state.clear_ediciones_semana(&filters)
}

#[tauri::command]
fn clear_tipo_semana(
    state: State<'_, AppState>,
    filters: FilterState,
    tipo: String,
) -> Result<String, String> {
    state.clear_tipo_semana(&filters, &tipo)
}

#[tauri::command]
fn clear_dia_semana(
    state: State<'_, AppState>,
    filters: FilterState,
    dia: String,
) -> Result<String, String> {
    state.clear_dia_semana(&filters, &dia)
}

#[tauri::command]
fn run_auto_ajuste(
    state: State<'_, AppState>,
    req: AutoAjusteRequest,
) -> Result<AutoAjusteResult, String> {
    state.run_auto_ajuste(&req)
}

#[tauri::command]
fn run_ajuste_segunda_pasada(
    state: State<'_, AppState>,
    req: AutoAjusteRequest,
) -> Result<AutoAjusteResult, String> {
    state.run_segunda_pasada(&req)
}

#[tauri::command]
fn update_parametros(
    state: State<'_, AppState>,
    params: ParametrosDto,
) -> Result<String, String> {
    state.update_parametros(&params)
}

#[tauri::command]
fn save_escenario(
    state: State<'_, AppState>,
    nombre: String,
    descripcion: String,
    filters: FilterState,
    dia_desde: String,
    dia_hasta: String,
) -> Result<EscenarioMetaDto, String> {
    state.save_escenario(nombre, descripcion, &filters, dia_desde, dia_hasta)
}

#[tauri::command]
fn load_escenario(
    state: State<'_, AppState>,
    id_escenario: String,
) -> Result<String, String> {
    state.load_escenario(&id_escenario)
}

#[tauri::command]
fn delete_escenario(
    state: State<'_, AppState>,
    id_escenario: String,
) -> Result<String, String> {
    state.delete_escenario(&id_escenario)
}

#[tauri::command]
fn get_resumen_view(
    state: State<'_, AppState>,
    filters: FilterState,
) -> Result<ResumenViewResponse, String> {
    state.get_resumen(&filters)
}

#[tauri::command]
fn get_comparativo_view(
    state: State<'_, AppState>,
    filters: FilterState,
) -> Result<ComparativoViewResponse, String> {
    state.get_comparativo(&filters)
}

#[tauri::command]
fn get_fenologia_view(
    state: State<'_, AppState>,
    filters: FilterState,
) -> Result<FenologiaViewResponse, String> {
    state.get_fenologia(&filters)
}

#[tauri::command]
fn get_rutas_view(
    state: State<'_, AppState>,
    filters: FilterState,
) -> Result<RutaViewResponse, String> {
    state.get_rutas(&filters)
}

#[tauri::command]
fn get_conciliacion_view(
    state: State<'_, AppState>,
    filters: FilterState,
) -> Result<ConciliacionViewResponse, String> {
    state.get_conciliacion(&filters)
}

#[tauri::command]
fn get_destrabe_view(
    state: State<'_, AppState>,
    filters: FilterState,
) -> Result<DestrabeViewResponse, String> {
    state.get_destrabe(&filters)
}

#[tauri::command]
fn export_ajuste_excel(
    state: State<'_, AppState>,
    filters: FilterState,
) -> Result<String, String> {
    let det = state.get_detalle(&filters)?;
    let res = state.get_resumen(&filters)?;
    export_excel::export_detalle_xlsx(filters.semana, &det, &res)
}

#[tauri::command]
fn export_conciliacion_excel(
    state: State<'_, AppState>,
    filters: FilterState,
) -> Result<String, String> {
    let data = state.get_conciliacion(&filters)?;
    export_excel::export_conciliacion_xlsx(filters.semana, &data)
}

#[tauri::command]
fn export_destrabe_excel(
    state: State<'_, AppState>,
    filters: FilterState,
) -> Result<String, String> {
    let data = state.get_destrabe(&filters)?;
    export_excel::export_destrabe_xlsx(filters.semana, &data)
}

#[tauri::command]
fn export_comparativo_excel(
    state: State<'_, AppState>,
    filters: FilterState,
) -> Result<String, String> {
    let data = state.get_comparativo(&filters)?;
    export_excel::export_comparativo_xlsx(filters.semana, &data)
}

#[tauri::command]
fn save_png_downloads(prefix: String, base64_png: String) -> Result<String, String> {
    export_excel::save_png_to_downloads(&prefix, &base64_png)
}

#[cfg_attr(mobile, tauri::mobile_entry_point)]
pub fn run() {
    let app_state = AppState::init_default();

    tauri::Builder::default()
        .manage(app_state)
        .invoke_handler(tauri::generate_handler![
            get_bootstrap,
            reload_from_rdata,
            sync_rutas_en_vivo,
            get_detalle_view,
            edit_cell_value,
            edit_kgha_turno,
            calibrar_maduracion_auto,
            limpiar_maduracion_turnos,
            actualizar_frecuencias_historico,
            clear_ediciones_semana,
            clear_tipo_semana,
            clear_dia_semana,
            run_auto_ajuste,
            run_ajuste_segunda_pasada,
            update_parametros,
            save_escenario,
            load_escenario,
            delete_escenario,
            get_resumen_view,
            get_comparativo_view,
            get_fenologia_view,
            get_rutas_view,
            get_conciliacion_view,
            get_destrabe_view,
            export_ajuste_excel,
            export_conciliacion_excel,
            export_destrabe_excel,
            export_comparativo_excel,
            save_png_downloads
        ])
        .run(tauri::generate_context!())
        .expect("error al iniciar ACP Ajuste Semanal Rust");
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn smoke_load_bundle_and_views() {
        let st = AppState::init_default();
        let boot = st.bootstrap().expect("bootstrap ok");
        assert!(boot.meta.n_cosecha > 0, "cosecha cargada");
        assert!(boot.meta.n_proyecciones > 0, "proyecciones cargadas");

        let f = FilterState {
            campana: boot.default_campana.clone(),
            semana: boot.default_semana,
            modo_vista: "ajustado".to_string(),
            dia_desde: "Martes".to_string(),
            dia_hasta: "Viernes".to_string(),
            ..Default::default()
        };
        let det = st.get_detalle(&f).expect("detalle ok");
        println!(
            "S{} KPIs -> RealTotal={:.1} (Comercial={:.1} TB={:.1} SinRuta={:.1}) Ajustado={:.1} Proy={:.1} Area={:.2} HaRec={:.1} HaAj={:.1}",
            f.semana,
            det.kpis.real_sap_total_kg,
            det.kpis.real_comercial_kg,
            det.kpis.kg_testblock,
            det.kpis.kg_sin_ruta,
            det.kpis.ajustado_total_kg,
            det.kpis.proyeccion_total_kg,
            det.kpis.area_total_ha,
            det.kpis.ha_recorrida,
            det.kpis.ha_ajustada
        );
        assert!(!det.rows.is_empty(), "detalle tiene turnos");
        assert!(det.kpis.real_comercial_kg > 10000.0, "Comercial S51 debe ser > 0");
        let res = st.get_resumen(&f).expect("resumen ok");
        assert!(!res.por_variedad.is_empty(), "resumen tiene variedades");
        let comp = st.get_comparativo(&f).expect("comparativo ok");
        assert!(!comp.serie_semanal.is_empty(), "comparativo tiene serie");
        assert!(!comp.auditoria.is_empty(), "comparativo tiene auditoria");
        let feno = st.get_fenologia(&f).expect("fenologia ok");
        assert!(!feno.serie.is_empty(), "fenologia tiene serie");
        assert!(!feno.frecuencia_heatmap.is_empty(), "fenologia tiene heatmap frecuencia");
        let rutas = st.get_rutas(&f).expect("rutas ok");
        assert!(rutas.total_valvulas > 0, "rutas tiene valvulas");
        let _conc = st.get_conciliacion(&f).expect("conciliacion ok");
        let dest = st.get_destrabe(&f).expect("destrabe ok");
        assert!(dest.kpis.total_turnos > 0, "destrabe tiene turnos");
        assert!(!dest.diagnostico.turno_key.is_empty(), "destrabe tiene diagnostico");
    }
}
