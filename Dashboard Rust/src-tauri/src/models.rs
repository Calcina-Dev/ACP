use serde::{Deserialize, Serialize};
use std::collections::HashMap;

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct BundleMeta {
    pub fecha_actualizacion: Option<String>,
    pub zona_horaria: Option<String>,
    #[serde(default)]
    pub semanas_2026: Vec<i32>,
    pub semana_actual: Option<i32>,
    pub generado_utc: Option<String>,
    pub schema_version: Option<i32>,
    #[serde(default)]
    pub cron_ultima_corrida: Option<String>,
    #[serde(default)]
    pub cron_estado: Option<String>,
    #[serde(default)]
    pub cron_horario: Option<String>,
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct KmzBenchmark {
    pub valvulas_productivas: Option<i32>,
    pub cruce_variedad_ok: Option<i32>,
    pub rds_load_ms: Option<f64>,
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct KmzMetaRow {
    pub idx: i32,
    pub codigo_norm: Option<String>,
    #[serde(default)]
    pub es_valvula: bool,
    #[serde(rename = "Modulo")]
    pub modulo: Option<String>,
    #[serde(rename = "Turno")]
    pub turno: Option<String>,
    #[serde(rename = "Valvula")]
    pub valvula: Option<String>,
    #[serde(rename = "Variedad")]
    pub variedad: Option<String>,
    #[serde(rename = "Breeder")]
    pub breeder: Option<String>,
    #[serde(rename = "Programa")]
    pub programa: Option<String>,
    #[serde(rename = "Zona_Clima")]
    pub zona_clima: Option<String>,
    #[serde(rename = "Area_Ha")]
    pub area_ha: Option<f64>,
    pub lon: Option<f64>,
    pub lat: Option<f64>,
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct CatalogoRow {
    #[serde(rename = "Breeder")]
    pub breeder: Option<String>,
    #[serde(rename = "Programa")]
    pub programa: Option<String>,
    #[serde(rename = "Modulo")]
    pub modulo: Option<String>,
    #[serde(rename = "Turno")]
    pub turno: Option<String>,
    #[serde(rename = "Valvula")]
    pub valvula: Option<String>,
    pub codigo_norm: Option<String>,
    #[serde(rename = "Variedad")]
    pub variedad: Option<String>,
    #[serde(rename = "Zona_Clima")]
    pub zona_clima: Option<String>,
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct CosechaRow {
    #[serde(rename = "Campana")]
    pub campana: Option<i32>,
    #[serde(rename = "Semana")]
    pub semana: Option<i32>,
    #[serde(rename = "Modulo")]
    pub modulo: Option<String>,
    #[serde(rename = "Turno")]
    pub turno: Option<String>,
    #[serde(rename = "Valvula")]
    pub valvula: Option<String>,
    pub codigo_norm: Option<String>,
    #[serde(rename = "Variedad")]
    pub variedad: Option<String>,
    #[serde(rename = "Breeder")]
    pub breeder: Option<String>,
    #[serde(rename = "Programa")]
    pub programa: Option<String>,
    #[serde(rename = "Kg_Total")]
    pub kg_total: Option<f64>,
    #[serde(rename = "Area_Ha")]
    pub area_ha: Option<f64>,
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct ProyeccionRow {
    #[serde(rename = "Campana")]
    pub campana: Option<i32>,
    #[serde(rename = "Semana")]
    pub semana: Option<i32>,
    #[serde(rename = "Version")]
    pub version: Option<i32>,
    #[serde(rename = "Modulo")]
    pub modulo: Option<String>,
    #[serde(rename = "Turno")]
    pub turno: Option<String>,
    #[serde(rename = "Variedad")]
    pub variedad: Option<String>,
    #[serde(rename = "Breeder")]
    pub breeder: Option<String>,
    #[serde(rename = "Programa")]
    pub programa: Option<String>,
    #[serde(rename = "Kg_Proy")]
    pub kg_proy: Option<f64>,
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct AjusteEdicionRow {
    #[serde(rename = "Escenario_ID")]
    pub escenario_id: Option<String>,
    #[serde(rename = "Escenario_Nombre")]
    pub escenario_nombre: Option<String>,
    #[serde(rename = "Dia_Desde_Esc")]
    pub dia_desde_esc: Option<String>,
    #[serde(rename = "Fecha_Ajuste_Esc")]
    pub fecha_ajuste_esc: Option<String>,
    #[serde(rename = "Campana")]
    pub campana: Option<i32>,
    #[serde(rename = "Semana")]
    pub semana: Option<i32>,
    #[serde(rename = "Modulo")]
    pub modulo: Option<String>,
    #[serde(rename = "Turno")]
    pub turno: Option<String>,
    #[serde(rename = "Variedad")]
    pub variedad: Option<String>,
    #[serde(rename = "Breeder")]
    pub breeder: Option<String>,
    #[serde(rename = "Programa")]
    pub programa: Option<String>,
    #[serde(rename = "Dia_Asignado")]
    pub dia_asignado: Option<String>,
    #[serde(rename = "Kg_Editado")]
    pub kg_editado: Option<f64>,
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct AjusteValvulaRow {
    #[serde(rename = "Escenario_ID")]
    pub escenario_id: Option<String>,
    #[serde(rename = "Escenario_Nombre")]
    pub escenario_nombre: Option<String>,
    #[serde(rename = "Fecha_Ajuste_Esc")]
    pub fecha_ajuste_esc: Option<String>,
    #[serde(rename = "Campana")]
    pub campana: Option<i32>,
    #[serde(rename = "Semana")]
    pub semana: Option<i32>,
    #[serde(rename = "Modulo")]
    pub modulo: Option<String>,
    #[serde(rename = "Turno")]
    pub turno: Option<String>,
    #[serde(rename = "Valvula")]
    pub valvula: Option<String>,
    pub codigo_norm: Option<String>,
    #[serde(rename = "Variedad")]
    pub variedad: Option<String>,
    #[serde(rename = "Breeder")]
    pub breeder: Option<String>,
    #[serde(rename = "Programa")]
    pub programa: Option<String>,
    #[serde(rename = "Dia_Asignado")]
    pub dia_asignado: Option<String>,
    #[serde(rename = "Num_Pasada")]
    pub num_pasada: Option<i32>,
    #[serde(rename = "Kg_Asignado")]
    pub kg_asignado: Option<f64>,
    #[serde(rename = "Ha_Asignada")]
    pub ha_asignada: Option<f64>,
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct ConciliacionRow {
    #[serde(rename = "Campana")]
    pub campana: Option<i32>,
    #[serde(rename = "Semana")]
    pub semana: Option<i32>,
    pub codigo_norm: Option<String>,
    #[serde(rename = "Modulo")]
    pub modulo: Option<String>,
    #[serde(rename = "Turno")]
    pub turno: Option<String>,
    #[serde(rename = "Valvula")]
    pub valvula: Option<String>,
    #[serde(rename = "Variedad")]
    pub variedad: Option<String>,
    #[serde(rename = "Breeder")]
    pub breeder: Option<String>,
    #[serde(rename = "Programa")]
    pub programa: Option<String>,
    #[serde(rename = "Kg_SAP")]
    pub kg_sap: Option<f64>,
    #[serde(rename = "Kg_Lun")]
    pub kg_lun: Option<f64>,
    #[serde(rename = "Kg_Mar")]
    pub kg_mar: Option<f64>,
    #[serde(rename = "Kg_Mie")]
    pub kg_mie: Option<f64>,
    #[serde(rename = "Kg_Jue")]
    pub kg_jue: Option<f64>,
    #[serde(rename = "Kg_Vie")]
    pub kg_vie: Option<f64>,
    #[serde(rename = "Kg_Sab")]
    pub kg_sab: Option<f64>,
    #[serde(rename = "Ha_Ruta")]
    pub ha_ruta: Option<f64>,
    #[serde(rename = "Area_Ref")]
    pub area_ref: Option<f64>,
    #[serde(rename = "Avance_Pct")]
    pub avance_pct: Option<f64>,
    #[serde(rename = "Rend_SAP_Ruta")]
    pub rend_sap_ruta: Option<f64>,
    #[serde(rename = "Dia_Ruta")]
    pub dia_ruta: Option<String>,
    #[serde(rename = "Dia_SAP")]
    pub dia_sap: Option<String>,
    #[serde(rename = "Dia_Real")]
    pub dia_real: Option<String>,
    #[serde(rename = "Estado_Conciliacion")]
    pub estado_conciliacion: Option<String>,
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct RutaPasadaRow {
    #[serde(rename = "Campana")]
    pub campana: Option<i32>,
    #[serde(rename = "Semana")]
    pub semana: Option<i32>,
    #[serde(rename = "Num_Pasada")]
    pub num_pasada: Option<i32>,
    pub codigo_norm: Option<String>,
    #[serde(rename = "Ha_Ruta")]
    pub ha_ruta: Option<f64>,
    #[serde(rename = "Kg_Ruta")]
    pub kg_ruta: Option<f64>,
    #[serde(rename = "Dia_Ruta")]
    pub dia_ruta: Option<String>,
    pub cells_str: Option<String>,
    #[serde(default)]
    pub kg_dias: Option<[f64; 6]>,
    #[serde(default)]
    pub ha_dias: Option<[f64; 6]>,
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct ConteoRow {
    #[serde(rename = "Campana")]
    pub campana: Option<i32>,
    #[serde(rename = "Semana")]
    pub semana: Option<i32>,
    #[serde(rename = "Modulo")]
    pub modulo: Option<String>,
    #[serde(rename = "Turno")]
    pub turno: Option<String>,
    #[serde(rename = "Valvula")]
    pub valvula: Option<String>,
    pub codigo_norm: Option<String>,
    #[serde(rename = "Variedad")]
    pub variedad: Option<String>,
    #[serde(rename = "Breeder")]
    pub breeder: Option<String>,
    #[serde(rename = "Programa")]
    pub programa: Option<String>,
    #[serde(rename = "Boton_Pl")]
    pub boton_pl: Option<f64>,
    #[serde(rename = "Flor_Pl")]
    pub flor_pl: Option<f64>,
    #[serde(rename = "Verde_Pl")]
    pub verde_pl: Option<f64>,
    #[serde(rename = "Fase1_Pl")]
    pub fase1_pl: Option<f64>,
    #[serde(rename = "Fase2_Pl")]
    pub fase2_pl: Option<f64>,
    #[serde(rename = "Crema_Pl")]
    pub crema_pl: Option<f64>,
    #[serde(rename = "Madura_Pl")]
    pub madura_pl: Option<f64>,
    #[serde(rename = "Total_Floral_Pl")]
    pub total_floral_pl: Option<f64>,
    #[serde(rename = "Total_Fruto_Pl")]
    pub total_fruto_pl: Option<f64>,
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct FrecuenciaRow {
    #[serde(rename = "Campana")]
    pub campana: Option<i32>,
    #[serde(rename = "Semana")]
    pub semana: Option<i32>,
    pub codigo_norm: Option<String>,
    #[serde(rename = "Modulo")]
    pub modulo: Option<String>,
    #[serde(rename = "Turno")]
    pub turno: Option<String>,
    #[serde(rename = "Valvula")]
    pub valvula: Option<String>,
    #[serde(rename = "Variedad")]
    pub variedad: Option<String>,
    #[serde(rename = "Breeder")]
    pub breeder: Option<String>,
    #[serde(rename = "Programa")]
    pub programa: Option<String>,
    #[serde(rename = "Frec_Dias")]
    pub frec_dias: Option<f64>,
    #[serde(rename = "Kg")]
    pub kg: Option<f64>,
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct MaduracionDiasRow {
    #[serde(rename = "Modulo")]
    pub modulo: Option<String>,
    #[serde(rename = "Variedad")]
    pub variedad: Option<String>,
    #[serde(rename = "Breeder")]
    pub breeder: Option<String>,
    #[serde(rename = "Programa")]
    pub programa: Option<String>,
    #[serde(rename = "Dias_Maduracion")]
    pub dias_maduracion: Option<f64>,
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct ClimaRow {
    #[serde(rename = "Semana")]
    pub semana: Option<i32>,
    #[serde(rename = "Zona")]
    pub zona: Option<String>,
    #[serde(rename = "Variable")]
    pub variable: Option<String>,
    #[serde(rename = "Valor")]
    pub valor: Option<f64>,
    #[serde(rename = "Media_Hist")]
    pub media_hist: Option<f64>,
    #[serde(rename = "Delta_Hist")]
    pub delta_hist: Option<f64>,
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct FrecuenciaObjRow {
    #[serde(rename = "Modulo")]
    pub modulo: Option<String>,
    #[serde(rename = "Variedad")]
    pub variedad: Option<String>,
    #[serde(rename = "Breeder")]
    pub breeder: Option<String>,
    #[serde(rename = "Programa")]
    pub programa: Option<String>,
    #[serde(rename = "Frec_Obj")]
    pub frec_obj: Option<f64>,
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct EvalConteoRow {
    #[serde(rename = "Semana")]
    pub semana: Option<i32>,
    #[serde(rename = "Dia")]
    pub dia: Option<String>,
    #[serde(rename = "Fecha")]
    pub fecha: Option<String>,
    #[serde(rename = "Fecha_Subida_dt")]
    pub fecha_subida_dt: Option<String>,
    #[serde(rename = "DNI")]
    pub dni: Option<String>,
    #[serde(rename = "Nombres", default)]
    pub nombres: Option<String>,
    #[serde(rename = "Modulo")]
    pub modulo: Option<String>,
    #[serde(rename = "Turno")]
    pub turno: Option<String>,
    #[serde(rename = "Valvula")]
    pub valvula: Option<String>,
    pub codigo_norm: Option<String>,
    #[serde(rename = "Variedad")]
    pub variedad: Option<String>,
    #[serde(rename = "Breeder")]
    pub breeder: Option<String>,
    #[serde(rename = "Programa")]
    pub programa: Option<String>,
    #[serde(rename = "Tipo_Eval")]
    pub tipo_eval: Option<String>,
    #[serde(rename = "Plantas_Eval")]
    pub plantas_eval: Option<f64>,
    #[serde(rename = "Botones_n")]
    pub botones_n: Option<f64>,
    #[serde(rename = "Flores_n")]
    pub flores_n: Option<f64>,
    #[serde(rename = "Total_Floral_n")]
    pub total_floral_n: Option<f64>,
    #[serde(rename = "Pequenas_n")]
    pub pequenas_n: Option<f64>,
    #[serde(rename = "Verdes_n")]
    pub verdes_n: Option<f64>,
    #[serde(rename = "Fase1_n")]
    pub fase1_n: Option<f64>,
    #[serde(rename = "Fase2_n")]
    pub fase2_n: Option<f64>,
    #[serde(rename = "Cremas_n")]
    pub cremas_n: Option<f64>,
    #[serde(rename = "Maduras_n")]
    pub maduras_n: Option<f64>,
    #[serde(rename = "Cosech_n")]
    pub cosech_n: Option<f64>,
    #[serde(rename = "Yemas_n")]
    pub yemas_n: Option<f64>,
    #[serde(rename = "Org_Pl")]
    pub org_pl: Option<f64>,
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct EvalErrorRow {
    #[serde(rename = "Semana_Num", default)]
    pub semana_num: Option<i32>,
    #[serde(rename = "DNI", default)]
    pub dni: Option<String>,
    #[serde(rename = "Nombres", default)]
    pub nombres: Option<String>,
    #[serde(rename = "Modulo", default)]
    pub modulo: Option<String>,
    #[serde(rename = "Turno", default)]
    pub turno: Option<i32>,
    #[serde(rename = "Valvula", default)]
    pub valvula: Option<i32>,
    #[serde(rename = "VARIEDAD", default)]
    pub variedad: Option<String>,
    #[serde(rename = "Punto", default)]
    pub punto: Option<i32>,
    #[serde(rename = "Labor", default)]
    pub labor: Option<String>,
    #[serde(rename = "Categoria_Error", default)]
    pub categoria_error: Option<String>,
    #[serde(rename = "Estado_Error", default)]
    pub estado_error: Option<String>,
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct ProgConteoRow {
    #[serde(rename = "Semana")]
    pub semana: Option<i32>,
    #[serde(rename = "Modulo")]
    pub modulo: Option<String>,
    #[serde(rename = "Turno")]
    pub turno: Option<String>,
    #[serde(rename = "Valvula")]
    pub valvula: Option<String>,
    pub codigo_norm: Option<String>,
    #[serde(rename = "Variedad")]
    pub variedad: Option<String>,
    #[serde(rename = "Breeder")]
    pub breeder: Option<String>,
    #[serde(rename = "Programa")]
    pub programa: Option<String>,
    #[serde(rename = "Labor")]
    pub labor: Option<String>,
    #[serde(rename = "Dia_Prog")]
    pub dia_prog: Option<String>,
    #[serde(rename = "Fecha_Prog")]
    pub fecha_prog: Option<String>,
    #[serde(rename = "Tiene_Equipo", default)]
    pub tiene_equipo: Option<bool>,
    #[serde(rename = "Equipo", default)]
    pub equipo: Option<String>,
    #[serde(rename = "Lider_Modulo", default)]
    pub lider_modulo: Option<String>,
    #[serde(rename = "Trabajador", default)]
    pub trabajador: Option<String>,
    #[serde(rename = "Puntos_Prog", default)]
    pub puntos_prog: Option<f64>,
    #[serde(rename = "Muestras_Prog", default)]
    pub muestras_prog: Option<f64>,
    #[serde(rename = "Muestra_Prog", default)]
    pub muestra_prog: Option<String>,
    #[serde(rename = "DNI_Prog", default)]
    pub dni_prog: Option<String>,
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct CurvaMaduracionRow {
    #[serde(rename = "Campaign")]
    pub campaign: Option<i32>,
    #[serde(rename = "Modulo_Raw")]
    pub modulo_raw: Option<String>,
    pub state: Option<String>,
    pub trial_start_week: Option<i32>,
    pub sojourn_days: Option<f64>,
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct GroupGeomLabel {
    pub grp_key: String,
    pub grp_lbl: String,
    pub lng: f64,
    pub lat: f64,
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct GroupGeomEntry {
    #[serde(default)]
    pub poly_features: Vec<serde_json::Value>,
    #[serde(default)]
    pub labels: Vec<GroupGeomLabel>,
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct DashboardBundle {
    #[serde(default)]
    pub meta: BundleMeta,
    #[serde(default)]
    pub kmz_benchmark: KmzBenchmark,
    #[serde(default)]
    pub kmz_meta: Vec<KmzMetaRow>,
    #[serde(default)]
    pub catalogo: Vec<CatalogoRow>,
    #[serde(default)]
    pub cosecha: Vec<CosechaRow>,
    #[serde(default)]
    pub proyecciones: Vec<ProyeccionRow>,
    #[serde(default)]
    pub ajustes_ediciones: Vec<AjusteEdicionRow>,
    #[serde(default)]
    pub ajustes_valvula: Vec<AjusteValvulaRow>,
    #[serde(default)]
    pub conciliacion: Vec<ConciliacionRow>,
    #[serde(default)]
    pub ruta_pasadas: Vec<RutaPasadaRow>,
    #[serde(default)]
    pub conteo: Vec<ConteoRow>,
    #[serde(default)]
    pub frecuencia: Vec<FrecuenciaRow>,
    #[serde(default)]
    pub frecuencia_obj: Vec<FrecuenciaObjRow>,
    #[serde(default)]
    pub maduracion_dias: Vec<MaduracionDiasRow>,
    #[serde(default)]
    pub curvas_maduracion: Vec<CurvaMaduracionRow>,
    #[serde(default)]
    pub clima: Vec<ClimaRow>,
    #[serde(default)]
    pub eval_conteo: Vec<EvalConteoRow>,
    #[serde(default)]
    pub prog_conteo: Vec<ProgConteoRow>,
    #[serde(default)]
    pub eval_errores: Vec<EvalErrorRow>,
    #[serde(default)]
    pub group_geoms: HashMap<String, GroupGeomEntry>,
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct FilterState {
    pub semana: Option<i32>,
    #[serde(default)]
    pub programas: Vec<String>,
    #[serde(default)]
    pub modulos: Vec<String>,
    #[serde(default)]
    pub turnos: Vec<String>,
    #[serde(default)]
    pub valvulas: Vec<String>,
    #[serde(default)]
    pub variedades: Vec<String>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ChoiceItem {
    pub value: String,
    pub label: String,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct CascadeOptions {
    pub programas: Vec<ChoiceItem>,
    pub modulos: Vec<String>,
    pub turnos: Vec<String>,
    pub valvulas: Vec<String>,
    pub variedades: Vec<String>,
    pub valvulas_activas: usize,
    pub total_valvulas: usize,
    pub ha_activas: f64,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct DashboardBootstrap {
    pub meta: BundleMeta,
    pub kmz_benchmark: KmzBenchmark,
    pub options: CascadeOptions,
    pub load_ms: u128,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ResumenRequest {
    pub filters: FilterState,
    pub capa: String,
    pub modo_ruta: String,
    pub pasada: i32,
    #[serde(default)]
    pub group_by: Vec<String>,
    #[serde(default)]
    pub escenario_id: Option<String>,
    #[serde(default)]
    pub dia_filtro: Option<String>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ResumenKpis {
    pub semana: i32,
    pub kg_proyeccion: f64,
    pub kg_real: f64,
    pub ha_ruta: f64,
    pub ha_total: f64,
    pub avance_pct: f64,
    pub rend_kgha: Option<f64>,
    pub cumplimiento_pct: Option<f64>,
    pub kg_ajuste: Option<f64>,
    pub ha_ajuste: Option<f64>,
    pub avance_ajuste_pct: Option<f64>,
    pub rend_ajuste_kgha: Option<f64>,
    pub delta_ajuste_pct: Option<f64>,
    pub ultimo_escenario_nombre: Option<String>,
    pub escenario_activo_id: Option<String>,
    pub dia_desde_escenario: Option<String>,
    pub n_escenarios: usize,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct EscenarioItem {
    pub escenario_id: String,
    pub escenario_nombre: String,
    pub fecha: String,
    pub dia_desde: Option<String>,
    pub tiene_valvulas: bool,
    pub total_ajustado_kg: f64,
    pub kg_pendiente: f64,
    pub delta_vs_proy_pct: Option<f64>,
    pub delta_vs_real_pct: Option<f64>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct DiaBadge {
    pub dia: String,
    pub color: String,
    pub kg: f64,
    #[serde(default)]
    pub ha: f64,
    pub n_valvulas: usize,
    #[serde(default)]
    pub es_proyectado: bool,
    #[serde(default)]
    pub es_campo: bool,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct DiaComparativo {
    pub dia: String,
    pub es_campo: bool,
    pub real_kg: f64,
    pub real_ha: f64,
    pub real_valvulas: usize,
    pub proy_kg: f64,
    pub proy_ha: f64,
    pub proy_valvulas: usize,
    pub avance_ha_pct: Option<f64>,
    pub avance_kg_pct: Option<f64>,
    pub escenario_nombre: Option<String>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct MapStyleEntry {
    pub fill: String,
    pub op: f64,
    pub dim: bool,
    #[serde(default)]
    pub hide: bool,
    pub cells: Option<Vec<String>>,
    pub html: String,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct MapPayload {
    pub use_cells: bool,
    pub styles: HashMap<String, MapStyleEntry>,
    pub legend: serde_json::Value,
    pub focus_idxs: Vec<String>,
    pub group_overlay: Option<serde_json::Value>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct MiniCurvaPoint {
    pub semana: i32,
    pub label: String,
    pub proy_t: Option<f64>,
    pub real_t: Option<f64>,
    pub aj_t: Option<f64>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ResumenViewResponse {
    pub kpis: ResumenKpis,
    pub barra_dias: Vec<DiaBadge>,
    pub dia_comparativo: Option<DiaComparativo>,
    pub map_payload: MapPayload,
    pub escenarios: Vec<EscenarioItem>,
    pub mini_curva: Vec<MiniCurvaPoint>,
    pub compute_ms: u128,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ValvulaAjusteItem {
    pub escenario_nombre: String,
    pub fecha: String,
    pub kg_pend: f64,
    pub total_est: f64,
    pub diff_pct: Option<f64>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ValvulaDetail {
    pub id: String,
    pub modulo: String,
    pub turno: String,
    pub valvula: String,
    pub variedad: String,
    pub breeder: String,
    pub area_ha: f64,
    pub kg_proy: f64,
    pub kg_real: f64,
    pub avance_pct: f64,
    pub flor_pl: Option<f64>,
    pub ajustes: Vec<ValvulaAjusteItem>,
}
