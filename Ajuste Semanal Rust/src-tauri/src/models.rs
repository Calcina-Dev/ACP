use serde::{Deserialize, Serialize};

fn de_opt_string<'de, D>(deserializer: D) -> Result<String, D::Error>
where
    D: serde::Deserializer<'de>,
{
    let v = Option::<serde_json::Value>::deserialize(deserializer)?;
    Ok(match v {
        None | Some(serde_json::Value::Null) => String::new(),
        Some(serde_json::Value::String(s)) => s,
        Some(other) => other.to_string(),
    })
}

fn de_f64_or_zero<'de, D>(deserializer: D) -> Result<f64, D::Error>
where
    D: serde::Deserializer<'de>,
{
    let v = Option::<serde_json::Value>::deserialize(deserializer)?;
    Ok(match v {
        Some(serde_json::Value::Number(n)) => n.as_f64().unwrap_or(0.0),
        Some(serde_json::Value::String(s)) => s.trim().parse::<f64>().unwrap_or(0.0),
        _ => 0.0,
    })
}

fn de_i32_or_zero<'de, D>(deserializer: D) -> Result<i32, D::Error>
where
    D: serde::Deserializer<'de>,
{
    let v = Option::<serde_json::Value>::deserialize(deserializer)?;
    Ok(match v {
        Some(serde_json::Value::Number(n)) => n.as_i64().unwrap_or(0) as i32,
        Some(serde_json::Value::String(s)) => s.trim().parse::<i32>().unwrap_or(0),
        _ => 0,
    })
}

fn de_bool_or_false<'de, D>(deserializer: D) -> Result<bool, D::Error>
where
    D: serde::Deserializer<'de>,
{
    let v = Option::<serde_json::Value>::deserialize(deserializer)?;
    Ok(match v {
        Some(serde_json::Value::Bool(b)) => b,
        Some(serde_json::Value::String(s)) => matches!(s.to_lowercase().as_str(), "true" | "1" | "si"),
        Some(serde_json::Value::Number(n)) => n.as_i64().unwrap_or(0) != 0,
        _ => false,
    })
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct BundleMeta {
    #[serde(default, deserialize_with = "de_opt_string")]
    pub generado_en: String,
    #[serde(default, deserialize_with = "de_opt_string")]
    pub fuente_rdata: String,
    #[serde(default, deserialize_with = "de_opt_string")]
    pub fecha_rdata: String,
    #[serde(default)]
    pub n_cosecha: usize,
    #[serde(default)]
    pub n_proyecciones: usize,
    #[serde(default)]
    pub n_valvulas: usize,
    #[serde(default)]
    pub n_rutas: usize,
    #[serde(default)]
    pub n_hist_oficial: usize,
    #[serde(default)]
    pub n_conteo_floral: usize,
    #[serde(default)]
    pub n_conteo_fruta: usize,
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct CosechaRow {
    #[serde(rename = "Campana", default, deserialize_with = "de_opt_string")]
    pub campana: String,
    #[serde(rename = "Semana", default, deserialize_with = "de_i32_or_zero")]
    pub semana: i32,
    #[serde(rename = "Dia_Sem", default, deserialize_with = "de_opt_string")]
    pub dia_sem: String,
    #[serde(rename = "Wday_Idx", default, deserialize_with = "de_i32_or_zero")]
    pub wday_idx: i32,
    #[serde(rename = "Sector", default, deserialize_with = "de_opt_string")]
    pub sector: String,
    #[serde(rename = "Modulo", default, deserialize_with = "de_opt_string")]
    pub modulo: String,
    #[serde(rename = "Turno", default, deserialize_with = "de_opt_string")]
    pub turno: String,
    #[serde(rename = "Valvula", default, deserialize_with = "de_opt_string")]
    pub valvula: String,
    #[serde(rename = "Variedad", default, deserialize_with = "de_opt_string")]
    pub variedad: String,
    #[serde(rename = "Tipo_Cosecha", default, deserialize_with = "de_opt_string")]
    pub tipo_cosecha: String,
    #[serde(rename = "Es_Testblock", default, deserialize_with = "de_bool_or_false")]
    pub es_testblock: bool,
    #[serde(rename = "Kg_Total", default, deserialize_with = "de_f64_or_zero")]
    pub kg_total: f64,
    #[serde(rename = "Area", default, deserialize_with = "de_f64_or_zero")]
    pub area: f64,
    #[serde(rename = "Fecha", default, deserialize_with = "de_opt_string")]
    pub fecha: String,
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct ProyeccionRow {
    #[serde(rename = "Campana", default, deserialize_with = "de_opt_string")]
    pub campana: String,
    #[serde(rename = "Semana", default, deserialize_with = "de_i32_or_zero")]
    pub semana: i32,
    #[serde(rename = "Version", default, deserialize_with = "de_opt_string")]
    pub version: String,
    #[serde(rename = "Sector", default, deserialize_with = "de_opt_string")]
    pub sector: String,
    #[serde(rename = "Modulo", default, deserialize_with = "de_opt_string")]
    pub modulo: String,
    #[serde(rename = "Turno", default, deserialize_with = "de_opt_string")]
    pub turno: String,
    #[serde(rename = "Variedad", default, deserialize_with = "de_opt_string")]
    pub variedad: String,
    #[serde(rename = "Proyeccion", default, deserialize_with = "de_f64_or_zero")]
    pub proyeccion: f64,
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct ValvulaRow {
    #[serde(default, deserialize_with = "de_opt_string")]
    pub id: String,
    #[serde(default, deserialize_with = "de_opt_string")]
    pub codigo: String,
    #[serde(default, deserialize_with = "de_opt_string")]
    pub codigo_norm: String,
    #[serde(rename = "Sector", default, deserialize_with = "de_opt_string")]
    pub sector: String,
    #[serde(rename = "Modulo", default, deserialize_with = "de_opt_string")]
    pub modulo: String,
    #[serde(rename = "Turno", default, deserialize_with = "de_opt_string")]
    pub turno: String,
    #[serde(rename = "Valvula", default, deserialize_with = "de_opt_string")]
    pub valvula: String,
    #[serde(rename = "Variedad", default, deserialize_with = "de_opt_string")]
    pub variedad: String,
    #[serde(rename = "Grupo", default, deserialize_with = "de_opt_string")]
    pub grupo: String,
    #[serde(rename = "Area", default, deserialize_with = "de_f64_or_zero")]
    pub area: f64,
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct RutaRow {
    #[serde(rename = "Campana", default, deserialize_with = "de_opt_string")]
    pub campana: String,
    #[serde(rename = "Semana", default, deserialize_with = "de_i32_or_zero")]
    pub semana: i32,
    #[serde(rename = "Tipo_Registro", default, deserialize_with = "de_opt_string")]
    pub tipo_registro: String,
    #[serde(default, deserialize_with = "de_opt_string")]
    pub id: String,
    #[serde(default, deserialize_with = "de_opt_string")]
    pub codigo: String,
    #[serde(default, deserialize_with = "de_opt_string")]
    pub codigo_norm: String,
    #[serde(rename = "Sector", default, deserialize_with = "de_opt_string")]
    pub sector: String,
    #[serde(rename = "Modulo", default, deserialize_with = "de_opt_string")]
    pub modulo: String,
    #[serde(rename = "Turno", default, deserialize_with = "de_opt_string")]
    pub turno: String,
    #[serde(rename = "Variedad", default, deserialize_with = "de_opt_string")]
    pub variedad: String,
    #[serde(rename = "Area", default, deserialize_with = "de_f64_or_zero")]
    pub area: f64,
    #[serde(rename = "Num_Pasada", default, deserialize_with = "de_i32_or_zero")]
    pub num_pasada: i32,
    #[serde(rename = "Ha_Lunes", default, deserialize_with = "de_f64_or_zero")]
    pub ha_lunes: f64,
    #[serde(rename = "Ha_Martes", default, deserialize_with = "de_f64_or_zero")]
    pub ha_martes: f64,
    #[serde(rename = "Ha_Miercoles", default, deserialize_with = "de_f64_or_zero")]
    pub ha_miercoles: f64,
    #[serde(rename = "Ha_Jueves", default, deserialize_with = "de_f64_or_zero")]
    pub ha_jueves: f64,
    #[serde(rename = "Ha_Viernes", default, deserialize_with = "de_f64_or_zero")]
    pub ha_viernes: f64,
    #[serde(rename = "Ha_Sabado", default, deserialize_with = "de_f64_or_zero")]
    pub ha_sabado: f64,
    #[serde(rename = "Ha_Total_Prog", default, deserialize_with = "de_f64_or_zero")]
    pub ha_total_prog: f64,
    #[serde(rename = "Kg_Lunes", default, deserialize_with = "de_f64_or_zero")]
    pub kg_lunes: f64,
    #[serde(rename = "Kg_Martes", default, deserialize_with = "de_f64_or_zero")]
    pub kg_martes: f64,
    #[serde(rename = "Kg_Miercoles", default, deserialize_with = "de_f64_or_zero")]
    pub kg_miercoles: f64,
    #[serde(rename = "Kg_Jueves", default, deserialize_with = "de_f64_or_zero")]
    pub kg_jueves: f64,
    #[serde(rename = "Kg_Viernes", default, deserialize_with = "de_f64_or_zero")]
    pub kg_viernes: f64,
    #[serde(rename = "Kg_Sabado", default, deserialize_with = "de_f64_or_zero")]
    pub kg_sabado: f64,
    #[serde(rename = "Kg_Total_Prog", default, deserialize_with = "de_f64_or_zero")]
    pub kg_total_prog: f64,
    #[serde(default, deserialize_with = "de_opt_string")]
    pub cells_str: String,
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct HistOficialRow {
    #[serde(rename = "Campana", default, deserialize_with = "de_opt_string")]
    pub campana: String,
    #[serde(rename = "Semana", default, deserialize_with = "de_i32_or_zero")]
    pub semana: i32,
    #[serde(rename = "Pasada", default, deserialize_with = "de_i32_or_zero")]
    pub pasada: i32,
    #[serde(rename = "Sector", default, deserialize_with = "de_opt_string")]
    pub sector: String,
    #[serde(rename = "Modulo", default, deserialize_with = "de_opt_string")]
    pub modulo: String,
    #[serde(rename = "Turno", default, deserialize_with = "de_opt_string")]
    pub turno: String,
    #[serde(rename = "Codigo_Valv", default, deserialize_with = "de_opt_string")]
    pub codigo_valv: String,
    #[serde(rename = "Variedad", default, deserialize_with = "de_opt_string")]
    pub variedad: String,
    #[serde(rename = "Area_Ha", default, deserialize_with = "de_f64_or_zero")]
    pub area_ha: f64,
    #[serde(rename = "Kg_Lunes", default, deserialize_with = "de_f64_or_zero")]
    pub kg_lunes: f64,
    #[serde(rename = "Kg_Martes", default, deserialize_with = "de_f64_or_zero")]
    pub kg_martes: f64,
    #[serde(rename = "Kg_Miercoles", default, deserialize_with = "de_f64_or_zero")]
    pub kg_miercoles: f64,
    #[serde(rename = "Kg_Jueves", default, deserialize_with = "de_f64_or_zero")]
    pub kg_jueves: f64,
    #[serde(rename = "Kg_Viernes", default, deserialize_with = "de_f64_or_zero")]
    pub kg_viernes: f64,
    #[serde(rename = "Kg_Sabado", default, deserialize_with = "de_f64_or_zero")]
    pub kg_sabado: f64,
    #[serde(rename = "Ha_Lunes", default, deserialize_with = "de_f64_or_zero")]
    pub ha_lunes: f64,
    #[serde(rename = "Ha_Martes", default, deserialize_with = "de_f64_or_zero")]
    pub ha_martes: f64,
    #[serde(rename = "Ha_Miercoles", default, deserialize_with = "de_f64_or_zero")]
    pub ha_miercoles: f64,
    #[serde(rename = "Ha_Jueves", default, deserialize_with = "de_f64_or_zero")]
    pub ha_jueves: f64,
    #[serde(rename = "Ha_Viernes", default, deserialize_with = "de_f64_or_zero")]
    pub ha_viernes: f64,
    #[serde(rename = "Ha_Sabado", default, deserialize_with = "de_f64_or_zero")]
    pub ha_sabado: f64,
    #[serde(rename = "Kg_Total_Sem", default, deserialize_with = "de_f64_or_zero")]
    pub kg_total_sem: f64,
    #[serde(rename = "Ha_Total_Sem", default, deserialize_with = "de_f64_or_zero")]
    pub ha_total_sem: f64,
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct TratamientoRow {
    #[serde(rename = "Campana", default, deserialize_with = "de_opt_string")]
    pub campana: String,
    #[serde(rename = "Modulo", default, deserialize_with = "de_opt_string")]
    pub modulo: String,
    #[serde(rename = "Tratamiento", default, deserialize_with = "de_opt_string")]
    pub tratamiento: String,
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct CurvaMaduracionRow {
    #[serde(rename = "Campaign", default, deserialize_with = "de_i32_or_zero")]
    pub campaign: i32,
    #[serde(default, deserialize_with = "de_opt_string")]
    pub module: String,
    #[serde(default, deserialize_with = "de_opt_string")]
    pub variant: String,
    #[serde(default, deserialize_with = "de_i32_or_zero")]
    pub trial_start_week: i32,
    #[serde(default, deserialize_with = "de_opt_string")]
    pub state: String,
    #[serde(default, deserialize_with = "de_f64_or_zero")]
    pub sojourn_days: f64,
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct ConteoFloralRow {
    #[serde(rename = "Campana", default, deserialize_with = "de_opt_string")]
    pub campana: String,
    #[serde(rename = "Semana", default, deserialize_with = "de_i32_or_zero")]
    pub semana: i32,
    #[serde(rename = "Modulo", default, deserialize_with = "de_opt_string")]
    pub modulo: String,
    #[serde(rename = "Turno", default, deserialize_with = "de_opt_string")]
    pub turno: String,
    #[serde(rename = "Variedad", default, deserialize_with = "de_opt_string")]
    pub variedad: String,
    #[serde(rename = "Boton", default, deserialize_with = "de_f64_or_zero")]
    pub boton: f64,
    #[serde(rename = "Flor", default, deserialize_with = "de_f64_or_zero")]
    pub flor: f64,
    #[serde(rename = "Pequena", default, deserialize_with = "de_f64_or_zero")]
    pub pequena: f64,
    #[serde(rename = "Verde", default, deserialize_with = "de_f64_or_zero")]
    pub verde: f64,
    #[serde(rename = "Fase1", default, deserialize_with = "de_f64_or_zero")]
    pub fase1: f64,
    #[serde(rename = "Fase2", default, deserialize_with = "de_f64_or_zero")]
    pub fase2: f64,
    #[serde(rename = "Crema", default, deserialize_with = "de_f64_or_zero")]
    pub crema: f64,
    #[serde(rename = "Madura", default, deserialize_with = "de_f64_or_zero")]
    pub madura: f64,
    #[serde(rename = "MuestraF", default, deserialize_with = "de_f64_or_zero")]
    pub muestra_f: f64,
    #[serde(rename = "MuestraC", default, deserialize_with = "de_f64_or_zero")]
    pub muestra_c: f64,
    #[serde(rename = "Carga_Floral", default, deserialize_with = "de_f64_or_zero")]
    pub carga_floral: f64,
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct ConteoFrutaRow {
    #[serde(rename = "Campana", default, deserialize_with = "de_opt_string")]
    pub campana: String,
    #[serde(rename = "Semana", default, deserialize_with = "de_i32_or_zero")]
    pub semana: i32,
    #[serde(rename = "Version", default, deserialize_with = "de_opt_string")]
    pub version: String,
    #[serde(rename = "Sector", default, deserialize_with = "de_opt_string")]
    pub sector: String,
    #[serde(rename = "Modulo", default, deserialize_with = "de_opt_string")]
    pub modulo: String,
    #[serde(rename = "Turno", default, deserialize_with = "de_opt_string")]
    pub turno: String,
    #[serde(rename = "Variedad", default, deserialize_with = "de_opt_string")]
    pub variedad: String,
    #[serde(rename = "Sem_Conteo", default, deserialize_with = "de_i32_or_zero")]
    pub sem_conteo: i32,
    #[serde(rename = "Verdes_Pl", default, deserialize_with = "de_f64_or_zero")]
    pub verdes_pl: f64,
    #[serde(rename = "Fase1_Pl", default, deserialize_with = "de_f64_or_zero")]
    pub fase1_pl: f64,
    #[serde(rename = "Fase2_Pl", default, deserialize_with = "de_f64_or_zero")]
    pub fase2_pl: f64,
    #[serde(rename = "Cremas_Pl", default, deserialize_with = "de_f64_or_zero")]
    pub cremas_pl: f64,
    #[serde(rename = "Maduras_Pl", default, deserialize_with = "de_f64_or_zero")]
    pub maduras_pl: f64,
    #[serde(rename = "Kg_Sem1", default, deserialize_with = "de_f64_or_zero")]
    pub kg_sem1: f64,
    #[serde(rename = "Kg_Sem2", default, deserialize_with = "de_f64_or_zero")]
    pub kg_sem2: f64,
    #[serde(rename = "Kg_Sem3", default, deserialize_with = "de_f64_or_zero")]
    pub kg_sem3: f64,
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct HomologadoRow {
    #[serde(rename = "Campaña", alias = "Campana", default, deserialize_with = "de_opt_string")]
    pub campana: String,
    #[serde(rename = "Semana", default, deserialize_with = "de_i32_or_zero")]
    pub semana: i32,
    #[serde(rename = "Sector", default, deserialize_with = "de_opt_string")]
    pub sector: String,
    #[serde(rename = "Módulo", alias = "Modulo", default, deserialize_with = "de_opt_string")]
    pub modulo: String,
    #[serde(rename = "Codigo_SAP_Original", default, deserialize_with = "de_opt_string")]
    pub codigo_sap_original: String,
    #[serde(rename = "Codigo_Mapa", default, deserialize_with = "de_opt_string")]
    pub codigo_mapa: String,
    #[serde(rename = "Turno_SAP", default, deserialize_with = "de_opt_string")]
    pub turno_sap: String,
    #[serde(rename = "Turno_Mapa", default, deserialize_with = "de_opt_string")]
    pub turno_mapa: String,
    #[serde(rename = "Valvula", default, deserialize_with = "de_opt_string")]
    pub valvula: String,
    #[serde(rename = "Variedad", default, deserialize_with = "de_opt_string")]
    pub variedad: String,
    #[serde(rename = "Kg_Homologados", default, deserialize_with = "de_f64_or_zero")]
    pub kg_homologados: f64,
    #[serde(rename = "Dias_SAP", default, deserialize_with = "de_opt_string")]
    pub dias_sap: String,
    #[serde(rename = "Motivo", default, deserialize_with = "de_opt_string")]
    pub motivo: String,
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct ClimaRow {
    #[serde(rename = "Zona", default, deserialize_with = "de_opt_string")]
    pub zona: String,
    #[serde(rename = "Variable", default, deserialize_with = "de_opt_string")]
    pub variable: String,
    #[serde(rename = "AñoISO", alias = "AnioISO", default, deserialize_with = "de_i32_or_zero")]
    pub anio_iso: i32,
    #[serde(rename = "Semana", default, deserialize_with = "de_i32_or_zero")]
    pub semana: i32,
    #[serde(rename = "Valor", default, deserialize_with = "de_f64_or_zero")]
    pub valor: f64,
    #[serde(rename = "Media_Hist", default, deserialize_with = "de_f64_or_zero")]
    pub media_hist: f64,
    #[serde(rename = "Delta_Hist", default, deserialize_with = "de_f64_or_zero")]
    pub delta_hist: f64,
}

// =============================================================================
// ESTADO PERSISTENTE (Ediciones, Ajuste de Válvulas, Escenarios, Parámetros)
// =============================================================================

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct EdicionManual {
    #[serde(alias = "Campana", default, deserialize_with = "de_opt_string")]
    pub campana: String,
    #[serde(alias = "Semana", default, deserialize_with = "de_i32_or_zero")]
    pub semana: i32,
    #[serde(alias = "Sector", default, deserialize_with = "de_opt_string")]
    pub sector: String,
    #[serde(alias = "Modulo", default, deserialize_with = "de_opt_string")]
    pub modulo: String,
    #[serde(alias = "Turno", default, deserialize_with = "de_opt_string")]
    pub turno: String,
    #[serde(alias = "Variedad", default, deserialize_with = "de_opt_string")]
    pub variedad: String,
    #[serde(alias = "Campo", default, deserialize_with = "de_opt_string")]
    pub campo: String, // "Lunes", "Martes", "Miércoles", "Jueves", "Viernes", "Sábado"
    #[serde(alias = "Valor", default, deserialize_with = "de_f64_or_zero")]
    pub valor: f64,
    #[serde(alias = "Fecha_Edicion", default, deserialize_with = "de_opt_string")]
    pub fecha_edicion: String,
    #[serde(alias = "Tipo_Edicion", default, deserialize_with = "de_opt_string")]
    pub tipo_edicion: String, // "manual" | "auto" | "automatico"
    #[serde(alias = "Ha_Asignada", default, deserialize_with = "de_f64_or_zero")]
    pub ha_asignada: f64,
    #[serde(alias = "Ha_Asignada_1ra", default, deserialize_with = "de_f64_or_zero")]
    pub ha_asignada_1ra: f64,
    #[serde(alias = "Kg_Asignado_1ra", default, deserialize_with = "de_f64_or_zero")]
    pub kg_asignado_1ra: f64,
    #[serde(alias = "Ha_Asignada_2da", default, deserialize_with = "de_f64_or_zero")]
    pub ha_asignada_2da: f64,
    #[serde(alias = "Kg_Asignado_2da", default, deserialize_with = "de_f64_or_zero")]
    pub kg_asignado_2da: f64,
    #[serde(alias = "Motivo_Ajuste", default, deserialize_with = "de_opt_string")]
    pub motivo_ajuste: String,
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct AjusteValvula {
    #[serde(alias = "Campana", default, deserialize_with = "de_opt_string")]
    pub campana: String,
    #[serde(alias = "Semana", default, deserialize_with = "de_i32_or_zero")]
    pub semana: i32,
    #[serde(default, deserialize_with = "de_opt_string")]
    pub id: String,
    #[serde(default, deserialize_with = "de_opt_string")]
    pub codigo: String,
    #[serde(alias = "Sector", default, deserialize_with = "de_opt_string")]
    pub sector: String,
    #[serde(alias = "Modulo", default, deserialize_with = "de_opt_string")]
    pub modulo: String,
    #[serde(alias = "Turno", default, deserialize_with = "de_opt_string")]
    pub turno: String,
    #[serde(alias = "Variedad", default, deserialize_with = "de_opt_string")]
    pub variedad: String,
    #[serde(alias = "Dia_Asignado", default, deserialize_with = "de_opt_string")]
    pub dia_asignado: String,
    #[serde(alias = "Kg_Asignado", default, deserialize_with = "de_f64_or_zero")]
    pub kg_asignado: f64,
    #[serde(alias = "Ha_Asignada", default, deserialize_with = "de_f64_or_zero")]
    pub ha_asignada: f64,
    #[serde(alias = "Num_Pasada", default, deserialize_with = "de_i32_or_zero")]
    pub num_pasada: i32,
    #[serde(alias = "Motivo_Ajuste", default, deserialize_with = "de_opt_string")]
    pub motivo_ajuste: String,
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct Escenario {
    #[serde(default, deserialize_with = "de_opt_string")]
    pub id_escenario: String,
    #[serde(default, deserialize_with = "de_opt_string")]
    pub nombre: String,
    #[serde(default, deserialize_with = "de_opt_string")]
    pub descripcion: String,
    #[serde(default, deserialize_with = "de_opt_string")]
    pub campana: String,
    #[serde(default, deserialize_with = "de_i32_or_zero")]
    pub semana: i32,
    #[serde(default, deserialize_with = "de_opt_string")]
    pub dia_desde: String,
    #[serde(default, deserialize_with = "de_opt_string")]
    pub dia_hasta: String,
    #[serde(default, deserialize_with = "de_f64_or_zero")]
    pub total_kg_ajustados: f64,
    #[serde(default, deserialize_with = "de_f64_or_zero")]
    pub total_kg_real_prev: f64,
    #[serde(default, deserialize_with = "de_f64_or_zero")]
    pub cosecha_ajustada_tot: f64,
    #[serde(default, deserialize_with = "de_i32_or_zero")]
    pub num_turnos: i32,
    #[serde(default, deserialize_with = "de_opt_string")]
    pub fecha_creacion: String,
    #[serde(default, deserialize_with = "de_opt_string")]
    pub fecha_modificacion: String,
    #[serde(default)]
    pub ediciones: Vec<EdicionManual>,
    #[serde(default)]
    pub valvulas: Vec<AjusteValvula>,
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct FrecuenciaMV {
    #[serde(alias = "Modulo", default, deserialize_with = "de_opt_string")]
    pub modulo: String,
    #[serde(alias = "Variedad", default, deserialize_with = "de_opt_string")]
    pub variedad: String,
    #[serde(alias = "Frecuencia_Dias", default, deserialize_with = "de_f64_or_zero")]
    pub frecuencia_dias: f64,
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct MaduracionMV {
    #[serde(alias = "Modulo", default, deserialize_with = "de_opt_string")]
    pub modulo: String,
    #[serde(alias = "Variedad", default, deserialize_with = "de_opt_string")]
    pub variedad: String,
    #[serde(alias = "Dias_Maduracion", default, deserialize_with = "de_f64_or_zero")]
    pub dias_maduracion: f64,
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct MaduracionTurno {
    #[serde(alias = "Modulo", default, deserialize_with = "de_opt_string")]
    pub modulo: String,
    #[serde(alias = "Turno", default, deserialize_with = "de_opt_string")]
    pub turno: String,
    #[serde(alias = "Variedad", default, deserialize_with = "de_opt_string")]
    pub variedad: String,
    #[serde(alias = "Dias_Maduracion", default, deserialize_with = "de_f64_or_zero")]
    pub dias_maduracion: f64,
    #[serde(alias = "Correlacion", default, deserialize_with = "de_f64_or_zero")]
    pub correlacion: f64,
    #[serde(alias = "Fecha_Calibracion", default, deserialize_with = "de_opt_string")]
    pub fecha_calibracion: String,
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct PorcentajeRocio {
    #[serde(alias = "Modulo", default, deserialize_with = "de_opt_string")]
    pub modulo: String,
    #[serde(alias = "Pct_Pasada_Lun", default, deserialize_with = "de_f64_or_zero")]
    pub pct_pasada_lun: f64,
    #[serde(alias = "Pct_Pasada_Mar", default, deserialize_with = "de_f64_or_zero")]
    pub pct_pasada_mar: f64,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct UserState {
    #[serde(default)]
    pub ediciones_manuales: Vec<EdicionManual>,
    #[serde(default)]
    pub ajuste_valvulas: Vec<AjusteValvula>,
    #[serde(default)]
    pub escenarios: Vec<Escenario>,
    #[serde(default)]
    pub frecuencias_mv: Vec<FrecuenciaMV>,
    #[serde(default)]
    pub maduracion_mv: Vec<MaduracionMV>,
    #[serde(default)]
    pub maduracion_turno: Vec<MaduracionTurno>,
    #[serde(default)]
    pub porcentajes_rocio: Vec<PorcentajeRocio>,
    #[serde(default = "default_modo_frec")]
    pub modo_frecuencia: String,
    #[serde(default = "default_sens")]
    pub sensibilidad_floral: f64,
    #[serde(default = "default_umbral")]
    pub umbral_avance: f64,
    #[serde(default = "default_elast")]
    pub elasticidad_frec: f64,
    #[serde(default = "default_true")]
    pub omitir_techo_destrabe: bool,
}

fn default_modo_frec() -> String { "automatico".to_string() }
fn default_sens() -> f64 { 100.0 }
fn default_umbral() -> f64 { 15.0 }
fn default_elast() -> f64 { 70.0 }
fn default_true() -> bool { true }

impl Default for UserState {
    fn default() -> Self {
        Self {
            ediciones_manuales: vec![],
            ajuste_valvulas: vec![],
            escenarios: vec![],
            frecuencias_mv: vec![],
            maduracion_mv: vec![],
            maduracion_turno: vec![],
            porcentajes_rocio: vec![],
            modo_frecuencia: default_modo_frec(),
            sensibilidad_floral: default_sens(),
            umbral_avance: default_umbral(),
            elasticidad_frec: default_elast(),
            omitir_techo_destrabe: true,
        }
    }
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct BundleRoot {
    #[serde(default)]
    pub meta: BundleMeta,
    #[serde(default)]
    pub cosecha: Vec<CosechaRow>,
    #[serde(default)]
    pub proyecciones: Vec<ProyeccionRow>,
    #[serde(default)]
    pub valvulas: Vec<ValvulaRow>,
    #[serde(default)]
    pub rutas: Vec<RutaRow>,
    #[serde(default)]
    pub hist_oficial: Vec<HistOficialRow>,
    #[serde(default)]
    pub tratamientos: Vec<TratamientoRow>,
    #[serde(default)]
    pub curvas_maduracion: Vec<CurvaMaduracionRow>,
    #[serde(default)]
    pub conteo_floral: Vec<ConteoFloralRow>,
    #[serde(default)]
    pub conteo_fruta: Vec<ConteoFrutaRow>,
    #[serde(default)]
    pub homologados: Vec<HomologadoRow>,
    #[serde(default)]
    pub clima: Vec<ClimaRow>,
    #[serde(default)]
    pub state_inicial: UserState,
}

// =============================================================================
// FILTROS Y REQUESTS / RESPONSES DE LA UI
// =============================================================================

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct FilterState {
    pub campana: String,
    pub semana: i32,
    #[serde(default)]
    pub breeder: Vec<String>,
    #[serde(default)]
    pub grupo: Vec<String>,
    #[serde(default)]
    pub modulo: Vec<String>,
    #[serde(default)]
    pub turno: Vec<String>,
    #[serde(default)]
    pub variedad: Vec<String>,
    #[serde(default)]
    pub modo_vista: String, // "real" | "ajustado"
    #[serde(default)]
    pub pasada: String, // "1" | "2" | "todas"
    #[serde(default)]
    pub dia_desde: String,
    #[serde(default)]
    pub dia_hasta: String,
    #[serde(default)]
    pub agrupar_por: Vec<String>,
    #[serde(default)]
    pub escenario_id: String,
    #[serde(default)]
    pub comparar_real: bool,
    #[serde(default)]
    pub enfoque_comp: String,
    #[serde(default)]
    pub termino_comp: String,
    #[serde(default)]
    pub criterio_comp: String,
    #[serde(default)]
    pub metrica_comp: String,
    #[serde(default)]
    pub escenarios_comp: Vec<String>,
    #[serde(default)]
    pub turno_destrabe: String,
    #[serde(default)]
    pub fase_maduracion: String,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct FilterCatalogRow {
    pub campana: String,
    pub breeder: String,
    pub grupo: String,
    pub modulo: String,
    pub turno: String,
    pub variedad: String,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct BootstrapResponse {
    pub meta: BundleMeta,
    pub campanas: Vec<String>,
    pub semanas_por_campana: std::collections::HashMap<String, Vec<i32>>,
    pub default_campana: String,
    pub default_semana: i32,
    pub modulos: Vec<String>,
    pub modulos_por_campana: std::collections::HashMap<String, Vec<String>>,
    pub turnos: Vec<String>,
    pub variedades: Vec<String>,
    pub grupos: Vec<String>,
    pub breeders: Vec<String>,
    pub programas: Vec<String>,
    pub filter_catalog: Vec<FilterCatalogRow>,
    pub parametros: ParametrosDto,
    pub escenarios: Vec<EscenarioMetaDto>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ParametrosDto {
    pub modo_frecuencia: String,
    pub sensibilidad_floral: f64,
    pub umbral_avance: f64,
    pub elasticidad_frec: f64,
    pub omitir_techo_destrabe: bool,
    pub frecuencias_mv: Vec<FrecuenciaMV>,
    pub maduracion_mv: Vec<MaduracionMV>,
    #[serde(default)]
    pub maduracion_turno: Vec<MaduracionTurno>,
    pub porcentajes_rocio: Vec<PorcentajeRocio>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct EscenarioMetaDto {
    pub id_escenario: String,
    pub nombre: String,
    pub descripcion: String,
    pub campana: String,
    pub semana: i32,
    pub dia_desde: String,
    pub dia_hasta: String,
    pub total_kg_ajustados: f64,
    pub total_kg_real_prev: f64,
    pub cosecha_ajustada_tot: f64,
    pub num_turnos: i32,
    pub fecha_creacion: String,
    pub fecha_modificacion: String,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct DetalleTurnoRow {
    pub key: String,
    pub sector: String,
    pub modulo: String,
    pub turno: String,
    pub variedad: String,
    pub var_resumen: String,
    pub tipo: String,
    pub programa: String,
    pub area_ha: f64,
    pub proyeccion_kg: f64,
    pub kg_s1: f64,
    pub rend_s1: f64,
    pub rend_proy: f64,
    pub lunes: f64,
    pub martes: f64,
    pub miercoles: f64,
    pub jueves: f64,
    pub viernes: f64,
    pub sabado: f64,
    pub lunes_origen: String,     // "sap" | "manual" | "auto" | "none"
    pub martes_origen: String,
    pub miercoles_origen: String,
    pub jueves_origen: String,
    pub viernes_origen: String,
    pub sabado_origen: String,
    pub total_sap_kg: f64,
    pub total_ajustado_kg: f64,
    pub diff_vs_proy_kg: f64,
    pub cumplimiento_pct: f64,
    pub ha_recorrida: f64,
    pub ha_real_1ra: f64,
    pub ha_real_2da: f64,
    pub ha_aj_1ra: f64,
    pub ha_aj_2da: f64,
    pub kg_real_1ra: f64,
    pub kg_real_2da: f64,
    pub kg_aj_1ra: f64,
    pub kg_aj_2da: f64,
    pub kgha_real_1ra: Option<f64>,
    pub kgha_real_2da: Option<f64>,
    pub kgha_aj_1ra: Option<f64>,
    pub kgha_aj_2da: Option<f64>,
    pub avance_ha_pct: f64,
    pub rend_real: f64,
    pub rend_ajustado: f64,
    pub factor_floral: f64,
    pub tipo_efecto_floral: String,
    pub factor_frecuencia: f64,
    pub alerta_destrabe: String,
    pub score_destrabe: i32,
    pub motivo_ajuste: String,
    #[serde(default)]
    pub dias_kg_1ra: [f64; 6],
    #[serde(default)]
    pub dias_ha_1ra: [f64; 6],
    #[serde(default)]
    pub dias_kg_2da: [f64; 6],
    #[serde(default)]
    pub dias_ha_2da: [f64; 6],
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct DetalleKpis {
    pub proyeccion_total_kg: f64,
    pub real_sap_total_kg: f64,
    pub real_comercial_kg: f64,
    pub ajustado_total_kg: f64,
    pub diff_vs_proy_kg: f64,
    pub diff_real_proy_kg: f64,
    pub cumplimiento_pct: f64,
    pub real_cump_pct: f64,
    pub area_total_ha: f64,
    pub ha_recorrida: f64,
    pub ha_ajustada: f64,
    pub avance_area_pct: f64,
    pub kg_testblock: f64,
    pub kg_sin_ruta: f64,
    pub kg_desfase_reasig: f64,
    pub kg_real_1ra: f64,
    pub kg_real_2da: f64,
    pub rend_real_1ra: Option<f64>,
    pub rend_real_2da: Option<f64>,
    pub kg_real_prev_aj: f64,
    pub kg_aj_neto: f64,
    pub kg_aj_1ra: f64,
    pub kg_aj_2da: f64,
    pub lbl_real_dias: String,
    pub lbl_aj_dias: String,
    pub num_turnos: usize,
    pub dias_totales: [f64; 6],
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct DetalleViewResponse {
    pub kpis: DetalleKpis,
    pub rows: Vec<DetalleTurnoRow>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct AutoAjusteRequest {
    pub filters: FilterState,
    pub dia_desde: String, // "Miércoles", "Jueves", etc.
    pub dia_hasta: String, // "Sábado"
    #[serde(default)]
    pub sobreescribir_manuales: bool,
    #[serde(default)]
    pub modo_reajuste: bool,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct AutoAjusteResult {
    pub turnos_ajustados: usize,
    pub celdas_escritas: usize,
    pub total_kg_proyectado_dias: f64,
    pub mensaje: String,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct EditCellRequest {
    pub campana: String,
    pub semana: i32,
    pub sector: String,
    pub modulo: String,
    pub turno: String,
    pub variedad: String,
    pub dia: String,
    pub valor: Option<f64>, // None = borrar edición
    pub motivo: Option<String>,
    #[serde(default)]
    pub pasada: Option<i32>,
    #[serde(default)]
    pub ha_asignada: Option<f64>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ResumenGroupRow {
    pub label: String,
    pub area_ha: f64,
    pub proyeccion_kg: f64,
    pub real_sap_kg: f64,
    pub ajustado_kg: f64,
    pub diff_kg: f64,
    pub cumplimiento_pct: f64,
    pub rend_proy: f64,
    pub rend_ajustado: f64,
    pub dias: [f64; 6],
    pub real_dias: [f64; 6],
    pub delta_real_aj_kg: f64,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ResumenViewResponse {
    pub kpis: DetalleKpis,
    pub por_variedad: Vec<ResumenGroupRow>,
    pub por_modulo: Vec<ResumenGroupRow>,
    pub por_modulo_variedad: Vec<ResumenGroupRow>,
    pub por_programa: Vec<ResumenGroupRow>,
    pub por_dia: Vec<DiaResumenRow>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct DiaResumenRow {
    pub dia: String,
    pub sap_kg: f64,
    pub ajustado_kg: f64,
    pub total_kg: f64,
    pub pct_semana: f64,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ComparativoSemanaRow {
    pub semana: i32,
    pub proyeccion_kg: f64,
    pub real_sap_kg: f64,
    pub ajustado_kg: f64,
    pub diff_real_proy_pct: f64,
    pub rend_real: f64,
    pub area_ha: f64,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ComparativoAuditRow {
    pub turno_label: String,
    pub sector: String,
    pub modulo: String,
    pub turno: String,
    pub variedad: String,
    pub tipo: String,
    pub breeder: String,
    pub pasada: String,
    pub area_ha: f64,
    pub ha_campo: f64,
    pub ha_ajustada: f64,
    pub pct_termino: Option<f64>,
    pub kg_proy_oficial: f64,
    pub kg_ajustado: f64,
    pub kg_real: f64,
    pub diferencia_kg: f64,
    pub pct_desvio: Option<f64>,
    pub rend_ajustado: Option<f64>,
    pub rend_real: Option<f64>,
    pub delta_rend: Option<f64>,
    pub motivo_ajuste: String,
    #[serde(default)]
    pub escenarios_kg: std::collections::HashMap<String, f64>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ComparativoViewResponse {
    pub serie_semanal: Vec<ComparativoSemanaRow>,
    pub escenarios: Vec<EscenarioMetaDto>,
    pub por_modulo_s_vs_s1: Vec<ModuloCompRow>,
    pub auditoria: Vec<ComparativoAuditRow>,
    pub audit_kpis: ComparativoAuditKpis,
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct ComparativoAuditKpis {
    pub kg_proy_oficial: f64,
    pub kg_ajustado: f64,
    pub kg_real: f64,
    pub diff_real_aj: f64,
    pub desvio_pct: f64,
    pub precision_pct: f64,
    pub num_filas: usize,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ModuloCompRow {
    pub modulo: String,
    pub kg_s2: f64,
    pub kg_s1: f64,
    pub proy_s: f64,
    pub real_s: f64,
    pub ajustado_s: f64,
    pub var_vs_s1_pct: f64,
    pub var_vs_proy_pct: f64,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct FenologiaSerieRow {
    pub semana: i32,
    pub kg_total: f64,
    pub area_ha: f64,
    pub rend_kg_ha: f64,
    pub boton_pl: f64,
    pub flor_pl: f64,
    pub carga_floral_pl: f64,
    pub verde_pl: f64,
    pub fase12_pl: f64,
    pub crema_madura_pl: f64,
    pub frecuencia_dias: Option<f64>,
    pub rend_ajustado: Option<f64>,
    #[serde(default)]
    pub proyeccion_kg: f64,
    #[serde(default)]
    pub rend_proy: Option<f64>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct FrecuenciaHeatmapRow {
    pub turno_key: String,
    pub modulo: String,
    pub turno: String,
    pub variedad: String,
    pub valores: std::collections::HashMap<i32, f64>,
    pub promedio: f64,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct FloralFactorRow {
    pub modulo: String,
    pub turno: String,
    pub variedad: String,
    pub dias_maduracion: f64,
    pub es_personalizado: bool,
    pub sem_flor: i32,
    pub sem_flor_ant: i32,
    pub nivel_dato: String,
    pub carga_origen: Option<f64>,
    pub carga_anterior: Option<f64>,
    pub delta_floral_pct: f64,
    pub ajuste_floral_pct: f64,
    pub factor_floral: f64,
    pub tipo_efecto: String,
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct FenologiaCardsDto {
    pub turno_label: String,
    pub s1_has_2da: bool,
    pub s1_p1_dias: [f64; 6],
    pub s1_p1_rend: f64,
    pub s1_p2_dias: [f64; 6],
    pub s1_p2_rend: f64,
    pub s1_area_ha: f64,
    pub floral_impacto_pct: f64,
    pub floral_pendiente_pct: f64,
    pub floral_sem_origen: i32,
    pub floral_dias_mad: f64,
    pub floral_calibrado: bool,
    pub floral_tipo_efecto: String,
    pub rend_aplicado_s: f64,
    pub rend_base_s1: f64,
    pub delta_vs_s1_pct: f64,
    pub frec_s1: f64,
    pub frec_s: f64,
    pub delta_frec_pct: f64,
    pub pasada_lbl: String,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct FenologiaGrupoSerie {
    pub label: String,
    pub semanas: Vec<i32>,
    pub kg: Vec<f64>,
    pub rend: Vec<f64>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct FenologiaViewResponse {
    pub serie: Vec<FenologiaSerieRow>,
    #[serde(default)]
    pub series_agrupadas: Vec<FenologiaGrupoSerie>,
    pub factores_florales: Vec<FloralFactorRow>,
    pub clima: Vec<ClimaRow>,
    pub s1_dias: [f64; 6],
    pub sem_previa: i32,
    pub frecuencia_semanas: Vec<i32>,
    pub frecuencia_heatmap: Vec<FrecuenciaHeatmapRow>,
    pub cards: FenologiaCardsDto,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct RutaValvulaDto {
    pub codigo_norm: String,
    pub codigo: String,
    pub sector: String,
    pub modulo: String,
    pub turno: String,
    pub variedad: String,
    pub area_ha: f64,
    pub ha_dias: [f64; 6],
    pub kg_dias: [f64; 6],
    pub ha_total: f64,
    pub kg_total: f64,
    pub kg_sap_total: f64,
    pub dias_activos: String,
    pub estado: String,
    pub cells_str: String,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct RutaViewResponse {
    pub total_valvulas: usize,
    pub valvulas_programadas: usize,
    pub ha_programada: f64,
    pub kg_sap_total: f64,
    pub dia_totales_ha: [f64; 6],
    pub dia_totales_kg: [f64; 6],
    pub valvulas: Vec<RutaValvulaDto>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ConciliacionRow {
    pub codigo_norm: String,
    pub sector: String,
    pub modulo: String,
    pub turno: String,
    pub variedad: String,
    pub area_ha: f64,
    pub ha_total_rc: f64,
    pub kg_total_sap: f64,
    pub detalle_campo: String,
    pub detalle_sap: String,
    pub estado: String,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ConciliacionKpis {
    pub total: usize,
    pub conciliado_ok: usize,
    pub ruta_sin_sap: usize,
    pub ha_sin_sap: f64,
    pub sap_sin_ruta: usize,
    pub kg_sin_ruta: f64,
    pub desfase_dia: usize,
    pub en_proceso_d1: usize,
    pub ha_en_proceso: f64,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ConciliacionViewResponse {
    pub kpis: ConciliacionKpis,
    pub rows: Vec<ConciliacionRow>,
    pub homologados: Vec<HomologadoRow>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct DestrabeRow {
    pub turno_key: String,
    pub mod_base: String,
    pub tur_base: String,
    pub var_base: String,
    pub tipo_base: String,
    pub programa: String,
    pub kg_proy_s: f64,
    pub kg_real_s1: f64,
    pub kg_real_s2: f64,
    pub kg_real_s: f64,
    pub kg_reforecast_1: f64,
    pub verdes_pl: Option<f64>,
    pub f12_pl: Option<f64>,
    pub ratio_verde: Option<f64>,
    pub delta_proy_vs_s1_pct: Option<f64>,
    pub delta_real_s1_s2_pct: Option<f64>,
    pub delta_avanz_conteo: Option<f64>,
    pub delta_verdes_conteo: Option<f64>,
    pub err_s1_pct: Option<f64>,
    pub sesgo_hermanos_s1: Option<f64>,
    pub score_riesgo: i32,
    pub score_sobreproy: i32,
    pub score_efectivo: i32,
    pub nivel_alerta: String,
    pub subtipo_alerta: String,
    pub es_cola_destrabe: bool,
    pub es_sobreproy: bool,
    pub diagnostico: String,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct DestrabeKpis {
    pub total_turnos: usize,
    pub roja_nuevo: usize,
    pub roja_cola: usize,
    pub ambar: usize,
    pub sobreproy: usize,
    pub normal: usize,
    pub kg_proy_en_alerta: f64,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct DestrabeEvolRow {
    pub semana: i32,
    pub fase1: f64,
    pub fase2: f64,
    pub crema_mad: f64,
    pub verdes: f64,
    pub kg_proy: f64,
    pub kg_real: f64,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct DestrabeMadRow {
    pub trial_start_week: i32,
    pub verde: Option<f64>,
    pub fase1: Option<f64>,
    pub verde_f1: Option<f64>,
    pub temp_prom: Option<f64>,
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct DestrabeDiagnosticoDto {
    pub turno_key: String,
    pub modulo: String,
    pub zona_clima: String,
    pub evolucion: Vec<DestrabeEvolRow>,
    pub maduracion: Vec<DestrabeMadRow>,
    pub reforecast: [f64; 4], // [Real S-1, Proy Oficial, Re-Forecast S-1, Real Actual S]
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct DestrabeViewResponse {
    pub kpis: DestrabeKpis,
    pub rows: Vec<DestrabeRow>,
    pub diagnostico: DestrabeDiagnosticoDto,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct EditKgHaRequest {
    pub campana: String,
    pub semana: i32,
    pub sector: String,
    pub modulo: String,
    pub turno: String,
    pub variedad: String,
    pub pasada: i32, // 1 o 2
    pub kgha_nuevo: f64,
    pub dia_desde: String,
    pub dia_hasta: String,
}
