use serde::{Deserialize, Deserializer, Serialize};

/// Deserializa cualquier valor JSON (string, number, null) a Option<String> limpio.
pub fn de_opt_string<'de, D>(deserializer: D) -> Result<Option<String>, D::Error>
where
    D: Deserializer<'de>,
{
    let val = Option::<serde_json::Value>::deserialize(deserializer)?;
    Ok(match val {
        None | Some(serde_json::Value::Null) => None,
        Some(serde_json::Value::String(s)) => {
            let t = s.trim().to_string();
            if t.is_empty() || t.eq_ignore_ascii_case("NA") {
                None
            } else {
                Some(t)
            }
        }
        Some(serde_json::Value::Number(n)) => {
            if let Some(i) = n.as_i64() {
                Some(i.to_string())
            } else if let Some(f) = n.as_f64() {
                if (f - f.round()).abs() < 1e-9 {
                    Some((f.round() as i64).to_string())
                } else {
                    Some(format!("{:.1}", f))
                }
            } else {
                Some(n.to_string())
            }
        }
        Some(serde_json::Value::Bool(b)) => Some(if b { "true" } else { "false" }.to_string()),
        Some(other) => Some(other.to_string()),
    })
}

/// Deserializa cualquier valor JSON (number, numeric string, null) a Option<f64>.
pub fn de_opt_f64<'de, D>(deserializer: D) -> Result<Option<f64>, D::Error>
where
    D: Deserializer<'de>,
{
    let val = Option::<serde_json::Value>::deserialize(deserializer)?;
    Ok(match val {
        None | Some(serde_json::Value::Null) => None,
        Some(serde_json::Value::Number(n)) => n.as_f64().filter(|x| x.is_finite()),
        Some(serde_json::Value::String(s)) => s
            .trim()
            .replace(',', ".")
            .parse::<f64>()
            .ok()
            .filter(|x| x.is_finite()),
        _ => None,
    })
}

/// Deserializa cualquier valor JSON a Option<i32>.
pub fn de_opt_i32<'de, D>(deserializer: D) -> Result<Option<i32>, D::Error>
where
    D: Deserializer<'de>,
{
    let f = de_opt_f64(deserializer)?;
    Ok(f.map(|x| x.round() as i32))
}

/// Fila de la Base de Datos de Conteo de Fruta (esquema estándar ACP de 34 columnas).
#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct ConteoBdRow {
    #[serde(rename = "Año", default, deserialize_with = "de_opt_i32")]
    pub anio: Option<i32>,
    #[serde(rename = "Semana", default, deserialize_with = "de_opt_string")]
    pub semana: Option<String>,
    #[serde(rename = "Dia", default, deserialize_with = "de_opt_string")]
    pub dia: Option<String>,
    #[serde(rename = "Fecha", default, deserialize_with = "de_opt_string")]
    pub fecha: Option<String>,
    #[serde(rename = "Evaluación Fecha", default, deserialize_with = "de_opt_string")]
    pub evaluacion_fecha: Option<String>,
    #[serde(rename = "Fecha Subida", default, deserialize_with = "de_opt_string")]
    pub fecha_subida: Option<String>,
    #[serde(rename = "DNI", default, deserialize_with = "de_opt_string")]
    pub dni: Option<String>,
    #[serde(rename = "Nombres", default, deserialize_with = "de_opt_string")]
    pub nombres: Option<String>,
    #[serde(rename = "Modulo", default, deserialize_with = "de_opt_string")]
    pub modulo: Option<String>,
    #[serde(rename = "Turno", default, deserialize_with = "de_opt_i32")]
    pub turno: Option<i32>,
    #[serde(rename = "Valvula", default, deserialize_with = "de_opt_i32")]
    pub valvula: Option<i32>,
    #[serde(rename = "VARIEDAD", default, deserialize_with = "de_opt_string")]
    pub variedad: Option<String>,
    #[serde(rename = "Punto", default, deserialize_with = "de_opt_i32")]
    pub punto: Option<i32>,
    #[serde(rename = "Tipo de Evaluación", default, deserialize_with = "de_opt_string")]
    pub tipo_evaluacion: Option<String>,
    #[serde(rename = "Botones Florales", default, deserialize_with = "de_opt_f64")]
    pub botones_florales: Option<f64>,
    #[serde(rename = "Flores", default, deserialize_with = "de_opt_f64")]
    pub flores: Option<f64>,
    #[serde(rename = "Bayas Pequeñas", default, deserialize_with = "de_opt_f64")]
    pub bayas_pequenas: Option<f64>,
    #[serde(rename = "Bayas Grandes Verdes", default, deserialize_with = "de_opt_f64")]
    pub bayas_grandes_verdes: Option<f64>,
    #[serde(rename = "Fase 1", default, deserialize_with = "de_opt_f64")]
    pub fase_1: Option<f64>,
    #[serde(rename = "Fase 2", default, deserialize_with = "de_opt_f64")]
    pub fase_2: Option<f64>,
    #[serde(rename = "Bayas Cremas", default, deserialize_with = "de_opt_f64")]
    pub bayas_cremas: Option<f64>,
    #[serde(rename = "Bayas Maduras", default, deserialize_with = "de_opt_f64")]
    pub bayas_maduras: Option<f64>,
    #[serde(rename = "Bayas Cosechables", default, deserialize_with = "de_opt_f64")]
    pub bayas_cosechables: Option<f64>,
    #[serde(rename = "Yemas Hinchadas", default, deserialize_with = "de_opt_f64")]
    pub yemas_hinchadas: Option<f64>,
    #[serde(rename = "Plantas Productivas", default, deserialize_with = "de_opt_f64")]
    pub plantas_productivas: Option<f64>,
    #[serde(rename = "Plantas No Productivas", default, deserialize_with = "de_opt_f64")]
    pub plantas_no_productivas: Option<f64>,
    #[serde(rename = "Muestra", default, deserialize_with = "de_opt_f64")]
    pub muestra: Option<f64>,
    #[serde(rename = "Observación", default, deserialize_with = "de_opt_string")]
    pub observacion: Option<String>,
    #[serde(rename = "TOTAL ORGANOS", default, deserialize_with = "de_opt_f64")]
    pub total_organos: Option<f64>,
    #[serde(rename = "Total plantas", default, deserialize_with = "de_opt_f64")]
    pub total_plantas: Option<f64>,
    #[serde(rename = "MFLORES", default, deserialize_with = "de_opt_string")]
    pub mflores: Option<String>,
    #[serde(rename = "MFASES", default, deserialize_with = "de_opt_string")]
    pub mfases: Option<String>,
    #[serde(rename = "CONCATENAR", default, deserialize_with = "de_opt_string")]
    pub concatenar: Option<String>,
    #[serde(rename = "ESTADO", default, deserialize_with = "de_opt_string")]
    pub estado: Option<String>,
    /// Identificador interno de fila para edición directa en UI (no se exporta al Excel).
    #[serde(skip_serializing_if = "Option::is_none", default)]
    pub row_id: Option<usize>,
    /// Flag interno para distinguir lote subido vs histórico consolidado.
    #[serde(skip_serializing_if = "Option::is_none", default)]
    pub origen_lote: Option<bool>,
}

impl ConteoBdRow {
    pub fn es_flores(&self) -> bool {
        self.tipo_evaluacion
            .as_deref()
            .map(|s| s.to_lowercase().contains("flor"))
            .unwrap_or(false)
    }

    pub fn labor_norm(&self) -> &'static str {
        if self.es_flores() {
            "Conteo de Flores"
        } else {
            "Conteo de Fases"
        }
    }

    pub fn semana_num(&self) -> Option<i32> {
        if let Some(ref s) = self.semana {
            let digits: String = s.chars().filter(|c| c.is_ascii_digit()).collect();
            if let Ok(v) = digits.parse::<i32>() {
                if (1..=53).contains(&v) {
                    return Some(v);
                }
            }
        }
        if let Some(ref f) = self.fecha {
            if let Ok(d) = chrono::NaiveDate::parse_from_str(f.trim(), "%Y-%m-%d") {
                use chrono::Datelike;
                return Some(d.iso_week().week() as i32);
            }
        }
        None
    }

    pub fn modulo_norm(&self) -> String {
        crate::norm::normalizar_modulo_acp(
            self.modulo.as_deref().unwrap_or(""),
            self.turno,
        )
    }

    pub fn recalcular_derivados(&mut self) {
        // Regla ACP: TOTAL ORGANOS suma exactamente 8 columnas (Botones Florales .. Bayas Maduras),
        // excluyendo Bayas Cosechables y Yemas Hinchadas.
        let sum_organos = self.botones_florales.unwrap_or(0.0)
            + self.flores.unwrap_or(0.0)
            + self.bayas_pequenas.unwrap_or(0.0)
            + self.bayas_grandes_verdes.unwrap_or(0.0)
            + self.fase_1.unwrap_or(0.0)
            + self.fase_2.unwrap_or(0.0)
            + self.bayas_cremas.unwrap_or(0.0)
            + self.bayas_maduras.unwrap_or(0.0);
        self.total_organos = Some(sum_organos);

        let pp = self.plantas_productivas.unwrap_or(0.0);
        let pnp = self.plantas_no_productivas.unwrap_or(0.0);
        self.total_plantas = Some(pp + pnp);

        let m_str = self
            .muestra
            .map(|v| {
                if (v - v.round()).abs() < 1e-6 {
                    (v.round() as i64).to_string()
                } else {
                    format!("{}", v)
                }
            })
            .unwrap_or_else(|| "0".to_string());
        if self.es_flores() {
            self.mflores = Some(m_str);
            self.mfases = Some("0".to_string());
        } else {
            self.mflores = Some("0".to_string());
            self.mfases = Some(m_str);
        }

        let mod_s = self.modulo_norm();
        let tur_s = self.turno.map(|t| t.to_string()).unwrap_or_default();
        let val_s = self.valvula.map(|v| v.to_string()).unwrap_or_default();
        let var_s = self.variedad.as_deref().unwrap_or("").trim().to_uppercase();
        self.concatenar = Some(format!("{}{}{}{}", mod_s, tur_s, val_s, var_s));
        if self.estado.as_deref().unwrap_or("").is_empty() {
            self.estado = Some("Cerrado".to_string());
        }
    }
}

/// Fila de Programación Semanal Consolidada (21 columnas).
#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct ProgramacionRow {
    #[serde(rename = "Semana", default, deserialize_with = "de_opt_string")]
    pub semana: Option<String>,
    #[serde(rename = "Semana_Num", default, deserialize_with = "de_opt_i32")]
    pub semana_num: Option<i32>,
    #[serde(rename = "Hoja", default, deserialize_with = "de_opt_string")]
    pub hoja: Option<String>,
    #[serde(rename = "Modulo", default, deserialize_with = "de_opt_string")]
    pub modulo: Option<String>,
    #[serde(rename = "Turno", default, deserialize_with = "de_opt_i32")]
    pub turno: Option<i32>,
    #[serde(rename = "Valvula", default, deserialize_with = "de_opt_i32")]
    pub valvula: Option<i32>,
    #[serde(rename = "Variedad", default, deserialize_with = "de_opt_string")]
    pub variedad: Option<String>,
    #[serde(rename = "Labor", default, deserialize_with = "de_opt_string")]
    pub labor: Option<String>,
    #[serde(rename = "Puntos_Programados", default, deserialize_with = "de_opt_i32")]
    pub puntos_programados: Option<i32>,
    #[serde(rename = "Muestras_Programadas", default, deserialize_with = "de_opt_i32")]
    pub muestras_programadas: Option<i32>,
    #[serde(rename = "Muestra_Programada", default, deserialize_with = "de_opt_string")]
    pub muestra_programada: Option<String>,
    #[serde(rename = "DNI_o_Codigo", default, deserialize_with = "de_opt_string")]
    pub dni_o_codigo: Option<String>,
    #[serde(rename = "Dia_Programado", default, deserialize_with = "de_opt_string")]
    pub dia_programado: Option<String>,
    #[serde(rename = "Fecha_Programada", default, deserialize_with = "de_opt_string")]
    pub fecha_programada: Option<String>,
    #[serde(rename = "Fill_RGB", default, deserialize_with = "de_opt_string")]
    pub fill_rgb: Option<String>,
    #[serde(rename = "Lider_Modulo", default, deserialize_with = "de_opt_string")]
    pub lider_modulo: Option<String>,
    #[serde(rename = "Origen", default, deserialize_with = "de_opt_string")]
    pub origen: Option<String>,
    #[serde(rename = "Cargo", default, deserialize_with = "de_opt_string")]
    pub cargo: Option<String>,
    #[serde(rename = "Equipo", default, deserialize_with = "de_opt_string")]
    pub equipo: Option<String>,
    #[serde(rename = "Tiene_Equipo", default)]
    pub tiene_equipo: Option<bool>,
    #[serde(rename = "Trabajador", default, deserialize_with = "de_opt_string")]
    pub trabajador: Option<String>,
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct ProgMetaRow {
    #[serde(rename = "Semana_Num", default, deserialize_with = "de_opt_i32")]
    pub semana_num: Option<i32>,
    #[serde(rename = "Archivo", default, deserialize_with = "de_opt_string")]
    pub archivo: Option<String>,
    #[serde(rename = "Mtime", default, deserialize_with = "de_opt_f64")]
    pub mtime: Option<f64>,
    #[serde(rename = "Size", default, deserialize_with = "de_opt_f64")]
    pub size: Option<f64>,
}

#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct ProgramacionesBundle {
    #[serde(default)]
    pub data: Vec<ProgramacionRow>,
    #[serde(default)]
    pub metadatos: Vec<ProgMetaRow>,
    #[serde(default)]
    pub resumen: serde_json::Value,
}

/// Registro inmutable de errores originales y correcciones (20 columnas).
#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct RegistroErrorRow {
    #[serde(rename = "ID_Error", default)]
    pub id_error: String,
    #[serde(rename = "Fecha_Hora_Registro", default)]
    pub fecha_hora_registro: String,
    #[serde(rename = "Semana_Num", default, deserialize_with = "de_opt_i32")]
    pub semana_num: Option<i32>,
    #[serde(rename = "Semana", default)]
    pub semana: String,
    #[serde(rename = "Fecha", default)]
    pub fecha: String,
    #[serde(rename = "DNI", default)]
    pub dni: String,
    #[serde(rename = "Nombres", default)]
    pub nombres: String,
    #[serde(rename = "Modulo", default)]
    pub modulo: String,
    #[serde(rename = "Turno", default, deserialize_with = "de_opt_i32")]
    pub turno: Option<i32>,
    #[serde(rename = "Valvula", default, deserialize_with = "de_opt_i32")]
    pub valvula: Option<i32>,
    #[serde(rename = "VARIEDAD", default)]
    pub variedad: String,
    #[serde(rename = "Punto", default, deserialize_with = "de_opt_i32")]
    pub punto: Option<i32>,
    #[serde(rename = "Labor", default)]
    pub labor: String,
    #[serde(rename = "Categoria_Error", default)]
    pub categoria_error: String,
    #[serde(rename = "Severidad", default)]
    pub severidad: String,
    #[serde(rename = "Detalle_Error_Original", default)]
    pub detalle_error_original: String,
    #[serde(rename = "Valores_Originales", default)]
    pub valores_originales: String,
    #[serde(rename = "Valores_Corregidos", default)]
    pub valores_corregidos: String,
    #[serde(rename = "Observacion_Datos", default)]
    pub observacion_datos: String,
    #[serde(rename = "Estado_Error", default)]
    pub estado_error: String,
}

/// Catálogo de válvulas normalizadas para el Mapa KMZ.
#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct ValvulaCatalogo {
    #[serde(default, deserialize_with = "de_opt_string")]
    pub id: Option<String>,
    #[serde(default, deserialize_with = "de_opt_string")]
    pub codigo: Option<String>,
    #[serde(rename = "Sector", default, deserialize_with = "de_opt_string")]
    pub sector: Option<String>,
    #[serde(rename = "Módulo", default, deserialize_with = "de_opt_string")]
    pub modulo: Option<String>,
    #[serde(rename = "Turno", default, deserialize_with = "de_opt_string")]
    pub turno: Option<String>,
    #[serde(rename = "Válvula", default, deserialize_with = "de_opt_string")]
    pub valvula: Option<String>,
    #[serde(rename = "Variedad", default, deserialize_with = "de_opt_string")]
    pub variedad: Option<String>,
    #[serde(rename = "Grupo", default, deserialize_with = "de_opt_string")]
    pub grupo: Option<String>,
    #[serde(rename = "Área", default, deserialize_with = "de_opt_f64")]
    pub area: Option<f64>,
    #[serde(default, deserialize_with = "de_opt_string")]
    pub codigo_norm: Option<String>,
}

/// Catálogo DNI extraído de las hojas DNI de Programaciones.
#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct DniInfo {
    pub dni: String,
    pub nombre_completo: String,
    pub cargo: String,
    pub modulo_asignado: String,
    pub equipo: String,
    pub tiene_equipo: bool,
}

/// Filtros maestros compartidos por todas las pestañas.
#[derive(Debug, Clone, Serialize, Deserialize, Default)]
pub struct MasterFilters {
    pub semana: Option<i32>,
    pub dia: Option<String>,
    pub modulo: Option<String>,
    pub trabajador: Option<String>,
    pub turno: Option<i32>,
    pub valvula: Option<i32>,
    pub variedad: Option<String>,
    pub labor: Option<String>,
    pub solo_lote: Option<bool>,
    pub umbral_mala_eval: Option<f64>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct BootPayload {
    pub entorno: String,
    pub es_prod: bool,
    pub is_configured: bool,
    pub version: String,
    pub tiene_drive_g: bool,
    pub semana_actual: i32,
    pub semanas_disponibles: Vec<i32>,
    pub total_bd: usize,
    pub total_prog: usize,
    pub total_errores_reg: usize,
    pub texto_corte: String,
    pub texto_corte_corto: String,
    pub lote_activo: Option<LoteInfo>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct LoteInfo {
    pub nombre_archivo: String,
    pub tamano_texto: String,
    pub filas_totales: usize,
    pub filas_nuevas: usize,
    pub filas_duplicadas: usize,
    #[serde(default)]
    pub filas_omitidas_editadas: usize,
    pub semanas: Vec<i32>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct FilterOptionsPayload {
    pub semanas: Vec<i32>,
    pub modulos: Vec<String>,
    pub trabajadores: Vec<TrabajadorOption>,
    pub turnos: Vec<i32>,
    pub valvulas: Vec<i32>,
    pub variedades: Vec<String>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct TrabajadorOption {
    pub value: String,
    pub label: String,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct KpiCard {
    pub label: String,
    pub value: String,
    pub sub: String,
    pub tone: String, // "neutral" | "success" | "warn" | "danger" | "accent"
}

/// Registro completo de una fila eliminada (o reemplazada por cambio de clave) para auditoría, sincronización de borrados en Excel y recuperación.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct RegistroBorradoRow {
    pub id_borrado: String,
    pub fecha_borrado: String,
    pub motivo: String,
    pub clave_bd: String,
    pub sincronizado_excel: bool,
    pub registro: ConteoBdRow,
}

/// Rango min/max de plantas por línea del Censo Final 2026 (excluyendo Hoyos) por (Módulo, Turno, Válvula, Variedad).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct CensoPlantaRango {
    pub modulo: String,
    pub turno: i32,
    pub valvula: i32,
    pub variedad_clave: String,
    pub variedad: String,
    pub min_plantas: f64,
    pub max_plantas: f64,
    pub n_lineas: usize,
}

/// Configuración semanal/diaria de válvulas autorizadas a evaluar Bayas Cosechables.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct CosechableProgItem {
    pub semana: i32,
    pub dia: String,
    pub modulo: String,
    pub turno: i32,
    pub valvula: i32,
    pub variedad: String,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct CosechableCandidato {
    pub modulo: String,
    pub turno: i32,
    pub valvula: i32,
    pub variedad: String,
    pub variedad_clave: String,
    pub programada_cosechable: bool,
    pub tiene_datos_cosechables: bool,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct CosechableProgPayload {
    pub semana: i32,
    pub seleccionados: Vec<CosechableProgItem>,
    pub candidatos_por_dia: std::collections::HashMap<String, Vec<CosechableCandidato>>,
    pub catalogo_valvulas: Vec<CosechableCandidato>,
}
