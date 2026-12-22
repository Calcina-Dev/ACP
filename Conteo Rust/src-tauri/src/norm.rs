use chrono::{Datelike, Duration, FixedOffset, NaiveDate, NaiveDateTime, Utc};

/// Offset fijo de América/Lima (UTC-5, Perú no usa DST).
pub fn lima_offset() -> FixedOffset {
    FixedOffset::west_opt(5 * 3600).unwrap()
}

/// Fecha y hora actual en Lima.
pub fn now_lima() -> NaiveDateTime {
    Utc::now().with_timezone(&lima_offset()).naive_local()
}

/// Semana ISO en curso en horario de Lima.
pub fn obtener_semana_en_curso_lima() -> i32 {
    now_lima().date().iso_week().week() as i32
}

/// Lunes calendario exacto de una semana ISO.
pub fn calcular_lunes_semana_iso(sem_num: i32, anio: Option<i32>) -> NaiveDate {
    let hoy = now_lima().date();
    let anio_ref = anio.unwrap_or_else(|| hoy.iso_week().year());
    let jan4 = NaiveDate::from_ymd_opt(anio_ref, 1, 4).unwrap();
    let wd_offset = jan4.weekday().num_days_from_monday() as i64;
    let lunes_sem1 = jan4 - Duration::days(wd_offset);
    let sem_clamped = sem_num.max(1) as i64;
    lunes_sem1 + Duration::days((sem_clamped - 1) * 7)
}

/// Normalización de módulos ACP (preserva submódulos 9.1/9.2, 11.1/11.2, 13.1/13.2, 14.1/14.2).
pub fn normalizar_modulo_acp(modulo: &str, turno: Option<i32>) -> String {
    let mut s = modulo.trim().to_uppercase();
    if let Some(rest) = s.strip_prefix('M') {
        s = rest.trim().to_string();
    }
    if let Some(base) = s.strip_suffix(".0") {
        s = base.to_string();
    }
    let t = turno.unwrap_or(-1);
    match s.as_str() {
        "13" if (1..=9).contains(&t) => "13.1".to_string(),
        "13" if t >= 10 => "13.2".to_string(),
        "14" if (1..=8).contains(&t) => "14.1".to_string(),
        "14" if t >= 9 => "14.2".to_string(),
        "9" if (1..=11).contains(&t) => "9.2".to_string(),
        "9" if t >= 12 => "9.1".to_string(),
        "11" if (1..=12).contains(&t) => "11.1".to_string(),
        "11" if t >= 13 => "11.2".to_string(),
        _ => s,
    }
}

/// Limpieza robusta de nombre de módulo (elimina "Total", formatea números limpios).
pub fn limpiar_modulo_texto(mod_raw: &str) -> Option<String> {
    let s = mod_raw.trim();
    if s.is_empty() || s.to_lowercase().starts_with("total") {
        return None;
    }
    if let Ok(num) = s.replace(',', ".").parse::<f64>() {
        if num.is_finite() {
            let red = (num * 10.0).round() / 10.0;
            if (red - num.round()).abs() < 1e-5 {
                return Some((num.round() as i64).to_string());
            } else {
                return Some(format!("{:.1}", red));
            }
        }
    }
    Some(s.to_string())
}

/// Orden natural de módulos (ej. "1", "2", "9.1", "9.2", "10", "11.1").
pub fn modulo_sort_key(m: &str) -> (f64, String) {
    let clean = m.trim().trim_start_matches(['M', 'm']);
    match clean.parse::<f64>() {
        Ok(v) => (v, m.to_string()),
        Err(_) => (9999.0, m.to_string()),
    }
}

/// Mapeo de nombre de día a número (Lunes=1 .. Domingo=7).
pub fn map_dia_a_num(dia: &str) -> Option<i32> {
    let d = dia.trim().to_lowercase();
    if d.starts_with("lun") {
        Some(1)
    } else if d.starts_with("mar") {
        Some(2)
    } else if d.starts_with("mi") {
        Some(3)
    } else if d.starts_with("jue") {
        Some(4)
    } else if d.starts_with("vie") {
        Some(5)
    } else if d.starts_with("s") && d.contains("b") {
        Some(6)
    } else if d.starts_with("dom") {
        Some(7)
    } else {
        None
    }
}

pub fn num_a_dia_es(num: u32) -> &'static str {
    match num {
        1 => "Lunes",
        2 => "Martes",
        3 => "Miércoles",
        4 => "Jueves",
        5 => "Viernes",
        6 => "Sábado",
        _ => "Domingo",
    }
}

/// Normaliza día en español a forma canónica.
pub fn normalizar_dia_es(dia: &str) -> Option<&'static str> {
    map_dia_a_num(dia).map(|n| num_a_dia_es(n as u32))
}

/// Clasificador de color RGB a día (fallback si el color no está en la leyenda de la hoja).
pub fn clasificar_color_dia(fill_hex: Option<&str>, fecha_lunes: NaiveDate) -> (&'static str, NaiveDate, &'static str) {
    let Some(raw) = fill_hex else {
        return ("Viernes", fecha_lunes + Duration::days(4), "#94A3B8");
    };
    let mut hex = raw.trim().trim_start_matches('#').to_uppercase();
    if hex.len() == 8 {
        hex = hex[2..8].to_string();
    }
    if hex.len() != 6 {
        return ("Viernes", fecha_lunes + Duration::days(4), "#94A3B8");
    }
    let r = u8::from_str_radix(&hex[0..2], 16).ok();
    let g = u8::from_str_radix(&hex[2..4], 16).ok();
    let b = u8::from_str_radix(&hex[4..6], 16).ok();
    let (Some(r), Some(g), Some(b)) = (r, g, b) else {
        return ("Viernes", fecha_lunes + Duration::days(4), "#94A3B8");
    };
    if r > 240 && g > 240 && b > 240 {
        return ("Viernes", fecha_lunes + Duration::days(4), "#94A3B8");
    }
    if g > r && g > b {
        return ("Lunes", fecha_lunes, "#34A853");
    }
    if r > 200 && g > 150 && b < 100 {
        return ("Martes", fecha_lunes + Duration::days(1), "#FBBC04");
    }
    if r > 180 && g < 100 && b < 100 {
        return ("Miércoles", fecha_lunes + Duration::days(2), "#EA4335");
    }
    if b > r && b > 180 {
        return ("Jueves", fecha_lunes + Duration::days(3), "#4285F4");
    }
    ("Lunes", fecha_lunes, "#34A853")
}

/// Parsea textos de muestra programada como "1 de 6 PL", "2 de 8 PL".
/// Devuelve (puntos_programados, muestras_programadas, texto_limpio).
/// Si la celda está vacía o sin formato válido, devuelve (None, None, None) — nunca inventa 2.
pub fn parsear_muestra_programacion(txt: Option<&str>) -> (Option<i32>, Option<i32>, Option<String>) {
    let Some(raw) = txt else {
        return (None, None, None);
    };
    let clean = raw.trim();
    if clean.is_empty() {
        return (None, None, None);
    }
    let lower = clean.to_lowercase();
    if let Some(pos_de) = lower.find("de") {
        let left = lower[..pos_de].trim();
        let right = lower[pos_de + 2..].trim();
        let right_digits: String = right.chars().take_while(|c| c.is_ascii_digit()).collect();
        if let (Ok(p), Ok(m)) = (left.parse::<i32>(), right_digits.parse::<i32>()) {
            if (1..=9).contains(&p) {
                return (Some(p), Some(m), Some(clean.to_string()));
            }
        }
    }
    (None, None, None)
}

/// Extrae fecha YYYY-MM-DD desde strings variados ("2026-04-06", "06/04/2026", "2026-04-06 14:22:00", serial Excel).
pub fn extraer_solo_fecha(raw: &str) -> Option<NaiveDate> {
    let s = raw.trim();
    if s.is_empty() || s.eq_ignore_ascii_case("NA") {
        return None;
    }
    // Tomar parte de fecha antes de espacio o 'T'
    let date_part = s.split([' ', 'T']).next().unwrap_or(s);
    if let Ok(d) = NaiveDate::parse_from_str(date_part, "%Y-%m-%d") {
        return Some(d);
    }
    if let Ok(d) = NaiveDate::parse_from_str(date_part, "%d/%m/%Y") {
        return Some(d);
    }
    if let Ok(d) = NaiveDate::parse_from_str(date_part, "%Y/%m/%d") {
        return Some(d);
    }
    if let Ok(d) = NaiveDate::parse_from_str(date_part, "%d-%m-%Y") {
        return Some(d);
    }
    // Serial numérico de Excel (base 1899-12-30)
    if let Ok(serial) = s.parse::<f64>() {
        if serial > 30000.0 && serial < 70000.0 {
            let base = NaiveDate::from_ymd_opt(1899, 12, 30)?;
            return Some(base + Duration::days(serial.floor() as i64));
        }
    }
    None
}

/// Parsea fecha y hora de subida ("YYYY-MM-DD HH:MM:SS" o "DD/MM/YYYY HH:MM:SS").
pub fn parsear_fecha_hora_subida(raw: &str) -> Option<NaiveDateTime> {
    let s = raw.trim();
    if s.is_empty() || s.eq_ignore_ascii_case("NA") {
        return None;
    }
    for fmt in [
        "%Y-%m-%d %H:%M:%S",
        "%Y-%m-%d %H:%M",
        "%Y-%m-%dT%H:%M:%S",
        "%d/%m/%Y %H:%M:%S",
        "%d/%m/%Y %H:%M",
    ] {
        if let Ok(dt) = NaiveDateTime::parse_from_str(s, fmt) {
            return Some(dt);
        }
    }
    if let Some(d) = extraer_solo_fecha(s) {
        return d.and_hms_opt(0, 0, 0);
    }
    None
}

/// Texto de corte de auditoría ACP (regla 6:30 pm).
pub fn obtener_texto_corte_auditoria(sem_eval: Option<i32>, sem_actual: i32) -> (String, String) {
    let ahora = now_lima();
    let sem_e = sem_eval.unwrap_or(sem_actual);
    if sem_e < sem_actual {
        return (
            format!("Semana cerrada (Sem {} · Lun–Vie completos)", sem_e),
            format!("Sem {} cerrada", sem_e),
        );
    }
    if sem_e > sem_actual {
        return (
            format!("Semana futura (Sem {} · aún sin corte)", sem_e),
            format!("Sem {} futura", sem_e),
        );
    }
    let wd = ahora.date().weekday().num_days_from_monday() + 1; // 1=Lun .. 7=Dom
    let hhmm = ahora.format("%H:%M").to_string();
    let dia_nm = num_a_dia_es(wd);
    let paso_corte = ahora.time() >= chrono::NaiveTime::from_hms_opt(18, 30, 0).unwrap();
    if wd >= 6 {
        (
            format!("Sem {} · Corte semanal completo (Lun–Vie)", sem_e),
            format!("Sem {} · Lun–Vie", sem_e),
        )
    } else if paso_corte {
        (
            format!("Sem {} · Corte hasta {} 18:30 (actual {})", sem_e, dia_nm, hhmm),
            format!("Corte {} 18:30", dia_nm),
        )
    } else if wd == 1 {
        (
            format!("Sem {} · En curso ({} {} · cierre 18:30)", sem_e, dia_nm, hhmm),
            format!("{} en curso", dia_nm),
        )
    } else {
        let dia_prev = num_a_dia_es(wd - 1);
        (
            format!("Sem {} · Corte vencido hasta {} (hoy {} {} · cierre 18:30)", sem_e, dia_prev, dia_nm, hhmm),
            format!("Hasta {} (hoy {})", dia_prev, dia_nm),
        )
    }
}

/// Clave única de fila BD para deduplicación y consolidación incremental.
/// Normaliza `Evaluación Fecha` a `%Y-%m-%d %H:%M:%S` cuando es parseable para que
/// distintos formatos de fecha (ej. `22/12/2026 10:13:42` vs `2026-12-22 10:13:42` vs serial Excel)
/// produzcan exactamente la misma clave.
pub fn generar_clave_conteo_bd(row: &crate::models::ConteoBdRow) -> String {
    let f = row.fecha.as_deref().unwrap_or("").trim();
    let ev_raw = row.evaluacion_fecha.as_deref().unwrap_or("").trim();
    let ev_f = parsear_fecha_hora_subida(ev_raw)
        .map(|dt| dt.format("%Y-%m-%d %H:%M:%S").to_string())
        .unwrap_or_else(|| ev_raw.to_string());
    let dni = row.dni.as_deref().unwrap_or("").trim();
    let mod_s = row.modulo_norm();
    let tur = row.turno.map(|v| v.to_string()).unwrap_or_default();
    let val = row.valvula.map(|v| v.to_string()).unwrap_or_default();
    let pto = row.punto.map(|v| v.to_string()).unwrap_or_default();
    let lab = row.labor_norm();
    format!("{}|{}|{}|{}|{}|{}|{}|{}", f, ev_f, dni, mod_s, tur, val, pto, lab)
}

/// Normaliza una clave BD ya guardada (ej. en `papelera_borrados`) al mismo formato canónico.
pub fn normalizar_clave_conteo_bd_str(clave: &str) -> String {
    let parts: Vec<&str> = clave.split('|').collect();
    if parts.len() != 8 {
        return clave.trim().to_string();
    }
    let ev_f = parsear_fecha_hora_subida(parts[1].trim())
        .map(|dt| dt.format("%Y-%m-%d %H:%M:%S").to_string())
        .unwrap_or_else(|| parts[1].trim().to_string());
    format!(
        "{}|{}|{}|{}|{}|{}|{}|{}",
        parts[0].trim(),
        ev_f,
        parts[2].trim(),
        parts[3].trim(),
        parts[4].trim(),
        parts[5].trim(),
        parts[6].trim(),
        parts[7].trim()
    )
}

/// Clave única de error original para el registro inmutable.
pub fn generar_id_error_unico(
    sem_num: i32,
    modulo: &str,
    turno: i32,
    valvula: i32,
    punto: i32,
    labor: &str,
    dni: &str,
    cat_err: &str,
) -> String {
    format!(
        "S{}|{}|{}|{}|P{}|{}|{}|{}",
        sem_num,
        modulo.trim(),
        turno,
        valvula,
        punto,
        labor.trim(),
        dni.trim(),
        cat_err.trim()
    )
}

/// Cuantil tipo 7 de R (interpolación lineal estándar `stats::quantile(..., type = 7)`).
pub fn quantile_type7(sorted: &[f64], p: f64) -> Option<f64> {
    if sorted.is_empty() {
        return None;
    }
    if sorted.len() == 1 {
        return Some(sorted[0]);
    }
    let p = p.clamp(0.0, 1.0);
    let h = (sorted.len() - 1) as f64 * p;
    let lo = h.floor() as usize;
    let hi = h.ceil() as usize;
    if lo == hi {
        Some(sorted[lo])
    } else {
        let frac = h - (lo as f64);
        Some(sorted[lo] + frac * (sorted[hi] - sorted[lo]))
    }
}

/// Formatea tamaño de archivo en B / KB / MB.
pub fn formatear_tamano_archivo(bytes: u64) -> String {
    if bytes < 1024 {
        format!("{} B", bytes)
    } else if bytes < 1024 * 1024 {
        format!("{:.1} KB", bytes as f64 / 1024.0)
    } else {
        format!("{:.2} MB", bytes as f64 / (1024.0 * 1024.0))
    }
}

/// Homologación exacta de 13 códigos legacy `M-T-V` contra el mapa KMZ (paridad 1:1 con `app.R:52-70`).
pub fn homologar_codigo_mapa_acp(codigo_norm: &str) -> String {
    let c = codigo_norm.trim().to_uppercase();
    match c.as_str() {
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
        _ => c,
    }
}

/// Normaliza nombre de variedad para comparación contra catálogo KMZ / programación.
pub fn normalizar_variedad_clave(v: &str) -> String {
    let base = v.split('(').next().unwrap_or(v);
    base.chars()
        .filter(|c| c.is_alphanumeric())
        .collect::<String>()
        .to_uppercase()
}
