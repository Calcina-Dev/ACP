use std::path::PathBuf;

use base64::Engine;
use chrono::Local;
use rust_xlsxwriter::{Format, Workbook};

use crate::models::{
    ComparativoViewResponse, ConciliacionViewResponse, DestrabeViewResponse, DetalleViewResponse,
    ResumenViewResponse,
};

fn downloads_dir() -> PathBuf {
    dirs::download_dir().unwrap_or_else(|| PathBuf::from("D:/ACP/Ajuste Semanal Rust"))
}

pub fn export_detalle_xlsx(
    sem: i32,
    detalle: &DetalleViewResponse,
    resumen: &ResumenViewResponse,
) -> Result<String, String> {
    let mut wb = Workbook::new();
    let hdr_fmt = Format::new().set_bold().set_background_color(0x1E3A5F).set_font_color(0xFFFFFF);
    let num_fmt = Format::new().set_num_format("#,##0.0");
    let pct_fmt = Format::new().set_num_format("0.0\"%\"");

    // Hoja 1: Detalle Semanal
    let ws = wb.add_worksheet().set_name("Detalle Semanal").map_err(|e| e.to_string())?;
    let cols = [
        "Sector", "Módulo", "Turno", "Variedad", "Tipo", "Programa", "Área (ha)",
        "Proyección (kg)", "S-1 (kg)", "Lunes", "Martes", "Miércoles", "Jueves", "Viernes", "Sábado",
        "SAP Real (kg)", "Total Ajustado (kg)", "Dif vs Proy (kg)", "Cump %", "Avance %",
        "Rend Real", "Rend Ajustado", "Factor Floral", "Alerta Destrabe", "Motivo Ajuste",
    ];
    for (c, h) in cols.iter().enumerate() {
        ws.write_string_with_format(0, c as u16, *h, &hdr_fmt).map_err(|e| e.to_string())?;
    }
    for (i, r) in detalle.rows.iter().enumerate() {
        let row = (i + 1) as u32;
        ws.write_string(row, 0, &r.sector).ok();
        ws.write_string(row, 1, &r.modulo).ok();
        ws.write_string(row, 2, &r.turno).ok();
        ws.write_string(row, 3, &r.variedad).ok();
        ws.write_string(row, 4, &r.tipo).ok();
        ws.write_string(row, 5, &r.programa).ok();
        ws.write_number_with_format(row, 6, r.area_ha, &num_fmt).ok();
        ws.write_number_with_format(row, 7, r.proyeccion_kg, &num_fmt).ok();
        ws.write_number_with_format(row, 8, r.kg_s1, &num_fmt).ok();
        ws.write_number_with_format(row, 9, r.lunes, &num_fmt).ok();
        ws.write_number_with_format(row, 10, r.martes, &num_fmt).ok();
        ws.write_number_with_format(row, 11, r.miercoles, &num_fmt).ok();
        ws.write_number_with_format(row, 12, r.jueves, &num_fmt).ok();
        ws.write_number_with_format(row, 13, r.viernes, &num_fmt).ok();
        ws.write_number_with_format(row, 14, r.sabado, &num_fmt).ok();
        ws.write_number_with_format(row, 15, r.total_sap_kg, &num_fmt).ok();
        ws.write_number_with_format(row, 16, r.total_ajustado_kg, &num_fmt).ok();
        ws.write_number_with_format(row, 17, r.diff_vs_proy_kg, &num_fmt).ok();
        ws.write_number_with_format(row, 18, r.cumplimiento_pct, &pct_fmt).ok();
        ws.write_number_with_format(row, 19, r.avance_ha_pct, &pct_fmt).ok();
        ws.write_number_with_format(row, 20, r.rend_real, &num_fmt).ok();
        ws.write_number_with_format(row, 21, r.rend_ajustado, &num_fmt).ok();
        ws.write_number_with_format(row, 22, r.factor_floral, &num_fmt).ok();
        ws.write_string(row, 23, &r.alerta_destrabe).ok();
        ws.write_string(row, 24, &r.motivo_ajuste).ok();
    }

    // Hoja 2: Resumen Variedad / Programa
    let ws2 = wb.add_worksheet().set_name("Resumen Ejecutivo").map_err(|e| e.to_string())?;
    let rcols = [
        "Agrupación", "Área (ha)", "Proyección (kg)", "Real SAP (kg)", "Ajustado (kg)",
        "Dif (kg)", "Cump %", "Lunes", "Martes", "Miércoles", "Jueves", "Viernes", "Sábado",
    ];
    for (c, h) in rcols.iter().enumerate() {
        ws2.write_string_with_format(0, c as u16, *h, &hdr_fmt).ok();
    }
    let mut r_idx = 1u32;
    for g in &resumen.por_variedad {
        ws2.write_string(r_idx, 0, &g.label).ok();
        ws2.write_number_with_format(r_idx, 1, g.area_ha, &num_fmt).ok();
        ws2.write_number_with_format(r_idx, 2, g.proyeccion_kg, &num_fmt).ok();
        ws2.write_number_with_format(r_idx, 3, g.real_sap_kg, &num_fmt).ok();
        ws2.write_number_with_format(r_idx, 4, g.ajustado_kg, &num_fmt).ok();
        ws2.write_number_with_format(r_idx, 5, g.diff_kg, &num_fmt).ok();
        ws2.write_number_with_format(r_idx, 6, g.cumplimiento_pct, &pct_fmt).ok();
        for d in 0..6 {
            ws2.write_number_with_format(r_idx, (7 + d) as u16, g.dias[d], &num_fmt).ok();
        }
        r_idx += 1;
    }

    let ts = Local::now().format("%Y%m%d_%H%M%S");
    let out_path = downloads_dir().join(format!("Ajuste_Semanal_S{}_{}.xlsx", sem, ts));
    wb.save(&out_path).map_err(|e| e.to_string())?;
    Ok(out_path.to_string_lossy().to_string())
}

pub fn export_conciliacion_xlsx(sem: i32, data: &ConciliacionViewResponse) -> Result<String, String> {
    let mut wb = Workbook::new();
    let hdr_fmt = Format::new().set_bold().set_background_color(0x1E3A5F).set_font_color(0xFFFFFF);
    let ws = wb.add_worksheet().set_name("Conciliacion Campo vs SAP").map_err(|e| e.to_string())?;
    let cols = [
        "Válvula", "Sector", "Módulo", "Turno", "Variedad", "Área (ha)",
        "Ha Campo", "Kg SAP", "Detalle Campo", "Detalle SAP", "Estado",
    ];
    for (c, h) in cols.iter().enumerate() {
        ws.write_string_with_format(0, c as u16, *h, &hdr_fmt).ok();
    }
    for (i, r) in data.rows.iter().enumerate() {
        let row = (i + 1) as u32;
        ws.write_string(row, 0, &r.codigo_norm).ok();
        ws.write_string(row, 1, &r.sector).ok();
        ws.write_string(row, 2, &r.modulo).ok();
        ws.write_string(row, 3, &r.turno).ok();
        ws.write_string(row, 4, &r.variedad).ok();
        ws.write_number(row, 5, r.area_ha).ok();
        ws.write_number(row, 6, r.ha_total_rc).ok();
        ws.write_number(row, 7, r.kg_total_sap).ok();
        ws.write_string(row, 8, &r.detalle_campo).ok();
        ws.write_string(row, 9, &r.detalle_sap).ok();
        ws.write_string(row, 10, &r.estado).ok();
    }
    let ts = Local::now().format("%Y%m%d_%H%M%S");
    let out_path = downloads_dir().join(format!("Conciliacion_Campo_SAP_S{}_{}.xlsx", sem, ts));
    wb.save(&out_path).map_err(|e| e.to_string())?;
    Ok(out_path.to_string_lossy().to_string())
}

pub fn export_destrabe_xlsx(sem: i32, data: &DestrabeViewResponse) -> Result<String, String> {
    let mut wb = Workbook::new();
    let hdr_fmt = Format::new().set_bold().set_background_color(0x1E3A5F).set_font_color(0xFFFFFF);
    let ws = wb.add_worksheet().set_name("Alertas Destrabe").map_err(|e| e.to_string())?;
    let cols = [
        "Turno", "Programa", "Proy S (kg)", "Real S-1 (kg)", "Real S (kg)",
        "Ratio Verde", "Δ% Proy vs S-1", "Err S-1 %", "Hermanos S-1 %",
        "Score", "Subtipo Alerta", "Diagnóstico",
    ];
    for (c, h) in cols.iter().enumerate() {
        ws.write_string_with_format(0, c as u16, *h, &hdr_fmt).ok();
    }
    for (i, r) in data.rows.iter().enumerate() {
        let row = (i + 1) as u32;
        ws.write_string(row, 0, &r.turno_key).ok();
        ws.write_string(row, 1, &r.programa).ok();
        ws.write_number(row, 2, r.kg_proy_s).ok();
        ws.write_number(row, 3, r.kg_real_s1).ok();
        ws.write_number(row, 4, r.kg_real_s).ok();
        if let Some(v) = r.ratio_verde { ws.write_number(row, 5, v).ok(); }
        if let Some(v) = r.delta_proy_vs_s1_pct { ws.write_number(row, 6, v).ok(); }
        if let Some(v) = r.err_s1_pct { ws.write_number(row, 7, v).ok(); }
        if let Some(v) = r.sesgo_hermanos_s1 { ws.write_number(row, 8, v).ok(); }
        ws.write_number(row, 9, r.score_efectivo as f64).ok();
        ws.write_string(row, 10, &r.subtipo_alerta).ok();
        ws.write_string(row, 11, &r.diagnostico).ok();
    }
    let ts = Local::now().format("%Y%m%d_%H%M%S");
    let out_path = downloads_dir().join(format!("Alertas_Destrabe_S{}_{}.xlsx", sem, ts));
    wb.save(&out_path).map_err(|e| e.to_string())?;
    Ok(out_path.to_string_lossy().to_string())
}

pub fn export_comparativo_xlsx(sem: i32, data: &ComparativoViewResponse) -> Result<String, String> {
    let mut wb = Workbook::new();
    let hdr_fmt = Format::new().set_bold().set_background_color(0x3B629B).set_font_color(0xFFFFFF);
    let ws = wb.add_worksheet().set_name("Auditoría Comparativo").map_err(|e| e.to_string())?;
    let cols = [
        "Turno", "Sector", "Módulo", "Turno #", "Variedad", "Tipo", "Pasada",
        "Área (ha)", "Ha Campo", "Ha Aj.", "% Término",
        "Proy. Oficial (kg)", "Ajustado (kg)", "Real SAP (kg)",
        "Diferencia (kg)", "Desvío %", "Rend. Aj.", "Rend. Real", "Δ Rend.", "Motivo",
    ];
    for (c, h) in cols.iter().enumerate() {
        ws.write_string_with_format(0, c as u16, *h, &hdr_fmt).ok();
    }
    for (i, r) in data.auditoria.iter().enumerate() {
        let row = (i + 1) as u32;
        ws.write_string(row, 0, &r.turno_label).ok();
        ws.write_string(row, 1, &r.sector).ok();
        ws.write_string(row, 2, &r.modulo).ok();
        ws.write_string(row, 3, &r.turno).ok();
        ws.write_string(row, 4, &r.variedad).ok();
        ws.write_string(row, 5, &r.tipo).ok();
        ws.write_string(row, 6, &r.pasada).ok();
        ws.write_number(row, 7, r.area_ha).ok();
        ws.write_number(row, 8, r.ha_campo).ok();
        ws.write_number(row, 9, r.ha_ajustada).ok();
        if let Some(v) = r.pct_termino { ws.write_number(row, 10, v).ok(); }
        ws.write_number(row, 11, r.kg_proy_oficial).ok();
        ws.write_number(row, 12, r.kg_ajustado).ok();
        ws.write_number(row, 13, r.kg_real).ok();
        ws.write_number(row, 14, r.diferencia_kg).ok();
        if let Some(v) = r.pct_desvio { ws.write_number(row, 15, v).ok(); }
        if let Some(v) = r.rend_ajustado { ws.write_number(row, 16, v).ok(); }
        if let Some(v) = r.rend_real { ws.write_number(row, 17, v).ok(); }
        if let Some(v) = r.delta_rend { ws.write_number(row, 18, v).ok(); }
        ws.write_string(row, 19, &r.motivo_ajuste).ok();
    }
    let ts = Local::now().format("%Y%m%d_%H%M%S");
    let out_path = downloads_dir().join(format!("Auditoria_Comparativo_S{}_{}.xlsx", sem, ts));
    wb.save(&out_path).map_err(|e| e.to_string())?;
    Ok(out_path.to_string_lossy().to_string())
}

pub fn save_png_to_downloads(prefix: &str, base64_png: &str) -> Result<String, String> {
    let clean = base64_png
        .strip_prefix("data:image/png;base64,")
        .unwrap_or(base64_png);
    let bytes = base64::engine::general_purpose::STANDARD
        .decode(clean)
        .map_err(|e| e.to_string())?;
    let ts = Local::now().format("%Y%m%d_%H%M%S");
    let out_path = downloads_dir().join(format!("{}_{}.png", prefix, ts));
    std::fs::write(&out_path, bytes).map_err(|e| e.to_string())?;
    Ok(out_path.to_string_lossy().to_string())
}
