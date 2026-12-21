use crate::analytics::{destrabe, escenarios, evaluaciones};
use crate::models::{DashboardBundle, FilterState};
use base64::{engine::general_purpose::STANDARD, Engine as _};
use chrono::Local;
use rust_xlsxwriter::{Format, Workbook};
use std::fs;
use std::path::PathBuf;

pub fn save_png_to_downloads(prefix: &str, base64_png: &str) -> Result<String, String> {
    let clean = base64_png
        .split_once(',')
        .map(|(_, b)| b)
        .unwrap_or(base64_png);
    let bytes = STANDARD
        .decode(clean)
        .map_err(|e| format!("Error decodificando PNG: {}", e))?;
    let stamp = Local::now().format("%Y%m%d_%H%M%S").to_string();
    let filename = format!("{}_{}.png", prefix, stamp);
    let out_dir = std::env::var_os("USERPROFILE")
        .map(|u| PathBuf::from(u).join("Downloads"))
        .filter(|p| p.exists())
        .unwrap_or_else(|| PathBuf::from(r"d:\ACP\Dashboard Rust"));
    let out_path = out_dir.join(&filename);
    fs::write(&out_path, bytes).map_err(|e| format!("Error guardando PNG: {}", e))?;
    Ok(out_path.to_string_lossy().to_string())
}

pub fn export_executive_excel(
    bundle: &DashboardBundle,
    filters: &FilterState,
    group_by: &[String],
) -> Result<String, String> {
    let sem = filters.semana.or(bundle.meta.semana_actual).unwrap_or(1);
    let stamp = Local::now().format("%Y%m%d_%H%M").to_string();
    let filename = format!("ACP_Dashboard_Gerencial_S{}_{}.xlsx", sem, stamp);

    let out_dir = std::env::var_os("USERPROFILE")
        .map(|u| PathBuf::from(u).join("Downloads"))
        .filter(|p| p.exists())
        .unwrap_or_else(|| PathBuf::from(r"d:\ACP\Dashboard Rust"));
    let out_path = out_dir.join(&filename);

    let esc_view = escenarios::compute_escenarios_view(
        bundle,
        &escenarios::EscenariosRequest {
            filters: filters.clone(),
            group_by: group_by.to_vec(),
        },
    );
    let dest_rows = destrabe::compute_destrabe_rows(bundle, filters, sem);

    let mut wb = Workbook::new();
    let hdr_fmt = Format::new().set_bold().set_background_color(0xE2E8F0);
    let num1 = Format::new().set_num_format("#,##0.0");
    let num0 = Format::new().set_num_format("#,##0");

    // Hoja 1: Resumen Agrupado
    let ws1 = wb.add_worksheet();
    ws1.set_name("Resumen_Agrupado").map_err(|e| e.to_string())?;
    let headers1 = [
        esc_view.group_label.as_str(),
        "Area (ha)",
        "Area %",
        "Proy. (t)",
        "Ult. Ajuste (t)",
        "Real SAP (t)",
        "Brecha % vs Proy",
        "Avance %",
        "Frec. (d)",
        "Floral (org/pl)",
        "Fruto (frut/pl)",
    ];
    for (c, h) in headers1.iter().enumerate() {
        ws1.write_string_with_format(0, c as u16, *h, &hdr_fmt)
            .map_err(|e| e.to_string())?;
    }
    for (i, r) in esc_view.resumen_agrupado.iter().enumerate() {
        let row = (i + 1) as u32;
        ws1.write_string(row, 0, &r.etiqueta).map_err(|e| e.to_string())?;
        ws1.write_number_with_format(row, 1, r.area_ha, &num1).map_err(|e| e.to_string())?;
        ws1.write_number_with_format(row, 2, r.area_pct, &num1).map_err(|e| e.to_string())?;
        ws1.write_number_with_format(row, 3, r.proy_t, &num1).map_err(|e| e.to_string())?;
        if let Some(v) = r.ultimo_ajuste_t {
            ws1.write_number_with_format(row, 4, v, &num1).map_err(|e| e.to_string())?;
        }
        ws1.write_number_with_format(row, 5, r.real_t, &num1).map_err(|e| e.to_string())?;
        if let Some(v) = r.delta_proy_pct {
            ws1.write_number_with_format(row, 6, v, &num1).map_err(|e| e.to_string())?;
        }
        if let Some(v) = r.pct_termino {
            ws1.write_number_with_format(row, 7, v, &num1).map_err(|e| e.to_string())?;
        }
        if let Some(v) = r.frec_d {
            ws1.write_number_with_format(row, 8, v, &num1).map_err(|e| e.to_string())?;
        }
        if let Some(v) = r.floral_pl {
            ws1.write_number_with_format(row, 9, v, &num1).map_err(|e| e.to_string())?;
        }
        if let Some(v) = r.fruto_pl {
            ws1.write_number_with_format(row, 10, v, &num1).map_err(|e| e.to_string())?;
        }
    }

    // Hoja 2: Escenarios Semana
    let ws2 = wb.add_worksheet();
    ws2.set_name("Escenarios_Semana").map_err(|e| e.to_string())?;
    let headers2 = ["Escenario", "Fecha", "Proy. (t)", "Real SAP (t)", "Pend. (t)", "Total Aj. (t)", "% vs Proy", "% vs Real"];
    for (c, h) in headers2.iter().enumerate() {
        ws2.write_string_with_format(0, c as u16, *h, &hdr_fmt)
            .map_err(|e| e.to_string())?;
    }
    for (i, e) in esc_view.escenarios.iter().enumerate() {
        let row = (i + 1) as u32;
        ws2.write_string(row, 0, &e.escenario_nombre).map_err(|e| e.to_string())?;
        ws2.write_string(row, 1, &e.fecha).map_err(|e| e.to_string())?;
        ws2.write_number_with_format(row, 2, e.proy_t, &num1).map_err(|e| e.to_string())?;
        ws2.write_number_with_format(row, 3, e.real_t, &num1).map_err(|e| e.to_string())?;
        ws2.write_number_with_format(row, 4, e.pend_t, &num1).map_err(|e| e.to_string())?;
        ws2.write_number_with_format(row, 5, e.total_aj_t, &num1).map_err(|e| e.to_string())?;
        if let Some(v) = e.delta_vs_proy_pct {
            ws2.write_number_with_format(row, 6, v, &num1).map_err(|e| e.to_string())?;
        }
        if let Some(v) = e.delta_vs_real_pct {
            ws2.write_number_with_format(row, 7, v, &num1).map_err(|e| e.to_string())?;
        }
    }

    // Hoja 3: Alertas Destrabe
    let ws3 = wb.add_worksheet();
    ws3.set_name("Alertas_Destrabe").map_err(|e| e.to_string())?;
    let headers3 = [
        "Modulo", "Turno", "Variedad", "Breeder", "Nivel", "Score",
        "Proy S (kg)", "Real S-1 (kg)", "Var Proy vs Real S-1 %",
        "Stock Verde (/pl)", "Ratio Verde/Avanz", "Error Hermanos S-1 %",
    ];
    for (c, h) in headers3.iter().enumerate() {
        ws3.write_string_with_format(0, c as u16, *h, &hdr_fmt)
            .map_err(|e| e.to_string())?;
    }
    for (i, d) in dest_rows.iter().enumerate() {
        let row = (i + 1) as u32;
        ws3.write_string(row, 0, &d.modulo).map_err(|e| e.to_string())?;
        ws3.write_string(row, 1, &d.turno).map_err(|e| e.to_string())?;
        ws3.write_string(row, 2, &d.variedad).map_err(|e| e.to_string())?;
        ws3.write_string(row, 3, &d.breeder).map_err(|e| e.to_string())?;
        ws3.write_string(row, 4, &d.nivel_label).map_err(|e| e.to_string())?;
        ws3.write_number_with_format(row, 5, d.score as f64, &num0).map_err(|e| e.to_string())?;
        ws3.write_number_with_format(row, 6, d.proy_s_kg, &num0).map_err(|e| e.to_string())?;
        ws3.write_number_with_format(row, 7, d.real_s1_kg, &num0).map_err(|e| e.to_string())?;
        if let Some(v) = d.var_proy_vs_reals1_pct {
            ws3.write_number_with_format(row, 8, v, &num1).map_err(|e| e.to_string())?;
        }
        if let Some(v) = d.verde_pl {
            ws3.write_number_with_format(row, 9, v, &num1).map_err(|e| e.to_string())?;
        }
        if let Some(v) = d.ratio_verde_avanz {
            ws3.write_number_with_format(row, 10, v, &num1).map_err(|e| e.to_string())?;
        }
        if let Some(v) = d.error_hermanos_s1_pct {
            ws3.write_number_with_format(row, 11, v, &num1).map_err(|e| e.to_string())?;
        }
    }

    // Hoja 4: Conciliación SAP x Ruta (Semana seleccionada)
    let ws4 = wb.add_worksheet();
    ws4.set_name("Conciliacion_SAP_Ruta").map_err(|e| e.to_string())?;
    let headers4 = [
        "Valvula", "Modulo", "Turno", "Variedad", "Programa",
        "Kg SAP", "Ha Ruta", "Area Ref (ha)", "Avance %", "Rend (kg/ha)", "Dia Real", "Estado",
    ];
    for (c, h) in headers4.iter().enumerate() {
        ws4.write_string_with_format(0, c as u16, *h, &hdr_fmt).map_err(|e| e.to_string())?;
    }
    let mut r4: u32 = 1;
    for r in &bundle.conciliacion {
        if r.campana != Some(2026) || r.semana != Some(sem) {
            continue;
        }
        if !filters.programas.is_empty() && !r.programa.as_ref().map_or(false, |v| filters.programas.contains(v)) { continue; }
        if !filters.modulos.is_empty() && !r.modulo.as_ref().map_or(false, |v| filters.modulos.contains(v)) { continue; }
        if !filters.turnos.is_empty() && !r.turno.as_ref().map_or(false, |v| filters.turnos.contains(v)) { continue; }
        if !filters.variedades.is_empty() && !r.variedad.as_ref().map_or(false, |v| filters.variedades.contains(v)) { continue; }

        ws4.write_string(r4, 0, r.codigo_norm.as_deref().unwrap_or("")).map_err(|e| e.to_string())?;
        ws4.write_string(r4, 1, r.modulo.as_deref().unwrap_or("")).map_err(|e| e.to_string())?;
        ws4.write_string(r4, 2, r.turno.as_deref().unwrap_or("")).map_err(|e| e.to_string())?;
        ws4.write_string(r4, 3, r.variedad.as_deref().unwrap_or("")).map_err(|e| e.to_string())?;
        ws4.write_string(r4, 4, r.programa.as_deref().unwrap_or("")).map_err(|e| e.to_string())?;
        ws4.write_number_with_format(r4, 5, r.kg_sap.unwrap_or(0.0), &num0).map_err(|e| e.to_string())?;
        ws4.write_number_with_format(r4, 6, r.ha_ruta.unwrap_or(0.0), &num1).map_err(|e| e.to_string())?;
        if let Some(v) = r.area_ref { ws4.write_number_with_format(r4, 7, v, &num1).map_err(|e| e.to_string())?; }
        if let Some(v) = r.avance_pct { ws4.write_number_with_format(r4, 8, v, &num1).map_err(|e| e.to_string())?; }
        if let Some(v) = r.rend_sap_ruta { ws4.write_number_with_format(r4, 9, v, &num0).map_err(|e| e.to_string())?; }
        ws4.write_string(r4, 10, r.dia_real.as_deref().unwrap_or("")).map_err(|e| e.to_string())?;
        ws4.write_string(r4, 11, r.estado_conciliacion.as_deref().unwrap_or("")).map_err(|e| e.to_string())?;
        r4 += 1;
    }

    // Hoja 5: Evaluaciones de Conteo (Resumen Diario)
    let eval_v = evaluaciones::compute_evaluaciones_view(
        bundle,
        &evaluaciones::EvaluacionesRequest {
            filters: filters.clone(),
            tipo_conteo: "todos".to_string(),
            metrica: "cumplimiento".to_string(),
        },
    );
    let ws5 = wb.add_worksheet();
    ws5.set_name("Evaluaciones_Conteo").map_err(|e| e.to_string())?;
    let headers5 = ["Dia", "Jornales", "Plantas Evaluadas", "Valvulas", "Plantas / Jornal", "Frec. Acum (%)"];
    for (c, h) in headers5.iter().enumerate() {
        ws5.write_string_with_format(0, c as u16, *h, &hdr_fmt).map_err(|e| e.to_string())?;
    }
    for (i, d) in eval_v.diario.iter().enumerate() {
        let row = (i + 1) as u32;
        ws5.write_string(row, 0, &d.dia).map_err(|e| e.to_string())?;
        ws5.write_number_with_format(row, 1, d.jornales as f64, &num0).map_err(|e| e.to_string())?;
        ws5.write_number_with_format(row, 2, d.plantas, &num0).map_err(|e| e.to_string())?;
        ws5.write_number_with_format(row, 3, d.valvulas as f64, &num0).map_err(|e| e.to_string())?;
        ws5.write_number_with_format(row, 4, d.pl_jornal, &num1).map_err(|e| e.to_string())?;
        ws5.write_number_with_format(row, 5, d.frec_acum_pct, &num1).map_err(|e| e.to_string())?;
    }

    wb.save(&out_path).map_err(|e| format!("Error guardando Excel: {}", e))?;
    Ok(out_path.to_string_lossy().to_string())
}
