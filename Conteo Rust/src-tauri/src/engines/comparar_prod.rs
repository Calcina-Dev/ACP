use serde::Serialize;
use std::collections::{HashMap, HashSet};

use crate::models::ConteoBdRow;
use crate::norm::generar_clave_conteo_bd;

#[derive(Debug, Clone, Serialize)]
pub struct CompararProdRow {
    pub clave: String,
    pub fecha: String,
    pub modulo: String,
    pub turno: i32,
    pub valvula: i32,
    pub punto: i32,
    pub labor: String,
    pub dni: String,
    pub nombres: String,
    pub organos_test: Option<f64>,
    pub organos_prod: Option<f64>,
    pub diferencia: f64,
    pub detalle_diffs: String,
    pub estado: String, // "diferencia" | "faltante" | "sobrante" | "exacto"
}

#[derive(Debug, Clone, Serialize)]
pub struct CompararProdPayload {
    pub diferencias: Vec<CompararProdRow>,
    pub faltantes: Vec<CompararProdRow>,
    pub sobrantes: Vec<CompararProdRow>,
    pub exactos: Vec<CompararProdRow>,
    pub exactos_count: usize,
    pub total_test: usize,
    pub total_prod: usize,
}

/// Compara TEST vs PRODUCCIÓN con emparejamiento por ocurrencia (`__#1`, `__#2`),
/// validando DNI y las 15 columnas numéricas oficiales (tolerancia `1e-4`), paridad 1:1 con `Conteo R`.
pub fn comparar_test_vs_prod(
    bd_test: &[ConteoBdRow],
    bd_prod: &[ConteoBdRow],
    sem_filtro: Option<i32>,
) -> CompararProdPayload {
    fn index_with_occ<'a>(
        rows: &'a [ConteoBdRow],
        sem_filtro: Option<i32>,
    ) -> HashMap<String, &'a ConteoBdRow> {
        let mut counts: HashMap<String, usize> = HashMap::new();
        let mut m = HashMap::new();
        for r in rows {
            if let Some(s) = sem_filtro {
                if r.semana_num() != Some(s) {
                    continue;
                }
            }
            let base = generar_clave_conteo_bd(r);
            let occ = counts.entry(base.clone()).or_insert(0);
            *occ += 1;
            let key = format!("{}__#{}", base, *occ);
            m.insert(key, r);
        }
        m
    }

    let map_t = index_with_occ(bd_test, sem_filtro);
    let map_p = index_with_occ(bd_prod, sem_filtro);
    let all_k: HashSet<&String> = map_t.keys().chain(map_p.keys()).collect();

    let mut diferencias = Vec::new();
    let mut faltantes = Vec::new();
    let mut sobrantes = Vec::new();
    let mut exactos = Vec::new();
    let mut exactos_count = 0usize;

    let cmp_fields = |rt: &ConteoBdRow, rp: &ConteoBdRow| -> Vec<String> {
        let mut diffs = Vec::new();
        let dt = rt.dni.as_deref().unwrap_or("").trim();
        let dp = rp.dni.as_deref().unwrap_or("").trim();
        if dt != dp {
            diffs.push(format!("DNI: {}→{}", dt, dp));
        }
        let pairs: [(&str, Option<f64>, Option<f64>); 15] = [
            ("Bot", rt.botones_florales, rp.botones_florales),
            ("Flo", rt.flores, rp.flores),
            ("BP", rt.bayas_pequenas, rp.bayas_pequenas),
            ("BG", rt.bayas_grandes_verdes, rp.bayas_grandes_verdes),
            ("F1", rt.fase_1, rp.fase_1),
            ("F2", rt.fase_2, rp.fase_2),
            ("Cre", rt.bayas_cremas, rp.bayas_cremas),
            ("Mad", rt.bayas_maduras, rp.bayas_maduras),
            ("Cos", rt.bayas_cosechables, rp.bayas_cosechables),
            ("Yem", rt.yemas_hinchadas, rp.yemas_hinchadas),
            ("PlP", rt.plantas_productivas, rp.plantas_productivas),
            ("PlN", rt.plantas_no_productivas, rp.plantas_no_productivas),
            ("Mue", rt.muestra, rp.muestra),
            ("TotOrg", rt.total_organos, rp.total_organos),
            ("TotPl", rt.total_plantas, rp.total_plantas),
        ];
        for (lbl, vt, vp) in pairs {
            let a = vt.unwrap_or(0.0);
            let b = vp.unwrap_or(0.0);
            if (a - b).abs() > 1e-4 {
                diffs.push(format!("{}: {:.1}→{:.1}", lbl, a, b));
            }
        }
        diffs
    };

    for k in all_k {
        match (map_t.get(k), map_p.get(k)) {
            (Some(rt), Some(rp)) => {
                let ot = rt.total_organos.unwrap_or(0.0);
                let op = rp.total_organos.unwrap_or(0.0);
                let diffs = cmp_fields(rt, rp);
                if !diffs.is_empty() {
                    diferencias.push(CompararProdRow {
                        clave: k.clone(),
                        fecha: rt.fecha.clone().unwrap_or_default(),
                        modulo: rt.modulo_norm(),
                        turno: rt.turno.unwrap_or(0),
                        valvula: rt.valvula.unwrap_or(0),
                        punto: rt.punto.unwrap_or(0),
                        labor: rt.labor_norm().to_string(),
                        dni: rt.dni.clone().unwrap_or_default(),
                        nombres: rt.nombres.clone().unwrap_or_default(),
                        organos_test: Some(ot),
                        organos_prod: Some(op),
                        diferencia: ((ot - op) * 10.0).round() / 10.0,
                        detalle_diffs: diffs.join(", "),
                        estado: "diferencia".to_string(),
                    });
                } else {
                    exactos_count += 1;
                    if exactos.len() < 1000 {
                        exactos.push(CompararProdRow {
                            clave: k.clone(),
                            fecha: rt.fecha.clone().unwrap_or_default(),
                            modulo: rt.modulo_norm(),
                            turno: rt.turno.unwrap_or(0),
                            valvula: rt.valvula.unwrap_or(0),
                            punto: rt.punto.unwrap_or(0),
                            labor: rt.labor_norm().to_string(),
                            dni: rt.dni.clone().unwrap_or_default(),
                            nombres: rt.nombres.clone().unwrap_or_default(),
                            organos_test: Some(ot),
                            organos_prod: Some(op),
                            diferencia: 0.0,
                            detalle_diffs: "Coincide exacto".to_string(),
                            estado: "exacto".to_string(),
                        });
                    }
                }
            }
            (None, Some(rp)) => {
                let op = rp.total_organos.unwrap_or(0.0);
                faltantes.push(CompararProdRow {
                    clave: k.clone(),
                    fecha: rp.fecha.clone().unwrap_or_default(),
                    modulo: rp.modulo_norm(),
                    turno: rp.turno.unwrap_or(0),
                    valvula: rp.valvula.unwrap_or(0),
                    punto: rp.punto.unwrap_or(0),
                    labor: rp.labor_norm().to_string(),
                    dni: rp.dni.clone().unwrap_or_default(),
                    nombres: rp.nombres.clone().unwrap_or_default(),
                    organos_test: None,
                    organos_prod: Some(op),
                    diferencia: -op,
                    detalle_diffs: "Falta en TEST".to_string(),
                    estado: "faltante".to_string(),
                });
            }
            (Some(rt), None) => {
                let ot = rt.total_organos.unwrap_or(0.0);
                sobrantes.push(CompararProdRow {
                    clave: k.clone(),
                    fecha: rt.fecha.clone().unwrap_or_default(),
                    modulo: rt.modulo_norm(),
                    turno: rt.turno.unwrap_or(0),
                    valvula: rt.valvula.unwrap_or(0),
                    punto: rt.punto.unwrap_or(0),
                    labor: rt.labor_norm().to_string(),
                    dni: rt.dni.clone().unwrap_or_default(),
                    nombres: rt.nombres.clone().unwrap_or_default(),
                    organos_test: Some(ot),
                    organos_prod: None,
                    diferencia: ot,
                    detalle_diffs: "Extra en TEST".to_string(),
                    estado: "sobrante".to_string(),
                });
            }
            (None, None) => {}
        }
    }

    CompararProdPayload {
        diferencias,
        faltantes,
        sobrantes,
        exactos,
        exactos_count,
        total_test: map_t.len(),
        total_prod: map_p.len(),
    }
}
