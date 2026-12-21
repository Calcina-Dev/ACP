use serde::Serialize;
use std::collections::{HashMap, HashSet};

use crate::engines::auditoria_f2::{
    calcular_total_organos_acp, DuplicidadRow, ErrorDigitacionRow, MalaEvaluacionRow,
};
use crate::engines::validacion_f1::FueraFechaRow;
use crate::models::{ConteoBdRow, KpiCard, ProgramacionRow, RegistroErrorRow};

#[derive(Debug, Clone, Serialize)]
pub struct ResumenEvaluadorRow {
    pub dni: String,
    pub evaluador: String,
    pub modulos: String,
    pub puntos_evaluados: usize,
    pub total_organos: f64,
    pub err_digitacion: usize,
    pub err_mala_eval: usize,
    pub err_duplicidad: usize,
    pub err_fuera_fecha: usize,
    pub err_registro_hist: usize,
    pub total_errores: usize,
    pub tasa_error_pct: f64,
    pub estado: String,
}

#[derive(Debug, Clone, Serialize)]
pub struct RankingEvaluadorRow {
    pub posicion: usize,
    pub dni: String,
    pub evaluador: String,
    pub modulos: String,
    pub puntos_flores: usize,
    pub puntos_fases: usize,
    pub total_puntos: usize,
    pub total_organos: f64,
    pub prom_organos_pto: f64,
}

#[derive(Debug, Clone, Serialize)]
pub struct EvaluadoresPayload {
    pub kpis: Vec<KpiCard>,
    pub resumen: Vec<ResumenEvaluadorRow>,
    pub ranking: Vec<RankingEvaluadorRow>,
    pub registro_originales: Vec<RegistroErrorRow>,
}

pub fn calcular_evaluadores(
    datos: &[ConteoBdRow],
    _prog: &[ProgramacionRow],
    dig: &[ErrorDigitacionRow],
    mala: &[MalaEvaluacionRow],
    dup: &[DuplicidadRow],
    ff: &[FueraFechaRow],
    registro_errores: &[RegistroErrorRow],
    sem_filtro: Option<i32>,
) -> EvaluadoresPayload {
    struct Acc {
        dni: String,
        nombre: String,
        modulos: HashSet<String>,
        pts_flores: usize,
        pts_fases: usize,
        tot_organos: f64,
        err_dig: usize,
        err_mala: usize,
        err_dup: usize,
        err_ff: usize,
        err_hist: usize,
    }

    let mut map: HashMap<String, Acc> = HashMap::new();
    fn get_or_insert<'a>(map: &'a mut HashMap<String, Acc>, dni: &str, nom: &str, m: &str) -> &'a mut Acc {
        let key = if dni.is_empty() { nom.to_string() } else { dni.to_string() };
        let e = map.entry(key).or_insert_with(|| Acc {
            dni: dni.to_string(),
            nombre: if nom.is_empty() { dni.to_string() } else { nom.to_string() },
            modulos: HashSet::new(),
            pts_flores: 0,
            pts_fases: 0,
            tot_organos: 0.0,
            err_dig: 0,
            err_mala: 0,
            err_dup: 0,
            err_ff: 0,
            err_hist: 0,
        });
        if e.nombre.is_empty() && !nom.is_empty() {
            e.nombre = nom.to_string();
        }
        if !m.is_empty() {
            e.modulos.insert(m.to_string());
        }
        e
    }

    for r in datos {
        let dni = r.dni.as_deref().unwrap_or("");
        let nom = r.nombres.as_deref().unwrap_or("");
        let m = r.modulo_norm();
        let e = get_or_insert(&mut map, dni, nom, &m);
        if r.es_flores() {
            e.pts_flores += 1;
        } else {
            e.pts_fases += 1;
        }
        e.tot_organos += calcular_total_organos_acp(r, r.es_flores());
    }

    for d in dig {
        let e = get_or_insert(&mut map, &d.dni, &d.nombres, &d.modulo);
        e.err_dig += 1;
    }
    for m in mala {
        for dni_part in m.dni.split('/') {
            let d = dni_part.trim();
            if !d.is_empty() && d != "-" {
                let e = get_or_insert(&mut map, d, &m.nombres, &m.modulo);
                e.err_mala += 1;
            }
        }
    }
    for d in dup {
        let e = get_or_insert(&mut map, &d.dni, &d.nombres, &d.modulo);
        e.err_dup += 1;
    }
    for f in ff {
        let e = get_or_insert(&mut map, &f.dni, &f.nombres, &f.modulo);
        e.err_ff += 1;
    }

    let reg_filtrado: Vec<RegistroErrorRow> = registro_errores
        .iter()
        .filter(|r| sem_filtro.map(|s| r.semana_num == Some(s)).unwrap_or(true))
        .cloned()
        .collect();
    for re in &reg_filtrado {
        let e = get_or_insert(&mut map, &re.dni, &re.nombres, &re.modulo);
        e.err_hist += 1;
    }

    let mut resumen: Vec<ResumenEvaluadorRow> = Vec::with_capacity(map.len());
    let mut ranking: Vec<RankingEvaluadorRow> = Vec::with_capacity(map.len());

    for acc in map.into_values() {
        let mut mods: Vec<String> = acc.modulos.into_iter().collect();
        mods.sort();
        let mod_str = mods.join(", ");
        let total_pts = acc.pts_flores + acc.pts_fases;
        let total_err = acc.err_dig + acc.err_mala + acc.err_dup + acc.err_ff;
        let tasa = if total_pts > 0 {
            ((total_err as f64 / total_pts as f64) * 1000.0).round() / 10.0
        } else {
            0.0
        };
        let estado = if total_err == 0 {
            "Sin incidencias"
        } else if tasa <= 10.0 {
            "Aceptable"
        } else if tasa <= 25.0 {
            "Observar"
        } else {
            "Crítico"
        };

        resumen.push(ResumenEvaluadorRow {
            dni: acc.dni.clone(),
            evaluador: acc.nombre.clone(),
            modulos: mod_str.clone(),
            puntos_evaluados: total_pts,
            total_organos: acc.tot_organos.round(),
            err_digitacion: acc.err_dig,
            err_mala_eval: acc.err_mala,
            err_duplicidad: acc.err_dup,
            err_fuera_fecha: acc.err_ff,
            err_registro_hist: acc.err_hist,
            total_errores: total_err,
            tasa_error_pct: tasa,
            estado: estado.to_string(),
        });

        ranking.push(RankingEvaluadorRow {
            posicion: 0,
            dni: acc.dni,
            evaluador: acc.nombre,
            modulos: mod_str,
            puntos_flores: acc.pts_flores,
            puntos_fases: acc.pts_fases,
            total_puntos: total_pts,
            total_organos: acc.tot_organos.round(),
            prom_organos_pto: if total_pts > 0 {
                (acc.tot_organos / total_pts as f64 * 10.0).round() / 10.0
            } else {
                0.0
            },
        });
    }

    resumen.sort_by(|a, b| {
        b.total_errores
            .cmp(&a.total_errores)
            .then_with(|| b.puntos_evaluados.cmp(&a.puntos_evaluados))
    });

    ranking.sort_by(|a, b| {
        b.total_organos
            .partial_cmp(&a.total_organos)
            .unwrap_or(std::cmp::Ordering::Equal)
    });
    for (i, r) in ranking.iter_mut().enumerate() {
        r.posicion = i + 1;
    }

    let n_evals = resumen.len();
    let n_sin_err = resumen.iter().filter(|r| r.total_errores == 0).count();
    let total_err_sum: usize = resumen.iter().map(|r| r.total_errores).sum();

    let kpis = vec![
        KpiCard {
            label: "Evaluadores Activos".into(),
            value: n_evals.to_string(),
            sub: format!("{} sin incidencias", n_sin_err),
            tone: "neutral".into(),
        },
        KpiCard {
            label: "Total Incidencias".into(),
            value: total_err_sum.to_string(),
            sub: "Digitación + Mala Eval + Dup + FF".into(),
            tone: if total_err_sum == 0 { "success" } else { "warn" }.into(),
        },
        KpiCard {
            label: "Registro Inmutable".into(),
            value: reg_filtrado.len().to_string(),
            sub: "Errores originales auditados".into(),
            tone: "accent".into(),
        },
    ];

    EvaluadoresPayload {
        kpis,
        resumen,
        ranking,
        registro_originales: reg_filtrado,
    }
}
