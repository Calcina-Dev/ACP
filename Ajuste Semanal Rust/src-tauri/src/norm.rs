use std::collections::HashSet;

pub const DIAS_SEMANA: [&str; 6] = [
    "Lunes",
    "Martes",
    "Miércoles",
    "Jueves",
    "Viernes",
    "Sábado",
];

pub fn normalizar_texto(s: &str) -> String {
    s.trim()
        .to_uppercase()
        .chars()
        .map(|c| match c {
            'Á' => 'A',
            'É' => 'E',
            'Í' => 'I',
            'Ó' => 'O',
            'Ú' | 'Ü' => 'U',
            _ => c,
        })
        .collect()
}

pub fn limpiar_variedad(s: &str) -> String {
    let v = normalizar_texto(s);
    if v.contains("EB") && v.contains('9') && v.contains('2') {
        let compact: String = v.chars().filter(|c| c.is_ascii_alphanumeric()).collect();
        if compact.contains("EB92") {
            return "MAGICA".to_string();
        }
    }
    v
}

pub fn to_title_case(s: &str) -> String {
    s.split_whitespace()
        .map(|w| {
            let mut chars = w.chars();
            match chars.next() {
                None => String::new(),
                Some(first) => {
                    let mut out = first.to_uppercase().to_string();
                    out.push_str(&chars.as_str().to_lowercase());
                    out
                }
            }
        })
        .collect::<Vec<_>>()
        .join(" ")
}

pub fn formatear_var_resumen(var: &str, tipo: &str) -> String {
    let v = limpiar_variedad(var);
    let t = tipo.trim().to_lowercase();
    if v == "VARIEDADES" || v == "MILAGROS" {
        return "Variedades".to_string();
    }
    if v == "SEKOYA POP" || v == "MAGICA" {
        let suf = if t.contains("org") { " O." } else { " C." };
        return format!("{}{}", to_title_case(&v), suf);
    }
    if v == "BILOXI" || v == "VENTURA" || v == "SEKOYA BEAUTY" {
        let suf = if t.contains("conv") { " C." } else { " O." };
        return format!("{}{}", to_title_case(&v), suf);
    }
    to_title_case(&v)
}

pub fn clasificar_programa_comercial(var: &str, tipo: &str, modulo: &str) -> String {
    let v = limpiar_variedad(var);
    let mut t = tipo.trim().to_lowercase();

    if t.is_empty() {
        let mod_base = modulo_base_num(modulo);
        if let Some(m) = mod_base {
            t = if matches!(m, 5 | 6 | 7) {
                "convencional".to_string()
            } else {
                "organico".to_string()
            };
        }
    }

    if matches!(v.as_str(), "MADEIRA" | "MALIBU" | "MANILA") {
        return "Kg Planasa".to_string();
    }
    if matches!(v.as_str(), "ATLAS BLUE" | "TEST BLOCK") || t.contains("test") || t.contains("tb") {
        return "Kg vivero varios (Test Block)".to_string();
    }
    if v == "MAGICA" && t.contains("conv") {
        return "Kg Convencional OZ Blue".to_string();
    }
    if v == "MAGICA" && t.contains("org") {
        return "Kg Orgánico OZ Blue".to_string();
    }
    if v == "SEKOYA POP" && t.contains("conv") {
        return "Kg Convencional North Bay".to_string();
    }
    if matches!(v.as_str(), "SEKOYA POP" | "SEKOYA BEAUTY") && t.contains("org") {
        return "Kg Orgánico North Bay".to_string();
    }
    if matches!(v.as_str(), "BILOXI" | "VENTURA") {
        return "Kg Orgánico ACP".to_string();
    }
    if v == "IMPERIAL" && t.contains("conv") {
        return "Kg Convencional Hortifrut".to_string();
    }
    if matches!(v.as_str(), "ROCIO" | "IMPERIAL" | "MILAGROS" | "VARIEDADES") {
        return "Kg Orgánico Hortifrut".to_string();
    }
    if t.contains("org") {
        format!("Kg Orgánico {}", v)
    } else {
        format!("Kg Convencional {}", v)
    }
}

pub fn cumple_filtro_breeder(programa: &str, filtros: &[String]) -> bool {
    if filtros.is_empty() {
        return true;
    }
    let p_up = normalizar_texto(programa);
    for f in filtros {
        if programa == f {
            return true;
        }
        match f.as_str() {
            "North Bay" if p_up.contains("NORTH BAY") || p_up.contains("SEKOYA") => return true,
            "Hortifrut" if p_up.contains("HORTIFRUT") => return true,
            "OZ Blue" if p_up.contains("OZ BLUE") || p_up.contains("OZBLU") => return true,
            "Planasa" if p_up.contains("PLANASA") => return true,
            "ACP" if p_up.contains("ACP") => return true,
            "Test Block" if p_up.contains("TEST") || p_up.contains("VIVERO") || p_up.contains("TB") => return true,
            _ => {}
        }
    }
    false
}

pub fn modulo_base_str(modulo: &str) -> String {
    let s = modulo.trim();
    let base = s.split('.').next().unwrap_or(s);
    let digits: String = base.chars().filter(|c| c.is_ascii_digit()).collect();
    if let Ok(n) = digits.parse::<i32>() {
        n.to_string()
    } else {
        s.to_string()
    }
}

pub fn modulo_base_num(modulo: &str) -> Option<i32> {
    modulo_base_str(modulo).parse::<i32>().ok()
}

pub fn turno_base_str(turno: &str) -> String {
    let digits: String = turno.trim().chars().filter(|c| c.is_ascii_digit()).collect();
    if let Ok(n) = digits.parse::<i32>() {
        n.to_string()
    } else {
        turno.trim().to_string()
    }
}

pub fn normalizar_modulo_acp(modulo: &str, turno: &str, campana: &str) -> String {
    let mod_chr = modulo.trim();
    let t_num = turno_base_str(turno).parse::<i32>().unwrap_or(0);
    let es_2026 = campana.contains("2026") || campana.starts_with("26") || campana.is_empty();

    if es_2026 && matches!(mod_chr, "13.1" | "13.2") {
        return "13".to_string();
    }
    if es_2026 && matches!(mod_chr, "14.1" | "14.2") {
        return "14".to_string();
    }
    if !es_2026 && mod_chr == "13" {
        if (1..=9).contains(&t_num) { return "13.1".to_string(); }
        if t_num >= 10 { return "13.2".to_string(); }
    }
    if !es_2026 && mod_chr == "14" {
        if (1..=8).contains(&t_num) { return "14.1".to_string(); }
        if t_num >= 9 { return "14.2".to_string(); }
    }
    if mod_chr == "9" {
        if (1..=11).contains(&t_num) { return "9.2".to_string(); }
        if t_num >= 12 { return "9.1".to_string(); }
    }
    if mod_chr == "11" {
        if (1..=12).contains(&t_num) { return "11.1".to_string(); }
        if t_num >= 13 { return "11.2".to_string(); }
    }
    mod_chr.to_string()
}

pub fn normalizar_sector_acp(sector: &str, modulo: &str) -> String {
    let m = modulo.trim();
    if matches!(m, "9" | "9.1" | "9.2" | "11" | "11.1" | "11.2" | "12") {
        "9".to_string()
    } else {
        sector.trim().to_string()
    }
}

pub fn orden_semana_campana(sem: i32) -> i32 {
    if sem < 20 { sem + 53 } else { sem }
}

pub fn dia_index(dia: &str) -> Option<usize> {
    let d = normalizar_texto(dia);
    match d.as_str() {
        "LUNES" => Some(0),
        "MARTES" => Some(1),
        "MIERCOLES" => Some(2),
        "JUEVES" => Some(3),
        "VIERNES" => Some(4),
        "SABADO" => Some(5),
        _ => None,
    }
}

pub fn grupos_modulos_lista() -> Vec<(&'static str, Vec<&'static str>)> {
    vec![
        ("COSECHA MOD 1,2y3 / 2026", vec!["1", "2", "3"]),
        ("COSECHA - LABORES SECTOR 8", vec!["4", "5", "6", "7", "12"]),
        ("REPORTES COSECHA S9", vec!["8", "9", "9.1", "9.2", "11", "11.1", "11.2"]),
        ("Cosecha M10-M13-M14", vec!["10", "13", "13.1", "13.2", "14", "14.1", "14.2"]),
    ]
}

pub fn expandir_grupos_modulos(grupos_sel: &[String]) -> HashSet<String> {
    let mut set = HashSet::new();
    let mapa = grupos_modulos_lista();
    for g in grupos_sel {
        for (name, mods) in &mapa {
            if g == name {
                for m in mods {
                    set.insert((*m).to_string());
                }
            }
        }
    }
    set
}

pub fn calcular_factor_frecuencia(diff_dias: f64, frec_base: f64, elasticidad_pct: f64) -> (f64, f64) {
    let fb = if frec_base > 0.0 { frec_base } else { 7.0 };
    let el = if elasticidad_pct >= 0.0 { elasticidad_pct } else { 70.0 };
    if diff_dias.abs() < 1e-6 {
        return (1.0, 0.0);
    }
    let alpha = el / 100.0;
    let factor_raw = 1.0 + alpha * (diff_dias / fb);
    let factor_clamped = factor_raw.clamp(0.40, 1.60);
    let delta_pct = (factor_clamped - 1.0) * 100.0;
    (factor_clamped, delta_pct)
}

pub fn inferir_tipo_modulo(modulo: &str, tipo_raw: &str) -> String {
    let t = tipo_raw.trim();
    if !t.is_empty() {
        return t.to_string();
    }
    match modulo_base_num(modulo) {
        Some(5 | 6 | 7) => "Convencional".to_string(),
        _ => "Orgánico".to_string(),
    }
}

pub fn orden_variedad_idx(var_resumen: &str) -> usize {
    const ORDEN: [&str; 14] = [
        "Biloxi O.", "Ventura O.", "Rocio", "Atlas Blue", "Imperial",
        "Madeira", "Malibu", "Manila", "Variedades",
        "Sekoya Pop C.", "Sekoya Beauty O.", "Sekoya Pop O.",
        "Magica C.", "Magica O.",
    ];
    ORDEN.iter().position(|x| *x == var_resumen).unwrap_or(99)
}

pub fn orden_programa_idx(prog: &str) -> usize {
    const ORDEN: [&str; 9] = [
        "Kg Convencional North Bay",
        "Kg Convencional Hortifrut",
        "Kg Convencional OZ Blue",
        "Kg Orgánico OZ Blue",
        "Kg Orgánico ACP",
        "Kg Orgánico Hortifrut",
        "Kg Planasa",
        "Kg vivero varios (Test Block)",
        "Kg Orgánico North Bay",
    ];
    ORDEN.iter().position(|x| *x == prog).unwrap_or(99)
}
