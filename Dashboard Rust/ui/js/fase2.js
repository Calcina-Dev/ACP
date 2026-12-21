(function () {
  "use strict";

  const invoke = window.__TAURI__?.core?.invoke;

  const f2 = {
    unidad: "kgha",
    capas: new Set(["rend", "proy", "flor"]),
    hmMetrica: "rendimiento",
    climaZona: "Filtrado 9",
    climaModo: "delta",
    groupBy: ["Programa"],
    compPasada: "total",
    lastFeno: null,
    lastEsc: null
  };

  function fmt(v, dec = 1) {
    if (v === null || v === undefined || !isFinite(Number(v))) return "—";
    return Number(v).toLocaleString("en-US", {
      minimumFractionDigits: dec,
      maximumFractionDigits: dec
    });
  }

  function badgeDesvio(pct) {
    if (pct === null || pct === undefined || !isFinite(Number(pct))) {
      return '<span style="color:#94A3B8;font-weight:700;">—</span>';
    }
    const n = Number(pct);
    const sign = n > 0 ? "+" : "";
    if (n > 0) {
      return `<span style="background:rgba(52,199,89,0.12);color:#16A34A;padding:3px 8px;border-radius:7px;font-weight:800;font-size:11.5px;">&#9679; ${sign}${n.toFixed(1)}%</span>`;
    }
    if (n < 0) {
      return `<span style="background:rgba(239,68,68,0.12);color:#DC2626;padding:3px 8px;border-radius:7px;font-weight:800;font-size:11.5px;">&#9679; ${n.toFixed(1)}%</span>`;
    }
    return '<span style="background:rgba(142,142,147,0.12);color:#475569;padding:3px 8px;border-radius:7px;font-weight:700;font-size:11.5px;">0.0%</span>';
  }

  function badgeTermino(pct) {
    if (pct === null || pct === undefined || !isFinite(Number(pct))) {
      return '<span style="color:#94A3B8;font-weight:700;">—</span>';
    }
    const n = Number(pct);
    if (n >= 99.5) {
      return '<span style="background:rgba(52,199,89,0.12);color:#16A34A;padding:3px 8px;border-radius:7px;font-weight:800;font-size:11.5px;">&#9679; 100%</span>';
    }
    if (n > 0) {
      return `<span style="background:rgba(0,122,255,0.12);color:#0284C7;padding:3px 8px;border-radius:7px;font-weight:800;font-size:11.5px;">&#9679; ${n.toFixed(1)}%</span>`;
    }
    return '<span style="background:rgba(142,142,147,0.12);color:#64748B;padding:3px 8px;border-radius:7px;font-weight:700;font-size:11.5px;">0.0%</span>';
  }

  function renderFenoKpis(k) {
    const el = document.getElementById("kpi-strip-feno");
    if (!el) return;
    const anomSign = (k.anom_avg || 0) >= 0 ? "+" : "";
    const florDelta = k.flor_delta_pct !== null
      ? `<span class="${k.flor_delta_pct >= 0 ? "kpi-pos" : "kpi-neg"}">${k.flor_delta_pct >= 0 ? "+" : ""}${fmt(k.flor_delta_pct, 1)}% vs S${k.flor_prev_sem}</span>`
      : "Primera lectura";
    const rendDelta = k.rend_delta_pct !== null
      ? `<span class="${k.rend_delta_pct >= 0 ? "kpi-pos" : "kpi-warn"}">${k.rend_delta_pct >= 0 ? "+" : ""}${fmt(k.rend_delta_pct, 1)}% vs S${k.semana - 1}</span>`
      : "Sin ref. S-1";
    const frecSub = k.frec_obj !== null
      ? ` · Obj. Frec: ${fmt(k.frec_obj, 1)} d`
      : ` · S${k.semana - 1}: ${fmt(k.rend_prev, 0)} kg/ha`;
    const corrTxt = k.corr_empalme !== null ? `r = ${fmt(k.corr_empalme, 2)}` : "Calibrado por maduración";

    el.innerHTML = `
      <div class="kpi-card">
        <div class="kpi-label"><span>Fenología &amp; Clima</span><span>Evaluación</span></div>
        <div class="kpi-value">${k.flor_avg !== null ? `${fmt(k.flor_avg, 1)} org/pl` : "—"}</div>
        <div class="kpi-sub">Mad: ${fmt(k.mad_avg, 1)}d · ${fmt(k.temp_avg, 1)}°C (Δ ${anomSign}${fmt(k.anom_avg, 1)}°C)</div>
      </div>
      <div class="kpi-card">
        <div class="kpi-label"><span>Factor &amp; Carga Floral</span><span>${k.flor_sem ? `Conteo S${k.flor_sem}` : "—"}</span></div>
        <div class="kpi-value">${k.flor_avg !== null ? `${fmt(k.flor_avg, 1)} org/pl` : "—"}</div>
        <div class="kpi-sub">${florDelta} · Maduración: ${fmt(k.mad_avg, 1)} d</div>
      </div>
      <div class="kpi-card">
        <div class="kpi-label"><span>Rendimiento &amp; Frecuencia</span><span>${k.frec_val !== null ? `Frec: ${fmt(k.frec_val, 1)} d` : `S${k.semana}`}</span></div>
        <div class="kpi-value">${k.rend_actual !== null ? `${fmt(k.rend_actual, 0)} kg/ha` : "—"}</div>
        <div class="kpi-sub">${rendDelta}${frecSub}</div>
      </div>
      <div class="kpi-card">
        <div class="kpi-label"><span>Empalme Conteo → Cosecha</span><span>Desfase</span></div>
        <div class="kpi-value">+${k.lag_sem} semanas</div>
        <div class="kpi-sub">${corrTxt} · Alineación floral activa</div>
      </div>`;
  }

  function renderEvolucion(data) {
    const el = document.getElementById("plot-feno-historico");
    if (!el || typeof Plotly === "undefined") return;
    const pts = data.evolucion || [];
    if (pts.length === 0) {
      el.innerHTML = '<div style="padding:50px;text-align:center;color:#94A3B8;">Sin datos para los filtros seleccionados</div>';
      return;
    }
    const x = pts.map((p) => p.label);
    const isKgha = f2.unidad === "kgha";
    const lag = data.kpis.lag_sem || 0;
    const traces = [];

    if (f2.capas.has("rend")) {
      traces.push({
        x, y: pts.map((p) => p.val_real),
        name: isKgha ? "Real (kg/ha)" : "Real (t)",
        type: "scatter", mode: "lines+markers",
        line: { color: "#007AFF", width: 2.6 }
      });
      traces.push({
        x, y: pts.map((p) => p.val_aj),
        name: isKgha ? "Ajustada (kg/ha)" : "Ajustada (t)",
        type: "scatter", mode: "lines+markers",
        line: { color: "#10B981", width: 2.2, dash: "dash" },
        marker: { symbol: "diamond", size: 7 }
      });
    }
    if (f2.capas.has("proy")) {
      traces.push({
        x, y: pts.map((p) => p.val_proy),
        name: isKgha ? "Proyección (kg/ha)" : "Proyección (t)",
        type: "scatter", mode: "lines+markers",
        line: { color: "#64748B", width: 2.2, dash: "dot" },
        marker: { symbol: "circle-open", size: 6, color: "#475569" }
      });
    }
    if (f2.capas.has("flor")) {
      traces.push({
        x, y: pts.map((p) => p.flor),
        name: lag > 0 ? `Conteo Floral (+${lag} sem)` : "Conteo Floral (org/pl)",
        yaxis: "y2", type: "scatter", mode: "lines+markers",
        line: { color: "#6366F1", width: 2, dash: "dot" }
      });
    }
    if (f2.capas.has("fruto")) {
      traces.push({
        x, y: pts.map((p) => p.fruto),
        name: lag > 0 ? `Conteo Fruto (+${lag} sem)` : "Conteo Fruto (frut/pl)",
        yaxis: "y2", type: "scatter", mode: "lines+markers",
        line: { color: "#059669", width: 2, dash: "dot" }
      });
    }
    if (f2.capas.has("freq")) {
      traces.push({
        x, y: pts.map((p) => p.frec),
        name: "Frecuencia (días)",
        yaxis: "y2", type: "scatter", mode: "lines+markers",
        line: { color: "#D97706", width: 2.2, dash: "dot" },
        marker: { size: 5, color: "#D97706" }
      });
    }
    if (f2.capas.has("temp")) {
      traces.push({
        x, y: pts.map((p) => p.temp),
        name: "Temp. Media (°C)",
        yaxis: "y2", type: "scatter", mode: "lines",
        line: { color: "#F59E0B", width: 2 }
      });
    }

    window.acpPlot(el, traces, {
      xaxis: { title: "", gridcolor: "#F1F5F9" },
      yaxis: { title: isKgha ? "Rendimiento (kg/ha)" : "Volumen (t)", gridcolor: "#F1F5F9" },
      yaxis2: { title: "Fenología / Clima", overlaying: "y", side: "right", showgrid: false },
      legend: { orientation: "h", y: 1.13, x: 0 },
      hovermode: "x unified",
      margin: { l: 55, r: 55, t: 25, b: 32 },
      paper_bgcolor: "transparent",
      plot_bgcolor: "transparent"
    }, { displayModeBar: false, responsive: true });
  }

  function renderDona(items) {
    const el = document.getElementById("plot-dona-dias");
    if (!el || typeof Plotly === "undefined") return;
    if (!items || items.length === 0) {
      el.innerHTML = '<div style="padding:50px;text-align:center;color:#94A3B8;">Sin cosecha diaria registrada en esta semana</div>';
      return;
    }
    window.acpPlot(el, [{
      labels: items.map((d) => d.dia),
      values: items.map((d) => d.kg),
      type: "pie",
      hole: 0.58,
      marker: { colors: items.map((d) => d.color), line: { color: "#FFFFFF", width: 1.5 } },
      textinfo: "label+percent",
      hovertemplate: "<b>%{label}</b><br>%{value:,.0f} kg (%{percent})<extra></extra>"
    }], {
      showlegend: false,
      margin: { l: 10, r: 10, t: 10, b: 10 },
      paper_bgcolor: "transparent",
      plot_bgcolor: "transparent"
    }, { displayModeBar: false, responsive: true });
  }

  function renderHeatmapOperativo(hm) {
    const el = document.getElementById("hm-evaluaciones-modulo");
    if (!el || typeof Plotly === "undefined") return;
    if (!hm.x_labels.length || !hm.y_labels.length) {
      el.innerHTML = '<div style="padding:50px;text-align:center;color:#94A3B8;">Sin datos para el mapa de calor</div>';
      return;
    }
    let cscale = [[0, "#F8FAFC"], [0.35, "#BFDBFE"], [0.7, "#3B82F6"], [1, "#1E3A8A"]];
    let fmtTpl = "%{z:.0f}";
    if (hm.metric === "frecuencia") {
      cscale = [[0, "#C2E7C7"], [0.3, "#D5E593"], [0.55, "#E3D17A"], [0.8, "#DA9B5F"], [1, "#BF6A3B"]];
      fmtTpl = "%{z:.1f}";
    } else if (hm.metric === "floral") {
      cscale = [[0, "#FFFBEB"], [0.4, "#FDE68A"], [0.75, "#F59E0B"], [1, "#92400E"]];
    } else if (hm.metric === "fruto") {
      cscale = [[0, "#ECFDF5"], [0.4, "#A7F3D0"], [0.75, "#10B981"], [1, "#065F46"]];
    }
    window.acpPlot(el, [{
      x: hm.x_labels,
      y: hm.y_labels,
      z: hm.z_matrix,
      type: "heatmap",
      colorscale: cscale,
      texttemplate: fmtTpl,
      textfont: { size: 10 },
      colorbar: { title: { text: hm.unit, font: { size: 11 } }, thickness: 12 },
      hovertemplate: `<b>Módulo %{y} · %{x}</b><br>%{z:,.1f} ${hm.unit}<extra></extra>`
    }], {
      xaxis: { title: "" },
      yaxis: { title: "Módulo", type: "category" },
      margin: { l: 52, r: 15, t: 10, b: 32 },
      paper_bgcolor: "transparent",
      plot_bgcolor: "transparent"
    }, { displayModeBar: false, responsive: true });
  }

  function renderHeatmapClima(hm) {
    const el = document.getElementById("hm-clima-estacion");
    if (!el || typeof Plotly === "undefined") return;
    if (!hm.x_labels.length) {
      el.innerHTML = '<div style="padding:50px;text-align:center;color:#94A3B8;">Sin datos climáticos</div>';
      return;
    }
    const esDelta = hm.metric === "delta";
    const cscale = esDelta
      ? [[0, "#2563EB"], [0.5, "#F8FAFC"], [1, "#DC2626"]]
      : [[0, "#EFF6FF"], [0.45, "#FDE68A"], [0.8, "#F97316"], [1, "#B91C1C"]];

    window.acpPlot(el, [{
      x: hm.x_labels,
      y: hm.y_labels,
      z: hm.z_matrix,
      type: "heatmap",
      colorscale: cscale,
      zmid: esDelta ? 0 : undefined,
      texttemplate: esDelta ? "%{z:+.1f}°" : "%{z:.1f}°",
      textfont: { size: 11 },
      colorbar: { title: { text: hm.unit, font: { size: 11 } }, thickness: 12 },
      hovertemplate: `<b>${f2.climaZona} · %{x}</b><br>%{y}: <b>${esDelta ? "%{z:+.1f} °C vs hist." : "%{z:.1f} °C"}</b><extra></extra>`
    }], {
      xaxis: { title: "" },
      yaxis: { title: "" },
      margin: { l: 110, r: 15, t: 10, b: 32 },
      paper_bgcolor: "transparent",
      plot_bgcolor: "transparent"
    }, { displayModeBar: false, responsive: true });
  }

  async function refreshFenologia() {
    if (!invoke || typeof window.acpGetFilters !== "function") return;
    const data = await invoke("get_fenologia_view", {
      req: {
        filters: window.acpGetFilters(),
        unidad: f2.unidad,
        hm_metrica: f2.hmMetrica,
        clima_zona: f2.climaZona,
        clima_modo: f2.climaModo
      }
    });
    f2.lastFeno = data;
    renderFenoKpis(data.kpis);
    renderEvolucion(data);
    renderDona(data.dona_dias);
    renderHeatmapOperativo(data.hm_operativo);
    renderHeatmapClima(data.hm_clima);
  }

  function renderResumenAgrupadoByPasada(data) {
    if (!data) return;
    const modoP = f2.compPasada || "total";
    const subEl = document.getElementById("subtitulo-resumen-agrupado");
    if (subEl) {
      subEl.textContent = modoP === "1"
        ? "Solo 1ª Pasada: Proyección Oficial vs Último Ajuste (1ª) vs Real (1ª) en toneladas"
        : modoP === "2"
        ? "Solo 2ª Pasada: Último Ajuste (2ª) vs Cosecha Real (2ª) en toneladas"
        : "Total (1ª + 2ª Pasada): Proyección Oficial vs Último Ajuste vs Cosecha Real (hover desglosa pasadas)";
    }

    const allRows = data.resumen_agrupado || [];
    const rowsFiltered = modoP === "2"
      ? allRows.filter((r) => (Number(r.real_2da_t) || 0) > 0 || (Number(r.ult_aj_2da_t) || 0) > 0 || (Number(r.ha_rec_2da) || 0) > 0 || (Number(r.ha_aj_2da) || 0) > 0)
      : allRows;
    const top = rowsFiltered.slice(0, 18);

    const chartEl = document.getElementById("plot-resumen-agrupado");
    if (top.length === 0) {
      chartEl.innerHTML = '<div style="padding:90px 20px;text-align:center;color:#94A3B8;font-size:12.5px;">Sin actividad de 2ª Pasada en esta semana para los filtros actuales</div>';
    } else if (modoP === "2") {
      const maxY = Math.max(
        1,
        ...top.flatMap((r) => [Number(r.ult_aj_2da_t) || 0, Number(r.real_2da_t) || 0])
      ) * 1.18;
      window.acpPlot(chartEl, [
        { x: top.map((r) => r.etiqueta), y: top.map((r) => r.ult_aj_2da_t || 0), name: "Último Ajuste (2ª Pas)", type: "bar", marker: { color: "#10B981" }, hovertemplate: "<b>%{x}</b><br>Últ. Ajuste 2ª Pas: %{y:.1f} t<extra></extra>" },
        { x: top.map((r) => r.etiqueta), y: top.map((r) => r.real_2da_t || 0), name: "Real (2ª Pas)", type: "bar", marker: { color: "#0F172A" }, hovertemplate: "<b>%{x}</b><br>Real 2ª Pas: %{y:.1f} t<extra></extra>" }
      ], {
        barmode: "group",
        xaxis: { title: "", tickangle: -25, automargin: true },
        yaxis: { title: "Toneladas (t)", range: [0, maxY], gridcolor: "#F1F5F9" },
        legend: { orientation: "h", y: 1.14, x: 0 },
        margin: { l: 52, r: 15, t: 28, b: 95 },
        paper_bgcolor: "transparent",
        plot_bgcolor: "transparent"
      }, { displayModeBar: false, responsive: true });
    } else if (modoP === "1") {
      const maxY = Math.max(
        1,
        ...top.flatMap((r) => [Number(r.proy_t) || 0, Number(r.ult_aj_1ra_t) || 0, Number(r.real_1ra_t) || 0])
      ) * 1.15;
      window.acpPlot(chartEl, [
        { x: top.map((r) => r.etiqueta), y: top.map((r) => r.proy_t), name: "Proyección", type: "bar", marker: { color: "#93C5FD" }, hovertemplate: "<b>%{x}</b><br>Proyección: %{y:.1f} t<extra></extra>" },
        { x: top.map((r) => r.etiqueta), y: top.map((r) => r.ult_aj_1ra_t), name: "Último Ajuste (1ª Pas)", type: "bar", marker: { color: "#10B981" }, hovertemplate: "<b>%{x}</b><br>Últ. Ajuste 1ª Pas: %{y:.1f} t<extra></extra>" },
        { x: top.map((r) => r.etiqueta), y: top.map((r) => r.real_1ra_t), name: "Real (1ª Pas)", type: "bar", marker: { color: "#0F172A" }, hovertemplate: "<b>%{x}</b><br>Real 1ª Pas: %{y:.1f} t<extra></extra>" }
      ], {
        barmode: "group",
        xaxis: { title: "", tickangle: -25, automargin: true },
        yaxis: { title: "Toneladas (t)", range: [0, maxY], gridcolor: "#F1F5F9" },
        legend: { orientation: "h", y: 1.14, x: 0 },
        margin: { l: 52, r: 15, t: 28, b: 95 },
        paper_bgcolor: "transparent",
        plot_bgcolor: "transparent"
      }, { displayModeBar: false, responsive: true });
    } else {
      const maxY = Math.max(
        1,
        ...top.flatMap((r) => [Number(r.proy_t) || 0, Number(r.ultimo_ajuste_t) || 0, Number(r.real_t) || 0])
      ) * 1.15;
      const ajHover = top.map((r) => {
        const has2 = (Number(r.ult_aj_2da_t) || 0) > 0;
        return has2
          ? `<b>${r.etiqueta}</b><br>Últ. Ajuste Total: ${fmt(r.ultimo_ajuste_t, 1)} t<br>· 1ª Pas: ${fmt(r.ult_aj_1ra_t, 1)} t · 2ª Pas: ${fmt(r.ult_aj_2da_t, 1)} t`
          : `<b>${r.etiqueta}</b><br>Últ. Ajuste: ${fmt(r.ultimo_ajuste_t, 1)} t`;
      });
      const realHover = top.map((r) => {
        const has2 = (Number(r.real_2da_t) || 0) > 0;
        return has2
          ? `<b>${r.etiqueta}</b><br>Real Total: ${fmt(r.real_t, 1)} t<br>· 1ª Pas: ${fmt(r.real_1ra_t, 1)} t · 2ª Pas: ${fmt(r.real_2da_t, 1)} t`
          : `<b>${r.etiqueta}</b><br>Real: ${fmt(r.real_t, 1)} t`;
      });
      window.acpPlot(chartEl, [
        { x: top.map((r) => r.etiqueta), y: top.map((r) => r.proy_t), name: "Proyección", type: "bar", marker: { color: "#93C5FD" }, hovertemplate: "<b>%{x}</b><br>Proyección: %{y:.1f} t<extra></extra>" },
        { x: top.map((r) => r.etiqueta), y: top.map((r) => r.ultimo_ajuste_t), name: "Último Ajuste", type: "bar", marker: { color: "#10B981" }, customdata: ajHover, hovertemplate: "%{customdata}<extra></extra>" },
        { x: top.map((r) => r.etiqueta), y: top.map((r) => r.real_t), name: "Real", type: "bar", marker: { color: "#0F172A" }, customdata: realHover, hovertemplate: "%{customdata}<extra></extra>" }
      ], {
        barmode: "group",
        xaxis: { title: "", tickangle: -25, automargin: true },
        yaxis: { title: "Toneladas (t)", range: [0, maxY], gridcolor: "#F1F5F9" },
        legend: { orientation: "h", y: 1.14, x: 0 },
        margin: { l: 52, r: 15, t: 28, b: 95 },
        paper_bgcolor: "transparent",
        plot_bgcolor: "transparent"
      }, { displayModeBar: false, responsive: true });
    }

    // Tabla Resumen Agrupada con separación explícita de 1ª y 2ª Pasada + fila TOTAL
    let totArea = 0, totProy = 0, totAj = 0, totAj1 = 0, totAj2 = 0, hasAjAny = false;
    let totReal = 0, totReal1 = 0, totReal2 = 0, totHa1 = 0, totHa2 = 0;
    let wFrecNum = 0, wFrecDen = 0, wFlorNum = 0, wFlorDen = 0, wFrutNum = 0, wFrutDen = 0;

    const agrRows = rowsFiltered
      .map((r) => {
        const aHa = Number(r.area_ha) || 0;
        const pT = Number(r.proy_t) || 0;
        const rT = Number(r.real_t) || 0;
        const r1T = Number(r.real_1ra_t) || 0;
        const r2T = Number(r.real_2da_t) || 0;
        const h1 = Number(r.ha_rec_1ra) || 0;
        const h2 = Number(r.ha_rec_2da) || 0;
        totArea += aHa;
        totProy += pT;
        totReal += rT;
        totReal1 += r1T;
        totReal2 += r2T;
        totHa1 += h1;
        totHa2 += h2;
        if (r.ultimo_ajuste_t !== null && r.ultimo_ajuste_t !== undefined && isFinite(Number(r.ultimo_ajuste_t))) {
          hasAjAny = true;
          totAj += Number(r.ultimo_ajuste_t) || 0;
          totAj1 += Number(r.ult_aj_1ra_t) || 0;
          totAj2 += Number(r.ult_aj_2da_t) || 0;
        }
        const w = aHa > 0 ? aHa : 1;
        if (r.frec_d !== null && r.frec_d !== undefined && isFinite(Number(r.frec_d))) {
          wFrecNum += Number(r.frec_d) * w; wFrecDen += w;
        }
        if (r.floral_pl !== null && r.floral_pl !== undefined && isFinite(Number(r.floral_pl))) {
          wFlorNum += Number(r.floral_pl) * w; wFlorDen += w;
        }
        if (r.fruto_pl !== null && r.fruto_pl !== undefined && isFinite(Number(r.fruto_pl))) {
          wFrutNum += Number(r.fruto_pl) * w; wFrutDen += w;
        }

        const hasAj2 = (Number(r.ult_aj_2da_t) || 0) > 0.01;
        const hasRe2 = (Number(r.real_2da_t) || 0) > 0.01;
        const ajCell = modoP === "1"
          ? `<strong>${fmt(r.ult_aj_1ra_t, 1)}</strong>`
          : modoP === "2"
          ? `<strong>${fmt(r.ult_aj_2da_t, 1)}</strong>`
          : `<strong>${fmt(r.ultimo_ajuste_t, 1)}</strong>${hasAj2 ? `<div style="font-size:10px;color:#64748B;font-weight:500;">1ª: ${fmt(r.ult_aj_1ra_t, 1)} · 2ª: ${fmt(r.ult_aj_2da_t, 1)}</div>` : ""}`;
        const realCell = modoP === "1"
          ? `<strong>${fmt(r.real_1ra_t, 1)}</strong>`
          : modoP === "2"
          ? `<strong>${fmt(r.real_2da_t, 1)}</strong>`
          : `<strong>${fmt(r.real_t, 1)}</strong>${hasRe2 ? `<div style="font-size:10px;color:#64748B;font-weight:500;">1ª: ${fmt(r.real_1ra_t, 1)} · 2ª: ${fmt(r.real_2da_t, 1)}</div>` : ""}`;
        const av2Html = r.pct_avance_2da !== null && r.pct_avance_2da !== undefined
          ? `${badgeTermino(r.pct_avance_2da)}<div style="font-size:10px;color:#64748B;margin-top:1px;">${fmt(r.ha_rec_2da, 1)} ha</div>`
          : '<span style="color:#CBD5E1;">—</span>';
        return `
        <tr>
          <td style="font-weight:700;">${r.etiqueta}</td>
          <td class="num">${fmt(r.area_ha, 1)}</td>
          <td class="num">${fmt(r.proy_t, 1)}</td>
          <td class="num">${ajCell}</td>
          <td class="num">${realCell}</td>
          <td class="ctr">${badgeDesvio(r.delta_proy_pct)}</td>
          <td class="ctr">${badgeTermino(r.pct_avance_1ra)}<div style="font-size:10px;color:#64748B;margin-top:1px;">${fmt(r.ha_rec_1ra, 1)} ha</div></td>
          <td class="ctr">${av2Html}</td>
          <td class="num">${fmt(r.frec_d, 1)}</td>
          <td class="num">${fmt(r.floral_pl, 1)}</td>
          <td class="num">${fmt(r.fruto_pl, 1)}</td>
        </tr>`;
      })
      .join("");

    const totBrecha = hasAjAny && totProy > 0 ? ((totAj - totProy) / totProy) * 100 : null;
    const totAv1 = totArea > 0 ? Math.min(100, (totHa1 / totArea) * 100) : null;
    const hasTot2 = totHa2 > 0 || totReal2 > 0.01 || totAj2 > 0.01;
    const totAv2 = hasTot2 && totArea > 0 ? Math.min(100, (totHa2 / totArea) * 100) : null;
    const totAjCell = !hasAjAny
      ? "—"
      : modoP === "1"
      ? `<strong>${fmt(totAj1, 1)}</strong>`
      : modoP === "2"
      ? `<strong>${fmt(totAj2, 1)}</strong>`
      : `<strong>${fmt(totAj, 1)}</strong>${totAj2 > 0.01 ? `<div style="font-size:10px;color:#475569;font-weight:500;">1ª: ${fmt(totAj1, 1)} · 2ª: ${fmt(totAj2, 1)}</div>` : ""}`;
    const totRealCell = modoP === "1"
      ? `<strong>${fmt(totReal1, 1)}</strong>`
      : modoP === "2"
      ? `<strong>${fmt(totReal2, 1)}</strong>`
      : `<strong>${fmt(totReal, 1)}</strong>${totReal2 > 0.01 ? `<div style="font-size:10px;color:#475569;font-weight:500;">1ª: ${fmt(totReal1, 1)} · 2ª: ${fmt(totReal2, 1)}</div>` : ""}`;
    const totAv2Html = totAv2 !== null
      ? `${badgeTermino(totAv2)}<div style="font-size:10px;color:#475569;margin-top:1px;">${fmt(totHa2, 1)} ha</div>`
      : '<span style="color:#CBD5E1;">—</span>';
    const tfootHtml = rowsFiltered.length > 0 ? `
      <tfoot>
        <tr style="background:#F1F5F9;border-top:2px solid #CBD5E1;font-weight:700;">
          <td style="font-weight:800;color:#0F172A;">TOTAL</td>
          <td class="num" style="font-weight:800;">${fmt(totArea, 1)}</td>
          <td class="num" style="font-weight:800;">${fmt(totProy, 1)}</td>
          <td class="num">${totAjCell}</td>
          <td class="num">${totRealCell}</td>
          <td class="ctr">${badgeDesvio(totBrecha)}</td>
          <td class="ctr">${badgeTermino(totAv1)}<div style="font-size:10px;color:#475569;margin-top:1px;">${fmt(totHa1, 1)} ha</div></td>
          <td class="ctr">${totAv2Html}</td>
          <td class="num" style="font-weight:700;">${wFrecDen > 0 ? fmt(wFrecNum / wFrecDen, 1) : "—"}</td>
          <td class="num" style="font-weight:700;">${wFlorDen > 0 ? fmt(wFlorNum / wFlorDen, 1) : "—"}</td>
          <td class="num" style="font-weight:700;">${wFrutDen > 0 ? fmt(wFrutNum / wFrutDen, 1) : "—"}</td>
        </tr>
      </tfoot>` : "";

    const ajColTitle = modoP === "1" ? "Últ. Aj. 1ª (t)" : modoP === "2" ? "Últ. Aj. 2ª (t)" : "Últ. Aj. (t)";
    const realColTitle = modoP === "1" ? "Real 1ª (t)" : modoP === "2" ? "Real 2ª (t)" : "Real (t)";
    const agrTblEl = document.getElementById("tbl-resumen-agrupado");
    agrTblEl.innerHTML = `
      <table class="rust-table">
        <thead><tr>
          <th>${data.group_label}</th><th class="num">Área (ha)</th><th class="num">Proy. (t)</th>
          <th class="num">${ajColTitle}</th><th class="num">${realColTitle}</th><th class="ctr">Brecha %</th>
          <th class="ctr">Avance 1ª %</th><th class="ctr">Avance 2ª %</th><th class="num">Frec. (d)</th><th class="num">Floral</th><th class="num">Fruto</th>
        </tr></thead>
        <tbody>${agrRows || '<tr><td colspan="11" style="text-align:center;color:#94A3B8;padding:18px;">Sin registros</td></tr>'}</tbody>
        ${tfootHtml}
      </table>`;
    if (window.acpEnhanceTable) window.acpEnhanceTable(agrTblEl);
  }

  function renderEscenariosView(data) {
    f2.lastEsc = data;
    document.getElementById("titulo-resumen-agrupado").textContent =
      `Resumen Agrupado por ${data.group_label} (Semana ${data.semana})`;

    // 1. Gráfico horizontal Escenarios vs Real vs Proyección
    const bars = [
      { lbl: "Proyección Oficial", ton: data.proy_t, col: "#3B82F6", txt: `${fmt(data.proy_t, 1)} t` },
      { lbl: `Cosecha Real S${data.semana}`, ton: data.real_t, col: "#0F172A", txt: `${fmt(data.real_t, 1)} t (Real)` }
    ];
    (data.escenarios || []).slice().reverse().forEach((e) => {
      const pctTxt = e.delta_vs_real_pct !== null && data.real_t > 0
        ? ` (${e.delta_vs_real_pct >= 0 ? "+" : ""}${fmt(e.delta_vs_real_pct, 1)}% vs Real)`
        : e.delta_vs_proy_pct !== null
        ? ` (${e.delta_vs_proy_pct >= 0 ? "+" : ""}${fmt(e.delta_vs_proy_pct, 1)}% vs Proy)`
        : "";
      bars.push({
        lbl: e.escenario_nombre,
        ton: e.total_aj_t,
        col: "#10B981",
        txt: `${fmt(e.total_aj_t, 1)} t${pctTxt}`
      });
    });
    const revBars = bars.slice().reverse();
    const maxX = Math.max(1, ...revBars.map((b) => b.ton)) * 1.45;

    window.acpPlot(document.getElementById("plot-escenarios-vs-real"), [{
      x: revBars.map((b) => b.ton),
      y: revBars.map((b) => b.lbl),
      type: "bar",
      orientation: "h",
      marker: { color: revBars.map((b) => b.col) },
      text: revBars.map((b) => b.txt),
      textposition: "outside",
      cliponaxis: false,
      textfont: { size: 11.5, color: "#0F172A" },
      hovertemplate: "<b>%{y}</b><br>%{text}<extra></extra>"
    }], {
      xaxis: { title: "Toneladas (t)", range: [0, maxX], gridcolor: "#F1F5F9" },
      yaxis: { title: "" },
      shapes: [{
        type: "line", x0: data.real_t, x1: data.real_t, y0: -0.5, y1: revBars.length - 0.5,
        line: { color: "#0F172A", width: 1.6, dash: "dot" }
      }],
      margin: { l: 170, r: 45, t: 12, b: 35 },
      paper_bgcolor: "transparent",
      plot_bgcolor: "transparent"
    }, { displayModeBar: false, responsive: true });

    // 2. Gráfico Resumen Agrupado + 4. Tabla Resumen Agrupada (separados por pasada)
    renderResumenAgrupadoByPasada(data);

    // 3. Tabla Escenarios Guardados (compacta: Real Prev + Pend = Total Aj.)
    const pctProyReal = data.real_t > 0 && data.proy_t > 0 ? ((data.proy_t - data.real_t) / data.real_t) * 100 : null;
    const pal = ["#4338CA", "#B45309", "#6D28D9", "#0369A1", "#BE185D", "#0F766E"];
    let escRowsHtml = `
      <tr>
        <td style="padding:6px 9px;"><span style="background:rgba(59,130,246,0.12);color:#1D4ED8;padding:2px 7px;border-radius:6px;font-weight:800;font-size:11.5px;">&#9679; Proyección Oficial</span></td>
        <td class="ctr" style="padding:6px 8px;font-size:11.5px;">S${data.semana}</td>
        <td class="num" style="padding:6px 8px;">${fmt(data.proy_t, 1)}</td>
        <td class="num" style="padding:6px 8px;"><strong>${fmt(data.real_t, 1)}</strong> <span style="color:#94A3B8;font-size:10px;">(Hoy)</span></td>
        <td class="num" style="padding:6px 8px;">—</td>
        <td class="num" style="padding:6px 8px;color:#1D4ED8;font-weight:700;">${fmt(data.proy_t, 1)}</td>
        <td class="ctr" style="padding:6px 8px;">${badgeDesvio(0)}</td>
        <td class="ctr" style="padding:6px 8px;">${badgeDesvio(pctProyReal)}</td>
      </tr>`;
    (data.escenarios || []).forEach((e, idx) => {
      const col = pal[idx % pal.length];
      const dTag = e.dia_desde ? ` <span style="color:#64748B;font-size:10px;font-weight:600;">(${e.dia_desde.slice(0, 3)}+)</span>` : "";
      escRowsHtml += `
        <tr>
          <td style="padding:6px 9px;color:${col};font-weight:700;">${e.escenario_nombre}${dTag}</td>
          <td class="ctr" style="padding:6px 8px;font-size:11.5px;color:#475569;">${e.fecha}</td>
          <td class="num" style="padding:6px 8px;">${fmt(e.proy_t, 1)}</td>
          <td class="num" style="padding:6px 8px;"><strong>${fmt(e.real_prev_t, 1)}</strong></td>
          <td class="num" style="padding:6px 8px;">${fmt(e.pend_t, 1)}</td>
          <td class="num" style="padding:6px 8px;"><strong>${fmt(e.total_aj_t, 1)}</strong></td>
          <td class="ctr" style="padding:6px 8px;">${badgeDesvio(e.delta_vs_proy_pct)}</td>
          <td class="ctr" style="padding:6px 8px;">${badgeDesvio(e.delta_vs_real_pct)}</td>
        </tr>`;
    });
    const escTblEl = document.getElementById("tbl-escenarios-semana");
    escTblEl.innerHTML = `
      <table class="rust-table" style="font-size:12px;">
        <thead><tr>
          <th style="padding:6px 9px;">Escenario</th><th class="ctr" style="padding:6px 8px;">Fecha</th><th class="num" style="padding:6px 8px;">Proy. (t)</th>
          <th class="num" style="padding:6px 8px;" title="Cosecha Real acumulada previa al día de inicio del escenario">Real Prev. (t)</th><th class="num" style="padding:6px 8px;" title="Kilos pendientes proyectados desde el día de inicio del escenario">Pend. (t)</th><th class="num" style="padding:6px 8px;" title="Real Prev. + Pend.">Total Aj. (t)</th>
          <th class="ctr" style="padding:6px 8px;">% vs Proy</th><th class="ctr" style="padding:6px 8px;">% vs Real</th>
        </tr></thead>
        <tbody>${escRowsHtml}</tbody>
      </table>`;
    if (window.acpEnhanceTable) window.acpEnhanceTable(escTblEl);
  }

  async function refreshEscenarios() {
    if (!invoke || typeof window.acpGetFilters !== "function") return;
    const dims = typeof window.acpGetGroupBy === "function" ? window.acpGetGroupBy() : f2.groupBy;
    const data = await invoke("get_escenarios_view", {
      req: {
        filters: window.acpGetFilters(),
        group_by: dims
      }
    });
    renderEscenariosView(data);
  }

  window.acpRefreshFase2 = async function (activeTab) {
    if (activeTab === "fenologia") await refreshFenologia();
    else if (activeTab === "comparativo") await refreshEscenarios();
  };

  function bindFase2() {
    document.querySelectorAll("#seg-feno-unidad button").forEach((btn) => {
      btn.addEventListener("click", () => {
        document.querySelectorAll("#seg-feno-unidad button").forEach((b) => b.classList.remove("is-active"));
        btn.classList.add("is-active");
        f2.unidad = btn.dataset.val;
        refreshFenologia();
      });
    });

    document.querySelectorAll("#feno-capas-bar button").forEach((btn) => {
      btn.addEventListener("click", () => {
        const c = btn.dataset.capa;
        if (f2.capas.has(c)) {
          if (f2.capas.size > 1) {
            f2.capas.delete(c);
            btn.classList.remove("is-active");
          }
        } else {
          f2.capas.add(c);
          btn.classList.add("is-active");
        }
        if (f2.lastFeno) renderEvolucion(f2.lastFeno);
      });
    });

    document.getElementById("sel-hm-metrica").addEventListener("change", (e) => {
      f2.hmMetrica = e.target.value;
      refreshFenologia();
    });

    document.getElementById("sel-clima-zona").addEventListener("change", (e) => {
      f2.climaZona = e.target.value;
      refreshFenologia();
    });

    document.querySelectorAll("#seg-clima-modo button").forEach((btn) => {
      btn.addEventListener("click", () => {
        document.querySelectorAll("#seg-clima-modo button").forEach((b) => b.classList.remove("is-active"));
        btn.classList.add("is-active");
        f2.climaModo = btn.dataset.val;
        refreshFenologia();
      });
    });

    document.querySelectorAll("#seg-comp-pasada button").forEach((btn) => {
      btn.addEventListener("click", () => {
        document.querySelectorAll("#seg-comp-pasada button").forEach((b) => b.classList.remove("is-active"));
        btn.classList.add("is-active");
        f2.compPasada = btn.dataset.val;
        if (f2.lastEsc) renderResumenAgrupadoByPasada(f2.lastEsc);
      });
    });

    document.querySelectorAll("#esc-groupby-bar button").forEach((btn) => {
      btn.addEventListener("click", () => {
        const cur = typeof window.acpGetGroupBy === "function" ? window.acpGetGroupBy() : f2.groupBy;
        const dim = btn.dataset.dim;
        let next = cur.slice();
        if (next.includes(dim)) {
          if (next.length > 1) next = next.filter((x) => x !== dim);
        } else {
          next.push(dim);
        }
        f2.groupBy = next;
        if (typeof window.acpSetGroupBy === "function") window.acpSetGroupBy(next);
        else refreshEscenarios();
      });
    });
  }

  window.addEventListener("DOMContentLoaded", bindFase2);
})();
