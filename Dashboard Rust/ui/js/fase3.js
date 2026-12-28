(function () {
  "use strict";

  const invoke = window.__TAURI__?.core?.invoke;

  const f3 = {
    nivelDestrabe: "todas",
    faseMaduracion: "VERDE_F1",
    evalTipo: "todos",
    evalMetrica: "cumplimiento",
    evalResumenModo: "operativo",
    evalDiarioModo: "operativo",
    evalTopOkLimit: "10",
    evalTopErrLimit: "10",
    lastEvalData: null
  };

  function fmt(v, dec = 1) {
    if (v === null || v === undefined || !isFinite(Number(v))) return "—";
    return Number(v).toLocaleString("en-US", {
      minimumFractionDigits: dec,
      maximumFractionDigits: dec
    });
  }

  function showToast(msg, type = "success") {
    let t = document.getElementById("rust-toast");
    if (!t) {
      t = document.createElement("div");
      t.id = "rust-toast";
      t.style.cssText = "position:fixed;bottom:22px;right:22px;z-index:99999;padding:12px 18px;border-radius:12px;font-size:13px;font-weight:600;color:#fff;box-shadow:0 10px 26px rgba(15,23,42,0.22);max-width:460px;";
      document.body.appendChild(t);
    }
    t.style.background = type === "error" ? "#DC2626" : type === "loading" ? "#0F172A" : "#15803D";
    t.textContent = msg;
    t.style.display = "block";
    if (type !== "loading") {
      clearTimeout(t._timer);
      t._timer = setTimeout(() => { t.style.display = "none"; }, 4500);
    }
  }

  function renderDestrabe(data) {
    const k = data.kpis;
    document.getElementById("kpi-destrabe-strip").innerHTML = `
      <div class="kpi-card">
        <div class="kpi-label"><span>Alertas Rojas</span><span>Score ≥ 55</span></div>
        <div class="kpi-value kpi-neg">${k.n_roja_nuevo + k.n_roja_cola}</div>
        <div class="kpi-sub">${k.n_roja_nuevo} Destrabe Nuevo · ${k.n_roja_cola} Cola</div>
      </div>
      <div class="kpi-card">
        <div class="kpi-label"><span>Alertas Ámbar</span><span>Score 30–54</span></div>
        <div class="kpi-value kpi-warn">${k.n_ambar}</div>
        <div class="kpi-sub">Vigilancia preventiva de maduración</div>
      </div>
      <div class="kpi-card">
        <div class="kpi-label"><span>Sobreproyección (Azul)</span><span>Freno</span></div>
        <div class="kpi-value" style="color:#2563EB;">${k.n_azul}</div>
        <div class="kpi-sub">Proyección alta con bajo stock verde</div>
      </div>
      <div class="kpi-card">
        <div class="kpi-label"><span>Stock Verde &amp; Score</span><span>Promedio</span></div>
        <div class="kpi-value">${k.verde_avg !== null ? `${fmt(k.verde_avg, 0)} /pl` : "—"}</div>
        <div class="kpi-sub">Score medio: ${fmt(k.score_avg, 1)} / 100</div>
      </div>`;

    // 1. Matriz de Presión
    const valid = (data.filas || []).filter((r) => r.ratio_verde_avanz !== null && r.var_proy_vs_reals1_pct !== null);
    const elMat = document.getElementById("plot-destrabe-matriz");
    if (valid.length === 0) {
      elMat.innerHTML = '<div style="padding:50px;text-align:center;color:#94A3B8;">Sin datos suficientes para matriz de destrabe</div>';
    } else {
      const colMap = {
        "Roja — Destrabe Nuevo": "#DC2626",
        "Roja — Cola": "#EA580C",
        "Ámbar": "#F59E0B",
        "Azul — Sobreproyección": "#2563EB",
        "Normal": "#94A3B8"
      };
      const byLvl = {};
      valid.forEach((r) => {
        (byLvl[r.nivel_label] = byLvl[r.nivel_label] || []).push(r);
      });
      const xMax = Math.max(6.5, ...valid.map((r) => r.ratio_verde_avanz * 1.15));
      const yMin = Math.min(-65, ...valid.map((r) => r.var_proy_vs_reals1_pct * 1.15));
      const yMax = Math.max(65, ...valid.map((r) => r.var_proy_vs_reals1_pct * 1.15));

      const traces = Object.entries(byLvl).map(([lbl, rows]) => ({
        name: lbl,
        x: rows.map((r) => r.ratio_verde_avanz),
        y: rows.map((r) => r.var_proy_vs_reals1_pct),
        text: rows.map((r) => (r.nivel !== "NORMAL" || valid.length <= 18 ? `M${r.modulo}-T${r.turno}` : "")),
        hovertext: rows.map((r) =>
          `<b>M${r.modulo}-T${r.turno} (${r.variedad})</b><br>Estado: ${r.nivel_label} (Score ${r.score})<br>Ratio Verdes/Avanz: ${fmt(r.ratio_verde_avanz, 2)}x (Verdes: ${fmt(r.verde_pl, 0)}/pl)<br>Δ% Proy vs Real S-1: ${r.var_proy_vs_reals1_pct >= 0 ? "+" : ""}${fmt(r.var_proy_vs_reals1_pct, 1)}%`
        ),
        hoverinfo: "text",
        type: "scatter",
        mode: "markers+text",
        textposition: "top center",
        textfont: { size: 9.5, color: "#1E293B" },
        marker: { size: 11, opacity: 0.88, color: colMap[lbl] || "#94A3B8", line: { color: "#FFFFFF", width: 1.1 } }
      }));

      window.acpPlot(elMat, traces, {
        xaxis: { title: "Ratio Verdes / Fruta Avanzada", range: [0, xMax], zeroline: false, gridcolor: "#F1F5F9" },
        yaxis: { title: "Δ% Proyección (S) vs Real (S-1)", range: [yMin, yMax], zeroline: true, zerolinecolor: "#CBD5E1", gridcolor: "#F1F5F9" },
        shapes: [
          { type: "rect", x0: 4.0, x1: xMax, y0: yMin, y1: -15, fillcolor: "rgba(220,38,38,0.08)", line: { color: "rgba(220,38,38,0.35)", dash: "dot" } },
          { type: "rect", x0: 0, x1: 2.5, y0: 20, y1: yMax, fillcolor: "rgba(37,99,235,0.08)", line: { color: "rgba(37,99,235,0.35)", dash: "dot" } },
          { type: "line", x0: 4.0, x1: 4.0, y0: yMin, y1: yMax, line: { color: "#DC2626", dash: "dash", width: 1.1 } },
          { type: "line", x0: 0, x1: xMax, y0: -15, y1: -15, line: { color: "#EA580C", dash: "dash", width: 1.1 } }
        ],
        annotations: [
          { x: xMax * 0.97, y: yMin * 0.9, text: "ZONA CRÍTICA DE DESTRABE", showarrow: false, xanchor: "right", font: { size: 9.5, color: "#DC2626" } },
          { x: 0.15, y: yMax * 0.92, text: "ZONA DE SOBREPROYECCIÓN", showarrow: false, xanchor: "left", font: { size: 9.5, color: "#2563EB" } }
        ],
        legend: { orientation: "h", y: 1.14, x: 0, font: { size: 10 } },
        margin: { l: 55, r: 16, t: 32, b: 44 },
        paper_bgcolor: "transparent",
        plot_bgcolor: "transparent"
      }, { displayModeBar: false, responsive: true });
    }

    // 2. Semáforo Hermanos
    const elHer = document.getElementById("plot-destrabe-hermanos");
    const her = data.hermanos || [];
    if (her.length === 0) {
      elHer.innerHTML = '<div style="padding:50px;text-align:center;color:#94A3B8;">Sin datos de error S-1</div>';
    } else {
      window.acpPlot(elHer, [{
        x: her.map((h) => h.error_pct),
        y: her.map((h) => `M${h.modulo}`),
        type: "bar",
        orientation: "h",
        marker: {
          color: her.map((h) => h.error_pct >= 20 ? "#DC2626" : h.error_pct <= -20 ? "#2563EB" : "#64748B")
        },
        text: her.map((h) => `${h.error_pct >= 0 ? "+" : ""}${fmt(h.error_pct, 1)}%`),
        textposition: "outside",
        cliponaxis: false
      }], {
        xaxis: { title: "Error % (Real vs Proy S-1)", gridcolor: "#F1F5F9" },
        yaxis: { title: "", type: "category" },
        shapes: [
          { type: "line", x0: 20, x1: 20, y0: -0.5, y1: her.length - 0.5, line: { color: "#DC2626", dash: "dot", width: 1.2 } },
          { type: "line", x0: -20, x1: -20, y0: -0.5, y1: her.length - 0.5, line: { color: "#2563EB", dash: "dot", width: 1.2 } }
        ],
        margin: { l: 55, r: 45, t: 12, b: 40 },
        paper_bgcolor: "transparent",
        plot_bgcolor: "transparent"
      }, { displayModeBar: false, responsive: true });
    }

    // 3 y 4: Solo activos cuando se selecciona exactamente 1 Módulo y 1 Turno
    const t3 = document.getElementById("titulo-destrabe-g3");
    const t4 = document.getElementById("titulo-destrabe-g4");
    const g3Box = document.getElementById("ui-destrabe-g3");
    const g4Box = document.getElementById("ui-destrabe-g4");

    const bloqueoHtml = (txt) => `
      <div style="height:330px;display:flex;flex-direction:column;align-items:center;justify-content:center;background:#F8FAFC;border:1px solid #E2E8F0;border-radius:10px;padding:24px;text-align:center;">
        <div style="font-size:13px;font-weight:600;color:#334155;">Vista disponible para 1 turno a la vez</div>
        <div style="font-size:12px;color:#64748B;margin-top:4px;max-width:340px;">${txt}</div>
      </div>`;

    if (!data.turno_unico) {
      if (t3) t3.textContent = "3. Conteo de Fruta vs Cosecha (Por Turno)";
      if (t4) t4.textContent = "4. Maduración & Re-Forecast (Por Turno)";
      if (g3Box) g3Box.innerHTML = bloqueoHtml("Selecciona exactamente 1 Módulo y 1 Turno en los filtros superiores para visualizar la evolución semanal de fruta y cosecha.");
      if (g4Box) g4Box.innerHTML = bloqueoHtml("Selecciona exactamente 1 Módulo y 1 Turno en los filtros superiores para visualizar la curva de maduración vs temperatura y re-forecast.");
    } else {
      const tu = data.turno_unico;
      if (t3) t3.textContent = `3. Conteo de Fruta vs Cosecha — M${tu.modulo}-T${tu.turno}`;
      if (t4) t4.textContent = `4. Maduración & Re-Forecast — M${tu.modulo}-T${tu.turno}`;

      // Gráfico 3: Evolución del turno
      g3Box.innerHTML = '<div id="plot-destrabe-turno-evol" style="width:100%;height:340px;"></div>';
      const ev = tu.evol || [];
      if (ev.length === 0) {
        document.getElementById("plot-destrabe-turno-evol").innerHTML = '<div style="padding:50px;text-align:center;color:#94A3B8;">Sin datos históricos para este turno</div>';
      } else {
        const x = ev.map((p) => p.label);
        window.acpPlot(document.getElementById("plot-destrabe-turno-evol"), [
          { x, y: ev.map((p) => p.kg), name: "Cosecha Real (kg)", type: "bar", marker: { color: "rgba(15, 23, 42, 0.16)" } },
          { x, y: ev.map((p) => p.verde_pl), name: "Fruto Verde /pl", yaxis: "y2", type: "scatter", mode: "lines+markers", line: { color: "#10B981", width: 2.4 } },
          { x, y: ev.map((p) => p.avanzada_pl), name: "Fruta Avanzada (F1+F2+Cr+Mad) /pl", yaxis: "y2", type: "scatter", mode: "lines+markers", line: { color: "#DC2626", width: 2.4 } }
        ], {
          xaxis: { title: "" },
          yaxis: { title: "Kg Cosechados", gridcolor: "#F1F5F9" },
          yaxis2: { title: "Frutos / Planta", overlaying: "y", side: "right", showgrid: false },
          legend: { orientation: "h", y: 1.15, x: 0, font: { size: 10.5 } },
          hovermode: "x unified",
          margin: { l: 55, r: 50, t: 25, b: 32 },
          paper_bgcolor: "transparent",
          plot_bgcolor: "transparent"
        }, { displayModeBar: false, responsive: true });
      }

      // Gráfico 4: Maduración vs Temperatura (arriba) + Re-Forecast (abajo)
      g4Box.innerHTML = `
        <div id="plot-destrabe-turno-mad" style="width:100%;height:190px;"></div>
        <div id="plot-destrabe-turno-rf" style="width:100%;height:150px;"></div>`;

      const fase = f3.faseMaduracion || "VERDE_F1";
      const madRaw = tu.maduracion || [];
      const madOk = fase === "TODAS"
        ? madRaw
        : madRaw.filter((p) => (fase === "VERDE" ? p.verde : fase === "FASE1" ? p.fase1 : p.verde_f1) !== null);
      const elMad = document.getElementById("plot-destrabe-turno-mad");

      if (madOk.length < 2) {
        elMad.innerHTML = `<div style="padding:45px 12px;text-align:center;color:#94A3B8;font-size:12px;">Sin curvas de maduración 2026 suficientes para Módulo ${tu.modulo}</div>`;
      } else {
        const xm = madOk.map((p) => p.label);
        const tVals = madOk.map((p) => p.t_ventana).filter((v) => v !== null);
        const tRange = tVals.length >= 2 ? [Math.floor(Math.min(...tVals) - 1), Math.ceil(Math.max(...tVals) + 1)] : [20, 28];
        const tracesM = [];
        let shapesM = [];
        let yTitle = `Días (M${tu.modulo})`;
        let diasMax = 26;

        if (fase === "TODAS") {
          const allD = madOk.flatMap((p) => [p.verde, p.fase1, p.verde_f1]).filter((v) => v !== null);
          diasMax = Math.max(15, ...(allD.length ? allD : [15])) * 1.25;
          tracesM.push(
            { x: xm, y: madOk.map((p) => p.verde), name: "Verde", type: "scatter", mode: "lines+markers", line: { color: "#16A34A", width: 2 }, marker: { size: 5 } },
            { x: xm, y: madOk.map((p) => p.fase1), name: "Fase 1", type: "scatter", mode: "lines+markers", line: { color: "#2563EB", width: 2 }, marker: { size: 5 } },
            { x: xm, y: madOk.map((p) => p.verde_f1), name: "Verde + F1", type: "scatter", mode: "lines+markers+text", text: madOk.map((p) => p.verde_f1 !== null ? `${p.verde_f1.toFixed(1)}d` : ""), textposition: "top center", textfont: { size: 8.5, color: "#581C87" }, cliponaxis: false, line: { color: "#7E22CE", width: 2.2 }, marker: { size: 6 } }
          );
        } else {
          const colLn = fase === "VERDE" ? "#16A34A" : fase === "FASE1" ? "#2563EB" : "#7E22CE";
          const umbral = fase === "VERDE" ? 10 : fase === "FASE1" ? 12 : 22;
          yTitle = fase === "VERDE" ? `Días VERDE (M${tu.modulo})` : fase === "FASE1" ? `Días FASE 1 (M${tu.modulo})` : `Días VERDE+F1 (M${tu.modulo})`;
          const yVals = madOk.map((p) => (fase === "VERDE" ? p.verde : fase === "FASE1" ? p.fase1 : p.verde_f1));
          diasMax = Math.max(umbral + 4, ...yVals.filter((v) => v !== null)) * 1.3;
          tracesM.push({
            x: xm, y: yVals, name: yTitle, type: "scatter", mode: "lines+markers+text",
            text: yVals.map((v) => v !== null ? `${v.toFixed(1)}d` : ""),
            textposition: "top center", textfont: { size: 9, color: colLn }, cliponaxis: false,
            line: { color: colLn, width: 2.5 }, marker: { color: colLn, size: 6 }
          });
          shapesM = [{ type: "line", x0: 0, x1: xm.length - 1, y0: umbral, y1: umbral, line: { color: "#DC2626", dash: "dash", width: 1 } }];
        }

        if (tVals.length >= 2) {
          tracesM.push({
            x: xm, y: madOk.map((p) => p.t_ventana),
            name: `T° Prom (${tu.zona_clima})`, yaxis: "y2",
            type: "scatter", mode: "lines+markers",
            line: { color: "#EA580C", dash: "dot", width: 2.2 },
            marker: { color: "#EA580C", size: 6, symbol: "diamond" }
          });
        }

        window.acpPlot(elMad, tracesM, {
          xaxis: { title: "" },
          yaxis: { title: yTitle, range: [0, diasMax], gridcolor: "#F1F5F9" },
          yaxis2: { title: `T° (${tu.zona_clima})`, overlaying: "y", side: "right", range: tRange, showgrid: false, titlefont: { color: "#EA580C", size: 10 }, tickfont: { color: "#EA580C", size: 9.5 } },
          shapes: shapesM,
          legend: { orientation: "h", y: 1.26, x: 0, font: { size: 9.5 } },
          margin: { t: 30, r: 54, b: 24, l: 55 },
          paper_bgcolor: "transparent",
          plot_bgcolor: "transparent"
        }, { displayModeBar: false, responsive: true });
      }

      // Re-Forecast barras horizontales
      const rf = (tu.reforecast || []).slice().reverse();
      const maxRf = Math.max(100, ...rf.map((b) => b.kg)) * 1.32;
      window.acpPlot(document.getElementById("plot-destrabe-turno-rf"), [{
        x: rf.map((b) => b.kg),
        y: rf.map((b) => b.label),
        type: "bar",
        orientation: "h",
        marker: { color: rf.map((b) => b.color) },
        text: rf.map((b) => `${fmt(b.kg, 0)} kg`),
        textposition: "outside",
        cliponaxis: false
      }], {
        xaxis: { title: "Kg", range: [0, maxRf], gridcolor: "#F1F5F9" },
        yaxis: { title: "" },
        margin: { l: 82, r: 35, t: 6, b: 26 },
        paper_bgcolor: "transparent",
        plot_bgcolor: "transparent"
      }, { displayModeBar: false, responsive: true });
    }

    // Resumen narrativo de comportamiento por turno
    const compBox = document.getElementById("ui-resumen-comportamiento-turnos");
    if (compBox) {
      if (!data.mostrar_comportamiento) {
        compBox.innerHTML = `
          <div class="surface-card" style="padding:14px 18px;margin-bottom:0;">
            <div style="font-size:13px;font-weight:600;color:#0F172A;">Resumen de Comportamiento por Turno</div>
            <div style="font-size:12px;color:#64748B;margin-top:3px;">Selecciona 1 Módulo o uno o más Turnos en los filtros superiores para ver el análisis del comportamiento de cada turno.</div>
          </div>`;
      } else {
        const s = data.semana;
        const cards = (data.filas || []).slice(0, 30).map((r) => {
          const bStyle = r.nivel === "ROJA_NUEVO" ? "background:#FEF2F2;color:#B91C1C;border:1px solid #FECACA;"
            : r.nivel === "ROJA_COLA" ? "background:#FFF7ED;color:#C2410C;border:1px solid #FED7AA;"
            : r.nivel === "AMBAR" ? "background:#FFFBEB;color:#B45309;border:1px solid #FDE68A;"
            : r.nivel === "AZUL_SOBREPROY" ? "background:#EFF6FF;color:#1D4ED8;border:1px solid #BFDBFE;"
            : "background:#F1F5F9;color:#475569;border:1px solid #E2E8F0;";
          const parts = [];
          if (r.error_turno_s1_pct !== null) {
            parts.push(`En S${s - 1} cerró ${r.error_turno_s1_pct >= 0 ? "+" : ""}${fmt(r.error_turno_s1_pct, 1)}% vs proyección (${fmt(r.real_s1_kg, 0)} kg reales)`);
          } else if (r.real_s1_kg > 0) {
            parts.push(`En S${s - 1} registró ${fmt(r.real_s1_kg, 0)} kg reales`);
          }
          if (r.var_proy_vs_reals1_pct !== null) {
            parts.push(`para S${s} proyecta ${fmt(r.proy_s_kg, 0)} kg (${r.var_proy_vs_reals1_pct >= 0 ? "+" : ""}${fmt(r.var_proy_vs_reals1_pct, 1)}% vs Real S${s - 1})`);
          } else {
            parts.push(`para S${s} proyecta ${fmt(r.proy_s_kg, 0)} kg`);
          }
          if (r.verde_pl !== null) parts.push(`stock verde en ${fmt(r.verde_pl, 0)} frutos/pl (ratio ${fmt(r.ratio_verde_avanz, 1)}x)`);
          if (r.salto_avanz_pct !== null) parts.push(`fruta avanzada ${r.salto_avanz_pct >= 0 ? "+" : ""}${fmt(r.salto_avanz_pct, 1)}% vs conteo previo`);
          if (r.error_hermanos_s1_pct !== null) parts.push(`sesgo del módulo M${r.modulo} en S${s - 1}: ${r.error_hermanos_s1_pct >= 0 ? "+" : ""}${fmt(r.error_hermanos_s1_pct, 1)}%`);
          return `
            <div style="padding:10px 12px;border-bottom:1px solid #F1F5F9;display:flex;flex-direction:column;gap:4px;">
              <div style="display:flex;align-items:center;justify-content:space-between;gap:8px;flex-wrap:wrap;">
                <div style="font-size:12.5px;font-weight:700;color:#0F172A;">M${r.modulo}-T${r.turno} · ${r.variedad} <span style="font-weight:500;color:#64748B;margin-left:6px;">${r.breeder}</span></div>
                <span class="tabular" style="font-size:11px;font-weight:600;padding:2px 8px;border-radius:999px;${bStyle}">${r.nivel_label} · Score ${r.score}</span>
              </div>
              <div class="tabular" style="font-size:12px;color:#475569;line-height:1.45;">${parts.join("; ")}.</div>
            </div>`;
        }).join("");
        compBox.innerHTML = `
          <div class="surface-card" style="margin-bottom:0;">
            <div class="card-head" style="margin-bottom:8px;">
              <div>
                <h2 class="card-title">Resumen de Comportamiento por Turno (${(data.filas || []).length} turno(s))</h2>
                <p class="card-subtitle">Síntesis operativa de cierre S-1, proyección S, carga verde y sesgo de módulo</p>
              </div>
            </div>
            <div style="max-height:320px;overflow-y:auto;">${cards || '<div style="padding:12px;color:#94A3B8;font-size:12px;">Sin registros</div>'}</div>
          </div>`;
      }
    }

    // Ranking de Turnos con Riesgo de Destrabe
    const rowsHtml = (data.filas || []).slice(0, 60).map((r) => {
      const badgeCol = r.nivel.startsWith("ROJA") ? "#DC2626" : r.nivel === "AMBAR" ? "#D97706" : r.nivel === "AZUL_SOBREPROY" ? "#2563EB" : "#64748B";
      return `
        <tr>
          <td style="font-weight:700;">M${r.modulo}-T${r.turno}</td>
          <td>${r.variedad}</td>
          <td><span style="color:${badgeCol};font-weight:700;">${r.nivel_label}</span></td>
          <td class="num"><strong>${r.score}</strong></td>
          <td class="num">${fmt(r.verde_pl, 0)}</td>
          <td class="num">${fmt(r.ratio_verde_avanz, 1)}x</td>
          <td class="num">${r.var_proy_vs_reals1_pct !== null ? `${r.var_proy_vs_reals1_pct >= 0 ? "+" : ""}${fmt(r.var_proy_vs_reals1_pct, 1)}%` : "—"}</td>
        </tr>`;
    }).join("");
    const rankTblEl = document.getElementById("tbl-destrabe-ranking");
    rankTblEl.innerHTML = `
      <table class="rust-table">
        <thead><tr>
          <th>Turno</th><th>Variedad</th><th>Estado</th><th class="num">Score</th>
          <th class="num">Verde/pl</th><th class="num">Ratio</th><th class="num">Δ% Proy/Real</th>
        </tr></thead>
        <tbody>${rowsHtml || '<tr><td colspan="7" style="text-align:center;color:#94A3B8;padding:18px;">Sin alertas</td></tr>'}</tbody>
      </table>`;
    if (window.acpEnhanceTable) window.acpEnhanceTable(rankTblEl);
  }

  function renderEvalResumenTable() {
    const data = f3.lastEvalData;
    const el = document.getElementById("tbl-eval-resumen");
    if (!el || !data) return;
    const rows = data.resumen_conteo || [];
    const modo = f3.evalResumenModo || "operativo";

    if (rows.length === 0) {
      el.innerHTML = '<div style="text-align:center;color:#94A3B8;padding:18px;font-size:12px;">Sin datos de conteo para esta selección</div>';
      return;
    }

    if (modo === "operativo") {
      const body = rows.map((r) => {
        const isTot = r.categoria === "Total General";
        const st = isTot ? 'style="font-weight:700;background:#F8FAFC;"' : "";
        const plJ = r.pl_jornal_prog !== null && r.pl_jornal_prog !== undefined
          ? `${fmt(r.pl_jornal, 1)} / ${fmt(r.pl_jornal_prog, 1)}`
          : fmt(r.pl_jornal, 1);
        return `
          <tr ${st}>
            <td style="font-weight:700;">${r.categoria}</td>
            <td class="num">${r.jornales}${r.jornales_prog > 0 ? ` / ${r.jornales_prog}` : ""}</td>
            <td class="num">${fmt(r.puntos_eval, 0)} / ${fmt(r.puntos_prog, 0)}</td>
            <td class="num">${fmt(r.plantas, 0)} / ${fmt(r.plantas_prog, 0)}</td>
            <td class="num">${plJ}</td>
            <td class="num">${r.cumpl_pct !== null && r.cumpl_pct !== undefined ? `${fmt(r.cumpl_pct, 1)}%` : "—"}</td>
          </tr>`;
      }).join("");
      el.innerHTML = `
        <table class="rust-table">
          <thead><tr>
            <th>Evaluación</th><th class="num">Jorn. R/P</th><th class="num">Puntos E/P</th>
            <th class="num">Plantas E/P</th><th class="num">Plts/Jr R/P</th><th class="num">Cumpl. %</th>
          </tr></thead>
          <tbody>${body}</tbody>
        </table>`;
    } else if (modo === "organos") {
      const body = rows.map((r) => {
        const isTot = r.categoria === "Total General";
        const st = isTot ? 'style="font-weight:700;background:#F8FAFC;"' : "";
        return `
          <tr ${st}>
            <td style="font-weight:700;">${r.categoria}</td>
            <td class="num"><strong>${fmt(r.org_pl, 1)}</strong></td>
            <td class="num">${fmt(r.floral_pl, 1)}</td>
            <td class="num">${fmt(r.fruto_pl, 1)}</td>
            <td class="num">${fmt(r.plantas, 0)}</td>
            <td class="num">${fmt(r.pl_jornal, 1)}</td>
          </tr>`;
      }).join("");
      el.innerHTML = `
        <table class="rust-table">
          <thead><tr>
            <th>Evaluación</th><th class="num">Órg./Planta</th><th class="num">Floral/pl</th>
            <th class="num">Fruto/pl</th><th class="num">Plantas</th><th class="num">Plts/Jr</th>
          </tr></thead>
          <tbody>${body}</tbody>
        </table>`;
    } else {
      const body = rows.map((r) => {
        const isTot = r.categoria === "Total General";
        const st = isTot ? 'style="font-weight:700;background:#F8FAFC;"' : "";
        return `
          <tr ${st}>
            <td style="font-weight:700;white-space:nowrap;">${r.categoria}</td>
            <td class="num">${fmt(r.botones_pl, 1)}</td>
            <td class="num">${fmt(r.flores_pl, 1)}</td>
            <td class="num">${fmt(r.pequenas_pl, 1)}</td>
            <td class="num">${fmt(r.verdes_pl, 1)}</td>
            <td class="num">${fmt(r.fase1_pl, 1)}</td>
            <td class="num">${fmt(r.fase2_pl, 1)}</td>
            <td class="num">${fmt(r.cremas_pl, 1)}</td>
            <td class="num">${fmt(r.maduras_pl, 1)}</td>
            <td class="num">${fmt(r.cosech_pl, 1)}</td>
            <td class="num">${fmt(r.yemas_pl, 1)}</td>
          </tr>`;
      }).join("");
      el.innerHTML = `
        <table class="rust-table">
          <thead><tr>
            <th>Evaluación</th><th class="num">Bot.</th><th class="num">Flor</th>
            <th class="num">Peq.</th><th class="num">Verd.</th><th class="num">F1</th>
            <th class="num">F2</th><th class="num">Crem.</th><th class="num">Mad.</th>
            <th class="num">Cos.</th><th class="num">Yem.</th>
          </tr></thead>
          <tbody>${body}</tbody>
        </table>`;
    }
    if (window.acpEnhanceTable) window.acpEnhanceTable(el);
  }

  function renderEvalDiarioTable() {
    const data = f3.lastEvalData;
    const el = document.getElementById("tbl-eval-diario");
    if (!el || !data) return;
    const d = data.diario || [];
    const modo = f3.evalDiarioModo || "operativo";

    if (d.length === 0) {
      el.innerHTML = '<div style="text-align:center;color:#94A3B8;padding:18px;font-size:12px;">Sin datos diarios</div>';
      return;
    }

    const dayDot = (r) => {
      const bdr = r.dia === "Viernes" ? "border:1px solid #64748B;" : "";
      return `<span style="display:inline-block;width:8px;height:8px;border-radius:2px;background:${r.color};${bdr}margin-right:6px;"></span>${r.dia}`;
    };

    if (modo === "operativo") {
      const body = d.map((r) => {
        const plJ = r.pl_jornal_prog !== null && r.pl_jornal_prog !== undefined
          ? `${fmt(r.pl_jornal, 1)} / ${fmt(r.pl_jornal_prog, 1)}`
          : fmt(r.pl_jornal, 1);
        const cVal = r.cumpl_pct;
        const cCol = cVal === null || cVal === undefined
          ? "#64748B"
          : cVal >= 90 ? "#15803D" : cVal >= 50 ? "#D97706" : "#DC2626";
        const cTxt = cVal !== null && cVal !== undefined ? `${fmt(cVal, 1)}%` : "—";
        return `
          <tr>
            <td style="font-weight:700;white-space:nowrap;">${dayDot(r)}</td>
            <td class="num">${r.jornales}</td>
            <td class="num">${fmt(r.puntos_eval, 0)} / ${fmt(r.puntos_prog, 0)}</td>
            <td class="num">${fmt(r.plantas, 0)} / ${fmt(r.plantas_prog, 0)}</td>
            <td class="num">${plJ}</td>
            <td class="num" style="font-weight:700;color:${cCol};">${cTxt}</td>
            <td class="num">${fmt(r.frec_acum_pct, 1)}%</td>
          </tr>`;
      }).join("");
      el.innerHTML = `
        <table class="rust-table">
          <thead><tr>
            <th>Día</th><th class="num">Jorn.</th><th class="num">Puntos E/P</th>
            <th class="num">Plantas E/P</th><th class="num">Plts/Jr R/P</th><th class="num">Cumpl. %</th><th class="num">Acum %</th>
          </tr></thead>
          <tbody>${body}</tbody>
        </table>`;
    } else if (modo === "organos") {
      const body = d.map((r) => `
        <tr>
          <td style="font-weight:700;white-space:nowrap;">${dayDot(r)}</td>
          <td class="num"><strong>${fmt(r.org_pl, 1)}</strong></td>
          <td class="num">${fmt(r.floral_pl, 1)}</td>
          <td class="num">${fmt(r.fruto_pl, 1)}</td>
          <td class="num">${fmt(r.plantas, 0)}</td>
          <td class="num">${fmt(r.pl_jornal, 1)}</td>
        </tr>`).join("");
      el.innerHTML = `
        <table class="rust-table">
          <thead><tr>
            <th>Día</th><th class="num">Órg./Planta</th><th class="num">Floral/pl</th>
            <th class="num">Fruto/pl</th><th class="num">Plantas</th><th class="num">Plts/Jr</th>
          </tr></thead>
          <tbody>${body}</tbody>
        </table>`;
    } else {
      const body = d.map((r) => `
        <tr>
          <td style="font-weight:700;white-space:nowrap;">${dayDot(r)}</td>
          <td class="num">${fmt(r.botones_pl, 1)}</td>
          <td class="num">${fmt(r.flores_pl, 1)}</td>
          <td class="num">${fmt(r.pequenas_pl, 1)}</td>
          <td class="num">${fmt(r.verdes_pl, 1)}</td>
          <td class="num">${fmt(r.fase1_pl, 1)}</td>
          <td class="num">${fmt(r.fase2_pl, 1)}</td>
          <td class="num">${fmt(r.cremas_pl, 1)}</td>
          <td class="num">${fmt(r.maduras_pl, 1)}</td>
          <td class="num">${fmt(r.cosech_pl, 1)}</td>
          <td class="num">${fmt(r.yemas_pl, 1)}</td>
        </tr>`).join("");
      el.innerHTML = `
        <table class="rust-table">
          <thead><tr>
            <th>Día</th><th class="num">Bot.</th><th class="num">Flor</th>
            <th class="num">Peq.</th><th class="num">Verd.</th><th class="num">F1</th>
            <th class="num">F2</th><th class="num">Crem.</th><th class="num">Mad.</th>
            <th class="num">Cos.</th><th class="num">Yem.</th>
          </tr></thead>
          <tbody>${body}</tbody>
        </table>`;
    }
    if (window.acpEnhanceTable) window.acpEnhanceTable(el);
  }

  function renderEvaluaciones(data) {
    f3.lastEvalData = data;
    const k = data.kpis;
    const cumpCls = k.cumpl_pct !== null && k.cumpl_pct >= 85 ? "kpi-pos" : "kpi-warn";
    const plPctTxt = k.plantas_pct !== null && k.plantas_pct !== undefined ? `${fmt(k.plantas_pct, 1)}%` : "—";
    const ptPctTxt = k.puntos_pct !== null && k.puntos_pct !== undefined ? `${fmt(k.puntos_pct, 1)}%` : "—";
    const plJornRealProy = k.pl_jornal_prog !== null && k.pl_jornal_prog !== undefined
      ? `${fmt(k.pl_jornal, 1)} <span style="font-size:13px;font-weight:600;color:#64748B;">/ ${fmt(k.pl_jornal_prog, 1)}</span>`
      : fmt(k.pl_jornal, 1);
    const plJornDelta = k.pl_jornal_prog && k.pl_jornal_prog > 0
      ? ((k.pl_jornal / k.pl_jornal_prog) * 100)
      : null;
    const plJornCls = plJornDelta !== null ? (plJornDelta >= 95 ? "kpi-pos" : "kpi-warn") : "";
    const desglosePlJr = [
      k.pl_jornal_fases !== null && k.pl_jornal_fases !== undefined ? `Fases: ${fmt(k.pl_jornal_fases, 0)}` : null,
      k.pl_jornal_flores !== null && k.pl_jornal_flores !== undefined ? `Flores: ${fmt(k.pl_jornal_flores, 0)}` : null
    ].filter(Boolean).join(" · ");

    document.getElementById("kpi-eval-conteo-strip").innerHTML = `
      <div class="kpi-card">
        <div class="kpi-label"><span>Jornales Evaluación</span><span>S${k.semana}</span></div>
        <div class="kpi-value">${fmt(k.tot_jornales, 0)}${k.tot_jornales_prog > 0 ? ` <span style="font-size:13px;font-weight:600;color:#64748B;">/ ${fmt(k.tot_jornales_prog, 0)}</span>` : ""}</div>
        <div class="kpi-sub">${k.n_dias_act} días activos · ${fmt(k.jorn_dia, 1)} jr/día</div>
      </div>
      <div class="kpi-card">
        <div class="kpi-label"><span>Plantas Eval. / Prog.</span><span>${plPctTxt}</span></div>
        <div class="kpi-value">${fmt(k.tot_plantas, 0)} <span style="font-size:13px;font-weight:600;color:#64748B;">/ ${fmt(k.tot_plantas_prog, 0)}</span></div>
        <div class="kpi-sub">${k.valv_eval} válv. eval. · ${fmt(k.pl_valv, 1)} pl/válv</div>
      </div>
      <div class="kpi-card">
        <div class="kpi-label"><span>Puntos Eval. / Prog.</span><span>${ptPctTxt}</span></div>
        <div class="kpi-value">${fmt(k.n_puntos, 0)} <span style="font-size:13px;font-weight:600;color:#64748B;">/ ${fmt(k.n_puntos_prog, 0)}</span></div>
        <div class="kpi-sub">Cobertura de puntos de conteo</div>
      </div>
      <div class="kpi-card">
        <div class="kpi-label"><span>Plantas / Jornal</span><span>Real / Proy.</span></div>
        <div class="kpi-value ${plJornCls}">${plJornRealProy}</div>
        <div class="kpi-sub">${plJornDelta !== null ? `${fmt(plJornDelta, 1)}% meta · ` : ""}${desglosePlJr || "Rendimiento campo"}</div>
      </div>
      <div class="kpi-card">
        <div class="kpi-label"><span>Cumplimiento</span><span>Prog: ${k.valv_prog}</span></div>
        <div class="kpi-value ${cumpCls}">${k.cumpl_pct !== null ? `${fmt(k.cumpl_pct, 1)}%` : "—"}</div>
        <div class="kpi-sub">${k.valv_cumpl} / ${k.valv_prog} válv. · ${k.n_a_tiempo} ok · ${k.n_fuera_fecha} FF</div>
      </div>
      <div class="kpi-card">
        <div class="kpi-label"><span>Indicadores Conteo</span><span>Plts/Jr</span></div>
        <div class="kpi-value" style="font-size:18px;">${k.pl_jornal_fases !== null ? fmt(k.pl_jornal_fases, 0) : "—"} <span style="font-size:12px;color:#64748B;">Fa</span> · ${k.pl_jornal_flores !== null ? fmt(k.pl_jornal_flores, 0) : "—"} <span style="font-size:12px;color:#64748B;">Fl</span></div>
        <div class="kpi-sub">Faltantes: ${k.n_faltante} · No prog: ${k.n_no_prog}</div>
      </div>`;

    if (typeof window.evalMapLibreUpdate === "function") {
      window.evalMapLibreUpdate(data.map_payload);
    }

    // Mostrar el panel lateral contextual según la métrica seleccionada
    const isCumpl = f3.evalMetrica === "cumplimiento";
    const sideCumpl = document.getElementById("eval-side-cumplimiento");
    const sideProg = document.getElementById("eval-side-prog-dia");
    if (sideCumpl) sideCumpl.style.display = isCumpl ? "" : "none";
    if (sideProg) sideProg.style.display = isCumpl ? "none" : "";

    const d = data.diario || [];

    if (isCumpl) {
      // Gráfica: Válvulas Evaluadas vs. Programadas por Día + % Cumplimiento
      const elValv = document.getElementById("plot-eval-valvulas");
      if (elValv) {
        if (d.length === 0) {
          elValv.innerHTML = '<div style="padding:40px;text-align:center;color:#94A3B8;font-size:12px;">Sin registros de Conteo para esta selección</div>';
        } else {
          const cumplDia = d.map((r) => (r.valv_prog > 0 ? Math.min(100, (r.valvulas / r.valv_prog) * 100) : null));
          window.acpPlot(elValv, [
            {
              x: d.map((r) => r.dia), y: d.map((r) => r.valv_prog),
              name: "Programadas", type: "bar",
              marker: { color: "#CBD5E1" },
              text: d.map((r) => r.valv_prog), textposition: "outside", cliponaxis: false
            },
            {
              x: d.map((r) => r.dia), y: d.map((r) => r.valvulas),
              name: "Evaluadas", type: "bar",
              marker: { color: "#10B981" },
              text: d.map((r) => r.valvulas), textposition: "outside", cliponaxis: false
            },
            {
              x: d.map((r) => r.dia), y: cumplDia,
              name: "Cumpl. (%)", yaxis: "y2", type: "scatter", mode: "lines+markers",
              line: { color: "#0F172A", width: 2.2 }, marker: { size: 5, color: "#0F172A" }
            }
          ], {
            barmode: "group",
            xaxis: { title: "" },
            yaxis: { title: "Válvulas", gridcolor: "#F1F5F9" },
            yaxis2: { title: "Cumpl. %", overlaying: "y", side: "right", range: [0, 112], showgrid: false },
            legend: { orientation: "h", y: 1.2, x: 0, font: { size: 10 } },
            margin: { l: 42, r: 42, t: 24, b: 30 },
            paper_bgcolor: "transparent",
            plot_bgcolor: "transparent"
          }, { displayModeBar: false, responsive: true });
        }
      }
      renderEvalResumenTable();
    } else {
      // Gráfica: Correlación Órganos/Planta vs Avance en Conteos (plts/jr)
      const corrPts = data.correlacion || [];
      const elCorr = document.getElementById("plot-eval-correlacion");
      const badgeCorr = document.getElementById("badge-eval-corr");
      const subCorr = document.getElementById("eval-corr-sub");
      if (subCorr) {
        subCorr.textContent = `Por ${data.correlacion_eje || "Módulo"} · X: Órganos/planta vs Y: Avance operativo (plts/jr)`;
      }
      if (badgeCorr) {
        if (data.correlacion_r !== null && data.correlacion_r !== undefined) {
          badgeCorr.textContent = `r = ${fmt(data.correlacion_r, 2)} · R² = ${fmt(data.correlacion_r2, 2)}`;
        } else {
          badgeCorr.textContent = `${corrPts.length} ptos`;
        }
      }
      if (elCorr) {
        if (corrPts.length === 0) {
          elCorr.innerHTML = '<div style="padding:40px;text-align:center;color:#94A3B8;font-size:12px;">Sin datos suficientes para correlación</div>';
        } else {
          const xs = corrPts.map((p) => p.organos_pl);
          const ys = corrPts.map((p) => p.pl_jornal);
          const minX = Math.min(...xs);
          const maxX = Math.max(...xs);
          const minY = Math.min(...ys);
          const maxY = Math.max(...ys);
          const spanX = Math.max(10, maxX - minX);
          const spanY = Math.max(20, maxY - minY);
          const xRange = [Math.max(0, minX - spanX * 0.14), maxX + spanX * 0.16];
          const yRange = [Math.max(0, minY - spanY * 0.14), maxY + spanY * 0.24];

          const tracesC = [];
          if (data.correlacion_slope !== null && data.correlacion_slope !== undefined && xs.length >= 3) {
            tracesC.push({
              x: [minX, maxX],
              y: [data.correlacion_slope * minX + data.correlacion_intercept, data.correlacion_slope * maxX + data.correlacion_intercept],
              type: "scatter",
              mode: "lines",
              name: "Tendencia",
              line: { color: "rgba(220, 38, 38, 0.72)", width: 1.8, dash: "dash" },
              hoverinfo: "skip"
            });
          }
          tracesC.push({
            x: xs,
            y: ys,
            text: corrPts.map((p) => p.label),
            hovertext: corrPts.map((p) =>
              `<b>${p.label}</b><br>Órganos/planta: ${fmt(p.organos_pl, 1)}<br>Plantas/jornal: ${fmt(p.pl_jornal, 1)}<br>Puntos: ${p.puntos_eval} / ${fmt(p.puntos_prog, 0)}${p.avance_pts_pct !== null ? ` (${fmt(p.avance_pts_pct, 1)}%)` : ""}<br>Plantas: ${fmt(p.plantas, 0)} · Jornales: ${p.jornales}`
            ),
            hoverinfo: "text",
            type: "scatter",
            mode: "markers+text",
            textposition: "top center",
            cliponaxis: false,
            textfont: { size: 10, color: "#0F172A" },
            name: data.correlacion_eje || "Módulo",
            marker: { size: 10, color: "#2563EB", opacity: 0.92, line: { color: "#FFFFFF", width: 1.4 } }
          });
          window.acpPlot(elCorr, tracesC, {
            xaxis: { title: "Órganos / Planta", range: xRange, gridcolor: "#F1F5F9", zeroline: false },
            yaxis: { title: "Avance (Plantas / Jornal)", range: yRange, gridcolor: "#F1F5F9", zeroline: false },
            legend: { orientation: "h", y: 1.15, x: 0, font: { size: 10.5 } },
            margin: { l: 52, r: 22, t: 30, b: 42 },
            paper_bgcolor: "transparent",
            plot_bgcolor: "transparent"
          }, { displayModeBar: false, responsive: true });
        }
      }
      // Si se selecciona una vista de resultados (Órganos/Planta o Florales), enfocar la tabla en Órg./pl
      if ((f3.evalMetrica === "Total_Org_Pl" || f3.evalMetrica === "Total_Floral_n") && f3.evalDiarioModo === "operativo") {
        f3.evalDiarioModo = "organos";
        document.querySelectorAll("#seg-eval-diario-modo button").forEach((b) => {
          b.classList.toggle("is-active", b.dataset.val === "organos");
        });
      }
      renderEvalDiarioTable();
    }

    renderEvalPersonalCards();
  }

  function renderEvalPersonalCards() {
    const data = f3.lastEvalData;
    const elOk = document.getElementById("tbl-eval-top-ok");
    const elErr = document.getElementById("tbl-eval-top-err");
    const bOk = document.getElementById("badge-eval-top-ok");
    const bErr = document.getElementById("badge-eval-top-err");
    if (!data) return;

    const okAll = data.top_evaluadores || [];
    const errAll = data.top_errores || [];
    const sinErrCount = okAll.filter((r) => r.total_errores === 0).length;
    if (bOk) bOk.textContent = `${sinErrCount} sin errores / ${okAll.length}`;
    if (bErr) bErr.textContent = `${errAll.length} con incidencias`;

    const escH = (s) =>
      String(s ?? "")
        .replace(/&/g, "&amp;")
        .replace(/</g, "&lt;")
        .replace(/>/g, "&gt;");

    const pillEstado = (est, tasa) => {
      if (est === "Excelente") {
        return `<span style="display:inline-block;padding:2px 7px;border-radius:999px;font-size:10.5px;font-weight:700;background:#ECFDF5;color:#047857;border:1px solid #A7F3D0;">0% · Excelente</span>`;
      }
      if (est === "Aceptable") {
        return `<span style="display:inline-block;padding:2px 7px;border-radius:999px;font-size:10.5px;font-weight:700;background:#EFF6FF;color:#1D4ED8;border:1px solid #BFDBFE;">${fmt(tasa, 1)}%</span>`;
      }
      if (est === "Observar") {
        return `<span style="display:inline-block;padding:2px 7px;border-radius:999px;font-size:10.5px;font-weight:700;background:#FFFBEB;color:#B45309;border:1px solid #FDE68A;">${fmt(tasa, 1)}%</span>`;
      }
      return `<span style="display:inline-block;padding:2px 7px;border-radius:999px;font-size:10.5px;font-weight:700;background:#FEF2F2;color:#B91C1C;border:1px solid #FECACA;">${fmt(tasa, 1)}%</span>`;
    };

    if (elOk) {
      const rows = f3.evalTopOkLimit === "all" ? okAll : okAll.slice(0, 10);
      if (!rows.length) {
        elOk.innerHTML = '<div style="padding:28px;text-align:center;color:#94A3B8;font-size:12px;">Sin evaluadores en esta selección</div>';
      } else {
        elOk.innerHTML = `<table class="rust-table">
          <thead>
            <tr>
              <th style="width:32px;">#</th>
              <th>Evaluador</th>
              <th>Mód.</th>
              <th class="num">Ptos</th>
              <th class="num">Plts/Jr</th>
              <th class="num">Órg/Pl</th>
              <th class="num">Err.</th>
              <th>Calidad</th>
            </tr>
          </thead>
          <tbody>
            ${rows
              .map(
                (r, idx) => `<tr>
                  <td style="font-weight:700;color:${idx < 3 ? "#047857" : "#64748B"};">${idx + 1}</td>
                  <td><div style="font-weight:600;color:#0F172A;">${escH(r.evaluador)}</div><div style="font-size:10.5px;color:#64748B;">${escH(r.dni || "—")} · ${r.jornales} jr</div></td>
                  <td style="font-size:11.5px;color:#475569;">${escH(r.modulos || "—")}</td>
                  <td class="num" style="font-weight:600;">${fmt(r.puntos_eval, 0)}</td>
                  <td class="num" style="font-weight:700;color:#0F172A;">${fmt(r.pl_jornal, 0)}</td>
                  <td class="num">${r.org_pl !== null && r.org_pl !== undefined ? fmt(r.org_pl, 1) : "—"}</td>
                  <td class="num" style="font-weight:700;color:${r.total_errores === 0 ? "#059669" : "#B45309"};">${r.total_errores}</td>
                  <td>${pillEstado(r.estado, r.tasa_error_pct)}</td>
                </tr>`
              )
              .join("")}
          </tbody>
        </table>`;
      }
    }

    if (elErr) {
      const rows = f3.evalTopErrLimit === "all" ? errAll : errAll.slice(0, 10);
      if (!rows.length) {
        elErr.innerHTML = '<div style="padding:28px;text-align:center;color:#059669;font-size:12px;font-weight:600;">✓ Sin errores registrados en esta selección</div>';
      } else {
        elErr.innerHTML = `<table class="rust-table">
          <thead>
            <tr>
              <th style="width:32px;">#</th>
              <th>Evaluador</th>
              <th>Mód.</th>
              <th class="num">Ptos</th>
              <th class="num" title="Errores auditados en Conteo (Digitación, Mala Eval., Plantas, Concurrencia, etc.)">Aud.</th>
              <th class="num" title="Válvulas subidas fuera de fecha/hora">F.Fecha</th>
              <th class="num" title="Válvulas programadas faltantes">Falt.</th>
              <th class="num">Total</th>
              <th>Tasa</th>
            </tr>
          </thead>
          <tbody>
            ${rows
              .map(
                (r, idx) => `<tr>
                  <td style="font-weight:700;color:${idx < 3 ? "#B91C1C" : "#64748B"};">${idx + 1}</td>
                  <td><div style="font-weight:600;color:#0F172A;">${escH(r.evaluador)}</div><div style="font-size:10.5px;color:#64748B;">${escH(r.dni || "—")}</div></td>
                  <td style="font-size:11.5px;color:#475569;">${escH(r.modulos || "—")}</td>
                  <td class="num">${fmt(r.puntos_eval, 0)}</td>
                  <td class="num">${r.err_auditoria || "·"}</td>
                  <td class="num">${r.err_fuera_fecha || "·"}</td>
                  <td class="num">${r.err_faltante || "·"}</td>
                  <td class="num" style="font-weight:800;color:#B91C1C;">${r.total_errores}</td>
                  <td>${pillEstado(r.estado, r.tasa_error_pct)}</td>
                </tr>`
              )
              .join("")}
          </tbody>
        </table>`;
      }
    }
  }

  async function refreshDestrabe() {
    if (!invoke || typeof window.acpGetFilters !== "function") return;
    const data = await invoke("get_destrabe_view", {
      req: {
        filters: window.acpGetFilters(),
        nivel: f3.nivelDestrabe,
        fase_maduracion: f3.faseMaduracion
      }
    });
    renderDestrabe(data);
  }

  async function refreshEvaluaciones() {
    if (!invoke || typeof window.acpGetFilters !== "function") return;
    const data = await invoke("get_evaluaciones_view", {
      req: {
        filters: window.acpGetFilters(),
        tipo_conteo: f3.evalTipo,
        metrica: f3.evalMetrica
      }
    });
    renderEvaluaciones(data);
  }

  window.acpRefreshFase3 = async function (section, activeTab) {
    if (section === "evaluaciones") {
      await refreshEvaluaciones();
    } else if (activeTab === "destrabe") {
      await refreshDestrabe();
    }
  };

  function bindFase3() {
    document.getElementById("sel-nivel-destrabe")?.addEventListener("change", (e) => {
      f3.nivelDestrabe = e.target.value;
      refreshDestrabe();
    });

    document.querySelectorAll("#seg-fase-mad-destrabe button").forEach((btn) => {
      btn.addEventListener("click", () => {
        document.querySelectorAll("#seg-fase-mad-destrabe button").forEach((b) => b.classList.remove("is-active"));
        btn.classList.add("is-active");
        f3.faseMaduracion = btn.dataset.val;
        refreshDestrabe();
      });
    });

    document.querySelectorAll("#seg-eval-tipo button").forEach((btn) => {
      btn.addEventListener("click", () => {
        document.querySelectorAll("#seg-eval-tipo button").forEach((b) => b.classList.remove("is-active"));
        btn.classList.add("is-active");
        f3.evalTipo = btn.dataset.val;
        refreshEvaluaciones();
      });
    });

    document.getElementById("sel-eval-metrica")?.addEventListener("change", (e) => {
      f3.evalMetrica = e.target.value;
      refreshEvaluaciones();
    });

    document.querySelectorAll("#seg-eval-resumen-modo button").forEach((btn) => {
      btn.addEventListener("click", () => {
        document.querySelectorAll("#seg-eval-resumen-modo button").forEach((b) => b.classList.remove("is-active"));
        btn.classList.add("is-active");
        f3.evalResumenModo = btn.dataset.val;
        renderEvalResumenTable();
      });
    });

    document.querySelectorAll("#seg-eval-diario-modo button").forEach((btn) => {
      btn.addEventListener("click", () => {
        document.querySelectorAll("#seg-eval-diario-modo button").forEach((b) => b.classList.remove("is-active"));
        btn.classList.add("is-active");
        f3.evalDiarioModo = btn.dataset.val;
        renderEvalDiarioTable();
      });
    });

    document.querySelectorAll("#seg-eval-top-ok button").forEach((btn) => {
      btn.addEventListener("click", () => {
        document.querySelectorAll("#seg-eval-top-ok button").forEach((b) => b.classList.remove("is-active"));
        btn.classList.add("is-active");
        f3.evalTopOkLimit = btn.dataset.val;
        renderEvalPersonalCards();
      });
    });

    document.querySelectorAll("#seg-eval-top-err button").forEach((btn) => {
      btn.addEventListener("click", () => {
        document.querySelectorAll("#seg-eval-top-err button").forEach((b) => b.classList.remove("is-active"));
        btn.classList.add("is-active");
        f3.evalTopErrLimit = btn.dataset.val;
        renderEvalPersonalCards();
      });
    });

    document.getElementById("btn-export-excel")?.addEventListener("click", async () => {
      if (!invoke || typeof window.acpGetFilters !== "function") return;
      showToast("Generando Excel Ejecutivo desde Rust...", "loading");
      try {
        const dims = typeof window.acpGetGroupBy === "function" ? window.acpGetGroupBy() : ["Programa"];
        const savedPath = await invoke("export_excel_gerencial", {
          filters: window.acpGetFilters(),
          groupBy: dims
        });
        showToast(`Excel guardado en: ${savedPath}`, "success");
      } catch (err) {
        showToast(`Error exportando Excel: ${err}`, "error");
      }
    });
  }

  window.addEventListener("DOMContentLoaded", bindFase3);
})();
