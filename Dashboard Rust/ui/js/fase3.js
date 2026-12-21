(function () {
  "use strict";

  const invoke = window.__TAURI__?.core?.invoke;

  const f3 = {
    nivelDestrabe: "todas",
    faseMaduracion: "VERDE_F1",
    evalTipo: "todos",
    evalMetrica: "cumplimiento"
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

  function renderEvaluaciones(data) {
    const k = data.kpis;
    const cumpCls = k.cumpl_pct !== null && k.cumpl_pct >= 85 ? "kpi-pos" : "kpi-warn";
    document.getElementById("kpi-eval-conteo-strip").innerHTML = `
      <div class="kpi-card">
        <div class="kpi-label"><span>Jornales Evaluación</span><span>S${k.semana}</span></div>
        <div class="kpi-value">${fmt(k.tot_jornales, 0)}</div>
        <div class="kpi-sub">${k.n_dias_act} días activos</div>
      </div>
      <div class="kpi-card">
        <div class="kpi-label"><span>Jornales / Día</span><span>Promedio</span></div>
        <div class="kpi-value">${fmt(k.jorn_dia, 1)}</div>
        <div class="kpi-sub">Evaluadores diarios</div>
      </div>
      <div class="kpi-card">
        <div class="kpi-label"><span>Plantas Evaluadas</span><span>Muestra</span></div>
        <div class="kpi-value">${fmt(k.tot_plantas, 0)}</div>
        <div class="kpi-sub">${k.valv_eval} válvulas eval.</div>
      </div>
      <div class="kpi-card">
        <div class="kpi-label"><span>Plantas / Válvula</span><span>Cobertura</span></div>
        <div class="kpi-value">${fmt(k.pl_valv, 1)}</div>
        <div class="kpi-sub">${k.n_puntos} puntos totales</div>
      </div>
      <div class="kpi-card">
        <div class="kpi-label"><span>Plantas / Jornal</span><span>Rendimiento</span></div>
        <div class="kpi-value">${fmt(k.pl_jornal, 1)}</div>
        <div class="kpi-sub">Productividad campo</div>
      </div>
      <div class="kpi-card">
        <div class="kpi-label"><span>Cumplimiento</span><span>Prog: ${k.valv_prog}</span></div>
        <div class="kpi-value ${cumpCls}">${k.cumpl_pct !== null ? `${fmt(k.cumpl_pct, 1)}%` : "—"}</div>
        <div class="kpi-sub">${k.valv_cumpl} / ${k.valv_prog} válv. prog.</div>
      </div>`;

    if (typeof window.evalMapLibreUpdate === "function") {
      window.evalMapLibreUpdate(data.map_payload);
    }

    const d = data.diario || [];
    const elJ = document.getElementById("plot-eval-jornales");
    if (d.length === 0) {
      elJ.innerHTML = '<div style="padding:40px;text-align:center;color:#94A3B8;font-size:12px;">Sin registros de Conteo para esta selección</div>';
    } else {
      window.acpPlot(elJ, [
        {
          x: d.map((r) => r.dia), y: d.map((r) => r.jornales),
          name: "Jornales", type: "bar",
          marker: { color: d.map((r) => r.color) },
          text: d.map((r) => r.jornales), textposition: "outside", cliponaxis: false
        },
        {
          x: d.map((r) => r.dia), y: d.map((r) => r.frec_acum_pct),
          name: "Frec. Acumulada (%)", yaxis: "y2", type: "scatter", mode: "lines+markers",
          line: { color: "#0F172A", width: 2.2 }, marker: { size: 5, color: "#0F172A" }
        }
      ], {
        xaxis: { title: "" },
        yaxis: { title: "Jornales", gridcolor: "#F1F5F9" },
        yaxis2: { title: "Acum. %", overlaying: "y", side: "right", range: [0, 108], showgrid: false },
        legend: { orientation: "h", y: 1.18, x: 0, font: { size: 10 } },
        margin: { l: 40, r: 40, t: 22, b: 30 },
        paper_bgcolor: "transparent",
        plot_bgcolor: "transparent"
      }, { displayModeBar: false, responsive: true });
    }

    const tblRows = d.map((r) => `
      <tr>
        <td style="font-weight:700;">${r.dia}</td>
        <td class="num">${r.jornales}</td>
        <td class="num">${fmt(r.plantas, 0)}</td>
        <td class="num">${r.valvulas}</td>
        <td class="num">${fmt(r.pl_jornal, 1)}</td>
        <td class="num">${fmt(r.frec_acum_pct, 1)}%</td>
      </tr>`).join("");
    const evalTblEl = document.getElementById("tbl-eval-diario");
    evalTblEl.innerHTML = `
      <table class="rust-table">
        <thead><tr>
          <th>Día</th><th class="num">Jornales</th><th class="num">Plantas</th>
          <th class="num">Válv.</th><th class="num">Pl/Jorn</th><th class="num">Acum %</th>
        </tr></thead>
        <tbody>${tblRows || '<tr><td colspan="6" style="text-align:center;color:#94A3B8;padding:16px;">Sin datos diarios</td></tr>'}</tbody>
      </table>`;
    if (window.acpEnhanceTable) window.acpEnhanceTable(evalTblEl);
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
