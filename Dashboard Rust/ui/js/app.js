(function () {
  "use strict";

  const invoke = window.__TAURI__?.core?.invoke;

  const state = {
    semana: null,
    programas: [],
    modulos: [],
    turnos: [],
    valvulas: [],
    variedades: [],
    capa: "ruta_dia",
    modo_ruta: "real",
    pasada: 1,
    escenario_id: null,
    dia_filtro: null,
    valvulaClick: null,
    activeSection: "dashboard",
    activeTab: "resumen",
    groupBy: ["Programa"],
    groupByDraft: ["Programa"],
    lastResumen: null,
    meta: null,
    kmzBench: null
  };

  function fmtNum(v, dec = 1) {
    if (v === null || v === undefined || !isFinite(Number(v))) return "—";
    let n = Number(v);
    if (Math.abs(n) < 1e-9) n = 0;
    return n.toLocaleString("en-US", {
      minimumFractionDigits: dec,
      maximumFractionDigits: dec
    });
  }

  const splashStart = Date.now();
  function finishSplash() {
    const ov = document.getElementById("acp-splash");
    if (!ov || ov.dataset.done) return;
    ov.dataset.done = "1";
    const sLogo = document.getElementById("acp-splash-logo");
    const sMeta = document.getElementById("acp-splash-meta");
    const hLogo = document.getElementById("acp-header-logo");
    const elapsed = Date.now() - splashStart;
    const waitMs = Math.max(0, 420 - elapsed);

    setTimeout(() => {
      if (sMeta) sMeta.classList.add("is-hidden");
      const reduced = window.matchMedia && window.matchMedia("(prefers-reduced-motion: reduce)").matches;
      if (!reduced && sLogo && hLogo) {
        const sRect = sLogo.getBoundingClientRect();
        const hRect = hLogo.getBoundingClientRect();
        if (sRect.height > 0 && hRect.height > 0) {
          const dx = (hRect.left + hRect.width / 2) - (sRect.left + sRect.width / 2);
          const dy = (hRect.top + hRect.height / 2) - (sRect.top + sRect.height / 2);
          const sc = hRect.height / sRect.height;
          requestAnimationFrame(() => {
            sLogo.style.transform = `translate3d(${dx.toFixed(1)}px, ${dy.toFixed(1)}px, 0) scale(${sc.toFixed(4)})`;
          });
        }
      }
      setTimeout(() => ov.classList.add("is-fading"), 200);
      setTimeout(() => { if (ov.parentNode) ov.parentNode.removeChild(ov); }, 760);
    }, waitMs);
  }
  setTimeout(finishSplash, 4500);

  function showAppToast(msg, type = "success") {
    let t = document.getElementById("acp-live-toast");
    if (t && t.parentNode) t.parentNode.removeChild(t);
    t = document.createElement("div");
    t.id = "acp-live-toast";
    t.className = "rust-live-toast";
    t.style.background = type === "error" ? "#DC2626" : type === "loading" ? "#0F172A" : "#15803D";
    t.textContent = msg;
    document.body.appendChild(t);
    if (type !== "loading") {
      setTimeout(() => {
        if (t && t.parentNode) {
          t.style.opacity = "0";
          t.style.transition = "opacity 0.25s ease";
          setTimeout(() => { if (t.parentNode) t.parentNode.removeChild(t); }, 260);
        }
      }, 3400);
    }
  }
  window.acpShowToast = showAppToast;

  function animateValue(el, toVal, dec = 1, suffix = "") {
    if (!el || toVal === null || toVal === undefined || !isFinite(Number(toVal))) {
      if (el) el.textContent = "—";
      return;
    }
    const reduced = window.matchMedia && window.matchMedia("(prefers-reduced-motion: reduce)").matches;
    const target = Math.abs(Number(toVal)) < 1e-9 ? 0 : Number(toVal);
    if (reduced) {
      el.textContent = `${fmtNum(target, dec)}${suffix}`;
      return;
    }
    const from = Number(el.dataset.numVal);
    const startVal = isFinite(from) ? from : target * 0.72;
    el.dataset.numVal = String(target);
    const dur = 340;
    const t0 = performance.now();
    function step(now) {
      const p = Math.min(1, (now - t0) / dur);
      const ease = 1 - Math.pow(1 - p, 3);
      const cur = startVal + (target - startVal) * ease;
      el.textContent = `${fmtNum(cur, dec)}${suffix}`;
      if (p < 1) requestAnimationFrame(step);
    }
    requestAnimationFrame(step);
  }

  // Motor unificado de micro-animaciones para todos los gráficos Plotly
  window.acpPlot = function (el, traces, layout, config) {
    if (!el || typeof Plotly === "undefined") return;
    const reduced = window.matchMedia && window.matchMedia("(prefers-reduced-motion: reduce)").matches;
    const finalConfig = Object.assign({ displayModeBar: false, responsive: true }, config || {});
    const finalLayout = Object.assign({}, layout || {});
    if (!reduced) {
      finalLayout.transition = { duration: 360, easing: "cubic-in-out" };
    }

    const isBarOnly = Array.isArray(traces) && traces.length > 0 && traces.every((t) => t.type === "bar");
    const alreadyRendered = !!el._fullLayout;

    if (!reduced && !alreadyRendered) {
      el.classList.remove("rust-chart-anim");
      void el.offsetWidth;
      el.classList.add("rust-chart-anim");
    }

    if (!reduced && isBarOnly) {
      // Asegurar rango explícito del eje numérico antes de animar desde 0 (evita eje congelado en [-1, 1])
      const isHoriz = traces.some((t) => t.orientation === "h");
      const vals = [];
      traces.forEach((t) => {
        const arr = isHoriz ? t.x : t.y;
        if (Array.isArray(arr)) {
          arr.forEach((v) => {
            const n = Number(v);
            if (isFinite(n)) vals.push(n);
          });
        }
      });
      if (vals.length > 0) {
        const minV = Math.min(0, ...vals);
        const maxV = Math.max(0, ...vals);
        const lo = minV < 0 ? minV * 1.12 : 0;
        const hi = maxV > 0 ? maxV * 1.15 : 1;
        if (isHoriz) {
          if (!finalLayout.xaxis || !finalLayout.xaxis.range) {
            finalLayout.xaxis = Object.assign({}, finalLayout.xaxis, { range: [lo, hi] });
          }
        } else {
          if (!finalLayout.yaxis || !finalLayout.yaxis.range) {
            finalLayout.yaxis = Object.assign({}, finalLayout.yaxis, { range: [lo, hi] });
          }
        }
      }

      // Animar crecimiento suave de barras desde 0 -> valor final
      const zeroTraces = traces.map((t) => {
        const clone = Object.assign({}, t);
        if (t.orientation === "h" && Array.isArray(t.x)) {
          clone.x = t.x.map(() => 0);
        } else if (Array.isArray(t.y)) {
          clone.y = t.y.map(() => 0);
        }
        return clone;
      });
      Plotly.react(el, zeroTraces, finalLayout, finalConfig).then(() => {
        Plotly.animate(
          el,
          { data: traces },
          {
            transition: { duration: 420, easing: "cubic-in-out" },
            frame: { duration: 420, redraw: false }
          }
        );
      });
      return;
    }

    Plotly.react(el, traces, finalLayout, finalConfig);
  };

  // Mejora interactiva de tablas (búsqueda rápida + ordenamiento al clic, paridad DT)
  window.acpEnhanceTable = function (container) {
    if (!container) return;
    const table = container.querySelector("table.rust-table");
    if (!table) return;
    const tbody = table.querySelector("tbody");
    const ths = Array.from(table.querySelectorAll("thead th"));
    if (!tbody || ths.length === 0) return;

    const rows = Array.from(tbody.querySelectorAll("tr"));
    if (rows.length > 5) {
      const bar = document.createElement("div");
      bar.className = "rust-table-search-bar";
      bar.innerHTML = '<input type="text" class="rust-table-search-input" placeholder="Buscar en tabla..." />';
      container.insertBefore(bar, table);
      const inp = bar.querySelector("input");
      inp.addEventListener("input", () => {
        const q = inp.value.trim().toLowerCase();
        Array.from(tbody.querySelectorAll("tr")).forEach((tr) => {
          tr.style.display = !q || tr.textContent.toLowerCase().includes(q) ? "" : "none";
        });
      });
    }

    const parseCell = (txt) => {
      const clean = txt.replace(/[●,%+x\s]/g, "").replace(/\(.*?\)/g, "").trim();
      const num = Number(clean);
      return clean !== "" && !isNaN(num) ? num : txt.trim().toLowerCase();
    };

    ths.forEach((th, colIdx) => {
      th.classList.add("is-sortable");
      th.dataset.baseLabel = th.textContent.trim();
      th.addEventListener("click", () => {
        const asc = th.dataset.dir !== "asc";
        ths.forEach((h) => {
          h.dataset.dir = "";
          h.textContent = h.dataset.baseLabel;
        });
        th.dataset.dir = asc ? "asc" : "desc";
        th.textContent = `${th.dataset.baseLabel} ${asc ? "▲" : "▼"}`;

        const curRows = Array.from(tbody.querySelectorAll("tr"));
        curRows.sort((a, b) => {
          const va = parseCell(a.children[colIdx]?.textContent || "");
          const vb = parseCell(b.children[colIdx]?.textContent || "");
          if (typeof va === "number" && typeof vb === "number") {
            return asc ? va - vb : vb - va;
          }
          return asc ? String(va).localeCompare(String(vb)) : String(vb).localeCompare(String(va));
        });
        curRows.forEach((r) => tbody.appendChild(r));
      });
    });
  };

  window.addEventListener("scroll", () => {
    const fb = document.getElementById("acp-floating-hb");
    if (fb) fb.classList.toggle("is-visible", window.scrollY > 80);
  }, { passive: true });

  // Multi-select ligero sin dependencias externas
  class MultiSelect {
    constructor(el, placeholder, onChange) {
      this.el = el;
      this.placeholder = placeholder;
      this.onChange = onChange;
      this.items = []; // { value, label }
      this.selected = new Set();
      this.query = "";
      this.renderShell();
    }

    renderShell() {
      this.el.innerHTML = `
        <div class="ms-trigger"></div>
        <div class="ms-menu">
          <input type="text" class="ms-search" placeholder="Buscar..." />
          <div class="ms-list"></div>
        </div>`;
      this.trigger = this.el.querySelector(".ms-trigger");
      this.menu = this.el.querySelector(".ms-menu");
      this.search = this.el.querySelector(".ms-search");
      this.list = this.el.querySelector(".ms-list");

      this.trigger.addEventListener("click", (e) => {
        if (e.target.tagName === "BUTTON") return;
        const wasOpen = this.el.classList.contains("is-open");
        document.querySelectorAll(".ms-wrap.is-open").forEach((w) => w.classList.remove("is-open"));
        if (!wasOpen) {
          this.el.classList.add("is-open");
          this.search.focus();
        }
      });

      this.search.addEventListener("input", () => {
        this.query = this.search.value.trim().toLowerCase();
        this.renderList();
      });
    }

    setOptions(items) {
      this.items = items;
      const valid = new Set(items.map((x) => x.value));
      for (const v of Array.from(this.selected)) {
        if (!valid.has(v)) this.selected.delete(v);
      }
      this.renderTrigger();
      this.renderList();
    }

    clear() {
      this.selected.clear();
      this.query = "";
      this.search.value = "";
      this.renderTrigger();
      this.renderList();
    }

    getValues() {
      return Array.from(this.selected);
    }

    renderTrigger() {
      if (this.selected.size === 0) {
        this.trigger.innerHTML = `<span class="ms-placeholder">${this.placeholder}</span>`;
        return;
      }
      const labelMap = new Map(this.items.map((x) => [x.value, x.label]));
      const arr = Array.from(this.selected);
      const shown = arr.slice(0, 2);
      let html = shown
        .map((v) => `<span class="ms-chip">${labelMap.get(v) || v}<button type="button" data-rm="${v}">×</button></span>`)
        .join("");
      if (arr.length > 2) {
        html += `<span class="ms-chip">+${arr.length - 2}</span>`;
      }
      this.trigger.innerHTML = html;
      this.trigger.querySelectorAll("button[data-rm]").forEach((btn) => {
        btn.addEventListener("click", (e) => {
          e.stopPropagation();
          this.selected.delete(btn.dataset.rm);
          this.renderTrigger();
          this.renderList();
          this.onChange(this.getValues());
        });
      });
    }

    renderList() {
      const q = this.query;
      const filtered = q
        ? this.items.filter((x) => x.label.toLowerCase().includes(q) || x.value.toLowerCase().includes(q))
        : this.items;
      const slice = filtered.slice(0, 120);
      this.list.innerHTML = slice
        .map((x) => {
          const chk = this.selected.has(x.value) ? "checked" : "";
          return `<label class="ms-item"><input type="checkbox" value="${x.value}" ${chk} /><span>${x.label}</span></label>`;
        })
        .join("") || `<div style="padding:8px;font-size:12px;color:#94A3B8;">Sin resultados</div>`;
      this.list.querySelectorAll("input[type=checkbox]").forEach((cb) => {
        cb.addEventListener("change", () => {
          if (cb.checked) this.selected.add(cb.value);
          else this.selected.delete(cb.value);
          this.renderTrigger();
          this.onChange(this.getValues());
        });
      });
    }
  }

  document.addEventListener("click", (e) => {
    if (!e.target.closest(".ms-wrap")) {
      document.querySelectorAll(".ms-wrap.is-open").forEach((w) => w.classList.remove("is-open"));
    }
  });

  let msProgramas, msModulos, msTurnos, msValvulas, msVariedades;

  function currentFilters() {
    return {
      semana: state.semana ? Number(state.semana) : null,
      programas: state.programas,
      modulos: state.modulos,
      turnos: state.turnos,
      valvulas: state.valvulas,
      variedades: state.variedades
    };
  }
  window.acpGetFilters = currentFilters;
  window.acpGetGroupBy = function () {
    return state.groupBy.slice();
  };

  function applyCascadeOptions(opts) {
    msProgramas.setOptions(opts.programas || []);
    msModulos.setOptions((opts.modulos || []).map((m) => ({ value: m, label: `M${m}` })));
    msTurnos.setOptions((opts.turnos || []).map((t) => ({ value: t, label: `T${t}` })));
    msValvulas.setOptions((opts.valvulas || []).map((v) => ({ value: v, label: v })));
    msVariedades.setOptions((opts.variedades || []).map((v) => ({ value: v, label: v })));

    state.programas = msProgramas.getValues();
    state.modulos = msModulos.getValues();
    state.turnos = msTurnos.getValues();
    state.valvulas = msValvulas.getValues();
    state.variedades = msVariedades.getValues();

    const badge = document.getElementById("badge-alcance");
    if (badge) {
      badge.textContent = `${opts.valvulas_activas} / ${opts.total_valvulas} válvulas · ${fmtNum(opts.ha_activas, 1)} ha`;
    }
  }

  function renderKpis(kpis) {
    const el = document.getElementById("kpi-strip-resumen");
    if (!el) return;
    const cumpTxt = kpis.cumplimiento_pct !== null ? `${fmtNum(kpis.cumplimiento_pct, 0)}% cumplido` : "—";
    const ajVal = kpis.kg_ajuste !== null ? `${fmtNum(kpis.kg_ajuste / 1000, 1)} t` : "—";
    const ajSub = kpis.delta_ajuste_pct !== null
      ? `<span class="${kpis.delta_ajuste_pct >= 0 ? "kpi-pos" : "kpi-warn"}">${kpis.delta_ajuste_pct >= 0 ? "+" : ""}${fmtNum(kpis.delta_ajuste_pct, 1)}% vs Proy</span>${kpis.ultimo_escenario_nombre ? ` · ${kpis.ultimo_escenario_nombre}` : ""}`
      : "Sin ajuste en semana";
    const ajHaSub = kpis.ha_ajuste !== null && kpis.ha_ajuste !== undefined
      ? `<div class="kpi-sub" style="margin-top:2px;">${fmtNum(kpis.rend_ajuste_kgha, 0)} kg/ha · ${fmtNum(kpis.ha_ajuste, 1)} ha (${fmtNum(kpis.avance_ajuste_pct, 0)}%)</div>`
      : "";
    const ajTag = `${kpis.n_escenarios} esc.${kpis.dia_desde_escenario ? ` · Desde ${kpis.dia_desde_escenario.slice(0, 3)}` : ""}`;
    const actProy = state.modo_ruta === "proyectada" ? "kpi-card-active" : "";
    const actReal = state.modo_ruta === "real" ? "kpi-card-active" : "";

    el.innerHTML = `
      <div class="kpi-card">
        <div class="kpi-label"><span>Proyección Oficial S${kpis.semana}</span><span>Meta</span></div>
        <div id="kpi-v-proy" class="kpi-value">${fmtNum(kpis.kg_proyeccion / 1000, 1)} t</div>
        <div class="kpi-sub">Avance real: ${cumpTxt}</div>
      </div>
      <div class="kpi-card ${actProy}">
        <div class="kpi-label"><span>Ajuste Proyectado S${kpis.semana}</span><span>${ajTag}</span></div>
        <div id="kpi-v-aj" class="kpi-value">${ajVal}</div>
        ${ajHaSub}
        <div class="kpi-sub">${ajSub}</div>
      </div>
      <div class="kpi-card ${actReal}">
        <div class="kpi-label"><span>Cosecha Real S${kpis.semana}</span><span>SAP × Ruta</span></div>
        <div id="kpi-v-real" class="kpi-value">${fmtNum(kpis.kg_real / 1000, 1)} t</div>
        <div class="kpi-sub">${fmtNum(kpis.rend_kgha, 0)} kg/ha · ${fmtNum(kpis.ha_ruta, 1)} ha (${fmtNum(kpis.avance_pct, 0)}%)</div>
      </div>`;

    animateValue(document.getElementById("kpi-v-proy"), kpis.kg_proyeccion / 1000, 1, " t");
    if (kpis.kg_ajuste !== null) animateValue(document.getElementById("kpi-v-aj"), kpis.kg_ajuste / 1000, 1, " t");
    animateValue(document.getElementById("kpi-v-real"), kpis.kg_real / 1000, 1, " t");
  }

  function renderBarraDias(dias, sem) {
    const el = document.getElementById("barra-dias-mapa");
    if (!el) return;
    if (!dias || dias.length === 0) {
      el.style.display = "none";
      el.innerHTML = "";
      return;
    }
    el.style.display = "flex";
    const isRutaDia = state.capa === "ruta_dia";
    const isProyMode = state.modo_ruta === "proyectada" && isRutaDia;
    const diasJs = ["Domingo", "Lunes", "Martes", "Miércoles", "Jueves", "Viernes", "Sábado"];
    const hoyNom = diasJs[new Date().getDay()];
    const esSemActual = state.meta && state.meta.semana_actual && Number(sem) === Number(state.meta.semana_actual);

    el.innerHTML = dias
      .map((d) => {
        const clickable = isRutaDia && d.kg >= 0;
        const isSel = clickable && state.dia_filtro === d.dia;
        const isHoy = clickable && esSemActual && d.dia === hoyNom;
        const isProyDay = isProyMode && d.es_proyectado;
        const borderStyle = isSel
          ? `2px solid ${d.color}`
          : isProyDay
          ? `1px dashed ${d.color}`
          : `1px solid ${d.color}55`;
        const bgStyle = isSel ? "#F8FAFC" : isProyDay ? "#F8FAFC" : "#FFFFFF";
        const shadowStyle = isSel ? `box-shadow:0 0 0 2px ${d.color}26;` : "";
        const hoyTag = isHoy
          ? `<span style="font-size:9.5px;font-weight:700;padding:1px 5px;border-radius:4px;background:#FEF3C7;color:#92400E;">Actual</span>`
          : "";
        const campoTag = !isProyDay && d.es_campo
          ? `<span style="font-size:9.5px;font-weight:700;padding:1px 4px;border-radius:4px;background:#F3E8FF;color:#7E22CE;" title="Kilos reportados en Ruta de Campo (pendiente SAP)">Campo</span>`
          : "";
        const tagHtml = isProyMode && d.kg >= 0
          ? `<span style="font-size:9.5px;font-weight:700;padding:1px 4px;border-radius:4px;background:${isProyDay ? "#ECFDF5" : "#EFF6FF"};color:${isProyDay ? "#047857" : "#1D4ED8"};">${isProyDay ? "Proy" : "Real"}</span>`
          : "";
        const metricsTxt = d.kg < 0
          ? `${d.n_valvulas} turnos`
          : `${fmtNum(d.kg / 1000, 1)} t · ${fmtNum(d.ha || 0, 1)} ha (${d.n_valvulas})`;
        return `
      <span class="status-pill tabular${clickable ? " dia-pill-btn" : ""}" ${clickable ? `data-dia="${d.dia}" title="Clic para filtrar solo ${d.dia} y comparar Real vs Proyectado"` : ""} style="background:${bgStyle};border:${borderStyle};${shadowStyle}font-size:11.5px;padding:4px 9px;${clickable ? "cursor:pointer;user-select:none;" : ""}">
        <span style="width:9px;height:9px;border-radius:99px;background:${d.color};display:inline-block;"></span>
        <span style="font-weight:${isSel ? "800" : "600"};">${d.dia}</span>
        ${hoyTag}${campoTag}${tagHtml}
        <span style="color:#64748B;">${metricsTxt}</span>
      </span>`;
      })
      .join("") +
      (isRutaDia && state.dia_filtro
        ? `<button type="button" id="btn-clear-dia-filtro" class="btn-ghost-acp" style="font-size:11px;padding:3px 9px;">✕ Toda la semana</button>`
        : "");

    el.querySelectorAll(".dia-pill-btn").forEach((pill) => {
      pill.addEventListener("click", () => {
        const d = pill.dataset.dia;
        state.dia_filtro = state.dia_filtro === d ? null : d;
        refreshResumen();
      });
    });
    const btnClr = document.getElementById("btn-clear-dia-filtro");
    if (btnClr) {
      btnClr.addEventListener("click", () => {
        state.dia_filtro = null;
        refreshResumen();
      });
    }
  }

  function renderDiaComparativo(cmp) {
    const el = document.getElementById("dia-comparativo-strip");
    if (!el) return;
    if (!cmp || state.capa !== "ruta_dia") {
      el.style.display = "none";
      el.innerHTML = "";
      return;
    }
    const rendReal = cmp.real_ha > 0 ? cmp.real_kg / cmp.real_ha : null;
    const rendProy = cmp.proy_ha > 0 ? cmp.proy_kg / cmp.proy_ha : null;
    const srcBadge = cmp.es_campo
      ? `<span style="font-size:10px;font-weight:700;padding:1px 6px;border-radius:4px;background:#F3E8FF;color:#7E22CE;">Campo (en vivo)</span>`
      : `<span style="font-size:10px;font-weight:700;padding:1px 6px;border-radius:4px;background:#DBEAFE;color:#1D4ED8;">SAP</span>`;
    const avHaTxt = cmp.avance_ha_pct !== null ? `${fmtNum(cmp.avance_ha_pct, 0)}% ha` : "—";
    const avKgTxt = cmp.avance_kg_pct !== null ? `${fmtNum(cmp.avance_kg_pct, 0)}% kg` : "—";
    el.style.display = "block";
    el.innerHTML = `
      <div style="display:grid;grid-template-columns:repeat(3,minmax(0,1fr));gap:8px;padding:9px 12px;border-radius:9px;background:#F8FAFC;border:1px solid #E2E8F0;font-size:11.5px;">
        <div>
          <div style="display:flex;align-items:center;gap:6px;margin-bottom:2px;">
            <strong style="color:#0F172A;">Avance Real · ${cmp.dia}</strong>
            ${srcBadge}
          </div>
          <div class="tabular" style="color:#334155;">
            <strong>${fmtNum(cmp.real_kg / 1000, 1)} t</strong> · <strong>${fmtNum(cmp.real_ha, 1)} ha</strong> (${cmp.real_valvulas} válv.) · ${fmtNum(rendReal, 0)} kg/ha
          </div>
        </div>
        <div>
          <div style="margin-bottom:2px;">
            <strong style="color:#047857;">Proyectado · ${cmp.dia}</strong>
            ${cmp.escenario_nombre ? `<span style="color:#64748B;font-size:10.5px;"> · ${cmp.escenario_nombre}</span>` : ""}
          </div>
          <div class="tabular" style="color:#334155;">
            <strong>${fmtNum(cmp.proy_kg / 1000, 1)} t</strong> · <strong>${fmtNum(cmp.proy_ha, 1)} ha</strong> (${cmp.proy_valvulas} válv.) · ${fmtNum(rendProy, 0)} kg/ha
          </div>
        </div>
        <div style="display:flex;flex-direction:column;justify-content:center;align-items:flex-end;">
          <div style="font-size:10.5px;color:#64748B;font-weight:600;margin-bottom:2px;">CUMPLIMIENTO DEL DÍA</div>
          <div class="tabular" style="display:flex;gap:8px;align-items:center;">
            <span style="padding:2px 8px;border-radius:6px;background:#EFF6FF;color:#1D4ED8;font-weight:700;">${avHaTxt}</span>
            <span style="padding:2px 8px;border-radius:6px;background:#ECFDF5;color:#047857;font-weight:700;">${avKgTxt}</span>
          </div>
        </div>
      </div>`;
  }

  function syncEscenarioSelector(escenarios, activeId) {
    const sel = document.getElementById("sel-escenario-proy");
    if (!sel) return;
    const show = state.modo_ruta === "proyectada" && escenarios && escenarios.length > 0;
    sel.style.display = show ? "inline-block" : "none";
    if (!escenarios || escenarios.length === 0) {
      sel.innerHTML = "";
      return;
    }
    sel.innerHTML = escenarios
      .map((e, idx) => {
        const pref = idx === 0 ? "★ " : "";
        const desdeTxt = e.dia_desde ? ` · ${e.dia_desde.slice(0, 3)}+` : "";
        return `<option value="${e.escenario_id}">${pref}${e.escenario_nombre}${desdeTxt} (${e.fecha})</option>`;
      })
      .join("");
    if (activeId && escenarios.some((e) => e.escenario_id === activeId)) {
      sel.value = activeId;
    } else {
      sel.value = escenarios[0].escenario_id;
    }
  }

  function renderEscenariosPanel(escenarios, sem, activeId) {
    document.getElementById("titulo-panel-derecho").textContent = `Escenarios de Ajuste · S${sem}`;
    document.getElementById("subtitulo-panel-derecho").textContent =
      "Clic en un escenario para proyectar su ruta · Clic en una válvula para detalle";
    document.getElementById("btn-volver-global").style.display = "none";

    const box = document.getElementById("panel-inspeccion-valvula");
    if (!escenarios || escenarios.length === 0) {
      box.innerHTML = `<div style="padding:14px;border-radius:9px;background:#F8FAFC;border:1px solid #E2E8F0;font-size:12px;color:#64748B;">
        Sin escenarios de ajuste guardados en Semana ${sem}. Haz clic en cualquier válvula del mapa para inspeccionarla.
      </div>`;
      return;
    }
    const selId = activeId || escenarios[0].escenario_id;
    box.innerHTML = `<div style="max-height:230px;overflow-y:auto;padding-right:2px;">` +
      escenarios
        .map((e, idx) => {
          const isAct = e.escenario_id === selId;
          const dr = e.delta_vs_real_pct;
          const dp = e.delta_vs_proy_pct;
          const dpHtml = dr !== null && dr !== undefined
            ? `<span class="tabular ${dr >= 0 ? "kpi-pos" : "kpi-warn"}" style="font-size:12px;">${dr >= 0 ? "+" : ""}${fmtNum(dr, 1)}% vs Real</span>`
            : dp !== null
            ? `<span class="tabular ${dp >= 0 ? "kpi-pos" : "kpi-warn"}" style="font-size:12px;">${dp >= 0 ? "+" : ""}${fmtNum(dp, 1)}% vs Proy</span>`
            : `<span class="tabular" style="font-size:12px;">—</span>`;
          const desdeBadge = e.dia_desde
            ? `<span style="font-size:10px;padding:1px 5px;border-radius:4px;background:#EFF6FF;color:#1D4ED8;font-weight:600;">Desde ${e.dia_desde.slice(0, 3)}</span>`
            : "";
          const actBadge = isAct
            ? `<span style="font-size:10px;padding:1px 5px;border-radius:4px;background:#DCFCE7;color:#166534;font-weight:700;">${idx === 0 ? "Último · Activo" : "Activo"}</span>`
            : (idx === 0 ? `<span style="font-size:10px;padding:1px 5px;border-radius:4px;background:#F1F5F9;color:#475569;font-weight:600;">Último</span>` : "");
          const cardStyle = isAct
            ? "padding:9px 11px;border-radius:9px;background:#F0FDF4;border:1.5px solid #10B981;margin-bottom:7px;cursor:pointer;"
            : "padding:9px 11px;border-radius:9px;background:#F8FAFC;border:1px solid #E2E8F0;margin-bottom:7px;cursor:pointer;";
          return `
            <div class="esc-card-item" data-esc-id="${e.escenario_id}" style="${cardStyle}">
              <div style="display:flex;justify-content:space-between;align-items:center;gap:6px;">
                <div style="display:flex;align-items:center;gap:5px;flex-wrap:wrap;">
                  <strong style="font-size:12px;">${e.escenario_nombre}</strong>
                  ${desdeBadge}
                  ${actBadge}
                </div>
                ${dpHtml}
              </div>
              <div class="tabular" style="font-size:11px;color:#64748B;margin-top:3px;display:flex;justify-content:space-between;">
                <span>Total Est: ${fmtNum(e.total_ajustado_kg / 1000, 1)} t · Pend: ${fmtNum(e.kg_pendiente / 1000, 1)} t</span>
                <span>${e.fecha}</span>
              </div>
            </div>`;
        })
        .join("") +
      `</div>`;

    box.querySelectorAll(".esc-card-item").forEach((card) => {
      card.addEventListener("click", () => {
        state.escenario_id = card.dataset.escId;
        if (state.modo_ruta !== "proyectada") {
          state.modo_ruta = "proyectada";
          document.querySelectorAll("#seg-modo-ruta button").forEach((b) => {
            b.classList.toggle("is-active", b.dataset.val === "proyectada");
          });
        }
        refreshResumen();
      });
    });
  }

  function renderValvulaDetail(v) {
    document.getElementById("titulo-panel-derecho").textContent = `Válvula ${v.id}`;
    document.getElementById("subtitulo-panel-derecho").textContent = `${v.variedad} · ${v.breeder} · ${fmtNum(v.area_ha, 2)} ha`;
    document.getElementById("btn-volver-global").style.display = "inline-flex";

    const box = document.getElementById("panel-inspeccion-valvula");
    const ajustesHtml = !v.ajustes || v.ajustes.length === 0
      ? `<div style="padding:9px;border-radius:8px;background:#F8FAFC;border:1px solid #E2E8F0;font-size:11.5px;color:#64748B;">Sin ajuste asignado a ${v.id} en esta semana.</div>`
      : v.ajustes
          .map((a) => {
            const dp = a.diff_pct;
            const dpTxt = dp !== null
              ? `<span class="tabular ${dp >= 0 ? "kpi-pos" : "kpi-warn"}" style="font-size:11.5px;">${dp >= 0 ? "+" : ""}${fmtNum(dp, 1)}%</span>`
              : `<span>—</span>`;
            return `
              <div style="padding:8px 10px;border-radius:8px;background:#F8FAFC;border:1px solid #E2E8F0;margin-bottom:6px;">
                <div style="display:flex;justify-content:space-between;align-items:center;">
                  <strong style="font-size:11.5px;">${a.escenario_nombre}</strong>
                  ${dpTxt}
                </div>
                <div class="tabular" style="font-size:11px;color:#64748B;margin-top:2px;display:flex;justify-content:space-between;">
                  <span>Est: ${fmtNum(a.total_est, 0)} kg (Pend: ${fmtNum(a.kg_pend, 0)} kg)</span>
                  <span>${a.fecha}</span>
                </div>
              </div>`;
          })
          .join("");

    box.innerHTML = `
      <div style="display:grid;grid-template-columns:repeat(3,1fr);gap:6px;margin-bottom:10px;">
        <div style="padding:7px 8px;border-radius:8px;background:#EFF6FF;border:1px solid #BFDBFE;">
          <div style="font-size:10px;color:#1E40AF;font-weight:600;">PROY. VÁLV.</div>
          <div class="tabular" style="font-size:13.5px;font-weight:700;">${fmtNum(v.kg_proy, 0)} kg</div>
        </div>
        <div style="padding:7px 8px;border-radius:8px;background:#ECFDF5;border:1px solid #A7F3D0;">
          <div style="font-size:10px;color:#065F46;font-weight:600;">REAL SAP</div>
          <div class="tabular" style="font-size:13.5px;font-weight:700;">${fmtNum(v.kg_real, 0)} kg</div>
        </div>
        <div style="padding:7px 8px;border-radius:8px;background:#F8FAFC;border:1px solid #E2E8F0;">
          <div style="font-size:10px;color:#64748B;font-weight:600;">FLOR / AVANCE</div>
          <div class="tabular" style="font-size:13px;font-weight:700;">${fmtNum(v.flor_pl, 0)} · ${fmtNum(v.avance_pct, 0)}%</div>
        </div>
      </div>
      <div style="max-height:165px;overflow-y:auto;padding-right:2px;">${ajustesHtml}</div>`;
  }

  function renderMiniCurva(points) {
    const el = document.getElementById("plot-mini-curva");
    if (!el || typeof Plotly === "undefined") return;
    if (!points || points.length === 0) {
      el.innerHTML = `<div style="padding:40px;text-align:center;color:#94A3B8;font-size:12px;">Sin datos para graficar</div>`;
      return;
    }
    const x = points.map((p) => p.label);
    const traces = [
      {
        x,
        y: points.map((p) => p.proy_t),
        name: "Proyección",
        type: "scatter",
        mode: "lines+markers",
        line: { color: "#2563EB", width: 2, dash: "dot" },
        marker: { size: 4 }
      },
      {
        x,
        y: points.map((p) => p.real_t),
        name: "Real",
        type: "scatter",
        mode: "lines+markers",
        line: { color: "#0F172A", width: 2.4 },
        marker: { size: 5 }
      },
      {
        x,
        y: points.map((p) => p.aj_t),
        name: "Ajuste",
        type: "scatter",
        mode: "markers",
        marker: { color: "#059669", size: 7, symbol: "diamond" }
      }
    ];
    window.acpPlot(
      el,
      traces,
      {
        xaxis: { title: "", gridcolor: "#F1F5F9" },
        yaxis: { title: "t", gridcolor: "#F1F5F9" },
        legend: { orientation: "h", y: 1.18, x: 0, font: { size: 10.5 } },
        hovermode: "x unified",
        margin: { l: 40, r: 10, t: 24, b: 26 },
        paper_bgcolor: "transparent",
        plot_bgcolor: "transparent"
      }
    );
  }

  async function refreshResumen() {
    if (!invoke) return;
    const res = await invoke("get_resumen_view", {
      req: {
        filters: currentFilters(),
        capa: state.capa,
        modo_ruta: state.modo_ruta,
        pasada: Number(state.pasada),
        group_by: state.groupBy,
        escenario_id: state.escenario_id,
        dia_filtro: state.capa === "ruta_dia" ? state.dia_filtro : null
      }
    });
    state.lastResumen = res;
    syncEscenarioSelector(res.escenarios, res.kpis.escenario_activo_id);
    renderKpis(res.kpis);
    renderBarraDias(res.barra_dias, res.kpis.semana);
    renderDiaComparativo(res.dia_comparativo);
    renderMiniCurva(res.mini_curva);

    if (typeof window.acpMapLibreUpdate === "function") {
      window.acpMapLibreUpdate(res.map_payload);
    }

    const bench = document.getElementById("acp-rust-bench");
    if (bench && state.kmzBench) {
      bench.innerHTML = `<strong>Motor Rust + WebGL MapLibre (62.2°):</strong> ${state.kmzBench.valvulas_productivas || "—"} válvulas homologadas · Cálculo Rust: <strong>${res.compute_ms} ms</strong>`;
    }

    if (state.valvulaClick) {
      await loadValvulaDetail(state.valvulaClick);
    } else {
      renderEscenariosPanel(res.escenarios, res.kpis.semana, res.kpis.escenario_activo_id);
    }
  }

  async function refreshActiveTab() {
    if (state.activeSection === "evaluaciones") {
      if (typeof window.acpRefreshFase3 === "function") {
        await window.acpRefreshFase3("evaluaciones", state.activeTab);
      }
      return;
    }
    if (state.activeTab === "resumen") {
      await refreshResumen();
    } else if (state.activeTab === "fenologia" || state.activeTab === "comparativo") {
      if (typeof window.acpRefreshFase2 === "function") {
        await window.acpRefreshFase2(state.activeTab);
      }
    } else if (state.activeTab === "destrabe") {
      if (typeof window.acpRefreshFase3 === "function") {
        await window.acpRefreshFase3("dashboard", "destrabe");
      }
    }
  }

  async function onFilterChange() {
    if (!invoke) return;
    const opts = await invoke("get_cascade_options", { filters: currentFilters() });
    applyCascadeOptions(opts);
    await refreshActiveTab();
  }

  async function loadValvulaDetail(codigo) {
    if (!invoke) return;
    try {
      const det = await invoke("get_valvula_detail", {
        filters: currentFilters(),
        codigoNorm: codigo
      });
      state.valvulaClick = codigo;
      renderValvulaDetail(det);
    } catch (e) {
      console.error(e);
    }
  }

  window.acpOnValveClick = function (codigo) {
    loadValvulaDetail(codigo);
  };

  window.acpOnSectionChange = function (sec) {
    state.activeSection = sec;
    document.getElementById("sec-dashboard").style.display = sec === "dashboard" ? "block" : "none";
    document.getElementById("sec-evaluaciones").style.display = sec === "evaluaciones" ? "block" : "none";
    refreshActiveTab();
  };

  function bindUiControls() {
    msProgramas = new MultiSelect(document.getElementById("ms-programas"), "Todos los comerciales", (vals) => {
      state.programas = vals;
      onFilterChange();
    });
    msModulos = new MultiSelect(document.getElementById("ms-modulos"), "Todos (1..14.2)", (vals) => {
      state.modulos = vals;
      onFilterChange();
    });
    msTurnos = new MultiSelect(document.getElementById("ms-turnos"), "Todos los turnos", (vals) => {
      state.turnos = vals;
      onFilterChange();
    });
    msValvulas = new MultiSelect(document.getElementById("ms-valvulas"), "Todas las válvulas", (vals) => {
      state.valvulas = vals;
      onFilterChange();
    });
    msVariedades = new MultiSelect(document.getElementById("ms-variedades"), "Todas las variedades", (vals) => {
      state.variedades = vals;
      onFilterChange();
    });

    document.getElementById("f-semana").addEventListener("change", (e) => {
      state.semana = Number(e.target.value);
      state.escenario_id = null;
      state.dia_filtro = null;
      refreshActiveTab();
    });

    document.getElementById("btn-limpiar-filtros").addEventListener("click", () => {
      msProgramas.clear();
      msModulos.clear();
      msTurnos.clear();
      msValvulas.clear();
      msVariedades.clear();
      state.programas = [];
      state.modulos = [];
      state.turnos = [];
      state.valvulas = [];
      state.variedades = [];
      state.valvulaClick = null;
      onFilterChange();
    });

    document.querySelectorAll("#seg-modo-ruta button").forEach((btn) => {
      btn.addEventListener("click", () => {
        document.querySelectorAll("#seg-modo-ruta button").forEach((b) => b.classList.remove("is-active"));
        btn.classList.add("is-active");
        state.modo_ruta = btn.dataset.val;
        refreshResumen();
      });
    });

    document.querySelectorAll("#seg-pasada button").forEach((btn) => {
      btn.addEventListener("click", () => {
        document.querySelectorAll("#seg-pasada button").forEach((b) => b.classList.remove("is-active"));
        btn.classList.add("is-active");
        state.pasada = Number(btn.dataset.val);
        refreshResumen();
      });
    });

    document.getElementById("sel-escenario-proy").addEventListener("change", (e) => {
      state.escenario_id = e.target.value || null;
      refreshResumen();
    });

    document.getElementById("sel-mapa-capa").addEventListener("change", (e) => {
      state.capa = e.target.value;
      refreshResumen();
    });

    document.getElementById("btn-volver-global").addEventListener("click", () => {
      state.valvulaClick = null;
      if (state.lastResumen) {
        renderEscenariosPanel(
          state.lastResumen.escenarios,
          state.lastResumen.kpis.semana,
          state.lastResumen.kpis.escenario_activo_id
        );
      }
    });

    document.querySelectorAll(".rust-tab-btn").forEach((btn) => {
      btn.addEventListener("click", () => {
        document.querySelectorAll(".rust-tab-btn").forEach((b) => b.classList.remove("is-active"));
        document.querySelectorAll(".rust-tab-panel").forEach((p) => p.classList.remove("is-active"));
        btn.classList.add("is-active");
        state.activeTab = btn.dataset.tab;
        const target = document.getElementById(`tab-${state.activeTab}`);
        if (target) target.classList.add("is-active");
        refreshActiveTab();
      });
    });

    async function syncRutasSheets(silent = false) {
      if (!invoke) return;
      const btn = document.getElementById("btn-sync-sheets");
      if (btn && !silent) btn.innerHTML = '<span class="is-spinning">↻</span> Sheets';
      if (!silent) showAppToast("Sincronizando Ruta de Cosecha desde Google Sheets...", "loading");
      try {
        const res = await invoke("sync_rutas_sheets", { semana: state.semana });
        if (res && res.n_valvulas > 0) {
          await refreshActiveTab();
        }
        if (!silent) {
          showAppToast(`✓ ${res?.message || "Ruta sincronizada desde Sheets"}`, "success");
        } else if (res && res.n_valvulas > 0) {
          const pill = document.getElementById("acp-status-pill");
          if (pill && !pill.textContent.includes("Sheets")) {
            pill.textContent += ` · Sheets S${res.semana} OK`;
          }
        }
      } catch (e) {
        if (!silent) showAppToast("Error sincronizando Sheets: " + e, "error");
      } finally {
        if (btn && !silent) btn.textContent = "🗺 Sheets";
      }
    }

    document.getElementById("btn-sync-sheets")?.addEventListener("click", () => {
      syncRutasSheets(false);
    });

    document.getElementById("btn-reload-data").addEventListener("click", async () => {
      if (!invoke) return;
      const btn = document.getElementById("btn-reload-data");
      btn.innerHTML = '<span class="is-spinning">↻</span> Actualizando';
      try {
        await invoke("reload_data", { forceCloud: false });
        await boot(false);
        await syncRutasSheets(true);
        showAppToast("✓ Data Maestra, escenarios (R/Rust) y Ruta Sheets actualizados", "success");
      } catch (e) {
        showAppToast("Error recargando datos: " + e, "error");
      } finally {
        btn.textContent = "↻ Actualizar";
      }
    });

    // Auto-detección en vivo cuando se guarda un escenario en R/Rust o corre Data Maestra
    let lastLiveCheck = 0;
    async function checkLiveUpdates() {
      if (!invoke) return;
      const now = Date.now();
      if (now - lastLiveCheck < 8000) return;
      lastLiveCheck = now;
      try {
        const res = await invoke("check_live_updates");
        if (res && res.updated) {
          if (res.bundle_reloaded) {
            await boot(true);
          } else {
            await refreshActiveTab();
          }
          if (res.message) showAppToast(`✓ ${res.message}`, "success");
        }
      } catch (_) {}
    }
    window.addEventListener("focus", () => { checkLiveUpdates(); });
    setInterval(() => {
      if (document.visibilityState === "visible") checkLiveUpdates();
    }, 30000);

    window._acpSyncRutasSheets = syncRutasSheets;

    document.getElementById("btn-export-png")?.addEventListener("click", async () => {
      if (!invoke || typeof html2canvas === "undefined") return;
      const targetEl = state.activeSection === "evaluaciones"
        ? document.getElementById("sec-evaluaciones")
        : document.getElementById(`tab-${state.activeTab}`);
      if (!targetEl) return;
      showAppToast("Capturando resumen como imagen PNG...", "loading");
      try {
        const canvas = await html2canvas(targetEl, {
          scale: 2,
          useCORS: true,
          backgroundColor: "#F8FAFC",
          logging: false
        });
        const dataUrl = canvas.toDataURL("image/png");
        const prefix = `ACP_${state.activeSection === "evaluaciones" ? "Conteo" : state.activeTab}_S${state.semana || ""}`;
        const savedPath = await invoke("save_png_downloads", { prefix, base64Png: dataUrl });
        showAppToast(`✓ PNG guardado en: ${savedPath}`, "success");
      } catch (err) {
        showAppToast("Error generando PNG: " + err, "error");
      }
    });

    document.getElementById("btn-sync-drive")?.addEventListener("click", async () => {
      if (!invoke) return;
      const btn = document.getElementById("btn-sync-drive");
      btn.innerHTML = '<span class="is-spinning">↻</span> Drive';
      showAppToast("Descargando última versión desde Google Drive...", "loading");
      try {
        const st = await invoke("reload_data", { forceCloud: true });
        await boot();
        if (st && st.error) {
          document.getElementById("acp-status-pill").textContent = "Modo offline (caché local)";
          showAppToast("Sin señal · usando caché offline local", "error");
        } else {
          showAppToast("✓ Datos sincronizados desde Google Drive", "success");
        }
      } catch (e) {
        showAppToast("Error sincronizando Drive: " + e, "error");
      } finally {
        btn.textContent = "☁ Drive";
      }
    });

    document.getElementById("btn-toggle-filters-mobile")?.addEventListener("click", () => {
      const dock = document.getElementById("filter-dock");
      if (!dock) return;
      dock.classList.toggle("is-collapsed");
      const btn = document.getElementById("btn-toggle-filters-mobile");
      if (btn) btn.textContent = dock.classList.contains("is-collapsed") ? "Filtros ▸" : "Filtros ▾";
    });

    // Modal Global: Agrupar por Dimensiones
    const DIMS_CAT = [
      { id: "Programa", label: "Programa Comercial", desc: "Detalle comercial Orgánico vs Convencional (OZ Blue, North Bay, Hortifrut, ACP, Planasa)" },
      { id: "Breeder", label: "Breeder / Obtentor", desc: "Agrupación por obtentor (North Bay, Hortifrut, OZ Blue, Planasa, ACP, Test Block)" },
      { id: "Modulo", label: "Módulo (Desagregado)", desc: "Módulos 1..14.2 incluyendo 9.1, 9.2, 11.1, 11.2, 13.1–14.2" },
      { id: "Turno", label: "Turno", desc: "Turno de riego específico" },
      { id: "Variedad", label: "Variedad", desc: "Variedad de arándano" },
      { id: "Valvula", label: "Válvula", desc: "Nivel máximo de desglose por válvula individual (desagrupa el mapa)" }
    ];
    const modal = document.getElementById("modal-agrupar-backdrop");
    const swBox = document.getElementById("modal-agrupar-switches");

    function renderGroupSwitches() {
      swBox.innerHTML = DIMS_CAT.map((d) => {
        const on = state.groupByDraft.includes(d.id);
        return `
          <div class="ek-dim-row ${on ? "is-on" : ""}" data-dim-id="${d.id}">
            <div>
              <div class="ek-dim-title">${d.label}</div>
              <div class="ek-dim-desc">${d.desc}</div>
            </div>
            <div class="ek-switch-track"><div class="ek-switch-thumb"></div></div>
          </div>`;
      }).join("");
      swBox.querySelectorAll(".ek-dim-row").forEach((row) => {
        row.addEventListener("click", () => {
          const id = row.dataset.dimId;
          if (state.groupByDraft.includes(id)) {
            if (state.groupByDraft.length <= 1) return;
            state.groupByDraft = state.groupByDraft.filter((x) => x !== id);
          } else {
            state.groupByDraft = DIMS_CAT.map((x) => x.id).filter(
              (x) => state.groupByDraft.includes(x) || x === id
            );
          }
          renderGroupSwitches();
        });
      });
    }

    function updateGroupBadge() {
      const b = document.getElementById("badge-agrupar-count");
      if (b) b.textContent = `${state.groupBy.length}/6`;
      // Sincronizar también la barra rápida en Tab 3 si existe
      document.querySelectorAll("#esc-groupby-bar button").forEach((btn) => {
        btn.classList.toggle("is-active", state.groupBy.includes(btn.dataset.dim));
      });
    }

    const closeModal = () => modal.classList.remove("is-open");
    document.getElementById("btn-abrir-modal-agrupar")?.addEventListener("click", () => {
      state.groupByDraft = state.groupBy.slice();
      renderGroupSwitches();
      modal.classList.add("is-open");
    });
    document.getElementById("btn-cerrar-modal-agrupar")?.addEventListener("click", closeModal);
    document.getElementById("btn-cancelar-agrupar")?.addEventListener("click", closeModal);
    modal?.addEventListener("click", (e) => { if (e.target === modal) closeModal(); });

    document.querySelectorAll("#agrupar-atajos button").forEach((btn) => {
      btn.addEventListener("click", () => {
        state.groupByDraft = btn.dataset.preset.split(",");
        renderGroupSwitches();
      });
    });

    document.getElementById("btn-aplicar-agrupar")?.addEventListener("click", () => {
      if (state.groupByDraft.length === 0) return;
      state.groupBy = state.groupByDraft.slice();
      updateGroupBadge();
      closeModal();
      refreshActiveTab();
    });

    window.acpSetGroupBy = function (dims) {
      if (!dims || dims.length === 0) return;
      state.groupBy = dims.slice();
      updateGroupBadge();
      refreshActiveTab();
    };
    updateGroupBadge();
  }

  async function boot(autoSyncSheets = true) {
    if (!invoke) {
      document.getElementById("acp-status-pill").textContent = "Modo HTML (abrir con iniciar_dashboard_rust.bat)";
      finishSplash();
      return;
    }
    try {
      const bootData = await invoke("get_bootstrap");
      state.meta = bootData.meta;
      state.kmzBench = bootData.kmz_benchmark;
      state.semana = bootData.meta.semana_actual;

      const selSem = document.getElementById("f-semana");
      selSem.innerHTML = (bootData.meta.semanas_2026 || [])
        .map((s) => {
          const lbl = s === bootData.meta.semana_actual ? `Semana ${s} (Actual)` : `Semana ${s}`;
          const sel = s === bootData.meta.semana_actual ? "selected" : "";
          return `<option value="${s}" ${sel}>${lbl}</option>`;
        })
        .join("");

      document.getElementById("acp-status-pill").textContent =
        `KMZ: ${bootData.options.total_valvulas} válv. · Rust ${bootData.load_ms} ms`;
      const dmTxt = bootData.meta.fecha_actualizacion
        ? `Data Maestra: ${bootData.meta.fecha_actualizacion}`
        : "Data Maestra: —";
      const cronTxt = bootData.meta.cron_ultima_corrida
        ? ` · Cron: ${bootData.meta.cron_ultima_corrida} (${bootData.meta.cron_estado || "OK"})`
        : " · Cron: 07:30–17:30 c/30m";
      document.getElementById("acp-header-sub").textContent =
        `Agrícola Cerro Prieto · Campaña 2026 · ${dmTxt}${cronTxt}`;

      applyCascadeOptions(bootData.options);
      await refreshResumen();
      finishSplash();
      if (autoSyncSheets && typeof window._acpSyncRutasSheets === "function") {
        window._acpSyncRutasSheets(true);
      }

      // Mostrar versión instalada y verificar silenciosamente si hay nueva versión en GitHub Releases
      try {
        const ver = await invoke("get_app_version");
        state.appVersion = ver;
        const verEl = document.getElementById("acp-app-version");
        if (verEl && ver) verEl.textContent = `v${ver}`;
      } catch (_) {}
      checkAppUpdateSilent(false);
      if (!window.__acpDashUpdateTimerStarted) {
        window.__acpDashUpdateTimerStarted = true;
        setInterval(() => checkAppUpdateSilent(false), 30 * 60 * 1000);
        window.addEventListener("focus", () => {
          const now = Date.now();
          if (now - (window.__acpDashLastUpdateCheckMs || 0) >= 10 * 60 * 1000) {
            checkAppUpdateSilent(false);
          }
        });
      }
    } catch (err) {
      document.getElementById("acp-status-pill").textContent = `Error: ${err}`;
      finishSplash();
    }
  }

  function closeAppUpdateModal() {
    document.getElementById("modal-app-update")?.classList.remove("is-open");
  }

  function openAppUpdateModal(info) {
    const titleEl = document.getElementById("upd-modal-title");
    const subEl = document.getElementById("upd-modal-sub");
    const notesEl = document.getElementById("upd-modal-notes");
    const btnGo = document.getElementById("btn-confirm-app-update");
    const loader = document.getElementById("upd-modal-loader");
    if (titleEl) titleEl.textContent = `Nueva versión v${info.latest_version} disponible`;
    if (subEl) subEl.textContent = `Versión instalada: v${info.current_version} → Nueva: v${info.latest_version}`;
    if (notesEl) {
      notesEl.textContent =
        (info.release_notes || "").trim() || "Mejoras y correcciones de estabilidad en ACP Dashboard Rust.";
    }
    if (loader) loader.style.display = "none";
    if (btnGo) {
      btnGo.disabled = false;
      btnGo.textContent = "Actualizar ahora";
      btnGo.onclick = async () => {
        btnGo.disabled = true;
        btnGo.textContent = "Descargando...";
        if (loader) loader.style.display = "flex";
        try {
          await invoke("download_and_apply_update", { downloadUrl: info.download_url });
        } catch (err) {
          if (loader) loader.style.display = "none";
          btnGo.disabled = false;
          btnGo.textContent = "Actualizar ahora";
          showAppToast("Error actualizando: " + err, "error");
        }
      };
    }
    document.getElementById("modal-app-update")?.classList.add("is-open");
  }

  async function checkAppUpdateSilent(manual = false) {
    if (!invoke) return { ok: false, error: "Motor Rust no disponible" };
    window.__acpDashLastUpdateCheckMs = Date.now();
    try {
      const info = await invoke("check_github_update", { repo: null });
      if (!info || !info.has_update || !info.download_url) {
        return { ok: true, hasUpdate: false, currentVersion: info?.current_version || state.appVersion || "" };
      }
      const btn = document.getElementById("btn-app-update");
      if (btn) {
        btn.style.display = "";
        btn.textContent = `Actualizar a v${info.latest_version}`;
        btn.onclick = () => openAppUpdateModal(info);
      }
      if (manual) {
        openAppUpdateModal(info);
      } else if (window.__acpDashNotifiedVersion !== info.latest_version) {
        window.__acpDashNotifiedVersion = info.latest_version;
        showAppToast(`Nueva versión v${info.latest_version} disponible — haz clic en "Actualizar a v${info.latest_version}" arriba.`, "success");
      }
      return { ok: true, hasUpdate: true, info };
    } catch (err) {
      if (manual) {
        return { ok: false, error: String(err) };
      }
      // Sin conexión o sin release todavía: ignorar silenciosamente
      return { ok: false };
    }
  }
  window.checkAppUpdate = checkAppUpdateSilent;

  function bindAppUpdateControls() {
    const modal = document.getElementById("modal-app-update");
    document.getElementById("btn-cerrar-modal-update")?.addEventListener("click", closeAppUpdateModal);
    document.getElementById("btn-cancelar-app-update")?.addEventListener("click", closeAppUpdateModal);
    modal?.addEventListener("click", (e) => { if (e.target === modal) closeAppUpdateModal(); });

    const btnCheck = document.getElementById("btn-sb-check-update");
    const lblStatus = document.getElementById("sb-update-status");
    btnCheck?.addEventListener("click", async () => {
      btnCheck.disabled = true;
      btnCheck.textContent = "Buscando...";
      if (lblStatus) {
        lblStatus.style.color = "#64748B";
        lblStatus.textContent = "Consultando GitHub Releases...";
      }
      const res = await checkAppUpdateSilent(true);
      btnCheck.disabled = false;
      btnCheck.textContent = "Buscar actualizaciones";
      if (!lblStatus) return;
      if (!res.ok) {
        lblStatus.style.color = "#DC2626";
        lblStatus.textContent = `No se pudo verificar: ${res.error || "sin conexión"}`;
      } else if (res.hasUpdate) {
        lblStatus.style.color = "#15803D";
        lblStatus.textContent = `Nueva versión v${res.info.latest_version} disponible.`;
      } else {
        lblStatus.style.color = "#15803D";
        lblStatus.textContent = `✓ Ya tienes la última versión${res.currentVersion ? " (v" + res.currentVersion + ")" : ""}.`;
      }
    });
  }

  window.addEventListener("DOMContentLoaded", () => {
    bindUiControls();
    bindAppUpdateControls();
    boot();
  });
})();
