/* ==========================================================================
   ACP CONTEO & AUDITORÍA — FRONTEND NATIVO TAURI v2 (VANILLA JS)
   ========================================================================== */

const invoke = (cmd, args = {}) => window.__TAURI__.core.invoke(cmd, args);

const STATE = {
  boot: null,
  vista: "general",       // "general" (Fase 1) | "auditoria_detallada" (Fase 2) — paridad 1:1 Conteo R
  activeTab: "datos",
  auditSeg: "flores",     // "flores" | "fases" | "evaluadores" | "resumen"
  valSubF1: "faltante",   // "faltante" | "sobrante" | "valv_futuro" | "fuera_fecha" | "eval_no_asignado" | "resumen_f1"
  valSubF2: "digitacion", // "datos" | "digitacion" | "mala_eval" | "duplicidad"
  valSubEv: "resumen",    // "resumen" | "registro_originales" | "ranking"
  resumenF2Filtro: "todos", // "todos" | "flores" | "fases"
  cmpSub: "diferencias",  // "diferencias" | "faltantes" | "sobrantes" | "exactos"
  page: 1,
  pageSize: 100,
  search: "",
  lastExport: { name: "conteo", headers: [], rows: [] },
  lastUmbrales: [],
  editingRow: null,
  mapInstance: null,
  geojsonValvulas: null,
  geojsonModulos: null,
  geojsonLabels: null,
};

function esc(v) {
  if (v === null || v === undefined) return "";
  return String(v)
    .replace(/&/g, "&amp;")
    .replace(/</g, "&lt;")
    .replace(/>/g, "&gt;")
    .replace(/"/g, "&quot;");
}

function toast(msg, tone = "default") {
  const stack = document.getElementById("rust_toasts");
  const el = document.createElement("div");
  el.className = "rust-toast" + (tone === "error" ? " is-error" : tone === "success" ? " is-success" : "");
  el.textContent = msg;
  stack.appendChild(el);
  setTimeout(() => el.remove(), 4200);
}

function openModal(id) {
  if (id === "modal_tendencia") STATE.modalDirty = false;
  document.getElementById(id).classList.add("is-open");
}
window.closeModal = function (id, force = false) {
  const el = document.getElementById(id);
  if (!el || !el.classList.contains("is-open")) return;
  if (!force && id === "modal_settings" && STATE.boot && !STATE.boot.is_configured) {
    return;
  }
  if (!force && id === "modal_tendencia" && STATE.modalDirty) {
    if (!confirm("Tienes cambios sin guardar en este registro. ¿Seguro que deseas cerrar sin guardar?")) {
      return;
    }
  }
  el.classList.remove("is-open");
  if (id === "modal_tendencia") STATE.modalDirty = false;
};

function getFilters() {
  const sem = document.getElementById("f_semana").value;
  const tur = document.getElementById("f_turno").value;
  const val = document.getElementById("f_valvula").value;
  const umb = parseFloat(document.getElementById("f_umbral_mala").value);
  return {
    semana: sem ? parseInt(sem, 10) : null,
    dia: document.getElementById("f_dia").value || null,
    modulo: document.getElementById("f_modulo").value || null,
    trabajador: document.getElementById("f_trabajador").value || null,
    turno: tur ? parseInt(tur, 10) : null,
    valvula: val ? parseInt(val, 10) : null,
    variedad: document.getElementById("f_variedad")?.value || null,
    labor: document.getElementById("f_labor").value || null,
    solo_lote: document.getElementById("f_solo_lote").checked,
    umbral_mala_eval: isFinite(umb) ? umb : 30,
  };
}

function renderKpis(kpis) {
  const strip = document.getElementById("kpi_strip");
  if (!kpis || !kpis.length) {
    strip.innerHTML = "";
    return;
  }
  strip.innerHTML = kpis
    .map(
      (k) => `
      <div class="rust-kpi-card tone-${esc(k.tone || "neutral")}">
        <div class="rust-kpi-label">${esc(k.label)}</div>
        <div class="rust-kpi-value">${esc(k.value)}</div>
        <div class="rust-kpi-sub">${esc(k.sub || "")}</div>
      </div>`
    )
    .join("");
}

function sevPill(sev) {
  const s = (sev || "").toLowerCase();
  let cls = "sev-baja";
  if (s.includes("crít") || s.includes("crit")) cls = "sev-critica";
  else if (s.includes("alt") || s.includes("no ejecut")) cls = "sev-alta";
  else if (s.includes("med") || s.includes("incomp") || s.includes("observ")) cls = "sev-media";
  else if (s.includes("sin incid") || s.includes("acept") || s.includes("correg")) cls = "sev-ok";
  return `<span class="rust-pill ${cls}">${esc(sev)}</span>`;
}

function updateHeaderFromBoot(boot) {
  STATE.boot = boot;
  const envPill = document.getElementById("header_env_pill");
  envPill.textContent = boot.entorno;
  envPill.className = "brand-env-pill" + (boot.es_prod ? " is-prod" : "");
  document.getElementById("header_corte_pill").textContent = boot.texto_corte_corto;
  document.getElementById("header_corte_pill").title = boot.texto_corte;
  document.getElementById("toolbar_right_info").textContent =
    `BD: ${boot.total_bd.toLocaleString()} filas · Prog: ${boot.total_prog.toLocaleString()} · ${boot.tiene_drive_g ? "Unidad G: conectada" : "Modo local"}`;

  const isTest = !boot.es_prod;
  const inF2 = STATE.vista === "auditoria_detallada";
  document.getElementById("btn_refresh_test").style.display = isTest && !inF2 ? "" : "none";
  document.getElementById("tab_btn_comparar").style.display = isTest ? "" : "none";

  const hasLote = !!boot.lote_activo;
  document.getElementById("btn_open_consolidar").style.display = hasLote && !inF2 ? "" : "none";
  // Metodología punto evaluado / punto enviado: Fase 2 siempre disponible (en TEST y PRODUCCIÓN) sin bloqueo
  const canDirectFase2 = !inF2 && (hasLote || boot.total_bd > 0);
  document.getElementById("btn_go_fase2").style.display = canDirectFase2 ? "" : "none";
  document.getElementById("btn_back_general").style.display = inF2 ? "" : "none";
  document.getElementById("btn_volcar_excel_f2").style.display = inF2 ? "" : "none";
  document.getElementById("general_tab_bar").style.display = inF2 ? "none" : "";
  document.getElementById("fase2_tab_bar").style.display = inF2 ? "" : "none";
  document.getElementById("btn_clear_lote").style.display = hasLote ? "" : "none";
  const badge = document.getElementById("upload_badge_info");
  const meta = document.getElementById("upload_meta_txt");
  if (hasLote) {
    const l = boot.lote_activo;
    badge.style.display = "";
    badge.textContent = `${l.nombre_archivo} (${l.tamano_texto})`;
    const omitTxt = l.filas_omitidas_editadas > 0 ? ` · ${l.filas_omitidas_editadas} ya corregida(s) omitida(s)` : "";
    meta.textContent = `Lote activo: ${l.filas_totales.toLocaleString()} filas (${l.filas_nuevas.toLocaleString()} nuevas · ${l.filas_duplicadas.toLocaleString()} duplicadas${omitTxt}) · Semanas: ${l.semanas.join(", ")}`;
  } else {
    badge.style.display = "none";
    meta.textContent = "Ningún reporte semanal cargado en sesión (mostrando base histórica consolidada).";
  }
}

async function refreshFilterOptions(preserveSelection = true) {
  const fSem = document.getElementById("f_semana");
  const fMod = document.getElementById("f_modulo");
  const fTur = document.getElementById("f_turno");
  const fVal = document.getElementById("f_valvula");
  const fVar = document.getElementById("f_variedad");
  const fTrab = document.getElementById("f_trabajador");

  const curSem = preserveSelection && fSem.value ? parseInt(fSem.value, 10) : STATE.boot?.semana_actual || null;
  const curMod = preserveSelection ? fMod.value : "";
  const curTur = preserveSelection && fTur.value ? parseInt(fTur.value, 10) : null;
  const curVal = preserveSelection ? fVal.value : "";
  const curVar = preserveSelection && fVar ? fVar.value : "";
  const curTrab = preserveSelection ? fTrab.value : "";

  const opts = await invoke("get_filter_options", {
    semana: curSem,
    modulo: curMod || null,
    turno: curTur,
  });

  fSem.innerHTML =
    `<option value="">Todas las semanas</option>` +
    opts.semanas.map((s) => `<option value="${s}">Sem ${s}</option>`).join("");
  if (curSem && opts.semanas.includes(curSem)) fSem.value = String(curSem);

  fMod.innerHTML =
    `<option value="">Todos</option>` +
    opts.modulos.map((m) => `<option value="${esc(m)}">Módulo ${esc(m)}</option>`).join("");
  if (curMod && opts.modulos.includes(curMod)) fMod.value = curMod;

  fTrab.innerHTML =
    `<option value="">Todos los evaluadores</option>` +
    opts.trabajadores.map((t) => `<option value="${esc(t.value)}">${esc(t.label)}</option>`).join("");
  if (curTrab) fTrab.value = curTrab;

  fTur.innerHTML =
    `<option value="">Todos</option>` +
    opts.turnos.map((t) => `<option value="${t}">Turno ${t}</option>`).join("");
  if (curTur && opts.turnos.includes(curTur)) fTur.value = String(curTur);

  fVal.innerHTML =
    `<option value="">Todas</option>` +
    opts.valvulas.map((v) => `<option value="${v}">Válvula ${v}</option>`).join("");
  if (curVal && opts.valvulas.includes(parseInt(curVal, 10))) fVal.value = curVal;

  if (fVar) {
    const vars = opts.variedades || [];
    fVar.innerHTML =
      `<option value="">Todas</option>` +
      vars.map((vr) => `<option value="${esc(vr)}">${esc(vr)}</option>`).join("");
    if (curVar && vars.includes(curVar)) fVar.value = curVar;
  }
  syncSearchableSelects();
}

/* ==========================================================================
   COMBOBOX BUSCABLE PARA FILTROS GLOBALES (Módulo, Turno, Válvula, Variedad, Evaluador)
   ========================================================================== */
const SEARCHABLE_SELECT_IDS = ["f_semana", "f_dia", "f_modulo", "f_turno", "f_valvula", "f_variedad", "f_trabajador"];
const COMBO_SYNCERS = new Map();

function normSearchStr(s) {
  return String(s || "")
    .normalize("NFD")
    .replace(/[\u0300-\u036f]/g, "")
    .toLowerCase()
    .trim();
}

function initSearchableSelects() {
  SEARCHABLE_SELECT_IDS.forEach((id) => {
    const sel = document.getElementById(id);
    if (!sel || sel.dataset.comboEnhanced === "1") return;
    sel.dataset.comboEnhanced = "1";
    sel.style.display = "none";

    const wrap = document.createElement("div");
    wrap.className = "ek-combo";
    const inp = document.createElement("input");
    inp.type = "text";
    inp.className = "form-control ek-combo-input";
    inp.autocomplete = "off";
    inp.spellcheck = false;

    const btnClr = document.createElement("button");
    btnClr.type = "button";
    btnClr.className = "ek-combo-clear";
    btnClr.title = "Limpiar filtro";
    btnClr.textContent = "×";

    const chev = document.createElement("span");
    chev.className = "ek-combo-chev";
    chev.textContent = "▾";

    const menu = document.createElement("div");
    menu.className = "ek-combo-menu";

    wrap.appendChild(inp);
    wrap.appendChild(btnClr);
    wrap.appendChild(chev);
    wrap.appendChild(menu);
    sel.parentNode.insertBefore(wrap, sel.nextSibling);

    let open = false;
    let hiIdx = 0;
    let currentFiltered = [];

    const getOptions = () =>
      Array.from(sel.options).map((o) => ({ value: o.value, label: o.textContent || "" }));

    const syncInputFromSelect = () => {
      const opts = getOptions();
      const firstLbl = opts[0]?.label || "Todos";
      const hasEmptyOpt = opts.some((o) => o.value === "");
      const found = opts.find((o) => o.value === sel.value);
      inp.placeholder = firstLbl;
      inp.value = sel.value ? (found ? found.label : sel.value) : "";
      const showClr = Boolean(sel.value) && hasEmptyOpt && id !== "f_semana";
      btnClr.style.display = showClr ? "flex" : "none";
      wrap.classList.toggle("has-value", showClr);
    };

    const closeMenu = (restore = true) => {
      if (!open) return;
      open = false;
      menu.classList.remove("is-open");
      if (restore) syncInputFromSelect();
    };

    const pickOption = (opt) => {
      if (!opt) return;
      const changed = sel.value !== opt.value;
      sel.value = opt.value;
      syncInputFromSelect();
      closeMenu(false);
      if (changed) {
        sel.dispatchEvent(new Event("change", { bubbles: true }));
      }
    };

    const renderMenu = (query) => {
      const q = normSearchStr(query);
      const opts = getOptions();
      currentFiltered = q
        ? opts.filter((o) => normSearchStr(o.label).includes(q) || normSearchStr(o.value).includes(q))
        : opts;
      hiIdx = 0;
      if (!currentFiltered.length) {
        menu.innerHTML = `<div class="ek-combo-empty">Sin coincidencias</div>`;
        return;
      }
      menu.innerHTML = currentFiltered
        .map(
          (o, idx) =>
            `<div class="ek-combo-item ${o.value === sel.value ? "is-selected" : ""} ${idx === hiIdx ? "is-hi" : ""}" data-cidx="${idx}">${esc(o.label)}</div>`
        )
        .join("");
      menu.querySelectorAll(".ek-combo-item").forEach((el) => {
        el.onmousedown = (e) => {
          e.preventDefault();
          const i = parseInt(el.dataset.cidx, 10);
          pickOption(currentFiltered[i]);
        };
      });
    };

    const updateHighlight = () => {
      const items = menu.querySelectorAll(".ek-combo-item");
      items.forEach((el, i) => {
        el.classList.toggle("is-hi", i === hiIdx);
        if (i === hiIdx) el.scrollIntoView({ block: "nearest" });
      });
    };

    const openMenu = (selectAll = false) => {
      open = true;
      renderMenu("");
      menu.classList.add("is-open");
      if (selectAll && inp.value) inp.select();
    };

    inp.addEventListener("focus", () => openMenu(true));
    inp.addEventListener("click", () => {
      if (!open) openMenu(true);
    });
    inp.addEventListener("input", () => {
      if (!open) {
        open = true;
        menu.classList.add("is-open");
      }
      renderMenu(inp.value);
    });
    inp.addEventListener("keydown", (e) => {
      if (e.key === "ArrowDown") {
        e.preventDefault();
        if (!open) openMenu(false);
        else if (currentFiltered.length) {
          hiIdx = (hiIdx + 1) % currentFiltered.length;
          updateHighlight();
        }
      } else if (e.key === "ArrowUp") {
        e.preventDefault();
        if (open && currentFiltered.length) {
          hiIdx = (hiIdx - 1 + currentFiltered.length) % currentFiltered.length;
          updateHighlight();
        }
      } else if (e.key === "Enter") {
        if (open) {
          e.preventDefault();
          if (currentFiltered.length) pickOption(currentFiltered[hiIdx] || currentFiltered[0]);
          else closeMenu(true);
        }
      } else if (e.key === "Escape") {
        if (open) {
          e.preventDefault();
          e.stopPropagation();
          closeMenu(true);
          inp.blur();
        }
      }
    });
    inp.addEventListener("blur", () => {
      setTimeout(() => closeMenu(true), 130);
    });
    btnClr.addEventListener("mousedown", (e) => {
      e.preventDefault();
      e.stopPropagation();
      pickOption({ value: "", label: "" });
    });

    COMBO_SYNCERS.set(id, syncInputFromSelect);
    syncInputFromSelect();
  });
}

function syncSearchableSelects() {
  COMBO_SYNCERS.forEach((fn) => fn());
}

/* ==========================================================================
   RENDER DE TABLAS Y PESTAÑAS
   ========================================================================== */

function renderGenericTable(container, { headers, rows, rawItems = [], onRowClick = null, exportName = "conteo", extraLeft = "", onAfterRender = null, bulkValidate = null }) {
  const cellText = (cell) => {
    if (cell === null || cell === undefined) return "";
    if (typeof cell === "object" && cell.__html) {
      return String(cell.__html).replace(/<[^>]*>/g, " ").replace(/\s+/g, " ").trim();
    }
    return String(cell).trim();
  };
  const parseNum = (txt) => {
    if (!txt || txt === "—" || txt === "-" || txt === "·") return null;
    const cleaned = txt.replace(/,/g, "").replace(/%$/, "").trim();
    if (/^[+-]?\d+(\.\d+)?$/.test(cleaned)) {
      const n = Number(cleaned);
      return Number.isFinite(n) ? n : null;
    }
    return null;
  };

  let sortCol = null;
  let sortDir = "asc"; // "asc" | "desc"
  const selectedIdx = new Set();

  const draw = () => {
    const prevWrap = container.querySelector(".rust-table-wrap");
    const prevScrollTop = prevWrap ? prevWrap.scrollTop : 0;
    const prevScrollLeft = prevWrap ? prevWrap.scrollLeft : 0;
    const prevWinY = window.scrollY;

    const items = rows.map((r, i) => ({ r, raw: rawItems[i], i }));
    if (sortCol !== null) {
      const mul = sortDir === "asc" ? 1 : -1;
      items.sort((a, b) => {
        const ta = cellText(a.r[sortCol]);
        const tb = cellText(b.r[sortCol]);
        const na = parseNum(ta);
        const nb = parseNum(tb);
        if (na !== null && nb !== null) {
          return (na - nb) * mul;
        }
        if (na !== null && nb === null) return -1 * mul;
        if (na === null && nb !== null) return 1 * mul;
        return ta.localeCompare(tb, "es", { numeric: true, sensitivity: "base" }) * mul;
      });
    }

    const sortedRows = items.map((x) => x.r);
    STATE.lastExport = { name: exportName, headers, rows: sortedRows };

    const hasBulk = !!(bulkValidate && typeof bulkValidate.getEntries === "function");
    const selectableItems = hasBulk
      ? items.filter((it) => it.raw && (!bulkValidate.canSelect || bulkValidate.canSelect(it.raw)))
      : [];
    const allChecked =
      hasBulk && selectableItems.length > 0 && selectableItems.every((it) => selectedIdx.has(it.i));

    const bodyHtml = items.length
      ? items
          .map((it) => {
            const canSel = hasBulk && it.raw && (!bulkValidate.canSelect || bulkValidate.canSelect(it.raw));
            const isSel = canSel && selectedIdx.has(it.i);
            const chkTd = hasBulk
              ? `<td class="rust-chk-cell" style="width:36px;text-align:center;padding:6px 8px;">${
                  canSel
                    ? `<input type="checkbox" class="rust-bulk-chk" data-bulk-idx="${it.i}" ${isSel ? "checked" : ""} style="cursor:pointer;width:15px;height:15px;accent-color:#059669;" />`
                    : `<span style="color:#cbd5e1;">—</span>`
                }</td>`
              : "";
            return `<tr data-idx="${it.i}" style="${isSel ? "background:#ecfdf5;" : ""}">${chkTd}${it.r
              .map((cell) => `<td>${cell && typeof cell === "object" && cell.__html ? cell.__html : esc(cell)}</td>`)
              .join("")}</tr>`;
          })
          .join("")
      : `<tr><td colspan="${headers.length + (hasBulk ? 1 : 0)}" style="text-align:center; padding:28px; color:#64748b;">Sin registros para los filtros seleccionados.</td></tr>`;

    const chkTh = hasBulk
      ? `<th style="width:36px;text-align:center;padding:6px 8px;"><input type="checkbox" id="rust_bulk_all" ${allChecked ? "checked" : ""} title="Seleccionar todos" style="cursor:pointer;width:15px;height:15px;accent-color:#059669;" /></th>`
      : "";

    const headHtml =
      chkTh +
      headers
        .map((h, ci) => {
          const isActive = sortCol === ci;
          const ind = isActive ? (sortDir === "asc" ? " ▲" : " ▼") : "";
          return `<th class="rust-th-sort ${isActive ? "is-sorted" : ""}" data-sort-col="${ci}" title="Clic para ordenar por ${esc(h)}">${esc(h)}<span class="rust-sort-ind">${ind}</span></th>`;
        })
        .join("");

    const bulkBarHtml = hasBulk
      ? `<div id="rust_bulk_bar" style="display:${selectedIdx.size > 0 ? "flex" : "none"};align-items:center;justify-content:space-between;gap:10px;padding:9px 18px;background:#ecfdf5;border-bottom:1px solid #a7f3d0;flex-wrap:wrap;position:sticky;top:0;z-index:20;">
          <span id="rust_bulk_count_lbl" style="font-size:12.5px;font-weight:600;color:#065f46;">✓ ${selectedIdx.size} ${selectedIdx.size === 1 ? "registro seleccionado" : "registros seleccionados"}</span>
          <div style="display:flex;gap:8px;align-items:center;">
            <button type="button" id="btn_bulk_clear" class="rust-btn-sm" style="background:#fff;border-color:#cbd5e1;color:#334155;">Deseleccionar</button>
            <button type="button" id="btn_bulk_validar_ok" class="rust-btn-sm" style="background:#059669;border-color:#059669;color:#ffffff;font-weight:600;">✓ Marcar como correcto (${selectedIdx.size})</button>
          </div>
        </div>`
      : "";

    container.innerHTML = `
      ${extraLeft ? `<div class="rust-table-toolbar">${extraLeft}<span style="font-size:12px;color:#64748b;">${rows.length.toLocaleString()} filas</span></div>` : ""}
      ${bulkBarHtml}
      <div class="rust-table-wrap">
        <table class="rust-table">
          <thead><tr>${headHtml}</tr></thead>
          <tbody>${bodyHtml}</tbody>
        </table>
      </div>`;

    const newWrap = container.querySelector(".rust-table-wrap");
    if (newWrap) {
      newWrap.scrollTop = prevScrollTop;
      newWrap.scrollLeft = prevScrollLeft;
    }
    if (prevWinY) window.scrollTo(0, prevWinY);

    if (hasBulk) {
      const syncBulkUiInPlace = () => {
        const bar = container.querySelector("#rust_bulk_bar");
        const lbl = container.querySelector("#rust_bulk_count_lbl");
        const btnV = container.querySelector("#btn_bulk_validar_ok");
        const cAll = container.querySelector("#rust_bulk_all");
        const n = selectedIdx.size;
        if (bar) bar.style.display = n > 0 ? "flex" : "none";
        if (lbl) lbl.textContent = `✓ ${n} ${n === 1 ? "registro seleccionado" : "registros seleccionados"}`;
        if (btnV) btnV.textContent = `✓ Marcar como correcto (${n})`;
        if (cAll) {
          cAll.checked = selectableItems.length > 0 && selectableItems.every((it) => selectedIdx.has(it.i));
        }
      };

      const chkAll = container.querySelector("#rust_bulk_all");
      if (chkAll) {
        chkAll.addEventListener("change", (ev) => {
          ev.stopPropagation();
          if (chkAll.checked) {
            selectableItems.forEach((it) => selectedIdx.add(it.i));
          } else {
            selectedIdx.clear();
          }
          container.querySelectorAll(".rust-bulk-chk").forEach((c) => {
            const idx = parseInt(c.getAttribute("data-bulk-idx"), 10);
            const on = selectedIdx.has(idx);
            c.checked = on;
            const tr = c.closest("tr");
            if (tr) tr.style.background = on ? "#ecfdf5" : "";
          });
          syncBulkUiInPlace();
        });
      }
      container.querySelectorAll(".rust-chk-cell").forEach((td) => {
        td.addEventListener("click", (ev) => ev.stopPropagation());
      });
      container.querySelectorAll(".rust-bulk-chk").forEach((chk) => {
        chk.addEventListener("change", (ev) => {
          ev.stopPropagation();
          const idx = parseInt(chk.getAttribute("data-bulk-idx"), 10);
          if (chk.checked) selectedIdx.add(idx);
          else selectedIdx.delete(idx);
          const tr = chk.closest("tr");
          if (tr) tr.style.background = chk.checked ? "#ecfdf5" : "";
          syncBulkUiInPlace();
        });
      });
      const btnClr = container.querySelector("#btn_bulk_clear");
      if (btnClr) {
        btnClr.addEventListener("click", () => {
          selectedIdx.clear();
          container.querySelectorAll(".rust-bulk-chk").forEach((c) => {
            c.checked = false;
            const tr = c.closest("tr");
            if (tr) tr.style.background = "";
          });
          syncBulkUiInPlace();
        });
      }
      const btnVal = container.querySelector("#btn_bulk_validar_ok");
      if (btnVal) {
        btnVal.addEventListener("click", async () => {
          const picked = [...selectedIdx].map((idx) => rawItems[idx]).filter(Boolean);
          const entries = bulkValidate.getEntries(picked) || [];
          const byTipo = new Map();
          entries.forEach(({ tipo, rowIds }) => {
            if (!tipo || !rowIds?.length) return;
            if (!byTipo.has(tipo)) byTipo.set(tipo, new Set());
            const s = byTipo.get(tipo);
            rowIds.forEach((id) => { if (id) s.add(id); });
          });
          if (byTipo.size === 0) return;
          btnVal.disabled = true;
          btnVal.textContent = "Validando...";
          try {
            let totalPts = 0;
            for (const [tipo, idSet] of byTipo.entries()) {
              const ids = [...idSet];
              if (ids.length) {
                const n = await invoke("validar_como_correcto", { rowIds: ids, tipoValidacion: tipo });
                totalPts += Number(n || 0);
              }
            }
            selectedIdx.clear();
            toast(`✓ ${totalPts} punto(s) marcados como Validado correcto.`, "success");
            await renderActiveTab();
          } catch (err) {
            toast("Error en validación múltiple: " + err, "error");
            btnVal.disabled = false;
            btnVal.textContent = `✓ Marcar como correcto (${selectedIdx.size})`;
          }
        });
      }
    }

    container.querySelectorAll("thead th[data-sort-col]").forEach((th) => {
      th.addEventListener("click", () => {
        const ci = parseInt(th.getAttribute("data-sort-col"), 10);
        if (sortCol === ci) {
          sortDir = sortDir === "asc" ? "desc" : "asc";
        } else {
          sortCol = ci;
          // Si la columna es mayormente numérica, iniciar descendente (mayor a menor)
          const sample = rows.slice(0, 20).map((r) => parseNum(cellText(r[ci]))).filter((v) => v !== null);
          sortDir = sample.length > 0 && sample.length >= Math.min(rows.length, 20) / 2 ? "desc" : "asc";
        }
        draw();
      });
    });

    if (onRowClick && rawItems.length) {
      container.querySelectorAll("tbody tr[data-idx]").forEach((tr) => {
        tr.addEventListener("click", () => {
          const idx = parseInt(tr.getAttribute("data-idx"), 10);
          if (rawItems[idx]) onRowClick(rawItems[idx]);
        });
      });
    }
    if (typeof onAfterRender === "function") {
      onAfterRender(container);
    }
  };

  draw();
}

async function renderDatosTab() {
  const filters = getFilters();
  const data = await invoke("get_datos_tab", {
    filters,
    page: STATE.page,
    pageSize: STATE.pageSize,
    search: STATE.search || null,
  });
  renderKpis(data.kpis);
  document.getElementById("badge_datos").textContent = data.total_rows.toLocaleString();

  const headers = [
    "Semana", "Fecha", "DNI", "Nombres", "Mód", "Tur", "Válv", "Variedad", "Pto",
    "Evaluación", "Bot.", "Flor", "Yem", "B.Peq", "B.Gde", "F1", "F2", "Crem", "Mad",
    "Cos", "Muestra", "Tot.Órg", "P.Prod", "P.NoPr", "Tot.Pl", "Observación",
  ];
  const rows = data.rows.map((r) => [
    r.Semana || "", r.Fecha || "", r.DNI || "", r.Nombres || "", r.Modulo || "",
    r.Turno ?? "", r.Valvula ?? "", r.VARIEDAD || "", r.Punto ?? "",
    r["Tipo de Evaluación"] || "", r["Botones Florales"] ?? 0, r.Flores ?? 0,
    r["Yemas Hinchadas"] ?? 0, r["Bayas Pequeñas"] ?? 0, r["Bayas Grandes Verdes"] ?? 0, r["Fase 1"] ?? 0,
    r["Fase 2"] ?? 0, r["Bayas Cremas"] ?? 0, r["Bayas Maduras"] ?? 0,
    r["Bayas Cosechables"] ?? 0, r.Muestra ?? 0, r["TOTAL ORGANOS"] ?? 0,
    r["Plantas Productivas"] ?? 0, r["Plantas No Productivas"] ?? 0,
    (Number(r["Plantas Productivas"] ?? 0) + Number(r["Plantas No Productivas"] ?? 0)),
    r["Observación"] || "",
  ]);
  STATE.lastExport = { name: "conteo_datos", headers, rows };

  const totalPages = Math.max(1, Math.ceil(data.total_rows / data.page_size));
  const body = document.getElementById("main_tab_body");
  body.innerHTML = `
    <div class="rust-table-toolbar">
      <input id="datos_search" class="rust-search-input" placeholder="Buscar DNI, evaluador, variedad, observación..." value="${esc(STATE.search)}" />
      <span style="font-size:12px;color:#64748b;">Clic en cualquier fila para ver detalle y fecha/hora de subida · ${data.total_rows.toLocaleString()} registros</span>
    </div>
    <div id="datos_tbl_slot"></div>
    <div class="rust-pager">
      <span>Página ${data.page} de ${totalPages} (${data.total_rows.toLocaleString()} registros)</span>
      <div class="rust-pager-btns">
        <button id="pg_prev" class="rust-btn-sm" ${data.page <= 1 ? "disabled" : ""}>Anterior</button>
        <button id="pg_next" class="rust-btn-sm" ${data.page >= totalPages ? "disabled" : ""}>Siguiente</button>
      </div>
    </div>`;

  renderGenericTable(document.getElementById("datos_tbl_slot"), {
    headers,
    rows,
    rawItems: data.rows,
    exportName: "conteo_datos",
    onRowClick: (r) =>
      openTendenciaModal(
        String(r.Modulo || ""),
        Number(r.Turno || 0),
        Number(r.Valvula || 0),
        String(r["Tipo de Evaluación"] || "").toLowerCase().includes("flor"),
        r.row_id,
        "Detalle Datos"
      ),
  });

  document.getElementById("datos_search").addEventListener("keydown", (e) => {
    if (e.key === "Enter") {
      STATE.search = e.target.value;
      STATE.page = 1;
      renderDatosTab();
    }
  });
  document.getElementById("pg_prev").onclick = () => {
    if (STATE.page > 1) { STATE.page--; renderDatosTab(); }
  };
  document.getElementById("pg_next").onclick = () => {
    if (STATE.page < totalPages) { STATE.page++; renderDatosTab(); }
  };
}

/* ---------- VISTA 1: VALIDACIÓN (SOLO FASE 1 — PARIDAD 1:1 CONTEO R) ---------- */
async function renderValidacionTab() {
  const filters = getFilters();
  const body = document.getElementById("main_tab_body");
  const f1 = await invoke("get_validacion_f1", { filters });
  renderKpis(f1.kpis);

  const totalInc =
    f1.faltante.length +
    f1.sobrante.length +
    f1.fuera_fecha.length +
    f1.valv_futuro.length +
    f1.eval_no_asignado.length;
  document.getElementById("badge_validacion").textContent = totalInc.toLocaleString();

  const bloqueantes = f1.n_bloqueantes ?? f1.faltante.length + f1.sobrante.length + f1.valv_futuro.length;
  const statusPill =
    bloqueantes === 0
      ? `<span class="rust-pill sev-ok" style="margin-left:auto;">✓ 0 incidencias en campo (Fase 1)</span>`
      : `<span class="rust-pill sev-media" style="margin-left:auto;">${bloqueantes} incidencia(s) en campo (Fase 1)</span>`;

  const isSinProgInc = (t) =>
    t === "Válvula sin Programación" || t === "Sin Muestra Programada" || t === "Sin Líder de Turno";
  const sinProgList = f1.valv_futuro.filter((r) => isSinProgInc(r.tipo_incidencia || ""));
  const ubicVarFutList = f1.valv_futuro.filter((r) => !isSinProgInc(r.tipo_incidencia || ""));
  const totalResumenF1 = f1.resumen_f1.length + (f1.eval_no_asignado.length + sinProgList.length > 0 ? 1 : 0);

  const tabs = [
    ["faltante", "Faltante", f1.faltante.length],
    ["sobrante", "Sobrante", f1.sobrante.length],
    ["valv_futuro", "Ubicación / Variedad / Futuro", ubicVarFutList.length],
    ["sin_prog", "Sin Prog. / Muestra", sinProgList.length],
    ["fuera_fecha", "Fuera de Fecha", f1.fuera_fecha.length],
    ["eval_no_asignado", "Eval. No Asignado", f1.eval_no_asignado.length],
    ["resumen_f1", "Resumen de Errores", totalInc],
  ];

  body.innerHTML = `
    <div class="rust-subtabs">
      ${tabs
        .map(
          ([k, lbl, n]) =>
            `<button class="rust-subtab-btn ${STATE.valSubF1 === k ? "is-active" : ""}" data-f1="${k}">${lbl} <span class="rust-subtab-count">${n}</span></button>`
        )
        .join("")}
      ${statusPill}
    </div>
    <div id="val_table_slot"></div>`;

  body.querySelectorAll("[data-f1]").forEach((b) => {
    b.onclick = () => { STATE.valSubF1 = b.getAttribute("data-f1"); renderValidacionTab(); };
  });

  const slot = document.getElementById("val_table_slot");

  if (STATE.valSubF1 === "faltante") {
    renderGenericTable(slot, {
      exportName: "fase1_faltante",
      headers: ["Semana", "Día Prog.", "Fecha Prog.", "Mód", "Tur", "Válv", "Variedad", "Labor", "DNI", "Evaluador", "Prog.", "Ejec.", "Falt.", "Estado"],
      rows: f1.faltante.map((r) => [
        r.semana, r.dia_programado, r.fecha_programada, r.modulo, r.turno, r.valvula, r.variedad,
        r.labor, r.dni_programado, r.evaluador_programado, r.pts_programados, r.pts_ejecutados,
        r.pts_faltantes, { __html: sevPill(r.estado) },
      ]),
      rawItems: f1.faltante,
      onRowClick: (r) => openTendenciaModal(r.modulo, r.turno, r.valvula, r.labor.toLowerCase().includes("flor"), null, r.estado || "Faltante", "fase1", r),
    });
  } else if (STATE.valSubF1 === "sobrante") {
    renderGenericTable(slot, {
      exportName: "fase1_sobrante",
      headers: ["Semana", "Fechas", "Día", "Mód", "Tur", "Válv", "Variedad", "Labor", "Prog.", "Ejec.", "Excedente", "Evaluadores"],
      rows: f1.sobrante.map((r) => [
        r.semana, r.fechas, r.dia || "", r.modulo, r.turno, r.valvula, r.variedad, r.labor,
        r.pts_programados, r.pts_ejecutados, r.excedente, r.evaluadores,
      ]),
      rawItems: f1.sobrante,
      onRowClick: (r) => openTendenciaModal(r.modulo, r.turno, r.valvula, r.labor.toLowerCase().includes("flor"), r.row_ids[0], "Sobrante", "fase1", r),
    });
  } else if (STATE.valSubF1 === "fuera_fecha") {
    renderGenericTable(slot, {
      exportName: "fase1_fuera_fecha",
      headers: ["Semana", "Fecha Eval.", "Día Eval.", "Fecha Subida", "Fecha Prog.", "Día Prog.", "Equipo", "Líder Mód.", "Mód", "Tur", "Válv", "Pto", "Labor", "DNI", "Evaluador", "Retraso", "Motivo"],
      rows: f1.fuera_fecha.map((r) => [
        r.semana, r.fecha_eval, r.dia_eval || "", r.fecha_subida, r.fecha_programada, r.dia_programado,
        r.equipo || "", r.lider_modulo || "", r.modulo, r.turno, r.valvula, r.punto, r.labor, r.dni, r.nombres,
        { __html: `<span class="rust-pill sev-alta">${esc(r.retraso_txt || "")}</span>` }, r.motivo,
      ]),
      rawItems: f1.fuera_fecha,
      onRowClick: (r) => openTendenciaModal(r.modulo, r.turno, r.valvula, r.labor.toLowerCase().includes("flor"), r.row_id, "Fuera de Fecha", "fase1"),
    });
  } else if (STATE.valSubF1 === "valv_futuro") {
    renderGenericTable(slot, {
      exportName: "fase1_ubicacion_variedad_futuro",
      headers: ["Semana", "Fecha", "Día", "Mód", "Tur", "Válv", "Pto", "Variedad", "Labor", "DNI", "Evaluador", "Incidencia", "Detalle"],
      rows: ubicVarFutList.map((r) => [
        r.semana, r.fecha, r.dia || "", r.modulo, r.turno, r.valvula, r.punto, r.variedad, r.labor,
        r.dni, r.nombres, { __html: sevPill(r.tipo_incidencia) }, r.detalle,
      ]),
      rawItems: ubicVarFutList,
      onRowClick: (r) => openTendenciaModal(r.modulo, r.turno, r.valvula, r.labor.toLowerCase().includes("flor"), r.row_id, r.tipo_incidencia, "fase1", r),
    });
  } else if (STATE.valSubF1 === "sin_prog") {
    renderGenericTable(slot, {
      exportName: "fase1_sin_programacion",
      headers: ["Semana", "Fecha", "Día", "Mód", "Tur", "Válv", "Pto", "Variedad", "Labor", "DNI", "Evaluador", "Incidencia", "Detalle"],
      rows: sinProgList.map((r) => [
        r.semana, r.fecha, r.dia || "", r.modulo, r.turno, r.valvula, r.punto, r.variedad, r.labor,
        r.dni, r.nombres, { __html: sevPill(r.tipo_incidencia) }, r.detalle,
      ]),
      rawItems: sinProgList,
      onRowClick: (r) => openTendenciaModal(r.modulo, r.turno, r.valvula, r.labor.toLowerCase().includes("flor"), r.row_id, r.tipo_incidencia, "fase1", r),
    });
  } else if (STATE.valSubF1 === "eval_no_asignado") {
    renderGenericTable(slot, {
      exportName: "fase1_eval_no_asignado",
      headers: ["Categoría Error", "Líder Módulo", "Fecha", "Día", "Día Prog.", "Mód", "Tur", "Válv", "Variedad", "Pto", "Labor", "DNI Ejec.", "Ejecutor", "DNI Prog.", "Responsable Programado", "Motivo Error"],
      rows: f1.eval_no_asignado.map((r) => [
        { __html: `<span class="rust-pill sev-media">${esc(r.categoria_error || "Mala Programación (Líder)")}</span>` },
        r.lider_modulo || "No asignado", r.fecha, r.dia || "", r.dia_programado || "", r.modulo, r.turno, r.valvula,
        r.variedad, r.punto, r.labor, r.dni_ejecutor, r.nombre_ejecutor, r.dni_programado, r.nombre_programado,
        r.motivo_error || "",
      ]),
      rawItems: f1.eval_no_asignado,
      onRowClick: (r) => openTendenciaModal(r.modulo, r.turno, r.valvula, r.labor.toLowerCase().includes("flor"), r.row_id, "Eval. No Asignado", "fase1"),
    });
  } else {
    // Resumen unificado Fase 1: Evaluadores (Bloque 01) + Líderes (Bloque 02: Eval. No Asignado + Sin Prog./Muestra)
    const liderGrp = new Map();
    (f1.eval_no_asignado || []).forEach((r) => {
      const lid = r.lider_modulo || "No asignado";
      const valv = `M${r.modulo}-T${r.turno}-V${r.valvula}`;
      const k = `NOASIG|${lid}|${valv}|${r.dni_ejecutor}`;
      if (!liderGrp.has(k)) {
        liderGrp.set(k, {
          lid,
          motivo: "Eval. no asignado",
          valv,
          fecha: r.fecha || "",
          eval: r.nombre_ejecutor || r.dni_ejecutor,
          prog: `${r.dni_programado} - ${r.nombre_programado || "No registrado"}`,
          fl: 0,
          fa: 0,
        });
      }
      const g = liderGrp.get(k);
      if ((r.labor || "").toLowerCase().includes("flor")) g.fl += 1;
      else g.fa += 1;
    });
    sinProgList.forEach((r) => {
      const lid = r.lider_modulo || "No asignado";
      const valv = `M${r.modulo}-T${r.turno}-V${r.valvula}`;
      const mot =
        r.tipo_incidencia === "Sin Muestra Programada"
          ? "Sin muestra prog."
          : r.tipo_incidencia === "Sin Líder de Turno"
          ? "Sin líder de turno"
          : "Sin programación";
      const k = `SINP|${lid}|${valv}|${r.dni}|${mot}`;
      if (!liderGrp.has(k)) {
        liderGrp.set(k, {
          lid,
          motivo: mot,
          valv,
          fecha: r.fecha || "",
          eval: r.nombres || r.dni,
          prog: "—",
          fl: 0,
          fa: 0,
        });
      }
      const g = liderGrp.get(k);
      if ((r.labor || "").toLowerCase().includes("flor")) g.fl += 1;
      else g.fa += 1;
    });
    const liderRows = [...liderGrp.values()];

    slot.innerHTML = `
      <div style="display:flex;align-items:center;justify-content:space-between;gap:12px;padding:12px 16px;border-bottom:1px solid #e2e8f0;background:#fafafa;flex-wrap:wrap;">
        <div>
          <div style="font-size:13.5px;font-weight:700;color:#0f172a;">Resumen Consolidado de Errores · Fase 1</div>
          <div style="font-size:11.5px;color:#64748b;margin-top:2px;">${f1.resumen_f1.length} evaluador(es) con incidencias en campo · ${liderRows.length} válvula(s) con error de programación/muestra (Líderes)</div>
        </div>
        <button type="button" id="btn_exp_img_f1" class="rust-btn-sm rust-btn-primary">Exportar imagen de errores</button>
      </div>
      <div style="padding:14px 16px;display:flex;flex-direction:column;gap:16px;">
        <div style="border:1px solid ${f1.resumen_f1.length > 0 ? "#fecaca" : "#e2e8f0"};border-radius:12px;overflow:hidden;background:#fff;">
          <div style="display:flex;align-items:center;justify-content:space-between;padding:10px 14px;background:#fefefe;border-bottom:1px solid #f1f5f9;">
            <div>
              <span style="font-size:12.5px;font-weight:700;color:#0f172a;">01 · Errores de Evaluadores (Ejecución en Campo)</span>
              <span style="font-size:11px;color:#64748b;margin-left:8px;">Haz clic en un evaluador para filtrar el detalle corregible abajo</span>
            </div>
            <span class="rust-pill ${f1.resumen_f1.length > 0 ? "sev-alta" : "sev-ok"}">${f1.resumen_f1.length} evaluador(es)</span>
          </div>
          <div id="f1_res_tbl"></div>
        </div>
        <div style="border:1px solid #e2e8f0;border-radius:12px;overflow:hidden;background:#fff;">
          <div style="display:flex;align-items:center;justify-content:space-between;padding:10px 14px;background:#fefefe;border-bottom:1px solid #f1f5f9;flex-wrap:wrap;gap:8px;">
            <div>
              <span style="font-size:12.5px;font-weight:700;color:#0f172a;">01B · Detalle de Incidencias en Campo (clic para corregir)</span>
              <span id="f1_res_det_eval_chip" style="margin-left:8px;"></span>
            </div>
            <div id="f1_res_det_chips" style="display:flex;align-items:center;gap:6px;flex-wrap:wrap;"></div>
          </div>
          <div id="f1_res_det_tbl"></div>
        </div>
        <div style="border:1px solid ${liderRows.length > 0 ? "#ddd6fe" : "#e2e8f0"};border-radius:12px;overflow:hidden;background:#fff;">
          <div style="display:flex;align-items:center;justify-content:space-between;padding:10px 14px;background:#fefefe;border-bottom:1px solid #f1f5f9;">
            <span style="font-size:12.5px;font-weight:700;color:#0f172a;">02 · Errores de Líderes (Mala Programación / Sin Muestra)</span>
            <span class="rust-pill ${liderRows.length > 0 ? "sev-media" : "sev-ok"}">${f1.eval_no_asignado.length + sinProgList.length} incidencia(s)</span>
          </div>
          <div id="f1_res_lider_tbl"></div>
        </div>
      </div>`;

    // Construir lista unificada corregible de incidencias Fase 1 (campo)
    const f1AllInc = [];
    (f1.faltante || []).forEach((r) => {
      f1AllInc.push({
        _tipo: "faltante",
        tipoLbl: r.estado || "Faltante",
        fecha: r.fecha_programada || r.dia_programado || "",
        modulo: r.modulo,
        turno: r.turno,
        valvula: r.valvula,
        variedad: r.variedad || "",
        labor: r.labor || "",
        dni: r.dni_programado || "",
        evaluador: r.evaluador_programado || "",
        detalle: `Prog: ${r.pts_programados} · Ejec: ${r.pts_ejecutados} · Falt: ${r.pts_faltantes}`,
        open: () => openTendenciaModal(r.modulo, r.turno, r.valvula, (r.labor || "").toLowerCase().includes("flor"), null, r.estado || "Faltante", "fase1", r),
      });
    });
    (f1.sobrante || []).forEach((r) => {
      f1AllInc.push({
        _tipo: "sobrante",
        tipoLbl: "Sobrante",
        fecha: r.fechas || r.dia || "",
        modulo: r.modulo,
        turno: r.turno,
        valvula: r.valvula,
        variedad: r.variedad || "",
        labor: r.labor || "",
        dni: "",
        evaluador: r.evaluadores || "",
        detalle: `Prog: ${r.pts_programados} · Ejec: ${r.pts_ejecutados} · Exc: +${r.excedente}`,
        open: () => openTendenciaModal(r.modulo, r.turno, r.valvula, (r.labor || "").toLowerCase().includes("flor"), r.row_ids?.[0] ?? null, "Sobrante", "fase1", r),
      });
    });
    (ubicVarFutList || []).forEach((r) => {
      f1AllInc.push({
        _tipo: "ubic",
        tipoLbl: r.tipo_incidencia || "Ubicación / Variedad",
        fecha: r.fecha || "",
        modulo: r.modulo,
        turno: r.turno,
        valvula: r.valvula,
        variedad: r.variedad || "",
        labor: r.labor || "",
        dni: r.dni || "",
        evaluador: r.nombres || "",
        detalle: r.detalle || "",
        open: () => openTendenciaModal(r.modulo, r.turno, r.valvula, (r.labor || "").toLowerCase().includes("flor"), r.row_id ?? null, r.tipo_incidencia, "fase1", r),
      });
    });
    (f1.fuera_fecha || []).forEach((r) => {
      f1AllInc.push({
        _tipo: "ff",
        tipoLbl: "Fuera de Fecha",
        fecha: r.fecha_eval || "",
        modulo: r.modulo,
        turno: r.turno,
        valvula: r.valvula,
        variedad: r.variedad || "",
        labor: r.labor || "",
        dni: r.dni || "",
        evaluador: r.nombres || "",
        detalle: `${r.motivo || ""} (${r.retraso_txt || ""})`,
        open: () => openTendenciaModal(r.modulo, r.turno, r.valvula, (r.labor || "").toLowerCase().includes("flor"), r.row_id ?? null, "Fuera de Fecha", "fase1", r),
      });
    });

    let f1DetTipo = "todos";
    let f1DetEval = null; // { dni, evaluador }

    const renderF1ResDetalle = () => {
      const chipsHost = document.getElementById("f1_res_det_chips");
      const evalChipHost = document.getElementById("f1_res_det_eval_chip");
      const detHost = document.getElementById("f1_res_det_tbl");
      if (!detHost) return;

      const byEval = f1DetEval
        ? f1AllInc.filter((it) => {
            const dMatch = f1DetEval.dni && it.dni && it.dni.trim() === f1DetEval.dni.trim();
            const nMatch = f1DetEval.evaluador && it.evaluador.toLowerCase().includes(f1DetEval.evaluador.toLowerCase());
            return dMatch || nMatch;
          })
        : f1AllInc;

      if (evalChipHost) {
        evalChipHost.innerHTML = f1DetEval
          ? `<span class="rust-pill sev-media" style="cursor:pointer;" id="btn_clear_f1_res_eval" title="Clic para ver todos">${esc(f1DetEval.evaluador)} ×</span>`
          : "";
        const clr = document.getElementById("btn_clear_f1_res_eval");
        if (clr) {
          clr.onclick = () => {
            f1DetEval = null;
            renderF1ResDetalle();
          };
        }
      }

      const cnts = {
        todos: byEval.length,
        faltante: byEval.filter((x) => x._tipo === "faltante").length,
        sobrante: byEval.filter((x) => x._tipo === "sobrante").length,
        ubic: byEval.filter((x) => x._tipo === "ubic").length,
        ff: byEval.filter((x) => x._tipo === "ff").length,
      };
      if (chipsHost) {
        const defs = [
          ["todos", "Todos", cnts.todos],
          ["faltante", "Faltantes / Sec.", cnts.faltante],
          ["sobrante", "Sobrantes", cnts.sobrante],
          ["ubic", "Ubic. / Var. / Futuro", cnts.ubic],
          ["ff", "Fuera Fecha", cnts.ff],
        ];
        chipsHost.innerHTML = defs
          .map(
            ([k, lbl, n]) =>
              `<button type="button" class="rust-subtab-btn ${f1DetTipo === k ? "is-active" : ""}" data-f1-det-tipo="${k}" style="padding:3px 9px;font-size:11px;">${lbl} <span class="rust-subtab-count">${n}</span></button>`
          )
          .join("");
        chipsHost.querySelectorAll("[data-f1-det-tipo]").forEach((b) => {
          b.onclick = () => {
            f1DetTipo = b.dataset.f1DetTipo;
            renderF1ResDetalle();
          };
        });
      }

      const filtered = f1DetTipo === "todos" ? byEval : byEval.filter((x) => x._tipo === f1DetTipo);
      renderGenericTable(detHost, {
        exportName: "fase1_resumen_detalle_corregible",
        headers: ["Tipo Error", "Fecha", "Mód", "Tur", "Válv", "Variedad", "Labor", "Evaluador", "Detalle"],
        rows: filtered.map((it) => [
          { __html: sevPill(it.tipoLbl) },
          it.fecha,
          it.modulo,
          it.turno,
          it.valvula,
          it.variedad || "—",
          it.labor,
          it.evaluador || it.dni || "—",
          it.detalle,
        ]),
        rawItems: filtered,
        onRowClick: (it) => it.open(),
      });
    };

    const headersF1 = ["DNI", "Evaluador", "Líder Módulo", "Módulos", "Faltantes", "Sobrantes", "Fuera Fecha", "Ubic. / Futuro", "Total Incidencias"];
    const rowsF1 = f1.resumen_f1.map((r) => [
      r.dni, r.evaluador, r.lider_modulo || "—", r.modulos, r.faltantes, r.sobrantes,
      r.fuera_fecha, r.valv_sin_prog, r.total_incidencias,
    ]);
    renderGenericTable(document.getElementById("f1_res_tbl"), {
      exportName: "fase1_resumen_evaluadores",
      headers: headersF1,
      rows: rowsF1,
      rawItems: f1.resumen_f1,
      onRowClick: (r) => {
        f1DetEval = { dni: r.dni, evaluador: r.evaluador };
        renderF1ResDetalle();
        document.getElementById("f1_res_det_tbl")?.scrollIntoView({ behavior: "smooth", block: "nearest" });
      },
    });
    renderF1ResDetalle();
    renderGenericTable(document.getElementById("f1_res_lider_tbl"), {
      exportName: "fase1_resumen_lideres",
      headers: ["Líder de Módulo", "Motivo", "Válvula", "Fecha", "Evaluador", "Programado", "Pts Conteo", "Pts Fases", "Total"],
      rows: liderRows.map((g) => [
        g.lid, { __html: sevPill(g.motivo) }, g.valv, g.fecha, g.eval, g.prog, g.fl, g.fa, g.fl + g.fa,
      ]),
    });
    document.getElementById("btn_exp_img_f1").onclick = () =>
      openExportErroresPngModal({
        fase: "fase1",
        semana: filters.semana,
        f1,
      });
  }
}

/* ---------- VISTA 2: AUDITORÍA DETALLADA (FASE 2 — PARIDAD 1:1 CONTEO R) ---------- */
async function renderAuditoriaDetallada() {
  const filters = getFilters();
  const body = document.getElementById("main_tab_body");
  body.innerHTML = `<div id="f2_subbar"></div><div id="f2_table_slot"></div>`;
  const subbar = document.getElementById("f2_subbar");
  const slot = document.getElementById("f2_table_slot");

  // Agrupar Error de Digitación por válvula (paridad con `agrupar_digitacion_por_valvula` en Conteo R)
  const agruparDigPorValvula = (list) => {
    const map = new Map();
    const sevRank = (s) => (s === "Alta (Error)" || s === "Crítica" ? 0 : s === "Media" ? 1 : s === "Observación" ? 2 : 3);
    (list || []).forEach((r) => {
      const k = `${r.semana}|${r.modulo}|${r.turno}|${r.valvula}|${r.variedad}`;
      if (!map.has(k)) {
        map.set(k, { ...r, _ptos: new Set([r.punto]), _orgVals: [r.org_por_planta], _rows: [r] });
      } else {
        const g = map.get(k);
        g._ptos.add(r.punto);
        g._orgVals.push(r.org_por_planta);
        g._rows.push(r);
        if (sevRank(r.severidad) < sevRank(g.severidad)) {
          g.severidad = r.severidad;
          g.detalle = r.detalle;
        }
      }
    });
    return [...map.values()].map((g) => {
      const ptosSorted = [...g._ptos].sort((a, b) => a - b);
      // Elegir como fila foco el punto más alejado de la mediana (para abrir el modal directo en el punto atípico)
      const sortedO = [...g._orgVals].sort((a, b) => a - b);
      const medO = sortedO[Math.floor(sortedO.length / 2)] || 0;
      let focusR = g._rows[0];
      let bestD = -1;
      g._rows.forEach((rr) => {
        const d = Math.abs((rr.org_por_planta || 0) - medO);
        if (d > bestD) { bestD = d; focusR = rr; }
      });
      const promOrg = Math.round((g._orgVals.reduce((a, b) => a + b, 0) / Math.max(1, g._orgVals.length)) * 10) / 10;
      return {
        ...focusR,
        severidad: g.severidad,
        detalle: g.detalle,
        org_por_planta: promOrg,
        _ptos_txt: ptosSorted.map((p) => `P${p}`).join(", "),
        _all_row_ids: g._rows.map((rr) => rr.row_id).filter(Boolean),
      };
    });
  };

  // Agrupar Plantas (Rango Censo + Dispersión Plantas Prod./No Prod.) por (Semana, Módulo, Turno, Válvula, Variedad)
  const agruparPlantasPorValvula = (list) => {
    const map = new Map();
    const sevRank = (s) => (s === "Alta (Error)" || s === "Crítica" ? 0 : s === "Media" ? 1 : 2);
    (list || []).forEach((r) => {
      const k = `${r.semana}|${r.modulo}|${r.turno}|${r.valvula}|${r.variedad}`;
      if (!map.has(k)) {
        map.set(k, { ...r, _rows: [r] });
      } else {
        const g = map.get(k);
        g._rows.push(r);
        if (sevRank(r.severidad) < sevRank(g.severidad)) g.severidad = r.severidad;
      }
    });
    return [...map.values()]
      .map((g) => {
        const sorted = [...g._rows].sort((a, b) => (a.punto || 0) - (b.punto || 0));
        const worst = [...sorted].sort((a, b) => {
          const sa = sevRank(a.severidad), sb = sevRank(b.severidad);
          if (sa !== sb) return sa - sb;
          return Math.abs(b.desviacion || 0) - Math.abs(a.desviacion || 0);
        })[0] || sorted[0];
        const ptosTxt = sorted.map((x) => `P${x.punto}`).join(", ");
        const totalsTxt = sorted.map((x) => `${x.suma_plantas}`).join(" | ");
        const tiposSet = new Set();
        sorted.forEach((x) => {
          const ta = String(x.tipo_alerta || "");
          if (ta.includes("Rango Censo")) tiposSet.add("Rango Censo");
          if (ta.includes("Plantas Productivas")) tiposSet.add("Plantas Productivas");
          if (ta.includes("Plantas No Productivas")) tiposSet.add("Plantas No Productivas");
        });
        const tiposArr = [...tiposSet];
        const hasCenso = tiposSet.has("Rango Censo");
        const censoParts = sorted
          .filter((x) => String(x.tipo_alerta || "").includes("Rango Censo"))
          .map((x) => `P${x.punto}: ${x.suma_plantas} (${x.desviacion > 0 ? "+" : ""}${x.desviacion})`)
          .join(" | ");
        const dispSample = sorted.find((x) => {
          const dl = String(x.detalle || "");
          return dl.includes("Mucha diferencia entre puntos") || dl.includes("Diferencia entre puntos") || dl.includes("Dispersión");
        })?.detalle || "";
        const dispOnly = dispSample.includes("Diferencia entre puntos")
          ? dispSample.slice(dispSample.indexOf("Diferencia entre puntos"))
          : dispSample.includes("Mucha diferencia entre puntos")
          ? dispSample.slice(dispSample.indexOf("Mucha diferencia entre puntos"))
          : dispSample.includes("Dispersión")
          ? dispSample.slice(dispSample.indexOf("Dispersión"))
          : "";
        let detFinal = worst.detalle;
        if (hasCenso && dispOnly) {
          detFinal = `Censo [${worst.min_censo}–${worst.max_censo}]: ${censoParts} ; ${dispOnly}`;
        } else if (hasCenso) {
          detFinal = `${censoParts} · Censo [${worst.min_censo} – ${worst.max_censo}]`;
        } else if (dispOnly) {
          detFinal = dispOnly;
        }
        return {
          ...worst,
          severidad: g.severidad,
          tipo_alerta: tiposArr.join(", ") || worst.tipo_alerta || "Plantas",
          _tipos_arr: tiposArr.length ? tiposArr : ["Plantas"],
          _ptos_txt: ptosTxt,
          _totales_txt: totalsTxt,
          _all_row_ids: sorted.map((x) => x.row_id).filter(Boolean),
          detalle: detFinal,
        };
      })
      .sort((a, b) => {
        const sa = sevRank(a.severidad), sb = sevRank(b.severidad);
        if (sa !== sb) return sa - sb;
        return Math.abs(b.desviacion || 0) - Math.abs(a.desviacion || 0);
      });
  };

  // Actualizar contadores de errores en Conteo (Flores), Fase (Fases) y Resumen de Errores (agrupados por válvula)
  const [f2FlAll, f2FaAll] = await Promise.all([
    invoke("get_auditoria_f2", { filters, labor: "Conteo de Flores" }),
    invoke("get_auditoria_f2", { filters, labor: "Conteo de Fases" }),
  ]);
  const digFlGrp = agruparDigPorValvula(f2FlAll.digitacion);
  const digFaGrp = agruparDigPorValvula(f2FaAll.digitacion);
  const ptFaGrp = agruparPlantasPorValvula(f2FaAll.plantas_totales);
  const nErrFl = digFlGrp.length + f2FlAll.mala_eval.length + f2FlAll.duplicidad.length + (f2FlAll.concurrencia?.length || 0);
  const nErrFa = digFaGrp.length + f2FaAll.mala_eval.length + f2FaAll.duplicidad.length + ptFaGrp.length + (f2FaAll.concurrencia?.length || 0) + (f2FaAll.cosechables_no_prog?.length || 0);
  const bFl = document.getElementById("badge_f2_flores");
  const bFa = document.getElementById("badge_f2_fases");
  const bRes = document.getElementById("badge_f2_resumen");
  if (bFl) bFl.textContent = String(nErrFl);
  if (bFa) bFa.textContent = String(nErrFa);
  if (bRes) bRes.textContent = String(nErrFl + nErrFa);

  if (STATE.auditSeg === "flores" || STATE.auditSeg === "fases") {
    const esFlores = STATE.auditSeg === "flores";
    const laborStr = esFlores ? "Conteo de Flores" : "Conteo de Fases";
    const f2 = esFlores ? f2FlAll : f2FaAll;
    const digGrp = esFlores ? digFlGrp : digFaGrp;
    const kpisAdj = (f2.kpis || []).map((kp) =>
      kp.label === "Digitación"
        ? { ...kp, value: String(digGrp.length) }
        : kp.label === "Plantas"
        ? { ...kp, value: String(ptFaGrp.length) }
        : kp
    );
    renderKpis(kpisAdj);
    STATE.lastUmbrales = f2.umbrales_dispersion || [];

    if (esFlores && (STATE.valSubF2 === "plantas_totales" || STATE.valSubF2 === "cosechables")) {
      STATE.valSubF2 = "digitacion";
    }
    const plantasList = esFlores ? [] : ptFaGrp;
    const concList = f2.concurrencia || [];
    const cosechList = f2.cosechables_no_prog || [];
    const cosechCfgN = f2.cosechables_config_count || 0;
    subbar.innerHTML = `<div class="rust-subtabs">
      <button class="rust-subtab-btn ${STATE.valSubF2 === "datos" ? "is-active" : ""}" data-f2="datos">Datos (BD)</button>
      <button class="rust-subtab-btn ${STATE.valSubF2 === "digitacion" ? "is-active" : ""}" data-f2="digitacion">Error de Digitación <span class="rust-subtab-count">${digGrp.length}</span></button>
      <button class="rust-subtab-btn ${STATE.valSubF2 === "mala_eval" ? "is-active" : ""}" data-f2="mala_eval">Mala Evaluación <span class="rust-subtab-count">${f2.mala_eval.length}</span></button>
      <button class="rust-subtab-btn ${STATE.valSubF2 === "duplicidad" ? "is-active" : ""}" data-f2="duplicidad">Duplicidad <span class="rust-subtab-count">${f2.duplicidad.length}</span></button>
      ${!esFlores ? `<button class="rust-subtab-btn ${STATE.valSubF2 === "plantas_totales" ? "is-active" : ""}" data-f2="plantas_totales">Plantas <span class="rust-subtab-count">${plantasList.length}</span></button>` : ""}
      <button class="rust-subtab-btn ${STATE.valSubF2 === "concurrencia" ? "is-active" : ""}" data-f2="concurrencia">Concurrencia <span class="rust-subtab-count">${concList.length}</span></button>
      ${!esFlores ? `<button class="rust-subtab-btn ${STATE.valSubF2 === "cosechables" ? "is-active" : ""}" data-f2="cosechables">Cosechables <span class="rust-subtab-count">${cosechList.length}</span></button>` : ""}
      <div style="margin-left:auto;display:flex;gap:6px;flex-wrap:wrap;">
        ${!esFlores ? `<button id="btn_cfg_cosechables" class="rust-btn-sm rust-btn-primary">Config. Cosechables (${cosechCfgN})</button>` : ""}
        <button id="btn_show_umbrales" class="rust-btn-sm">Umbrales 2026 (P50–P95)</button>
      </div>
    </div>`;

    subbar.querySelectorAll("[data-f2]").forEach((b) => {
      b.onclick = () => { STATE.valSubF2 = b.getAttribute("data-f2"); renderAuditoriaDetallada(); };
    });
    document.getElementById("btn_show_umbrales").onclick = openUmbralesModal;
    const btnCfgCos = document.getElementById("btn_cfg_cosechables");
    if (btnCfgCos) btnCfgCos.onclick = () => openCosechablesProgModal(filters.semana);

    if (STATE.valSubF2 === "datos") {
      const fLab = { ...filters, labor: laborStr };
      const data = await invoke("get_datos_tab", { filters: fLab, page: 1, pageSize: 200, search: null });
      renderGenericTable(slot, {
        exportName: esFlores ? "f2_flores_datos_bd" : "f2_fases_datos_bd",
        headers: esFlores
          ? ["Semana", "Fecha", "DNI", "Evaluador", "Mód", "Tur", "Válv", "Variedad", "Pto", "Bot.", "Flor", "Yem.", "Mues.", "Tot.Órg", "Observación"]
          : ["Semana", "Fecha", "DNI", "Evaluador", "Mód", "Tur", "Válv", "Variedad", "Pto", "B.Peq", "B.Ver", "F1", "F2", "Cre.", "Mad.", "Cos.", "Mues.", "Tot.Órg", "P.Prod", "P.NoPr", "Tot.Pl", "Observación"],
        rows: data.rows.map((r) =>
          esFlores
            ? [
                r.Semana || "", r.Fecha || "", r.DNI || "", r.Nombres || "", r.Modulo || "",
                r.Turno ?? "", r.Valvula ?? "", r.VARIEDAD || "", r.Punto ?? "",
                r["Botones Florales"] ?? 0, r.Flores ?? 0, r["Yemas Hinchadas"] ?? 0,
                r.Muestra ?? "", r["TOTAL ORGANOS"] ?? "", r["Observación"] || "",
              ]
            : [
                r.Semana || "", r.Fecha || "", r.DNI || "", r.Nombres || "", r.Modulo || "",
                r.Turno ?? "", r.Valvula ?? "", r.VARIEDAD || "", r.Punto ?? "",
                r["Bayas Pequeñas"] ?? 0, r["Bayas Grandes Verdes"] ?? 0, r["Fase 1"] ?? 0,
                r["Fase 2"] ?? 0, r["Bayas Cremas"] ?? 0, r["Bayas Maduras"] ?? 0,
                r["Bayas Cosechables"] ?? 0, r.Muestra ?? "", r["TOTAL ORGANOS"] ?? "",
                r["Plantas Productivas"] ?? 0, r["Plantas No Productivas"] ?? 0,
                (Number(r["Plantas Productivas"] ?? 0) + Number(r["Plantas No Productivas"] ?? 0)),
                r["Observación"] || "",
              ]
        ),
        rawItems: data.rows,
        onRowClick: (r) => openTendenciaModal(r.Modulo || "", Number(r.Turno || 0), Number(r.Valvula || 0), esFlores, r.row_id, "Edición Fase 2"),
      });
    } else if (STATE.valSubF2 === "digitacion") {
      const extraerFasesDig = (det) => {
        const s = String(det || "");
        const low = s.toLowerCase();
        const hits = [];
        const checks = [
          ["Plantas Productivas", /plantas productivas/i],
          ["Plantas No Productivas", /plantas no productivas/i],
          ["Botones Florales", /botones florales/i],
          ["Flores", /\bflores\b/i],
          ["Yemas Hinchadas", /yemas hinchadas/i],
          ["Bayas Pequeñas", /bayas peque[ñn]as/i],
          ["Bayas Grandes Verdes", /bayas grandes/i],
          ["Fase 1", /fase 1/i],
          ["Fase 2", /fase 2/i],
          ["Bayas Cremas", /bayas cremas/i],
          ["Bayas Maduras", /bayas maduras/i],
          ["Bayas Cosechables", /cosechable/i],
        ];
        checks.forEach(([lbl, re]) => { if (re.test(s)) hits.push(lbl); });
        if (hits.length) return hits;
        if (low.includes("dato vacío")) return ["Dato Vacío"];
        if (low.includes("dni")) return ["DNI Inválido"];
        if (low.includes("total de plantas en 0")) return ["Total Plantas = 0"];
        if (low.includes("total órganos = 0") || low.includes("sin órganos")) return ["Total Órganos = 0"];
        if (low.includes("atípico extremo")) return ["Valor Atípico Extremo"];
        return ["Otro"];
      };

      const digEnriched = digGrp.map((r) => {
        const fasesArr = extraerFasesDig(r.detalle);
        return { ...r, _fases_err: fasesArr, _fase_err_txt: fasesArr.join(", ") };
      });

      const faseCounts = new Map();
      digEnriched.forEach((r) => {
        r._fases_err.forEach((f) => faseCounts.set(f, (faseCounts.get(f) || 0) + 1));
      });
      const faseKeys = [...faseCounts.keys()].sort((a, b) => (faseCounts.get(b) || 0) - (faseCounts.get(a) || 0));
      if (STATE.digFaseFilter && !faseCounts.has(STATE.digFaseFilter)) {
        STATE.digFaseFilter = "";
      }
      const digFiltered = STATE.digFaseFilter
        ? digEnriched.filter((r) => r._fases_err.includes(STATE.digFaseFilter))
        : digEnriched;

      const filterBarHtml =
        faseKeys.length > 0
          ? `<div style="display:flex;align-items:center;gap:8px;flex-wrap:wrap;padding:10px 18px;background:#f8fafc;border-top:1px solid #eef2f6;border-bottom:1px solid #e2e8f0;">
              <span style="font-size:11px;font-weight:600;color:#64748b;letter-spacing:0.01em;margin-right:4px;">Filtrar por fase / planta:</span>
              <button type="button" data-dig-fase="" style="display:inline-flex;align-items:center;gap:6px;padding:4px 11px;border-radius:999px;font-size:11.5px;font-weight:600;cursor:pointer;border:1px solid ${!STATE.digFaseFilter ? "#1e293b" : "#cbd5e1"};background:${!STATE.digFaseFilter ? "#1e293b" : "#ffffff"};color:${!STATE.digFaseFilter ? "#ffffff" : "#334155"};transition:all .15s;">
                <span>Todos</span>
                <span style="font-size:10.5px;padding:0 6px;border-radius:999px;background:${!STATE.digFaseFilter ? "rgba(255,255,255,.2)" : "#f1f5f9"};color:${!STATE.digFaseFilter ? "#fff" : "#475569"};">${digEnriched.length}</span>
              </button>
              ${faseKeys
                .map((fk) => {
                  const act = STATE.digFaseFilter === fk;
                  return `<button type="button" data-dig-fase="${esc(fk)}" style="display:inline-flex;align-items:center;gap:6px;padding:4px 11px;border-radius:999px;font-size:11.5px;font-weight:600;cursor:pointer;border:1px solid ${act ? "#2563eb" : "#cbd5e1"};background:${act ? "#eff6ff" : "#ffffff"};color:${act ? "#1d4ed8" : "#334155"};transition:all .15s;">
                    <span>${esc(fk)}</span>
                    <span style="font-size:10.5px;padding:0 6px;border-radius:999px;background:${act ? "#dbeafe" : "#f1f5f9"};color:${act ? "#1d4ed8" : "#475569"};">${faseCounts.get(fk)}</span>
                  </button>`;
                })
                .join("")}
            </div>`
          : "";

      slot.innerHTML = `${filterBarHtml}<div id="dig_tbl_inner"></div>`;
      slot.querySelectorAll("[data-dig-fase]").forEach((btn) => {
        btn.onclick = () => {
          STATE.digFaseFilter = btn.getAttribute("data-dig-fase") || "";
          renderAuditoriaDetallada();
        };
      });
      const innerSlot = document.getElementById("dig_tbl_inner") || slot;
      renderGenericTable(innerSlot, {
        exportName: esFlores ? "f2_flores_digitacion" : "f2_fases_digitacion",
        headers: ["Semana", "Fecha", "Mód", "Tur", "Válv", "Ptos", "Variedad", "DNI", "Evaluador", "Fase / Planta", "Severidad", "Detalle"],
        rows: digFiltered.map((r) => [
          r.semana, r.fecha, r.modulo, r.turno, r.valvula, r._ptos_txt || `P${r.punto}`, r.variedad,
          r.dni, r.nombres, r._fase_err_txt, { __html: sevPill(r.severidad) }, r.detalle,
        ]),
        rawItems: digFiltered,
        onRowClick: (r) => openTendenciaModal(r.modulo, r.turno, r.valvula, esFlores, r.row_id, "Digitación", "fase2", r),
        bulkValidate: {
          getEntries: (picked) =>
            picked.map((r) => ({
              tipo: "Digitación",
              rowIds: r._all_row_ids?.length ? r._all_row_ids : [r.row_id],
            })),
        },
      });
    } else if (STATE.valSubF2 === "mala_eval") {
      renderGenericTable(slot, {
        exportName: esFlores ? "f2_flores_mala_eval" : "f2_fases_mala_eval",
        headers: ["Semana", "Fecha", "Mód", "Tur", "Válv", "Variedad", "Evaluador", "Ptos", "Prom.Act", "Prom.Ant", "Var%", "Pares%", "Exceso", "Severidad", "Detalle"],
        rows: f2.mala_eval.map((r) => [
          r.semana, r.fecha, r.modulo, r.turno, r.valvula, r.variedad, r.nombres,
          r.detalle_puntos, r.prom_actual, r.prom_anterior, `${r.var_pct}%`, `${r.peer_med_pct}%`,
          `${r.exceso_pct} pp`, { __html: sevPill(r.severidad) }, r.detalle,
        ]),
        rawItems: f2.mala_eval,
        onRowClick: (r) => openTendenciaModal(r.modulo, r.turno, r.valvula, esFlores, r.row_ids[0], "Mala Evaluación", "fase2", r),
        bulkValidate: {
          getEntries: (picked) => picked.map((r) => ({ tipo: "Mala Evaluación", rowIds: r.row_ids || [] })),
        },
      });
    } else if (STATE.valSubF2 === "plantas_totales") {
      const ptCounts = new Map();
      plantasList.forEach((r) => {
        (r._tipos_arr || ["Plantas"]).forEach((t) => ptCounts.set(t, (ptCounts.get(t) || 0) + 1));
      });
      const ptKeys = ["Rango Censo", "Plantas Productivas", "Plantas No Productivas"].filter((k) => ptCounts.has(k));
      if (STATE.plantasTipoFilter && !ptCounts.has(STATE.plantasTipoFilter)) {
        STATE.plantasTipoFilter = "";
      }
      const ptFiltered = STATE.plantasTipoFilter
        ? plantasList.filter((r) => (r._tipos_arr || []).includes(STATE.plantasTipoFilter))
        : plantasList;

      const ptFilterHtml =
        ptKeys.length > 0
          ? `<div style="display:flex;align-items:center;gap:8px;flex-wrap:wrap;padding:10px 18px;background:#f8fafc;border-top:1px solid #eef2f6;border-bottom:1px solid #e2e8f0;">
              <span style="font-size:11px;font-weight:600;color:#64748b;letter-spacing:0.01em;margin-right:4px;">Filtrar tipo de alerta:</span>
              <button type="button" data-pt-tipo="" style="display:inline-flex;align-items:center;gap:6px;padding:4px 11px;border-radius:999px;font-size:11.5px;font-weight:600;cursor:pointer;border:1px solid ${!STATE.plantasTipoFilter ? "#1e293b" : "#cbd5e1"};background:${!STATE.plantasTipoFilter ? "#1e293b" : "#ffffff"};color:${!STATE.plantasTipoFilter ? "#ffffff" : "#334155"};transition:all .15s;">
                <span>Todos</span>
                <span style="font-size:10.5px;padding:0 6px;border-radius:999px;background:${!STATE.plantasTipoFilter ? "rgba(255,255,255,.2)" : "#f1f5f9"};color:${!STATE.plantasTipoFilter ? "#fff" : "#475569"};">${plantasList.length}</span>
              </button>
              ${ptKeys
                .map((tk) => {
                  const act = STATE.plantasTipoFilter === tk;
                  return `<button type="button" data-pt-tipo="${esc(tk)}" style="display:inline-flex;align-items:center;gap:6px;padding:4px 11px;border-radius:999px;font-size:11.5px;font-weight:600;cursor:pointer;border:1px solid ${act ? "#2563eb" : "#cbd5e1"};background:${act ? "#eff6ff" : "#ffffff"};color:${act ? "#1d4ed8" : "#334155"};transition:all .15s;">
                    <span>${esc(tk)}</span>
                    <span style="font-size:10.5px;padding:0 6px;border-radius:999px;background:${act ? "#dbeafe" : "#f1f5f9"};color:${act ? "#1d4ed8" : "#475569"};">${ptCounts.get(tk)}</span>
                  </button>`;
                })
                .join("")}
            </div>`
          : "";

      slot.innerHTML = `${ptFilterHtml}<div id="pt_tbl_inner"></div>`;
      slot.querySelectorAll("[data-pt-tipo]").forEach((btn) => {
        btn.onclick = () => {
          STATE.plantasTipoFilter = btn.getAttribute("data-pt-tipo") || "";
          renderAuditoriaDetallada();
        };
      });
      const ptInner = document.getElementById("pt_tbl_inner") || slot;
      renderGenericTable(ptInner, {
        exportName: "f2_fases_plantas",
        headers: ["Semana", "Fecha", "Mód", "Tur", "Válv", "Variedad", "Ptos", "DNI", "Evaluador", "Tipo Alerta", "Total Pl. (Ptos)", "Rango Censo", "Severidad", "Detalle"],
        rows: ptFiltered.map((r) => [
          r.semana, r.fecha, r.modulo, r.turno, r.valvula, r.variedad, r._ptos_txt || `P${r.punto}`, r.dni, r.nombres,
          r.tipo_alerta || "Plantas", r._totales_txt || r.suma_plantas,
          r.max_censo > 0 ? `${r.min_censo} – ${r.max_censo}` : "—",
          { __html: sevPill(r.severidad) }, r.detalle,
        ]),
        rawItems: ptFiltered,
        onRowClick: (r) => openTendenciaModal(r.modulo, r.turno, r.valvula, false, r.row_id, "Plantas", "fase2", r),
        bulkValidate: {
          getEntries: (picked) =>
            picked.map((r) => ({
              tipo: "Plantas",
              rowIds: r._all_row_ids?.length ? r._all_row_ids : [r.row_id],
            })),
        },
      });
    } else if (STATE.valSubF2 === "cosechables") {
      renderGenericTable(slot, {
        exportName: "f2_fases_cosechables_no_prog",
        headers: ["Semana", "Día", "Fecha", "Mód", "Tur", "Válv", "Variedad", "Pto", "DNI", "Evaluador", "B. Cosech.", "Severidad", "Detalle"],
        rows: cosechList.map((r) => [
          r.semana, r.dia, r.fecha, r.modulo, r.turno, r.valvula, r.variedad, `P${r.punto}`,
          r.dni, r.nombres, r.bayas_cosechables, { __html: sevPill(r.severidad) }, r.detalle,
        ]),
        rawItems: cosechList,
        onRowClick: (r) => openTendenciaModal(r.modulo, r.turno, r.valvula, false, r.row_id, "Bayas Cosechables No Programadas", "fase2", r),
        bulkValidate: {
          getEntries: (picked) =>
            picked.map((r) => ({ tipo: "Bayas Cosechables No Programadas", rowIds: [r.row_id] })),
        },
      });
    } else if (STATE.valSubF2 === "concurrencia") {
      renderGenericTable(slot, {
        exportName: esFlores ? "f2_flores_concurrencia" : "f2_fases_concurrencia",
        headers: ["Semana", "Fecha", "Mód", "DNI", "Evaluador", "Fase / Estadio", "Valor Rep.", "Válvulas", "Ptos", "Severidad", "Válvulas Afectadas"],
        rows: concList.map((r) => [
          r.semana, r.fecha, r.modulo, r.dni, r.nombres, r.estadio,
          r.valor_repetido, `${r.n_valvulas} válv.`, r.n_puntos,
          { __html: sevPill(r.severidad) }, r.valvulas_detalle,
        ]),
        rawItems: concList,
        onRowClick: (r) => openTendenciaModal(r.first_modulo, r.first_turno, r.first_valvula, esFlores, r.first_row_id, "Concurrencia de Datos", "fase2", r),
        bulkValidate: {
          getEntries: (picked) =>
            picked.map((r) => ({ tipo: "Concurrencia de Datos", rowIds: r.row_ids || [r.first_row_id] })),
        },
      });
    } else {
      renderGenericTable(slot, {
        exportName: esFlores ? "f2_flores_duplicidad" : "f2_fases_duplicidad",
        headers: ["Semana", "Fecha", "Mód", "Tur", "Válv", "Variedad", "Pto", "DNI", "Evaluador", "Tot.Órg", "Rep.", "Severidad", "Dictamen", "Acción"],
        rows: f2.duplicidad.map((r) => [
          r.semana, r.fecha, r.modulo, r.turno, r.valvula, r.variedad || "", r.punto, r.dni, r.nombres,
          r.total_organos, r.repeticiones, { __html: sevPill(r.severidad) }, r.dictamen, r.accion_requerida,
        ]),
        rawItems: f2.duplicidad,
        onRowClick: (r) => openTendenciaModal(r.modulo, r.turno, r.valvula, esFlores, r.row_id, "Duplicidad", "fase2", r),
      });
    }
  } else if (STATE.auditSeg === "evaluadores") {
    const [ev, papelera] = await Promise.all([
      invoke("get_evaluadores", { filters }),
      invoke("get_papelera_borrados", { semana: filters.semana ?? null }).catch(() => []),
    ]);
    renderKpis(ev.kpis);
    subbar.innerHTML = `<div class="rust-subtabs">
      <button class="rust-subtab-btn ${STATE.valSubEv === "resumen" ? "is-active" : ""}" data-ev="resumen">Consolidado de Errores <span class="rust-subtab-count">${ev.resumen.length}</span></button>
      <button class="rust-subtab-btn ${STATE.valSubEv === "registro_originales" ? "is-active" : ""}" data-ev="registro_originales">Registro de Errores Originales <span class="rust-subtab-count">${ev.registro_originales.length}</span></button>
      <button class="rust-subtab-btn ${STATE.valSubEv === "papelera" ? "is-active" : ""}" data-ev="papelera">Borrados / Papelera <span class="rust-subtab-count">${papelera.length}</span></button>
      <button class="rust-subtab-btn ${STATE.valSubEv === "ranking" ? "is-active" : ""}" data-ev="ranking">Ranking de Productividad <span class="rust-subtab-count">${ev.ranking.length}</span></button>
      <div style="margin-left:auto;display:flex;gap:6px;flex-wrap:wrap;">
        <button type="button" id="btn_exp_ev_png" class="rust-btn-sm">Exportar imagen</button>
        <button type="button" id="btn_exp_ev_xlsx" class="rust-btn-sm rust-btn-primary">Exportar Excel completo</button>
      </div>
    </div>`;
    subbar.querySelectorAll("[data-ev]").forEach((b) => {
      b.onclick = () => { STATE.valSubEv = b.getAttribute("data-ev"); renderAuditoriaDetallada(); };
    });
    const btnEvPng = document.getElementById("btn_exp_ev_png");
    if (btnEvPng) {
      btnEvPng.onclick = () =>
        openExportErroresPngModal({
          fase: "evaluadores",
          semana: filters.semana,
          evData: ev,
        });
    }
    const btnEvXlsx = document.getElementById("btn_exp_ev_xlsx");
    if (btnEvXlsx) {
      btnEvXlsx.onclick = async () => {
        btnEvXlsx.disabled = true;
        btnEvXlsx.textContent = "Exportando...";
        try {
          const savedPath = await invoke("exportar_reporte_evaluadores_xlsx", { filters });
          if (savedPath) toast("Reporte Excel guardado (3 hojas): " + savedPath, "success");
        } catch (err) {
          toast("Error exportando Excel: " + err, "error");
        } finally {
          btnEvXlsx.disabled = false;
          btnEvXlsx.textContent = "Exportar Excel completo";
        }
      };
    }

    if (STATE.valSubEv === "resumen") {
      renderGenericTable(slot, {
        exportName: "evaluadores_consolidado",
        headers: ["DNI", "Evaluador", "Módulos", "Ptos Eval.", "Tot. Órganos", "Dig.", "Mala Eval.", "Dup.", "Plantas", "Conc.", "Cosech.", "Fuera Fecha", "Falt./Sec.", "Ubic./Envío", "Total Err.", "Tasa%", "Estado"],
        rows: ev.resumen.map((r) => [
          r.dni, r.evaluador, r.modulos, r.puntos_evaluados, r.total_organos, r.err_digitacion,
          r.err_mala_eval, r.err_duplicidad, r.err_plantas_totales ?? 0, r.err_concurrencia ?? 0, r.err_cosechables ?? 0, r.err_fuera_fecha, r.err_faltante ?? 0, r.err_ubicacion ?? 0,
          r.total_errores, `${r.tasa_error_pct}%`, { __html: sevPill(r.estado) },
        ]),
        rawItems: ev.resumen,
        onRowClick: (r) => openEvaluadorDetalleModal(r, ev, filters),
      });
    } else if (STATE.valSubEv === "registro_originales") {
      renderGenericTable(slot, {
        exportName: "evaluadores_registro_originales",
        headers: ["Fecha Reg.", "Semana", "DNI", "Evaluador", "Mód", "Tur", "Válv", "Pto", "Labor", "Categoría", "Valores Orig.", "Valores Corr.", "Estado"],
        rows: ev.registro_originales.map((r) => [
          r.Fecha_Hora_Registro, r.Semana, r.DNI, r.Nombres, r.Modulo, r.Turno ?? "",
          r.Valvula ?? "", r.Punto ?? "", r.Labor, r.Categoria_Error, r.Valores_Originales,
          r.Valores_Corregidos, { __html: sevPill(r.Estado_Error) },
        ]),
      });
    } else if (STATE.valSubEv === "papelera") {
      renderGenericTable(slot, {
        exportName: "papelera_borrados",
        headers: ["Fecha Borrado", "Semana", "Fecha Eval.", "Válvula", "Pto", "Labor", "Evaluador", "Tot. Órg.", "Motivo", "Excel", "Acción"],
        rows: papelera.map((b) => {
          const r = b.registro || {};
          const syncHtml = b.sincronizado_excel
            ? `<span class="rust-pill sev-ok">Sincronizado</span>`
            : `<span class="rust-pill sev-media">Pendiente Excel</span>`;
          return [
            b.fecha_borrado,
            r.Semana || "",
            r.Fecha || "",
            `M${r.Modulo || "?"}-T${r.Turno ?? "?"}-V${r.Valvula ?? "?"}`,
            r.Punto ?? "",
            r["Tipo de Evaluación"] || "",
            `${r.Nombres || ""} (${r.DNI || ""})`,
            r["TOTAL ORGANOS"] ?? 0,
            b.motivo || "",
            { __html: syncHtml },
            { __html: `<button type="button" class="rust-btn-sm" data-restore-borrado="${esc(b.id_borrado)}">Restaurar</button>` },
          ];
        }),
        onAfterRender: (el) => {
          el.querySelectorAll("[data-restore-borrado]").forEach((btn) => {
            btn.onclick = async (evClick) => {
              evClick.stopPropagation();
              const id = btn.getAttribute("data-restore-borrado");
              if (!confirm("¿Restaurar este registro eliminado de vuelta a la base de datos? (Luego pulsa 'Guardar en Excel' para reincorporarlo al Excel maestro.)")) return;
              try {
                await invoke("restaurar_borrado", { idBorrado: id });
                toast("Registro restaurado en la base de datos. Pulsa 'Guardar en Excel' para sincronizarlo.", "success");
                await renderAuditoriaDetallada();
              } catch (err) {
                toast("Error restaurando: " + err, "error");
              }
            };
          });
        },
      });
    } else {
      renderGenericTable(slot, {
        exportName: "evaluadores_ranking",
        headers: ["#", "DNI", "Evaluador", "Módulos", "Ptos Flores", "Ptos Fases", "Total Ptos", "Total Órganos", "Prom. Órg/Pto"],
        rows: ev.ranking.map((r) => [
          r.posicion, r.dni, r.evaluador, r.modulos, r.puntos_flores, r.puntos_fases,
          r.total_puntos, r.total_organos, r.prom_organos_pto,
        ]),
        rawItems: ev.ranking,
        onRowClick: (rk) => {
          const match = (ev.resumen || []).find(
            (x) => (rk.dni && x.dni === rk.dni) || x.evaluador === rk.evaluador
          );
          openEvaluadorDetalleModal(
            match || {
              dni: rk.dni,
              evaluador: rk.evaluador,
              modulos: rk.modulos,
              puntos_evaluados: rk.total_puntos,
              total_organos: rk.total_organos,
              total_errores: 0,
              tasa_error_pct: 0,
              estado: "Sin incidencias",
            },
            ev,
            filters
          );
        },
      });
    }
  } else {
    // Resumen de Errores F2 consolidado (Flores + Fases)
    const [f2Fl, f2Fa] = await Promise.all([
      invoke("get_auditoria_f2", { filters, labor: "Conteo de Flores" }),
      invoke("get_auditoria_f2", { filters, labor: "Conteo de Fases" }),
    ]);
    const allRows = [];
    const pushF2 = (f2, lab) => {
      const digGrp = agruparDigPorValvula(f2.digitacion);
      digGrp.forEach((r) =>
        allRows.push({
          lab,
          cat: "Digitación",
          fecha: r.fecha,
          modulo: r.modulo,
          turno: r.turno,
          valvula: r.valvula,
          punto: r._ptos_txt || `P${r.punto}`,
          dni: r.dni,
          nombres: r.nombres,
          sev: r.severidad,
          detalle: r.detalle,
          row_id: r.row_id,
          esFlores: lab === "Conteo de Flores",
          origRow: r,
        })
      );
      f2.mala_eval.forEach((r) =>
        allRows.push({
          lab,
          cat: "Mala Evaluación",
          fecha: r.fecha,
          modulo: r.modulo,
          turno: r.turno,
          valvula: r.valvula,
          punto: r.detalle_puntos,
          dni: r.dni,
          nombres: r.nombres,
          sev: r.severidad,
          detalle: r.detalle,
          row_id: r.row_ids?.[0],
          esFlores: lab === "Conteo de Flores",
          origRow: r,
        })
      );
      f2.duplicidad.forEach((r) =>
        allRows.push({
          lab,
          cat: "Duplicidad",
          fecha: r.fecha,
          modulo: r.modulo,
          turno: r.turno,
          valvula: r.valvula,
          punto: `P${r.punto}`,
          dni: r.dni,
          nombres: r.nombres,
          sev: r.severidad,
          detalle: r.dictamen,
          row_id: r.row_id,
          esFlores: lab === "Conteo de Flores",
          origRow: r,
        })
      );
      agruparPlantasPorValvula(f2.plantas_totales || []).forEach((r) =>
        allRows.push({
          lab,
          cat: "Plantas",
          fecha: r.fecha,
          modulo: r.modulo,
          turno: r.turno,
          valvula: r.valvula,
          punto: r._ptos_txt || `P${r.punto}`,
          dni: r.dni,
          nombres: r.nombres,
          sev: r.severidad,
          detalle: r.detalle,
          row_id: r.row_id,
          esFlores: false,
          origRow: r,
        })
      );
      (f2.concurrencia || []).forEach((r) =>
        allRows.push({
          lab,
          cat: "Concurrencia de Datos",
          fecha: r.fecha,
          modulo: r.modulo,
          turno: "—",
          valvula: `${r.n_valvulas} válv.`,
          punto: `${r.n_puntos} ptos`,
          dni: r.dni,
          nombres: r.nombres,
          sev: r.severidad,
          detalle: r.detalle,
          row_id: r.first_row_id,
          esFlores: lab === "Conteo de Flores",
          origRow: r,
        })
      );
      (f2.cosechables_no_prog || []).forEach((r) =>
        allRows.push({
          lab,
          cat: "Bayas Cosechables No Programadas",
          fecha: r.fecha,
          modulo: r.modulo,
          turno: r.turno,
          valvula: r.valvula,
          punto: `P${r.punto}`,
          dni: r.dni,
          nombres: r.nombres,
          sev: r.severidad,
          detalle: r.detalle,
          row_id: r.row_id,
          esFlores: false,
          origRow: r,
        })
      );
    };
    if (STATE.resumenF2Filtro !== "fases") pushF2(f2Fl, "Conteo de Flores");
    if (STATE.resumenF2Filtro !== "flores") pushF2(f2Fa, "Conteo de Fases");

    const nDig = allRows.filter((x) => x.cat === "Digitación").length;
    const nMala = allRows.filter((x) => x.cat === "Mala Evaluación").length;
    const nDup = allRows.filter((x) => x.cat === "Duplicidad").length;
    const nPt = allRows.filter((x) => x.cat === "Plantas").length;
    const nConc = allRows.filter((x) => x.cat === "Concurrencia de Datos").length;
    const nCos = allRows.filter((x) => x.cat === "Bayas Cosechables No Programadas").length;
    renderKpis([
      { label: "Total Errores F2", value: String(allRows.length), sub: "En filtro activo", tone: allRows.length ? "danger" : "success" },
      { label: "Digitación", value: String(nDig), sub: "Dispersión / formato", tone: nDig ? "danger" : "success" },
      { label: "Mala Evaluación", value: String(nMala), sub: "Exceso vs pares", tone: nMala ? "warn" : "success" },
      { label: "Duplicidad", value: String(nDup), sub: "Matriz 4 reglas ACP", tone: nDup ? "warn" : "success" },
      { label: "Plantas", value: String(nPt), sub: "Censo 2026 / Dispersión Pl.", tone: nPt ? "danger" : "success" },
      { label: "Concurrencia", value: String(nConc), sub: "Mismo valor en >3 válvulas", tone: nConc ? "warn" : "success" },
      { label: "Cosech. No Prog.", value: String(nCos), sub: "Bayas cosechables sin prog.", tone: nCos ? "danger" : "success" },
    ]);

    subbar.innerHTML = `<div class="rust-subtabs">
      <button class="rust-subtab-btn ${STATE.resumenF2Filtro === "todos" ? "is-active" : ""}" data-rf2="todos">Todos</button>
      <button class="rust-subtab-btn ${STATE.resumenF2Filtro === "flores" ? "is-active" : ""}" data-rf2="flores">Conteo (Flores)</button>
      <button class="rust-subtab-btn ${STATE.resumenF2Filtro === "fases" ? "is-active" : ""}" data-rf2="fases">Fases</button>
      <button type="button" id="btn_exp_img_f2" class="rust-btn-sm rust-btn-primary" style="margin-left:auto;">Exportar imagen de errores</button>
    </div>`;
    subbar.querySelectorAll("[data-rf2]").forEach((b) => {
      b.onclick = () => { STATE.resumenF2Filtro = b.dataset.rf2; renderAuditoriaDetallada(); };
    });

    const hF2 = ["Labor", "Categoría", "Fecha", "Mód", "Tur", "Válv", "Ptos", "DNI", "Evaluador", "Severidad", "Detalle"];
    document.getElementById("btn_exp_img_f2").onclick = () =>
      openExportErroresPngModal({
        fase: "fase2",
        semana: filters.semana,
        f2Rows: allRows,
      });

    renderGenericTable(slot, {
      exportName: "f2_resumen_errores",
      headers: hF2,
      rows: allRows.map((r) => [
        r.lab, r.cat, r.fecha, r.modulo, r.turno, r.valvula, r.punto, r.dni, r.nombres,
        { __html: sevPill(r.sev) }, r.detalle,
      ]),
      rawItems: allRows,
      onRowClick: (r) =>
        r.cat === "Concurrencia de Datos"
          ? openTendenciaModal(r.origRow.first_modulo, r.origRow.first_turno, r.origRow.first_valvula, r.esFlores, r.origRow.first_row_id, r.cat, "fase2", r.origRow)
          : openTendenciaModal(r.modulo, r.turno, r.valvula, r.esFlores, r.row_id, r.cat, "fase2", r.origRow),
      bulkValidate: {
        canSelect: (r) => r.cat !== "Duplicidad",
        getEntries: (picked) =>
          picked
            .filter((r) => r.cat !== "Duplicidad")
            .map((r) => {
              const o = r.origRow || {};
              const rowIds =
                r.cat === "Digitación" || r.cat === "Plantas" || r.cat === "Plantas Totales"
                  ? o._all_row_ids?.length ? o._all_row_ids : [r.row_id]
                  : r.cat === "Mala Evaluación" || r.cat === "Concurrencia de Datos"
                  ? o.row_ids?.length ? o.row_ids : [r.row_id]
                  : [r.row_id];
              return { tipo: r.cat, rowIds };
            }),
      },
    });
  }
}

async function renderProgramacionTab() {
  const filters = getFilters();
  const data = await invoke("get_programacion_tab", {
    filters,
    page: STATE.page,
    pageSize: STATE.pageSize,
    search: STATE.search || null,
  });
  renderKpis(data.kpis);
  document.getElementById("badge_prog").textContent = data.total_rows.toLocaleString();

  const headers = [
    "Semana", "Hoja", "Mód", "Tur", "Válv", "Variedad", "Labor", "Día Prog.",
    "Fecha Prog.", "Muestra", "Ptos", "DNI", "Trabajador", "Equipo", "Líder", "Origen",
  ];
  const rows = data.rows.map((r) => [
    r.Semana || "", r.Hoja || "", r.Modulo || "", r.Turno ?? "", r.Valvula ?? "",
    r.Variedad || "", r.Labor || "", r.Dia_Programado || "", r.Fecha_Programada || "",
    r.Muestra_Programada || "", r.Puntos_Programados ?? 2, r.DNI_o_Codigo || "",
    r.Trabajador || "", r.Equipo || "", r.Lider_Modulo || "", r.Origen || "",
  ]);

  const totalPages = Math.max(1, Math.ceil(data.total_rows / data.page_size));
  const body = document.getElementById("main_tab_body");
  body.innerHTML = `
    <div class="rust-table-toolbar">
      <input id="prog_search" class="rust-search-input" placeholder="Buscar trabajador, DNI, labor, día, variedad..." value="${esc(STATE.search)}" />
      <span style="font-size:12px;color:#64748b;">${data.total_rows.toLocaleString()} asignaciones</span>
    </div>
    <div id="prog_tbl_slot"></div>
    <div class="rust-pager">
      <span>Página ${data.page} de ${totalPages}</span>
      <div class="rust-pager-btns">
        <button id="pg_prev_p" class="rust-btn-sm" ${data.page <= 1 ? "disabled" : ""}>Anterior</button>
        <button id="pg_next_p" class="rust-btn-sm" ${data.page >= totalPages ? "disabled" : ""}>Siguiente</button>
      </div>
    </div>`;

  renderGenericTable(document.getElementById("prog_tbl_slot"), {
    headers,
    rows,
    exportName: "programacion_semanal",
  });

  document.getElementById("prog_search").addEventListener("keydown", (e) => {
    if (e.key === "Enter") { STATE.search = e.target.value; STATE.page = 1; renderProgramacionTab(); }
  });
  document.getElementById("pg_prev_p").onclick = () => { if (STATE.page > 1) { STATE.page--; renderProgramacionTab(); } };
  document.getElementById("pg_next_p").onclick = () => { if (STATE.page < totalPages) { STATE.page++; renderProgramacionTab(); } };
}

async function renderMapaTab() {
  const filters = getFilters();
  if (!STATE.mapaMode) STATE.mapaMode = "auditoria"; // "auditoria" | "dia" | "calor"
  if (!STATE.mapaLabor) STATE.mapaLabor = "ambas";   // "ambas" | "Conteo de Flores" | "Conteo de Fases"
  if (!STATE.mapaMetrica) STATE.mapaMetrica = "total_organos";
  if (STATE.mapaShowMods === undefined) STATE.mapaShowMods = true;
  if (STATE.mapaBearing === undefined) STATE.mapaBearing = 57;

  const data = await invoke("get_mapa_data", { filters, mapaLabor: STATE.mapaLabor });
  const k = data.kpis;
  document.getElementById("badge_mapa").textContent = data.valvulas.length.toLocaleString();

  // 5 KPI cards (paridad 1:1 con Conteo R)
  renderKpis([
    {
      label: "Cumplimiento",
      value: `${k.cumplimiento_pct.toFixed(1)}%`,
      sub: `${k.valv_eval_total.toLocaleString()} / ${k.valv_prog_total.toLocaleString()} válvulas`,
      tone: k.cumplimiento_pct >= 95 ? "success" : k.cumplimiento_pct >= 75 ? "warn" : "danger",
    },
    {
      label: "Jornales Totales",
      value: k.jornales_total.toLocaleString(),
      sub: `Conteo: ${k.jornales_flores} · Fases: ${k.jornales_fases}`,
      tone: "accent",
    },
    {
      label: "Plantas Evaluadas",
      value: Math.round(k.plantas_total).toLocaleString(),
      sub: `${k.plantas_por_valvula.toFixed(1)} pl/válv · ${k.plantas_por_jornal.toFixed(1)} pl/jornal`,
      tone: "neutral",
    },
    {
      label: "Jornales / Día",
      value: k.jornales_por_dia.toFixed(1),
      sub: `Frec. acum.: ${k.frec_acum_max_pct.toFixed(1)}%`,
      tone: "neutral",
    },
    {
      label: "Faltantes / Fuera Fecha",
      value: `${k.n_faltante} / ${k.n_fuera_fecha}`,
      sub: `Incomp.: ${k.n_incompleto} · No prog.: ${k.n_no_prog}`,
      tone: k.n_faltante > 0 ? "danger" : k.n_fuera_fecha > 0 || k.n_incompleto > 0 ? "warn" : "success",
    },
  ]);

  const metricasOpts = [
    ["total_organos", "Órganos Totales / pl"],
    ["botones_florales", "Botones Florales / pl"],
    ["flores", "Flores / pl"],
    ["total_floral", "Total Floral / pl"],
    ["bayas_pequenas", "Bayas Pequeñas / pl"],
    ["bayas_grandes_verdes", "Bayas Grandes Verdes / pl"],
    ["fase_1", "Fase 1 / pl"],
    ["fase_2", "Fase 2 / pl"],
    ["bayas_cremas", "Bayas Cremas / pl"],
    ["bayas_maduras", "Bayas Maduras / pl"],
    ["bayas_cosechables", "Bayas Cosechables / pl"],
    ["yemas_hinchadas", "Yemas Hinchadas / pl"],
    ["plantas_eval", "Plantas Evaluadas"],
    ["n_puntos", "N° Puntos"],
  ];

  const mkPctBar = (pct) => {
    const w = Math.max(0, Math.min(100, Number(pct) || 0));
    const col = w >= 95 ? "#10B981" : w >= 75 ? "#F59E0B" : "#EF4444";
    return `<div class="ek-map-pct-cell is-compact">
      <span class="ek-map-pct-txt">${w.toFixed(1)}%</span>
      <div class="ek-map-pct-track"><div class="ek-map-pct-fill" style="width:${w.toFixed(1)}%;background:${col};"></div></div>
    </div>`;
  };

  // Tabla 1: Indicadores por Evaluación
  const tablaEvalHtml =
    data.resumen_eval && data.resumen_eval.length
      ? `<div class="ek-map-table-wrap">
          <table class="ek-map-analytics-table is-dense">
            <thead>
              <tr>
                <th>Evaluación</th>
                <th class="is-num">Prog.</th>
                <th class="is-num">Eval.</th>
                <th>Cumpl.</th>
                <th class="is-num">Jorn.</th>
                <th class="is-num">Plantas</th>
                <th class="is-num">Pl/Válv</th>
                <th class="is-num">Pl/Jorn</th>
              </tr>
            </thead>
            <tbody>
              ${data.resumen_eval
                .map((r) => {
                  const esTot = r.evaluacion === "Total Consolidado";
                  const dot = r.evaluacion === "Conteo de Flores" ? "#0284C7" : r.evaluacion === "Conteo de Fases" ? "#7C3AED" : "#09090B";
                  const lbl = r.evaluacion === "Conteo de Flores" ? "Conteo" : r.evaluacion === "Conteo de Fases" ? "Fases" : "Total";
                  return `<tr class="${esTot ? "is-total-row" : ""}">
                    <td><span class="ek-map-lab-dot" style="background:${dot};"></span>${lbl}</td>
                    <td class="is-num">${r.valv_prog.toLocaleString()}</td>
                    <td class="is-num">${r.valv_eval.toLocaleString()}</td>
                    <td>${mkPctBar(r.cumplimiento_pct)}</td>
                    <td class="is-num is-strong">${r.jornales.toLocaleString()}</td>
                    <td class="is-num">${Math.round(r.plantas).toLocaleString()}</td>
                    <td class="is-num">${r.plantas_por_valvula.toFixed(1)}</td>
                    <td class="is-num is-strong">${r.plantas_por_jornal.toFixed(1)}</td>
                  </tr>`;
                })
                .join("")}
            </tbody>
          </table>
        </div>`
      : `<div class="ek-map-analytics-empty">Sin registros de Conteo o Fases para los filtros seleccionados.</div>`;

  // Tabla 2: Avance Diario · Jornales y Frecuencia Acumulada
  const sumProgDia = (data.resumen_dia || []).reduce((a, b) => a + b.valv_prog, 0);
  const sumEvalDia = (data.resumen_dia || []).reduce((a, b) => a + b.valv_eval, 0);
  const tablaDiaHtml =
    data.resumen_dia && data.resumen_dia.length
      ? `<div class="ek-map-table-wrap">
          <table class="ek-map-analytics-table is-dense">
            <thead>
              <tr>
                <th>Día</th>
                <th class="is-num">Jorn.</th>
                <th class="is-num">Prog.</th>
                <th class="is-num">Eval.</th>
                <th>Cumpl.</th>
                <th class="is-num">Plantas</th>
                <th class="is-num">Pl/Válv</th>
                <th class="is-num">Pl/Jorn</th>
                <th>Frec. Acum.</th>
              </tr>
            </thead>
            <tbody>
              ${data.resumen_dia
                .map(
                  (r) => `<tr>
                    <td class="is-strong">${esc(r.dia)}</td>
                    <td class="is-num is-strong">${r.jornales.toLocaleString()}</td>
                    <td class="is-num">${r.valv_prog.toLocaleString()}</td>
                    <td class="is-num">${r.valv_eval.toLocaleString()}</td>
                    <td>${mkPctBar(r.cumplimiento_pct)}</td>
                    <td class="is-num">${Math.round(r.plantas).toLocaleString()}</td>
                    <td class="is-num">${r.plantas_por_valvula.toFixed(1)}</td>
                    <td class="is-num">${r.plantas_por_jornal.toFixed(1)}</td>
                    <td><div class="ek-map-frec-cell"><span class="ek-map-frec-val">${r.frec_acum_valv.toLocaleString()} (${Math.round(r.frec_acum_pct)}%)</span></div></td>
                  </tr>`
                )
                .join("")}
              <tr class="is-total-row">
                <td>Total/Prom.</td>
                <td class="is-num is-strong">${k.jornales_total.toLocaleString()} (${k.jornales_por_dia.toFixed(1)})</td>
                <td class="is-num">${sumProgDia.toLocaleString()}</td>
                <td class="is-num">${sumEvalDia.toLocaleString()}</td>
                <td>${mkPctBar(k.cumplimiento_pct)}</td>
                <td class="is-num is-strong">${Math.round(k.plantas_total).toLocaleString()}</td>
                <td class="is-num">${k.plantas_por_valvula.toFixed(1)}</td>
                <td class="is-num is-strong">${k.plantas_por_jornal.toFixed(1)}</td>
                <td class="is-num is-strong">${k.frec_acum_max_pct.toFixed(1)}%</td>
              </tr>
            </tbody>
          </table>
        </div>`
      : `<div class="ek-map-analytics-empty">Sin avance diario disponible en el filtro actual.</div>`;

  // Leyenda flotante dentro del mapa (paridad con #conteo-mapa-legend)
  let legendBarHtml = "";
  if (STATE.mapaMode === "auditoria") {
    legendBarHtml = `
      <span class="ek-map-leg-item"><i style="background:#10B981;"></i>A tiempo (${k.n_ok})</span>
      <span class="ek-map-leg-item"><i style="background:#F59E0B;"></i>Fuera fecha (${k.n_fuera_fecha})</span>
      <span class="ek-map-leg-item"><i style="background:#FB923C;"></i>Incompleta (${k.n_incompleto})</span>
      <span class="ek-map-leg-item"><i style="background:#EF4444;"></i>Faltante (${k.n_faltante})</span>
      <span class="ek-map-leg-item"><i style="background:#8B5CF6;"></i>No prog. (${k.n_no_prog})</span>
      <span class="ek-map-leg-item"><i style="background:#CBD5E1;"></i>Sin actividad</span>`;
  } else if (STATE.mapaMode === "dia") {
    legendBarHtml = `
      <span class="ek-map-leg-item"><i style="background:#34A853;"></i>Lunes</span>
      <span class="ek-map-leg-item"><i style="background:#FBBC04;"></i>Martes</span>
      <span class="ek-map-leg-item"><i style="background:#EA4335;"></i>Miércoles</span>
      <span class="ek-map-leg-item"><i style="background:#4285F4;"></i>Jueves</span>
      <span class="ek-map-leg-item"><i style="background:#F1F5F9;border:1px solid #64748B;"></i>Viernes</span>
      <span class="ek-map-leg-item"><i style="background:#A855F7;"></i>Sábado</span>
      <span class="ek-map-leg-item"><i style="background:rgba(203,213,225,0.28);border:1px dashed #94A3B8;"></i>Sin prog.</span>`;
  } else {
    const metLbl = (metricasOpts.find(([mk]) => mk === STATE.mapaMetrica) || [, STATE.mapaMetrica])[1];
    legendBarHtml = `
      <span style="font-weight:700;margin-right:6px;">${esc(metLbl)}</span>
      <span style="font-size:10.5px;color:#64748B;">0</span>
      <span style="display:inline-block;width:110px;height:9px;border-radius:99px;background:linear-gradient(90deg,#ECFDF5,#6EE7B7,#FDE047,#FB923C,#DC2626);margin:0 6px;"></span>
      <span style="font-size:10.5px;color:#64748B;">Q95+</span>`;
  }

  const body = document.getElementById("main_tab_body");
  body.innerHTML = `
    <div class="ek-map-shell">
      <div class="ek-map-toolbar">
        <div class="ek-map-toolbar-left">
          <div class="ek-map-segmented">
            <button type="button" class="ek-map-seg-btn ${STATE.mapaMode === "auditoria" ? "is-active" : ""}" data-mapmode="auditoria">Auditoría</button>
            <button type="button" class="ek-map-seg-btn ${STATE.mapaMode === "dia" ? "is-active" : ""}" data-mapmode="dia">Por Día</button>
            <button type="button" class="ek-map-seg-btn ${STATE.mapaMode === "calor" ? "is-active" : ""}" data-mapmode="calor">Mapa de Calor</button>
          </div>
          <div class="ek-map-segmented ek-map-labor-seg">
            <button type="button" class="ek-map-seg-btn ${STATE.mapaLabor === "ambas" ? "is-active" : ""}" data-maplab="ambas">Conteo + Fases</button>
            <button type="button" class="ek-map-seg-btn ${STATE.mapaLabor === "Conteo de Flores" ? "is-active" : ""}" data-maplab="Conteo de Flores">Conteo</button>
            <button type="button" class="ek-map-seg-btn ${STATE.mapaLabor === "Conteo de Fases" ? "is-active" : ""}" data-maplab="Conteo de Fases">Fases</button>
          </div>
          ${
            STATE.mapaMode === "calor"
              ? `<select id="mapa_metrica_sel" class="rust-btn-sm" style="height:30px;">
                  ${metricasOpts.map(([mk, ml]) => `<option value="${mk}" ${STATE.mapaMetrica === mk ? "selected" : ""}>${ml}</option>`).join("")}
                 </select>`
              : ""
          }
        </div>
        <div class="ek-map-toolbar-right">
          ${k.n_unmapped > 0 ? `<span class="ek-map-unmapped-pill">${k.n_unmapped} sin polígono</span>` : ""}
          <span class="ek-map-hint-text">Pasa el cursor sobre una válvula para ver detalle</span>
        </div>
      </div>

      <div class="ek-map-split-grid">
        <div id="conteo-mapa-wrapper" class="ek-map-canvas-wrap ek-map-kmz-wrap" style="min-height:610px;">
          <div id="mapa_kmz_canvas" class="ek-maplibre-canvas" style="height:100%;min-height:610px;"></div>
          <div class="ek-map-kmz-controls">
            <button type="button" id="btn_map_mods" class="ek-kmz-btn ${STATE.mapaShowMods ? "is-active" : ""}">Módulos</button>
            <div class="ek-kmz-deg-group">
              <button type="button" id="btn_map_rot_l" class="ek-kmz-deg-btn">−5°</button>
              <span id="map_bearing_lbl" class="ek-kmz-deg-input" style="display:inline-flex;align-items:center;justify-content:center;width:36px;">${STATE.mapaBearing}</span>
              <span class="ek-kmz-deg-sym">°</span>
              <button type="button" id="btn_map_rot_r" class="ek-kmz-deg-btn">+5°</button>
            </div>
            <button type="button" id="btn_map_center" class="ek-kmz-btn">Centrar</button>
            <button type="button" id="btn_map_fs" class="ek-kmz-btn">Pantalla completa</button>
          </div>
          <div id="conteo-mapa-legend" class="ek-map-legend-bar">${legendBarHtml}</div>
          <div id="mapa_hover_info" style="position:absolute;top:12px;left:12px;z-index:5;background:rgba(255,255,255,0.94);backdrop-filter:blur(6px);border:1px solid rgba(15,23,42,0.1);border-radius:10px;padding:7px 11px;font-size:11.5px;color:#0f172a;max-width:340px;display:none;pointer-events:none;box-shadow:0 6px 18px rgba(15,23,42,0.12);"></div>
        </div>

        <div class="ek-map-side-stack">
          <div class="ek-map-analytics-card">
            <div class="ek-map-analytics-head">
              <div>
                <span class="ek-map-analytics-title">Indicadores por Evaluación</span>
                <span class="ek-map-analytics-sub">Jornales, plantas, rendimiento y cumplimiento</span>
              </div>
            </div>
            ${tablaEvalHtml}
          </div>

          <div class="ek-map-analytics-card">
            <div class="ek-map-analytics-head">
              <div>
                <span class="ek-map-analytics-title">Jornales por Día &amp; Frecuencia Acumulada</span>
                <span class="ek-map-analytics-sub">Barras: jornales diarios · Curva: avance acumulado (%)</span>
              </div>
            </div>
            <div id="mapa_plot_diario" style="height:190px;width:100%;"></div>
          </div>

          <div class="ek-map-analytics-card ek-map-chart-card-fill">
            <div class="ek-map-analytics-head">
              <div>
                <span class="ek-map-analytics-title">Avance Diario · Jornales y Frecuencia Acumulada</span>
                <span class="ek-map-analytics-sub">Desglose diario: jornales/día, plantas, ratios y frecuencia acumulada</span>
              </div>
            </div>
            ${tablaDiaHtml}
          </div>
        </div>
      </div>
    </div>`;

  body.querySelectorAll("[data-mapmode]").forEach((b) => {
    b.onclick = () => { STATE.mapaMode = b.dataset.mapmode; renderMapaTab(); };
  });
  body.querySelectorAll("[data-maplab]").forEach((b) => {
    b.onclick = () => { STATE.mapaLabor = b.dataset.maplab; renderMapaTab(); };
  });
  const mSel = document.getElementById("mapa_metrica_sel");
  if (mSel) {
    mSel.onchange = () => { STATE.mapaMetrica = mSel.value; renderMapaTab(); };
  }

  // Gráfico Plotly Combo (Jornales/día en barras + Frec. Acum. % en curva eje Y2 — paridad Conteo R)
  if (window.Plotly && data.resumen_dia && data.resumen_dia.length) {
    const dfD = data.resumen_dia;
    const maxJ = Math.max(1, ...dfD.map((d) => d.jornales));
    const hoverTxt = dfD.map(
      (d) =>
        `<b>${d.dia}</b><br>Jornales: <b>${d.jornales}</b><br>Plantas: <b>${Math.round(d.plantas).toLocaleString()}</b> (${d.plantas_por_jornal.toFixed(1)} pl/jornal)<br>Válvulas: <b>${d.valv_eval}</b> / ${d.valv_prog} (Cumpl. ${d.cumplimiento_pct.toFixed(1)}%)<br>Frec. Acum.: <b>${d.frec_acum_pct.toFixed(1)}%</b> (${d.frec_acum_valv} válv.)`
    );
    Plotly.newPlot(
      "mapa_plot_diario",
      [
        {
          x: dfD.map((d) => d.dia),
          y: dfD.map((d) => d.jornales),
          name: "Jornales / día",
          type: "bar",
          marker: { color: "#0EA5E9", line: { color: "#0284C7", width: 1 } },
          text: dfD.map((d) => d.jornales),
          textposition: "outside",
          textfont: { size: 10.5, color: "#0F172A" },
          hovertext: hoverTxt,
          hoverinfo: "text",
        },
        {
          x: dfD.map((d) => d.dia),
          y: dfD.map((d) => d.frec_acum_pct),
          name: "Frec. Acum. (%)",
          type: "scatter",
          mode: "lines+markers+text",
          yaxis: "y2",
          line: { color: "#10B981", width: 2.5 },
          marker: { size: 7, color: "#10B981", line: { color: "#ffffff", width: 1.5 } },
          text: dfD.map((d) => `${Math.round(d.frec_acum_pct)}%`),
          textposition: "top center",
          textfont: { size: 10, color: "#047857" },
          hovertext: hoverTxt,
          hoverinfo: "text",
        },
      ],
      {
        margin: { l: 38, r: 44, t: 28, b: 26 },
        xaxis: { title: "", tickfont: { size: 10.5 } },
        yaxis: { title: "Jornales", titlefont: { size: 10.5, color: "#475569" }, tickfont: { size: 10 }, gridcolor: "#F1F5F9", range: [0, maxJ * 1.32] },
        yaxis2: { title: "Frec. Acum.", overlaying: "y", side: "right", range: [0, 122], ticksuffix: "%", titlefont: { size: 10.5, color: "#047857" }, tickfont: { size: 10, color: "#047857" }, showgrid: false },
        legend: { orientation: "h", x: 0, y: 1.22, font: { size: 10.5 } },
        paper_bgcolor: "rgba(0,0,0,0)",
        plot_bgcolor: "rgba(0,0,0,0)",
      },
      { responsive: true, displayModeBar: false }
    );
  }

  // Cargar GeoJSONs una sola vez
  if (!STATE.geojsonValvulas) {
    const [gv, gm, gl] = await Promise.all([
      fetch("assets/kmz_wgs84.geojson").then((r) => r.json()),
      fetch("assets/kmz_modulos.geojson").then((r) => r.json()),
      fetch("assets/kmz_modulos_labels.geojson").then((r) => r.json()),
    ]);
    STATE.geojsonValvulas = gv;
    STATE.geojsonModulos = gm;
    STATE.geojsonLabels = gl;
  }

  // Escala Q95 para mapa de calor
  const heatVals = data.valvulas
    .map((v) => (v.metricas ? v.metricas[STATE.mapaMetrica] || 0 : 0))
    .filter((x) => x > 0)
    .sort((a, b) => a - b);
  const q95 = heatVals.length ? heatVals[Math.min(heatVals.length - 1, Math.floor(heatVals.length * 0.95))] : 1;
  const heatColor = (val) => {
    if (!val || val <= 0) return "#CBD5E1";
    const t = Math.min(1, val / Math.max(q95, 0.1));
    if (t < 0.25) return "#6EE7B7";
    if (t < 0.5) return "#FDE047";
    if (t < 0.75) return "#FB923C";
    return "#DC2626";
  };

  const byCode = new Map();
  data.valvulas.forEach((v) => byCode.set(v.codigo_norm.toUpperCase(), v));
  const statusMeta = {
    ok: { fill: "#10B981", op: 0.82 },
    fuera_fecha: { fill: "#F59E0B", op: 0.84 },
    incompleto: { fill: "#FB923C", op: 0.84 },
    faltante: { fill: "#EF4444", op: 0.84 },
    no_prog: { fill: "#8B5CF6", op: 0.82 },
    sin_actividad: { fill: "#CBD5E1", op: 0.16 },
  };
  const labelByState = { ok: "Evaluada a tiempo", fuera_fecha: "Fuera de fecha", incompleto: "Incompleta", faltante: "Faltante (0%)", no_prog: "No programada", sin_actividad: "Sin programación" };
  const dayMeta = {
    lunes: { fill: "#34A853", op: 0.84 },
    martes: { fill: "#FBBC04", op: 0.86 },
    "miércoles": { fill: "#EA4335", op: 0.84 },
    miercoles: { fill: "#EA4335", op: 0.84 },
    jueves: { fill: "#4285F4", op: 0.84 },
    viernes: { fill: "#F1F5F9", op: 0.88 },
    "sábado": { fill: "#A855F7", op: 0.84 },
    sabado: { fill: "#A855F7", op: 0.84 },
  };

  const enriched = {
    type: "FeatureCollection",
    features: STATE.geojsonValvulas.features.map((feat) => {
      const props = feat.properties || {};
      const code = String(props.codigo_norm || props.codigo || props.id || "").toUpperCase();
      const match = byCode.get(code);
      const est = match ? match.estado : "sin_actividad";
      let fill = (statusMeta[est] || statusMeta.sin_actividad).fill;
      let op = (statusMeta[est] || statusMeta.sin_actividad).op;
      let extraTxt = "";
      if (STATE.mapaMode === "dia") {
        const dLow = String(match?.dia_programado || "").toLowerCase();
        if (match && dayMeta[dLow]) {
          fill = dayMeta[dLow].fill;
          op = dayMeta[dLow].op;
        } else {
          fill = "#CBD5E1";
          op = 0.16;
        }
        extraTxt = match?.dia_programado ? `<br/>Día prog.: <b>${esc(match.dia_programado)}</b>` : "";
      } else if (STATE.mapaMode === "calor") {
        const mv = match?.metricas ? match.metricas[STATE.mapaMetrica] || 0 : 0;
        if (match && mv > 0) {
          fill = heatColor(mv);
          op = 0.82;
        } else {
          fill = "#CBD5E1";
          op = 0.16;
        }
        extraTxt = `<br/>Valor métrica: <b>${mv}</b>`;
      }
      return {
        ...feat,
        properties: {
          ...props,
          _estado: est,
          _estado_lbl: labelByState[est] || est,
          _fill: fill,
          _op: op,
          _modulo: match ? match.modulo : "",
          _turno: match ? match.turno : 0,
          _valvula: match ? match.valvula : 0,
          _hasMatch: Boolean(match),
          _info_html: match
            ? `<b>${esc(match.codigo_norm)}</b> · ${esc(match.variedad)}<br/>Estado: <b>${esc(labelByState[est] || est)}</b><br/>Puntos: ${match.pts_ejecutados}/${match.pts_programados > 0 ? match.pts_programados : "Sin def."} · Plantas: ${Math.round(match.plantas_eval)}<br/>Eval.: ${esc(match.evaluador || match.trabajador_prog || "-")}${extraTxt}`
            : `<b>${esc(code)}</b><br/>Sin programación ni registros en el filtro`,
        },
      };
    }),
  };

  if (STATE.mapInstance) {
    STATE.mapInstance.remove();
    STATE.mapInstance = null;
  }

  const map = new maplibregl.Map({
    container: "mapa_kmz_canvas",
    style: {
      version: 8,
      sources: {
        "esri-sat": {
          type: "raster",
          tiles: ["https://server.arcgisonline.com/ArcGIS/rest/services/World_Imagery/MapServer/tile/{z}/{y}/{x}"],
          tileSize: 256,
          attribution: "Esri World Imagery",
        },
      },
      layers: [{ id: "esri-sat-layer", type: "raster", source: "esri-sat" }],
    },
    center: [-79.559, -7.026],
    zoom: 12.55,
    bearing: STATE.mapaBearing,
  });
  STATE.mapInstance = map;

  const modMarkers = [];
  const hoverEl = document.getElementById("mapa_hover_info");

  map.on("load", () => {
    map.addSource("valvulas", { type: "geojson", data: enriched });
    map.addSource("modulos", { type: "geojson", data: STATE.geojsonModulos });

    map.addLayer({ id: "valvulas-fill", type: "fill", source: "valvulas", paint: { "fill-color": ["get", "_fill"], "fill-opacity": ["get", "_op"] } });
    map.addLayer({ id: "valvulas-line", type: "line", source: "valvulas", paint: { "line-color": "#ffffff", "line-width": 0.8 } });
    map.addLayer({
      id: "modulos-line",
      type: "line",
      source: "modulos",
      layout: { visibility: STATE.mapaShowMods ? "visible" : "none" },
      paint: { "line-color": "#ffffff", "line-width": 2.0 },
    });

    if (STATE.geojsonLabels && Array.isArray(STATE.geojsonLabels.features)) {
      STATE.geojsonLabels.features.forEach((f) => {
        const coords = f.geometry?.coordinates;
        const lbl = f.properties?.label || f.properties?.Modulo || f.properties?.name || "";
        if (!coords || !lbl) return;
        const el = document.createElement("div");
        el.style.cssText =
          "background:rgba(15,23,42,0.78);color:#fff;font-size:10.5px;font-weight:700;padding:2px 6px;border-radius:6px;pointer-events:none;white-space:nowrap;border:1px solid rgba(255,255,255,0.45);";
        el.textContent = lbl;
        if (!STATE.mapaShowMods) el.style.display = "none";
        new maplibregl.Marker({ element: el }).setLngLat(coords).addTo(map);
        modMarkers.push(el);
      });
    }

    map.on("mousemove", "valvulas-fill", (e) => {
      map.getCanvas().style.cursor = "default";
      if (e.features && e.features[0]) {
        hoverEl.style.display = "block";
        hoverEl.innerHTML = e.features[0].properties._info_html;
        const wrap = document.getElementById("conteo-mapa-wrapper");
        const wRect = wrap.getBoundingClientRect();
        const tipW = hoverEl.offsetWidth || 240;
        const tipH = hoverEl.offsetHeight || 90;
        let left = e.point.x + 14;
        let top = e.point.y + 14;
        if (left + tipW > wRect.width - 12) left = Math.max(10, e.point.x - tipW - 14);
        if (top + tipH > wRect.height - 12) top = Math.max(10, e.point.y - tipH - 14);
        hoverEl.style.left = `${left}px`;
        hoverEl.style.top = `${top}px`;
      }
    });
    map.on("mouseleave", "valvulas-fill", () => {
      map.getCanvas().style.cursor = "";
      hoverEl.style.display = "none";
    });

    // Auto-centrar el mapa al área filtrada cuando hay algún filtro global activo
    const hayFiltroFocal = Boolean(
      filters.modulo ||
      filters.turno ||
      filters.valvula ||
      filters.variedad ||
      filters.dia ||
      filters.trabajador ||
      filters.labor
    );
    if (hayFiltroFocal) {
      let focusFeats = enriched.features.filter((f) => f.properties?._hasMatch);
      if (!focusFeats.length && filters.modulo) {
        const modStr = String(filters.modulo).trim().toUpperCase();
        const modPref = `M${modStr}-`;
        focusFeats = enriched.features.filter((f) => {
          const p = f.properties || {};
          const c = String(p.codigo_norm || p.codigo || p.id || "").toUpperCase();
          return c.startsWith(modPref) || String(p["Módulo_Sub"] || p.Modulo || "").toUpperCase() === modStr;
        });
      }
      if (focusFeats.length) {
        let minLng = Infinity, minLat = Infinity, maxLng = -Infinity, maxLat = -Infinity;
        const visitCoords = (arr) => {
          if (!Array.isArray(arr)) return;
          if (typeof arr[0] === "number" && typeof arr[1] === "number") {
            if (arr[0] < minLng) minLng = arr[0];
            if (arr[0] > maxLng) maxLng = arr[0];
            if (arr[1] < minLat) minLat = arr[1];
            if (arr[1] > maxLat) maxLat = arr[1];
          } else {
            for (const sub of arr) visitCoords(sub);
          }
        };
        focusFeats.forEach((f) => visitCoords(f.geometry?.coordinates));
        if (isFinite(minLng) && isFinite(minLat) && isFinite(maxLng) && isFinite(maxLat)) {
          map.fitBounds(
            [[minLng, minLat], [maxLng, maxLat]],
            { padding: 54, maxZoom: 16.2, bearing: STATE.mapaBearing, duration: 550 }
          );
        }
      }
    }
  });

  const setBearing = (b) => {
    STATE.mapaBearing = ((b % 360) + 360) % 360;
    document.getElementById("map_bearing_lbl").textContent = String(STATE.mapaBearing);
    map.easeTo({ bearing: STATE.mapaBearing, duration: 220 });
  };
  document.getElementById("btn_map_rot_l").onclick = () => setBearing(STATE.mapaBearing - 5);
  document.getElementById("btn_map_rot_r").onclick = () => setBearing(STATE.mapaBearing + 5);
  document.getElementById("btn_map_center").onclick = () => {
    map.flyTo({ center: [-79.559, -7.026], zoom: 12.55, bearing: 57, duration: 500 });
    STATE.mapaBearing = 57;
    document.getElementById("map_bearing_lbl").textContent = "57";
  };
  document.getElementById("btn_map_mods").onclick = () => {
    STATE.mapaShowMods = !STATE.mapaShowMods;
    document.getElementById("btn_map_mods").classList.toggle("is-active", STATE.mapaShowMods);
    if (map.getLayer("modulos-line")) {
      map.setLayoutProperty("modulos-line", "visibility", STATE.mapaShowMods ? "visible" : "none");
    }
    modMarkers.forEach((el) => { el.style.display = STATE.mapaShowMods ? "" : "none"; });
  };
  document.getElementById("btn_map_fs").onclick = () => {
    const el = document.getElementById("conteo-mapa-wrapper");
    if (document.fullscreenElement) document.exitFullscreen();
    else el.requestFullscreen?.();
  };
}

async function renderCompararProdTab() {
  const filters = getFilters();
  const data = await invoke("get_comparar_prod", { semana: filters.semana });
  const totalDiff = data.diferencias.length + data.faltantes.length + data.sobrantes.length;
  document.getElementById("badge_comparar").textContent = totalDiff.toLocaleString();

  renderKpis([
    { label: "Exactos", value: data.exactos_count.toLocaleString(), sub: `Test: ${data.total_test} · Prod: ${data.total_prod}`, tone: "success" },
    { label: "Diferencias", value: String(data.diferencias.length), sub: "DNI o 15 cols numéricas", tone: data.diferencias.length ? "warn" : "success" },
    { label: "Faltantes en Test", value: String(data.faltantes.length), sub: "En Prod pero no en Test", tone: data.faltantes.length ? "danger" : "success" },
    { label: "Sobrantes en Test", value: String(data.sobrantes.length), sub: "En Test pero no en Prod", tone: data.sobrantes.length ? "accent" : "neutral" },
  ]);

  const body = document.getElementById("main_tab_body");
  body.innerHTML = `
    <div class="rust-subtabs">
      <button class="rust-subtab-btn ${STATE.cmpSub === "diferencias" ? "is-active" : ""}" data-cmp="diferencias">Diferencias <span class="rust-subtab-count">${data.diferencias.length}</span></button>
      <button class="rust-subtab-btn ${STATE.cmpSub === "faltantes" ? "is-active" : ""}" data-cmp="faltantes">Faltantes en Test <span class="rust-subtab-count">${data.faltantes.length}</span></button>
      <button class="rust-subtab-btn ${STATE.cmpSub === "sobrantes" ? "is-active" : ""}" data-cmp="sobrantes">Sobrantes en Test <span class="rust-subtab-count">${data.sobrantes.length}</span></button>
      <button class="rust-subtab-btn ${STATE.cmpSub === "exactos" ? "is-active" : ""}" data-cmp="exactos">Coinciden Exactos <span class="rust-subtab-count">${data.exactos_count}</span></button>
    </div>
    <div id="cmp_slot"></div>`;

  body.querySelectorAll("[data-cmp]").forEach((b) => {
    b.onclick = () => { STATE.cmpSub = b.getAttribute("data-cmp"); renderCompararProdTab(); };
  });

  const list = data[STATE.cmpSub] || [];
  renderGenericTable(document.getElementById("cmp_slot"), {
    exportName: `comparar_prod_${STATE.cmpSub}`,
    headers: ["Fecha", "Mód", "Tur", "Válv", "Pto", "Labor", "DNI", "Evaluador", "Órg. Test", "Órg. Prod", "Dif.", "Detalle Comparación"],
    rows: list.map((r) => [
      r.fecha, r.modulo, r.turno, r.valvula, r.punto, r.labor, r.dni, r.nombres,
      r.organos_test ?? "-", r.organos_prod ?? "-", r.diferencia, r.detalle_diffs || "",
    ]),
  });
}

/* ==========================================================================
   MODALES: TENDENCIA HISTÓRICA + EDICIÓN INLINE + UMBRALES 2026
   ========================================================================== */

async function openTendenciaModal(modulo, turno, valvula, esFlores, focusRowId, categoriaError, modoModal = null, ctxRow = null) {
  const filters = getFilters();
  const isConcPre = categoriaError === "Concurrencia de Datos";
  const isTurnoPlantasPre =
    categoriaError === "Digitación" && String(ctxRow?.detalle || "").includes("[Turno ");
  const isVarErrPre = String(categoriaError || "").toLowerCase().includes("variedad");
  const variedadScope =
    !isConcPre && !isTurnoPlantasPre && !isVarErrPre
      ? String(ctxRow?.variedad || ctxRow?.VARIEDAD || "").trim() || null
      : null;
  const payload = await invoke("get_modal_tendencia", {
    filters,
    modulo,
    turno,
    valvula,
    esFlores,
    rowIdsScope: isConcPre && ctxRow?.row_ids?.length ? ctxRow.row_ids : null,
    porTurno: isTurnoPlantasPre ? true : null,
    variedad: variedadScope,
  });

  // Determinar si es modal de corrección Fase 1 (sin gráfico de tendencia ni "Validar como correcto")
  // o modal de Auditoría Detallada Fase 2 (con banner diagnóstico, 4 KPIs, gráfico por estadio/punto y editor inline).
  const isFase1Modal =
    modoModal === "fase1" ||
    (modoModal !== "fase2" &&
      STATE.vista === "general" &&
      ["Sobrante", "Fuera de Fecha", "Eval. No Asignado", "Ubicación Inválida", "Variedad Inválida", "Válvula sin Programación", "Sin Muestra Programada", "Sin Líder de Turno", "Día Futuro", "Reevaluado en Otro Día", "Sin Fecha Registro/Subida", "Edición Datos", "Detalle Datos"].includes(categoriaError));

  const isDigModal = !isFase1Modal && categoriaError === "Digitación";
  const isMalaModal = !isFase1Modal && categoriaError === "Mala Evaluación";
  const isDupModal = !isFase1Modal && categoriaError === "Duplicidad";
  const isPlantasModal = !isFase1Modal && (categoriaError === "Plantas" || categoriaError === "Plantas Totales");
  const isConcModal = !isFase1Modal && categoriaError === "Concurrencia de Datos";
  const isCosechModal = !isFase1Modal && categoriaError === "Bayas Cosechables No Programadas";

  const isDetalleDatos = isFase1Modal && categoriaError === "Detalle Datos";

  const titleEl = document.getElementById("modal_tend_title");
  if (isDetalleDatos) {
    const labCls = esFlores ? "is-flores" : "is-fases";
    titleEl.innerHTML = `
      <span class="dig-modal-title-row" style="display:inline-flex;align-items:center;gap:8px;flex-wrap:wrap;">
        <span class="dig-modal-title">Detalle de Registro · M${esc(payload.modulo)}-T${payload.turno}-V${payload.valvula}</span>
        ${payload.variedad ? `<span class="dig-modal-var-pill">${esc(payload.variedad)}</span>` : ""}
        <span class="dig-modal-labor-pill ${labCls}">${esc(payload.labor)}</span>
      </span>`;
  } else if (isFase1Modal) {
    titleEl.textContent = `Corrección Fase 1 (${categoriaError || "Registro"}) — M${payload.modulo} · T${payload.turno} · V${payload.valvula}`;
  } else {
    const pref = isDigModal
      ? "Error de Digitación"
      : isMalaModal
      ? "Mala Evaluación"
      : isDupModal
      ? "Duplicidad"
      : isPlantasModal
      ? "Plantas (Censo / Dispersión)"
      : isConcModal
      ? "Concurrencia de Datos"
      : isCosechModal
      ? "Bayas Cosechables No Programadas"
      : "Tendencia Histórica";
    const labCls = esFlores ? "is-flores" : "is-fases";
    titleEl.innerHTML = `
      <span class="dig-modal-title-row" style="display:inline-flex;align-items:center;gap:8px;flex-wrap:wrap;">
        <span class="dig-modal-title">${esc(pref)} · M${esc(payload.modulo)}-T${payload.turno}-V${payload.valvula}</span>
        ${payload.variedad ? `<span class="dig-modal-var-pill">${esc(payload.variedad)}</span>` : ""}
        <span class="dig-modal-labor-pill ${labCls}">${esc(payload.labor)}</span>
      </span>`;
  }

  const plotEl = document.getElementById("modal_tend_plot");
  openModal("modal_tendencia");

  // Selector de estadio para gráfico Fase 2 (paridad 1:1 con Conteo R)
  const stageChoices = esFlores
    ? [
        ["org_por_planta", "Total Órganos (B + F)"],
        ["botones", "Botones Florales"],
        ["flores", "Flores"],
        ["yemas", "Yemas Hinchadas"],
      ]
    : [
        ["org_por_planta", "Total Órganos"],
        ["bayas_peq", "Bayas Pequeñas"],
        ["bayas_verdes", "Bayas Grandes Verdes"],
        ["fase_1", "Fase 1"],
        ["fase_2", "Fase 2"],
        ["bayas_cremas", "Bayas Cremas"],
        ["bayas_maduras", "Bayas Maduras"],
        ["bayas_cosechables", "Bayas Cosechables"],
        ["plantas_prod", "Plantas Productivas"],
        ["plantas_noprod", "Plantas No Productivas"],
      ];
  let activeStageKey = "org_por_planta";
  if ((isDigModal || isPlantasModal) && ctxRow?.detalle) {
    const dl0 = String(ctxRow.detalle).toLowerCase();
    if (esFlores) {
      if (dl0.includes("yemas")) activeStageKey = "yemas";
      else if (dl0.includes("botones florales")) activeStageKey = "botones";
      else if (/\bflores\b/.test(dl0)) activeStageKey = "flores";
    } else {
      if (dl0.includes("plantas productivas")) activeStageKey = "plantas_prod";
      else if (dl0.includes("plantas no productivas")) activeStageKey = "plantas_noprod";
      else if (dl0.includes("bayas pequeñas") || dl0.includes("bayas pequenas")) activeStageKey = "bayas_peq";
      else if (dl0.includes("bayas grandes")) activeStageKey = "bayas_verdes";
      else if (dl0.includes("fase 1")) activeStageKey = "fase_1";
      else if (dl0.includes("fase 2")) activeStageKey = "fase_2";
      else if (dl0.includes("bayas cremas")) activeStageKey = "bayas_cremas";
      else if (dl0.includes("bayas maduras")) activeStageKey = "bayas_maduras";
      else if (dl0.includes("cosechable")) activeStageKey = "bayas_cosechables";
      else if (isPlantasModal) activeStageKey = "plantas_prod";
    }
  }
  const hasSeriePorPunto = !!(payload.serie_por_punto && payload.serie_por_punto.length > 0);
  let chartMode = (isDigModal || isPlantasModal) && hasSeriePorPunto ? "punto" : "agrupado";

  const drawF2Plot = () => {
    if (!window.Plotly) return;
    const chartBox = document.getElementById("f2_plotly_canvas") || plotEl;
    if (!chartBox) return;
    const stageLbl = (stageChoices.find(([k]) => k === activeStageKey) || [, "Órg/Planta"])[1];
    const isPlantasSeries = activeStageKey === "plantas_prod" || activeStageKey === "plantas_noprod";
    const unitSuffix = isPlantasSeries ? "pl." : "/ pl.";
    const yAxisTitle = isPlantasSeries ? `${stageLbl} (pl.)` : `${stageLbl} / pl.`;
    const semObsNum = ctxRow
      ? Number(String(ctxRow.semana_num || ctxRow.semana || "").replace(/[^0-9]/g, "")) || null
      : null;

    if (chartMode === "punto" && hasSeriePorPunto) {
      // Secuencia Semanal por Punto (P1 vs P2 vs P3) con brecha roja y marcador rojo en punto observado — paridad 1:1 Conteo R
      const allSems = [...new Set(payload.serie_semanal.map((s) => s.semana))].sort((a, b) => a - b);
      const allLabels = allSems.map((s) => `S${s}`);
      const byPto = new Map();
      payload.serie_por_punto.forEach((pt) => {
        if (!byPto.has(pt.punto)) byPto.set(pt.punto, new Map());
        byPto.get(pt.punto).set(pt.semana, pt);
      });
      const palPtos = { 1: "#0284C7", 2: "#7C3AED", 3: "#0D9488", 4: "#EA580C" };
      const traces = [...byPto.entries()]
        .sort((a, b) => a[0] - b[0])
        .map(([pto, semMap]) => {
          const col = palPtos[pto] || "#475569";
          return {
            x: allLabels,
            y: allSems.map((s) => (semMap.has(s) ? semMap.get(s)[activeStageKey] ?? null : null)),
            name: `Punto ${pto}`,
            type: "scatter",
            mode: "lines+markers",
            connectgaps: false,
            line: { color: col, width: 2.5 },
            marker: { color: col, size: 7.5, line: { color: "#FFFFFF", width: 1.5 } },
            hovertemplate: `<b>%{x} · Punto ${pto}</b><br>${stageLbl}: <b>%{y} ${unitSuffix}</b><extra></extra>`,
          };
        });

      // Segmento vertical rojo punteado (Brecha entre puntos en la semana observada)
      const semTarget = semObsNum || allSems[allSems.length - 1];
      const lblTarget = `S${semTarget}`;
      const ptsEnSem = payload.serie_por_punto.filter((p) => p.semana === semTarget);
      if (ptsEnSem.length >= 2) {
        const ys = ptsEnSem.map((p) => p[activeStageKey] ?? 0);
        traces.push({
          x: [lblTarget, lblTarget],
          y: [Math.min(...ys), Math.max(...ys)],
          name: ptsEnSem.length > 2 ? "Brecha entre puntos" : "Brecha P1 vs P2",
          type: "scatter",
          mode: "lines",
          line: { color: "#EF4444", width: 2.8, dash: "dot" },
          hoverinfo: "skip",
        });
      }

      // Marcador rojo grande sobre el punto observado (donde se detectó el error)
      const ptoObs = isDigModal ? (ctxRow?.punto ?? null) : null;
      const ptObsObj = ptoObs
        ? payload.serie_por_punto.find((p) => p.semana === semTarget && p.punto === ptoObs)
        : null;
      if (ptObsObj) {
        traces.push({
          x: [lblTarget],
          y: [ptObsObj[activeStageKey] ?? 0],
          name: `Registro Observado (P${ptoObs})`,
          type: "scatter",
          mode: "markers",
          marker: { color: "#DC2626", size: 14, symbol: "circle", line: { color: "#FFFFFF", width: 2.5 } },
          hovertemplate: `<b>REGISTRO OBSERVADO · ${lblTarget} · P${ptoObs}</b><br>${stageLbl}: <b>%{y} ${unitSuffix}</b><extra></extra>`,
        });
      }

      Plotly.newPlot(
        chartBox,
        traces,
        {
          margin: { t: 28, r: 18, b: 34, l: 50 },
          paper_bgcolor: "#FFFFFF",
          plot_bgcolor: "#FFFFFF",
          hovermode: "closest",
          xaxis: { showgrid: false, linecolor: "#E2E8F0", tickfont: { size: 10.5, color: "#475569" } },
          yaxis: { title: yAxisTitle, gridcolor: "#F1F5F9", zerolinecolor: "#E2E8F0", tickfont: { size: 10.5, color: "#475569" } },
          legend: { orientation: "h", x: 0, y: 1.15, font: { size: 11 } },
        },
        { responsive: true, displayModeBar: false }
      );
    } else if (isMalaModal) {
      // Evolución Histórica Agrupada con segmento rojo de salto, diamante verde anterior, punto rojo observado y banda de tolerancia — paridad 1:1 Conteo R
      const ser = payload.serie_semanal || [];
      const semTarget = semObsNum || (ser.length ? ser[ser.length - 1].semana : null);
      const idxObs = ser.findIndex((p) => p.semana === semTarget);
      const idxPrev =
        idxObs > 0
          ? idxObs - 1
          : ctxRow?.sem_anterior
          ? ser.findIndex((p) => p.semana === ctxRow.sem_anterior)
          : -1;

      const traces = [
        {
          x: ser.map((p) => p.label),
          y: ser.map((p) => p[activeStageKey] ?? 0),
          name: "Prom. Agrupado Válvula",
          type: "scatter",
          mode: "lines+markers",
          line: { color: "#1D4ED8", width: 2.8 },
          marker: { color: "#1D4ED8", size: 8, line: { color: "#FFFFFF", width: 1.6 } },
          hovertemplate: `<b>%{x}</b><br>${stageLbl}: <b>%{y} /pl.</b><extra></extra>`,
        },
      ];

      const shapes = [];
      if (idxPrev >= 0 && idxObs >= 0) {
        const pPrev = ser[idxPrev];
        const pObs = ser[idxObs];
        const yPrev = pPrev[activeStageKey] ?? 0;
        const yObs = pObs[activeStageKey] ?? 0;

        traces.push({
          x: [pPrev.label, pObs.label],
          y: [yPrev, yObs],
          name: "Variación Detectada",
          type: "scatter",
          mode: "lines",
          line: { color: "#DC2626", width: 3, dash: "dash" },
          hoverinfo: "skip",
        });
        traces.push({
          x: [pPrev.label],
          y: [yPrev],
          name: `Eval. Anterior (${pPrev.label})`,
          type: "scatter",
          mode: "markers",
          marker: { color: "#059669", size: 11.5, symbol: "diamond", line: { color: "#FFFFFF", width: 2 } },
          hovertemplate: `<b>EVALUACIÓN ANTERIOR · ${pPrev.label}</b><br>${stageLbl}: <b>%{y} /pl.</b><extra></extra>`,
        });

        if (yPrev > 0) {
          const uFrac = (Number(document.getElementById("f_umbral_mala")?.value || 30)) / 100;
          const yLow = Math.max(0, yPrev * (1 - uFrac));
          const yHigh = yPrev / Math.max(0.05, 1 - uFrac);
          shapes.push(
            {
              type: "rect",
              xref: "paper",
              x0: 0,
              x1: 1,
              yref: "y",
              y0: yLow,
              y1: yHigh,
              fillcolor: "rgba(16, 185, 129, 0.08)",
              line: { width: 0 },
            },
            {
              type: "line",
              xref: "paper",
              x0: 0,
              x1: 1,
              yref: "y",
              y0: yPrev,
              y1: yPrev,
              line: { color: "rgba(5, 150, 105, 0.55)", width: 1.5, dash: "dot" },
            }
          );
        }
      }

      if (idxObs >= 0) {
        const pObs = ser[idxObs];
        traces.push({
          x: [pObs.label],
          y: [pObs[activeStageKey] ?? 0],
          name: `Mala Evaluación (${pObs.label})`,
          type: "scatter",
          mode: "markers",
          marker: { color: "#DC2626", size: 14, symbol: "circle", line: { color: "#FFFFFF", width: 2.5 } },
          hovertemplate: `<b>MALA EVALUACIÓN OBSERVADA · ${pObs.label}</b><br>${stageLbl}: <b>%{y} /pl.</b><extra></extra>`,
        });
      }

      Plotly.newPlot(
        chartBox,
        traces,
        {
          margin: { t: 28, r: 18, b: 34, l: 50 },
          paper_bgcolor: "#FFFFFF",
          plot_bgcolor: "#FFFFFF",
          hovermode: "closest",
          shapes,
          xaxis: { showgrid: false, linecolor: "#E2E8F0", tickfont: { size: 10.5, color: "#475569" } },
          yaxis: { title: yAxisTitle, gridcolor: "#F1F5F9", zerolinecolor: "#E2E8F0", tickfont: { size: 10.5, color: "#475569" } },
          legend: { orientation: "h", x: 0, y: 1.15, font: { size: 11 } },
        },
        { responsive: true, displayModeBar: false }
      );
    } else {
      Plotly.newPlot(
        chartBox,
        [
          {
            x: payload.serie_semanal.map((p) => p.label),
            y: payload.serie_semanal.map((p) => p[activeStageKey] ?? 0),
            name: stageLbl,
            type: "scatter",
            mode: "lines+markers",
            line: { color: "#1D4ED8", width: 2.5 },
            marker: { size: 7, color: "#1D4ED8" },
          },
        ],
        {
          margin: { t: 18, r: 18, b: 32, l: 44 },
          yaxis: { title: yAxisTitle },
        },
        { responsive: true, displayModeBar: false }
      );
    }
  };

  // En Fase 2 (Digitación / Mala Eval / Duplicidad) renderizamos el bloque completo dentro de `modal_tend_editor`
  // y ocultamos el slot antiguo `modal_tend_plot` para evitar duplicarlo.
  plotEl.style.display = "none";
  plotEl.innerHTML = "";

  const delBtn = document.getElementById("btn_modal_delete");
  const valOkBtn = document.getElementById("btn_modal_validar_ok");
  const ed = document.getElementById("modal_tend_editor");

  // Calcular contexto histórico común para KPIs Fase 2
  const semsHist = payload.serie_semanal.map((p) => p.semana);
  const nSemsHist = semsHist.length;
  const rangoSemsTxt =
    nSemsHist > 1
      ? `S${Math.min(...semsHist)} – S${Math.max(...semsHist)}`
      : nSemsHist === 1
      ? `Sem ${semsHist[0]}`
      : "Sin historial previo";
  const prev4Sems = payload.serie_semanal.slice(-5, -1);
  const prom4Calc = prev4Sems.length
    ? Math.round((prev4Sems.reduce((a, p) => a + p.org_por_planta, 0) / prev4Sems.length) * 10) / 10
    : null;

  const sevClsOf = (sev) => {
    const s = String(sev || "").toLowerCase();
    if (s.includes("alta") || s.includes("crít") || s.includes("crit")) return "is-alta";
    if (s.includes("med")) return "is-media";
    if (s.includes("obs")) return "is-obs";
    return "is-baja";
  };

  const origRowsById = new Map(payload.filas_actuales.map((r) => [r.row_id, { ...r }]));
  const modalDrafts = new Map();
  let activeModalRow = null;

  const syncSaveBtnLabel = () => {
    const b = document.getElementById("btn_modal_save");
    if (!b) return;
    b.textContent = modalDrafts.size > 1 ? `Guardar cambios (${modalDrafts.size} filas)` : "Guardar cambios";
  };

  const captureCurrentFormIntoDraft = () => {
    if (!activeModalRow) return;
    const fEl = document.getElementById("ed_fecha");
    const mEl = document.getElementById("ed_modulo");
    if (!fEl && !mEl) return;

    const valNum = (id) => {
      const el = document.getElementById("ed_" + id);
      if (!el || el.value === "") return null;
      const n = parseFloat(el.value);
      return Number.isFinite(n) ? n : null;
    };
    const r = activeModalRow;
    const fecha = fEl ? fEl.value : r.Fecha || null;
    const modulo = mEl ? mEl.value : r.Modulo || null;
    const turno = valNum("turno") != null ? Math.round(valNum("turno")) : r.Turno ?? null;
    const valvula = valNum("valvula") != null ? Math.round(valNum("valvula")) : r.Valvula ?? null;
    const varEl = document.getElementById("ed_variedad");
    const variedad = varEl ? varEl.value : null;
    const dniEl = document.getElementById("ed_dni");
    const dni = dniEl ? dniEl.value : null;
    const punto = valNum("punto") != null ? Math.round(valNum("punto")) : r.Punto ?? null;
    const muestra = valNum("muestra") ?? r.Muestra ?? null;
    const obsEl = document.getElementById("ed_obs");
    const observacion = obsEl ? obsEl.value : r["Observación"] ?? null;

    const botones_florales = esFlores ? valNum("botones") : null;
    const flores = esFlores ? valNum("flores") : null;
    const yemas_hinchadas = esFlores ? valNum("yemas") : null;
    const bayas_pequenas = !esFlores ? valNum("bpeq") : null;
    const bayas_grandes_verdes = !esFlores ? valNum("bgra") : null;
    const fase_1 = !esFlores ? valNum("f1") : null;
    const fase_2 = !esFlores ? valNum("f2") : null;
    const bayas_cremas = !esFlores ? valNum("crem") : null;
    const bayas_maduras = !esFlores ? valNum("mad") : null;
    const bayas_cosechables = !esFlores ? valNum("bcos") : null;
    const plantas_productivas = !esFlores ? valNum("pprod") : null;
    const plantas_no_productivas = !esFlores ? valNum("pnoprod") : null;

    // Actualizar objeto en memoria para que la tabla superior refleje los valores editados al cambiar de fila
    if (fecha != null) r.Fecha = fecha;
    if (modulo != null) r.Modulo = modulo;
    if (turno != null) r.Turno = turno;
    if (valvula != null) r.Valvula = valvula;
    if (variedad != null) r.VARIEDAD = variedad;
    if (dni != null) r.DNI = dni;
    if (punto != null) r.Punto = punto;
    if (muestra != null) r.Muestra = muestra;
    if (observacion != null) r["Observación"] = observacion;

    if (esFlores) {
      if (botones_florales != null) r["Botones Florales"] = botones_florales;
      if (flores != null) r.Flores = flores;
      if (yemas_hinchadas != null) r["Yemas Hinchadas"] = yemas_hinchadas;
      r["TOTAL ORGANOS"] = Number(r["Botones Florales"] ?? 0) + Number(r.Flores ?? 0);
    } else {
      if (bayas_pequenas != null) r["Bayas Pequeñas"] = bayas_pequenas;
      if (bayas_grandes_verdes != null) r["Bayas Grandes Verdes"] = bayas_grandes_verdes;
      if (fase_1 != null) r["Fase 1"] = fase_1;
      if (fase_2 != null) r["Fase 2"] = fase_2;
      if (bayas_cremas != null) r["Bayas Cremas"] = bayas_cremas;
      if (bayas_maduras != null) r["Bayas Maduras"] = bayas_maduras;
      if (bayas_cosechables != null) r["Bayas Cosechables"] = bayas_cosechables;
      if (plantas_productivas != null) r["Plantas Productivas"] = plantas_productivas;
      if (plantas_no_productivas != null) r["Plantas No Productivas"] = plantas_no_productivas;
      r["TOTAL ORGANOS"] =
        Number(r["Bayas Pequeñas"] ?? 0) +
        Number(r["Bayas Grandes Verdes"] ?? 0) +
        Number(r["Fase 1"] ?? 0) +
        Number(r["Fase 2"] ?? 0) +
        Number(r["Bayas Cremas"] ?? 0) +
        Number(r["Bayas Maduras"] ?? 0);
    }

    const orig = origRowsById.get(r.row_id) || {};
    const numEq = (a, b) => Number(a ?? 0) === Number(b ?? 0);
    const strEq = (a, b) => String(a ?? "").trim() === String(b ?? "").trim();
    const isDirty =
      !strEq(r.Fecha, orig.Fecha) ||
      !strEq(r.Modulo, orig.Modulo) ||
      !numEq(r.Turno, orig.Turno) ||
      !numEq(r.Valvula, orig.Valvula) ||
      (varEl && !strEq(r.VARIEDAD, orig.VARIEDAD)) ||
      (dniEl && !strEq(r.DNI, orig.DNI)) ||
      !numEq(r.Punto, orig.Punto) ||
      !numEq(r.Muestra, orig.Muestra) ||
      !strEq(r["Observación"], orig["Observación"]) ||
      (esFlores
        ? !numEq(r["Botones Florales"], orig["Botones Florales"]) ||
          !numEq(r.Flores, orig.Flores) ||
          !numEq(r["Yemas Hinchadas"], orig["Yemas Hinchadas"])
        : !numEq(r["Bayas Pequeñas"], orig["Bayas Pequeñas"]) ||
          !numEq(r["Bayas Grandes Verdes"], orig["Bayas Grandes Verdes"]) ||
          !numEq(r["Fase 1"], orig["Fase 1"]) ||
          !numEq(r["Fase 2"], orig["Fase 2"]) ||
          !numEq(r["Bayas Cremas"], orig["Bayas Cremas"]) ||
          !numEq(r["Bayas Maduras"], orig["Bayas Maduras"]) ||
          !numEq(r["Bayas Cosechables"], orig["Bayas Cosechables"]) ||
          !numEq(r["Plantas Productivas"], orig["Plantas Productivas"]) ||
          !numEq(r["Plantas No Productivas"], orig["Plantas No Productivas"]));

    if (isDirty) {
      modalDrafts.set(r.row_id, {
        row_id: r.row_id,
        fecha: fecha || null,
        modulo: modulo || null,
        turno,
        valvula,
        variedad: varEl ? variedad || null : null,
        dni: dniEl ? dni || null : null,
        punto,
        muestra,
        botones_florales,
        flores,
        yemas_hinchadas,
        bayas_pequenas,
        bayas_grandes_verdes,
        fase_1,
        fase_2,
        bayas_cremas,
        bayas_maduras,
        bayas_cosechables,
        plantas_productivas,
        plantas_no_productivas,
        observacion,
        categoria_error: categoriaError,
      });
    } else {
      modalDrafts.delete(r.row_id);
    }
    syncSaveBtnLabel();
  };

  STATE.modalDrafts = modalDrafts;
  STATE.captureCurrentModalDraft = captureCurrentFormIntoDraft;

  const isFaltanteModal =
    isFase1Modal &&
    ["Faltante", "Incompleta", "No ejecutada", "Secuencia incompleta"].includes(categoriaError || "");

  const calcNextMissingPunto = () => {
    const existingPts = new Set(payload.filas_actuales.map((x) => Number(x.Punto)).filter((n) => n > 0));
    const maxProg = Number(ctxRow?.pts_programados || 3);
    for (let p = 1; p <= maxProg; p++) {
      if (!existingPts.has(p)) return p;
    }
    return existingPts.size + 1;
  };

  const buildAddPuntoCardHtml = (initiallyVisible) => {
    const nextPto = calcNextMissingPunto();
    const defFecha = ctxRow?.fecha_programada || payload.filas_actuales[0]?.Fecha || new Date().toISOString().slice(0, 10);
    const defVar = ctxRow?.variedad || payload.variedad || payload.filas_actuales[0]?.VARIEDAD || "";
    const defDni = ctxRow?.dni_programado || payload.filas_actuales[0]?.DNI || "";
    const defNom = ctxRow?.evaluador_programado || payload.filas_actuales[0]?.Nombres || "";
    const organAddFields = esFlores
      ? `<div class="rust-field"><label>Botones Florales</label><input id="add_botones" type="number" step="1" value="0" /></div>
         <div class="rust-field"><label>Flores</label><input id="add_flores" type="number" step="1" value="0" /></div>
         <div class="rust-field"><label>Yemas Hinchadas</label><input id="add_yemas" type="number" step="1" value="0" /></div>`
      : `<div class="rust-field"><label>Bayas Pequeñas</label><input id="add_bpeq" type="number" step="1" value="0" /></div>
         <div class="rust-field"><label>Bayas Grandes</label><input id="add_bgra" type="number" step="1" value="0" /></div>
         <div class="rust-field"><label>Fase 1</label><input id="add_f1" type="number" step="1" value="0" /></div>
         <div class="rust-field"><label>Fase 2</label><input id="add_f2" type="number" step="1" value="0" /></div>
         <div class="rust-field"><label>Bayas Cremas</label><input id="add_crem" type="number" step="1" value="0" /></div>
         <div class="rust-field"><label>Bayas Maduras</label><input id="add_mad" type="number" step="1" value="0" /></div>
         <div class="rust-field"><label>Bayas Cosechables</label><input id="add_bcos" type="number" step="1" value="0" /></div>
         <div class="rust-field"><label>Plantas Prod.</label><input id="add_pprod" type="number" step="1" value="0" /></div>
         <div class="rust-field"><label>Plantas No Prod.</label><input id="add_pnoprod" type="number" step="1" value="0" /></div>`;
    return `
      <div id="f1_add_punto_card" class="ek-f1-editor-card" style="${initiallyVisible ? "" : "display:none;"}margin-top:12px;border-color:#93c5fd;background:#eff6ff;">
        <div class="ek-f1-editor-head" style="color:#1e3a8a;">
          <span>+ Agregar punto faltante · M${esc(payload.modulo)}-T${payload.turno}-V${payload.valvula} (${esc(payload.labor)})</span>
          <span style="font-size:11px;font-weight:500;color:#2563eb;">Se guarda directo en BD local (recuerda luego Guardar en Excel)</span>
        </div>
        <div class="rust-edit-grid" style="margin-top:0;">
          <div class="rust-field"><label>Fecha</label><input id="add_fecha" type="text" value="${esc(defFecha)}" /></div>
          <div class="rust-field"><label>Punto</label><input id="add_punto" type="number" step="1" value="${nextPto}" /></div>
          <div class="rust-field"><label>Variedad</label><input id="add_variedad" type="text" value="${esc(defVar)}" /></div>
          <div class="rust-field"><label>DNI Evaluador</label><input id="add_dni" type="text" value="${esc(defDni)}" /></div>
          <div class="rust-field"><label>Evaluador</label><input id="add_nombres" type="text" value="${esc(defNom)}" /></div>
          <div class="rust-field"><label>Muestra</label><input id="add_muestra" type="number" step="1" value="8" /></div>
          ${organAddFields}
          <div class="rust-field" style="grid-column: span 2;">
            <label>Observación</label>
            <input id="add_obs" type="text" value="Agregado manualmente (punto faltante)" />
          </div>
        </div>
        <div style="display:flex;justify-content:flex-end;gap:8px;margin-top:10px;">
          ${initiallyVisible ? "" : `<button type="button" id="btn_cancel_add_punto" class="rust-btn-sm">Cancelar</button>`}
          <button type="button" id="btn_confirm_add_punto" class="rust-btn-sm" style="background:#2563eb;color:#fff;border-color:#1d4ed8;font-weight:600;">Guardar nuevo punto</button>
        </div>
      </div>`;
  };

  const wireAddPuntoEvents = () => {
    const toggleBtn = document.getElementById("btn_toggle_add_punto");
    const addCard = document.getElementById("f1_add_punto_card");
    const cancelBtn = document.getElementById("btn_cancel_add_punto");
    const confirmBtn = document.getElementById("btn_confirm_add_punto");
    if (toggleBtn && addCard) {
      toggleBtn.onclick = () => {
        const vis = addCard.style.display !== "none";
        addCard.style.display = vis ? "none" : "";
        if (!vis) addCard.scrollIntoView({ behavior: "smooth", block: "nearest" });
      };
    }
    if (cancelBtn && addCard) {
      cancelBtn.onclick = () => {
        addCard.style.display = "none";
      };
    }
    if (confirmBtn) {
      confirmBtn.onclick = async () => {
        const numV = (id) => {
          const el = document.getElementById("add_" + id);
          if (!el || el.value === "") return 0;
          const n = parseFloat(el.value);
          return Number.isFinite(n) ? n : 0;
        };
        const nuevo = {
          fecha: (document.getElementById("add_fecha")?.value || "").trim(),
          modulo: String(payload.modulo || modulo),
          turno: Number(payload.turno ?? turno),
          valvula: Number(payload.valvula ?? valvula),
          variedad: (document.getElementById("add_variedad")?.value || "").trim(),
          punto: Math.round(numV("punto")),
          es_flores: esFlores,
          dni: (document.getElementById("add_dni")?.value || "").trim(),
          nombres: (document.getElementById("add_nombres")?.value || "").trim(),
          muestra: numV("muestra") || 8,
          botones_florales: esFlores ? numV("botones") : null,
          flores: esFlores ? numV("flores") : null,
          yemas_hinchadas: esFlores ? numV("yemas") : null,
          bayas_pequenas: !esFlores ? numV("bpeq") : null,
          bayas_grandes_verdes: !esFlores ? numV("bgra") : null,
          fase_1: !esFlores ? numV("f1") : null,
          fase_2: !esFlores ? numV("f2") : null,
          bayas_cremas: !esFlores ? numV("crem") : null,
          bayas_maduras: !esFlores ? numV("mad") : null,
          bayas_cosechables: !esFlores ? numV("bcos") : null,
          plantas_productivas: !esFlores ? numV("pprod") : null,
          plantas_no_productivas: !esFlores ? numV("pnoprod") : null,
          observacion: (document.getElementById("add_obs")?.value || "").trim() || null,
        };
        if (!nuevo.fecha || !nuevo.punto) {
          toast("Ingresa Fecha y número de Punto válidos.", "error");
          return;
        }
        confirmBtn.disabled = true;
        confirmBtn.textContent = "Guardando...";
        try {
          const created = await invoke("agregar_fila", { nuevo });
          toast(`Punto P${created.Punto ?? nuevo.punto} agregado correctamente.`, "success");
          await openTendenciaModal(modulo, turno, valvula, esFlores, created.row_id ?? null, categoriaError, "fase1", ctxRow);
          await renderActiveTab();
        } catch (err) {
          toast("Error agregando punto: " + err, "error");
          confirmBtn.disabled = false;
          confirmBtn.textContent = "Guardar nuevo punto";
        }
      };
    }
  };

  const renderPointEditor = (row) => {
    activeModalRow = row || null;
    syncSaveBtnLabel();
    STATE.editingRow = row
      ? {
          row_id: row.row_id,
          all_row_ids: isConcModal && ctxRow?.row_ids?.length
            ? ctxRow.row_ids
            : payload.filas_actuales.map((x) => x.row_id).filter(Boolean),
          categoria_error: categoriaError,
          esFlores,
          isFase1Modal,
        }
      : null;

    if (!row) {
      delBtn.style.display = "none";
      if (valOkBtn) valOkBtn.style.display = "none";
      const saveBtn0 = document.getElementById("btn_modal_save");
      if (saveBtn0) saveBtn0.style.display = "none";
      if (isFaltanteModal) {
        ed.innerHTML = `
          <div class="ek-f1-banner">
            <div>
              <b>${esc(categoriaError || "Faltante")}</b> · 0 registros en BD para <b>M${esc(payload.modulo)}-T${payload.turno}-V${payload.valvula}</b> (${esc(ctxRow?.variedad || payload.variedad || "—")})
              <div style="font-size:11.5px;color:#64748b;margin-top:2px;">Programados: <b>${ctxRow?.pts_programados ?? "—"}</b> punto(s) · Evaluador: ${esc(ctxRow?.evaluador_programado || "—")} (${esc(ctxRow?.dni_programado || "—")})</div>
            </div>
            <span class="rust-pill sev-alta">${esc(payload.labor)}</span>
          </div>
          ${buildAddPuntoCardHtml(true)}`;
        wireAddPuntoEvents();
        return;
      }
      ed.innerHTML = `<p style="font-size:12.5px;color:#64748b;">No hay fila editable cargada para esta válvula en el filtro actual.</p>`;
      return;
    }

    const isReadOnlySummary =
      isFase1Modal && ["Eval. No Asignado", "Fuera de Fecha", "Detalle Datos"].includes(categoriaError || "");
    // Paridad Conteo R: Digitación, Mala Evaluación, Plantas Totales, Concurrencia y Cosechables no eliminan registros; Duplicidad / F1 Sobrante sí permiten eliminar
    const allowDeleteInModal = !isReadOnlySummary && !isDigModal && !isMalaModal && !isPlantasModal && !isConcModal && !isCosechModal;
    const saveBtn = document.getElementById("btn_modal_save");

    delBtn.style.display = allowDeleteInModal ? "" : "none";
    if (saveBtn) saveBtn.style.display = isReadOnlySummary ? "none" : "";
    if (valOkBtn) valOkBtn.style.display = isDigModal || isMalaModal || isPlantasModal || isConcModal || isCosechModal ? "" : "none";
    const numField = (id, lbl, val) =>
      `<div class="rust-field"><label>${lbl}</label><input id="ed_${id}" type="number" step="1" value="${val ?? 0}" /></div>`;

    const switcherHtml =
      payload.filas_actuales.length > 1
        ? `<div style="display:flex;gap:6px;flex-wrap:wrap;margin:6px 0 10px;">
            ${payload.filas_actuales
              .map(
                (pt) =>
                  `<button type="button" class="rust-subtab-btn ${pt.row_id === row.row_id ? "is-active" : ""}" data-switch-row="${pt.row_id}">Punto ${pt.Punto ?? "-"} (${esc(pt.Fecha)}) · ${esc(pt.DNI || "")}</button>`
              )
              .join("")}
           </div>`
        : "";

    if (isDetalleDatos) {
      const extractTime = (s) => {
        const str = String(s || "").trim();
        const m = str.match(/\d{2}:\d{2}(:\d{2})?/);
        return m ? m[0] : "—";
      };
      const fmtFullTs = (s) => {
        const str = String(s || "").trim();
        return str || "Sin registro";
      };
      const mues = Math.max(1, Number(row.Muestra || 0));
      const totOrg = Number(row["TOTAL ORGANOS"] ?? 0);
      const orgPl = (totOrg / mues).toFixed(1);
      const fSubRaw = row["Fecha Subida"] || row["Fecha de Subida"] || "";
      const fEvalRaw = row["Evaluación Fecha"] || "";
      const obsTxt = String(row["Observación"] || "").trim();

      const organItems = esFlores
        ? [
            { lbl: "Botones", val: row["Botones Florales"] ?? 0 },
            { lbl: "Flores", val: row.Flores ?? 0 },
            { lbl: "Yemas", val: row["Yemas Hinchadas"] ?? 0 },
          ]
        : [
            { lbl: "B. Peq.", val: row["Bayas Pequeñas"] ?? 0 },
            { lbl: "B. Verdes", val: row["Bayas Grandes Verdes"] ?? 0 },
            { lbl: "Fase 1", val: row["Fase 1"] ?? 0 },
            { lbl: "Fase 2", val: row["Fase 2"] ?? 0 },
            { lbl: "Cremas", val: row["Bayas Cremas"] ?? 0 },
            { lbl: "Maduras", val: row["Bayas Maduras"] ?? 0 },
            { lbl: "Cosech.", val: row["Bayas Cosechables"] ?? 0 },
          ];

      const pillsHtml =
        payload.filas_actuales.length > 1
          ? `<div class="ek-det-pills">
              ${payload.filas_actuales
                .map(
                  (pt) =>
                    `<button type="button" class="ek-det-pill ${pt.row_id === row.row_id ? "is-active" : ""}" data-switch-row="${pt.row_id}">
                      <span>Punto ${pt.Punto ?? "-"}</span>
                      <span class="ek-det-pill-sub">${esc(extractTime(pt["Fecha Subida"] || pt["Fecha de Subida"]))}</span>
                    </button>`
                )
                .join("")}
            </div>`
          : "";

      const summaryRowsHtml = payload.filas_actuales
        .map((pt) => {
          const isSel = pt.row_id === row.row_id;
          const pMues = Math.max(1, Number(pt.Muestra || 0));
          const pTot = Number(pt["TOTAL ORGANOS"] ?? 0);
          const pSub = pt["Fecha Subida"] || pt["Fecha de Subida"] || "";
          const pEvalH = extractTime(pt["Evaluación Fecha"]);
          return `<tr class="${isSel ? "is-selected" : ""}" data-switch-row="${pt.row_id}" style="cursor:pointer;">
            <td><b>P${pt.Punto ?? "-"}</b></td>
            <td style="font-variant-numeric:tabular-nums;">${esc(pt.Fecha || "—")}</td>
            <td style="font-variant-numeric:tabular-nums;color:#475569;">${esc(pEvalH)}</td>
            <td style="font-variant-numeric:tabular-nums;font-weight:600;color:#0f172a;">${esc(pSub || "—")}</td>
            <td>${esc(pt.Nombres || "—")}</td>
            <td style="text-align:right;font-variant-numeric:tabular-nums;">${pt.Muestra ?? 0}</td>
            <td style="text-align:right;font-weight:700;font-variant-numeric:tabular-nums;">${pTot}</td>
            <td style="text-align:right;color:#2563eb;font-weight:600;font-variant-numeric:tabular-nums;">${(pTot / pMues).toFixed(1)}</td>
          </tr>`;
        })
        .join("");

      ed.innerHTML = `
        <div class="ek-det-shell">
          <div class="ek-det-top">
            <div>
              <div class="ek-det-kicker">Vista de solo lectura · ${esc(row.Semana || "")} ${row.Dia ? "· " + esc(row.Dia) : ""}</div>
              <div class="ek-det-heading">Punto ${row.Punto ?? "-"} · ${esc(row.Nombres || "—")} <span class="ek-det-dni">DNI ${esc(row.DNI || "—")}</span></div>
            </div>
            ${pillsHtml}
          </div>

          <div class="ek-det-grid">
            <div class="ek-det-card is-highlight">
              <div class="ek-det-lbl">Fecha y Hora de Subida</div>
              <div class="ek-det-val-lg">${esc(fmtFullTs(fSubRaw))}</div>
              <div class="ek-det-sub">Registro en servidor / reporte</div>
            </div>
            <div class="ek-det-card">
              <div class="ek-det-lbl">Evaluación en Campo</div>
              <div class="ek-det-val-lg">${esc(fEvalRaw || row.Fecha || "—")}</div>
              <div class="ek-det-sub">Fecha: ${esc(row.Fecha || "—")} · Hora: ${esc(extractTime(fEvalRaw))}</div>
            </div>
            <div class="ek-det-card">
              <div class="ek-det-lbl">Ubicación y Variedad</div>
              <div class="ek-det-val-lg">M${esc(row.Modulo || payload.modulo)} · T${row.Turno ?? payload.turno} · V${row.Valvula ?? payload.valvula}</div>
              <div class="ek-det-sub">${esc(row.VARIEDAD || payload.variedad || "—")} · Muestra: ${row.Muestra ?? 0} pl.</div>
            </div>
            <div class="ek-det-card">
              <div class="ek-det-lbl">Resumen de Conteo</div>
              <div class="ek-det-val-lg">${totOrg} <span class="ek-det-unit">órg.</span></div>
              <div class="ek-det-sub">Promedio: <b>${orgPl} órg./planta</b></div>
            </div>
          </div>

          <div class="ek-det-organs">
            <div class="ek-det-section-title">Desglose por estadio (${esc(payload.labor)})</div>
            <div class="ek-det-organ-strip">
              ${organItems
                .map(
                  (it) => `<div class="ek-det-organ-cell">
                    <span class="ek-det-organ-lbl">${esc(it.lbl)}</span>
                    <span class="ek-det-organ-val">${it.val}</span>
                  </div>`
                )
                .join("")}
              <div class="ek-det-organ-cell is-total">
                <span class="ek-det-organ-lbl">Tot. Órg.</span>
                <span class="ek-det-organ-val">${totOrg}</span>
              </div>
              ${
                !esFlores
                  ? `<div class="ek-det-organ-cell">
                       <span class="ek-det-organ-lbl">Pl. Prod.</span>
                       <span class="ek-det-organ-val">${row["Plantas Productivas"] ?? 0}</span>
                     </div>
                     <div class="ek-det-organ-cell">
                       <span class="ek-det-organ-lbl">Pl. No Prod.</span>
                       <span class="ek-det-organ-val">${row["Plantas No Productivas"] ?? 0}</span>
                     </div>
                     <div class="ek-det-organ-cell is-total">
                       <span class="ek-det-organ-lbl">Tot. Pl.</span>
                       <span class="ek-det-organ-val">${Number(row["Plantas Productivas"] ?? 0) + Number(row["Plantas No Productivas"] ?? 0)}</span>
                     </div>`
                  : ""
              }
            </div>
          </div>

          ${
            obsTxt
              ? `<div class="ek-det-obs"><span>Observación:</span> ${esc(obsTxt)}</div>`
              : ""
          }

          ${
            payload.filas_actuales.length > 1
              ? `<div class="ek-det-table-block">
                  <div class="ek-det-section-title">Todos los puntos de M${esc(payload.modulo)}-T${payload.turno}-V${payload.valvula} (${payload.filas_actuales.length})</div>
                  <div class="ek-f1-table-wrap" style="margin:0;">
                    <table class="ek-f1-table">
                      <thead>
                        <tr>
                          <th>Pto</th>
                          <th>Fecha</th>
                          <th>Hora Eval.</th>
                          <th>Fecha y Hora Subida</th>
                          <th>Evaluador</th>
                          <th style="text-align:right;">Mues.</th>
                          <th style="text-align:right;">Tot. Órg.</th>
                          <th style="text-align:right;">Órg/Pl</th>
                        </tr>
                      </thead>
                      <tbody>${summaryRowsHtml}</tbody>
                    </table>
                  </div>
                </div>`
              : ""
          }
        </div>`;
    } else if (isFase1Modal) {
      // Contar repeticiones por número de punto para marcar visualmente qué está duplicado
      const ptoCounts = {};
      payload.filas_actuales.forEach((pt) => {
        const k = pt.Punto ?? 0;
        ptoCounts[k] = (ptoCounts[k] || 0) + 1;
      });

      const organHeaders = esFlores
        ? `<th style="text-align:right;">Bot.</th><th style="text-align:right;">Flo.</th><th style="text-align:right;">Yem.</th>`
        : `<th style="text-align:right;">B.Peq</th><th style="text-align:right;">B.Ver</th><th style="text-align:right;">F1</th><th style="text-align:right;">F2</th><th style="text-align:right;">Cre.</th><th style="text-align:right;">Mad.</th><th style="text-align:right;">Cos.</th>`;

      const varEsperada = (payload.variedad || "").trim().toUpperCase();
      const extractTime = (s) => {
        const str = String(s || "").trim();
        const m = str.match(/\d{2}:\d{2}(:\d{2})?/);
        return m ? m[0] : "—";
      };

      const rowsHtml = payload.filas_actuales
        .map((pt, idx) => {
          const isSel = pt.row_id === row.row_id;
          const cnt = ptoCounts[pt.Punto ?? 0] || 1;
          const varPt = String(pt.VARIEDAD || "—").trim().toUpperCase();
          const varMismatch = varEsperada && varPt !== "—" && varPt !== varEsperada;
          const varHtml = varMismatch
            ? `<span class="rust-pill sev-critica" title="Variedad distinta a la esperada (${esc(varEsperada)})">${esc(varPt)}</span>`
            : `<span style="font-weight:600;">${esc(varPt)}</span>`;
          const tagHtml =
            cnt > 1
              ? `<span class="rust-pill sev-media">Rep. (${cnt}×)</span>`
              : `<span class="rust-pill sev-baja">Único</span>`;
          const horaEval = extractTime(pt["Evaluación Fecha"]);
          const horaSub = extractTime(pt["Fecha Subida"] || pt["Fecha de Subida"]);
          const organCells = esFlores
            ? `<td style="text-align:right;">${pt["Botones Florales"] ?? 0}</td>
               <td style="text-align:right;">${pt.Flores ?? 0}</td>
               <td style="text-align:right;">${pt["Yemas Hinchadas"] ?? 0}</td>`
            : `<td style="text-align:right;">${pt["Bayas Pequeñas"] ?? 0}</td>
               <td style="text-align:right;">${pt["Bayas Grandes Verdes"] ?? 0}</td>
               <td style="text-align:right;">${pt["Fase 1"] ?? 0}</td>
               <td style="text-align:right;">${pt["Fase 2"] ?? 0}</td>
               <td style="text-align:right;">${pt["Bayas Cremas"] ?? 0}</td>
               <td style="text-align:right;">${pt["Bayas Maduras"] ?? 0}</td>
               <td style="text-align:right;">${pt["Bayas Cosechables"] ?? 0}</td>`;
          const editedPillF1 = modalDrafts.has(pt.row_id)
            ? ` <span class="rust-pill" style="font-size:9.5px;padding:1px 6px;margin-left:3px;background:#DBEAFE;color:#1D4ED8;border:1px solid #93C5FD;">Editado</span>`
            : "";
          return `<tr class="${isSel ? "is-selected" : ""}" data-switch-row="${pt.row_id}">
            <td style="color:#64748b;font-weight:600;">#${idx + 1}</td>
            <td><b>P${pt.Punto ?? "-"}</b>${editedPillF1}</td>
            <td>${varHtml}</td>
            <td>${esc(pt.Fecha || "—")}</td>
            <td style="color:#475569;">${esc(horaEval)}</td>
            <td style="color:#475569;">${esc(horaSub)}</td>
            <td>${esc(pt.Nombres || "—")} <span style="color:#64748b;">(${esc(pt.DNI || "")})</span></td>
            <td style="text-align:right;font-weight:600;">${pt.Muestra ?? 0}</td>
            ${organCells}
            <td style="text-align:right;font-weight:700;">${pt["TOTAL ORGANOS"] ?? 0}</td>
            <td style="max-width:140px;overflow:hidden;text-overflow:ellipsis;color:#475569;" title="${esc(pt["Observación"] || "")}">${esc(pt["Observación"] || "—")}</td>
            <td>${tagHtml}</td>
            ${
              allowDeleteInModal
                ? `<td style="text-align:right;"><button type="button" class="ek-f1-del-mini" data-quick-del="${pt.row_id}">Eliminar</button></td>`
                : ""
            }
          </tr>`;
        })
        .join("");

      const activeIdx = payload.filas_actuales.findIndex((x) => x.row_id === row.row_id) + 1;

      ed.innerHTML = `
        <div class="ek-f1-banner">
          <div>
            <b>${esc(categoriaError || "Incidencia Fase 1")}</b> · ${payload.filas_actuales.length} registro(s) en <b>M${esc(payload.modulo)}-T${payload.turno}-V${payload.valvula}</b> (${esc(payload.variedad || "—")})
            ${
              isReadOnlySummary
                ? `<div style="font-size:11.5px;color:#64748b;margin-top:2px;">Vista de solo lectura · Esta incidencia se registra automáticamente en el log al consolidar y no requiere edición ni eliminación.</div>`
                : ""
            }
          </div>
          <div style="display:flex;align-items:center;gap:8px;flex-wrap:wrap;">
            ${
              isFaltanteModal
                ? `<button type="button" id="btn_toggle_add_punto" class="rust-btn-sm" style="background:#2563eb;color:#fff;border-color:#1d4ed8;font-weight:600;">+ Agregar punto faltante</button>`
                : ""
            }
            <span class="rust-pill sev-alta">${esc(payload.labor)}</span>
          </div>
        </div>

        <div class="ek-f1-table-wrap">
          <table class="ek-f1-table">
            <thead>
              <tr>
                <th>#</th>
                <th>Pto</th>
                <th>Variedad</th>
                <th>Fecha</th>
                <th>Hora Eval.</th>
                <th>Hora Sub.</th>
                <th>Evaluador</th>
                <th style="text-align:right;">Mues.</th>
                ${organHeaders}
                <th style="text-align:right;">Tot. Órg.</th>
                <th>Observación</th>
                <th>Estado</th>
                ${allowDeleteInModal ? `<th style="text-align:right;">Acción</th>` : ""}
              </tr>
            </thead>
            <tbody>${rowsHtml}</tbody>
          </table>
        </div>

        ${
          isReadOnlySummary
            ? `<div class="ek-kv-card">
                <div class="ek-kv-row"><div class="ek-kv-key">Válvula / Variedad</div><div class="ek-kv-val"><span class="ek-kv-code">M${esc(payload.modulo)}-T${payload.turno}-V${payload.valvula} · ${esc(row.VARIEDAD || payload.variedad || "—")}</span></div></div>
                <div class="ek-kv-row"><div class="ek-kv-key">Evaluador que subió</div><div class="ek-kv-val"><b>${esc(row.Nombres || "—")}</b><span class="ek-kv-hint">DNI ${esc(row.DNI || "—")}</span></div></div>
                <div class="ek-kv-row"><div class="ek-kv-key">Fecha Eval. / Subida</div><div class="ek-kv-val"><span>${esc(row.Fecha || "—")}</span><span class="ek-kv-hint">Subida: ${esc(row["Fecha Subida"] || row["Fecha de Subida"] || "—")}</span></div></div>
                <div class="ek-kv-row"><div class="ek-kv-key">Observación</div><div class="ek-kv-val"><span>${esc(row["Observación"] || "—")}</span></div></div>
              </div>`
            : `<div class="ek-f1-editor-card">
                <div class="ek-f1-editor-head">
                  <span>Editando registro #${activeIdx} · Punto ${row.Punto ?? "-"} (${esc(row.Nombres || "—")})</span>
                  <span style="font-size:11.5px;font-weight:500;color:#64748b;">Haz clic en otra fila arriba para cambiar de registro</span>
                </div>
                <div class="rust-edit-grid" style="margin-top:0;">
                  <div class="rust-field"><label>Fecha</label><input id="ed_fecha" type="text" value="${esc(row.Fecha || "")}" /></div>
                  <div class="rust-field"><label>Módulo</label><input id="ed_modulo" type="text" value="${esc(row.Modulo || "")}" /></div>
                  ${numField("turno", "Turno", row.Turno)}
                  ${numField("valvula", "Válvula", row.Valvula)}
                  <div class="rust-field"><label>Variedad</label><input id="ed_variedad" type="text" value="${esc(row.VARIEDAD || "")}" /></div>
                  ${numField("punto", "Punto", row.Punto)}
                  <div class="rust-field"><label>DNI Evaluador</label><input id="ed_dni" type="text" value="${esc(row.DNI || "")}" /></div>
                  ${numField("muestra", "Muestra", row.Muestra)}
                  <div class="rust-field" style="grid-column: span 2;">
                    <label>Observación</label>
                    <input id="ed_obs" type="text" value="${esc(row["Observación"] || "")}" placeholder="Observación opcional..." />
                  </div>
                </div>
              </div>`
        }
        ${isFaltanteModal ? buildAddPuntoCardHtml(false) : ""}`;

      if (isFaltanteModal) {
        wireAddPuntoEvents();
      }

      // Eliminación directa desde cada fila de la tabla comparativa
      ed.querySelectorAll("[data-quick-del]").forEach((btn) => {
        btn.onclick = async (ev) => {
          ev.stopPropagation();
          const rid = Number(btn.dataset.quickDel);
          if (!confirm("¿Eliminar este registro específico?")) return;
          try {
            await invoke("eliminar_filas", { rowIds: [rid] });
            toast("Registro eliminado.", "success");
            await openTendenciaModal(modulo, turno, valvula, esFlores, null, categoriaError, "fase1");
            await renderActiveTab();
          } catch (err) {
            toast("Error eliminando: " + err, "error");
          }
        };
      });
    } else {
      // MODAL FASE 2 — PARIDAD 1:1 CON CONTEO R (Banner diagnóstico + 4 KPIs + Gráfico con selector de estadio + Tabla de puntos + Editor inline)
      let bannerHtml = "";
      let kpisHtml = "";
      const chartTitle = isDigModal
        ? "Secuencia Semanal (P1 vs P2)"
        : isMalaModal
        ? "Evolución Histórica Agrupada"
        : "Tendencia Histórica Semanal";
      const chartBadge = isDigModal
        ? "Validación P1 vs P2 · Misma semana y válvula"
        : isMalaModal
        ? "Módulo-Turno-Válvula vs Histórico"
        : "Órganos / Planta";

      if (isDigModal && ctxRow) {
        const sc = sevClsOf(ctxRow.severidad);
        const obsVal = ctxRow.org_por_planta ?? 0;
        const peerRow = payload.filas_actuales.find((pt) => pt.row_id !== row.row_id);
        const peerOrgPl = peerRow
          ? Math.round(((peerRow["TOTAL ORGANOS"] || 0) / Math.max(1, peerRow.Muestra || 1)) * 10) / 10
          : null;
        const deltaHistTxt =
          prom4Calc && prom4Calc > 0
            ? `${(((obsVal - prom4Calc) / prom4Calc) * 100 >= 0 ? "+" : "")}${(((obsVal - prom4Calc) / prom4Calc) * 100).toFixed(1)}% vs prom. 4 sem`
            : "Sin referencia previa";
        const deltaParTxt =
          peerOrgPl !== null
            ? `${obsVal - peerOrgPl >= 0 ? "+" : ""}${(obsVal - peerOrgPl).toFixed(1)} órg./pl. vs P${peerRow.Punto ?? "?"}`
            : "Punto único en semana";

        bannerHtml = `
          <div class="dig-modal-banner ${sc}">
            <div class="dig-modal-banner-left">
              <span class="dig-modal-banner-dot ${sc}"></span>
              <div>
                <div class="dig-modal-banner-title">${esc(ctxRow.detalle)}</div>
                <div class="dig-modal-banner-sub">Categoría: ${esc(ctxRow.categoria || ctxRow.tipo_error)} · Punto ${ctxRow.punto} · Fecha: ${esc(ctxRow.fecha)} · Evaluador: ${esc(ctxRow.nombres)}</div>
              </div>
            </div>
            <span class="dig-modal-sev-badge ${sc}">${esc(ctxRow.severidad)}</span>
          </div>`;

        kpisHtml = `
          <div class="dig-modal-kpis">
            <div class="dig-modal-kpi is-alert">
              <span class="dig-modal-kpi-lbl">Observado (P${ctxRow.punto})</span>
              <span class="dig-modal-kpi-val">${obsVal} órg./pl.</span>
              <span class="dig-modal-kpi-sub">${esc(deltaHistTxt)}</span>
            </div>
            <div class="dig-modal-kpi">
              <span class="dig-modal-kpi-lbl">${peerRow ? `Punto Par Sem. (P${peerRow.Punto})` : "Punto Par Sem."}</span>
              <span class="dig-modal-kpi-val">${peerOrgPl !== null ? `${peerOrgPl} órg./pl.` : "N/A"}</span>
              <span class="dig-modal-kpi-sub">${esc(deltaParTxt)}</span>
            </div>
            <div class="dig-modal-kpi">
              <span class="dig-modal-kpi-lbl">Prom. Prev. (Últ. 4 sem)</span>
              <span class="dig-modal-kpi-val">${prom4Calc !== null ? `${prom4Calc} órg./pl.` : "N/A"}</span>
              <span class="dig-modal-kpi-sub">Referencia histórica válvula</span>
            </div>
            <div class="dig-modal-kpi">
              <span class="dig-modal-kpi-lbl">Semanas en Historial</span>
              <span class="dig-modal-kpi-val">${nSemsHist} sem.</span>
              <span class="dig-modal-kpi-sub">${esc(rangoSemsTxt)}</span>
            </div>
          </div>`;
      } else if (isMalaModal && ctxRow) {
        const sc = sevClsOf(ctxRow.severidad);
        const difAbs = (ctxRow.prom_actual - ctxRow.prom_anterior).toFixed(1);
        const difAbsTxt = `${Number(difAbs) >= 0 ? "+" : ""}${difAbs} órg./pl. vs S${ctxRow.sem_anterior}`;
        const p4 = ctxRow.prom_hist_4sem ?? prom4Calc;
        const delta4sTxt =
          p4 && p4 > 0
            ? `${(((ctxRow.prom_actual - p4) / p4) * 100 >= 0 ? "+" : "")}${(((ctxRow.prom_actual - p4) / p4) * 100).toFixed(1)}% vs prom. 4 sem`
            : "Referencia histórica válvula";
        const varDirTxt =
          ctxRow.var_dir_pct !== null && ctxRow.var_dir_pct !== undefined
            ? `${ctxRow.var_dir_pct >= 0 ? "+" : ""}${ctxRow.var_dir_pct}% (pares ${ctxRow.peer_med_pct >= 0 ? "+" : ""}${ctxRow.peer_med_pct}%)`
            : `${ctxRow.var_pct}%`;

        bannerHtml = `
          <div class="dig-modal-banner ${sc}">
            <div class="dig-modal-banner-left">
              <span class="dig-modal-banner-dot ${sc}"></span>
              <div>
                <div class="dig-modal-banner-title">${esc(ctxRow.detalle)}</div>
                <div class="dig-modal-banner-sub">Agrupado (${ctxRow.puntos} pts: ${esc(ctxRow.detalle_puntos)}) · ${esc(ctxRow.semana)} (${esc(ctxRow.fecha)}) · Evaluador(es): ${esc(ctxRow.nombres)}</div>
              </div>
            </div>
            <span class="dig-modal-sev-badge ${sc}">${esc(ctxRow.severidad)}</span>
          </div>`;

        kpisHtml = `
          <div class="dig-modal-kpis">
            <div class="dig-modal-kpi is-alert">
              <span class="dig-modal-kpi-lbl">Actual (${esc(ctxRow.semana)})</span>
              <span class="dig-modal-kpi-val">${ctxRow.prom_actual} órg./pl.</span>
              <span class="dig-modal-kpi-sub">${esc(varDirTxt)}</span>
            </div>
            <div class="dig-modal-kpi">
              <span class="dig-modal-kpi-lbl">Eval. Anterior (S${ctxRow.sem_anterior})</span>
              <span class="dig-modal-kpi-val">${ctxRow.prom_anterior} órg./pl.</span>
              <span class="dig-modal-kpi-sub">${esc(difAbsTxt)}</span>
            </div>
            <div class="dig-modal-kpi">
              <span class="dig-modal-kpi-lbl">Prom. Prev. (Últ. 4 sem)</span>
              <span class="dig-modal-kpi-val">${p4 !== null ? `${p4} órg./pl.` : "N/A"}</span>
              <span class="dig-modal-kpi-sub">${esc(delta4sTxt)}</span>
            </div>
            <div class="dig-modal-kpi">
              <span class="dig-modal-kpi-lbl">Puntos / Historial</span>
              <span class="dig-modal-kpi-val">${ctxRow.puntos} pts · ${nSemsHist} sem.</span>
              <span class="dig-modal-kpi-sub">${esc(rangoSemsTxt)}</span>
            </div>
          </div>`;
      } else if (isDupModal && ctxRow) {
        const sc = sevClsOf(ctxRow.severidad);
        bannerHtml = `
          <div class="dig-modal-banner ${sc}">
            <div class="dig-modal-banner-left">
              <span class="dig-modal-banner-dot ${sc}"></span>
              <div>
                <div class="dig-modal-banner-title">${esc(ctxRow.dictamen)}</div>
                <div class="dig-modal-banner-sub">Acción requerida: ${esc(ctxRow.accion_requerida)} · Fecha: ${esc(ctxRow.fecha)} · Punto ${ctxRow.punto}</div>
              </div>
            </div>
            <span class="dig-modal-sev-badge ${sc}">${esc(ctxRow.severidad)}</span>
          </div>`;

        kpisHtml = `
          <div class="dig-modal-kpis">
            <div class="dig-modal-kpi is-alert">
              <span class="dig-modal-kpi-lbl">Repeticiones</span>
              <span class="dig-modal-kpi-val">${ctxRow.repeticiones}×</span>
              <span class="dig-modal-kpi-sub">Mismo día · válvula · punto</span>
            </div>
            <div class="dig-modal-kpi">
              <span class="dig-modal-kpi-lbl">Punto</span>
              <span class="dig-modal-kpi-val">P${ctxRow.punto}</span>
              <span class="dig-modal-kpi-sub">${esc(ctxRow.fecha)}</span>
            </div>
            <div class="dig-modal-kpi">
              <span class="dig-modal-kpi-lbl">Total Órganos</span>
              <span class="dig-modal-kpi-val">${ctxRow.total_organos}</span>
              <span class="dig-modal-kpi-sub">${esc(payload.labor)}</span>
            </div>
            <div class="dig-modal-kpi">
              <span class="dig-modal-kpi-lbl">Evaluador</span>
              <span class="dig-modal-kpi-val" style="font-size:13px;">${esc(ctxRow.dni)}</span>
              <span class="dig-modal-kpi-sub">${esc(ctxRow.nombres)}</span>
            </div>
          </div>`;
      } else if (isPlantasModal && ctxRow) {
        const sc = sevClsOf(ctxRow.severidad);
        const ppCur = Number(row["Plantas Productivas"] ?? ctxRow.plantas_productivas ?? 0);
        const pnpCur = Number(row["Plantas No Productivas"] ?? ctxRow.plantas_no_productivas ?? 0);
        const sumaCur = ppCur + pnpCur;
        const fueraCur = ctxRow.max_censo > 0 && (sumaCur < ctxRow.min_censo || sumaCur > ctxRow.max_censo);
        const esSoloDispPl = !String(ctxRow.tipo_alerta || "").includes("Rango Censo");
        const subTxtPl = esSoloDispPl
          ? `Los puntos de esta válvula tienen valores muy distintos entre sí. Revisa <b>Plantas Prod.</b> y <b>Plantas No Prod.</b> o valida como correcto si el campo está así.`
          : `La suma de <b>Plantas Prod.</b> + <b>Plantas No Prod.</b> está fuera del rango del Censo 2026 (${ctxRow.n_lineas || "—"} líneas censadas). Corrige los valores o valida como correcto.`;
        bannerHtml = `
          <div class="dig-modal-banner ${sc}">
            <div class="dig-modal-banner-left">
              <span class="dig-modal-banner-dot ${sc}"></span>
              <div>
                <div class="dig-modal-banner-title">${esc(ctxRow.detalle)}</div>
                <div class="dig-modal-banner-sub">${subTxtPl}</div>
              </div>
            </div>
            <span class="dig-modal-sev-badge ${sc}">${esc(ctxRow.severidad)}</span>
          </div>`;

        kpisHtml = `
          <div class="dig-modal-kpis">
            <div class="dig-modal-kpi ${fueraCur ? "is-alert" : ""}" id="pt_kpi_suma_card">
              <span class="dig-modal-kpi-lbl">Suma Evaluada (P${row.Punto ?? ctxRow.punto})</span>
              <span class="dig-modal-kpi-val" id="pt_kpi_suma_val">${sumaCur} pl.</span>
              <span class="dig-modal-kpi-sub" id="pt_kpi_suma_sub">${fueraCur ? "Fuera del rango Censo" : "Dentro del rango Censo"}</span>
            </div>
            <div class="dig-modal-kpi">
              <span class="dig-modal-kpi-lbl">Rango Censo 2026</span>
              <span class="dig-modal-kpi-val">${ctxRow.min_censo} – ${ctxRow.max_censo} pl.</span>
              <span class="dig-modal-kpi-sub">${esc(ctxRow.variedad || payload.variedad || "")} · ${ctxRow.n_lineas || 0} líneas</span>
            </div>
            <div class="dig-modal-kpi">
              <span class="dig-modal-kpi-lbl">Plantas Productivas</span>
              <span class="dig-modal-kpi-val">${ppCur}</span>
              <span class="dig-modal-kpi-sub">Valor actual en BD</span>
            </div>
            <div class="dig-modal-kpi">
              <span class="dig-modal-kpi-lbl">Plantas No Productivas</span>
              <span class="dig-modal-kpi-val">${pnpCur}</span>
              <span class="dig-modal-kpi-sub">Valor actual en BD</span>
            </div>
          </div>`;
      } else if (isConcModal && ctxRow) {
        const sc = sevClsOf(ctxRow.severidad);
        bannerHtml = `
          <div class="dig-modal-banner ${sc}">
            <div class="dig-modal-banner-left">
              <span class="dig-modal-banner-dot ${sc}"></span>
              <div>
                <div class="dig-modal-banner-title">Concurrencia detectada en ${esc(ctxRow.estadio)} · Valor ${ctxRow.valor_repetido}</div>
                <div class="dig-modal-banner-sub">${esc(ctxRow.nombres)} (DNI ${esc(ctxRow.dni)}) repitió el valor <b>${ctxRow.valor_repetido}</b> el <b>${esc(ctxRow.fecha)}</b> en <b>${ctxRow.n_valvulas} válvulas</b> (${ctxRow.n_puntos} puntos): ${esc(ctxRow.valvulas_detalle)}</div>
              </div>
            </div>
            <span class="dig-modal-sev-badge ${sc}">${esc(ctxRow.severidad)}</span>
          </div>`;

        kpisHtml = `
          <div class="dig-modal-kpis">
            <div class="dig-modal-kpi is-alert">
              <span class="dig-modal-kpi-lbl">Valor Repetido</span>
              <span class="dig-modal-kpi-val">${ctxRow.valor_repetido}</span>
              <span class="dig-modal-kpi-sub">${esc(ctxRow.estadio)}</span>
            </div>
            <div class="dig-modal-kpi is-alert">
              <span class="dig-modal-kpi-lbl">Válvulas Distintas</span>
              <span class="dig-modal-kpi-val">${ctxRow.n_valvulas} válv.</span>
              <span class="dig-modal-kpi-sub">Umbral alerta: &gt; 3 válvulas</span>
            </div>
            <div class="dig-modal-kpi">
              <span class="dig-modal-kpi-lbl">Puntos Repetidos</span>
              <span class="dig-modal-kpi-val">${ctxRow.n_puntos} ptos</span>
              <span class="dig-modal-kpi-sub">${esc(ctxRow.fecha)}</span>
            </div>
            <div class="dig-modal-kpi">
              <span class="dig-modal-kpi-lbl">Módulos</span>
              <span class="dig-modal-kpi-val" style="font-size:14px;">M${esc(ctxRow.modulo)}</span>
              <span class="dig-modal-kpi-sub">${esc(ctxRow.labor)}</span>
            </div>
          </div>`;
      } else if (isCosechModal && ctxRow) {
        const sc = sevClsOf(ctxRow.severidad);
        bannerHtml = `
          <div class="dig-modal-banner ${sc}">
            <div class="dig-modal-banner-left">
              <span class="dig-modal-banner-dot ${sc}"></span>
              <div>
                <div class="dig-modal-banner-title">${esc(ctxRow.detalle)}</div>
                <div class="dig-modal-banner-sub">Esta válvula-variedad no estaba marcada para evaluar <b>Bayas Cosechables</b> el día <b>${esc(ctxRow.dia)}</b>. Edita el valor a 0 o corrige los datos y guarda.</div>
              </div>
            </div>
            <span class="dig-modal-sev-badge ${sc}">${esc(ctxRow.severidad)}</span>
          </div>`;

        kpisHtml = `
          <div class="dig-modal-kpis">
            <div class="dig-modal-kpi is-alert">
              <span class="dig-modal-kpi-lbl">Bayas Cosechables (P${row.Punto ?? ctxRow.punto})</span>
              <span class="dig-modal-kpi-val">${row["Bayas Cosechables"] ?? ctxRow.bayas_cosechables}</span>
              <span class="dig-modal-kpi-sub">No programado para ${esc(ctxRow.dia)}</span>
            </div>
            <div class="dig-modal-kpi">
              <span class="dig-modal-kpi-lbl">Día / Fecha</span>
              <span class="dig-modal-kpi-val">${esc(ctxRow.dia)}</span>
              <span class="dig-modal-kpi-sub">${esc(ctxRow.fecha)}</span>
            </div>
            <div class="dig-modal-kpi">
              <span class="dig-modal-kpi-lbl">Ubicación</span>
              <span class="dig-modal-kpi-val">M${esc(ctxRow.modulo)}-T${ctxRow.turno}-V${ctxRow.valvula}</span>
              <span class="dig-modal-kpi-sub">${esc(ctxRow.variedad || payload.variedad || "")}</span>
            </div>
            <div class="dig-modal-kpi">
              <span class="dig-modal-kpi-lbl">Evaluador</span>
              <span class="dig-modal-kpi-val" style="font-size:13px;">${esc(ctxRow.dni)}</span>
              <span class="dig-modal-kpi-sub">${esc(ctxRow.nombres)}</span>
            </div>
          </div>`;
      }

      // Identificar exactamente qué estadio(s) dispararon el error para resaltar sus celdas, inputs y mostrar tag "Revisar: ..."
      const flaggedStages = new Set();
      const detLow = String(ctxRow?.detalle || "").toLowerCase();
      if (isDigModal) {
        if (detLow.includes("botones florales")) flaggedStages.add("Botones Florales");
        if (/\bflores\b/.test(detLow)) flaggedStages.add("Flores");
        if (detLow.includes("yemas")) flaggedStages.add("Yemas Hinchadas");
        if (detLow.includes("bayas pequeñas") || detLow.includes("bayas pequenas")) flaggedStages.add("Bayas Pequeñas");
        if (detLow.includes("bayas grandes")) flaggedStages.add("Bayas Grandes Verdes");
        if (detLow.includes("fase 1")) flaggedStages.add("Fase 1");
        if (detLow.includes("fase 2")) flaggedStages.add("Fase 2");
        if (detLow.includes("bayas cremas")) flaggedStages.add("Bayas Cremas");
        if (detLow.includes("bayas maduras")) flaggedStages.add("Bayas Maduras");
        if (detLow.includes("cosechable")) flaggedStages.add("Bayas Cosechables");
        if (detLow.includes("plantas no productivas")) flaggedStages.add("Plantas No Productivas");
        if (detLow.includes("plantas productivas")) flaggedStages.add("Plantas Productivas");
        if (detLow.includes("total órganos") || detLow.includes("total organos") || flaggedStages.size === 0) {
          flaggedStages.add("Total Órganos");
        }
      } else if (isMalaModal) {
        flaggedStages.add("Total Órganos");
        // Resaltar también el estadio con mayor variación absoluta respecto a la semana anterior
        const ser = payload.serie_semanal || [];
        if (ser.length >= 2) {
          const curS = ser[ser.length - 1];
          const prevS = ser[ser.length - 2];
          const checks = esFlores
            ? [["botones", "Botones Florales"], ["flores", "Flores"]]
            : [
                ["bayas_peq", "Bayas Pequeñas"],
                ["bayas_verdes", "Bayas Grandes Verdes"],
                ["fase_1", "Fase 1"],
                ["fase_2", "Fase 2"],
                ["bayas_cremas", "Bayas Cremas"],
                ["bayas_maduras", "Bayas Maduras"],
              ];
          let topStage = null;
          let topDiff = 0;
          checks.forEach(([k, lbl]) => {
            const d = Math.abs((curS[k] ?? 0) - (prevS[k] ?? 0));
            if (d > topDiff) {
              topDiff = d;
              topStage = lbl;
            }
          });
          if (topStage && topDiff >= (esFlores ? 1.5 : 3.0)) flaggedStages.add(topStage);
        }
      } else if (isPlantasModal) {
        flaggedStages.add("Plantas Productivas");
        flaggedStages.add("Plantas No Productivas");
      } else if (isConcModal && ctxRow?.estadio) {
        flaggedStages.add(ctxRow.estadio);
      } else if (isCosechModal) {
        flaggedStages.add("Bayas Cosechables");
      }
      const revisarTagsHtml = flaggedStages.size
        ? `<div style="display:flex;align-items:center;gap:6px;flex-wrap:wrap;margin:10px 0 6px;">
            <span style="font-size:11px;font-weight:600;color:#64748b;">Revisar:</span>
            ${[...flaggedStages]
              .map(
                (st) =>
                  `<span class="rust-pill sev-critica" style="font-size:10.5px;padding:2px 8px;border:1px solid #fecaca;">${esc(st)}</span>`
              )
              .join("")}
          </div>`
        : "";

      const cellHi = (isObs, stageName, val) => {
        const hi = isObs && flaggedStages.has(stageName);
        return hi
          ? `<td style="text-align:right;font-weight:800;color:#B91C1C;background:#FEE2E2;border-radius:4px;">${val}</td>`
          : `<td style="text-align:right;">${val}</td>`;
      };

      const organHeadersF2 = esFlores
        ? `<th style="text-align:right;">Bot.</th><th style="text-align:right;">Flo.</th><th style="text-align:right;">Yem.</th>`
        : `<th style="text-align:right;">B.Peq</th><th style="text-align:right;">B.Ver</th><th style="text-align:right;">F1</th><th style="text-align:right;">F2</th><th style="text-align:right;">Cre.</th><th style="text-align:right;">Mad.</th><th style="text-align:right;">Cos.</th>`;
      const showValvColF2 = isConcModal || isTurnoPlantasPre;
      const f2PointsRows = payload.filas_actuales
        .map((pt, idx) => {
          const isSel = pt.row_id === row.row_id;
          const isPlantasOut = (ptObj) => {
            if (!isPlantasModal || !ctxRow) return false;
            const s = Number(ptObj["Plantas Productivas"] ?? 0) + Number(ptObj["Plantas No Productivas"] ?? 0);
            const censoBad = ctxRow.max_censo > 0 && (s < ctxRow.min_censo || s > ctxRow.max_censo);
            const inIds = (ctxRow._all_row_ids || []).includes(ptObj.row_id) || ptObj.row_id === ctxRow.row_id;
            return censoBad || inIds;
          };
          const isDigObs = (ptObj) => {
            if (!isDigModal || !ctxRow) return false;
            if (isTurnoPlantasPre) return ptObj.row_id === ctxRow.row_id;
            if (ctxRow._all_row_ids?.length) return ctxRow._all_row_ids.includes(ptObj.row_id);
            return ptObj.row_id === ctxRow.row_id || ptObj.Punto === ctxRow.punto;
          };
          const isObsRow =
            isDigObs(pt) ||
            isPlantasOut(pt) ||
            (isCosechModal && ctxRow && pt.row_id === ctxRow.row_id) ||
            isConcModal ||
            (isMalaModal && ctxRow && (ctxRow.row_ids || []).includes(pt.row_id));
          const rowBgStyle = isObsRow
            ? "background:#FEF2F2;box-shadow:inset 3px 0 0 #DC2626;"
            : "";
          const obsPill = isObsRow && !isConcModal
            ? ` <span class="rust-pill sev-critica" style="font-size:9.5px;padding:1px 6px;margin-left:4px;">${isDigModal ? "Observado" : isMalaModal ? "Anómalo" : "Error"}</span>`
            : "";
          const editedPillF2 = modalDrafts.has(pt.row_id)
            ? ` <span class="rust-pill" style="font-size:9.5px;padding:1px 6px;margin-left:4px;background:#DBEAFE;color:#1D4ED8;border:1px solid #93C5FD;">Editado</span>`
            : "";
          const valvCell = showValvColF2
            ? `<td style="font-weight:700;white-space:nowrap;">M${esc(pt.Modulo ?? payload.modulo)}-T${pt.Turno ?? payload.turno}-V${pt.Valvula ?? "-"}</td>`
            : "";
          const organCells = esFlores
            ? cellHi(isObsRow, "Botones Florales", pt["Botones Florales"] ?? 0) +
              cellHi(isObsRow, "Flores", pt.Flores ?? 0) +
              cellHi(isObsRow, "Yemas Hinchadas", pt["Yemas Hinchadas"] ?? 0)
            : cellHi(isObsRow, "Bayas Pequeñas", pt["Bayas Pequeñas"] ?? 0) +
              cellHi(isObsRow, "Bayas Grandes Verdes", pt["Bayas Grandes Verdes"] ?? 0) +
              cellHi(isObsRow, "Fase 1", pt["Fase 1"] ?? 0) +
              cellHi(isObsRow, "Fase 2", pt["Fase 2"] ?? 0) +
              cellHi(isObsRow, "Bayas Cremas", pt["Bayas Cremas"] ?? 0) +
              cellHi(isObsRow, "Bayas Maduras", pt["Bayas Maduras"] ?? 0) +
              cellHi(isObsRow, "Bayas Cosechables", pt["Bayas Cosechables"] ?? 0);
          const totPlPt = Number(pt["Plantas Productivas"] ?? 0) + Number(pt["Plantas No Productivas"] ?? 0);
          const plantasCellsF2 = !esFlores
            ? cellHi(isObsRow, "Plantas Productivas", pt["Plantas Productivas"] ?? 0) +
              cellHi(isObsRow, "Plantas No Productivas", pt["Plantas No Productivas"] ?? 0) +
              `<td style="text-align:right;font-weight:800;${isObsRow && (isPlantasModal || flaggedStages.has("Plantas Productivas") || flaggedStages.has("Plantas No Productivas")) ? "color:#B91C1C;background:#FEE2E2;" : ""}">${totPlPt}</td>`
            : "";
          const hiTotOrg = isObsRow && !isPlantasModal && !isCosechModal && !flaggedStages.has("Plantas Productivas") && !flaggedStages.has("Plantas No Productivas");
          return `
            <tr class="${isSel ? "is-selected" : ""}" style="${rowBgStyle}" data-switch-row="${pt.row_id}">
              <td style="font-weight:700;color:${isObsRow ? "#DC2626" : "#64748b"};">#${idx + 1}</td>
              ${valvCell}
              <td><b style="${isObsRow ? "color:#B91C1C;" : ""}">P${pt.Punto ?? "-"}</b>${obsPill}${editedPillF2}</td>
              <td>${esc(pt.Fecha || "-")}</td>
              <td><div style="font-weight:600;">${esc(pt.Nombres || "-")}</div><div style="font-size:10.5px;color:#64748b;">${esc(pt.DNI || "")}</div></td>
              <td style="text-align:right;font-weight:600;">${pt.Muestra ?? 0}</td>
              ${organCells}
              <td style="text-align:right;font-weight:800;${hiTotOrg ? "color:#B91C1C;background:#FEE2E2;" : ""}">${pt["TOTAL ORGANOS"] ?? 0}</td>
              ${plantasCellsF2}
              ${allowDeleteInModal ? `<td style="text-align:right;"><button type="button" class="ek-f1-del-mini" data-f2-quick-del="${pt.row_id}">Eliminar</button></td>` : ""}
            </tr>`;
        })
        .join("");

      const numFieldHi = (id, lbl, val, stageName) => {
        const isRowObs =
          (isDigModal && ctxRow && (ctxRow._all_row_ids?.length ? ctxRow._all_row_ids.includes(row.row_id) : (row.row_id === ctxRow.row_id || row.Punto === ctxRow.punto))) ||
          (isPlantasModal && ctxRow && ((ctxRow.max_censo > 0 && ((Number(row["Plantas Productivas"] ?? 0) + Number(row["Plantas No Productivas"] ?? 0)) < ctxRow.min_censo || (Number(row["Plantas Productivas"] ?? 0) + Number(row["Plantas No Productivas"] ?? 0)) > ctxRow.max_censo)) || (ctxRow._all_row_ids || []).includes(row.row_id))) ||
          (isCosechModal && ctxRow && row.row_id === ctxRow.row_id) ||
          (isMalaModal && ctxRow && (ctxRow.row_ids || []).includes(row.row_id));
        const hi = isRowObs && flaggedStages.has(stageName);
        return `<div class="rust-field"><label style="${hi ? "color:#B91C1C;font-weight:700;" : ""}">${lbl}${hi ? " ●" : ""}</label><input id="ed_${id}" type="number" step="1" value="${val ?? 0}" style="${hi ? "border-color:#EF4444;background:#FEF2F2;color:#991B1B;font-weight:700;" : ""}" /></div>`;
      };

      const chartModeSwitchHtml = hasSeriePorPunto
        ? `<div class="ek-chart-mode-switch" style="display:inline-flex;background:#f1f5f9;border:1px solid #e2e8f0;border-radius:8px;padding:2px;gap:2px;">
            <button type="button" data-chart-mode="agrupado" style="border:none;border-radius:6px;padding:3px 10px;font-size:11px;font-weight:600;cursor:pointer;${chartMode === "agrupado" ? "background:#ffffff;color:#0f172a;box-shadow:0 1px 2px rgba(15,23,42,.08);" : "background:transparent;color:#64748b;"}">Agrupado</button>
            <button type="button" data-chart-mode="punto" style="border:none;border-radius:6px;padding:3px 10px;font-size:11px;font-weight:600;cursor:pointer;${chartMode === "punto" ? "background:#ffffff;color:#0f172a;box-shadow:0 1px 2px rgba(15,23,42,.08);" : "background:transparent;color:#64748b;"}">Punto a Punto</button>
          </div>`
        : "";

      const chartCardHtml = !isDupModal && !isConcModal && !isCosechModal
        ? `<div class="dig-modal-chart-card">
            <div class="dig-modal-chart-toolbar">
              <div class="dig-modal-chart-title" style="display:flex;align-items:center;gap:10px;flex-wrap:wrap;">
                <span id="f2_chart_title_lbl">${esc(chartMode === "punto" ? "Secuencia Semanal (Punto a Punto)" : chartTitle)}</span>
                <select id="f2_stage_select" class="form-control" style="height:28px;min-height:28px;font-size:11.5px;width:190px;padding:2px 8px;">
                  ${stageChoices.map(([k, lbl]) => `<option value="${k}" ${k === activeStageKey ? "selected" : ""}>${esc(lbl)}</option>`).join("")}
                </select>
                ${chartModeSwitchHtml}
              </div>
              <span class="dig-modal-chart-badge ${isMalaModal ? "is-mala" : ""}">${esc(chartBadge)}</span>
            </div>
            <div id="f2_plotly_canvas" style="height:255px;width:100%;"></div>
          </div>`
        : "";

      // En Mala Evaluación: agregar también Tabla 2 de Historial Semanal Agrupado (últimas 8 semanas, paridad Conteo R app.R:9819-9870)
      let malaHistTblHtml = "";
      if (isMalaModal && payload.serie_semanal && payload.serie_semanal.length > 0) {
        const semObsN = Number(String(ctxRow?.semana_num || ctxRow?.semana || "").replace(/[^0-9]/g, "")) || null;
        const semPrevN = ctxRow?.sem_anterior || null;
        const serWithVar = payload.serie_semanal.map((s, idx) => {
          const prev = idx > 0 ? payload.serie_semanal[idx - 1] : null;
          const varTxt =
            prev && prev.org_por_planta > 0
              ? `${(((s.org_por_planta - prev.org_por_planta) / prev.org_por_planta) * 100 >= 0 ? "+" : "")}${(((s.org_por_planta - prev.org_por_planta) / prev.org_por_planta) * 100).toFixed(1)}%`
              : "—";
          return { ...s, varTxt };
        });
        const ult8 = serWithVar.slice(-8).reverse();
        const histStageHeads = esFlores
          ? `<th style="text-align:right;">Bot./pl</th><th style="text-align:right;">Flo./pl</th><th style="text-align:right;">Yem./pl</th>`
          : `<th style="text-align:right;">B.Peq/pl</th><th style="text-align:right;">B.Ver/pl</th><th style="text-align:right;">F1/pl</th><th style="text-align:right;">F2/pl</th><th style="text-align:right;">Cre./pl</th><th style="text-align:right;">Mad./pl</th>`;
        const histRows = ult8
          .map((s) => {
            const esObs = semObsN && s.semana === semObsN;
            const esPrev = !esObs && semPrevN && s.semana === semPrevN;
            const bg = esObs
              ? "background:#FEF2F2;box-shadow:inset 3px 0 0 #DC2626;"
              : esPrev
              ? "background:#ECFDF5;box-shadow:inset 3px 0 0 #059669;"
              : "";
            const tag = esObs
              ? ` <span class="rust-pill sev-critica" style="font-size:9px;padding:1px 5px;margin-left:3px;">Obs.</span>`
              : esPrev
              ? ` <span class="rust-pill sev-ok" style="font-size:9px;padding:1px 5px;margin-left:3px;">Ref.</span>`
              : "";
            const stCells = esFlores
              ? `<td style="text-align:right;">${s.botones}</td><td style="text-align:right;">${s.flores}</td><td style="text-align:right;">${s.yemas}</td>`
              : `<td style="text-align:right;">${s.bayas_peq}</td><td style="text-align:right;">${s.bayas_verdes}</td><td style="text-align:right;">${s.fase_1}</td><td style="text-align:right;">${s.fase_2}</td><td style="text-align:right;">${s.bayas_cremas}</td><td style="text-align:right;">${s.bayas_maduras}</td>`;
            return `<tr style="${bg}cursor:default;">
              <td style="font-weight:700;${esObs ? "color:#B91C1C;" : esPrev ? "color:#047857;" : ""}">${esc(s.label)}${tag}</td>
              <td style="text-align:right;">${s.puntos} pts</td>
              ${stCells}
              <td style="text-align:right;">${s.muestra}</td>
              <td style="text-align:right;font-weight:800;${esObs ? "color:#B91C1C;" : esPrev ? "color:#047857;" : ""}">${s.org_por_planta}</td>
              <td style="text-align:right;font-weight:600;${esObs ? "color:#DC2626;" : "color:#475569;"}">${esc(s.varTxt)}</td>
            </tr>`;
          })
          .join("");
        malaHistTblHtml = `
          <div style="margin-top:12px;">
            <div style="display:flex;align-items:center;justify-content:space-between;margin-bottom:6px;">
              <span style="font-size:11.5px;font-weight:700;color:#334155;">Historial Semanal Agrupado (Últimas 8 semanas · Referencia)</span>
              <span style="font-size:10.5px;color:#64748b;">Rojo = Semana observada · Verde = Semana anterior</span>
            </div>
            <div class="ek-f1-table-wrap" style="margin-bottom:10px;">
              <table class="ek-f1-table">
                <thead>
                  <tr>
                    <th>Sem</th><th style="text-align:right;">Ptos</th>
                    ${histStageHeads}
                    <th style="text-align:right;">Σ Mues.</th><th style="text-align:right;">Órg./Pl.</th><th style="text-align:right;">Var. Ant.</th>
                  </tr>
                </thead>
                <tbody>${histRows}</tbody>
              </table>
            </div>
          </div>`;
      }

      ed.innerHTML = `
        <div class="dig-modal-body">
          ${bannerHtml}
          ${kpisHtml}
          ${chartCardHtml}
          ${revisarTagsHtml}
          <div class="ek-f1-table-wrap" style="margin-top:4px;">
            <table class="ek-f1-table">
              <thead>
                <tr>
                  <th>#</th>${showValvColF2 ? "<th>Válvula</th>" : ""}<th>Pto</th><th>Fecha</th><th>Evaluador</th><th style="text-align:right;">Mues.</th>
                  ${organHeadersF2}
                  <th style="text-align:right;">Tot.Órg</th>
                  ${!esFlores ? `<th style="text-align:right;">P.Prod</th><th style="text-align:right;">P.NoPr</th><th style="text-align:right;">Tot.Pl</th>` : ""}
                  ${allowDeleteInModal ? `<th style="text-align:right;">Acción</th>` : ""}
                </tr>
              </thead>
              <tbody>${f2PointsRows}</tbody>
            </table>
          </div>
          ${malaHistTblHtml}
          <div class="ek-f1-editor-card">
            <div class="ek-f1-editor-head">
              <span>Editando Punto ${row.Punto ?? "-"} · ${esc(row.Nombres)} (DNI ${esc(row.DNI)})</span>
              <span style="font-size:11px;color:#64748b;font-weight:400;">Puedes editar varias filas arriba y guardar todo junto</span>
            </div>
            <div class="rust-edit-grid">
              <div class="rust-field"><label>Fecha</label><input id="ed_fecha" type="text" value="${esc(row.Fecha || "")}" /></div>
              <div class="rust-field"><label>Módulo</label><input id="ed_modulo" type="text" value="${esc(row.Modulo || "")}" /></div>
              ${numField("turno", "Turno", row.Turno)}
              ${numField("valvula", "Válvula", row.Valvula)}
              ${numField("punto", "Punto", row.Punto)}
              ${numField("muestra", "Muestra", row.Muestra)}
              ${
                esFlores
                  ? numFieldHi("botones", "Botones Florales", row["Botones Florales"], "Botones Florales") +
                    numFieldHi("flores", "Flores", row.Flores, "Flores") +
                    numFieldHi("yemas", "Yemas Hinchadas", row["Yemas Hinchadas"], "Yemas Hinchadas")
                  : numFieldHi("bpeq", "Bayas Pequeñas", row["Bayas Pequeñas"], "Bayas Pequeñas") +
                    numFieldHi("bgra", "Bayas Grandes", row["Bayas Grandes Verdes"], "Bayas Grandes Verdes") +
                    numFieldHi("f1", "Fase 1", row["Fase 1"], "Fase 1") +
                    numFieldHi("f2", "Fase 2", row["Fase 2"], "Fase 2") +
                    numFieldHi("crem", "Bayas Cremas", row["Bayas Cremas"], "Bayas Cremas") +
                    numFieldHi("mad", "Bayas Maduras", row["Bayas Maduras"], "Bayas Maduras") +
                    numFieldHi("bcos", "Bayas Cosechables", row["Bayas Cosechables"], "Bayas Cosechables") +
                    numFieldHi("pprod", "Plantas Prod.", row["Plantas Productivas"], "Plantas Productivas") +
                    numFieldHi("pnoprod", "Plantas No Prod.", row["Plantas No Productivas"], "Plantas No Productivas")
              }
              <div class="rust-field" style="grid-column: span 2;">
                <label>Observación de Auditoría</label>
                <input id="ed_obs" type="text" value="${esc(row["Observación"] || "")}" placeholder="${isMalaModal ? "Ej. Actualizado por mala evaluación" : "Ej. Actualizado por error de digitación"}" />
              </div>
            </div>
          </div>
        </div>`;

      if (!isDupModal && !isConcModal && !isCosechModal) {
        drawF2Plot();
        const stSel = document.getElementById("f2_stage_select");
        if (stSel) {
          stSel.onchange = () => {
            activeStageKey = stSel.value;
            drawF2Plot();
          };
        }
        ed.querySelectorAll("[data-chart-mode]").forEach((btn) => {
          btn.onclick = () => {
            const nextMode = btn.getAttribute("data-chart-mode");
            if (!nextMode || nextMode === chartMode) return;
            chartMode = nextMode;
            ed.querySelectorAll("[data-chart-mode]").forEach((b) => {
              const act = b.getAttribute("data-chart-mode") === chartMode;
              b.style.background = act ? "#ffffff" : "transparent";
              b.style.color = act ? "#0f172a" : "#64748b";
              b.style.boxShadow = act ? "0 1px 2px rgba(15,23,42,.08)" : "none";
            });
            const ttl = document.getElementById("f2_chart_title_lbl");
            if (ttl) ttl.textContent = chartMode === "punto" ? "Secuencia Semanal (Punto a Punto)" : chartTitle;
            drawF2Plot();
          };
        });
      }
      if (isPlantasModal && ctxRow) {
        const inpPp = document.getElementById("ed_pprod");
        const inpPnp = document.getElementById("ed_pnoprod");
        const syncLivePlantas = () => {
          const s = (Number(inpPp?.value) || 0) + (Number(inpPnp?.value) || 0);
          const ok = s >= ctxRow.min_censo && s <= ctxRow.max_censo;
          const card = document.getElementById("pt_kpi_suma_card");
          const valEl = document.getElementById("pt_kpi_suma_val");
          const subEl = document.getElementById("pt_kpi_suma_sub");
          if (valEl) valEl.textContent = `${s} pl.`;
          if (subEl) subEl.textContent = ok ? "✓ Dentro del rango Censo" : `Fuera de rango [${ctxRow.min_censo} – ${ctxRow.max_censo}]`;
          if (card) card.classList.toggle("is-alert", !ok);
        };
        if (inpPp) inpPp.addEventListener("input", syncLivePlantas);
        if (inpPnp) inpPnp.addEventListener("input", syncLivePlantas);
      }

      ed.querySelectorAll("[data-f2-quick-del]").forEach((btn) => {
        btn.onclick = async (ev) => {
          ev.stopPropagation();
          const rid = Number(btn.dataset.f2QuickDel);
          if (!confirm("¿Eliminar este registro duplicado?")) return;
          try {
            await invoke("eliminar_filas", { rowIds: [rid] });
            toast("Registro eliminado.", "success");
            await openTendenciaModal(modulo, turno, valvula, esFlores, null, categoriaError, "fase2", ctxRow);
            await renderActiveTab();
          } catch (err) {
            toast("Error eliminando: " + err, "error");
          }
        };
      });
    }

    ed.querySelectorAll("input[id^='ed_']").forEach((inp) => {
      inp.addEventListener("input", () => captureCurrentFormIntoDraft());
      inp.addEventListener("change", () => captureCurrentFormIntoDraft());
    });

    ed.querySelectorAll("[data-switch-row]").forEach((btn) => {
      btn.onclick = () => {
        captureCurrentFormIntoDraft();
        const rid = Number(btn.dataset.switchRow);
        const found = payload.filas_actuales.find((x) => x.row_id === rid);
        if (found) renderPointEditor(found);
      };
    });
  };

  const initialRow = payload.filas_actuales.find((r) => r.row_id === focusRowId) || payload.filas_actuales[0];
  renderPointEditor(initialRow);
}

function openEvaluadorDetalleModal(evRow, evData, filters) {
  const host = document.getElementById("eval_det_capture_host");
  const filterBar = document.getElementById("eval_det_filter_bar");
  const titleEl = document.getElementById("eval_det_title");
  const subEl = document.getElementById("eval_det_sub");
  if (!host) return;

  const dniKey = String(evRow.dni || "").trim();
  const nomKey = String(evRow.evaluador || "").trim().toLowerCase();
  const erroresEv = (evData?.registro_originales || []).filter((r) => {
    const dOk = dniKey && String(r.DNI || "").trim() === dniKey;
    const nOk = nomKey && String(r.Nombres || "").trim().toLowerCase() === nomKey;
    return dOk || nOk;
  });

  const rkRow = (evData?.ranking || []).find(
    (x) => (dniKey && String(x.dni || "").trim() === dniKey) || String(x.evaluador || "").trim().toLowerCase() === nomKey
  );

  const semTxt = filters?.semana ? `Semana ${filters.semana}` : "Todas las semanas";
  const filtParts = [semTxt];
  if (filters?.dia) filtParts.push(filters.dia);
  if (filters?.modulo) filtParts.push(`Mód. ${filters.modulo}`);
  if (filters?.turno) filtParts.push(`T${filters.turno}`);
  if (filters?.variedad) filtParts.push(filters.variedad);
  if (filters?.labor) filtParts.push(filters.labor);
  const scopeTxt = filtParts.join(" · ");
  const fechaGen = new Date().toLocaleString("es-PE");

  if (titleEl) titleEl.textContent = `${evRow.evaluador || evRow.dni} · Reporte Individual`;
  if (subEl) subEl.textContent = `${scopeTxt} · DNI ${evRow.dni || "—"}`;

  const nCorr = erroresEv.filter((r) => String(r.Estado_Error || "").toLowerCase().includes("corregido")).length;
  const nPend = erroresEv.length - nCorr;

  const catCounts = new Map();
  erroresEv.forEach((r) => {
    const c = String(r.Categoria_Error || "Otro").trim();
    catCounts.set(c, (catCounts.get(c) || 0) + 1);
  });
  let activeCat = "Todos";

  const estadoDot =
    evRow.estado === "Sin incidencias"
      ? "#10b981"
      : evRow.estado === "Aceptable"
      ? "#3b82f6"
      : evRow.estado === "Observar"
      ? "#f59e0b"
      : "#ef4444";

  const kpiBox = (lbl, val, sub, dot) => `
    <div style="border:1px solid #e4e4e7;border-radius:10px;padding:11px 13px;background:#fafafa;">
      <div style="display:flex;align-items:center;gap:6px;font-size:11px;color:#71717a;font-weight:500;">
        <span style="width:7px;height:7px;border-radius:999px;background:${dot};display:inline-block;"></span>${lbl}
      </div>
      <div style="font-size:20px;font-weight:700;color:#09090b;margin-top:3px;letter-spacing:-0.02em;font-variant-numeric:tabular-nums;">${val}</div>
      ${sub ? `<div style="font-size:10.5px;color:#71717a;margin-top:2px;">${sub}</div>` : ""}
    </div>`;

  const renderBody = () => {
    const list = activeCat === "Todos" ? erroresEv : erroresEv.filter((r) => String(r.Categoria_Error || "Otro").trim() === activeCat);

    if (filterBar) {
      if (catCounts.size > 1) {
        filterBar.style.display = "flex";
        const btns = [["Todos", erroresEv.length], ...catCounts.entries()];
        filterBar.innerHTML = btns
          .map(
            ([cat, cnt]) =>
              `<button type="button" class="rust-subtab-btn ${activeCat === cat ? "is-active" : ""}" data-ev-det-cat="${esc(cat)}" style="padding:4px 10px;font-size:11.5px;">${esc(cat)} <span class="rust-subtab-count">${cnt}</span></button>`
          )
          .join("");
        filterBar.querySelectorAll("[data-ev-det-cat]").forEach((b) => {
          b.onclick = () => {
            activeCat = b.getAttribute("data-ev-det-cat") || "Todos";
            renderBody();
          };
        });
      } else {
        filterBar.style.display = "none";
      }
    }

    const catBreakdownChips = [
      ["Digitación", evRow.err_digitacion],
      ["Mala Eval.", evRow.err_mala_eval],
      ["Duplicidad", evRow.err_duplicidad],
      ["Plantas", evRow.err_plantas_totales],
      ["Concurrencia", evRow.err_concurrencia],
      ["Cosechables", evRow.err_cosechables],
      ["Fuera Fecha", evRow.err_fuera_fecha],
      ["Falt./Sec.", evRow.err_faltante],
      ["Ubic./Envío", evRow.err_ubicacion],
    ]
      .filter(([, n]) => Number(n || 0) > 0)
      .map(
        ([lbl, n]) =>
          `<span style="display:inline-flex;align-items:center;gap:5px;padding:3px 9px;border-radius:999px;border:1px solid #e4e4e7;background:#fafafa;font-size:11px;color:#18181b;font-weight:600;font-variant-numeric:tabular-nums;">${esc(lbl)} <b style="color:#dc2626;">${n}</b></span>`
      )
      .join("");

    const rowsHtml = list.length
      ? list
          .map((r) => {
            const valv = r.Modulo ? `M${r.Modulo}${r.Turno != null ? `-T${r.Turno}` : ""}${r.Valvula != null ? `-V${r.Valvula}` : ""}` : "—";
            const pto = r.Punto != null ? ` · P${r.Punto}` : "";
            const estLow = String(r.Estado_Error || "").toLowerCase();
            const estBg = estLow.includes("corregido")
              ? "background:#ecfdf5;color:#047857;border:1px solid #a7f3d0;"
              : estLow.includes("pendiente")
              ? "background:#fef2f2;color:#b91c1c;border:1px solid #fecaca;"
              : "background:#fffbeb;color:#b45309;border:1px solid #fde68a;";
            return `<tr>
              <td style="white-space:nowrap;">${sevPill(r.Categoria_Error)}</td>
              <td class="is-code" style="white-space:nowrap;font-weight:600;">${esc(valv)}${esc(pto)}</td>
              <td class="is-code" style="white-space:nowrap;color:#52525b;">${esc(r.Fecha || "—")}</td>
              <td style="font-size:11.5px;color:#3f3f46;">${esc(r.Labor || "—")}</td>
              <td style="font-size:11.5px;color:#18181b;max-width:250px;">${esc(r.Valores_Originales || r.Detalle_Error_Original || "—")}</td>
              <td style="font-size:11.5px;color:#047857;max-width:220px;">${esc(r.Valores_Corregidos || "—")}</td>
              <td style="white-space:nowrap;"><span style="display:inline-block;padding:2px 8px;border-radius:999px;font-size:10.5px;font-weight:600;${estBg}">${esc(r.Estado_Error || "—")}</span></td>
            </tr>`;
          })
          .join("")
      : `<tr><td colspan="7" style="text-align:center;padding:28px;color:#059669;font-weight:600;font-size:12.5px;">✓ Sin errores registrados para este evaluador en el filtro actual.</td></tr>`;

    host.innerHTML = `
      <div style="display:flex;align-items:center;justify-content:space-between;padding-bottom:14px;border-bottom:1px solid #e4e4e7;gap:12px;flex-wrap:wrap;">
        <div style="display:flex;align-items:center;gap:12px;">
          <img src="assets/logo_cerro_prieto.png" style="height:30px;width:auto;" onerror="this.style.display='none';" />
          <div>
            <div style="font-size:16px;font-weight:700;color:#09090b;letter-spacing:-0.02em;">${esc(evRow.evaluador || evRow.dni)}</div>
            <div style="font-size:11.5px;color:#71717a;margin-top:2px;">DNI ${esc(evRow.dni || "—")} · Módulos: ${esc(evRow.modulos || "—")} · ${esc(scopeTxt)}</div>
          </div>
        </div>
        <div style="display:inline-flex;align-items:center;gap:6px;padding:4px 11px;border-radius:999px;border:1px solid #e4e4e7;background:#fafafa;font-size:11.5px;font-weight:600;color:#18181b;">
          <span style="width:7px;height:7px;border-radius:999px;background:${estadoDot};display:inline-block;"></span>
          ${esc(evRow.estado || "Sin incidencias")}
        </div>
      </div>

      <div style="display:grid;grid-template-columns:repeat(4,1fr);gap:10px;margin:14px 0;">
        ${kpiBox("Puntos Evaluados", evRow.puntos_evaluados ?? 0, rkRow ? `Fl: ${rkRow.puntos_flores} · Fa: ${rkRow.puntos_fases} · ${rkRow.prom_organos_pto} órg/pto` : `${evRow.total_organos ?? 0} órganos`, "#18181b")}
        ${kpiBox("Total Errores", evRow.total_errores ?? 0, `${erroresEv.length} registro(s) en detalle`, (evRow.total_errores || 0) > 0 ? "#ef4444" : "#10b981")}
        ${kpiBox("Tasa de Error", `${evRow.tasa_error_pct ?? 0}%`, "Errores / Puntos evaluados", estadoDot)}
        ${kpiBox("Gestión", `${nCorr} / ${erroresEv.length}`, `${nCorr} corregidos · ${nPend} pendientes`, nPend > 0 ? "#f59e0b" : "#10b981")}
      </div>

      ${
        catBreakdownChips
          ? `<div style="display:flex;align-items:center;gap:6px;flex-wrap:wrap;margin-bottom:12px;">
              <span style="font-size:11px;font-weight:600;color:#71717a;margin-right:2px;">Desglose:</span>
              ${catBreakdownChips}
            </div>`
          : ""
      }

      <div style="border:1px solid #e4e4e7;border-radius:10px;overflow:hidden;">
        <table class="ek-f1-table" style="margin:0;">
          <thead>
            <tr>
              <th>Categoría</th>
              <th>Válvula / Pto</th>
              <th>Fecha</th>
              <th>Labor</th>
              <th>Valor Original / Detalle</th>
              <th>Acción / Corrección</th>
              <th>Estado</th>
            </tr>
          </thead>
          <tbody>${rowsHtml}</tbody>
        </table>
      </div>
      <div style="display:flex;justify-content:space-between;align-items:center;margin-top:10px;font-size:10.5px;color:#a1a1aa;">
        <span>ACP Conteo & Auditoría · ${esc(STATE.boot?.entorno || "PRODUCCIÓN")}</span>
        <span>Generado: ${esc(fechaGen)}</span>
      </div>`;
  };

  renderBody();
  openModal("modal_eval_detalle");

  const captureEvalCanvas = () => window.html2canvas(host, { scale: 2, useCORS: true, backgroundColor: "#ffffff" });
  const safeName = String(evRow.evaluador || evRow.dni || "evaluador").replace(/[^a-zA-Z0-9_-]+/g, "_");

  const btnDl = document.getElementById("btn_dl_eval_det_png");
  if (btnDl) {
    btnDl.onclick = async () => {
      try {
        const canvas = await captureEvalCanvas();
        const a = document.createElement("a");
        a.download = `reporte_${safeName}_Sem${filters?.semana || "Todas"}.png`;
        a.href = canvas.toDataURL("image/png");
        a.click();
        toast("Imagen PNG del evaluador descargada.", "success");
      } catch (err) {
        toast("Error descargando PNG: " + err, "error");
      }
    };
  }

  const btnCopy = document.getElementById("btn_copy_eval_det_png");
  if (btnCopy) {
    btnCopy.onclick = async () => {
      const prev = btnCopy.textContent;
      btnCopy.disabled = true;
      btnCopy.textContent = "Copiando...";
      try {
        const canvas = await captureEvalCanvas();
        const dataUrl = canvas.toDataURL("image/png");
        try {
          await invoke("copiar_imagen_portapapeles", { pngBase64: dataUrl });
          toast("Reporte del evaluador copiado al portapapeles (Ctrl+V en WhatsApp / Teams).", "success");
        } catch (_e) {
          await new Promise((resolve, reject) => {
            canvas.toBlob(async (blob) => {
              try {
                await navigator.clipboard.write([new ClipboardItem({ "image/png": blob })]);
                resolve();
              } catch (err) {
                reject(err);
              }
            }, "image/png");
          });
          toast("Reporte del evaluador copiado al portapapeles.", "success");
        }
      } catch (err) {
        toast("No se pudo copiar al portapapeles: " + err, "error");
      } finally {
        btnCopy.disabled = false;
        btnCopy.textContent = prev;
      }
    };
  }
}

function openExportErroresPngModal({ fase, semana, f1, f2Rows, evData }) {
  const esF2 = fase === "fase2";
  const esEv = fase === "evaluadores";
  const semTxt = semana ? `Semana ${semana}` : "Todas las semanas";
  const envTxt = STATE.boot?.entorno || "TEST";
  const fechaGen = new Date().toLocaleString("es-PE");
  const tituloRep = esEv
    ? "Consolidado de Errores por Evaluador"
    : esF2
    ? "Resumen de Errores · Conteo y Fases"
    : "Resumen de Errores · Validación Fase 1";
  const fileBase = esEv
    ? `consolidado_evaluadores_Sem${semana || "Todas"}`
    : `resumen_errores_${esF2 ? "fase2" : "fase1"}_Sem${semana || "Todas"}`;

  document.getElementById("exp_err_png_title").textContent = tituloRep;
  const host = document.getElementById("exp_err_png_canvas_host");

  const kpiMini = (lbl, val, dot) => `
    <div style="border:1px solid #e4e4e7;border-radius:10px;padding:10px 12px;background:#fafafa;">
      <div style="display:flex;align-items:center;gap:6px;font-size:11px;color:#71717a;font-weight:500;">
        <span style="width:7px;height:7px;border-radius:999px;background:${dot};display:inline-block;"></span>${lbl}
      </div>
      <div style="font-size:20px;font-weight:700;color:#09090b;margin-top:3px;font-variant-numeric:tabular-nums;">${val}</div>
    </div>`;

  let blocksHtml = "";
  let headerBadgeTxt = "";
  let headerDotCol = "#10b981";

  if (esEv && evData) {
    window.__ekErrPngSlides = null;
    const rows = evData.resumen || [];
    const nEvals = rows.length;
    const nSinErr = rows.filter((r) => r.total_errores === 0).length;
    const sumPts = rows.reduce((a, r) => a + (r.puntos_evaluados || 0), 0);
    const sumErr = rows.reduce((a, r) => a + (r.total_errores || 0), 0);
    const tasaGlobal = sumPts > 0 ? ((sumErr / sumPts) * 100).toFixed(1) : "0.0";
    headerBadgeTxt = `${sumErr} errores · ${nEvals} evaluadores`;
    headerDotCol = sumErr > 0 ? "#ef4444" : "#10b981";

    const sumC = (fn) => rows.reduce((a, r) => a + fn(r), 0);
    const renderEvTableHtml = (subset, includeTotal) => `
      <table class="ek-f1-table" style="border:1px solid #e4e4e7;border-radius:10px;overflow:hidden;">
        <thead>
          <tr>
            <th>DNI</th><th>Evaluador</th><th>Mód.</th><th class="is-num">Ptos</th>
            <th class="is-num">Dig.</th><th class="is-num">Mala</th><th class="is-num">Dup.</th><th class="is-num">Plantas</th><th class="is-num">Conc.</th><th class="is-num">Cos.</th>
            <th class="is-num">F. Fecha</th><th class="is-num">Falt.</th><th class="is-num">Ubic.</th><th class="is-num">Total</th>
            <th class="is-num">Tasa%</th><th>Estado</th>
          </tr>
        </thead>
        <tbody>
          ${subset
            .map(
              (r) => `<tr>
                <td class="is-code" style="color:#71717a;">${esc(r.dni)}</td>
                <td style="font-weight:700;">${esc(r.evaluador)}</td>
                <td class="is-code">${esc(r.modulos || "—")}</td>
                <td class="is-num">${r.puntos_evaluados}</td>
                <td class="is-num">${r.err_digitacion || "·"}</td>
                <td class="is-num">${r.err_mala_eval || "·"}</td>
                <td class="is-num">${r.err_duplicidad || "·"}</td>
                <td class="is-num">${r.err_plantas_totales || "·"}</td>
                <td class="is-num">${r.err_concurrencia || "·"}</td>
                <td class="is-num">${r.err_cosechables || "·"}</td>
                <td class="is-num">${r.err_fuera_fecha || "·"}</td>
                <td class="is-num">${r.err_faltante || "·"}</td>
                <td class="is-num">${r.err_ubicacion || "·"}</td>
                <td class="is-num"><span style="background:#f4f4f5;border-radius:99px;padding:2px 8px;font-weight:700;">${r.total_errores}</span></td>
                <td class="is-num" style="font-weight:600;">${r.tasa_error_pct}%</td>
                <td>${sevPill(r.estado)}</td>
              </tr>`
            )
            .join("")}
          ${
            includeTotal
              ? `<tr style="background:#fafafa;font-weight:700;border-top:1px solid #e4e4e7;">
                  <td>—</td><td>Total</td><td>—</td>
                  <td class="is-num">${sumPts}</td>
                  <td class="is-num">${sumC((r) => r.err_digitacion)}</td>
                  <td class="is-num">${sumC((r) => r.err_mala_eval)}</td>
                  <td class="is-num">${sumC((r) => r.err_duplicidad)}</td>
                  <td class="is-num">${sumC((r) => r.err_plantas_totales || 0)}</td>
                  <td class="is-num">${sumC((r) => r.err_concurrencia || 0)}</td>
                  <td class="is-num">${sumC((r) => r.err_cosechables || 0)}</td>
                  <td class="is-num">${sumC((r) => r.err_fuera_fecha)}</td>
                  <td class="is-num">${sumC((r) => r.err_faltante || 0)}</td>
                  <td class="is-num">${sumC((r) => r.err_ubicacion || 0)}</td>
                  <td class="is-num">${sumErr}</td>
                  <td class="is-num">${tasaGlobal}%</td>
                  <td>—</td>
                </tr>`
              : ""
          }
        </tbody>
      </table>`;

    const kpiEvGrid = `
      <div style="display:grid;grid-template-columns:repeat(4,1fr);gap:8px;margin-bottom:14px;">
        ${kpiMini("Evaluadores Activos", nEvals, "#0f172a")}
        ${kpiMini("Sin Incidencias", nSinErr, "#10b981")}
        ${kpiMini("Total Errores", sumErr, "#ef4444")}
        ${kpiMini("Tasa Global Error", `${tasaGlobal}%`, "#f59e0b")}
      </div>`;

    if (rows.length > 18) {
      const nParts = Math.max(2, Math.ceil(rows.length / 18));
      const chunkSz = Math.ceil(rows.length / nParts);
      const evSlides = [];
      for (let p = 0; p < nParts; p++) {
        const slice = rows.slice(p * chunkSz, (p + 1) * chunkSz);
        if (!slice.length) continue;
        evSlides.push({
          label: `Parte ${p + 1} de ${nParts}`,
          suffix: `parte${p + 1}`,
          titulo: `${tituloRep} · Parte ${p + 1}/${nParts}`,
          dot: headerDotCol,
          badge: headerBadgeTxt,
          bodyHtml: `<div style="margin-top:16px;border:1px solid ${sumErr > 0 ? "#fecaca" : "#e4e4e7"};border-radius:14px;padding:16px 18px;background:#ffffff;">
            ${p === 0 ? kpiEvGrid : ""}
            ${renderEvTableHtml(slice, p === nParts - 1)}
          </div>`,
        });
      }
      window.__ekErrPngSlides = evSlides;
    } else {
      blocksHtml = `
        <div style="margin-top:16px;border:1px solid ${sumErr > 0 ? "#fecaca" : "#e4e4e7"};border-radius:14px;padding:16px 18px;background:#ffffff;">
          ${kpiEvGrid}
          ${renderEvTableHtml(rows, true)}
        </div>`;
    }
  } else if (!esF2 && f1) {
    const totFalt = f1.faltante.length;
    const totSobr = f1.sobrante.length;
    const sinProgRows = f1.valv_futuro.filter((r) =>
      ["Válvula sin Programación", "Sin Muestra Programada", "Sin Líder de Turno"].includes(r.tipo_incidencia || "")
    );
    const totSinProg = sinProgRows.length;
    const totUbic = f1.valv_futuro.length - totSinProg;
    const totFF = f1.fuera_fecha.length;
    const totNoAsig = f1.eval_no_asignado.length;
    const totEjec = totFalt + totSobr + totFF + totUbic;
    const totLider = totNoAsig + totSinProg;
    headerBadgeTxt = `${totEjec} ejecución · ${totLider} líderes`;
    headerDotCol = totEjec + totLider > 0 ? "#ef4444" : "#10b981";

    // Bloque 01: Resumen por Evaluador contado por VÁLVULA única (M-T-V); los sub-detalles conservan el desglose completo
    const resRows = (f1.resumen_f1 || []).filter((r) => r.total_incidencias > 0);
    const sumCols = (fn) => resRows.reduce((a, r) => a + fn(r), 0);
    const totFaltValv = sumCols((r) => r.faltantes);
    const totSobrValv = sumCols((r) => r.sobrantes);
    const totFFValv = sumCols((r) => r.fuera_fecha);
    const totUbicValv = sumCols((r) => r.valv_sin_prog);
    const totEjecValv = sumCols((r) => r.total_incidencias);
    const tblEval = resRows.length
      ? `<table class="ek-f1-table" style="border:1px solid #e4e4e7;border-radius:10px;overflow:hidden;">
          <thead><tr><th>DNI</th><th>Evaluador</th><th>Líder Módulo</th><th class="is-num">Faltantes</th><th class="is-num">Sobrantes</th><th class="is-num">Fuera Fecha</th><th class="is-num">Ubic. / Futuro</th><th class="is-num">Total</th></tr></thead>
          <tbody>
            ${resRows
              .map(
                (r) => `<tr>
                  <td class="is-code" style="color:#71717a;">${esc(r.dni)}</td>
                  <td style="font-weight:700;">${esc(r.evaluador)}</td>
                  <td style="color:#52525b;">${esc(r.lider_modulo || "—")}</td>
                  <td class="is-num">${r.faltantes || "·"}</td>
                  <td class="is-num">${r.sobrantes || "·"}</td>
                  <td class="is-num">${r.fuera_fecha || "·"}</td>
                  <td class="is-num">${r.valv_sin_prog || "·"}</td>
                  <td class="is-num"><span style="background:#f4f4f5;border-radius:99px;padding:2px 8px;font-weight:700;">${r.total_incidencias}</span></td>
                </tr>`
              )
              .join("")}
            <tr style="background:#fafafa;font-weight:700;border-top:1px solid #e4e4e7;">
              <td>—</td><td>Total</td><td>—</td>
              <td class="is-num">${sumCols((r) => r.faltantes)}</td>
              <td class="is-num">${sumCols((r) => r.sobrantes)}</td>
              <td class="is-num">${sumCols((r) => r.fuera_fecha)}</td>
              <td class="is-num">${sumCols((r) => r.valv_sin_prog)}</td>
              <td class="is-num">${sumCols((r) => r.total_incidencias)}</td>
            </tr>
          </tbody>
        </table>`
      : `<div style="padding:14px;text-align:center;color:#047857;font-size:12.5px;background:#ecfdf5;border-radius:8px;">✓ Sin incidencias por evaluador en este corte.</div>`;

    // Sub-detalles Bloque 01: Faltantes, Sobrantes y Fuera de Fecha (retraso promedio por válvula)
    const fmtDelayAvg = (avgH) => {
      const mins = Math.max(1, Math.round((Number(avgH) || 0) * 60));
      if (mins < 60) return `+${mins} min`;
      const h = Math.floor(mins / 60);
      const m = mins % 60;
      return m > 0 ? `+${h}h ${String(m).padStart(2, "0")}m` : `+${h}h`;
    };
    const liderByDni = new Map();
    (f1.resumen_f1 || []).forEach((r) => {
      if (r.dni && r.lider_modulo && r.lider_modulo !== "—") liderByDni.set(r.dni, r.lider_modulo);
    });

    const parseSubTs = (s) => {
      const str = String(s || "").trim();
      if (!str) return null;
      let m = str.match(/^(\d{2})\/(\d{2})\/(\d{4})\s+(\d{2}):(\d{2})(?::(\d{2}))?/);
      if (m) return new Date(+m[3], +m[2] - 1, +m[1], +m[4], +m[5], +(m[6] || 0)).getTime();
      m = str.match(/^(\d{4})-(\d{2})-(\d{2})[ T](\d{2}):(\d{2})(?::(\d{2}))?/);
      if (m) return new Date(+m[1], +m[2] - 1, +m[3], +m[4], +m[5], +(m[6] || 0)).getTime();
      return null;
    };
    const fmtHoraCorta = (s, incluirFecha = false) => {
      const str = String(s || "").trim();
      if (!str) return "—";
      let m = str.match(/^(\d{2})\/(\d{2})\/\d{4}\s+(\d{2}:\d{2})(?::(\d{2}))?/);
      if (m) return incluirFecha ? `${m[1]}/${m[2]} ${m[3]}` : `${m[3]}${m[4] ? ":" + m[4] : ""}`;
      m = str.match(/^\d{4}-(\d{2})-(\d{2})[ T](\d{2}:\d{2})(?::(\d{2}))?/);
      if (m) return incluirFecha ? `${m[2]}/${m[1]} ${m[3]}` : `${m[3]}${m[4] ? ":" + m[4] : ""}`;
      const hm = str.match(/\d{2}:\d{2}(:\d{2})?/);
      return hm ? hm[0] : str;
    };
    const mergeEnvio = (g, s) => {
      const str = String(s || "").trim();
      if (!str) return;
      const t = parseSubTs(str);
      if (!g.minEnv || (t !== null && g.minTs !== null ? t < g.minTs : str < g.minEnv)) {
        g.minEnv = str;
        g.minTs = t;
      }
      if (!g.maxEnv || (t !== null && g.maxTs !== null ? t > g.maxTs : str > g.maxEnv)) {
        g.maxEnv = str;
        g.maxTs = t;
      }
    };

    const subDetalles = [];
    if (totFalt > 0) {
      const faltGrp = new Map();
      f1.faltante.forEach((r) => {
        const valv = `M${r.modulo}-T${r.turno}-V${r.valvula}`;
        const ev = r.evaluador_programado || r.dni_programado || "—";
        const lid = r.lider_modulo || "—";
        const dia = r.dia_programado || "—";
        const k = `${ev}|${lid}|${valv}|${dia}`;
        if (!faltGrp.has(k)) {
          faltGrp.set(k, {
            ev,
            lid,
            valv,
            dia,
            flFalt: 0,
            flProg: 0,
            flExec: 0,
            flSeqInc: false,
            faFalt: 0,
            faProg: 0,
            faExec: 0,
            faSeqInc: false,
            minEnv: "",
            minTs: null,
            maxEnv: "",
            maxTs: null,
            estados: new Set(),
          });
        }
        const g = faltGrp.get(k);
        const esSeqInc = String(r.estado || "").toLowerCase().includes("secuencia");
        if ((r.labor || "").toLowerCase().includes("flor")) {
          g.flFalt += Number(r.pts_faltantes || 0);
          g.flProg += Number(r.pts_programados || 0);
          g.flExec += Number(r.pts_ejecutados || 0);
          if (esSeqInc) g.flSeqInc = true;
        } else {
          g.faFalt += Number(r.pts_faltantes || 0);
          g.faProg += Number(r.pts_programados || 0);
          g.faExec += Number(r.pts_ejecutados || 0);
          if (esSeqInc) g.faSeqInc = true;
        }
        mergeEnvio(g, r.primer_envio);
        mergeEnvio(g, r.ultimo_envio);
        if (r.estado) g.estados.add(r.estado);
      });
      const faltList = [...faltGrp.values()];
      const fmtFaltCell = (falt, exec, prog, seqInc) => {
        if (seqInc) return `<b style="color:#d97706;">Sec. inc.</b>`;
        if (!falt && !prog) return `<span style="color:#cbd5e1;">·</span>`;
        if (!falt) return `<span style="color:#10b981;font-weight:600;">✓</span>`;
        const hint = prog > 0 ? ` <span style="color:#94a3b8;font-size:10.5px;">(${exec}/${prog})</span>` : "";
        return `<b style="color:#dc2626;">${falt}</b>${hint}`;
      };
      subDetalles.push(`
        <div style="margin-top:14px;">
          <div style="display:flex;align-items:center;gap:6px;font-size:12px;font-weight:600;color:#3f3f46;margin-bottom:6px;">
            <span style="width:6px;height:6px;border-radius:999px;background:#ef4444;display:inline-block;"></span>
            Detalle Faltantes por Válvula
          </div>
          <table class="ek-f1-table" style="border:1px solid #e4e4e7;border-radius:8px;overflow:hidden;">
            <thead><tr><th>Evaluador</th><th>Líder Módulo</th><th>Válvula</th><th>Día Prog.</th><th class="is-num">Falt. Conteo</th><th class="is-num">Falt. Fases</th><th>1er Envío</th><th>Hora Fin</th><th>Estado</th></tr></thead>
            <tbody>${faltList.slice(0, 35).map((g) => `<tr><td style="font-weight:600;">${esc(g.ev)}</td><td>${esc(g.lid)}</td><td class="is-code">${esc(g.valv)}</td><td class="is-code">${esc(g.dia)}</td><td class="is-num">${fmtFaltCell(g.flFalt, g.flExec, g.flProg, g.flSeqInc)}</td><td class="is-num">${fmtFaltCell(g.faFalt, g.faExec, g.faProg, g.faSeqInc)}</td><td class="is-code">${esc(fmtHoraCorta(g.minEnv, false))}</td><td class="is-code">${esc(fmtHoraCorta(g.maxEnv, false))}</td><td>${esc([...g.estados].join(" / "))}</td></tr>`).join("")}</tbody>
          </table>
        </div>`);
    }
    if (totSobr > 0) {
      subDetalles.push(`
        <div style="margin-top:14px;">
          <div style="display:flex;align-items:center;gap:6px;font-size:12px;font-weight:600;color:#3f3f46;margin-bottom:6px;">
            <span style="width:6px;height:6px;border-radius:999px;background:#f97316;display:inline-block;"></span>
            Detalle Sobrantes por Válvula
          </div>
          <table class="ek-f1-table" style="border:1px solid #e4e4e7;border-radius:8px;overflow:hidden;">
            <thead><tr><th>Evaluador</th><th>Líder Módulo</th><th>Válvula</th><th>Labor</th><th class="is-num">Prog.</th><th class="is-num">Ejec.</th><th class="is-num">Exc.</th><th>1er Envío</th><th>Hora Fin</th></tr></thead>
            <tbody>${f1.sobrante.slice(0, 25).map((r) => `<tr><td style="font-weight:600;">${esc(r.evaluadores)}</td><td>${esc(r.lider_modulo || "—")}</td><td class="is-code">M${esc(r.modulo)}-T${r.turno}-V${r.valvula}</td><td>${esc(r.labor)}</td><td class="is-num">${r.pts_programados}</td><td class="is-num">${r.pts_ejecutados}</td><td class="is-num" style="font-weight:700;">+${r.excedente}</td><td class="is-code">${esc(fmtHoraCorta(r.primer_envio, false))}</td><td class="is-code">${esc(fmtHoraCorta(r.ultimo_envio, false))}</td></tr>`).join("")}</tbody>
          </table>
        </div>`);
    }
    if (totFF > 0) {
      const ffGrp = new Map();
      f1.fuera_fecha.forEach((r) => {
        const valv = `M${r.modulo}-T${r.turno}-V${r.valvula}`;
        const k = `${r.dni}|${valv}`;
        if (!ffGrp.has(k)) {
          ffGrp.set(k, {
            ev: r.nombres,
            lid: r.lider_modulo || "—",
            valv,
            fl: 0,
            fa: 0,
            minEnv: "",
            minTs: null,
            maxEnv: "",
            maxTs: null,
            sumRetH: 0,
            cnt: 0,
          });
        }
        const g = ffGrp.get(k);
        if ((r.labor || "").toLowerCase().includes("flor")) g.fl += 1;
        else g.fa += 1;
        g.sumRetH += Number(r.retraso_horas || 0);
        g.cnt += 1;
        mergeEnvio(g, r.fecha_subida);
      });
      subDetalles.push(`
        <div style="margin-top:14px;">
          <div style="display:flex;align-items:center;gap:6px;font-size:12px;font-weight:600;color:#3f3f46;margin-bottom:6px;">
            <span style="width:6px;height:6px;border-radius:999px;background:#f59e0b;display:inline-block;"></span>
            Detalle Fuera de Fecha por Válvula (retraso promedio por válvula)
          </div>
          <table class="ek-f1-table" style="border:1px solid #e4e4e7;border-radius:8px;overflow:hidden;">
            <thead><tr><th>Evaluador</th><th>Líder Módulo</th><th>Válvula</th><th class="is-num">Pts Conteo</th><th class="is-num">Pts Fases</th><th>1er Envío</th><th>Hora Fin</th><th class="is-num">Retraso Prom.</th></tr></thead>
            <tbody>${[...ffGrp.values()].slice(0, 30).map((g) => `<tr><td style="font-weight:700;">${esc(g.ev)}</td><td style="color:#52525b;">${esc(g.lid)}</td><td class="is-code">${esc(g.valv)}</td><td class="is-num">${g.fl}</td><td class="is-num">${g.fa}</td><td class="is-code">${esc(fmtHoraCorta(g.minEnv, true))}</td><td class="is-code">${esc(fmtHoraCorta(g.maxEnv, true))}</td><td class="is-num" style="font-weight:600;">${fmtDelayAvg(g.sumRetH / Math.max(1, g.cnt))}</td></tr>`).join("")}</tbody>
          </table>
        </div>`);
    }

    // Bloque 02: Mala Programación (Líderes de Módulo) = Evaluador No Asignado + Ejecutado Sin Programación
    const mpGrp = new Map();
    const noAsigValvs = new Set();
    const sinProgValvs = new Set();
    const mpLiders = new Set();
    (f1.eval_no_asignado || []).forEach((r) => {
      const lid = r.lider_modulo || "No asignado";
      const valv = `M${r.modulo}-T${r.turno}-V${r.valvula}`;
      const progLbl = `${r.dni_programado} - ${r.nombre_programado || "No registrado"}`;
      const subLbl = `${r.dni_ejecutor} - ${r.nombre_ejecutor}`;
      noAsigValvs.add(valv);
      mpLiders.add(lid);
      const k = `${lid}|${valv}|${progLbl}|${subLbl}`;
      if (!mpGrp.has(k)) mpGrp.set(k, { lid, valv, progLbl, subLbl, fl: 0, fa: 0 });
      const g = mpGrp.get(k);
      if ((r.labor || "").toLowerCase().includes("flor")) g.fl += 1;
      else g.fa += 1;
    });
    const mpList = [...mpGrp.values()];
    const sumMpFl = mpList.reduce((a, g) => a + g.fl, 0);
    const sumMpFa = mpList.reduce((a, g) => a + g.fa, 0);
    const tblLiderNoAsig = mpList.length
      ? `<div style="margin-top:4px;">
          <div style="display:flex;align-items:center;gap:6px;font-size:12px;font-weight:600;color:#3f3f46;margin-bottom:6px;">
            <span style="width:6px;height:6px;border-radius:999px;background:#8b5cf6;display:inline-block;"></span>
            Evaluador No Asignado (${totNoAsig} pts)
          </div>
          <table class="ek-f1-table" style="border:1px solid #e4e4e7;border-radius:10px;overflow:hidden;">
            <thead><tr><th>Líder de Módulo</th><th>Válvula</th><th>Programado</th><th>Quien Subió</th><th class="is-num">Pts Conteo</th><th class="is-num">Pts Fases</th><th class="is-num">Total</th></tr></thead>
            <tbody>
              ${mpList
                .slice(0, 40)
                .map(
                  (g) => `<tr>
                    <td style="font-weight:700;">${esc(g.lid)}</td>
                    <td class="is-code">${esc(g.valv)}</td>
                    <td style="color:#52525b;">${esc(g.progLbl)}</td>
                    <td>${esc(g.subLbl)}</td>
                    <td class="is-num">${g.fl}</td>
                    <td class="is-num">${g.fa}</td>
                    <td class="is-num"><span style="background:#f4f4f5;border-radius:99px;padding:2px 8px;font-weight:700;">${g.fl + g.fa}</span></td>
                  </tr>`
                )
                .join("")}
              <tr style="background:#fafafa;font-weight:700;border-top:1px solid #e4e4e7;">
                <td>Total</td><td>—</td><td>—</td><td>—</td>
                <td class="is-num">${sumMpFl}</td>
                <td class="is-num">${sumMpFa}</td>
                <td class="is-num">${sumMpFl + sumMpFa}</td>
              </tr>
            </tbody>
          </table>
        </div>`
      : "";

    const spGrp = new Map();
    sinProgRows.forEach((r) => {
      const lid = r.lider_modulo || "No asignado";
      const valv = `M${r.modulo}-T${r.turno}-V${r.valvula}`;
      sinProgValvs.add(valv);
      mpLiders.add(lid);
      const k = `${lid}|${valv}|${r.variedad}|${r.fecha}|${r.dni}|${r.tipo_incidencia}`;
      if (!spGrp.has(k)) {
        spGrp.set(k, {
          lid,
          valv,
          vr: r.variedad || "—",
          tipo:
            r.tipo_incidencia === "Sin Muestra Programada"
              ? "Sin muestra"
              : r.tipo_incidencia === "Sin Líder de Turno"
              ? "Sin líder turno"
              : "Sin prog.",
          fecha: r.fecha || "",
          ev: r.nombres || r.dni,
          fl: 0,
          fa: 0,
        });
      }
      const g = spGrp.get(k);
      if ((r.labor || "").toLowerCase().includes("flor")) g.fl += 1;
      else g.fa += 1;
    });
    const spList = [...spGrp.values()];
    const sumSpFl = spList.reduce((a, g) => a + g.fl, 0);
    const sumSpFa = spList.reduce((a, g) => a + g.fa, 0);
    const tblLiderSinProg = spList.length
      ? `<div style="margin-top:14px;">
          <div style="display:flex;align-items:center;gap:6px;font-size:12px;font-weight:600;color:#3f3f46;margin-bottom:6px;">
            <span style="width:6px;height:6px;border-radius:999px;background:#0ea5e9;display:inline-block;"></span>
            Ejecutado Sin Programación / Sin Muestra (${totSinProg} pts)
          </div>
          <table class="ek-f1-table" style="border:1px solid #e4e4e7;border-radius:10px;overflow:hidden;">
            <thead><tr><th>Líder de Módulo</th><th>Válvula</th><th>Motivo</th><th>Fecha</th><th>Evaluador</th><th class="is-num">Pts Conteo</th><th class="is-num">Pts Fases</th><th class="is-num">Total</th></tr></thead>
            <tbody>
              ${spList
                .slice(0, 30)
                .map(
                  (g) => `<tr>
                    <td style="font-weight:700;">${esc(g.lid)}</td>
                    <td class="is-code">${esc(g.valv)}</td>
                    <td>${esc(g.tipo)}</td>
                    <td class="is-code">${esc(g.fecha)}</td>
                    <td>${esc(g.ev)}</td>
                    <td class="is-num">${g.fl}</td>
                    <td class="is-num">${g.fa}</td>
                    <td class="is-num"><span style="background:#f4f4f5;border-radius:99px;padding:2px 8px;font-weight:700;">${g.fl + g.fa}</span></td>
                  </tr>`
                )
                .join("")}
              <tr style="background:#fafafa;font-weight:700;border-top:1px solid #e4e4e7;">
                <td>Total</td><td>—</td><td>—</td><td>—</td><td>—</td>
                <td class="is-num">${sumSpFl}</td>
                <td class="is-num">${sumSpFa}</td>
                <td class="is-num">${sumSpFl + sumSpFa}</td>
              </tr>
            </tbody>
          </table>
        </div>`
      : "";

    const tblLider =
      tblLiderNoAsig || tblLiderSinProg
        ? `${tblLiderNoAsig}${tblLiderSinProg}`
        : `<div style="padding:12px;text-align:center;color:#047857;font-size:12px;background:#ecfdf5;border-radius:8px;">✓ Sin errores de Mala Programación ni válvulas sin programar.</div>`;

    const block01Html = `
      <div style="margin-top:16px;border:1px solid ${totEjecValv > 0 ? "#fecaca" : "#e4e4e7"};border-radius:14px;padding:16px 18px;background:#ffffff;">
        <div style="display:flex;align-items:center;justify-content:space-between;margin-bottom:12px;">
          <div style="display:flex;align-items:center;gap:10px;">
            <span style="width:8px;height:8px;border-radius:999px;background:${totEjecValv > 0 ? "#ef4444" : "#10b981"};display:inline-block;"></span>
            <div>
              <div style="font-size:14px;font-weight:650;color:#09090b;">01 · Errores de Evaluadores (Ejecución en Campo)</div>
              <div style="font-size:11.5px;color:#71717a;">Resumen por válvula única · Faltantes, sobrantes, cierres fuera de hora y ubicación/variedad</div>
            </div>
          </div>
          <span style="border:1px solid #e4e4e7;background:#fafafa;border-radius:999px;padding:3px 10px;font-size:11.5px;font-weight:600;color:#18181b;">${totEjecValv} válvula(s)</span>
        </div>
        <div style="display:grid;grid-template-columns:repeat(4,1fr);gap:8px;margin-bottom:12px;">
          ${kpiMini("Válvulas faltantes", totFaltValv, "#ef4444")}
          ${kpiMini("Válvulas sobrantes", totSobrValv, "#f97316")}
          ${kpiMini("Válvulas fuera de fecha", totFFValv, "#f59e0b")}
          ${kpiMini("Válvulas con error de Ubic./Futuro", totUbicValv, "#8b5cf6")}
        </div>
        ${tblEval}
        ${subDetalles.join("")}
      </div>`;

    const totNoAsigValv = noAsigValvs.size;
    const totSinProgValv = sinProgValvs.size;
    const totLiderValv = totNoAsigValv + totSinProgValv;

    const block02Html = `
      <div style="margin-top:16px;border:1px solid ${totLiderValv > 0 ? "#ddd6fe" : "#e4e4e7"};border-radius:14px;padding:16px 18px;background:#ffffff;">
        <div style="display:flex;align-items:center;justify-content:space-between;margin-bottom:12px;">
          <div style="display:flex;align-items:center;gap:10px;">
            <span style="width:8px;height:8px;border-radius:999px;background:${totLiderValv > 0 ? "#8b5cf6" : "#10b981"};display:inline-block;"></span>
            <div>
              <div style="font-size:14px;font-weight:650;color:#09090b;">02 · Mala Programación (Líderes de Módulo)</div>
              <div style="font-size:11.5px;color:#71717a;">Resumen por válvula única · Válvulas sin programación o evaluadas por personal distinto al asignado</div>
            </div>
          </div>
          <span style="border:1px solid #e4e4e7;background:#fafafa;border-radius:999px;padding:3px 10px;font-size:11.5px;font-weight:600;color:#18181b;">${totLiderValv} válvula(s)</span>
        </div>
        <div style="display:grid;grid-template-columns:repeat(3,1fr);gap:8px;margin-bottom:12px;">
          ${kpiMini("Eval. No Asig.", totNoAsigValv, "#8b5cf6")}
          ${kpiMini("Sin Programación", totSinProgValv, "#0ea5e9")}
          ${kpiMini("Líderes Involucrados", mpLiders.size, "#0f172a")}
        </div>
        ${tblLider}
      </div>`;

    // Guardar 2 imágenes independientes para que sean nítidas y legibles al compartir en WhatsApp/Teams
    window.__ekErrPngSlides = [
      {
        label: `Imagen 1 · Ejecución en Campo (${totEjecValv})`,
        suffix: "Evaluadores",
        titulo: "Resumen de Errores · Fase 1 (Evaluadores)",
        badge: `${totEjecValv} válvula(s)`,
        dot: totEjecValv > 0 ? "#ef4444" : "#10b981",
        bodyHtml: block01Html,
      },
      {
        label: `Imagen 2 · Mala Programación (${totLiderValv})`,
        suffix: "MalaProgramacion",
        titulo: "Resumen de Errores · Fase 1 (Mala Programación)",
        badge: `${totLiderValv} válvula(s)`,
        dot: totLiderValv > 0 ? "#8b5cf6" : "#10b981",
        bodyHtml: block02Html,
      },
    ];
    blocksHtml = block01Html;
  } else {
    window.__ekErrPngSlides = null;
    const rows = f2Rows || [];

    // Traducir mensajes técnicos (CV/SD/P90) a lenguaje sencillo de campo y señalar el punto más alejado
    const simplificarDetalleF2 = (cat, det) => {
      const s = String(det || "");
      if (cat === "Digitación") {
        if (s.toLowerCase().includes("dispersión")) {
          const clean = s.replace(/^Dispersión\s*2026:\s*/i, "");
          const parts = clean.split(" ; ").map((seg) => {
            const m = seg.match(/^([^(]+)\(([^·)]+)/);
            const atip = seg.match(/Atípico:\s*(P\d+)/i);
            if (m) {
              const est = m[1].trim();
              const valsRaw = m[2].trim();
              // Detectar el punto más alejado de la mediana para orientar al evaluador
              let ptoSug = atip ? atip[1] : null;
              if (!ptoSug) {
                const pairs = [...valsRaw.matchAll(/(P\d+):\s*([0-9.]+)/g)].map((x) => ({
                  p: x[1],
                  v: parseFloat(x[2]),
                }));
                if (pairs.length >= 2) {
                  const sorted = [...pairs].sort((a, b) => a.v - b.v);
                  const med = sorted[Math.floor(sorted.length / 2)].v;
                  let best = pairs[0];
                  let bestD = -1;
                  pairs.forEach((pr) => {
                    const d = Math.abs(pr.v - med);
                    if (d > bestD) { bestD = d; best = pr; }
                  });
                  if (bestD > 0) ptoSug = best.p;
                }
              }
              const vals = valsRaw.replace(/\s*\|\s*/g, " · ");
              return `${est} (${vals} órg./pl.)${ptoSug ? ` — verificar ${ptoSug}` : ""}`;
            }
            return seg.split("·")[0].trim();
          });
          return `Diferencia alta entre puntos en ${parts.join("; ")}`;
        }
        if (s.toLowerCase().includes("dato vacío")) return "Falta un dato obligatorio en el registro";
        if (s.toLowerCase().includes("total órganos = 0") || s.toLowerCase().includes("sin órganos")) return "Total de órganos en 0 — verificar conteo";
        if (s.toLowerCase().includes("atípico extremo")) return "Conteo excesivamente alto — verificar digitación";
        if (s.toLowerCase().includes("dni")) return "DNI inválido (debe tener 8 dígitos)";
        return s;
      }
      if (cat === "Mala Evaluación") {
        const m = s.match(/^(Caída|Salto)[^v]*vs\s*(S\d+)\s*\(([^·)]+)/i);
        if (m) {
          const dir = m[1].toLowerCase().startsWith("ca") ? "Caída fuerte" : "Subida fuerte";
          return `${dir} respecto a ${m[2]} (${m[3].trim()})`;
        }
        return s.split("|")[0].trim();
      }
      if (cat === "Duplicidad") {
        if (s.toLowerCase().includes("mismos datos") && s.toLowerCase().includes("mismo evaluador")) {
          return "Registro enviado dos veces con los mismos datos";
        }
        return "Registro duplicado en el mismo punto — verificar cuál corresponde";
      }
      if (cat === "Plantas" || cat === "Plantas Totales" || cat === "Concurrencia de Datos" || cat === "Bayas Cosechables No Programadas") {
        return s;
      }
      return s;
    };

    // Agrupar tarjetas por evaluador y consolidar puntos de la misma válvula/labor/categoría
    const byEv = new Map();
    const allGrouped = [];
    rows.forEach((r) => {
      const kEv = r.dni || r.nombres || "Sin DNI";
      if (!byEv.has(kEv)) byEv.set(kEv, { dni: r.dni, nom: r.nombres, byValv: new Map() });
      const evObj = byEv.get(kEv);
      const isConcRow = r.cat === "Concurrencia de Datos";
      const kValv = isConcRow
        ? `CONC|${r.fecha}|${r.lab}|${r.origRow?.estadio || ""}|${r.origRow?.valor_repetido ?? ""}`
        : `${r.modulo}|${r.turno}|${r.valvula}|${r.lab}|${r.cat}`;
      if (!evObj.byValv.has(kValv)) {
        const item = {
          modulo: r.modulo,
          turno: r.turno,
          valvula: r.valvula,
          lab: r.lab,
          cat: r.cat,
          sev: r.sev,
          isConc: isConcRow,
          concTitle: isConcRow ? `${r.origRow?.n_valvulas || ""} válvulas · M${r.modulo}` : "",
          concSub: isConcRow ? `${r.lab} · ${r.fecha} · ${r.origRow?.n_puntos || 0} ptos` : "",
          puntos: new Set(),
          msg: simplificarDetalleF2(r.cat, r.detalle),
        };
        evObj.byValv.set(kValv, item);
        allGrouped.push(item);
      }
      const vObj = evObj.byValv.get(kValv);
      if (!isConcRow && r.punto !== undefined && r.punto !== null && String(r.punto).trim() !== "") {
        vObj.puntos.add(String(r.punto));
      }
    });

    const nDig = allGrouped.filter((x) => x.cat === "Digitación").length;
    const nMala = allGrouped.filter((x) => x.cat === "Mala Evaluación").length;
    const nDup = allGrouped.filter((x) => x.cat === "Duplicidad").length;
    const nPt = allGrouped.filter((x) => x.cat === "Plantas" || x.cat === "Plantas Totales").length;
    const nConc = allGrouped.filter((x) => x.cat === "Concurrencia de Datos").length;
    const nCos = allGrouped.filter((x) => x.cat === "Bayas Cosechables No Programadas").length;
    const totValvsF2 = allGrouped.length;
    headerBadgeTxt = `${totValvsF2} ${totValvsF2 === 1 ? "válvula por revisar" : "válvulas por revisar"}`;
    headerDotCol = totValvsF2 > 0 ? "#ef4444" : "#10b981";

    const renderEvCardF2 = (g, itemsSlice, contLabel = "") => `
      <div style="border:1px solid #e4e4e7;border-radius:10px;overflow:hidden;background:#fff;margin-bottom:10px;">
        <div style="display:flex;align-items:center;justify-content:space-between;padding:8px 14px;background:#fafafa;border-bottom:1px solid #e4e4e7;">
          <div>
            <div style="font-size:13px;font-weight:600;color:#09090b;">${esc(g.nom || g.dni)}${contLabel ? ` <span style="font-weight:400;color:#64748b;font-size:11.5px;">${esc(contLabel)}</span>` : ""}</div>
            <div style="font-size:11px;color:#71717a;">DNI ${esc(g.dni || "-")}</div>
          </div>
          <span style="background:#fffbeb;color:#b45309;border:1px solid #fde68a;border-radius:999px;padding:2px 9px;font-size:11px;font-weight:600;">${itemsSlice.length} ${itemsSlice.length === 1 ? "incidencia" : "incidencias"}</span>
        </div>
        ${itemsSlice
          .map((it, idx) => {
            const ptsList = [...it.puntos].sort().map((p) => (String(p).startsWith("P") ? p : `P${p}`)).join(", ");
            return `
            <div style="display:grid;grid-template-columns:205px 1fr auto;gap:12px;align-items:center;padding:8px 14px;${idx < itemsSlice.length - 1 ? "border-bottom:1px solid #f4f4f5;" : ""}">
              <div>
                <div style="font-size:12.5px;font-weight:600;color:#09090b;">${it.isConc ? esc(it.concTitle) : `Módulo ${esc(it.modulo)} · T${it.turno} · V${it.valvula}`}</div>
                <div style="font-size:11px;color:#71717a;margin-top:2px;">${it.isConc ? esc(it.concSub) : `${esc(it.lab)}${ptsList ? ` · ${esc(ptsList)}` : ""}`}</div>
              </div>
              <div style="font-size:12px;color:#3f3f46;"><b>${esc(it.cat)}:</b> ${esc(it.msg)}</div>
              <span style="background:#fffbeb;color:#b45309;border:1px solid #fde68a;border-radius:999px;padding:2px 8px;font-size:10.5px;font-weight:600;">${esc(it.sev)}</span>
            </div>`;
          })
          .join("")}
      </div>`;

    const f2KpiStrip = `
      <div style="display:grid;grid-template-columns:repeat(6,1fr);gap:8px;margin-bottom:12px;">
        ${kpiMini("Error de Digitación", nDig, "#ef4444")}
        ${kpiMini("Mala Evaluación", nMala, "#f97316")}
        ${kpiMini("Duplicidad", nDup, "#8b5cf6")}
        ${kpiMini("Plantas", nPt, "#dc2626")}
        ${kpiMini("Concurrencia", nConc, "#0284c7")}
        ${kpiMini("Cosechables", nCos, "#059669")}
      </div>`;

    // Preparar unidades de tarjetas (si un evaluador tiene >14 incidencias se divide en sub-tarjetas)
    const cardChunks = [];
    [...byEv.values()].forEach((g) => {
      const items = [...g.byValv.values()];
      const maxPerCard = 14;
      if (items.length <= maxPerCard) {
        cardChunks.push({ html: renderEvCardF2(g, items), weight: items.length + 1.5 });
      } else {
        const subParts = Math.ceil(items.length / maxPerCard);
        for (let sp = 0; sp < subParts; sp++) {
          const sl = items.slice(sp * maxPerCard, (sp + 1) * maxPerCard);
          cardChunks.push({
            html: renderEvCardF2(g, sl, `(parte ${sp + 1}/${subParts})`),
            weight: sl.length + 1.5,
          });
        }
      }
    });

    const totalWeight = cardChunks.reduce((a, c) => a + c.weight, 0);
    const maxWeightPerSlide = 16;

    if (cardChunks.length > 1 && totalWeight > maxWeightPerSlide) {
      // Dividir de forma balanceada en 2 (o N) imágenes PNG legibles
      const targetSlides = Math.max(2, Math.ceil(totalWeight / maxWeightPerSlide));
      const targetPerSlide = totalWeight / targetSlides;
      const buckets = [[]];
      let curW = 0;
      cardChunks.forEach((ch, idx) => {
        const remaining = cardChunks.length - idx;
        if (
          buckets[buckets.length - 1].length > 0 &&
          curW + ch.weight > targetPerSlide * 1.15 &&
          buckets.length < targetSlides &&
          remaining >= targetSlides - buckets.length
        ) {
          buckets.push([]);
          curW = 0;
        }
        buckets[buckets.length - 1].push(ch.html);
        curW += ch.weight;
      });
      const nSl = buckets.length;
      window.__ekErrPngSlides = buckets.map((bCards, idx) => ({
        label: `Imagen ${idx + 1} de ${nSl}`,
        suffix: `parte${idx + 1}`,
        titulo: `${tituloRep} · Parte ${idx + 1}/${nSl}`,
        dot: headerDotCol,
        badge: headerBadgeTxt,
        bodyHtml: `
          <div style="margin-top:16px;">
            <div style="display:flex;align-items:center;gap:8px;margin-bottom:10px;">
              <span style="font-size:11px;font-weight:700;background:#18181b;color:#fff;padding:2px 7px;border-radius:6px;">0${idx + 1}</span>
              <span style="font-size:13.5px;font-weight:650;color:#09090b;">Qué debe revisar cada evaluador ${idx > 0 ? `(continuación · Parte ${idx + 1}/${nSl})` : `(Parte 1/${nSl})`}</span>
            </div>
            ${idx === 0 ? f2KpiStrip : ""}
            ${bCards.join("")}
          </div>`,
      }));
    } else {
      window.__ekErrPngSlides = null;
      const cardsHtml =
        cardChunks.length > 0
          ? cardChunks.map((c) => c.html).join("")
          : `<div style="padding:18px;text-align:center;color:#047857;font-size:13px;background:#ecfdf5;border-radius:8px;">✓ Sin errores de conteo o fases en este corte.</div>`;
      blocksHtml = `
        <div style="margin-top:16px;">
          <div style="display:flex;align-items:center;gap:8px;margin-bottom:10px;">
            <span style="font-size:11px;font-weight:700;background:#18181b;color:#fff;padding:2px 7px;border-radius:6px;">01</span>
            <span style="font-size:13.5px;font-weight:650;color:#09090b;">Qué debe revisar cada evaluador</span>
          </div>
          ${f2KpiStrip}
          ${cardsHtml}
        </div>`;
    }
  }

  const slides = window.__ekErrPngSlides;
  let activeSlideIdx = 0;
  const tabsBar = document.getElementById("exp_err_png_tabs");
  const btnBoth = document.getElementById("btn_dl_err_png_both");

  const renderCardHtml = (tRep, dotCol, badgeTxt, bHtml) => `
    <div style="display:flex;align-items:center;justify-content:space-between;padding-bottom:14px;border-bottom:1px solid #e4e4e7;">
      <div style="display:flex;align-items:center;gap:12px;">
        <img src="assets/logo_cerro_prieto.png" style="height:32px;width:auto;" onerror="this.style.display='none';" />
        <div>
          <div style="font-size:16px;font-weight:650;color:#09090b;letter-spacing:-0.02em;">${esc(tRep)}</div>
          <div style="font-size:11.5px;color:#71717a;margin-top:2px;">${esc(semTxt)} · ${esc(envTxt)} · ${esc(fechaGen)}</div>
        </div>
      </div>
      <div style="display:inline-flex;align-items:center;gap:6px;padding:4px 11px;border-radius:999px;border:1px solid #e4e4e7;background:#fafafa;font-size:11.5px;font-weight:600;color:#18181b;">
        <span style="width:7px;height:7px;border-radius:999px;background:${dotCol};display:inline-block;"></span>
        ${esc(badgeTxt)}
      </div>
    </div>
    ${bHtml}
  `;

  const btnCopyPng = document.getElementById("btn_copy_err_png");
  const renderActiveSlide = () => {
    if (slides && slides.length > 1) {
      const s = slides[activeSlideIdx] || slides[0];
      host.innerHTML = renderCardHtml(s.titulo, s.dot, s.badge, s.bodyHtml);
      if (tabsBar) {
        tabsBar.style.display = "flex";
        tabsBar.innerHTML = slides
          .map(
            (sl, idx) =>
              `<button type="button" class="rust-subtab-btn ${idx === activeSlideIdx ? "is-active" : ""}" data-png-slide="${idx}">${esc(sl.label)}</button>`
          )
          .join("");
        tabsBar.querySelectorAll("[data-png-slide]").forEach((b) => {
          b.onclick = () => {
            activeSlideIdx = parseInt(b.getAttribute("data-png-slide"), 10) || 0;
            renderActiveSlide();
          };
        });
      }
      if (btnBoth) {
        btnBoth.style.display = "";
        btnBoth.textContent = `Descargar todas (${slides.length} PNG)`;
      }
      if (btnCopyPng) {
        btnCopyPng.textContent = `Copiar Parte ${activeSlideIdx + 1} / ${slides.length}`;
      }
    } else {
      if (tabsBar) tabsBar.style.display = "none";
      if (btnBoth) btnBoth.style.display = "none";
      if (btnCopyPng) btnCopyPng.textContent = "Copiar imagen";
      host.innerHTML = renderCardHtml(tituloRep, headerDotCol, headerBadgeTxt, blocksHtml);
    }
  };

  renderActiveSlide();
  openModal("modal_export_err_png");

  const captureCanvas = () => window.html2canvas(host, { scale: 2, useCORS: true, backgroundColor: "#ffffff" });

  document.getElementById("btn_dl_err_png").onclick = async () => {
    try {
      const canvas = await captureCanvas();
      const suffix = slides && slides[activeSlideIdx] ? `_${slides[activeSlideIdx].suffix}` : "";
      const a = document.createElement("a");
      a.download = `${fileBase}${suffix}.png`;
      a.href = canvas.toDataURL("image/png");
      a.click();
      toast("Imagen PNG descargada.", "success");
    } catch (err) {
      toast("Error descargando PNG: " + err, "error");
    }
  };

  if (btnBoth) {
    btnBoth.onclick = async () => {
      if (!slides || slides.length < 2) return;
      const prevIdx = activeSlideIdx;
      try {
        for (let i = 0; i < slides.length; i++) {
          activeSlideIdx = i;
          renderActiveSlide();
          await new Promise((r) => setTimeout(r, 80));
          const canvas = await captureCanvas();
          const a = document.createElement("a");
          a.download = `${fileBase}_${slides[i].suffix}.png`;
          a.href = canvas.toDataURL("image/png");
          a.click();
          await new Promise((r) => setTimeout(r, 150));
        }
        toast("Se descargaron las 2 imágenes PNG.", "success");
      } catch (err) {
        toast("Error descargando ambas imágenes: " + err, "error");
      } finally {
        activeSlideIdx = prevIdx;
        renderActiveSlide();
      }
    };
  }

  document.getElementById("btn_copy_err_png").onclick = async () => {
    const btn = document.getElementById("btn_copy_err_png");
    const prevTxt = btn ? btn.textContent : "Copiar imagen";
    if (btn) {
      btn.disabled = true;
      btn.textContent = "Copiando...";
    }
    try {
      const canvas = await captureCanvas();
      const dataUrl = canvas.toDataURL("image/png");
      const slideTag = slides && slides.length > 1 ? `Parte ${activeSlideIdx + 1} / ${slides.length}` : "Imagen";
      try {
        await invoke("copiar_imagen_portapapeles", { pngBase64: dataUrl });
        toast(`${slideTag} copiada al portapapeles (Ctrl+V en WhatsApp / Teams).`, "success");
      } catch (_nativeErr) {
        await new Promise((resolve, reject) => {
          canvas.toBlob(async (blob) => {
            try {
              await navigator.clipboard.write([new ClipboardItem({ "image/png": blob })]);
              resolve();
            } catch (e) {
              reject(e);
            }
          }, "image/png");
        });
        toast(`${slideTag} copiada al portapapeles (Ctrl+V en WhatsApp / Teams).`, "success");
      }
    } catch (err) {
      toast("No se pudo copiar al portapapeles; usa Descargar PNG. (" + err + ")", "error");
    } finally {
      if (btn) {
        btn.disabled = false;
        btn.textContent = prevTxt;
      }
    }
  };
}

function openUmbralesModal() {
  const body = document.getElementById("modal_umbrales_body");
  if (!STATE.lastUmbrales.length) {
    body.innerHTML = `<p style="font-size:13px;color:#64748b;">No hay suficientes registros históricos para calcular umbrales empíricos.</p>`;
  } else {
    renderGenericTable(body, {
      exportName: "umbrales_empiricos_2026",
      headers: ["Estadio", "N Ref.", "CV P50%", "CV P85%", "CV P90%", "CV P95%", "SD P50", "SD P85", "SD P90", "SD P95"],
      rows: STATE.lastUmbrales.map((u) => [
        u.estadio, u.n_ref, u.cv_p50, u.cv_p85, u.cv_p90, u.cv_p95, u.sd_p50, u.sd_p85, u.sd_p90, u.sd_p95,
      ]),
    });
  }
  openModal("modal_umbrales");
}

async function openCosechablesProgModal(semanaFiltro) {
  const body = document.getElementById("modal_cosechables_body");
  const titleEl = document.getElementById("cosech_modal_title");
  const sumEl = document.getElementById("cosech_modal_summary");
  const saveBtn = document.getElementById("btn_save_cosechables_prog");
  if (!body) return;

  body.innerHTML = `<div style="padding:20px;text-align:center;color:#64748b;font-size:13px;">Cargando válvulas de la semana...</div>`;
  openModal("modal_cosechables_prog");

  let payload;
  try {
    payload = await invoke("get_cosechables_prog", { semana: semanaFiltro ?? null });
  } catch (err) {
    body.innerHTML = `<div style="padding:16px;color:#b91c1c;font-size:13px;">Error cargando configuración: ${esc(err)}</div>`;
    return;
  }

  const sem = payload.semana;
  if (titleEl) titleEl.textContent = `Programación de Bayas Cosechables · Semana ${sem}`;

  const DIAS = ["Lunes", "Martes", "Miércoles", "Jueves", "Viernes", "Sábado"];
  const keyOf = (dia, m, t, v, vk) => `${dia}|${m}|${t}|${v}|${vk}`;

  // Mapa de selecciones activas: key -> { semana, dia, modulo, turno, valvula, variedad }
  const selMap = new Map();
  (payload.seleccionados || []).forEach((it) => {
    const vk = String(it.variedad || "").split("(")[0].replace(/[^A-Za-z0-9]/g, "").toUpperCase();
    selMap.set(keyOf(it.dia, it.modulo, it.turno, it.valvula, vk), { ...it, semana: sem });
  });

  let activeDay = DIAS.find((d) => (payload.candidatos_por_dia?.[d] || []).length > 0) || "Lunes";
  let searchQ = "";
  let showCatalog = false;

  const countForDay = (d) => {
    let n = 0;
    for (const v of selMap.values()) if (v.dia === d) n++;
    return n;
  };

  const renderModalBody = () => {
    const dayCands = payload.candidatos_por_dia?.[activeDay] || [];
    const baseList = showCatalog ? (payload.catalogo_valvulas || []) : dayCands;
    const q = searchQ.trim().toLowerCase();
    const filtered = q
      ? baseList.filter((c) => {
          const txt = `m${c.modulo} t${c.turno} v${c.valvula} m${c.modulo}-t${c.turno}-v${c.valvula} ${c.variedad}`.toLowerCase();
          return txt.includes(q);
        })
      : baseList;

    if (sumEl) {
      sumEl.textContent = `Semana ${sem}: ${selMap.size} válvula(s)-variedad habilitadas en total · ${activeDay}: ${countForDay(activeDay)}`;
    }

    body.innerHTML = `
      <div style="display:flex;gap:6px;flex-wrap:wrap;margin-bottom:12px;">
        ${DIAS.map((d) => {
          const nSel = countForDay(d);
          const nCand = (payload.candidatos_por_dia?.[d] || []).length;
          const act = d === activeDay;
          return `<button type="button" data-cday="${d}" style="padding:6px 12px;border-radius:8px;border:1px solid ${act ? "#0f172a" : "#e2e8f0"};background:${act ? "#0f172a" : "#ffffff"};color:${act ? "#ffffff" : "#334155"};font-size:12px;font-weight:600;cursor:pointer;display:inline-flex;align-items:center;gap:6px;">
            <span>${d}</span>
            <span style="font-size:10.5px;padding:1px 6px;border-radius:99px;background:${act ? "rgba(255,255,255,.18)" : nSel > 0 ? "#dcfce7" : "#f1f5f9"};color:${act ? "#fff" : nSel > 0 ? "#166534" : "#64748b"};">${nSel}/${nCand}</span>
          </button>`;
        }).join("")}
      </div>

      <div style="display:flex;gap:8px;align-items:center;flex-wrap:wrap;margin-bottom:10px;">
        <input id="cosech_search_inp" type="text" value="${esc(searchQ)}" placeholder="Buscar módulo, turno, válvula o variedad (ej. M12, V13, Rocio)..." style="flex:1;min-width:220px;height:34px;padding:0 10px;border:1px solid #cbd5e1;border-radius:8px;font-size:12.5px;" />
        <label style="display:inline-flex;align-items:center;gap:6px;font-size:12px;color:#334155;cursor:pointer;user-select:none;">
          <input id="cosech_show_cat" type="checkbox" ${showCatalog ? "checked" : ""} />
          <span>Todo el catálogo (${(payload.catalogo_valvulas || []).length})</span>
        </label>
        <button type="button" id="cosech_sel_all" class="rust-btn-sm">Marcar visibles</button>
        <button type="button" id="cosech_clr_day" class="rust-btn-sm">Limpiar ${activeDay}</button>
      </div>

      ${
        filtered.length === 0
          ? `<div style="padding:20px;text-align:center;color:#64748b;font-size:12.5px;border:1px dashed #cbd5e1;border-radius:10px;">
              No hay válvulas ${showCatalog ? "que coincidan con la búsqueda" : `programadas para ${activeDay}`}. Activa <b>Todo el catálogo</b> si deseas agregar una manualmente.
            </div>`
          : `<div style="border:1px solid #e2e8f0;border-radius:10px;overflow:hidden;max-height:380px;overflow-y:auto;">
              <table class="ek-f1-table" style="margin:0;">
                <thead>
                  <tr>
                    <th style="width:40px;text-align:center;">✓</th>
                    <th>Módulo</th>
                    <th>Turno</th>
                    <th>Válvula</th>
                    <th>Variedad</th>
                    <th>Estado en ${activeDay}</th>
                  </tr>
                </thead>
                <tbody>
                  ${filtered
                    .map((c) => {
                      const k = keyOf(activeDay, c.modulo, c.turno, c.valvula, c.variedad_clave);
                      const checked = selMap.has(k);
                      return `<tr data-ckey="${esc(k)}" style="cursor:pointer;${checked ? "background:#f0fdf4;" : ""}">
                        <td style="text-align:center;"><input type="checkbox" ${checked ? "checked" : ""} style="pointer-events:none;" /></td>
                        <td style="font-weight:700;">M${esc(c.modulo)}</td>
                        <td>T${c.turno}</td>
                        <td>V${c.valvula}</td>
                        <td style="font-weight:600;">${esc(c.variedad)}</td>
                        <td>${
                          c.tiene_datos_cosechables
                            ? `<span class="rust-pill sev-media" style="font-size:10.5px;">Con datos &gt; 0</span>`
                            : checked
                            ? `<span class="rust-pill sev-ok" style="font-size:10.5px;">Autorizada</span>`
                            : `<span style="color:#94a3b8;font-size:11.5px;">No autorizada</span>`
                        }</td>
                      </tr>`;
                    })
                    .join("")}
                </tbody>
              </table>
            </div>`
      }
    `;

    body.querySelectorAll("[data-cday]").forEach((btn) => {
      btn.onclick = () => {
        activeDay = btn.getAttribute("data-cday");
        renderModalBody();
      };
    });

    const inp = document.getElementById("cosech_search_inp");
    if (inp) {
      inp.oninput = () => {
        searchQ = inp.value;
        const pos = inp.selectionStart;
        renderModalBody();
        const inp2 = document.getElementById("cosech_search_inp");
        if (inp2) {
          inp2.focus();
          inp2.setSelectionRange(pos, pos);
        }
      };
    }

    const chkCat = document.getElementById("cosech_show_cat");
    if (chkCat) {
      chkCat.onchange = () => {
        showCatalog = chkCat.checked;
        renderModalBody();
      };
    }

    const btnAll = document.getElementById("cosech_sel_all");
    if (btnAll) {
      btnAll.onclick = () => {
        filtered.forEach((c) => {
          const k = keyOf(activeDay, c.modulo, c.turno, c.valvula, c.variedad_clave);
          selMap.set(k, {
            semana: sem,
            dia: activeDay,
            modulo: c.modulo,
            turno: c.turno,
            valvula: c.valvula,
            variedad: c.variedad,
          });
        });
        renderModalBody();
      };
    }

    const btnClr = document.getElementById("cosech_clr_day");
    if (btnClr) {
      btnClr.onclick = () => {
        for (const [k, v] of [...selMap.entries()]) {
          if (v.dia === activeDay) selMap.delete(k);
        }
        renderModalBody();
      };
    }

    body.querySelectorAll("tr[data-ckey]").forEach((tr) => {
      tr.onclick = () => {
        const k = tr.getAttribute("data-ckey");
        if (selMap.has(k)) {
          selMap.delete(k);
        } else {
          const c = filtered.find((x) => keyOf(activeDay, x.modulo, x.turno, x.valvula, x.variedad_clave) === k);
          if (c) {
            selMap.set(k, {
              semana: sem,
              dia: activeDay,
              modulo: c.modulo,
              turno: c.turno,
              valvula: c.valvula,
              variedad: c.variedad,
            });
          }
        }
        renderModalBody();
      };
    });
  };

  renderModalBody();

  if (saveBtn) {
    saveBtn.onclick = async () => {
      saveBtn.disabled = true;
      saveBtn.textContent = "Guardando...";
      try {
        const items = [...selMap.values()];
        const n = await invoke("save_cosechables_prog", { semana: sem, items });
        closeModal("modal_cosechables_prog", true);
        toast(`Programación de Bayas Cosechables guardada (Sem ${sem}: ${n} válvulas-día).`, "success");
        await renderAuditoriaDetallada();
      } catch (err) {
        toast("Error guardando programación de cosechables: " + err, "error");
      } finally {
        saveBtn.disabled = false;
        saveBtn.textContent = "Guardar programación";
      }
    };
  }
}

/* ==========================================================================
   DISPATCHER PRINCIPAL & EVENTOS
   ========================================================================== */

async function renderActiveTab() {
  try {
    if (STATE.vista === "auditoria_detallada") {
      await renderAuditoriaDetallada();
      return;
    }
    if (STATE.activeTab === "datos") await renderDatosTab();
    else if (STATE.activeTab === "validacion") await renderValidacionTab();
    else if (STATE.activeTab === "programacion") await renderProgramacionTab();
    else if (STATE.activeTab === "mapa") await renderMapaTab();
    else if (STATE.activeTab === "comparar_prod") await renderCompararProdTab();
  } catch (err) {
    console.error(err);
    toast(String(err), "error");
  }
}

function bindEvents() {
  // Pestañas Vista General (Fase 1)
  document.querySelectorAll(".ek-tab-button[data-tab]").forEach((btn) => {
    btn.addEventListener("click", () => {
      document.querySelectorAll("#general_tab_bar .ek-tab-button").forEach((b) => b.classList.remove("is-active"));
      btn.classList.add("is-active");
      STATE.activeTab = btn.getAttribute("data-tab");
      STATE.page = 1;
      renderActiveTab();
    });
  });

  // Segmentos Vista Auditoría Detallada (Fase 2)
  document.querySelectorAll(".ek-tab-button[data-f2seg]").forEach((btn) => {
    btn.addEventListener("click", () => {
      document.querySelectorAll("#fase2_tab_bar .ek-tab-button").forEach((b) => b.classList.remove("is-active"));
      btn.classList.add("is-active");
      STATE.auditSeg = btn.getAttribute("data-f2seg");
      renderActiveTab();
    });
  });

  // Transición Fase 1 <-> Fase 2 (paridad 1:1 con Conteo R)
  document.getElementById("btn_go_fase2").onclick = () => {
    STATE.vista = "auditoria_detallada";
    if (STATE.boot) updateHeaderFromBoot(STATE.boot);
    renderActiveTab();
  };
  document.getElementById("btn_back_general").onclick = () => {
    STATE.vista = "general";
    if (STATE.boot) updateHeaderFromBoot(STATE.boot);
    renderActiveTab();
  };

  // Drawer de carga
  const drawer = document.getElementById("upload_drawer");
  const toggleDrawer = () => drawer.classList.toggle("is-collapsed");
  document.getElementById("btn_toggle_upload").onclick = toggleDrawer;
  document.getElementById("btn_close_upload").onclick = toggleDrawer;

  // Subir Excel
  document.getElementById("input_excel_file").addEventListener("change", (e) => {
    const file = e.target.files[0];
    if (!file) return;
    const reader = new FileReader();
    reader.onload = async () => {
      try {
        const b64 = String(reader.result).split(",")[1];
        const info = await invoke("upload_reporte_excel", {
          nombreArchivo: file.name,
          base64Bytes: b64,
        });
        const boot = await invoke("get_boot_info");
        updateHeaderFromBoot(boot);
        if (info.semanas && info.semanas.length > 0) {
          const maxSem = Math.max(...info.semanas);
          const fSem = document.getElementById("f_semana");
          if (fSem) {
            if (![...fSem.options].some((o) => o.value === String(maxSem))) {
              const opt = document.createElement("option");
              opt.value = String(maxSem);
              opt.textContent = `Semana ${maxSem}`;
              fSem.prepend(opt);
            }
            fSem.value = String(maxSem);
          }
        }
        await refreshFilterOptions(true);
        toast(`Cargado ${info.nombre_archivo}: ${info.filas_totales} filas (${info.filas_nuevas} nuevas)`, "success");
        await renderActiveTab();
      } catch (err) {
        toast("Error al procesar Excel: " + err, "error");
      } finally {
        e.target.value = "";
      }
    };
    reader.readAsDataURL(file);
  });

  document.getElementById("btn_clear_lote").onclick = async () => {
    const boot = await invoke("limpiar_lote_subido");
    updateHeaderFromBoot(boot);
    toast("Lote semanal removido de la sesión.");
    await renderActiveTab();
  };

  // Sincronizar OneDrive / G:
  document.getElementById("btn_sync_onedrive").onclick = async () => {
    const btn = document.getElementById("btn_sync_onedrive");
    btn.disabled = true;
    btn.textContent = "Sincronizando...";
    try {
      const res = await invoke("sincronizar_onedrive_y_red", { forzarDescarga: true });
      updateHeaderFromBoot(res.boot);
      await refreshFilterOptions(false);
      toast(res.mensaje || "Sincronización completada", "success");
      await renderActiveTab();
    } catch (err) {
      toast("Error sincronizando: " + err, "error");
    } finally {
      btn.disabled = false;
      btn.textContent = "Sincronizar";
    }
  };

  // Actualizar Test desde Prod — Modal estilo Emil Kowalski con 3 modos de corte (paridad Conteo R)
  document.getElementById("btn_refresh_test").onclick = async () => {
    try {
      const info = await invoke("get_refresh_test_info");
      const body = document.getElementById("modal_refresh_test_body");
      const btnConfirm = document.getElementById("btn_confirm_refresh_test");
      btnConfirm.disabled = !info.origen_disponible;

      let selectedMode = "completo";
      const renderModalBody = () => {
        body.innerHTML = `
          <div class="ek-kv-card">
            <div class="ek-kv-row">
              <div class="ek-kv-key"><span>Fuente</span><span class="ek-ro-badge">Solo lectura</span></div>
              <div class="ek-kv-val">
                <span class="ek-kv-code">${esc(info.origen_nombre)}</span>
                <span class="ek-kv-hint">${esc(info.origen_detalle)}</span>
              </div>
            </div>
            <div class="ek-kv-row">
              <div class="ek-kv-key"><span>Excel destino</span></div>
              <div class="ek-kv-val"><span class="ek-kv-code">${esc(info.destino_excel)}</span></div>
            </div>
            <div class="ek-kv-row">
              <div class="ek-kv-key"><span>Caché local TEST</span></div>
              <div class="ek-kv-val"><span class="ek-kv-code">${esc(info.destino_cache)}</span></div>
            </div>
          </div>

          ${
            info.origen_disponible
              ? `<div>
                  <div class="ek-section-cap">Rango de datos a copiar</div>
                  <div class="ek-radio-stack">
                    <label class="ek-radio-card ${selectedMode === "completo" ? "is-selected" : ""}">
                      <input type="radio" name="ek_modo_corte" value="completo" ${selectedMode === "completo" ? "checked" : ""} />
                      <div>
                        <div class="ek-radio-title">Completo</div>
                        <div class="ek-radio-desc">Todos los datos cerrados hasta el último día registrado en producción.</div>
                      </div>
                    </label>
                    <label class="ek-radio-card ${selectedMode === "dia_anterior" ? "is-selected" : ""}">
                      <input type="radio" name="ek_modo_corte" value="dia_anterior" ${selectedMode === "dia_anterior" ? "checked" : ""} />
                      <div>
                        <div class="ek-radio-title">${esc(info.etiqueta_dia_anterior)}</div>
                        <div class="ek-radio-desc">Ideal para simular la carga del último día en el entorno TEST.</div>
                      </div>
                    </label>
                    <label class="ek-radio-card ${selectedMode === "fecha_personalizada" ? "is-selected" : ""}">
                      <input type="radio" name="ek_modo_corte" value="fecha_personalizada" ${selectedMode === "fecha_personalizada" ? "checked" : ""} />
                      <div>
                        <div class="ek-radio-title">Hasta una fecha específica</div>
                        <div class="ek-radio-desc">Incluye registros hasta la fecha de corte seleccionada (inclusive).</div>
                      </div>
                    </label>
                  </div>
                  ${
                    selectedMode === "fecha_personalizada"
                      ? `<div class="ek-date-reveal">
                          <label for="ek_fecha_corte_inp">Incluir datos hasta (inclusive)</label>
                          <input id="ek_fecha_corte_inp" type="date" class="ek-date-input" value="${esc(info.fecha_default_corte)}" max="${esc(info.fecha_max_corte)}" />
                        </div>`
                      : ""
                  }
                </div>`
              : ""
          }

          <div class="ek-callout ${info.origen_disponible ? "is-safe" : "is-warn"}">
            <svg width="16" height="16" style="flex-shrink:0;margin-top:1px;" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><path d="M12 22s8-4 8-10V5l-8-3-8 3v7c0 6 8 10 8 10z"/><path d="m9 12 2 2 4-4"/></svg>
            <span>${
              info.origen_disponible
                ? "Se leerá el archivo de producción aplicando el corte elegido y se regenerará el caché TEST. El archivo original de producción nunca se modifica."
                : "No se encuentra el archivo de producción configurado. Verifica tu ruta o URL en el icono de Configuración."
            }</span>
          </div>
        `;

        body.querySelectorAll('input[name="ek_modo_corte"]').forEach((r) => {
          r.onchange = () => {
            selectedMode = r.value;
            renderModalBody();
          };
        });
      };

      renderModalBody();
      openModal("modal_refresh_test");

      btnConfirm.onclick = async () => {
        const fechaSel =
          selectedMode === "fecha_personalizada"
            ? document.getElementById("ek_fecha_corte_inp")?.value || info.fecha_default_corte
            : null;
        btnConfirm.disabled = true;
        btnConfirm.textContent = "Actualizando TEST...";
        try {
          const boot = await invoke("actualizar_test_desde_prod", {
            modoCorte: selectedMode,
            fechaCorte: fechaSel,
          });
          closeModal("modal_refresh_test");
          updateHeaderFromBoot(boot);
          await refreshFilterOptions(false);
          const corteTxt =
            selectedMode === "fecha_personalizada" && fechaSel
              ? `hasta ${fechaSel}`
              : selectedMode === "dia_anterior"
              ? "hasta día anterior"
              : "completo";
          toast(
            `TEST actualizado (${corteTxt}): ${boot.total_bd.toLocaleString()} filas · Sem ${boot.semana_actual}`,
            "success"
          );
          await renderActiveTab();
        } catch (err) {
          toast(String(err), "error");
        } finally {
          btnConfirm.disabled = false;
          btnConfirm.textContent = "Actualizar entorno TEST";
        }
      };
    } catch (err) {
      toast(String(err), "error");
    }
  };

  // Consolidar lote (con validación previa obligatoria de bloqueantes Fase 1 en PRODUCCIÓN — paridad Conteo R)
  document.getElementById("btn_open_consolidar").onclick = async () => {
    const l = STATE.boot?.lote_activo;
    if (!l) return;
    const esProd = Boolean(STATE.boot?.es_prod);
    const excelNombre = esProd ? "Conteo_de_Fruta_2026.xlsx" : "Conteo_de_Fruta_test.xlsx";
    const cacheNombre = esProd ? "conteo_bd_produccion.json.gz" : "conteo_bd_test.json.gz";

    // Verificar errores bloqueantes de Fase 1 en la semana del lote cargado
    const semLote = l.semanas && l.semanas.length ? Math.max(...l.semanas) : getFilters().semana;
    let f1Check = null;
    try {
      f1Check = await invoke("get_validacion_f1", {
        filters: { ...getFilters(), semana: semLote, dia: null, modulo: null, turno: null, valvula: null, variedad: null, trabajador: null, labor: null },
      });
    } catch (_) {}

    const nFalt = f1Check ? f1Check.faltante.length : 0;
    const nSobr = f1Check ? f1Check.sobrante.length : 0;
    const isSinP = (t) =>
      t === "Válvula sin Programación" || t === "Sin Muestra Programada" || t === "Sin Líder de Turno";
    const nSinProg = f1Check ? f1Check.valv_futuro.filter((r) => isSinP(r.tipo_incidencia || "")).length : 0;
    const nUbic = f1Check ? f1Check.valv_futuro.length - nSinProg : 0;
    // Regla ACP: errores del Líder (Sin Prog./Muestra y Eval. No Asignado) y Fuera de Fecha NO bloquean
    const nBloq = nFalt + nSobr + nUbic;

    document.getElementById("consolidar_summary_txt").textContent =
      `Entorno ${STATE.boot.entorno} · ${l.filas_totales.toLocaleString()} registros (${l.filas_nuevas.toLocaleString()} nuevos · ${l.filas_duplicadas.toLocaleString()} ya existentes).`;

    const destCard = document.getElementById("consolidar_dest_card");
    const btnConfirm = document.getElementById("btn_confirm_consolidar");

    if (destCard) {
      const alertHtml =
        nBloq > 0
          ? `<div style="margin-bottom:10px;padding:10px 12px;border-radius:10px;border:1px solid #fde68a;background:#fffbeb;color:#92400e;font-size:12px;">
              <div style="font-weight:700;margin-bottom:4px;">
                ⚠️ Aviso: hay ${nBloq} incidencia(s) en Fase 1 (no bloquea consolidación ni Fase 2)
              </div>
              <div>Faltantes: <b>${nFalt}</b> · Sobrantes: <b>${nSobr}</b> · Ubic./Var./Futuro: <b>${nUbic}</b></div>
            </div>`
          : "";
      destCard.innerHTML = `
        ${alertHtml}
        <div class="ek-kv-row">
          <div class="ek-kv-key"><span>Caché local</span><span class="ek-ro-badge">Siempre</span></div>
          <div class="ek-kv-val"><span class="ek-kv-code">${esc(cacheNombre)}</span></div>
        </div>
        <div class="ek-kv-row">
          <div class="ek-kv-key"><span>Excel maestro</span></div>
          <div class="ek-kv-val"><span class="ek-kv-code">${esc(excelNombre)} · hoja BD</span></div>
        </div>`;
    }
    if (btnConfirm) {
      btnConfirm.disabled = false;
      btnConfirm.title = "";
    }
    const lblTitle = document.getElementById("cons_excel_lbl_title");
    if (lblTitle) {
      lblTitle.textContent = `Guardar también en ${excelNombre} (hoja BD)`;
    }
    openModal("modal_consolidar");
  };

  document.getElementById("btn_confirm_consolidar").onclick = async () => {
    const btn = document.getElementById("btn_confirm_consolidar");
    const loader = document.getElementById("consolidar_loader");
    const loaderSub = document.getElementById("consolidar_loader_sub");
    const volcar = document.getElementById("cons_volcar_excel").checked;
    btn.disabled = true;
    btn.textContent = "Consolidando...";
    if (loader) loader.style.display = "flex";
    if (loaderSub) {
      loaderSub.textContent = volcar
        ? "Actualizando caché local y escribiendo en el Excel maestro (hoja BD). No cierres la aplicación."
        : "Guardando registros en el caché local de tu PC...";
    }
    try {
      const res = await invoke("consolidar_lote_activo", {
        reemplazarDuplicados: document.getElementById("cons_modo_dup").value === "reemplazar",
        volcarExcelG: volcar,
      });
      closeModal("modal_consolidar", true);
      const boot = await invoke("get_boot_info");
      STATE.vista = "auditoria_detallada";
      updateHeaderFromBoot(boot);
      toast(res.mensaje + " · Pasando a Auditoría Detallada (Fase 2)", "success");
      await renderActiveTab();
    } catch (err) {
      toast("Error consolidando: " + err, "error");
    } finally {
      if (loader) loader.style.display = "none";
      btn.disabled = false;
      btn.textContent = "Confirmar consolidación";
    }
  };

  // Guardar / Eliminar en modal edición (soporta múltiples filas editadas en el mismo modal)
  document.getElementById("btn_modal_save").onclick = async () => {
    if (!STATE.editingRow) return;
    if (typeof STATE.captureCurrentModalDraft === "function") {
      STATE.captureCurrentModalDraft();
    }
    const { row_id, categoria_error, esFlores } = STATE.editingRow;
    const valNum = (id) => {
      const el = document.getElementById("ed_" + id);
      return el ? parseFloat(el.value) : null;
    };
    const patches =
      STATE.modalDrafts && STATE.modalDrafts.size > 0
        ? [...STATE.modalDrafts.values()]
        : [
            {
              row_id,
              fecha: document.getElementById("ed_fecha")?.value || null,
              modulo: document.getElementById("ed_modulo")?.value || null,
              turno: valNum("turno") != null ? Math.round(valNum("turno")) : null,
              valvula: valNum("valvula") != null ? Math.round(valNum("valvula")) : null,
              variedad: document.getElementById("ed_variedad")?.value || null,
              dni: document.getElementById("ed_dni")?.value || null,
              punto: valNum("punto") != null ? Math.round(valNum("punto")) : null,
              muestra: valNum("muestra"),
              botones_florales: esFlores ? valNum("botones") : null,
              flores: esFlores ? valNum("flores") : null,
              yemas_hinchadas: esFlores ? valNum("yemas") : null,
              bayas_pequenas: !esFlores ? valNum("bpeq") : null,
              bayas_grandes_verdes: !esFlores ? valNum("bgra") : null,
              fase_1: !esFlores ? valNum("f1") : null,
              fase_2: !esFlores ? valNum("f2") : null,
              bayas_cremas: !esFlores ? valNum("crem") : null,
              bayas_maduras: !esFlores ? valNum("mad") : null,
              bayas_cosechables: !esFlores ? valNum("bcos") : null,
              plantas_productivas: !esFlores ? valNum("pprod") : null,
              plantas_no_productivas: !esFlores ? valNum("pnoprod") : null,
              observacion: document.getElementById("ed_obs")?.value ?? null,
              categoria_error,
            },
          ];
    const saveBtn = document.getElementById("btn_modal_save");
    if (saveBtn) {
      saveBtn.disabled = true;
      saveBtn.textContent = patches.length > 1 ? `Guardando (${patches.length})...` : "Guardando...";
    }
    try {
      for (const patch of patches) {
        await invoke("editar_fila", { patch });
      }
      if (STATE.modalDrafts) STATE.modalDrafts.clear();
      closeModal("modal_tendencia", true);
      toast(
        patches.length > 1
          ? `${patches.length} registros actualizados y auditados.`
          : "Registro actualizado y auditado.",
        "success"
      );
      await renderActiveTab();
    } catch (err) {
      toast("Error guardando: " + err, "error");
    } finally {
      if (saveBtn) {
        saveBtn.disabled = false;
        saveBtn.textContent = "Guardar cambios";
      }
    }
  };

  document.getElementById("btn_modal_delete").onclick = async () => {
    if (!STATE.editingRow) return;
    if (!confirm("¿Eliminar permanentemente este registro de la BD local?")) return;
    try {
      await invoke("eliminar_filas", { rowIds: [STATE.editingRow.row_id] });
      closeModal("modal_tendencia", true);
      toast("Registro eliminado y registrado en auditoría.", "success");
      await renderActiveTab();
    } catch (err) {
      toast("Error eliminando: " + err, "error");
    }
  };

  const btnValOk = document.getElementById("btn_modal_validar_ok");
  if (btnValOk) {
    btnValOk.onclick = async () => {
      if (!STATE.editingRow) return;
      const tipo = STATE.editingRow.categoria_error || "Digitación";
      const ids =
        tipo === "Bayas Cosechables No Programadas"
          ? [STATE.editingRow.row_id]
          : STATE.editingRow.all_row_ids?.length
          ? STATE.editingRow.all_row_ids
          : [STATE.editingRow.row_id];
      try {
        const n = await invoke("validar_como_correcto", { rowIds: ids, tipoValidacion: tipo });
        closeModal("modal_tendencia", true);
        toast(`${n} punto(s) marcados como Validado correcto (${tipo}).`, "success");
        await renderActiveTab();
      } catch (err) {
        toast("Error validando como correcto: " + err, "error");
      }
    };
  }

  // Detectar ediciones sin guardar en el modal de edición (Fase 1 y Fase 2)
  const modalEdHost = document.getElementById("modal_tend_editor");
  if (modalEdHost) {
    modalEdHost.addEventListener("input", (ev) => {
      if (ev.target && ev.target.id && ev.target.id.startsWith("ed_")) {
        STATE.modalDirty = true;
      }
    });
  }

  // Cerrar el modal superior con tecla ESC (con alerta si hay cambios sin guardar)
  document.addEventListener("keydown", (ev) => {
    if (ev.key !== "Escape") return;
    const openModals = [...document.querySelectorAll(".rust-modal-backdrop.is-open")];
    if (openModals.length > 0) {
      ev.preventDefault();
      // Priorizar el modal con mayor z-index o último en el DOM
      openModals.sort((a, b) => {
        const za = parseInt(getComputedStyle(a).zIndex || "0", 10) || 0;
        const zb = parseInt(getComputedStyle(b).zIndex || "0", 10) || 0;
        return za - zb;
      });
      const topModal = openModals[openModals.length - 1];
      if (topModal && topModal.id) {
        window.closeModal(topModal.id, false);
      }
      return;
    }
    const popEl = document.getElementById("popover_filters");
    if (popEl && popEl.classList.contains("is-open")) {
      popEl.classList.remove("is-open");
    }
  });

  const btnVolcarF2 = document.getElementById("btn_volcar_excel_f2");
  if (btnVolcarF2) {
    btnVolcarF2.onclick = async () => {
      if (!confirm("¿Guardar todos los cambios y validaciones de la semana completa en el Excel maestro BD (Local / SharePoint)?")) return;
      btnVolcarF2.disabled = true;
      btnVolcarF2.textContent = "Guardando...";
      try {
        const msg = await invoke("volcar_cambios_excel", { filters: getFilters() });
        toast(msg, "success");
      } catch (err) {
        toast("Error guardando en Excel: " + err, "error");
      } finally {
        btnVolcarF2.disabled = false;
        btnVolcarF2.textContent = "Guardar en Excel";
      }
    };
  }

  // Inicializar comboboxes buscables para filtros globales
  initSearchableSelects();

  // Filtros en cascada
  ["f_semana", "f_modulo", "f_turno"].forEach((id) => {
    document.getElementById(id).addEventListener("change", async () => {
      STATE.page = 1;
      await refreshFilterOptions(true);
      await renderActiveTab();
    });
  });
  ["f_dia", "f_trabajador", "f_valvula", "f_variedad", "f_labor", "f_umbral_mala", "f_solo_lote"].forEach((id) => {
    const el = document.getElementById(id);
    if (el) {
      el.addEventListener("change", () => {
        STATE.page = 1;
        renderActiveTab();
      });
    }
  });

  // Popover filtros avanzados
  const pop = document.getElementById("popover_filters");
  document.getElementById("btn_more_filters").onclick = () => pop.classList.toggle("is-open");
  document.getElementById("btn_close_popover").onclick = () => pop.classList.remove("is-open");

  document.getElementById("btn_limpiar_filtros").onclick = async () => {
    ["f_dia", "f_modulo", "f_trabajador", "f_turno", "f_valvula", "f_variedad", "f_labor"].forEach((id) => {
      const el = document.getElementById(id);
      if (el) el.value = "";
    });
    document.getElementById("f_solo_lote").checked = false;
    document.getElementById("f_umbral_mala").value = "30";
    STATE.search = "";
    STATE.page = 1;
    await refreshFilterOptions(true);
    await renderActiveTab();
  };

  // Exportar Excel / CSV (dataset completo en Datos/Programación; tabla activa en otras vistas)
  const doExport = async (fmt) => {
    try {
      let outPath;
      if (STATE.activeTab === "datos" || STATE.activeTab === "programacion") {
        outPath = await invoke("exportar_vista_completa", {
          vista: STATE.activeTab,
          formato: fmt,
          filters: getFilters(),
          search: STATE.search || null,
        });
      } else {
        const cleanRows = STATE.lastExport.rows.map((r) =>
          r.map((c) => (c && typeof c === "object" && c.__html ? c.__html.replace(/<[^>]+>/g, "") : c))
        );
        outPath = await invoke("exportar_tabla", {
          formato: fmt,
          nombreBase: STATE.lastExport.name,
          headers: STATE.lastExport.headers,
          rows: cleanRows,
        });
      }
      toast(`Exportado en: ${outPath}`, "success");
    } catch (err) {
      toast("Error exportando: " + err, "error");
    }
  };
  document.getElementById("btn_export_xlsx").onclick = () => doExport("xlsx");
  document.getElementById("btn_export_csv").onclick = () => doExport("csv");
  const btnPng = document.getElementById("btn_export_png");
  if (btnPng) {
    btnPng.onclick = async () => {
      if (!window.html2canvas) {
        toast("html2canvas no está disponible.", "error");
        return;
      }
      const target = document.querySelector(".content-panel");
      if (!target) return;
      btnPng.disabled = true;
      try {
        const canvas = await window.html2canvas(target, { scale: 2, useCORS: true, backgroundColor: "#ffffff" });
        const link = document.createElement("a");
        link.download = `ACP_Conteo_${STATE.activeTab}_${new Date().toISOString().slice(0, 10)}.png`;
        link.href = canvas.toDataURL("image/png");
        link.click();
        toast("Imagen PNG descargada.", "success");
      } catch (err) {
        toast("Error exportando PNG: " + err, "error");
      } finally {
        btnPng.disabled = false;
      }
    };
  }
}

/* ==========================================================================
   ARRANQUE CON SPLASH SCREEN CORPORATIVO
   ========================================================================== */

async function bootstrap() {
  const bar = document.getElementById("splash_bar_fill");
  const stTxt = document.getElementById("splash_status_txt");
  const envBadge = document.getElementById("splash_env_badge");

  try {
    bar.style.width = "25%";
    stTxt.textContent = "Verificando sesión corporativa Microsoft...";
    if (typeof ensureMicrosoftAuth === "function") {
      await ensureMicrosoftAuth();
    }

    bar.style.width = "45%";
    let boot = await invoke("get_boot_info");
    envBadge.textContent = `ENTORNO ${boot.entorno}`;
    envBadge.className = "acp-splash-env" + (boot.es_prod ? " is-prod" : "");
    stTxt.textContent = `${boot.total_bd.toLocaleString()} registros BD · ${boot.total_prog.toLocaleString()} asignaciones cargadas`;
    updateHeaderFromBoot(boot);

    if (typeof bindAuthAndSettingsButtons === "function") {
      bindAuthAndSettingsButtons(async (newBoot) => {
        updateHeaderFromBoot(newBoot);
        await refreshFilterOptions(false);
        await renderActiveTab();
        toast(`Configuración aplicada (${newBoot.entorno})`, "success");
      });
    }

    bar.style.width = "75%";
    await refreshFilterOptions(false);
    bindEvents();

    bar.style.width = "95%";
    await renderActiveTab();

    bar.style.width = "100%";
    setTimeout(() => {
      document.getElementById("acp_splash").classList.add("is-hidden");
      if (!boot.is_configured && typeof openSettingsModal === "function") {
        openSettingsModal(true, null, async (newBoot) => {
          updateHeaderFromBoot(newBoot);
          await refreshFilterOptions(false);
          await renderActiveTab();
          toast(`Configuración inicial completada (${newBoot.entorno})`, "success");
        });
      }
      // Verificar silenciosamente si hay una nueva versión en GitHub Releases (Calcina-Dev/ACP)
      checkAppUpdateSilent(false);
      // Revisión periódica en segundo plano (cada 30 min) y al volver a enfocar la ventana (mín. 10 min entre chequeos)
      if (!window.__acpUpdateTimerStarted) {
        window.__acpUpdateTimerStarted = true;
        setInterval(() => checkAppUpdateSilent(false), 30 * 60 * 1000);
        window.addEventListener("focus", () => {
          const now = Date.now();
          if (now - (window.__acpLastUpdateCheckMs || 0) >= 10 * 60 * 1000) {
            checkAppUpdateSilent(false);
          }
        });
      }
    }, 280);
  } catch (err) {
    stTxt.textContent = "Error al inicializar: " + String(err);
    stTxt.style.color = "#b91c1c";
    console.error(err);
  }
}

function openAppUpdateModal(info) {
  document.getElementById("upd_modal_title").textContent = `Nueva versión v${info.latest_version} disponible`;
  document.getElementById("upd_modal_sub").textContent = `Versión instalada: v${info.current_version} → Nueva: v${info.latest_version}`;
  document.getElementById("upd_modal_notes").textContent =
    (info.release_notes || "").trim() || "Mejoras y correcciones de estabilidad en ACP Conteo Rust.";
  const btnGo = document.getElementById("btn_confirm_app_update");
  const loader = document.getElementById("upd_modal_loader");
  if (loader) loader.style.display = "none";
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
      toast("Error actualizando: " + err, "error");
    }
  };
  openModal("modal_app_update");
}

async function checkAppUpdateSilent(manual = false) {
  window.__acpLastUpdateCheckMs = Date.now();
  try {
    const info = await invoke("check_github_update", { repo: null });
    if (!info || !info.has_update || !info.download_url) {
      return { ok: true, hasUpdate: false, currentVersion: info?.current_version || STATE.boot?.version || "" };
    }
    const btn = document.getElementById("btn_app_update");
    if (btn) {
      btn.style.display = "";
      btn.textContent = `Actualizar a v${info.latest_version}`;
      btn.onclick = () => openAppUpdateModal(info);
    }
    if (manual) {
      openAppUpdateModal(info);
    } else if (window.__acpNotifiedVersion !== info.latest_version) {
      window.__acpNotifiedVersion = info.latest_version;
      toast(`Nueva versión v${info.latest_version} disponible — haz clic en "Actualizar" arriba.`, "success");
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

document.addEventListener("DOMContentLoaded", bootstrap);
