/* ==========================================================================
   ACP CONTEO RUST — LOGIN MICROSOFT + ASISTENTE PASO A PASO & SETTINGS
   ========================================================================== */

const CFG_STATE = {
  config: null,
  activeTab: "test", // "test" | "prod" | "auth" (modo Settings normal)
  isFirstRun: false,
  wizStep: 1, // 1..4 en modo asistente paso a paso
  conteoFolder: "",
  conteoScan: null,
  lastValidation: null,
  lastValidationProd: null,
  onSavedCallback: null,
};

function cfgInvoke(cmd, args = {}) {
  return window.__TAURI__.core.invoke(cmd, args);
}

function cfgEsc(s) {
  if (s === null || s === undefined) return "";
  return String(s)
    .replace(/&/g, "&amp;")
    .replace(/</g, "&lt;")
    .replace(/>/g, "&gt;")
    .replace(/"/g, "&quot;");
}

function parentFolderOf(p) {
  if (!p) return "";
  const clean = String(p).trim().replace(/[\\/]+$/, "");
  const idx = Math.max(clean.lastIndexOf("\\"), clean.lastIndexOf("/"));
  return idx > 0 ? clean.slice(0, idx) : clean;
}

/* ---------- MICROSOFT AUTH ---------- */

async function ensureMicrosoftAuth() {
  const gate = document.getElementById("ms_auth_gate");
  const statusEl = document.getElementById("ms_auth_status_msg");
  const pill = document.getElementById("ms_user_pill");
  const pillLbl = document.getElementById("ms_user_label");

  const auth = await cfgInvoke("get_auth_status");
  if (!auth.auth_enabled || auth.authenticated) {
    gate.style.display = "none";
    if (auth.auth_enabled && auth.user_email) {
      pill.style.display = "inline-flex";
      pillLbl.textContent = auth.user_name || auth.user_email;
      pill.title = auth.user_email;
    } else {
      pill.style.display = "none";
    }
    return auth;
  }

  document.getElementById("acp_splash")?.classList.add("is-hidden");
  gate.style.display = "flex";
  statusEl.textContent = "";

  return new Promise((resolve) => {
    const btnLogin = document.getElementById("btn_ms_login");
    const btnAuthCfg = document.getElementById("btn_auth_open_settings");

    btnAuthCfg.onclick = () => {
      openSettingsModal(false, "auth", () => window.location.reload());
    };

    btnLogin.onclick = async () => {
      btnLogin.disabled = true;
      statusEl.style.color = "#1d4ed8";
      statusEl.textContent = "Abriendo navegador... Completa el inicio de sesión de Microsoft.";
      try {
        const res = await cfgInvoke("ms_login_interactive_cmd");
        if (res.authenticated) {
          gate.style.display = "none";
          pill.style.display = "inline-flex";
          pillLbl.textContent = res.user_name || res.user_email;
          pill.title = res.user_email;
          resolve(res);
        } else {
          statusEl.style.color = "#b91c1c";
          statusEl.textContent = "No se pudo validar la sesión de Microsoft.";
          btnLogin.disabled = false;
        }
      } catch (err) {
        statusEl.style.color = "#b91c1c";
        statusEl.textContent = String(err);
        btnLogin.disabled = false;
      }
    };
  });
}

function bindAuthAndSettingsButtons(onConfigSaved) {
  CFG_STATE.onSavedCallback = onConfigSaved;

  const btnOpen = document.getElementById("btn_open_settings");
  if (btnOpen) {
    btnOpen.onclick = () => openSettingsModal(false, null, onConfigSaved);
  }

  const btnLogout = document.getElementById("btn_ms_logout");
  if (btnLogout) {
    btnLogout.onclick = async () => {
      if (!confirm("¿Cerrar tu sesión corporativa de Microsoft?")) return;
      await cfgInvoke("ms_logout");
      window.location.reload();
    };
  }
}

/* ---------- OPEN MODAL (WIZARD PASO A PASO O SETTINGS NORMAL) ---------- */

async function openSettingsModal(isFirstRun = false, initialTab = null, onSaved = null) {
  CFG_STATE.isFirstRun = isFirstRun;
  CFG_STATE.wizStep = 1;
  CFG_STATE.lastValidation = null;
  CFG_STATE.lastValidationProd = null;
  if (onSaved) CFG_STATE.onSavedCallback = onSaved;

  const cfg = await cfgInvoke("get_app_config");
  CFG_STATE.config = cfg;
  CFG_STATE.conteoFolder =
    parentFolderOf(cfg.test.excel_bd.local_path) ||
    parentFolderOf(cfg.prod.excel_bd.local_path) ||
    "";
  CFG_STATE.activeTab = initialTab || (cfg.entorno_default === "produccion" ? "prod" : "test");

  renderModalChromeAndBody();
  document.getElementById("modal_settings").classList.add("is-open");
}

function closeSettingsModal() {
  if (CFG_STATE.isFirstRun) return;
  document.getElementById("modal_settings").classList.remove("is-open");
}

function renderModalChromeAndBody() {
  const titleEl = document.getElementById("settings_modal_title");
  const subEl = document.getElementById("settings_modal_sub");
  const btnClose = document.getElementById("btn_close_settings");
  const btnValidate = document.getElementById("btn_settings_validate");
  const btnCancel = document.getElementById("btn_settings_cancel");
  const btnSave = document.getElementById("btn_settings_save");

  if (CFG_STATE.isFirstRun) {
    titleEl.textContent = `Configuración Inicial — Paso ${CFG_STATE.wizStep} de 4`;
    subEl.textContent =
      "Sigue estos 4 pasos para ubicar tus carpetas y verificar que todos los archivos necesarios estén disponibles.";
    btnClose.style.display = "none";

    // Botón izquierdo: Anterior (en pasos 2-4)
    if (CFG_STATE.wizStep > 1) {
      btnValidate.style.display = "inline-block";
      btnValidate.textContent = "← Anterior";
      btnValidate.onclick = () => {
        captureWizardStep();
        CFG_STATE.wizStep -= 1;
        renderModalChromeAndBody();
      };
    } else {
      btnValidate.style.display = "none";
    }

    // Botón secundario derecho: Re-verificar en paso 4, oculto en pasos 1-3
    if (CFG_STATE.wizStep === 4) {
      btnCancel.style.display = "inline-block";
      btnCancel.textContent = "Re-verificar";
      btnCancel.onclick = () => runWizardVerification();
      btnSave.textContent = "Guardar y Entrar";
      btnSave.onclick = () => saveSettingsFromModal();
    } else {
      btnCancel.style.display = "none";
      btnSave.textContent = "Siguiente →";
      btnSave.onclick = async () => {
        captureWizardStep();
        CFG_STATE.wizStep += 1;
        renderModalChromeAndBody();
        if (CFG_STATE.wizStep === 4) {
          await runWizardVerification();
        }
      };
    }

    renderWizardBody();
  } else {
    titleEl.textContent = "Configuración de Fuentes y Conexión";
    subEl.textContent =
      "Modifica las rutas locales/sincronizadas o pega URLs de Google Drive, OneDrive o SharePoint. El ID público se extrae automáticamente.";
    btnClose.style.display = "inline-block";
    btnCancel.style.display = "inline-block";
    btnValidate.style.display = "inline-block";
    btnValidate.textContent = "Validar Conexiones";
    btnCancel.textContent = "Cancelar";
    btnSave.textContent = "Guardar y Aplicar";

    btnClose.onclick = () => closeSettingsModal();
    btnCancel.onclick = () => closeSettingsModal();
    btnValidate.onclick = () => runSettingsValidation();
    btnSave.onclick = () => saveSettingsFromModal();

    renderSettingsBody();
  }
}

/* ---------- ASISTENTE PASO A PASO (4 PASOS) ---------- */

function captureWizardStep() {
  const cfg = CFG_STATE.config;
  if (!cfg) return;

  if (CFG_STATE.wizStep === 1) {
    const envSel = document.getElementById("wiz_entorno");
    const dirInp = document.getElementById("wiz_local_data_dir");
    if (envSel) cfg.entorno_default = envSel.value;
    if (dirInp) cfg.local_data_dir = dirInp.value.trim();
  } else if (CFG_STATE.wizStep === 2) {
    const cf = document.getElementById("wiz_conteo_folder");
    if (cf) CFG_STATE.conteoFolder = cf.value.trim();
    const lpTest = document.getElementById("wiz_xl_test_local");
    const lpProd = document.getElementById("wiz_xl_prod_local");
    const ruTest = document.getElementById("wiz_xl_test_url");
    const ruProd = document.getElementById("wiz_xl_prod_url");
    if (lpTest) cfg.test.excel_bd.local_path = lpTest.value.trim();
    if (lpProd) cfg.prod.excel_bd.local_path = lpProd.value.trim();
    if (ruTest) cfg.test.excel_bd.remote_url = ruTest.value.trim();
    if (ruProd) cfg.prod.excel_bd.remote_url = ruProd.value.trim();
  } else if (CFG_STATE.wizStep === 3) {
    const phLocal = document.getElementById("wiz_prog_hist_local");
    const phUrl = document.getElementById("wiz_prog_hist_url");
    const psLocal = document.getElementById("wiz_prog_sem_local");
    const psUrl = document.getElementById("wiz_prog_sem_url");
    if (phLocal) {
      cfg.test.carpeta_programaciones.local_path = phLocal.value.trim();
      cfg.prod.carpeta_programaciones.local_path = phLocal.value.trim();
    }
    if (phUrl) {
      cfg.test.carpeta_programaciones.remote_url = phUrl.value.trim();
      cfg.prod.carpeta_programaciones.remote_url = phUrl.value.trim();
    }
    if (psLocal) {
      cfg.test.prog_semana_actual.local_path = psLocal.value.trim();
      cfg.prod.prog_semana_actual.local_path = psLocal.value.trim();
    }
    if (psUrl) {
      cfg.test.prog_semana_actual.remote_url = psUrl.value.trim();
      cfg.prod.prog_semana_actual.remote_url = psUrl.value.trim();
    }
  }
}

function renderWizardBody() {
  const cfg = CFG_STATE.config;
  const s = CFG_STATE.wizStep;
  const body = document.getElementById("settings_modal_body");

  const stepsMeta = [
    [1, "Guardar en PC"],
    [2, "Carpeta Conteo"],
    [3, "Datos Maestros"],
    [4, "Verificación"],
  ];

  const stepperHtml = `
    <div class="wiz-stepper">
      ${stepsMeta
        .map(([num, lbl]) => {
          const cls = num === s ? "is-active" : num < s ? "is-done" : "";
          const badge = num < s ? "✓" : num;
          return `<div class="wiz-step ${cls}" data-goto-step="${num}">
            <span class="wiz-step-num">${badge}</span>
            <span>${lbl}</span>
          </div>`;
        })
        .join("")}
    </div>
  `;

  let stepHtml = "";
  if (s === 1) {
    stepHtml = `
      <div class="wiz-help-box">
        <b>Paso 1 · ¿Dónde guardar los datos locales en tu PC?</b><br/>
        Selecciona la carpeta local donde la aplicación guardará su caché rápido (<code>.json.gz</code>) y el entorno de inicio por defecto.
      </div>
      <div class="cfg-source-card">
        <div class="rust-field" style="margin-bottom:12px;">
          <label>Carpeta local de trabajo en esta PC</label>
          <div class="cfg-input-row">
            <input type="text" id="wiz_local_data_dir" value="${cfgEsc(cfg.local_data_dir)}" placeholder="Ej: D:\\ACP\\Conteo Rust\\data" />
            <button type="button" class="rust-btn-sm" id="btn_wiz_pick_local_dir">Examinar carpeta...</button>
          </div>
          <div class="cfg-parse-hint">Aquí se almacenan <code>conteo_bd_*.json.gz</code>, <code>programaciones_consolidadas.json.gz</code> y respaldos locales.</div>
        </div>
        <div class="rust-field" style="max-width:260px;">
          <label>Entorno de inicio por defecto</label>
          <select id="wiz_entorno">
            <option value="test" ${cfg.entorno_default !== "produccion" ? "selected" : ""}>TEST (Pruebas)</option>
            <option value="produccion" ${cfg.entorno_default === "produccion" ? "selected" : ""}>PRODUCCIÓN</option>
          </select>
        </div>
      </div>
    `;
  } else if (s === 2) {
    const scanTxt = CFG_STATE.conteoScan
      ? CFG_STATE.conteoScan.folder_exists
        ? `Carpeta escaneada (${CFG_STATE.conteoScan.xlsx_count} .xlsx): ${CFG_STATE.conteoScan.excel_prod ? "✓ PROD detectado" : "⚠ Sin Excel PROD"} · ${CFG_STATE.conteoScan.excel_test ? "✓ TEST detectado" : "⚠ Sin Excel TEST"}`
        : "La carpeta indicada no existe en esta PC (puedes usar URLs en la nube abajo)."
      : "Al elegir la carpeta de Conteo de Fruta, detectaremos automáticamente los archivos Excel de PROD y TEST.";

    stepHtml = `
      <div class="wiz-help-box">
        <b>Paso 2 · Carpeta de Conteo de Fruta (Excel Maestro BD)</b><br/>
        Elige la carpeta sincronizada en Windows (Google Drive <code>G:</code> o OneDrive/SharePoint). Si estás en una PC sin cliente instalado, pega la URL en la nube abajo.
      </div>
      <div class="cfg-source-card">
        <div class="cfg-source-title">Selección rápida por carpeta</div>
        <div class="cfg-input-row">
          <input type="text" id="wiz_conteo_folder" value="${cfgEsc(CFG_STATE.conteoFolder)}" placeholder="Ej: G:\\...\\Conteo de Fruta o C:\\Users\\...\\OneDrive\\Conteo de Fruta" />
          <button type="button" class="rust-btn-sm rust-btn-primary" id="btn_wiz_pick_conteo_folder">Seleccionar carpeta...</button>
        </div>
        <div id="wiz_conteo_scan_hint" class="cfg-parse-hint is-ok" style="margin-top:6px;">${cfgEsc(scanTxt)}</div>
      </div>

      <div class="cfg-source-card">
        <div class="cfg-source-title">Archivos Excel detectados / URLs de respaldo en la nube</div>
        <div class="rust-edit-grid" style="grid-template-columns:1fr 1fr; margin-top:4px;">
          <div class="rust-field">
            <label>Excel BD — TEST (local)</label>
            <input type="text" id="wiz_xl_test_local" value="${cfgEsc(cfg.test.excel_bd.local_path)}" />
          </div>
          <div class="rust-field">
            <label>Excel BD — TEST (URL nube Drive / SharePoint)</label>
            <input type="text" id="wiz_xl_test_url" value="${cfgEsc(cfg.test.excel_bd.remote_url)}" placeholder="Pega URL para extraer ID..." />
          </div>
          <div class="rust-field">
            <label>Excel BD — PRODUCCIÓN (local)</label>
            <input type="text" id="wiz_xl_prod_local" value="${cfgEsc(cfg.prod.excel_bd.local_path)}" />
          </div>
          <div class="rust-field">
            <label>Excel BD — PRODUCCIÓN (URL nube Drive / SharePoint)</label>
            <input type="text" id="wiz_xl_prod_url" value="${cfgEsc(cfg.prod.excel_bd.remote_url)}" placeholder="Pega URL para extraer ID..." />
          </div>
        </div>
      </div>
    `;
  } else if (s === 3) {
    stepHtml = `
      <div class="wiz-help-box">
        <b>Paso 3 · Carpeta de Datos Maestros y Programaciones</b><br/>
        Selecciona la carpeta donde se guardan las <b>Programaciones Históricas</b> (<code>PROGRAMACIONES SEM XX.xlsx</code>) y la fuente de la <b>Programación Semana Actual</b> (archivo local o enlace OneDrive/SharePoint).
      </div>
      <div class="cfg-source-card">
        <div class="cfg-source-title">Carpeta de Programaciones Históricas</div>
        <div class="rust-field" style="margin-bottom:8px;">
          <label>Carpeta local / sincronizada</label>
          <div class="cfg-input-row">
            <input type="text" id="wiz_prog_hist_local" value="${cfgEsc(cfg.test.carpeta_programaciones.local_path)}" placeholder="Ej: G:\\...\\Programaciones" />
            <button type="button" class="rust-btn-sm" id="btn_wiz_pick_prog_hist">Examinar carpeta...</button>
          </div>
        </div>
        <div class="rust-field">
          <label>URL de carpeta en la nube (opcional — Google Drive / SharePoint)</label>
          <input type="text" id="wiz_prog_hist_url" value="${cfgEsc(cfg.test.carpeta_programaciones.remote_url)}" placeholder="Pega URL de carpeta si no tienes Drive/OneDrive en esta PC..." />
        </div>
      </div>

      <div class="cfg-source-card">
        <div class="cfg-source-title">Programación Semana Actual (.xlsx)</div>
        <div class="rust-field" style="margin-bottom:8px;">
          <label>Archivo local / sincronizado (opcional si usas enlace OneDrive/SharePoint)</label>
          <div class="cfg-input-row">
            <input type="text" id="wiz_prog_sem_local" value="${cfgEsc(cfg.test.prog_semana_actual.local_path)}" placeholder="Opcional: selecciona archivo .xlsx local" />
            <button type="button" class="rust-btn-sm" id="btn_wiz_pick_prog_sem">Examinar archivo...</button>
          </div>
        </div>
        <div class="rust-field">
          <label>URL en la nube (OneDrive / SharePoint / Google Drive)</label>
          <input type="text" id="wiz_prog_sem_url" value="${cfgEsc(cfg.test.prog_semana_actual.remote_url)}" placeholder="Ej: https://1drv.ms/... o URL de SharePoint" />
        </div>
      </div>
    `;
  } else {
    // Paso 4: Verificación completa
    let checkHtml = `<div style="padding:18px;text-align:center;color:#64748b;font-size:13px;">Verificando disponibilidad y permisos de todos los archivos necesarios...</div>`;
    if (CFG_STATE.lastValidation) {
      const renderGroup = (rep) => `
        <div class="cfg-validation-box" style="margin-bottom:10px;">
          <div style="font-size:12.5px;font-weight:700;margin-bottom:6px;color:${rep.ok ? "#15803d" : "#b91c1c"};">
            Entorno ${cfgEsc(rep.entorno)} — ${rep.ok ? "Todos los archivos necesarios están disponibles" : "Hay archivos pendientes o inaccesibles"}
          </div>
          ${rep.items
            .map((it) => {
              const cls = it.status === "ok" ? "sev-ok" : it.status === "warn" ? "sev-media" : "sev-critica";
              const stLbl = it.status === "ok" ? "DISPONIBLE" : it.status === "warn" ? "AVISO" : "FALTANTE";
              return `
                <div class="cfg-val-row">
                  <div>
                    <b>${cfgEsc(it.label)}</b> <span style="color:#64748b;">(${cfgEsc(it.mode)})</span>
                    <div style="color:#475569;margin-top:2px;">${cfgEsc(it.detail)}</div>
                  </div>
                  <span class="rust-pill ${cls}">${stLbl}</span>
                </div>
              `;
            })
            .join("")}
        </div>
      `;
      checkHtml = renderGroup(CFG_STATE.lastValidation) + (CFG_STATE.lastValidationProd ? renderGroup(CFG_STATE.lastValidationProd) : "");
    }

    stepHtml = `
      <div class="wiz-help-box">
        <b>Paso 4 · Verificación de Archivos Disponibles y Necesarios</b><br/>
        Revisa el estado de cada ruta/URL. Si algo falta o tiene error, puedes volver fácilmente a cualquier paso anterior haciendo clic en <b>← Anterior</b> o en los pasos de arriba.
      </div>
      ${checkHtml}
    `;
  }

  body.innerHTML = stepperHtml + stepHtml;

  // Navegación directa haciendo clic en los pasos del stepper
  body.querySelectorAll("[data-goto-step]").forEach((el) => {
    el.onclick = async () => {
      const target = Number(el.dataset.gotoStep);
      if (target === CFG_STATE.wizStep) return;
      captureWizardStep();
      CFG_STATE.wizStep = target;
      renderModalChromeAndBody();
      if (target === 4) await runWizardVerification();
    };
  });

  // Bind botones de cada paso
  if (s === 1) {
    document.getElementById("btn_wiz_pick_local_dir").onclick = async () => {
      const picked = await cfgInvoke("pick_local_folder", { title: "Seleccionar carpeta local para datos (.json.gz)" });
      if (picked) document.getElementById("wiz_local_data_dir").value = picked;
    };
  } else if (s === 2) {
    document.getElementById("btn_wiz_pick_conteo_folder").onclick = async () => {
      const picked = await cfgInvoke("pick_local_folder", { title: "Seleccionar carpeta Conteo de Fruta" });
      if (!picked) return;
      document.getElementById("wiz_conteo_folder").value = picked;
      CFG_STATE.conteoFolder = picked;
      const scan = await cfgInvoke("inspect_conteo_folder", { folderPath: picked });
      CFG_STATE.conteoScan = scan;
      if (scan.excel_test) document.getElementById("wiz_xl_test_local").value = scan.excel_test;
      if (scan.excel_prod) document.getElementById("wiz_xl_prod_local").value = scan.excel_prod;
      captureWizardStep();
      renderWizardBody();
    };
  } else if (s === 3) {
    document.getElementById("btn_wiz_pick_prog_hist").onclick = async () => {
      const picked = await cfgInvoke("pick_local_folder", { title: "Seleccionar carpeta de Programaciones Históricas" });
      if (picked) document.getElementById("wiz_prog_hist_local").value = picked;
    };
    document.getElementById("btn_wiz_pick_prog_sem").onclick = async () => {
      const picked = await cfgInvoke("pick_local_file", { title: "Seleccionar Excel de Programación Semana Actual" });
      if (picked) document.getElementById("wiz_prog_sem_local").value = picked;
    };
  }
}

async function runWizardVerification() {
  const btnReval = document.getElementById("btn_settings_cancel");
  if (btnReval) {
    btnReval.disabled = true;
    btnReval.textContent = "Verificando...";
  }
  try {
    const [repTest, repProd] = await Promise.all([
      cfgInvoke("validate_connections", { cfg: CFG_STATE.config, esProd: false }),
      cfgInvoke("validate_connections", { cfg: CFG_STATE.config, esProd: true }),
    ]);
    CFG_STATE.lastValidation = repTest;
    CFG_STATE.lastValidationProd = repProd;
    renderWizardBody();
  } catch (err) {
    alert("Error verificando archivos: " + err);
  } finally {
    if (btnReval) {
      btnReval.disabled = false;
      btnReval.textContent = "Re-verificar";
    }
  }
}

/* ---------- SETTINGS AVANZADO (CORRIDAS POSTERIORES) ---------- */

function renderSourceBlock(envKey, fieldKey, title, spec, isFolder) {
  const idPref = `cfg_${envKey}_${fieldKey}`;
  const badgeTxt = spec.resolved_id
    ? `Proveedor: ${spec.detected_provider} · ID detectado: ${spec.resolved_id}`
    : spec.detected_provider && spec.detected_provider !== "auto"
    ? `Proveedor: ${spec.detected_provider}`
    : "Pega una URL de Google Drive, OneDrive o SharePoint para autoconfigurar.";
  const badgeCls = spec.resolved_id ? "cfg-parse-hint is-ok" : "cfg-parse-hint";

  return `
    <div class="cfg-source-card">
      <div class="cfg-source-title">${cfgEsc(title)}</div>
      <div class="rust-field" style="margin-bottom:8px;">
        <label>Ruta local / Carpeta sincronizada en Windows (G:, OneDrive Sync, SharePoint Sync)</label>
        <div class="cfg-input-row">
          <input type="text" id="${idPref}_local" value="${cfgEsc(spec.local_path)}" placeholder="Ej: G:\\Unidades compartidas\\... o C:\\Users\\...\\OneDrive\\..." />
          <button type="button" class="rust-btn-sm" data-pick="${isFolder ? "folder" : "file"}" data-target="${idPref}_local">Examinar...</button>
        </div>
      </div>
      <div class="rust-field">
        <label>URL en la nube (opcional — respaldo para PCs sin OneDrive / Google Drive instalado)</label>
        <input type="text" id="${idPref}_url" value="${cfgEsc(spec.remote_url)}" placeholder="Pega URL de Google Drive, OneDrive (1drv.ms) o SharePoint..." data-parse-env="${envKey}" data-parse-field="${fieldKey}" />
        <div id="${idPref}_hint" class="${badgeCls}">${cfgEsc(badgeTxt)}</div>
      </div>
    </div>
  `;
}

function captureCurrentTabIntoConfig() {
  if (CFG_STATE.isFirstRun) {
    captureWizardStep();
    return;
  }
  const cfg = CFG_STATE.config;
  if (!cfg) return;

  const prodSw = document.getElementById("cfg_prod_switch");
  if (prodSw) cfg.entorno_default = prodSw.checked ? "produccion" : "test";
  const dataDir = document.getElementById("cfg_local_data_dir");
  if (dataDir) cfg.local_data_dir = dataDir.value.trim();

  if (CFG_STATE.activeTab === "test" || CFG_STATE.activeTab === "prod") {
    const ek = CFG_STATE.activeTab;
    const target = ek === "prod" ? cfg.prod : cfg.test;
    ["excel_bd", "carpeta_programaciones", "prog_semana_actual"].forEach((fk) => {
      const lp = document.getElementById(`cfg_${ek}_${fk}_local`);
      const ru = document.getElementById(`cfg_${ek}_${fk}_url`);
      if (lp) target[fk].local_path = lp.value.trim();
      if (ru) target[fk].remote_url = ru.value.trim();
    });
  } else if (CFG_STATE.activeTab === "auth") {
    const en = document.getElementById("cfg_ms_enabled");
    const tid = document.getElementById("cfg_ms_tenant");
    const cid = document.getElementById("cfg_ms_client");
    const dom = document.getElementById("cfg_ms_domain");
    if (en) cfg.microsoft_auth.enabled = en.checked;
    if (tid) cfg.microsoft_auth.tenant_id = tid.value.trim();
    if (cid) cfg.microsoft_auth.client_id = cid.value.trim();
    if (dom) cfg.microsoft_auth.allowed_domain = dom.value.trim();
  }
}

function renderSettingsBody() {
  const cfg = CFG_STATE.config;
  const body = document.getElementById("settings_modal_body");

  let tabContent = "";
  if (CFG_STATE.activeTab === "test" || CFG_STATE.activeTab === "prod") {
    const ek = CFG_STATE.activeTab;
    const src = ek === "prod" ? cfg.prod : cfg.test;
    const lbl = ek === "prod" ? "PRODUCCIÓN" : "TEST";
    tabContent = `
      ${renderSourceBlock(ek, "excel_bd", `Excel Maestro BD (${lbl})`, src.excel_bd, false)}
      ${renderSourceBlock(ek, "carpeta_programaciones", "Carpeta de Programaciones Históricas (.xlsx)", src.carpeta_programaciones, true)}
      ${renderSourceBlock(ek, "prog_semana_actual", "Programación Semana Actual (.xlsx)", src.prog_semana_actual, false)}
    `;
  } else {
    const ms = cfg.microsoft_auth;
    tabContent = `
      <div class="cfg-source-card">
        <div class="cfg-source-title">Autenticación Corporativa Microsoft Entra ID (OAuth2 + PKCE)</div>
        <label style="display:flex; align-items:center; gap:8px; font-size:12.5px; margin-bottom:12px;">
          <input type="checkbox" id="cfg_ms_enabled" ${ms.enabled ? "checked" : ""} />
          Exigir inicio de sesión con Microsoft al abrir la aplicación
        </label>
        <div class="rust-edit-grid" style="grid-template-columns:1fr 1fr;">
          <div class="rust-field">
            <label>Tenant ID (Directorio ACP)</label>
            <input type="text" id="cfg_ms_tenant" value="${cfgEsc(ms.tenant_id)}" />
          </div>
          <div class="rust-field">
            <label>Client ID (App ACP Conteo Rust)</label>
            <input type="text" id="cfg_ms_client" value="${cfgEsc(ms.client_id)}" />
          </div>
          <div class="rust-field">
            <label>Dominio corporativo permitido</label>
            <input type="text" id="cfg_ms_domain" value="${cfgEsc(ms.allowed_domain)}" />
          </div>
        </div>
      </div>
    `;
  }

  let valHtml = "";
  if (CFG_STATE.lastValidation) {
    const rep = CFG_STATE.lastValidation;
    valHtml = `
      <div class="cfg-validation-box">
        <div style="font-size:12px; font-weight:700; margin-bottom:6px; color:${rep.ok ? "#15803d" : "#b91c1c"};">
          Resultado de validación (${cfgEsc(rep.entorno)}): ${rep.ok ? "Conexiones listas" : "Revisa los errores marcados"}
        </div>
        ${rep.items
          .map((it) => {
            const cls = it.status === "ok" ? "sev-ok" : it.status === "warn" ? "sev-media" : "sev-critica";
            const stLbl = it.status === "ok" ? "OK" : it.status === "warn" ? "AVISO" : "ERROR";
            return `
              <div class="cfg-val-row">
                <div>
                  <b>${cfgEsc(it.label)}</b> <span style="color:#64748b;">(${cfgEsc(it.mode)})</span>
                  <div style="color:#475569; margin-top:2px;">${cfgEsc(it.detail)}</div>
                </div>
                <span class="rust-pill ${cls}">${stLbl}</span>
              </div>
            `;
          })
          .join("")}
      </div>
    `;
  }

  const isProdMode = cfg.entorno_default === "produccion";
  body.innerHTML = `
    <div style="display:flex; align-items:center; justify-content:space-between; gap:10px; margin-bottom:10px; flex-wrap:wrap;">
      <div style="display:flex; align-items:center; gap:8px;">
        <button type="button" id="btn_cfg_check_update" class="rust-btn-sm">Buscar actualizaciones</button>
        <span id="cfg_update_status" style="font-size:11.5px; color:#64748b;"></span>
      </div>
      <button type="button" id="btn_relaunch_wizard" class="rust-btn-sm">Usar Asistente Paso a Paso</button>
    </div>

    <div class="ek-prod-switch-card ${isProdMode ? "is-prod" : ""}">
      <div>
        <div style="display:flex; align-items:center; gap:8px;">
          <span style="font-size:13.5px; font-weight:700; color:#0f172a;">Modo Producción</span>
          <span class="rust-pill ${isProdMode ? "sev-ok" : "sev-baja"}">${isProdMode ? "PRODUCCIÓN ACTIVA" : "MODO TEST"}</span>
        </div>
        <div style="font-size:11.5px; color:#475569; margin-top:3px;">
          ${
            isProdMode
              ? "Lee y escribe directamente en Conteo_de_Fruta_2026.xlsx (base oficial)."
              : "Trabaja en entorno de pruebas Conteo_de_Fruta_test.xlsx sin afectar Producción."
          }
        </div>
      </div>
      <label class="ek-switch" title="Activar o desactivar Modo Producción">
        <input type="checkbox" id="cfg_prod_switch" ${isProdMode ? "checked" : ""} />
        <span class="ek-switch-slider"></span>
      </label>
    </div>

    <div class="rust-field" style="margin-bottom:14px;">
      <label>Carpeta local de caché y respaldos (.json.gz)</label>
      <div class="cfg-input-row">
        <input type="text" id="cfg_local_data_dir" value="${cfgEsc(cfg.local_data_dir)}" />
        <button type="button" class="rust-btn-sm" data-pick="folder" data-target="cfg_local_data_dir">Examinar...</button>
      </div>
    </div>

    <div class="cfg-tabs">
      <button type="button" class="rust-subtab-btn ${CFG_STATE.activeTab === "test" ? "is-active" : ""}" data-cfgtab="test">Fuentes TEST</button>
      <button type="button" class="rust-subtab-btn ${CFG_STATE.activeTab === "prod" ? "is-active" : ""}" data-cfgtab="prod">Fuentes PRODUCCIÓN</button>
      <button type="button" class="rust-subtab-btn ${CFG_STATE.activeTab === "auth" ? "is-active" : ""}" data-cfgtab="auth">Login Microsoft</button>
    </div>

    ${tabContent}
    ${valHtml}
  `;

  const swProd = document.getElementById("cfg_prod_switch");
  if (swProd) {
    swProd.onchange = () => {
      captureCurrentTabIntoConfig();
      CFG_STATE.config.entorno_default = swProd.checked ? "produccion" : "test";
      CFG_STATE.activeTab = swProd.checked ? "prod" : "test";
      renderSettingsBody();
    };
  }

  const btnCheckUpd = document.getElementById("btn_cfg_check_update");
  const lblUpdStatus = document.getElementById("cfg_update_status");
  if (btnCheckUpd) {
    btnCheckUpd.onclick = async () => {
      if (typeof window.checkAppUpdate !== "function") return;
      btnCheckUpd.disabled = true;
      btnCheckUpd.textContent = "Buscando...";
      if (lblUpdStatus) {
        lblUpdStatus.style.color = "#64748b";
        lblUpdStatus.textContent = "Consultando GitHub Releases...";
      }
      const res = await window.checkAppUpdate(true);
      btnCheckUpd.disabled = false;
      btnCheckUpd.textContent = "Buscar actualizaciones";
      if (!lblUpdStatus) return;
      if (!res || !res.ok) {
        lblUpdStatus.style.color = "#b91c1c";
        lblUpdStatus.textContent = "No se pudo consultar (sin conexión).";
      } else if (res.hasUpdate) {
        lblUpdStatus.style.color = "#047857";
        lblUpdStatus.textContent = `Nueva versión v${res.info.latest_version} disponible.`;
      } else {
        lblUpdStatus.style.color = "#047857";
        lblUpdStatus.textContent = `✓ Ya tienes la última versión${res.currentVersion ? " (v" + res.currentVersion + ")" : ""}.`;
      }
    };
  }

  document.getElementById("btn_relaunch_wizard").onclick = () => {
    captureCurrentTabIntoConfig();
    CFG_STATE.isFirstRun = true;
    CFG_STATE.wizStep = 1;
    renderModalChromeAndBody();
  };

  body.querySelectorAll("[data-cfgtab]").forEach((btn) => {
    btn.onclick = () => {
      captureCurrentTabIntoConfig();
      CFG_STATE.activeTab = btn.dataset.cfgtab;
      renderSettingsBody();
    };
  });

  body.querySelectorAll("[data-pick]").forEach((btn) => {
    btn.onclick = async () => {
      const kind = btn.dataset.pick;
      const targetId = btn.dataset.target;
      const picked =
        kind === "folder"
          ? await cfgInvoke("pick_local_folder", { title: "Seleccionar carpeta" })
          : await cfgInvoke("pick_local_file", { title: "Seleccionar archivo Excel" });
      if (picked) {
        const inp = document.getElementById(targetId);
        if (inp) inp.value = picked;
      }
    };
  });

  body.querySelectorAll("[data-parse-env]").forEach((inp) => {
    const runParse = async () => {
      const ek = inp.dataset.parseEnv;
      const fk = inp.dataset.parseField;
      const hintEl = document.getElementById(`cfg_${ek}_${fk}_hint`);
      const val = inp.value.trim();
      if (!val) {
        hintEl.className = "cfg-parse-hint";
        hintEl.textContent = "Sin URL remota configurada (usará solo ruta local).";
        return;
      }
      const info = await cfgInvoke("parse_source_url", { input: val });
      const target = ek === "prod" ? CFG_STATE.config.prod : CFG_STATE.config.test;
      target[fk].remote_url = info.normalized_url || val;
      target[fk].resolved_id = info.resolved_id || "";
      target[fk].detected_provider = info.provider;
      hintEl.className =
        info.provider === "google_drive" || info.provider === "sharepoint" || info.provider === "onedrive"
          ? "cfg-parse-hint is-ok"
          : "cfg-parse-hint is-warn";
      hintEl.textContent = info.summary;
    };
    inp.addEventListener("change", runParse);
    inp.addEventListener("paste", () => setTimeout(runParse, 40));
  });
}

async function runSettingsValidation() {
  captureCurrentTabIntoConfig();
  const btn = document.getElementById("btn_settings_validate");
  btn.disabled = true;
  btn.textContent = "Validando...";
  try {
    const esProd = CFG_STATE.activeTab === "prod" || (CFG_STATE.activeTab === "auth" && CFG_STATE.config.entorno_default === "produccion");
    const rep = await cfgInvoke("validate_connections", {
      cfg: CFG_STATE.config,
      esProd,
    });
    CFG_STATE.lastValidation = rep;
    renderSettingsBody();
  } catch (err) {
    alert("Error validando conexiones: " + err);
  } finally {
    btn.disabled = false;
    btn.textContent = "Validar Conexiones";
  }
}

async function saveSettingsFromModal() {
  captureCurrentTabIntoConfig();
  const btn = document.getElementById("btn_settings_save");
  btn.disabled = true;
  btn.textContent = "Guardando...";
  try {
    const boot = await cfgInvoke("save_app_config_cmd", {
      cfg: CFG_STATE.config,
      marcarConfigurado: true,
    });
    CFG_STATE.isFirstRun = false;
    document.getElementById("modal_settings").classList.remove("is-open");
    if (typeof CFG_STATE.onSavedCallback === "function") {
      await CFG_STATE.onSavedCallback(boot);
    }
  } catch (err) {
    alert("Error guardando configuración: " + err);
  } finally {
    btn.disabled = false;
    btn.textContent = "Guardar y Aplicar";
  }
}
