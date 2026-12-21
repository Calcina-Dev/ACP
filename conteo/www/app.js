/* ==============================================================================
   EMIL KOWALSKI MICRO-INTERACTIONS & SONNER TOASTS • PROYECTO CONTEO
   ============================================================================== */

(function() {
  'use strict';

  // --- Sonner Toast Notification Manager ---
  function initSonnerContainer() {
    let container = document.getElementById('sonner-toast-container');
    if (!container) {
      container = document.createElement('div');
      container.id = 'sonner-toast-container';
      container.className = 'sonner-toast-container';
      document.body.appendChild(container);
    }
    return container;
  }

  function showSonnerToast(options) {
    const container = initSonnerContainer();
    const toast = document.createElement('div');
    toast.className = 'sonner-toast';

    const type = options.type || 'success';
    const title = options.title || 'Operación completada';
    const description = options.description || '';
    const duration = options.duration || 4000;

    // Indicador minimalista semántico (sin iconos decorativos pesados)
    const dotColor = (type === 'success') ? '#10B981'
      : (type === 'error') ? '#EF4444'
      : (type === 'warning') ? '#F59E0B'
      : (type === 'loading') ? '#F59E0B'
      : '#09090B';

    const indicatorHtml = (type === 'loading')
      ? '<span class="sonner-spinner" aria-hidden="true"></span>'
      : `<span class="sonner-status-dot" style="background:${dotColor};" aria-hidden="true"></span>`;

    toast.innerHTML = `
      <div class="sonner-toast-icon">${indicatorHtml}</div>
      <div class="sonner-toast-content">
        <div class="sonner-toast-title">${title}</div>
        ${description ? `<div class="sonner-toast-description">${description}</div>` : ''}
      </div>
      <button class="sonner-toast-close" aria-label="Cerrar">
        <svg width="12" height="12" viewBox="0 0 12 12" fill="none" stroke="currentColor" stroke-width="1.6" stroke-linecap="round">
          <path d="M2.5 2.5L9.5 9.5M9.5 2.5L2.5 9.5"/>
        </svg>
      </button>
    `;

    const closeBtn = toast.querySelector('.sonner-toast-close');
    closeBtn.addEventListener('click', () => dismissToast(toast));

    container.appendChild(toast);

    if (duration > 0) {
      setTimeout(() => {
        dismissToast(toast);
      }, duration);
    }
  }

  function dismissToast(toast) {
    if (!toast || toast.classList.contains('sonner-toast-dismissing')) return;
    toast.classList.add('sonner-toast-dismissing');
    setTimeout(() => {
      if (toast.parentNode) toast.parentNode.removeChild(toast);
    }, 240);
  }

  // --- Drag & Drop Visual State ---
  function setupDragState() {
    const card = document.getElementById('dropzone_card');
    if (!card) return;

    ['dragenter', 'dragover'].forEach(name => {
      card.addEventListener(name, function(e) {
        card.classList.add('is-dragover');
      }, false);
    });

    ['dragleave', 'drop'].forEach(name => {
      card.addEventListener(name, function(e) {
        card.classList.remove('is-dragover');
      }, false);
    });
  }

  // --- Collapsible Upload Card Toggle ---
  window.toggleUploadCard = function(forceState) {
    const card = document.getElementById('sidebar_upload_card');
    if (!card) return;

    if (typeof forceState === 'boolean') {
      card.classList.toggle('is-collapsed', forceState);
    } else {
      card.classList.toggle('is-collapsed');
    }

    const isCollapsed = card.classList.contains('is-collapsed');
    const toggleBtn = document.getElementById('btn_toggle_upload_drawer');
    if (toggleBtn) {
      toggleBtn.classList.toggle('is-open', !isCollapsed);
      toggleBtn.setAttribute('aria-expanded', String(!isCollapsed));
    }
    const chevron = document.getElementById('upload_chevron_icon');
    if (chevron) {
      chevron.style.transform = isCollapsed ? 'rotate(0deg)' : 'rotate(180deg)';
    }
    const hint = document.getElementById('upload_toggle_hint');
    if (hint) {
      hint.textContent = isCollapsed ? '' : 'Esc para cerrar';
    }
  };

  // Abrir automáticamente el drawer si el usuario arrastra un archivo Excel sobre la ventana
  document.addEventListener('dragenter', function(e) {
    if (e.dataTransfer && Array.from(e.dataTransfer.types || []).includes('Files')) {
      const card = document.getElementById('sidebar_upload_card');
      if (card && card.classList.contains('is-collapsed')) {
        window.toggleUploadCard(false);
      }
    }
  }, false);

  // Cerrar drawer de carga con tecla Escape si no hay modal abierto
  document.addEventListener('keydown', function(e) {
    if (e.key === 'Escape' && !document.getElementById('shiny-modal-wrapper')) {
      const card = document.getElementById('sidebar_upload_card');
      if (card && !card.classList.contains('is-collapsed')) {
        window.toggleUploadCard(true);
      }
    }
  });

  // --- DataTables Column Alignment Adjuster ---
  function adjustVisibleDataTables() {
    if (window.jQuery && $.fn && $.fn.dataTable) {
      try {
        $.fn.dataTable.tables({ visible: true, api: true }).columns.adjust();
      } catch (err) {
        // Silently handle if table is reinitializing
      }
    }
  }

  // Global listeners
  document.addEventListener('DOMContentLoaded', function() {
    setupDragState();

    if (window.Shiny) {
      Shiny.addCustomMessageHandler('showSonnerToast', function(data) {
        showSonnerToast(data);
      });

      Shiny.addCustomMessageHandler('collapseUploadCard', function(data) {
        if (typeof window.toggleUploadCard === 'function') {
          window.toggleUploadCard(true);
        }
      });

      Shiny.addCustomMessageHandler('setActiveMainTab', function(data) {
        if (!data || !data.tab) return;
        const targetId = 'tab_btn_' + data.tab;
        document.querySelectorAll('.ek-tab-button').forEach(function(btn) {
          btn.classList.toggle('is-active', btn.id === targetId);
        });
        setTimeout(adjustVisibleDataTables, 120);
        setTimeout(adjustVisibleDataTables, 350);
      });

      Shiny.addCustomMessageHandler('setUploadLoadingState', function(data) {
        const dropzone = document.getElementById('dropzone_card');
        const uploadCard = document.getElementById('sidebar_upload_card');
        const titleEl = document.getElementById('dropzone_loader_title');
        const stepEl = document.getElementById('dropzone_loader_step');

        if (data && data.loading) {
          if (typeof window.toggleUploadCard === 'function') {
            window.toggleUploadCard(false);
          }
          if (dropzone) dropzone.classList.add('is-uploading');
          if (uploadCard) uploadCard.classList.add('is-uploading');
          if (titleEl && data.filename) {
            titleEl.textContent = 'Procesando ' + data.filename;
          }
          if (stepEl && data.step) {
            stepEl.textContent = data.step;
          }
        } else {
          if (dropzone) dropzone.classList.remove('is-uploading');
          if (uploadCard) uploadCard.classList.remove('is-uploading');
        }
      });
    }
  });

  if (window.jQuery) {
    $(document).on('shiny:connected', function() {
      setupDragState();
      
      const card = document.getElementById('sidebar_upload_card');
      if (card) {
        const isCollapsed = card.classList.contains('is-collapsed');
        const chevron = document.getElementById('upload_chevron_icon');
        if (chevron) chevron.style.transform = isCollapsed ? 'rotate(0deg)' : 'rotate(180deg)';
        const hint = document.getElementById('upload_toggle_hint');
        if (hint) hint.textContent = isCollapsed ? '(clic para desglosar)' : '(clic para minimizar)';
      }

      setTimeout(adjustVisibleDataTables, 200);
      setTimeout(adjustVisibleDataTables, 600);
    });

    $(document).on('click', '.ek-tab-button, .btn-audit-subtab', function() {
      setTimeout(adjustVisibleDataTables, 80);
      setTimeout(adjustVisibleDataTables, 250);
      setTimeout(adjustVisibleDataTables, 500);
    });

    $(document).on('shiny:value shiny:idle', function() {
      setTimeout(adjustVisibleDataTables, 100);
    });

    window.addEventListener('resize', function() {
      adjustVisibleDataTables();
    });

    // Client-side instant loader triggers
    $(document).on('change', '#archivo_excel input[type="file"]', function(e) {
      const dropzone = document.getElementById('dropzone_card');
      const uploadCard = document.getElementById('sidebar_upload_card');
      const titleEl = document.getElementById('dropzone_loader_title');
      const stepEl = document.getElementById('dropzone_loader_step');

      if (typeof window.toggleUploadCard === 'function') {
        window.toggleUploadCard(false);
      }
      if (dropzone) dropzone.classList.add('is-uploading');
      if (uploadCard) uploadCard.classList.add('is-uploading');

      const files = e.target.files;
      if (files && files.length > 0) {
        if (titleEl) titleEl.textContent = 'Subiendo ' + files[0].name;
        if (stepEl) stepEl.textContent = 'Enviando archivo al servidor...';
      }
    });

    $(document).on('click', '#btn_load_detected_sample', function() {
      const dropzone = document.getElementById('dropzone_card');
      const uploadCard = document.getElementById('sidebar_upload_card');
      const titleEl = document.getElementById('dropzone_loader_title');
      const stepEl = document.getElementById('dropzone_loader_step');

      if (typeof window.toggleUploadCard === 'function') {
        window.toggleUploadCard(false);
      }
      if (dropzone) dropzone.classList.add('is-uploading');
      if (uploadCard) uploadCard.classList.add('is-uploading');
      if (titleEl) titleEl.textContent = 'Cargando muestra local...';
      if (stepEl) stepEl.textContent = 'Leyendo reporte_Conteo_de_Fruta.xlsx...';
    });

    $(document).on('shiny:fileinput', function() {
      const dropzone = document.getElementById('dropzone_card');
      const uploadCard = document.getElementById('sidebar_upload_card');
      if (typeof window.toggleUploadCard === 'function') {
        window.toggleUploadCard(false);
      }
      if (dropzone) dropzone.classList.add('is-uploading');
      if (uploadCard) uploadCard.classList.add('is-uploading');
    });

    // Sincronización OneDrive + Base Histórica (loader instantáneo al clic)
    $(document).on('click', '#btn_sync_onedrive', function() {
      const btn = document.getElementById('btn_sync_onedrive');
      if (btn) btn.disabled = true;
      const overlay = document.getElementById('consolidar_loader_overlay');
      const titleEl = document.getElementById('consolidar_loader_title');
      const stepEl = document.getElementById('consolidar_loader_step');
      if (overlay) overlay.classList.add('is-active');
      if (titleEl) titleEl.textContent = 'Sincronizando datos...';
      if (stepEl) stepEl.textContent = 'Descargando programación de OneDrive y actualizando base histórica...';
    });

    // Consolidación & Actualización Loader Handlers (Emil Kowalski feedback directo al clic)
    $(document).on('click', '#btn_abrir_modal_consolidar, #btn_abrir_modal_consolidar_tb, #btn_confirmar_consolidacion', function() {
      const overlay = document.getElementById('consolidar_loader_overlay');
      const titleEl = document.getElementById('consolidar_loader_title');
      const stepEl = document.getElementById('consolidar_loader_step');
      if (overlay) overlay.classList.add('is-active');
      if (titleEl) titleEl.textContent = 'Consolidando en RDS Espejo...';
      if (stepEl) stepEl.textContent = 'Analizando reporte y preparando auditoría...';
    });

    $(document).on('click', '#btn_confirmar_actualizar_test', function() {
      const wrapper = document.getElementById('shiny-modal-wrapper');
      if (wrapper) wrapper.style.setProperty('display', 'none', 'important');
      const overlay = document.getElementById('consolidar_loader_overlay');
      const titleEl = document.getElementById('consolidar_loader_title');
      const stepEl = document.getElementById('consolidar_loader_step');
      if (overlay) overlay.classList.add('is-active');
      if (titleEl) titleEl.textContent = 'Actualizando entorno TEST...';
      if (stepEl) stepEl.textContent = 'Clonando Conteo_de_Fruta_2026.xlsx y regenerando conteo_bd_test.rds...';
    });

    $(document).on('click', '#btn_confirmar_volcar_excel', function() {
      const wrapper = document.getElementById('shiny-modal-wrapper');
      if (wrapper) wrapper.style.setProperty('display', 'none', 'important');
      const overlay = document.getElementById('consolidar_loader_overlay');
      const titleEl = document.getElementById('consolidar_loader_title');
      const stepEl = document.getElementById('consolidar_loader_step');
      if (overlay) overlay.classList.add('is-active');
      if (titleEl) titleEl.textContent = 'Guardando en Excel...';
      if (stepEl) stepEl.textContent = 'Volcando registros a la hoja BD y sincronizando RDS...';
    });

    // Motor de cierre nativo para Shiny Modals (la app usa tagList sin Bootstrap JS)
    function cerrarShinyModalNativo() {
      const wrapper = document.getElementById('shiny-modal-wrapper');
      if (!wrapper) return;
      try {
        if (window.Shiny && typeof Shiny.unbindAll === 'function') {
          Shiny.unbindAll(wrapper);
        }
      } catch (e) {}
      if (wrapper.parentNode) wrapper.parentNode.removeChild(wrapper);
    }

    $(document).on('click', '#shiny-modal-wrapper [data-dismiss="modal"], #shiny-modal-wrapper [data-bs-dismiss="modal"]', function(e) {
      e.preventDefault();
      cerrarShinyModalNativo();
    });

    // Clic delegado en filas/botones de la tabla de puntos del modal (Digitación y Mala Evaluación)
    $(document).on('click', '#shiny-modal-wrapper .ek-hist-row-clickable, #shiny-modal-wrapper .ek-hist-edit-pill', function(e) {
      e.stopPropagation();
      const row = this.classList.contains('ek-hist-row-clickable') ? this : this.closest('.ek-hist-row-clickable');
      if (!row || !window.Shiny || typeof Shiny.setInputValue !== 'function') return;
      const mode  = row.getAttribute('data-edit-mode') || 'dig';
      const sem   = row.getAttribute('data-edit-sem') || '';
      const pto   = row.getAttribute('data-edit-pto') || '';
      const fecha = row.getAttribute('data-edit-fecha') || '';
      if (mode === 'mala') {
        Shiny.setInputValue('click_modal_mala_hist_row', sem + '|' + fecha + '|' + Date.now(), { priority: 'event' });
      } else {
        Shiny.setInputValue('click_modal_dig_hist_row', sem + '|' + pto + '|' + fecha + '|' + Date.now(), { priority: 'event' });
      }
    });

    // Edición directa por celda en modales de Fase 2 (recalculo en vivo + bloqueo mutuo de Validar como correcto)
    function recalcularEstadoGridInline() {
      const wrap = document.querySelector('#shiny-modal-wrapper .ek-inline-grid-table');
      if (!wrap) return;
      const rows = wrap.querySelectorAll('tr.ek-inline-edit-row');
      let dirtyRowsCount = 0;

      rows.forEach(function(tr) {
        const inputs = tr.querySelectorAll('input.ek-cell-input');
        let rowDirty = false;
        let tot = 0;
        let muestra = 0;

        inputs.forEach(function(inp) {
          const origNum = parseFloat(inp.getAttribute('data-orig'));
          const curRaw  = inp.value.trim();
          const curNum  = curRaw === '' ? 0 : parseFloat(curRaw);
          const vSafe   = isNaN(curNum) || curNum < 0 ? 0 : curNum;
          const oSafe   = isNaN(origNum) ? 0 : origNum;

          const isDirty = Math.abs(vSafe - oSafe) > 1e-6;
          inp.classList.toggle('is-dirty', isDirty);
          if (isDirty) rowDirty = true;

          if (inp.getAttribute('data-in-total') === '1') {
            tot += vSafe;
          }
          if (inp.getAttribute('data-is-muestra') === '1') {
            muestra = vSafe;
          }
        });

        tr.classList.toggle('is-row-dirty', rowDirty);
        if (rowDirty) dirtyRowsCount += 1;

        const tdTot = tr.querySelector('td[data-live-total="1"]');
        const tdOrg = tr.querySelector('td[data-live-orgpl="1"]');
        if (tdTot) {
          tdTot.textContent = (Math.round(tot * 10) / 10).toLocaleString('en-US');
        }
        if (tdOrg) {
          const orgPl = muestra > 0 ? (tot / muestra) : tot;
          tdOrg.textContent = (Math.round(orgPl * 10) / 10).toLocaleString('en-US');
        }
      });

      const bar = document.getElementById('ek_inline_save_bar');
      const cnt = document.getElementById('ek_inline_dirty_count');
      const btnValOk = document.getElementById('btn_validar_como_correcto_modal');

      if (bar) {
        bar.style.display = dirtyRowsCount > 0 ? 'flex' : 'none';
      }
      if (cnt) {
        cnt.textContent = dirtyRowsCount === 1
          ? '1 punto modificado'
          : (dirtyRowsCount + ' puntos modificados');
      }
      if (btnValOk) {
        const lockedByPriorEdit = btnValOk.getAttribute('data-locked-edited') === '1';
        const shouldDisable = lockedByPriorEdit || dirtyRowsCount > 0;
        btnValOk.disabled = shouldDisable;
        btnValOk.classList.toggle('is-disabled', shouldDisable);
        if (dirtyRowsCount > 0) {
          btnValOk.title = 'Deshabilitado porque hay celdas editadas · Guarda la corrección con su observación o descarta los cambios';
        } else if (lockedByPriorEdit) {
          btnValOk.title = 'No disponible porque ya se editó un punto en esta válvula';
        } else {
          btnValOk.title = 'Confirmar que el comportamiento es válido: retira esta válvula de errores y del conteo del evaluador';
        }
      }
    }

    $(document).on('input change', '#shiny-modal-wrapper input.ek-cell-input', function() {
      recalcularEstadoGridInline();
    });

    // Tras re-renderizar la tabla (p. ej. guardado que aún deja observación) resincroniza la barra del footer
    $(document).on('shiny:value', function(ev) {
      if (ev && ev.name === 'ui_modal_dig_tabla_hist') {
        setTimeout(recalcularEstadoGridInline, 80);
      }
    });

    $(document).on('click', '#shiny-modal-wrapper #ek_inline_discard_btn', function(e) {
      e.preventDefault();
      const inputs = document.querySelectorAll('#shiny-modal-wrapper input.ek-cell-input');
      inputs.forEach(function(inp) {
        const orig = inp.getAttribute('data-orig');
        inp.value = (orig !== null && orig !== undefined) ? orig : '0';
      });
      const noteEl = document.getElementById('ek_inline_obs_note');
      if (noteEl) noteEl.value = '';
      recalcularEstadoGridInline();
    });

    $(document).on('click', '#shiny-modal-wrapper #ek_inline_save_btn', function(e) {
      e.preventDefault();
      if (!window.Shiny || typeof Shiny.setInputValue !== 'function') return;
      const wrap = document.querySelector('#shiny-modal-wrapper .ek-inline-grid-table');
      if (!wrap) return;

      const dirtyRows = [];
      wrap.querySelectorAll('tr.ek-inline-edit-row.is-row-dirty').forEach(function(tr) {
        const vals = {};
        tr.querySelectorAll('input.ek-cell-input').forEach(function(inp) {
          const col = inp.getAttribute('data-col');
          const num = parseFloat(inp.value);
          if (col) vals[col] = (isNaN(num) || num < 0) ? 0 : num;
        });
        dirtyRows.push({
          sem:   tr.getAttribute('data-edit-sem') || '',
          pto:   tr.getAttribute('data-edit-pto') || '',
          fecha: tr.getAttribute('data-edit-fec') || '',
          vals:  vals
        });
      });

      if (dirtyRows.length === 0) return;

      const selEl  = document.getElementById('ek_inline_obs_select');
      const noteEl = document.getElementById('ek_inline_obs_note');
      const obsSel = selEl ? selEl.value.trim() : '';
      const obsDet = noteEl ? noteEl.value.trim() : '';
      const obsFinal = obsDet ? (obsSel + ' — ' + obsDet) : obsSel;

      Shiny.setInputValue('modal_inline_grid_save', JSON.stringify({
        obs:  obsFinal,
        rows: dirtyRows,
        ts:   Date.now()
      }), { priority: 'event' });
    });

    $(document).on('click', '#shiny-modal-wrapper', function(e) {
      if (e.target.id === 'shiny-modal-wrapper' || e.target.id === 'shiny-modal') {
        const modalEl = document.getElementById('shiny-modal');
        if (!modalEl || modalEl.getAttribute('data-backdrop') !== 'static') {
          cerrarShinyModalNativo();
        }
      }
    });

    document.addEventListener('keydown', function(e) {
      if (e.key === 'Escape') {
        const popFilt = document.getElementById('popover_more_filters');
        if (popFilt && popFilt.classList.contains('is-open')) {
          popFilt.classList.remove('is-open');
          return;
        }
      }
      if (e.key === 'Escape' && document.getElementById('shiny-modal-wrapper')) {
        // Si el editor inline está abierto dentro del modal, Esc lo cierra primero sin cerrar el modal completo
        const btnCerrarInline = document.getElementById('btn_cerrar_editor_inline_dig');
        if (btnCerrarInline && document.querySelector('#shiny-modal-wrapper .ek-inline-edit-drawer')) {
          e.preventDefault();
          btnCerrarInline.click();
          return;
        }
        cerrarShinyModalNativo();
      }
    });

    // Popover de "Filtros avanzados" (Turno, Válvula, Evaluación) + contador de filtros activos
    function actualizarBadgeMoreFilters() {
      const ids = ['filtro_master_turno', 'filtro_master_valvula', 'filtro_master_labor'];
      let activos = 0;
      ids.forEach(function(id) {
        const el = document.getElementById(id);
        if (el && el.value && String(el.value).trim() !== '') activos++;
      });
      const badge = document.getElementById('badge_more_filters');
      const btn = document.getElementById('btn_toggle_more_filters');
      if (badge) {
        if (activos > 0) {
          badge.textContent = String(activos);
          badge.style.display = 'inline-flex';
        } else {
          badge.style.display = 'none';
        }
      }
      if (btn) btn.classList.toggle('has-active', activos > 0);
    }

    $(document).on('click', '#btn_toggle_more_filters', function(e) {
      e.stopPropagation();
      const pop = document.getElementById('popover_more_filters');
      if (pop) pop.classList.toggle('is-open');
    });

    $(document).on('click', function(e) {
      const pop = document.getElementById('popover_more_filters');
      if (!pop || !pop.classList.contains('is-open')) return;
      if (!$(e.target).closest('.ek-more-filters-wrap').length) {
        pop.classList.remove('is-open');
      }
    });

    $(document).on('change', '#filtro_master_turno, #filtro_master_valvula, #filtro_master_labor', actualizarBadgeMoreFilters);
    $(document).on('click', '#btn_limpiar_todo', function() { setTimeout(actualizarBadgeMoreFilters, 180); });
    setTimeout(actualizarBadgeMoreFilters, 400);

    // Ajustar Plotly al aparecer un modal
    const modalObserver = new MutationObserver(function(mutations) {
      for (const m of mutations) {
        for (const node of m.addedNodes) {
          if (node.nodeType === 1 && node.id === 'shiny-modal-wrapper') {
            setTimeout(function() {
              window.dispatchEvent(new Event('resize'));
            }, 140);
          }
        }
      }
    });
    if (document.body) {
      modalObserver.observe(document.body, { childList: true });
    }

    let customHandlersBound = false;
    function registrarCustomHandlersShiny() {
      if (customHandlersBound) return;
      if (!window.Shiny || typeof window.Shiny.addCustomMessageHandler !== 'function') return;
      customHandlersBound = true;

      try {
        Shiny.addCustomMessageHandler('closeNativeModal', function(data) {
          cerrarShinyModalNativo();
        });
      } catch (e) {}

      try {
        let pendingIdleFinish = null;
        let pendingIdleTimer = null;
        let pendingIdleSafety = null;

        function completarCierreLoader() {
          if (pendingIdleTimer) { clearTimeout(pendingIdleTimer); pendingIdleTimer = null; }
          if (pendingIdleSafety) { clearTimeout(pendingIdleSafety); pendingIdleSafety = null; }
          const payload = pendingIdleFinish;
          pendingIdleFinish = null;

          const overlay = document.getElementById('consolidar_loader_overlay');
          if (overlay) overlay.classList.remove('is-active');
          const syncBtn = document.getElementById('btn_sync_onedrive');
          if (syncBtn) syncBtn.disabled = false;

          setTimeout(adjustVisibleDataTables, 60);
          if (payload && payload.toast) {
            showSonnerToast(payload.toast);
          }
        }

        $(document).on('shiny:busy', function() {
          if (pendingIdleTimer) {
            clearTimeout(pendingIdleTimer);
            pendingIdleTimer = null;
          }
        });

        $(document).on('shiny:idle', function() {
          if (!pendingIdleFinish) return;
          if (pendingIdleTimer) clearTimeout(pendingIdleTimer);
          pendingIdleTimer = setTimeout(function() {
            if (pendingIdleFinish && !document.documentElement.classList.contains('shiny-busy')) {
              completarCierreLoader();
            }
          }, 180);
        });

        Shiny.addCustomMessageHandler('setConsolidarLoadingState', function(data) {
          const overlay = document.getElementById('consolidar_loader_overlay');
          const titleEl = document.getElementById('consolidar_loader_title');
          const stepEl = document.getElementById('consolidar_loader_step');
          if (data && data.loading) {
            pendingIdleFinish = null;
            if (pendingIdleTimer) { clearTimeout(pendingIdleTimer); pendingIdleTimer = null; }
            if (pendingIdleSafety) { clearTimeout(pendingIdleSafety); pendingIdleSafety = null; }
            if (overlay) overlay.classList.add('is-active');
            if (titleEl && data.title) titleEl.textContent = data.title;
            if (stepEl && data.step) stepEl.textContent = data.step;
          } else if (data && data.waitForIdle) {
            if (titleEl && data.title) titleEl.textContent = data.title;
            if (stepEl && data.step) stepEl.textContent = data.step;
            pendingIdleFinish = { toast: data.toast || null };
            if (pendingIdleSafety) clearTimeout(pendingIdleSafety);
            pendingIdleSafety = setTimeout(function() {
              if (pendingIdleFinish) completarCierreLoader();
            }, 20000);
            if (!document.documentElement.classList.contains('shiny-busy')) {
              pendingIdleTimer = setTimeout(function() {
                if (pendingIdleFinish && !document.documentElement.classList.contains('shiny-busy')) {
                  completarCierreLoader();
                }
              }, 220);
            }
          } else {
            pendingIdleFinish = null;
            if (pendingIdleTimer) { clearTimeout(pendingIdleTimer); pendingIdleTimer = null; }
            if (pendingIdleSafety) { clearTimeout(pendingIdleSafety); pendingIdleSafety = null; }
            if (overlay) overlay.classList.remove('is-active');
            const syncBtn = document.getElementById('btn_sync_onedrive');
            if (syncBtn) syncBtn.disabled = false;
            if (data && data.toast) {
              showSonnerToast(data.toast);
            }
          }
        });
      } catch (e) {}

      try {
        Shiny.addCustomMessageHandler('toggleAuditViewClass', function(data) {
          if (data && data.isAudit) {
            document.body.classList.add('vista-auditoria-activa');
          } else {
            document.body.classList.remove('vista-auditoria-activa');
          }
        });
      } catch (e) {}

      try {
        Shiny.addCustomMessageHandler('setGoogleAuthUIState', function(data) {
          const gate = document.getElementById('google_auth_gate');
          const errBox = document.getElementById('google_auth_error');
          const btn = document.getElementById('btn_google_login_gate');

          if (btn) {
            btn.disabled = false;
            btn.classList.remove('is-loading');
          }
          if (authPendingTimer) {
            clearTimeout(authPendingTimer);
            authPendingTimer = null;
          }

          if (data && data.authenticated) {
            if (gate) {
              gate.classList.add('is-authenticated');
              gate.style.setProperty('display', 'none', 'important');
            }
            if (errBox) {
              errBox.textContent = '';
              errBox.style.display = 'none';
            }
          } else {
            if (data && data.clearStorage) {
              limpiarAuthStorage();
            }
            if (gate) {
              gate.classList.remove('is-authenticated');
              gate.style.removeProperty('display');
            }
            if (errBox) {
              if (data && data.error) {
                errBox.textContent = data.error;
                errBox.style.display = 'block';
              } else {
                errBox.textContent = '';
                errBox.style.display = 'none';
              }
            }
          }
        });
      } catch (e) {}
    }

    // Registrar handlers tanto al cargar como en DOMContentLoaded / shiny:connected
    registrarCustomHandlersShiny();
    document.addEventListener('DOMContentLoaded', registrarCustomHandlersShiny);
    $(document).on('shiny:connected', registrarCustomHandlersShiny);

    // =========================================================================
    // GOOGLE IDENTITY SERVICES (OAUTH2 POPUP) • SOLO @acpagro.com
    // =========================================================================
    const AUTH_STORAGE_KEY = 'acp_conteo_google_auth';
    let googleTokenClient = null;
    let pendingAuthPayload = null;
    let authPendingTimer = null;

    function guardarAuthStorage(token, expiresAt) {
      const val = JSON.stringify({ token: token, expiresAt: expiresAt });
      try { localStorage.setItem(AUTH_STORAGE_KEY, val); } catch (e) {}
      try { sessionStorage.setItem(AUTH_STORAGE_KEY, val); } catch (e) {}
    }

    function leerAuthStorage() {
      let raw = null;
      try { raw = localStorage.getItem(AUTH_STORAGE_KEY); } catch (e) {}
      if (!raw) {
        try { raw = sessionStorage.getItem(AUTH_STORAGE_KEY); } catch (e) {}
      }
      if (!raw) return null;
      try { return JSON.parse(raw); } catch (e) { return null; }
    }

    function limpiarAuthStorage() {
      try { localStorage.removeItem(AUTH_STORAGE_KEY); } catch (e) {}
      try { sessionStorage.removeItem(AUTH_STORAGE_KEY); } catch (e) {}
    }

    function mostrarErrorAuth(msg) {
      const btn = document.getElementById('btn_google_login_gate');
      const errBox = document.getElementById('google_auth_error');
      if (btn) {
        btn.disabled = false;
        btn.classList.remove('is-loading');
      }
      if (authPendingTimer) {
        clearTimeout(authPendingTimer);
        authPendingTimer = null;
      }
      if (errBox) {
        errBox.textContent = msg;
        errBox.style.display = 'block';
      }
    }

    function enviarTokenAShiny(accessToken, expiresIn, silent) {
      const payload = {
        access_token: accessToken,
        expires_in: expiresIn || 3600,
        silent: !!silent,
        ts: Date.now()
      };
      const shinyConectado = window.Shiny &&
        typeof Shiny.setInputValue === 'function' &&
        (!Shiny.shinyapp || typeof Shiny.shinyapp.isConnected !== 'function' || Shiny.shinyapp.isConnected());

      if (shinyConectado) {
        pendingAuthPayload = null;
        Shiny.setInputValue('google_oauth_token_payload', payload, { priority: 'event' });
      } else {
        pendingAuthPayload = payload;
      }
    }

    function obtenerTokenClient() {
      const cfg = window.CONTEO_GOOGLE_AUTH || {};
      if (!cfg.clientId) return null;
      if (!window.google || !window.google.accounts || !window.google.accounts.oauth2) return null;

      if (!googleTokenClient) {
        googleTokenClient = window.google.accounts.oauth2.initTokenClient({
          client_id: cfg.clientId,
          scope: 'https://www.googleapis.com/auth/drive email profile openid',
          hd: cfg.domain || 'acpagro.com',
          callback: function(resp) {
            if (!resp || resp.error || !resp.access_token) {
              const detalle = resp && (resp.error_description || resp.error) ? (' [' + (resp.error_description || resp.error) + ']') : '';
              const msg = (resp && resp.error === 'access_denied')
                ? 'Inicio de sesión cancelado. Debes autorizar el acceso con tu cuenta @acpagro.com.'
                : ('No se pudo completar el inicio de sesión con Google.' + detalle);
              mostrarErrorAuth(msg);
              return;
            }
            const expiresIn = Number(resp.expires_in) || 3500;
            guardarAuthStorage(resp.access_token, Date.now() + (expiresIn * 1000));
            enviarTokenAShiny(resp.access_token, expiresIn, false);
            if (authPendingTimer) clearTimeout(authPendingTimer);
            authPendingTimer = setTimeout(function() {
              const gate = document.getElementById('google_auth_gate');
              if (gate && !gate.classList.contains('is-authenticated')) {
                mostrarErrorAuth('El servidor tardó demasiado en validar la sesión. Revisa la consola de RStudio o recarga con Ctrl+F5.');
              }
            }, 15000);
          },
          error_callback: function(err) {
            if (err && err.type === 'popup_closed') {
              const btn = document.getElementById('btn_google_login_gate');
              if (btn) { btn.disabled = false; btn.classList.remove('is-loading'); }
              return;
            }
            const tipo = err && err.type ? (' (' + err.type + ')') : '';
            mostrarErrorAuth('No se pudo abrir la ventana de Google' + tipo + '. Verifica si tu navegador bloqueó ventanas emergentes.');
          }
        });
      }
      return googleTokenClient;
    }

    window.iniciarLoginGoogleACP = function(forceSelect) {
      const btn = document.getElementById('btn_google_login_gate');
      const errBox = document.getElementById('google_auth_error');
      if (errBox) { errBox.textContent = ''; errBox.style.display = 'none'; }

      function ejecutarSolicitudToken(intentosRestantes) {
        try {
          const client = obtenerTokenClient();
          if (!client) {
            if (intentosRestantes > 0) {
              if (btn) {
                btn.disabled = true;
                btn.classList.add('is-loading');
              }
              setTimeout(function() { ejecutarSolicitudToken(intentosRestantes - 1); }, 250);
              return;
            }
            const msg = 'El servicio de Google aún no termina de cargar (verifica conexión a accounts.google.com) e intenta nuevamente.';
            mostrarErrorAuth(msg);
            showSonnerToast({ type: 'info', title: 'Cargando Google', description: msg });
            return;
          }
          if (btn) {
            btn.disabled = true;
            btn.classList.add('is-loading');
          }
          client.requestAccessToken({ prompt: forceSelect ? 'select_account' : '' });
        } catch (e) {
          mostrarErrorAuth('Error al iniciar Google OAuth: ' + (e && e.message ? e.message : String(e)));
        }
      }

      ejecutarSolicitudToken(16);
    };

    window.cerrarSesionGoogleACP = function() {
      const parsed = leerAuthStorage();
      const savedToken = parsed && parsed.token ? parsed.token : null;
      limpiarAuthStorage();

      if (savedToken && window.google && window.google.accounts && window.google.accounts.oauth2) {
        try { window.google.accounts.oauth2.revoke(savedToken, function() {}); } catch (e) {}
      }

      const gate = document.getElementById('google_auth_gate');
      if (gate) {
        gate.classList.remove('is-authenticated');
        gate.style.removeProperty('display');
      }

      if (window.Shiny && typeof Shiny.setInputValue === 'function') {
        Shiny.setInputValue('google_oauth_logout', Date.now(), { priority: 'event' });
      }
    };

    // Restaurar sesión corporativa vigente al conectar Shiny (entra automáticamente si el token sigue activo)
    $(document).on('shiny:connected', function() {
      registrarCustomHandlersShiny();
      if (pendingAuthPayload) {
        const p = pendingAuthPayload;
        pendingAuthPayload = null;
        Shiny.setInputValue('google_oauth_token_payload', p, { priority: 'event' });
        return;
      }
      const parsed = leerAuthStorage();
      if (parsed && parsed.token) {
        const remainingSec = Math.floor(((parsed.expiresAt || 0) - Date.now()) / 1000);
        if (remainingSec > 90) {
          enviarTokenAShiny(parsed.token, remainingSec, true);
        } else {
          limpiarAuthStorage();
        }
      }
    });
  }

  // Exportar reporte visual de errores como imagen PNG (descarga o portapapeles)
  window.exportarErroresComoImagen = function(elementId, filename, copiarPortapapeles) {
    const el = document.getElementById(elementId);
    if (!el) return;
    if (typeof window.html2canvas !== 'function') {
      alert('No se cargó html2canvas. Recarga la página e inténtalo nuevamente.');
      return;
    }

    const prevOverflow = el.style.overflow;
    const prevMaxH = el.style.maxHeight;
    const parentEl = el.parentElement;
    const prevParentOverflow = parentEl ? parentEl.style.overflow : '';
    const prevParentMaxH = parentEl ? parentEl.style.maxHeight : '';
    el.style.overflow = 'visible';
    el.style.maxHeight = 'none';
    if (parentEl) {
      parentEl.style.overflow = 'visible';
      parentEl.style.maxHeight = 'none';
    }

    const captureW = Math.max(el.scrollWidth, el.offsetWidth);
    const captureH = Math.max(el.scrollHeight, el.offsetHeight);

    const restoreStyles = function() {
      el.style.overflow = prevOverflow;
      el.style.maxHeight = prevMaxH;
      if (parentEl) {
        parentEl.style.overflow = prevParentOverflow;
        parentEl.style.maxHeight = prevParentMaxH;
      }
    };

    window.html2canvas(el, {
      scale: 2,
      useCORS: true,
      allowTaint: true,
      backgroundColor: '#ffffff',
      logging: false,
      width: captureW,
      height: captureH,
      windowWidth: Math.max(captureW + 80, 1200)
    }).then(function(canvas) {
      restoreStyles();

      if (copiarPortapapeles && navigator.clipboard && window.ClipboardItem) {
        canvas.toBlob(function(blob) {
          if (!blob) return;
          const item = new ClipboardItem({ 'image/png': blob });
          navigator.clipboard.write([item]).then(function() {
            if (typeof window.showSonnerToast === 'function') {
              window.showSonnerToast({ type: 'success', title: 'Imagen copiada', description: 'Lista para pegar (Ctrl+V) en WhatsApp, Teams o correo.' });
            }
          }).catch(function() {
            const link = document.createElement('a');
            link.download = filename || 'reporte_errores.png';
            link.href = canvas.toDataURL('image/png');
            link.click();
          });
        }, 'image/png');
      } else {
        const link = document.createElement('a');
        link.download = filename || 'reporte_errores.png';
        link.href = canvas.toDataURL('image/png');
        link.click();
        if (typeof window.showSonnerToast === 'function') {
          window.showSonnerToast({ type: 'success', title: 'Imagen descargada', description: filename || 'reporte_errores.png' });
        }
      }
    }).catch(function(err) {
      restoreStyles();
      console.error('Error exportando imagen:', err);
      alert('No se pudo generar la imagen: ' + (err && err.message ? err.message : err));
    });
  };

})();
