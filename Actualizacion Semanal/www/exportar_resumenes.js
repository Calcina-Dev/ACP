// ==============================================================================
// SISTEMA DE EXPORTACIÓN DE RESÚMENES A IMAGEN (HTML2CANVAS) - AGRÍCOLA CERRO PRIETO
// ==============================================================================

(function() {
  "use strict";

  function mostrarToastExportacion(mensaje, tipo) {
    var toast = document.getElementById("toast_export_imagen");
    if (!toast) {
      toast = document.createElement("div");
      toast.id = "toast_export_imagen";
      toast.style.position = "fixed";
      toast.style.bottom = "24px";
      toast.style.right = "24px";
      toast.style.padding = "12px 22px";
      toast.style.borderRadius = "12px";
      toast.style.boxShadow = "0 8px 24px rgba(0,0,0,0.18)";
      toast.style.zIndex = "999999";
      toast.style.fontFamily = "-apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, sans-serif";
      toast.style.fontSize = "13.5px";
      toast.style.fontWeight = "600";
      toast.style.display = "flex";
      toast.style.alignItems = "center";
      toast.style.gap = "10px";
      toast.style.transition = "all 0.3s cubic-bezier(0.16, 1, 0.3, 1)";
      document.body.appendChild(toast);
    }
    
    if (tipo === "loading") {
      toast.style.background = "#1C1C1E";
      toast.style.color = "#FFFFFF";
      toast.innerHTML = '<span style="font-size:16px;">⏳</span> <span>' + mensaje + '</span>';
    } else if (tipo === "success") {
      toast.style.background = "#15803D";
      toast.style.color = "#FFFFFF";
      toast.innerHTML = '<span style="font-size:16px;">✅</span> <span>' + mensaje + '</span>';
      setTimeout(function() {
        if (toast) toast.style.opacity = "0";
        setTimeout(function() { if (toast && toast.parentNode) toast.parentNode.removeChild(toast); }, 300);
      }, 3500);
    } else if (tipo === "error") {
      toast.style.background = "#DC2626";
      toast.style.color = "#FFFFFF";
      toast.innerHTML = '<span style="font-size:16px;">⚠️</span> <span>' + mensaje + '</span>';
      setTimeout(function() {
        if (toast) toast.style.opacity = "0";
        setTimeout(function() { if (toast && toast.parentNode) toast.parentNode.removeChild(toast); }, 4000);
      }, 4000);
    }
    toast.style.opacity = "1";
    toast.style.transform = "translateY(0)";
  }

  function descargarCanvasPNG(canvas, filename) {
    if (!canvas) {
      console.error("[ACP Export] Canvas no válido para descarga");
      return;
    }
    try {
      if (canvas.toBlob) {
        canvas.toBlob(function(blob) {
          if (!blob) {
            fallbackDataUrl(canvas, filename);
            return;
          }
          var url = URL.createObjectURL(blob);
          var link = document.createElement("a");
          link.download = filename;
          link.href = url;
          document.body.appendChild(link);
          link.click();
          setTimeout(function() {
            if (link.parentNode) link.parentNode.removeChild(link);
            URL.revokeObjectURL(url);
          }, 2000);
        }, "image/png");
      } else {
        fallbackDataUrl(canvas, filename);
      }
    } catch(e) {
      console.warn("[ACP Export] toBlob falló, usando fallback dataURL:", e);
      fallbackDataUrl(canvas, filename);
    }
  }

  function fallbackDataUrl(canvas, filename) {
    try {
      var link = document.createElement("a");
      link.download = filename;
      link.href = canvas.toDataURL("image/png");
      document.body.appendChild(link);
      link.click();
      setTimeout(function() {
        if (link.parentNode) link.parentNode.removeChild(link);
      }, 1000);
    } catch(err) {
      console.error("[ACP Export] Error fatal al descargar imagen:", err);
    }
  }

  function capturarElemento(elemId) {
    return new Promise(function(resolve, reject) {
      var el = document.getElementById(elemId);
      if (!el) {
        console.error("[ACP Export] Elemento " + elemId + " no encontrado en el DOM");
        return reject(new Error("Elemento " + elemId + " no encontrado"));
      }

      // Asegurar que el contenedor tenga amplitud óptima para que todas las columnas
      // queden perfectamente extendidas con tipografía 15px sin apiñamientos
      var prevMinWidth = el.style.minWidth;
      var anchoTarget = Math.max(el.scrollWidth, el.offsetWidth, 1040);
      el.style.minWidth = anchoTarget + "px";

      var opt = {
        scale: 2,
        useCORS: true,
        allowTaint: true,
        backgroundColor: "#FFFFFF",
        logging: false
      };

      html2canvas(el, opt)
        .then(function(canvas) {
          el.style.minWidth = prevMinWidth;
          resolve(canvas);
        })
        .catch(function(err) {
          el.style.minWidth = prevMinWidth;
          console.error("[ACP Export] html2canvas error:", err);
          reject(err);
        });
    });
  }

  function stitchCanvases(canvases, titulo, subtitulo) {
    if (!canvases || canvases.length === 0) return null;
    
    var validCanvases = canvases.filter(function(c) { return c && c.width > 0 && c.height > 0; });
    if (validCanvases.length === 0) return null;
    
    var pad = 40;
    var headerH = 140;
    var maxWidth = 0;
    var totalHeight = headerH;
    
    validCanvases.forEach(function(c) {
      if (c.width > maxWidth) maxWidth = c.width;
      totalHeight += c.height + pad;
    });
    
    var master = document.createElement("canvas");
    master.width = maxWidth + (pad * 2);
    master.height = totalHeight + pad;
    var ctx = master.getContext("2d");
    
    // Fondo general ejecutivo
    ctx.fillStyle = "#F8FAFC";
    ctx.fillRect(0, 0, master.width, master.height);
    
    // Membrete Superior
    ctx.fillStyle = "#FFFFFF";
    ctx.fillRect(pad, pad, maxWidth, 90);
    
    ctx.strokeStyle = "#E2E8F0";
    ctx.lineWidth = 1;
    ctx.strokeRect(pad, pad, maxWidth, 90);
    
    // Franja azul corporativa decorativa
    ctx.fillStyle = "#4674B9";
    ctx.fillRect(pad, pad, 6, 90);
    
    // Título y Subtítulo
    ctx.fillStyle = "#0F172A";
    ctx.font = "bold 28px -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, sans-serif";
    ctx.fillText(titulo || "AGRÍCOLA CERRO PRIETO · RESUMEN DE COSECHA", pad + 24, pad + 40);
    
    ctx.fillStyle = "#64748B";
    ctx.font = "600 16px -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, sans-serif";
    ctx.fillText(subtitulo || "Reporte Semanal Consolidado", pad + 24, pad + 70);
    
    // Dibujar cada canvas centrado verticalmente
    var currentY = headerH + 20;
    validCanvases.forEach(function(c) {
      var x = pad + (maxWidth - c.width) / 2;
      ctx.drawImage(c, x, currentY);
      currentY += c.height + pad;
    });
    
    return master;
  }

  // Exportar solo la vista actualmente activa
  window.exportarImagenActual = function() {
    if (typeof html2canvas === "undefined") {
      alert("La biblioteca de captura se está inicializando. Por favor intenta de nuevo en unos segundos.");
      return;
    }
    
    var forma = $('input[name="switch_forma_resumen"]:checked').val() || "variedad";
    var elemId = "contenedor_resumen_variedad";
    var nombreForma = "Por_Variedad";
    
    if (forma === "modulo_variedad") {
      elemId = "contenedor_resumen_modulo_variedad";
      nombreForma = "Por_Modulo_y_Variedad";
    } else if (forma === "programa") {
      elemId = "contenedor_resumen_programa";
      nombreForma = "Distribucion_Comercial";
    }
    
    var sem = $("#filtro_semana").val() || "Sem";
    var camp = $("#filtro_campana").val() || "2026";
    var fechaStr = new Date().toISOString().slice(0, 10);
    var filename = "ACP_Resumen_" + nombreForma + "_Semana_" + sem + "_" + camp + "_" + fechaStr + ".png";
    
    mostrarToastExportacion("Generando imagen de alta resolución...", "loading");
    
    capturarElemento(elemId).then(function(canvas) {
      descargarCanvasPNG(canvas, filename);
      mostrarToastExportacion("Resumen exportado exitosamente", "success");
    }).catch(function(err) {
      console.error("[ACP Export] Error al exportar vista actual:", err);
      mostrarToastExportacion("Error al generar la imagen", "error");
    });
  };

  // Exportar todos los resúmenes secuencialmente
  window.exportarTodosLosResumenes = function(modo) {
    if (typeof html2canvas === "undefined") {
      alert("La biblioteca de captura se está inicializando. Por favor intenta de nuevo en unos segundos.");
      return;
    }
    
    // Cerrar modal de selección de forma limpia
    try {
      $(".modal").modal("hide");
      $(".modal-backdrop").remove();
      $("body").removeClass("modal-open").css("padding-right", "");
    } catch(mErr) {
      console.warn("Aviso al cerrar modal:", mErr);
    }
    
    mostrarToastExportacion("Procesando todos los resúmenes en alta resolución...", "loading");
    
    var initialRadio = $('input[name="switch_forma_resumen"]:checked').val() || "variedad";
    var sem = $("#filtro_semana").val() || "Sem";
    var camp = $("#filtro_campana").val() || "2026";
    var fechaStr = new Date().toISOString().slice(0, 10);
    
    function cambiarForma(val) {
      return new Promise(function(resolve) {
        $('input[name="switch_forma_resumen"][value="' + val + '"]').prop("checked", true).trigger("change");
        if (window.Shiny && Shiny.setInputValue) {
          Shiny.setInputValue("switch_forma_resumen", val);
        }
        setTimeout(resolve, 550);
      });
    }

    var c1 = null;
    var c2 = null;
    var c3 = null;

    cambiarForma("variedad")
      .then(function() {
        return capturarElemento("contenedor_resumen_variedad");
      })
      .then(function(canvas1) {
        c1 = canvas1;
        return cambiarForma("modulo_variedad");
      })
      .then(function() {
        return capturarElemento("contenedor_resumen_modulo_variedad");
      })
      .then(function(canvas2) {
        c2 = canvas2;
        return cambiarForma("programa");
      })
      .then(function() {
        return capturarElemento("contenedor_resumen_programa");
      })
      .then(function(canvas3) {
        c3 = canvas3;
        
        // Restaurar pestaña que el usuario estaba viendo
        cambiarForma(initialRadio);
        
        // Descargas individuales si corresponde
        if (modo === "individuales" || modo === "todo") {
          descargarCanvasPNG(c1, "ACP_Resumen_1_Por_Variedad_Semana_" + sem + "_" + camp + "_" + fechaStr + ".png");
          setTimeout(function() {
            descargarCanvasPNG(c2, "ACP_Resumen_2_Por_Modulo_Variedad_Semana_" + sem + "_" + camp + "_" + fechaStr + ".png");
          }, 350);
          setTimeout(function() {
            descargarCanvasPNG(c3, "ACP_Resumen_3_Distribucion_Comercial_Semana_" + sem + "_" + camp + "_" + fechaStr + ".png");
          }, 700);
        }
        
        // Descarga de reporte consolidado si corresponde
        if (modo === "consolidado" || modo === "todo") {
          var subT = "Campaña " + camp + " • Semana " + sem + " • Generado: " + new Date().toLocaleString();
          var masterCanvas = stitchCanvases([c1, c2, c3], "AGRÍCOLA CERRO PRIETO · REPORTE EJECUTIVO DE RESÚMENES", subT);
          if (masterCanvas) {
            var delayConsolidado = (modo === "todo" ? 1100 : 100);
            setTimeout(function() {
              descargarCanvasPNG(masterCanvas, "ACP_Reporte_Consolidado_Semana_" + sem + "_" + camp + "_" + fechaStr + ".png");
            }, delayConsolidado);
          }
        }
        
        mostrarToastExportacion("¡Resúmenes exportados con éxito!", "success");
      })
      .catch(function(err) {
        console.error("[ACP Export] Error en proceso de exportación completa:", err);
        cambiarForma(initialRadio);
        mostrarToastExportacion("Error al generar las imágenes", "error");
      });
  };

  // Event Listeners con delegación
  $(document).on("click", "#btn_exportar_imagen_actual", function(e) {
    e.preventDefault();
    window.exportarImagenActual();
  });

  $(document).on("click", "#btn_run_export_consolidado", function(e) {
    e.preventDefault();
    window.exportarTodosLosResumenes("consolidado");
  });

  $(document).on("click", "#btn_run_export_individuales", function(e) {
    e.preventDefault();
    window.exportarTodosLosResumenes("individuales");
  });

  $(document).on("click", "#btn_run_export_todo", function(e) {
    e.preventDefault();
    window.exportarTodosLosResumenes("todo");
  });


  // ==========================================================================
  // EXPORTAR REPORTE COMPARATIVO: TABLA RESUMEN ESCENARIOS, GRÁFICO Y DETALLE
  // DISTRIBUCIÓN EJECUTIVA: FILA SUPERIOR 2 COLUMNAS + TABLA CONSOLIDADA INFERIOR
  // ==========================================================================
  window.exportarImagenComparativo = function() {
    if (typeof html2canvas === 'undefined') {
      alert('La biblioteca de captura se está inicializando. Por favor intenta de nuevo en unos segundos.');
      return;
    }

    var kpiEl = document.getElementById('ui_comparativo_kpis');
    var chartCard = document.getElementById('card_comparativo_grafico');
    var tableCard = document.getElementById('card_comparativo_tabla');
    var gd = document.getElementById('grafico_comparativo');

    if (!chartCard || !tableCard) {
      console.error('[ACP Export] Elementos de comparativo no encontrados en el DOM');
      return;
    }

    mostrarToastExportacion('Generando reporte comparativo (distribución ejecutiva) en alta resolución...', 'loading');

    var sem = $('#filtro_semana').val() || 'Sem';
    var camp = $('#filtro_campana').val() || '2026';
    var fechaStr = new Date().toLocaleDateString('es-PE');
    var filename = 'ACP_Comparativo_Auditoria_Semana_' + sem + '_' + camp + '_' + new Date().toISOString().slice(0, 10) + '.png';

    // Determinar dimensión activa de agrupamiento
    var chartTitleText = chartCard.querySelector('h4') ? chartCard.querySelector('h4').textContent : '';
    var matchDim = chartTitleText.match(/POR\s+([A-Za-zÁÉÍÓÚáéíóúñÑ\s]+)/i);
    var dimNombre = matchDim ? matchDim[1].trim() : 'Breeder';

    // Amplitud base para el reporte completo (1400px o el ancho real de la tabla)
    var tableInner = tableCard.querySelector('.dataTables_wrapper') || tableCard.querySelector('table') || tableCard;
    var targetContentW = Math.max(chartCard.scrollWidth, tableCard.scrollWidth, tableInner.scrollWidth, 1400);

    var gap = 24;
    var leftW = Math.round((targetContentW - gap) * 0.48);
    var rightW = targetContentW - gap - leftW;
    var bottomW = targetContentW;

    function extraerDatosKpis() {
      if (!kpiEl) return [];
      var cards = kpiEl.querySelectorAll('.kpi-card');
      if (!cards || cards.length === 0) return [];

      var rows = [];
      cards.forEach(function(c) {
        var labelEl = c.querySelector('.kpi-label');
        var valEl = c.querySelector('.kpi-value');
        var badgeEl = c.querySelector('.kpi-badge');

        var dot = labelEl ? labelEl.querySelector('span') : null;
        var color = dot ? (dot.style.backgroundColor || dot.style.background || '#4F46E5') : '#4F46E5';
        var nombre = labelEl ? labelEl.textContent.trim() : 'Escenario';

        var kg = valEl ? valEl.textContent.trim() : '0';
        var cleanKg = kg.replace(/\s*kg/i, '').trim();

        var fullText = c.textContent || '';

        // Extraer Delta vs Real
        var deltaMatch = fullText.match(/Δ\s*vs\s*Real:\s*([+-]?[\d,]+(\.\d+)?\s*(kg)?)/i);
        var deltaTxt = deltaMatch ? deltaMatch[1] : (badgeEl ? badgeEl.textContent.trim() : '-');
        var cleanDelta = deltaTxt.replace(/\s*kg/i, '').trim();

        // Extraer % s/ Escenario
        var escMatch = fullText.match(/s\/\s*Esc:\s*([+-]?\d+(\.\d+)?%)/i);
        var pctEsc = escMatch ? escMatch[1] : '-';

        // Extraer % s/ Real SAP
        var realMatch = fullText.match(/s\/\s*Real:\s*([+-]?\d+(\.\d+)?%)/i);
        var pctReal = realMatch ? realMatch[1] : '-';

        var esRealSAP = nombre.toLowerCase().includes('real sap') || fullText.includes('Báscula Oficial');

        if (esRealSAP) {
          cleanDelta = '—';
          pctEsc = '—';
          pctReal = '0,0%';
        }

        rows.push({
          nombre: nombre,
          color: color,
          kg: cleanKg,
          delta: cleanDelta,
          pctEsc: pctEsc,
          pctReal: pctReal,
          esRealSAP: esRealSAP
        });
      });

      return rows;
    }

    function construirTablaResumenHTML(rows, targetW, minH) {
      var lastScenario = null;
      for (var i = rows.length - 1; i >= 0; i--) {
        if (!rows[i].esRealSAP) {
          lastScenario = rows[i];
          break;
        }
      }

      var headline = 'Consolidado semanal de auditoría de escenarios';
      if (lastScenario) {
        var pct = (lastScenario.pctReal && lastScenario.pctReal !== '-' && lastScenario.pctReal !== '—') ? lastScenario.pctReal.replace('+', '').trim() : '';
        if (pct) {
          headline = 'La revisión de ' + lastScenario.nombre + ' queda a ' + pct + ' del real';
        } else {
          headline = 'Auditoría de ' + lastScenario.nombre + ' frente al Real SAP';
        }
      }

      var trs = '';
      rows.forEach(function(r) {
        if (r.esRealSAP) return;

        var deltaColor = '#475569';
        if (r.delta && r.delta !== '-' && r.delta !== '—') {
          deltaColor = r.delta.includes('-') ? '#DC2626' : '#15803D';
        }

        var pctEscColor = '#475569';
        if (r.pctEsc && r.pctEsc !== '-' && r.pctEsc !== '—') {
          pctEscColor = r.pctEsc.includes('-') ? '#DC2626' : '#15803D';
        }

        var pctRealColor = '#475569';
        if (r.pctReal && r.pctReal !== '-' && r.pctReal !== '—') {
          pctRealColor = r.pctReal.includes('-') ? '#DC2626' : '#15803D';
        }

        trs += '<tr style="border-bottom: 1px solid #F1F5F9;">' +
          '<td style="padding: 10px 8px; font-weight: 700; color: #1E293B; font-size: 13.5px; text-align: left;">' +
            '<span style="display: inline-block; width: 10px; height: 10px; border-radius: 2px; background: ' + r.color + '; margin-right: 8px; vertical-align: middle; box-shadow: 0 0 0 1px rgba(0,0,0,0.08);"></span>' +
            '<span style="vertical-align: middle;">' + r.nombre + '</span>' +
          '</td>' +
          '<td style="padding: 10px 8px; text-align: right; font-weight: 500; color: #475569; font-size: 14px; font-variant-numeric: tabular-nums;">' + r.kg + '</td>' +
          '<td style="padding: 10px 8px; text-align: right; font-weight: 500; color: #64748B; font-size: 13px; font-variant-numeric: tabular-nums;">' + r.delta + '</td>' +
          '<td style="padding: 10px 6px; text-align: right; font-weight: 500; color: #64748B; font-size: 12.5px; font-variant-numeric: tabular-nums;">' + r.pctEsc + '</td>' +
          '<td style="padding: 10px 6px; text-align: right; font-weight: 500; color: #64748B; font-size: 12.5px; font-variant-numeric: tabular-nums;">' + r.pctReal + '</td>' +
        '</tr>';
      });
      var rowReal = rows.find(function(r) { return r.esRealSAP; });
      if (rowReal) {
        trs += '<tr style="background: #F0FDF4; border-top: 1.5px solid #86EFAC; border-bottom: 1.5px solid #86EFAC;">' +
          '<td style="padding: 11px 8px; font-weight: 800; color: #15803D; font-size: 13.5px; text-align: left;">' +
            '<span style="display: inline-block; width: 10px; height: 10px; border-radius: 2px; background: #10B981; margin-right: 8px; vertical-align: middle;"></span>' +
            '<span style="vertical-align: middle;">Cosecha Real SAP</span>' +
          '</td>' +
          '<td style="padding: 11px 8px; text-align: right; font-weight: 900; color: #15803D; font-size: 14.5px; font-variant-numeric: tabular-nums;">' + rowReal.kg + '</td>' +
          '<td style="padding: 11px 8px; text-align: right; font-weight: 700; color: #15803D; font-size: 13px;">—</td>' +
          '<td style="padding: 11px 6px; text-align: right; font-weight: 700; color: #15803D; font-size: 13px;">—</td>' +
          '<td style="padding: 11px 6px; text-align: right; font-weight: 900; color: #15803D; font-size: 12.5px; font-variant-numeric: tabular-nums;">0,0%</td>' +
        '</tr>';
      }

      var minHStyle = minH ? ('min-height: ' + minH + 'px;') : '';

      return '' +
        '<div id="temp_card_resumen_export" style="width: ' + targetW + 'px; box-sizing: border-box; background: #FFFFFF; border-radius: 14px; padding: 20px 22px; border: 1px solid rgba(0, 0, 0, 0.06); box-shadow: 0 1px 3px rgba(0,0,0,0.02); font-family: -apple-system, BlinkMacSystemFont, \'Segoe UI\', Roboto, sans-serif; ' + minHStyle + ' display: flex; flex-direction: column; justify-content: space-between;">' +
          '<div>' +
            '<div style="margin-bottom: 14px;">' +
              '<div style="font-size: 11px; font-weight: 800; color: #64748B; text-transform: uppercase; letter-spacing: 0.05em; margin-bottom: 4px;">TABLA RESUMEN POR ESCENARIO</div>' +
              '<div style="font-size: 17.5px; font-weight: 800; color: #0F172A; line-height: 1.25;">' + headline + '</div>' +
            '</div>' +
            '<table style="width: 100%; border-collapse: collapse; font-size: 13px;">' +
              '<thead>' +
                '<tr style="border-bottom: 1.5px solid #E2E8F0; text-transform: uppercase; font-size: 11px; font-weight: 800; color: #64748B; letter-spacing: 0.4px;">' +
                  '<th style="padding: 9px 8px; text-align: left; width: 33%;">Escenario</th>' +
                  '<th style="padding: 9px 8px; text-align: right; width: 21%;">Cosecha (kg)</th>' +
                  '<th style="padding: 9px 8px; text-align: right; width: 22%;">Δ vs. real (kg)</th>' +
                  '<th style="padding: 9px 6px; text-align: right; width: 12%;">% s/escenario</th>' +
                  '<th style="padding: 9px 6px; text-align: right; width: 12%;">% s/real SAP</th>' +
                '</tr>' +
              '</thead>' +
              '<tbody>' +
                trs +
              '</tbody>' +
            '</table>' +
          '</div>' +
          '<div style="margin-top: 12px; padding-top: 10px; border-top: 1px solid #F1F5F9; font-size: 11px; color: #94A3B8; line-height: 1.4;">' +
            '<div>Se conserva la convención de signos: Δ = real – escenario.</div>' +
            '<div>Cada porcentaje mantiene el denominador de su encabezado.</div>' +
          '</div>' +
        '</div>';
    }

    function capturarTablaResumenEscenarios(targetW, minH) {
      return new Promise(function(resolve) {
        var rows = extraerDatosKpis();
        if (!rows || rows.length === 0) {
          console.warn('[ACP Export] Sin datos de escenarios para tabla resumen, omitiendo');
          return resolve(null);
        }

        var html = construirTablaResumenHTML(rows, targetW, minH);
        var wrapper = document.createElement('div');
        wrapper.id = 'temp_wrapper_resumen_export';
        wrapper.style.position = 'fixed';
        wrapper.style.left = '-9999px';
        wrapper.style.top = '0';
        wrapper.style.zIndex = '-9999';
        wrapper.innerHTML = html;
        document.body.appendChild(wrapper);

        var cardElem = wrapper.firstElementChild;

        html2canvas(cardElem, {
          scale: 2,
          useCORS: true,
          allowTaint: true,
          backgroundColor: '#FFFFFF',
          logging: false
        }).then(function(canvas) {
          if (wrapper.parentNode) wrapper.parentNode.removeChild(wrapper);
          resolve(canvas);
        }).catch(function(err) {
          if (wrapper.parentNode) wrapper.parentNode.removeChild(wrapper);
          console.warn('[ACP Export] Error capturando tabla resumen escenarios:', err);
          resolve(null);
        });
      });
    }

    function capturarGrafico(targetW) {
      return new Promise(function(resolve) {
        if (window.Plotly && gd && gd.data) {
          Plotly.toImage(gd, { format: 'png', width: targetW - 44, height: 350, scale: 2 })
            .then(function(dataUrl) {
              var img = new Image();
              img.src = dataUrl;
              img.onload = function() {
                var prevDisplay = gd.style.display;
                gd.style.display = 'none';
                img.id = 'temp_plotly_export_img';
                img.style.width = '100%';
                img.style.display = 'block';
                img.style.borderRadius = '8px';
                chartCard.appendChild(img);

                var prevWidth = chartCard.style.width;
                var prevBoxSizing = chartCard.style.boxSizing;
                chartCard.style.width = targetW + 'px';
                chartCard.style.boxSizing = 'border-box';

                html2canvas(chartCard, {
                  scale: 2,
                  useCORS: true,
                  allowTaint: true,
                  backgroundColor: '#FFFFFF',
                  logging: false
                }).then(function(canvas) {
                  if (img.parentNode) img.parentNode.removeChild(img);
                  gd.style.display = prevDisplay;
                  chartCard.style.width = prevWidth;
                  chartCard.style.boxSizing = prevBoxSizing;
                  resolve(canvas);
                }).catch(function(err) {
                  if (img.parentNode) img.parentNode.removeChild(img);
                  gd.style.display = prevDisplay;
                  chartCard.style.width = prevWidth;
                  chartCard.style.boxSizing = prevBoxSizing;
                  console.warn('[ACP Export] Fallback html2canvas en chartCard:', err);
                  resolve(null);
                });
              };
              img.onerror = function() {
                resolve(null);
              };
            })
            .catch(function(err) {
              console.warn('[ACP Export] Plotly.toImage falló, usando captura directa:', err);
              capturarElementoDirecto(chartCard, targetW).then(resolve);
            });
        } else {
          capturarElementoDirecto(chartCard, targetW).then(resolve);
        }
      });
    }

    function capturarTabla(targetW) {
      return new Promise(function(resolve) {
        var prevWidth = tableCard.style.width;
        var prevBoxSizing = tableCard.style.boxSizing;
        tableCard.style.width = targetW + 'px';
        tableCard.style.boxSizing = 'border-box';

        var scrollDiv = tableCard.querySelector('.dataTables_scrollBody') || tableCard.querySelector("[style*='overflow']");
        var prevOverflow = '';
        if (scrollDiv) {
          prevOverflow = scrollDiv.style.overflow;
          scrollDiv.style.overflow = 'visible';
        }

        var table = tableCard.querySelector('table');
        var prevTableWidth = '';
        if (table) {
          prevTableWidth = table.style.width;
          table.style.width = '100%';
        }

        html2canvas(tableCard, {
          scale: 2,
          useCORS: true,
          allowTaint: true,
          backgroundColor: '#FFFFFF',
          logging: false
        }).then(function(canvas) {
          tableCard.style.width = prevWidth;
          tableCard.style.boxSizing = prevBoxSizing;
          if (scrollDiv) scrollDiv.style.overflow = prevOverflow;
          if (table) table.style.width = prevTableWidth;
          resolve(canvas);
        }).catch(function(err) {
          tableCard.style.width = prevWidth;
          tableCard.style.boxSizing = prevBoxSizing;
          if (scrollDiv) scrollDiv.style.overflow = prevOverflow;
          if (table) table.style.width = prevTableWidth;
          console.error('[ACP Export] Error capturando tabla:', err);
          resolve(null);
        });
      });
    }

    function stitchComparativoDashboard(canvasResumen, canvasGrafico, canvasTabla, info) {
      if (!canvasTabla && !canvasGrafico && !canvasResumen) return null;

      var scale = 2;
      var pad = 44;
      var gap = 24;
      var headerH = 110;
      var footerH = 46;

      var targetContentW = info.targetContentW || 1400;
      var leftW = Math.round((targetContentW - gap) * 0.48);
      var rightW = targetContentW - gap - leftW;
      var bottomW = targetContentW;

      var hResumen = 0;
      if (canvasResumen && canvasResumen.width > 0) {
        hResumen = Math.round((canvasResumen.height / canvasResumen.width) * leftW);
      }
      var hGrafico = 0;
      if (canvasGrafico && canvasGrafico.width > 0) {
        hGrafico = Math.round((canvasGrafico.height / canvasGrafico.width) * rightW);
      }
      var row1H = Math.max(hResumen, hGrafico);

      var hTabla = 0;
      if (canvasTabla && canvasTabla.width > 0) {
        hTabla = Math.round((canvasTabla.height / canvasTabla.width) * bottomW);
      }

      var totalContentH = headerH + row1H + gap + hTabla + 28 + footerH;

      var master = document.createElement('canvas');
      master.width = (targetContentW + pad * 2) * scale;
      master.height = (totalContentH + pad * 2) * scale;
      var ctx = master.getContext('2d');
      ctx.scale(scale, scale);

      // 1. Executive Background (#F8FAFC)
      ctx.fillStyle = '#F8FAFC';
      ctx.fillRect(0, 0, targetContentW + pad * 2, totalContentH + pad * 2);

      // 2. Executive Header (Directly on canvas background)
      ctx.fillStyle = '#0D9488';
      ctx.font = '800 12px -apple-system, BlinkMacSystemFont, "Segoe UI", Roboto, sans-serif';
      ctx.fillText('AGRÍCOLA CERRO PRIETO · PROYECCIONES', pad, pad + 20);

      ctx.fillStyle = '#0F172A';
      ctx.font = 'bold 28px -apple-system, BlinkMacSystemFont, "Segoe UI", Roboto, sans-serif';
      ctx.fillText('Auditoría comparativa de cosecha', pad, pad + 54);

      ctx.fillStyle = '#64748B';
      ctx.font = '500 14.5px -apple-system, BlinkMacSystemFont, "Segoe UI", Roboto, sans-serif';
      ctx.fillText('Escenarios de revisión frente a cosecha real SAP', pad, pad + 78);

      // Top Right metadata
      ctx.textAlign = 'right';
      ctx.fillStyle = '#0F172A';
      ctx.font = 'bold 15px -apple-system, BlinkMacSystemFont, "Segoe UI", Roboto, sans-serif';
      ctx.fillText(info.semanaCampana || 'Semana 47 · Campaña 2026', pad + targetContentW, pad + 40);

      ctx.fillStyle = '#64748B';
      ctx.font = '500 13px -apple-system, BlinkMacSystemFont, "Segoe UI", Roboto, sans-serif';
      ctx.fillText(info.fechaAgrupado || 'Fecha · Agrupado: Breeder', pad + targetContentW, pad + 64);
      ctx.textAlign = 'left';

      // 3. Row 1: Left Card (Summary Table) & Right Card (Chart)
      var row1Y = pad + headerH;
      if (canvasResumen) {
        ctx.drawImage(canvasResumen, pad, row1Y, leftW, hResumen);
      }
      if (canvasGrafico) {
        ctx.drawImage(canvasGrafico, pad + leftW + gap, row1Y, rightW, hGrafico);
      }

      // 4. Row 2: Bottom Card (Consolidated Audit Table)
      var row2Y = row1Y + row1H + gap;
      if (canvasTabla) {
        ctx.drawImage(canvasTabla, pad, row2Y, bottomW, hTabla);
      }

      // 5. Executive Footer
      var footY = row2Y + hTabla + 28;
      ctx.strokeStyle = '#E2E8F0';
      ctx.lineWidth = 1;
      ctx.beginPath();
      ctx.moveTo(pad, footY - 14);
      ctx.lineTo(pad + targetContentW, footY - 14);
      ctx.stroke();

      ctx.fillStyle = '#64748B';
      ctx.font = '500 12px -apple-system, BlinkMacSystemFont, "Segoe UI", Roboto, sans-serif';
      ctx.fillText('Fuente: captura oficial · Cifras en kg · Auditoría semanal de escenarios frente a Cosecha Real SAP', pad, footY);

      ctx.textAlign = 'right';
      ctx.fillStyle = '#475569';
      ctx.font = '800 12px -apple-system, BlinkMacSystemFont, "Segoe UI", Roboto, sans-serif';
      ctx.fillText('AGRÍCOLA CERRO PRIETO', pad + targetContentW, footY);
      ctx.textAlign = 'left';

      return master;
    }

    // Step 1: Capture Chart first to determine its height
    capturarGrafico(rightW)
      .then(function(canvasGrafico) {
        var hGrafico = canvasGrafico ? Math.round((canvasGrafico.height / canvasGrafico.width) * rightW) : 410;
        
        // Step 2: Capture Summary Table matching the chart's height
        return capturarTablaResumenEscenarios(leftW, hGrafico).then(function(canvasTablaResumen) {
          // Step 3: Capture Audit Table
          return capturarTabla(bottomW).then(function(canvasTabla) {
            if (!canvasTablaResumen && !canvasGrafico && !canvasTabla) {
              mostrarToastExportacion('Error al generar la captura del comparativo', 'error');
              return;
            }

            var info = {
              targetContentW: targetContentW,
              semanaCampana: 'Semana ' + sem + ' · Campaña ' + camp,
              fechaAgrupado: fechaStr + ' · Agrupado: ' + dimNombre
            };

            var masterCanvas = stitchComparativoDashboard(canvasTablaResumen, canvasGrafico, canvasTabla, info);
            if (masterCanvas) {
              descargarCanvasPNG(masterCanvas, filename);
              mostrarToastExportacion('¡Comparativo exportado exitosamente!', 'success');
            } else {
              mostrarToastExportacion('Error al unir reporte comparativo', 'error');
            }
          });
        });
      })
      .catch(function(err) {
        console.error('[ACP Export] Error en proceso de exportación comparativo:', err);
        mostrarToastExportacion('Error al generar la imagen', 'error');
      });
  };
  $(document).on('click', '#btn_exportar_imagen_comparativo', function(e) {
    e.preventDefault();
    window.exportarImagenComparativo();
  });

})();