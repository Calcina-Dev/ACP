tryCatch({
  source('d:/ACP/conteo/programaciones_engine.R')
  cat('Forzando reparsing y cache de conteo historico...\n')
  df <- cargar_o_sincronizar_conteo_historico(forzar_reparse = TRUE)
  cat('Hecho! Filas:', nrow(df), '\n')
  cat('Columnas:\n')
  print(names(df))
  cat('Evaluacion:\n')
  print(table(df[['Evaluación']]))
}, error = function(e) {
  cat('ERROR:', conditionMessage(e), '\n')
  traceback()
})
