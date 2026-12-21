source('d:/ACP/conteo/programaciones_engine.R')
prog <- cargar_o_sincronizar_programaciones()
cat('Labor values:\n')
print(table(prog$data$Labor))
