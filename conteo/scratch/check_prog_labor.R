source('d:/ACP/conteo/programaciones_engine.R')
prog <- cargar_o_sincronizar_programaciones()
cat('Labor values in programaciones:\n')
print(table(prog$Labor))
