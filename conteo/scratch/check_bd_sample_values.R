library(readxl)

test_file <- "G:/Unidades compartidas/Compartido Proyecciones/3.- Arándano/Campaña 26-27/Conteo de Fruta/Conteo_de_Fruta_test.xlsx"
df_bd <- read_excel(test_file, sheet = "BD", n_max = 500)

cat("Distinct values of 'Dia' in BD:\n")
print(table(df_bd$Dia, useNA = "always"))

cat("Distinct values of 'Año' in BD:\n")
print(table(df_bd$Año, useNA = "always"))

cat("Distinct values of 'Semana' (last 10):\n")
print(tail(unique(df_bd$Semana), 10))

cat("Distinct values of 'ESTADO':\n")
print(table(df_bd$ESTADO, useNA = "always"))

cat("Sample rows of MFLORES and MFASES:\n")
print(head(df_bd[, c("Tipo de Evaluación", "Muestra", "MFLORES", "MFASES", "CONCATENAR", "TOTAL ORGANOS", "Total plantas")], 10))
