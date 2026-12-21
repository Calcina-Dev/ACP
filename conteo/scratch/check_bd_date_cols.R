library(readxl)

test_file <- "G:/Unidades compartidas/Compartido Proyecciones/3.- Arándano/Campaña 26-27/Conteo de Fruta/Conteo_de_Fruta_test.xlsx"
df_bd <- read_excel(test_file, sheet = "BD", skip = 100200, n_max = 20)
names(df_bd) <- names(read_excel(test_file, sheet = "BD", n_max = 1))

print(df_bd[, c("Año", "Semana", "Dia", "Fecha", "Evaluación Fecha", "Fecha Subida", "DNI", "Nombres")])
