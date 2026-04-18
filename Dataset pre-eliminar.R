
# Librerias

library(tidyverse)
library(dplyr)
library(ggplot2)

# Pruebas Aprender 2023 desempeños en matematica

Aprender23M <- read_csv2(
  file = "2023 Base APRENDER - Censal - Primaria 6 grado - Agregada - Desempeños de Matematica(in).csv",
  locale = locale(encoding = "Latin1")
) 


#Limpiamos el dataset, seleccionando solo las variables que nos interesan para el análisis

Aprender23M_Limpio <- Aprender23M |>
  select(
    # Identificadores
    jurisdiccion,
    departamento,
    sector,
    ambito,
    
    # Tasa de asistencia (ap23 — selección única)
    asist_nunca_falto     = ap23_No_falté_nunca,
    asist_1a5             = `ap23_Entre_1_y_5_veces`,
    asist_6a9             = `ap23_Entre_6_y_9_veces`,
    asist_10a15           = `ap23_Entre_10_y_15_veces`,
    asist_16a20           = `ap23_Entre_16_y_20_veces`,
    asist_mas20           = `ap23_Más_de_20_veces`,
    
    # Desempeños de Matemática (cantidad de alumnos ponderados)
    desemp_debajo_basico  = `mdesemp_Por_debajo_del_nivel_básico`,
    desemp_basico         = `mdesemp_Básico`,
    desemp_satisfactorio  = `mdesemp_Satisfactorio`,
    desemp_avanzado       = `mdesemp_Avanzado`,
    
    # Nivel socioeconómico
    nse_bajo   = NSE_nivel_Bajo,
    nse_medio  = NSE_nivel_Medio,
    nse_alto   = NSE_nivel_Alto,
    
    # Nivel educativo de la madre
    ned_madre_primaria_inc  = Nivel_Ed_Madre_Primaria_incompleta,
    ned_madre_primaria_comp = Nivel_Ed_Madre_Primaria_completa,
    ned_madre_secund_inc    = Nivel_Ed_Madre_Secundaria_incompleta,
    ned_madre_secund_comp   = Nivel_Ed_Madre_Secundaria_completa,
    ned_madre_superior_inc  = Nivel_Ed_Madre_Terciario_universitario_posgrado_incompleto,
    ned_madre_superior_comp = Nivel_Ed_Madre_Terciario_universitario_posgrado_completo,
    
    # Motivos de inasistencia (ap24 — selección múltiple)
    falta_sin_quien_lleve   = ap24a_Selecciona,
    falta_salud_propia      = ap24b_Selecciona,
    falta_salud_familiar    = ap24c_Selecciona,
    falta_clima_transporte  = ap24d_Selecciona,
    falta_sin_ganas         = ap24e_Selecciona,
    falta_tareas_hogar      = ap24f_Selecciona,
    falta_cuidar_familiar   = ap24g_Selecciona,
    falta_trabajando        = ap24h_Selecciona,
    falta_periodo_menstrual = ap24i_Selecciona,
    falta_vacaciones        = ap24j_Selecciona,
    falta_otro              = ap24k_Selecciona
  )


# armado de vectores por regiones para comparar los desempeños de matemática con el nivel socioeconómico, la tasa de asistencia.

noa <- c(
  "Jujuy", "Salta", "Tucumán",
  "Santiago del Estero", "Catamarca", "La Rioja"
)

nea <- c(
  "Chaco", "Formosa", "Misiones", "Corrientes"
)

cuyo <- c(
  "Mendoza", "San Juan", "San Luis"
)

centro <- c(
  "Córdoba", "Santa Fe", "Entre Ríos",
  "La Pampa", "Buenos Aires"
)

Capital <- c(
  "Ciudad Autónoma de Buenos Aires"
)

patagonia <- c(
  "Neuquén", "Río Negro", "Chubut",
  "Santa Cruz",
  "Tierra del Fuego, Antártida e Islas del Atlántico Sur"
)



# Columna de regresion y factores

Aprender23M_Limpio <- Aprender23M_Limpio |>
  mutate(
    region = case_when(
      jurisdiccion %in% noa                          ~ "NOA",
      jurisdiccion %in% nea                          ~ "NEA",
      jurisdiccion %in% cuyo                         ~ "Cuyo",
      jurisdiccion %in% centro                       ~ "Centro",
      str_detect(jurisdiccion, "Ciudad Autónoma")    ~ "Capital",
      jurisdiccion %in% patagonia                    ~ "Patagonia",
      .default = NA_character_
    ),
    region = factor(region, levels = c("NOA", "NEA", "Capital", "Centro", "Cuyo", "Patagonia")),
    sector = factor(sector, levels = c("Estatal", "Privado")),
    ambito = factor(ambito, levels = c("Urbano", "Rural"))
  )

# Verificar que no quedaron jurisdicciones sin asignar
sin_region <- Aprender23M_Limpio |>
  filter(is.na(region)) |>
  distinct(jurisdiccion)

if (nrow(sin_region) == 0) {
  cat("OK: todas las jurisdicciones tienen región asignada.\n")
} else {
  cat("ATENCIÓN: las siguientes jurisdicciones no tienen región:\n")
  print(sin_region)
}

levels(Aprender23M_Limpio$region)
levels(Aprender23M_Limpio$sector)
levels(Aprender23M_Limpio$ambito)




# Variables derivadas: Porcentajes de desempeño

Aprender23M_Limpio <- Aprender23M_Limpio |>
  mutate(
    total_alumnos     = desemp_debajo_basico + desemp_basico +
      desemp_satisfactorio + desemp_avanzado,
    pct_debajo_basico = desemp_debajo_basico  / total_alumnos * 100,
    pct_basico        = desemp_basico         / total_alumnos * 100,
    pct_satisfactorio = desemp_satisfactorio  / total_alumnos * 100,
    pct_avanzado      = desemp_avanzado       / total_alumnos * 100,
    pct_sat_avanzado  = pct_satisfactorio + pct_avanzado,
    pct_critico       = pct_debajo_basico
  )


# un ejemplo de codigo para separar por region en este caso NOA

resumen_region <- Aprender23M_Limpio |>
  filter(region == "NOA") |>
  group_by(region) |>
  summarise(
    alumnos_total     = sum(total_alumnos,       na.rm = TRUE),
    pct_debajo_basico = sum(desemp_debajo_basico, na.rm = TRUE) / alumnos_total * 100,
    pct_basico        = sum(desemp_basico,        na.rm = TRUE) / alumnos_total * 100,
    pct_satisfactorio = sum(desemp_satisfactorio, na.rm = TRUE) / alumnos_total * 100,
    pct_avanzado      = sum(desemp_avanzado,      na.rm = TRUE) / alumnos_total * 100,
    pct_sat_avanzado  = pct_satisfactorio + pct_avanzado,
    .groups = "drop"
  )
