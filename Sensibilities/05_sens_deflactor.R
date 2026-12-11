# =====================================================================
# 05 - Deflator sensitivity
#
# Reference: all monetary series (expenditure, mining GGP, royalties,
# coparticipation, origin-based resources, GGP per capita) are in 2024
# prices using the "Deflactor IPC" of sheet Inflacion (Gran Mendoza CPI,
# annual average: CPI_2024 / CPI_t).
#
# Alternative: national CPI (annual average). Each series is re-expressed
# as reference_real_value * factor_t, with
#   factor_t = Defl_Argentina_t / Defl_IPC_t
# so nominal values are not needed.
# =====================================================================
source('Sensibilities/00_funciones.R')

reg  <- cargar_regresion()
des  <- cargar_desenlaces_rds()
defl <- read_excel(FILE_DATOS, sheet = 'Inflacion') %>% slice(-1) %>%
  select(Año, Defl_IPC = `Deflactor IPC`, Defl_Arg = `Deflactor Argentina`)

MONETARIAS <- c('gs', 'gs_pc',                                         # expenditure
                'PBG_minero_2024', 'Regalias_2024', 'Coparticipacion_2024', 'Origenpc_2024',  # instruments
                'PBG_pc')                                              # GGP per capita

reexpresar <- function(reg, factores, cols) {
  # factores: data.frame(Año, f)  (year, conversion factor)
  reg %>% left_join(factores, by = 'Año') %>%
    mutate(across(all_of(cols), ~ .x * f)) %>% select(-f) %>%
    mutate(lgs_pc = log(gs_pc))
}

# National CPI for all monetary series
f_nac   <- defl %>% transmute(Año, f = Defl_Arg / Defl_IPC)
reg_nac <- reexpresar(reg, f_nac, MONETARIAS)
d_nac   <- construir_df(reg_nac, des)

res <- bind_rows(
  correr_specs(construir_df(reg, des), etiqueta = 'Gran Mendoza CPI, annual average (reference)'),
  correr_specs(d_nac, medias = medias_de(d_nac), etiqueta = 'National CPI, annual average')
)

print(resumen(res) %>% filter(desenlace == 'yll'), n = Inf, width = Inf)
# write_xlsx(list(sens_deflator = res, summary = resumen(res)),
#            file.path(DIR_RES, '05_sens_deflactor.xlsx'))
