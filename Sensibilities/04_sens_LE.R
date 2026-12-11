# =====================================================================
# 04 - PYLL under fixed sex-specific life expectancy
# Reference: World Bank life expectancy at birth by year and sex.
# Alternatives: fixed 76/81, 77/82 and 78/83 years (men/women).
# Each scenario is estimated with annual phi and with constant phi.
# =====================================================================
source('Sensibilities/00_funciones.R')
source('Sensibilities/00b_desenlaces.R')

reg     <- cargar_regresion()
deaths  <- cargar_defunciones()
lifeexp <- read_excel('Data/LifeExpectancy.xlsx', sheet = 'Argentina') %>% select(anio, sexo, LE)

# ---- Check: the recomputed outcomes must reproduce the stored .rds ----
des_base <- calcular_desenlaces(deaths, lifeexp)
control  <- des_base %>% left_join(cargar_desenlaces_rds(), by = 'anio', suffix = c('_new', '_rds')) %>%
  mutate(dif_YLL = YLL_new / YLL_rds - 1, dif_QALY = QALY_new / QALY_rds - 1)
print(control)
if (max(abs(c(control$dif_YLL, control$dif_QALY))) > 1e-6)
  warning('Recomputed outcomes do NOT match the .rds files: check before interpreting')

# ---- Life-expectancy scenarios -----------------------------------------
escenarios <- list(
  `World Bank, annual (reference)` = lifeexp,
  `Fixed 76 / 81` = le_fija(76, 81),
  `Fixed 77 / 82` = le_fija(77, 82),
  `Fixed 78 / 83` = le_fija(78, 83)
)

phi_cte <- function(d) tibble(anio = 2014:2023, phi_t = mean(d$phi_t))

res <- imap_dfr(escenarios, function(le, nombre) {
  des <- calcular_desenlaces(deaths, le)
  d1  <- construir_df(reg, des)                       # annual phi
  d2  <- construir_df(reg, des, phi = phi_cte(d1))    # constant phi
  bind_rows(correr_specs(d1, medias = medias_de(d1), etiqueta = paste0(nombre, ' | annual phi')),
            correr_specs(d2, medias = medias_de(d2), etiqueta = paste0(nombre, ' | constant phi'))) %>%
    mutate(mean_PYLL = mean(des$YLL[des$anio >= 2015]))
})

print(resumen(res) %>% filter(desenlace == 'yll'), n = Inf, width = Inf)

# write_xlsx(list(sens_LE = res, summary = resumen(res), check_rds = control),
#            file.path(DIR_RES, '04_sens_LE.xlsx'))
