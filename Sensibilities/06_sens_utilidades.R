# =====================================================================
# 06 - Sensitivity to the utility profile
#
# Compares the York-Uruguay profile (reference) with two alternatives
# that reproduce EXACTLY the Uruguayan means by sex and age band
# (Augustovski et al. 2016, Table 5):
#   1) Calibrated linear: three straight segments (0-39, 40-59, 60-102),
#      continuous at 40 and 60 years. Four knot values and three mean
#      constraints leave one free parameter; it is fixed by minimising
#      the sum of squared slopes weighted by segment length, with weights
#      in [0, 1].
#   2) Step: the weight equals the Uruguayan mean over the whole band
#      (jumps at 40 and 60 years).
# Life expectancy, age midpoints, truncation and phi are unchanged.
# =====================================================================
source('Sensibilities/00_funciones.R')
source('Sensibilities/00b_desenlaces.R')

# >>> Corrected York-Uruguay R1 weights (39/40 boundary). Their band
#     means must equal URUGUAY (see sheet band_means).
PESOS_REF <- 'Data/WeightsQALY.rds'

URUGUAY <- list(`1` = c(0.974, 0.951, 0.957),   # men
                `2` = c(0.970, 0.935, 0.907))   # women
TRAMOS  <- list(0:39, 40:59, 60:102)
ETQ <- c(ref = 'York–Uruguay (reference)', lin = 'Calibrated linear',
         esc = 'Uruguayan band means (step)')

# ---- 1. Profiles ----------------------------------------------------------
construir_lineal <- function(u, s) {
  c0  <- c(2 * u[1], 0, 2 * u[2], 2 * u[3] - 2 * u[2])
  v   <- c(-1, 1, -1, 1)
  dur <- lengths(TRAMOS) - 1L
  b   <- -sum(diff(c0) * diff(v) / dur) / sum(diff(v)^2 / dur)
  lower <- max(ifelse(v > 0, -c0, c0 - 1)); upper <- min(ifelse(v > 0, 1 - c0, c0))
  stopifnot(lower <= upper)
  knots <- c0 + v * pmin(pmax(b, lower), upper)
  out <- map_dfr(1:3, function(j) {
    tibble(edad = TRAMOS[[j]], sexo = s, tramo = j, objetivo = u[j],
           pond = seq(knots[j], knots[j + 1], length.out = length(TRAMOS[[j]])))
  })
  stopifnot(max(abs(tapply(out$pond, out$tramo, mean) - u)) < 1e-12,
            min(out$pond) >= 0, max(out$pond) <= 1)
  out
}
construir_escalonado <- function(u, s) {
  map_dfr(1:3, function(j) tibble(edad = TRAMOS[[j]], sexo = s, tramo = j,
                                  objetivo = u[j], pond = u[j]))
}

w_lin <- map_dfr(names(URUGUAY), function(s) construir_lineal(URUGUAY[[s]], as.numeric(s)))
w_esc <- map_dfr(names(URUGUAY), function(s) construir_escalonado(URUGUAY[[s]], as.numeric(s)))
w_ref <- readRDS(PESOS_REF) %>% select(edad, sexo, pond)

comp <- w_lin %>% select(edad, sexo, tramo, objetivo, pond_lineal = pond) %>%
  left_join(w_esc %>% select(edad, sexo, pond_escalonado = pond), by = c('edad', 'sexo')) %>%
  left_join(w_ref %>% rename(pond_original = pond), by = c('edad', 'sexo')) %>%
  mutate(dif_lineal = pond_lineal - pond_original,
         dif_escalonado = pond_escalonado - pond_original)
stopifnot(nrow(comp) == 206, !anyNA(comp))

medias <- comp %>% group_by(sexo, tramo) %>%
  summarise(objetivo = first(objetivo),
            media_original = mean(pond_original), media_lineal = mean(pond_lineal),
            media_escalonado = mean(pond_escalonado),
            min_lineal = min(pond_lineal), max_lineal = max(pond_lineal),
            cambio_max_lineal = max(abs(dif_lineal)),
            cambio_max_escalonado = max(abs(dif_escalonado)), .groups = 'drop')
print(medias)
if (max(abs(medias$media_original - medias$objetivo)) > 1e-6)
  warning('PESOS_REF does not reproduce the Uruguayan means: are these the corrected R1 weights?')

# ---- 2. Annual QALYs with each profile -------------------------------------
reg     <- cargar_regresion()
deaths  <- cargar_defunciones()
lifeexp <- read_excel('Data/LifeExpectancy.xlsx', sheet = 'Argentina') %>% select(anio, sexo, LE)

des_ref <- calcular_desenlaces(deaths, lifeexp, qaly_pond = w_ref)
des_lin <- calcular_desenlaces(deaths, lifeexp, qaly_pond = w_lin %>% select(edad, sexo, pond))
des_esc <- calcular_desenlaces(deaths, lifeexp, qaly_pond = w_esc %>% select(edad, sexo, pond))

qaly_anual <- des_ref %>% select(anio, reference = QALY) %>%
  left_join(des_lin %>% select(anio, linear = QALY), by = 'anio') %>%
  left_join(des_esc %>% select(anio, step = QALY), by = 'anio') %>%
  mutate(relative_change_linear = linear / reference - 1,
         relative_change_step   = step / reference - 1)
print(qaly_anual)

# Check: the reference must match the QALY series used in Table 2
control <- des_ref %>% left_join(cargar_desenlaces_rds(), by = 'anio', suffix = c('_R1', '_rds')) %>%
  mutate(dif_rel = QALY_R1 / QALY_rds - 1)
print(control %>% select(anio, QALY_R1, QALY_rds, dif_rel))
if (max(abs(control$dif_rel)) > 1e-6)
  warning('QALY with PESOS_REF does not match Data/QALY_mendoza_year.rds: update the .rds or Table 2')

# ---- 3. Models E1-E5 (QALY) -------------------------------------------------
res <- bind_rows(
  correr_specs(construir_df(reg, des_ref), etiqueta = ETQ[['ref']]),
  correr_specs(construir_df(reg, des_lin), etiqueta = ETQ[['lin']]),
  correr_specs(construir_df(reg, des_esc), etiqueta = ETQ[['esc']])
) %>% filter(desenlace == 'lH_qaly')
print(resumen(res), n = Inf, width = Inf)

# ---- 4. Figure J1 -----------------------------------------------------------
g <- comp %>%
  pivot_longer(c(pond_original, pond_lineal, pond_escalonado), names_to = 'perfil', values_to = 'peso') %>%
  mutate(perfil = factor(case_when(perfil == 'pond_original' ~ ETQ[['ref']],
                                   perfil == 'pond_lineal'   ~ ETQ[['lin']],
                                   TRUE                      ~ ETQ[['esc']]), levels = unname(ETQ)),
         sexo = factor(ifelse(sexo == 1, 'Men', 'Women'), levels = c('Men', 'Women'))) %>%
  ggplot(aes(edad, peso, colour = perfil, linetype = perfil)) +
  geom_line(linewidth = 0.7) +
  facet_wrap(~ sexo) +
  scale_colour_manual(values = setNames(c('#2a6f97', '#c0392b', 'grey40'), unname(ETQ))) +
  scale_linetype_manual(values = setNames(c('solid', 'solid', 'dashed'), unname(ETQ))) +
  labs(x = 'Age (years)', y = 'Utility weight', colour = NULL, linetype = NULL) +
  theme_minimal(base_size = 10) + theme(legend.position = 'bottom')
g
# ggsave(file.path(DIR_RES, '06_utility_profiles.png'), g, width = 9, height = 3.4, dpi = 300)
# 
# write_xlsx(list(models_QALY = res, summary = resumen(res), band_means = medias,
#                 annual_QALY = qaly_anual, weights = comp, check_table2 = control),
#            file.path(DIR_RES, '06_sens_utilidades.xlsx'))
