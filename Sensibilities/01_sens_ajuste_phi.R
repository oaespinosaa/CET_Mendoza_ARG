# =====================================================================
# 01 - Sensitivity to the adjustment factor phi
#
# Scenarios:
#   a) annual phi_t (reference; 2014-15 OSEP deaths imputed with the 2016 share)
#   b) 2014-15 OSEP deaths imputed with the mean share
#   c) phi constant at its 2015-2023 mean
#   d) no adjustment, PYLL per person in the reference population
#      (same beta as (c); only the CET differs)
#   e) total provincial PYLL per inhabitant
#   f) phi x 0.95 and phi x 1.05. A constant factor only shifts the
#      intercept of the log-log model, so beta is identical and the CET
#      changes by about 5%.
#   g) relative mortality k: the public-only population dies at k times
#      the crude rate of OSEP affiliates:
#         phi_t(k) = s_t * (1 + k * R_t)
#   h) OSEP share pooled over 2020-2021 (possible registration timing)
#   i) OSEP share constant, population ratio R_t annual
#
#   phi_t = s_t * (1 + R_t), where s_t = OSEP deaths / Mendoza deaths and
#   R_t = public-subsystem population / OSEP affiliates.
# =====================================================================
source('Sensibilities/00_funciones.R')

reg <- cargar_regresion()
des <- cargar_desenlaces_rds()

# ---- Variance decomposition (as computed by Reviewer 3) -------------
d0 <- construir_df(reg, des)
diag_var <- tibble(
  sd_log_H_adjusted     = sd(d0$lH_yll),
  sd_log_phi            = sd(log(d0$phi_t)),
  sd_log_PYLL_unadjusted = sd(log(d0$YLL / d0$afiliados)),
  cor_logphi_logexp     = cor(log(d0$phi_t), d0$lag_lgs_pc)
)
print(diag_var)

phi_media <- d0 %>% transmute(anio, phi_t = mean(d0$phi_t))
phi_media <- bind_rows(tibble(anio = 2014, phi_t = phi_media$phi_t[1]), phi_media)

escenarios <- list(
  list(et = 'a_annual_phi_reference', phi = 'prop_ajuste_v2', denom = 'afiliados',  esc = 1),
  list(et = 'b_imputed_mean_share',   phi = 'prop_ajuste_v1', denom = 'afiliados',  esc = 1),
  list(et = 'c_constant_phi',         phi = phi_media,        denom = 'afiliados',  esc = 1),
  list(et = 'd_no_adjustment',        phi = NULL,             denom = 'afiliados',  esc = 1),
  list(et = 'e_total_per_inhabitant', phi = NULL,             denom = 'pobl_total', esc = 1),
  list(et = 'f_phi_x0.95',            phi = 'prop_ajuste_v2', denom = 'afiliados',  esc = 0.95),
  list(et = 'f_phi_x1.05',            phi = 'prop_ajuste_v2', denom = 'afiliados',  esc = 1.05)
)

res <- map_dfr(escenarios, function(e) {
  d <- construir_df(reg, des, phi = e$phi, denom = e$denom, escala_phi = e$esc)
  med <- medias_de(d)
  # In (e) the outcome is per inhabitant, so expenditure must also be
  # per inhabitant for CET = expenditure / (beta * H) to be consistent.
  if (e$denom == 'pobl_total') med$gs <- mean(d$gs / d$pobl_total)
  correr_specs(d, medias = med, etiqueta = e$et)
})

# ---- Components of phi (sheet Mortalidad_v2) -------------------------
comp <- read_excel(FILE_DATOS, sheet = 'Mortalidad_v2') %>%
  filter(!is.na(Año), Año <= 2023) %>%
  transmute(anio = Año, D_osep = `Fallecidos OSEP`, D_mza = `Total defunciones`,
            s_t = `Proporción defunciones OSEP`, R_t = `Factor afiliados publico/osep`)
stopifnot(all(abs(comp$s_t * (1 + comp$R_t) - reg$prop_ajuste_v2[match(comp$anio, reg$Año)]) < 1e-6))

# ---- (g) relative mortality k ---------------------------------------
K_VALORES <- c(0.8, 1.2, 1.5, 2.0)
res_k <- map_dfr(K_VALORES, function(k) {
  phi_k <- comp %>% transmute(anio, phi_t = s_t * (1 + k * R_t))
  d <- construir_df(reg, des, phi = phi_k)
  correr_specs(d, medias = medias_de(d), etiqueta = paste0('g_k_', k))
})

# ---- (h) 2020-2021 pooled --------------------------------------------
s_pool <- with(comp %>% filter(anio %in% 2020:2021), sum(D_osep) / sum(D_mza))
phi_h  <- comp %>% transmute(anio, phi_t = ifelse(anio %in% 2020:2021, s_pool, s_t) * (1 + R_t))
res_h  <- correr_specs(construir_df(reg, des, phi = phi_h), etiqueta = 'h_share_pooled_2020_21')

# ---- (i) s_t constant, R_t annual --------------------------------------
s_bar <- mean(comp$s_t[comp$anio >= 2015])
phi_i <- comp %>% transmute(anio, phi_t = s_bar * (1 + R_t))
res_i <- correr_specs(construir_df(reg, des, phi = phi_i), etiqueta = 'i_constant_share_annual_ratio')

res <- bind_rows(res, res_k, res_h, res_i)

print(resumen(res) %>% filter(modelo %in% c('E1', 'E3')), n = Inf, width = Inf)

# write_xlsx(list(sens_phi = res, summary = resumen(res), variance = diag_var),
#            file.path(DIR_RES, '01_sens_phi.xlsx'))
