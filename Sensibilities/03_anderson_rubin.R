# =====================================================================
# 03 - Anderson-Rubin inference
# 90% AR confidence sets (exact F), robust to weak instruments, and
# their translation into a CET/GGP per capita range. Run for the
# reference outcome and for constant phi.
#
# How to read the output:
#   p_AR_beta0 : AR p-value for H0: beta = 0 (equivalent to testing the
#                reduced form). If > 0.10, the set includes zero and the
#                CET has no finite upper bound.
#   no_acotado : TRUE if the set extends to +-Inf (first stage not
#                significant in the AR metric).
#   vacio      : TRUE if every value is rejected (possible with 2-3
#                instruments; a sign of misspecification).
# =====================================================================
source('Sensibilities/00_funciones.R')

reg <- cargar_regresion()
des <- cargar_desenlaces_rds()

d_base <- construir_df(reg, des)
phi_media <- d_base %>% transmute(anio, phi_t = mean(d_base$phi_t))
phi_media <- bind_rows(tibble(anio = 2014, phi_t = phi_media$phi_t[1]), phi_media)
d_cte <- construir_df(reg, des, phi = phi_media)

correr_ar <- function(d, etiqueta) {
  med <- medias_de(d)
  out <- list()
  for (i in seq_len(nrow(ESPECIFICACIONES))) for (y in c('lH_yll', 'lH_qaly')) {
    ar <- ar_conjunto(d, y, ESPECIFICACIONES[i, ])
    out[[length(out) + 1]] <- list(res = resumir_ar(ar, med) %>% mutate(escenario = etiqueta, .before = 1),
                                   grilla = ar$grilla %>% mutate(escenario = etiqueta,
                                                                 modelo = ar$modelo, desenlace = y))
  }
  list(res = map_dfr(out, 'res'), grilla = map_dfr(out, 'grilla'))
}

ar_base <- correr_ar(d_base, 'reference')
ar_cte  <- correr_ar(d_cte,  'phi_constant')
tab_ar  <- bind_rows(ar_base$res, ar_cte$res)
print(tab_ar, n = Inf, width = Inf)

# Figure G1: AR p-value function for E1, PYLL
g <- bind_rows(ar_base$grilla, ar_cte$grilla) %>%
  filter(modelo == 'E1', desenlace == 'lH_yll', between(b0, -10, 5)) %>%
  ggplot(aes(b0, p, colour = escenario)) +
  geom_line() +
  geom_hline(yintercept = 0.10, linetype = 2) +
  geom_vline(xintercept = 0, colour = 'grey60') +
  labs(x = expression(beta[0]), y = 'Anderson-Rubin p-value', colour = NULL,
       title = 'E1, PYLL: values above the dashed line form the 90% AR set') +
  theme_minimal(base_size = 10) + theme(legend.position = 'bottom')
# ggsave(file.path(DIR_RES, '03_AR_E1_pyll.png'), g, width = 7, height = 4.5, dpi = 300)
# 
# write_xlsx(list(anderson_rubin = tab_ar), file.path(DIR_RES, '03_anderson_rubin.xlsx'))
