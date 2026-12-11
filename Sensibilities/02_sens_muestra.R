# =====================================================================
# 02 - Exclusion of pandemic years
#   - Full sample, without 2020, without 2021, without both
# Notes:
#   * If the excluded year is the only year with indicator = 1, the
#     indicator is dropped automatically (column `dummy` in the output).
#   * With 8 observations, E2-E4 can leave one residual degree of freedom
#     in the first stage (see gl_primera).
#   * CETs use full-sample means, so that differences reflect changes in
#     the elasticity only.
# =====================================================================
source('Sensibilities/00_funciones.R')

reg <- cargar_regresion()
des <- cargar_desenlaces_rds()
d   <- construir_df(reg, des)
med <- medias_de(d)

exclusiones <- list(character(0), '2020', '2021', c('2020', '2021'))
etiquetas   <- c('Full sample (reference)', 'Without 2020', 'Without 2021', 'Without 2020–2021')

res <- map2_dfr(exclusiones, etiquetas, function(x, et) {
  correr_specs(d %>% filter(!anio %in% as.numeric(x)), medias = med, etiqueta = et)
})

print(resumen(res) %>% filter(modelo == 'E1'), n = Inf, width = Inf)

# Figure F1 (E1-E5, PYLL)
g <- res %>% filter(desenlace == 'lH_yll') %>%
  mutate(escenario = factor(escenario, levels = rev(etiquetas))) %>%
  ggplot(aes(x = beta, y = escenario)) +
  geom_vline(xintercept = 0, linetype = 2, colour = 'grey50') +
  geom_errorbarh(aes(xmin = ic_inf, xmax = ic_sup), height = 0.2, colour = 'grey40') +
  geom_point(size = 2) +
  facet_wrap(~ modelo, nrow = 1, scales = 'free_x') +
  labs(x = 'Elasticity (PYLL), 90% CI (HC1)', y = NULL) +
  theme_minimal(base_size = 10)
# ggsave(file.path(DIR_RES, '02_forest_pandemic_years.png'), g, width = 11, height = 2.6, dpi = 300)
# 
# write_xlsx(list(sens_sample = res, summary = resumen(res)),
#            file.path(DIR_RES, '02_sens_muestra.xlsx'))
