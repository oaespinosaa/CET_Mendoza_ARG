# =====================================================================
# Mendoza CET
# 00_funciones.R : shared functions for the sensitivity analyses
#
# Reproduces the construction in UCE_Mendoza_Finals.R and generalises it
# so that the adjustment factor (phi), the denominator, the sample years,
# the outcomes (life expectancy, utility weights) and the deflator can
# be changed. Run from the project folder (the one that contains Data/).
# =====================================================================
suppressPackageStartupMessages({
  library(tidyverse); library(readxl); library(writexl)
  library(AER); library(sandwich); library(car)
})

FILE_DATOS <- 'Data/Regression data.xlsx'
DIR_RES    <- 'Resultados_R1'
# dir.create(DIR_RES, showWarnings = FALSE)
NIVEL      <- 0.90   # confidence level used in Table 2

# ---------------------------------------------------------------------
# 1. Regression data
# ---------------------------------------------------------------------
cargar_regresion <- function(file = FILE_DATOS) {
  gs_pc <- read_excel(file, sheet = 'GS_pc') %>%
    select(Año, afiliados = `Afiliados total`, gs = `Total 2024`,
           gs_pc = PC_total, GS_LAC)
  tasa_desempleo <- read_excel(file, sheet = 'Desempleo') %>% group_by(Año) %>%
    summarise(tasa_desempleo = mean(Tasa), .groups = 'drop')
  inflacion <- read_excel(file, sheet = 'Inflacion') %>% slice(-1) %>%
    select(Año, inflacion = `Inflación Mendoza`)
  poblacion <- read_excel(file, sheet = 'Poblacion') %>%
    select(Año, pobl_total = Total) %>%
    mutate(lpobl_total = log(pobl_total))
  mortalidad <- read_excel(file, sheet = 'Mortalidad_v1') %>% select(Año, prop_ajuste_v1) %>%
    left_join(read_excel(file, sheet = 'Mortalidad_v2') %>% select(Año, prop_ajuste_v2), by = 'Año')
  instrumentos <- read_excel(file, sheet = 'Instrumentos') %>%
    select(Año, PBG_minero_2024, PBG_pc, Regalias_2024, Coparticipacion_2024, Origenpc_2024)

  gs_pc %>% left_join(tasa_desempleo, by = 'Año') %>%
    left_join(inflacion, by = 'Año') %>%
    left_join(poblacion, by = 'Año') %>% left_join(instrumentos, by = 'Año') %>%
    left_join(mortalidad, by = 'Año') %>%
    mutate(lgs_pc = log(gs_pc))
}

# Stored annual outcomes (summed by year as a safeguard)
cargar_desenlaces_rds <- function() {
  yll  <- readRDS('Data/YLL_mendoza_year.rds')  %>% group_by(anio) %>%
    summarise(YLL = sum(YLL), .groups = 'drop')
  qaly <- readRDS('Data/QALY_mendoza_year.rds') %>% group_by(anio) %>%
    summarise(QALY = sum(QALY), .groups = 'drop')
  full_join(yll, qaly, by = 'anio')
}

# ---------------------------------------------------------------------
# 2. Estimation data
#    phi   : NULL (no adjustment, phi = 1), a column name in `reg`
#            (e.g. 'prop_ajuste_v2'), or data.frame(anio, phi_t)
#    denom : column used as denominator ('afiliados' or 'pobl_total')
#    escala_phi : multiplies phi (for the +-5% exercise)
# ---------------------------------------------------------------------
construir_df <- function(reg, desenl, phi = 'prop_ajuste_v2',
                         denom = 'afiliados', escala_phi = 1) {
  d <- desenl %>% left_join(reg, by = c('anio' = 'Año')) %>% arrange(anio)
  if (is.null(phi)) {
    d$phi_t <- 1
  } else if (is.character(phi)) {
    d$phi_t <- d[[phi]]
  } else {
    d <- d %>% left_join(phi %>% select(anio, phi_t), by = 'anio')
  }
  if (anyNA(d$phi_t)) stop('phi_t has missing values')
  d <- d %>%
    mutate(phi_t  = phi_t * escala_phi,
           den    = .data[[denom]],
           H_yll  = YLL  * phi_t / den, lH_yll  = log(H_yll),
           H_qaly = QALY * phi_t / den, lH_qaly = log(H_qaly))
  d %>%
    mutate(across(-anio, ~ lag(.x), .names = 'lag_{.col}')) %>%
    filter(anio != 2014) %>%
    mutate(dummy     = as.numeric(anio %in% 2020:2021),
           dummy2020 = as.numeric(anio == 2020),
           dummy2021 = as.numeric(anio == 2021))
}

# Means for the CET (as in the original script: 2015-2023 sample,
# current expenditure per person and 2023 GGP per capita)
medias_de <- function(d) {
  list(gs = mean(d$gs_pc), yll = mean(d$H_yll), qaly = mean(d$H_qaly),
       pbg = d$PBG_pc[d$anio == 2023] * 1000)
}

# ---------------------------------------------------------------------
# 3. Specifications E1-E5 (Table 2)
# ---------------------------------------------------------------------
ESPECIFICACIONES <- tibble(
  modelo = paste0('E', 1:5),
  controles = list(c('lpobl_total', 'GS_LAC'),
                   c('tasa_desempleo', 'inflacion'),
                   c('tasa_desempleo', 'inflacion'),
                   c('tasa_desempleo', 'inflacion'),
                   c('tasa_desempleo', 'inflacion')),
  instrumentos = list(c('PBG_minero_2024', 'Regalias_2024'),
                      c('PBG_minero_2024', 'Regalias_2024', 'Coparticipacion_2024'),
                      c('PBG_minero_2024', 'Regalias_2024', 'Coparticipacion_2024'),
                      c('PBG_minero_2024', 'Regalias_2024', 'Origenpc_2024'),
                      c('PBG_minero_2024', 'Regalias_2024')),
  dummy = c('dummy2021', 'dummy', 'dummy2020', 'dummy2020', 'dummy2021')
)

# Terms of a specification. If the pandemic indicator does not vary in
# the sample (e.g. after excluding the only year equal to 1) it is
# dropped; otherwise the model would contain a column of zeros.
terminos_spec <- function(spec, d) {
  X   <- paste0('lag_', spec$controles[[1]])
  Z   <- paste0('log(lag_', spec$instrumentos[[1]], ')')
  dum <- spec$dummy[1]
  if (length(unique(d[[dum]])) < 2) dum <- character(0)
  list(X = c(X, dum), Z = Z,
       dummy_usada = if (length(dum)) dum else 'none')
}

# ---------------------------------------------------------------------
# 4. IV estimation of one specification and one outcome
#    HC1 standard errors and Student's t intervals (as in Table 2), plus
#    the conventional first-stage F and the maximum first-stage VIF.
# ---------------------------------------------------------------------
estimar_iv <- function(d, y, spec, nivel = NIVEL) {
  tt <- terminos_spec(spec, d)
  f <- as.formula(paste0(y, ' ~ lag_lgs_pc + ', paste(tt$X, collapse = ' + '),
                         ' | ', paste(c(tt$Z, tt$X), collapse = ' + ')))
  m  <- ivreg(f, data = d)
  V  <- vcovHC(m, type = 'HC1')
  b  <- unname(coef(m)['lag_lgs_pc'])
  se <- sqrt(V['lag_lgs_pc', 'lag_lgs_pc'])
  gl <- df.residual(m)
  tc <- qt(1 - (1 - nivel) / 2, gl)

  # First stage
  m1 <- lm(as.formula(paste('lag_lgs_pc ~', paste(c(tt$Z, tt$X), collapse = ' + '))), data = d)
  m0 <- lm(as.formula(paste('lag_lgs_pc ~', paste(tt$X, collapse = ' + '))), data = d)
  a  <- anova(m0, m1)
  vif_max <- tryCatch(max(car::vif(m1)), error = function(e) NA_real_)

  tibble(modelo = spec$modelo[1], desenlace = y, dummy = tt$dummy_usada,
         n = nobs(m), gl_resid = gl, n_instr = length(tt$Z), gl_primera = df.residual(m1),
         beta = b, se_hc1 = se, ic_inf = b - tc * se, ic_sup = b + tc * se,
         p_hc1 = 2 * pt(-abs(b / se), gl),
         F_primera = a$F[2], p_F_primera = a$`Pr(>F)`[2], vif_max = vif_max)
}

# Converts beta and its interval into CETs (ARS million, 2024 prices) and
# CET/GGP per capita. If the beta interval reaches zero, the upper CET
# bound is Inf.
calc_cet <- function(res, medias) {
  res %>% mutate(
    MH          = ifelse(desenlace == 'lH_yll', medias$yll, medias$qaly),
    cet         = ifelse(beta   < 0, medias$gs / (-beta   * MH), NA_real_),
    cet_inf     = ifelse(ic_inf < 0, medias$gs / (-ic_inf * MH), NA_real_),
    cet_sup     = ifelse(ic_sup < 0, medias$gs / (-ic_sup * MH), Inf),
    cet_mill = cet / 1e6, cet_inf_mill = cet_inf / 1e6, cet_sup_mill = cet_sup / 1e6,
    cet_pbg = cet / medias$pbg, cet_pbg_inf = cet_inf / medias$pbg, cet_pbg_sup = cet_sup / medias$pbg
  ) %>% select(-cet, -cet_inf, -cet_sup)
}

# Runs E1-E5 for PYLL and QALY
correr_specs <- function(d, medias = medias_de(d), specs = ESPECIFICACIONES,
                         nivel = NIVEL, etiqueta = 'reference') {
  map_dfr(seq_len(nrow(specs)), function(i) {
    map_dfr(c('lH_yll', 'lH_qaly'), function(y) {
      tryCatch(estimar_iv(d, y, specs[i, ], nivel),
               error = function(e) tibble(modelo = specs$modelo[i], desenlace = y,
                                          error = conditionMessage(e)))
    })
  }) %>% calc_cet(medias) %>% mutate(escenario = etiqueta, .before = 1)
}

# Compact summary for the console
resumen <- function(res) {
  res %>% transmute(escenario, modelo, desenlace = sub('lH_', '', desenlace), n, gl_resid,
                    dummy, beta = round(beta, 3), se_hc1 = round(se_hc1, 3),
                    ic = paste0('[', round(ic_inf, 2), '; ', round(ic_sup, 2), ']'),
                    F1 = round(F_primera, 1),
                    cet_pbg = round(cet_pbg, 2),
                    ic_cet_pbg = paste0('[', round(cet_pbg_inf, 2), '; ', round(cet_pbg_sup, 2), ']'))
}

# ---------------------------------------------------------------------
# 5. Anderson-Rubin inference (exact F version, homoskedastic errors)
#    For each b0 in the grid, y - b0*x is regressed on [X, Z] and Z = 0
#    is tested. The confidence set contains the values not rejected.
#    As |b0| -> Inf the statistic converges to the first-stage F: if that
#    F is not significant, the set is unbounded.
# ---------------------------------------------------------------------
ar_conjunto <- function(d, y, spec, nivel = NIVEL,
                        grilla = seq(-30, 30, by = 0.005)) {
  tt <- terminos_spec(spec, d)
  mm <- function(terms) model.matrix(as.formula(paste('~', paste(terms, collapse = ' + '))), data = d)
  X  <- mm(tt$X)
  Z  <- mm(tt$Z)[, -1, drop = FALSE]
  XZ <- cbind(X, Z)
  k1 <- ncol(Z); k2 <- nrow(d) - ncol(XZ)
  qX <- qr(X); qXZ <- qr(XZ)
  Fstat <- function(v) {
    rr <- sum(qr.resid(qX, v)^2); ru <- sum(qr.resid(qXZ, v)^2)
    ((rr - ru) / k1) / (ru / k2)
  }
  yv <- d[[y]]; xv <- d$lag_lgs_pc
  Fs <- vapply(grilla, function(b0) Fstat(yv - b0 * xv), numeric(1))
  pv <- pf(Fs, k1, k2, lower.tail = FALSE)
  acepta <- pv > (1 - nivel)
  p_inf  <- pf(Fstat(xv), k1, k2, lower.tail = FALSE)
  r   <- rle(acepta); fin <- cumsum(r$lengths); ini <- fin - r$lengths + 1
  seg <- tibble(b_ini = grilla[ini], b_fin = grilla[fin], acepta = r$values) %>%
    filter(acepta) %>% select(-acepta)
  list(modelo = spec$modelo[1], desenlace = y, k1 = k1, k2 = k2,
       segmentos = seg, vacio = !any(acepta),
       no_acotado = p_inf > (1 - nivel),
       toca_borde = acepta[1] || acepta[length(acepta)],
       p_beta0 = pf(Fstat(yv), k1, k2, lower.tail = FALSE),  # H0: beta = 0
       grilla = tibble(b0 = grilla, F = Fs, p = pv))
}

# Summarises the AR set for beta and for CET/GGP per capita
resumir_ar <- function(ar, medias) {
  MH <- ifelse(ar$desenlace == 'lH_yll', medias$yll, medias$qaly)
  a_cet <- function(b) ifelse(b < 0, medias$gs / (-b * MH) / medias$pbg, Inf)
  if (ar$vacio) {
    txt_b <- 'empty (all values rejected)'; txt_c <- txt_b
  } else {
    s <- ar$segmentos
    txt_b <- paste0('[', round(s$b_ini, 2), '; ', round(s$b_fin, 2), ']', collapse = ' U ')
    txt_c <- paste0('[', ifelse(s$b_ini < 0, round(a_cet(s$b_ini), 2), 'no finite CET'), '; ',
                    ifelse(s$b_fin < 0, round(a_cet(s$b_fin), 2), 'Inf'), ']', collapse = ' U ')
    if (ar$no_acotado || ar$toca_borde) {
      txt_b <- paste(txt_b, '(UNBOUNDED: extends beyond the grid)')
    }
  }
  tibble(modelo = ar$modelo, desenlace = sub('lH_', '', ar$desenlace),
         gl = paste0('F(', ar$k1, ', ', ar$k2, ')'),
         p_AR_beta0 = round(ar$p_beta0, 3),
         conjunto_beta = txt_b, conjunto_cet_pbg = txt_c,
         no_acotado = ar$no_acotado, vacio = ar$vacio)
}
