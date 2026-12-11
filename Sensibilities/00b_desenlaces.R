# =====================================================================
# Mendoza CET - R1 revision
# 00b_desenlaces.R : recomputes PYLL and QALY from the death records
# (same logic as Calculo_YLL_QALY.R), parameterised for:
#   - fixed life-expectancy scenarios (Appendix D; R1.1, R3.5)
#   - alternative utility profiles (Appendix J; Minor 3)
# =====================================================================

# Deaths by year, sex and age group (Mendoza residents)
cargar_defunciones <- function() {
  mort <- map_dfr(2014:2023, function(y) {
    read_excel('Data/Defunciones por código CIE10.xlsx', sheet = as.character(y),
               col_types = 'text') %>% mutate(anio = y) %>% filter(PROVRES == '50')
  })

  age_groups5 <- c('0', '1-9', paste0(seq(10, 75, 5), '-', seq(14, 79, 5)), '80+')
  gr_edades   <- mort$GRUPEDAD %>% unique %>% sort
  # Age-group midpoints (AIRP) used in equations 1-2
  le_gredad   <- data.frame(cod_edad = formatC(1:17, width = 2, flag = '0'),
                            AIRP = c(0, (1 + 9) / 2, (seq(10, 75, 5) + seq(14, 79, 5)) / 2, 80))
  tab_gr_edad <- data.frame(gredad = gr_edades) %>%
    mutate(cod_edad = substr(gredad, 1, 2), age_group5 = c(age_groups5, NA)) %>%
    left_join(le_gredad, by = 'cod_edad') %>% select(-gredad)

  mort %>%
    mutate(sexo = as.numeric(SEXO), cod_edad = substr(GRUPEDAD, 1, 2)) %>%
    filter(cod_edad != '99', sexo != 9) %>%          # unknown age or sex
    left_join(tab_gr_edad, by = 'cod_edad') %>%
    group_by(anio, sexo, age_group5, AIRP) %>%
    summarise(D = sum(as.numeric(CUENTA)), .groups = 'drop')
}

# Sum of utility weights between AIRP and life expectancy (equation 2)
tabla_qaly_aux <- function(lifeexp, qaly_pond, mid_age) {
  map_dfr(mid_age, function(i) {
    qaly_pond %>% filter(edad >= i) %>%
      left_join(lifeexp, by = 'sexo', relationship = 'many-to-many') %>%
      group_by(anio, sexo, LE) %>% filter(edad < ceiling(LE)) %>% arrange(anio, LE) %>%
      mutate(pond_adj = ifelse(edad == as.integer(LE), (LE - edad) * pond, pond)) %>%
      summarise(qaly = sum(pond_adj), AIRP = i, .groups = 'drop')
  })
}

# Annual PYLL and QALY for a given life-expectancy table and utility profile
calcular_desenlaces <- function(deaths, lifeexp,
                                qaly_pond = readRDS('Data/WeightsQALY.rds')) {
  aux <- tabla_qaly_aux(lifeexp, qaly_pond, sort(unique(deaths$AIRP)))
  deaths %>%
    left_join(lifeexp, by = c('anio', 'sexo')) %>%
    left_join(aux, by = c('anio', 'sexo', 'LE', 'AIRP')) %>%
    mutate(yll  = ifelse(LE > AIRP, D * (LE - AIRP), 0),
           qaly = D * qaly) %>%
    replace_na(list(qaly = 0)) %>%
    group_by(anio) %>%
    summarise(YLL = sum(yll), QALY = sum(qaly), .groups = 'drop')
}

# Fixed life expectancy by sex (1 = men, 2 = women)
le_fija <- function(le_h, le_m, anios = 2014:2023) {
  expand_grid(anio = anios, sexo = 1:2) %>% mutate(LE = ifelse(sexo == 1, le_h, le_m))
}
