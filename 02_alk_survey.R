# ==============================================================================
# 03_alk_survey.R
# prepare_survey_mac(): limpieza de la campaña de survey (IEO)
# build_alk_with_surveys(): combina RDBES (H7+H5) + survey -> ALK final
# ==============================================================================
#

#
# ==============================================================================

prepare_survey_mac <- function(
    path_Survey_csv,
    species             = c("PIL"),
    round_half_species  = c("PIL", "ANE"),
    target_year         = NULL   # si es NULL, no filtra por año (ni survey_PIL ni otol_by_Q_SURVEY)
) {

  library(dplyr)
  library(readr)
  library(stringr)
  library(lubridate)
  library(data.table)

  camp <- fread(path_Survey_csv)

  camp <- camp %>%
  mutate(
    ORIGEN = FMU,
    cod.FAO = species[1],
    FMU = case_when(
      ORIGEN == "Subdivisión IXa-Norte" ~ "27.9.a.n",
      ORIGEN %in% c("Subdivisión IXa-Centro Norte", "Subdivisión IXa-Centro Sur") ~ "27.9.a.c",
      ORIGEN %in% c("Subdivisión IXa-Sur", "Subdivisión IXa Sur") ~ "27.9.a.s",
      ORIGEN %in% c("Subdivisión VIIIc-Este", "Subdivisión VIIIc-Este - Este",
                    "Subdivisión VIIIc-Este - Oeste") ~ "27.8.c.e",
      ORIGEN %in% c("Subdivisión VIIIb", "División VIIIb", "Divisi?n VIIIb") ~ "27.8.b",
      ORIGEN == "Subdivisión VIIIc-Oeste" ~ "27.8.c.w",
      ORIGEN == "Divisiones VIIbck" ~ "27.7.b",
      TRUE ~ NA_character_
    )
  )
  

  survey_PIL <- camp %>%
    select(year, date, DEsampScheme,
           LEid, area, FMU, cod.FAO, BVfishId, Lengthmm, Otholit, AgeYear) %>%
    { if (!is.null(target_year)) filter(., year == target_year) else . } %>%
    distinct() %>%
    mutate(
      DEsampScheme = "ES-IEO",
      year = as.numeric(year),
      quarter = quarter(date),
      semester = if_else(quarter %in% c(1, 2), 1, 2),
      Lengthmm = as.numeric(Lengthmm),
      Age = as.numeric(AgeYear),
      length = if_else(
        cod.FAO %in% round_half_species,
        floor((Lengthmm / 10) * 2) / 2,
        floor(Lengthmm / 10)
      )
    ) %>%
    filter(
      Otholit == "S",
      !is.na(Age),
      !is.na(length),
      cod.FAO %in% species
    ) %>%
    select(-quarter) %>%
    group_by(year, area, FMU, cod.FAO, semester) %>%
    dplyr::mutate(fish_id = row_number()) %>%
    ungroup() %>%
    dplyr::mutate(fish_id = paste(FMU, semester, fish_id, sep = "_")) %>%
    as.data.frame()
      # --------------------------------------------------------------------------
  # Otolitos por TRIMESTRE (no semestre) -- SURVEY
  #    En survey no existe OSid: LEid hace aquí el papel de "evento de
  #    muestreo" (num_samples), y la fecha hace de PSU (numPSU) -- confirmado
  #    por Pepe. Distinto del lado RDBES (num_samples=OSid, numPSU=LEid).
  # --------------------------------------------------------------------------

    otol_by_Q_SURVEY<- survey_PIL%>%mutate(quarter =quarter (date)) %>% 
    group_by(quarter, FMU ,year) %>% 
    dplyr::summarise(
      otholits    = n_distinct(fish_id),
      num_samples = n_distinct(LEid),
      numPSU      = n_distinct(LEid),
      .groups = "drop"
    ) %>%
    unique() %>%
    as.data.frame()

# --------------------------------------------------------------------------


  survey_alk <- survey_PIL %>%
    transmute(
      source = "SURVEY",
      year = as.numeric(year),
      area = case_when(
        FMU %in% c("27.8.c.e", "27.8.c.w") ~ "27.8.c",
        FMU %in% c("27.9.a.n", "27.9.a.c", "27.9.a.s") ~ "27.9.a",   # <- incluye "s" ahora
        FMU == "27.8.b" ~ "27.8.b",
        FMU == "27.7.b" ~ "27.7.b",
        TRUE ~ as.character(area)
      ),
      FMU = as.character(FMU),
      cod.FAO = as.character(cod.FAO),
      semester = as.numeric(semester),
      length = as.numeric(length),
      Age = as.numeric(Age),
      sample_id = as.character(LEid),
      fish_id = as.character(fish_id),
      DEsampScheme = as.character(DEsampScheme)
    ) %>%
    filter(!is.na(FMU))

  survey_totales <- survey_alk %>%
    group_by(year, area, FMU, cod.FAO, semester) %>%
    dplyr::summarise(
      num_samples = n_distinct(sample_id),
      otholits    = n_distinct(fish_id),
      .groups = "drop"
    )


   
 

  list(
    survey_raw       = survey_PIL,
    survey_alk       = survey_alk,
    survey_totales   = survey_totales,
    otol_by_Q_SURVEY = otol_by_Q_SURVEY
  )
}


build_alk_with_surveys <- function(
    path_H7,
    path_H5,
    path_Survey_csv     = NULL,   # si es NULL, funciona solo con H7+H5
    species             = c("PIL"),
    round_half_species  = c("PIL", "ANE"),
    target_year         = NULL
) {

  # ---- base RDBES ----
  base_result <- build_alk_from_H7_H5(
    path_H7 = path_H7,
    path_H5 = path_H5,
    species = species,
    round_half_species = round_half_species,
    target_year = target_year
  )

  combined_base <- base_result$combined_wide

  combined_alk <- combined_base %>%
    transmute(
      source = "RDBES",
      year = as.numeric(year),
      area = as.character(area),
      FMU = as.character(FMU),
      cod.FAO = as.character(cod.FAO),
      semester = as.numeric(semester),
      length = as.numeric(length),
      Age = as.numeric(Age),
      sample_id = as.character(SAid),
      fish_id = as.character(BVfishId),
      DEsampScheme = as.character(DEsampScheme)
    ) %>%
    filter(!is.na(Age), !is.na(length))

  dominio_rdbes <- combined_alk %>%
    group_by(year, area, FMU, cod.FAO, semester) %>%
    dplyr::summarise(
      num_samples = n_distinct(sample_id),
      otholits    = n_distinct(fish_id),
      .groups = "drop"
    )

  # ---- campañas opcionales ----
  if (!is.null(path_Survey_csv)) {

    survey_result <- prepare_survey_mac(
      path_Survey_csv = path_Survey_csv,
      species = species,
      round_half_species = round_half_species,
      target_year = target_year
    )

    survey_alk <- survey_result$survey_alk

    dominio_survey <- survey_result$survey_totales %>%
      { if (!is.null(target_year)) filter(., year == target_year) else . } %>%
      unique()

    alk_input <- bind_rows(combined_alk, survey_alk)

    dominio_totales <- bind_rows(dominio_rdbes, dominio_survey) %>%
      group_by(year, area, FMU, cod.FAO, semester) %>%
      dplyr::summarise(
        num_samples = sum(num_samples, na.rm = TRUE),
        otholits    = sum(otholits, na.rm = TRUE),
        .groups     = "drop"
      )

  } else {

    survey_result      <- NULL
    survey_alk          <- NULL
    dominio_survey       <- NULL
    alk_input           <- combined_alk    # antes: alk_input <- alk_input (auto-referencia, fallaba)
    dominio_totales     <- dominio_rdbes   # antes: dominio_totales <- dominio_totales (auto-referencia, fallaba)
  }

  # ---- ALK final ----
  ALK_grouped <- alk_input %>%
    { if (!is.null(target_year)) filter(., year == target_year) else . } %>%
    group_by(year, area, FMU, cod.FAO, semester, Age, length) %>%
    dplyr::summarise(n = n(), .groups = "drop") %>%
    arrange(Age) %>%
    select(year, area, FMU, cod.FAO, semester, length, Age, n) %>%
    unique() %>%
    group_by(year, area, FMU, cod.FAO, semester, length) %>%
    dplyr::mutate(suma = sum(n)) %>%
    left_join(
      dominio_totales,
      by = c("year", "area", "FMU", "cod.FAO", "semester")
    ) %>%
    group_by(year, area, FMU, cod.FAO, semester, length) %>%   # antes: coma doble aquí
    mutate(prop = n / suma) %>%
    ungroup() %>%
    arrange(Age)

  # --------------------------------------------------------------------------
  # Otolitos por trimestre, RDBES + SURVEY combinados (con columna "source"
  # para distinguirlos -- no se suman a ciegas, ver fix 8 arriba)
  # --------------------------------------------------------------------------
  otol_by_Q <- bind_rows(
    base_result$otol_by_Q_RDBES,
    if (!is.null(survey_result)) survey_result$otol_by_Q_SURVEY else NULL
  ) %>%
    group_by(year, quarter, FMU) %>%
    dplyr::summarise(
      otholits    = sum(otholits, na.rm = TRUE),
      num_samples = sum(num_samples, na.rm = TRUE),
      numPSU      = sum(numPSU, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    arrange(FMU, quarter)

  list(
    combined_rdbes    = combined_alk,
    survey_alk        = survey_alk,
    alk_input         = alk_input,
    dominio_totales   = dominio_totales,
    ALK_grouped       = ALK_grouped,
    base_result       = base_result,
    otol_by_Q         = otol_by_Q
  )
}
