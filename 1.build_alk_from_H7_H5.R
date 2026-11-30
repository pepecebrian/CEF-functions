
rm(list=ls())
library(RDBEScore)
library(dplyr)
library(lubridate)
library(tidyr)
install.packages("remotes")
remotes::install_github("ices-tools-dev/RDBEScore@dev",
                        build_vignettes = TRUE)
# ------------------------------------------------------------------------------
# build_alk_from_H7_H5()
#
# This function builds a combined ALK (Age-Length Key) from two RDBES datasets:
#   • H7 (IEO)
#   • H5 (AZTI)
#
# It performs:
#   1. Cleaning H7 using the real join structure
#   2. Cleaning H5 using the real join structure
#   3. Pivoting both datasets to wide format (Length + Age)
#   4. Standardizing lengths (0.5 cm for PIL/ANE, 1 cm for others)
#   5. Harmonizing areas (FMU)
#   6. Computing otolith and sample counts
#   7. Binding H7 + H5
#   8. Building the final ALK grouped by area × species × quarter × length × age
#
# Returns:
#   A list with:
#     • H7_wide
#     • H5_wide
#     • combined_wide
#     • ALK_grouped
# ------------------------------------------------------------------------------

# 2. SET WORKING DIRECTORY (Automatically detects current folder)
# 



setwd(dirname(rstudioapi::getActiveDocumentContext()$path))


build_alk_from_H7_H5 <- function(
    path_H7= 'H7_2024_ALL.zip'   ,
    path_H5= 'H5.zip',
    species = c( "HOM", "PIL", "ANE", "MAC"),
    round_half_species = c("PIL", "ANE")
) {
  
# Validate the optional working year
  if (!is.null(target_year)) {
    if (length(target_year) != 1L ||
        is.na(target_year) ||
        !is.numeric(target_year) ||
        target_year %% 1 != 0) {
      stop("`target_year` must be NULL or one integer year, e.g. 2025.")
    }
    target_year <- as.integer(target_year)
  }
  # --------------------------------------------------------------------------
  # 1. Load RDBES objects
  # --------------------------------------------------------------------------
  unzip(path_H5, exdir = "temp_H5")
 unzip(path_H7, exdir = "temp_H7")
  H5 <- createRDBESDataObject(input = "data/H5")
  
  H7 <- createRDBESDataObject(input = "data/H7")
  
  
  # Filter species in SA
  H7$SA <- H7$SA %>% filter(SAspeCodeFAO %in% species)
  H5$SA <- H5$SA %>% filter(SAspeCodeFAO %in% species)
  
  # --------------------------------------------------------------------------
  # 2. CLEAN H7 (using your real join structure)
  # --------------------------------------------------------------------------
  clean_H7 <- function(H7) {
    
    DE_H7 <- H7$DE %>%
      mutate(year = DEyear) %>%
      filter(grepl("PIL|HOM|ANE|MAC", DEstratumName)) %>%
      #filter(grepl("27.9.a.n", DEstratumName)) %>%
       mutate(FMU = substring(DEstratumName, 12, 19)) %>%
      select(DEsampScheme,,DEid, DEhierarchy, year, DEstratumName)
    
    SD_H7 <- H7$SD %>% select(SDid, DEid, SDinst)
    
    OS_H7 <- H7$OS %>%
      mutate(locode = OSlocode,
             date = lubridate::date(OSsamDate),
             quarter= quarter(date)) %>%
      select(OSid, SDid, locode, date,quarter) %>%
      distinct()
    
    SS_H7 <- H7$SS %>%
      select(SSid, SLid, OSid, SSspecListName) %>%
      distinct()
    
    LE_H7 <- H7$LE %>%
      mutate(date = lubridate::date(LEdate),
             quarter = quarter(date),
             year = year(date)) %>%
      select(year, quarter, LEid, VDid, SSid, date,
             vessel = LEencrVessCode,LElocType,
             #LEmetier5, LEmetier6, metier_group=LEgear,
             area = LEarea,
             locode = LElocode) %>%
      distinct()
    
    SA_H7 <- H7$SA %>%
      mutate(cod.FAO = SAspeCodeFAO) %>%
      select(SAid, SSid, SAspeCode, cod.FAO,
             CatchCategory = SAcatchCat,SAselectMeth,
             SAlowHierarchy,
             SAcommCat, SAcommCatScl) %>% filter(cod.FAO=="MAC")
    
    BV_H7 <- H7$BV %>%
      filter(BVvalUnitScale %in% c("Lengthmm", "Ageyear")) %>%
      select(BVid, SAid, BVfishId, BVvalueMeas, BVvalUnitScale,
             BVconFacAssess,BVselectMeth)
    
    H7_clean <- DE_H7 %>%
      left_join(SD_H7, by = "DEid") %>%
      left_join(OS_H7, by = "SDid") %>%
      left_join(SS_H7, by = "OSid") %>%
      left_join(LE_H7, by = c("year", "locode", "date", "SSid", "quarter")) %>%
      inner_join(SA_H7, by = "SSid") %>%
      left_join(BV_H7, by = "SAid") %>%
      select(where(~ !(all(is.na(.)) || (is.character(.) && all(. == ""))))) %>%
      mutate(
        area = case_when(
          !is.na(area) ~ area,
          
          # Caso MAC → extraer 27.x.x
          str_detect(DEstratumName, "MAC") ~ str_extract(DEstratumName, "27\\.[0-9]\\.[a-z]"),
          
          # Resto → extraer 27.x.x.x
          TRUE ~ str_extract(DEstratumName, "27\\.[0-9]\\.[a-z]\\.[a-z]")
        )
      )
    
    return(H7_clean)
  }
  tabyl(H7_clean,DEstratumName, area)
  # --------------------------------------------------------------------------
  # 3. CLEAN H5 (using your real join structure)
  # --------------------------------------------------------------------------
  clean_H5 <- function(H5) {
    
    DE_H5 <- H5$DE %>%
      select( DEsampScheme,DEid, DEhierarchy, year = DEyear, DEstratumName) %>%
      filter(DEsampScheme=="ESP-AZTI_DCF_PortBio_Sampling") %>% 
    #filter(grepl("27.9.a.n", DEstratumName)) #%>%
        filter(grepl(paste(species, collapse = "|"), DEstratumName))
   janitor:: tabyl(DE_H5, DEstratumName)
   
    SD_H5 <- H5$SD %>% select(SDid, DEid, SDinst)
    
    OS_H5 <- H5$OS %>%
      mutate(locode = OSlocode,
             date = lubridate::date(OSsamDate)) %>%
      select(OSid, SDid, locode, date) %>%
      distinct()
    
    LE_H5 <- H5$LE %>%
      mutate(date = lubridate::date(LEdate),
             quarter = quarter(date),
             year = year(date)) %>%
      select(LEid, VDid,  date, quarter, year,
             barco = LEencrVessCode,
             # LEmetier5, LEmetier6, metier_group=LEgear,
             area = LEarea,
             locode = LElocode) %>%
mutate(
        FMU = ifelse(
          area == "27.8.c", "27.8.c.e",
          ifelse(area == "27.9.a", "27.9.a.n", area)
        )
      ) %>%
      distinct()
    
    SS_H5 <- H5$SS %>%
      filter(SSspecListName == "AZTI - Market Bio Sampling") %>%
      select(SSid, LEid, SLid, SSspecListName)
    
    SA_H5 <- H5$SA %>%
      mutate(cod.FAO = SAspeCodeFAO) %>%
      select(SAid, SSid, SAspeCode, cod.FAO, SAfishManUnit,
             CatchCategory = SAcatchCat,
             SAcommCat, SAcommCatScl) %>%
      filter(cod.FAO %in% species) %>%
      filter( SAcommCatScl == "ES-AZTI")
    
    BV_H5 <- H5$BV %>%
      filter(BVvalUnitScale %in% c("Lengthmm", "Ageyear")) %>%
      filter(grepl("PIL|HOM|ANE|MAC", BVunitName)) %>% 
      select(BVid, SAid, BVfishId, BVvalueMeas, BVvalUnitScale)
    
    # VD_H5 <- H5$VD %>% select(VDid, vessel = VDencrVessCode)
    
    H5_clean <- DE_H5 %>%
      left_join(SD_H5, by = "DEid") %>%
      inner_join(OS_H5, by = "SDid") %>%
      left_join(LE_H5, by = c("year", "locode", "date"),
                relationship = "many-to-many") %>%
      left_join(SS_H5) %>%
      inner_join(SA_H5) %>%
      left_join(BV_H5, by = "SAid") %>%
      #left_join(VD_H5, by = "VDid") %>%
      # filter(area == "27.8.c", !is.na(SAcommCatScl)) %>%
      select(where(~ !(all(is.na(.)) || (is.character(.) && all(. == "")))))
    
    return(H5_clean)
  }
 if (!is.null(target_year)) {
    H7_clean <- H7_clean %>%
      filter(year == target_year)

    H5_clean <- H5_clean %>%
      filter(year == target_year)
  }
  
  # --------------------------------------------------------------------------
  # 4. Apply cleaners
  # --------------------------------------------------------------------------
  H7_clean <- clean_H7(H7)
  H5_clean <- clean_H5(H5)
  
  #--------------------------------------------------------------------------
  # 4.2. Harmonize FishingArea (FMU) for H7 and H5
  # --------------------------------------------------------------------------
  
  # --- H7: derive FMU from DEstratumName ---
  H7_clean <- H7_clean %>%
    mutate(
      # Calculamos el FMU extraído del nombre del estrato
      temp_fmu = substring(DEstratumName, 12, 24),
      # Si es MAC, mantenemos el 'area' que ya traía el dataframe.
      # Si es cualquier otra especie, usamos el FMU extraído.
      area = ifelse(cod.FAO == "MAC", substring(area, 1,6), temp_fmu)
    ) %>% 
    #select(-temp_fmu) %>% 
    as.data.frame()
  
  # --- H5: convert 27.8.c → 27.8.c.e ---
  H5_clean <- H5_clean %>%
    mutate(
     
      # Si es cualquier otra especie, usamos el FMU extraído.
      temp_fmu = ifelse(cod.FAO == "MAC" & area=='27.8.c', '27.8.c.e', area
    )) %>% 
    as.data.frame()
  
  tabyl(H5_clean, area)
  # --------------------------------------------------------------------------
  # 5. Pivot to wide (Length + Age)
  # --------------------------------------------------------------------------
  pivot_to_wide <- function(df) {
    df %>%
      filter(BVvalUnitScale %in% c("Lengthmm", "Ageyear")) %>%
      select(-BVid) %>%
      
      pivot_wider(
        names_from = BVvalUnitScale,
        values_from = BVvalueMeas
      ) %>%distinct() %>% 
      mutate(
        Lengthmm = as.numeric(Lengthmm),
        Age = as.numeric(Ageyear),
        length = if_else(
          cod.FAO %in% round_half_species,
          round((Lengthmm / 10) * 2) / 2,
          round(Lengthmm / 10)
        )
      ) %>%
   filter(!is.na(Age), !is.na(length)) %>%
      select(-Lengthmm, -Ageyear) %>% arrange(length) %>% as.data.frame()
  }
  
  H7_wide <- pivot_to_wide(H7_clean) %>% as.data.frame()
  H5_wide <- pivot_to_wide(H5_clean)%>% as.data.frame()
  
  #
  janitor::  tabyl (H5_wide,DEstratumName, area)
  head (H7_wide) %>% arrange(BVfishId)

  
  # --------------------------------------------------------------------------
  # 6. Bind H7 + H5
  # --------------------------------------------------------------------------
 combined <- bind_rows(H7_wide, H5_wide) %>%
    select(
      -LEid, -VDid, -vessel, -LElocType,
      -CatchCategory, -SAselectMeth, -SAlowHierarchy, -SAcommCat,
      -quarter, -DEstratumName, -date, -locode
    ) %>%
    distinct()
  janitor::  tabyl (combined, cod.FAO)
  # --------------------------------------------------------------------------
  # 7. Domain totals (denominators for proportions)
  # --------------------------------------------------------------------------
  dominio_totales <- combined %>%
    filter(!is.na(Age), !is.na(length)) %>%
    group_by(area, FMU, cod.FAO, semester) %>%
    dplyr::summarise(
      num_samples = n_distinct(OSid, na.rm = TRUE),
      otholits = n_distinct(BVfishId),
      .groups = "drop"
    )

  dominio_bylab <- combined %>%
    filter(!is.na(Age), !is.na(length)) %>%
    group_by(SAcommCatScl, area, FMU, cod.FAO, semester) %>%
    dplyr::summarise(
      num_samples = n_distinct(OSid, na.rm = TRUE),
      otholits = n_distinct(BVfishId),
      .groups = "drop"
    )

  
# --------------------------------------------------------------------------
  # 8. Build ALK grouped (by laboratory and global)
  # --------------------------------------------------------------------------
  ALK_bylab <- combined %>%
    filter(!is.na(Age), !is.na(length)) %>%
    group_by(FMU, cod.FAO, SAcommCatScl, semester, length, Age) %>%
    distinct() %>%
    dplyr::mutate(n = n()) %>%
    ungroup() %>%
    arrange(BVfishId) %>%
    as.data.frame() %>%
    select(-BVfishId, -SSid, -OSid, -DEid, -SDid, -SAid) %>%
    unique() %>%
    group_by(SAcommCatScl, FMU, cod.FAO, semester, length) %>%
    dplyr::mutate(suma = sum(n)) %>%
    left_join(
      dominio_bylab,
      by = c("SAcommCatScl", "area", "FMU", "cod.FAO", "semester")
    ) %>%
    group_by(SAcommCatScl, FMU, area, cod.FAO, semester, length) %>%
    mutate(prop = n / suma) %>%
    ungroup() %>%
    arrange(Age) %>%
    as.data.frame()

  ALK_grouped <- combined %>%
    filter(!is.na(Age), !is.na(length)) %>%
    group_by(FMU, cod.FAO, semester, length, Age) %>%
    distinct() %>%
    dplyr::mutate(n = n()) %>%
    ungroup() %>%
    arrange(BVfishId) %>%
    as.data.frame() %>%
    select(year, area, FMU, semester, cod.FAO, Age, length, n) %>%
    unique() %>%
    group_by(FMU, cod.FAO, semester, length) %>%
    dplyr::mutate(suma = sum(n)) %>%
    left_join(
      dominio_totales,
      by = c("area", "FMU", "cod.FAO", "semester")
    ) %>%
    group_by(FMU, area, cod.FAO, semester, length) %>%
    mutate(prop = n / suma) %>%
    ungroup() %>%
    arrange(Age) %>%
    as.data.frame()

   # --------------------------------------------------------------------------
  # 9. Otoliths by QUARTER (RDBES)
  # --------------------------------------------------------------------------
  otol_by_Q_RDBES <- bind_rows(H7_wide, H5_wide)

  otol_by_Q_RDBES <- otol_by_Q_RDBES %>%
    group_by(year, quarter, FMU) %>%
    dplyr::summarise(
      otholits = n_distinct(BVfishId),
      num_samples = n_distinct(OSid),
      numPSU = n_distinct(LEid),
      .groups = "drop"
    ) %>%
    as.data.frame()


  # --------------------------------------------------------------------------
  # 10. Return everything
  # --------------------------------------------------------------------------
  return(list(
    H7_wide = H7_wide,
    H5_wide = H5_wide,
    combined_wide = combined,
    ALK_RDBES = ALK_grouped,
    ALK_bylab = ALK_bylab,
    otol_by_Q_RDBES = otol_by_Q_RDBES
  ))
}


# =============================================================================
# EXAMPLE OF USE
#
# Update the input file paths for the data release being processed.
# Set target_year to the working year, or NULL to include all available years.
#
# path_H7 <- "boot/initial/data/H7_2025_H.zip"
# path_H5 <- "boot/initial/data/H5_2025.zip"
#
# result <- build_alk_from_H7_H5(
#   path_H7 = path_H7,
#   path_H5 = path_H5,
#   species = "PIL",
#   target_year = 2025
# )
#
# To retain all years:
# result_all_years <- build_alk_from_H7_H5(
#   path_H7 = path_H7,
#   path_H5 = path_H5,
#   species = "PIL",
#   target_year = NULL
# )
# =============================================================================

ALK_funcion <- result$ALK_grouped
tabyl(ALK_funcion,SAcommCatScl,area, cod.FAO)

ALK<-ALK_funcion
ALK<-ALK_grouped
FSA::headtail(ALK)
tabyl(ALK, cod.FAO)

setwd("D:/Usuarios/jlcebrian/Nextcloud/RDBES/2026")

packs <- c("dplyr", "data.table", "janitor", "readr", "readxl", "lubridate", 
           "stringr", "icesVocab", "icesSD", "tidyr", "FSA", "collapse", "icesTAF")

invisible(lapply(packs, function(pkg) {
  if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg)
  library(pkg, character.only = TRUE)
}))

# Rutas de utilidades
source("boot/initial/utilities/get_clean_codes.R")
source("boot/initial/utilities/funciones/asignar_subDiv.R")
source("boot/initial/utilities/funciones/asignar_FMU.R")
source("boot/initial/utilities/funciones/calc_weight_to_use.R")
source("boot/initial/utilities/funciones/calc_numbercaught.R")
source("boot/initial/utilities/funciones/standardize_HI.R")
source("boot/initial/utilities/funciones/standardize_rdbes.R")
source("boot/initial/utilities/funciones/formatear_intercatch.R")

########################################
# 1. PARÁMETROS Y CÓDIGOS SEMILLA
########################################
codes  <- get_clean_codes()
stocks <- c("mac.27.nea", "pil.27.8c9a")

# Parámetros biológicos (a, b) y de gestión (FMU)
PARAMETERS <- fread("boot/initial/data/PARAMETROS_Samp_V2.csv", encoding = "Latin-1") %>%
  select(Year = ActiveYear, ExpertGroup, Stock = StockKeyLabel, Q, cod.FAO,
          SpeciesName ,
          FMU =  'Fisheries management unit', speciesCode, area, a, b) %>%
  filter(cod.FAO %in% c("MAC", "ANE", "HOM", "PIL")) %>% 
  mutate(
    area = ifelse(
      grepl("^[0-9][a-z]$", area),
      paste0("27.", substr(area, 1, 1), ".", substr(area, 2, 2)),
      area
    )
  ) %>% 
 # filter(Stock %in% stocks) %>%
  mutate(
    area = case_when(
      ExpertGroup == "WGHANSA" & area %in% c("27.8.c", "27.9.a") ~ as.character(FMU),
      TRUE ~ as.character(area) # Lo que no cumpla lo anterior, se queda igual
    )
  ) %>%
  filter(cod.FAO %in% c("MAC", "ANE", "HOM", "PIL")) %>% 
  unique()

########################################
# 2. CARGA Y LIMPIEZA DE TABLAS RDBES (Muestreo)
########################################

# Helper para limpiar columnas vacías/NAs
clean_empty <- function(df) df %>% select(where(~ !(all(is.na(.)) || (is.character(.) && all(. == "")))))

SA <- fread("boot/initial/data/Sample.csv", encoding = "Latin-1") %>%
  fselect(SAid, SSid, SamplingScheme = SAcommSizeCatScale, CatchCategory = SAcatchCategory, 
          speciesCode = SAspeciesCode, SAspeciesCodeFAO, SAsex, SAcommSizeCat, 
          SAtotalWeightLive, SAsampleWeightLive, SAfisheriesManagementUnit) %>%
  filter(SAspeciesCodeFAO %in% c("PIL", "MAC", "ANE", "HOM"), SAtotalWeightLive > 0) %>%
  mutate(speciesCode = as.character(speciesCode),
         cod.FAO= SAspeciesCodeFAO)  %>%clean_empty()

FM <- fread("boot/initial/data/FrequencyMeasure.csv", encoding = "Latin-1") %>%
  fselect(FMid, SAid, FMclassMeasured, FMnumberAtUnit,
          FMtypeMeasured, FMtypeAssessment, FMconversionFactorAssessment) %>% clean_empty()

SS <- fread("boot/initial/data/SpeciesSelection.csv", encoding = "Latin-1") %>%
  filter(SSspeciesListName != "AZTI - Market Bio Sampling") %>%
  fselect(SSid, LEid, SLid, SpeciesList = SSspeciesListName)  %>% unique()

LE <- fread("boot/initial/data/LandingEvent.csv", encoding = "Latin-1") %>%
  fselect(Country = LEcountry, LEid, OSid, LEmetier6, LEarea, LEunitName,
          LEdate, LOCODE = LElocode, #Vessel = LEencryptedVesselCode,
          LEfisheriesManagementUnit) %>%
  clean_empty()

SL <- fread("boot/initial/data/SpeciesList.csv", encoding = "Latin-1") %>%
  fselect(SLid,  SpeciesList = SLspeciesListName, year= SLyear,
          CatchCategory=SLcatchFraction)

########################################
# 3. CONSTRUCCIÓN DE TABLA 'Samp' (Biología)
########################################

Samp <- SA %>%
  # 1. Uniones estratégicas: Usar by explicito evita comprobaciones lentas de R
  left_join(SS) %>%
  left_join(FM) %>%
  left_join(LE) %>%
  left_join(SL) %>%
  
  # 2. Filtrado temprano: Cuanto antes quitemos filas, más rápido irá el resto
  filter(!is.na(FMclassMeasured), !is.na(SAspeciesCodeFAO)) %>%
  filter(LEarea %in% c("27.8.c", "27.9.a")) %>%
  
  # 3. Procesamiento de fechas optimizado
  mutate(
    Country = "ES",
    date = as.Date(LEdate), # as.Date es más rápido que ymd si el formato es estándar
    month = month(date),
    Q = quarter(date),
    cod.FAO = SAspeciesCodeFAO,
    metier6 = LEmetier6,
    unitName = LEunitName,
    # Combinamos mutates para evitar pasar por el dataset varias veces
    FMU = case_when(
      SamplingScheme == "ES-IEO"  ~ SAfisheriesManagementUnit,
      SamplingScheme == "ES-AZTI" ~ LEfisheriesManagementUnit,
      TRUE                        ~ NA_character_
    ),
    # Lógica de área por stock
    AREA = case_when(
      cod.FAO  == "MAC" ~ as.character(LEarea),
      cod.FAO  == "PIL" ~ FMU,
      TRUE                      ~ as.character(FMU)
    ),
    area = substring(AREA, 1, 8),
    speciesCode = as.integer(speciesCode)
  ) %>% select(-LEfisheriesManagementUnit, -SAfisheriesManagementUnit)  %>%
  
  # 5. Limpieza final
  distinct()
Samp <-  Samp %>%
  left_join(
    PARAMETERS %>% select(-FMU),
    by = c(
     "AREA"= "area",
      "cod.FAO",
      "Q",
      "speciesCode"
    )
  )
Samp <- Samp %>% distinct() %>%
  mutate(
    length = as.numeric(FMclassMeasured / 10),
    meanweight = round((a * (length + 0.5)^b) / 1000, 3),  # kg
    totalWeightLive_kg  = SAtotalWeightLive / 1000,
    sampleWeightLive_kg = SAsampleWeightLive / 1000,
    N = FMnumberAtUnit,
    Npond = (totalWeightLive_kg * N) / sampleWeightLive_kg
  ) %>% rename (quarter =Q)
headtail(Samp)


LD<-Samp %>% group_by(cod.FAO, Stock,Q )


library(tidyr)
library(ggplot2)
library(purrr)
library(gridExtra)
library(cowplot)
install.packages("ggpmisc")
library(ggpmisc)
#prepare_alk <- function(ALK) {
  
  ALK %>% 
    mutate(
      length     = as.numeric(length),
      domainAge  = paste0(quarter, "_", area),
      semester   = ifelse(quarter %in% c(1, 2), 1, 2)
    )%>%
    group_by(cod.FAO, semester, area) %>%
    summarise(
    #  alk_lengths = list(sort(unique(length))),
      alk_lengths = list({
        raw <- sort(unique(length))
        
        # Usamos first(cod.FAO) para evitar el error
        if (first(cod.FAO) %in% c("ANE", "PIL")) {
          seq(min(raw), max(raw), by = 0.5)
        } else {
          seq(min(raw), max(raw), by = 1)
        }
      }),
      
      n_otoliths = sum(n, na.rm = TRUE),
      alk_min = min(length, na.rm = TRUE),
      alk_max = max(length, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    as.data.frame()
}
prepare_alk <- function(ALK) {
 ALK %>% 
    mutate(
      length    = as.numeric(length),
      semester  = ifelse(quarter %in% c(1, 2), 1, 2)
    ) %>%
    group_by(cod.FAO, semester,temp_fmu, area,num_samples) %>%
    summarise(
      # Tallas REALMENTE muestreadas, sin rellenar huecos
      alk_lengths = list(sort(unique(length))),
      
      n_otoliths = sum(n, na.rm = TRUE),
      alk_min    = min(length, na.rm = TRUE),
      alk_max    = max(length, na.rm = TRUE),
  
      .groups    = "drop"
    ) %>%
    as.data.frame()
}

prepare_distriage <- function(Samp) {
  
Samp %>% #filter(!area %in% c('27.8.a', '27.8.b')) %>%
   # mutate(
    #  length = case_when(
     #   cod.FAO == c("MAC", "HOM") ~ round(length, 0),  
      #  cod.FAO == c("ANE", "PIL") ~ round(length, 1),  
       # TRUE             ~ length             
      #)
   # ) %>% 
    mutate( semester   = ifelse(Q %in% c(1, 2), 1, 2)) %>% 
    filter(!is.na(length), length < 60 ) %>%
    group_by(cod.FAO, semester, FMU,area) %>%
    summarise(
      min_length = min(length),
      max_length = max(length),
     # catch_lengths = list(sort(unique(length))),
     catch_lengths = list({
       raw <- sort(unique(length))
       
       # Usamos first(cod.FAO) para evitar el error
       if (first(cod.FAO) %in% c("ANE", "PIL")) {
         seq(min(raw), max(raw), by = 0.5)
       } else {
         seq(min(raw), max(raw), by = 1)
       }
     })
  
    ) %>%
    as.data.frame()
}
library(purrr)

create_tile_data <- function(ALK, DISTRIAGE) {
  
  cat("\n=== Preparing ALK and DISTRIAGE ===\n")
  
  alk_data <- prepare_alk(ALK) 
 
  dist_data <- prepare_distriage(Samp)
  
  tile_base <- dist_data %>%
    rowwise() %>%
    mutate(
      all_lengths = list(
        if (is.finite(min_length) && is.finite(max_length)) {
          
          # ANE y PIL → paso de 0.5 cm
          if (cod.FAO %in% c("ANE", "PIL")) {
            seq(min_length, max_length, by = 0.5)
            
            # MAC → paso de 1 cm
          } else {
            seq(min_length, max_length, by = 1)
          }
          
        } else {
          numeric(0)
        }
      )
    ) %>%
    unnest(all_lengths) %>%
    ungroup() %>%
    as.data.frame()
  
  
  tile_data <- tile_base %>%
    left_join(
      alk_data,
      by = c("semester", "area","FMU"="temp_fmu",
               "cod.FAO")
    ) %>%
    mutate(
      has_alk = !is.na(n_otoliths) & n_otoliths > 0,
      
      in_alk = map2_lgl(
        all_lengths,
        alk_lengths,
        ~ if (is.null(.y) || length(.y) == 0) FALSE else .x %in% .y
      ),
      
      ## Clasificar
      tile_type = case_when(
        !has_alk ~ "No ALK",
        in_alk ~ "✓  Length Coverage by ALK",
        TRUE ~ "⚠  Partial: Gap in Sizes"
      ),
      
      ## Etiqueta para eje Y
      domain_label = sprintf("Q%s - %s", semester, area)
    ) %>%
    ## Reordenar dominios
    mutate(
      domain_label = factor(domain_label),
      domain_label = reorder(domain_label, -as.numeric(interaction(semester, area)))
    )
  table_df <-   alk_data %>%
    filter(!is.na(  n_otoliths)) %>%
    group_by(cod.FAO,temp_fmu,area, semester) %>%
    summarise(
      #Samples = unique(num_samples, na.rm = TRUE),
      Ages = sum( unique(n_otoliths, na.rm = TRUE)),
      samples = sum(unique(num_samples)),
      .groups = "drop_last"
    )
  
  ## Contar huecos
  n_gaps <- sum(tile_data$tile_type == "⚠  Partial: Gap in Sizes")
  n_covered <- sum(tile_data$tile_type == "✓  Length Coverage by ALK")
  n_no_alk <- sum(tile_data$tile_type == "No ALK")
  
  cat(sprintf("\n=== Resumen ===\n"))
  cat(sprintf("✓  Length Coverage by ALK: %d lengths\n", n_covered))
  cat(sprintf("⚠  Partial: Gap in Sizes: %d gaps\n", n_gaps))
  cat(sprintf("✗ No ALK: %d lengths\n\n", n_no_alk))
  
  return(tile_data)
}

###############################################################################
### STEP 4 — PLOT ALK COVERAGE
###############################################################################


plot_alk_coverage <- function(tile_data, table_df) {
  tile_data <- tile_data %>%
    mutate(all_lengths = as.numeric(levels(all_lengths))[all_lengths])

  tile_data_plot <- tile_data %>%
    group_by(cod.FAO, semester) %>%
    filter(n() > 0) %>%
    ungroup() %>%
    # Importante: redroplear los factores para que facet_wrap 
    # no intente crear paneles para niveles inexistentes
    mutate(
      cod.FAO  = factor(cod.FAO),
      semester = factor(semester)
    )
  
  p_tile <- ggplot(tile_data, aes(x = all_lengths, 
                                  
                                  y = area)) +
   # geom_tile(aes(fill = tile_type, 
    #              width = ifelse(cod.FAO %in% c("ANE", "PIL"), 0.5, 1)),
     #         color = "black", 
      #        linewidth = 0.3)  +
    
    geom_tile(aes(fill = tile_type,
                  width = ifelse(cod.FAO %in% c("ANE", "PIL"), 0.49, 0.9)),
              color = "black",
              linewidth = 0.3)+
    facet_grid( semester~ cod.FAO , scales = "free_x")  +
   # scale_x_continuous(
    # #breaks = function(x) {
     #   x <- x[is.finite(x)]          # eliminar Inf/-Inf de paneles vacíos
      #  if (length(x) == 0) return(numeric(0))
       # step <- if (diff(range(x)) <= 15) 0.5 else 1
      #  seq(floor(min(x) * 2) / 2,
       #     ceiling(max(x) * 2) / 2,
        #    by = step)
    #  }
#    ) +
    
    scale_fill_manual(
      values = c(
        "✓  Length Coverage by ALK" = "#00ACC1",
        "⚠  Partial: Gap in Sizes"  = "#FFB300",
        "No ALK"                    = "#E53935"
      ),
      name = "Status"
    ) +
    
    labs(
      title    = "ALK Coverage vs Catch Lengths",
      subtitle = "Green = Covered | Amber = Internal Gap | Red = No ALK",
      x        = "Length (cm)",
      y        = "Domain (Quarter - Area)"
    ) +
    
   
    scale_x_discrete(guide = guide_axis(n.dodge = 2))  +
    
    theme_bw(11) +
    theme(
      plot.title       = element_text(face = "bold", size = 11),
      plot.subtitle    = element_text(size = 9, color = "gray40"),
      strip.text       = element_text(face = "bold", size = 9),
      strip.background = element_rect(fill = "gray90", color = NA),
      panel.grid.minor = element_blank(),
      legend.position  = "right",
      legend.justification = c("right", "top"),
      legend.background    = element_rect(fill = alpha("white", 0.8),
                                          color = "grey80"),
      legend.box.margin    = margin(2, 2, 2, 2)
    ) +
    
    geom_text(
      data = tile_data,
      aes(
        x = min_length - ifelse(cod.FAO %in% c("PIL", "ANE"), 0.75, 1.5),
        y = area,
        label = ifelse(is.finite(min_length),
                       sprintf("←%d", round(min_length)),
                       NA_character_)
      ),
      hjust = 1, size = 2, fontface = "bold", color = "gray30"
    ) +
    
    geom_text(
      data = tile_data,
      aes(
        x = max_length + ifelse(cod.FAO %in% c("PIL", "ANE"), 2.5, 5),
        y = area,
        label = ifelse(is.finite(max_length),
                       sprintf("%d→", round(max_length)),
                       NA_character_)
      ),
      hjust = 1, size = 2, fontface = "bold", color = "gray30"
    )
  
  table_grob <- tableGrob(
    table_df,
    rows = NULL,
    theme = ttheme_default(base_size = 5)
  )
  
  final_plot <- ggdraw(p_tile) +
    draw_grob(table_grob, x = 0.84, y = 0.4, width = 0.13, height = 0.05)
  
  final_plot
}
###############################################################################
### STEP 5 — ALL-IN-ONE FUNCTION
###############################################################################

analyze_alk_simple <- function(ALK, Samp) {
  
  tile_data <- create_tile_data(ALK,Samp)
  final_plot <- plot_alk_coverage(tile_data )   #, table_df)
  
  gaps <- tile_data %>%
    filter(tile_type == "⚠  Partial: Gap in Sizes") %>%
    group_by(domain_label, cod.FAO, semester, area) %>%
    summarise(
      n_gaps = n(),
      gap_lengths = paste(all_lengths, collapse = ", "),
      .groups = "drop"
    ) %>%
    arrange(desc(n_gaps)) 
  
  summary <- tile_data %>%
    group_by(domain_label, Stock, cod.FAO, semester, area) %>%
    summarise(
      n_total = n(),
      n_covered = sum(tile_type == "Covered"),
      n_gaps = sum(tile_type == "Gap"),
      n_no_alk = sum(tile_type == "No ALK"),
      pct_covered = round(n_covered / n_total * 100, 1),
      n_otoliths = first(n_otoliths),
      .groups = "drop"
    ) %>%
    arrange(desc(n_gaps))
  
  return(list(
    tile_data = tile_data,
    final_plot = final_plot,
    gaps = gaps,
    summary = summary
  ))
}
library(ggplot2)
results <- analyze_alk_simple(ALK, Samp)
print(results$final_plot)
results$summary
results$gaps










ggplot(tile_data, aes(x = all_lengths, y = area)) + # 1. Quitar el factor()
  
  geom_tile(aes(fill = tile_type), 
            color = "black", 
            linewidth = 0.4,
            width = 0.5) + # 2. Definir el ancho (ajusta a 0.5 o 1 según tu dato)
  
  scale_fill_manual(
    values = c(
      "✓  Length Coverage by ALK" = "#00ACC1",
      "⚠  Partial: Gap in Sizes"  = "#FFB300",
      "No ALK"                    = "#E53935"
    ),
    name = "Status"
  ) +
  # 3. Opcional: Si quieres que los números se vean como en tu gráfico original
  scale_x_continuous(breaks = seq(min(tile_data$all_lengths), 
                                  max(tile_data$all_lengths), 1)) +
  
  labs(
    title    = "ALK Coverage vs Catch Lengths",
    subtitle = "Green = Covered | Amber = Internal Gap | Red = No ALK",
    x        = "Length (cm)",
    y        = "Domain (Quarter - Area)"
  ) +
  
  facet_wrap(~ cod.FAO + semester, scales = "free_x")



headtail(dist_data)
LD<-filter(Samp, cod.FAO=="ANE")
target_lengths <- sort(as.numeric(unique(LD$AgeLength)))
target_lengths <- target_lengths[!is.na(target_lengths)]
cat("Rango objetivo:", range(target_lengths), "| n tallas:", length(target_lengths), "\n")

age_levels <- sort(unique(ALK2$Age))
cat("Edades:", age_levels, "\n")
ALK2<-filter(ALK, cod.FAO=="ANE") %>% mutate(semester= ifelse(quarter %in% c(1,2), 1,2))
# ============================================================
# 2. EXPANDIR ALK2 AL RANGO COMPLETO POR QUARTER
# ============================================================
# Convertir a formato ancho (Length × Age) por quarter
ALK_wide2 <- ALK2 %>%
  dplyr::select( cod.FAO,semester,area, length, Age, n) %>%
  # Suma por si hay duplicados
  group_by(semester,cod.FAO, area, length, Age) %>%
  summarise(n = sum(n), .groups = "drop") %>%
  # Formato ancho
  pivot_wider(names_from = Age, values_from = n,
              names_sort = TRUE, values_fill = 0) %>%
  rename(Length = length)

age_cols <- as.character(age_levels)
cat("Columnas de edad:", age_cols, "\n")

# Expandir tallas faltantes dentro de cada quarter
ALK_wide2 <- ALK_wide2 %>%
  group_by(cod.FAO,semester,area) %>%
  complete(Length = target_lengths) %>%
  mutate(across(all_of(age_cols), ~ replace_na(., 0))) %>%
  arrange(semester, Length) %>%
  ungroup()

cat("Dimensiones tras expansión:", dim(ALK_wide2), "\n")
cat("Semesters:", unique(ALK_wide2$semester), "\n")

# ============================================================
# 3. FUNCIÓN DE RELLENO POR QUARTER
# ============================================================
fill_ALK_semester <- function(df_q) {
  
  q <- unique(df_q$semester)
  cat("Procesando semester:", q, "\n")
  
  lengths_vec <- df_q$Length
  age_mat     <- as.matrix(df_q[, age_cols])
  row_sums    <- rowSums(age_mat)
  has_data    <- row_sums > 0
  
  cat("  Tallas con datos:", sum(has_data), "| sin datos:", sum(!has_data), "\n")
  cat("  Rango con datos:", range(lengths_vec[has_data]), "\n")
  
  # Proporciones fila a fila
  prop_mat <- age_mat
  for (i in which(has_data)) {
    prop_mat[i, ] <- age_mat[i, ] / row_sums[i]
  }
  
  prop_filled <- prop_mat
  
  # Interpolación/extrapolación columna a columna
  for (j in seq_len(ncol(prop_mat))) {
    col_vals <- prop_mat[, j]
    
    if (sum(has_data) >= 2) {
      col_interp <- approx(
        x      = lengths_vec[has_data],
        y      = col_vals[has_data],
        xout   = lengths_vec,
        method = "linear",
        rule   = 2   # extrapola extremos con valor más cercano
      )$y
      
      empty_rows <- which(!has_data)
      if (length(empty_rows) > 0) {
        prop_filled[empty_rows, j] <- col_interp[empty_rows]
      }
    }
  }
  
  # Re-normalizar → cada fila suma 1
  new_sums <- rowSums(prop_filled)
  new_sums[new_sums == 0] <- 1
  ALK_prop <- prop_filled / new_sums
  
  cat("  Rango sumas por fila:", round(range(rowSums(ALK_prop)), 4), "\n")
  
  result <- data.frame(Semester = q, Length = lengths_vec, ALK_prop)
  colnames(result) <- c("Semester", "Length", age_cols)
  return(result)
}

# ============================================================
# 4. APLICAR POR QUARTER
# ============================================================
ALK_filled <- ALK_wide2 %>%
  group_by(area, cod.FAO,semester) %>%
  group_split() %>%
  lapply(fill_ALK_semester) %>%
  bind_rows()

cat("\nDimensiones finales:", dim(ALK_filled), "\n")
cat("Semesters:", unique(ALK_filled$Semester), "\n")
cat("Rango tallas:", range(ALK_filled$Length), "\n")
print(round(head(ALK_filled, 20), 4))



prepare_alk <- function(ALK) {
  ALK_filled %>% 
    mutate(
      length    = as.numeric(length),
      semester  = ifelse(quarter %in% c(1, 2), 1, 2)
    ) %>%
    group_by(cod.FAO, semester, area) %>%
    summarise(
      # Tallas REALMENTE muestreadas, sin rellenar huecos
      alk_lengths = list(sort(unique(length))),
      
      n_otoliths = sum(n, na.rm = TRUE),
      alk_min    = min(length, na.rm = TRUE),
      alk_max    = max(length, na.rm = TRUE),
      .groups    = "drop"
    ) %>%
    as.data.frame()
}