############################################################
#  SALA SITUACIONAL — DIABETES MELLITUS
#  DIRIS LIMA NORTE 2022-2026  |  Shiny v5.4.1
#
#  ═══════════════════════════════════════════════════════
#  CAMBIOS v5.4 (sobre v5.3):
#  ═══════════════════════════════════════════════════════
#  [v5.4-A] "FICHAS" → "CASOS" en TODO el dashboard:
#           Menú, banners, títulos, KPIs, etiquetas,
#           tooltips, tablas y descargas.
#
#  [v5.4-B] FIX DONUT "DIRIS Lima Norte vs Otras":
#           Ubigeos malformados (0,1 → "000001") pasaban
#           el filtro nchar==6 y se clasificaban como
#           "Otra DIRESA/DIRIS" incorrectamente.
#           Fix: validar que los 2 primeros dígitos del
#           ubigeo estén en el rango 01–25 (depts. Perú).
#           Solo así se acepta como ubigeo válido.
#           El donut ahora muestra "Otra DIRESA/DIRIS"
#           con la etiqueta visible y color correcto.
#
#  [v5.4-C] DESCARGAS → SOLO RESÚMENES EJECUTIVOS:
#           Ningún botón de descarga entrega la base
#           cruda. Todos generan resúmenes tabulares
#           profesionales equivalentes a los que se
#           muestran en las tablas del dashboard:
#           - dl_seg / dl_seg2 → Resumen por RIS × EESS
#           - dl_fic / dl_fic2 → Resumen por RIS × Distrito
#           - dl_red           → Resumen por RIS
#           - dl_dist          → Resumen por Distrito
#           Adicionalmente se agregan 2 hojas extra por
#           archivo (comorbilidades y medicamentos).
############################################################

options(scipen = 999, warn = -1)

# ============================================================
# 1. PAQUETES
# ============================================================
paquetes <- c(
  "shiny","shinydashboard","shinyWidgets","shinycssloaders",
  "readxl","dplyr","tidyr","stringr","lubridate",
  "janitor","purrr","forcats",
  "ggplot2","scales","plotly","DT","viridis","writexl"
)
nuevos <- paquetes[!paquetes %in% installed.packages()[,1]]
if (length(nuevos)) install.packages(nuevos, repos="https://cran.r-project.org", quiet=TRUE)
suppressPackageStartupMessages(lapply(paquetes, library, character.only=TRUE))

# ============================================================
# 2. RUTAS  ← solo el nombre del archivo (string)
# ============================================================
RUTA_FICHAS      <- "BASE_FICHAS_UNIDAS.rds"
RUTA_SEGUIMIENTO <- "BASE_SEGUIMIENTO_UNIDO.rds"

# ============================================================
# 3. UBIGEOS DIRIS LIMA NORTE
# ============================================================
UBIGEOS_DIRIS <- c("150102","150106","150110","150112",
                   "150117","150125","150128","150135","150139")
UBIGEO_NOMBRE <- c(
  "150102"="ANCON",       "150106"="CARABAYLLO",
  "150110"="COMAS",       "150112"="INDEPENDENCIA",
  "150117"="LOS OLIVOS",  "150125"="PUENTE PIEDRA",
  "150128"="RIMAC",       "150135"="SAN MARTIN DE PORRES",
  "150139"="SANTA ROSA"
)

# ============================================================
# 4. HELPERS GLOBALES
# ============================================================
fmt_n <- function(x) format(round(x), big.mark=",", scientific=FALSE)

safe_sum <- function(df, col_name) {
  if (col_name %in% names(df)) sum(df[[col_name]] == 1, na.rm=TRUE)
  else 0L
}

# [v5.4-B] Validador de ubigeo peruano
# Acepta solo ubigeos con dpto entre 01-25 y exactamente 6 dígitos
es_ubigeo_valido <- function(ub) {
  !is.na(ub) &
    nchar(ub) == 6 &
    suppressWarnings(!is.na(as.integer(ub))) &
    as.integer(substr(ub, 1, 2)) >= 1 &
    as.integer(substr(ub, 1, 2)) <= 25
}

# ── CURSO DE VIDA — 5 grupos MINSA ENT ─────────────────────
curso_vida <- function(edad) {
  case_when(
    edad <  12 ~ "Niño (< 12 años)",
    edad <  18 ~ "Adolescente (12-17 años)",
    edad <  30 ~ "Joven (18-29 años)",
    edad <  60 ~ "Adulto (30-59 años)",
    edad >= 60 ~ "Adulto Mayor (≥ 60 años)",
    TRUE       ~ "Sin dato"
  )
}

ORDEN_CV <- c(
  "Niño (< 12 años)",
  "Adolescente (12-17 años)",
  "Joven (18-29 años)",
  "Adulto (30-59 años)",
  "Adulto Mayor (≥ 60 años)",
  "Sin dato"
)

etiq_instruc <- c(
  "1"="Primaria incompleta","2"="Primaria completa",
  "3"="Secundaria incompleta","4"="Secundaria completa",
  "5"="Sup. técnica incompleta","6"="Sup. técnica completa",
  "7"="Sup. univ. incompleta","8"="Sup. univ. completa"
)
ORDEN_INSTRUC <- c(as.character(etiq_instruc), "Sin dato")

# ============================================================
# PALETAS GLOBALES
# ============================================================
COL_SEXO <- c(
  "Hombre"   = "#1565C0",
  "Mujer"    = "#E91E8C",
  "Sin dato" = "#B0BEC5"
)

COL_STATUS <- c(
  "CONTROLADO"    = "#1B8A4E",
  "DESCOMPENSADO" = "#E67E22",
  "COMPLICADO"    = "#C0392B",
  "MUERTO"        = "#212F3C",
  "SIN CLASIFICAR"= "#7F8C8D",
  "SIN DATO"      = "#D5D8DC"
)

PALETA <- c(
  "#1A5276","#2E86C1","#1B8A4E","#E67E22",
  "#C0392B","#7D3C98","#148F77","#CA6F1E","#17A589"
)

# ============================================================
# 5. CARGAR CASOS (antes: fichas)
# ============================================================
leer_casos <- function() {
  # ── Lee el RDS directamente (bases ya unidas) ──────────────
  raw <- tryCatch(readRDS(RUTA_FICHAS), error = function(e) {
    cat("Error leyendo BASE_FICHAS_UNIDAS.rds:", e$message, "\n")
    return(NULL)
  })
  if (is.null(raw) || !nrow(raw)) return(NULL)
  raw <- clean_names(raw)
  
  # [v5.4-B] Detección robusta de ubigeo — prioriza columna correcta
  col_ub <- if ("ubigeo_res"   %in% names(raw)) "ubigeo_res"
  else if ("ubigeo_res_3" %in% names(raw)) "ubigeo_res_3"
  else if ("dist_res"     %in% names(raw)) "dist_res"
  else NA_character_
  
  vec_ub <- if (!is.na(col_ub)) {
    ub <- str_pad(str_remove_all(as.character(raw[[col_ub]]), "[^0-9]"), 6, "left", "0")
    # [v5.4-B] Solo aceptar ubigeos peruanos válidos (depto 01-25)
    ifelse(es_ubigeo_valido(ub), ub, NA_character_)
  } else rep(NA_character_, nrow(raw))
  
  raw$ubigeo_dist_pre <- vec_ub
  
  raw$tiempo_enf_fic <- if ("tmpenf1" %in% names(raw))
    suppressWarnings(as.numeric(raw$tmpenf1))
  else NA_real_
  
  # [v5.4-B] Columna sulfolinurea (nombre real en la base)
  # Se mapea a nombre estándar 'sulfonilurea' para consistencia
  if ("sulfolinurea" %in% names(raw) && !"sulfonilurea" %in% names(raw)) {
    raw$sulfonilurea <- raw$sulfolinurea
  }
  
  raw %>% mutate(
    dni        = as.character(dni),
    fecha_cap  = suppressWarnings(as.Date(fecha_cap)),
    fecha_nac  = suppressWarnings(as.Date(fecha_nac)),
    anio_cap   = year(fecha_cap),
    edad       = suppressWarnings(as.numeric(edad)),
    imc_num    = suppressWarnings(as.numeric(imc)),
    
    sexo_lbl = case_when(
      sexo %in% c("1",1) ~ "Hombre",
      sexo %in% c("2",2) ~ "Mujer",
      TRUE               ~ "Sin dato"),
    
    grupo_edad = case_when(
      edad < 30  ~ "< 30 años", edad < 40 ~ "30-39 años",
      edad < 50  ~ "40-49 años",edad < 60 ~ "50-59 años",
      edad < 70  ~ "60-69 años",edad >= 70 ~ "≥ 70 años",
      TRUE ~ "Sin dato"),
    grupo_edad = factor(grupo_edad,
                        levels=c("< 30 años","30-39 años","40-49 años",
                                 "50-59 años","60-69 años","≥ 70 años","Sin dato")),
    
    curso_vida_lbl = curso_vida(edad),
    curso_vida_lbl = factor(curso_vida_lbl, levels=ORDEN_CV),
    
    instruccion_lbl = case_when(
      as.character(instruccion) %in% names(etiq_instruc) ~
        etiq_instruc[as.character(instruccion)],
      TRUE ~ "Sin dato"),
    instruccion_lbl = factor(instruccion_lbl, levels=ORDEN_INSTRUC),
    
    tcaso_lbl = case_when(
      tcaso %in% c("1",1) ~ "Caso Nuevo",
      tcaso %in% c("2",2) ~ "Caso Prevalente",
      TRUE ~ "Sin dato"),
    
    tdiabetes_lbl = case_when(
      tdiabetes %in% c("1",1) ~ "DM Tipo 1",
      tdiabetes %in% c("2",2) ~ "DM Tipo 2",
      tdiabetes %in% c("3",3) ~ "DM Gestacional",
      tdiabetes %in% c("4",4) ~ "DM Secundaria",
      tdiabetes %in% c("5",5) ~ "Prediabetes",
      tdiabetes %in% c("6",6) ~ "No clasificada",
      TRUE ~ "Otro"),
    
    tseguro_lbl = case_when(
      as.character(tseguro) == "1"  ~ "SIS",
      as.character(tseguro) == "11" ~ "ESSALUD regular",
      as.character(tseguro) == "17" ~ "ESSALUD pensionista",
      as.character(tseguro) == "6"  ~ "Sanidad FF.AA./PNP",
      as.character(tseguro) == "7"  ~ "Privado prepago",
      as.character(tseguro) == "10" ~ "Otro seguro",
      is.na(tseguro) | as.character(tseguro) == "0" ~ "Sin seguro",
      TRUE ~ "Otro ESSALUD/seguro"),
    
    imc_cat = case_when(
      imc_num < 18.5 ~ "Bajo peso", imc_num < 25 ~ "Normal",
      imc_num < 30   ~ "Sobrepeso", imc_num >= 30 ~ "Obesidad",
      TRUE ~ "Sin dato"),
    
    ubigeo_dist  = ubigeo_dist_pre,
    distrito_res = case_when(
      ubigeo_dist %in% names(UBIGEO_NOMBRE) ~ UBIGEO_NOMBRE[ubigeo_dist],
      !is.na(ubigeo_dist) ~ "Otro distrito",
      TRUE ~ "Sin ubigeo"),
    es_diris = ubigeo_dist %in% UBIGEOS_DIRIS,
    
    # [v5.4-B] pertenece_diris ahora usa es_ubigeo_valido via ubigeo_dist
    # Si ubigeo_dist es NA (ubigeo inválido filtrado) → "Sin dato"
    pertenece_diris = case_when(
      es_diris                          ~ "DIRIS Lima Norte",
      !is.na(ubigeo_dist) & !es_diris  ~ "Otra DIRESA/DIRIS",
      TRUE                              ~ "Sin dato"),
    
    red_corta = str_remove(redes, "R\\.I\\.S\\. "),
    red_corta = str_remove(red_corta, "^\\("),
    red_corta = str_remove(red_corta, "\\)$"),
    red_corta = if_else(str_detect(red_corta, "^RIS"), red_corta,
                        paste0("RIS ", red_corta)),
    fuente = "CASOS"
  ) %>% select(-ubigeo_dist_pre)
}

# ============================================================
# 6. CARGAR SEGUIMIENTO
# ============================================================
leer_seguimiento <- function() {
  # ── Lee el RDS directamente (bases ya unidas) ──────────────
  df <- tryCatch(readRDS(RUTA_SEGUIMIENTO), error = function(e) {
    cat("Error leyendo BASE_SEGUIMIENTO_UNIDO.rds:", e$message, "\n")
    return(NULL)
  })
  if (is.null(df) || !nrow(df)) return(NULL)
  df <- clean_names(df)
  
  # [v5.4-B] Normalizar sulfolinurea → sulfonilurea en seguimiento también
  if ("sulfolinurea" %in% names(df) && !"sulfonilurea" %in% names(df)) {
    df$sulfonilurea <- df$sulfolinurea
  }
  
  col_tenf <- if ("tenf1"      %in% names(df)) "tenf1"
  else if ("tenf"       %in% names(df)) "tenf"
  else if ("tiempo_enf" %in% names(df)) "tiempo_enf"
  else NA_character_
  df$tiempo_enf_raw <- if (!is.na(col_tenf))
    suppressWarnings(as.numeric(df[[col_tenf]]))
  else NA_real_
  
  df %>% mutate(
    dni        = as.character(dni),
    fecha_con  = suppressWarnings(as.Date(fecha_con)),
    anio       = year(fecha_con),
    mes_num    = month(fecha_con),
    semana     = isoweek(fecha_con),
    trimestre  = paste0("T", quarter(fecha_con)),
    edad       = suppressWarnings(as.numeric(edad)),
    hemoglic   = suppressWarnings(as.numeric(hemoglic)),
    hemoglic   = na_if(hemoglic, 0),
    glicemia   = suppressWarnings(as.numeric(glicemia)),
    imc_num    = suppressWarnings(as.numeric(imc)),
    sistolica  = suppressWarnings(as.numeric(sistolica)),
    diastolica = suppressWarnings(as.numeric(diastolica)),
    trigliceridos = if ("trigliceridos" %in% names(.)) suppressWarnings(as.numeric(trigliceridos)) else NA_real_,
    ldl        = if ("ldl"       %in% names(.)) suppressWarnings(as.numeric(ldl))        else NA_real_,
    hdl        = if ("hdl"       %in% names(.)) suppressWarnings(as.numeric(hdl))        else NA_real_,
    col_total  = if ("col_total" %in% names(.)) suppressWarnings(as.numeric(col_total))  else NA_real_,
    creatinina = if ("creatinina"%in% names(.)) suppressWarnings(as.numeric(creatinina)) else NA_real_,
    consultas_n = suppressWarnings(as.numeric(consultas)),
    hospi_n     = suppressWarnings(as.numeric(hospitalizaciones)),
    tiempo_enf  = tiempo_enf_raw,
    
    across(any_of(c("hta","obesidad","displidemia","anemia","higado","etiroidea",
                    "cancer","tbc","tabaquismo","neuropatia","noproliferativa",
                    "proliferativa","sinamputacion","conamputacion","nefropatia",
                    "enfisquemica","enfcerebrovascular","enfarterial","hipoglicemia",
                    "metformina","sulfonilurea","inhibidores","insulinanph","insulinaa",
                    "glitazonas","glifozinas","agonistas","tratamiento","educacion")),
           ~suppressWarnings(as.numeric(.x))),
    
    status_lbl = case_when(
      status %in% c("1",1) ~ "CONTROLADO",
      status %in% c("2",2) ~ "COMPLICADO",
      status %in% c("3",3) ~ "MUERTO",
      status %in% c("4",4) ~ "DESCOMPENSADO",
      status %in% c("0",0) ~ "SIN CLASIFICAR",
      TRUE ~ "SIN DATO"),
    status_lbl = factor(status_lbl,
                        levels=c("CONTROLADO","DESCOMPENSADO","COMPLICADO",
                                 "MUERTO","SIN CLASIFICAR","SIN DATO")),
    
    imc_cat = case_when(
      imc_num < 18.5 ~ "Bajo peso", imc_num < 25 ~ "Normal",
      imc_num < 30   ~ "Sobrepeso", imc_num >= 30 ~ "Obesidad",
      TRUE ~ "Sin dato"),
    imc_cat = factor(imc_cat,
                     levels=c("Bajo peso","Normal","Sobrepeso","Obesidad","Sin dato")),
    
    grupo_edad = case_when(
      edad < 30  ~ "< 30 años", edad < 40 ~ "30-39 años",
      edad < 50  ~ "40-49 años",edad < 60 ~ "50-59 años",
      edad < 70  ~ "60-69 años",edad >= 70 ~ "≥ 70 años",
      TRUE ~ "Sin dato"),
    grupo_edad = factor(grupo_edad,
                        levels=c("< 30 años","30-39 años","40-49 años",
                                 "50-59 años","60-69 años","≥ 70 años","Sin dato")),
    
    curso_vida_lbl = curso_vida(edad),
    curso_vida_lbl = factor(curso_vida_lbl, levels=ORDEN_CV),
    
    hba1c_cat = case_when(
      hemoglic < 7  ~ "Controlado (<7%)",
      hemoglic < 8  ~ "Aceptable (7-7.9%)",
      hemoglic < 9  ~ "Descontrolado (8-8.9%)",
      hemoglic >= 9 ~ "Muy descontrolado (≥9%)",
      TRUE ~ "Sin medición"),
    hba1c_cat = factor(hba1c_cat,
                       levels=c("Controlado (<7%)","Aceptable (7-7.9%)",
                                "Descontrolado (8-8.9%)","Muy descontrolado (≥9%)","Sin medición")),
    
    cumplimiento_lbl = case_when(
      cumplimiento %in% c("1",1) ~ "Cumple",
      cumplimiento %in% c("2",2) ~ "No cumple",
      cumplimiento %in% c("3",3) ~ "Iniciando",
      TRUE ~ "Sin dato"),
    
    pa_cat = case_when(
      sistolica < 120 & diastolica < 80          ~ "Óptima (<120/80 mmHg)",
      sistolica < 130 & diastolica < 80          ~ "Normal",
      (sistolica >= 130 & sistolica < 140) |
        (diastolica >= 80 & diastolica < 90)     ~ "Normal alta",
      sistolica >= 140 | diastolica >= 90        ~ "HTA (≥140/90 mmHg)",
      TRUE ~ "Sin dato"),
    pa_cat = factor(pa_cat,
                    levels=c("Óptima (<120/80 mmHg)","Normal","Normal alta",
                             "HTA (≥140/90 mmHg)","Sin dato")),
    
    red_corta = str_remove(redes, "R\\.I\\.S\\. "),
    red_corta = str_remove(red_corta, "^\\("),
    red_corta = str_remove(red_corta, "\\)$"),
    red_corta = if_else(str_detect(red_corta, "^RIS"), red_corta,
                        paste0("RIS ", red_corta)),
    fuente = "SEGUIMIENTO"
  ) %>% select(-tiempo_enf_raw)
}

# ============================================================
# 7. CARGA AL ARRANCAR
# ============================================================
cat("⏳ Cargando casos...\n")
CASOS <- tryCatch(leer_casos(), error=function(e){cat("Error casos:",e$message,"\n");NULL})
cat("⏳ Cargando seguimiento...\n")
SEG   <- tryCatch(leer_seguimiento(), error=function(e){cat("Error seg:",e$message,"\n");NULL})
if (is.null(CASOS)) stop("No se cargaron CASOS.")
if (is.null(SEG))   stop("No se cargó SEGUIMIENTO.")
cat("✔ Casos:",nrow(CASOS),"| Seguimiento:",nrow(SEG),"\n")

# [v5.4-B] Verificar distribución de pertenece_diris post-fix
cat("✔ Distribución DIRIS:\n")
print(table(CASOS$pertenece_diris, useNA="ifany"))

CASOS_JOIN <- CASOS %>%
  select(dni, distrito_res, ubigeo_dist, pertenece_diris, es_diris,
         sexo_lbl, tcaso_lbl, tdiabetes_lbl, instruccion_lbl, tseguro_lbl) %>%
  distinct(dni, .keep_all=TRUE)

SEG_E <- SEG %>%
  left_join(CASOS_JOIN, by="dni", suffix=c("","_cas"))

# Unificar instruccion_lbl
if (!"instruccion_lbl" %in% names(SEG_E) && "instruccion_lbl_cas" %in% names(SEG_E)) {
  SEG_E$instruccion_lbl <- SEG_E$instruccion_lbl_cas
} else if ("instruccion_lbl_cas" %in% names(SEG_E)) {
  SEG_E$instruccion_lbl <- coalesce(
    as.character(SEG_E$instruccion_lbl),
    as.character(SEG_E$instruccion_lbl_cas))
  SEG_E$instruccion_lbl <- factor(SEG_E$instruccion_lbl, levels=ORDEN_INSTRUC)
}

cat("✔ Join ubigeo:",sum(!is.na(SEG_E$distrito_res)),"registros\n")

# Opciones de filtros
REDES_OPTS     <- sort(unique(na.omit(SEG$redes)))
ANIOS_OPTS     <- sort(unique(na.omit(SEG$anio)))
ANIOS_CAS_OPTS <- sort(unique(na.omit(CASOS$anio_cap)))
DIRESA_OPTS    <- sort(unique(na.omit(CASOS$pertenece_diris)))
DISTRITOS_OPTS <- sort(unique(na.omit(CASOS$distrito_res[CASOS$distrito_res!="Sin ubigeo"])))
TDIABT_OPTS    <- sort(unique(na.omit(CASOS$tdiabetes_lbl)))
EESS_OPTS_ALL  <- sort(unique(na.omit(SEG_E$establecimiento)))

# ============================================================
# 8. FILTROS
# ============================================================
sel_all <- function(val, opts) {
  if (is.null(val) || length(val) == 0) opts else val
}

f_seg <- function(red, anio, mes, status, eess=NULL) {
  red_v    <- sel_all(red,    REDES_OPTS)
  anio_v   <- sel_all(anio,   ANIOS_OPTS)
  mes_v    <- sel_all(mes,    1:12)
  status_v <- sel_all(status, c("CONTROLADO","DESCOMPENSADO","COMPLICADO","MUERTO","SIN CLASIFICAR","SIN DATO"))
  eess_v   <- sel_all(eess,   EESS_OPTS_ALL)
  SEG_E %>% filter(
    redes           %in% red_v,
    anio            %in% as.numeric(anio_v),
    mes_num         %in% as.numeric(mes_v),
    as.character(status_lbl) %in% status_v,
    establecimiento %in% eess_v)
}

f_cas <- function(anio, diresa, dist, tdiab) {
  anio_v   <- sel_all(anio,   ANIOS_CAS_OPTS)
  diresa_v <- sel_all(diresa, DIRESA_OPTS)
  dist_v   <- sel_all(dist,   DISTRITOS_OPTS)
  tdiab_v  <- sel_all(tdiab,  TDIABT_OPTS)
  CASOS %>% filter(
    anio_cap        %in% as.numeric(anio_v),
    pertenece_diris %in% diresa_v,
    distrito_res    %in% c(dist_v, "Sin ubigeo"),
    tdiabetes_lbl   %in% tdiab_v)
}

# ============================================================
# 9. HELPERS DE RESUMEN PARA DESCARGAS [v5.4-C]
# ============================================================
resumen_seg_ris <- function(d) {
  d %>% group_by(RIS=red_corta) %>%
    summarise(
      `N° Atenciones`  = n(),
      `N° EESS`        = n_distinct(establecimiento),
      `% Controlado`   = round(mean(status_lbl=="CONTROLADO",    na.rm=TRUE)*100,1),
      `% Descomp.`     = round(mean(status_lbl=="DESCOMPENSADO", na.rm=TRUE)*100,1),
      `% Complicado`   = round(mean(status_lbl=="COMPLICADO",    na.rm=TRUE)*100,1),
      `% Fallecido`    = round(mean(status_lbl=="MUERTO",        na.rm=TRUE)*100,1),
      `HbA1c Media (%)` = round(mean(hemoglic,                   na.rm=TRUE),2),
      `% HbA1c <7%`    = round(mean(hba1c_cat=="Controlado (<7%)",na.rm=TRUE)*100,1),
      `Glicemia Media (mg/dL)` = round(mean(glicemia,            na.rm=TRUE),1),
      `% HTA`          = round(mean(hta==1,                      na.rm=TRUE)*100,1),
      `% Obesidad`     = round(mean(obesidad==1,                 na.rm=TRUE)*100,1),
      `% Metformina`   = round(mean(metformina==1,               na.rm=TRUE)*100,1),
      `% Sulfonilureas`= round(mean(sulfonilurea==1,             na.rm=TRUE)*100,1),
      `% Insulina NPH` = round(mean(insulinanph==1,              na.rm=TRUE)*100,1),
      `% Ins. Análoga` = round(mean(insulinaa==1,                na.rm=TRUE)*100,1),
      `% Glifozinas`   = round(mean(glifozinas==1,               na.rm=TRUE)*100,1),
      `% GLP-1`        = round(mean(agonistas==1,                na.rm=TRUE)*100,1),
      `% Cumple Tto.`  = round(mean(cumplimiento_lbl=="Cumple",  na.rm=TRUE)*100,1),
      `% Educ. DM`     = round(mean(educacion==1,                na.rm=TRUE)*100,1),
      `Edad Media`     = round(mean(edad,                        na.rm=TRUE),1),
      .groups="drop") %>%
    filter(!is.na(RIS)) %>% arrange(desc(`N° Atenciones`))
}

resumen_seg_eess <- function(d) {
  d %>% group_by(RIS=red_corta, EESS=establecimiento) %>%
    summarise(
      `N° Atenciones`   = n(),
      `% Controlado`    = round(mean(status_lbl=="CONTROLADO",    na.rm=TRUE)*100,1),
      `% Descomp.`      = round(mean(status_lbl=="DESCOMPENSADO", na.rm=TRUE)*100,1),
      `% Complicado`    = round(mean(status_lbl=="COMPLICADO",    na.rm=TRUE)*100,1),
      `% Fallecido`     = round(mean(status_lbl=="MUERTO",        na.rm=TRUE)*100,1),
      `HbA1c Media (%)` = round(mean(hemoglic,                    na.rm=TRUE),2),
      `% HbA1c <7%`     = round(mean(hba1c_cat=="Controlado (<7%)",na.rm=TRUE)*100,1),
      `Glicemia Media`  = round(mean(glicemia,                    na.rm=TRUE),1),
      `% HTA`           = round(mean(hta==1,                      na.rm=TRUE)*100,1),
      `% Obesidad`      = round(mean(obesidad==1,                 na.rm=TRUE)*100,1),
      `% Metformina`    = round(mean(metformina==1,               na.rm=TRUE)*100,1),
      `% Cumple Tto.`   = round(mean(cumplimiento_lbl=="Cumple",  na.rm=TRUE)*100,1),
      `% Educ. DM`      = round(mean(educacion==1,                na.rm=TRUE)*100,1),
      `Edad Media`      = round(mean(edad,                        na.rm=TRUE),1),
      .groups="drop") %>%
    filter(!is.na(RIS), !is.na(EESS)) %>% arrange(desc(`N° Atenciones`))
}

resumen_casos_ris <- function(d) {
  d %>% group_by(RIS=redes, Distrito=distrito_res) %>%
    summarise(
      `N° Casos`       = n(),
      `% Caso Nuevo`   = round(mean(tcaso_lbl=="Caso Nuevo",    na.rm=TRUE)*100,1),
      `% DM Tipo 2`    = round(mean(tdiabetes_lbl=="DM Tipo 2", na.rm=TRUE)*100,1),
      `% DM Tipo 1`    = round(mean(tdiabetes_lbl=="DM Tipo 1", na.rm=TRUE)*100,1),
      `% DM Gestac.`   = round(mean(tdiabetes_lbl=="DM Gestacional",na.rm=TRUE)*100,1),
      `% DM Secundaria`= round(mean(tdiabetes_lbl=="DM Secundaria",na.rm=TRUE)*100,1),
      `% Mujer`        = round(mean(sexo_lbl=="Mujer",          na.rm=TRUE)*100,1),
      `Edad Media`     = round(mean(edad,                       na.rm=TRUE),1),
      `% SIS`          = round(mean(tseguro_lbl=="SIS",         na.rm=TRUE)*100,1),
      `% ESSALUD`      = round(mean(str_detect(tseguro_lbl,"ESSALUD"),na.rm=TRUE)*100,1),
      `% Sin Seguro`   = round(mean(tseguro_lbl=="Sin seguro",  na.rm=TRUE)*100,1),
      `% DIRIS LN`     = round(mean(es_diris,                   na.rm=TRUE)*100,1),
      .groups="drop") %>%
    filter(!is.na(RIS)) %>% arrange(desc(`N° Casos`))
}

resumen_comorbilidades <- function(d) {
  N <- nrow(d)
  tibble(
    Categoría  = c(rep("COMORBILIDAD",9), rep("COMPLICACIÓN",10)),
    Indicador  = c(
      "Hipertensión Arterial","Dislipidemia","Obesidad","Enf. Tiroidea","Anemia",
      "Hígado Graso","Cáncer","TBC Activa","Tabaquismo",
      "Neuropatía Periférica","Nefropatía Diabética","Enf. Arterial Periférica",
      "Retinopatía No Prolif.","Retinopatía Prolif.",
      "Pie Diabético s/Amputación","Pie Diabético c/Amputación",
      "Enf. Cardíaca Isquémica","Enf. Cerebrovascular","Hipoglicemia"),
    `N° Atenciones` = c(
      safe_sum(d,"hta"),safe_sum(d,"displidemia"),safe_sum(d,"obesidad"),
      safe_sum(d,"etiroidea"),safe_sum(d,"anemia"),safe_sum(d,"higado"),
      safe_sum(d,"cancer"),safe_sum(d,"tbc"),safe_sum(d,"tabaquismo"),
      safe_sum(d,"neuropatia"),safe_sum(d,"nefropatia"),safe_sum(d,"enfarterial"),
      safe_sum(d,"noproliferativa"),safe_sum(d,"proliferativa"),
      safe_sum(d,"sinamputacion"),safe_sum(d,"conamputacion"),
      safe_sum(d,"enfisquemica"),safe_sum(d,"enfcerebrovascular"),
      safe_sum(d,"hipoglicemia"))
  ) %>%
    mutate(`Prevalencia (%)` = round(`N° Atenciones`/N*100,1)) %>%
    arrange(Categoría, desc(`N° Atenciones`))
}

resumen_medicamentos <- function(d) {
  N <- nrow(d)
  tibble(
    Fármaco = c("Metformina","Sulfonilureas","Inhib. DPP-4","Insulina NPH",
                "Insulina Análoga","Glitazonas","Glifozinas","Agonistas GLP-1",
                "Tto. No Farmacológico","Educación DM"),
    `N° Atenciones` = c(
      safe_sum(d,"metformina"),safe_sum(d,"sulfonilurea"),safe_sum(d,"inhibidores"),
      safe_sum(d,"insulinanph"),safe_sum(d,"insulinaa"),safe_sum(d,"glitazonas"),
      safe_sum(d,"glifozinas"),safe_sum(d,"agonistas"),safe_sum(d,"tratamiento"),
      safe_sum(d,"educacion"))
  ) %>%
    mutate(`% Atenciones` = round(`N° Atenciones`/N*100,1)) %>%
    arrange(desc(`N° Atenciones`))
}

# ============================================================
# 10. UI — [v5.4-A] "CASOS" reemplaza "FICHAS" en toda la UI
# ============================================================
ui <- dashboardPage(skin="blue",
                    dashboardHeader(
                      title=tags$span("🏥 SALA SITUACIONAL | DIABETES MELLITUS",
                                      style="font-size:13px;font-weight:bold;color:white;"),
                      titleWidth=365),
                    
                    dashboardSidebar(width=280,
                                     sidebarMenu(id="menu",
                                                 menuItem("🏠 Resumen General",             tabName="resumen",  icon=icon("home")),
                                                 menuItem("🦠 Epidemiológico (Seguimiento)", tabName="epi",      icon=icon("chart-line")),
                                                 # [v5.4-A] "Casos" en lugar de "Fichas"
                                                 menuItem("🗂️ Casos / Ubigeo",               tabName="casos",    icon=icon("map-marker-alt")),
                                                 menuItem("🩺 Clínico",                      tabName="clinico",  icon=icon("heartbeat")),
                                                 menuItem("⚙ Operacional",                   tabName="oper",     icon=icon("cogs")),
                                                 menuItem("📋 Tablas",                       tabName="tablas",   icon=icon("table")),
                                                 menuItem("📥 Descargas",                    tabName="descarga", icon=icon("download"))
                                     ),
                                     tags$hr(style="border-color:#2C3E50;margin:4px 12px;"),
                                     
                                     tags$div(style="padding:5px 12px 2px;color:#7FB3D3;font-size:10px;
                    font-weight:bold;letter-spacing:1px;","📋 FILTROS — SEGUIMIENTO"),
                                     tags$div(style="padding:0 8px;",
                                              pickerInput("f_red","🏥 RIS (Red de Salud)",
                                                          choices=REDES_OPTS, selected=REDES_OPTS, multiple=TRUE,
                                                          options=list(`actions-box`=TRUE,`live-search`=TRUE,title="Todas las RIS",
                                                                       `selected-text-format`="count > 1",`count-selected-text`="{0} RIS")),
                                              pickerInput("f_eess","🏨 Establecimiento",
                                                          choices=EESS_OPTS_ALL, selected=EESS_OPTS_ALL, multiple=TRUE,
                                                          options=list(`actions-box`=TRUE,`live-search`=TRUE,title="Todos",
                                                                       `selected-text-format`="count > 1",
                                                                       `count-selected-text`="{0} establecimientos",
                                                                       `live-search-placeholder`="Buscar EESS...")),
                                              pickerInput("f_anio","📅 Año",
                                                          choices=ANIOS_OPTS, selected=ANIOS_OPTS, multiple=TRUE,
                                                          options=list(`actions-box`=TRUE,title="Todos")),
                                              pickerInput("f_mes","📆 Mes",
                                                          choices=setNames(1:12,c("Enero","Febrero","Marzo","Abril","Mayo","Junio",
                                                                                  "Julio","Agosto","Septiembre","Octubre","Noviembre","Diciembre")),
                                                          selected=1:12, multiple=TRUE,
                                                          options=list(`actions-box`=TRUE,title="Todos")),
                                              pickerInput("f_status","📊 Estado Clínico",
                                                          choices=c("CONTROLADO","DESCOMPENSADO","COMPLICADO","MUERTO","SIN CLASIFICAR","SIN DATO"),
                                                          selected=c("CONTROLADO","DESCOMPENSADO","COMPLICADO","MUERTO","SIN CLASIFICAR","SIN DATO"),
                                                          multiple=TRUE,
                                                          options=list(`actions-box`=TRUE,title="Todos"))
                                     ),
                                     tags$hr(style="border-color:#2C3E50;margin:5px 12px;"),
                                     
                                     # [v5.4-A] "CASOS" en el título del bloque de filtros
                                     tags$div(style="padding:5px 12px 2px;color:#F0B27A;font-size:10px;
                    font-weight:bold;letter-spacing:1px;","🗂️ FILTROS — CASOS / DISTRITO"),
                                     tags$div(style="padding:0 8px;",
                                              pickerInput("f_anio_cas","📅 Año captación",
                                                          choices=ANIOS_CAS_OPTS, selected=ANIOS_CAS_OPTS, multiple=TRUE,
                                                          options=list(`actions-box`=TRUE,title="Todos")),
                                              pickerInput("f_diresa","🏛️ DIRESA / DIRIS",
                                                          choices=DIRESA_OPTS, selected=DIRESA_OPTS, multiple=TRUE,
                                                          options=list(`actions-box`=TRUE,title="Todas")),
                                              pickerInput("f_dist","🗺️ Distrito",
                                                          choices=DISTRITOS_OPTS, selected=DISTRITOS_OPTS, multiple=TRUE,
                                                          options=list(`actions-box`=TRUE,`live-search`=TRUE,title="Todos",
                                                                       `selected-text-format`="count > 1",`count-selected-text`="{0} distritos")),
                                              pickerInput("f_tdiab","🩺 Tipo diabetes",
                                                          choices=TDIABT_OPTS, selected=TDIABT_OPTS, multiple=TRUE,
                                                          options=list(`actions-box`=TRUE,title="Todos"))
                                     ),
                                     tags$hr(style="border-color:#2C3E50;margin:5px 12px;"),
                                     
                                     tags$div(style="padding:0 12px 6px;",
                                              actionBttn("aplicar","▶ APLICAR FILTROS",
                                                         style="material-flat",color="primary",size="sm",block=TRUE),
                                              tags$div(style="margin-top:4px;"),
                                              actionBttn("reset","↺ RESTABLECER",
                                                         style="material-flat",color="default",size="sm",block=TRUE),
                                              tags$div(style="margin-top:6px;"),
                                              downloadButton("dl_seg","⬇ Seguimiento (Resumen)",
                                                             style="width:100%;background:#1A5276;color:white;border:none;
               border-radius:4px;padding:6px;font-weight:bold;"),
                                              tags$div(style="margin-top:4px;"),
                                              downloadButton("dl_fic","⬇ Casos (Resumen)",
                                                             style="width:100%;background:#E67E22;color:white;border:none;
               border-radius:4px;padding:6px;font-weight:bold;")
                                     ),
                                     tags$div(style="padding:4px 12px;color:#566573;font-size:10px;",
                                              "DIRIS Lima Norte | Epidemiología | 2026")
                    ),
                    
                    dashboardBody(
                      tags$head(tags$style(HTML("
      body,.content-wrapper{background:#ECF0F1!important;}
      .skin-blue .main-header .logo,
      .skin-blue .main-header .navbar{background:#1A5276!important;}
      .skin-blue .main-sidebar{background:#17202A!important;}
      .skin-blue .main-sidebar .sidebar .sidebar-menu .active a,
      .skin-blue .main-sidebar .sidebar .sidebar-menu a:hover{
        background:#2E86C1!important;border-left:3px solid #F39C12;}
      .kpi-box{background:white;border-radius:10px;padding:14px 8px;
        text-align:center;box-shadow:0 2px 8px rgba(0,0,0,.10);
        margin-bottom:12px;border-left:5px solid;
        transition:transform .18s,box-shadow .18s;}
      .kpi-box:hover{transform:translateY(-3px);box-shadow:0 5px 14px rgba(0,0,0,.15);}
      .kpi-value{font-size:28px;font-weight:900;line-height:1.1;}
      .kpi-label{font-size:10px;color:#7F8C8D;font-weight:700;
        letter-spacing:.4px;text-transform:uppercase;margin-top:3px;}
      .kpi-sub{font-size:10px;color:#AAB7B8;margin-top:2px;}
      .graf-card{background:white;border-radius:10px;padding:13px;
        margin-bottom:12px;box-shadow:0 2px 8px rgba(0,0,0,.08);}
      .graf-title{font-size:12px;font-weight:700;color:#1A5276;
        margin-bottom:7px;border-bottom:2px solid #2E86C1;padding-bottom:4px;}
      .graf-title-cas{font-size:12px;font-weight:700;color:#E67E22;
        margin-bottom:7px;border-bottom:2px solid #E67E22;padding-bottom:4px;}
      .banner-seg{background:linear-gradient(135deg,#1A5276,#2980B9);
        color:white;border-radius:7px;padding:7px 14px;
        margin-bottom:8px;font-size:12px;font-weight:600;}
      .banner-cas{background:linear-gradient(135deg,#784212,#E67E22);
        color:white;border-radius:7px;padding:7px 14px;
        margin-bottom:8px;font-size:12px;font-weight:600;}
      .sec-tit{font-size:11px;font-weight:700;letter-spacing:1px;
        margin:6px 0 3px;padding:3px 0;}
      .nota-clinica{background:#EAF2FF;border-left:4px solid #2E86C1;
        padding:6px 12px;border-radius:5px;margin-bottom:8px;
        font-size:11px;color:#154360;}
      .leyenda-hombre{color:#1565C0;font-weight:bold;}
      .leyenda-mujer{color:#E91E8C;font-weight:bold;}
    "))),
                      
                      tabItems(
                        
                        # ═══════════════ RESUMEN ═══════════════
                        tabItem(tabName="resumen",
                                uiOutput("ban_seg"), uiOutput("ban_cas"),
                                tags$p("▌ INDICADORES DE SEGUIMIENTO CLÍNICO",
                                       class="sec-tit",style="color:#1A5276;"),
                                fluidRow(
                                  uiOutput("kpi_total"),uiOutput("kpi_ctrl"),uiOutput("kpi_desc"),
                                  uiOutput("kpi_comp"),uiOutput("kpi_fall")
                                ),
                                fluidRow(
                                  uiOutput("kpi_edad"),uiOutput("kpi_hba1c"),uiOutput("kpi_hta"),
                                  uiOutput("kpi_obes"),uiOutput("kpi_metf")
                                ),
                                # [v5.4-A] "INDICADORES DE CASOS"
                                tags$p("▌ INDICADORES DE CASOS",class="sec-tit",style="color:#E67E22;"),
                                fluidRow(
                                  uiOutput("kf_total"),uiOutput("kf_nuevo"),uiOutput("kf_dm2"),
                                  uiOutput("kf_diris"),uiOutput("kf_dist")
                                ),
                                tags$p("▌ SEGUIMIENTO — GRÁFICOS RESUMEN",class="sec-tit",style="color:#1A5276;"),
                                fluidRow(
                                  column(6,div(class="graf-card",
                                               div(class="graf-title","Estado Clínico de Pacientes (Distribución %)"),
                                               withSpinner(plotlyOutput("g_pie",height="320px"),color="#1A5276"))),
                                  column(6,div(class="graf-card",
                                               div(class="graf-title","Curva Epidémica — N° Atenciones Mensuales"),
                                               withSpinner(plotlyOutput("g_curva",height="320px"),color="#1A5276")))
                                ),
                                # [v5.4-A] "CASOS — GRÁFICOS RESUMEN"
                                tags$p("▌ CASOS — GRÁFICOS RESUMEN",class="sec-tit",style="color:#E67E22;"),
                                fluidRow(
                                  column(6,div(class="graf-card",
                                               div(class="graf-title-cas","Tipo de Diabetes Mellitus Captada"),
                                               withSpinner(plotlyOutput("g_res_tdiab",height="280px"),color="#E67E22"))),
                                  column(6,div(class="graf-card",
                                               div(class="graf-title-cas","Captaciones por Año — Caso Nuevo vs Prevalente"),
                                               withSpinner(plotlyOutput("g_res_tcaso",height="280px"),color="#E67E22")))
                                )
                        ),
                        
                        # ═══════════════ EPIDEMIOLÓGICO ═══════════════
                        tabItem(tabName="epi",
                                uiOutput("ban_seg2"),
                                fluidRow(
                                  column(6,div(class="graf-card",
                                               div(class="graf-title","N° de Atenciones por RIS"),
                                               withSpinner(plotlyOutput("g_red",height="330px"),color="#1A5276"))),
                                  column(6,div(class="graf-card",
                                               div(class="graf-title","Distribución de Estado Clínico por RIS (%)"),
                                               withSpinner(plotlyOutput("g_est_red",height="330px"),color="#1A5276")))
                                ),
                                fluidRow(
                                  column(6,div(class="graf-card",
                                               div(class="graf-title","N° Atenciones por Grupo Etario"),
                                               withSpinner(plotlyOutput("g_edad",height="300px"),color="#1A5276"))),
                                  column(6,div(class="graf-card",
                                               div(class="graf-title","Estado Clínico por Curso de Vida — 5 Grupos MINSA (%)"),
                                               withSpinner(plotlyOutput("g_cv_seg",height="300px"),color="#1A5276")))
                                ),
                                fluidRow(
                                  column(6,div(class="graf-card",
                                               div(class="graf-title","Curva Epidémica por Semana Epidemiológica (SE)"),
                                               withSpinner(plotlyOutput("g_semana",height="290px"),color="#1A5276"))),
                                  column(6,div(class="graf-card",
                                               div(class="graf-title","Top 12 EESS con Mayor Carga de Atenciones"),
                                               withSpinner(plotlyOutput("g_top",height="290px"),color="#1A5276")))
                                )
                        ),
                        
                        # ═══════════════ CASOS / UBIGEO [v5.4-A] ═══════════════
                        tabItem(tabName="casos",
                                uiOutput("ban_cas2"),
                                tags$div(style="background:#FEF9E7;border-left:4px solid #F39C12;
                        padding:7px 12px;border-radius:6px;margin-bottom:10px;
                        font-size:11px;color:#7D6608;",
                                         "⚠️ Gráficos de CASOS (captación). Los filtros Distrito / DIRESA / Tipo DM
           aplican exclusivamente aquí. Los gráficos clínicos (comorbilidades,
           complicaciones, medicamentos) se leen directamente de la base de casos."),
                                
                                tags$p("▌ DISTRIBUCIÓN GEOGRÁFICA Y CAPTACIÓN",
                                       class="sec-tit",style="color:#E67E22;"),
                                fluidRow(
                                  column(6,div(class="graf-card",
                                               div(class="graf-title-cas","N° Casos por Distrito de Residencia"),
                                               withSpinner(plotlyOutput("g_dist",height="360px"),color="#E67E22"))),
                                  column(6,div(class="graf-card",
                                               # [v5.4-B] Título correcto para el donut corregido
                                               div(class="graf-title-cas","DIRIS Lima Norte vs Otras DIRESA/DIRIS (%)"),
                                               withSpinner(plotlyOutput("g_diris",height="360px"),color="#E67E22")))
                                ),
                                fluidRow(
                                  column(6,div(class="graf-card",
                                               div(class="graf-title-cas","N° Casos por Tipo de Diabetes Mellitus"),
                                               withSpinner(plotlyOutput("g_tdiab",height="300px"),color="#E67E22"))),
                                  column(6,div(class="graf-card",
                                               div(class="graf-title-cas","Tipo de Caso — Nuevo vs Prevalente (%)"),
                                               withSpinner(plotlyOutput("g_tcaso",height="300px"),color="#E67E22")))
                                ),
                                fluidRow(
                                  column(6,div(class="graf-card",
                                               div(class="graf-title-cas",
                                                   "Distribución por Sexo — ",
                                                   tags$span("■ Hombre",class="leyenda-hombre"),
                                                   " | ",
                                                   tags$span("■ Mujer",class="leyenda-mujer")),
                                               withSpinner(plotlyOutput("g_sexo",height="280px"),color="#E67E22"))),
                                  column(6,div(class="graf-card",
                                               div(class="graf-title-cas","Casos por Curso de Vida — 5 Grupos MINSA"),
                                               withSpinner(plotlyOutput("g_cv_fic",height="280px"),color="#E67E22")))
                                ),
                                fluidRow(
                                  column(6,div(class="graf-card",
                                               div(class="graf-title-cas","N° Casos por Grado de Instrucción y Sexo"),
                                               withSpinner(plotlyOutput("g_instruc",height="300px"),color="#E67E22"))),
                                  column(6,div(class="graf-card",
                                               div(class="graf-title-cas","N° Casos por Tipo de Seguro de Salud"),
                                               withSpinner(plotlyOutput("g_seguro",height="300px"),color="#E67E22")))
                                ),
                                fluidRow(
                                  column(6,div(class="graf-card",
                                               div(class="graf-title-cas","N° Captaciones por Año y Distrito de Residencia"),
                                               withSpinner(plotlyOutput("g_cap_anio",height="290px"),color="#E67E22"))),
                                  column(6,div(class="graf-card",
                                               div(class="graf-title-cas","Estado Clínico por Distrito — Casos × Seguimiento (%)"),
                                               withSpinner(plotlyOutput("g_dist_st",height="290px"),color="#E67E22")))
                                ),
                                
                                tags$hr(style="border-color:#E67E22;margin:8px 0;"),
                                tags$p("▌ PERFIL CLÍNICO — DIRECTO DE BASE DE CASOS",
                                       class="sec-tit",style="color:#8E44AD;"),
                                tags$div(class="nota-clinica",
                                         "ℹ️ Los siguientes gráficos provienen directamente de la base de CASOS
           (fichas de captación). Representan las condiciones al momento del
           registro del caso, no del seguimiento posterior."),
                                fluidRow(
                                  column(6,div(class="graf-card",
                                               div(style="font-size:12px;font-weight:700;color:#8E44AD;margin-bottom:7px;
                       border-bottom:2px solid #8E44AD;padding-bottom:4px;",
                                                   "Prevalencia de Comorbilidades al Momento de Captación (%)"),
                                               withSpinner(plotlyOutput("g_comor_fic",height="400px"),color="#8E44AD"))),
                                  column(6,div(class="graf-card",
                                               div(style="font-size:12px;font-weight:700;color:#8E44AD;margin-bottom:7px;
                       border-bottom:2px solid #8E44AD;padding-bottom:4px;",
                                                   "Prevalencia de Complicaciones al Momento de Captación (%)"),
                                               withSpinner(plotlyOutput("g_complic_fic",height="400px"),color="#8E44AD")))
                                ),
                                fluidRow(
                                  column(12,div(class="graf-card",
                                                div(style="font-size:12px;font-weight:700;color:#8E44AD;margin-bottom:7px;
                       border-bottom:2px solid #8E44AD;padding-bottom:4px;",
                                                    "Esquema de Medicamentos al Momento de Captación",
                                                    tags$span("(% sobre total de casos; un caso puede tener múltiples fármacos)",
                                                              style="font-size:10px;color:#7F8C8D;font-weight:400;margin-left:6px;")),
                                                withSpinner(plotlyOutput("g_med_fic",height="310px"),color="#8E44AD")))
                                )
                        ),
                        
                        # ═══════════════ CLÍNICO ═══════════════
                        tabItem(tabName="clinico",
                                uiOutput("ban_seg3"),
                                fluidRow(
                                  column(6,div(class="graf-card",
                                               div(class="graf-title","Control Glucémico — Clasificación HbA1c (%)"),
                                               withSpinner(plotlyOutput("g_hba1c",height="300px"),color="#1A5276"))),
                                  column(6,div(class="graf-card",
                                               div(class="graf-title","Índice de Masa Corporal (IMC) — Distribución (%)"),
                                               withSpinner(plotlyOutput("g_imc",height="300px"),color="#1A5276")))
                                ),
                                fluidRow(
                                  column(6,div(class="graf-card",
                                               div(class="graf-title","Prevalencia de Comorbilidades (% del total de atenciones)"),
                                               withSpinner(plotlyOutput("g_comor",height="370px"),color="#1A5276"))),
                                  column(6,div(class="graf-card",
                                               div(class="graf-title","Prevalencia de Complicaciones Crónicas (% del total)"),
                                               withSpinner(plotlyOutput("g_complic",height="370px"),color="#1A5276")))
                                ),
                                fluidRow(
                                  column(6,div(class="graf-card",
                                               div(class="graf-title","HbA1c por RIS — Distribución (meta <7%) Boxplot"),
                                               withSpinner(plotlyOutput("g_hba1c_box",height="300px"),color="#1A5276"))),
                                  column(6,div(class="graf-card",
                                               div(class="graf-title","Histograma — Glicemia en Ayunas (mg/dL)"),
                                               withSpinner(plotlyOutput("g_glic",height="300px"),color="#1A5276")))
                                ),
                                fluidRow(
                                  column(6,div(class="graf-card",
                                               div(class="graf-title","Clasificación de Presión Arterial (mmHg) (%)"),
                                               withSpinner(plotlyOutput("g_pa",height="280px"),color="#1A5276"))),
                                  column(6,div(class="graf-card",
                                               div(class="graf-title","Perfil Lipídico — Promedio por RIS (mg/dL)"),
                                               withSpinner(plotlyOutput("g_lipidos",height="280px"),color="#1A5276")))
                                ),
                                fluidRow(
                                  column(6,div(class="graf-card",
                                               div(class="graf-title","HbA1c (%) por Grado de Instrucción — Boxplot"),
                                               withSpinner(plotlyOutput("g_instruc_hba1c",height="300px"),color="#1A5276"))),
                                  column(6,div(class="graf-card",
                                               div(class="graf-title","Estado Clínico por Curso de Vida — 5 Grupos MINSA (%)"),
                                               withSpinner(plotlyOutput("g_cv_status",height="300px"),color="#1A5276")))
                                )
                        ),
                        
                        # ═══════════════ OPERACIONAL ═══════════════
                        tabItem(tabName="oper",
                                uiOutput("ban_seg4"),
                                tags$div(class="nota-clinica",
                                         "ℹ️ Los porcentajes de fármacos se calculan sobre el total de ATENCIONES
           (no pacientes únicos). Un mismo paciente puede usar múltiples fármacos
           simultáneamente, por lo que la suma puede superar el 100%."),
                                fluidRow(
                                  column(6,div(class="graf-card",
                                               div(class="graf-title","Esquema Terapéutico — % de Atenciones por Fármaco",
                                                   tags$span("(multifármaco posible)",
                                                             style="font-size:10px;color:#7F8C8D;font-weight:400;")),
                                               withSpinner(plotlyOutput("g_tto",height="360px"),color="#1A5276"))),
                                  column(6,div(class="graf-card",
                                               div(class="graf-title","Cumplimiento del Tratamiento por RIS (%)"),
                                               withSpinner(plotlyOutput("g_cumple",height="360px"),color="#1A5276")))
                                ),
                                fluidRow(
                                  column(6,div(class="graf-card",
                                               div(class="graf-title","Cobertura de Educación en Diabetes por RIS (%)"),
                                               withSpinner(plotlyOutput("g_educ",height="300px"),color="#1A5276"))),
                                  column(6,div(class="graf-card",
                                               div(class="graf-title","Promedio de Consultas y Hospitalizaciones por RIS"),
                                               withSpinner(plotlyOutput("g_hospi",height="300px"),color="#1A5276")))
                                ),
                                fluidRow(
                                  column(6,div(class="graf-card",
                                               div(class="graf-title","Tiempo de Enfermedad (años) por RIS — Boxplot"),
                                               withSpinner(plotlyOutput("g_tiempo_enf",height="280px"),color="#1A5276"))),
                                  column(6,div(class="graf-card",
                                               div(class="graf-title","Uso de Insulinas por RIS (% de atenciones)"),
                                               withSpinner(plotlyOutput("g_insulinas",height="280px"),color="#1A5276")))
                                )
                        ),
                        
                        # ═══════════════ TABLAS ═══════════════
                        tabItem(tabName="tablas",
                                tabBox(width=12,
                                       tabPanel("📊 Seg. × RIS",     withSpinner(DTOutput("tbl_red"),  color="#1A5276")),
                                       tabPanel("🏥 Seg. × EESS",    withSpinner(DTOutput("tbl_eess"),color="#1A5276")),
                                       # [v5.4-A] "Casos × Distrito"
                                       tabPanel("🗂️ Casos × Distrito",withSpinner(DTOutput("tbl_dist"),color="#E67E22")),
                                       tabPanel("🦠 Comorbilidades", withSpinner(DTOutput("tbl_com"), color="#1A5276")),
                                       tabPanel("💊 Tratamiento",    withSpinner(DTOutput("tbl_tto"), color="#1A5276")),
                                       tabPanel("🗂️ Casos",
                                                tags$p("Resumen ejecutivo por RIS × Distrito.",
                                                       style="color:#7F8C8D;font-size:11px;"),
                                                withSpinner(DTOutput("tbl_fic"),color="#E67E22")),
                                       tabPanel("📋 Seguimiento",
                                                tags$p("Resumen ejecutivo por RIS × EESS.",
                                                       style="color:#7F8C8D;font-size:11px;"),
                                                withSpinner(DTOutput("tbl_seg"),color="#1A5276"))
                                )
                        ),
                        
                        # ═══════════════ DESCARGAS [v5.4-C] ═══════════════
                        tabItem(tabName="descarga",
                                div(class="graf-card",
                                    div(class="graf-title","📥 Centro de Descargas — Resúmenes Ejecutivos"),
                                    tags$div(class="nota-clinica",
                                             "ℹ️ Todas las descargas generan resúmenes ejecutivos tabulados,
             no bases de datos crudas. Los archivos incluyen múltiples hojas
             con los indicadores del dashboard."),
                                    tags$br(),
                                    fluidRow(
                                      column(3,div(style="text-align:center;padding:16px;
                                background:#EBF5FB;border-radius:8px;margin:4px;",
                                                   tags$h4("📊 Seguimiento",style="color:#1A5276;font-size:13px;"),
                                                   tags$p("Resumen por RIS + EESS + Comorbilidades + Medicamentos",
                                                          style="font-size:10px;color:#7F8C8D;"),
                                                   downloadButton("dl_seg2","Descargar Excel",
                                                                  style="background:#1A5276;color:white;border:none;
                       border-radius:5px;padding:8px 14px;font-weight:bold;"))),
                                      column(3,div(style="text-align:center;padding:16px;
                                background:#FEF9E7;border-radius:8px;margin:4px;",
                                                   tags$h4("🗂️ Casos",style="color:#E67E22;font-size:13px;"),
                                                   tags$p("Resumen por RIS × Distrito + Comorbilidades + Medicamentos",
                                                          style="font-size:10px;color:#7F8C8D;"),
                                                   downloadButton("dl_fic2","Descargar Excel",
                                                                  style="background:#E67E22;color:white;border:none;
                       border-radius:5px;padding:8px 14px;font-weight:bold;"))),
                                      column(3,div(style="text-align:center;padding:16px;
                                background:#EAFAF1;border-radius:8px;margin:4px;",
                                                   tags$h4("📋 Resumen RIS",style="color:#1B8A4E;font-size:13px;"),
                                                   tags$p("Indicadores clínicos y operacionales consolidados por RIS",
                                                          style="font-size:10px;color:#7F8C8D;"),
                                                   downloadButton("dl_red","Descargar Excel",
                                                                  style="background:#1B8A4E;color:white;border:none;
                       border-radius:5px;padding:8px 14px;font-weight:bold;"))),
                                      column(3,div(style="text-align:center;padding:16px;
                                background:#F5EEF8;border-radius:8px;margin:4px;",
                                                   tags$h4("🗺️ Distritos",style="color:#7D3C98;font-size:13px;"),
                                                   tags$p("Casos y seguimiento por distrito de residencia",
                                                          style="font-size:10px;color:#7F8C8D;"),
                                                   downloadButton("dl_dist","Descargar Excel",
                                                                  style="background:#7D3C98;color:white;border:none;
                       border-radius:5px;padding:8px 14px;font-weight:bold;")))
                                    )
                                )
                        )
                      )
                    )
)

# ============================================================
# 11. SERVER
# ============================================================
server <- function(input, output, session) {
  
  rv <- reactiveValues(seg_data=NULL, cas_data=NULL)
  
  observe({
    if (is.null(rv$seg_data)) {
      rv$seg_data <- f_seg(REDES_OPTS, ANIOS_OPTS, 1:12,
                           c("CONTROLADO","DESCOMPENSADO","COMPLICADO",
                             "MUERTO","SIN CLASIFICAR","SIN DATO"),
                           EESS_OPTS_ALL)
    }
    if (is.null(rv$cas_data)) {
      rv$cas_data <- f_cas(ANIOS_CAS_OPTS, DIRESA_OPTS, DISTRITOS_OPTS, TDIABT_OPTS)
    }
  })
  
  observeEvent(input$f_red, {
    red_sel <- sel_all(input$f_red, REDES_OPTS)
    eess_disp <- sort(unique(na.omit(
      SEG_E$establecimiento[SEG_E$redes %in% red_sel])))
    updatePickerInput(session,"f_eess",
                      choices=eess_disp, selected=eess_disp)
  }, ignoreNULL=FALSE)
  
  observeEvent(input$aplicar, {
    rv$seg_data <- f_seg(input$f_red, input$f_anio, input$f_mes,
                         input$f_status, input$f_eess)
    rv$cas_data <- f_cas(input$f_anio_cas, input$f_diresa,
                         input$f_dist,     input$f_tdiab)
  })
  
  ds <- reactive({ req(!is.null(rv$seg_data)); rv$seg_data })
  dc <- reactive({ req(!is.null(rv$cas_data)); rv$cas_data })
  
  observeEvent(input$reset, {
    updatePickerInput(session,"f_red",     selected=REDES_OPTS)
    updatePickerInput(session,"f_eess",    choices=EESS_OPTS_ALL, selected=EESS_OPTS_ALL)
    updatePickerInput(session,"f_anio",    selected=ANIOS_OPTS)
    updatePickerInput(session,"f_mes",     selected=1:12)
    updatePickerInput(session,"f_status",
                      selected=c("CONTROLADO","DESCOMPENSADO","COMPLICADO","MUERTO","SIN CLASIFICAR","SIN DATO"))
    updatePickerInput(session,"f_anio_cas",selected=ANIOS_CAS_OPTS)
    updatePickerInput(session,"f_diresa",  selected=DIRESA_OPTS)
    updatePickerInput(session,"f_dist",    selected=DISTRITOS_OPTS)
    updatePickerInput(session,"f_tdiab",   selected=TDIABT_OPTS)
    rv$seg_data <- f_seg(REDES_OPTS, ANIOS_OPTS, 1:12,
                         c("CONTROLADO","DESCOMPENSADO","COMPLICADO",
                           "MUERTO","SIN CLASIFICAR","SIN DATO"), EESS_OPTS_ALL)
    rv$cas_data <- f_cas(ANIOS_CAS_OPTS, DIRESA_OPTS, DISTRITOS_OPTS, TDIABT_OPTS)
  })
  
  # ── KPI helper ────────────────────────────────────────────
  kp <- function(v, lb, sub=NULL, col="#1A5276")
    column(2, div(class="kpi-box", style=paste0("border-left-color:",col,";"),
                  div(class="kpi-value",style=paste0("color:",col,";"), v),
                  div(class="kpi-label", lb),
                  if (!is.null(sub)) div(class="kpi-sub", sub)))
  
  # ── Banners ───────────────────────────────────────────────
  bseg <- function(d) {
    n <- nrow(d)
    if (!n) return(div(class="banner-seg","Sin registros con filtros aplicados."))
    f1 <- tryCatch(format(min(d$fecha_con,na.rm=TRUE),"%b %Y"),error=function(e)"—")
    f2 <- tryCatch(format(max(d$fecha_con,na.rm=TRUE),"%b %Y"),error=function(e)"—")
    div(class="banner-seg",
        paste0("📋 SEGUIMIENTO: ", fmt_n(n), " atenciones | ",
               n_distinct(d$redes,na.rm=TRUE), " RIS | ",
               n_distinct(d$establecimiento,na.rm=TRUE), " EESS | ",
               f1, " — ", f2))
  }
  # [v5.4-A] "CASOS" en banner
  bcas <- function(d) div(class="banner-cas",
                          paste0("🗂️ CASOS: ", fmt_n(nrow(d)), " casos registrados | ",
                                 n_distinct(d$distrito_res,na.rm=TRUE), " distritos | ",
                                 fmt_n(sum(d$es_diris,na.rm=TRUE)), " en DIRIS LN"))
  
  output$ban_seg  <- renderUI(bseg(ds()))
  output$ban_cas  <- renderUI(bcas(dc()))
  output$ban_seg2 <- renderUI(bseg(ds()))
  output$ban_cas2 <- renderUI(bcas(dc()))
  output$ban_seg3 <- renderUI(bseg(ds()))
  output$ban_seg4 <- renderUI(bseg(ds()))
  
  # ── KPIs Seguimiento ──────────────────────────────────────
  output$kpi_total <- renderUI({d<-ds();kp(fmt_n(nrow(d)),"Total Atenciones",paste0(n_distinct(d$establecimiento,na.rm=TRUE)," EESS"),"#1A5276")})
  output$kpi_ctrl  <- renderUI({d<-ds();n<-nrow(d);v<-sum(d$status_lbl=="CONTROLADO",na.rm=TRUE);kp(fmt_n(v),"Controlados",paste0(if(n>0)round(v/n*100,1)else 0,"% del total"),"#1B8A4E")})
  output$kpi_desc  <- renderUI({d<-ds();n<-nrow(d);v<-sum(d$status_lbl=="DESCOMPENSADO",na.rm=TRUE);kp(fmt_n(v),"Descompensados",paste0(if(n>0)round(v/n*100,1)else 0,"%"),"#E67E22")})
  output$kpi_comp  <- renderUI({d<-ds();n<-nrow(d);v<-sum(d$status_lbl=="COMPLICADO",na.rm=TRUE);kp(fmt_n(v),"Complicados",paste0(if(n>0)round(v/n*100,1)else 0,"%"),"#C0392B")})
  output$kpi_fall  <- renderUI({d<-ds();n<-nrow(d);v<-sum(d$status_lbl=="MUERTO",na.rm=TRUE);kp(fmt_n(v),"Fallecidos",paste0(if(n>0)round(v/n*100,1)else 0,"%"),"#212F3C")})
  output$kpi_edad  <- renderUI({d<-ds();m<-round(mean(d$edad,na.rm=TRUE),1);kp(if(is.nan(m))"—"else paste0(m," años"),"Edad Media","rango intercuartílico","#7D3C98")})
  output$kpi_hba1c <- renderUI({d<-ds();m<-round(mean(d$hemoglic,na.rm=TRUE),2);kp(if(is.nan(m))"—"else paste0(m,"%"),"HbA1c Media","meta <7%","#148F77")})
  output$kpi_hta   <- renderUI({d<-ds();n<-nrow(d);kp(paste0(if(n>0)round(mean(d$hta==1,na.rm=TRUE)*100,1)else 0,"%"),"Prevalencia HTA","comorbilidad","#C0392B")})
  output$kpi_obes  <- renderUI({d<-ds();n<-nrow(d);kp(paste0(if(n>0)round(mean(d$obesidad==1,na.rm=TRUE)*100,1)else 0,"%"),"Prevalencia Obesidad","IMC ≥ 30 kg/m²","#CA6F1E")})
  output$kpi_metf  <- renderUI({d<-ds();n<-nrow(d);kp(paste0(if(n>0)round(mean(d$metformina==1,na.rm=TRUE)*100,1)else 0,"%"),"Metformina","1ª línea terapéutica","#2E86C1")})
  
  # ── KPIs Casos ────────────────────────────────────────────
  output$kf_total <- renderUI({d<-dc();kp(fmt_n(nrow(d)),"Total Casos",paste0(n_distinct(d$anio_cap,na.rm=TRUE)," años de captación"),"#E67E22")})
  output$kf_nuevo <- renderUI({d<-dc();n<-nrow(d);v<-sum(d$tcaso_lbl=="Caso Nuevo",na.rm=TRUE);kp(fmt_n(v),"Casos Nuevos",paste0(if(n>0)round(v/n*100,1)else 0,"% del total"),"#C0392B")})
  output$kf_dm2   <- renderUI({d<-dc();n<-nrow(d);v<-sum(d$tdiabetes_lbl=="DM Tipo 2",na.rm=TRUE);kp(fmt_n(v),"DM Tipo 2",paste0(if(n>0)round(v/n*100,1)else 0,"% del total"),"#7D3C98")})
  output$kf_diris <- renderUI({d<-dc();kp(fmt_n(sum(d$es_diris,na.rm=TRUE)),"Resid. DIRIS LN","distrito DIRIS Lima Norte","#1B8A4E")})
  output$kf_dist  <- renderUI({d<-dc();kp(n_distinct(d$distrito_res[d$distrito_res!="Sin ubigeo"],na.rm=TRUE),"Distritos","con ubigeo registrado","#17A589")})
  
  # ══════════════════════════════════════════════════════════
  # GRÁFICOS RESUMEN
  # ══════════════════════════════════════════════════════════
  
  output$g_pie <- renderPlotly({
    d <- ds() %>%
      count(status_lbl) %>% filter(!is.na(status_lbl)) %>%
      mutate(pct=round(n/sum(n)*100,1), pull_val=ifelse(pct<5,0.10,0))
    req(nrow(d)>0)
    plot_ly(d, labels=~status_lbl, values=~n, type="pie", hole=0.44,
            pull=~pull_val,
            marker=list(colors=COL_STATUS[as.character(d$status_lbl)],
                        line=list(color="white",width=2.5)),
            textposition="outside", textinfo="label+percent",
            textfont=list(size=11,color="#2C3E50"),
            outsidetextfont=list(size=11),
            insidetextorientation="auto",
            hovertemplate="<b>%{label}</b><br>N° atenciones: <b>%{value:,}</b><br>%{percent:.1%}<extra></extra>") %>%
      layout(showlegend=TRUE,
             legend=list(orientation="h",x=0.5,xanchor="center",y=-0.22,font=list(size=11)),
             margin=list(t=30,b=80,l=65,r=65),
             uniformtext=list(minsize=9,mode="hide"),
             paper_bgcolor="rgba(0,0,0,0)")
  })
  
  output$g_curva <- renderPlotly({
    d <- ds() %>% filter(!is.na(fecha_con)) %>%
      mutate(m=floor_date(fecha_con,"month")) %>%
      count(m) %>% arrange(m) %>%
      mutate(etiq_hover=format(m,"%b %Y"))
    req(nrow(d)>0)
    y_ceil <- max(d$n,na.rm=TRUE)*1.22
    plot_ly(d, x=~m, y=~n, customdata=~etiq_hover,
            type="scatter", mode="lines+markers",
            line=list(color="#1A5276",width=2.5),
            marker=list(color="#2E86C1",size=8,line=list(color="white",width=2)),
            fill="tozeroy", fillcolor="rgba(46,134,193,0.12)",
            hovertemplate="<b>%{customdata}</b><br>N° atenciones: <b>%{y:,}</b><extra></extra>") %>%
      layout(
        xaxis=list(title=list(text="Mes / Año",font=list(size=12)),
                   tickformat="%b %Y",tickangle=-35,automargin=TRUE,dtick="M1",
                   tickfont=list(size=10)),
        yaxis=list(title=list(text="N° Atenciones",font=list(size=12)),
                   tickformat=",",range=list(0,y_ceil),tickfont=list(size=11)),
        annotations=lapply(seq_len(nrow(d)), function(i) {
          list(x=d$m[i],y=d$n[i],text=paste0("<b>",fmt_n(d$n[i]),"</b>"),
               showarrow=FALSE,yanchor="bottom",yshift=9,
               font=list(size=9,color="#1A5276"),
               bgcolor="rgba(255,255,255,0.82)",borderpad=2)
        }),
        showlegend=FALSE,
        margin=list(t=30,b=70,l=65,r=20),
        paper_bgcolor="rgba(0,0,0,0)",plot_bgcolor="rgba(0,0,0,0)")
  })
  
  output$g_res_tcaso <- renderPlotly({
    d <- dc() %>%
      filter(!is.na(anio_cap),!is.na(tcaso_lbl),tcaso_lbl!="Sin dato") %>%
      count(anio_cap,tcaso_lbl) %>%
      mutate(anio_cap=as.factor(anio_cap))
    req(nrow(d)>0)
    y_max <- max(d$n,na.rm=TRUE)
    plot_ly(d, x=~anio_cap, y=~n, color=~tcaso_lbl,
            colors=c("Caso Nuevo"="#C0392B","Caso Prevalente"="#1A5276"),
            type="bar",
            text=~format(n,big.mark=","),
            textposition="outside", cliponaxis=FALSE,
            textfont=list(size=11,color="#2C3E50"),
            hovertemplate="<b>Año %{x}</b><br>%{legendgroup}: <b>%{y:,}</b> casos<extra></extra>") %>%
      layout(
        barmode="group",
        xaxis=list(title=list(text="Año de Captación",font=list(size=12)),
                   tickfont=list(size=11)),
        yaxis=list(title=list(text="N° Casos Captados",font=list(size=12)),
                   tickformat=",",range=list(0,y_max*1.28),tickfont=list(size=11)),
        legend=list(orientation="h",x=0.5,xanchor="center",y=-0.28,font=list(size=11)),
        margin=list(t=25,b=90,l=60,r=20),
        paper_bgcolor="rgba(0,0,0,0)",plot_bgcolor="rgba(0,0,0,0)")
  })
  
  output$g_res_tdiab <- renderPlotly({
    d <- dc() %>% filter(!is.na(tdiabetes_lbl),tdiabetes_lbl!="Otro") %>%
      count(tdiabetes_lbl) %>%
      mutate(pct=round(n/sum(n)*100,1),etiq=paste0(fmt_n(n)," (",pct,"%)"),
             tdiabetes_lbl=fct_reorder(tdiabetes_lbl,n))
    req(nrow(d)>0)
    cols_dm <- c("DM Tipo 2"="#1A5276","DM Tipo 1"="#2E86C1","DM Gestacional"="#E67E22",
                 "DM Secundaria"="#7D3C98","Prediabetes"="#1B8A4E","No clasificada"="#B0BEC5")
    plot_ly(d, x=~n, y=~tdiabetes_lbl, type="bar", orientation="h",
            marker=list(color=cols_dm[as.character(d$tdiabetes_lbl)],
                        line=list(color="white",width=0.5)),
            text=~etiq,textposition="outside",cliponaxis=FALSE,
            hovertemplate="<b>%{y}</b><br>N° casos: %{x:,}<extra></extra>") %>%
      layout(
        xaxis=list(title=list(text="N° Casos Captados",font=list(size=12)),
                   tickformat=",",range=list(0,max(d$n)*1.38),tickfont=list(size=11)),
        yaxis=list(title="",automargin=TRUE,tickfont=list(size=11)),
        showlegend=FALSE,
        margin=list(t=10,b=55,l=10,r=20),
        paper_bgcolor="rgba(0,0,0,0)",plot_bgcolor="rgba(0,0,0,0)")
  })
  
  # ══════════════════════════════════════════════════════════
  # GRÁFICOS EPIDEMIOLÓGICOS
  # ══════════════════════════════════════════════════════════
  
  output$g_red <- renderPlotly({
    d <- ds() %>% count(red_corta) %>% filter(!is.na(red_corta)) %>%
      mutate(pct=round(n/sum(n)*100,1),etiq=paste0(fmt_n(n)," (",pct,"%)"),
             red_corta=fct_reorder(red_corta,n))
    req(nrow(d)>0)
    plot_ly(d, x=~n, y=~red_corta, type="bar", orientation="h",
            marker=list(color="#2E86C1",line=list(color="#1A5276",width=1)),
            text=~etiq,textposition="outside",cliponaxis=FALSE,
            textfont=list(size=11,color="#2C3E50"),
            hovertemplate="<b>%{y}</b><br>N° atenciones: <b>%{x:,}</b><extra></extra>") %>%
      layout(
        xaxis=list(title=list(text="N° Atenciones",font=list(size=12)),
                   tickformat=",",range=list(0,max(d$n)*1.38),tickfont=list(size=11)),
        yaxis=list(title=list(text="RIS",font=list(size=12)),
                   automargin=TRUE,tickfont=list(size=11)),
        showlegend=FALSE,margin=list(t=15,b=55,l=10,r=20),
        paper_bgcolor="rgba(0,0,0,0)",plot_bgcolor="rgba(0,0,0,0)")
  })
  
  output$g_est_red <- renderPlotly({
    d <- ds() %>% filter(!is.na(redes),!is.na(status_lbl)) %>%
      count(red_corta,status_lbl) %>%
      group_by(red_corta) %>% mutate(pct=round(n/sum(n)*100,1)) %>% ungroup()
    req(nrow(d)>0)
    plot_ly(d, x=~pct, y=~red_corta, color=~status_lbl, colors=COL_STATUS,
            type="bar", orientation="h",
            text=~ifelse(pct>=7,paste0(pct,"%"),""),
            textposition="inside",insidetextanchor="middle",
            textfont=list(size=10,color="white"),
            hovertemplate="<b>%{y}</b><br>%{legendgroup}: <b>%{x:.1f}%</b><extra></extra>") %>%
      layout(barmode="stack",
             xaxis=list(title=list(text="Distribución Porcentual (%)",font=list(size=12)),
                        ticksuffix="%",tickfont=list(size=11)),
             yaxis=list(title=list(text="RIS",font=list(size=12)),
                        automargin=TRUE,tickfont=list(size=11)),
             legend=list(orientation="h",x=0.5,xanchor="center",y=-0.28,font=list(size=11)),
             margin=list(t=15,b=95,l=10,r=20),
             paper_bgcolor="rgba(0,0,0,0)",plot_bgcolor="rgba(0,0,0,0)")
  })
  
  output$g_edad <- renderPlotly({
    d <- ds() %>% filter(!is.na(grupo_edad),grupo_edad!="Sin dato") %>%
      count(grupo_edad) %>%
      mutate(pct=round(n/sum(n)*100,1),etiq=paste0(fmt_n(n)," (",pct,"%)"))
    req(nrow(d)>0)
    plot_ly(d, x=~n, y=~grupo_edad, type="bar", orientation="h",
            marker=list(color=viridis(nrow(d),option="D",begin=0.15,end=0.90)),
            text=~etiq,textposition="outside",cliponaxis=FALSE,
            textfont=list(size=11,color="#2C3E50"),
            hovertemplate="<b>%{y}</b><br>N° atenciones: <b>%{x:,}</b><extra></extra>") %>%
      layout(
        xaxis=list(title=list(text="N° Atenciones",font=list(size=12)),
                   tickformat=",",range=list(0,max(d$n)*1.38),tickfont=list(size=11)),
        yaxis=list(title=list(text="Grupo Etario",font=list(size=12)),
                   categoryorder="total ascending",automargin=TRUE,tickfont=list(size=11)),
        showlegend=FALSE,margin=list(t=15,b=55,l=10,r=20),
        paper_bgcolor="rgba(0,0,0,0)",plot_bgcolor="rgba(0,0,0,0)")
  })
  
  output$g_cv_seg <- renderPlotly({
    d <- ds() %>%
      filter(!is.na(curso_vida_lbl),as.character(curso_vida_lbl)!="Sin dato") %>%
      count(curso_vida_lbl,status_lbl) %>%
      group_by(curso_vida_lbl) %>% mutate(pct=round(n/sum(n)*100,1)) %>% ungroup()
    req(nrow(d)>0)
    orden_cv_plot <- rev(ORDEN_CV[ORDEN_CV!="Sin dato"])
    plot_ly(d, x=~pct, y=~curso_vida_lbl, color=~status_lbl, colors=COL_STATUS,
            type="bar", orientation="h",
            text=~ifelse(pct>=8,paste0(pct,"%"),""),
            textposition="inside",insidetextanchor="middle",
            textfont=list(size=10,color="white"),
            hovertemplate="<b>%{y}</b><br>%{legendgroup}: <b>%{x:.1f}%</b><extra></extra>") %>%
      layout(barmode="stack",
             xaxis=list(title=list(text="Distribución de Estado Clínico (%)",font=list(size=12)),
                        ticksuffix="%",tickfont=list(size=11)),
             yaxis=list(title=list(text="Curso de Vida (MINSA)",font=list(size=12)),
                        automargin=TRUE,tickfont=list(size=11),
                        categoryorder="array",categoryarray=orden_cv_plot),
             legend=list(orientation="h",x=0.5,xanchor="center",y=-0.28,font=list(size=11)),
             margin=list(t=15,b=95,l=10,r=20),
             paper_bgcolor="rgba(0,0,0,0)",plot_bgcolor="rgba(0,0,0,0)")
  })
  
  output$g_semana <- renderPlotly({
    d <- ds() %>% filter(!is.na(semana),!is.na(anio)) %>%
      count(anio,semana) %>% arrange(anio,semana)
    req(nrow(d)>0)
    n_anios <- n_distinct(d$anio)
    pal_anios <- colorRampPalette(c("#1A5276","#2E86C1","#27AE60","#E67E22","#C0392B"))(n_anios)
    plot_ly(d, x=~semana, y=~n, color=~as.factor(anio),
            type="scatter", mode="lines+markers", colors=pal_anios,
            marker=list(size=5),
            hovertemplate="SE <b>%{x}</b> — Año %{legendgroup}: <b>%{y:,}</b> atenciones<extra></extra>") %>%
      layout(
        xaxis=list(title=list(text="Semana Epidemiológica (SE)",font=list(size=12)),
                   tickfont=list(size=11),dtick=4,range=list(0.5,53.5)),
        yaxis=list(title=list(text="N° Atenciones",font=list(size=12)),
                   tickformat=",",tickfont=list(size=11)),
        legend=list(title=list(text="Año"),orientation="h",x=0.5,xanchor="center",
                    y=-0.28,font=list(size=11)),
        margin=list(t=15,b=95,l=60,r=20),
        paper_bgcolor="rgba(0,0,0,0)",plot_bgcolor="rgba(0,0,0,0)")
  })
  
  output$g_top <- renderPlotly({
    d <- ds() %>% filter(!is.na(establecimiento)) %>%
      count(establecimiento,red_corta) %>% slice_max(n,n=12) %>%
      mutate(ec=str_trunc(establecimiento,38),ec=fct_reorder(ec,n))
    req(nrow(d)>0)
    pal_g <- colorRampPalette(c("#AED6F1","#1A5276"))(nrow(d))
    plot_ly(d, x=~n, y=~ec, type="bar", orientation="h",
            marker=list(color=pal_g,line=list(color="white",width=0.5)),
            text=~fmt_n(n),textposition="inside",insidetextanchor="middle",
            textfont=list(color="white",size=10),
            customdata=~red_corta,
            hovertemplate="<b>%{y}</b><br>RIS: %{customdata}<br>N° atenciones: <b>%{x:,}</b><extra></extra>") %>%
      layout(xaxis=list(title=list(text="N° Atenciones",font=list(size=12)),
                        tickformat=",",automargin=TRUE,tickfont=list(size=11)),
             yaxis=list(title="",automargin=TRUE,tickfont=list(size=10)),
             showlegend=FALSE,margin=list(t=15,b=55,l=10,r=20),
             paper_bgcolor="rgba(0,0,0,0)",plot_bgcolor="rgba(0,0,0,0)")
  })
  
  # ══════════════════════════════════════════════════════════
  # GRÁFICOS CASOS / UBIGEO
  # ══════════════════════════════════════════════════════════
  
  output$g_dist <- renderPlotly({
    d <- dc() %>% filter(!is.na(distrito_res),distrito_res!="Sin ubigeo") %>%
      count(distrito_res,pertenece_diris) %>%
      mutate(pct=round(n/sum(n)*100,1),etiq=paste0(fmt_n(n)," (",pct,"%)"),
             distrito_res=fct_reorder(distrito_res,n))
    req(nrow(d)>0)
    cols_d <- c("DIRIS Lima Norte"="#1A5276","Otra DIRESA/DIRIS"="#C0392B","Sin dato"="#B0BEC5")
    plot_ly(d, x=~n, y=~distrito_res, color=~pertenece_diris, colors=cols_d,
            type="bar", orientation="h",
            text=~etiq,textposition="outside",cliponaxis=FALSE,
            textfont=list(size=10,color="#2C3E50"),
            hovertemplate="<b>%{y}</b><br>N° casos: <b>%{x:,}</b><extra></extra>") %>%
      layout(barmode="stack",
             xaxis=list(title=list(text="N° Casos Captados",font=list(size=12)),
                        tickformat=",",range=list(0,max(d$n)*1.40),tickfont=list(size=11)),
             yaxis=list(title=list(text="Distrito de Residencia",font=list(size=12)),
                        automargin=TRUE,tickfont=list(size=11)),
             legend=list(title=list(text="DIRESA/DIRIS"),
                         orientation="h",x=0.5,xanchor="center",y=-0.22,font=list(size=11)),
             margin=list(t=15,b=85,l=10,r=20),
             paper_bgcolor="rgba(0,0,0,0)",plot_bgcolor="rgba(0,0,0,0)")
  })
  
  # [v5.4-B] Donut DIRIS corregido — etiquetas siempre visibles
  output$g_diris <- renderPlotly({
    d <- dc() %>%
      filter(!is.na(pertenece_diris)) %>%
      count(pertenece_diris) %>%
      mutate(
        pct      = round(n / sum(n) * 100, 1),
        # Segmentos pequeños siempre tienen pull para que la etiqueta salga
        pull_val = ifelse(pct < 10, 0.12, 0)
      )
    req(nrow(d) > 0)
    
    # [v5.4-B] Paleta en el mismo orden que los datos para garantizar match de color
    cols_p <- c(
      "DIRIS Lima Norte"  = "#1A5276",
      "Otra DIRESA/DIRIS" = "#C0392B",
      "Sin dato"          = "#B0BEC5"
    )
    colores_ord <- cols_p[as.character(d$pertenece_diris)]
    
    plot_ly(
      d,
      labels  = ~pertenece_diris,
      values  = ~n,
      type    = "pie",
      hole    = 0.44,
      pull    = ~pull_val,
      marker  = list(
        colors = colores_ord,
        line   = list(color="white", width=3)
      ),
      # Siempre etiqueta externa para garantizar visibilidad
      textposition    = "outside",
      textinfo        = "label+percent",
      textfont        = list(size=12, color="#2C3E50"),
      outsidetextfont = list(size=12),
      # Líneas guía habilitadas
      hovertemplate = paste0(
        "<b>%{label}</b><br>",
        "N° casos: <b>%{value:,}</b><br>",
        "Proporción: %{percent:.1%}<extra></extra>"
      )
    ) %>%
      layout(
        showlegend  = TRUE,
        legend      = list(
          orientation = "h",
          x = 0.5, xanchor = "center",
          y = -0.22, font = list(size=12)
        ),
        # Márgenes amplios para etiquetas externas
        margin      = list(t=35, b=85, l=80, r=80),
        uniformtext = list(minsize=10, mode="hide"),
        paper_bgcolor = "rgba(0,0,0,0)"
      )
  })
  
  output$g_tdiab <- renderPlotly({
    d <- dc() %>% filter(!is.na(tdiabetes_lbl)) %>%
      count(tdiabetes_lbl) %>%
      mutate(pct=round(n/sum(n)*100,1),etiq=paste0(fmt_n(n)," (",pct,"%)"),
             tdiabetes_lbl=fct_reorder(tdiabetes_lbl,n))
    req(nrow(d)>0)
    plot_ly(d, x=~n, y=~tdiabetes_lbl, type="bar", orientation="h",
            marker=list(color=PALETA[seq_len(nrow(d))],line=list(color="white",width=0.5)),
            text=~etiq,textposition="outside",cliponaxis=FALSE,
            textfont=list(size=11,color="#2C3E50"),
            hovertemplate="<b>%{y}</b><br>N° casos: <b>%{x:,}</b><extra></extra>") %>%
      layout(xaxis=list(title=list(text="N° Casos",font=list(size=12)),
                        tickformat=",",range=list(0,max(d$n)*1.38),tickfont=list(size=11)),
             yaxis=list(title=list(text="Tipo de DM",font=list(size=12)),
                        automargin=TRUE,tickfont=list(size=11)),
             showlegend=FALSE,margin=list(t=10,b=55,l=10,r=20),
             paper_bgcolor="rgba(0,0,0,0)",plot_bgcolor="rgba(0,0,0,0)")
  })
  
  output$g_tcaso <- renderPlotly({
    d <- dc() %>% filter(!is.na(tcaso_lbl)) %>%
      count(tcaso_lbl) %>% mutate(pct=round(n/sum(n)*100,1))
    req(nrow(d)>0)
    cols_caso <- c("Caso Nuevo"="#C0392B","Caso Prevalente"="#1A5276","Sin dato"="#B0BEC5")
    plot_ly(d, labels=~tcaso_lbl, values=~n, type="pie", hole=0.44,
            pull=~ifelse(pct<5,0.12,0),
            marker=list(colors=cols_caso[as.character(d$tcaso_lbl)],
                        line=list(color="white",width=2.5)),
            textposition="outside",textinfo="label+percent",textfont=list(size=12),
            hovertemplate="<b>%{label}</b><br>N° casos: %{value:,}<br>%{percent:.1%}<extra></extra>") %>%
      layout(showlegend=TRUE,
             legend=list(orientation="h",x=0.5,xanchor="center",y=-0.18,font=list(size=11)),
             margin=list(t=30,b=75,l=65,r=65),
             uniformtext=list(minsize=9,mode="hide"),
             paper_bgcolor="rgba(0,0,0,0)")
  })
  
  output$g_sexo <- renderPlotly({
    d <- dc() %>% filter(!is.na(sexo_lbl),sexo_lbl!="Sin dato") %>%
      count(sexo_lbl) %>% mutate(pct=round(n/sum(n)*100,1))
    req(nrow(d)>0)
    plot_ly(d, labels=~sexo_lbl, values=~n, type="pie", hole=0.44,
            marker=list(colors=COL_SEXO[as.character(d$sexo_lbl)],
                        line=list(color="white",width=3)),
            textposition="outside",textinfo="label+percent",textfont=list(size=13,color="#2C3E50"),
            hovertemplate="<b>%{label}</b><br>N° casos: %{value:,}<br>%{percent:.1%}<extra></extra>") %>%
      layout(showlegend=TRUE,
             legend=list(orientation="h",x=0.5,xanchor="center",y=-0.18,font=list(size=12)),
             margin=list(t=30,b=75,l=65,r=65),
             paper_bgcolor="rgba(0,0,0,0)")
  })
  
  output$g_cv_fic <- renderPlotly({
    d <- dc() %>%
      filter(!is.na(curso_vida_lbl),as.character(curso_vida_lbl)!="Sin dato") %>%
      count(curso_vida_lbl,tdiabetes_lbl) %>%
      group_by(curso_vida_lbl) %>% mutate(pct=round(n/sum(n)*100,1)) %>% ungroup()
    req(nrow(d)>0)
    orden_cv_plot <- rev(ORDEN_CV[ORDEN_CV!="Sin dato"])
    plot_ly(d, x=~n, y=~curso_vida_lbl, color=~tdiabetes_lbl,
            type="bar", orientation="h",
            hovertemplate="<b>%{y}</b><br>%{legendgroup}: <b>%{x:,}</b> casos<extra></extra>") %>%
      layout(barmode="stack",
             xaxis=list(title=list(text="N° Casos",font=list(size=12)),
                        tickformat=",",tickfont=list(size=11)),
             yaxis=list(title=list(text="Curso de Vida (MINSA)",font=list(size=12)),
                        automargin=TRUE,tickfont=list(size=11),
                        categoryorder="array",categoryarray=orden_cv_plot),
             legend=list(title=list(text="Tipo DM"),orientation="h",
                         x=0.5,xanchor="center",y=-0.28,font=list(size=11)),
             margin=list(t=15,b=100,l=10,r=20),
             paper_bgcolor="rgba(0,0,0,0)",plot_bgcolor="rgba(0,0,0,0)")
  })
  
  output$g_instruc <- renderPlotly({
    d <- dc() %>%
      filter(!is.na(instruccion_lbl),as.character(instruccion_lbl)!="Sin dato") %>%
      count(instruccion_lbl,sexo_lbl) %>%
      group_by(instruccion_lbl) %>% mutate(pct=round(n/sum(n)*100,1)) %>% ungroup() %>%
      mutate(instruccion_lbl=fct_reorder(instruccion_lbl,n))
    req(nrow(d)>0)
    plot_ly(d, x=~n, y=~instruccion_lbl, color=~sexo_lbl, colors=COL_SEXO,
            type="bar", orientation="h",
            hovertemplate="<b>%{y}</b><br>%{legendgroup}: <b>%{x:,}</b><extra></extra>") %>%
      layout(barmode="stack",
             xaxis=list(title=list(text="N° Casos",font=list(size=12)),
                        tickformat=",",tickfont=list(size=11)),
             yaxis=list(title=list(text="Grado de Instrucción",font=list(size=12)),
                        automargin=TRUE,tickfont=list(size=11)),
             legend=list(title=list(text="Sexo"),orientation="h",
                         x=0.5,xanchor="center",y=-0.25,font=list(size=11)),
             margin=list(t=15,b=85,l=10,r=20),
             paper_bgcolor="rgba(0,0,0,0)",plot_bgcolor="rgba(0,0,0,0)")
  })
  
  output$g_seguro <- renderPlotly({
    d <- dc() %>% filter(!is.na(tseguro_lbl)) %>%
      count(tseguro_lbl) %>%
      mutate(pct=round(n/sum(n)*100,1),etiq=paste0(fmt_n(n)," (",pct,"%)"),
             tseguro_lbl=fct_reorder(tseguro_lbl,n))
    req(nrow(d)>0)
    plot_ly(d, x=~n, y=~tseguro_lbl, type="bar", orientation="h",
            marker=list(color=PALETA[seq_len(nrow(d))],line=list(color="white",width=0.5)),
            text=~etiq,textposition="outside",cliponaxis=FALSE,
            textfont=list(size=11,color="#2C3E50"),
            hovertemplate="<b>%{y}</b><br>N° casos: <b>%{x:,}</b><extra></extra>") %>%
      layout(xaxis=list(title=list(text="N° Casos",font=list(size=12)),
                        tickformat=",",range=list(0,max(d$n)*1.38),tickfont=list(size=11)),
             yaxis=list(title=list(text="Tipo de Seguro",font=list(size=12)),
                        automargin=TRUE,tickfont=list(size=11)),
             showlegend=FALSE,margin=list(t=10,b=55,l=10,r=20),
             paper_bgcolor="rgba(0,0,0,0)",plot_bgcolor="rgba(0,0,0,0)")
  })
  
  output$g_cap_anio <- renderPlotly({
    d <- dc() %>%
      filter(!is.na(anio_cap),!is.na(distrito_res),distrito_res!="Sin ubigeo") %>%
      count(anio_cap,distrito_res) %>%
      mutate(anio_cap=as.factor(anio_cap))
    req(nrow(d)>0)
    n_anios <- n_distinct(d$anio_cap)
    pal_anios <- colorRampPalette(c("#17A589","#1A5276","#E67E22","#7D3C98","#C0392B"))(n_anios)
    plot_ly(d, x=~distrito_res, y=~n, color=~anio_cap,
            type="bar", colors=pal_anios,
            text=~ifelse(n>=5,as.character(n),""),
            textposition="inside",insidetextanchor="middle",
            textfont=list(color="white",size=9),
            hovertemplate="<b>%{x}</b><br>Año: %{legendgroup}<br>N° casos: <b>%{y:,}</b><extra></extra>") %>%
      layout(barmode="group",
             xaxis=list(title=list(text="Distrito de Residencia",font=list(size=12)),
                        tickangle=-40,automargin=TRUE,tickfont=list(size=10)),
             yaxis=list(title=list(text="N° Casos",font=list(size=12)),
                        tickformat=",",tickfont=list(size=11)),
             legend=list(title=list(text="Año"),orientation="h",
                         x=0.5,xanchor="center",y=-0.38,font=list(size=11)),
             margin=list(t=15,b=125,l=60,r=15),
             paper_bgcolor="rgba(0,0,0,0)",plot_bgcolor="rgba(0,0,0,0)")
  })
  
  output$g_dist_st <- renderPlotly({
    d <- ds() %>%
      filter(!is.na(distrito_res),distrito_res!="Sin ubigeo",!is.na(status_lbl)) %>%
      count(distrito_res,status_lbl) %>%
      group_by(distrito_res) %>% mutate(pct=round(n/sum(n)*100,1)) %>% ungroup()
    req(nrow(d)>0)
    plot_ly(d, x=~pct, y=~distrito_res, color=~status_lbl, colors=COL_STATUS,
            type="bar", orientation="h",
            text=~ifelse(pct>=7,paste0(pct,"%"),""),
            textposition="inside",insidetextanchor="middle",
            textfont=list(size=10,color="white"),
            hovertemplate="<b>%{y}</b><br>%{legendgroup}: <b>%{x:.1f}%</b><extra></extra>") %>%
      layout(barmode="stack",
             xaxis=list(title=list(text="Distribución de Estado Clínico (%)",font=list(size=12)),
                        ticksuffix="%",tickfont=list(size=11)),
             yaxis=list(title=list(text="Distrito",font=list(size=12)),
                        automargin=TRUE,tickfont=list(size=11)),
             legend=list(orientation="h",x=0.5,xanchor="center",y=-0.28,font=list(size=11)),
             margin=list(t=15,b=95,l=10,r=20),
             paper_bgcolor="rgba(0,0,0,0)",plot_bgcolor="rgba(0,0,0,0)")
  })
  
  # ══════════════════════════════════════════════════════════
  # [v5.4-A] GRÁFICOS CLÍNICOS EN TAB CASOS — directo de dc()
  # ══════════════════════════════════════════════════════════
  
  output$g_comor_fic <- renderPlotly({
    d <- dc(); N <- nrow(d); req(N>0)
    tbl <- tibble(
      v = c("Hipertensión Arterial","Dislipidemia","Obesidad","Enf. Tiroidea",
            "Anemia","Hígado Graso","Cáncer","TBC Activa","Tabaquismo"),
      n = c(safe_sum(d,"hta"),safe_sum(d,"displidemia"),safe_sum(d,"obesidad"),
            safe_sum(d,"etiroidea"),safe_sum(d,"anemia"),safe_sum(d,"higado"),
            safe_sum(d,"cancer"),safe_sum(d,"tbc"),safe_sum(d,"tabaquismo"))
    ) %>%
      mutate(pct=round(n/N*100,1),etiq=paste0(pct,"% (n=",fmt_n(n),")"),
             v=fct_reorder(v,n),
             col=case_when(pct>=40~"#7D3C98",pct>=20~"#A569BD",TRUE~"#D7BDE2"))
    x_max <- max(tbl$n,na.rm=TRUE)*1.45
    plot_ly(tbl, x=~n, y=~v, type="bar", orientation="h",
            marker=list(color=~col,line=list(color="white",width=0.5)),
            text=~etiq,textposition="outside",cliponaxis=FALSE,
            textfont=list(size=11,color="#2C3E50"),
            hovertemplate="<b>%{y}</b><br>N° casos: %{x:,}<br>%{text}<extra></extra>") %>%
      layout(xaxis=list(title=list(text="N° Casos con Comorbilidad Registrada",font=list(size=12)),
                        tickformat=",",range=list(0,x_max),automargin=TRUE,tickfont=list(size=11)),
             yaxis=list(title=list(text="Comorbilidad",font=list(size=12)),
                        automargin=TRUE,tickfont=list(size=11)),
             showlegend=FALSE,margin=list(t=10,b=55,l=10,r=10),
             paper_bgcolor="rgba(0,0,0,0)",plot_bgcolor="rgba(0,0,0,0)")
  })
  
  output$g_complic_fic <- renderPlotly({
    d <- dc(); N <- nrow(d); req(N>0)
    tbl <- tibble(
      v = c("Neuropatía Periférica","Nefropatía Diabética","Enf. Arterial Periférica",
            "Retinopatía No Proliferativa","Retinopatía Proliferativa",
            "Pie Diabético s/Amputación","Pie Diabético c/Amputación",
            "Hipoglicemia","Enf. Cardíaca Isquémica","Enf. Cerebrovascular"),
      n = c(safe_sum(d,"neuropatia"),safe_sum(d,"nefropatia"),safe_sum(d,"enfarterial"),
            safe_sum(d,"noproliferativa"),safe_sum(d,"proliferativa"),
            safe_sum(d,"sinamputacion"),safe_sum(d,"conamputacion"),
            safe_sum(d,"hipoglicemia"),safe_sum(d,"enfisquemica"),
            safe_sum(d,"enfcerebrovascular"))
    ) %>%
      mutate(pct=round(n/N*100,1),etiq=paste0(pct,"% (n=",fmt_n(n),")"),v=fct_reorder(v,n))
    x_max <- max(tbl$n,na.rm=TRUE)*1.45
    plot_ly(tbl, x=~n, y=~v, type="bar", orientation="h",
            marker=list(color=colorRampPalette(c("#F9E4B7","#CA6F1E"))(nrow(tbl)),
                        line=list(color="white",width=0.5)),
            text=~etiq,textposition="outside",cliponaxis=FALSE,
            textfont=list(size=11,color="#2C3E50"),
            hovertemplate="<b>%{y}</b><br>N° casos: %{x:,}<br>%{text}<extra></extra>") %>%
      layout(xaxis=list(title=list(text="N° Casos con Complicación Registrada",font=list(size=12)),
                        tickformat=",",range=list(0,x_max),automargin=TRUE,tickfont=list(size=11)),
             yaxis=list(title=list(text="Complicación Crónica",font=list(size=12)),
                        automargin=TRUE,tickfont=list(size=11)),
             showlegend=FALSE,margin=list(t=10,b=55,l=10,r=10),
             paper_bgcolor="rgba(0,0,0,0)",plot_bgcolor="rgba(0,0,0,0)")
  })
  
  output$g_med_fic <- renderPlotly({
    d <- dc(); N <- nrow(d); req(N>0)
    tbl <- tibble(
      v = c("Metformina","Sulfonilureas","Inhib. DPP-4","Insulina NPH",
            "Insulina Análoga","Glitazonas","Glifozinas","Agonistas GLP-1","Tto. No Farmacológico"),
      n = c(safe_sum(d,"metformina"),safe_sum(d,"sulfonilurea"),safe_sum(d,"inhibidores"),
            safe_sum(d,"insulinanph"),safe_sum(d,"insulinaa"),safe_sum(d,"glitazonas"),
            safe_sum(d,"glifozinas"),safe_sum(d,"agonistas"),safe_sum(d,"tratamiento"))
    ) %>%
      mutate(pct=round(n/N*100,1),etiq=paste0(pct,"% (n=",fmt_n(n),")"),
             v=fct_reorder(v,n),
             col=if_else(as.character(v)=="Metformina","#1A5276","#2E86C1"))
    x_max <- max(tbl$n,na.rm=TRUE)*1.40
    plot_ly(tbl, x=~n, y=~v, type="bar", orientation="h",
            marker=list(color=~col,line=list(color="white",width=0.5)),
            text=~etiq,textposition="outside",cliponaxis=FALSE,
            textfont=list(size=11,color="#2C3E50"),
            hovertemplate="<b>%{y}</b><br>N° casos: %{x:,}<br>%{text}<extra></extra>") %>%
      layout(xaxis=list(title=list(text="N° Casos (multifármaco posible)",font=list(size=12)),
                        tickformat=",",range=list(0,x_max),automargin=TRUE,tickfont=list(size=11)),
             yaxis=list(title=list(text="Fármaco / Esquema Terapéutico",font=list(size=12)),
                        automargin=TRUE,tickfont=list(size=11)),
             showlegend=FALSE,margin=list(t=10,b=55,l=10,r=10),
             paper_bgcolor="rgba(0,0,0,0)",plot_bgcolor="rgba(0,0,0,0)")
  })
  
  # ══════════════════════════════════════════════════════════
  # GRÁFICOS CLÍNICO (SEGUIMIENTO)
  # ══════════════════════════════════════════════════════════
  
  output$g_hba1c <- renderPlotly({
    d <- ds() %>% filter(!is.na(hemoglic)) %>%
      count(hba1c_cat) %>%
      mutate(pct=round(n/sum(n)*100,1),etiq=paste0(round(pct,1),"% (n=",fmt_n(n),")"),
             color=case_when(
               hba1c_cat=="Controlado (<7%)"        ~"#1B8A4E",
               hba1c_cat=="Aceptable (7-7.9%)"      ~"#E67E22",
               hba1c_cat=="Descontrolado (8-8.9%)"  ~"#CA6F1E",
               hba1c_cat=="Muy descontrolado (≥9%)" ~"#C0392B",
               TRUE~"#B0BEC5"))
    req(nrow(d)>0)
    plot_ly(d, x=~hba1c_cat, y=~pct, type="bar",
            marker=list(color=~color,line=list(color="white",width=0.5)),
            text=~etiq,textposition="outside",cliponaxis=FALSE,
            textfont=list(size=11,color="#2C3E50"),
            hovertemplate="<b>%{x}</b><br>Proporción: %{y:.1f}%<extra></extra>") %>%
      layout(xaxis=list(title=list(text="Categoría de Control Glucémico (HbA1c)",font=list(size=12)),
                        tickangle=-15,automargin=TRUE,tickfont=list(size=11)),
             yaxis=list(title=list(text="Proporción (%)",font=list(size=12)),
                        ticksuffix="%",range=list(0,max(d$pct)*1.28),tickfont=list(size=11)),
             showlegend=FALSE,margin=list(t=25,b=75,l=60,r=20),
             paper_bgcolor="rgba(0,0,0,0)",plot_bgcolor="rgba(0,0,0,0)")
  })
  
  output$g_imc <- renderPlotly({
    d <- ds() %>% filter(!is.na(imc_cat),imc_cat!="Sin dato") %>%
      count(imc_cat) %>% mutate(pct=round(n/sum(n)*100,1))
    req(nrow(d)>0)
    cols_i <- c("Bajo peso"="#2E86C1","Normal"="#1B8A4E","Sobrepeso"="#E67E22","Obesidad"="#C0392B")
    plot_ly(d, labels=~imc_cat, values=~n, type="pie", hole=0.44,
            pull=~ifelse(pct<8,0.08,0),
            marker=list(colors=cols_i[as.character(d$imc_cat)],line=list(color="white",width=2.5)),
            textposition="outside",textinfo="label+percent",textfont=list(size=12),
            hovertemplate="<b>%{label}</b><br>N° atenciones: %{value:,}<br>%{percent:.1%}<extra></extra>") %>%
      layout(showlegend=TRUE,
             legend=list(orientation="h",x=0.5,xanchor="center",y=-0.18,font=list(size=11)),
             margin=list(t=30,b=75,l=65,r=65),
             uniformtext=list(minsize=9,mode="hide"),
             paper_bgcolor="rgba(0,0,0,0)")
  })
  
  output$g_comor <- renderPlotly({
    d <- ds(); N <- nrow(d); req(N>0)
    tbl <- tibble(
      v = c("Hipertensión Arterial","Dislipidemia","Obesidad","Enf. Tiroidea",
            "Anemia","Hígado Graso","Cáncer","TBC Activa","Tabaquismo"),
      n = c(safe_sum(d,"hta"),safe_sum(d,"displidemia"),safe_sum(d,"obesidad"),
            safe_sum(d,"etiroidea"),safe_sum(d,"anemia"),safe_sum(d,"higado"),
            safe_sum(d,"cancer"),safe_sum(d,"tbc"),safe_sum(d,"tabaquismo"))
    ) %>%
      mutate(pct=round(n/N*100,1),etiq=paste0(pct,"% (n=",fmt_n(n),")"),
             v=fct_reorder(v,n),
             col=case_when(pct>=40~"#1A5276",pct>=20~"#2E86C1",TRUE~"#AED6F1"))
    x_max <- max(tbl$n,na.rm=TRUE)*1.45
    plot_ly(tbl, x=~n, y=~v, type="bar", orientation="h",
            marker=list(color=~col,line=list(color="white",width=0.5)),
            text=~etiq,textposition="outside",cliponaxis=FALSE,
            textfont=list(size=11,color="#2C3E50"),
            hovertemplate="<b>%{y}</b><br>N° atenciones: %{x:,}<br>%{text}<extra></extra>") %>%
      layout(xaxis=list(title=list(text="N° Atenciones con Comorbilidad",font=list(size=12)),
                        tickformat=",",range=list(0,x_max),automargin=TRUE,tickfont=list(size=11)),
             yaxis=list(title=list(text="Comorbilidad",font=list(size=12)),
                        automargin=TRUE,tickfont=list(size=11)),
             showlegend=FALSE,margin=list(t=10,b=55,l=10,r=10),
             paper_bgcolor="rgba(0,0,0,0)",plot_bgcolor="rgba(0,0,0,0)")
  })
  
  output$g_complic <- renderPlotly({
    d <- ds(); N <- nrow(d); req(N>0)
    tbl <- tibble(
      v = c("Neuropatía Periférica","Nefropatía Diabética","Enf. Arterial Periférica",
            "Retinopatía No Proliferativa","Retinopatía Proliferativa",
            "Pie Diabético s/Amputación","Pie Diabético c/Amputación",
            "Hipoglicemia","Enf. Cardíaca Isquémica","Enf. Cerebrovascular"),
      n = c(safe_sum(d,"neuropatia"),safe_sum(d,"nefropatia"),safe_sum(d,"enfarterial"),
            safe_sum(d,"noproliferativa"),safe_sum(d,"proliferativa"),
            safe_sum(d,"sinamputacion"),safe_sum(d,"conamputacion"),
            safe_sum(d,"hipoglicemia"),safe_sum(d,"enfisquemica"),
            safe_sum(d,"enfcerebrovascular"))
    ) %>%
      mutate(etiq=paste0(round(n/N*100,1),"% (n=",fmt_n(n),")"),v=fct_reorder(v,n))
    x_max <- max(tbl$n,na.rm=TRUE)*1.45
    plot_ly(tbl, x=~n, y=~v, type="bar", orientation="h",
            marker=list(color=colorRampPalette(c("#F9E4B7","#C0392B"))(nrow(tbl)),
                        line=list(color="white",width=0.5)),
            text=~etiq,textposition="outside",cliponaxis=FALSE,
            textfont=list(size=11,color="#2C3E50"),
            hovertemplate="<b>%{y}</b><br>N° atenciones: %{x:,}<br>%{text}<extra></extra>") %>%
      layout(xaxis=list(title=list(text="N° Atenciones con Complicación",font=list(size=12)),
                        tickformat=",",range=list(0,x_max),automargin=TRUE,tickfont=list(size=11)),
             yaxis=list(title=list(text="Complicación Crónica",font=list(size=12)),
                        automargin=TRUE,tickfont=list(size=11)),
             showlegend=FALSE,margin=list(t=10,b=55,l=10,r=10),
             paper_bgcolor="rgba(0,0,0,0)",plot_bgcolor="rgba(0,0,0,0)")
  })
  
  output$g_hba1c_box <- renderPlotly({
    d <- ds() %>% filter(!is.na(hemoglic),hemoglic>0,!is.na(redes))
    req(nrow(d)>0)
    nr <- n_distinct(d$red_corta,na.rm=TRUE)
    plot_ly(d, x=~red_corta, y=~hemoglic, color=~red_corta, type="box", colors=PALETA,
            hovertemplate="<b>%{x}</b><br>HbA1c: %{y:.2f}%<extra></extra>") %>%
      layout(xaxis=list(title=list(text="RIS",font=list(size=12)),
                        tickangle=-20,automargin=TRUE,tickfont=list(size=10)),
             yaxis=list(title=list(text="HbA1c (%)",font=list(size=12)),tickfont=list(size=11)),
             showlegend=FALSE,
             shapes=list(list(type="line",x0=-0.5,x1=max(nr-0.5,0.5),y0=7,y1=7,
                              xref="x",yref="y",line=list(color="#C0392B",dash="dash",width=2))),
             annotations=list(list(x=0,y=7.25,text="<b>Meta <7%</b>",
                                   font=list(color="#C0392B",size=11),showarrow=FALSE)),
             margin=list(t=20,b=75,l=60,r=20),
             paper_bgcolor="rgba(0,0,0,0)",plot_bgcolor="rgba(0,0,0,0)")
  })
  
  output$g_glic <- renderPlotly({
    d <- ds() %>% filter(!is.na(glicemia),glicemia>=40,glicemia<=600)
    req(nrow(d)>0)
    plot_ly(d, x=~glicemia, type="histogram", nbinsx=35,
            marker=list(color="#2E86C1",line=list(color="white",width=0.5)),
            hovertemplate="Rango %{x} mg/dL: %{y:,} atenciones<extra></extra>") %>%
      layout(xaxis=list(title=list(text="Glicemia en Ayunas (mg/dL)",font=list(size=12)),
                        tickfont=list(size=11)),
             yaxis=list(title=list(text="N° Atenciones (Frecuencia)",font=list(size=12)),
                        tickformat=",",tickfont=list(size=11)),
             shapes=list(
               list(type="line",x0=126,x1=126,y0=0,y1=1,xref="x",yref="paper",
                    line=list(color="#C0392B",dash="dash",width=2)),
               list(type="line",x0=100,x1=100,y0=0,y1=1,xref="x",yref="paper",
                    line=list(color="#E67E22",dash="dash",width=2))),
             annotations=list(
               list(x=128,y=0.93,xref="x",yref="paper",text="<b>Umbral DM ≥126</b>",
                    font=list(color="#C0392B",size=10),showarrow=FALSE,xanchor="left"),
               list(x=102,y=0.82,xref="x",yref="paper",text="<b>Prediabetes ≥100</b>",
                    font=list(color="#E67E22",size=10),showarrow=FALSE,xanchor="left")),
             showlegend=FALSE,margin=list(t=20,b=65,l=65,r=20),
             paper_bgcolor="rgba(0,0,0,0)",plot_bgcolor="rgba(0,0,0,0)")
  })
  
  output$g_pa <- renderPlotly({
    d <- ds() %>%
      filter(!is.na(pa_cat),pa_cat!="Sin dato",!is.na(sistolica),sistolica>60,sistolica<300) %>%
      count(pa_cat) %>%
      mutate(pct=round(n/sum(n)*100,1),etiq=paste0(fmt_n(n)," (",pct,"%)"),
             color=case_when(
               pa_cat=="Óptima (<120/80 mmHg)"~"#1B8A4E",pa_cat=="Normal"~"#2E86C1",
               pa_cat=="Normal alta"~"#E67E22",pa_cat=="HTA (≥140/90 mmHg)"~"#C0392B",
               TRUE~"#B0BEC5"))
    req(nrow(d)>0)
    plot_ly(d, x=~pa_cat, y=~pct, type="bar",
            marker=list(color=~color,line=list(color="white",width=0.5)),
            text=~etiq,textposition="outside",cliponaxis=FALSE,
            textfont=list(size=11,color="#2C3E50"),
            hovertemplate="<b>%{x}</b><br>Proporción: %{y:.1f}%<extra></extra>") %>%
      layout(xaxis=list(title=list(text="Categoría de Presión Arterial (mmHg)",font=list(size=12)),
                        tickfont=list(size=11),automargin=TRUE),
             yaxis=list(title=list(text="Proporción (%)",font=list(size=12)),
                        ticksuffix="%",range=list(0,max(d$pct)*1.28),tickfont=list(size=11)),
             showlegend=FALSE,margin=list(t=25,b=70,l=60,r=20),
             paper_bgcolor="rgba(0,0,0,0)",plot_bgcolor="rgba(0,0,0,0)")
  })
  
  output$g_lipidos <- renderPlotly({
    d <- ds() %>% filter(!is.na(redes)) %>%
      group_by(red_corta) %>%
      summarise(
        `Triglicéridos (mg/dL)` = round(mean(if("trigliceridos"%in%names(.))trigliceridos else NA_real_,na.rm=TRUE),1),
        `Colesterol Total (mg/dL)` = round(mean(if("col_total"%in%names(.))col_total else NA_real_,na.rm=TRUE),1),
        `LDL (mg/dL)` = round(mean(if("ldl"%in%names(.))ldl else NA_real_,na.rm=TRUE),1),
        `HDL (mg/dL)` = round(mean(if("hdl"%in%names(.))hdl else NA_real_,na.rm=TRUE),1),
        .groups="drop") %>%
      pivot_longer(-red_corta,names_to="param",values_to="val") %>%
      filter(!is.nan(val),!is.na(val),val>0)
    req(nrow(d)>0)
    plot_ly(d, x=~val, y=~red_corta, color=~param, type="bar", orientation="h",
            hovertemplate="<b>%{y}</b><br>%{legendgroup}: <b>%{x:.1f}</b><extra></extra>") %>%
      layout(barmode="group",
             xaxis=list(title=list(text="Promedio (mg/dL)",font=list(size=12)),tickfont=list(size=11)),
             yaxis=list(title=list(text="RIS",font=list(size=12)),automargin=TRUE,tickfont=list(size=11)),
             legend=list(orientation="h",x=0.5,xanchor="center",y=-0.30,font=list(size=11)),
             margin=list(t=15,b=100,l=10,r=20),
             paper_bgcolor="rgba(0,0,0,0)",plot_bgcolor="rgba(0,0,0,0)")
  })
  
  output$g_instruc_hba1c <- renderPlotly({
    d <- ds() %>%
      filter(!is.na(instruccion_lbl),as.character(instruccion_lbl)!="Sin dato",
             !is.na(hemoglic),hemoglic>0)
    req(nrow(d)>5)
    nr_instr <- n_distinct(d$instruccion_lbl,na.rm=TRUE)
    plot_ly(d, x=~instruccion_lbl, y=~hemoglic, color=~instruccion_lbl,
            type="box", colors=viridis(max(nr_instr,2)),
            hovertemplate="<b>%{x}</b><br>HbA1c: %{y:.2f}%<extra></extra>") %>%
      layout(xaxis=list(title=list(text="Grado de Instrucción",font=list(size=12)),
                        tickangle=-30,automargin=TRUE,tickfont=list(size=10)),
             yaxis=list(title=list(text="HbA1c (%)",font=list(size=12)),tickfont=list(size=11)),
             showlegend=FALSE,
             shapes=list(list(type="line",x0=-0.5,x1=max(nr_instr-0.5,0.5),y0=7,y1=7,
                              xref="x",yref="y",line=list(color="#C0392B",dash="dash",width=2))),
             annotations=list(list(x=0,y=7.25,text="<b>Meta <7%</b>",
                                   font=list(color="#C0392B",size=11),showarrow=FALSE)),
             margin=list(t=20,b=85,l=60,r=20),
             paper_bgcolor="rgba(0,0,0,0)",plot_bgcolor="rgba(0,0,0,0)")
  })
  
  output$g_cv_status <- renderPlotly({
    d <- ds() %>%
      filter(!is.na(curso_vida_lbl),as.character(curso_vida_lbl)!="Sin dato",!is.na(status_lbl)) %>%
      count(curso_vida_lbl,status_lbl) %>%
      group_by(curso_vida_lbl) %>% mutate(pct=round(n/sum(n)*100,1)) %>% ungroup()
    req(nrow(d)>0)
    orden_cv_plot <- rev(ORDEN_CV[ORDEN_CV!="Sin dato"])
    plot_ly(d, x=~pct, y=~curso_vida_lbl, color=~status_lbl, colors=COL_STATUS,
            type="bar", orientation="h",
            text=~ifelse(pct>=7,paste0(pct,"%"),""),
            textposition="inside",insidetextanchor="middle",
            textfont=list(size=10,color="white"),
            hovertemplate="<b>%{y}</b><br>%{legendgroup}: <b>%{x:.1f}%</b><extra></extra>") %>%
      layout(barmode="stack",
             xaxis=list(title=list(text="Distribución de Estado Clínico (%)",font=list(size=12)),
                        ticksuffix="%",tickfont=list(size=11)),
             yaxis=list(title=list(text="Curso de Vida (MINSA)",font=list(size=12)),
                        automargin=TRUE,tickfont=list(size=11),
                        categoryorder="array",categoryarray=orden_cv_plot),
             legend=list(orientation="h",x=0.5,xanchor="center",y=-0.28,font=list(size=11)),
             margin=list(t=15,b=95,l=10,r=20),
             paper_bgcolor="rgba(0,0,0,0)",plot_bgcolor="rgba(0,0,0,0)")
  })
  
  # ══════════════════════════════════════════════════════════
  # GRÁFICOS OPERACIONAL
  # ══════════════════════════════════════════════════════════
  
  output$g_tto <- renderPlotly({
    d <- ds(); N <- nrow(d); req(N>0)
    tbl <- tibble(
      v = c("Metformina","Sulfonilureas","Inhib. DPP-4","Insulina NPH",
            "Insulina Análoga","Glitazonas","Glifozinas","Agonistas GLP-1","Tto. No Farmacológico"),
      n = c(safe_sum(d,"metformina"),safe_sum(d,"sulfonilurea"),safe_sum(d,"inhibidores"),
            safe_sum(d,"insulinanph"),safe_sum(d,"insulinaa"),safe_sum(d,"glitazonas"),
            safe_sum(d,"glifozinas"),safe_sum(d,"agonistas"),safe_sum(d,"tratamiento"))
    ) %>%
      mutate(pct=round(n/N*100,1),etiq=paste0(pct,"% (n=",fmt_n(n),")"),
             v=fct_reorder(v,n),
             col=if_else(as.character(v)=="Metformina","#1A5276","#2E86C1"))
    x_max <- max(tbl$n,na.rm=TRUE)*1.40
    plot_ly(tbl, x=~n, y=~v, type="bar", orientation="h",
            marker=list(color=~col,line=list(color="white",width=0.5)),
            text=~etiq,textposition="outside",cliponaxis=FALSE,
            textfont=list(size=11,color="#2C3E50"),
            hovertemplate="<b>%{y}</b><br>N° atenciones: %{x:,}<br>%{text}<extra></extra>") %>%
      layout(xaxis=list(title=list(text="N° Atenciones (multifármaco posible)",font=list(size=12)),
                        tickformat=",",range=list(0,x_max),tickfont=list(size=11)),
             yaxis=list(title=list(text="Fármaco",font=list(size=12)),
                        automargin=TRUE,tickfont=list(size=11)),
             showlegend=FALSE,margin=list(t=10,b=55,l=10,r=10),
             paper_bgcolor="rgba(0,0,0,0)",plot_bgcolor="rgba(0,0,0,0)")
  })
  
  output$g_cumple <- renderPlotly({
    d <- ds() %>% filter(!is.na(redes),cumplimiento_lbl!="Sin dato") %>%
      count(red_corta,cumplimiento_lbl) %>%
      group_by(red_corta) %>% mutate(pct=round(n/sum(n)*100,1)) %>% ungroup()
    req(nrow(d)>0)
    plot_ly(d, x=~pct, y=~red_corta, color=~cumplimiento_lbl,
            colors=c("Cumple"="#1B8A4E","No cumple"="#C0392B","Iniciando"="#E67E22"),
            type="bar", orientation="h",
            text=~ifelse(pct>=8,paste0(pct,"%"),""),
            textposition="inside",insidetextanchor="middle",
            textfont=list(size=10,color="white"),
            hovertemplate="<b>%{y}</b><br>%{legendgroup}: <b>%{x:.1f}%</b><extra></extra>") %>%
      layout(barmode="stack",
             xaxis=list(title=list(text="Distribución de Cumplimiento (%)",font=list(size=12)),
                        ticksuffix="%",tickfont=list(size=11)),
             yaxis=list(title=list(text="RIS",font=list(size=12)),
                        automargin=TRUE,tickfont=list(size=11)),
             legend=list(orientation="h",x=0.5,xanchor="center",y=-0.28,font=list(size=11)),
             margin=list(t=15,b=95,l=10,r=20),
             paper_bgcolor="rgba(0,0,0,0)",plot_bgcolor="rgba(0,0,0,0)")
  })
  
  output$g_educ <- renderPlotly({
    d <- ds() %>% filter(!is.na(redes),!is.na(educacion)) %>%
      mutate(edu=if_else(educacion==1,"Recibió Educación","No Recibió")) %>%
      count(red_corta,edu) %>%
      group_by(red_corta) %>% mutate(pct=round(n/sum(n)*100,1)) %>% ungroup()
    req(nrow(d)>0)
    plot_ly(d, x=~pct, y=~red_corta, color=~edu,
            colors=c("Recibió Educación"="#1B8A4E","No Recibió"="#C0392B"),
            type="bar", orientation="h",
            text=~ifelse(pct>=8,paste0(pct,"%"),""),
            textposition="inside",insidetextanchor="middle",
            textfont=list(size=10,color="white"),
            hovertemplate="<b>%{y}</b><br>%{legendgroup}: <b>%{x:.1f}%</b><extra></extra>") %>%
      layout(barmode="stack",
             xaxis=list(title=list(text="Cobertura de Educación Terapéutica (%)",font=list(size=12)),
                        ticksuffix="%",tickfont=list(size=11)),
             yaxis=list(title=list(text="RIS",font=list(size=12)),
                        automargin=TRUE,tickfont=list(size=11)),
             legend=list(orientation="h",x=0.5,xanchor="center",y=-0.28,font=list(size=11)),
             margin=list(t=15,b=95,l=10,r=20),
             paper_bgcolor="rgba(0,0,0,0)",plot_bgcolor="rgba(0,0,0,0)")
  })
  
  output$g_hospi <- renderPlotly({
    d <- ds() %>% filter(!is.na(redes)) %>%
      group_by(red_corta) %>%
      summarise(Consultas=round(mean(consultas_n,na.rm=TRUE),1),
                Hospitalizaciones=round(mean(hospi_n,na.rm=TRUE),1),.groups="drop") %>%
      pivot_longer(-red_corta,names_to="ind",values_to="val") %>% filter(!is.nan(val))
    req(nrow(d)>0)
    plot_ly(d, x=~val, y=~red_corta, color=~ind,
            colors=c("Consultas"="#1A5276","Hospitalizaciones"="#C0392B"),
            type="bar", orientation="h",
            text=~as.character(val),textposition="outside",cliponaxis=FALSE,
            textfont=list(size=11,color="#2C3E50"),
            hovertemplate="<b>%{y}</b><br>%{legendgroup}: <b>%{x:.1f}</b> promedio<extra></extra>") %>%
      layout(barmode="group",
             xaxis=list(title=list(text="Promedio por Paciente",font=list(size=12)),
                        tickfont=list(size=11)),
             yaxis=list(title=list(text="RIS",font=list(size=12)),
                        automargin=TRUE,tickfont=list(size=11)),
             legend=list(orientation="h",x=0.5,xanchor="center",y=-0.28,font=list(size=11)),
             margin=list(t=15,b=95,l=10,r=20),
             paper_bgcolor="rgba(0,0,0,0)",plot_bgcolor="rgba(0,0,0,0)")
  })
  
  output$g_tiempo_enf <- renderPlotly({
    d <- ds() %>% filter(!is.na(redes),!is.na(tiempo_enf),tiempo_enf>=0,tiempo_enf<=50)
    req(nrow(d)>0)
    plot_ly(d, x=~red_corta, y=~tiempo_enf, color=~red_corta, type="box", colors=PALETA,
            hovertemplate="<b>%{x}</b><br>Tiempo enfermedad: %{y:.1f} años<extra></extra>") %>%
      layout(xaxis=list(title=list(text="RIS",font=list(size=12)),
                        tickangle=-20,automargin=TRUE,tickfont=list(size=10)),
             yaxis=list(title=list(text="Tiempo de Enfermedad (años)",font=list(size=12)),
                        tickfont=list(size=11)),
             showlegend=FALSE,margin=list(t=15,b=75,l=60,r=20),
             paper_bgcolor="rgba(0,0,0,0)",plot_bgcolor="rgba(0,0,0,0)")
  })
  
  output$g_insulinas <- renderPlotly({
    d <- ds(); N <- nrow(d); req(N>0)
    ins_cols <- c("Insulina NPH"="insulinanph","Insulina Análoga"="insulinaa",
                  "Glargina 100 U/mL"="glargina100","Glargina 300 U/mL"="glargina300",
                  "Detemir/Degludec"="deglude","Lispro"="lyspro",
                  "Glulisina"="glulisina","Aspart"="aspart")
    ins <- tibble(tipo=names(ins_cols),
                  n=sapply(ins_cols, function(col) safe_sum(d,col))) %>%
      mutate(pct=round(n/N*100,1),etiq=paste0(pct,"% (n=",fmt_n(n),")"),
             tipo=fct_reorder(tipo,n)) %>% filter(n>0)
    req(nrow(ins)>0)
    x_max <- max(ins$n,na.rm=TRUE)*1.40
    plot_ly(ins, x=~n, y=~tipo, type="bar", orientation="h",
            marker=list(color=colorRampPalette(c("#AED6F1","#1A5276"))(nrow(ins)),
                        line=list(color="white",width=0.5)),
            text=~etiq,textposition="outside",cliponaxis=FALSE,
            textfont=list(size=11,color="#2C3E50"),
            hovertemplate="<b>%{y}</b><br>N° atenciones: %{x:,}<extra></extra>") %>%
      layout(xaxis=list(title=list(text="N° Atenciones con Insulina Registrada",font=list(size=12)),
                        tickformat=",",range=list(0,x_max),tickfont=list(size=11)),
             yaxis=list(title=list(text="Tipo de Insulina",font=list(size=12)),
                        automargin=TRUE,tickfont=list(size=11)),
             showlegend=FALSE,margin=list(t=10,b=55,l=10,r=10),
             paper_bgcolor="rgba(0,0,0,0)",plot_bgcolor="rgba(0,0,0,0)")
  })
  
  # ══════════════════════════════════════════════════════════
  # TABLAS DT
  # ══════════════════════════════════════════════════════════
  dt_b <- function(x,...) datatable(x,...,rownames=FALSE,
                                    extensions=c("Buttons","Scroller"),
                                    options=list(dom="Bfrtip",
                                                 buttons=list("copy","csv",
                                                              list(extend="excel",text="Excel",filename=paste0("reporte_",Sys.Date())),
                                                              "pdf","print"),
                                                 scrollX=TRUE,scrollY="390px",scroller=TRUE,pageLength=30,
                                                 language=list(search="Buscar:",
                                                               info="Mostrando _START_-_END_ de _TOTAL_",
                                                               paginate=list(previous="Ant.",`next`="Sig."))),
                                    class="table table-bordered table-hover table-striped table-sm")
  
  output$tbl_red <- renderDT({
    d <- ds(); req(nrow(d)>0)
    dt_b(d %>% group_by(RIS=red_corta) %>%
           summarise(`N° Atenciones`=n(),
                     `% Controlado` =round(mean(status_lbl=="CONTROLADO",   na.rm=TRUE)*100,1),
                     `% Descomp.`   =round(mean(status_lbl=="DESCOMPENSADO",na.rm=TRUE)*100,1),
                     `% HTA`        =round(mean(hta==1,       na.rm=TRUE)*100,1),
                     `% Obesidad`   =round(mean(obesidad==1,  na.rm=TRUE)*100,1),
                     `HbA1c Media`  =round(mean(hemoglic,     na.rm=TRUE),2),
                     `% Metformina` =round(mean(metformina==1,na.rm=TRUE)*100,1),
                     `% Cumple`     =round(mean(cumplimiento_lbl=="Cumple",na.rm=TRUE)*100,1),
                     `% Educ.`      =round(mean(educacion==1, na.rm=TRUE)*100,1),
                     `N° EESS`      =n_distinct(establecimiento),.groups="drop") %>%
           filter(!is.na(RIS)) %>% arrange(desc(`N° Atenciones`))) %>%
      formatStyle("% Controlado",background=styleColorBar(c(0,100),"#1B8A4E"),
                  backgroundSize="90% 65%",backgroundRepeat="no-repeat",backgroundPosition="center")
  })
  
  output$tbl_eess <- renderDT({
    d <- ds(); req(nrow(d)>0)
    dt_b(d %>% group_by(EESS=establecimiento,RIS=red_corta) %>%
           summarise(`N° Atenciones`=n(),
                     `% Controlado`=round(mean(status_lbl=="CONTROLADO",   na.rm=TRUE)*100,1),
                     `% Descomp.`  =round(mean(status_lbl=="DESCOMPENSADO",na.rm=TRUE)*100,1),
                     `HbA1c Media` =round(mean(hemoglic,na.rm=TRUE),2),
                     `% Cumple`    =round(mean(cumplimiento_lbl=="Cumple",na.rm=TRUE)*100,1),
                     `% Educ.`     =round(mean(educacion==1,na.rm=TRUE)*100,1),.groups="drop") %>%
           filter(!is.na(EESS)) %>% arrange(desc(`N° Atenciones`)))
  })
  
  output$tbl_dist <- renderDT({
    d <- dc(); req(nrow(d)>0)
    dt_b(d %>% group_by(Distrito=distrito_res,DIRESA=pertenece_diris) %>%
           summarise(`N° Casos`  =n(),
                     `% Caso Nuevo`=round(mean(tcaso_lbl=="Caso Nuevo",    na.rm=TRUE)*100,1),
                     `% DM Tipo 2` =round(mean(tdiabetes_lbl=="DM Tipo 2",na.rm=TRUE)*100,1),
                     `% Mujer`     =round(mean(sexo_lbl=="Mujer",          na.rm=TRUE)*100,1),
                     `Edad Media`  =round(mean(edad,                       na.rm=TRUE),1),.groups="drop") %>%
           arrange(desc(`N° Casos`)))
  })
  
  output$tbl_com <- renderDT({
    d <- ds(); total_N <- nrow(d); req(total_N>0)
    dt_b(resumen_comorbilidades(d)) %>%
      formatStyle("Prevalencia (%)",background=styleColorBar(c(0,100),"#C0392B"),
                  backgroundSize="90% 65%",backgroundRepeat="no-repeat",backgroundPosition="center")
  })
  
  output$tbl_tto <- renderDT({
    d <- ds(); req(nrow(d)>0)
    dt_b(d %>% group_by(RIS=red_corta) %>%
           summarise(`N° Atenciones`=n(),
                     `% Metformina` =round(mean(metformina==1,  na.rm=TRUE)*100,1),
                     `% Sulfonilurea`=round(mean(sulfonilurea==1,na.rm=TRUE)*100,1),
                     `% DPP-4`      =round(mean(inhibidores==1, na.rm=TRUE)*100,1),
                     `% Insulina NPH`=round(mean(insulinanph==1,na.rm=TRUE)*100,1),
                     `% Ins. Análoga`=round(mean(insulinaa==1,  na.rm=TRUE)*100,1),
                     `% Glifozinas`  =round(mean(glifozinas==1, na.rm=TRUE)*100,1),
                     `% GLP-1`       =round(mean(agonistas==1,  na.rm=TRUE)*100,1),
                     `% Cumple`      =round(mean(cumplimiento_lbl=="Cumple",na.rm=TRUE)*100,1),
                     .groups="drop") %>%
           filter(!is.na(RIS)) %>% arrange(desc(`N° Atenciones`)))
  })
  
  output$tbl_fic <- renderDT({
    d <- dc(); req(nrow(d)>0)
    dt_b(resumen_casos_ris(d)) %>%
      formatStyle("% Caso Nuevo",background=styleColorBar(c(0,100),"#C0392B"),
                  backgroundSize="90% 65%",backgroundRepeat="no-repeat",backgroundPosition="center") %>%
      formatStyle("% DM Tipo 2",background=styleColorBar(c(0,100),"#1A5276"),
                  backgroundSize="90% 65%",backgroundRepeat="no-repeat",backgroundPosition="center")
  })
  
  output$tbl_seg <- renderDT({
    d <- ds(); req(nrow(d)>0)
    dt_b(resumen_seg_eess(d)) %>%
      formatStyle("% Controlado",background=styleColorBar(c(0,100),"#1B8A4E"),
                  backgroundSize="90% 65%",backgroundRepeat="no-repeat",backgroundPosition="center") %>%
      formatStyle("% Descomp.",background=styleColorBar(c(0,100),"#E67E22"),
                  backgroundSize="90% 65%",backgroundRepeat="no-repeat",backgroundPosition="center") %>%
      formatStyle("HbA1c Media (%)",
                  color=styleInterval(c(7,9),c("#1B8A4E","#E67E22","#C0392B")),
                  fontWeight="bold")
  })
  
  # ══════════════════════════════════════════════════════════
  # DESCARGAS — [v5.4-C] SOLO RESÚMENES EJECUTIVOS
  # Cada descarga genera un Excel multi-hoja con resúmenes,
  # jamás la base de datos cruda.
  # ══════════════════════════════════════════════════════════
  
  # dl_seg / dl_seg2 → Resumen seguimiento (3 hojas)
  gen_excel_seg <- function(f, d) {
    write_xlsx(list(
      "Resumen por RIS"        = resumen_seg_ris(d),
      "Resumen por EESS"       = resumen_seg_eess(d),
      "Comorbilidades"         = resumen_comorbilidades(d),
      "Medicamentos"           = resumen_medicamentos(d)
    ), f)
  }
  
  # dl_fic / dl_fic2 → Resumen casos (3 hojas)
  gen_excel_cas <- function(f, d) {
    write_xlsx(list(
      "Resumen por RIS-Distrito" = resumen_casos_ris(d),
      "Comorbilidades Captación" = resumen_comorbilidades(d),
      "Medicamentos Captación"   = resumen_medicamentos(d)
    ), f)
  }
  
  output$dl_seg <- downloadHandler(
    filename = function() paste0("seguimiento_resumen_",Sys.Date(),".xlsx"),
    content  = function(f) gen_excel_seg(f, ds()))
  
  output$dl_fic <- downloadHandler(
    filename = function() paste0("casos_resumen_",Sys.Date(),".xlsx"),
    content  = function(f) gen_excel_cas(f, dc()))
  
  output$dl_seg2 <- downloadHandler(
    filename = function() paste0("seguimiento_resumen_",Sys.Date(),".xlsx"),
    content  = function(f) gen_excel_seg(f, ds()))
  
  output$dl_fic2 <- downloadHandler(
    filename = function() paste0("casos_resumen_",Sys.Date(),".xlsx"),
    content  = function(f) gen_excel_cas(f, dc()))
  
  output$dl_red <- downloadHandler(
    filename = function() paste0("resumen_RIS_",Sys.Date(),".xlsx"),
    content  = function(f) write_xlsx(list(
      "Indicadores por RIS" = resumen_seg_ris(ds()),
      "Comorbilidades"      = resumen_comorbilidades(ds()),
      "Medicamentos"        = resumen_medicamentos(ds())
    ), f))
  
  output$dl_dist <- downloadHandler(
    filename = function() paste0("resumen_distritos_",Sys.Date(),".xlsx"),
    content  = function(f) write_xlsx(list(
      "Casos por Distrito" = resumen_casos_ris(dc()),
      "Seguimiento × Distrito" = ds() %>%
        filter(!is.na(distrito_res),distrito_res!="Sin ubigeo") %>%
        group_by(Distrito=distrito_res) %>%
        summarise(`N° Atenciones`=n(),
                  `% Controlado`=round(mean(status_lbl=="CONTROLADO",na.rm=TRUE)*100,1),
                  `HbA1c Media` =round(mean(hemoglic,na.rm=TRUE),2),
                  `% HTA`       =round(mean(hta==1,na.rm=TRUE)*100,1),
                  .groups="drop") %>% arrange(desc(`N° Atenciones`))
    ), f))
}

# ============================================================
# 12. LANZAR
# ============================================================
shinyApp(ui=ui, server=server)