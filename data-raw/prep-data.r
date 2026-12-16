
## Preparación de datos ----------------------------------------------------
##
## Une las bases de Punta Arenas (REDCap, 2024) y Santiago (planilla del
## Liceo Gabriela Mistral, 2022-2023) y calcula los índices del Cuestionario
## de Cronotipo de Munich (MCTQ) con las mismas fórmulas en ambas ciudades.
##
## Reglas de depuración (se describen en docs/index.qmd):
##
## 1. MCTQ con fórmulas estándar (Roenneberg et al., 2003, 2012; Wittmann
##    et al., 2006), asumiendo 5 días escolares por semana:
##      SDweek = (5 * SDw + 2 * SDf) / 7
##      MSFsc  = MSF - (SDf - SDweek) / 2   si SDf > SDw; si no, MSF
##      SJL    = |MSF - MSW|                (jetlag social absoluto)
##      SJLrel = MSF - MSW                  (con signo)
##    Los puntos medios se expresan en horas desde la medianoche, en el
##    rango [-6, 18) (por ejemplo, 23:30 = -0.5), para promediar sin saltos.
## 2. Una duración de sueño menor a 3 h o mayor a 15 h se considera un error
##    de registro: esa noche (semana o fin de semana) y todo lo que se
##    calcula con ella queda como faltante. No se imputan horarios.
## 3. Santiago no tiene horarios crudos. La planilla trae las duraciones y
##    los puntos medios "corregidos" (MSF y MSW menos (SDf - SDweek) / 2,
##    aplicado incluso cuando SDf < SDw). Se reconstruyen MSF y MSW sumando
##    esa misma cantidad: el resultado cae en la grilla de 5 minutos de los
##    horarios reportados, lo que confirma la fórmula. El jetlag social de
##    la planilla no se usa: tiene el signo invertido y valores en fracción
##    de día en parte de los casos.
## 4. SPAQ: el GSS se prorratea (media de los ítems respondidos x 11) cuando
##    falta un solo ítem de 11; con más faltantes queda como faltante. El
##    criterio SAD queda faltante cuando el GSS falta (antes se codificaba
##    como "Típico").
## 5. Se eliminan las filas de Santiago sin ningún dato.

## Importar librerías
library(data.table)

DIAS_ESCOLARES <- 5
DURACION_MIN <- 3
DURACION_MAX <- 15

## Funciones ----------------------------------------------------------------

hora_a_num <- function(x) {
  p <- tstrsplit(x, ":", fixed = TRUE)
  as.numeric(p[[1]]) + as.numeric(p[[2]]) / 60
}

## Horas desde la medianoche en el rango [-6, 18)
envolver <- function(h) ((h + 6) %% 24) - 6

## Índices del MCTQ a partir de duraciones y puntos medios sin corregir
indices_mctq <- function(SDw, SDf, MSW, MSF) {
  valida_w <- !is.na(SDw) & SDw >= DURACION_MIN & SDw <= DURACION_MAX
  valida_f <- !is.na(SDf) & SDf >= DURACION_MIN & SDf <= DURACION_MAX

  excl_w <- !is.na(SDw) & !valida_w
  excl_f <- !is.na(SDf) & !valida_f

  SDw[!valida_w] <- NA; MSW[!valida_w] <- NA
  SDf[!valida_f] <- NA; MSF[!valida_f] <- NA

  SDweek <- (DIAS_ESCOLARES * SDw + (7 - DIAS_ESCOLARES) * SDf) / 7
  MSFsc <- ifelse(SDf > SDw, MSF - (SDf - SDweek) / 2, MSF)

  data.table(
    munich_horas_semana = SDw,
    munich_horas_finde  = SDf,
    munich_horas_diff   = SDf - SDw,
    munich_msw          = MSW,
    munich_msf          = MSF,
    munich_msfsc        = MSFsc,
    munich_sjl          = abs(MSF - MSW),
    munich_sjl_rel      = MSF - MSW,
    mctq_excl_semana    = excl_w,
    mctq_excl_finde     = excl_f
  )
}

## Índices del MCTQ a partir de horarios de acostarse y despertar
mctq_desde_horarios <- function(SOw, SEw, SOf, SEf) {
  sow <- hora_a_num(SOw); sew <- hora_a_num(SEw)
  sof <- hora_a_num(SOf); sef <- hora_a_num(SEf)
  SDw <- (sew - sow) %% 24
  SDf <- (sef - sof) %% 24
  indices_mctq(SDw = SDw, SDf = SDf,
               MSW = envolver(sow + SDw / 2),
               MSF = envolver(sof + SDf / 2))
}

spaq_a_num <- function(x) as.numeric(x) - 1

# Datos de Punta Arenas ---------------------------------------------------

puq <- fread("data-raw/raw_puq.csv", encoding = "UTF-8")

mctq_puq <- with(puq, mctq_desde_horarios(SOw = hora_de_dormir_1,
                                          SEw = hora_de_despertar_1,
                                          SOf = hora_de_dormir_2,
                                          SEf = hora_de_despertar_2))

items_spaq <- c("horas_de_sueno", "meterse_en_problemas", "actividad_social",
                "abuso_de_sustancias", "estado_de_animo", "rendimiento_escolar",
                "notas", "peso_corporal", "irritabilidad", "nivel_de_energia",
                "apetito")
spaq_items <- as.matrix(puq[, lapply(.SD, spaq_a_num), .SDcols = items_spaq])
n_resp <- rowSums(!is.na(spaq_items))
gss_puq <- ifelse(n_resp >= length(items_spaq) - 1,
                  round(rowMeans(spaq_items, na.rm = TRUE) * length(items_spaq)),
                  NA_real_)

## Gravedad: 0 = sin problema; el ítem no se pregunta si no es un problema
gravedad <- fifelse(puq$es_un_problema == 0, 0, spaq_a_num(puq$gravedad_problema))

data_puq <- data.table(
  comuna            = "Punta Arenas",
  edad              = puq$age,
  psqi_global       = puq$clasificacion_global,
  psqi_cat          = as.numeric(puq$clasificacion_global > 5),
  ho_score          = puq$puntaje_total_matutinindadvespertinidad,
  mctq_puq,
  spaq_gss          = gss_puq,
  spaq_gss_prorrateado = n_resp == length(items_spaq) - 1,
  spaq_problema_cat = puq$es_un_problema,
  spaq_sad_cat      = as.numeric(gss_puq > 18 & gravedad > 0)
)

# Datos de Santiago -------------------------------------------------------

scl <- suppressMessages(readxl::read_excel("data-raw/raw_scl.xlsx", col_names = FALSE))
names(scl) <- as.character(unlist(scl[24, ]))
scl <- as.data.table(scl[-(1:24), ])
scl <- scl[, lapply(.SD, function(v) suppressWarnings(as.numeric(v)))]

## Remover filas sin ningún dato
vars_scl <- c("Pitcat", "HO", "sdwd", "sdfd", "msfc", "mswc", "GSS", "spaqprob", "sadcrit")
scl <- scl[rowSums(!is.na(scl[, ..vars_scl])) > 0]

## Reconstruir MSF y MSW sin corregir (ver regla 3)
correccion <- with(scl, (sdfd - (DIAS_ESCOLARES * sdwd + (7 - DIAS_ESCOLARES) * sdfd) / 7) / 2)
mctq_scl <- indices_mctq(SDw = scl$sdwd, SDf = scl$sdfd,
                         MSW = envolver(scl$mswc + correccion),
                         MSF = envolver(scl$msfc + correccion))

data_scl <- data.table(
  comuna            = "Santiago",
  edad              = NA_real_,
  psqi_global       = NA_real_,
  psqi_cat          = scl$Pitcat - 1,
  ho_score          = scl$HO,
  mctq_scl,
  spaq_gss          = scl$GSS,
  spaq_gss_prorrateado = FALSE,
  spaq_problema_cat = scl$spaqprob,
  spaq_sad_cat      = fifelse(is.na(scl$GSS), NA_real_, fifelse(scl$sadcrit %in% 1, 1, 0))
)

# Base unida --------------------------------------------------------------

sleep <- rbind(data_puq, data_scl)
sleep[, id := .I]
setcolorder(sleep, c("id", "comuna"))

sleep[, psqi_cat := factor(psqi_cat, levels = 0:1, labels = c("Buen dormir", "Mal dormir"))]
sleep[, spaq_problema_cat := factor(spaq_problema_cat, levels = 0:1,
                                    labels = c("No es un problema", "Es un problema"))]
sleep[, spaq_sad_cat := factor(spaq_sad_cat, levels = 0:1, labels = c("Típico", "SAD"))]

## Resumen de la depuración
print(sleep[, .(n = .N,
                noches_semana_excluidas = sum(mctq_excl_semana),
                noches_finde_excluidas  = sum(mctq_excl_finde),
                gss_prorrateado         = sum(spaq_gss_prorrateado)), by = comuna])

save(sleep, file = "data/sleep.RData")

fwrite(x = sleep, file = "data-raw/data_full.csv")
fwrite(x = sleep[comuna == "Punta Arenas", -c("comuna")], file = "data-raw/data_puq.csv")
fwrite(x = sleep[comuna == "Santiago", -c("comuna")], file = "data-raw/data_scl.csv")
