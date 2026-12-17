
## Preparación de datos ----------------------------------------------------
##
## Base de adolescentes de Punta Arenas (REDCap, marzo a junio de 2024).
## Calcula los índices del Cuestionario de Cronotipo de Munich (MCTQ), el
## índice global de estacionalidad del SPAQ y las covariables del registro
## general.
##
## Reglas de depuración (se describen en docs/index.qmd):
##
## 1. MCTQ con fórmulas estándar (Roenneberg et al., 2003, 2012; Wittmann
##    et al., 2006), con los días de clases que declaró cada participante
##    (WD; 5 cuando falta):
##      SDweek = (WD * SDw + (7 - WD) * SDf) / 7
##      MSFsc  = MSF - (SDf - SDweek) / 2   si SDf > SDw; si no, MSF
##      SJL    = |MSF - MSW|                (jetlag social absoluto)
##      SJLrel = MSF - MSW                  (con signo)
##    Los horarios de acostarse y despertar y los puntos medios se expresan
##    en horas desde la medianoche, en el rango [-6, 18) (por ejemplo,
##    23:30 = -0.5), para promediar sin saltos.
## 2. Una duración de sueño menor a 3 h o mayor a 15 h se considera un error
##    de registro: esa noche (semana o fin de semana) y todo lo que se
##    calcula con ella queda como faltante. No se imputan horarios.
## 3. SPAQ: el GSS se prorratea (media de los ítems respondidos x 11) cuando
##    falta un solo ítem de 11; con más faltantes queda como faltante. El
##    criterio SAD (GSS > 18 y gravedad al menos moderada) queda faltante cuando
##    el GSS falta.
## 4. Horne-Östberg (versión reducida de 5 ítems): la categoría se recalcula
##    desde el puntaje con los puntos de corte de Adan y Almirall (1991),
##    porque la categoría marcada en REDCap no coincide con el puntaje en
##    algunos casos.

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

## Índices del MCTQ a partir de horarios de acostarse y despertar
mctq_desde_horarios <- function(SOw, SEw, SOf, SEf, WD) {
  sow <- hora_a_num(SOw); sew <- hora_a_num(SEw)
  sof <- hora_a_num(SOf); sef <- hora_a_num(SEf)
  SDw <- (sew - sow) %% 24
  SDf <- (sef - sof) %% 24
  MSW <- envolver(sow + SDw / 2)
  MSF <- envolver(sof + SDf / 2)

  valida_w <- !is.na(SDw) & SDw >= DURACION_MIN & SDw <= DURACION_MAX
  valida_f <- !is.na(SDf) & SDf >= DURACION_MIN & SDf <= DURACION_MAX
  excl_w <- !is.na(SDw) & !valida_w
  excl_f <- !is.na(SDf) & !valida_f
  SDw[!valida_w] <- NA; MSW[!valida_w] <- NA; sow[!valida_w] <- NA; sew[!valida_w] <- NA
  SDf[!valida_f] <- NA; MSF[!valida_f] <- NA; sof[!valida_f] <- NA; sef[!valida_f] <- NA

  WD <- fifelse(is.na(WD), DIAS_ESCOLARES, WD)
  SDweek <- (WD * SDw + (7 - WD) * SDf) / 7
  MSFsc <- ifelse(SDf > SDw, MSF - (SDf - SDweek) / 2, MSF)

  data.table(
    munich_dias_clases  = WD,
    munich_dormir_semana     = envolver(sow),
    munich_despertar_semana  = envolver(sew),
    munich_dormir_finde      = envolver(sof),
    munich_despertar_finde   = envolver(sef),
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

spaq_a_num <- function(x) as.numeric(x) - 1
si_no <- function(x, si = 1, no = 2) factor(fcase(x == si, "Sí", x == no, "No"), levels = c("No", "Sí"))

# Datos de Punta Arenas ---------------------------------------------------

puq <- fread("data-raw/raw_puq.csv", encoding = "UTF-8")

mctq <- with(puq, mctq_desde_horarios(SOw = hora_de_dormir_1,
                                      SEw = hora_de_despertar_1,
                                      SOf = hora_de_dormir_2,
                                      SEf = hora_de_despertar_2,
                                      WD  = asistencia_dias))

## SPAQ
items_spaq <- c("horas_de_sueno", "meterse_en_problemas", "actividad_social",
                "abuso_de_sustancias", "estado_de_animo", "rendimiento_escolar",
                "notas", "peso_corporal", "irritabilidad", "nivel_de_energia",
                "apetito")
spaq_items <- as.matrix(puq[, lapply(.SD, spaq_a_num), .SDcols = items_spaq])
n_resp <- rowSums(!is.na(spaq_items))
gss <- ifelse(n_resp >= length(items_spaq) - 1,
              round(rowMeans(spaq_items, na.rm = TRUE) * length(items_spaq)),
              NA_real_)

## Gravedad: 0 = sin problema; el ítem no se pregunta si no es un problema
gravedad <- fifelse(puq$es_un_problema == 0, 0, spaq_a_num(puq$gravedad_problema))

## Pantallas: cuánto antes de dormir deja el dispositivo (no usa = no aplica)
pantallas <- with(puq, fcase(
  uso_aparato_electronico == 0, "No usa o deja 5 min antes o más",
  tiempo_antesdedormir %in% 1:3, "No usa o deja 5 min antes o más",
  tiempo_antesdedormir == 4,     "Justo antes de dormir"
))

## Horne-Östberg reducido: categorías de Adan y Almirall (1991)
ho_cat <- cut(puq$puntaje_total_matutinindadvespertinidad,
              breaks = c(3, 7, 11, 17, 21, 25),
              labels = c("Claramente vespertino", "Moderadamente vespertino",
                         "Intermedio", "Moderadamente matutino", "Claramente matutino"))

sleep <- data.table(
  id                   = seq_len(nrow(puq)),
  fecha                = as.IDate(puq$fecha_entrevista),
  edad                 = puq$age,
  comparte_dormitorio  = si_no(puq$comparte_dormitorio),
  actividad_fisica     = si_no(puq$actividad_fisica),
  pantallas            = factor(pantallas, levels = c("No usa o deja 5 min antes o más",
                                                      "Justo antes de dormir")),
  medicamento          = si_no(puq$medicamento),
  diagnostico_sueno    = si_no(puq$diagnostico_clinico),
  psqi_global          = puq$clasificacion_global,
  psqi_cat             = factor(fifelse(puq$clasificacion_global > 5, "Mal dormir", "Buen dormir"),
                                levels = c("Buen dormir", "Mal dormir")),
  psqi_c1_calidad      = puq$score_calidadsuenno,
  psqi_c2_latencia     = puq$puntaje_latencia_del_sueno,
  psqi_c3_duracion     = puq$score_duraciondeldormir,
  psqi_c4_eficiencia   = puq$score_componente4,
  psqi_c5_alteraciones = puq$categorizacion_comp5,
  psqi_c6_medicamentos = puq$score_usodemedicamentos,
  psqi_c7_disfuncion   = puq$score_disf_nocturna,
  ho_score             = puq$puntaje_total_matutinindadvespertinidad,
  ho_cat               = ho_cat,
  mctq,
  spaq_gss             = gss,
  spaq_gss_prorrateado = n_resp == length(items_spaq) - 1,
  spaq_problema_cat    = factor(puq$es_un_problema, levels = 0:1,
                                labels = c("No es un problema", "Es un problema")),
  spaq_sad_cat         = factor(as.numeric(gss > 18 & gravedad > 0), levels = 0:1,
                                labels = c("Típico", "SAD"))
)

## Resumen de la depuración
print(sleep[, .(n = .N,
                noches_semana_excluidas = sum(mctq_excl_semana),
                noches_finde_excluidas  = sum(mctq_excl_finde),
                dias_clases_distinto_5  = sum(munich_dias_clases != DIAS_ESCOLARES),
                gss_prorrateado         = sum(spaq_gss_prorrateado),
                ho_cat_recodificada     = sum(as.integer(ho_cat) != 6 - puq$categorizacion_matutinidadvespertinidad,
                                              na.rm = TRUE))])

save(sleep, file = "data/sleep.RData")
fwrite(x = sleep, file = "data-raw/data_puq.csv")
