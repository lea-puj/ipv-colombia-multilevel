#################################################################
##  ROBUSTEZ: SUPUESTO DE EFECTOS ALEATORIOS (CRE / MUNDLAK)   ##
#################################################################

# Sigue a Antonakis, Bastardoz y Rönkkö (2021), "On ignoring the random effects assumption in
# multilevel models: Review, critique, and recommendations", Organizational Research Methods, y a
# Mundlak (1978).

# Supuesto que se pone a prueba: el efecto municipal no observado u_j no está correlacionado con las
# variables individuales, cov(x_ij, u_j) = 0.

# Procedimiento:
#   1. Se calculan las medias municipales (sin ponderar, sobre la muestra de estimación) de todas
#      las columnas de nivel 1 del modelo: variables individuales, categorías de las variables
#      categóricas, la interacción edad a la unión x zona y las interacciones entre niveles.
#   2. Se estima el modelo de efectos aleatorios correlacionados (CRE): M_E6 + medias municipales.
#      Como la autonomía tiene pendiente aleatoria, se agrega también la interacción entre la
#      autonomía y su media municipal (versión del CRE para pendientes aleatorias).
#   3. Se contrasta H0: coeficientes de las medias = 0, con una prueba de razón de verosimilitud
#      (RE frente a CRE) y con pruebas de Wald conjuntas. Si se rechaza H0, el supuesto de
#      efectos aleatorios no se sostiene.
#   4. Se comparan los coeficientes del modelo de efectos aleatorios (RE) con los del CRE.
#   5. Se estima una segunda especificación (CRE-B) sin las versiones ponderadas de la autonomía y
#      la educación superior municipales, que en el CRE quedan casi colineales con sus medias sin
#      ponderar. Se repiten el contraste y la comparación de coeficientes.

# ESTIMACIÓN: todos los modelos se estiman con glmmTMB por máxima verosimilitud con la aproximación de
# Laplace (REML = FALSE). Es el mismo método que glmer con nAGQ = 1, pero glmmTMB calcula las
# derivadas de forma exacta y converge en minutos; con glmer, el optimizador sin derivadas tardaba
# horas y no convergía. En 04_ml_vs_reml.R ambas implementaciones dieron los mismos resultados.
# Con nAGQ = 0 no se maximiza la verosimilitud completa y la prueba de razón de verosimilitud no es
# válida. Por eso el modelo RE de este script puede diferir levemente de M_E6.

# El modelo RE es el mismo que 04_ml_vs_reml.R guarda como M_tmb_ml.rds: si ese archivo existe, se
# reutiliza. Los demás modelos se guardan en 00_data/processed; para reestimarlos, recalcular <- TRUE.

# Input:  00_data/processed/M_E6.rds y 00_data/processed/model_data_estimation.rds
# Output: output/03_multilevel_model/re_assumption/ (CSV)


library(lme4)
library(glmmTMB)
library(tidyverse)
library(here)

# Rutas del proyecto
dir_processed <- here("00_data", "processed")
dir_out       <- here("output", "03_multilevel_model", "re_assumption")

if (!dir.exists(dir_out)) dir.create(dir_out, recursive = TRUE)

recalcular <- FALSE

# Límites del optimizador más amplios que los de defecto, por el número de efectos fijos del CRE
control_tmb <- glmmTMBControl(optCtrl = list(iter.max = 1e4, eval.max = 1e4))



# 1. C A R G A   D E L   M O D E L O   Y   L O S   D A T O S
#-----------------------------------------------------------------------------------------------------------------------

if (!exists("M_E6") || !exists("data.mlvl")) {
  M_E6      <- readRDS(file.path(dir_processed, "M_E6.rds"))
  data.mlvl <- readRDS(file.path(dir_processed, "model_data_estimation.rds"))
}

# Muestra de estimación: las filas sin datos faltantes en las variables del modelo
vars_modelo <- all.vars(formula(M_E6))

d <- data.mlvl %>%
  filter(if_all(all_of(vars_modelo), ~ !is.na(.x)))

stopifnot(nrow(d) == nobs(M_E6))

# Matriz de diseño de los efectos fijos: una columna por coeficiente del modelo
X   <- getME(M_E6, "X")
grp <- model.frame(M_E6)$codmpio

stopifnot(identical(as.character(d$codmpio), as.character(grp)))



# 2. M E D I A S   M U N I C I P A L E S   D E   L A S   C O L U M N A S   D E   N I V E L   1
#-----------------------------------------------------------------------------------------------------------------------

# Una columna es de nivel 1 si varía dentro de al menos un municipio. Así quedan fuera el intercepto
# y las variables municipales, y quedan dentro las individuales, sus categorías y las interacciones.

varia_dentro <- apply(X, 2, function(x) any(tapply(x, grp, function(v) length(unique(v)) > 1)))

cols_n1 <- colnames(X)[varia_dentro]
cols_n1   # revisar que la lista sea la esperada

# Medias municipales sin ponderar
medias <- as.data.frame(apply(X[, cols_n1, drop = FALSE], 2, function(x) ave(x, grp)))

# Nombres sin espacios ni tildes para usarlos en la fórmula
limpiar <- function(x) paste0("cm_", gsub("[^A-Za-z0-9]+", "_", iconv(x, to = "ASCII//TRANSLIT")))

diccionario <- tibble(termino = cols_n1, media = limpiar(cols_n1))
names(medias) <- diccionario$media

diccionario
write_csv(diccionario, file.path(dir_out, "03_cre_diccionario_medias.csv"))

data_cre <- bind_cols(d, medias)


# Las variables municipales de autonomía y educación superior ya son medias municipales de variables
# individuales, pero ponderadas con los factores de expansión. Se revisa su correlación con las
# medias sin ponderar, porque una correlación muy alta afecta la precisión de ambos coeficientes.

cm_decision <- diccionario$media[diccionario$termino == "decisionEs autónoma"]
cm_edusup   <- diccionario$media[diccionario$termino == "h_eduSup"]

correlaciones <- tibble(
  variable_municipal = c("lvl2_decision_c", "lvl2_edusup_c"),
  media_sin_ponderar = c(cm_decision, cm_edusup),
  correlacion        = c(cor(data_cre$lvl2_decision_c, data_cre[[cm_decision]]),
                         cor(data_cre$lvl2_edusup_c,   data_cre[[cm_edusup]]))
)

correlaciones
write_csv(correlaciones, file.path(dir_out, "03_cre_correlaciones_medias.csv"))



# 3. E S T I M A C I Ó N   D E   L O S   M O D E L O S   R E   Y   C R E
#-----------------------------------------------------------------------------------------------------------------------

# Modelo CRE: M_E6 + medias municipales + autonomía x su media municipal (pendiente aleatoria)
f_cre <- update(
  formula(M_E6),
  as.formula(paste(". ~ . +", paste(diccionario$media, collapse = " + "),
                   "+ decision:", cm_decision))
)

f_cre

# Estima un modelo con glmmTMB, o lo lee si ya está guardado. Cada modelo se guarda apenas termina.
estimar <- function(formula_modelo, archivo) {
  if (recalcular || !file.exists(archivo)) {
    fit <- glmmTMB(formula_modelo, data = data_cre, family = binomial,
                   REML = FALSE, control = control_tmb)
    saveRDS(fit, archivo)
  } else {
    fit <- readRDS(archivo)
  }
  fit
}

# Modelo RE: la misma especificación de M_E6. Si 04_ml_vs_reml.R ya lo estimó, se reutiliza.
archivo_re_04 <- file.path(dir_processed, "M_tmb_ml.rds")

if (!recalcular && file.exists(archivo_re_04)) {
  M_RE <- readRDS(archivo_re_04)
} else {
  M_RE <- estimar(formula(M_E6), file.path(dir_processed, "M_RE_tmb.rds"))
}

stopifnot(nobs(M_RE) == nrow(data_cre))

M_CRE <- estimar(f_cre, file.path(dir_processed, "M_CRE_tmb.rds"))

summary(M_CRE)



# 4. P R U E B A S   D E L   S U P U E S T O   D E   E F E C T O S   A L E A T O R I O S
#-----------------------------------------------------------------------------------------------------------------------

# 4.1 Razón de verosimilitud: LR = 2 (logLik CRE - logLik RE), con tantos grados de libertad como
# parámetros agregados

razon_verosimilitud <- function(restringido, completo, nombre) {
  ll_r <- logLik(restringido)
  ll_c <- logLik(completo)
  LR   <- 2 * (as.numeric(ll_c) - as.numeric(ll_r))
  gl   <- attr(ll_c, "df") - attr(ll_r, "df")
  tibble(prueba = nombre, estadistico = LR, gl = gl,
         p_valor = pchisq(LR, gl, lower.tail = FALSE))
}

# 4.2 Wald conjunta: W = b' V^-1 b, con b los coeficientes de las medias y V su covarianza

wald <- function(modelo, terminos, nombre) {
  b <- fixef(modelo)$cond[terminos]
  V <- as.matrix(vcov(modelo)$cond)[terminos, terminos, drop = FALSE]
  W <- as.numeric(t(b) %*% solve(V) %*% b)
  tibble(prueba = nombre, estadistico = W, gl = length(terminos),
         p_valor = pchisq(W, length(terminos), lower.tail = FALSE))
}

nombres_cre <- names(fixef(M_CRE)$cond)

# Términos agregados al modelo, agrupados para las pruebas parciales
t_medias       <- intersect(diccionario$media, nombres_cre)
t_pendiente    <- setdiff(nombres_cre, names(fixef(M_RE)$cond)) %>% setdiff(t_medias)   # autonomía x su media
t_cruzadas     <- diccionario$media[grepl("part_lab_m_c", diccionario$termino)]
t_individuales <- setdiff(t_medias, t_cruzadas)

pruebas <- bind_rows(
  razon_verosimilitud(M_RE, M_CRE,      "Razón de verosimilitud: RE frente a CRE"),
  wald(M_CRE, c(t_medias, t_pendiente), "Wald: todas las medias y la interacción con la pendiente aleatoria"),
  wald(M_CRE, t_individuales,           "Wald: medias de las variables individuales"),
  wald(M_CRE, t_cruzadas,               "Wald: medias de las interacciones entre niveles"),
  wald(M_CRE, t_pendiente,              "Wald: autonomía x su media municipal")
)

pruebas
write_csv(pruebas, file.path(dir_out, "03_cre_pruebas.csv"))



# 5. C O M P A R A C I Ó N   D E   C O E F I C I E N T E S
#-----------------------------------------------------------------------------------------------------------------------

extraer_coef <- function(fit, sufijo) {
  cs <- summary(fit)$coefficients$cond
  tibble(parametro = rownames(cs),
         beta = cs[, 1], ee = cs[, 2], p_valor = cs[, 4], OR = exp(cs[, 1])) %>%
    rename_with(~ paste0(.x, "_", sufijo), -parametro)
}

# Coeficientes comunes a los dos modelos (los de M_E6)
comparacion <- extraer_coef(M_RE, "RE") %>%
  left_join(extraer_coef(M_CRE, "CRE"), by = "parametro") %>%
  mutate(diferencia_beta = beta_CRE - beta_RE)

comparacion %>%
  select(parametro, beta_RE, p_valor_RE, beta_CRE, p_valor_CRE, diferencia_beta) %>%
  print(n = Inf)

write_csv(comparacion, file.path(dir_out, "03_cre_comparacion_coeficientes.csv"))

# Coeficientes de las medias municipales (efectos contextuales) en el CRE
coef_medias <- extraer_coef(M_CRE, "CRE") %>%
  filter(parametro %in% c(t_medias, t_pendiente)) %>%
  left_join(diccionario, by = c("parametro" = "media")) %>%
  mutate(termino = coalesce(termino, "Autonomía x su media municipal (pendiente aleatoria)")) %>%
  relocate(termino, .after = parametro)

coef_medias %>% print(n = Inf)

write_csv(coef_medias, file.path(dir_out, "03_cre_coeficientes_medias.csv"))



# 6. C R E   S I N   L A S   V A R I A B L E S   M U N I C I P A L E S   P O N D E R A D A S
#-----------------------------------------------------------------------------------------------------------------------

# La autonomía municipal y la proporción de mujeres con educación superior ya son medias municipales
# de variables individuales, pero ponderadas. En el CRE conviven con sus medias sin ponderar, y la
# alta correlación entre ambas versiones impide interpretar sus coeficientes por separado. En esta
# especificación (CRE-B) las versiones ponderadas se retiran y quedan solo las medias sin ponderar,
# que son las que corresponden a la lógica de Mundlak.

f_cre_b <- update(f_cre, . ~ . - lvl2_decision_c - lvl2_edusup_c)

M_CRE_B <- estimar(f_cre_b, file.path(dir_processed, "M_CRE_B_tmb.rds"))

# Contraste del supuesto de efectos aleatorios con esta especificación. El modelo restringido es el
# mismo RE sin las dos variables ponderadas, para que ambos modelos estén anidados.

M_RE_B <- estimar(update(formula(M_E6), . ~ . - lvl2_decision_c - lvl2_edusup_c),
                  file.path(dir_processed, "M_RE_B_tmb.rds"))

pruebas_b <- bind_rows(
  razon_verosimilitud(M_RE_B, M_CRE_B,    "Razón de verosimilitud: RE frente a CRE-B"),
  wald(M_CRE_B, c(t_medias, t_pendiente), "Wald: todas las medias y la interacción con la pendiente aleatoria"),
  wald(M_CRE_B, t_individuales,           "Wald: medias de las variables individuales"),
  wald(M_CRE_B, t_cruzadas,               "Wald: medias de las interacciones entre niveles"),
  wald(M_CRE_B, t_pendiente,              "Wald: autonomía x su media municipal")
)

pruebas_b
write_csv(pruebas_b, file.path(dir_out, "03_cre_b_pruebas.csv"))

# Comparación de coeficientes: RE, CRE y CRE-B
comparacion_b <- extraer_coef(M_RE, "RE") %>%
  full_join(extraer_coef(M_CRE, "CRE"),     by = "parametro") %>%
  full_join(extraer_coef(M_CRE_B, "CRE_B"), by = "parametro") %>%
  left_join(diccionario, by = c("parametro" = "media")) %>%
  mutate(termino = case_when(
    !is.na(termino)                   ~ paste0("Media municipal: ", termino),
    parametro %in% t_pendiente        ~ "Autonomía x su media municipal (pendiente aleatoria)",
    TRUE                              ~ parametro
  )) %>%
  relocate(termino, .after = parametro)

comparacion_b %>%
  select(termino, beta_RE, p_valor_RE, beta_CRE, p_valor_CRE, beta_CRE_B, p_valor_CRE_B) %>%
  mutate(across(where(is.numeric), ~ round(.x, 4))) %>%
  print(n = Inf, width = Inf)

write_csv(comparacion_b, file.path(dir_out, "03_cre_b_comparacion_coeficientes.csv"))

# Varianzas municipales de las tres especificaciones
extraer_varianzas <- function(fit, nombre) {
  vc <- VarCorr(fit)$cond$codmpio
  sd <- attr(vc, "stddev")
  tibble(modelo = nombre,
         sd_intercepto = sd[1],
         sd_pendiente_autonomia = sd[2],
         correlacion = attr(vc, "correlation")[1, 2],
         log_verosimilitud = as.numeric(logLik(fit)))
}

varianzas <- bind_rows(
  extraer_varianzas(M_RE,    "RE"),
  extraer_varianzas(M_CRE,   "CRE"),
  extraer_varianzas(M_CRE_B, "CRE_B")
)

varianzas
write_csv(varianzas, file.path(dir_out, "03_cre_varianzas.csv"))



# 7. C O N V E R G E N C I A
#-----------------------------------------------------------------------------------------------------------------------

# glmmTMB converge si el optimizador termina con código 0 y el Hessiano es definido positivo; lo
# segundo garantiza que los errores estándar estén bien definidos.

revisar_convergencia <- function(fit, nombre) {
  tibble(modelo                    = nombre,
         codigo_convergencia       = fit$fit$convergence,
         mensaje                   = fit$fit$message,
         hessiano_definido_positivo = fit$sdr$pdHess)
}

convergencia <- bind_rows(
  revisar_convergencia(M_RE,    "RE"),
  revisar_convergencia(M_CRE,   "CRE"),
  revisar_convergencia(M_RE_B,  "RE_B"),
  revisar_convergencia(M_CRE_B, "CRE_B")
)

convergencia
write_csv(convergencia, file.path(dir_out, "03_cre_convergencia.csv"))