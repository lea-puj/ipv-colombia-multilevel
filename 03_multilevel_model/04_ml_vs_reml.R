##########################################################################
##  ROBUSTEZ: MÁXIMA VEROSIMILITUD (ML) FRENTE A ML RESTRINGIDA (REML)  ##
##########################################################################

# Objetivo: verificar que los resultados del modelo final no dependen del estimador. ML estima los
# componentes de varianza sin descontar los grados de libertad usados por los efectos fijos, y con
# pocas unidades de nivel 2 los subestima, lo que reduce los errores estándar de los coeficientes
# municipales. REML corrige ese sesgo (Maas y Hox, 2005; McNeish y Stapleton, 2016).

# REML solo está definido de forma exacta para modelos lineales mixtos; glmer() no lo ofrece para un
# logit. Se usa glmmTMB, que permite una aproximación de REML para modelos no gaussianos: integra los
# efectos fijos con la misma aproximación de Laplace que usa para los efectos aleatorios. En el
# paper debe describirse como REML aproximado.

# Se comparan cuatro estimaciones de la misma especificación de M_E6:
#   1. glmer, nAGQ = 0       : el modelo M_E6 del paper.
#   2. glmer, nAGQ = 1       : ML con aproximación de Laplace.
#   3. glmmTMB, REML = FALSE : ML con Laplace en glmmTMB. Debe reproducir la estimación 2; sirve para
#                              verificar que las diferencias con la 4 no se deben al cambio de paquete.
#   4. glmmTMB, REML = TRUE  : REML aproximado.

# Comparaciones que se reportan:
#   2 frente a 1 : si nAGQ = 0 es una aproximación aceptable de ML.
#   3 frente a 2 : verificación entre paquetes.
#   4 frente a 3 : la prueba ML frente a REML.

# TIEMPO DE CÓMPUTO: las estimaciones 2 a 4 pueden tardar varios minutos cada una. Se guardan en
# 00_data/processed y se reutilizan; para reestimarlas, poner recalcular <- TRUE. La estimación 2 es
# la misma que M_RE_laplace.rds del script 03_cre_mundlak.R: si ese archivo existe, se reutiliza.

# Input:  00_data/processed/M_E6.rds y 00_data/processed/model_data_estimation.rds
# Output: output/03_multilevel_model/ml_vs_reml/ (CSV)


library(lme4)
library(glmmTMB)
library(tidyverse)
library(here)

# Rutas del proyecto
dir_processed <- here("00_data", "processed")
dir_out       <- here("output", "03_multilevel_model", "ml_vs_reml")

if (!dir.exists(dir_out)) dir.create(dir_out, recursive = TRUE)

recalcular <- FALSE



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

f_modelo <- formula(M_E6)
f_modelo



# 2. E S T I M A C I O N E S
#-----------------------------------------------------------------------------------------------------------------------

# 2.1 glmer con Laplace (ML)

archivo_laplace <- file.path(dir_processed, "M_RE_laplace.rds")

# Con nAGQ = 1 el optimizador busca a la vez los efectos fijos y los parámetros de varianza (unos 34
# parámetros), y el límite por defecto de evaluaciones (10.000) no alcanza. Se amplía a 200.000.
# Para ahorrar tiempo, la estimación parte de los valores de M_E6 (que es justamente la primera etapa,
# nAGQ = 0, que glmer haría de todos modos) y se omite esa primera etapa.

if (recalcular || !file.exists(archivo_laplace)) {
  M_laplace <- glmer(f_modelo, data = d, family = binomial, nAGQ = 1,
                     start   = list(theta = getME(M_E6, "theta"), fixef = fixef(M_E6)),
                     control = glmerControl(optimizer = "bobyqa", nAGQ0initStep = FALSE,
                                            optCtrl = list(maxfun = 2e5)))
  saveRDS(M_laplace, archivo_laplace)
} else {
  M_laplace <- readRDS(archivo_laplace)
}

# 2.2 glmmTMB por ML

archivo_tmb_ml <- file.path(dir_processed, "M_tmb_ml.rds")

if (recalcular || !file.exists(archivo_tmb_ml)) {
  M_tmb_ml <- glmmTMB(f_modelo, data = d, family = binomial, REML = FALSE)
  saveRDS(M_tmb_ml, archivo_tmb_ml)
} else {
  M_tmb_ml <- readRDS(archivo_tmb_ml)
}

# 2.3 glmmTMB por REML aproximado

archivo_tmb_reml <- file.path(dir_processed, "M_tmb_reml.rds")

if (recalcular || !file.exists(archivo_tmb_reml)) {
  M_tmb_reml <- glmmTMB(f_modelo, data = d, family = binomial, REML = TRUE)
  saveRDS(M_tmb_reml, archivo_tmb_reml)
} else {
  M_tmb_reml <- readRDS(archivo_tmb_reml)
}



# 3. C O N V E R G E N C I A
#-----------------------------------------------------------------------------------------------------------------------

convergencia <- tibble(
  modelo  = c("glmer_nAGQ0", "glmer_laplace", "tmb_ml", "tmb_reml"),
  mensaje = c(
    paste(unlist(M_E6@optinfo$conv$lme4$messages),      collapse = " | "),
    paste(unlist(M_laplace@optinfo$conv$lme4$messages), collapse = " | "),
    paste0("convergencia = ", M_tmb_ml$fit$convergence,   "; Hessiano definido positivo = ", M_tmb_ml$sdr$pdHess),
    paste0("convergencia = ", M_tmb_reml$fit$convergence, "; Hessiano definido positivo = ", M_tmb_reml$sdr$pdHess)
  )
)

convergencia %>% print(width = Inf)
write_csv(convergencia, file.path(dir_out, "04_convergencia.csv"))

# En glmmTMB, convergencia = 0 y Hessiano definido positivo = TRUE indican una estimación correcta.



# 4. C O E F I C I E N T E S
#-----------------------------------------------------------------------------------------------------------------------

coef_lme4 <- function(fit, nombre) {
  cs <- coef(summary(fit))
  tibble(modelo = nombre, parametro = rownames(cs),
         beta = cs[, 1], ee = cs[, 2], p_valor = cs[, 4])
}

coef_tmb <- function(fit, nombre) {
  cs <- summary(fit)$coefficients$cond
  tibble(modelo = nombre, parametro = rownames(cs),
         beta = cs[, 1], ee = cs[, 2], p_valor = cs[, 4])
}

coeficientes <- bind_rows(
  coef_lme4(M_E6,       "glmer_nAGQ0"),
  coef_lme4(M_laplace,  "glmer_laplace"),
  coef_tmb(M_tmb_ml,    "tmb_ml"),
  coef_tmb(M_tmb_reml,  "tmb_reml")
)

# Formato ancho: una fila por parámetro, columnas por estimación
coeficientes_ancho <- coeficientes %>%
  pivot_wider(names_from = modelo, values_from = c(beta, ee, p_valor))

coeficientes_ancho %>%
  select(parametro, starts_with("beta_"), starts_with("p_valor_")) %>%
  mutate(across(where(is.numeric), ~ round(.x, 4))) %>%
  print(n = Inf, width = Inf)

write_csv(coeficientes_ancho, file.path(dir_out, "04_coeficientes.csv"))



# 5. C O M P O N E N T E S   D E   V A R I A N Z A
#-----------------------------------------------------------------------------------------------------------------------

varianzas_desde <- function(vc, nombre) {
  sd <- attr(vc, "stddev")
  tibble(modelo = nombre,
         sd_intercepto          = sd[1],
         sd_pendiente_autonomia = sd[2],
         correlacion            = attr(vc, "correlation")[1, 2])
}

varianzas <- bind_rows(
  varianzas_desde(VarCorr(M_E6)$codmpio,            "glmer_nAGQ0"),
  varianzas_desde(VarCorr(M_laplace)$codmpio,       "glmer_laplace"),
  varianzas_desde(VarCorr(M_tmb_ml)$cond$codmpio,   "tmb_ml"),
  varianzas_desde(VarCorr(M_tmb_reml)$cond$codmpio, "tmb_reml")
) %>%
  mutate(var_intercepto = sd_intercepto^2,
         icc_latente    = var_intercepto / (var_intercepto + pi^2 / 3))

varianzas %>% print(width = Inf)
write_csv(varianzas, file.path(dir_out, "04_varianzas.csv"))



# 6. R E S U M E N   D E   L A S   C O M P A R A C I O N E S
#-----------------------------------------------------------------------------------------------------------------------

# Para cada par de estimaciones: diferencia máxima en los coeficientes, cambio relativo máximo en los
# errores estándar y número de parámetros cuya significancia al 5% cambia.

comparar <- function(a, b, etiqueta) {
  x <- coeficientes %>% filter(modelo == a)
  y <- coeficientes %>% filter(modelo == b)
  z <- inner_join(x, y, by = "parametro", suffix = c("_a", "_b"))
  tibble(
    comparacion              = etiqueta,
    dif_max_abs_beta         = max(abs(z$beta_b - z$beta_a)),
    parametro_dif_max_beta   = z$parametro[which.max(abs(z$beta_b - z$beta_a))],
    cambio_max_ee_pct        = max(abs(z$ee_b / z$ee_a - 1)) * 100,
    parametro_cambio_max_ee  = z$parametro[which.max(abs(z$ee_b / z$ee_a - 1))],
    n_cambios_significancia  = sum((z$p_valor_a < 0.05) != (z$p_valor_b < 0.05)),
    parametros_cambian_sig   = paste(z$parametro[(z$p_valor_a < 0.05) != (z$p_valor_b < 0.05)], collapse = "; ")
  )
}

resumen <- bind_rows(
  comparar("glmer_nAGQ0",   "glmer_laplace", "Laplace frente a nAGQ = 0 (glmer)"),
  comparar("glmer_laplace", "tmb_ml",        "glmmTMB frente a glmer (ambos ML con Laplace)"),
  comparar("tmb_ml",        "tmb_reml",      "REML aproximado frente a ML (glmmTMB)")
)

resumen %>% print(width = Inf)
write_csv(resumen, file.path(dir_out, "04_resumen_comparaciones.csv"))