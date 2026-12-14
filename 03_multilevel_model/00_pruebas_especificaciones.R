#################################################################
##  ROBUSTEZ: CURVA DE ESPECIFICACIONES DE LA AUTONOMÍA MUNICIPAL ##
#################################################################

# Sigue a Simonsohn, Simmons y Nelson (2020), "Specification curve analysis", Nature Human Behaviour,
# y a Steegen et al. (2016), "Increasing transparency through a multiverse analysis", Perspectives on
# Psychological Science.

# Objetivo: estimar el coeficiente de la autonomía municipal en todas las combinaciones de cuatro
# decisiones de especificación y presentar la distribución completa de resultados.

# Dimensiones (2 x 4 x 3 x 2 = 48 especificaciones):
#   1. Medida de la autonomía municipal:
#        - Ponderada: lvl2_decision_c, la variable del modelo principal.
#        - Sin ponderar: media municipal simple de la autonomía en la muestra de estimación.
#   2. Controles de composición (medias municipales sin ponderar de las variables individuales):
#        - Ninguno: modelo principal.
#        - Estructurales: etnia, zona, edad, quintil de riqueza y educación.
#        - Estructurales y mediadores: lo anterior más trabajo, estado civil y número de hijos, que
#          pueden ser consecuencia de las mismas normas de género que mide la autonomía municipal.
#        - Todos: las medias de todas las variables individuales, salvo la autonomía (CRE-B sin la
#          interacción de la autonomía con su media, que no fue significativa).
#      Cuando los controles incluyen las medias de educación, se retira lvl2_edusup_c, que es la
#      versión ponderada de la media de educación superior (mismo criterio que el CRE-B).
#   3. Muestra (error de medición de las variables contextuales):
#        - Todos los municipios; municipios con 20 o más mujeres; municipios con 30 o más mujeres.
#   4. Estructura aleatoria:
#        - Intercepto y pendiente aleatoria de la autonomía (modelo principal); solo intercepto.

# Todas las medias se centran en la media general de la muestra, para que el coeficiente de la
# autonomía municipal se interprete en la composición media de los municipios.

# Estimación: glmer con nAGQ = 0, igual que el modelo principal (la prueba 1 mostró que nAGQ = 0 y
# Laplace dan los mismos resultados). La especificación ponderada / ninguno / todos / intercepto y
# pendiente reproduce M_E6.

# TIEMPO DE CÓMPUTO: 48 estimaciones. Los resultados se guardan en CSV y se reutilizan; para
# reestimar, poner recalcular <- TRUE.

# Input:  00_data/processed/M_E6.rds y 00_data/processed/model_data_estimation.rds
# Output: output/03_multilevel_model/specification_curve/ (CSV y figura)


library(lme4)
library(tidyverse)
library(patchwork)
library(here)

# Rutas del proyecto
dir_processed <- here("00_data", "processed")
dir_out       <- here("output", "03_multilevel_model", "specification_curve")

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

X   <- getME(M_E6, "X")
grp <- model.frame(M_E6)$codmpio

stopifnot(identical(as.character(d$codmpio), as.character(grp)))



# 2. M E D I A S   M U N I C I P A L E S   ( C E N T R A D A S )
#-----------------------------------------------------------------------------------------------------------------------

# Columnas de nivel 1: las que varían dentro de al menos un municipio
varia_dentro <- apply(X, 2, function(x) any(tapply(x, grp, function(v) length(unique(v)) > 1)))
cols_n1      <- colnames(X)[varia_dentro]

limpiar <- function(x) paste0("cm_", gsub("[^A-Za-z0-9]+", "_", iconv(x, to = "ASCII//TRANSLIT")))

diccionario <- tibble(termino = cols_n1, media = limpiar(cols_n1))

# Medias municipales sin ponderar, centradas en la media general
medias <- as.data.frame(apply(X[, cols_n1, drop = FALSE], 2, function(x) ave(x, grp)))
names(medias) <- diccionario$media
medias <- medias %>% mutate(across(everything(), ~ .x - mean(.x)))

# Número de mujeres por municipio en la muestra de estimación
data_esp <- bind_cols(d, medias) %>%
  add_count(codmpio, name = "n_j")

# Media municipal sin ponderar de la autonomía (la medida alternativa)
cm_decision <- diccionario$media[diccionario$termino == "decisionEs autónoma"]



# 3. C O N J U N T O S   D E   C O N T R O L E S
#-----------------------------------------------------------------------------------------------------------------------

medias_de <- function(patron) diccionario$media[str_detect(diccionario$termino, patron)]

c_estructurales <- c(medias_de("^cat_eth"), medias_de("^urbanUrbano$"), medias_de("^age_c$"),
                     medias_de("^w_qt[2-5]$"), medias_de("^h_edu"))

c_mediadores    <- c(medias_de("^jobTrabaja$"), medias_de("^marital_status_cat"),
                     medias_de("^sons_daus_c$"))

c_todos         <- setdiff(diccionario$media, cm_decision)

conjuntos <- list(
  "Ninguno"                    = character(0),
  "Estructurales"              = c_estructurales,
  "Estructurales y mediadores" = c(c_estructurales, c_mediadores),
  "Todos"                      = c_todos
)

# Registro de qué medias entra en cada conjunto, para el anexo
conjuntos_csv <- imap_dfr(conjuntos, ~ tibble(controles = .y, media = .x)) %>%
  left_join(diccionario, by = "media")

conjuntos_csv %>% print(n = Inf)
write_csv(conjuntos_csv, file.path(dir_out, "05_conjuntos_controles.csv"))



# 4. E S P E C I F I C A C I O N E S
#-----------------------------------------------------------------------------------------------------------------------

niveles <- list(
  medida    = c("Ponderada", "Sin ponderar"),
  controles = names(conjuntos),
  muestra   = c("Todos los municipios", "20 o más mujeres", "30 o más mujeres"),
  aleatoria = c("Intercepto y pendiente", "Solo intercepto")
)

minimo_mujeres <- c("Todos los municipios" = 1, "20 o más mujeres" = 20, "30 o más mujeres" = 30)

efectos_aleatorios <- c("Intercepto y pendiente" = "(1 + decision | codmpio)",
                        "Solo intercepto"        = "(1 | codmpio)")

especificaciones <- expand_grid(
  medida    = niveles$medida,
  controles = niveles$controles,
  muestra   = niveles$muestra,
  aleatoria = niveles$aleatoria
)

# Parte fija del modelo principal (sin el término aleatorio)
f_fijo <- nobars(formula(M_E6))

construir_formula <- function(medida, controles, aleatoria) {
  quitar  <- character(0)
  agregar <- conjuntos[[controles]]
  if (medida == "Sin ponderar") {
    quitar  <- c(quitar, "lvl2_decision_c")
    agregar <- c(cm_decision, agregar)
  }
  if (any(agregar %in% medias_de("^h_edu"))) quitar <- c(quitar, "lvl2_edusup_c")
  texto <- paste(". ~ .",
                 if (length(quitar))  paste("-", quitar,  collapse = " ") else "",
                 if (length(agregar)) paste("+", agregar, collapse = " ") else "",
                 "+", efectos_aleatorios[[aleatoria]])
  update(f_fijo, as.formula(texto))
}

estimar_especificacion <- function(medida, controles, muestra, aleatoria) {
  f     <- construir_formula(medida, controles, aleatoria)
  datos <- data_esp %>% filter(n_j >= minimo_mujeres[[muestra]])
  focal <- if (medida == "Ponderada") "lvl2_decision_c" else cm_decision
  
  fit <- glmer(f, data = datos, family = binomial, nAGQ = 0,
               control = glmerControl(optimizer = "bobyqa", optCtrl = list(maxfun = 2e5)))
  
  cs   <- coef(summary(fit))
  msgs <- fit@optinfo$conv$lme4$messages
  
  tibble(medida, controles, muestra, aleatoria,
         beta        = cs[focal, 1],
         ee          = cs[focal, 2],
         p_valor     = cs[focal, 4],
         n_mujeres   = nobs(fit),
         n_mpios     = nlevels(fit@flist[["codmpio"]]),
         n_controles = length(conjuntos[[controles]]),
         singular    = isSingular(fit),
         convergencia = if (is.null(msgs)) "OK" else paste(msgs, collapse = "; "))
}

archivo_res <- file.path(dir_out, "05_curva_especificaciones.csv")

if (recalcular || !file.exists(archivo_res)) {
  
  resultados <- vector("list", nrow(especificaciones))
  
  for (k in seq_len(nrow(especificaciones))) {
    e <- especificaciones[k, ]
    message(sprintf("Especificación %d de %d: %s | %s | %s | %s", k, nrow(especificaciones),
                    e$medida, e$controles, e$muestra, e$aleatoria))
    # Si una especificación falla, se registra el error y el ciclo continúa
    resultados[[k]] <- tryCatch(
      estimar_especificacion(e$medida, e$controles, e$muestra, e$aleatoria),
      error = function(err) {
        message("  Error: ", conditionMessage(err))
        tibble(medida = e$medida, controles = e$controles, muestra = e$muestra,
               aleatoria = e$aleatoria, convergencia = paste("ERROR:", conditionMessage(err)))
      }
    )
  }
  
  resultados <- bind_rows(resultados)
  write_csv(resultados, archivo_res)
  
} else {
  
  resultados <- read_csv(archivo_res, show_col_types = FALSE)
  
}

# Verificación: la especificación del modelo principal debe reproducir M_E6
resultados %>%
  filter(medida == "Ponderada", controles == "Ninguno",
         muestra == "Todos los municipios", aleatoria == "Intercepto y pendiente") %>%
  select(beta, ee, p_valor)

fixef(M_E6)["lvl2_decision_c"]

# Especificaciones con advertencias de convergencia o ajuste singular
resultados %>% filter(convergencia != "OK" | singular) %>% print(width = Inf)



# 5. R E S U M E N
#-----------------------------------------------------------------------------------------------------------------------

resumen_general <- resultados %>%
  filter(!is.na(beta)) %>%
  summarise(n_especificaciones = n(),
            mediana_beta       = median(beta),
            min_beta           = min(beta),
            max_beta           = max(beta),
            pct_negativas      = 100 * mean(beta < 0),
            pct_sig_05         = 100 * mean(p_valor < 0.05),
            pct_sig_10         = 100 * mean(p_valor < 0.10))

resumen_general %>% print(width = Inf)

# Por opción de cada dimensión: cuánto mueve cada decisión el resultado
resumen_opciones <- resultados %>%
  filter(!is.na(beta)) %>%
  pivot_longer(c(medida, controles, muestra, aleatoria), names_to = "dimension", values_to = "opcion") %>%
  group_by(dimension, opcion) %>%
  summarise(n            = n(),
            media_beta   = mean(beta),
            mediana_beta = median(beta),
            pct_sig_05   = 100 * mean(p_valor < 0.05),
            pct_sig_10   = 100 * mean(p_valor < 0.10),
            .groups = "drop")

resumen_opciones %>% print(n = Inf, width = Inf)

write_csv(resumen_general, file.path(dir_out, "05_curva_resumen_general.csv"))
write_csv(resumen_opciones, file.path(dir_out, "05_curva_resumen_opciones.csv"))



# 6. F I G U R A
#-----------------------------------------------------------------------------------------------------------------------

curva <- resultados %>%
  filter(!is.na(beta)) %>%
  mutate(across(c(medida, controles, muestra, aleatoria), as.character),
         li = beta - 1.96 * ee,
         ls = beta + 1.96 * ee,
         significativo = p_valor < 0.05) %>%
  arrange(beta) %>%
  mutate(orden = row_number())

# Especificaciones de referencia: modelo principal y la más cercana al CRE-B
pos_principal <- curva %>%
  filter(medida == "Ponderada", controles == "Ninguno",
         muestra == "Todos los municipios", aleatoria == "Intercepto y pendiente") %>%
  pull(orden)

pos_cre <- curva %>%
  filter(medida == "Sin ponderar", controles == "Todos",
         muestra == "Todos los municipios", aleatoria == "Intercepto y pendiente") %>%
  pull(orden)

y_max <- max(curva$ls)

# Parte superior: coeficientes ordenados con intervalos de confianza del 95%
panel_curva <- ggplot(curva, aes(x = orden, y = beta)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey40") +
  geom_vline(xintercept = c(pos_principal, pos_cre), linetype = "dotted", colour = "grey60") +
  annotate("text", x = pos_principal, y = y_max, label = "Modelo principal",
           angle = 90, hjust = 1, vjust = -0.4, size = 2.6) +
  annotate("text", x = pos_cre, y = y_max, label = "CRE-B",
           angle = 90, hjust = 1, vjust = -0.4, size = 2.6) +
  geom_linerange(aes(ymin = li, ymax = ls), colour = "grey65") +
  geom_point(aes(shape = significativo), size = 1.6, fill = "white") +
  scale_shape_manual(values = c(`FALSE` = 21, `TRUE` = 16), guide = "none") +
  labs(x = NULL, y = "Coeficiente de la autonomía\nmunicipal (escala logit)") +
  theme_classic(base_size = 9) +
  theme(axis.text.x = element_blank(), axis.ticks.x = element_blank())

# Parte inferior: decisiones de cada especificación
etiquetas_dim <- c(medida = "Medida", controles = "Controles de\ncomposición",
                   muestra = "Muestra", aleatoria = "Efectos\naleatorios")

tablero <- curva %>%
  select(orden, medida, controles, muestra, aleatoria) %>%
  pivot_longer(-orden, names_to = "dimension", values_to = "opcion") %>%
  mutate(dimension = factor(dimension, levels = names(etiquetas_dim), labels = etiquetas_dim),
         opcion    = factor(opcion, levels = rev(unlist(niveles))))

panel_tablero <- ggplot(tablero, aes(x = orden, y = opcion)) +
  geom_vline(xintercept = c(pos_principal, pos_cre), linetype = "dotted", colour = "grey60") +
  geom_point(shape = 15, size = 1.2) +
  facet_grid(dimension ~ ., scales = "free_y", space = "free_y", switch = "y") +
  labs(x = "Especificaciones ordenadas según el coeficiente", y = NULL) +
  theme_classic(base_size = 9) +
  theme(axis.text.x = element_blank(), axis.ticks.x = element_blank(),
        strip.placement = "outside", strip.background = element_blank(),
        strip.text.y.left = element_text(angle = 0, hjust = 1, face = "bold"),
        panel.spacing = unit(0.3, "lines"))

fig_curva <- panel_curva / panel_tablero + plot_layout(heights = c(1.6, 1.4))

fig_curva

ggsave(file.path(dir_out, "05_figura_curva_especificaciones.png"), fig_curva,
       width = 18, height = 16, units = "cm", dpi = 300)