# =============================================================================
# Modelo poblacional estocástico de guanaco (Lama guanicoe) con remoción
# -----------------------------------------------------------------------------
# Lo usa app.R (source). La descripción completa del modelo está en el documento
# «Modelo de remoción de guanacos, versión 2: descripción».
#
# Estado: hembras y machos por edad, de 0 a max_age años (vectores de largo
# max_age + 1; la posición a + 1 corresponde a la edad a), contados una vez por
# año en el censo de otoño. Ciclo anual:
#   censo de otoño -> [remoción de otoño] -> muertes naturales del año
#   ([remoción de invierno] a mitad de ellas) -> [remoción de primavera]
#   -> envejecimiento y nacimientos -> [remoción de verano] -> censo siguiente.
# Cada remoción va precedida por un conteo y el cálculo del cupo; el año 1 se
# remueve exactamente el cupo ingresado.
#
# Secciones (en el orden de las pestañas de entrada de la app):
#   1. Parámetros por defecto
#   2. Sorteos y conversiones
#   3. Clima: variación entre años y catástrofes
#   4. Supervivencia de fondo y densodependencia
#   5. Pumas
#   6. Tasas medias, matriz de proyección y estructura de edades
#   7. Capacidad de carga y trampa del puma
#   8. Estructura social y conteo
#   9. Remoción
#  10. Simulación
#  11. Resúmenes
# =============================================================================


# ---- 1. Parámetros por defecto ----------------------------------------------
# Un parámetro incierto es list(mean, sd): sd es la incertidumbre sobre la media,
# que se sortea una vez por futuro (sd = 0 la fija).

default_params <- function() {
  list(
    # --- Población ---
    N0        = 10000,  # guanacos hoy (todas las edades); también es la abundancia
                        # de referencia de la caza por puma
    area_km2  = 600,    # superficie del área (km²)
    max_age   = 20,     # edad máxima
    K_density = 20,     # capacidad de carga (guanacos por km²): en K, el año promedio no crece
    dd_theta  = 2,      # forma del freno de la densodependencia
    init_classes   = NULL,  # proporción de chulengos, añales y adultos (NULL = estructura estable)
    init_sex_ratio = NULL,  # machos por hembra de 1 año o más (NULL = estructura estable)

    # --- Supervivencia: mortalidad de fondo (enfermedad, hambre, vejez) ---
    s_calf_bg       = list(mean = 0.85,  sd = 0.06),  # edad 0 -> 1
    s_yearling_bg   = list(mean = 0.94,  sd = 0.03),  # edad 1 -> 2
    s_adult_bg      = list(mean = 0.955, sd = 0.02),  # edad >= 2 (hembras, y machos si el siguiente es NA)
    s_adult_male_bg = list(mean = NA,    sd = 0.02),  # machos adultos; NA = igual que las hembras
    senesc_age      = 13,    # desde esta edad, la supervivencia de fondo se multiplica por senesc_factor
    senesc_factor   = 0.80,

    # --- Supervivencia: pumas (población de Leslie-Gower, respuesta funcional de tipo II) ---
    puma_on           = TRUE,
    pumas             = list(mean = 8,    sd = 2.4),   # pumas en el área hoy
    kills_per_puma    = list(mean = 52,   sd = 6),     # presas grandes por puma por año
    prop_guanaco      = list(mean = 0.70, sd = 0.10),  # fracción de guanacos entre esas presas
    prop_calf_kills   = list(mean = 0.40, sd = 0.10),  # fracción de chulengos entre los guanacos cazados
    puma_diet         = c(guanaco = 0.60, sheep = 0.25, wild = 0.15),  # dieta en biomasa
    puma_kill_at_half = 0.9,   # con la mitad de guanacos, cada puma caza esta fracción de lo actual
    puma_r            = 0.25,  # tasa máxima de cambio de la población de pumas por año
    puma_max_mult     = 2,     # tope territorial: hasta puma_max_mult veces los pumas actuales

    # --- Supervivencia: otras causas (probabilidad anual de morir si fuera la única causa) ---
    fence_juv   = list(mean = 0.0553, sd = 0.020),  # alambrados, edades 0 y 1
    fence_adult = list(mean = 0.0084, sd = 0.004),  # alambrados, edad >= 2
    road        = list(mean = 0.003,  sd = 0.003),  # rutas, todas las edades
    poach       = list(mean = 0.010,  sd = 0.010),  # caza furtiva, edad >= 1

    # --- Reproducción ---
    fec              = list(mean = 0.67, sd = 0.08),  # chulengos vivos en otoño por hembra reproductora
    age_first_calf   = 3,     # edad de las hembras al primer chulengo
    sex_ratio_birth  = 0.5,   # proporción de machos al nacer
    age_male_breed   = 4,     # edad desde la que un macho retiene territorio y hembras
    females_per_male = 10,    # máximo de hembras que sirve un macho
    harem_size       = 5,     # hembras adultas por grupo familiar

    # --- Clima ---
    env_cv    = c(fec = 0.335, calf = 0.179, yearling = 0.087, adult = 0.068),  # CV total entre años
    env_scale = 1,     # multiplica todas las CV (0 = todos los años iguales)
    env_rho   = 0.3,   # autocorrelación del índice del año
    cat_prob      = list(mean = 0.07, sd = 0.03),  # probabilidad anual de un año extremo
    cat_severity  = list(mean = 0.25, sd = 0.15),  # mortalidad adicional de añales y adultos en ese año
    cat_calf_mult = 1.5,                           # riesgo de los chulengos = este factor x el de los adultos

    # --- Remoción ---
    monitor_interval = 1,      # cada cuántos años se cuenta
    obs_cv           = 0.20,   # CV del conteo
    lower_quantile   = 0.20,   # percentil de la estimación prudente
    harvest_season   = "autumn",  # "autumn", "winter", "spring" o "summer"
    season_phi       = c(autumn = 0, winter = 0.5, spring = 1, summer = 1),  # fracción de las muertes
                                                                             # del año ya ocurridas
    harvest_unit     = "any",  # de qué grupos salen los animales: "any", "family" o "bachelor"
    sel = c(calf = 0, yearling = 0.10, adult_female = 0.20, adult_male = 0.70),  # composición del cupo
    cupo_n       = 400,        # guanacos a remover el año 1 (ver set_quota)
    quota_first  = 400,
    harvest_rate = 0.04,       # fracción de la población (cupo_n / N0) aplicada desde el año 2

    # --- Simulación ---
    years  = 100,
    n_sims = 200,
    seed   = NULL,
    require_viable = TRUE,  # solo futuros con tasas compatibles con una población que persiste en N0
    max_draws      = 200,   # sorteos máximos de tasas por futuro
    collapse_min   = 100,   # umbral mínimo de colapso (animales) cuando no hay trampa del puma
    qe_frac        = 0.5,   # resumen: caída por debajo de qe_frac x N0

    # --- Conteo de grupos (solo para la tabla «Lo que vería el conteo») ---
    survey_coverage = 0.20,  # fracción de los grupos que ve el relevamiento
    bach_group_size = 7.5,   # animales por grupo de machos
    solo_frac       = 0.20,  # fracción de los solteros que andan solos
    group_misclass  = 0      # probabilidad de anotar un grupo con el tipo equivocado
  )
}


# ---- 2. Sorteos y conversiones ----------------------------------------------

beta_draw <- function(n, mean, sd) {
  if (sd <= 0) return(rep(mean, n))
  mean <- min(max(mean, 1e-4), 1 - 1e-4)
  var  <- min(sd^2, mean * (1 - mean) * 0.99)
  k    <- mean * (1 - mean) / var - 1
  rbeta(n, mean * k, (1 - mean) * k)
}

gamma_draw <- function(n, mean, sd) {
  if (sd <= 0) return(rep(mean, n))
  mean <- max(mean, 1e-6)
  rgamma(n, shape = mean^2 / sd^2, rate = mean / sd^2)
}

# Probabilidad de morir en el año -> riesgo (hazard)
hz <- function(m) -log(1 - pmin(m, 0.999999))

# Tasas de un futuro, sorteadas de su incertidumbre
draw_sim_params <- function(p) {
  b <- function(x) beta_draw(1, x$mean, x$sd)
  g <- function(x) gamma_draw(1, x$mean, x$sd)
  sp <- list(
    fec          = b(p$fec),
    s_calf       = b(p$s_calf_bg),
    s_yearling   = b(p$s_yearling_bg),
    s_adult      = b(p$s_adult_bg),
    s_adult_m    = if (is.null(p$s_adult_male_bg) || is.na(p$s_adult_male_bg$mean)) NA else b(p$s_adult_male_bg),
    pumas        = g(p$pumas),
    kills        = g(p$kills_per_puma),
    prop_guan    = b(p$prop_guanaco),
    prop_calf    = b(p$prop_calf_kills),
    fence_juv    = b(p$fence_juv),
    fence_ad     = b(p$fence_adult),
    road         = b(p$road),
    poach        = b(p$poach),
    cat_prob     = b(p$cat_prob),
    cat_sev_mean = p$cat_severity$mean,
    cat_sev_sd   = p$cat_severity$sd)
  if (is.na(sp$s_adult_m)) sp$s_adult_m <- sp$s_adult
  sp
}

# Las mismas tasas, en su media
mean_sp <- function(p) {
  list(fec = p$fec$mean, s_calf = p$s_calf_bg$mean, s_yearling = p$s_yearling_bg$mean,
       s_adult = p$s_adult_bg$mean,
       s_adult_m = if (is.null(p$s_adult_male_bg) || is.na(p$s_adult_male_bg$mean)) p$s_adult_bg$mean else p$s_adult_male_bg$mean,
       pumas = p$pumas$mean, kills = p$kills_per_puma$mean, prop_guan = p$prop_guanaco$mean,
       prop_calf = p$prop_calf_kills$mean, fence_juv = p$fence_juv$mean, fence_ad = p$fence_adult$mean,
       road = p$road$mean, poach = p$poach$mean, cat_prob = p$cat_prob$mean,
       cat_sev_mean = p$cat_severity$mean, cat_sev_sd = p$cat_severity$sd)
}


# ---- 3. Clima: variación entre años y catástrofes ---------------------------
# Un índice del año común a todas las tasas (AR(1), normal estándar) mueve cada
# tasa conservando su media. Las CV medidas incluyen los años extremos, así que
# la CV de los años normales se reduce para no contarlos dos veces.

# Nodos y pesos de Gauss-Hermite (esperanzas de una normal estándar)
.gh <- local({
  n <- 40; i <- 1:(n - 1); J <- matrix(0, n, n)
  J[cbind(i, i + 1)] <- sqrt(i / 2); J[cbind(i + 1, i)] <- sqrt(i / 2)
  e <- eigen(J, symmetric = TRUE)
  list(z = e$values * sqrt(2), w = e$vectors[1, ]^2)
})

# Supervivencia del año: s_t = logit^-1(logit(m) + shift + sd * eps_t), con E[s_t] = m y CV(s_t) = cv
env_logit <- function(m, cv) {
  if (cv <= 0 || m <= 0 || m >= 1) return(list(sd = 0, shift = 0))
  z <- .gh$z; w <- .gh$w
  shift_for <- function(sd) uniroot(function(c) sum(w * plogis(qlogis(m) + c + sd * z)) - m,
                                    c(-100, 100), tol = 1e-12)$root
  cv_for <- function(sd) { c <- shift_for(sd); x <- plogis(qlogis(m) + c + sd * z)
                           sqrt(sum(w * (x - m)^2)) / m }
  cv_max <- 0.9 * sqrt((1 - m) / m)
  cv <- min(cv, cv_max)
  hi <- 1; while (cv_for(hi) < cv && hi < 16) hi <- hi * 2
  sd <- if (cv_for(hi) < cv) hi else uniroot(function(s) cv_for(s) - cv, c(0, hi), tol = 1e-10)$root
  list(sd = sd, shift = shift_for(sd))
}

# Fecundidad del año: f_t = f * exp(shift + sd * eps_t), lognormal con media f
env_log <- function(cv) {
  if (cv <= 0) return(list(sd = 0, shift = 0))
  sd <- sqrt(log(1 + cv^2)); list(sd = sd, shift = -sd^2 / 2)
}

# Momentos E[Y] y E[Y²] del factor de supervivencia de un año extremo:
# Y = (1 - s)^mult con probabilidad prob (s ~ Beta), Y = 1 en los demás años
cat_moments <- function(prob, sev_mean, sev_sd, mult = 1) {
  if (prob <= 0) return(c(m1 = 1, m2 = 1))
  if (sev_sd <= 0) { e1 <- (1 - sev_mean)^mult; e2 <- (1 - sev_mean)^(2 * mult) } else {
    mu <- min(max(sev_mean, 1e-4), 1 - 1e-4); v <- min(sev_sd^2, mu * (1 - mu) * 0.99)
    k <- mu * (1 - mu) / v - 1; a <- mu * k; b <- (1 - mu) * k
    e1 <- integrate(function(x) (1 - x)^mult * dbeta(x, a, b), 0, 1)$value
    e2 <- integrate(function(x) (1 - x)^(2 * mult) * dbeta(x, a, b), 0, 1)$value
  }
  c(m1 = 1 - prob + prob * e1, m2 = 1 - prob + prob * e2)
}

# CV de los años normales para que normales x extremos den la CV total medida:
# 1 + CV_total² = (1 + c_n²) E[Y²] / E[Y]²  (0 si los extremos solos ya la superan)
env_cv_normal <- function(cv_total, prob, sev_mean, sev_sd, mult = 1) {
  mo <- cat_moments(prob, sev_mean, sev_sd, mult)
  sqrt(max(0, (1 + cv_total^2) * mo[["m1"]]^2 / mo[["m2"]] - 1))
}

# Variación entre años de un futuro (tasas medias sp)
env_params <- function(p, sp) {
  cv <- p$env_cv * p$env_scale
  pr <- sp$cat_prob; sm <- sp$cat_sev_mean; ss <- sp$cat_sev_sd
  cv[["calf"]]     <- env_cv_normal(cv[["calf"]], pr, sm, ss, p$cat_calf_mult)
  cv[["yearling"]] <- env_cv_normal(cv[["yearling"]], pr, sm, ss, 1)
  cv[["adult"]]    <- env_cv_normal(cv[["adult"]], pr, sm, ss, 1)
  list(fec = env_log(cv[["fec"]]),
       calf = env_logit(sp$s_calf, cv[["calf"]]),
       yearling = env_logit(sp$s_yearling, cv[["yearling"]]),
       adult = env_logit(sp$s_adult, cv[["adult"]]),
       adult_m = env_logit(sp$s_adult_m, cv[["adult"]]))
}

# Riesgo esperado en un año extremo: E[-log(1 - S)], S ~ Beta
expected_cat_hazard <- function(mean, sd) {
  if (sd <= 0) return(hz(mean))
  mean <- min(max(mean, 1e-4), 1 - 1e-4)
  var <- min(sd^2, mean * (1 - mean) * 0.99); k <- mean * (1 - mean) / var - 1
  a <- mean * k; b <- (1 - mean) * k
  integrate(function(x) -log1p(-x) * dbeta(x, a, b), 0, 1)$value
}


# ---- 4. Supervivencia de fondo y densodependencia ----------------------------

# Supervivencia de fondo por edad (0..max_age), con senescencia
bg_survival_vec <- function(s_calf, s_yearling, s_adult, p) {
  ages <- 0:p$max_age
  s <- ifelse(ages == 0, s_calf, ifelse(ages == 1, s_yearling, s_adult))
  s[ages >= p$senesc_age] <- s[ages >= p$senesc_age] * p$senesc_factor
  s[ages == p$max_age] <- 0
  s
}

# Freno d(N) = 1 / (1 + (N/K½)^θ): multiplica la supervivencia de fondo de los
# chulengos y la fecundidad. Se evalúa con N del censo de otoño.
dd_factor <- function(N, p) {
  d <- 1 / (1 + (N / p$K_half)^p$dd_theta)
  c(calf = d, yearling = 1, adult = 1, fec = d)
}


# ---- 5. Pumas -------------------------------------------------------------------
# Pumas: P_{t+1} = P_t exp(r (1 - P_t / P*(N_t))), con P*(N) = P0 (a + (1 - a) N/N0)
# y a = parte de la dieta que no son guanacos. Cada puma caza k0 g(N)/g(N0)
# guanacos, con g(N) = N / (N_h + N). P0 y k0 se miden con N0 guanacos.

# N_h tal que g(N0/2)/g(N0) = puma_kill_at_half
puma_Nh <- function(p) {
  f <- max(p$puma_kill_at_half, 0.501)
  p$N0 * (1 - f) / (2 * f - 1)
}
puma_functional <- function(N, p) {
  Nh <- puma_Nh(p)
  g <- function(x) x / (Nh + x)
  if (N <= 0) 0 else g(N) / g(p$N0)
}
puma_alt_share <- function(p) { d <- p$puma_diet / sum(p$puma_diet); 1 - d[["guanaco"]] }
puma_target <- function(N, p, P0) {
  a <- puma_alt_share(p)
  min(p$puma_max_mult * P0, P0 * (a + (1 - a) * N / p$N0))
}
# Guanacos muertos por año con los pumas en su equilibrio P*(N)
puma_expected_kills <- function(N, p, n_p, k0) puma_target(N, p, n_p) * k0 * puma_functional(N, p)


# ---- 6. Tasas medias, matriz de proyección y estructura de edades ------------

# Matriz de proyección de hembras con el calendario de la simulación (censo de
# otoño). Una hembra de edad j - 1 sobrevive (s[j]), pasa a edad j y, si
# j >= age_first_calf, aporta fec chulengos (de los que 1 - sex_ratio son hembras).
proj_matrix <- function(s, fec, p) {
  A <- p$max_age + 1
  L <- matrix(0, A, A)
  for (i in 2:A) L[i, i - 1] <- s[i - 1]
  j <- p$age_first_calf:A
  L[1, j] <- s[j] * fec * (1 - p$sex_ratio_birth)
  L
}

# Estructura estable de ambos sexos: hembras = autovector dominante; machos con
# su propia supervivencia, descontada por la misma tasa de crecimiento.
both_structure <- function(r, p) {
  e <- eigen(proj_matrix(r$s, r$fec, p))
  lam <- Re(e$values[1]); x <- abs(Re(e$vectors[, 1])); x <- x / sum(x)
  A <- length(x); sm <- if (is.null(r$s_m)) r$s else r$s_m
  lm <- cumprod(c(1, sm[-A]))
  ratio <- p$sex_ratio_birth / (1 - p$sex_ratio_birth)
  m <- if (is.finite(lam) && lam > 1e-6) x[1] * ratio * lm / lam^(0:(A - 1)) else x * ratio
  if (any(!is.finite(m))) m <- x * ratio
  list(f = x, m = m)
}
calf_share <- function(st) (st$f[1] + st$m[1]) / (sum(st$f) + sum(st$m))

# Tasas medias a una abundancia N, con todas las causas de muerte en su valor
# esperado (pumas en P*(N); catástrofe esperada si catastrophes = TRUE), sin
# variación entre años ni remoción. sp: tasas de un futuro (NULL = medias de p).
# El riesgo del puma depende de la fracción de chulengos, que a su vez depende de
# las tasas: se resuelve como punto fijo de la estructura estable.
.mr_cache <- new.env()
mean_rates <- function(p, N, dd_on = TRUE, catastrophes = TRUE, sp = NULL, tol = 1e-10) {
  v <- function(pn, sn) if (!is.null(sp)) sp[[sn]] else p[[pn]]$mean
  s_am_bg <- if (!is.null(sp)) sp$s_adult_m else
    if (is.null(p$s_adult_male_bg) || is.na(p$s_adult_male_bg$mean)) p$s_adult_bg$mean else p$s_adult_male_bg$mean
  dd <- if (dd_on) dd_factor(N, p) else c(calf = 1, yearling = 1, adult = 1, fec = 1)
  h_calf0  <- hz(v("fence_juv", "fence_juv")) + hz(v("road", "road"))
  h_year0  <- hz(v("fence_juv", "fence_juv")) + hz(v("road", "road")) + hz(v("poach", "poach"))
  h_adult0 <- hz(v("fence_adult", "fence_ad")) + hz(v("road", "road")) + hz(v("poach", "poach"))
  if (catastrophes) {
    hc <- v("cat_prob", "cat_prob") * expected_cat_hazard(p$cat_severity$mean, p$cat_severity$sd)
    h_calf0 <- h_calf0 + hc * p$cat_calf_mult; h_year0 <- h_year0 + hc; h_adult0 <- h_adult0 + hc
  }
  fec <- min(1, v("fec", "fec") * dd[["fec"]])
  rates <- function(cf) {
    h_c <- h_calf0; h_y <- h_year0; h_a <- h_adult0
    if (isTRUE(p$puma_on)) {
      k <- puma_expected_kills(N, p, v("pumas", "pumas"), v("kills_per_puma", "kills") * v("prop_guanaco", "prop_guan"))
      pc <- v("prop_calf_kills", "prop_calf")
      h_c <- h_c + k * pc / (N * cf)
      h_pa <- k * (1 - pc) / (N * (1 - cf))
      h_y <- h_y + h_pa; h_a <- h_a + h_pa
    }
    s_calf  <- v("s_calf_bg", "s_calf") * dd[["calf"]] * exp(-h_c)
    s_year  <- v("s_yearling_bg", "s_yearling") * dd[["yearling"]] * exp(-h_y)
    s_adult <- v("s_adult_bg", "s_adult") * dd[["adult"]] * exp(-h_a)
    s_adult_m <- s_am_bg * dd[["adult"]] * exp(-h_a)
    list(s_calf = s_calf, s_year = s_year, s_adult = s_adult, s_adult_m = s_adult_m,
         s = bg_survival_vec(s_calf, s_year, s_adult, p),
         s_m = bg_survival_vec(s_calf, s_year, s_adult_m, p), fec = fec, calf_frac = cf)
  }
  if (!isTRUE(p$puma_on)) {
    r <- rates(0.5)
    r$calf_frac <- calf_share(both_structure(r, p))
    return(r)
  }
  g <- function(cf) {
    r <- rates(cf)
    calf_share(both_structure(r, p)) - cf
  }
  lo <- 1e-4; hi <- 0.9
  cf0 <- .mr_cache$cf   # arranca cerca de la última solución
  if (!is.null(cf0) && cf0 > lo && cf0 < hi) {
    w <- 0.02; a <- max(lo, cf0 - w); b <- min(hi, cf0 + w)
    if (g(a) * g(b) < 0) { lo <- a; hi <- b }
  }
  cf <- if (g(lo) * g(hi) < 0) uniroot(g, c(lo, hi), tol = tol)$root else {
    x <- 0.17; for (it in 1:200) { x2 <- x + g(x); if (abs(x2 - x) < 1e-10) break; x <- min(max(x2, 1e-6), 1 - 1e-6) }; x
  }
  .mr_cache$cf <- cf
  rates(cf)
}

# Factor de crecimiento determinista (autovalor dominante) a abundancia N
lambda_at <- function(p, N, ...) {
  r <- mean_rates(p, N, ...)
  Re(eigen(proj_matrix(r$s, r$fec, p), only.values = TRUE)$values[1])
}

# Estructura estable en N0 (todas las causas de muerte, catástrofe esperada)
stable_structure <- function(p, sp = NULL) {
  r <- mean_rates(p, p$N0, dd_on = TRUE, catastrophes = TRUE, sp = sp)
  st <- both_structure(r, p)
  fem <- st$f; mal <- st$m
  tot <- sum(fem) + sum(mal)
  list(f = p$N0 * fem / tot, m = p$N0 * mal / tot)
}

# Estructura inicial: la estable, ajustada a las proporciones de clases
# (init_classes) y a los machos por hembra de 1 año o más (init_sex_ratio) si se
# conocen. Dentro de cada clase se conserva el reparto por edades; el ajuste de
# sexos se hace en los adultos.
initial_structure <- function(p, sp = NULL) {
  st <- stable_structure(p, sp); f <- st$f; m <- st$m; A <- length(f); ad <- 3:A
  ic <- p$init_classes
  if (!is.null(ic)) {
    ic <- ic / sum(ic)
    tgt <- p$N0 * ic[c("calf", "yearling", "adult")]
    cur <- c(f[1] + m[1], f[2] + m[2], sum(f[ad], m[ad]))
    k <- ifelse(cur > 0, tgt / cur, 0)
    f[1] <- f[1] * k[1]; m[1] <- m[1] * k[1]; f[2] <- f[2] * k[2]; m[2] <- m[2] * k[2]
    f[ad] <- f[ad] * k[3]; m[ad] <- m[ad] * k[3]
  }
  r <- p$init_sex_ratio
  if (!is.null(r) && is.finite(r) && r >= 0) {
    Aad <- sum(f[ad], m[ad])
    Mad <- min(Aad, max(0, (r * (f[2] + Aad) - m[2]) / (1 + r)))
    if (sum(m[ad]) > 0) m[ad] <- m[ad] * Mad / sum(m[ad]) else m[ad] <- 0
    Fad <- Aad - Mad
    if (sum(f[ad]) > 0) f[ad] <- f[ad] * Fad / sum(f[ad])
  }
  list(f = f, m = m)
}

# Sexos a partir de los grupos: machos de 1 año o más = grupos familiares (un
# macho cada uno) + animales en grupos de machos + solos; hembras = no-chulengos
# - machos. Control: hembras según el tamaño de los grupos familiares.
sex_from_groups <- function(N, calves, fam_groups, fam_size, male_group_animals, solitary) {
  males <- fam_groups + male_group_animals + solitary
  nc <- N - calves
  fem_total <- nc - males
  fem_size <- fam_groups * (fam_size - 1) - calves
  list(males = males, females = fem_total, females_by_size = fem_size,
       ratio = if (fem_total > 0) males / fem_total else NA_real_,
       in_family = fam_groups * fam_size)
}


# ---- 7. Capacidad de carga y trampa del puma ---------------------------------

# Clave de las memorias: todos los parámetros que afectan la dinámica sin remoción
.dyn_key <- function(p, sp) {
  skip <- c("harvest_season", "season_phi", "harvest_unit", "sel", "cupo_n", "quota_first", "harvest_rate",
            "monitor_interval", "obs_cv", "lower_quantile", "years", "n_sims", "seed", "require_viable",
            "max_draws", "collapse_min", "qe_frac", "survey_coverage", "bach_group_size", "solo_frac",
            "group_misclass", "init_classes", "init_sex_ratio", "K_half")
  u <- unlist(list(p[setdiff(sort(names(p)), skip)], if (is.null(sp)) mean_sp(p) else sp))
  paste(names(u), u, sep = "=", collapse = "|")
}

# K½ tal que λ(K) = 1 con las tasas sp, K = K_density x área. K½ actúa solo a
# través de d(K): se resuelve d* y K½ = K / (1/d* - 1)^(1/θ). Si λ(K) <= 1 aun
# sin freno, esas tasas no sostienen la población: K½ = Inf.
.kh_cache <- new.env()
K_half_for <- function(p, sp = NULL) {
  key <- .dyn_key(p, sp)
  if (!is.null(.kh_cache[[key]])) return(.kh_cache[[key]])
  K <- p$K_density * p$area_km2
  lam <- function(kh) {
    r <- mean_rates(modifyList(p, list(K_half = kh)), K, dd_on = TRUE, catastrophes = TRUE, sp = sp)
    Re(eigen(proj_matrix(r$s, r$fec, p), only.values = TRUE)$values[1])
  }
  th <- p$dd_theta
  out <- if (lam(1e12) <= 1) Inf else {
    g <- function(d) lam(K / (1 / d - 1)^(1 / th)) - 1
    if (g(1e-6) >= 0) K * 1e-3 else { ds <- uniroot(g, c(1e-6, 1 - 1e-9), tol = 1e-10)$root; K / (1 / ds - 1)^(1 / th) }
  }
  .kh_cache[[key]] <- out
  out
}

# Umbral de la trampa del puma: menor N por encima del cual la población crece
# (λ(N) = 1 por debajo del máximo de λ), con las tasas sp, pumas en P*(N),
# catástrofe esperada y sin remoción. 0 = no hay trampa; NA = no crece a ningún tamaño.
.pit_cache <- new.env()
pit_N <- function(p, sp = NULL) {
  key <- paste(.dyn_key(p, sp), p$K_half)
  if (!is.null(.pit_cache[[key]])) return(.pit_cache[[key]])
  K <- p$K_density * p$area_km2
  f <- function(N) lambda_at(p, N, dd_on = TRUE, catastrophes = TRUE, sp = sp, tol = 1e-6) - 1
  grid <- exp(seq(log(5), log(2 * K), length.out = 16))
  v <- vapply(grid, f, numeric(1))
  i <- which.max(v)
  out <- if (v[i] <= 0) NA_real_ else if (v[1] >= 0) 0 else {
    j <- max(which(v[seq_len(i)] < 0))
    uniroot(f, c(grid[j], grid[j + 1]), f.lower = v[j], f.upper = v[j + 1], tol = 2)$root
  }
  .pit_cache[[key]] <- out
  out
}

# Abundancia de equilibrio determinista con las tasas medias (la mayor raíz de
# λ(N) = 1). NA si la población no crece a ningún tamaño.
equilibrium_N <- function(p) {
  f <- function(N) lambda_at(p, N) - 1
  hi <- 50 * p$K_half
  if (f(hi) > 0) return(NA)
  grid <- exp(seq(log(10), log(hi), length.out = 40))
  v <- vapply(grid, f, numeric(1))
  i <- which.max(v)
  lo_i <- max(1, i - 1); hi_i <- min(length(grid), i + 1)
  pk <- optimize(function(lN) f(exp(lN)), log(grid[c(lo_i, hi_i)]), maximum = TRUE, tol = 1e-4)
  N_pk <- exp(pk$maximum); f_pk <- max(pk$objective, v[i])
  if (f_pk <= 0) return(NA)
  if (v[i] > pk$objective) N_pk <- grid[i]
  uniroot(f, c(N_pk, hi), tol = 1e-6)$root
}

# Futuros que colapsan: N cae, en algún año, por debajo del umbral de su futuro
collapse_flags <- function(r) apply(r$N < r$collapse_thr, 1, any)


# ---- 8. Estructura social y conteo -------------------------------------------

# Machos territoriales por edad: G = min(machos >= age_male_breed,
# ceiling(hembras adultas / harem_size)) grupos familiares, repartidos entre las
# edades reproductivas en proporción a su abundancia (restos mayores).
territorial_males <- function(Nf, Nm, p) {
  A <- length(Nm); br <- (p$age_male_breed + 1):A
  M_br <- sum(Nm[br]); F_ad <- sum(Nf[3:A])
  G <- min(M_br, ceiling(F_ad / p$harem_size))
  out <- rep(0, A)
  if (G <= 0 || M_br <= 0) return(out)
  x <- Nm[br] * G / M_br; fl <- floor(x); rem <- G - sum(fl)
  if (rem > 0) { o <- order(x - fl, decreasing = TRUE)[seq_len(rem)]; fl[o] <- fl[o] + 1 }
  out[br] <- fl
  out
}

# Animales disponibles según la unidad social:
#   "family":   chulengos, hembras y machos territoriales;
#   "bachelor": machos de 1 año o más sin territorio.
social_avail <- function(Nf, Nm, terr, unit) {
  A <- length(Nf)
  if (unit == "any") return(list(f = Nf, m = Nm))
  if (unit == "family") { am <- terr; am[1] <- Nm[1]; return(list(f = Nf, m = am)) }
  if (unit == "bachelor") { am <- Nm - terr; am[1] <- 0; return(list(f = rep(0, A), m = am)) }
  stop("harvest_unit desconocido: ", unit)
}

# Relevamiento de grupos: grupos familiares (con su tamaño), grupos de machos,
# machos solos y chulengos; el sexo de los adultos se deduce del tipo de grupo.
# Cada grupo se ve con probabilidad survey_coverage y se expande por 1/cobertura.
# Solo alimenta la tabla «Lo que vería el conteo»; el cupo usa el conteo lognormal.
survey_names <- c("N_hat", "calves_hat", "fam_groups_hat", "fam_size", "bach_groups_hat", "solo_hat",
                  "sexratio_hat", "sexratio_true", "calves_per_female_hat", "calves_per_female_true")
survey_groups <- function(Nf, Nm, p, terr = territorial_males(Nf, Nm, p)) {
  cvg <- p$survey_coverage; mis <- p$group_misclass
  G <- sum(terr); B <- sum(Nm[-1]) - G
  calves <- Nf[1] + Nm[1]
  fam_nc <- sum(Nf[-1]) + G                       # no-chulengos en grupos familiares
  solo <- rbinom(1, B, p$solo_frac)
  rest <- B - solo
  nbg <- if (rest > 0) max(1, round(rest / p$bach_group_size)) else 0
  g_s <- rbinom(1, G, cvg); fg <- if (G > 0) g_s / G else 0
  c_s <- rbinom(1, calves, fg); nc_s <- if (g_s > 0) g_s + rbinom(1, fam_nc - G, fg) else 0
  b_s <- rbinom(1, nbg, cvg); bm_s <- rbinom(1, rest, if (nbg > 0) b_s / nbg else 0)
  s_s <- rbinom(1, solo, cvg)
  fm <- rbinom(1, g_s, mis); bf <- rbinom(1, b_s, mis)   # grupos anotados con el tipo equivocado
  ffm <- if (g_s > 0) fm / g_s else 0; bbf <- if (b_s > 0) bf / b_s else 0
  nc_fam_obs  <- nc_s * (1 - ffm) + bm_s * bbf
  nc_bach_obs <- nc_s * ffm + bm_s * (1 - bbf)
  G_obs <- g_s - fm + bf
  males_obs <- G_obs + nc_bach_obs + s_s
  females_obs <- max(0, nc_fam_obs - G_obs)
  ex <- 1 / cvg
  c(N_hat = (c_s + nc_s + bm_s + s_s) * ex,
    calves_hat = c_s * ex, fam_groups_hat = G_obs * ex,
    fam_size = if (G_obs > 0) (c_s + nc_fam_obs) / G_obs else NA_real_,
    bach_groups_hat = (b_s - bf + fm) * ex, solo_hat = s_s * ex,
    sexratio_hat = if (females_obs > 0) males_obs / females_obs else NA_real_,
    sexratio_true = sum(Nm[-1]) / max(1, sum(Nf[-1])),
    calves_per_female_hat = if (females_obs > 0) c_s / females_obs else NA_real_,
    calves_per_female_true = calves / max(1, sum(Nf[-1])))
}


# ---- 9. Remoción ----------------------------------------------------------------

# Regla del cupo: año 1 = n exactos; desde el año 2, la fracción n / N0 aplicada
# a la estimación prudente del conteo del año.
set_quota <- function(p, n) {
  p$cupo_n <- n; p$quota_first <- n
  p$harvest_rate <- if (n > 0) n / p$N0 else 0
  p
}

# Reparte n extracciones entre celdas, sin reposición (hipergeométrica multivariada)
take_from <- function(avail, n) {
  tot <- sum(avail)
  if (n <= 0 || tot <= 0) return(rep(0, length(avail)))
  n <- min(n, tot)
  out <- rep(0, length(avail)); rem_n <- n; rem_tot <- tot
  for (i in seq_along(avail)) {
    if (rem_n <= 0) break
    if (i == length(avail)) { out[i] <- rem_n; break }
    out[i] <- rhyper(1, avail[i], rem_tot - avail[i], rem_n)
    rem_n <- rem_n - out[i]; rem_tot <- rem_tot - avail[i]
  }
  out
}

# Remueve Q animales: el cupo se reparte entre clases según sel (sorteo
# multinomial) y, dentro de cada clase, al azar entre los disponibles (af, am).
# Lo que una clase no alcanza a cubrir queda sin remover. Devuelve las
# abundancias que quedan, lo asignado y removido por clase, y los machos
# removidos por edad (tm).
apply_removal <- function(Nf, Nm, Q, sel, af = Nf, am = Nm) {
  cls <- c("calf", "yearling", "adult_female", "adult_male")
  A <- length(Nf); ad <- 3:A
  if (Q <= 0) return(list(f = Nf, m = Nm, taken = 0, tm = rep(0, A),
                          alloc = setNames(rep(0, 4), cls), taken_cls = setNames(rep(0, 4), cls)))
  sel <- sel[cls]
  if (!any(sel > 0)) stop("Ninguna clase puede removerse (todas las proporciones son 0).")
  sel <- sel / sum(sel)
  n_cls <- as.vector(rmultinom(1, Q, sel)); names(n_cls) <- cls
  tk <- setNames(rep(0, 4), cls); tm <- rep(0, A)
  for (cl in c("calf", "yearling")) {        # chulengos y añales: ambos sexos
    a <- if (cl == "calf") 1 else 2
    t <- take_from(c(af[a], am[a]), n_cls[cl])
    Nf[a] <- Nf[a] - t[1]; Nm[a] <- Nm[a] - t[2]; tk[cl] <- sum(t); tm[a] <- t[2]
  }
  t <- take_from(af[ad], n_cls["adult_female"]); Nf[ad] <- Nf[ad] - t; tk["adult_female"] <- sum(t)
  t <- take_from(am[ad], n_cls["adult_male"]);   Nm[ad] <- Nm[ad] - t; tk["adult_male"] <- sum(t)
  tm[ad] <- t
  list(f = Nf, m = Nm, taken = sum(tk), tm = tm, alloc = n_cls, taken_cls = tk)
}


# ---- 10. Simulación ---------------------------------------------------------------
# Números aleatorios: un flujo L'Ecuyer por futuro y proceso, y cada año un
# subflujo propio. Así, con la misma semilla, los escenarios con y sin remoción
# comparten tasas, clima, pumas, catástrofes y errores de conteo.
.rng_procs  <- c("param", "env", "obs", "harvest", "puma", "cat", "surv", "birth")
.rng_extra  <- c("social", "count")   # se generan después de los anteriores
.rng_yearly <- c(setdiff(.rng_procs, "param"), .rng_extra)
rng_streams <- function(seed, S) {
  set.seed(seed, kind = "L'Ecuyer-CMRG")
  x <- get(".Random.seed", envir = globalenv())
  out <- vector("list", S)
  for (s in seq_len(S)) {
    r <- list()
    for (k in .rng_procs) { x <- parallel::nextRNGStream(x); r[[k]] <- x }
    out[[s]] <- r
  }
  for (s in seq_len(S)) for (k in .rng_extra) { x <- parallel::nextRNGStream(x); out[[s]][[k]] <- x }
  out
}

simulate_guanaco <- function(p = default_params()) {
  # el generador aleatorio de quien llama queda como estaba
  old_kind <- RNGkind()
  had_seed <- exists(".Random.seed", envir = globalenv())
  if (had_seed) old_seed <- get(".Random.seed", envir = globalenv())
  on.exit({
    RNGkind(old_kind[1], old_kind[2], old_kind[3])
    if (had_seed) assign(".Random.seed", old_seed, envir = globalenv())
  }, add = TRUE)
  seed <- if (!is.null(p$seed)) p$seed else sample.int(.Machine$integer.max, 1)
  Y <- p$years; S <- p$n_sims; A <- p$max_age + 1; ad <- 3:A
  streams <- rng_streams(seed, S)
  cls <- c("calf", "yearling", "adult_female", "adult_male")
  out <- list(
    N = matrix(NA_real_, S, Y + 1), N_est = matrix(NA_real_, S, Y + 1),
    adult_f = matrix(NA_real_, S, Y + 1), adult_m = matrix(NA_real_, S, Y + 1),
    fam_groups = matrix(NA_real_, S, Y + 1), bach_m = matrix(NA_real_, S, Y + 1),
    quota = matrix(0, S, Y), harvest = matrix(0, S, Y),
    quota_cls = array(0, c(S, Y, 4), dimnames = list(NULL, NULL, cls)),   # cupo asignado por clase
    taken_cls = array(0, c(S, Y, 4), dimnames = list(NULL, NULL, cls)),   # removido por clase
    terr_taken = matrix(0, S, Y), disrupted = matrix(0, S, Y), orphans = matrix(0, S, Y),
    puma_kills = matrix(0, S, Y), pumas = matrix(NA_real_, S, Y), catastrophe = matrix(FALSE, S, Y),
    survey = array(NA_real_, c(S, Y, length(survey_names)), dimnames = list(NULL, NULL, survey_names)),
    K_half = rep(NA_real_, S), self_sustaining = rep(NA, S), N_pit = rep(NA_real_, S),
    collapse_thr = rep(NA_real_, S), draws = rep(NA_integer_, S), viable = rep(NA, S))
  social_census <- function(Nf, Nm) { tr <- territorial_males(Nf, Nm, p); c(sum(tr), sum(Nm[-1]) - sum(tr)) }

  ss <- p$harvest_season
  if (!ss %in% names(p$season_phi)) stop("harvest_season desconocido: ", ss)
  phi <- p$season_phi[[ss]]
  after_births <- ss == "summer"
  unit <- if (ss %in% c("autumn", "winter")) "any" else p$harvest_unit   # en otoño-invierno los grupos están mezclados
  first_exact <- !is.null(p$quota_first) && p$harvest_rate > 0
  cv_log <- sqrt(log(1 + p$obs_cv^2))

  for (s in seq_len(S)) {
    cur <- streams[[s]]; sub <- streams[[s]]
    # rs(k, expr): evalúa expr con el flujo del proceso k y guarda dónde quedó
    rs <- function(k, expr) {
      assign(".Random.seed", cur[[k]], envir = globalenv())
      v <- expr
      cur[[k]] <<- get(".Random.seed", envir = globalenv())
      v
    }

    # Tasas del futuro: se vuelven a sortear hasta que la población pueda persistir en N0
    nd <- 0
    repeat {
      sp <- rs("param", draw_sim_params(p)); nd <- nd + 1
      p$K_half <- K_half_for(p, sp)
      npit <- if (isTRUE(p$puma_on)) pit_N(p, sp) else 0
      thr <- if (is.na(npit)) Inf else max(p$collapse_min, npit)
      viable <- is.finite(p$K_half) && thr < p$N0
      if (!isTRUE(p$require_viable) || viable || nd >= p$max_draws) break
    }
    out$draws[s] <- nd; out$viable[s] <- viable
    out$K_half[s] <- p$K_half; out$self_sustaining[s] <- is.finite(p$K_half)
    if (isTRUE(p$puma_on)) out$N_pit[s] <- npit
    out$collapse_thr[s] <- thr

    st <- initial_structure(p, sp)
    Nf <- round(st$f); Nm <- round(st$m)
    envp <- env_params(p, sp)
    N_est_last <- NA
    P_exp <- sp$pumas   # pumas esperados; en N0 están en equilibrio
    out$N[s, 1] <- sum(Nf, Nm); out$adult_f[s, 1] <- sum(Nf[ad]); out$adult_m[s, 1] <- sum(Nm[ad])
    sc <- social_census(Nf, Nm); out$fam_groups[s, 1] <- sc[1]; out$bach_m[s, 1] <- sc[2]

    for (y in seq_len(Y)) {
      for (k in .rng_yearly) { sub[[k]] <- parallel::nextRNGSubStream(sub[[k]]); cur[[k]] <- sub[[k]] }
      # índice del año, AR(1) estacionario
      eps <- if (y == 1) rs("env", rnorm(1)) else
        p$env_rho * eps + sqrt(1 - p$env_rho^2) * rs("env", rnorm(1))
      N_t <- sum(Nf, Nm)
      if (N_t == 0) { out$N[s, y + 1] <- 0; out$adult_f[s, y + 1] <- 0; out$adult_m[s, y + 1] <- 0
                      out$fam_groups[s, y + 1] <- 0; out$bach_m[s, y + 1] <- 0; next }

      # --- Conteo y cupo, justo antes de remover ---
      count_and_quota <- function(Nf, Nm) {
        N_h <- sum(Nf, Nm)
        if (y == 1 && first_exact) {   # año 1: la estimación es N0 y se remueve el cupo ingresado
          if (N_h > 0) out$survey[s, y, ] <<- rs("count", survey_groups(Nf, Nm, p))
          N_est_last <<- p$N0; out$N_est[s, y] <<- p$N0
          out$quota[s, y] <<- p$quota_first
          return(p$quota_first)
        }
        if (N_h > 0 && (y - 1) %% p$monitor_interval == 0) {
          out$survey[s, y, ] <<- rs("count", survey_groups(Nf, Nm, p))
          N_est_last <<- N_h * exp(rs("obs", rnorm(1, -cv_log^2 / 2, cv_log)))
        }
        out$N_est[s, y] <<- N_est_last   # sin conteo este año: la última estimación
        if (is.na(N_est_last)) return(0)
        N_prudent <- N_est_last * exp(qnorm(p$lower_quantile) * cv_log)
        Qn <- floor(p$harvest_rate * N_prudent)
        out$quota[s, y] <<- Qn
        Qn
      }

      # --- Remoción desde la unidad social elegida ---
      # Machos territoriales removidos: en "family", todos los machos adultos
      # removidos; en "bachelor", ninguno; en "any", sorteo por edad.
      terr_hit <- function(tm, Nm, terr) {
        if (unit == "family") return(pmin(tm, terr))
        if (unit == "bachelor") return(rep(0, length(tm)))
        idx <- which(tm > 0 & terr > 0)
        out_t <- rep(0, length(tm))
        if (length(idx)) out_t[idx] <- rs("social", vapply(idx, function(a)
          rhyper(1, terr[a], Nm[a] - terr[a], tm[a]), numeric(1)))
        out_t
      }
      remove <- function(Nf, Nm) {
        Q <- count_and_quota(Nf, Nm)
        terr <- territorial_males(Nf, Nm, p); G <- sum(terr)
        av <- social_avail(Nf, Nm, terr, unit)
        h <- rs("harvest", apply_removal(Nf, Nm, Q, p$sel, av$f, av$m))
        tt <- sum(terr_hit(h$tm, Nm, terr))
        out$harvest[s, y] <<- h$taken
        out$quota_cls[s, y, ] <<- h$alloc; out$taken_cls[s, y, ] <<- h$taken_cls
        out$terr_taken[s, y] <<- tt; out$disrupted[s, y] <<- if (G > 0) min(1, tt / G) else 0
        h
      }

      if (phi == 0 && !after_births) { h <- remove(Nf, Nm); Nf <- h$f; Nm <- h$m }   # otoño

      # --- Riesgos de muerte del año ---
      dd <- dd_factor(N_t, p)
      pert <- function(m, e) plogis(qlogis(m) + e$shift + e$sd * eps)
      s_bg <- bg_survival_vec(pert(sp$s_calf, envp$calf) * dd[["calf"]],
                              pert(sp$s_yearling, envp$yearling) * dd[["yearling"]],
                              pert(sp$s_adult, envp$adult) * dd[["adult"]], p)
      h_bg <- hz(1 - s_bg)
      s_bg_m <- s_bg
      s_bg_m[ad] <- bg_survival_vec(0, 0, pert(sp$s_adult_m, envp$adult_m) * dd[["adult"]], p)[ad]
      h_bg_m <- hz(1 - s_bg_m)

      ages <- 0:p$max_age
      h_other <- ifelse(ages <= 1, hz(sp$fence_juv), hz(sp$fence_ad)) + hz(sp$road) +
                 ifelse(ages >= 1, hz(sp$poach), 0)

      h_puma <- rep(0, A)
      if (isTRUE(p$puma_on)) {
        k0 <- sp$kills * sp$prop_guan
        pk <- rs("puma", {
          n_pumas <- rpois(1, P_exp)
          k_each <- k0 * puma_functional(N_t, p)   # guanacos que caza cada puma este año
          kills <- rpois(1, n_pumas * k_each)
          c(kills, rbinom(1, kills, sp$prop_calf))
        })
        kills <- pk[1]; k_calf <- pk[2]
        h_puma[1]  <- k_calf / max(1, Nf[1] + Nm[1])
        h_puma[-1] <- (kills - k_calf) / max(1, sum(Nf[-1], Nm[-1]))
        out$puma_kills[s, y] <- kills
        out$pumas[s, y] <- P_exp
        P_exp <- P_exp * exp(p$puma_r * (1 - P_exp / max(puma_target(N_t, p, sp$pumas), 1e-9)))
      }

      h_cat <- rep(0, A)
      ct <- rs("cat", c(runif(1), beta_draw(1, sp$cat_sev_mean, sp$cat_sev_sd)))
      if (ct[1] < sp$cat_prob) {
        h_cat <- rep(hz(ct[2]), A); h_cat[1] <- h_cat[1] * p$cat_calf_mult
        out$catastrophe[s, y] <- TRUE
      }

      # --- Muertes naturales (la remoción de invierno, a mitad de ellas) ---
      H   <- h_bg + h_other + h_puma + h_cat
      H_m <- h_bg_m + h_other + h_puma + h_cat
      if (phi > 0 && phi < 1 && !after_births) {
        rs("surv", { Nf <- rbinom(A, Nf, exp(-phi * H)); Nm <- rbinom(A, Nm, exp(-phi * H_m)) })
        h <- remove(Nf, Nm); Nf <- h$f; Nm <- h$m
        rs("surv", { Nf <- rbinom(A, Nf, exp(-(1 - phi) * H)); Nm <- rbinom(A, Nm, exp(-(1 - phi) * H_m)) })
      } else {
        rs("surv", { Nf <- rbinom(A, Nf, exp(-H)); Nm <- rbinom(A, Nm, exp(-H_m)) })
      }

      if (phi == 1 && !after_births) { h <- remove(Nf, Nm); Nf <- h$f; Nm <- h$m }   # primavera

      # --- Envejecimiento y nacimientos ---
      Nf <- c(0, Nf[-A]); Nm <- c(0, Nm[-A])
      fec_t <- min(1, sp$fec * exp(envp$fec$shift + envp$fec$sd * eps) * dd[["fec"]])
      mothers <- sum(Nf[(p$age_first_calf + 1):A])
      males_br <- sum(Nm[(p$age_male_breed + 1):A])
      mated <- if (mothers > 0) min(1, p$females_per_male * males_br / mothers) else 0
      bm <- rs("birth", { cv <- rbinom(1, mothers, min(1, fec_t * mated)); c(cv, rbinom(1, cv, p$sex_ratio_birth)) })
      calves <- bm[1]
      Nf[1] <- calves - bm[2]; Nm[1] <- bm[2]

      # --- Remoción de verano: el chulengo de cada madre removida queda huérfano y muere ---
      if (after_births) {
        fa <- (p$age_first_calf + 1):A
        f_before <- Nf
        h <- remove(Nf, Nm); Nf <- h$f; Nm <- h$m
        m_taken <- sum(f_before[fa] - Nf[fa])
        if (m_taken > 0 && mothers > 0 && Nf[1] + Nm[1] > 0) {
          orph <- rs("harvest", {
            o <- min(rbinom(1, m_taken, min(1, calves / mothers)), Nf[1] + Nm[1])
            om <- if (o > 0) rhyper(1, Nm[1], Nf[1], o) else 0
            c(o, om)
          })
          Nm[1] <- Nm[1] - orph[2]; Nf[1] <- Nf[1] - (orph[1] - orph[2])
          out$orphans[s, y] <- orph[1]
        }
      }

      out$N[s, y + 1] <- sum(Nf, Nm)
      out$adult_f[s, y + 1] <- sum(Nf[ad]); out$adult_m[s, y + 1] <- sum(Nm[ad])
      sc <- social_census(Nf, Nm); out$fam_groups[s, y + 1] <- sc[1]; out$bach_m[s, y + 1] <- sc[2]
    }
  }
  out$params <- p
  out
}


# ---- 11. Resúmenes ----------------------------------------------------------------

# Fracción del cupo total que se removió efectivamente
quota_fill <- function(res) { q <- sum(res$quota); if (q == 0) NA_real_ else sum(res$harvest) / q }

# Cupo asignado y removido por clase, por año
quota_by_class <- function(res) {
  a <- apply(res$quota_cls, 3, sum); t <- apply(res$taken_cls, 3, sum)
  ny <- length(res$quota)
  data.frame(clase = c("Chulengos", "Añales", "Hembras adultas", "Machos adultos"),
             cupo_asignado_anual = a / ny, cosechado_anual = t / ny,
             faltante_anual = (a - t) / ny,
             cumplido = ifelse(a > 0, t / a, NA_real_), row.names = NULL)
}

# Resumen técnico de una simulación (pestaña Chequeo)
summarise_sim <- function(res) {
  p <- res$params
  N <- res$N; N0 <- N[, 1]; L <- ncol(N)
  qe <- apply(N < p$qe_frac * N0, 1, any)
  final_ratio <- N[, L] / N0
  sexr <- res$adult_m[, L] / pmax(1, res$adult_f[, L])
  data.frame(
    indicador = c(
      sprintf("Prob. de caer por debajo del %d%% de N0 en algún año", round(100 * p$qe_frac)),
      "N final / N0: mediana", "N final / N0: percentil 5", "N final / N0: percentil 95",
      "Cupo anual medio (animales)", "Remoción legal anual media (animales)",
      "Proporción del cupo efectivamente removida", "Remoción legal acumulada media",
      "Muertes por puma, anual media", "Proporción de años con catástrofe",
      "Razón machos/hembras adultos al final (mediana)",
      "Grupos familiares al final (mediana)", "Machos solteros al final (mediana)",
      "Machos territoriales extraídos, anual medio",
      "Proporción anual de grupos familiares que pierden su macho"),
    valor = c(mean(qe), median(final_ratio), quantile(final_ratio, 0.05),
              quantile(final_ratio, 0.95), mean(res$quota), mean(res$harvest),
              quota_fill(res), mean(rowSums(res$harvest)),
              mean(res$puma_kills), mean(res$catastrophe), median(sexr),
              median(res$fam_groups[, L]), median(res$bach_m[, L]),
              mean(res$terr_taken), mean(res$disrupted)))
}

# Tasas implicadas por los parámetros (valores medios), para revisar que la
# combinación sea biológicamente razonable (pestaña Chequeo)
implied_rates <- function(p) {
  r0 <- mean_rates(p, p$N0, dd_on = FALSE, catastrophes = FALSE)
  data.frame(
    indicador = c("Supervivencia total chulengo (0->1), sin dd ni catástrofes",
                  "Supervivencia total añal (1->2), sin catástrofes",
                  "Supervivencia total adulto (hembras), sin catástrofes",
                  "Supervivencia total adulto (machos), sin catástrofes",
                  "Lambda a densidad baja, sin catástrofes",
                  "Lambda a densidad baja, con catástrofe media",
                  "Lambda en N0 (con dd y catástrofe media)",
                  "Abundancia de equilibrio determinista",
                  "Mortalidad catastrófica media anual esperada (adultos)",
                  "Escala de densodependencia K_half (guanacos)",
                  "Escala de densodependencia (guanacos por km2)",
                  "Factor dd en N0: supervivencia de chulengos",
                  "Factor dd en N0: supervivencia de adultos",
                  "Factor dd en N0: fecundidad"),
    valor = round(c(r0$s_calf, r0$s_year, r0$s_adult, r0$s_adult_m,
                    lambda_at(p, p$N0, dd_on = FALSE, catastrophes = FALSE),
                    lambda_at(p, p$N0, dd_on = FALSE, catastrophes = TRUE),
                    lambda_at(p, p$N0),
                    equilibrium_N(p),
                    p$cat_prob$mean * p$cat_severity$mean, p$K_half, p$K_half / p$area_km2,
                    dd_factor(p$N0, p)[c("calf", "adult", "fec")]), 3))
}
