# =============================================================================
# GuanacoSim: escenarios de manejo y riesgo (aplicación Shiny)
# -----------------------------------------------------------------------------
# Interfaz del modelo de guanaco_model.R. Se corre con shiny::runApp() desde
# esta carpeta. La descripción del modelo está en el documento «Modelo de
# remoción de guanacos: descripción».
#
# Estructura del archivo (sigue la interfaz):
#   1. Paquetes, modelo y constantes
#   2. Funciones de la interfaz (bloques, citas, calendario de temporadas)
#   3. Interfaz
#        Entradas: 1. Población, 2. Supervivencia, 3. Reproducción, 4. Clima,
#                  5. Remoción y SIMULAR
#        Salidas:  Resultados, Ecuaciones, Comparaciones, Sensibilidad y Chequeo
#   4. Servidor, en el mismo orden:
#        navegación y valores por defecto; textos y validación de cada pestaña
#        de entrada; parámetros del modelo; simulación; Resultados;
#        Comparaciones; Sensibilidad; Chequeo; Ecuaciones
# =============================================================================


# ---- 1. Paquetes, modelo y constantes ----------------------------------------

library(shiny)
library(ggplot2)
source("guanaco_model.R", encoding = "UTF-8")

d <- default_params()   # valores por defecto de los controles

class_labels <- c(calf = "Chulengos", yearling = "Añales", adult_female = "Hembras adultas",
                  adult_male = "Machos adultos")
bad_years_p  <- c(raros = 0.03, ocasionales = 0.07, frecuentes = 0.15)   # probabilidad anual de un año extremo
season_lab   <- c(autumn = "Otoño", winter = "Invierno", spring = "Primavera", summer = "Verano")
unit_lab     <- c(any = "cualquier grupo", family = "solo grupos familiares", bachelor = "solo grupos de machos")


# ---- 2. Funciones de la interfaz -------------------------------------------------

# Bloque de una pestaña de entrada
bloque <- function(num, titulo, ..., pregunta = NULL) div(class = "bloque",
  div(class = "bloque-titulo", if (!is.null(num)) span(class = "bloque-num", num), titulo,
      if (!is.null(pregunta)) span(class = "bloque-preg", pregunta)), ...)
# Subtítulo dentro de un bloque
subtitulo <- function(letra, titulo, pregunta = NULL) div(class = "subtitulo",
  paste0(letra, ". ", titulo), if (!is.null(pregunta)) span(class = "bloque-preg", pregunta))
# Ayuda breve debajo de un control
ayuda <- function(...) helpText(paste0(...))
# Introducción de una pestaña de entrada, con la referencia a su sub-pestaña de Ecuaciones
intro <- function(..., ver = NULL) helpText(paste0(...),
  if (!is.null(ver)) div(class = "ver", paste0("Ver Ecuaciones › ", ver, ".")))
# Cita de un valor publicado
cita <- function(...) div(class = "cita", paste0(...))
# Opciones finas, plegadas
mas <- function(titulo, ...) tags$details(class = "mas", tags$summary(titulo), div(class = "mas-cuerpo", ...))
# Botón para pasar a la pestaña siguiente
siguiente <- function(id, destino) div(style = "margin-top:14px; text-align:right;",
  actionButton(id, paste("Siguiente:", destino, "→"), class = "btn-default btn-sm"))

# Sub-pestaña de Ecuaciones: proceso biológico, ecuación, gráficos e implicancias
# simbolos: vector "símbolo: definición", una por renglón; nota: aclaración opcional debajo
eq_box <- function(tipo, rotulo, ...) div(class = paste("eq-sec", tipo), div(class = "eq-lab", rotulo), div(class = "eq-body", ...))
eq_layout <- function(titulo, biologia, ecuacion, simbolos, controles, graficos, interp_id, nota = NULL) tagList(
  h4(class = "eq-title", titulo),
  eq_box("eq-bio", "Proceso biológico", p(class = "hw-bio", biologia)),
  eq_box("eq-mat", "Ecuación", div(class = "formula", HTML(ecuacion)),
         div(class = "eq-sym", lapply(strsplit(simbolos, ": ", fixed = TRUE), function(x)
           div(class = "sym-row", span(class = "sym", HTML(x[1])), span(HTML(paste(x[-1], collapse = ": ")))))),
         if (!is.null(nota)) div(class = "eq-nota", HTML(nota))),
  eq_box("eq-gra", "Gráficamente:", controles, graficos),
  eq_box("eq-int", "Implicancias", uiOutput(interp_id)))

# Calendario circular de temporadas. Cada
# cuadrante elige la opción del control oculto "harvest_season".
cuadrante <- function(v, d_path, lx, ly, nombre, meses) paste0(
  '<path class="q-season" data-v="', v, '" d="', d_path, '" onclick="pickSeason(\'', v, '\')"/>',
  '<text class="q-lab" data-v="', v, '" x="', lx, '" y="', ly, '">', nombre,
  '<tspan class="q-mes" x="', lx, '" dy="13">', meses, '</tspan></text>')
calendario_svg <- paste0(
  '<svg viewBox="0 0 220 220" width="210" height="210">',
  cuadrante("summer", "M110,110 L39.29,39.29 A100,100 0 0 1 180.71,39.29 Z", 110, 42, "Verano", "dic-feb"),
  cuadrante("autumn", "M110,110 L180.71,39.29 A100,100 0 0 1 180.71,180.71 Z", 172, 108, "Otoño", "mar-may"),
  cuadrante("winter", "M110,110 L180.71,180.71 A100,100 0 0 1 39.29,180.71 Z", 110, 174, "Invierno", "jun-ago"),
  cuadrante("spring", "M110,110 L39.29,180.71 A100,100 0 0 1 39.29,39.29 Z", 48, 108, "Primavera", "sep-nov"),
  '<circle cx="110" cy="110" r="30" fill="#fff"/>',
  '<text x="110" y="114" text-anchor="middle" style="font-size:11px; fill:#5b7690">Remoción</text></svg>',
  '<script>',
  'function pickSeason(v){ $("input[name=harvest_season][value=" + v + "]").prop("checked", true).trigger("change"); }',
  'function marcarSeason(){ var v = $("input[name=harvest_season]:checked").val();',
  '  $(".q-season, .q-lab").removeClass("sel"); $(".q-season[data-v=" + v + "], .q-lab[data-v=" + v + "]").addClass("sel"); }',
  '$(document).on("change", "input[name=harvest_season]", marcarSeason);',
  '$(document).on("shiny:connected", marcarSeason); $(marcarSeason);',
  '$(document).on("shiny:updateinput", function(e){ if (e.target && e.target.id === "harvest_season") setTimeout(marcarSeason, 0); });',
  '</script>')


# ---- 3. Interfaz ------------------------------------------------------------------

ui <- fluidPage(
  tags$head(tags$style(HTML("
    .resultado {font-size: 1.15em; line-height: 1.6; padding: 12px 16px;
                background: #f4f7fb; border-left: 4px solid #2c6aa0; margin-bottom: 12px;}
    .resultado b {font-size: 1.1em;}
    .help-block {margin-top: -6px;}
    .paso {color: #555; margin: 10px 0 14px 0;}
    details.mas {margin-top: 10px; border-top: 1px solid #ddd; padding-top: 8px;}
    details.mas summary {cursor: pointer; color: #2c6aa0; font-weight: 600;}
    .mas-cuerpo {margin-top: 10px;}
    h5 {font-weight: 600; margin-top: 16px;}
    /* Jerarquía: título de bloque > subtítulo > etiqueta de control > ayuda */
    .bloque {border: 1px solid #d5dbe3; border-radius: 6px; padding: 10px 12px 4px 12px; margin-bottom: 14px; background: #fcfdfe;}
    .bloque-titulo {font-weight: 700; font-size: 1.25em; line-height: 1.3; margin-bottom: 10px; color: #1f4e79;}
    .bloque-preg {font-weight: 400; font-size: 0.78em; color: #5b7690; margin-left: 6px;}
    .subtitulo {font-weight: 600; font-size: 1.08em; color: #24496e; margin: 16px 0 8px 0;
                padding-bottom: 3px; border-bottom: 1px solid #e1e7ee;}
    .subtitulo .bloque-preg {font-size: 0.85em; display: block; margin: 2px 0 0 0;}
    .bloque-titulo .bloque-preg {display: block; margin: 2px 0 0 0;}
    .bloque label, .bloque .control-label {font-weight: 500; font-size: 0.93em; color: #333;}
    .bloque-num {display: inline-block; min-width: 2.4em; color: #fff; background: #2c6aa0; border-radius: 3px;
                 text-align: center; margin-right: 8px; font-size: 0.9em;}
    .aviso {color: #a94442;}
    .formula {font-family: 'Cambria Math', 'STIX Two Math', Georgia, serif; font-size: 16px; background: #f4f7fa;
              border-left: 3px solid #2c6aa0; padding: 8px 12px; margin: 8px 0 12px 0; line-height: 1.7;}
    .hw-bio {font-size: 14.5px; margin: 0;}
    .cita {display: block; font-size: 12.5px; font-style: italic; color: #6b7b8c; margin: 2px 0 6px 0;}
    .eq-title {color: #1f4e79; font-weight: 700; margin: 16px 0 10px 0;}
    /* Ecuaciones: cada sección en su caja, con banda de color */
    .eq-sec {border: 1px solid #dfe6ee; border-radius: 8px; background: #fff; margin-bottom: 12px; overflow: hidden;
             box-shadow: 0 1px 2px rgba(0,0,0,0.04);}
    .eq-lab {font-size: 11.5px; font-weight: 700; letter-spacing: 0.07em; text-transform: uppercase; padding: 6px 12px;
             border-bottom: 1px solid #dfe6ee;}
    .eq-body {padding: 10px 12px;}
    .eq-body .formula {margin: 0 0 6px 0;}
    .eq-body .hw-ctl {margin-bottom: 6px;}
    .eq-body .help-block {margin: 0;}
    .eq-bio {border-left: 4px solid #3f8f5f;} .eq-bio .eq-lab {background: #eaf5ee; color: #2f6b45;}
    .eq-mat {border-left: 4px solid #2c6aa0;} .eq-mat .eq-lab {background: #eaf1f8; color: #1f4e79;}
    .eq-gra {border-left: 4px solid #7a8794;} .eq-gra .eq-lab {background: #f2f4f6; color: #44546a;}
    .eq-int {border-left: 4px solid #d98c2b;} .eq-int .eq-lab {background: #fcf3e6; color: #8a5a12;}
    .eq-sym {font-size: 12px; line-height: 1.45; color: #44546a;}
    .eq-sym .sym-row {display: flex; gap: 10px; white-space: nowrap;}
    .eq-sym .sym {flex: 0 0 5.4em; font-weight: 600; color: #1f4e79;}
    .eq-nota {font-size: 12.5px; color: #44546a; margin-top: 6px;}
    @media (max-width: 1200px) {.eq-sym .sym-row {white-space: normal;}}
    .hw-ctl {background: #fafbfc; border: 1px solid #e3e8ee; border-radius: 6px; padding: 8px 12px 0 12px; margin-bottom: 10px;}
    .hw-ctl-title {font-size: 12.5px; color: #5b7690; margin-bottom: 6px;}
    /* Calendario circular de temporadas */
    .q-season {fill: #e8eef5; stroke: #fff; stroke-width: 3; cursor: pointer;}
    .q-season:hover {fill: #cfdced;}
    .q-season.sel {fill: #2c6aa0;}
    .q-lab {font-size: 12px; fill: #24496e; pointer-events: none; text-anchor: middle;}
    .q-lab.sel {fill: #fff;}
    .q-mes {font-size: 9.5px;}
    .ver {font-size: 11px; margin-top: 3px;}
    /* Encabezado con la foto */
    .banner {position: relative; height: 300px; margin: 12px 0 16px 0; border-radius: 6px;
             background: url('guanacos.jpg') center 12% / cover no-repeat;}
    .banner h1 {position: absolute; left: 22px; top: 10px; margin: 0; font-size: 40px; font-weight: 400; line-height: 1.1; color: #1f4e79;}
    .banner-sub {position: absolute; left: 24px; top: 56px; font-size: 17px; color: #2c5f8a;}
    .banner-ver {position: absolute; right: 14px; top: 10px; font-size: 12px; font-weight: 600; color: #1f4e79;}
    .banner-credit {position: absolute; right: 12px; bottom: 8px; font-size: 11px; color: #fff; text-shadow: 0 0 3px rgba(0,0,0,0.8);}
    @media (max-width: 600px) {.banner h1 {font-size: 30px;} .banner-sub {top: 46px; font-size: 14px;}}
    /* Pestañas de entrada; SIMULAR en su propia fila, centrada y en mayúsculas */
    #paso > li > a {padding: 6px 9px; font-size: 13px;}
    #paso > li:last-child {float: none; clear: both; display: block; text-align: center;}
    #paso > li:last-child > a {display: inline-block; text-transform: uppercase; font-weight: 700; letter-spacing: 0.06em;}
  "))),
  tags$head(tags$title("GuanacoSim")),
  # Encabezado con la foto (www/guanacos.jpg)
  div(class = "banner", h1("GuanacoSim"), div(class = "banner-sub", "Escenarios de manejo y riesgo"),
      span(class = "banner-ver", "v1"), span(class = "banner-credit", "Foto: Gonzalo Ignazi")),
  sidebarLayout(
    # ===================== ENTRADAS =====================
    sidebarPanel(width = 4,
      tabsetPanel(id = "paso",

        # ===================== 1. POBLACIÓN =====================
        tabPanel("1. Población", value = "pob",
          br(),
          intro("El punto de partida es la población de hoy: cuántos guanacos hay, cómo se reparten entre edades y sexos, ",
                "y cuántos puede sostener el área, que es la abundancia en la que la población deja de crecer en un año promedio.", ver = "Densodependencia"),
          bloque("1.1", "Abundancia", pregunta = "¿cuántos guanacos hay?",
            numericInput("N0", "Abundancia estimada (N₀)", d$N0, min = 100, step = 500),
            numericInput("area_km2", "Superficie del área (km²)", d$area_km2, min = 10, step = 50),
            uiOutput("dens_info")
          ),

          bloque("1.2", "Estructura de edades y sexos", pregunta = "¿cómo se compone la población?",
            checkboxInput("know_ages", "Conozco la estructura de edades", FALSE),
            conditionalPanel("input.know_ages",
              fluidRow(
                column(6, numericInput("pct_calf", "Chulengos (%)", 19, min = 0, max = 60, step = 1)),
                column(6, numericInput("pct_juv", "Añales (%)", 13, min = 0, max = 60, step = 1))),
              ayuda("Adultos: el resto. Chulengos: nacidos en la última temporada; añales: los del año anterior.")),
            checkboxInput("know_groups", "Conozco la estructura social", FALSE),
            conditionalPanel("input.know_groups",
              ayuda("Conteo de la temporada de grupos (primavera-verano), expandido a toda el área. ",
                    "Los adultos no se pueden sexar a distancia: los sexos se deducen de los grupos."),
              fluidRow(
                column(6, numericInput("g_fam", "Grupos familiares", 676, min = 0, step = 10)),
                column(6, numericInput("g_fam_size", "Animales por grupo familiar (media, con chulengos)", 9.8, min = 1, step = 0.1))),
              fluidRow(
                column(6, numericInput("g_male_animals", "Animales en grupos de machos (total)", 2700, min = 0, step = 50)),
                column(6, numericInput("g_solo", "Animales solos", 674, min = 0, step = 10)))),
            uiOutput("struct_info")
          ),

          bloque("1.3", "Capacidad de carga", pregunta = "¿cuántos guanacos puede sostener el área?",
            radioButtons("K_method", NULL, c("Ingresarla" = "dens", "Calcularla con un balance forrajero" = "bal"), "dens", inline = TRUE),
            conditionalPanel("input.K_method == 'dens'",
              numericInput("K_density", "Guanacos por km² (K / superficie)", d$K_density, min = 0.5, step = 0.5),
              ayuda("Densidad a la que, en un año promedio, la población deja de crecer: con menos guanacos crece y con más decrece."),
              cita("~23 por km² (Estancia Cameron, Tierra del Fuego - Zubillaga et al. 2018)")),
            conditionalPanel("input.K_method == 'bal'",
              div(class = "formula", style = "font-size: 14px;",
                  HTML("K = (producción × fracción forrajera × uso − ovejas × consumo por oveja) / consumo por guanaco")),
              numericInput("bal_ppna", "Producción primaria neta aérea (g de materia seca por m² por año)", 60, min = 5, step = 5),
              cita("~60 g/m²/año, 21-75 entre años (Río Mayo, Chubut - Jobbágy y Sala 2000)"),
              cita("15-200 g/m²/año en coironales (Magallanes - Covacevich 2001)"),
              cita("610-1060 g/m²/año en mallines (noroeste de Patagonia - Irisarri et al. 2012)"),
              sliderInput("bal_grass", "Fracción forrajera (pastos)", 10, 100, 67, step = 1, post = " %"),
              cita("2/3 pastos y 1/3 arbustos (Río Mayo, Chubut - Fernández et al. 1991)"),
              sliderInput("bal_use", "Factor de uso: fracción del forraje que se puede consumir", 10, 70, 40, step = 5, post = " %"),
              numericInput("bal_intake", "Consumo por guanaco (kg de materia seca por año, promedio de la población)", 500, min = 100, step = 25),
              cita("1,2-2,1 kg de materia seca por día con pasto fresco (guanacos en corral - Fraser y Baker 1998)"),
              numericInput("bal_sheep", "Ovejas por hectárea en el área", 0, min = 0, step = 0.05),
              cita("500 kg de materia seca por oveja por año (Santa Cruz - INTA)"),
              ayuda("Densidad a la que, en un año promedio, la población deja de crecer: con menos guanacos crece y con más decrece.")),
            uiOutput("K_info")
          ),

          siguiente("ir_superv", "Supervivencia")
        ),

        # ===================== 2. SUPERVIVENCIA =====================
        tabPanel("2. Supervivencia", value = "superv",
          br(),
          intro("La supervivencia anual combina todas estas causas de muerte: cada una suma su riesgo y, juntas, ",
                "dan la fracción de animales que llega viva al año siguiente.", ver = "Supervivencia y Pumas"),
          bloque("2.1", "Mortalidad de fondo", pregunta = "¿qué fracción sobrevive a la enfermedad, el hambre y la vejez?",
            sliderInput("s_calf_bg_mean", "Chulengos (primer año) (S₀)", 0.3, 0.99, d$s_calf_bg$mean, step = 0.01),
            sliderInput("s_yearling_bg_mean", "Añales (segundo año)", 0.5, 0.99, d$s_yearling_bg$mean, step = 0.01),
            sliderInput("s_adult_bg_mean", HTML("Adultos (2 años o más) (1 − x<sub>F</sub>)"), 0.6, 0.995, d$s_adult_bg$mean, step = 0.005),
            checkboxInput("male_same", "Los machos adultos sobreviven igual que las hembras", TRUE),
            conditionalPanel("!input.male_same",
              sliderInput("s_adult_male_bg_mean", HTML("Machos adultos (1 − x<sub>F</sub>)"), 0.6, 0.995, d$s_adult_bg$mean, step = 0.005),
              cita("Sin diferencia entre sexos (Tierra del Fuego - Zubillaga et al. 2018)"))
          ),
          bloque("2.2", "Depredación por pumas", pregunta = "¿cuántos guanacos matan?",
            subtitulo("a", "Densidad y tasa de caza"),
            sliderInput("puma_density", "Pumas por cada 100 km² (100 · P₀ / superficie)", 0, 15,
                        round(100 * d$pumas$mean / d$area_km2, 2), step = 0.05),
            cita("3,4 por 100 km² (Torres del Paine - Elbroch y Wittmer 2012)"),
            cita("13,2 por 100 km² (Monte León, con pingüinos como presa importante)"),
            sliderInput("kills_per_puma_mean", "Presas grandes que mata cada puma por año", 10, 120, d$kills_per_puma$mean, step = 1),
            sliderInput("prop_guanaco_mean", "Fracción de guanacos entre las presas", 0, 1, d$prop_guanaco$mean, step = 0.05),
            ayuda("Presas por año × fracción de guanacos = g(N₀): guanacos que caza un puma por año al inicio."),
            sliderInput("prop_calf_kills_mean", "Fracción de chulengos entre los guanacos cazados", 0, 1, d$prop_calf_kills$mean, step = 0.05),
            subtitulo("b", "Dieta"),
            sliderInput("diet_guanaco_pct", "Guanaco (% de la biomasa consumida) (1 − α)", 0, 100,
                        100 * d$puma_diet[["guanaco"]], step = 5, post = " %"),
            sliderInput("diet_sheep_pct", "Oveja (% de la biomasa consumida)", 0, 100, 100 * d$puma_diet[["sheep"]], step = 5, post = " %"),
            cita("60-74 % presas nativas (sur de Santa Cruz - Zanón Martínez et al. 2012)"),
            subtitulo("c", "Respuesta funcional y numérica", "¿qué pasa si el número de guanacos baja?"),
            plotOutput("puma_plot", height = "240px"),
            div(style = "margin-top: 8px;", uiOutput("puma_resp_info"))
          ),

          bloque("2.3", "Mortalidad en alambrados",
            sliderInput("fence_juv_pct", "Chulengos y añales (por año)", 0, 15,
                        100 * d$fence_juv$mean, step = 0.1, post = " %"),
            sliderInput("fence_adult_pct", HTML("Adultos, por año (parte de x<sub>A</sub>)"), 0, 5,
                        100 * d$fence_adult$mean, step = 0.05, post = " %"),
            cita("5,5 % chulengos y añales; 0,84 % adultos (campo ovino, Río Negro - Rey et al. 2012)")
          ),

          bloque("2.4", "Mortalidad en rutas (atropellados)",
            sliderInput("road_pct", HTML("Todas las edades, por año (en adultos, parte de x<sub>A</sub>)"), 0, 5, 100 * d$road$mean, step = 0.1, post = " %")
          ),

          bloque("2.5", "Caza furtiva",
            sliderInput("poach_pct", HTML("Añales y adultos, por año (en adultos, parte de x<sub>A</sub>)"), 0, 10, 100 * d$poach$mean, step = 0.1, post = " %")
          ),
          siguiente("ir_repro", "Reproducción")
        ),

        # ===================== 3. REPRODUCCIÓN =====================
        tabPanel("3. Reproducción", value = "repro",
          br(),
          intro("Cada hembra de tres años o más puede tener un chulengo por año. Cuántos nacen depende de la densidad, que frena la ",
                "fecundidad, del clima de ese año y de que queden machos suficientes para servir a las hembras.", ver = "Reproducción"),
          bloque("3.1", "Reproducción", pregunta = "¿cuántos chulengos nacen por año?",
            sliderInput("fec_mean", "Chulengos por hembra por año (f)", 0.2, 1, d$fec$mean, step = 0.01),
            sliderInput("age_first_calf", "Edad de las hembras al primer chulengo (años)", 1, 5, d$age_first_calf, step = 1),
            sliderInput("females_per_male", "Máximo de hembras que puede servir un macho (H)", 2, 30, d$females_per_male, step = 1)
          ),
          siguiente("ir_clima", "Clima")
        ),

        # ===================== 4. CLIMA =====================
        tabPanel("4. Clima", value = "clima",
          br(),
          ayuda("Los años no son iguales: en uno bueno nacen y sobreviven más animales, y en uno malo, menos. Además, de vez en ",
                "cuando llega un invierno extremo que mata muchos guanacos a la vez, sobre todo chulengos."),
          bloque("4.1", "Variabilidad ambiental", pregunta = "¿cuánto difieren los años buenos y malos?",
            sliderInput("env_scale", NULL, 0, 2, d$env_scale, step = 0.1),
            ayuda("1 = variación entre años medida en Tierra del Fuego."),
            cita("CV: fecundidad 33,5 %, chulengos 17,9 %, añales 8,7 %, adultos 6,8 % (Tierra del Fuego - Zubillaga et al. 2018)"),
            sliderInput("env_rho", "Tendencia a rachas de años parecidos", 0, 0.9, d$env_rho, step = 0.05)
          ),
          bloque("4.2", "Eventos climáticos extremos", pregunta = "¿cada cuánto hay inviernos o sequías extremas y qué tan graves son?",
            radioButtons("bad_years", NULL,
              c("Raros (1 cada ~30 años)" = "raros", "Ocasionales (1 cada ~15)" = "ocasionales",
                "Frecuentes (1 cada ~7)" = "frecuentes"), "ocasionales"),
            sliderInput("cat_prob_mean", "Probabilidad anual de un año extremo", 0, 0.3, d$cat_prob$mean, step = 0.01),
            sliderInput("cat_severity_mean", "En esos años, fracción de adultos que muere", 0, 0.9, d$cat_severity$mean, step = 0.05),
            sliderInput("cat_calf_mult", "Cuánto más vulnerables son los chulengos", 1, 3, d$cat_calf_mult, step = 0.1)
          ),
          siguiente("ir_remocion", "Remoción")
        ),

        # ===================== 5. REMOCIÓN =====================
        tabPanel("5. Remoción", value = "remocion",
          br(),
          intro("Aquí se define la regla de manejo. Antes de cada remoción se cuenta la población, con error; a partir de ese conteo ",
                "se fija el cupo, que se reparte entre las clases elegidas y se remueve en la temporada y de los grupos indicados.", ver = "Conteo"),
          bloque("5.1", "Estimación de la abundancia", pregunta = "¿cada cuánto y con qué precisión se estima la abundancia de guanacos?",
            radioButtons("monitor_interval", "¿Cada cuánto se cuenta?",
              c("Todos los años" = 1, "Cada 2 años" = 2, "Cada 5 años" = 5), 1, inline = TRUE),
            radioButtons("prec_mode", "¿Qué informa el relevamiento sobre su precisión?",
              c("Un intervalo de confianza del 95 %" = "ci", "Un coeficiente de variación (CV)" = "cv"), "ci", inline = TRUE),
            conditionalPanel("input.prec_mode == 'ci'",
              fluidRow(
                column(6, numericInput("ci_low", "Límite inferior", 6800, min = 0, step = 100)),
                column(6, numericInput("ci_high", "Límite superior", 14800, min = 0, step = 100)))),
            conditionalPanel("input.prec_mode == 'cv'",
              sliderInput("cv_pct", "Coeficiente de variación de la estimación (CV)", 2, 60, 20, step = 1, post = " %"))
          ),

          bloque("5.2", "Temporada", pregunta = "¿en qué temporada se remueven?",
            div(style = "display:none",
              radioButtons("harvest_season", NULL,
                c("Otoño" = "autumn", "Invierno" = "winter", "Primavera" = "spring", "Verano" = "summer"), "autumn")),
            div(style = "text-align:center;", HTML(calendario_svg)),
            conditionalPanel("input.harvest_season == 'spring' || input.harvest_season == 'summer'",
              radioButtons("harvest_unit", "¿De qué grupos salen los animales?",
                c("De cualquier grupo" = "any",
                  "Solo de grupos familiares (macho territorial, hembras, chulengos y hembras añales)" = "family",
                  "Solo de grupos de machos (machos añales y adultos sin territorio)" = "bachelor"),
                d$harvest_unit),
              ayuda("En grupos de machos no hay hembras ni chulengos: si el cupo los incluye, esa parte queda sin remover."),
              mas("Más opciones de estructura social",
                numericInput("harem_size", "Hembras adultas por grupo familiar (media)", d$harem_size, 2, 15, 0.5),
                ayuda("Define cuántos machos tienen territorio."),
                cita("5 (Chubut - Baldi et al. 2010)"),
                cita("7 (Torres del Paine - Fritz 1985)")))
          ),

          bloque("5.3", "Composición de la remoción", pregunta = "¿qué animales se remueven?",
            checkboxGroupInput("eligible", NULL,
              setNames(names(class_labels), class_labels), names(d$sel)[d$sel > 0], inline = TRUE),
            conditionalPanel("input.eligible && input.eligible.indexOf('calf') > -1",
              sliderInput("sel_calf", "Parte del cupo: chulengos", 0, 100, 100 * d$sel[["calf"]], step = 5, post = " %")),
            conditionalPanel("input.eligible && input.eligible.indexOf('yearling') > -1",
              sliderInput("sel_yearling", "Parte del cupo: añales", 0, 100, 100 * d$sel[["yearling"]], step = 5, post = " %")),
            conditionalPanel("input.eligible && input.eligible.indexOf('adult_female') > -1",
              sliderInput("sel_af", "Parte del cupo: hembras adultas", 0, 100, 100 * d$sel[["adult_female"]], step = 5, post = " %")),
            conditionalPanel("input.eligible && input.eligible.indexOf('adult_male') > -1",
              sliderInput("sel_am", "Parte del cupo: machos adultos", 0, 100, 100 * d$sel[["adult_male"]], step = 5, post = " %"))
          ),

          bloque("5.4", "Cupo", pregunta = "¿cuántos guanacos se removerán este año?",
            numericInput("cupo_n", "Guanacos a remover este año (Q₁)", 400, min = 0, step = 50),
            uiOutput("quota_info"),
            ayuda("Los años siguientes se remueve la misma fracción de la población (cupo / población estimada hoy), aplicada a una ",
                  "estimación prudente del conteo previo a la remoción: un número de guanacos que la población real supera con un 80 % ",
                  "de probabilidad (percentil 20). Cuanto menos preciso el conteo, más baja la estimación prudente y menor el cupo.")
          ),
          siguiente("ir_sim", "Simular")
        ),

        # ===================== SIMULAR =====================
        tabPanel("Simular", value = "sim",
          br(),
          ayuda("La simulación recorre muchos futuros posibles, cada uno con sus propias tasas y su propia secuencia de años. ",
                "Cada futuro se corre dos veces, con y sin remoción, así que la diferencia entre ambos se debe solo a la remoción."),
          bloque(NULL, "Horizonte de proyección", pregunta = "¿cuántos años hacia adelante?",
            sliderInput("years", "Años a proyectar", 10, 100, 100, step = 10),
            sliderInput("n_sims", "Número de simulaciones", 50, 1000, 200, step = 50),
            numericInput("seed", "Semilla aleatoria", 1)
          ),
          actionButton("reset_defaults", "Restablecer los valores por defecto", icon = icon("rotate-left"), width = "100%")
        )
      ),
      hr(),
      actionButton("run", "Simular", class = "btn-primary btn-lg", width = "100%"),
    ),

    # ===================== SALIDAS =====================
    mainPanel(width = 8,
      tabsetPanel(id = "salida",

        # --- Resultados ---
        tabPanel("Resultados", value = "res",
          br(),
          helpText("Aquí se comparan los futuros con y sin remoción: cuántas veces la población cae por debajo del umbral de la ",
                   "trampa del puma y cuánto más chica termina por efecto de la remoción."),
          fluidRow(
            column(7, textInput("scn_name", NULL, placeholder = "Nombre del escenario (opcional)")),
            column(5, actionButton("scn_save", "Guardar escenario", icon = icon("bookmark"), width = "100%"))),
          uiOutput("headline"),
          plotOutput("traj", height = "360px"),
          uiOutput("survey_head"),
          tableOutput("survey_table")
        ),
        # --- Ecuaciones: curvas didácticas de cada proceso ---
        tabPanel("Ecuaciones", value = "hw",
          br(),
          helpText("Cada proceso del modelo se explica por separado: qué ocurre en la biología, cómo se escribe como ecuación y ",
                   "qué forma tiene en un gráfico. Los controles de estas pestañas sirven para explorar las curvas y no cambian la simulación."),
          tabsetPanel(type = "pills",
            tabPanel("Supervivencia", eq_layout(
              "Supervivencia: cuánto vive un guanaco",
              paste("A lo largo del año, cada guanaco está expuesto a varias causas de muerte que actúan a la vez: las de fondo",
                    "(enfermedad, hambre, vejez) y las agregadas (pumas, alambrados, rutas, caza). Cada causa elimina una",
                    "pequeña fracción de los que siguen vivos. La probabilidad de llegar vivo al año siguiente depende de la presión",
                    "total de todas las causas y cae de forma exponencial a medida que esa presión aumenta. La regla es la misma para",
                    "machos y hembras. Año tras año, la supervivencia anual define cuántos años vive cada animal y, en las hembras,",
                    "cuántos chulengos puede tener a lo largo de su vida."),
              "h<sub>i</sub> = −ln(1 − x<sub>i</sub>), i = F, A;<br>S<sub>a</sub> = e<sup>−(h<sub>F</sub> + h<sub>A</sub>)</sup> = (1 − x<sub>F</sub>)(1 − x<sub>A</sub>), a &lt; 13;<br>S<sub>a</sub> = 0,8 · (1 − x<sub>F</sub>)(1 − x<sub>A</sub>), a ≥ 13;<br>l<sub>a</sub> = S<sub>3</sub> · S<sub>4</sub> · … · S<sub>a − 1</sub>",
              c("h<sub>F</sub>, h<sub>A</sub>: presión anual (tasa instantánea acumulada en el año) de la mortalidad de fondo (F) y agregada (A)",
                "x<sub>F</sub>, x<sub>A</sub>: fracción anual de adultos que mataría cada una si actuara sola",
                "S<sub>a</sub>: supervivencia anual a la edad a",
                "a: edad, en años",
                "0,8: factor de vejez (supervivencia −20 %)",
                "l<sub>a</sub>: probabilidad de que una hembra de 3 años llegue viva a la edad a"),
              div(class = "hw-ctl", fluidRow(
                column(6, sliderInput("eq_xbg", HTML("Mortalidad de fondo de los adultos, por año (x<sub>F</sub>)"), 0, 20, 4.5, step = 0.5, post = " %")),
                column(6, sliderInput("eq_xadd", HTML("Mortalidad agregada: pumas, alambrados, rutas, caza, por año (x<sub>A</sub>)"), 0, 20, 4, step = 0.5, post = " %")))),
              plotOutput("eq_surv_life", height = "320px"),
              "eq_surv_info")),
            tabPanel("Reproducción", eq_layout(
              "Reproducción: hembras, machos y azar",
              paste("Las hembras paren desde los 3 años, como máximo un chulengo por año, en noviembre-diciembre. Que una hembra",
                    "tenga un chulengo vivo en el otoño depende de que quede preñada y de que la cría sobreviva sus primeros meses (f).",
                    "El sistema es polígino: un macho territorial sirve a varias hembras, de modo que los machos solo limitan la",
                    "reproducción cuando quedan muy pocos. Aun con las mismas tasas, el número de chulengos varía de un año a otro por azar."),
              "ρ = min(1, H · N<sub>m</sub> / N<sub>f</sub>);<br>C ~ Binomial( N<sub>f</sub> , f<sup>(1)</sup> · ρ )",
              c("ρ: fracción de hembras servidas",
                "H: número máximo de hembras que puede servir un macho",
                "N<sub>m</sub>: número de machos de 4 años o más",
                "N<sub>f</sub>: número de hembras de 3 años o más",
                "C: número de chulengos vivos en otoño",
                "f: probabilidad de que una hembra tenga un chulengo vivo en otoño"),
              div(class = "hw-ctl", fluidRow(
                column(6, sliderInput("eq_f", "Chulengos por hembra por año (f)", 0.2, 1, 0.67, step = 0.01)),
                column(6, sliderInput("eq_fpm", "Máximo de hembras que puede servir un macho (H)", 2, 30, 10, step = 1)))),
              fluidRow(column(6, plotOutput("eq_rep_males", height = "300px")),
                       column(6, plotOutput("eq_rep_binom", height = "300px"))),
              "eq_rep_info",
              nota = "(1) En la simulación, f cambia cada año con el clima y la densidad: f<sub>t</sub> = min(1, f · E<sub>t</sub> · ψ(N)), con E<sub>t</sub>: efecto del clima del año t (ver Densodependencia)")),
            tabPanel("Densodependencia", eq_layout(
              "Densodependencia: el forraje como freno",
              paste("Cuando aumenta la densidad, cada guanaco dispone de menos forraje. Las hembras en peor condición crían menos",
                    "chulengos y los chulengos sobreviven menos su primer invierno; los adultos casi no se ven afectados. El freno ψ(N)",
                    "resume ese efecto: vale 1 con pocos guanacos y baja a medida que N aumenta, más o menos bruscamente según θ."),
              "ψ(N) = 1 / (1 + (N / K<sub>½</sub>)<sup>θ</sup>);<br>f(N) = f · ψ(N);<br>S<sub>0</sub>(N) = S<sub>0</sub> · ψ(N);<br>λ(K) = 1",
              c("ψ(N): freno por densidad, entre 0 y 1",
                "N: número de guanacos",
                "K<sub>½</sub>: N con el que ψ(N) = 0,5",
                "θ: forma del freno (cuán brusco es)",
                "f(N), S<sub>0</sub>(N): fecundidad y supervivencia de fondo de los chulengos (edad 0) con N guanacos",
                "f, S<sub>0</sub>: las mismas sin densodependencia",
                "λ(K): tasa de crecimiento anual de la población en un año promedio, con N = K",
                "K: capacidad de carga (número de guanacos); fija el valor de K<sub>½</sub>"),
              div(class = "hw-ctl", fluidRow(
                column(6, sliderInput("eq_theta", "Forma del freno (θ)", 1, 6, 2, step = 0.5)),
                column(6, sliderInput("eq_N", "Número de guanacos (N)", 0, 60000, 6000, step = 500, sep = ".")))),
              fluidRow(column(6, plotOutput("eq_dd_d", height = "300px")),
                       column(6, plotOutput("eq_dd_rates", height = "300px"))),
              "eq_dd_info")),
            tabPanel("Pumas", eq_layout(
              "Pumas: respuesta funcional y numérica",
              paste("Los pumas cazan guanacos, ovejas y otras especies presas silvestres. Cuando los guanacos escasean, cada puma los encuentra menos",
                    "y caza menos (respuesta funcional de tipo II, de Holling: crece con los guanacos pero se satura, porque cada caza lleva tiempo). El número de pumas depende del alimento total disponible: cuando los guanacos",
                    "disminuyen, las ovejas y las otras presas siguen alimentando a los pumas (los subsidian), así que los pumas",
                    "disminuyen menos y más tarde que los guanacos (respuesta numérica). En el modelo, el aporte de esas otras presas",
                    "se supone constante."),
              paste0("g(N) = g(N<sub>0</sub>) · [N / (N<sub>½</sub> + N)] / [N<sub>0</sub> / (N<sub>½</sub> + N<sub>0</sub>)];<br>",
                     "P* = P<sub>0</sub> (α + (1 − α) N/N<sub>0</sub>);<br>",
                     "P<sub>t+1</sub> = P<sub>t</sub> e<sup>r (1 − P<sub>t</sub>/P*)</sup>;<br>",
                     "h<sub>P</sub> = P<sub>t</sub> · g(N) / N"),
              c("g(N): número de guanacos que caza un puma por año",
                "g(N<sub>0</sub>): el mismo al inicio (presas por puma × fracción de guanacos)",
                "N: número de guanacos",
                "N<sub>½</sub>: N con el que g(N) es la mitad de su máximo",
                "N<sub>0</sub>: número estimado de guanacos al inicio",
                "P*: número de pumas que sostienen las presas disponibles",
                "P<sub>0</sub>: número de pumas al inicio",
                "α: fracción de la dieta del puma que no son guanacos",
                "P<sub>t</sub>: número de pumas en el año t",
                "r: tasa intrínseca de crecimiento anual de los pumas (modelo de Ricker)",
                "h<sub>P</sub>: presión anual de los pumas sobre cada guanaco (parte de h<sub>A</sub>)"),
              tagList(
                div(class = "hw-ctl", fluidRow(
                  column(4, sliderInput("eq_diet", "Guanaco en la dieta del puma (1 − α)", 0, 100, 60, step = 5, post = " %")),
                  column(4, sliderInput("eq_half", "Caza por puma con la mitad de guanacos (g(N₀/2) / g(N₀))", 55, 100, 90, step = 5, post = " %")),
                  column(4, sliderInput("eq_r", "Velocidad de ajuste (r)", 0.05, 1, 0.25, step = 0.05)))),
                fluidRow(column(6, plotOutput("eq_puma_func", height = "280px")),
                         column(6, plotOutput("eq_puma_num", height = "280px")))),
              plotOutput("eq_puma_time", height = "260px"),
              "eq_puma_info")),
            tabPanel("Conteo", eq_layout(
              "Conteo: de la estimación a la estimación prudente",
              paste("La abundancia se estima con relevamientos (e.g., transectas con muestreo de distancias), que tienen error:",
                    "la población real puede estar por encima o por debajo de la estimación. El error se resume en el",
                    "coeficiente de variación (CV). Desde el segundo año, el cupo se aplica sobre una estimación prudente, un valor bajo",
                    "dentro del rango plausible, que la población real supera con alta probabilidad."),
              "N̂ = N · e<sup>η</sup>, η ~ Normal(−σ²/2, σ²), σ² = ln(1 + CV²);<br>N<sub>p</sub> = N̂ · e<sup>z<sub>p</sub> σ</sup>;<br>Q<sub>t</sub> = (Q<sub>1</sub> / N<sub>0</sub>) · N<sub>p</sub>",
              c("N̂: número estimado de guanacos",
                "N: número real de guanacos",
                "η: error del conteo, en escala logarítmica",
                "σ: desvío estándar de η",
                "CV: coeficiente de variación del conteo",
                "N<sub>p</sub>: estimación prudente (percentil p del número real plausible)",
                "z<sub>p</sub>: percentil p de la normal estándar (z<sub>20</sub> = −0,84)",
                "Q<sub>t</sub>: número de guanacos a remover en el año t ≥ 2",
                "Q<sub>1</sub>: número de guanacos a remover en el primer año",
                "N<sub>0</sub>: número estimado de guanacos al inicio"),
              div(class = "hw-ctl", fluidRow(
                column(6, sliderInput("eq_cv", "Coeficiente de variación del conteo (CV)", 2, 60, 20, step = 1, post = " %")),
                column(6, sliderInput("eq_pq", "Percentil de la estimación prudente; en el modelo, 20 (p)", 5, 50, 20, step = 5)))),
              fluidRow(column(6, plotOutput("eq_count_dist", height = "300px")),
                       column(6, plotOutput("eq_count_cv", height = "300px"))),
              "eq_count_info"))
          )
        ),
        # --- Comparaciones: escenarios guardados ---
        tabPanel("Comparaciones", value = "cmp",
          br(),
          helpText("Cada escenario que guardás en Resultados queda disponible acá para compararlo con otros: se muestran solo los ",
                   "valores que cambian entre ellos y cómo cambian los resultados."),
          helpText("Riesgo de colapso: probabilidad de que la población caiga, en algún año, por debajo del umbral de la trampa del puma ",
                   "(debajo de ese número, los pumas, sostenidos por ovejas y otras presas, la hacen declinar aun sin remoción). ",
                   "Costo en abundancia: población final con remoción como % de la misma sin remoción. ",
                   "Riesgo adicional: la diferencia con no remover en los mismos futuros, con su intervalo del 95 % ",
                   "(incertidumbre de la simulación; se achica con más simulaciones, en SIMULAR)."),
          h4("Escenarios guardados"),
          p("Cada escenario guarda todos los valores de las pestañas 1 a 5 y sus resultados. Para guardar uno, simulá y usá ",
            "«Guardar escenario» en Resultados. Después cambiá lo que quieras, volvé a simular y guardá otro."),
          uiOutput("scn_pick"),
          fluidRow(
            column(6, actionButton("scn_del", "Borrar los marcados", icon = icon("trash"), class = "btn-sm")),
            column(6, downloadButton("scn_csv", "Descargar la comparación (CSV)", class = "btn-sm"))),
          uiOutput("scn_note"),
          h5(class = "subtitulo", "Qué cambia entre los escenarios"),
          tableOutput("scn_diff"),
          h5(class = "subtitulo", "Resultados"),
          tableOutput("scn_table"),
          plotOutput("scn_traj", height = "360px"),
          plotOutput("scn_risk", height = "300px")
        ),
        # --- Sensibilidad: resultados precalculados (carpeta sensibilidad/) ---
        tabPanel("Sensibilidad", value = "sens",
          br(),
          helpText("Esta pestaña muestra cuánto cambian los resultados del modelo cuando cada parámetro toma el mínimo o el máximo de ",
                   "su rango plausible, con el resto en los valores por defecto (cupo del 4 % de la población). Los parámetros arriba ",
                   "del gráfico son los que más conviene medir bien. Los resultados están precalculados con el script ",
                   "sensitivityAnalysis/sensibilidad.R; no cambian con lo que ingreses en las pestañas 1 a 5."),
          radioButtons("sens_var", NULL, inline = TRUE,
                       choices = c("Riesgo adicional de colapso" = "riesgo_adic", "Población final sin remoción" = "N_fin_sin",
                                   "Umbral de la trampa del puma" = "umbral")),
          plotOutput("sens_tornado", height = "560px"),
          uiOutput("sens_info"),
          h4("Análisis global: los parámetros variando juntos"),
          helpText("Correlación parcial de rangos (PRCC) entre cada parámetro y cada resultado, controlando por los demás: ",
                   "cerca de 1 o −1, el resultado depende fuerte y consistentemente de ese parámetro; cerca de 0, poco."),
          tableOutput("sens_prcc"),
          h4("Rangos usados"),
          tableOutput("sens_rangos")
        ),
        # --- Chequeo: tablas técnicas ---
        tabPanel("Chequeo", value = "chk",
          br(),
          helpText("Estas tablas sirven para revisar el modelo: muestran las tasas que resultan de los parámetros ingresados y el ",
                   "resumen completo de la última simulación."),
          h4("Tasas implicadas por los parámetros (valores medios)"),
          tableOutput("implied"),
          h4("Resumen completo de la simulación con remoción"),
          tableOutput("summary"),
          h4("Cumplimiento del cupo por clase (media por año)"),
          helpText("Si una clase no tiene animales suficientes, la parte del cupo asignada a ella no se reasigna."),
          tableOutput("by_class")
        )
      )
    )
  )
)


# ---- 4. Servidor --------------------------------------------------------------------

server <- function(input, output, session) {

  fmtn <- function(x) format(round(x), big.mark = ".", decimal.mark = ",")
  fx   <- function(x, d = 2) formatC(x, format = "f", digits = d, decimal.mark = ",")

  # ===================== Navegación y valores por defecto =====================
  observeEvent(input$ir_superv,  updateTabsetPanel(session, "paso", "superv"))
  observeEvent(input$ir_repro,   updateTabsetPanel(session, "paso", "repro"))
  observeEvent(input$ir_clima,   updateTabsetPanel(session, "paso", "clima"))
  observeEvent(input$ir_remocion, updateTabsetPanel(session, "paso", "remocion"))
  observeEvent(input$ir_sim,     updateTabsetPanel(session, "paso", "sim"))
  observeEvent(input$run, updateTabsetPanel(session, "salida", "res"), priority = 10)

  # Se guardan los valores iniciales de todos los controles (salvo botones y
  # pestañas); el botón de SIMULAR los restablece, previa confirmación.
  defaults_inp <- NULL
  session$onFlushed(function() {
    v <- isolate(reactiveValuesToList(input))
    skip <- vapply(v, inherits, logical(1), "shinyActionButtonValue")
    defaults_inp <<- v[!skip & !startsWith(names(v), ".") & !names(v) %in% c("paso", "salida")]
  }, once = TRUE)
  observeEvent(input$reset_defaults, {
    showModal(modalDialog(title = "Restablecer los valores por defecto",
      "Todos los controles de las pestañas 1 a 5 (y los de Ecuaciones) vuelven a sus valores iniciales.",
      footer = tagList(modalButton("Cancelar"), actionButton("reset_ok", "Restablecer", class = "btn-primary")), easyClose = TRUE))
  })
  observeEvent(input$reset_ok, {
    removeModal(); req(defaults_inp)
    for (nm in names(defaults_inp)) session$sendInputMessage(nm, list(value = defaults_inp[[nm]]))
    showNotification("Valores por defecto restablecidos.", type = "message", duration = 4)
  })

  # ===================== 1. Población =====================
  N0_val <- reactive({ req(input$N0); input$N0 })
  # Parámetros por defecto con la N0 ingresada y su escala de densodependencia
  base_p <- function(N0) { p <- modifyList(d, list(N0 = N0)); p$K_half <- K_half_for(p); p }

  output$dens_info <- renderUI({
    req(input$area_km2)
    ayuda(sprintf("Densidad: %.1f guanacos por km².", N0_val() / input$area_km2))
  })

  # 1.2 Estructura: proporciones de edades y sexos deducidos de los grupos, si se conocen
  ages_in <- reactive({
    if (!isTRUE(input$know_ages)) return(NULL)
    req(input$pct_calf, input$pct_juv)
    validate(need(input$pct_calf + input$pct_juv < 100, "Chulengos + añales deben sumar menos de 100 %."))
    c(calf = input$pct_calf, yearling = input$pct_juv, adult = 100 - input$pct_calf - input$pct_juv) / 100
  })
  groups_in <- reactive({
    if (!isTRUE(input$know_groups)) return(NULL)
    req(input$g_fam, input$g_fam_size, input$g_male_animals, input$g_solo)
    N0 <- N0_val()
    # chulengos: los indicados o, si no, los de la estructura estable
    pc <- if (!is.null(ages_in())) ages_in()[["calf"]] else {
      st <- stable_structure(base_p(N0)); (st$f[1] + st$m[1]) / N0 }
    sex_from_groups(N0, pc * N0, input$g_fam, input$g_fam_size, input$g_male_animals, input$g_solo)
  })
  # Estructura que usará la simulación: con los valores ingresados en todas las
  # pestañas o, si alguno no es válido, con los valores por defecto
  struct_p <- reactive({
    p <- tryCatch(params(), error = function(e) NULL)
    if (!is.null(p)) return(p)
    p <- base_p(N0_val())
    p$init_classes <- ages_in()
    g <- groups_in(); if (!is.null(g) && is.finite(g$ratio) && g$females > 0) p$init_sex_ratio <- g$ratio
    p
  })
  output$struct_info <- renderUI({
    p <- struct_p(); st <- initial_structure(p); N0 <- p$N0; A <- length(st$f)
    n <- c(st$f[1] + st$m[1], st$f[2] + st$m[2], sum(st$f[3:A]), sum(st$m[3:A]))
    lab <- c("Chulengos", "Añales", "Hembras adultas", "Machos adultos")
    filas <- paste0("<tr><td>", lab, "</td><td style='text-align:right'>", fmtn(n),
                    "</td><td style='text-align:right'>", round(100 * n / N0), " %</td></tr>", collapse = "")
    ratio <- sum(st$m[-1]) / sum(st$f[-1])
    titulo <- if (is.null(p$init_classes) && is.null(p$init_sex_ratio))
      "<b>Composición inicial supuesta.</b>"
    else paste0("<b>Composición inicial.</b> Edades: ",
                if (is.null(p$init_classes)) "composición estable según la supervivencia y la reproducción ingresadas" else "las indicadas",
                ". Sexos: ", if (is.null(p$init_sex_ratio)) "composición estable" else "deducidos de los grupos", ".")
    extra <- ""
    g <- groups_in()
    if (!is.null(g)) {
      tot <- g$in_family + input$g_male_animals + input$g_solo
      extra <- paste0("<br>Machos = grupos familiares + animales en grupos de machos + solos = <b>", fmtn(g$males),
                      "</b>. Hembras = no-chulengos − machos = <b>", fmtn(g$females), "</b>.")
      chk <- c()
      if (abs(tot - N0) > 0.1 * N0) chk <- c(chk, sprintf("grupos y solos suman %s animales, no %s", fmtn(tot), fmtn(N0)))
      if (g$females > 0 && abs(g$females_by_size - g$females) > 0.15 * g$females)
        chk <- c(chk, sprintf("según el tamaño de los grupos familiares habría %s hembras", fmtn(g$females_by_size)))
      if (length(chk)) extra <- paste0(extra, "<br><span class='aviso'>Revisar: ", paste(chk, collapse = "; "), ".</span>")
    }
    helpText(HTML(paste0(titulo, "<table style='width:100%; margin:4px 0'>", filas, "</table>",
      "Machos por hembra (sin contar chulengos): <b>", fx(ratio), "</b>", extra)))
  })

  # 1.3 Capacidad de carga: ingresada o calculada con un balance forrajero (guanacos por km²)
  bal_K <- reactive({
    req(input$bal_ppna, input$bal_grass, input$bal_use, input$bal_intake, !is.null(input$bal_sheep))
    oferta <- input$bal_ppna * 1000 * input$bal_grass / 100 * input$bal_use / 100   # kg MS por km² por año
    ovejas <- input$bal_sheep * 100 * 500                                            # kg MS por km² por año
    list(oferta = oferta, ovejas = ovejas, K = max(0, (oferta - ovejas) / input$bal_intake))
  })
  K_dens_val <- reactive({
    if (identical(input$K_method, "bal")) bal_K()$K else { req(input$K_density); input$K_density }
  })
  output$K_info <- renderUI({
    req(input$area_km2); N0 <- N0_val(); kd <- K_dens_val(); K <- kd * input$area_km2
    txt <- sprintf("= %s guanacos en el área. Hoy hay %s (%.0f %% de la capacidad de carga).", fmtn(K), fmtn(N0), 100 * N0 / max(K, 1))
    if (identical(input$K_method, "bal")) {
      b <- bal_K()
      txt <- paste0(sprintf("<b>K = %s guanacos por km²</b> ", fx(kd, 1)), txt,
                    sprintf(" Forraje consumible: %s kg MS/km²/año; ovejas: %s; queda para guanacos: %s.",
                            fmtn(b$oferta), fmtn(b$ovejas), fmtn(max(0, b$oferta - b$ovejas))))
      if (b$K < 0.5) txt <- paste0(txt, " <span class='aviso'>Con esta carga ovina casi no queda forraje para guanacos.</span>")
    }
    helpText(HTML(txt))
  })

  # ===================== 2. Supervivencia: pumas =====================
  diet_in <- reactive({
    req(input$diet_guanaco_pct, input$diet_sheep_pct)
    validate(need(input$diet_guanaco_pct + input$diet_sheep_pct <= 100,
                  "Guanacos + ovejas no pueden superar el 100 % de la dieta del puma."))
    c(guanaco = input$diet_guanaco_pct, sheep = input$diet_sheep_pct,
      wild = 100 - input$diet_guanaco_pct - input$diet_sheep_pct) / 100
  })
  # Porcentaje de guanacos que mueren por pumas por año según cuántos guanacos haya:
  # con los pumas de hoy y con los pumas ya ajustados a la nueva abundancia
  puma_curve <- reactive({
    req(input$puma_density, input$area_km2)
    p <- modifyList(d, list(N0 = N0_val(), area_km2 = input$area_km2))
    p$puma_diet <- diet_in()
    P0 <- input$puma_density * input$area_km2 / 100
    k0 <- input$kills_per_puma_mean * input$prop_guanaco_mean
    x <- seq(0.1, 1.5, by = 0.02); N <- x * p$N0
    now <- vapply(N, function(n) P0 * k0 * puma_functional(n, p) / n, 0)
    adj <- vapply(N, function(n) puma_expected_kills(n, p, P0, k0) / n, 0)
    list(x = x, now = 100 * now, adj = 100 * adj, p = p, P0 = P0, k0 = k0)
  })
  output$puma_plot <- renderPlot({
    cv <- puma_curve()
    par(mar = c(4, 4.2, 1.5, 0.5), cex = 0.85)
    plot(100 * cv$x, cv$now, type = "l", lwd = 2, col = "#c0504d", ylim = c(0, max(cv$now, cv$adj, 1) * 1.05),
         xlab = "Guanacos (% de los actuales)", ylab = "% muerto por pumas por año", las = 1)
    lines(100 * cv$x, cv$adj, lwd = 2, col = "#2c6aa0")
    abline(v = 100, lty = 3, col = "grey50")
    legend("topright", c("enseguida (mismos pumas)", "con los pumas ya ajustados"),
           col = c("#c0504d", "#2c6aa0"), lwd = 2, bty = "n", cex = 0.9)
  })
  output$puma_resp_info <- renderUI({
    cv <- puma_curve(); p <- cv$p; N <- p$N0 / 2
    now <- cv$P0 * cv$k0 * puma_functional(N, p); Pt <- puma_target(N, p, cv$P0)
    adj <- Pt * cv$k0 * puma_functional(N, p)
    # años hasta recorrer la mitad del camino hacia el nuevo equilibrio de los pumas
    P <- cv$P0; yrs <- 0
    if (cv$P0 > 0 && abs(Pt - cv$P0) > 1e-9) while (abs(P - cv$P0) < abs(Pt - cv$P0) / 2 && yrs < 100) {
      P <- P * exp(p$puma_r * (1 - P / Pt)); yrs <- yrs + 1 }
    ayuda(sprintf("Con la mitad de guanacos: mortalidad por pumas %.1f %% al principio (hoy %.1f %%) y %.1f %% cuando los pumas bajan a %.1f (mitad del ajuste en ~%d años).",
                  100 * now / N, 100 * cv$P0 * cv$k0 / p$N0, 100 * adj / N, Pt, yrs))
  })

  # ===================== 4. Clima =====================
  # Las opciones de frecuencia fijan la probabilidad anual de un año extremo
  observeEvent(input$bad_years,
    updateSliderInput(session, "cat_prob_mean", value = bad_years_p[[input$bad_years]]), ignoreInit = TRUE)

  # ===================== 5. Remoción =====================
  # 5.1 CV del conteo: dado, o a partir del intervalo de confianza del 95 %
  # (lognormal: σ = (ln U - ln L) / (2 x 1,96); CV = sqrt(exp(σ²) - 1))
  obs_cv_in <- reactive({
    if (identical(input$prec_mode, "cv")) { req(input$cv_pct); return(input$cv_pct / 100) }
    req(input$ci_low, input$ci_high)
    validate(need(input$ci_low > 0 && input$ci_high > input$ci_low,
                  "El límite superior del intervalo debe ser mayor que el inferior (y ambos mayores que 0)."))
    sl <- (log(input$ci_high) - log(input$ci_low)) / (2 * qnorm(0.975))
    sqrt(exp(sl^2) - 1)
  })
  # 5.3 Parte del cupo de cada clase elegida (se normaliza a 1)
  sel_in <- reactive({
    validate(need(length(input$eligible) > 0, "Elegí al menos una clase para remover (5.3)."))
    elig <- names(class_labels) %in% input$eligible
    v <- c(calf = input$sel_calf, yearling = input$sel_yearling,
           adult_female = input$sel_af, adult_male = input$sel_am) * elig
    validate(need(sum(v) > 0, "Las partes del cupo de las clases elegidas suman 0: subí alguna en 5.3."))
    v / sum(v)
  })
  # 5.4 Qué porcentaje de la población es el cupo de este año
  output$quota_info <- renderUI({
    p <- tryCatch(params(), error = function(e) NULL); req(p)
    ayuda(sprintf("= %s %% de la población estimada hoy (%s guanacos). Este año se remueve exactamente ese número.",
                  fx(100 * p$cupo_n / p$N0, 1), fmtn(p$N0)))
  })

  # ===================== Parámetros del modelo =====================
  # Las DE (incertidumbre de cada tasa) vienen de default_params()
  params <- reactive({
    p <- d
    for (nm in names(d)) {
      if (is.list(d[[nm]]) && !is.null(d[[nm]]$mean)) {
        mi <- input[[paste0(nm, "_mean")]]
        p[[nm]] <- list(mean = if (is.null(mi)) d[[nm]]$mean else mi, sd = d[[nm]]$sd)
      } else if (!is.null(input[[nm]])) {
        p[[nm]] <- input[[nm]]
      }
    }
    # 1. Población
    p$N0 <- N0_val()
    p$init_classes <- ages_in()
    g <- groups_in()
    if (!is.null(g)) {
      validate(need(is.finite(g$ratio) && g$females > 0,
        "Con esos números de grupos y solos no quedan hembras: revisá el bloque 1.2."))
      p$init_sex_ratio <- g$ratio
    }
    p$K_density <- K_dens_val()
    validate(need(p$K_density >= 0.1, "La capacidad de carga es casi nula: revisá el balance forrajero (1.3)."))
    # 2. Supervivencia
    if (isTRUE(input$male_same) || is.null(input$male_same)) p$s_adult_male_bg <- list(mean = NA, sd = 0)
    np <- input$puma_density * input$area_km2 / 100
    p$pumas       <- list(mean = np, sd = 0.3 * np)   # CV 30 %, típico de las estimaciones de densidad
    p$puma_diet   <- diet_in()
    p$fence_juv   <- list(mean = input$fence_juv_pct / 100, sd = d$fence_juv$sd)
    p$fence_adult <- list(mean = input$fence_adult_pct / 100, sd = d$fence_adult$sd)
    p$road        <- list(mean = input$road_pct / 100, sd = d$road$sd)
    p$poach       <- list(mean = input$poach_pct / 100, sd = d$poach$sd)
    # 5. Remoción
    p$obs_cv <- obs_cv_in()
    p$monitor_interval <- as.integer(input$monitor_interval)
    p$sel <- sel_in()
    req(!is.null(input$cupo_n), !is.na(input$cupo_n))
    validate(need(input$cupo_n >= 0, "El cupo no puede ser negativo."))
    validate(need(input$cupo_n < p$N0, "El cupo debe ser menor que la población estimada."))
    p <- set_quota(p, input$cupo_n)
    p$K_half <- K_half_for(p)   # con las tasas medias (pestaña Chequeo)
    p
  })

  # ===================== Simulación =====================
  # Cuatro conjuntos de futuros con la misma semilla: con y sin remoción, con
  # tasas inciertas y con tasas conocidas (todas las DE en 0, salvo la severidad de
  # cada catástrofe, que es variación entre años y no incertidumbre).
  sims <- eventReactive(input$run, {
    p <- params()
    withProgress(message = "Simulando...", value = 0, {
      tryCatch({
        incProgress(0.05, detail = "con remoción (tasas inciertas)")
        con <- simulate_guanaco(p)
        incProgress(0.25, detail = "sin remoción (tasas inciertas)")
        sin <- simulate_guanaco(set_quota(p, 0))
        pk <- p; for (nm in names(pk)) if (is.list(pk[[nm]]) && !is.null(pk[[nm]]$sd) && nm != "cat_severity") pk[[nm]]$sd <- 0
        pk$require_viable <- FALSE
        incProgress(0.25, detail = "con remoción (tasas conocidas)")
        con_k <- simulate_guanaco(pk)
        incProgress(0.25, detail = "sin remoción (tasas conocidas)")
        sin_k <- simulate_guanaco(set_quota(pk, 0))
        list(con = con, sin = sin, con_k = con_k, sin_k = sin_k)
      }, error = function(e) {
        showNotification(conditionMessage(e), type = "error", duration = NULL); NULL
      })
    })
  })

  # ===================== Resultados =====================
  risk <- function(r) mean(collapse_flags(r))   # riesgo de colapso
  # fracción de sorteos de tasas descartados (la población no persistiría en N0)
  discarded <- function(r) if (is.null(r$draws) || anyNA(r$draws)) 0 else 1 - length(r$draws) / sum(r$draws)
  # futuros que empiezan inviables (no se encontró una combinación compatible)
  in_trap <- function(r) mean(!is.finite(r$collapse_thr) | r$collapse_thr >= r$N[, 1])
  # costo en abundancia: N final con remoción / N final sin remoción, mismos futuros (mediana)
  abund_ratio <- function(rc, r0) { L <- ncol(rc$N); median(rc$N[, L] / pmax(1, r0$N[, L])) }
  thr_med <- function(r) { x <- r$collapse_thr[is.finite(r$collapse_thr)]; if (length(x)) median(x) else NA }
  # cumplimiento del cupo (vacío si se cumplió prácticamente entero)
  fill_txt <- function(r) {
    f <- quota_fill(r)
    if (is.na(f) || f >= 0.995) return("")
    bc <- quota_by_class(r)
    paste0(" (<b>", round(100 * f), " % del cupo</b>; el faltante es sobre todo de ",
           tolower(bc$clase[which.max(bc$faltante_anual)]), ")")
  }

  output$headline <- renderUI({
    s <- sims(); req(s)
    rc <- risk(s$con); rs <- risk(s$sin)
    caused <- mean(collapse_flags(s$con) & !collapse_flags(s$sin))
    pct <- function(x) paste0(round(100 * x), " %")
    L <- ncol(s$con$N); tm <- thr_med(s$sin); area <- s$con$params$area_km2
    sexr <- median(s$con$adult_m[, L] / pmax(1, s$con$adult_f[, L]))
    div(class = "resultado",
      HTML(paste0(
        "Riesgo de colapso en ", L - 1, " años (caer por debajo del umbral de la trampa del puma):<br>",
        "<b>", pct(rc), "</b> con remoción &nbsp;·&nbsp; <b>", pct(rs), "</b> sin remoción ",
        "&nbsp;→&nbsp; <b>riesgo adicional: ", sprintf("%+d", round(100 * (rc - rs))), " puntos</b><br>",
        "En <b>", round(100 * caused), " de cada 100 futuros</b> la población colapsa solo por la remoción ",
        "(los mismos años, pumas y conteos, con y sin remoción)<br>",
        "Umbral de colapso: <b>", fmtn(tm), " guanacos</b> (", fx(tm / area, 1), " por km²; mediana de los futuros). ",
        "Por debajo, los pumas (que también comen ovejas y presas silvestres) hacen declinar la población aun sin remoción.<br>",
        "Costo en abundancia: al final, la población con remoción es <b>", pct(abund_ratio(s$con, s$sin)),
        "</b> de la que habría sin remoción (mediana de los futuros)<br>",
        "Remoción legal media: <b>", round(mean(s$con$harvest)), " guanacos por año</b>", fill_txt(s$con), "<br>",
        "Si conociéramos exactamente las tasas (valores medios): <b>", pct(risk(s$con_k)), "</b> con remoción, <b>",
        pct(risk(s$sin_k)), "</b> sin remoción. La diferencia con lo anterior es el riesgo que se debe a lo que no sabemos.",
        if (in_trap(s$sin_k) > 0) " <span class='aviso'>Con las tasas medias, la población no podría persistir hoy ni sin remoción.</span>" else "",
        "<br>",
        "Se descartaron <b>", round(100 * discarded(s$sin)), " de cada 100</b> combinaciones de tasas sorteadas: con ellas la población ",
        "no podría persistir hoy ni sin remoción. Los resultados usan solo combinaciones compatibles con la población actual.",
        if (in_trap(s$sin) > 0) paste0(" <span class='aviso'>En ", round(100 * in_trap(s$sin)),
                                       " de cada 100 futuros no se encontró una combinación compatible.</span>") else "",
        "<br>",
        "Población al final (mediana): <b>", round(median(s$con$N[, L])), "</b> con remoción, ",
        "<b>", round(median(s$sin$N[, L])), "</b> sin remoción<br>",
        "Machos por cada hembra adulta al final: <b>", fx(sexr), "</b><br>",
        "Pumas en el área en el último año (mediana): <b>", fx(median(s$con$pumas[, L - 1], na.rm = TRUE), 1),
        "</b> con remoción, <b>", fx(median(s$sin$pumas[, L - 1], na.rm = TRUE), 1),
        "</b> sin remoción (hoy: ", fx(s$con$params$pumas$mean, 1), ")<br>",
        "Grupos familiares que pierden su macho territorial: <b>", pct(mean(s$con$disrupted)),
        " por año</b>; machos solteros al final (mediana): <b>", round(median(s$con$bach_m[, L])),
        "</b> con remoción, <b>", round(median(s$sin$bach_m[, L])), "</b> sin remoción"
      )))
  })

  output$traj <- renderPlot({
    s <- sims(); req(s)
    band <- function(r, label) {
      N <- r$N
      data.frame(year = 0:(ncol(N) - 1), lo = apply(N, 2, quantile, 0.05),
                 med = apply(N, 2, median), hi = apply(N, 2, quantile, 0.95), escenario = label)
    }
    df <- rbind(band(s$sin, "Sin remoción"), band(s$con, "Con remoción"))
    df$escenario <- factor(df$escenario, c("Sin remoción", "Con remoción"))
    ggplot(df, aes(year, med, colour = escenario, fill = escenario)) +
      geom_ribbon(aes(ymin = lo, ymax = hi), alpha = 0.15, colour = NA) +
      geom_line(linewidth = 1.1) +
      geom_hline(yintercept = thr_med(s$sin), linetype = "dotted") +
      scale_colour_manual(values = c("Sin remoción" = "grey40", "Con remoción" = "#2c6aa0")) +
      scale_fill_manual(values = c("Sin remoción" = "grey40", "Con remoción" = "#2c6aa0")) +
      labs(x = "Año", y = "Guanacos", colour = NULL, fill = NULL,
           title = "Población proyectada (línea: mediana; banda: 90 % de las proyecciones)",
           caption = "Línea punteada: umbral de colapso (trampa del puma; mediana de los futuros)") +
      theme_minimal(base_size = 13) + theme(legend.position = "top")
  })

  # Lo que vería el conteo de grupos en el primer y el último año con conteo
  output$survey_head <- renderUI({
    s <- sims(); req(s)
    h4("Lo que vería el conteo previo a la remoción (mediana de las simulaciones)")
  })
  output$survey_table <- renderTable({
    s <- sims(); req(s); sv <- s$con$survey
    yrs <- which(colSums(!is.na(sv[, , "N_hat"])) > 0); req(length(yrs) > 0)
    first <- yrs[1]; last <- yrs[length(yrs)]
    med <- function(k, y) median(sv[, y, k], na.rm = TRUE)
    rows <- c(N_hat = "Guanacos estimados", calves_hat = "Chulengos", fam_groups_hat = "Grupos familiares",
              fam_size = "Animales por grupo familiar", bach_groups_hat = "Grupos de machos",
              solo_hat = "Machos solos", sexratio_hat = "Machos por hembra (inferido de los grupos)",
              sexratio_true = "Machos por hembra (real)",
              calves_per_female_hat = "Chulengos por hembra (inferido)", calves_per_female_true = "Chulengos por hembra (real)")
    fmt <- function(x, k) if (k %in% c("fam_size", "sexratio_hat", "sexratio_true", "calves_per_female_hat", "calves_per_female_true"))
      fx(x) else fmtn(x)
    data.frame(Medida = unname(rows),
               a = vapply(names(rows), function(k) fmt(med(k, first), k), ""),
               b = vapply(names(rows), function(k) fmt(med(k, last), k), ""),
               check.names = FALSE) |>
      setNames(c("Medida", paste("Conteo del año", first), paste("Conteo del año", last)))
  })

  # ===================== Comparaciones: escenarios guardados =====================
  scenarios <- reactiveVal(list())
  scn_known <- reactiveVal(character(0))   # escenarios ya mostrados (los nuevos aparecen marcados)

  sel_lab <- function(sel) {
    v <- sel[sel > 0]; v <- v / sum(v)
    paste0(tolower(class_labels[names(v)]), " ", round(100 * v), " %", collapse = ", ")
  }
  # Valores de un escenario, en el orden de las pestañas de entrada
  scn_settings <- function(p) {
    sm <- if (is.null(p$s_adult_male_bg) || is.na(p$s_adult_male_bg$mean)) "igual a las hembras" else fx(p$s_adult_male_bg$mean, 3)
    c("Guanacos hoy (N)" = fmtn(p$N0), "Superficie (km²)" = fmtn(p$area_km2),
      "Capacidad de carga (guanacos por km²)" = fx(p$K_density, 1),
      "Supervivencia de fondo: chulengos" = fx(p$s_calf_bg$mean), "Supervivencia de fondo: añales" = fx(p$s_yearling_bg$mean),
      "Supervivencia de fondo: adultos" = fx(p$s_adult_bg$mean, 3), "Supervivencia de fondo: machos adultos" = sm,
      "Pumas por cada 100 km²" = fx(100 * p$pumas$mean / p$area_km2), "Presas por puma por año" = fmtn(p$kills_per_puma$mean),
      "Fracción de guanacos entre las presas" = fx(p$prop_guanaco$mean),
      "Fracción de chulengos entre los guanacos cazados" = fx(p$prop_calf_kills$mean),
      "Dieta del puma: guanaco / oveja" = paste0(round(100 * p$puma_diet[["guanaco"]]), " % / ", round(100 * p$puma_diet[["sheep"]]), " %"),
      "Alambrados: chulengos y añales / adultos" = paste0(fx(100 * p$fence_juv$mean, 1), " % / ", fx(100 * p$fence_adult$mean), " %"),
      "Rutas" = paste0(fx(100 * p$road$mean, 1), " %"), "Caza furtiva" = paste0(fx(100 * p$poach$mean, 1), " %"),
      "Chulengos por hembra por año" = fx(p$fec$mean), "Edad de las hembras al primer chulengo" = as.character(p$age_first_calf),
      "Máximo de hembras por macho" = as.character(p$females_per_male),
      "Variación entre años (1 = Tierra del Fuego)" = fx(p$env_scale, 1), "Rachas de años parecidos" = fx(p$env_rho),
      "Años extremos: probabilidad / severidad" = paste0(fx(p$cat_prob$mean), " / ", fx(p$cat_severity$mean)),
      "Vulnerabilidad extra de los chulengos" = fx(p$cat_calf_mult, 1),
      "Conteo: CV / frecuencia" = paste0(round(100 * p$obs_cv), " % / cada ", p$monitor_interval, if (p$monitor_interval == 1) " año" else " años"),
      "Temporada" = paste0(season_lab[[p$harvest_season]],
                           if (p$harvest_season %in% c("spring", "summer")) paste0(" (", unit_lab[[p$harvest_unit]], ")") else ""),
      "Composición" = sel_lab(p$sel),
      "Cupo del primer año" = paste0(fmtn(p$cupo_n), " (", fx(100 * p$cupo_n / p$N0, 1), " % de N)"),
      "Horizonte (años)" = as.character(p$years), "Simulaciones" = as.character(p$n_sims), "Semilla" = as.character(p$seed))
  }
  # Resultados de un escenario; el IC 95 % del riesgo adicional usa las diferencias pareadas
  scn_summary <- function(s) {
    con <- s$con; sin <- s$sin; L <- ncol(con$N)
    dh <- collapse_flags(con); d0 <- collapse_flags(sin); dd <- as.numeric(dh) - as.numeric(d0); se <- sd(dd) / sqrt(length(dd))
    list(risk = mean(dh), risk0 = mean(d0), extra = mean(dd), lo = mean(dd) - 1.96 * se, hi = mean(dd) + 1.96 * se,
         caused = mean(dh & !d0), ab = abund_ratio(con, sin), yield = mean(con$harvest), fill = quota_fill(con),
         Nfin = median(con$N[, L]), sexr = median(con$adult_m[, L] / pmax(1, con$adult_f[, L])),
         risk_k = risk(s$con_k), risk0_k = risk(s$sin_k), trap = in_trap(sin), discarded = discarded(sin), years = L - 1)
  }
  scn_traj <- function(s) {
    band <- function(r, lab) { q <- apply(r$N, 2, quantile, c(0.1, 0.5, 0.9), na.rm = TRUE)
      data.frame(anio = seq_len(ncol(r$N)) - 1, lo = q[1, ], med = q[2, ], hi = q[3, ], tipo = lab) }
    rbind(band(s$con, "con remoción"), band(s$sin, "sin remoción"))
  }
  observeEvent(input$scn_save, {
    s <- tryCatch(sims(), error = function(e) NULL)
    if (is.null(s)) { showNotification("Primero simulá (botón Simular) y después guardá el escenario.", type = "warning"); return() }
    sc <- scenarios(); nm <- trimws(input$scn_name); if (!nzchar(nm)) nm <- paste("Escenario", length(sc) + 1)
    if (nm %in% names(sc)) nm <- paste0(nm, " (", length(sc) + 1, ")")
    sc[[nm]] <- list(settings = scn_settings(s$con$params), res = scn_summary(s), traj = scn_traj(s))
    scenarios(sc); updateTextInput(session, "scn_name", value = "")
    showNotification(paste0("Escenario guardado: «", nm, "». Comparalo en la pestaña Comparaciones."), type = "message")
  })
  output$scn_pick <- renderUI({
    sc <- scenarios()
    if (!length(sc)) return(div(class = "aviso", "Todavía no hay escenarios guardados."))
    prev <- isolate(input$scn_sel); known <- isolate(scn_known()); nm <- names(sc)
    sel <- c(intersect(prev, nm), setdiff(nm, known)); scn_known(nm)
    checkboxGroupInput("scn_sel", "Escenarios a comparar", choices = nm, selected = sel)
  })
  observeEvent(input$scn_del, {
    req(input$scn_sel); sc <- scenarios(); sc[input$scn_sel] <- NULL; scenarios(sc)
  })
  scn_chosen <- reactive({
    sc <- scenarios(); req(length(sc), length(input$scn_sel))
    out <- sc[intersect(input$scn_sel, names(sc))]; req(length(out) > 0); out
  })
  output$scn_note <- renderUI({
    sc <- scn_chosen(); st <- sapply(sc, `[[`, "settings")
    same <- function(k) length(unique(st[k, ])) == 1
    if (length(sc) > 1 && !(same("Semilla") && same("Simulaciones")))
      div(class = "aviso", "Los escenarios usan distinta semilla o número de simulaciones: no comparten los mismos futuros, ",
          "así que parte de las diferencias se debe al azar de la simulación.")
  })
  scn_diff_df <- function(sc, only_diff = TRUE) {
    st <- sapply(sc, `[[`, "settings"); if (is.null(dim(st))) st <- matrix(st, ncol = 1, dimnames = list(names(sc[[1]]$settings), names(sc)))
    keep <- if (only_diff && ncol(st) > 1) apply(st, 1, function(r) length(unique(r)) > 1) else rep(TRUE, nrow(st))
    data.frame(Valor = rownames(st)[keep], st[keep, , drop = FALSE], check.names = FALSE, row.names = NULL)
  }
  output$scn_diff <- renderTable({
    sc <- scn_chosen(); df <- scn_diff_df(sc)
    validate(need(nrow(df) > 0 || length(sc) == 1, "Los escenarios elegidos tienen los mismos valores."))
    df
  })
  scn_res_df <- function(sc) {
    r <- lapply(sc, `[[`, "res")
    g <- function(k) vapply(r, function(x) x[[k]], numeric(1))
    data.frame(Escenario = names(sc),
      `Riesgo de colapso` = paste0(round(100 * g("risk")), " %"),
      `Sin remoción` = paste0(round(100 * g("risk0")), " %"),
      `Riesgo adicional (IC 95 %)` = sprintf("%+d (%+d a %+d)", round(100 * g("extra")), round(100 * g("lo")), round(100 * g("hi"))),
      `Colapsos solo por la remoción` = paste0(round(100 * g("caused")), " de 100"),
      `Abundancia final (% de sin remoción)` = paste0(round(100 * g("ab")), " %"),
      `Remoción media por año` = fmtn(g("yield")),
      `Cupo cumplido` = ifelse(is.na(g("fill")), "—", paste0(round(100 * g("fill")), " %")),
      `Población final (mediana)` = fmtn(g("Nfin")),
      `Machos por hembra al final` = fx(g("sexr")),
      `Riesgo con tasas conocidas` = paste0(round(100 * g("risk_k")), " %"),
      check.names = FALSE, row.names = NULL)
  }
  output$scn_table <- renderTable({ scn_res_df(scn_chosen()) })
  output$scn_traj <- renderPlot({
    sc <- scn_chosen()
    df <- do.call(rbind, lapply(names(sc), function(n) cbind(sc[[n]]$traj, escenario = n)))
    df$escenario <- factor(df$escenario, names(sc))
    con <- df[df$tipo == "con remoción", ]; sin <- df[df$tipo == "sin remoción", ]
    ggplot() +
      geom_ribbon(data = con, aes(anio, ymin = lo, ymax = hi, fill = escenario), alpha = 0.12) +
      geom_line(data = sin, aes(anio, med, colour = escenario), linetype = "dashed", linewidth = 0.6) +
      geom_line(data = con, aes(anio, med, colour = escenario), linewidth = 1.1) +
      labs(x = "Años", y = "Guanacos (mediana y 80 % central)", colour = NULL, fill = NULL,
           title = "Población con remoción (línea llena) y sin remoción (línea punteada)") +
      theme_minimal(base_size = 13) + theme(legend.position = "top")
  })
  output$scn_risk <- renderPlot({
    sc <- scn_chosen(); r <- lapply(sc, `[[`, "res")
    df <- data.frame(escenario = factor(rep(names(sc), 2), names(sc)),
                     tipo = factor(rep(c("sin remoción", "con remoción"), each = length(sc)), c("sin remoción", "con remoción")),
                     riesgo = 100 * c(vapply(r, `[[`, 0, "risk0"), vapply(r, `[[`, 0, "risk")))
    ggplot(df, aes(escenario, riesgo, fill = tipo)) + geom_col(position = position_dodge(0.75), width = 0.7) +
      geom_text(aes(label = paste0(round(riesgo), " %")), position = position_dodge(0.75), vjust = -0.4, size = 3.6) +
      scale_fill_manual(values = c("sin remoción" = "grey65", "con remoción" = "#2c6aa0"), name = NULL) +
      scale_y_continuous(limits = c(0, 105)) +
      labs(x = NULL, y = "Riesgo de colapso (%)") + theme_minimal(base_size = 13) + theme(legend.position = "top")
  })
  output$scn_csv <- downloadHandler(
    filename = function() paste0("escenarios_guanaco_", format(Sys.Date()), ".csv"),
    content = function(file) {
      sc <- scn_chosen(); a <- scn_diff_df(sc, only_diff = FALSE); b <- scn_res_df(sc)
      bt <- data.frame(Valor = names(b)[-1], t(as.matrix(b[, -1])), check.names = FALSE, row.names = NULL); names(bt) <- names(a)
      write.csv(rbind(a, data.frame(Valor = "— Resultados —", matrix("", 1, ncol(a) - 1, dimnames = list(NULL, names(a)[-1])), check.names = FALSE), bt),
                file, row.names = FALSE, fileEncoding = "UTF-8")
    })

  # ===================== Sensibilidad =====================
  sens_leer <- function(f) { f <- file.path("sensibilidad", f); if (file.exists(f)) read.csv(f, stringsAsFactors = FALSE) else NULL }
  sens_loc <- sens_leer("sens_local.csv"); sens_glo <- sens_leer("sens_global_prcc.csv"); sens_rg <- sens_leer("sens_rangos.csv")
  sens_unid <- c(riesgo_adic = "puntos", N_fin_sin = "guanacos", umbral = "guanacos")
  sens_esc  <- c(riesgo_adic = 100, N_fin_sin = 1, umbral = 1)
  # diferencias con la base en el mínimo y el máximo de cada parámetro, ordenadas por efecto
  sens_tab <- reactive({
    req(sens_loc); v <- input$sens_var
    base <- sens_loc[sens_loc$parametro == "base", v]
    d <- sens_loc[sens_loc$parametro != "base", ]
    lo <- d[d$nivel == "min", ]; hi <- d[d$nivel == "max", ]
    t <- data.frame(etiqueta = lo$etiqueta, lo = (lo[[v]] - base) * sens_esc[[v]],
                    hi = (hi[[v]][match(lo$parametro, hi$parametro)] - base) * sens_esc[[v]])
    t$ef <- pmax(abs(t$lo), abs(t$hi), na.rm = TRUE)
    list(t = t[order(t$ef), ], base = base * sens_esc[[v]], v = v)
  })
  output$sens_tornado <- renderPlot({
    s <- sens_tab(); t <- tail(s$t, 15); n <- nrow(t)
    par(mar = c(4.5, 22, 3.5, 1), cex = 1.05)
    plot(NA, xlim = range(c(t$lo, t$hi, 0), na.rm = TRUE), ylim = c(0.5, n + 0.5), yaxt = "n", bty = "n",
         xlab = paste0("Cambio respecto de los valores por defecto (", sens_unid[[s$v]], ")"), ylab = "")
    abline(v = 0, col = cG)
    rect(pmin(0, t$lo), 1:n + 0.02, pmax(0, t$lo), 1:n + 0.38, col = "#85B7EB", border = NA)   # mínimo arriba
    rect(pmin(0, t$hi), 1:n - 0.38, pmax(0, t$hi), 1:n - 0.02, col = "#D85A30", border = NA)   # máximo abajo
    axis(2, at = 1:n, labels = t$etiqueta, las = 1, tick = FALSE, cex.axis = 1)
    legend("top", c("parámetro en su mínimo", "parámetro en su máximo"), fill = c("#85B7EB", "#D85A30"), border = NA, bty = "n",
           horiz = TRUE, inset = c(0, -0.06), xpd = TRUE)
  })
  output$sens_info <- renderUI({
    if (is.null(sens_loc)) return(helpText("Todavía no hay resultados: corré sensitivityAnalysis/sensibilidad.R y copiá los CSV a la carpeta sensibilidad/."))
    s <- sens_tab(); top <- rev(tail(s$t$etiqueta, 3))
    ayuda(sprintf("Con los valores por defecto, el resultado es %s %s. Los tres parámetros que más lo mueven: %s.%s",
                  if (s$v == "riesgo_adic") formatC(s$base, format = "f", digits = 1, decimal.mark = ",") else fmtn(s$base), sens_unid[[s$v]], paste(top, collapse = "; "),
                  if (s$v == "riesgo_adic") " Cambios de menos de 4,5 puntos no se distinguen del azar de la simulación." else ""))
  })
  output$sens_prcc <- renderTable({
    req(sens_glo)
    g <- sens_glo[order(-abs(sens_glo$PRCC_riesgo_adic)), ]
    setNames(g[, c("etiqueta", "PRCC_riesgo_adic", "PRCC_N_fin_sin", "PRCC_umbral")],
             c("Parámetro", "Riesgo adicional", "Población final", "Umbral de la trampa"))
  }, digits = 2)
  output$sens_rangos <- renderTable({
    req(sens_rg)
    num <- function(x) format(x, big.mark = ".", decimal.mark = ",", drop0trailing = TRUE, trim = TRUE)
    r <- sens_rg; r$min <- sapply(r$min, num); r$max <- sapply(r$max, num)
    setNames(r[, c("grupo", "etiqueta", "min", "max", "fuente")], c("Grupo", "Parámetro", "Mínimo", "Máximo", "Fuente del rango"))
  })

  # ===================== Chequeo =====================
  output$implied <- renderTable(implied_rates(params()), digits = 3)
  output$summary <- renderTable({ s <- sims(); req(s); summarise_sim(s$con) }, digits = 3)
  output$by_class <- renderTable({
    s <- sims(); req(s); b <- quota_by_class(s$con)
    data.frame(Clase = b$clase, `Cupo asignado` = round(b$cupo_asignado_anual, 1),
               Removido = round(b$cosechado_anual, 1), Faltante = round(b$faltante_anual, 1),
               `Cumplido` = ifelse(is.na(b$cumplido), "—", paste0(round(100 * b$cumplido), " %")),
               check.names = FALSE)
  })

  # ===================== Ecuaciones =====================
  # Curvas didácticas con controles propios; no usan ni cambian la simulación.
  eqpc <- function(x, dig = 1) formatC(100 * x, format = "f", digits = dig, decimal.mark = ",")
  eqn <- function(x, dig = 2) formatC(x, format = "f", digits = dig, decimal.mark = ",")
  eq_par <- function() par(mar = c(4.2, 4.4, 2.4, 0.8), cex = 0.9, las = 1)
  cB <- "#2c6aa0"; cR <- "#b03a2e"; cO <- "#d98c2b"; cG <- "grey50"

  # --- Supervivencia ---
  eq_s <- reactive({
    xb <- input$eq_xbg / 100; xa <- input$eq_xadd / 100
    hb <- -log(1 - xb); ha <- -log(1 - xa)
    ages <- 3:20
    # supervivencia anual por edad (desde los 13, la de fondo × 0,8)
    s_bg <- ifelse(ages >= 13, 0.8 * (1 - xb), 1 - xb); s_all <- s_bg * (1 - xa)
    lx <- function(sv) cumprod(c(1, sv[-length(sv)]))
    l_bg <- lx(s_bg); l_all <- lx(s_all)
    list(xb = xb, xa = xa, hb = hb, ha = ha, Sb = 1 - xb, S = (1 - xb) * (1 - xa), ages = ages,
         l_bg = l_bg, l_all = l_all, yrs_bg = sum(l_bg), yrs_all = sum(l_all))
  })
  output$eq_surv_life <- renderPlot({
    v <- eq_s(); eq_par()
    plot(v$ages, v$l_bg, type = "o", pch = 16, col = cG, ylim = c(0, 1), xlab = expression("Edad, " * a * " (años)"),
         ylab = expression("Probabilidad de seguir viva, " * l[a]), main = "Una hembra que llega a los 3 años")
    polygon(c(v$ages, rev(v$ages)), c(v$l_all, rep(0, length(v$ages))), col = adjustcolor(cR, 0.15), border = NA)
    lines(v$ages, v$l_all, type = "o", pch = 16, col = cR)
    abline(v = 12.5, lty = 3, col = cG); text(12.5, 0.04, "vejez →", pos = 4, col = cG, cex = 0.85)
    legend("topright", as.expression(list(bquote("solo fondo:  " * S[a] == .(eqn(v$Sb, 3)) * " (a < 13)"),
                                          bquote("fondo + agregada:  " * S[a] == .(eqn(v$S, 3)) * " (a < 13)"))),
           col = c(cG, cR), pch = 16, lwd = 1, bty = "n")
  })
  output$eq_surv_info <- renderUI({
    v <- eq_s(); f <- 0.67
    ayuda(sprintf(paste0("Una hembra que llega a los 3 años vive en promedio %s años reproductivos con la mortalidad de fondo y %s con ",
                         "la agregada: unos %s chulengos menos en su vida (con 0,67 por año). En una especie longeva y de reproducción ",
                         "lenta como el guanaco, el crecimiento de la población es más sensible a la supervivencia adulta que a un cambio ",
                         "de la misma proporción en la fecundidad."),
                  eqn(v$yrs_bg, 1), eqn(v$yrs_all, 1), eqn(f * (v$yrs_bg - v$yrs_all), 1)))
  })
  # --- Reproducción ---
  output$eq_rep_males <- renderPlot({
    f <- input$eq_f; m <- input$eq_fpm; x <- seq(0, 50, length.out = 400); eq_par()
    plot(x, 100 * f * pmin(1, m * x / 100), type = "l", lwd = 2, col = cB, ylim = c(0, 105),
         xlab = expression("Machos por 100 hembras, " * 100 %.% N[m] / N[f]), ylab = expression("Chulengos por 100 hembras, " * 100 %.% C / N[f]),
         main = "Nacimientos según los machos")
    abline(v = 100 / m, lty = 3, col = cG)
    text(100 / m, 8, paste0("1 macho cada ", m, " hembras"), pos = 4, cex = 0.85, col = cG)
  })
  output$eq_rep_binom <- renderPlot({
    f <- input$eq_f; k <- 0:100; eq_par()
    plot(k, dbinom(k, 100, f), type = "h", lwd = 2, col = cB, xlab = expression("Chulengos, " * C * ", con " * N[f] == 100),
         ylab = "", yaxt = "n", main = "El azar: mismas tasas, otro año")
    abline(v = 100 * f, lty = 2, col = cR)
  })
  output$eq_rep_info <- renderUI({
    f <- input$eq_f; m <- input$eq_fpm
    ayuda(sprintf(paste0("Remover machos no reduce los nacimientos mientras quede al menos 1 macho reproductor cada %d hembras: por eso ",
                         "una remoción centrada en machos cuesta mucho menos a la población que una de hembras. Por debajo de ese umbral, ",
                         "cada macho menos resta nacimientos en proporción. El azar mueve poco los nacimientos (± %s cada 100 hembras); ",
                         "lo que más los cambia son los años buenos y malos y la densidad."),
                  m, eqn(sqrt(100 * f * (1 - f)), 1)))
  })

  # --- Densodependencia ---
  # K y ψ(K) de los valores por defecto del modelo; para cada θ, K½ se ajusta para que ψ(K) no cambie (λ(K) = 1)
  eq_K <- d$K_density * d$area_km2
  eq_psiK <- 1 / (1 + (eq_K / K_half_for(d))^d$dd_theta)
  eq_d <- function(N, kh, th) 1 / (1 + (N / kh)^th)
  eq_dd <- reactive({
    th <- input$eq_theta; N <- input$eq_N
    kh <- eq_K * (eq_psiK / (1 - eq_psiK))^(1 / th)
    list(th = th, N = N, kh = kh, psi = eq_d(N, kh, th), x = seq(0, 60000, length.out = 400))
  })
  eq_marcas <- function(v) {
    abline(v = eq_K, lty = 2, col = cG); abline(v = v$N, col = cR)
    mtext(c("K", "N"), side = 3, at = c(eq_K, v$N), line = 0.1, col = c(cG, cR), cex = 0.8)
  }
  output$eq_dd_d <- renderPlot({
    v <- eq_dd(); eq_par()
    plot(v$x, eq_d(v$x, v$kh, v$th), type = "l", lwd = 2, col = cB, ylim = c(0, 1), xlab = "Guanacos (N)", ylab = "ψ(N)",
         main = "El freno", xaxt = "n")
    axis(1, at = seq(0, 60000, 10000), labels = format(seq(0, 60000, 10000), big.mark = ".", decimal.mark = ","))
    if (v$th != 1) lines(v$x, eq_d(v$x, eq_K * (eq_psiK / (1 - eq_psiK)), 1), lty = 2, col = cG)
    abline(h = 0.5, lty = 3, col = cG); eq_marcas(v); points(v$N, v$psi, pch = 16, col = cR)
    legend("topright", c(paste0("θ = ", eqn(v$th, 1)), if (v$th != 1) "θ = 1"), lty = c(1, if (v$th != 1) 2),
           lwd = c(2, 1), col = c(cB, if (v$th != 1) cG), bty = "n")
  })
  output$eq_dd_rates <- renderPlot({
    v <- eq_dd(); dd <- eq_d(v$x, v$kh, v$th); eq_par()
    plot(v$x, 0.85 * dd, type = "l", lwd = 2, col = cO, ylim = c(0, 1), xlab = "Guanacos (N)", ylab = expression(f(N) * ",  " * S[0](N)),
         main = "Lo que frena", xaxt = "n")
    axis(1, at = seq(0, 60000, 10000), labels = format(seq(0, 60000, 10000), big.mark = ".", decimal.mark = ","))
    lines(v$x, 0.67 * dd, lwd = 2, col = cB); eq_marcas(v)
    points(c(v$N, v$N), c(0.85, 0.67) * v$psi, pch = 16, col = cR)
    legend("topright", c("S₀(N): supervivencia de chulengos (S₀ = 0,85)", "f(N): fecundidad (f = 0,67)"),
           col = c(cO, cB), lwd = 2, bty = "n", cex = 0.85)
  })
  output$eq_dd_info <- renderUI({
    v <- eq_dd()
    ayuda(sprintf(paste0("Con %s guanacos (%s %% de K), ψ(N) = %s: la fecundidad es f(N) = %s chulengos por hembra (%s sin freno) ",
                         "y la supervivencia de los chulengos, S₀(N) = %s (%s sin freno). En K (%s guanacos) ambas son %s %% menores que sin freno, ",
                         "con cualquier θ: es el freno que hace λ(K) = 1. Con θ = %s, K½ = %s guanacos. ",
                         "Cuando la remoción baja N, el freno se afloja: más chulengos por hembra y más chulengos que sobreviven."),
                  fmtn(v$N), round(100 * v$N / eq_K), eqn(v$psi, 3), eqn(0.67 * v$psi), eqn(0.67), eqn(0.85 * v$psi), eqn(0.85),
                  fmtn(eq_K), round(100 * (1 - eq_psiK)), eqn(v$th, 1), fmtn(round(v$kh, -2))))
  })

  # --- Pumas ---
  eq_pm <- reactive({
    a <- 1 - input$eq_diet / 100; h <- input$eq_half / 100
    nh <- if (h >= 1) 0 else (1 - h) / (2 * h - 1)        # N_h / N0, para que g(N0/2)/g(N0) = h
    g <- function(x) if (nh == 0) rep(1, length(x)) else (x / (nh + x)) / (1 / (nh + 1))
    Pst <- function(x) pmin(2, a + (1 - a) * x)
    P <- numeric(21); P[1] <- 1; tgt <- Pst(0.5)
    for (t in 2:21) P[t] <- P[t - 1] * exp(input$eq_r * (1 - P[t - 1] / tgt))
    list(a = a, h = h, g = g, Pst = Pst, P = P, tgt = tgt)
  })
  output$eq_puma_func <- renderPlot({
    v <- eq_pm(); x <- seq(0.01, 1.5, length.out = 300); eq_par()
    plot(100 * x, 100 * v$g(x), type = "l", lwd = 2, col = cB, ylim = c(0, max(100 * v$g(x)) * 1.05),
         xlab = expression("Guanacos, " * N / N[0] * " (%)"), ylab = expression("Caza por puma, " * g(N) / g(N[0]) * " (%)"), main = "Respuesta funcional")
    abline(v = c(50, 100), lty = 3, col = cG)
  })
  output$eq_puma_num <- renderPlot({
    v <- eq_pm(); x <- seq(0, 1.5, length.out = 300); eq_par()
    plot(100 * x, 100 * v$Pst(x), type = "l", lwd = 2, col = cB, ylim = c(0, 160),
         xlab = expression("Guanacos, " * N / N[0] * " (%)"), ylab = expression("Pumas sostenidos, " * P^"*" / P[0] * " (%)"), main = "Respuesta numérica")
    abline(h = 100 * v$a, lty = 2, col = cG); abline(v = 100, lty = 3, col = cG)
    text(150, 100 * v$a, "solo con otras presas", adj = c(1, -0.6), cex = 0.85, col = cG)
  })
  output$eq_puma_time <- renderPlot({
    v <- eq_pm(); eq_par()
    plot(0:20, 100 * v$P, type = "o", pch = 16, col = cB, ylim = c(0, 105), xlab = expression("Años, " * t),
         ylab = expression("Pumas, " * P[t] / P[0] * " (%)"), main = "Si los guanacos bajaran a la mitad")
    abline(h = 100 * v$tgt, lty = 2, col = cG)
  })
  output$eq_puma_info <- renderUI({
    v <- eq_pm()
    helpText(HTML(sprintf(paste0("Con la mitad de guanacos, h<sub>P</sub> es %s veces la actual mientras siguen los mismos pumas y %s ",
                         "veces cuando los pumas ya se ajustaron a P*: cada puma caza casi lo mismo, pero entre menos guanacos. La depredación actúa al revés que el forraje: aprieta más cuantos menos ",
                         "guanacos quedan. Cuanta más oveja y otras presas en la dieta del puma, más fuerte es este efecto. Por eso, por ",
                         "debajo de cierta abundancia, la población declina aun sin remoción (la trampa del puma)."),
                  eqn(v$h / 0.5, 1), eqn(v$tgt * v$h / 0.5, 1))))
  })

  # --- Conteo ---
  eq_ct <- reactive({
    cv <- input$eq_cv / 100; sl <- sqrt(log(1 + cv^2)); z <- qnorm(input$eq_pq / 100)
    list(cv = cv, sl = sl, z = z, pr = exp(z * sl))
  })
  output$eq_count_dist <- renderPlot({
    v <- eq_ct(); x <- seq(exp(-4 * v$sl), exp(4 * v$sl), length.out = 400); y <- dlnorm(x, 0, v$sl); eq_par()
    plot(100 * x, y, type = "l", lwd = 2, col = cB, xlab = expression("Población real, " * N / hat(N) * " (%)"), ylab = "", yaxt = "n",
         main = "Qué dice un conteo")
    xs <- x[x <= v$pr]
    polygon(100 * c(xs, rev(xs)), c(dlnorm(xs, 0, v$sl), rep(0, length(xs))), col = adjustcolor(cR, 0.25), border = NA)
    abline(v = 100, lty = 2, col = cG); abline(v = 100 * v$pr, lwd = 2, col = cR)
    text(100 * v$pr, max(y) * 0.9, "estimación\nprudente", pos = 2, cex = 0.85, col = cR)
  })
  output$eq_count_cv <- renderPlot({
    v <- eq_ct(); cv <- seq(0.02, 0.6, by = 0.005); eq_par()
    plot(100 * cv, 100 * exp(v$z * sqrt(log(1 + cv^2))), type = "l", lwd = 2, col = cB, ylim = c(0, 100),
         xlab = "CV del conteo (%)", ylab = expression("Estimación prudente, " * N[p] / hat(N) * " (%)"), main = "Precisión y prudencia")
    points(100 * v$cv, 100 * v$pr, pch = 16, col = cR, cex = 1.4)
  })
  output$eq_count_info <- renderUI({
    v <- eq_ct(); pr <- function(cv) exp(v$z * sqrt(log(1 + cv^2)))
    ayuda(sprintf(paste0("Con CV %s %%, la estimación prudente es el %s %% de la estimación; con CV 10 %% sería el %s %% y con CV 40 %%, ",
                         "el %s %%. Un conteo poco preciso reduce el cupo: mejorar el relevamiento permite remover más con el mismo ",
                         "riesgo de sobreestimar la población. El percentil fija ese riesgo (%s %%)."),
                  eqn(100 * v$cv, 0), eqpc(v$pr, 0), eqpc(pr(0.10), 0), eqpc(pr(0.40), 0), input$eq_pq))
  })
}


shinyApp(ui, server)
