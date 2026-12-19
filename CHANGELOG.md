# Historial de cambios

Registro de los cambios del modelo (`guanaco_model.R`) y de la app (`app.R`). El código ya no lleva este historial; las versiones anteriores están en `_archive/`.

## 2026-12-19: SimGuana, sensibilidad y referencias (app)

- La app pasa a llamarse SimGuana ("Escenarios de manejo y riesgo").
- Nueva pestaña Sensibilidad: lee los resultados precalculados en `sensibilidad/` (generados con `sensitivityAnalysis/sensibilidad.R`): tornado local, PRCC global y rangos usados.
- Nueva pestaña Referencias: literatura completa (datos empíricos, teoría, métodos y software), con dónde se usa cada referencia. Citas breves agregadas en el texto de Ecuaciones (Holling 1959, Ricker 1954, Leslie 1948, entre otras).
- Las citas salen de las pestañas de entrada y quedan en Ecuaciones, en el recuadro "Valores de referencia".
- Corrección de referencias: "5 hembras por grupo familiar" se atribuía a Baldi et al. 2010; ahora se atribuye a Marino y Baldi 2014 (grupos de 6 guanacos de más de un año, incluido el macho). La densidad de pumas de Monte León se atribuye a Serota et al. 2025 y el consumo por oveja a Vargas y Andrade 2015 (INTA).
- Mortalidad de fondo: x_b y h_b (antes x_F y h_F). Rótulos de 2.1: chulengos (1er año), añales (2do año), adultos (desde el 3er año), (1 − x_b). Depredación por pumas pasa a 2.5.
- 5. Remoción: orden Estimación, Temporada, Cupo y Composición; 5.1 recuerda que la estimación de partida es la N₀ de 1.1 y avisa si el intervalo no la contiene.
- 5.1: el intervalo de confianza puede ser del 80, 90, 95 o 99 %; el CV se calcula con el cuantil normal del nivel elegido (antes se suponía siempre 95 %).
- Interfaz nueva: los pasos 1 a 5, Simular y Resultados en una barra, en orden y con botones Anterior / Siguiente; lo secundario (Comparaciones, Sensibilidad, Ecuaciones, Referencias, Chequeo) en el menú «Más». Los pasos de entrada muestran sus bloques en dos columnas. Columna «Tu escenario» con el resumen de lo elegido y el botón Simular; avisa si se cambiaron valores después de simular. Antes de la primera simulación, Resultados muestra solo un aviso corto. La foto del encabezado baja de 300 a 150 px de alto.

## 2026-12-11: limpieza del código (modelo R40, app R46)

- Código reorganizado en secciones que siguen las pestañas de la app, sin historial ni etiquetas de versión en los comentarios.
- Modelo: se quitan opciones que la app no usa (calibración de K en N0, otras respuestas del puma, densodependencia de Ullyett, cupos por número fijo o por clase objetivo, reglas de suspensión, caza ilegal asociada al mercado, reparto proporcional del cupo, barridos). Los resultados con la configuración de la app son idénticos (misma semilla, bit a bit).
- Modelo: las memorias de K½ y del umbral usan todos los parámetros que afectan la dinámica (antes podían devolver valores viejos si cambiaban la senescencia o `puma_on`).
- App: la composición inicial de 1.2 se calcula con los valores ingresados y la escala de densodependencia correcta (antes, con los valores por defecto y una K½ fija). Coma decimal en todas las salidas. Se quitan salidas que no se mostraban. El resumen técnico ya no incluye dos filas que siempre valían 0 (caza ilegal de mercado y años con remoción suspendida).

## Historial anterior de la app (`app.R`)

```
# =============================================================================
# VERSIÓN 2 (incertidumbre), 8 dic 2026. Deriva de la versión R20 de la app
# principal (carpeta superior), que no se modifica. Cambios:
#   - Bloque 1.5 "Capacidad de carga": la densodependencia se ancla en una
#     densidad máxima dada por el usuario, no en suponer que hoy hay equilibrio.
#   - Incertidumbre de parámetros activa (cada futuro sortea sus tasas medias).
#   - Dos resultados: con la incertidumbre sobre las tasas y con las tasas
#     tomadas como conocidas (valores medios); la diferencia muestra cuánto del
#     riesgo se debe a lo que no sabemos.
# =============================================================================
# Simulador de remoción de guanacos — interfaz Shiny
# Requiere guanaco_model.R en la misma carpeta.
# Ejecutar con: shiny::runApp("ruta/a/la/carpeta")  (o el botón "Run App" de RStudio)
#
# Organización:
#   Cinco solapas en el orden lógico del ejercicio:
#   1. Población  2. Otras causas de muerte  3. Clima  4. Remoción  5. Simular
#   En cada una, los controles principales están a la vista y los finos dentro
#   de "Más opciones". Algunos selectores simples (años extremos, calidad del
#   conteo, composición del cupo) fijan los valores de sus controles finos.
# Cada simulación se corre dos veces con la misma semilla: con la remoción
# elegida y sin remoción, para comparar contra la misma referencia.
#
# HISTORIAL DE CAMBIOS (versión anterior archivada en _archive/)
#   2026-11-25  R1: alambrados separados por edad (juveniles 0-1 año / adultos),
#               con valores por defecto del modelo (Rey et al. 2012). Antes: una
#               sola tasa de 1.6 % para todas las edades.
#   2026-11-25  R3: el resultado informa qué parte del cupo se removió y en qué
#               clase quedó el faltante; tabla por clase en Chequeo técnico;
#               columna "Cupo cumplido" al comparar cupos.
#   2026-11-26  R10: composición del cupo: se tildan las clases removibles y se
#               elige el reparto (proporciones fijas o según lo que haya). Lo
#               que una clase no alcanza queda sin remover. Nuevo botón
#               "Comparar composiciones". El preset "Todas las clases por igual"
#               (0.15/0.15/0.35/0.35 fijos) se reemplaza por remoción no selectiva.
#   2026-11-26  R5: "Diferencia entre años" pasa a ser un multiplicador de la
#               variación interanual estimada en Tierra del Fuego (1 = esa).
#               La severidad de las catástrofes vuelve a variar entre eventos
#               (es variación ambiental, no incertidumbre de parámetros).
#               Aviso de calibración al simular.
#   2026-11-28  R6: escenarios pareados (mismos años, pumas y conteos con y sin
#               remoción). Nuevo dato: en cuántos de cada 100 futuros la población
#               cae solo por la remoción (resultado y tablas de comparación).
#   2026-11-28  R8: superficie del área; pumas como densidad (por 100 km2);
#               elección de cómo responde el puma si bajan los guanacos;
#               botón "Comparar respuestas del puma".
#   2026-11-29  R9: elección de qué tasas frena la densidad (Tierra del Fuego:
#               supervivencia de crías y adultos, umbral alto; o la forma
#               anterior: crías y fecundidad, gradual).
#   2026-11-29  R7: supervivencia de los machos adultos opcional (por defecto,
#               igual que la de las hembras).
#   2026-11-29  R11: de qué grupos sale la remoción (cualquiera, solo grupos
#               familiares o solo grupos de machos), tamaño del harén y costo
#               opcional de perder el macho territorial. El resultado informa los
#               grupos familiares que pierden su macho; botón "Comparar grupos
#               de origen".
#   2026-11-29  R12: la población inicial se puede ingresar como conteo de
#               grupos (familiares, de machos, solos); opción de calcular el
#               cupo con un relevamiento de grupos; nueva tabla "Lo que vería un
#               relevamiento de grupos" (sexos inferidos del tipo de grupo).
#   2026-11-30  R13: nueva respuesta del puma por defecto, "se ajustan con el
#               tiempo": cada puma caza menos guanacos cuando escasean y el
#               número de pumas sigue a los guanacos con atraso. El resultado
#               informa los pumas al final; la comparación incluye la nueva opción.
#   2026-11-30  R14: solapas 1 y 2 en bloques temáticos numerados. Población: el
#               total es el único dato obligatorio; proporción de edades y
#               conteo de grupos/solos son complementarios (sexos deducidos de
#               los grupos, con controles de coherencia). Pumas: solo la
#               respuesta que se ajusta con el tiempo, con preguntas en
#               lenguaje de manejo y un gráfico de la presión según los guanacos.
#   2026-11-30  R15: solapa 4 en bloques (cómo se cuenta, cuándo, qué, cuánto).
#               Temporada (invierno: rebaños mezclados; verano: grupos
#               separados), reglas de suspensión, cupo como % de la población,
#               % de los animales removibles o número fijo, cupo prudente.
#   2026-12-07  R17: texto de ayuda de la variación entre años (sin doble conteo
#               de inviernos extremos; el cambio está en el modelo).
#   2026-12-08  R20: jerarquía visual de títulos (bloque > subtítulo > etiqueta) y
#               títulos con término demográfico + pregunta breve; solapas 3 y 5
#               también en bloques.
#   2026-12-08  R19: chulengos y añales en lugar de crías y juveniles; se quita el
#               bloque 1.5 (densodependencia gradual por defecto); opciones de
#               clima visibles; precisión del conteo a partir del intervalo de
#               confianza o del CV del relevamiento; sin reglas de suspensión;
#               cupo siempre sobre la estimación prudente.
#   2026-12-11  R45: en Ecuaciones, la caja «Interpretación» pasa a «Implicancias».
#   2026-12-11  R44: textos de Ecuaciones (supervivencia de machos y hembras, densidad, subsidio de los pumas por
#               otras presas, conteo); la caja «Gráficos» pasa a «Gráficamente:».
#   2026-12-11  R43: pestañas de entrada en el orden demográfico: 1. Población (1.1 abundancia, 1.2 estructura,
#               1.3 capacidad de carga), 2. Supervivencia (2.1 mortalidad de fondo, 2.2 pumas, 2.3 alambrados,
#               2.4 rutas, 2.5 caza furtiva; antes en «Otras causas de muerte»), 3. Reproducción, 4. Clima,
#               5. Remoción; SIMULAR, sin número, en su propia fila centrada y en mayúsculas.
#   2026-12-11  R42: correcciones de la auditoría, fase 1 (modelo R39). Año 1: se remueve exactamente
#               el cupo ingresado. Desde el año 2: misma fracción de la población (cupo / N0) sobre
#               la estimación prudente del conteo, así la precisión del conteo importa. Solo futuros
#               con tasas compatibles con una población que persiste hoy (se informa cuántas se
#               descartaron). Validación: cupo < población estimada. Textos de 4.1 y 4.4 al día.
#   2026-12-11  R41: la composición inicial dice de dónde sale; textos explicativos debajo de los controles y antes de las citas (1.5, 3.1).
#   2026-12-11  R40: el título de la tabla del conteo se muestra solo después de simular.
#   2026-12-11  R39: se quita "Cambiar una decisión" de Comparaciones (UI y servidor).
#   2026-12-10  R38: "remoción" en lugar de "remoción" en todos los textos. Comparaciones:
#               escenarios guardados con un botón en Resultados (todos los valores y sus
#               resultados); se eligen cuáles comparar: qué cambia entre ellos, tabla de
#               resultados, trayectorias, riesgo con y sin remoción, descarga CSV. Se
#               mantiene "Cambiar una decisión"; se quita "Comparar planes completos".
#   2026-12-10  R37: botón "Restablecer los valores por defecto" en la pestaña 5 (con confirmación).
#   2026-12-10  R36: 1.5 Capacidad de carga: se ingresa o se calcula con un balance forrajero
#               K = (PPNA · fracción forrajera · uso − ovejas · 500) / consumo por guanaco.
#   2026-12-10  R35: Ecuaciones: la primera caja pasa a "Proceso biológico" (describe el
#               proceso que la ecuación representa) y la interpretación se centra en
#               sus consecuencias para la población y la remoción. Supervivencia: mortalidad
#               de fondo y agregada, y años reproductivos de una hembra.
#   2026-12-10  R34: en Ecuaciones, cada sección (Biología, Ecuación, Gráficos,
#               Interpretación) va en una caja con banda de color propia.
#   2026-12-10  R33: textos y citas (cita(): una por línea, "valor (lugar - autores)");
#               Ecuaciones con estructura fija: Biología, Ecuación (con símbolos),
#               Gráficos, Interpretación.
#   2026-12-10  R32: la pestaña Ecuaciones pasa a ser didáctica e independiente de la
#               simulación: Supervivencia, Reproducción, Densodependencia, Pumas y
#               Conteo, cada una con su ecuación, curvas simples y controles propios
#               (eq_*). Se eliminan los controles espejo (R28) y la subpestaña Clima.
#   2026-12-10  R31: textos depurados (solapas 1 a 5): rótulos más cortos y técnicos,
#               sin ayudas redundantes, citas en lugar de "valores por defecto",
#               preguntas de los subtítulos en su propia línea, alcance por edad de
#               rutas (todas) y caza furtiva (añales y adultos).
#   2026-12-10  R30: orden de las pestañas: Resultados, Ecuaciones, Comparaciones, Chequeo.
#   2026-12-09  R29: pestañas de resultados reordenadas y renombradas: Ecuaciones del
#               modelo, Resultados de la simulación, Comparaciones, Chequeo. Al
#               pulsar Simular se pasa a Resultados de la simulación.
#   2026-12-09  R28: cada subpestaña de "Cómo funciona" tiene sus propios controles,
#               sincronizados en ambos sentidos con los de las pestañas 1 a 4
#               (hw_spec; mover uno mueve el otro). La precisión del conteo se
#               controla con un CV; moverlo pasa 4.1 a "coeficiente de variación".
#   2026-12-09  R27: pestaña "Cómo funciona": seis subpestañas (supervivencia,
#               reproducción, hacinamiento, clima, pumas, conteo y cupo) con la
#               ecuación y gráficos que usan los mismos controles de las pestañas
#               1 a 4 (tasas medias, sin azar). Solo la forma del freno (theta)
#               tiene un control propio, para explorar.
#   2026-12-09  R26: el conteo se hace justo antes de la remoción (modelo R26); aviso en
#               4.1 y en el cupo; la tabla del relevamiento muestra el conteo previo a la remoción.
#   2026-12-09  R23: el riesgo principal es el de COLAPSO: caer, en algún año, por
#               debajo del umbral de la trampa del puma de cada futuro (modelo
#               R22), en lugar de caer a la mitad de la población actual. Segunda
#               medida: costo en abundancia (población final con remoción como %
#               de la misma sin remoción, mediana de los futuros). Horizonte hasta
#               100 años (por defecto 100, como el criterio E de UICN).
#   2026-12-09  R22: rótulos de mortalidad "(por año)"; sin el control del costo
#               de perder el macho territorial (queda en 0); la solapa "Comparar
#               cupos" pasa a "Comparar decisiones": (1) cambia una decisión por
#               vez (temporada, grupos de origen, composición, cupo, estimación de
#               la abundancia) y (2) compara planes completos guardados. Todo en
#               la misma población y los mismos futuros; riesgo adicional con IC 95 %.
#   2026-12-09  R21: textos depurados (solapas 2-4); 2.3 "(atropellados)";
#               3.2 "Eventos climáticos extremos"; 4.1 "Estimación de la
#               abundancia", sin la opción de conteo por grupos; 4.2 calendario
#               circular con cuatro temporadas (modelo R21); 4.3 solo las clases
#               removibles, cada una con su parte del cupo; 4.4 el cupo se fija
#               en guanacos este año (se muestra el % de la población) y en los
#               años siguientes se mantiene el mismo % de la estimación prudente;
#               opciones de simulación visibles.
#   2026-12-08  R18: pumas como población Leslie-Gower. En 2.1 se quitan los
#               parámetros de la respuesta del puma (los fija el modelo) y se
#               pregunta de qué viven los pumas: guanacos, ovejas y otras presas.
# =============================================================================
```

## Historial anterior del modelo (`guanaco_model.R`)

```
# =============================================================================
# VERSIÓN 2 (incertidumbre), 8 dic 2026. Deriva de la versión R20 del modelo
# principal (carpeta superior), que no se modifica. Cambios:
#   - Sin supuesto de equilibrio actual: la densodependencia se ancla en una
#     capacidad de carga dada por el usuario (K_density, guanacos/km²), no en N0.
#     K = abundancia a la que el año medio no crece (lambda = 1, determinista).
#   - Incertidumbre de parámetros activa: cada futuro sortea sus tasas medias
#     (Beta / Gamma) y su escala de densodependencia se calcula para ESAS tasas,
#     de modo que la población tiende a K, o declina si las tasas no la sostienen
#     ni con pocos guanacos.
#   - DE de los parámetros revisadas a partir de rangos publicados (rango ~ ±2 DE).
#   2026-12-11  R39: correcciones de la auditoría (fase 1).
#               - Año 1 con el cupo exacto: si quota_first está definido (y harvest_rate > 0),
#                 el primer año no se sortea un conteo nuevo: la estimación es N0 (la que ya
#                 tiene el administrador) y se remueven exactamente quota_first animales.
#               - set_quota(p, n): regla del cupo de la app. Año 1: n. Desde el año 2:
#                 Q_t = (n / N0) x estimación prudente del conteo del año, así un conteo
#                 menos preciso baja los cupos siguientes (antes la prudencia se cancelaba).
#               - require_viable: cada futuro vuelve a sortear sus tasas (mismo flujo
#                 "param", hasta max_draws veces) hasta que sean compatibles con una población
#                 que persiste en N0: K½ finito y umbral de colapso < N0. out$draws = sorteos
#                 por futuro; out$viable = FALSE si no se logró (p. ej. tasas medias inviables).
#   2026-12-10  R38: rótulos del resumen con "remoción" en lugar de "cosecha".
#   2026-12-09  R27: mean_sp(); las memorias de K_half_for y pit_N con tasas medias
#               (sp = NULL) ahora dependen de esas medias (antes ignoraban cambios
#               en supervivencias, fecundidad, pumas y mortalidades; no afectaba a
#               las simulaciones, que siempre pasan sp).
#   2026-12-09  R26: el conteo y el cupo se hacen siempre JUSTO ANTES de la cosecha,
#               en la temporada elegida (después de las muertes ya ocurridas y, en
#               verano, con los recién nacidos), no en el censo de otoño. Un
#               administrador que cosecha en primavera cuenta en primavera.
#   2026-12-09  R25: se elimina el término (1 − c·D) de los nacimientos y el parámetro
#               disruption_cost: no hay evidencia de que perder el macho territorial
#               reduzca los nacimientos en camélidos. D (grupos que pierden su
#               macho) se sigue informando como salida descriptiva.
#   2026-12-09  R24: nacimientos ~ Binomial(madres, f_t · apareadas) en lugar
#               de Poisson: cada hembra tiene a lo sumo un chulengo por año. La
#               media no cambia; la varianza del azar demográfico baja (factor 1 − p).
#   2026-12-09  R22: riesgo de colapso. Umbral = trampa del puma: el menor N por
#               encima del cual la población crece (lambda(N) = 1 con las tasas
#               medias de ESE futuro, pumas en equilibrio P*(N), catástrofes
#               esperadas, sin cosecha). Por debajo, los pumas (sostenidos por
#               ovejas y presas silvestres) la hacen declinar aun sin cosecha.
#               Umbral = max(collapse_min, N_trampa); sin trampa, collapse_min;
#               si la población no crece a ningún tamaño, umbral infinito (ya en la trampa).
#               pit_N(), collapse_flags(); salidas out$N_pit, out$collapse_thr.
#   2026-12-09  R21: cuatro temporadas de cosecha (harvest_season = "autumn",
#               "winter", "spring", "summer"). season_phi = fracción de las
#               muertes naturales del año ocurridas antes de la cosecha (0, 0.5,
#               1, 1). Otoño e invierno: rebaños mezclados (unidad "any").
#               Primavera: después del invierno y antes de los nacimientos (una
#               hembra preñada cosechada no tiene su chulengo). Verano: después de
#               los nacimientos; el chulengo de cada madre cosechada queda
#               huérfano y muere (out$orphans), y la pérdida del macho
#               territorial afecta los nacimientos del año siguiente. El antiguo
#               "winter" equivale al nuevo "autumn"; el antiguo "summer", a "spring".
# =============================================================================
# Modelo poblacional estocástico de guanaco (Lama guanicoe) con cosecha
# -----------------------------------------------------------------------------
# Adaptación del simulador de pingüinos con depredación por puma (Apéndice A)
# al caso de una cosecha comercial de guanacos.
#
# VERSIÓN PRELIMINAR. Los valores por defecto son rangos tomados de la
# literatura (ver documento de revisión de parámetros) o, cuando no hay datos,
# supuestos explícitos marcados como "SUPUESTO". No usar para fijar cupos.
#
# Diferencias principales con el modelo de pingüinos:
#   1. Estructura por edad Y sexo (0..max_age, hembras y machos).
#   2. La cosecha es un CUPO (número), no un hazard: se calcula sobre el límite
#      inferior de una estimación con error de observación, y se asigna a
#      clases de edad y sexo elegidas (selectividad).
#   3. Mortalidad natural desagregada en fuentes (fondo, puma, alambrados,
#      atropellamientos, caza furtiva crónica) combinadas como riesgos en
#      competencia (hazards aditivos), más catástrofes climáticas como eventos
#      raros.
#   4. Separación entre incertidumbre de parámetros (se sortea una vez por
#      simulación) y variabilidad temporal (anomalía ambiental AR(1) año a año).
#   5. Estocasticidad demográfica (supervivencia binomial, nacimientos Poisson).
#   6. Opcional: caza furtiva asociada al mercado legal ("blanqueo"),
#      no registrada en las estadísticas de cosecha.
#
# Ciclo anual (paso = 1 año; censo en otoño, después de los nacimientos):
#   censo N_t (otoño; las crías del año tienen ~4 meses = edad 0)
#   -> monitoreo (si toca) y cálculo del cupo
#   -> [cosecha si harvest_timing = "before"]
#   -> mortalidad natural del año (otoño t -> otoño t+1), incluye catástrofes
#   -> [cosecha si harvest_timing = "after"]  (por defecto: conservador)
#   -> envejecimiento y nacimientos de la primavera-verano siguiente
#   -> censo N_{t+1}
#
# NOTA sobre crías: la mortalidad entre el nacimiento (dic) y el censo (abr)
# NO está en el módulo de puma; está implícita en `fec` (crías por hembra
# reproductiva presentes en el censo de otoño). El módulo de puma cubre la
# depredación desde el censo en adelante.
#
# HISTORIAL DE CAMBIOS (versión anterior archivada en _archive/)
#   2026-11-25  R1: alambrados con las tasas de Rey et al. 2012 (J. Nat. Conserv.
#               20:280-283): 5.53 %/año juveniles, 0.84 %/año adultos.
#   2026-11-25  R2: comentarios de densodependencia corregidos (en K_half cada
#               tasa se reduce a la mitad y el reclutamiento a un cuarto); el
#               chequeo técnico muestra el factor dd en N0.
#   2026-11-25  R3: se registra, por año y clase, el cupo asignado y lo
#               efectivamente cosechado (quota_cls, taken_cls); los resúmenes
#               informan la proporción del cupo cumplida. La dinámica no cambia.
#   2026-11-26  R10: composición del cupo. Clases elegibles = sel > 0. Dos modos
#               de reparto: "fixed" (proporciones fijas sel, como antes) y
#               "proportional" (cosecha no selectiva: cada animal de una clase
#               elegible tiene la misma probabilidad). El faltante nunca se
#               reasigna. Nueva función composition_sweep() para comparar
#               composiciones con el mismo cupo.
#   2026-11-26  R4: lambda_at() y stable_structure() usan proj_matrix(), con el
#               mismo calendario que la simulación (antes: nacimientos un año
#               tarde y sin la supervivencia de la madre). La estructura inicial
#               usa las tasas realizadas (todas las mortalidades), y la fracción
#               de crías para el hazard del puma se resuelve como punto fijo.
#   2026-11-26  R5: variación entre años que conserva las medias y con una
#               intensidad propia por tasa (CV interanual de Tierra del Fuego,
#               Zubillaga et al. 2018: f 33.5 %, crías 17.9 %, juveniles 8.7 %,
#               adultos 6.8 %), con una anomalía anual común estandarizada.
#               Reemplaza env_sigma, env_beta_surv y env_beta_fec. Hazard
#               catastrófico esperado exacto. K_half se calibra por defecto en
#               modo "stochastic": las poblaciones simuladas sin cosecha que no
#               colapsaron (N >= calib_floor * N0) fluctúan con mediana N0
#               (equilibrio fluctuante, condicionado a la persistencia).
#   2026-11-28  R6: números aleatorios comunes. Cada proceso (parámetros,
#               ambiente, conteo, cosecha, puma, catástrofes, supervivencia,
#               nacimientos) usa su propio flujo L'Ecuyer, y cada año arranca
#               en un subflujo fijo: con la misma semilla, los escenarios con y
#               sin cosecha ven los mismos años, pumas y errores de conteo. La
#               simulación deja intacto el generador aleatorio de quien la llama.
#               Nueva medida pareada: harvest_caused = futuros que caen solo
#               por la cosecha.
#   2026-11-28  R8: respuesta del puma a la abundancia de guanacos como escenario
#               explícito (puma_response): "fixed" (muertes fijas: pumas
#               sostenidos por otras presas; trampa del puma), "proportional"
#               (los pumas siguen a los guanacos: tasa per cápita constante) y
#               "saturating" (respuesta funcional tipo II: con pocos guanacos
#               cada puma caza menos guanacos). Nuevo area_km2; en la app los
#               pumas se ingresan como densidad (por 100 km2) x superficie.
#   2026-11-29  R9: densodependencia por tasa con la forma estimada en Tierra
#               del Fuego (Zubillaga et al. 2018, función de Ullyett): actúa
#               sobre la supervivencia de crías (a = 1.79, b = 14.34) y de
#               adultos (a = 1.16, b = 22.51), no sobre la fecundidad. K_half
#               pasa a ser la abundancia de referencia N_ref (la 'K' de esa
#               función), calibrada como antes; se informa también como
#               densidad (guanacos/km2). La forma anterior queda como opción
#               (dd_form = "sigmoid").
#   2026-11-29  R7: supervivencia de fondo de los machos adultos opcional
#               (s_adult_male_bg; NA = igual que las hembras, por defecto).
#               La estructura estable y la fracción de crías usan ambos sexos.
#               Corrección: env_logit robusto con medias sorteadas extremas
#               (incertidumbre de parámetros activada).
#   2026-11-29  R11: estructura social. Grupos familiares = min(machos >= 4,
#               ceiling(hembras adultas / harem_size)); el resto de los machos
#               de edad >= 1 son solteros. La cosecha puede salir de cualquier
#               grupo, solo de grupos familiares o solo de grupos de machos
#               (harvest_unit). Costo opcional de perder el macho territorial
#               (disruption_cost, 0 por defecto). Nuevas salidas: fam_groups,
#               bach_m, terr_taken, disrupted; unit_sweep(). Flujos aleatorios
#               nuevos al final: los resultados anteriores no cambian.
#   2026-11-29  R12: conteo en unidades contables. survey_groups() simula un
#               relevamiento de grupos (crías, grupos familiares y su tamaño,
#               grupos de machos, machos solos), con cobertura y error de tipo
#               de grupo; los sexos se infieren del tipo de grupo. Se registra
#               en cada año de conteo (out$survey). Con obs_model = "groups" el
#               cupo usa esa estimación. N0_from_groups() da N0 desde conteos.
#   2026-11-30  R13: respuesta dinámica del puma (puma_response = "dynamic", nueva
#               opción por defecto): respuesta funcional (tipo II o III) y
#               numérica con atraso (puma_adjust), con parte de los pumas
#               sostenida por otras presas (puma_alt_support) y tope territorial
#               (puma_max_mult). Nueva salida: pumas esperados por año (out$pumas).
#   2026-11-30  R14: estructura inicial que da el usuario (initial_structure):
#               proporción de crías, juveniles y adultos (init_classes) y machos
#               por hembra (init_sex_ratio), inferidos de grupos y solos con
#               sex_from_groups(). Puma: puma_kill_at_half (caza por puma si los
#               guanacos bajan a la mitad) define N_h; puma_adjust por defecto con
#               vida media de 2.5 años.
#   2026-11-30  R15: cuándo, qué y cuánto cosechar, todo ajustable. Temporada
#               (harvest_season: invierno = rebaños mezclados, sin elegir grupo;
#               verano = grupos separados). Cupo (quota_mode): % de la población,
#               % de los animales del blanco elegido, o número fijo por año.
#               harvest_sweep() también recorre números fijos.
#   2026-12-07  R17: sin doble conteo de inviernos extremos. Las CV de Tierra
#               del Fuego (que incluyen el invierno de 1995) son la variación
#               TOTAL: la de los años normales se reduce (env_cv_normal()) para
#               que normales + inviernos extremos la reproduzcan
#               (env_includes_cat = TRUE).
#   2026-12-08  R18: pumas como población Leslie-Gower (puma_response = "leslie",
#               por defecto): P_{t+1} = P_t exp(r_p (1 - P_t/P*)), con P* fijada
#               por la comida; la parte que no son guanacos (ovejas y presas
#               silvestres) sale de la dieta (puma_diet). puma_r = 0.25 supuesto.
# =============================================================================
```
