# GuanacoSim: escenarios de manejo y riesgo

Aplicación Shiny para explorar escenarios de manejo de poblaciones de guanaco (*Lama guanicoe*). Proyecta la población con y sin remoción de animales, para evaluar cuándo, qué animales y cuántos remover. Estima el riesgo de que la población caiga por debajo del umbral de la trampa del puma y el costo en abundancia, teniendo en cuenta la incertidumbre sobre las tasas vitales, la variación entre años, la depredación por pumas y el error de los conteos.

**Versión preliminar.** Los valores por defecto son ejemplos tomados de la literatura o supuestos explícitos; no están calibrados para un área. No usar para fijar cupos.

## Archivos

| Archivo | Contenido |
| --- | --- |
| `app.R` | Interfaz (pestañas de entrada, resultados, ecuaciones, comparaciones y chequeo) |
| `guanaco_model.R` | Modelo poblacional estocástico |
| `www/guanacos.jpg` | Foto del encabezado (Gonzalo Ignazi) |
| `manifest.json` | Paquetes de R que usa la app (para Posit Connect Cloud) |

## Correr la app en la computadora

Requiere R con los paquetes `shiny` y `ggplot2`. Desde la carpeta del repositorio:

```r
shiny::runApp()
```

Cada simulación con los valores por defecto (200 futuros de 100 años) tarda alrededor de un minuto y medio.
