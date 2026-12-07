**(syntaktische?) Prüfung der R-App im Terminal:**
```
Rscript -e "options(show.error.location = TRUE, error = function() { traceback(2); q(status = 1) }); shiny::runApp('app.R', launch.browser = TRUE)"
````


**Notwendige Struktur, um zu starten:**

```
library(shiny)

ui <- fluidPage()

server <- function(input, output, session) {}

shinyApp(ui = ui, server = server)
```

**Make sure, R Shiny reads your app.css**

```ui <- fluidPage(
        tags$head(
            tags$link(rel = "stylesheet", type = "text/css", href = "style.css")
        )
    ),
```

*Regeln*
* Funktionen müssen genau die Argumente bekommen, die sie auch verwerten. Anderenfalls braucht die Funktion ... als Angabe.
*


*STYLING*:
**Styling a Slider**

Du kannst diese Teile eines Shiny-Slider-Elements gestalten:

.irs-line / .irs--shiny .irs-line: leere Linie des Sliders
.irs-bar / .irs--shiny .irs-bar: ausgefüllter Bereich
.irs-handle: beweglicher Griff
.irs-handle.from, .irs-handle.to: Griffe eines Bereichs-Sliders
.irs-single: Anzeige des aktuellen Werts
.irs-min, .irs-max: minimale und maximale Beschriftung
.irs-grid: Raster-/Skalenbereich
.irs-grid-pol: kleine Raster-Markierungen
.irs-grid-text: Beschriftungen der Skala
.irs-from, .irs-to: Bereichswerte
.irs: gesamter Slider-Container
.shiny-input-container: komplette Shiny-Eingabe
.control-label: Beschriftung des Sliders
.irs-slider / Fokus-Zustände: Tastatur-Fokus
Typische CSS-Eigenschaften:

Linie: height, background, border
Ausgefüllter Bereich: height, background, border-radius
Griff: width, height, background, border, border-radius
Beschriftungen: font, font-size, color, background
Skala: color, font-size, opacity
Gesamter Control: width, margin, padding