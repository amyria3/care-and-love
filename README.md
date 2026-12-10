## Funktionen, Funktionsaufrufe, Syntax:

### Funktionsdefinition, kein Aufruf:

```first_function <- function(argument_1, argument_2, an_optional_argument=default_value, ...){ }```

### Funktionsaufruf, Ergebnis dem Namen any_name zugewiesen:

```any_name <- first_function_name()```

flex_row_wrap <- function(id, gap, ...) {
  stopifnot(is.character(id))
  tags$div(id = id, class = paste("flex-row-wrap", gap), ...)
}


## Notwendige Struktur, um zu starten:

```
library(shiny)

ui <- fluidPage()

server <- function(input, output, session) {}

shinyApp(ui = ui, server = server)
```

```shinyApp(ui = ui, server = server)``` fehlt die server()-Funktion, wird auch nichts gerandert.


## (Syntaktische?) Prüfung der R-App im Terminal:

```
Rscript -e "options(show.error.location = TRUE, error = function() { traceback(2); q(status = 1) }); shiny::runApp('app.R', launch.browser = TRUE)"
````

## Grauer Schleier:

-> das Shiny-Disconnect-Overlay #shiny-disconnected-overlay

## Make sure, R Shiny reads your app.css

```
ui <- fluidPage(
    tags$head(
        tags$link(rel = "stylesheet", type = "text/css", href = "style.css")
    )
),
```

## Reaktivität in Shiny

Shiny aktualisiert ***Outputs*** automatisch, wenn sich ihre reaktiven Abhängigkeiten ändern. Für zusätzliche Aktionen, etwa das Synchronisieren zweier Inputs, verwendest du einen Observer.


### Outputs

Ein Output zeigt Inhalte wie Text, Tabellen oder Grafiken. Im Server wird er mit `output$name <- render...()` erstellt; in der UI legt `textOutput("name")` fest, wo er erscheint.

```r
output$text <- renderText({
    paste("Alter:", input$age)
})
```

### Observer

Ein Observer führt den Handler aus, wenn sich das beobachtete Ereignis ändert:

```r
observeEvent(input$age, {
    print(input$age)
})
```

* `input$age` ist das Ereignis (könnte auch `(observeEvent(eventExpr = input$age` geschrieben werden);
* der Code im Block ist **der Handler (`handlerExpr`)**.

Mit Argument**namen** sieht derselbe Aufruf so aus:

```r
observeEvent(eventExpr = input$age, handlerExpr = {
    print(input$age)
})
```

Die UI muss einen Input mit der ID `age` enthalten:

```r
sliderInput("age", "Your age", min = 0, max = 100, value = 30)
```

Oder, mit Argumentennamen, so:

```r
sliderInput(inputId = "age", label = "Your age", min = 0, max = 100, value = 30)
```

Wenn die Person den Slider auf `42` bewegt, wird `input$age` zu `42` und der Observer läuft.

### Input-IDs und Funktionen

Für eine feste ID kannst du `input$age` oder `input[["age"]]` schreiben. Wenn die ID in einer Variable steht, verwendest du `input[[id]]`, zum Beispiel `input[[paste0(componentId, "_sliderInputId")]]`.

Funktionen müssen die Argumente erhalten, die sie verwenden. `...` erlaubt einer Funktion, zusätzliche Argumente anzunehmen oder weiterzugeben.


*STYLING*:
**Styling a Slider**

KI can to styling within my design system,