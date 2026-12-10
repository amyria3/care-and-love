library(shiny)
source(file="ui_control.R", local=TRUE)

#CUSTOM (MY) LAYOUT:
# Erlaubte Gap-Klassen aus der CSS-Datei auslesen
read_gap_classes <- function(css_file = "www/style.css") {
  css <- paste(readLines(css_file, warn = FALSE), collapse = "\n")
  treffer <- regmatches(css, gregexpr("\\.gap-[A-Za-z0-9_-]+", css))[[1]]
  unique(sub("^\\.", "", treffer))
}

gap_classes <- read_gap_classes() #() => AUFRUF! Sofortige Ausführung beim Laden der App, damit die Klassen in den Layout-Funktionen verfügbar sind

flex_row_div <- function(id, gap, ...) {
  gap <- match.arg(gap, choices = gap_classes)
  tags$div(id = id, class = paste("flex-row", gap), ...)
}

flex_row_wrap_div <- function(id, gap, ...) {
  gap <- match.arg(gap, choices = gap_classes)
  tags$div(id = id, class = paste("flex-row-wrap", gap), ...)
}

flex_col_div <- function(id, gap, ...) {
  gap <- match.arg(gap, choices = gap_classes)
  tags$div(id = id, class = paste("flex-col", gap), ...)
}

flex_row_span <- function(id, gap, ...) {
  gap <- match.arg(gap, choices = gap_classes)
  tags$span(id = id, class = paste("flex-row", gap), ...)
}

flex_row_wrap_span <- function(id, gap, ...) {
  gap <- match.arg(gap, choices = gap_classes)
  tags$span(id = id, class = paste("flex-row-wrap", gap), ...)
}

flex_col_span <- function(id, gap, ...) {
  gap <- match.arg(gap, choices = gap_classes)
  tags$span(id = id, class = paste("flex-col", gap), ...)
}

#CONTENT
default_texts <-list (
    title = "Care & Life Simulator",
    subtitle = "in Crawl population",
    introduction = "Diese Simulation stellt da,  wie es einer Krähenpopulation so geht, je nach dem wie viele Mitglieder der Krähen-Community bestimmte Verhaltensweisen kennen (oder eben nicht).",
    parameter_heading = "Parameter der Simulation",
    parameter_controller = "Parameter Controller",
    parameter_instruction = "Hier können Sie die Parameter der Simulation einstellen.",
    individuals_label = "Anzahl der Individuen",
    numeric_label = "Wert"
)

#Layout Function for the UI. We use a fluidPage layout, which is a flexible layout that adapts to the size of the browser window. We use a custom CSS file to style the app. The CSS file is located in the www folder and is called style.css. The CSS file is included in the app using the tags$head() function.
ui <- fluidPage(
    class = "flex-col app-container gap-md",

    tags$head(
        tags$link(rel = "stylesheet", type = "text/css", href = "style.css")
    ),

    #app-header
    flex_col_div(
        id = "app-header",
        gap = "gap-xs",
        class = "padding-bottom-md",
        h1(default_texts$title, class = "app-title"),
        p(default_texts$subtitle, class = "app-subtitle")
    ),

    flex_row_wrap_div(
        id = "app-introduction",
        gap = "gap-compact",
        class = "mb-xl",
        p(default_texts$introduction, class = "app-introduction"),
        img(src = "images/crowl.png", class = "app-introduction-image")
    ),

    #Controls
    flex_col_span(
        id = "app-controls",
        gap = "gap-compact",
        class = "mt-md mb-md",
        h2(default_texts$parameter_heading, class = "visually-hidden"),
        flex_row_wrap_div(
            id = "parameter-sliders",
            gap = "gap-md",
            div(
                class = "parameter-slider wrap-item",
                CONTROL_SLIDER(
                    componentId = "NumberOfIndividuals",
                    label = default_texts$individuals_label,
                    numericLabel = default_texts$numeric_label,
                    value = 50,
                    min = 0,
                    max = 100
                )
            )
        ),
        p(default_texts$parameter_instruction)
    )
)

server <- function(input, output, session) {
    #Bezug: CONTROL_SLIDER, nimmt wunderbarerweise genau das Argument, das man vermuten würde, dass sie nimmt - die Id der referenzierten Instanz der BLueprint-Komponente
    sync_CONTROL_SLIDER <- function(componentId) {
        observeEvent(
            sliderInput[[paste0(componentId, "_sliderInputId")]],
            {
            updateNumericInput(session, paste0(componentId, "_numericInputId"), value = input[[paste0(componentId, "_sliderInputId")]])
        }, ignoreInit = TRUE)
    }
    sync_CONTROL_SLIDER("NumberOfIndividuals")
}

shinyApp(ui = ui, server = server)