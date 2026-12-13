library(shiny)
source(file = "ui_control.R", local = TRUE)

#CUSTOM (MY) LAYOUT:
# Erlaubte Gap-Klassen aus der CSS-Datei auslesen
read_gap_classes <- function(css_file = "www/style.css") {
    css <- paste(readLines(css_file, warn = FALSE), collapse = "\n")
    treffer <- regmatches(css, gregexpr("\\.gap-[A-Za-z0-9_-]+", css))[[1]]
    unique(sub("^\\.", "", treffer))
}

gap_classes <- read_gap_classes() #() => AUFRUF! Sofortige Ausführung beim Laden der App, damit die Klassen in den Layout-Funktionen verfügbar sind

#MY LAYOUT DIVs:
FLEX_ROW_DIV <- function(id, gap, ...) {
    gap <- match.arg(gap, choices = gap_classes)
    tags$div(id = id, class = paste("flex-row", gap), ...)
}

FLEX_ROW_WRAP_DIV <- function(id, gap, ...) {
    gap <- match.arg(gap, choices = gap_classes)
    tags$div(id = id, class = paste("flex-row-wrap", gap), ...)
}

FLEX_COL_DIV <- function(id, gap, ...) {
    gap <- match.arg(gap, choices = gap_classes)
    tags$div(id = id, class = paste("flex-col", gap), ...)
}

FLEX_ROW_SPAN <- function(gap, ..., id = NULL) {
    gap <- match.arg(gap, choices = gap_classes)
    tags$span(id = id, class = paste("flex-row", gap), ...)
}

FLEX_ROW_WRAP_SPAN <- function(gap, ..., id = NULL) {
    gap <- match.arg(gap, choices = gap_classes)
    tags$span(id = id, class = paste("flex-row-wrap", gap), ...)
}

FLEX_COL_SPAN <- function(gap, ..., id = NULL) {
    gap <- match.arg(gap, choices = gap_classes)
    tags$span(id = id, class = paste("flex-col", gap), ...)
}

#CUSTOM (MY) COMPONENTS:
# Ein Parameter nach Figma-Layer "Parameter":
# oben der Regler, darunter Markierungspunkt + Zeile aus Label und Zahl + Beschreibung.
# Die IDs folgen dem Schema aus CONTROL_SLIDER, damit sync_CONTROL_SLIDER im Server greift.
PARAMETER_ITEM <- function(number, componentId, label, description, value = 50, min = 0, max = 100) {
    FLEX_COL_DIV(
        id = paste0("parameter-slider-", number),
        gap = "gap-compact", # Figma: 10px
        class = "parameter-slider wrap-item",
        sliderInput(
            inputId = paste0(componentId, "_sliderInputId"),
            label = NULL,
            value = value,
            min = min,
            max = max,
            ticks = FALSE,
            width = "100%"
        ),
        FLEX_ROW_DIV(
            id = paste0("parameter-text-", number),
            gap = "gap-xs", # Figma: 6px, naechstes Token 4px
            tags$span(class = "parameter-marker"),
            FLEX_COL_DIV(
                id = paste0("parameter-text-wrapper-", number),
                gap = "gap-xs", # Figma: 3px, naechstes Token 4px
                class = "parameter-text",
                FLEX_ROW_DIV(
                    id = paste0("parameter-heading-", number),
                    gap = "gap-xs", # Figma: 3px, naechstes Token 4px
                    p(label, class = "parameter-label"),
                    div(
                        class = "parameter-value",
                        numericInput(
                            inputId = paste0(componentId, "_numericInputId"),
                            label = NULL,
                            value = value,
                            min = min,
                            max = max,
                            step = 1
                        )
                    )
                ),
                p(description, class = "parameter-description")
            )
        )
    )
}

#CONTENT
default_texts <- list(
    title = "Care & Life Simulator",
    subtitle = "in Crawl population",
    introduction = "Diese Simulation stellt da,  wie es einer Krähenpopulation so geht, je nach dem wie viele Mitglieder der Krähen-Community bestimmte Verhaltensweisen kennen (oder eben nicht).",
    parameter_heading = "Parameter der Simulation",
    parameter_1_instruction = "Hier können Sie die Parameter 1 der Simulation einstellen.",
    parameter_2_instruction = "Hier können Sie die Parameter 2 der Simulation einstellen.",
    parameter_3_instruction = "Hier können Sie die Parameter 3 der Simulation einstellen.",
    individuals_label = "Anzahl der Individuen",
    parameter_2_label = "Parameter 2",
    parameter_3_label = "Parameter 3",
    animation_label = "Animation der Krähenpopulation (Platzhalter)",
    start_label = "Starte die Simulation"
)

#Layout Function for the UI. We use a fluidPage layout, which is a flexible layout that adapts to the size of the browser window. We use a custom CSS file to style the app. The CSS file is located in the www folder and is called style.css. The CSS file is included in the app using the tags$head() function.
ui <- fluidPage(
    class = "flex-col app-container gap-md",

    tags$head(
        tags$link(rel = "stylesheet", type = "text/css", href = "style.css")
    ),

    #UI HEADER: Title & Description
    FLEX_COL_DIV(
        id = "app-header",
        gap = "gap-xs",
        class = "pb-md",
        h1(default_texts$title, class = "app-title"),
        p(default_texts$subtitle, class = "app-subtitle")
    ),

    FLEX_ROW_WRAP_DIV(
        id = "app-introduction",
        gap = "gap-xl",
        class = "mb-xl",
        p(default_texts$introduction, class = "app-introduction split-large"),
        img(src = "images/crowl.png", class = "app-introduction-image split-small")
    ),

    #ANIMATION + CONTROLS: gleiches Muster wie die Einfuehrung (split-large 2/3 + split-small 1/3, bricht unter 3 x --split-min um)
    FLEX_ROW_WRAP_DIV(
        id = "app-simulation",
        gap = "gap-xl", #wie app-introduction
        class = "mb-md",

        #ANIMATION: Platzhalter nach Figma-Frame "Krähe Animation", Switch Wellbeing/Skills oben links
        FLEX_COL_DIV(
            id = "app-animation",
            gap = "gap-compact",
            class = "animation-placeholder split-large",
            #SWITCH: normale Shiny-radioButtons, per CSS als Pille gestylt (.view-switch). Wert in input$animation_view
            div(
                class = "view-switch self-start",
                radioButtons(
                    inputId = "animation_view",
                    label = NULL,
                    choices = c("Wellbeing", "Skills"),
                    selected = "Wellbeing",
                    inline = TRUE
                )
            ),
            div(class = "animation-canvas", role = "img", `aria-label` = default_texts$animation_label)
        ),

        #CONTROLS: Parameter Sliders
        FLEX_COL_DIV(
            id = "app-controls",
            gap = "gap-compact",
            class = "split-small",
            h2(default_texts$parameter_heading, class = "visually-hidden"),
            FLEX_ROW_WRAP_DIV(
                id = "parameter-sliders",
                gap = "gap-md", # Figma: 16px
                PARAMETER_ITEM(1, "Parameter1", default_texts$individuals_label, default_texts$parameter_1_instruction),
                PARAMETER_ITEM(2, "Parameter2", default_texts$parameter_2_label, default_texts$parameter_2_instruction),
                PARAMETER_ITEM(3, "Parameter3", default_texts$parameter_3_label, default_texts$parameter_3_instruction)
            ),
            #START: Platzhalter nach Figma-Komponente "flex-row flex-wrap" (Button mit Play-Symbol)
            tags$button(
                id = "start-simulation",
                type = "button",
                class = "flex-row gap-compact start-button self-end mt-auto", # rechts unten in app-controls
                tags$span(class = "start-button-icon", `aria-hidden` = "true"),
                tags$span(default_texts$start_label, class = "button-label")
            ),
        ),
    ),
)

server <- function(input, output, session) {

    #Bezug: CONTROL_SLIDER, nimmt wunderbarerweise genau das Argument, das man vermuten würde, dass sie nimmt - die Id der referenzierten Instanz der Blueprint-Komponente
    sync_CONTROL_SLIDER <- function(componentId) {
        observeEvent(
            input[[paste0(componentId, "_sliderInputId")]],
            {
                updateNumericInput(session, paste0(componentId, "_numericInputId"), value = input[[paste0(componentId, "_sliderInputId")]])
            },
            ignoreInit = TRUE
        )
    }
    sync_CONTROL_SLIDER("Parameter1")
    sync_CONTROL_SLIDER("Parameter2")
    sync_CONTROL_SLIDER("Parameter3")
}

shinyApp(ui = ui, server = server)