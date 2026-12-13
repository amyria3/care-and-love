library(shiny)
source(file = "ui_control.R", local = TRUE)
# [Claude] Krähenmodell und Zeichnung laden (eigene Dateien im Ordner R/)
source(file = "R/sim_crows.R", local = TRUE)
source(file = "R/plot_crows.R", local = TRUE)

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
    # [Claude] Texte der drei Regler an das Krähenmodell angepasst (vorher Platzhalter)
    parameter_1_instruction = "Wie viele Krähen leben im Feld.",
    parameter_2_instruction = "Prozent der Krähen, die zu Beginn wissen, wie man erschöpften Nachbarinnen hilft.",
    parameter_3_instruction = "Wahrscheinlichkeit pro Tag in Prozent, dass eine Krähe Krankheit, Verletzung oder Futtermangel erleidet.",
    individuals_label = "Anzahl der Individuen",
    parameter_2_label = "Anteil Kundige (%)",
    parameter_3_label = "Schockrisiko (%)",
    # [Claude] Vierter Regler: Abspielgeschwindigkeit der Animation
    speed_label = "Geschwindigkeit (Tage/s)",
    speed_instruction = "Wie viele Simulationstage pro Sekunde abgespielt werden. Wirkt auch während der Animation.",
    animation_label = "Animation der Krähenpopulation: Punkte sind Krähen, Linien sind Hilfen",
    start_label = "Starte die Simulation"
)

#Layout Function for the UI. We use a fluidPage layout, which is a flexible layout that adapts to the size of the browser window. We use a custom CSS file to style the app. The CSS file is located in the www folder and is called style.css. The CSS file is included in the app using the tags$head() function.
ui <- fluidPage(
    class = "flex-col app-container gap-md",

    tags$head(
        tags$link(rel = "stylesheet", type = "text/css", href = "style.css"),
        # [Claude] Shiny misst die Breite der Grafik beim Verbinden, teils bevor CSS und
        # Bilder fertig geladen sind (dann ist die Grafik zu breit). Ein künstliches
        # resize-Ereignis nach dem Laden lässt Shiny neu messen und neu zeichnen.
        tags$script(HTML("
            function remeasure() { $(window).trigger('resize'); }
            $(document).on('shiny:connected', function() { setTimeout(remeasure, 300); });
            $(window).on('load', remeasure);
        "))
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
            # [Claude] Platzhalter-Fläche bekommt die Grafik der Simulation
            div(
                class = "animation-canvas", role = "img", `aria-label` = default_texts$animation_label,
                plotOutput("crow_plot", width = "100%", height = "auto")
            )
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
                # [Claude] Wertebereiche passend zum Modell: N 10-100, Kundige 0-100 %, Schockrisiko 0-30 %
                PARAMETER_ITEM(1, "Parameter1", default_texts$individuals_label, default_texts$parameter_1_instruction, value = 40, min = 10, max = 100),
                PARAMETER_ITEM(2, "Parameter2", default_texts$parameter_2_label, default_texts$parameter_2_instruction, value = 10, min = 0, max = 100),
                PARAMETER_ITEM(3, "Parameter3", default_texts$parameter_3_label, default_texts$parameter_3_instruction, value = 8, min = 0, max = 30),
                # [Claude] Geschwindigkeit: 1-30 Tage pro Sekunde, Start bei 7 (ca. 15 s für 100 Tage)
                PARAMETER_ITEM(4, "Parameter4", default_texts$speed_label, default_texts$speed_instruction, value = 7, min = 1, max = 30)
            ),
            #START: Platzhalter nach Figma-Komponente "flex-row flex-wrap" (Button mit Play-Symbol)
            tags$button(
                id = "start-simulation",
                type = "button",
                # [Claude] "action-button" ergänzt: Damit meldet Shiny Klicks als input$`start-simulation` (Zähler 0, 1, 2, ...)
                class = "flex-row gap-compact start-button self-end mt-auto action-button", # rechts unten in app-controls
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
    sync_CONTROL_SLIDER("Parameter4") # [Claude] Geschwindigkeitsregler

    # =========================================================================
    # [Claude] Simulation und Animation (Code von Claude, 13.12.2026)
    # =========================================================================

    # [Claude] Regler in Modellparameter übersetzen (Prozent -> Anteil 0..1).
    # Leere Eingaben (z. B. während des Tippens) fallen auf Standardwerte zurück.
    current_params <- function() {
        value_or <- function(x, default) if (is.null(x) || is.na(x)) default else x
        list(
            n_crows       = value_or(input$Parameter1_sliderInputId, 40),
            share_skilled = value_or(input$Parameter2_sliderInputId, 10) / 100,
            p_shock       = value_or(input$Parameter3_sliderInputId, 8) / 100
        )
    }

    # [Claude] Zustand: das aktuelle Simulationsergebnis, der angezeigte Tag,
    # ob gerade abgespielt wird, und der Zufallsstartwert (seed) des Laufs.
    seed <- reactiveVal(1)
    sim <- reactiveVal(sim_crows(list(), seed = 1))
    day <- reactiveVal(0)
    running <- reactiveVal(FALSE)

    # [Claude] Modellregler gebündelt und entprellt: erst 300 ms nach der
    # letzten Bewegung wird neu gerechnet, nicht bei jedem Zwischenwert.
    model_params <- debounce(reactive(current_params()), 300)

    # [Claude] Vorschau: Jede Änderung an N, Anteil Kundige oder Schockrisiko
    # rechnet sofort einen neuen Lauf und zeigt Tag 0. Eine laufende
    # Animation stoppt dabei, weil sie zu den alten Werten gehört.
    observeEvent(model_params(), {
        sim(sim_crows(model_params(), seed = seed()))
        day(0)
        running(FALSE)
    })

    # [Claude] Start-Button: spielt den angezeigten Lauf ab. Wurde er schon
    # (teilweise) abgespielt, gibt es vorher einen neuen Zufallslauf mit
    # denselben Reglerwerten, damit jeder weitere Klick etwas Neues zeigt.
    observeEvent(input$`start-simulation`, {
        if (day() > 0) {
            seed(seed() + 1)
            sim(sim_crows(model_params(), seed = seed()))
        }
        day(0)
        running(TRUE)
    })

    # [Claude] Animation: solange running, nach jeder Pause weiterschalten.
    # Pro Bild mindestens 250 ms Pause, weil R in Shinylive (webR) langsamer
    # zeichnet. Ist die Wunschgeschwindigkeit höher, springt ein Bild mehrere
    # Tage weiter, statt die Pause zu verkürzen.
    #   Pause  = max(250 ms, 1000 / Tage pro Sekunde)
    #   Sprung = Tage pro Sekunde * Pause in Sekunden (mindestens 1 Tag)
    # Weil input$Parameter4_sliderInputId hier gelesen wird, greift eine neue
    # Geschwindigkeit sofort, auch mitten in der Animation.
    observe({
        req(running())
        speed <- input$Parameter4_sliderInputId
        if (is.null(speed) || is.na(speed) || speed <= 0) speed <- 7
        pause_ms <- max(250, 1000 / speed)
        days_per_frame <- max(1, round(speed * pause_ms / 1000))
        invalidateLater(round(pause_ms))
        isolate({
            n_days <- sim()$params$n_days
            if (day() < n_days) {
                day(min(day() + days_per_frame, n_days))
            } else {
                running(FALSE)
            }
        })
    })

    # [Claude] Grafik: zeichnet den aktuellen Tag in der gewählten Ansicht.
    # Höhe folgt der Breite (Verhältnis wie die Platzhalter-Fläche, abzüglich Switch).
    output$crow_plot <- renderPlot(
        {
            plot_crows(sim(), day(), view = input$animation_view)
        },
        height = function() {
            width <- session$clientData$output_crow_plot_width
            if (is.null(width) || width <= 0) 300 else round(width * 0.42)
        }
    )
}

shinyApp(ui = ui, server = server)