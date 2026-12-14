library(shiny)
source(file = "ui_control.R", local = TRUE)
# [Claude] Krähenmodell und Zeichnung laden (eigene Dateien im Ordner R/)
source(file = "R/sim_crows.R", local = TRUE)
source(file = "R/plot_crows.R", local = TRUE)

# [Claude] Einstellungen der Simulationsregler an einer Stelle.
# Die Startwerte kommen aus dem Modell (crow_defaults), damit UI und Modell
# nie auseinanderlaufen. Anteile (0..1) erscheinen im Regler als Prozent.
model_defaults <- crow_defaults()
CROW_SLIDERS <- list(
    n_crows       = list(value = model_defaults$n_crows,             min = 0,  max = 100),  # 0, damit der mitlaufende Regler "alle tot" zeigen kann
    share_skilled = list(value = model_defaults$share_skilled * 100, min = 0,  max = 100),
    p_shock       = list(value = model_defaults$p_shock * 100,       min = 0,  max = 30),
    speed         = list(value = 7,                                  min = 1,  max = 30)  # Tage pro Sekunde
)

# [Claude] Animation und Grafik
MIN_FRAME_MS <- 250        # kürzeste Pause zwischen zwei Bildern; R in Shinylive (webR) zeichnet langsamer
SLIDER_DEBOUNCE_MS <- 300  # erst so lange nach der letzten Reglerbewegung neu rechnen
PLOT_HEIGHT_RATIO <- 0.42  # Höhe = Breite * Faktor; passt in die 2:1-Platzhalterfläche abzüglich Switch
PLOT_FALLBACK_HEIGHT <- 300 # Höhe in px, solange Shiny die Breite noch nicht kennt
PLOT_RESOLUTION <- 72      # Pixel pro Zoll; bei 72 ist Plotschrift 12 px, wie .parameter-label

# [Claude] Zustände des Start-Buttons nach Figma (Klassen in www/style.css)
START_BUTTON_STATES <- list(
    idle    = list(cls = "",                      label = "Starte die Simulation",
                   aria = "Simulation starten"),
    running = list(cls = "start-button--running", label = "Pausiere Simulation",
                   aria = "Simulation pausieren"),
    # [Claude] Eigener Text für Pause (Daria, 14.12.): Play setzt hier fort, startet nicht neu
    paused  = list(cls = "start-button--paused",  label = "Setze Simulation fort",
                   aria = "Simulation fortsetzen; linke Hälfte oder Escape stoppt und setzt auf Tag 0 zurück"),
    # Nach dem letzten Tag: gleiche Figma-Variante wie pausiert (Active=True, Paused=True),
    # Play startet einen neuen Zufallslauf, Stopp geht zurück auf Tag 0.
    finished = list(cls = "start-button--paused", label = "Starte Simulation neu",
                    aria = "Neuen Lauf starten; linke Hälfte oder Escape setzt auf Tag 0 zurück")
)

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
    parameter_1_instruction = "Wie viele Krähen zu Beginn im Feld leben. Während der Simulation: wie viele noch leben.",
    # [Claude] Anteile immer mit Bezug ("Anteil an ...")
    parameter_2_instruction = "Anteil an der Startpopulation, der zu Beginn weiß, wie man erschöpften Nachbarinnen hilft. Während der Simulation: Anteil an der Startpopulation, der kundig ist und lebt.",
    parameter_3_instruction = "Wahrscheinlichkeit pro Tag in Prozent, dass eine Krähe Krankheit, Verletzung oder Futtermangel erleidet.",
    individuals_label = "Anzahl der Individuen",
    parameter_2_label = "Anteil Kundige (%)",
    parameter_3_label = "Schockrisiko (%)",
    # [Claude] Vierter Regler: Abspielgeschwindigkeit der Animation
    speed_label = "Geschwindigkeit (Tage/s)",
    speed_instruction = "Wie viele Simulationstage pro Sekunde abgespielt werden. Wirkt auch während der Animation.",
    animation_label = "Animation der Krähenpopulation: Punkte sind Krähen, Linien sind Hilfen",
    start_label = "Starte die Simulation",
    # [Claude] Hintergrund zum Modell (unter dem Einführungstext). Jeder Eintrag: Stichwort + Erklärung.
    background_heading = "Zum Modell",
    background = list(
        list(term = "Modell",
             text = "Ein eigenes agentenbasiertes Minimalmodell: Jede Krähe ist ein Agent mit Position, Energie und Wissen. Angelehnt an das Datenblatt „Kooperative Raben (ABM + erlernte Kompetenzen)“, nicht mit Felddaten kalibriert. Es zeigt Mechanismen, keine Vorhersagen."),
        list(term = "Kundig",
             text = "Die Krähe kennt eine Form der Unterstützung, etwa Futter teilen, eine geschwächte Nachbarin bewachen oder sie nach einem Konflikt beruhigen. Kundige helfen erschöpften Nachbarinnen; wer dabei zusieht, kann es lernen."),
        list(term = "Schockrisiko",
             text = "Wahrscheinlichkeit pro Tag für ein Ereignis, das viel Kraft kostet: Krankheit, Verletzung (z.\u00a0B. durch Greifvögel oder Verkehr), ein Kälteeinbruch oder ein Tag ohne Futter."),
        list(term = "Energie",
             text = "Grob die körperliche Verfassung, wie man sie an Futterzustand, Fettreserven, Gefieder und Aktivität ablesen würde. 1\u00a0= voll fit, 0\u00a0= tot.")
    ),
    # [Claude] Forschungsbezüge, per Websuche geprüft (13.12.2026).
    # \u00a0 = geschütztes Leerzeichen: Kürzel wie "Soc. B" nicht umbrechen
    background_sources_intro = "Bezüge aus der Forschung: Rabenvögel lernen sozial und reagieren auf Not anderer.",
    background_sources = list(
        list(label = "Cornell, Marzluff &\u00a0Pecoraro (2012): Amerikanerkrähen geben Wissen über gefährliche Menschen weiter. Proc.\u00a0R.\u00a0Soc.\u00a0B",
             url = "https://pmc.ncbi.nlm.nih.gov/articles/PMC3234554/"),
        list(label = "Fraser &\u00a0Bugnyar (2010): Kolkraben trösten Artgenossen nach Konflikten. PLoS\u00a0ONE",
             url = "https://pmc.ncbi.nlm.nih.gov/articles/PMC2868892/")
    )
)

# [Claude] Hintergrund-Block aus default_texts bauen: Überschrift, Stichwort-Liste, Quellen
MODEL_BACKGROUND <- function(texts) {
    FLEX_COL_DIV(
        id = "model-background",
        gap = "gap-sm",
        h2(texts$background_heading, class = "parameter-label"),
        lapply(texts$background, function(entry) {
            p(class = "parameter-description",
              tags$strong(entry$term), " ", entry$text)
        }),
        p(texts$background_sources_intro, class = "parameter-description"),
        tags$ul(
            class = "parameter-description",
            lapply(texts$background_sources, function(source) {
                tags$li(tags$a(href = source$url, target = "_blank", rel = "noopener", source$label))
            })
        )
    )
}

#Layout Function for the UI. We use a fluidPage layout, which is a flexible layout that adapts to the size of the browser window. We use a custom CSS file to style the app. The CSS file is located in the www folder and is called style.css. The CSS file is included in the app using the tags$head() function.
ui <- fluidPage(
    class = "flex-col app-container gap-md",

    tags$head(
        tags$link(rel = "stylesheet", type = "text/css", href = "style.css"),
        # [Claude] Steuerung im Browser: Start/Pause/Stopp, Startwert-Markierung, Neu-Messen der Grafik
        tags$script(src = "crow_controls.js")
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
        # [Claude] Einführung und Modell-Hintergrund gemeinsam in der großen Spalte
        FLEX_COL_DIV(
            id = "app-introduction-text",
            gap = "gap-md",
            class = "split-large",
            p(default_texts$introduction, class = "app-introduction"),
            MODEL_BACKGROUND(default_texts)
        ),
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
                plotOutput("crow_plot", width = "100%", height = "auto"),
                # [Claude] Legende als HTML unter der Grafik, im Stil der Regler-Markierungen
                uiOutput("crow_legend")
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
                # [Claude] Wertebereiche aus CROW_SLIDERS (oben in dieser Datei)
                PARAMETER_ITEM(1, "Parameter1", default_texts$individuals_label, default_texts$parameter_1_instruction,
                               value = CROW_SLIDERS$n_crows$value, min = CROW_SLIDERS$n_crows$min, max = CROW_SLIDERS$n_crows$max),
                PARAMETER_ITEM(2, "Parameter2", default_texts$parameter_2_label, default_texts$parameter_2_instruction,
                               value = CROW_SLIDERS$share_skilled$value, min = CROW_SLIDERS$share_skilled$min, max = CROW_SLIDERS$share_skilled$max),
                PARAMETER_ITEM(3, "Parameter3", default_texts$parameter_3_label, default_texts$parameter_3_instruction,
                               value = CROW_SLIDERS$p_shock$value, min = CROW_SLIDERS$p_shock$min, max = CROW_SLIDERS$p_shock$max)
                # [Claude] Der Geschwindigkeitsregler ist kein Modellparameter mehr, er steht jetzt unten
                # in der Abspiel-Gruppe (#playback-controls). Seine IDs bleiben gleich.
            ),
            # [Claude] ABSPIEL-GRUPPE: getrennt von den Modellparametern.
            # Steht unten in der Controls-Spalte unter den Modellreglern (mt-auto). Button oben, darunter die Geschwindigkeit.
            FLEX_COL_DIV(
                id = "playback-controls",
                gap = "gap-md",
                class = "mt-auto pt-lg",
                #START: Button nach Figma-Komponente "flex-row flex-wrap" (Zustaende per CSS-Klasse, siehe style.css)
                tags$button(
                    id = "start-simulation",
                    type = "button",
                    # [Claude] Klicks verarbeitet www/crow_controls.js (Start/Pause/Stopp), den Zustand setzt der
                    # Server per Klasse (siehe START_BUTTON_STATES); daher kein "action-button" mehr.
                    # [Claude] self-start: links wie im Figma-Design (vorher rechts unten)
                    class = "flex-row gap-compact start-button self-start",
                    tags$span(class = "start-button-icon", `aria-hidden` = "true"),
                    tags$span(default_texts$start_label, class = "button-label")
                ),
                # [Claude] Geschwindigkeit als schlichtes Abspiel-Control: eine Zeile aus Label, duenner Regler
                # und Zahl, ohne Marker und Beschreibung. Die Beschreibung steht als Tooltip (title) bereit.
                # IDs unveraendert (Parameter4_sliderInputId / Parameter4_numericInputId), damit Server-Logik
                # und sync_CONTROL_SLIDER("Parameter4") weiter funktionieren.
                FLEX_ROW_DIV(
                    id = "speed-control",
                    gap = "gap-sm",
                    class = "speed-control",
                    title = default_texts$speed_instruction,
                    tags$label(default_texts$speed_label, `for` = "Parameter4_sliderInputId", class = "parameter-description"),
                    div(
                        class = "parameter-slider speed-slider",
                        sliderInput(
                            inputId = "Parameter4_sliderInputId",
                            label = NULL,
                            value = CROW_SLIDERS$speed$value,
                            min = CROW_SLIDERS$speed$min,
                            max = CROW_SLIDERS$speed$max,
                            ticks = FALSE,
                            width = "100%"
                        )
                    ),
                    div(
                        class = "parameter-value",
                        numericInput(
                            inputId = "Parameter4_numericInputId",
                            label = NULL,
                            value = CROW_SLIDERS$speed$value,
                            min = CROW_SLIDERS$speed$min,
                            max = CROW_SLIDERS$speed$max,
                            step = 1
                        )
                    )
                )
            )
        ),
    ),
)

# [Claude] Markierung für einen Legendeneintrag, nur über CSS-Klassen aus
# www/style.css: Form (.legend-marker--dot/--cross/--line) und Farbe der
# Datenreihe (.legend-marker--skilled/--unskilled/--survivors).
legend_marker <- function(shape, series) {
    tags$span(
        class = paste("legend-marker", paste0("legend-marker--", shape), paste0("legend-marker--", series)),
        `aria-hidden` = "true"
    )
}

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

    # [Claude] Reglerwert lesen; leer oder ungültig (z. B. beim Laden) -> Startwert
    slider_value <- function(input_id, setting) {
        value <- input[[input_id]]
        if (is.null(value) || is.na(value)) setting$value else value
    }

    # [Claude] Modellregler gebündelt, Prozent -> Anteil 0..1, und entprellt:
    # neu gerechnet wird erst, wenn der Regler kurz stillsteht.
    model_params <- debounce(reactive(list(
        n_crows       = slider_value("Parameter1_sliderInputId", CROW_SLIDERS$n_crows),
        share_skilled = slider_value("Parameter2_sliderInputId", CROW_SLIDERS$share_skilled) / 100,
        p_shock       = slider_value("Parameter3_sliderInputId", CROW_SLIDERS$p_shock) / 100
    )), SLIDER_DEBOUNCE_MS)

    # [Claude] Zustand der Animation
    seed <- reactiveVal(1)           # Zufallsstartwert des angezeigten Laufs
    sim <- reactiveVal(NULL)         # Ergebnis von sim_crows()
    day <- reactiveVal(0)            # angezeigter Tag
    mode <- reactiveVal("idle")      # "idle", "running", "paused" oder "finished"
    start_params <- reactiveVal(NULL) # Reglerwerte, mit denen der Lauf startet

    set_mode <- function(new_mode) {
        mode(new_mode)
        session$sendCustomMessage("start-button-state", START_BUTTON_STATES[[new_mode]])
    }

    show_new_run <- function() {
        sim(sim_crows(start_params(), seed = seed()))
        day(0)
    }

    # ---------------------------------------------------------------------
    # [Claude] Mitlaufende Regler
    # Während der Animation zeigen "Anzahl der Individuen" und "Anteil
    # Kundige" den Wert des angezeigten Tags. Diese Änderungen kommen vom
    # Server, nicht von der Person, und dürfen keinen neuen Lauf auslösen.
    # Darum merkt sich der Server, welche Werte er selbst gesetzt hat
    # ("Echo"); nur abweichende Werte gelten als Eingabe der Person.
    # ---------------------------------------------------------------------
    FOLLOWING_SLIDERS <- c(n_crows = "Parameter1_sliderInputId",
                           share_skilled = "Parameter2_sliderInputId")
    ECHO_MEMORY <- 5   # so viele zuletzt gesetzte Werte je Regler gelten als Echo
    pushed <- list(n_crows = numeric(0), share_skilled = numeric(0))

    is_echo <- function(name, value) value %in% pushed[[name]]

    push_slider <- function(name, value) {
        if (length(pushed[[name]]) > 0 && tail(pushed[[name]], 1) == value) return()
        pushed[[name]] <<- tail(c(pushed[[name]], value), ECHO_MEMORY)
        updateSliderInput(session, FOLLOWING_SLIDERS[[name]], value = value)
    }

    # Werte für die Regler: an Tag 0 die Startwerte, sonst der Zustand des Tags
    slider_values_for_day <- function() {
        start <- start_params()
        if (day() == 0) {
            return(list(n_crows = start$n_crows, share_skilled = round(start$share_skilled * 100)))
        }
        today <- sim()$summary[day() + 1, ]
        n <- length(sim()$x)
        list(n_crows = round(today$alive * n),                    # Lebende
             share_skilled = round(today$skilled_alive * 100))    # % der Startpopulation, wie die Kurve
    }

    observe({
        req(sim(), start_params())
        values <- slider_values_for_day()
        isolate({
            push_slider("n_crows", values$n_crows)
            push_slider("share_skilled", values$share_skilled)
        })
    })

    # Startwert-Markierung im Browser setzen, sobald ein neuer Start feststeht
    observeEvent(start_params(), {
        start <- start_params()
        session$sendCustomMessage("slider-start-marks", list(
            Parameter1_sliderInputId = start$n_crows,
            Parameter2_sliderInputId = round(start$share_skilled * 100)
        ))
    })

    # Fasst die Person einen mitlaufenden Regler an, stoppt die Animation
    # sofort (Meldung aus www/crow_controls.js). Den neuen Wert übernimmt
    # danach die Vorschau unten.
    observeEvent(input$following_slider_grabbed, {
        if (mode() != "idle") set_mode("idle")
    })

    # [Claude] Vorschau: Eine Änderung durch die Person an Anzahl, Kundigen
    # oder Schockrisiko wird zum neuen Startwert, und Tag 0 dieses Laufs wird
    # gezeigt. Echos der mitlaufenden Regler werden ignoriert.
    observeEvent(model_params(), {
        new <- model_params()
        old <- start_params()
        echo_only <- !is.null(old) &&
            is_echo("n_crows", new$n_crows) &&
            is_echo("share_skilled", round(new$share_skilled * 100)) &&
            new$p_shock == old$p_shock
        if (echo_only) return()

        # Ein mitlaufender Regler, den die Person nicht angefasst hat, zeigt
        # noch einen Zwischenstand; für den neuen Start gilt sein Startwert.
        if (!is.null(old) && day() > 0) {
            if (is_echo("n_crows", new$n_crows)) new$n_crows <- old$n_crows
            if (is_echo("share_skilled", round(new$share_skilled * 100))) new$share_skilled <- old$share_skilled
        }

        pushed$n_crows <<- numeric(0)        # Echo-Gedächtnis leeren: neuer Lauf, neue Werte
        pushed$share_skilled <<- numeric(0)
        set_mode("idle")
        start_params(new)
        show_new_run()
    })

    # [Claude] Start-Button als Zustandsautomat (Klicks kommen aus www/crow_controls.js)
    #   idle     + Klick  -> running  (war der Lauf schon gezeigt: neuer Zufallslauf)
    #   running  + Klick  -> paused
    #   paused   + Play   -> running  (macht am selben Tag weiter)
    #   finished + Play   -> running  (neuer Zufallslauf mit denselben Startwerten)
    #   paused/finished + Stopp -> idle (Tag 0, Regler zurück auf die Startwerte)
    start_new_random_run <- function() {
        seed(seed() + 1)
        show_new_run()
    }

    observeEvent(input$start_button, {
        action <- input$start_button
        current <- mode()
        if (current == "running") {
            set_mode("paused")
        } else if (current %in% c("paused", "finished") && action == "stop") {
            day(0)
            set_mode("idle")
        } else if (current == "paused") {
            set_mode("running")
        } else {                                  # idle oder finished
            if (day() > 0) start_new_random_run()
            set_mode("running")
        }
    })

    # [Claude] Animation: Bild für Bild weiterschalten, solange mode = running.
    #   Pause  = max(MIN_FRAME_MS, 1000 / Tage pro Sekunde)
    #   Sprung = Tage pro Sekunde * Pause in Sekunden, mindestens 1 Tag
    # Hohe Geschwindigkeit überspringt also Tage, statt die Pause zu verkürzen.
    # Weil der Geschwindigkeitsregler hier gelesen wird, wirkt er sofort.
    # Am letzten Tag zeigt der Button "Starte Simulation neu" (finished); die
    # Regler zeigen dann den Endstand, die Markierung den Startwert.
    observe({
        req(mode() == "running")
        speed <- max(CROW_SLIDERS$speed$min, slider_value("Parameter4_sliderInputId", CROW_SLIDERS$speed))
        pause_ms <- max(MIN_FRAME_MS, 1000 / speed)
        days_per_frame <- max(1, round(speed * pause_ms / 1000))
        invalidateLater(round(pause_ms))

        isolate({
            last_day <- sim()$params$n_days
            if (day() < last_day) {
                day(min(day() + days_per_frame, last_day))
            } else {
                set_mode("finished")
            }
        })
    })

    # [Claude] Grafik des angezeigten Tags in der gewählten Ansicht
    output$crow_plot <- renderPlot(
        {
            req(sim())
            plot_crows(sim(), day(), view = input$animation_view)
        },
        height = function() {
            width <- session$clientData$output_crow_plot_width
            if (is.null(width) || width <= 0) PLOT_FALLBACK_HEIGHT else round(width * PLOT_HEIGHT_RATIO)
        },
        res = PLOT_RESOLUTION
    )

    # [Claude] Legende als HTML: Markierungen und Schrift wie bei den Reglern,
    # Inhalt aus crow_legend_items() (R/plot_crows.R), Farben über CSS-Klassen.
    output$crow_legend <- renderUI({
        items <- crow_legend_items(input$animation_view)
        FLEX_ROW_WRAP_DIV(
            id = "crow-legend",
            gap = "gap-md",
            lapply(seq_len(nrow(items)), function(i) {
                FLEX_ROW_SPAN(
                    gap = "gap-xs",
                    legend_marker(items$shape[i], items$series[i]),
                    tags$span(items$label[i], class = "parameter-description")
                )
            })
        )
    })
}

shinyApp(ui = ui, server = server)