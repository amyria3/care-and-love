library(shiny)
source(file="ui_control.R", local=TRUE)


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

    tags$head(
        tags$link(rel = "stylesheet", type = "text/css", href = "style.css")
    ),
    class = "flex-col app-container gap-compact",

    #Header
    div(
        class = "flex-col gap-xs padding-bottom-md",
        h1(default_texts$title, class = "app-title"),
        p(default_texts$subtitle, class = "app-subtitle")
    ),
    div(
        class = "flex-row-wrap gap-compact mb-xl",
        p(default_texts$introduction, class = "app-introduction"),
        img(src = "images/crowl.png", class = "app-introduction-image")
    ),

    #Controls
    span(default_texts$parameter_controller, class = "flex-col gap-compact gap-md mt-md mb-md",
        h2(default_texts$parameter_heading, class = "visually-hidden"),
        p(default_texts$parameter_instruction),
        div(
            class = "parameter-slider",
            CONTROL_SLIDER(
                componentId = "NumberOfIndividuals",
                label = default_texts$individuals_label,
                numericLabel = default_texts$numeric_label,
                value = 50,
                min = 0,
                max = 100
            )
        )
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