
library(shiny)
source(file="ui_control.R", local=TRUE)

default_texts <-list (
    title = "Care & Life Simulator",
    subtitle = "in Crawl population",
    introduction = "Diese Simulation stellt da,  wie es einer Krähenpopulation so geht, je nach dem wie viele Mitglieder der Krähen-Community bestimmte Verhaltensweisen kennen (oder eben nicht)."
 )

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
    div(
        class = "flex-col gap-compact gap-md mt-md mb-md",
        h2("Parameter der Simulation", class = "visually-hidden"),
        p("Hier können Sie die Parameter der Simulation einstellen."),
        div(
            class = "parameter-slider",
            control_slider(inputId = "parameter", label = "Parameter", value = 50, min = 0, max = 100)
        )
    )
)

server <- function(input, output, session) {
}

shinyApp(ui = ui, server = server)