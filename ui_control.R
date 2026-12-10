
# We are building a custom control Component.
# We build it from components included in Shiny. To make them work together, we need observers. These are in app.R

# Mindestbreite im Wrap-Kontext: 14rem (224px) = Zahlenfeld (6rem) + Abstand (1rem) + Platz fuer den Slider.
# Ergebnis: Handys 1 pro Zeile, kleine Tablets 2, groessere Bildschirme alle nebeneinander.
CONTROL_SLIDER <- function(componentId, label, numericLabel, value, min, max) {
    div(
        class = "parameter-slider",
        style = "flex: 1 1 14rem; min-width: 14rem;",
        div(
            class = "parameter-control",
            sliderInput(
                inputId = paste0(componentId, "_sliderInputId"),
                label = label,
                value = value,
                min = min,
                max = max,
                width = "100%"
            ),
            numericInput(
                inputId = paste0(componentId, "_numericInputId"),
                label = numericLabel,
                value = value,
                min = min,
                max = max,
                step = 1
            )
        )
    )
}
