
# We are building a custom control Component.
# We build it from components included in Shiny. To make them work together, we need observers. These are in app.R

CONTROL_SLIDER <- function(componentId, label, numericLabel, value, min, max) {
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
}