
control_slider <- function(inputId, label, value, min, max) {
    sliderInput(
        inputId = inputId,
        label = label,
        value = value,
        min = min,
        max = max
    )
}
