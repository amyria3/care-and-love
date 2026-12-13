# =============================================================================
# [Claude] Zeichnung eines Simulationstags (Code von Claude, 13.12.2026)
# =============================================================================
# Links das Feld mit allen Krähen an Tag `day`, rechts der Verlauf bis `day`.
#   view = "Wellbeing": Farbe = Energie, Kurven = Energie und Überlebende
#   view = "Skills":    Farbe = kundig/unkundig, Kurve = Anteil Kundige
# Nur Base-Grafik, damit die App auch in Shinylive (webR) läuft.
# =============================================================================

# [Claude] Farben aus www/style.css (Primitives), keine Transparenz
# Hintergrund = Seitenfarbe, damit die Grafik nahtlos in der Animationsfläche sitzt.
crow_colors <- list(
    background = "#FFFCF2",  # --color-surface-primary (= --color-yellowish-white)
    ink        = "#121212",  # --color-almost-black
    secondary  = "#A0A9B0",  # --color-blueish-gray: Hilfe-Linien, Kurve "Überlebende"
    accent     = "#00FF37"   # --color-signal-green
)

# [Claude] Größen der Zeichenelemente (Vielfache der Standardgröße)
CROW_POINT_SIZE <- 2.2   # Krähen im Feld
LEGEND_POINT_SIZE <- 1.6 # Krähen in der Legende
DEAD_MARK_SIZE <- 1.2    # Kreuz für tote Krähen
DEAD_MARK_WIDTH <- 1.5   # Strichstärke des Kreuzes
LINE_WIDTH <- 3          # Kurven im Verlauf
HELP_LINE_WIDTH <- 3     # Linien für Hilfen


#' [Claude] Zeichnet Feld und Verlauf für einen Tag eines sim_crows()-Ergebnisses.
#' @param sim  Ergebnis von sim_crows()
#' @param day  Tag 0..n_days
#' @param view "Wellbeing" oder "Skills" (Wert von input$animation_view)
plot_crows <- function(sim, day, view = "Wellbeing") {
    old_par <- par(no.readonly = TRUE)
    on.exit(par(old_par))               # Grafikeinstellungen danach zurücksetzen

    layout(matrix(1:2, nrow = 1), widths = c(1.1, 1))
    par(bg = crow_colors$background, fg = crow_colors$ink,
        col.axis = crow_colors$ink, col.lab = crow_colors$ink, family = "sans")

    draw_field(sim, day, view)
    draw_timeline(sim, day, view)
}


#' [Claude] Linke Hälfte: Krähen im Feld, Hilfen des Tages, Legende.
draw_field <- function(sim, day, view) {
    row <- day + 1                      # Matrixzeile 1 = Tag 0
    energy <- sim$energy[row, ]
    alive <- !is.na(energy)
    helps <- sim$helps[[row]]

    par(mar = c(3, 1, 2, 1))            # unten Platz für die Legende
    plot(NA, xlim = c(0, 1), ylim = c(0, 1), asp = 1, axes = FALSE,
         xlab = "", ylab = "")
    title(main = paste("Tag", day), adj = 0, font.main = 1, cex.main = 1)

    # Hilfen als Linien von Helferin zu Empfängerin (unter den Punkten)
    segments(sim$x[helps$from], sim$y[helps$from],
             sim$x[helps$to], sim$y[helps$to],
             col = crow_colors$secondary, lwd = HELP_LINE_WIDTH)

    points(sim$x[!alive], sim$y[!alive], pch = 4, col = crow_colors$ink,
           cex = DEAD_MARK_SIZE, lwd = DEAD_MARK_WIDTH)

    fill <- crow_fill(energy, sim$skilled[row, ], view)
    points(sim$x[alive], sim$y[alive], pch = 21, cex = CROW_POINT_SIZE,
           bg = fill[alive], col = crow_colors$ink)

    draw_field_legend(view)
}


#' [Claude] Füllfarbe je Krähe.
#' Skills: grün = kundig, schwarz = unkundig.
#' Wellbeing: stufenloser Verlauf von schwarz (E = 0) nach grün (E = 1).
crow_fill <- function(energy, skilled, view) {
    if (view == "Skills") {
        return(ifelse(skilled, crow_colors$accent, crow_colors$ink))
    }
    ramp <- grDevices::colorRamp(c(crow_colors$ink, crow_colors$accent))
    rgb_values <- ramp(pmin(pmax(energy, 0), 1))   # NA (tot) ergibt NA-Zeile
    fill <- rep(NA_character_, length(energy))
    ok <- !is.na(energy)
    fill[ok] <- grDevices::rgb(rgb_values[ok, , drop = FALSE], maxColorValue = 255)
    fill
}


#' [Claude] Legende unter dem Feld. xpd = NA erlaubt Zeichnen außerhalb der Plotfläche.
draw_field_legend <- function(view) {
    color_labels <- if (view == "Skills") {
        c("kundig", "unkundig")
    } else {
        c("viel Energie", "wenig Energie")
    }
    legend(x = 0.5, y = -0.04, xjust = 0.5, yjust = 1, xpd = NA, horiz = TRUE,
           bty = "n", cex = 0.9,
           legend = c(color_labels, "tot", "Hilfe heute"),
           pch    = c(21, 21, 4, NA),
           pt.bg  = c(crow_colors$accent, crow_colors$ink, NA, NA),
           pt.cex = c(LEGEND_POINT_SIZE, LEGEND_POINT_SIZE, DEAD_MARK_SIZE, NA),
           lty    = c(NA, NA, NA, 1),
           lwd    = c(NA, NA, DEAD_MARK_WIDTH, HELP_LINE_WIDTH),
           col    = c(crow_colors$ink, crow_colors$ink, crow_colors$ink, crow_colors$secondary))
}


#' [Claude] Rechte Hälfte: Kennzahlen von Tag 0 bis `day`.
draw_timeline <- function(sim, day, view) {
    history <- sim$summary[seq_len(day + 1), ]

    par(mar = c(3, 3, 2, 1), mgp = c(1.8, 0.5, 0), tcl = -0.3)
    plot(NA, xlim = c(0, sim$params$n_days), ylim = c(0, 1),
         xlab = "Tag", ylab = "", las = 1, bty = "l")

    if (view == "Skills") {
        title(main = "Anteil Kundige", adj = 0, font.main = 1, cex.main = 1)
        # Grün auf hellem Grund ist kontrastarm: dunkle Kontur unterlegen
        lines(history$day, history$share_skilled, col = crow_colors$ink, lwd = LINE_WIDTH + 2)
        lines(history$day, history$share_skilled, col = crow_colors$accent, lwd = LINE_WIDTH)
    } else {
        title(main = "Energie (lebende) / Überlebende", adj = 0, font.main = 1, cex.main = 1)
        lines(history$day, history$alive, col = crow_colors$secondary, lwd = LINE_WIDTH)
        lines(history$day, history$mean_energy, col = crow_colors$ink, lwd = LINE_WIDTH)
        legend("bottomleft", legend = c("Energie", "Überlebende"),
               col = c(crow_colors$ink, crow_colors$secondary), lwd = LINE_WIDTH, bty = "n")
    }
}
