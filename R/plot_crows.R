# =============================================================================
# [Claude] Zeichnung eines Simulationstags (Code von Claude, 13.12.2026)
# =============================================================================
# Links das Feld mit allen Krähen an Tag `day`, rechts der Verlauf bis `day`.
#   view = "Wellbeing": Farbe = Energie, Kurven = Energie und Überlebende
#   view = "Skills":    Farbe = kundig/unkundig, Kurve = Anteil Kundige
# Nur Base-Grafik, damit die App auch in Shinylive (webR) läuft.
# =============================================================================

# [Claude] Farben passend zu den Tokens in www/style.css, keine Transparenz.
# Die Grafik braucht Hexwerte, weil R keine CSS-Variablen lesen kann.
# Ändert sich ein Token in style.css, hier den Wert nachziehen.
crow_colors <- list(
    background = "#FFFCF2",  # --color-surface-primary: Seitenfarbe, Grafik sitzt nahtlos in der Fläche
    ink        = "#121212",  # --color-font-primary: Achsen, Text, Rahmen, Konturen
    skilled    = "#00FF37",  # --color-data-skilled: kundig, viel Energie, Hilfe
    unskilled  = "#121212",  # --color-data-unskilled: unkundig, wenig Energie, tot, Energie-Kurve
    survivors  = "#A0A9B0"   # --color-data-survivors: Überlebende, Feldrahmen
)

# [Claude] Größen der Zeichenelemente (Vielfache der Standardgröße)
CROW_POINT_SIZE <- 2.6   # Krähen im Feld
DEAD_MARK_SIZE <- 1.2    # Kreuz für tote Krähen
DEAD_MARK_WIDTH <- 1.5   # Strichstärke des Kreuzes
LINE_WIDTH <- 3          # Kurven im Verlauf
HELP_LINE_WIDTH <- 3     # Linien für Hilfen
CONTOUR_EXTRA_WIDTH <- 2 # so viel breiter ist die dunkle Kontur grüner Linien

# [Claude] Anordnung (Ränder in Textzeilen: unten, links, oben, rechts)
PANEL_MARGINS_FIELD    <- c(2, 0.05, 2, 1.5) # links bündig mit Schalter und Legende (0.05: Rahmenlinie nicht abschneiden)
PANEL_MARGINS_TIMELINE <- c(2, 3, 2, 2.5)    # links Platz für die y-Achse, rechts für "Tag"
# unten in beiden Hälften gleich hoch, damit Feldrahmen und x-Achse auf einer Linie enden
FIELD_PADDING <- 0.05   # Abstand der Krähen zum Feldrahmen (Feld = Einheitsquadrat)


#' [Claude] Zeichnet einen Tag eines sim_crows()-Ergebnisses.
#' Links das Feld, rechts der Verlauf. Die Legende ist kein Teil der Grafik,
#' sondern HTML (crow_legend_items() + LEGEND im Server), damit sie dieselben
#' Markierungspunkte und Schriften wie die Regler nutzt.
#' @param sim  Ergebnis von sim_crows()
#' @param day  Tag 0..n_days
#' @param view "Wellbeing" oder "Skills" (Wert von input$animation_view)
plot_crows <- function(sim, day, view = "Wellbeing") {
    old_par <- par(no.readonly = TRUE)
    on.exit(par(old_par))               # Grafikeinstellungen danach zurücksetzen

    layout(matrix(1:2, nrow = 1), widths = c(1, 1))
    par(bg = crow_colors$background, fg = crow_colors$ink,
        col.axis = crow_colors$ink, col.lab = crow_colors$ink, family = "sans")

    draw_field(sim, day, view)
    draw_timeline(sim, day, view)
}


#' [Claude] Feld: Krähen, Hilfen des Tages, dünner Rahmen.
#' Gleiche Ränder oben/unten wie der Verlauf, damit Rahmen und x-Achse
#' auf einer Linie enden.
draw_field <- function(sim, day, view) {
    row <- day + 1                      # Matrixzeile 1 = Tag 0
    energy <- sim$energy[row, ]
    alive <- !is.na(energy)
    helps <- sim$helps[[row]]

    par(mar = PANEL_MARGINS_FIELD)
    plot(NA, xlim = c(-FIELD_PADDING, 1 + FIELD_PADDING),
         ylim = c(-FIELD_PADDING, 1 + FIELD_PADDING),
         xaxs = "i", yaxs = "i", axes = FALSE, xlab = "", ylab = "")
    box(col = crow_colors$survivors)
    title(main = field_title(sim, day), adj = 0, font.main = 1, cex.main = 1)

    # Hilfen als grüne Linien von Helferin zu Empfängerin (unter den Punkten).
    # Grün, weil Hilfe angewandtes Wissen ist; dunkle Kontur für Kontrast.
    draw_with_contour(function(col, lwd) {
        segments(sim$x[helps$from], sim$y[helps$from],
                 sim$x[helps$to], sim$y[helps$to], col = col, lwd = lwd)
    }, HELP_LINE_WIDTH)

    points(sim$x[!alive], sim$y[!alive], pch = 4, col = crow_colors$unskilled,
           cex = DEAD_MARK_SIZE, lwd = DEAD_MARK_WIDTH)

    fill <- crow_fill(energy, sim$skilled[row, ], view)
    points(sim$x[alive], sim$y[alive], pch = 21, cex = CROW_POINT_SIZE,
           bg = fill[alive], col = crow_colors$ink)
}


#' [Claude] Füllfarbe je Krähe.
#' Skills: grün = kundig, schwarz = unkundig.
#' Wellbeing: stufenloser Verlauf von schwarz (E = 0) nach grün (E = 1).
crow_fill <- function(energy, skilled, view) {
    if (is_skills_view(view)) {
        return(ifelse(skilled, crow_colors$skilled, crow_colors$unskilled))
    }
    ramp <- grDevices::colorRamp(c(crow_colors$unskilled, crow_colors$skilled))
    rgb_values <- ramp(pmin(pmax(energy, 0), 1))   # NA (tot) ergibt NA-Zeile
    fill <- rep(NA_character_, length(energy))
    ok <- !is.na(energy)
    fill[ok] <- grDevices::rgb(rgb_values[ok, , drop = FALSE], maxColorValue = 255)
    fill
}


#' [Claude] Verlauf: Kennzahlen von Tag 0 bis `day`.
draw_timeline <- function(sim, day, view) {
    history <- sim$summary[seq_len(day + 1), ]

    par(mar = PANEL_MARGINS_TIMELINE, mgp = c(1.8, 0.5, 0), tcl = -0.3)
    plot(NA, xlim = c(0, sim$params$n_days), ylim = c(0, 1),
         xlab = "", ylab = "", las = 1, bty = "l")
    # Achsenbeschriftung rechts neben dem Ende der x-Achse statt zentriert darunter
    text(par("usr")[2], par("usr")[3], "Tag", pos = 4, xpd = NA)

    # Alle Kurven sind Anteile der Startpopulation; "Überlebende" ist in
    # beiden Ansichten die Obergrenze, an der man die anderen Kurven misst.
    title(main = "Anteil der Startpopulation", adj = 0, font.main = 1, cex.main = 1)
    lines(history$day, history$alive, col = crow_colors$survivors, lwd = LINE_WIDTH)
    if (is_skills_view(view)) {
        draw_with_contour(function(col, lwd) {
            lines(history$day, history$skilled_alive, col = col, lwd = lwd)
        }, LINE_WIDTH)
    } else {
        lines(history$day, history$energy, col = crow_colors$unskilled, lwd = LINE_WIDTH)
    }

    # Aussterben sichtbar markieren, sobald die Animation dort angekommen ist
    gone <- extinction_day(history)
    if (!is.na(gone) && length(sim$x) > 0) {   # bei 0 Krähen gibt es nichts, das ausstirbt
        abline(v = gone, lty = 2, col = crow_colors$ink)
        text(gone, 1, "ausgestorben", pos = 4, cex = 0.9, xpd = NA)
    }
}


#' [Claude] Titel über dem Feld, mit Hinweis, wenn keine Krähe mehr lebt.
field_title <- function(sim, day) {
    if (length(sim$x) == 0) return(paste("Tag", day, "\u00b7 keine Kr\u00e4hen"))
    if (sim$summary$alive[day + 1] == 0) return(paste("Tag", day, "\u00b7 alle tot"))
    paste("Tag", day)
}


#' [Claude] TRUE nur bei "Skills"; fängt auch NULL ab (Switch noch nicht geladen).
is_skills_view <- function(view) identical(view, "Skills")


#' [Claude] Zeichnet eine grüne Linie mit dunkler Kontur.
#' Grün auf hellem Grund ist kontrastarm, darum erst breit in Schwarz,
#' dann schmaler in Grün darüber.
#' @param draw Funktion(col, lwd), die die eigentliche Linie zeichnet
draw_with_contour <- function(draw, lwd) {
    draw(crow_colors$ink, lwd + CONTOUR_EXTRA_WIDTH)
    draw(crow_colors$skilled, lwd)
}


#' [Claude] Inhalt der Legende je Ansicht, als Daten statt als Zeichnung.
#' shape:  "dot" (Krähe), "cross" (tot), "line" (Linie/Kurve)
#' series: Datenreihe = Farb-Token (skilled, unskilled, survivors)
#' Beide Werte werden im Server zu CSS-Klassen (.legend-marker--<shape>,
#' .legend-marker--<series>) aus www/style.css.
crow_legend_items <- function(view) {
    if (is_skills_view(view)) {
        data.frame(
            label  = c("kundig", "unkundig", "tot", "Hilfe heute", "kundig und lebend", "Überlebende"),
            shape  = c("dot", "dot", "cross", "line", "line", "line"),
            series = c("skilled", "unskilled", "unskilled", "skilled", "skilled", "survivors")
        )
    } else {
        data.frame(
            label  = c("viel Energie", "wenig Energie", "tot", "Hilfe heute", "\u00d8 Energie (Tote = 0)", "Überlebende"),
            shape  = c("dot", "dot", "cross", "line", "line", "line"),
            series = c("skilled", "unskilled", "unskilled", "skilled", "unskilled", "survivors")
        )
    }
}
