# =============================================================================
# [Claude] Zeichnung eines Simulationstags (Code von Claude, 13.12.2026)
# =============================================================================
# Links: das Feld mit allen Krähen an Tag `day`.
# Rechts: Verlauf der Kennzahlen von Tag 0 bis `day`.
# view = "Wellbeing": Farbe = Energie, Kurven = Energie und Überlebensrate.
# view = "Skills":    Farbe = kundig/unkundig, Kurve = Anteil Kundige.
# Nur Base-Grafik, damit die App auch in Shinylive (webR) läuft.
# =============================================================================

# [Claude] Farben aus www/style.css (Primitives), keine Transparenz
crow_colors <- list(
    background = "#A0A9B0",  # --color-blueish-gray (Platzhalterfläche)
    ink        = "#121212",  # --color-almost-black
    light      = "#FFFCF2",  # --color-yellowish-white
    accent     = "#00FF37"   # --color-signal-green
)

#' [Claude] Zeichnet Feld und Verlauf für einen Tag eines sim_crows()-Ergebnisses.
#' @param sim  Ergebnis von sim_crows()
#' @param day  Tag 0..n_days
#' @param view "Wellbeing" oder "Skills" (Wert von input$animation_view)
plot_crows <- function(sim, day, view = "Wellbeing") {
    col <- crow_colors
    row <- day + 1                      # Matrixzeile 1 = Tag 0
    energy <- sim$energy[row, ]
    alive <- !is.na(energy)
    skilled <- sim$skilled[row, ]
    s <- sim$summary[seq_len(row), ]

    old_par <- par(no.readonly = TRUE)
    on.exit(par(old_par))               # Grafikeinstellungen danach zurücksetzen
    layout(matrix(1:2, nrow = 1), widths = c(1.1, 1))
    par(bg = col$background, fg = col$ink, col.axis = col$ink,
        col.lab = col$ink, family = "sans", cex = 1)

    # --- Feld ----------------------------------------------------------------
    par(mar = c(3, 1, 2, 1))  # [Claude] unten Platz für die Legende
    plot(NA, xlim = c(0, 1), ylim = c(0, 1), asp = 1, axes = FALSE,
         xlab = "", ylab = "")
    title(main = paste("Tag", day), adj = 0, font.main = 1, cex.main = 1)

    # Hilfen dieses Tages als Linien von Helferin zu Empfängerin
    h <- sim$helps[[row]]
    if (nrow(h) > 0) {
        segments(sim$x[h$from], sim$y[h$from], sim$x[h$to], sim$y[h$to],
                 col = col$light, lwd = 2)
    }

    # Tote Krähen als kleines Kreuz
    points(sim$x[!alive], sim$y[!alive], pch = 4, col = col$ink, cex = 1.2, lwd = 1.5)

    # Lebende Krähen: Füllfarbe je nach Ansicht
    if (view == "Skills") {
        fill <- ifelse(skilled, col$accent, col$ink)
    } else {
        ramp <- grDevices::colorRampPalette(c(col$ink, col$accent))(101)
        fill <- ramp[round(pmin(pmax(energy, 0), 1) * 100) + 1]
    }
    points(sim$x[alive], sim$y[alive], pch = 21, cex = 2.2,
           bg = fill[alive], col = col$ink)

    # [Claude] Legende unter dem Feld: erklärt Farben, Kreuz und Linie.
    # xpd = NA erlaubt das Zeichnen außerhalb der Plotfläche.
    if (view == "Skills") {
        labels <- c("kundig", "unkundig")
    } else {
        labels <- c("viel Energie", "wenig Energie")
    }
    legend(x = 0.5, y = -0.04, xjust = 0.5, yjust = 1, xpd = NA, horiz = TRUE,
           bty = "n", cex = 0.9,
           legend = c(labels, "tot", "Hilfe heute"),
           pch    = c(21, 21, 4, NA),
           pt.bg  = c(col$accent, col$ink, NA, NA),
           pt.cex = c(1.6, 1.6, 1.2, NA),
           lty    = c(NA, NA, NA, 1),
           lwd    = c(NA, NA, 1.5, 2),
           col    = c(col$ink, col$ink, col$ink, col$light))

    # --- Verlauf -------------------------------------------------------------
    par(mar = c(3, 3, 2, 1), mgp = c(1.8, 0.5, 0), tcl = -0.3)
    n_days <- sim$params$n_days
    plot(NA, xlim = c(0, n_days), ylim = c(0, 1), xlab = "Tag", ylab = "",
         las = 1, bty = "l")
    if (view == "Skills") {
        lines(s$day, s$share_skilled, col = col$accent, lwd = 3)
        title(main = "Anteil Kundige", adj = 0, font.main = 1, cex.main = 1)
    } else {
        lines(s$day, s$alive, col = col$light, lwd = 3)
        lines(s$day, s$mean_energy, col = col$ink, lwd = 3)
        title(main = "Energie (lebende) / Überlebende", adj = 0,
              font.main = 1, cex.main = 1)
        legend("bottomleft", legend = c("Energie", "Überlebende"),
               col = c(col$ink, col$light), lwd = 3, bty = "n")
    }
}
