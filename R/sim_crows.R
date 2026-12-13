# =============================================================================
# [Claude] Minimales agentenbasiertes Krähenmodell (Code von Claude, 13.12.2026)
# =============================================================================
#
# Idee in einem Satz:
#   Jede Krähe hat Energie (Wohlbefinden). Zufällige Schocks kosten Energie.
#   Krähen, die eine Hilfe-Verhaltensweise kennen, helfen erschöpften
#   Nachbarinnen. Wer Hilfe beobachtet, kann das Verhalten lernen.
#
# Ablauf pro Tag (Reihenfolge = Reihenfolge im Code):
#   1. Erholung   E <- E + r * (1 - E)
#                 Anker: Je größer die Lücke zum Optimum, desto mehr wird
#                 aufgeholt (wie Abkühlen nach Newton). Ohne Schocks
#                 nähert sich jede Krähe stabil E = 1 an (Grunddynamik).
#   2. Schock     Mit Wahrscheinlichkeit p_shock verliert eine Krähe
#                 shock_size Energie (Krankheit, Verletzung, Futtermangel).
#   3. Hilfe      Eine Krähe in Not (E < need_threshold) bekommt Hilfe von
#                 der fittesten kundigen Nachbarin (Abstand < radius,
#                 E > help_threshold).
#                 Empfängerin +help_gain, Helferin -help_cost.
#                 Anker: Hilfe lohnt sich nur, weil Wissen den Wert
#                 vervielfacht (gain > cost). Die Kosten bilden die
#                 Erschöpfung der Helferin ab; erschöpfte Krähen helfen
#                 nicht mehr (help_threshold).
#   4. Lernen     Unkundige Nachbarinnen, die eine Hilfe beobachten,
#                 lernen das Verhalten mit Wahrscheinlichkeit p_learn.
#                 Anker: Lernen ist an beobachtete Hilfe gekoppelt, Wissen
#                 breitet sich also nur aus, wo tatsächlich geholfen wird.
#   5. Tod        E <= 0 -> Krähe stirbt. Keine Geburten (kurzer Zeitraum).
#
# Annahmen und Grenzen:
#   - Positionen sind fest (kein Bewegen), Nachbarschaft = Abstand im Feld.
#   - Eine Hilfe pro Krähe in Not und Tag; jede Helferin hilft höchstens
#     einmal pro Tag.
#   - Wissen geht nicht verloren, es gibt keine Trittbrettfahrer.
#   - Kennzahlen zum Wohlbefinden beziehen sich auf lebende Krähen, die
#     Überlebensrate wird getrennt ausgewiesen (gegen Survivorship Bias).
#   - Alle Zahlenwerte sind plausible Setzungen, nicht empirisch kalibriert.
#
# Nur Base R, damit die App auch in Shinylive (webR) läuft.
# =============================================================================


#' [Claude] Standardwerte der festen Modellparameter.
#' Die drei Regler der App überschreiben n_crows, share_skilled, p_shock.
crow_defaults <- function() {
    list(
        n_crows        = 40,    # Anzahl Krähen
        share_skilled  = 0.10,  # Anteil Kundige zu Beginn (0..1)
        p_shock        = 0.08,  # Schockwahrscheinlichkeit pro Krähe und Tag
        n_days         = 100,   # Simulationsdauer in Tagen
        recovery       = 0.05,  # r: Anteil der Lücke zu E = 1, der pro Tag aufgeholt wird
        shock_size     = 0.35,  # Energieverlust pro Schock
        need_threshold = 0.40,  # unter diesem Wert braucht eine Krähe Hilfe
        help_threshold = 0.60,  # über diesem Wert kann eine Kundige helfen
        help_gain      = 0.20,  # Energiegewinn der Empfängerin
        help_cost      = 0.05,  # Energieverlust der Helferin
        radius         = 0.25,  # Nachbarschaftsradius im Einheitsquadrat
        p_learn        = 0.20   # Lernwahrscheinlichkeit pro beobachteter Hilfe
    )
}


#' [Claude] Simuliert die Population und speichert jeden Tag.
#'
#' @param params Liste, wird mit crow_defaults() aufgefüllt.
#' @param seed   Zufallsstartwert, damit ein Lauf reproduzierbar ist.
#' @return Liste mit
#'   x, y     Positionen (Vektor, Länge n)
#'   energy   Matrix [Tag 0..n_days, Krähe] mit Energie (NA = tot)
#'   skilled  Matrix [Tag 0..n_days, Krähe] TRUE/FALSE (kundig)
#'   helps    Liste je Tag: data.frame(from, to) der Hilfen dieses Tages
#'   summary  data.frame je Tag: alive, mean_energy, share_skilled, n_helps
#'   params   die verwendeten Parameter
sim_crows <- function(params = list(), seed = 1) {
    p <- modifyList(crow_defaults(), params)
    set.seed(seed)

    n <- max(1, round(p$n_crows))
    n_days <- p$n_days

    # --- Startzustand --------------------------------------------------------
    x <- runif(n)
    y <- runif(n)
    energy <- runif(n, 0.6, 1.0)                 # alle starten gesund
    skilled <- seq_len(n) <= round(p$share_skilled * n)
    skilled <- sample(skilled)                   # Kundige zufällig verteilen
    alive <- rep(TRUE, n)

    # Nachbarschaft einmal berechnen (Positionen ändern sich nicht)
    dist <- as.matrix(stats::dist(cbind(x, y)))
    neighbours <- dist < p$radius & dist > 0     # n x n, TRUE = Nachbarin

    # --- Speicher für die Animation -----------------------------------------
    energy_hist <- matrix(NA_real_, n_days + 1, n)
    skilled_hist <- matrix(FALSE, n_days + 1, n)
    helps_hist <- vector("list", n_days + 1)
    energy_hist[1, ] <- energy
    skilled_hist[1, ] <- skilled
    helps_hist[[1]] <- data.frame(from = integer(0), to = integer(0))

    # --- Tagesschleife -------------------------------------------------------
    for (day in seq_len(n_days)) {

        # 1. Erholung
        energy[alive] <- energy[alive] + p$recovery * (1 - energy[alive])

        # 2. Schocks
        hit <- alive & runif(n) < p$p_shock
        energy[hit] <- energy[hit] - p$shock_size

        # 3. Hilfe: die Bedürftigsten zuerst
        in_need <- which(alive & energy < p$need_threshold)
        in_need <- in_need[order(energy[in_need])]
        helped_today <- rep(FALSE, n)            # jede Helferin max. 1x pro Tag
        from <- integer(0)
        to <- integer(0)

        for (i in in_need) {
            candidates <- which(neighbours[i, ] & alive & skilled &
                                    !helped_today & energy > p$help_threshold)
            if (length(candidates) == 0) next
            helper <- candidates[which.max(energy[candidates])]

            energy[i] <- energy[i] + p$help_gain
            energy[helper] <- energy[helper] - p$help_cost
            helped_today[helper] <- TRUE
            from <- c(from, helper)
            to <- c(to, i)

            # 4. Lernen durch Beobachtung: Nachbarinnen von Helferin ODER Empfängerin
            observers <- which((neighbours[helper, ] | neighbours[i, ]) &
                                   alive & !skilled)
            learned <- observers[runif(length(observers)) < p$p_learn]
            skilled[learned] <- TRUE
        }

        # Energie auf [0, 1] begrenzen
        energy <- pmin(pmax(energy, 0), 1)

        # 5. Tod
        alive <- alive & energy > 0

        # Zustand speichern (Tote als NA, damit sie nicht in Mittelwerte eingehen)
        energy_hist[day + 1, ] <- ifelse(alive, energy, NA_real_)
        skilled_hist[day + 1, ] <- skilled
        helps_hist[[day + 1]] <- data.frame(from = from, to = to)
    }

    # --- Kennzahlen je Tag ---------------------------------------------------
    alive_hist <- !is.na(energy_hist)
    n_alive <- rowSums(alive_hist)
    summary <- data.frame(
        day           = 0:n_days,
        alive         = n_alive / n,  # Überlebensrate
        mean_energy   = ifelse(n_alive > 0,
                               rowSums(energy_hist, na.rm = TRUE) / pmax(n_alive, 1),
                               NA_real_),  # nur Lebende
        share_skilled = ifelse(n_alive > 0,
                               rowSums(skilled_hist & alive_hist) / pmax(n_alive, 1),
                               NA_real_),  # Anteil Kundige unter Lebenden
        n_helps       = vapply(helps_hist, nrow, integer(1))
    )

    list(x = x, y = y, energy = energy_hist, skilled = skilled_hist,
         helps = helps_hist, summary = summary, params = p)
}
