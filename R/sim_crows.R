# =============================================================================
# [Claude] Minimales agentenbasiertes Krähenmodell (Code von Claude, 13.12.2026)
# =============================================================================
#
# Idee in einem Satz:
#   Jede Krähe hat Energie (Wohlbefinden). Zufällige Schocks kosten Energie.
#   Krähen, die eine Hilfe-Verhaltensweise kennen, helfen erschöpften
#   Nachbarinnen. Wer Hilfe beobachtet, kann das Verhalten lernen.
#
# Ablauf pro Tag (eine Funktion pro Schritt, Reihenfolge wie in sim_crows()):
#   1. recover_energy()
#                      E <- E + r * (1 - E)
#                      Je größer die Lücke zum Optimum, desto mehr wird
#                      aufgeholt. Ohne Schocks nähert sich jede Krähe stabil
#                      E = 1 an (Grunddynamik ohne Hilfe).
#   2. apply_shocks()  Mit Wahrscheinlichkeit p_shock verliert eine Krähe
#                      shock_size Energie (Krankheit, Verletzung, Futtermangel).
#   3. help_and_learn()
#                      Hilfe: Eine Krähe in Not (E < need_threshold) bekommt
#                      Hilfe von der fittesten kundigen Nachbarin
#                      (E > help_threshold). Empfängerin +help_gain,
#                      Helferin -help_cost. Hilfe lohnt sich, weil Wissen
#                      ihren Wert vervielfacht (gain > cost); die Kosten
#                      bilden die Erschöpfung der Helferin ab.
#                      Lernen: Unkundige Nachbarinnen, die eine Hilfe
#                      beobachten, lernen das Verhalten mit p_learn. Wissen
#                      breitet sich also nur aus, wo tatsächlich geholfen wird.
#   4. Tod             E <= 0 -> Krähe stirbt. Keine Geburten.
#
# Annahmen und Grenzen:
#   - Positionen sind fest, Nachbarschaft = Abstand < radius im Einheitsquadrat.
#   - Die Bedürftigsten werden zuerst versorgt; jede Helferin hilft höchstens
#     einmal pro Tag.
#   - Hilfe kommt am selben Tag wie der Schock, kann also noch retten.
#   - Wer heute lernt, hilft ab morgen. Wissen geht nicht verloren.
#   - Keine Trittbrettfahrer, keine Bewegung, keine Geburten.
#   - Alle Kennzahlen beziehen sich auf die Startpopulation (Tote zählen mit
#     Energie 0 und als nicht kundig). So bleiben die Kurven auch beim
#     Aussterben ehrlich und vergleichbar: kundig <= überlebend <= 1.
#   - Ist der Anteil Kundige > 0, gibt es mindestens eine Kundige (sonst
#     würden z. B. 4 % von 10 Krähen auf 0 abgerundet).
#   - Alle Zahlenwerte sind plausible Setzungen, nicht empirisch kalibriert.
#
# Nur Base R, damit die App auch in Shinylive (webR) läuft.
# =============================================================================


#' [Claude] Standardwerte aller Modellparameter.
#' Die Regler der App überschreiben n_crows, share_skilled und p_shock.
crow_defaults <- function() {
    list(
        n_crows        = 40,    # Anzahl Krähen
        share_skilled  = 0.10,  # Anteil Kundige zu Beginn (0..1)
        p_shock        = 0.08,  # Schockwahrscheinlichkeit pro Krähe und Tag
        n_days         = 100,   # Simulationsdauer in Tagen
        start_energy   = c(0.6, 1.0),  # Startenergie gleichverteilt in diesem Bereich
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


# --- [Claude] Die Schritte eines Tages -----------------------------------------
# Jede Funktion bekommt den Zustand als Vektoren (eine Stelle pro Krähe) und
# gibt den neuen Zustand zurück. So bleibt jeder Schritt einzeln testbar.

#' [Claude] 1. Erholung: lebende Krähen holen einen festen Anteil der Lücke auf.
recover_energy <- function(energy, alive, params) {
    energy[alive] <- energy[alive] + params$recovery * (1 - energy[alive])
    energy
}

#' [Claude] 2. Schocks: jede lebende Krähe wird mit Wahrscheinlichkeit p_shock getroffen.
apply_shocks <- function(energy, alive, params) {
    hit <- alive & runif(length(energy)) < params$p_shock
    energy[hit] <- energy[hit] - params$shock_size
    energy
}

#' [Claude] 3. Hilfe und Lernen durch Beobachtung.
#' @param neighbours n x n Matrix, TRUE = die beiden Krähen sind Nachbarinnen
#' @return Liste mit energy, skilled und helps (data.frame from/to der Hilfen)
help_and_learn <- function(energy, skilled, alive, neighbours, params) {
    in_need <- which(alive & energy < params$need_threshold)
    in_need <- in_need[order(energy[in_need])]       # Bedürftigste zuerst

    has_helped <- rep(FALSE, length(energy))         # max. 1 Hilfe pro Helferin
    learned <- rep(FALSE, length(energy))            # wirkt erst ab morgen
    from <- integer(0)
    to <- integer(0)

    for (needy in in_need) {
        candidates <- which(neighbours[needy, ] & alive & skilled &
                                !has_helped & energy > params$help_threshold)
        if (length(candidates) == 0) next
        helper <- candidates[which.max(energy[candidates])]

        energy[needy] <- energy[needy] + params$help_gain
        energy[helper] <- energy[helper] - params$help_cost
        has_helped[helper] <- TRUE
        from <- c(from, helper)
        to <- c(to, needy)

        # Beobachterinnen: unkundige Nachbarinnen von Helferin oder Empfängerin
        observers <- which((neighbours[helper, ] | neighbours[needy, ]) &
                               alive & !skilled)
        learns <- observers[runif(length(observers)) < params$p_learn]
        learned[learns] <- TRUE
    }

    list(energy = energy,
         skilled = skilled | learned,
         helps = data.frame(from = from, to = to))
}


# --- [Claude] Hauptfunktion --------------------------------------------------

#' [Claude] Simuliert die Population und speichert jeden Tag für die Animation.
#'
#' @param params Liste, fehlende Einträge kommen aus crow_defaults().
#' @param seed   Zufallsstartwert: gleicher Seed + gleiche Parameter = gleicher Lauf.
#' @return Liste mit
#'   x, y     Positionen (Vektor, eine Stelle pro Krähe)
#'   energy   Matrix [Tag 0..n_days, Krähe], NA = tot
#'   skilled  Matrix [Tag 0..n_days, Krähe], TRUE = kundig
#'   helps    Liste je Tag: data.frame(from, to) der Hilfen dieses Tages
#'   summary  data.frame je Tag: day, alive, energy, skilled_alive, n_helps
#'   params   die verwendeten Parameter
sim_crows <- function(params = list(), seed = 1) {
    params <- modifyList(crow_defaults(), params)
    set.seed(seed)

    n <- max(0, round(params$n_crows))   # 0 ist erlaubt: leeres Feld
    n_days <- params$n_days

    # Startzustand: alle gesund, Kundige zufällig verteilt
    x <- runif(n)
    y <- runif(n)
    energy <- runif(n, params$start_energy[1], params$start_energy[2])
    skilled <- sample(seq_len(n) <= count_skilled(params$share_skilled, n))
    alive <- rep(TRUE, n)

    # Nachbarschaft einmal berechnen, weil sich die Positionen nicht ändern
    distance <- as.matrix(stats::dist(cbind(x, y)))
    neighbours <- distance < params$radius & distance > 0

    # Verlauf: Zeile 1 = Tag 0, Zeile day + 1 = Tag day
    energy_hist <- matrix(NA_real_, n_days + 1, n)
    skilled_hist <- matrix(FALSE, n_days + 1, n)
    helps_hist <- vector("list", n_days + 1)
    energy_hist[1, ] <- energy
    skilled_hist[1, ] <- skilled
    helps_hist[[1]] <- data.frame(from = integer(0), to = integer(0))

    for (day in seq_len(n_days)) {
        energy <- recover_energy(energy, alive, params)
        energy <- apply_shocks(energy, alive, params)

        step <- help_and_learn(energy, skilled, alive, neighbours, params)
        energy <- pmin(pmax(step$energy, 0), 1)   # Energie bleibt in [0, 1]
        skilled <- step$skilled

        alive <- alive & energy > 0                # 4. Tod

        energy_hist[day + 1, ] <- ifelse(alive, energy, NA_real_)
        skilled_hist[day + 1, ] <- skilled
        helps_hist[[day + 1]] <- step$helps
    }

    list(x = x, y = y, energy = energy_hist, skilled = skilled_hist,
         helps = helps_hist,
         summary = summarise_days(energy_hist, skilled_hist, helps_hist),
         params = params)
}


#' [Claude] Anzahl Kundiger zu Beginn: gerundet, aber mindestens 1, wenn der
#' Anteil > 0 ist, und höchstens n.
count_skilled <- function(share, n) {
    if (share <= 0) return(0)
    min(n, max(1, round(share * n)))
}


#' [Claude] Kennzahlen je Tag, alle als Anteil der Startpopulation (0..1).
#' Nenner ist immer n (nie die Zahl der Lebenden), damit nichts durch 0
#' geteilt wird und die Kurven beim Aussterben auf 0 fallen statt abzubrechen.
#'   alive          Anteil Überlebende
#'   energy         Ø Energie über alle Krähen, Tote zählen mit 0
#'   skilled_alive  Anteil, der lebt UND kundig ist
#'   n_helps        Zahl der Hilfen an diesem Tag
summarise_days <- function(energy_hist, skilled_hist, helps_hist) {
    n <- max(1, ncol(energy_hist))   # bei 0 Krähen durch 1 teilen: alle Anteile 0
    alive_hist <- !is.na(energy_hist)
    data.frame(
        day           = seq_len(nrow(energy_hist)) - 1,
        alive         = rowSums(alive_hist) / n,
        energy        = rowSums(energy_hist, na.rm = TRUE) / n,
        skilled_alive = rowSums(skilled_hist & alive_hist) / n,
        n_helps       = vapply(helps_hist, nrow, integer(1))
    )
}


#' [Claude] Tag, an dem die letzte Krähe stirbt, oder NA, wenn welche überleben.
extinction_day <- function(summary) {
    gone <- summary$day[summary$alive == 0]
    if (length(gone) == 0) NA_integer_ else min(gone)
}
