// =============================================================================
// [Claude] Browser-Seite der Simulationssteuerung (Code von Claude, 13.12.2026)
// =============================================================================
// Shiny-Server und Browser sprechen über zwei Wege miteinander:
//   Browser -> Server: Shiny.setInputValue("start_button", ...)
//   Server -> Browser: session$sendCustomMessage(...) mit den Handlern unten
// Kein shinyjs, damit alles auch in Shinylive (webR) läuft.

// --- [Claude] Grafik nach dem Laden neu messen ------------------------------
// Shiny misst die Breite der Grafik beim Verbinden, teils bevor CSS und Bilder
// fertig geladen sind (dann ist die Grafik zu breit). Ein künstliches
// resize-Ereignis lässt Shiny neu messen und neu zeichnen.
function remeasure() { $(window).trigger("resize"); }
$(document).on("shiny:connected", function () { setTimeout(remeasure, 300); });
$(window).on("load", remeasure);


// --- [Claude] Start-Button: Klick -> Aktion an den Server -------------------
// Im Zustand "pausiert" ist das Symbol eine Pille mit Stopp (links) und
// Play (rechts). Ein Klick auf die linke Hälfte der Pille stoppt, jeder andere
// Klick (rechte Hälfte, Text) setzt fort. Per Tastatur: Enter/Leertaste setzt
// fort, Escape stoppt.
function sendStartAction(action) {
    // priority "event": auch zwei gleiche Aktionen nacheinander kommen an
    Shiny.setInputValue("start_button", action, { priority: "event" });
}

$(document).on("click", "#start-simulation", function (event) {
    if (!this.classList.contains("start-button--paused")) {
        sendStartAction("toggle");
        return;
    }
    var pill = this.querySelector(".start-button-icon").getBoundingClientRect();
    var onStopHalf = event.clientX >= pill.left && event.clientX < pill.left + pill.width / 2;
    sendStartAction(onStopHalf ? "stop" : "resume");
});

$(document).on("keydown", "#start-simulation", function (event) {
    if (event.key === "Escape" && this.classList.contains("start-button--paused")) {
        sendStartAction("stop");
    }
});

// Server meldet den neuen Zustand: Klasse am Button und Text tauschen
Shiny.addCustomMessageHandler("start-button-state", function (state) {
    var button = document.getElementById("start-simulation");
    button.classList.remove("start-button--running", "start-button--paused");
    if (state.cls) button.classList.add(state.cls);
    button.querySelector(".button-label").textContent = state.label;
    button.setAttribute("aria-label", state.aria);
});


// --- [Claude] Startwert-Markierung auf den Reglern --------------------------
// Während der Simulation bewegen sich die Regler mit. Ein kleines Element
// .slider-start-mark zeigt, wo der Startwert lag (Aussehen in style.css).
// ionRangeSlider baut sein HTML bei jedem Update neu, darum wird die
// Markierung nach jeder Änderung neu gesetzt.
var startMarks = {};   // Regler-ID -> Startwert

function placeStartMark(inputId) {
    var slider = $("#" + inputId).data("ionRangeSlider");
    if (!slider || startMarks[inputId] === undefined) return;

    var container = slider.$cache.cont;            // das .irs-Element des Reglers
    var handleWidth = slider.$cache.s_single.outerWidth();
    var range = slider.options.max - slider.options.min;
    var share = range > 0 ? (startMarks[inputId] - slider.options.min) / range : 0;
    // gleiche Rechnung wie ionRangeSlider für den Griff: Mitte des Griffs
    var left = handleWidth / 2 + share * (container.width() - handleWidth);

    var mark = container.find(".slider-start-mark");
    if (mark.length === 0) {
        mark = $('<span class="slider-start-mark" aria-hidden="true"></span>').appendTo(container);
    }
    mark.css("left", left + "px");
}

function placeAllStartMarks() { Object.keys(startMarks).forEach(placeStartMark); }

Shiny.addCustomMessageHandler("slider-start-marks", function (marks) {
    startMarks = marks;
    placeAllStartMarks();
});

$(document).on("change", ".js-range-slider", function () { placeStartMark(this.id); });
$(window).on("resize", placeAllStartMarks);


// --- [Claude] Person greift einen mitlaufenden Regler -----------------------
// Sobald jemand "Anzahl" oder "Anteil Kundige" anfasst, hält der Server die
// Animation sofort an. Sonst könnte der nächste Animationsschritt den Regler
// zurücksetzen, bevor Shiny den neuen Wert überhaupt geschickt hat.
// Capture-Phase, weil ionRangeSlider Maus-Ereignisse selbst abfängt.
// #parameter-slider-1/-2 kommen aus PARAMETER_ITEM(1/2, ...) in app.R.
function reportGrab(event) {
    if (event.target.closest("#parameter-slider-1, #parameter-slider-2")) {
        Shiny.setInputValue("following_slider_grabbed", Date.now(), { priority: "event" });
    }
}
["pointerdown", "touchstart", "keydown"].forEach(function (type) {
    document.addEventListener(type, reportGrab, true);
});
