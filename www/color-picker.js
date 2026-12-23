// Une la paleta y el selector visual con el valor que recibe Shiny.
(function () {
  function aplicarColor(color, desdePaleta) {
    var campo = document.getElementById("nuevo_color");
    var etiqueta = document.getElementById("color_selected_label");
    var visual = document.getElementById("color_visual");
    if (!campo || !color) return;
    campo.value = color.toUpperCase();
    if (window.jQuery) window.jQuery(campo).trigger("change");
    if (etiqueta) etiqueta.textContent = "Color elegido";
    if (visual && desdePaleta) visual.value = color;
  }

  document.addEventListener("change", function (event) {
    if (event.target.matches("#color_paleta input[type='radio']")) {
      aplicarColor(event.target.value, true);
    }
    if (event.target.matches("#color_visual")) {
      document.querySelectorAll("#color_paleta input[type='radio']").forEach(function (radio) {
        radio.checked = false;
      });
      aplicarColor(event.target.value, false);
    }
  });
})();
