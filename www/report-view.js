(function () {
  function irAlReporte(mensaje) {
    window.setTimeout(function () {
      var panel = document.querySelector('#reporte_guardado');
      if (panel) panel.scrollIntoView({ behavior: 'smooth', block: 'start' });
    }, 180);
  }

  function limpiarColor(mensaje) {
    document.querySelectorAll('#color_paleta input[type="radio"]').forEach(function (radio) {
      radio.checked = false;
    });
    var etiqueta = document.getElementById('color_selected_label');
    if (etiqueta) etiqueta.textContent = 'Ningun color elegido';
    var tono = document.getElementById('color_visual');
    if (tono) tono.value = '#5B9BD5';
  }

  function irAlConstructor(mensaje) {
    var panel = document.querySelector('#configurar_reporte');
    if (panel) panel.scrollIntoView({ behavior: 'smooth', block: 'start' });
  }

  if (window.Shiny) {
    Shiny.addCustomMessageHandler('mostrar_reporte', irAlReporte);
    Shiny.addCustomMessageHandler('mostrar_constructor', irAlConstructor);
    Shiny.addCustomMessageHandler('reiniciar_color', limpiarColor);
  } else {
    document.addEventListener('shiny:connected', function () {
      Shiny.addCustomMessageHandler('mostrar_reporte', irAlReporte);
      Shiny.addCustomMessageHandler('mostrar_constructor', irAlConstructor);
      Shiny.addCustomMessageHandler('reiniciar_color', limpiarColor);
    }, { once: true });
  }

  document.addEventListener('toggle', function (event) {
    if (!event.target.matches('.app-edit-details') || !event.target.open) return;
    window.setTimeout(function () {
      if (!window.jQuery || !jQuery.fn.dataTable) return;
      jQuery(event.target).find('table.dataTable').each(function () {
        jQuery(this).DataTable().columns.adjust();
      });
    }, 50);
  }, true);
})();
