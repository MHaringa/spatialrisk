function(el, x, data) {
  var map = this;
  var manager = map.layerManager;
  if (!manager) return;
  el.classList.add('spatialrisk-map');
  function needsContrast(name) {
    return name === 'Esri.WorldImagery' || name === 'OpenStreetMap';
  }
  var contrast = needsContrast(data.initialBasemap);
  var points = [];
  var pointRenderers = Object.create(null);
  var activePopup = null;

  function avoidLegend() {
    if (!activePopup || !map.hasLayer(activePopup)) return;
    var popup = activePopup.getElement().getBoundingClientRect();
    var legend = el.querySelector('.leaflet-top.leaflet-right .legend');
    if (!legend) return;
    var control = legend.getBoundingClientRect();
    if (popup.right <= control.left || popup.left >= control.right ||
        popup.bottom <= control.top || popup.top >= control.bottom) return;
    var container = el.getBoundingClientRect();
    if (container.width > popup.width + control.width + 54) {
      activePopup.options.autoPanPaddingBottomRight = [control.width + 36, 18];
    } else if (container.height > control.height + popup.height + 54) {
      activePopup.options.autoPanPaddingTopLeft = [18, control.bottom - container.top + 12];
    } else {
      return;
    }
    activePopup.update();
  }

  map.on('popupopen', function(event) {
    if (event.popup.options.className === 'spatialrisk-hotspot-popup') {
      activePopup = event.popup;
      avoidLegend();
    }
  });
  map.on('popupclose', function() { activePopup = null; });
  map.on('moveend resize', function() {
    if (activePopup) window.requestAnimationFrame(avoidLegend);
  });

  manager.getAllGroupNames().forEach(function(name) {
    manager.getLayerGroup(name, false).eachLayer(function(layer) {
      var popup = layer.getPopup && layer.getPopup();
      if (popup && typeof popup.getContent() === 'string' &&
          popup.getContent().indexOf('class="spatialrisk-popup"') !== -1) {
        L.setOptions(popup, {
          className: 'spatialrisk-hotspot-popup', minWidth: 230, maxWidth: 300,
          maxHeight: 350, autoPanPadding: [18, 18], keepInView: true
        });
      }
    });
  });

  function update(point) {
    if (point.highlighted) {
      point.layer.setStyle({
        stroke: true, color: '#ffffff', weight: 1.3, opacity: 1, fillOpacity: 1
      });
      point.layer.bringToFront();
    } else {
      point.layer.setStyle(contrast ? {
        stroke: true, color: '#ffffff', weight: 1, opacity: 0.95
      } : point.original);
    }
  }

  data.groups.forEach(function(name) {
    var group = manager.getLayerGroup(name, false);
    if (!group) return;
    var circles = [];
    group.eachLayer(function(layer) {
      if (layer instanceof L.CircleMarker && !(layer instanceof L.Circle)) {
        circles.push(layer);
      }
    });
    // Older Leaflet versions ignore preferCanvas for named panes.
    if (map.options.preferCanvas) {
      circles.forEach(function(layer) {
        if (layer.options.renderer || layer._renderer instanceof L.Canvas) return;
        var pane = layer.options.pane || 'overlayPane';
        if (!pointRenderers[pane]) pointRenderers[pane] = L.canvas({pane: pane});
        var visible = map.hasLayer(layer);
        if (visible) map.removeLayer(layer);
        L.setOptions(layer, {renderer: pointRenderers[pane]});
        if (visible) map.addLayer(layer);
      });
    }
    var highlightedPoints = [];
    circles.forEach(function(layer, index) {
      var point = {
        layer: layer,
        radius: layer.getRadius(),
        highlighted: !!(data.highlighted && data.highlighted[index]),
        original: {
          stroke: layer.options.stroke, color: layer.options.color,
          weight: layer.options.weight, opacity: layer.options.opacity
        }
      };
      layer.options.spatialriskHighlighted = point.highlighted;
      if (point.highlighted) {
        var halo = L.circleMarker(layer.getLatLng(), {
          radius: point.radius + 3.5, stroke: true,
          color: '#20252b', weight: 1.5, opacity: 1,
          fill: true, fillColor: '#ffffff', fillOpacity: 1,
          pane: layer.options.pane || 'overlayPane',
          // Share the renderer so bringToFront can place the coloured core above its halo.
          renderer: layer._renderer,
          interactive: false, spatialriskHalo: true
        });
        highlightedPoints.push(layer);
        // Overlay toggles re-add halos after points; keep the coloured cores on top.
        halo.on('add', function() {
          highlightedPoints.forEach(function(point) { point.bringToFront(); });
        });
        manager.addLayer(halo, 'marker', null, name);
      }
      // Preserve contrast rings when mapview resets its hover styling.
      layer.on('mouseover mouseout', function() { update(point); });
      points.push(point);
      update(point);
    });
    highlightedPoints.forEach(function(layer) { layer.bringToFront(); });
  });

  map.on('baselayerchange', function(event) {
    contrast = needsContrast(event.name);
    points.forEach(update);
  });
}
