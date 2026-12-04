# Cargar paquetes utilizados-----
library(leaflet)
library(sf)
library(htmltools)
library(htmlwidgets)
library(terra)
library(tidyverse)

# Insumos (EPSG:4326) en las subcarpetas de Data

# Rasters de cambios clasificados (código = 10 * clase inicial + clase final;
# clases: 1 Sin vegetación, 2 Bosque, 3 Zona agrícola)
im  <- rast("Data/CCUS/ccus_2000_2013.tif")
im2 <- rast("Data/CCUS/ccus_2013_2024.tif")

# Rasters de cobertura y uso del suelo
# Nombre de cada año en tu'un savi
anios_mix <- c("2000" = "Kuia uxi xiko",
               "2013" = "Kuia oko uxi uni",
               "2024" = "Kuia oko oko kuun")
cus <- list("2000" = rast("Data/CUS/cus_2000.tif"),
            "2013" = rast("Data/CUS/cus_2013.tif"),
            "2024" = rast("Data/CUS/cus_2024.tif"))
clases_cus <- read_csv("Data/CUS/clases_cus.csv", show_col_types = FALSE) |>
  mutate(clase_mixteco = coalesce(clase_mixteco, clase))

# Créditos -----
cita <- list(
  autores = "Jiménez Quiroz, F., Solórzano, J. V. y García Hernández, J.",
  anio    = "2027",
  titulo  = "Mapeo del cambio de cubierta y uso de suelo para el atlas interactivo del municipio de Chalcatongo de Hidalgo, Tlaxiaco, Oaxaca",
  revista = "Terra Digitalis",
  volumen = "11(1)",
  doi     = "10.22201/igg.25940694e.2027.1.147"
)
fecha_elaboracion <- format(Sys.Date(), "%d/%m/%Y")

# Textos de los botones
txt_botones <- list(
  ubicame  = list(es = "Ubícame",            mix = "Na nduku ru'u ndeu jiyari"),
  zoom     = list(es = "Zoom a Chalcatongo", mix = "Tu'a jiri te kuniro ɨn tutu kanuu"),
  creditos = list(es = "Créditos",           mix = "Kaka nuu")
)

# Tablas de clases y causas -----
# Tipos de cambio (ID = código del raster)
clases <- tibble(
  ID = c(23, 22, 32, 13, 31, 21, 33, 12, 11),
  es = c("Bosque a zona agrícola",
         "Bosque permanencia",
         "Zona agrícola a bosque",
         "Sin vegetación a zona agrícola",
         "Zona agrícola a sin vegetación",
         "Bosque a sin vegetación",
         "Zona agrícola permanencia",
         "Sin vegetación a bosque",
         "Sin vegetación permanencia"),
  mix = c("Nuu ka kaja yunu te ka chi'i itu",
          "Ñu'un yuuku, yuuku ",
          "Nuu ñu'un yuuku, kuu nuu ka jituto",
          "Nuu ñu'un ja tuu kuu yuuku, kuu nuu ñu'un ja ko jituto",
          "Nuu ñu'un nuu ka jituto tuu kuitɨ na yuuni yoó",
          "Ñu'un yuku ja tuu kuɨtɨ yunu iin nuu ñu'unga, chi kaa rɨɨi",
          "Ñu'un ja yoo ñunkuun nuu ka jituto ta'an kuia",
          "Nuu ñu'un ja tuukuitɨ yuunu iin, kaa te'e ii, rɨɨii",
          "Ñu'un nuu tuu kuitɨ nuu yuunu kui yoo nuu ñu'ungua ndɨkɨu ni kaa sua chii kaa rɨɨii"),
  color = c("orange", "#42ab0d", "#f71f2f", "orchid",
            "purple", "gray60", "yellow", "blue", "white")
)

# Opacidad de las capas de cambios
opacidad_cambios <- 0.9

# Pasar colores de R 
a_hex <- function(x) grDevices::rgb(t(grDevices::col2rgb(x)), maxColorValue = 255)
clases$color <- a_hex(clases$color)

# Causas de cambio 
colores_causas <- c(
  "Factores económicos"          = "#a6cee3",
  "Evento desencadenante social" = "#bd0026",
  "Expansión agrícola"           = "#ffff33",
  "Extensión de infraestructura" = "#984ea3",
  "Factores ambientales"         = "#a65628",
  "Factores demográficos"        = "#f781bf",
  "Valores y creencias"          = "#377eb8"
)

# Grupo de cada tipo de causa en el marco de Geist y Lambin (2002)
niveles <- list(
  inmediata  = list(es = "Causas inmediatas",
                    mix = "Aa ma koo sau, xi koo xia sau te scha'an ñu'un, xi chaa yu'a te sichi ndɨ'ɨ itu, nduchi xi triu. Te ma kuu va'a",
                    valor = "Causas inmediatas"),
  subyacente = list(es = "Causas subyacentes", mix = "Koo xia tundo'o",
                    valor = "Causas subyacentes"),
  otros      = list(es = "Otros factores",     mix = "Xi koo inka tundo'o te ma kuniyo",
                    valor = "Otros factores")
)

# Nombres en tu'un savi de tipos de causa que reemplazan a los de las capas
causas_mix_extra <- c(
  "Expansión agrícola"           = "Nuu ka ndeya nuu ka jitu",
  "Evento desencadenante social" = "Xi koo tundo'o ja sa'a ja na sama ñu'un Nuuyo"
)

# Puntos: causas de cambio -----
# Capas limpias con todos los campos 
poly  <- st_read("Data/Causas de cambio/Causas de cambio 2000-2013.gpkg", quiet = TRUE)
poly2 <- st_read("Data/Causas de cambio/Causas de cambio 2013-2024.gpkg", quiet = TRUE)

# Aplicar los nombres de causa_mix_extra (leyenda y popups)
reemplazar_causas_mix <- function(d) {
  d |> mutate(tipo_causa_mixteco = coalesce(unname(causas_mix_extra[tipo_causa]),
                                            tipo_causa_mixteco))
}
poly  <- reemplazar_causas_mix(poly)
poly2 <- reemplazar_causas_mix(poly2)

# Nombres en mixteco de cada tipo de causa
causas_mix <- bind_rows(st_drop_geometry(poly), st_drop_geometry(poly2)) |>
  distinct(tipo_causa, tipo_causa_mixteco) |>
  filter(!is.na(tipo_causa_mixteco)) |>
  group_by(tipo_causa) |>
  slice(1) |>
  ungroup() |>
  deframe()

# Cerros (cerros y peñas)
cerros <- st_read("Data/Cerros/Cerros.gpkg", quiet = TRUE) |>
  mutate(cerro_mixteco = coalesce(cerro_mixteco, cerro))

# Límites
limite   <- st_read("Data/Limites administrativos/Limite municipal de Chalcatongo.gpkg", quiet = TRUE)
agencias <- st_read("Data/Limites administrativos/Agencias de Chalcatongo.gpkg", quiet = TRUE) |>
  mutate(nombre_mixteco = coalesce(nombre_mixteco, nombre))

# Agregar ícono de cerros (incrustado en el html)
peak_uri <- base64enc::dataURI(file = "Data/Cerros/peak.png", mime = "image/png")
myIcons <- icons(
  iconUrl = peak_uri,
  iconWidth = 15,
  iconHeight = 15,
  iconAnchorX = 7,
  iconAnchorY = 7,
  className = "Cerros"
)

# Popups bilingües -----
fila <- function(campo, valor) {
  paste0('<tr><td style="color:#666; padding-right:6px; vertical-align:top;">',
         campo, '</td><td>', valor, '</td></tr>')
}

# Nombre en tu'un savi del grupo de causa (se queda en español si no hay)
grupo_mix <- function(grupo) {
  trad <- setNames(map_chr(niveles, "mix"), map_chr(niveles, "valor"))
  coalesce(unname(trad[grupo]), grupo)
}

# Causas de cambios: todos los campos de la capa
popup_causa <- function(d) {
  coords <- sprintf("%.5f, %.5f", d$latitud, d$longitud)
  paste0(
    '<div style="font-size:13px; min-width:220px;">',
    '<div class="bi-es">',
    '<b style="font-size:14px;">', d$causa_especifica, '</b>',
    '<table style="margin-top:4px;">',
    fila("Tipo de causa", d$tipo_causa),
    fila("Grupo", d$grupo),
    fila("Agencia", d$agencia),
    fila("Año", d$anio),
    fila("Identificador", d$identificador),
    fila("Lat., lon.", coords),
    '</table></div>',
    '<div class="bi-mix">',
    '<b style="font-size:14px;">', d$causa_especifica_mixteco, '</b>',
    '<table style="margin-top:4px;">',
    fila("Non kuu ja ni sa'a ja ni na saama", d$tipo_causa_mixteco),
    fila("Grupo", grupo_mix(d$grupo)),
    fila("Agencia", d$agencia_mixteco),
    fila("Kuia", d$anio),
    fila("Identificador", d$identificador),
    fila("Lat., lon.", coords),
    '</table></div>',
    '</div>'
  )
}

# Cerros
popups_cerros <- paste0(
  '<div style="font-size:13px; min-width:170px;">',
  '<div class="bi-es">',
  '<b style="font-size:14px;">', 'Cerro', '</b><br>',
  cerros$cerro,
  '</div>',
  '<div class="bi-mix">',
  '<b style="font-size:14px;">', 'Yuku ', '</b><br>',
  cerros$cerro_mixteco,
  '</div>',
  '</div>'
)

# Etiquetas de agencias (se muestran al pasar el cursor)
etiquetas_agencias <- lapply(paste0(
  "<span class='bi-es'>", agencias$nombre, "</span>",
  "<span class='bi-mix'>", agencias$nombre_mixteco, "</span>"), HTML)

# Periodos -----
# Generar prendido/apagado comunes para cada periodo
periodos <- list(
  list(id = "p1",
       es = "2000 a 2013",
       mix = "Kuia uxi xiko ji kuia oko uxi uni",
       raster = im,
       puntos = poly,
       visible = TRUE),
  list(id = "p2",
       es = "2013 a 2024",
       mix = "Kuia oko uxi uni ji kuia oko oko kuun",
       raster = im2,
       puntos = poly2,
       visible = FALSE)   # se enciende desde el control de capas
)

subsecciones <- list(
  cambio = list(es = "Cambios",         mix = "Ni na saama"),
  causa  = list(es = "Causas de cambio", mix = "Non kuu ja ni sa'a ja ni na saama")
)

# Etiqueta HTML bilingüe para el control de capas (con muestra de color)
etiqueta <- function(es, mix, color = NULL, forma = "cuadro") {
  sw <- if (is.null(color)) "" else
    sprintf("<i class='sw sw-%s' style='background:%s'></i>", forma, color)
  paste0(sw,
         "<span class='txt'>",
         "<span class='bi-es'>", htmlEscape(es), "</span>",
         "<span class='bi-mix'>", htmlEscape(mix), "</span>",
         "</span>")
}

# Muestra de línea/polígono para el control de capas
etiqueta_linea <- function(es, mix, color, relleno = "transparent", ancho = 2) {
  paste0(sprintf("<i class='sw' style='background:%s; border:%spx solid %s'></i>",
                 relleno, ancho, color),
         etiqueta(es, mix))
}

# Marcador pequeño tipo pin: blanco con un círculo del color de la causa
tam_marcador <- 25   # ancho en px (el original de awesome markers mide 35)

icono_pin <- function(color, ancho = tam_marcador) {
  alto <- round(ancho * 34 / 24)
  svg <- paste0(
    "<svg xmlns='http://www.w3.org/2000/svg' width='24' height='34' viewBox='0 0 24 34'>",
    "<path d='M12 1C5.9 1 1 5.9 1 12c0 8.3 11 21 11 21s11-12.7 11-21C23 5.9 18.1 1 12 1z' ",
    "fill='white' stroke='#555' stroke-width='1.3'/>",
    "<circle cx='12' cy='12' r='6.5' fill='", color,
    "' stroke='rgba(0,0,0,.35)' stroke-width='1'/></svg>")
  leaflet::makeIcon(
    iconUrl = base64enc::dataURI(charToRaw(svg), mime = "image/svg+xml"),
    iconWidth = ancho, iconHeight = alto,
    iconAnchorX = ancho / 2, iconAnchorY = alto,
    popupAnchorX = 0, popupAnchorY = -alto
  )
}

# Mini leyenda (lista de clases con su color)
mini_leyenda <- function(colores, es, mix) {
  filas <- paste0(
    "<div class='leg-row'>",
    "<i class='sw sw-cuadro' style='background:", colores, "'></i>",
    "<span><span class='bi-es'>", htmlEscape(es), "</span>",
    "<span class='bi-mix'>", htmlEscape(mix), "</span></span>",
    "</div>",
    collapse = "")
  paste0("<div class='mini-leg'>", filas, "</div>")
}

# Etiqueta de la capa de cambios: nombre + leyenda de las clases debajo
etiqueta_cambios <- function(es, mix) {
  paste0("<span class='txt'>",
         "<span class='bi-es'>", htmlEscape(es), "</span>",
         "<span class='bi-mix'>", htmlEscape(mix), "</span>",
         mini_leyenda(clases$color, clases$es, clases$mix),
         "</span>")
}

# Registro de capas: id del grupo = etiqueta, periodo y subsección
capas <- tibble(id = character(), label = character(),
                periodo = character(), seccion = character())

# Crear leaflet -----
mapa <- leaflet::leaflet(options = leafletOptions(zoomControl = FALSE)) |>
  leaflet::addMapPane("limites", zIndex = 420) |>
  leaflet::addMapPane("puntos", zIndex = 450)

# Mapas base
mapas_base <- c("Esri.WorldTopoMap", "Esri.WorldImagery")
for (provider in mapas_base) {
  mapa <- mapa |>
    leaflet::addProviderTiles(provider, group = provider)
}

# Límite municipal y agencias
mapa <- mapa |>
  leaflet::addPolylines(data = st_cast(limite, "MULTILINESTRING"),
                        color = "#222222", weight = 2.5, opacity = 1,
                        dashArray = "8 4",
                        group = "limite",
                        options = pathOptions(pane = "limites")) |>
  leaflet::addPolygons(data = agencias,
                       color = "#7a0177", weight = 1.5, opacity = 1,
                       fillColor = "#7a0177", fillOpacity = 0.08,
                       label = etiquetas_agencias,
                       highlightOptions = highlightOptions(weight = 3,
                                                          fillOpacity = 0.25),
                       group = "agencias",
                       options = pathOptions(pane = "limites"))

# Orden de dibujo de los rasters: el primero de la leyenda queda encima.
# Leaflet dibuja los rasters según zIndex (los mapas base usan 1), así que
# cada raster recibe un zIndex menor que el anterior.
z_raster <- 100
siguiente_z <- function() {
  z_raster <<- z_raster - 1
  z_raster + 1
}

# Cobertura y uso del suelo (2000, 2013, 2024)
for (anio in names(cus)) {
  gid <- paste0("cus_", anio)
  mapa <- mapa |>
    leaflet::addRasterImage(
      raster::raster(terra::as.int(cus[[anio]])),
      colors = leaflet::colorFactor(clases_cus$color, domain = clases_cus$codigo,
                                    na.color = "#FFFFFF00"),
      method = "ngb",
      opacity = opacidad_cambios,
      group = gid,
      options = leaflet::gridOptions(zIndex = siguiente_z())
    )
  capas <- add_row(capas, id = gid, label = etiqueta(anio, anios_mix[[anio]]),
                   periodo = "cus", seccion = "anio")
}

# ciclo por periodos
for (p in periodos) {
  
  ## Raster: una sola capa con todos los tipos de cambio del periodo
  r <- terra::as.int(p$raster)
  gid <- paste0("cambio_", p$id)
  
  mapa <- mapa |>
    leaflet::addRasterImage(
      raster::raster(r),
      colors = leaflet::colorFactor(clases$color, levels = clases$ID,
                                    ordered = TRUE,  # respetar el orden de clases
                                    na.color = "#FFFFFF00"),
      method = "ngb",
      opacity = opacidad_cambios,
      group = gid,
      options = leaflet::gridOptions(zIndex = siguiente_z())
    )

  capas <- add_row(capas, id = gid,
                   label = etiqueta_cambios(subsecciones$cambio$es,
                                            subsecciones$cambio$mix),
                   periodo = p$id, seccion = "cambio")
  
  ## Puntos: una capa por tipo de causa, agrupadas por nivel
  ## (causas inmediatas / causas subyacentes / otros factores)
  for (nv in names(niveles)) {
    for (k in seq_along(colores_causas)) {
      causa <- names(colores_causas)[k]
      sub <- p$puntos |>
        filter(tipo_causa == causa,
               grupo == niveles[[nv]]$valor)
      if (nrow(sub) == 0) next
      
      gid <- paste0("causa_", p$id, "_", k)
      icono <- icono_pin(colores_causas[[k]])
      
      mapa <- mapa |>
        leaflet::addMarkers(data = sub,
                            icon = icono,
                            popup = popup_causa(sub),
                            group = gid,
                            options = markerOptions(pane = "puntos"))
      
      mix <- causas_mix[causa]
      if (is.na(mix)) mix <- causa
      
      capas <- add_row(capas, id = gid,
                       label = etiqueta(causa, mix, colores_causas[[k]], "circulo"),
                       periodo = p$id, seccion = nv)
    }
  }
}

# Cerros
mapa <- mapa |>
  leaflet::addMarkers(data = cerros,
                      popup = popups_cerros,
                      group = "Cerros",
                      icon = myIcons,
                      options = markerOptions(pane = "puntos"))

# Ocultar al inicio los periodos con visible = FALSE y la cobertura
ocultas <- c(capas$id[capas$periodo %in%
                        map_chr(keep(periodos, ~!.x$visible), "id")],
             capas$id[capas$periodo == "cus"])
if (length(ocultas) > 0) mapa <- mapa |> leaflet::hideGroup(ocultas)

# Datos para el control de capas agrupado -----
encabezado <- function(es, mix, extra = "") {
  paste0("<span class='bi-es'>", es, "</span>",
         "<span class='bi-mix'>", mix, "</span>", extra)
}

etiquetas <- c(
  setNames(capas$label, capas$id),
  "Esri.WorldTopoMap" = etiqueta("ESRI Topografía", "ESRI Topografía"),
  "Esri.WorldImagery" = etiqueta("ESRI RGB Satelital", "ESRI RGB Satelital"),
  "limite"   = etiqueta_linea("Límite municipal", "Nuu ka kita'an ji ñu'un Ñuuyo", "#222222"),
  "agencias" = etiqueta_linea("Agencias y cabecera municipal",
                              "Ñu'un nuu teeyu ja ka yi'i chii Ñuu Ndeya",
                              "#7a0177", relleno = "rgba(122,1,119,.15)", ancho = 1),
  "Cerros" = paste0("<img src='", peak_uri, "' class='sw-img'>") |>
    paste0(etiqueta("Cerros", "Yuku"))
)

datos_control <- list(
  labels = as.list(etiquetas),
  sections = setNames(
    pmap(capas[, c("periodo", "seccion")], ~list(p = ..1, s = ..2)),
    capas$id),
  periods = c(
    list(cus = encabezado(
      "Cobertura y uso del suelo",
      "Nɨɨ ka'anu nuu ñu'un Ñuuyo kuui ñu'un yuu, ñu'un nɨtɨ, ñu'un ndo'yo, ñu'un ichi",
      mini_leyenda(clases_cus$color, clases_cus$clase, clases_cus$clase_mixteco))),
    setNames(map(periodos, ~encabezado(.x$es, .x$mix)),
             map_chr(periodos, "id"))),
  subs = map(niveles, ~encabezado(.x$es, .x$mix))
)


# JS: etiquetas bilingües con muestras de color, encabezados por periodo
# y subsección con casilla para prender/apagar todo el grupo
js_control <- r"---(
function(el, x, data) {
  var map = this;
  var ctrl = map.currentLayersControl;
  var headers = [];   // {box: checkbox, inputs: [...]}

  function inputOf(span) {
    var row = span.parentNode;
    return row ? row.querySelector('input') : null;
  }

  // Si falta alguna capa por prender, prende todas; si no, apaga todas
  function setAll(inputs, on) {
    inputs.forEach(function(i) { if (i.checked !== on) i.click(); });
  }

  // Estado de las casillas de grupo
  function refreshHeaders() {
    headers.forEach(function(h) {
      var n = h.inputs.filter(function(i) { return i.checked; }).length;
      h.box.checked = n > 0 && n === h.inputs.length;
      h.box.indeterminate = n > 0 && n < h.inputs.length;
    });
  }

  function makeHeader(html, cls, inputs) {
    var lab = document.createElement('label');
    lab.className = 'lyr-head ' + cls;
    var row = document.createElement('div');
    var box = document.createElement('input');
    box.type = 'checkbox';
    box.className = 'leaflet-control-layers-selector lyr-group-box';
    var txt = document.createElement('span');
    txt.className = 'lyr-head-txt';
    txt.innerHTML = html;
    row.appendChild(box); row.appendChild(txt); lab.appendChild(row);
    box.addEventListener('click', function(e) {
      e.stopPropagation();
      setAll(inputs, box.checked);
      refreshHeaders();
    });
    headers.push({box: box, inputs: inputs});
    return lab;
  }

  function decorate() {
    el.querySelectorAll('.lyr-head').forEach(function(h) { h.remove(); });
    headers = [];

    var spans = el.querySelectorAll(
      '.leaflet-control-layers-base label span, .leaflet-control-layers-overlays label span'
    );
    var rows = [];
    spans.forEach(function(span) {
      if (span.closest('.txt') || span.classList.contains('txt')) return;
      var id = span.getAttribute('data-gid') || span.textContent.trim();
      if (!data.labels[id]) return;
      span.setAttribute('data-gid', id);
      span.classList.add('lyr');
      span.innerHTML = data.labels[id];
      var sec = data.sections[id];
      if (sec) {
        span.closest('label').classList.add('lyr-in');
        rows.push({id: id, sec: sec, label: span.closest('label'), input: inputOf(span)});
      }
    });

    // Agrupar inputs por periodo y por periodo+subsección
    var byP = {}, byPS = {};
    rows.forEach(function(r) {
      (byP[r.sec.p] = byP[r.sec.p] || []).push(r.input);
      var k = r.sec.p + '|' + r.sec.s;
      (byPS[k] = byPS[k] || []).push(r.input);
    });

    var lastP = null, lastS = null;
    rows.forEach(function(r) {
      var parent = r.label.parentNode;
      if (r.sec.p !== lastP) {
        parent.insertBefore(makeHeader(data.periods[r.sec.p], 'lyr-head-p', byP[r.sec.p]), r.label);
        lastP = r.sec.p; lastS = null;
      }
      if (r.sec.s !== lastS) {
        var k = r.sec.p + '|' + r.sec.s;
        if (data.subs[r.sec.s]) {
          parent.insertBefore(makeHeader(data.subs[r.sec.s], 'lyr-head-s', byPS[k]), r.label);
        }
        lastS = r.sec.s;
      }
    });
    refreshHeaders();
  }

  // Actualizar casillas de grupo cuando se prende/apaga una capa suelta
  map.on('overlayadd overlayremove', refreshHeaders);
  el.addEventListener('change', function() { setTimeout(refreshHeaders, 0); });

  // Leaflet reconstruye la lista al cambiar capas desde fuera: re-decorar
  if (ctrl && ctrl._update) {
    var orig = ctrl._update;
    ctrl._update = function() {
      var res = orig.apply(this, arguments);
      decorate();
      return res;
    };
  }
  decorate();
}
)---"

# Botón de idioma y estilos -----
lang_btn <- tags$button(
  id      = "lang-btn",
  onclick = "toggleLang()",
  style   = "background:white; border:2px solid #444; border-radius:6px;
             padding:5px 13px; font-size:13px; font-weight:bold;
             cursor:pointer; box-shadow:0 1px 5px rgba(0,0,0,.4);",
  tags$div(class = "bi-es", "\U0001F310  Español"),
  tags$div(class = "bi-mix", "\U0001F310  Tu’un Savi")
)

# Título del mapa
titulo <- tags$div(
  id = "map-title",
  tags$div(class = "bi-es", "Mapeo del cambio de cubierta y uso de suelo para el atlas interactivo del municipio de Chalcatongo de Hidalgo, Tlaxiaco, Oaxaca"),
  tags$div(class = "bi-mix", "Tutu nuu kastuu jaa na sama jaa yoo nuu ñu'un ñuuyo Ñuu Ndeya, Ndi jinuu, Nundua")
)

# Logos. Incrustar logos institucionales 
logos <- c("Data/Logos/logo_unicha.png", "Data/Logos/logo_unam.png", "Data/Logos/logo_ciga.png",
           "Data/Logos/logo_terraDigitalis.png")
logos_ctrl <- tags$div(
  id = "map-logos",
  lapply(logos, function(f) {
    tags$img(src = base64enc::dataURI(file = f, mime = "image/png"))
  })
)

# Créditos: botón y panel
cred_btn <- tags$button(
  id = "cred-btn", onclick = "toggleCreditos()",
  tags$div(class = "bi-es", paste("ⓘ ", txt_botones$creditos$es)),
  tags$div(class = "bi-mix", paste("ⓘ ", txt_botones$creditos$mix))
)

cita_txt <- sprintf("%s (%s). %s. <i>%s</i> %s. ",
                    cita$autores, cita$anio, cita$titulo, cita$revista, cita$volumen)
doi_link <- if (grepl("^10\\.", cita$doi)) {
  sprintf("<a href='https://doi.org/%1$s' target='_blank'>https://doi.org/%1$s</a>", cita$doi)
} else cita$doi

creditos <- tags$div(
  id = "map-credits",
  tags$span(class = "cred-close", onclick = "toggleCreditos()", HTML("&times;")),
  HTML(paste0(
    "<b class='bi-es'>", txt_botones$creditos$es, "</b>",
    "<b class='bi-mix'>", txt_botones$creditos$mix, "</b>",
    "<p><b>Autores:</b> ", cita$autores, "</p>",
    "<p><b>Cómo citar:</b> ", cita_txt, "DOI: ", doi_link, "</p>",
    "<p><b>Cartografía:</b> Fernando Jiménez.</p>",
    "<p><b>Fuentes de datos:</b> cobertura y uso del suelo de 2000, 2013 y 2024 ",
    "obtenida por clasificación supervisada (random forest) de mosaicos anuales ",
    "de imágenes Landsat (cortesía del U.S. Geological Survey, USGS). ",
    "Causas de cambio y cerros: mapeo participativo con las agencias del municipio ",
    "de Chalcatongo de Hidalgo. Polígonos de localidades: INEGI, Marco ",
    "Geoestadístico 2024. Mapas base: Esri.</p>",
    "<p><b>Fecha de elaboración:</b> ", fecha_elaboracion, "</p>",
    "<p><b>Licencia:</b> datos ",
    "<a href='https://creativecommons.org/licenses/by/4.0/deed.es' target='_blank'>CC BY 4.0</a>; ",
    "código <a href='https://mit-license.org/' target='_blank'>MIT</a>. Datos y código: ",
    "<a href='https://github.com/JonathanVSV/Chalcatongo_Mapa' target='_blank'>GitHub</a>.</p>"
  ))
)

lang_css <- tags$style(HTML("
  /* ── Idioma ─────────────────────────────────────────────────────────── */
  .bi-mix { display: none;  }
  .bi-es  { display: block; }
  body.lang-mix .bi-es  { display: none;  }
  body.lang-mix .bi-mix { display: block; }
  #lang-btn:hover { background: #f0f0f0 !important; }

  /* ── Logos ──────────────────────────────────────────────────────────── */
  #map-logos {
    position: fixed; bottom: 40px; right: 10px;
    z-index: 1001; display: flex; align-items: center; gap: 14px;
    background: rgba(255,255,255,.92); padding: 6px 14px; border-radius: 6px;
    box-shadow: 0 1px 5px rgba(0,0,0,.4);
  }
  #map-logos img { height: 52px; width: auto; display: block; }

  /* ── Título ─────────────────────────────────────────────────────────── */
  #map-title {
    position: fixed; top: 10px; left: 50%; transform: translateX(-50%);
    z-index: 1001; text-align: center;
    width: max-content; max-width: calc(100vw - 700px); min-width: 280px;
    background: rgba(255,255,255,.92); padding: 8px 16px; border-radius: 6px;
    box-shadow: 0 1px 5px rgba(0,0,0,.4);
    font-family: 'Helvetica Neue', Arial, Helvetica, sans-serif;
    font-size: 15px; font-weight: bold; line-height: 1.3; color: #333;
  }

  /* ── Control de capas agrupado ──────────────────────────────────────── */
  .leaflet-control-layers-expanded {
    max-height: calc(100vh - 230px);   /* deja espacio para los logos */
    overflow-y: auto;
    max-width: 320px;
  }
  .leaflet-control-layers label > div {
    display: flex; align-items: center;
  }
  .leaflet-control-layers label span.lyr {
    display: flex; align-items: center; flex: 1 1 auto; min-width: 0;
  }
  .leaflet-control-layers label span.txt { line-height: 1.2; }
  .leaflet-control-layers label.lyr-in { margin-left: 14px; }
  .sw {
    display: inline-block; flex: 0 0 auto;
    width: 14px; height: 12px; margin: 0 6px 0 3px;
    border: 1px solid rgba(0,0,0,.35); border-radius: 2px;
  }
  .sw-circulo { width: 12px; height: 12px; border-radius: 50%; }
  .sw-img { width: 14px; height: 14px; margin: 0 6px 0 3px; flex: 0 0 auto; }
  .leaflet-control-layers label.lyr-head > div { display: flex; align-items: center; }
  .leaflet-control-layers label > div:has(.mini-leg) { align-items: flex-start; }
  .leaflet-control-layers label > div:has(.mini-leg) > input { margin-top: 2px; }
  .mini-leg { margin: 3px 0 4px; font-size: 11px; font-weight: normal; }
  .leg-row { display: flex; align-items: center; margin: 1px 0; line-height: 1.15; }
  .leg-row .sw { width: 12px; height: 10px; margin-left: 0; }
  .lyr-head { cursor: pointer; user-select: none; }
  .lyr-head-txt { margin-left: 4px; }
  .lyr-head-p {
    font-weight: bold; font-size: 13px;
    margin: 8px 0 2px; padding-top: 6px; border-top: 1px solid #ccc;
  }
  .lyr-head-s {
    font-style: italic; font-size: 12px; color: #444;
    margin: 4px 0 2px 6px;
  }

  /* ── Créditos ───────────────────────────────────────────────────────── */
  #cred-btn {
    background: white; border: 2px solid #444; border-radius: 6px;
    padding: 4px 11px; font-size: 12px; font-weight: bold; cursor: pointer;
    box-shadow: 0 1px 5px rgba(0,0,0,.4);
  }
  #cred-btn:hover { background: #f0f0f0; }
  #map-credits {
    display: none; position: fixed; top: 70px; left: 50%;
    transform: translateX(-50%); z-index: 1002;
    width: min(520px, calc(100vw - 40px)); max-height: calc(100vh - 120px);
    overflow-y: auto; background: white; padding: 14px 18px; border-radius: 6px;
    box-shadow: 0 2px 10px rgba(0,0,0,.45);
    font-family: 'Helvetica Neue', Arial, Helvetica, sans-serif;
    font-size: 13px; line-height: 1.4; color: #333;
  }
  #map-credits.open { display: block; }
  #map-credits p { margin: 6px 0; }
  .cred-close {
    position: absolute; top: 6px; right: 12px; cursor: pointer;
    font-size: 20px; color: #666;
  }
"))

# Títulos (tooltips) de los botones en ambos idiomas
titulos_botones <- jsonlite::toJSON(
  setNames(lapply(txt_botones[c("ubicame", "zoom")], identity),
           c(txt_botones$ubicame$es, txt_botones$zoom$es)),
  auto_unbox = TRUE)

lang_js <- tags$script(HTML(paste0("
  var TITULOS_BOTONES = ", titulos_botones, ";
  function actualizarTitulos() {
    var lang = document.body.classList.contains('lang-mix') ? 'mix' : 'es';
    document.querySelectorAll('[data-title-es]').forEach(function(b) {
      b.title = b.getAttribute('data-title-' + lang);
    });
  }
  function toggleLang() {
    document.body.classList.toggle('lang-mix');
    actualizarTitulos();
  }
  function toggleCreditos() {
    document.getElementById('map-credits').classList.toggle('open');
  }
")))

# Marcar los botones con sus títulos en ambos idiomas
js_titulos <- "
  function(el, x) {
    el.querySelectorAll('button[title]').forEach(function(b) {
      var t = TITULOS_BOTONES[b.title];
      if (t) {
        b.setAttribute('data-title-es', t.es);
        b.setAttribute('data-title-mix', t.mix);
      }
    });
    actualizarTitulos();
  }"


# Controles -----
mapa <- mapa |>
  addControl(lang_btn, position = "topright") |>
  addControl(cred_btn, position = "topright") |>
  leaflet::addLayersControl(
    overlayGroups = c("limite", "agencias", "Cerros", capas$id),
    baseGroups = mapas_base,
    options = leaflet::layersControlOptions(collapsed = FALSE,
                                            hideSingleBase = TRUE,
                                            # Respetar el zIndex de los rasters;
                                            # si no, el control lo reasigna y la
                                            # última capa de la lista queda encima
                                            autoZIndex = FALSE)) |>
  htmlwidgets::onRender(js_control, data = datos_control) |>
  leaflet::addMiniMap(tiles = mapas_base[[1]],
                      toggleDisplay = TRUE,
                      position = "bottomleft")

mapa <- mapa |>
  htmlwidgets::onRender("
    function(el, x) {
      L.control.zoom({ position: 'topleft' }).addTo(this);
    }
  ") |>
  # Actualizar mini mapa al cambiar el mapa base
  htmlwidgets::onRender("
    function(el, x) {
      var myMap = this;
      myMap.on('baselayerchange',
        function (e) {
          myMap.minimap.changeLayer(L.tileLayer.provider(e.name));
        })
    }") |>
  leaflet::addEasyButtonBar(
    leaflet::easyButton(
      icon = "fa-crosshairs", title = txt_botones$ubicame$es,
      onClick = leaflet::JS("function(btn, map){ map.locate({setView: true});}")),
    leaflet::easyButton(
      icon = "fa-globe",
      title = txt_botones$zoom$es,
      onClick = leaflet::JS("function(btn, map){ map.fitBounds([
                                        [16.92588, -97.63843],
                                        [17.06979, -97.46379]
                                        ]); }"))) |>
  leaflet::addScaleBar(position = "bottomleft",
                       options = leaflet::scaleBarOptions(metric = TRUE,
                                                          imperial = FALSE)) |>
  htmlwidgets::onRender(js_titulos)

# prependContent pone el CSS antes del widget; appendContent el JS al final
mapa <- mapa |>
  htmlwidgets::prependContent(lang_css, titulo, logos_ctrl, creditos) |>
  htmlwidgets::appendContent(lang_js)

mapa

# Exportar a html----
# Se guarda en la raíz del repositorio para ser publicado con GitHub Pages desde el repo
htmlwidgets::saveWidget(mapa,
                        "index.html",
                        selfcontained = TRUE,
                        libdir = "lib_tmp",  # se borra al incrustar todo en el html
                        title = "Mapeo del cambio de cubierta y uso de suelo para el atlas interactivo del municipio de Chalcatongo de Hidalgo, Tlaxiaco, Oaxaca")
