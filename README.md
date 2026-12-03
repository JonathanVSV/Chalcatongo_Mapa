# Chalcatongo_Mapa

Mapeo del cambio de cubierta y uso de suelo para el atlas interactivo del municipio de Chalcatongo de Hidalgo, Tlaxiaco, Oaxaca en  los periodos 2000 - 2013, 2013 - 2024.

## Descripción del trabajo

Información obtenida mediante un enfoque postclasificatorio. Las clasificaciones de 2000, 2013 y 2024 se obtuvieron mediante una clasificación supervisada, usando random forest, sobre mosaicos anuales sin nubes de imágenes Landsat (USGS). Las causas de cambio y los parajes se obtuvieron mediante un ejercicio de mapeo participativo con las agencias del municipio. Toda la cartografía fue generada por Fernando Jiménez.

**Cita:** Jiménez Quiroz, F., Solórzano, J. V. y García Hernández, J. (2027). Mapeo del cambio de cubierta y uso de suelo para el atlas interactivo del municipio de Chalcatongo de Hidalgo, Tlaxiaco, Oaxaca. *Terra Digitalis*, [VOLUMEN(NÚMERO)]. [https://doi.org/10.22201/igg.25940694e.2027.1.147](https://doi.org/10.22201/igg.25940694e.2027.1.147)

## Datos (carpeta `Data`, EPSG:4326)

| Carpeta / archivo | Contenido |
|---|---|
| `CUS/cus_2000.tif`, `CUS/cus_2013.tif`, `CUS/cus_2024.tif` | Cobertura y uso del suelo (GeoTIFF, entero). Tabla en `CUS/clases_cus.csv`: 1 = Bosque, 2 = Zona agrícola, 3 = Sin vegetación; 0 = sin dato. |
| `CCUS/ccus_2000_2013.tif`, `CCUS/ccus_2013_2024.tif` | Cambio de cobertura y uso del suelo clasificado (GeoTIFF, entero). Código = 10 × clase inicial + clase final (p. ej., 12 = Bosque a zona agrícola, 11 = Bosque permanencia). Tabla en `CCUS/clases_ccus.csv`. |
| `Causas de cambio/Causas de cambio 2000-2013.gpkg` / `.csv`, `Causas de cambio/Causas de cambio 2013-2024.gpkg` / `.csv` | Causas de cambio (puntos). Campos: `identificador`, `periodo`, `tipo_causa`, `tipo_causa_mixteco`, `nivel_geist_lambin` (causa próxima / subyacente / otros factores / recuperación), `causa_especifica`, `causa_especifica_mixteco`, `agencia`, `agencia_mixteco`, `anio`, `latitud`, `longitud`. |
| `Parajes/Parajes de Chalcatongo.gpkg` / `.csv` | Ubicación de los parajes (cerros). Campos: `identificador`, `paraje`, `paraje_mixteco`, `latitud`, `longitud`. `Parajes/peak.png` es el símbolo de los parajes en el mapa. |
| `Limites administrativos/Limite municipal de Chalcatongo.gpkg` | Límite municipal. |
| `Limites administrativos/Agencias de Chalcatongo.gpkg` | Polígonos de localidades con el nombre de la agencia. |
| `Logos/` | Logotipos usados en el mapa (UNICHA, UNAM, CIGA y Terra Digitalis). |

## Código

- `interactivemap_builder.R`: construye el mapa de Leaflet a partir de las capas de `Data` y lo exporta a `index.html` (autocontenido).
- La carpeta `index_files` contiene archivos auxiliares de Leaflet.

## Mapa interactivo

Consulta del mapa interactivo: [https://jonathanvsv.github.io/Chalcatongo_Mapa/](https://jonathanvsv.github.io/Chalcatongo_Mapa/)

## Licencia

- Código: MIT (ver `LICENSE`).
- Datos: CC BY 4.0 (ver `LICENSE-DATA`).
