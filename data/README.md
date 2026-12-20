# Datos

Los microdatos no se suben al repositorio.

| Archivo | Fuente | Destino | Papel en el trabajo |
|---|---|---|---|
| `ennys2_encuesta.zip` y `ennys2_variables.csv` | ENNyS 2, 2018-2019, datos.salud.gob.ar (dataset 2d008878-d0d7-44d8-a6f8-e5ec1ed769fe), CC BY 4.0 | `data/raw/ennys2/` (descomprimir) | base principal |
| `base_alimentos_bebidas_suplementos.zip` y su PDF | mismo dataset | `data/raw/ennys2_alimentos/` y `data/raw/ennys2_docs/` | recordatorio de 24 h, se cruza por `miembro_id` |
| `ennys2_manual_metodologico.doc` | mismo dataset | `data/raw/ennys2_docs/` | diseño muestral |
| `emse_datosabiertos.zip` y libro de códigos | EMSE 2018, datos.salud.gob.ar | `data/raw/emse/` | validación externa en adolescentes |
| `ENFR2018_baseusuario.zip` y `base_replicas_enfr2018.zip` | 4ª ENFR 2018, INDEC, bases de microdatos (https://www.indec.gob.ar/indec/web/Institucional-Indec-BasesDeDatos-6) | `data/raw/enfr/` (descomprimir como `enfr2018_usuario.txt` y `enfr2018_replicas.txt`) | complemento en adultos, no se une con las otras |
| `Encuesta_de_la_Infancia__Deuda_Social_Argentina-UCA_-_A_os_2017-2024.rar` | EDSA-UCA, repositorio CONICET (https://ri.conicet.gov.ar/handle/11336/264298), CC BY-NC-SA 2.5 AR | `data/raw/uca/` (guardado como `uca_infancia_2017_2024.rar`; descomprimir en `x/`, adentro hay otros tres `.rar`) | contexto y transporte del modelo |

Clima: `R/bajar_clima.R` baja a `data/raw/clima/` los centroides de departamento (API georef de datos.gob.ar) y los
promedios 2001-2020 de NASA POWER (https://power.larc.nasa.gov). Solo se envían coordenadas de departamentos.

SMN (CC BY 2.5 AR, hay que aceptar sus términos en https://ssl.smn.gob.ar/dpd/opendata.php): `smn_normales_1981_2010.csv`
es un resumen anual por estación que armamos a partir de `estadisticas.txt` (normales 1981-2010) y del listado de estaciones.
El sitio no admite descargas automáticas: se obtuvo desde el navegador.

La licencia de la EDSA es no comercial y pide compartir igual: citar a los autores (Tuñón, Salvia, Donza, Tinoboras) y no subir los microdatos.

## Diseño de ENNyS 2

El manual metodológico describe una muestra probabilística, estratificada por región y en cuatro etapas (aglomerados,
radios censales, hogares, miembros), sobre localidades urbanas de 5.000 habitantes o más. En el análisis `EUPM` es el
estrato, `EUPM`×`UPM` el conglomerado y `F_STG_calib` el ponderador. `UPM` mezcla dos cosas: en las ciudades grandes es un código
de 8 o 9 dígitos que coincide con un radio censal de INDEC (provincia, departamento, fracción, radio) y en el resto es un
identificador corto de aglomerado, dentro de estratos por tamaño. Esta lectura es nuestra: la comprobamos contra `region`
(sin excepciones), pero el productor no la documenta. El z-score de IMC (`ZIMCE`) y la
marca de valor implausible (`Alerta_IMC`) vienen calculados en la base.

## Contornos de las provincias

`data/raw/mapa/provincias_ign.geojson` (112 MB, no se sube al repositorio) es la capa `provincia` del Instituto Geográfico Nacional, bajada del servicio WFS https://wms.ign.gob.ar/geoserver/ign/ows (`typeName=ign:provincia`, `outputFormat=application/json`). `Rscript R/mapa.R` la simplifica a `provincias_simplificado.csv` (unos 500 m de tolerancia), que sí se sube y es lo que usan los mapas.
