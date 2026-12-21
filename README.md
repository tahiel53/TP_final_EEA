# Exceso de peso en niñas, niños y adolescentes de Argentina

Trabajo Final de Enfoque Estadístico del Aprendizaje (Maestría en Data Mining, FCEN-UBA, 2026).

**Pregunta:** con lo que se puede preguntar en una entrevista, sin pesar ni medir al chico, ¿qué probabilidad tiene de
tener exceso de peso? ¿Qué información sirve, a qué edad, generaliza, y cuánta incertidumbre queda?

**Datos:** ENNyS 2 (encuesta y recordatorio de 24 h), EMSE 2018 y EDSA-UCA infancia; ENFR 2018 solo para un complemento en adultos. No se incluyen las adolescentes que declaran un embarazo. Ver `data/README.md`.
Son datos transversales: se predice y se estiman asociaciones, no causas.

## Resultados principales

| | AUC (10 pliegues por conglomerados) |
|---|---|
| Sexo y edad | 0,63 |
| Cuestionario sin peso ni talla de los padres | 0,65 |
| Cuestionario completo | 0,71 |

- La ganancia viene sobre todo del peso y la talla de madre y padre.
- Entrenado sin una región, predice esa región igual de bien.
- Entre ENNyS 2 y EMSE, con variables armonizadas, casi no se transfiere (AUC cerca de 0,53).
- Un GAM sobre las variables que elige el elastic net rinde casi igual (AUC 0,70) y muestra las formas; con las 128 variables a la vez sobreajusta.
- El exceso de peso varía muy poco entre departamentos (menos del 1 %) y el clima del departamento no muestra asociaciones firmes: con las estaciones del SMN aparecen viento y humedad, pero no resisten sacar la Patagonia.
- **Hipótesis (resultado central):** el aporte de los bloques cambia con la edad. En adolescentes la familia explica 6,0 puntos de devianza (1,7 a los 2-5 años) y la conducta 2,7; lo socioeconómico casi nada a toda edad. La familia se sostiene al igualar los tamaños de muestra; la conducta es más frágil. La prueba región por bloque del primer análisis (02) no es significativa; no se repitió con el modelo completo.
- Lo socioeconómico no muestra diferencias claras en los chicos, ni ajustando solo por sexo, edad y región (`16_escalera_socio`). En las madres y en las mujeres adultas la educación sí se asocia con la obesidad (complemento, `17_adultos_enfr`, a partir del análisis de Tahiel).
- El salto de la adolescencia ya aparece a los 10-12 años, con el mismo informante adulto que los más chicos (`R/control_informante.R`).
- Clima, en piloto: hay un patrón geográfico (más exceso hacia el sur) que el clima no explica; no se ven asociaciones más intensas en contextos desfavorables, ni se predicen mejor los departamentos no vistos.
- Cuatro interacciones entre pares de factores (IMC de la madre por el del padre, IMC de los padres por la edad, ingreso por cobertura, sedentarismo por desayuno) no resisten Holm (p corregido de 0,20 o más) ni mejoran la predicción fuera de muestra (`outputs/t21_interacciones_pares.csv`).
- Para un chico en particular el intervalo del 90 % sobre el z-score mide más de 4 desvíos.

## Reproducir

R 4.5 y Quarto. Paquetes: data.table, ggplot2, glmnet, lightgbm, quantreg, haven, readxl, mgcv, knitr, rmarkdown.
El diseño muestral se resuelve con bootstrap de Rao-Wu programado en `R/funciones.R` (no requiere `survey`).

1. Bajar los datos según `data/README.md`.
2. Desde `notebooks/`, renderizar `01_curado`, `06_modelo_predictivo`, `07_todas_las_bases`, `08_gam`, `09_clima`, `10_smn`, `11_clima_predictor`, `12_clima_territorio`, `13_edad_region`, `14_factores` y `15_base_unificada`, en ese orden; después, desde `notebooks/`, `Rscript ../R/control_tamano.R` y `Rscript ../R/descriptivos.R` (antes de `09`, correr `Rscript R/bajar_clima.R` desde la raíz). Luego, desde `notebooks/`, `16_escalera_socio` y `17_adultos_enfr`, desde la raíz `Rscript R/control_informante.R` (usa las predicciones del cuaderno 13). Desde `notebooks/`, `Rscript ../R/intervalos_extra.R` y `Rscript ../R/adultos_ajuste.R` (intervalos de las figuras y ajuste de adultos), y por último, desde la raíz, `Rscript R/figuras_diapo.R`, `Rscript R/figuras_h2.R` y `Rscript R/figuras_complemento.R`. Para las interacciones entre pares de factores y el mapa con intervalos: desde `notebooks/`, `Rscript ../R/interacciones_pares.R` y `Rscript ../R/mapa_incertidumbre.R`; después, desde la raíz, `Rscript R/figuras_mapa_ic.R`.

## Estructura

```
R/funciones.R        diseño muestral y métricas
R/estilo.R           estilo común de todos los gráficos (tema, paleta, mapa)
R/mapa.R             contornos de provincias (IGN) simplificados para el mapa
R/figuras_diapo.R     figuras grandes de la presentación (outputs/d_*.png)
R/figuras_h2.R       figuras h2_* de la presentación
R/figuras_complemento.R  escalera socioeconómica y complemento de adultos
R/control_tamano.R   control por tamaño de muestra (30 sorteos, en paralelo)
R/intervalos_extra.R intervalos bootstrap para las figuras (cuantiles, calibración, decisión, UCA, sesgo)
R/adultos_ajuste.R   gradiente educativo en adultos con y sin ajuste por ingreso y hábitos
R/interacciones_pares.R  cuatro interacciones entre pares de factores (IMC madre x IMC padre, IMC padres x edad, ingreso x cobertura, sedentarismo x desayuno): Wald con Rao-Wu y Holm
R/mapa_incertidumbre.R   intervalo 95 % de la probabilidad estimada en cada departamento (outputs/t11_mapa_ic.csv)
R/figuras_mapa_ic.R      mapa con el intervalo de cada departamento (outputs/h2_mapa_ic.png)
R/curado_completo.R  de las 1.830 columnas a las variables del modelo, con su inventario
R/modelado.R         matrices, boosting y validación cruzada
R/bajar_clima.R      centroides de departamento y climatología
notebooks/06, 07     modelo predictivo; alimentos, EMSE y UCA
notebooks/08, 09, 10 GAM y variación territorial; clima; control con el SMN
notebooks/11, 12     otras formas de usar el clima; clima y territorio
notebooks/15         base unificada ENNyS 2 + EMSE: armonización, niveles, heterogeneidad, sesgo del peso declarado, bloques
R/unificada.R        arma la tabla común de las dos encuestas
R/descriptivos.R     tabla 1: prevalencias por edad y sexo, con intervalos
notebooks/13, 14     resultado central: aporte de cada bloque por edad y región; diferencia de probabilidad por factor
notebooks/16         lo socioeconómico en escalera: solo, con conducta y con el peso de los padres
notebooks/17         complemento: obesidad en adultos según educación (ENFR 2018)
notebooks/01 a 05    primera versión, explicativa, con 25 variables (GLM, GAM, cuantílica, conforme)
outputs/             tablas (t*), figuras (f*) e inventario_variables.csv
```

## Primera versión (notebooks 02 a 05)

Usaba 25 variables y concluía que los determinantes casi no agregaban sobre sexo y edad. Esa conclusión valía solo
para ese conjunto: con el cuestionario completo no se sostiene. Se conserva como análisis complementario.

Su filtro de implausibles admite `LIMITE_Z=6` (|z| ≤ 6 en lugar de la alerta OMS, |z| > 5); las tablas de esa corrida
están en `outputs/sensibilidad_z6/` y no cambian las conclusiones de esa versión. Esa prueba no se repitió con el
modelo completo.
