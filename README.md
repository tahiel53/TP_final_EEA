# Determinantes familiares, conductuales y socioeconómicos del exceso de peso en niños, niñas y adolescentes de Argentina

Trabajo final de **Enfoque Estadístico del Aprendizaje** · Maestría en Data Mining, FCEN-UBA · 2026

**Autores:** Snehit Dua, Agustín Lovrich y Tahiel Maccario Bragagnolo

---

## La pregunta

¿Qué pesa más en el exceso de peso de los chicos: la **familia**, la **conducta** o el **nivel socioeconómico**? ¿Y eso
cambia con la edad?

**Hipótesis:** el aporte de cada grupo de factores a la predicción del exceso de peso es distinto a los 2-5, a los 6-9 y a
los 10-17 años.

## Datos

| Fuente | Quiénes | Peso y talla | Papel |
|---|---|---|---|
| ENNyS 2 (2018-2019) | 8.031 chicos de 2 a 17 años, en hogares | medidos | base principal |
| EMSE 2018 | adolescentes de 13 a 17, en la escuela | declarados | contraste en adolescentes |
| EDSA-UCA infancia | hogares con chicos | no tiene | contexto |
| ENFR 2018 | adultos | medidos | complemento: obesidad en adultos |

Son encuestas públicas, de personas distintas (no se cruzan entre sí). Los microdatos no están en el repositorio:
`data/README.md` explica de dónde bajar cada uno. Se excluyen las adolescentes que declaran un embarazo.

**Exceso de peso** (criterio OMS): z del IMC para la edad > 2 antes de los 5 años y > 1 desde los 5.

## Cómo se analizó

1. **Variables.** De las 1.830 columnas de ENNyS 2 se registró una decisión y su motivo para cada una
   (`outputs/inventario_variables.csv`). Quedan 128 variables, sin nada calculado a partir del peso del chico ni
   preguntas que sean consecuencia del peso (por ejemplo, hacer dieta).
2. **Bloques.** Las variables se agrupan en tres bloques: familiar (peso y talla de madre y padre, hogar, primera
   infancia), socioeconómico (ingreso, educación, cobertura, vivienda, asistencia) y conductual (alimentación, actividad,
   sueño, escuela). Sexo, edad y región están siempre.
3. **Modelos.** En cada grupo de edad se ajustan las 8 combinaciones de bloques con elastic net y LightGBM (se promedian
   sus predicciones).
4. **Aporte de cada bloque.** Se mide la devianza explicada fuera de muestra (validación cruzada de 10 pliegues por
   conglomerado) y se reparte entre los tres bloques con el valor de Shapley.
5. **Incertidumbre.** Bootstrap de Rao-Wu (1.000 réplicas) respetando estratos, conglomerados y ponderadores de la
   encuesta. Cuando hay varias comparaciones, los p se corrigen por Holm.

Los datos son transversales: los resultados son **asociaciones y capacidad predictiva, no efectos causales**.

## Resultados, en el orden del video

En las figuras, **punto lleno** significa que el intervalo del 95 % excluye el valor de referencia (0 o 1) y **punto
vacío**, que lo incluye.

**Parte 1: el problema y el modelo**

- El 36 % de los chicos tiene exceso de peso (19 % a los 2-5 años, 44 % a los 6-9 y 40 % a los 10-17). No es un grupo
  de casos extremos: toda la distribución del IMC está corrida hacia arriba respecto de la referencia OMS.
- El cuestionario predice de forma moderada (AUC fuera de muestra): 0,63 con sexo y edad, 0,65 con todo el cuestionario
  salvo los padres y 0,71 sumando el peso y la talla de madre y padre.
- En un GAM, el riesgo crece de forma casi lineal con el IMC de la madre y del padre.

**Parte 2: la hipótesis**

- **Familia y conducta aportan más en la adolescencia.** Aporte de Shapley (puntos de devianza) a los 2-5 / 6-9 / 10-17
  años: familia 1,7 / 3,1 / 6,0; conducta −1,0 / −0,4 / 2,7; socioeconómico 0,1 / 0,2 / 0,5.
- 10-17 frente a 2-5: familia +4,3 y conducta +3,7, las dos significativas (Holm sobre 9 comparaciones). Frente a 6-9:
  conducta +3,2 significativa; familia +2,9 con p corregido de 0,13.
- **No se debe al tamaño de muestra:** en 30 submuestras de adolescentes del tamaño del grupo 6-9, reentrenando todo, el
  aporte de familia y de conducta queda siempre por encima del de 6-9.
- **No se debe a quién responde:** el aporte ya es mayor a los 10-12 años, cuando todavía responde un adulto, igual que
  en los más chicos.
- **Lo socioeconómico aporta poco por sí mismo**, no porque otro bloque lo tape: agregado solo da 0,6 y agregado
  después de los otros dos, 0,5; en ambos casos el intervalo incluye al cero.
- En los chicos no se encontraron diferencias de exceso de peso por ingreso, educación del hogar ni cobertura, con
  ninguno de tres ajustes (los intervalos son anchos: no alcanza para descartarlas).
- En cambio, en las **madres** la obesidad es mayor en hogares sin secundario completo (37 % contra 25 %), y en las
  **mujeres adultas** (ENFR) baja de 41 % con primario a 23 % con nivel superior. En mujeres la diferencia se mantiene
  al ajustar por ingreso, cobertura y hábitos (−13,5 puntos), y es significativamente mayor que en varones
  (interacción sexo × educación, p < 0,001 sin ajuste y p = 0,03 con ajuste).
- **Por factor:** tener una madre con obesidad se asocia con 8, 24 y 28 puntos porcentuales más de exceso de peso según
  la edad. En adolescentes, desayunar 3 días o menos (+13) y 4 h o más de actividades sedentarias (+8). Las bebidas
  azucaradas a diario se asocian con 9 puntos menos (asociación, no efecto: posible causalidad inversa).
- **Por región:** la familia es el bloque que más aporta en adolescentes en todas las regiones (significativa en todas
  salvo Cuyo). Las regiones no se comparan con un test formal: es una tendencia.
- Un modelo entrenado **sin una región** la predice igual de bien (AUC entre 0,69 y 0,74 en las seis).
- **Clima** (NASA POWER, 94 departamentos, modelos mixtos): ninguna de 7 variables se asocia con el exceso de peso tras
  corregir por Holm (p corregido ≥ 0,25).

**Parte 3: otra encuesta y para qué sirve**

- ENNyS 2 y EMSE no miden lo mismo: con variables armonizadas, las prevalencias difieren entre 9 y 24 puntos.
  Ninguna diferencia en las asociaciones resiste Holm, pero el poder es limitado.
- Corregir un posible error en el peso declarado de EMSE casi no mueve las asociaciones.
- Un modelo entrenado en una encuesta casi no predice en la otra (AUC 0,53 y 0,54), y con las 6 variables comunes
  tampoco predice bien dentro de la misma encuesta. Más casos no compensan tener menos preguntas.
- El modelo sirve para **ordenar grupos de riesgo** (curva de decisión), no para predecir el peso de un chico: el
  intervalo de predicción del 90 % del z del IMC va en promedio de −1,3 a 2,9.

## De qué script sale cada figura del video

Las figuras se generan con cuatro scripts que se corren desde la raíz del repositorio y leen las tablas de `outputs/`.
La última columna indica qué cuaderno o script produce esas tablas.

| Figura | Archivo | Script de la figura | Tablas generadas por |
|---|---|---|---|
| 1. Prevalencia por edad | `d_prevalencia.png` | `R/figuras_diapo.R` | `R/descriptivos.R` |
| 2. Percentiles del IMC | `h2_curvas_oms.png` | `R/figuras_h2.R` | `R/intervalos_extra.R` |
| 3. ENNyS 2 y EDSA-UCA | `d_uca.png` | `R/figuras_complemento.R` | `R/intervalos_extra.R` |
| 4. Selección de variables | `d_curado.png` | `R/figuras_diapo.R` | `R/curado_completo.R` |
| 5. Diseño del análisis | `d_metodo.png` | `R/figuras_diapo.R` | `R/curado_completo.R` |
| 6. Desempeño (ROC y calibración) | `d_desempeno.png` | `R/figuras_diapo.R` | `06_modelo_predictivo`, `R/intervalos_extra.R` |
| 7. GAM | `h2_gam.png` | `R/figuras_h2.R` | `08_gam` |
| 8. Aporte de cada bloque | `d_aporte.png` | `R/figuras_diapo.R` | `13_edad_region` |
| 9. Diferencias entre edades | `d_diferencias.png` | `R/figuras_diapo.R` | `13_edad_region` |
| 10. Control por tamaño | `d_control.png` | `R/figuras_diapo.R` | `R/control_tamano.R` |
| 11. Control por informante | `d_informante.png` | `R/figuras_complemento.R` | `R/control_informante.R` |
| 12. Solo y único | `h2_solo_unico.png` | `R/figuras_h2.R` | `13_edad_region` |
| 13. Socioeconómico en chicos | `d_escalera.png` | `R/figuras_complemento.R` | `16_escalera_socio` |
| 14. Madres y adultos | `d_eslabon.png` | `R/figuras_complemento.R` | `16_escalera_socio`, `17_adultos_enfr` |
| 15. Adultos con ajuste | `d_adultos_ajuste.png` | `R/figuras_complemento.R` | `R/adultos_ajuste.R` |
| 16. Diferencia por factor | `d_factores.png` | `R/figuras_diapo.R` | `14_factores` |
| 17. Aporte por región | `d_territorio.png` | `R/figuras_diapo.R` | `13_edad_region` |
| 18. Región excluida | `d_regiones.png` | `R/figuras_diapo.R` | `06_modelo_predictivo` |
| 19. Clima | `h2_clima_or.png` | `R/figuras_h2.R` | `09_clima` |
| 20. Prevalencias por encuesta | `d_niveles.png` | `R/figuras_diapo.R` | `15_base_unificada` |
| 21. Asociaciones por encuesta | `d_asociaciones.png` | `R/figuras_diapo.R` | `15_base_unificada` |
| 22. Peso declarado | `d_sesgo.png` | `R/figuras_diapo.R` | `15_base_unificada`, `R/intervalos_extra.R` |
| 23. Transferencia entre encuestas | `d_externa.png` | `R/figuras_complemento.R` | `07_todas_las_bases` |
| 24. Aporte con variables comunes | `d_bloques.png` | `R/figuras_diapo.R` | `15_base_unificada` |
| 25. Curva de decisión | `d_decision.png` | `R/figuras_diapo.R` | `R/intervalos_extra.R` |
| 26. Predicción individual | `d_intervalos.png` | `R/figuras_complemento.R` | `R/intervalos_limites.R` |
| 27. Mapa (anexo) | `h2_mapa.png` | `R/figuras_h2.R` | `11_clima_predictor` |

Los nombres sin carpeta son cuadernos de `notebooks/`.

## Cómo reproducir

**Requisitos:** R 4.5 o posterior y Quarto. Paquetes: data.table, ggplot2, patchwork, ragg, systemfonts, scales,
glmnet, lightgbm, mgcv, lme4, quantreg, haven, jsonlite y knitr. El diseño muestral se resuelve con un bootstrap de
Rao-Wu programado en `R/funciones.R` (no hace falta el paquete `survey`).

### Solo las figuras (sin bajar datos)

Las tablas de resultados ya están en `outputs/`. Desde la raíz del repositorio:

```sh
Rscript R/figuras_diapo.R
Rscript R/figuras_h2.R
Rscript R/figuras_complemento.R
```

### Todo, desde los datos originales

1. Bajar los datos según `data/README.md`.
2. Desde la raíz: `Rscript R/bajar_clima.R` (centroides de departamento y clima de NASA POWER).
3. Desde `notebooks/`, renderizar en este orden:

   ```sh
   cd notebooks
   for q in 06_modelo_predictivo 07_todas_las_bases 08_gam 09_clima 10_smn 11_clima_predictor \
            12_clima_territorio 13_edad_region 14_factores 15_base_unificada 16_escalera_socio 17_adultos_enfr; do
     quarto render $q.qmd
   done
   ```

4. Desde `notebooks/`, los análisis complementarios:

   ```sh
   Rscript ../R/descriptivos.R        # tabla de prevalencias
   Rscript ../R/control_tamano.R      # 30 submuestras; usa varios núcleos y tarda varias horas
   Rscript ../R/intervalos_extra.R    # intervalos de varias figuras (necesita 06 y 15)
   Rscript ../R/intervalos_limites.R  # predicción individual (necesita 06)
   Rscript ../R/adultos_ajuste.R      # adultos con y sin ajuste
   ```

5. Desde la raíz: `Rscript R/control_informante.R` (usa las predicciones del cuaderno 13).
6. Desde la raíz, las figuras, como en la sección anterior.

## Análisis adicionales (no están en el video)

- `R/interacciones_pares.R`: cuatro interacciones entre pares de factores (IMC de la madre × IMC del padre, IMC de los
  padres × edad, ingreso × cobertura, sedentarismo × desayuno). Ninguna resiste Holm (p corregido ≥ 0,20) ni mejora la
  predicción fuera de muestra. Desde `notebooks/`.
- `R/mapa_incertidumbre.R` y `R/figuras_mapa_ic.R`: el mapa del anexo con el intervalo del 95 % de cada departamento
  (`outputs/h2_mapa_ic.png`). El primero desde `notebooks/` (después del cuaderno 11) y el segundo desde la raíz.
- `R/control_corte.R`: repite el grupo de 2-5 años con el mismo corte que el resto (z > 1). Desde `notebooks/`.
- `notebooks/10_smn`, `11_clima_predictor` y `12_clima_territorio`: el clima con estaciones del SMN, como predictor y
  con otras especificaciones (resumidas en la Tabla 3 del anexo).
- `notebooks/01` a `05`: una primera versión explicativa con 25 variables (GLM, GAM, regresión cuantílica y
  predicción conforme). Concluía que los determinantes casi no agregaban sobre sexo y edad, algo que con el cuestionario
  completo no se sostiene. Se conserva como antecedente; `01_curado` arma su base.

## Estructura del repositorio

```
README.md
data/
  README.md                 fuentes, licencias y cómo bajar cada base
  raw/mapa/                 contornos de provincias simplificados (el resto de raw/ no se sube)
notebooks/
  01-05                     primera versión (antecedente)
  06_modelo_predictivo      modelo con todo el cuestionario: desempeño, regiones, decisión
  07_todas_las_bases        alimentos, EMSE y EDSA-UCA
  08_gam                    formas de las relaciones (GAM)
  09-12                     clima y territorio
  13_edad_region            resultado central: aporte de cada bloque por edad y región
  14_factores               diferencia de probabilidad por factor
  15_base_unificada         ENNyS 2 + EMSE: armonización, comparación y aporte con variables comunes
  16_escalera_socio         lo socioeconómico en chicos y en sus padres
  17_adultos_enfr           obesidad en adultos según educación (ENFR 2018)
R/
  funciones.R, modelado.R   diseño muestral, métricas y modelos compartidos
  curado_completo.R         de las 1.830 columnas a las variables del modelo, con su inventario
  unificada.R               base común ENNyS 2 + EMSE
  estilo.R, mapa.R          estilo de los gráficos y contornos del mapa
  bajar_clima.R             descarga del clima por departamento
  descriptivos.R            prevalencias por edad y sexo
  control_tamano.R          control por tamaño de muestra
  control_informante.R      control por informante
  control_corte.R           control por el corte de la OMS en 2-5 años
  adultos_ajuste.R          adultos con y sin ajuste por ingreso y hábitos
  intervalos_extra.R        intervalos bootstrap de varias figuras
  intervalos_limites.R      intervalo de predicción individual
  interacciones_pares.R     interacciones entre pares de factores
  mapa_incertidumbre.R      intervalo de cada departamento en el mapa
  figuras_*.R               figuras de la presentación
outputs/
  t*.csv                    tablas de resultados
  d_*.png, h2_*.png         figuras de la presentación
  f*.png                    figuras de los cuadernos
  *.rds                     base de análisis y predicciones fuera de muestra (derivadas de ENNyS 2)
```
