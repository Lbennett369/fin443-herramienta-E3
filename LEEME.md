# Herramienta de riesgo E3 (FIN443, UAI)

Autor: Lucas Bennett Squella · RUT 21556442-8

Una sola orden que, dada la base de mercado y un RUT, calcula **30 métricas** de la cartera de ese RUT:
riesgo y backtest del VaR (D4), cobertura con opciones y riesgo de tasas (D5) y habilidad contra suerte con
Newey–West y GARCH (D6).

## Qué preguntas responde

| Pieza | Pregunta |
|---|---|
| D4 (10 métricas) | ¿Cuánto puede perder la cartera en un día (VaR y ES históricos y normales) y ese VaR pasa el backtest (Kupiec y Christoffersen)? ¿Qué beta tiene contra el mercado? |
| D5 (10 métricas) | ¿Cuánto cuesta una put sobre la cartera y qué collar de costo cero la acompaña? ¿Cuánto pierde la cartera de bonos si las tasas suben 100 pb (duración y convexidad)? |
| D6 (10 métricas) | ¿El retorno sobre la tasa libre de riesgo es habilidad o suerte (t de Newey–West y alfa)? ¿Qué modelo de volatilidad (histórica, EWMA o GARCH) pronostica mejor fuera de muestra (QLIKE)? |

## Qué necesita

- **R 4.x**, solo R base (no instala paquetes).
- La carpeta de datos del examen (`base_E3`) con estos 13 archivos: `maestro_emisores.csv`,
  `precios_SCL.csv`, `precios_NYC.csv`, `tipo_cambio.csv`, `eventos_corporativos.csv`,
  `salidas_de_bolsa.csv`, `parametros_riesgo.csv`, `tasas_mercado.csv`, `bonos_fondo.csv`,
  `parametros_D5.csv`, `tbill_3m.csv`, `parametros_D6.csv` y `carteras_E3.csv`.
  **Los datos no están en este repositorio**: se dejan en una carpeta aparte (por ejemplo `../base_E3`).

## Cómo ejecutarla (comando exacto)

Desde la carpeta de este repositorio:

```
Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>
```

Ejemplo:

```
Rscript herramienta_E3.R ../base_E3 21556442-8 salida
```

El RUT se acepta con o sin puntos y con o sin guion. Tarda unos 10 segundos.

En RStudio también se puede abrir `herramienta_E3.R` y usar **Source**: sin argumentos toma los tres valores
de la línea `args <- c(...)` (carpeta de datos, RUT y carpeta de salida), que se pueden editar.

## Qué produce

- `<carpeta_salida>/resultados_E3.csv`: columnas `metrica,valor`, las 30 métricas en el orden pedido,
  con punto decimal y en fracciones (no en %).
- `<carpeta_salida>/desafios/`: las salidas completas de cada desafío (`riesgo.csv`, `backtest.csv`,
  `calidad_datos.csv`, `resultados_D5.csv`, `calidad_tasas.csv`, `resultados_D6.csv`, `calidad_D6.csv`)
  y la `cartera.csv` usada.

La herramienta **no modifica** la carpeta de datos: trabaja sobre una copia temporal que borra al terminar.

## Cómo funciona

1. Lee la cartera del RUT en `carteras_E3.csv` (20 emisores).
2. Copia los datos a `<carpeta_salida>/trabajo`, escribe ahí la `cartera.csv` del RUT y ejecuta
   `src/desafio4.R`, `src/desafio5.R` y `src/desafio6.R` (mis entregas de los desafíos, sin cambios).
3. Junta las 30 métricas de `riesgo.csv`, `resultados_D5.csv` y `resultados_D6.csv`.

Recorrido de los datos: crudos (precios en dos bolsas y monedas, duplicados por versión, cambios de ticker,
salidas de bolsa, splits y dividendos, tipo de cambio) → retornos totales en USD → VaR, ES y backtest →
curva de tasas, put, collar y bonos → exceso sobre T-bill, Newey–West, GARCH y QLIKE.

## Cómo la verifiqué

- `probar_mi_E3.R` (el verificador del curso): **15 de 15 pruebas OK**, en 9 s, con mi RUT.
- La corrí con **otro RUT** (21589005-8): cambian las cifras de cartera (VaR, beta, put, alfa) y quedan
  **iguales** las de mercado (tasa, bonos, duración), como corresponde.
- Controles internos de los programas: paridad put–call = 0; put de Black–Scholes (2,605) coincide con el
  binomial (2,605) y con Monte Carlo (2,618 ± 0,013); la caída por +100 pb con valoración completa (−5,87 %)
  queda entre la de duración sola (−6,19 %) y la de duración más convexidad (−5,85 %); ES ≥ VaR; GARCH con
  α + β < 1; `MEJOR_MODELO` es el de menor QLIKE.
- Los tres programas de `src/` son los que entregué en D4, D5 y D6 (el D4 y el D5 pasaron las pruebas con
  datos ocultos del profesor; el D6 fue corregido con puntaje 2). Se probó también desde una carpeta con tilde
  y espacios en la ruta.

## Estimaciones propias del memo (no son parte de las 30 métricas)

La sección 2 del memo compara la put con el collar usando el **pago esperado en el mundo real** de cada opción.
Esas cifras no salen de `resultados_E3.csv`; las calcula `estimaciones_memo.R`:

```
Rscript estimaciones_memo.R salida/resultados_E3.csv ../base_E3
```

Supuestos: S_T lognormal, mediana que crece a la tasa histórica anual de la cartera (10,57 %, de `RET_ACUM` y
`N_DIAS`), volatilidad `SIGMA_HIST`, T = 0,5 años y sin descuento. Resultado con mi cartera: pago esperado de la
put (K = 97) = 1,10 (prima 2,61, costo neto esperado 1,50); pago esperado de la call cedida (K = 106,98) = 3,63.
Es una ilustración del orden de magnitud: la deriva histórica no es una predicción.

## Limitaciones

- Cartera de **pesos fijos** aplicados a todo el historial (sin rebalanceo ni costos de transacción).
- Las reglas ambiguas de los enunciados (por ejemplo, tasas: manda la columna `convencion`, no la nota del
  proveedor; la nota dice que todas son continuas) están declaradas como supuestos al inicio de cada
  programa en `src/`.
- El GARCH se estima en una grilla de centésimos, como pide el enunciado del D6; en esta cartera α queda
  en el borde inferior (0,01).
- **No** se replicaron de forma independiente (por ejemplo en Python) las cifras con la base del examen;
  la verificación es la de arriba.
- Solo R. No hay versión en Python.

## Qué partes hice con IA

Usé Claude (Claude Code, de Anthropic). Con IA: los tres programas de `src/` (los construí en D4, D5 y D6
con su ayuda y los revisé yo), el envoltorio `herramienta_E3.R`, este LEEME y el borrador del memo. Los
prompts y lo que verifiqué de cada respuesta están en `prompts_E3.md`. Todas las pruebas las ejecuté y
revisé yo en mi computador.
