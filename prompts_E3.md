# Prompts principales del E3 (Parte B) y qué verifiqué

IA usada: Claude (Claude Code). Datos y enunciado leídos en mi computador; todo se ejecutó localmente.

| # | Prompt (resumido) | Qué respondió la IA | Qué verifiqué yo |
|---|---|---|---|
| 1 | Subí el enunciado, `metricas_E3.csv`, `base_E3.zip` y `probar_mi_E3.R`: "explícame de qué se trata, qué detectas y todo". | Resumió el contrato (un comando, 30 métricas, entrega y puntaje) y listó diferencias de los datos: parámetros nuevos por pieza (VaR 97,5 %, put K = 0,97, α = 0,95…), formatos de fecha distintos (tbill en mes/día/año), `tasas_mercado.csv` con nota "todo continuo" frente a la columna `convencion`, un bono vencido, mi cartera de 20 emisores con pesos que suman 1. | Abrí los archivos y comprobé cada punto (pesos suman 1,0000; BF01 vence antes de la fecha de valoración; los parámetros). |
| 2 | "Sí, empieza con la herramienta." | Escribió `herramienta_E3.R`: crea una copia de los datos, escribe la `cartera.csv` del RUT y ejecuta mis `desafio4.R`, `desafio5.R` y `desafio6.R`, y junta las 30 métricas. | La corrí con mi RUT y con otro; pasé `probar_mi_E3.R` (15/15 OK); revisé que las cifras de mercado no cambian entre RUT y las de cartera sí. |
| 3 | Memo de una página con mis cifras. | Escribió el borrador con las 4 preguntas. | Contrasté cada cifra del memo con `riesgo.csv`, `resultados_D5.csv` y `resultados_D6.csv`; marqué como estimación propia el cálculo del pago esperado de la put y del collar, y lo dejé reproducible en `estimaciones_memo.R` (reproduce 1,10 y 3,63). |

## Errores de la IA que encontré

1. **Código que no corría.** La primera versión de `herramienta_E3.R` llamaba a Rscript con la ruta completa de
   mi carpeta ("Programación en Finanzas", con tilde) y falló con "no fue posible resolver … a UTF-8". Al
   ejecutarla vi el error; se corrigió copiando cada programa a la carpeta de trabajo y llamándolo por nombre.
2. **Alarma que no era un error.** La IA advirtió que mis valores de GARCH del D6 (α = 0,01 y β = 0,5) eran
   "muy atípicos" y "parecían un tope del optimizador". Al leer `desafio6.R` se vio que el enunciado del D6 pide
   buscar en una **grilla de centésimos** (α de 0,01 a 0,30, β de 0,50 a 0,98), y que el borde es resultado
   de esa regla, no un fallo. Con los datos nuevos da α = 0,01 y β = 0,78.
3. **Formato de números.** La primera salida escribía los valores con ceros de relleno
   (`2616.0000000000000000`); se corrigió para escribir cada número por separado.
