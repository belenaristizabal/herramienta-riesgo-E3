# Prompts principales del E3 (Parte B) y qué verifiqué

Herramienta de IA: Claude (Anthropic), con acceso a mi carpeta del curso (enunciados y códigos
del D4, D5 y D6) y a la base del examen.

## 1. "Hola, tengo que resolver el E3"

**Qué hizo la IA:** leyó el enunciado del E3, `metricas_E3.csv`, `probar_mi_E3.R`, los enunciados
del D4, D5 y D6 y mis programas `desafio4.R`, `desafio5.R` y `desafio6.R`. Propuso unirlos en un
solo script `herramienta_E3.R` con el contrato `Rscript herramienta_E3.R <datos> <RUT> <salida>`,
leyendo la cartera desde `carteras_E3.csv` y usando un solo lector de datos para las tres piezas.

**Qué verifiqué:**
- Que cada métrica use la definición y los parámetros de su desafío: D4 con `parametros_riesgo.csv`
  (α = 0,975, ventana 300, inicio 2015-06-01), D5 con `parametros_D5.csv` (valoración 2023-09-29,
  K = 0,97·S0) y D6 con `parametros_D6.csv` (inicio 2016-01-04, fin de estimación 2022-09-30,
  α = 0,95). Son distintos entre sí y distintos de los de los desafíos.
- Que el D5 use solo información hasta la fecha de valoración: compartir el lector entre las tres
  piezas y cortar en la fecha de valoración da los mismos retornos que leer solo hasta esa fecha,
  porque el retorno de un día solo depende de filas de ese día o anteriores.
- Que se tome la cartera de mi RUT (20 emisores, pesos suman 1; se guarda en `cartera_usada.csv`).

## 2. "Verifica las cifras sin traducir el código R"

**Qué hizo la IA:** escribió `verificacion/verificar.py`, una implementación en pandas/statsmodels
hecha desde los enunciados (merges de pandas en vez de claves numéricas, `statsmodels` para el
Newey–West, `brentq` para el collar, `DateOffset` para las fechas de cupón).

**Qué verifiqué:** las 30 métricas coinciden con mi RUT y con otro RUT (diferencia relativa máxima
1,3·10⁻⁹). Revisé además la paridad put–call (0), la convergencia binomial / Monte Carlo /
Black–Scholes y que la aproximación duración + convexidad quede cerca del cambio real.

## 3. "Corre probar_mi_E3.R con mi RUT y con otros"

**Qué verifiqué:** 15/15 pruebas OK con mi RUT y con tres RUT más; tarda 7 s; el resultado es igual
al ejecutar desde otra carpeta y con el RUT escrito con puntos.

## Un error que encontré en lo que propuso la IA

La primera versión de la herramienta **se cayó al llegar al D5** con
`Falta el parámetro S0 en parametros_D5.csv`. La IA había agregado una función que pasa a
minúsculas los nombres de las columnas de los parámetros, pero luego buscaba `"S0"` y `"T"` en
mayúsculas. Se corrigió haciendo que la búsqueda tampoco distinga mayúsculas. Lo detecté porque
corrí el comando completo antes de revisar cifras: el D4 terminaba y el D5 no.

Otras cosas que revisé porque la IA podría haberlas hecho mal:
- `tbill_3m.csv` trae fechas `mm/dd/aaaa` y faltantes como `"."` (148 filas): revisé que no se lean
  como `dd/mm` ni como cero.
- `tasas_mercado.csv` dice en la nota que todas las tasas son continuas, pero cada fila tiene su
  propia convención (efectiva, nominal semestral, continua) y algunas vienen en %: se usa la columna,
  no la nota.
- El bono BF01 vence antes de la fecha de valoración y queda fuera.

*(Belén: complete aquí con sus propios prompts adicionales si usó otros, por ejemplo para el memo
o el video.)*
