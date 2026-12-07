# Herramienta de riesgo E3 – FIN443 (UAI, Magíster en Finanzas 2026)

Autora: Belén Aristizábal · Examen final E3, Parte B

Una herramienta que, con **un solo comando**, toma los archivos crudos de dos bolsas
(Santiago y Nueva York), arma la cartera de un RUT y responde las preguntas del comité de
inversiones sobre esa cartera. Une en un solo programa las piezas de los desafíos 4, 5 y 6.

## Qué preguntas responde

| Pieza | Pregunta | Métricas principales |
|---|---|---|
| D4 – Riesgo | ¿Cuánto puede perder la cartera en un día? ¿El VaR pasa el backtest? ¿Cómo se mueve frente al mercado? | VaR y ES histórico y normal, incumplimientos, Kupiec, Christoffersen, beta |
| D5 – Cobertura y tasas | ¿Cuánto cuesta proteger la cartera con una put o un collar? ¿Cuánto pierden los bonos si las tasas suben? | Curva Nelson–Siegel–Svensson, r, q, σ, put Black–Scholes y delta, strike del collar de costo cero, valor, duración y convexidad de los bonos, shock de +100 pb |
| D6 – Habilidad o suerte | ¿El retorno sobre la tasa libre de riesgo y el alfa son significativos (Newey–West)? ¿Qué modelo de volatilidad pronostica mejor fuera de muestra? | t clásico y de Newey–West, alfa anual, GARCH(1,1) estimado por grilla, QLIKE histórica / RiskMetrics / GARCH |

## Cómo instalar

Solo necesita **R (≥ 4.0)**. Usa únicamente R base (paquete `stats`, que viene con R).

- Opcional: si el paquete `data.table` está instalado, lo usa para leer los precios más rápido
  (`install.packages("data.table")`). Sin él, la herramienta funciona igual con `read.csv`.
- La carpeta `verificacion/` (opcional) usa Python 3 con `numpy`, `pandas`, `scipy` y `statsmodels`.

## Cómo ejecutarla

Desde la carpeta del repositorio:

```
Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>
```

Ejemplo con la base del examen descomprimida en `../base_E3`:

```
Rscript herramienta_E3.R ../base_E3 21534458-4 salida
```

- El RUT puede escribirse con o sin puntos (`21.534.458-4` o `21534458-4`). Si el RUT no está en
  `carteras_E3.csv`, la herramienta se detiene con un mensaje claro.
- Tarda unos 10 segundos (el límite es 30 minutos).
- No modifica la carpeta de datos, no usa rutas fijas y crea la carpeta de salida si no existe.

## Dónde poner los datos

`<carpeta_datos>` es la carpeta con los archivos de la base. Para usar el comando tal como está
escrito arriba, descomprima `base_E3.zip` en una carpeta llamada `base_E3` **al lado** de la carpeta
del repositorio:

```
alguna_carpeta/
├── base_E3/                 <- base_E3.zip descomprimido (los 13 archivos)
└── herramienta-riesgo-E3/   <- este repositorio (aquí se ejecuta el comando)
```

Si los datos están en otro lugar, cambie solo el primer argumento por esa ruta. La carpeta debe contener:

```
maestro_emisores.csv   precios_SCL.csv   precios_NYC.csv   tipo_cambio.csv
eventos_corporativos.csv   salidas_de_bolsa.csv   parametros_riesgo.csv
tasas_mercado.csv   bonos_fondo.csv   parametros_D5.csv
tbill_3m.csv   parametros_D6.csv   carteras_E3.csv
```

Los datos del curso **no** están en este repositorio (ver `.gitignore`).

## Qué archivos produce (en `<carpeta_salida>`)

| Archivo | Contenido |
|---|---|
| `resultados_E3.csv` | `metrica,valor`: las 30 métricas del examen, en el orden de `metricas_E3.csv`, en fracciones y con punto decimal |
| `riesgo_D4.csv`, `calidad_datos_D4.csv`, `backtest_D4.csv` | Salida completa del D4 (31 métricas, 9 indicadores de calidad y el backtest día a día) |
| `resultados_D5.csv`, `calidad_tasas_D5.csv` | Salida completa del D5 (35 métricas y 11 indicadores) |
| `resultados_D6.csv`, `calidad_D6.csv` | Salida completa del D6 (25 métricas y 4 indicadores) |
| `cartera_usada.csv` | Los 20 emisores y pesos del RUT, para revisar que se usó la cartera correcta |

## El recorrido

1. **Datos crudos → retornos** (lector del D4): días del fondo = unión de las fechas de ambas bolsas;
   en filas repetidas vale la versión más alta; cada ticker se asigna al emisor vigente en esa fecha
   (cambios de ticker); las filas posteriores a una quiebra u OPA no cuentan y el emisor entrega su
   retorno final el primer día hábil siguiente; los precios de Santiago se pasan a USD con el último
   tipo de cambio disponible; el retorno total incluye splits y dividendos. Índice de mercado =
   promedio simple de todos los emisores con retorno ese día.
2. **Riesgo** (D4): VaR y ES histórico y normal, backtest con ventana móvil, RiskMetrics, GARCH con
   parámetros dados, FHS, Kupiec y Christoffersen, beta contra el mercado.
3. **Cobertura y tasas** (D5): curva NSS por grilla de τ y MCO; retornos de precio de la cartera solo
   hasta la fecha de valoración; put Black–Scholes–Merton con la σ GARCH del horizonte, binomial y
   Monte Carlo; collar de costo cero; bonos vigentes valorados con la curva, duración y convexidad
   efectivas y shock paralelo.
4. **Habilidad** (D6): exceso sobre la letra del Tesoro a 3 meses (última cotización válida), t clásico
   y Newey–West, regresión contra el mercado, GARCH estimado por grilla de máxima verosimilitud y
   validación fuera de muestra con QLIKE.

## Cómo la verifiqué

1. **Script oficial** `probar_mi_E3.R`: pasa las 15 pruebas con mi RUT y con otros tres RUT
   (carpeta de salida nueva, 7 s).
2. **Implementación independiente en Python** (`verificacion/verificar.py`): reescribí las 30 métricas
   con pandas/numpy/scipy/statsmodels a partir de los enunciados (no traduciendo el código R). Con mi
   RUT y con otro RUT, las 30 cifras coinciden con una diferencia relativa máxima de 1,3·10⁻⁹
   (la tolerancia del examen es 10⁻⁴). El Newey–West se contrastó con `statsmodels` (HAC, sin
   corrección por grados de libertad).
3. **Invariantes**: paridad put–call = 0; binomial (2,6797) y Monte Carlo (2,6920 ± 0,013) cerca de
   Black–Scholes (2,6787); la aproximación con duración y convexidad (−5,85 %) queda cerca del cambio
   real (−5,87 %); ES ≥ VaR; α + β < 1.
4. **Robustez**: el resultado es idéntico al ejecutarla desde otra carpeta y con el RUT escrito con
   puntos; un RUT inexistente da un error claro.

Uso: `python3 verificacion/verificar.py <carpeta_datos> <RUT>` imprime las 30 métricas.

## Limitaciones

- Supone que los archivos tienen los mismos nombres, columnas y reglas que en los desafíos D4–D6;
  un formato nuevo (otra convención de tasas, otra unidad de plazo, otro formato de fecha) se
  detiene con un mensaje en vez de adivinar.
- Pesos fijos con rebalanceo diario, sin costos de transacción ni impuestos.
- La put y el collar son precios teóricos (Black–Scholes con σ GARCH); no hay opciones listadas sobre
  esta cartera, así que el costo real de cubrirse sería distinto.
- El GARCH se estima en una grilla de paso 0,01 y supone media cero y errores normales.
- El VaR histórico reacciona lento a cambios bruscos de volatilidad.
- La curva se ajusta con solo 15 cotizaciones válidas.

## Qué partes hice con IA

- Partí de **mis propios programas del D4, D5 y D6** (no de las pautas) y usé Claude (Anthropic) para
  unirlos en un solo script con el contrato del examen (argumentos de carpeta, RUT y salida; lectura
  de la cartera desde `carteras_E3.csv`; un solo lector de datos para las tres piezas).
- Claude también escribió la verificación independiente en Python y el borrador de este LEEME, del
  memo y de `prompts_E3.md`. Revisé cada regla con los enunciados y las cifras con la verificación.
- Detalle de los prompts y de lo que verifiqué en `prompts_E3.md`.
