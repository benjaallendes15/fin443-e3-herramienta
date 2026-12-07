# Herramienta de riesgo de cartera – FIN443 (E3, Parte B)

Autor: Benjamin Allendes Torrealba · Programación en Finanzas (FIN443), UAI · Diciembre 2026

## Qué preguntas responde

Con un solo comando, para cualquier cartera de 20 emisores, la herramienta responde:

1. **¿Cuánto puede perder la cartera en un día?** VaR y ES histórico y normal, con backtest del VaR (Kupiec y Christoffersen) y beta contra el mercado (pieza del Desafío 4).
2. **¿Conviene cubrirla y cuánto arriesgan los bonos?** Curva cero Nelson–Siegel–Svensson, put europea (Black–Scholes con dividendos), collar de costo cero y riesgo de tasas de la cartera de bonos: duración, convexidad y shock de +100 pb (Desafío 5).
3. **¿El retorno es habilidad o suerte, y qué modelo de volatilidad pronostica mejor?** Exceso de retorno con t clásico y t de Newey–West, alfa y beta contra el mercado, GARCH(1,1) estimado en grilla y comparación fuera de muestra con QLIKE (histórica, EWMA y GARCH) (Desafío 6).

## Qué hay que instalar

- **R ≥ 4.1**. Solo usa **R base**: no hace falta instalar paquetes.
- Probada con R 4.3.3 (Linux) y R 4.4.3 (macOS, mi computador).

## Dónde poner los datos

Los datos **no** están en este repositorio. Copia la carpeta de la base del examen (`base_E3`, descomprimida) en cualquier lugar. Debe contener:

`maestro_emisores.csv`, `precios_SCL.csv`, `precios_NYC.csv`, `tipo_cambio.csv`, `eventos_corporativos.csv`, `salidas_de_bolsa.csv`, `parametros_riesgo.csv`, `tasas_mercado.csv`, `bonos_fondo.csv`, `parametros_D5.csv`, `tbill_3m.csv`, `parametros_D6.csv` y `carteras_E3.csv`.

La herramienta **no modifica** esa carpeta: copia los archivos a una carpeta temporal y trabaja ahí.

## Comando exacto

Desde la carpeta raíz de este repositorio:

```
Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>
```

Por ejemplo, con la base en una carpeta hermana:

```
Rscript herramienta_E3.R ../base_E3 21589005-8 salida
```

El RUT puede ir con o sin puntos. La cartera se toma de `carteras_E3.csv`, así que funciona con cualquier RUT del archivo sin tocar el código. Tarda menos de 1 minuto.

## Qué archivos produce (en `<carpeta_salida>`)

| Archivo | Contenido |
| --- | --- |
| `resultados_E3.csv` | Las 30 métricas del examen (`metrica,valor`), en fracciones y con punto decimal |
| `riesgo.csv`, `backtest.csv`, `calidad_datos.csv` | Salida completa del D4: VaR y ES por modelo, backtest día a día y trampas de datos encontradas |
| `resultados_D5.csv`, `calidad_tasas.csv` | Salida completa del D5: curva, opciones, bonos y problemas del archivo de tasas |
| `resultados_D6.csv`, `calidad_D6.csv` | Salida completa del D6: Newey–West, GARCH, QLIKE y calidad de la T-bill |

## Estructura

```
herramienta_E3.R   # el comando: lee el RUT, arma cartera.csv y ejecuta las tres piezas
desafio4.R         # lector de datos crudos (reglas del D4) + VaR, ES y backtest
desafio5.R         # curva NSS, put, collar y bonos
desafio6.R         # tasa libre de riesgo, Newey–West, GARCH y QLIKE
```

Los tres `desafio*.R` deben estar en la misma carpeta que `herramienta_E3.R` (también funciona si están en una subcarpeta `codigo/`). Las tres piezas son mis entregas de los desafíos 4, 5 y 6, sin cambios en los cálculos. `herramienta_E3.R` las ejecuta en una carpeta temporal con la cartera del RUT y junta las 30 métricas.

## Cómo la verifiqué

1. **`probar_mi_E3.R` del profesor:** pasa las 15 pruebas con mi RUT (21589005-8) y con otro RUT (20298170-4), en unos 20 segundos.
2. **Recálculo independiente en Python** con las salidas de la herramienta:
   - El backtest del VaR histórico da 66 incumplimientos en 2.316 días y un p-valor de Kupiec de 0,2915, igual al de la herramienta.
   - Black–Scholes recalculado con la σ del GARCH da put = 2,3664 y delta = −0,3073, iguales.
3. **Invariantes:** ES ≥ VaR; paridad put–call con error de 7·10⁻¹⁵; precio del put binomial (2,3646) y Monte Carlo (2,3786 ± 0,0119) consistentes con Black–Scholes; alfa + beta del GARCH < 1.
4. **Trampas de datos revisadas** en los archivos de calidad: tasas en % y en fracción mezcladas, plazos en días, meses y años, convenciones distintas, versiones antiguas y tasas *stale*, la nota del proveedor que dice "todo continuo" (falsa), fechas de la T-bill desordenadas y en formato EE.UU., 148 filas sin dato en la T-bill, pares duplicados, cambios de ticker, filas después de la salida de bolsa, splits y dividendos.
5. Durante los desafíos, cada pieza se verificó con una implementación independiente (Python y `data.table`). El D5 pasó las 3 pruebas ocultas del profesor.

## Limitaciones

- El GARCH se estima en una grilla (α de 0,01 a 0,30 y β de 0,50 a 0,98). Con esta base, el óptimo queda en el borde (α = 0,01), así que el α real podría ser menor.
- El VaR normal y la put de Black–Scholes suponen normalidad; las colas reales son más gruesas.
- La tasa libre de riesgo es la T-bill de EE.UU. (la cartera está en USD). Para un inversionista en pesos correspondería una tasa local.
- Las reglas de limpieza son las de los enunciados del D4, D5 y D6. Un formato de archivo muy distinto (otra columna, otra convención de tasa) podría requerir ajustes.

## Uso de IA

Usé Claude (Anthropic) para escribir el código de las piezas D4, D5 y D6 durante el curso y para armar `herramienta_E3.R`, este LEEME y el memo. Las cifras las verifiqué como se describe arriba. Los prompts y lo que revisé de cada respuesta están en `prompts_E3.md`.
