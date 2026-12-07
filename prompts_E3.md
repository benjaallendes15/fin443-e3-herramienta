# Prompts principales y qué verifiqué (E3, Parte B)

Herramienta de IA: Claude (Anthropic), en una conversación que usé durante todo el curso.

| # | Prompt (resumen fiel) | Qué produjo la IA | Qué verifiqué |
| --- | --- | --- | --- |
| 1 | "Claude, ahora tengo que hacer la parte B del examen [...] estas son todo lo que subió el profesor" (adjunté el enunciado, `base_E3.zip`, `metricas_E3.csv` y `probar_mi_E3.R`) | Propuso no reescribir nada: un `herramienta_E3.R` que copia los datos a una carpeta temporal, arma `cartera.csv` desde `carteras_E3.csv` y ejecuta mis programas del D4, D5 y D6 | Que no modifique la carpeta de datos; que funcione con mi RUT y con otro RUT (`probar_mi_E3.R`: 15 de 15 OK en ambos); que las 30 métricas salgan en el orden de `metricas_E3.csv` |
| 2 | (D4) "ahora tengo que hacer el desafío 4 [...] dime qué hacer paso a paso" | Lector de datos crudos (versiones, cambios de ticker, salidas de bolsa, tipo de cambio, splits y dividendos) y VaR/ES con backtest | `probar_mi_entrega4.R` del profesor; recálculo independiente con `data.table`; en el E3, recalculé en Python los 66 incumplimientos y el p-valor de Kupiec (0,2915) desde `backtest.csv` |
| 3 | (D5) "ahora tengo que hacer el desafío 5, hazlo y dime si te hace falta algo" | Curva NSS, put Black–Scholes con dividendos, binomial, Monte Carlo, collar y bonos | Paridad put–call; binomial y Monte Carlo contra Black–Scholes; en el E3 recalculé la put (2,3664) y la delta (−0,3073) en Python. El D5 pasó las 3 pruebas ocultas del profesor |
| 4 | (D6) "ahora tengo que hacer el desafío 6 [...]" | Lectura de la T-bill, Newey–West, GARCH en grilla y QLIKE fuera de muestra | Comparé las 25 cifras del D6 con statsmodels (Python): coincidieron |

## Errores que encontré en lo que propuso la IA

- **D5, variable sobrescrita (error silencioso):** la primera versión calculaba la tasa libre de riesgo de la curva como `r` y después el lector de precios reutilizaba `r` y `q` para los retornos. El programa corría sin error, pero la put usaba una tasa equivocada. Lo detectamos al comparar con el cálculo independiente; se corrigió calculando `r <- zc(T)` después del lector.
- **D5, referencia con DOI de memoria:** la IA dio un DOI para Annaert et al. (2009) que no coincidía con el real (`10.1016/j.jbankfin.2008.08.002`). Desde entonces verifico cada DOI en el PDF o en doi.org.
- **E3:** al recalcular la put en Python con la volatilidad histórica obtuve 2,2387 en vez de 2,3664. No era un error del programa: la definición del D5 usa la volatilidad del GARCH a 126 días. Con esa σ, el recálculo coincide.
