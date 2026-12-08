# Herramienta de riesgo de cartera (FIN443 · E3 Parte B)

Autora: **Maite Calvo** (RUT 21.494.696-3) · Magíster en Finanzas UAI 2026

## Qué preguntas responde
Con un solo comando, a partir de los datos crudos del mercado y una cartera (la de un RUT):

1. **¿Cuánto puede perder la cartera en un día?** VaR y ES históricos y normales, y backtest del VaR (incumplimientos, Kupiec y Christoffersen). Pieza del Desafío 4.
2. **¿Conviene cubrirla y cuánto pierden los bonos si suben las tasas?** Curva de tasas (Nelson–Siegel–Svensson), put Black–Scholes con dividendos, delta, collar de costo cero, valor, duración modificada y convexidad de la cartera de bonos, y su cambio ante un alza de tasas. Pieza del Desafío 5.
3. **¿El retorno es habilidad o suerte? ¿Qué modelo de volatilidad pronostica mejor?** Exceso sobre la letra del Tesoro con t clásico y de Newey–West, alfa y beta contra el mercado, GARCH(1,1) estimado y comparación fuera de muestra (QLIKE) entre volatilidad histórica, EWMA y GARCH. Pieza del Desafío 6.

## Qué instalar
- **R 4.x** (https://cran.r-project.org). No necesita paquetes: solo usa R base.
- Opcional: el paquete `data.table` acelera la lectura de los precios (`install.packages("data.table")`). Si no está instalado, la herramienta usa `read.table` y da las mismas cifras.

## Comando exacto
Desde la carpeta de este repositorio:

```
Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>
```

Ejemplo (con los datos en una carpeta `base_E3` al lado del repositorio):

```
Rscript herramienta_E3.R ../base_E3 21494696-3 salida
```

El RUT se puede escribir con o sin puntos y guion (`21494696-3` o `21.494.696-3`).

## Dónde poner los datos y qué produce
`<carpeta_datos>` debe contener (mismos nombres y formatos que en los desafíos; **los datos no están en este repositorio**):
`maestro_emisores.csv, precios_SCL.csv, precios_NYC.csv, tipo_cambio.csv, eventos_corporativos.csv, salidas_de_bolsa.csv, parametros_riesgo.csv, tasas_mercado.csv, bonos_fondo.csv, parametros_D5.csv, tbill_3m.csv, parametros_D6.csv, carteras_E3.csv`.

La herramienta **no modifica** esa carpeta: copia los archivos a una carpeta temporal y trabaja ahí.

En `<carpeta_salida>` escribe:
- `resultados_E3.csv` (columnas `metrica,valor`): las 30 métricas del examen, en fracciones y con punto decimal.
- Las salidas completas de cada pieza: `riesgo.csv`, `backtest.csv`, `calidad_datos.csv` (D4); `resultados_D5.csv`, `calidad_tasas.csv` (D5); `resultados_D6.csv`, `calidad_D6.csv` (D6).

## Estructura
- `herramienta_E3.R`: lee los argumentos, toma la cartera del RUT desde `carteras_E3.csv`, prepara la carpeta de trabajo, corre las tres piezas y junta las 30 métricas.
- `R/d4_riesgo.R`: lector de datos crudos (versiones, cambios de ticker, salidas de bolsa, tipo de cambio, splits y dividendos) y riesgo y backtest del VaR.
- `R/d5_cobertura_tasas.R`: limpieza de tasas (unidades, convenciones, versiones, cotizaciones *stale*), curva NSS, opciones y bonos.
- `R/d6_habilidad.R`: limpieza de `tbill_3m.csv` (fechas mm/dd/aaaa, "." sin dato, tasa en %, días sin publicación), Newey–West, GARCH y validación fuera de muestra.

## Cómo la verifiqué
- `probar_mi_E3.R` (del curso): todas las pruebas en **OK** con mi RUT y con otro RUT del archivo, en una carpeta de datos con espacios en el nombre; tarda unos 5 segundos.
- Las tres piezas son mis programas del D4, D5 y D6, que pasaron sus probadores. En el D6 comparé Newey–West con el paquete `sandwich` (idéntico) y revisé el GARCH a mano en los primeros días.
- Revisé que la carpeta de datos queda igual (mismos 13 archivos) y que el RUT con puntos da exactamente el mismo `resultados_E3.csv`.
- Revisé que las cifras sean coherentes: ES ≥ VaR, duración y convexidad positivas, pérdida ante alza de tasas, MEJOR_MODELO = menor QLIKE.

## Limitaciones
- Aplica las reglas de datos de los enunciados del D4, D5 y D6: corrige las trampas conocidas, pero un tipo de problema nuevo en los datos no se detectaría solo.
- El GARCH se estima con una grilla (α de 0,01 a 0,30; β de 0,50 a 0,98); si el óptimo cae en el borde, el verdadero máximo está fuera.
- Las cifras dependen de los parámetros y de un solo corte de fechas; no evalúa costos de transacción.

## Uso de IA
Usé Claude (Anthropic) para escribir el código de los desafíos 4, 5 y 6, para unirlos en `herramienta_E3.R` y para redactar este LEEME. Revisé cada resultado corriendo los probadores del curso y comprobaciones propias (detalle en `prompts_E3.md`).
