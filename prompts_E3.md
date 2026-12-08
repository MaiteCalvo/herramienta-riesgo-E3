# Prompts principales (E3 Parte B) y qué verifiqué

Herramienta de IA: **Claude (Anthropic)**, la misma que usé en los desafíos 4 a 7.

| # | Prompt (resumen) | Qué verifiqué de la respuesta |
|---|---|---|
| 1 | "Hay una segunda parte de mi examen en la que te necesito, es la carpeta E3" (con el enunciado, `metricas_E3.csv`, `probar_mi_E3.R` y `base_E3.zip`). | Que la IA leyera el contrato completo: comando con 3 argumentos, 30 métricas en orden, no modificar los datos, menos de 30 minutos. |
| 2 | "Une mis programas del D4, D5 y D6 en una sola herramienta que tome la cartera del RUT desde carteras_E3.csv." | Corrí `probar_mi_E3.R` con mi RUT y con otro RUT: todo en OK. Comprobé que las métricas salgan con los mismos nombres de los desafíos. |
| 3 | "Revisa que no modifique la carpeta de datos y que funcione con rutas con espacios y con el RUT con puntos." | La carpeta de datos quedó con los mismos 13 archivos; con `21.494.696-3` el resultado es idéntico al de `21494696-3`; funciona con una carpeta llamada "datos con espacio". |
| 4 | "Revisa las trampas de los datos nuevos (tasas, tbill, precios)." | Leí los archivos de calidad: 20.298 pares duplicados por versión, 24 cambios de ticker, 1.799 filas posteriores a una salida de bolsa, 148 filas sin dato en tbill, tasas en % y en distintas convenciones, 1 bono vencido. La nota del proveedor en `tasas_mercado.csv` dice que todas las tasas son continuas, pero cada fila trae su convención: uso la de cada fila, como en el D5. |
| 5 | "Hazme el memo de una página con mis cifras." | Comparé cada cifra del memo con `resultados_E3.csv` y las salidas completas (VaR 1,61 %, ES 2,17 %, Kupiec 0,35, put 2,13, collar 107,38, −5,87 % ante +100 pb, alfa −1,56 % con t −0,55, menor QLIKE la histórica). |

## Un error que encontré en lo que propuso la IA
En el D6 la primera versión de la función GARCH que propuso la IA tenía una línea sobrante y mal armada en la recursión de la varianza; se corrigió y después comprobé la recursión con un cálculo a mano de los primeros días. En el D7 la primera versión fallaba el primer día de la muestra (no manejaba el dato faltante del día anterior) y se corrigió antes de entregar. En el examen, la IA intentó leer el enunciado con una librería externa desde internet y no estaba permitido; lo resolvimos descargando el PDF a mi carpeta.
