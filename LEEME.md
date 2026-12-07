# FIN443 - E3 Parte B
Autor: Tomás Hallows. Herramienta individual en R con asistencia de IA declarada.

## Preguntas
Integra riesgo diario y backtesting (D4), cobertura con opciones y riesgo de bonos (D5), e inferencia de desempeño y pronóstico de volatilidad (D6). Cada módulo conserva sus propios parámetros y fechas.

## Instalación y ejecución
Probado con R 4.2.3. Instalar una vez en la consola de R:
```r
install.packages("data.table")
```
Descomprimir base_E3.zip en una carpeta externa `datos`, con sus 13 CSV directamente dentro. No renombrar ni modificar las bases. Desde la TERMINAL, situado en la carpeta del código:
```text
Rscript herramienta_E3.R ../datos RUT_CON_GUION ../salida
```
Sustituir RUT_CON_GUION por un RUT incluido en carteras_E3.csv. En PowerShell, si Rscript no está en PATH:
```powershell
& "C:/Program Files/R/R-4.2.3/bin/Rscript.exe" --vanilla herramienta_E3.R ../datos (Read-Host "RUT con guion") ../salida
```
La carpeta de salida debe estar fuera de datos. Este programa recibe argumentos: no se ejecuta pulsando Source sin argumentos. No depende de rutas personales ni de objetos existentes en RStudio.

## Datos y método
Entradas: maestro_emisores.csv, precios_SCL.csv, precios_NYC.csv, tipo_cambio.csv, eventos_corporativos.csv, salidas_de_bolsa.csv, parametros_riesgo.csv, tasas_mercado.csv, bonos_fondo.csv, parametros_D5.csv, tbill_3m.csv, parametros_D6.csv y carteras_E3.csv.
Selecciona la cartera por RUT y comprueba 20 emisores y suma de pesos. Reconcilia identidad y vigencias, versiones, monedas, splits, dividendos y salidas. Construye retornos del fondo y mercado; aplica las fechas propias de cada módulo. Los pronósticos usan información previa. Ajusta NSS por grilla y MCO condicional; valora opciones y flujos de bonos. Estima inferencia HAC y GARCH por grilla y evalúa QLIKE fuera de muestra.

## Salidas
resultados_E3.csv: 30 métricas en el orden contractual, columnas metrica,valor, fracciones y punto decimal. Se imprimen en consola. También escribe cartera seleccionada, retornos, resultados detallados D4/D5/D6, backtest, comparación VaR, auditoría de cobertura, tasas limpias, flujos, calidad, inferencia y grilla GARCH. Los valores de bonos están en millones de USD conforme a los nominales de la base; opciones en unidades por cuota.

## Verificación
El mismo archivo se ejecutó en sesiones limpias con dos RUT distintos. Una implementación independiente en Python reconstruyó los retornos desde las bases y contrastó las 30 métricas de cada cartera: coincidieron las 60; máximo error relativo observado 6.47e-10. Además se comprueban invariantes de pesos, finitud y orden, paridad de opciones y positividad de varianzas. Estas comprobaciones no reemplazan el comprobador oficial, que no estaba disponible al preparar esta versión.

## Limitaciones
VaR no es una pérdida máxima garantizada. Una prueba que no rechaza no demuestra que un modelo sea verdadero. La cobertura supone opciones europeas y no incorpora costos de negociación; el collar limita ganancias. Las conclusiones corresponden a esta muestra y sus parámetros, no a una recomendación actual. Los modelos de volatilidad y la normalidad pueden omitir colas y cambios de régimen.

## IA y reproducibilidad
La IA ayudó a adaptar código previo, integrar los módulos, revisar errores, efectuar el contraste y redactar documentación. Un error inicial de selección de RUT por evaluación de nombres en data.table fue corregido utilizando rut_objetivo. Ver prompts_E3.md. Las bases del curso y resultados personales no se incluyen en el repositorio.
