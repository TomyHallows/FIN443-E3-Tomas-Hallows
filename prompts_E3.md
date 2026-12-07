# Declaración de uso de IA - E3 Parte B

Se utilizó Codex para integrar y adaptar los cálculos previos de D4, D5 y D6 al contrato del examen E3, producir código R, revisar resultados y preparar el memo y el guion. No se presenta el trabajo asistido como trabajo sin IA.

## Solicitudes principales efectivamente recibidas
- «resuelve», junto al enunciado E3 Parte B, base_E3.zip y metricas_E3.csv.
- «Sí, crear ese repositorio individual», al proponer FIN443-E3-Tomas-Hallows.
- «Tienes que enviarme todo ahora, para poder entregarlo, optimizando los créditos de mejor manera».

## Criterios aportados por el usuario
Ejecutar el archivo R exacto en sesión limpia con los datos correspondientes. Validar cada bloque citado y sus unidades, signos y redondeos. Calcular en R cada cifra del memo y entregar trazabilidad separada. No inventar resultados ni referencias.

## Trabajo y comprobaciones realizados por la IA
Lectura del enunciado y bases; adaptación de los lectores y módulos anteriores; selección de cartera por argumento; ejecución con dos RUT; reconstrucción independiente en Python de retornos y 30 métricas para ambas carteras; revisión de coincidencias y preparación del memo a partir de CSV generados por R.

## Error detectado y corregido
Un filtro inicial de data.table reutilizaba el nombre rut, también presente como columna. El filtro seleccionaba carteras incorrectamente y la validación de 20 emisores lo detuvo. Se sustituyó el nombre externo por rut_objetivo, se ejecutó nuevamente y se contrastaron ambos RUT.

## Alcance de la verificación
No se contó con probar_mi_E3.R. Se realizaron controles propios y contraste independiente; no se afirma haber pasado el comprobador oficial. El video debe ser grabado por el estudiante con su rostro y voz, mostrando una ejecución real.
