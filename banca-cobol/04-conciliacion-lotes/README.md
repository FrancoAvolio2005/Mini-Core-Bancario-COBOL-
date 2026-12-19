# Procesamiento de Lotes y Conciliación (COBOL)

Módulo estilo *batch* de banco: toma un archivo de transacciones con **registro de control**, las aplica a un maestro de cuentas, aparta los rechazos con su motivo y concilia los saldos.

## Flujo

1. **Opción 1**: genera `maestro.dat` (5 cuentas) y `lote.dat` (11 transacciones de ejemplo con un registro de control al final).
2. **Opción 2**: igual, pero el registro de control trae un total de créditos alterado (+100,00) para ver cómo se detecta un descuadre.
3. **Opción 3**: procesa el lote y genera `maestro-actualizado.dat` (el original no se modifica, así que se puede reprocesar), `rechazos.txt` y `reporte-lote.txt`.
4. **Opción 4**: muestra el último reporte y los rechazos.

## Formato del lote (`lote.dat`, texto de ancho fijo)

| Registro | Campos |
|----------|--------|
| Detalle (`D`) | id (8), cuenta (10), tipo `C`=crédito / `D`=débito (1), monto (9 enteros + 2 decimales, sin punto), descripción (20) |
| Control (`T`) | cantidad de detalles (6), total créditos (11+2), total débitos (11+2) |

## Validaciones y códigos de rechazo

| Cód. | Motivo |
|------|--------|
| 01 | Cuenta no existe |
| 02 | Fondos insuficientes |
| 03 | Tipo de movimiento inválido |
| 04 | Monto cero o inválido |
| 05 | ID de transacción duplicado dentro del lote |
| 06 | Cuenta bloqueada |
| 07 | Registro inválido (ni `D` ni `T`) |
| 08 | Excede el saldo máximo |

## Controles del reporte

- **Control del lote**: compara cantidad, total de créditos y total de débitos leídos contra el registro de control (o avisa si el lote no lo trae).
- **Conciliación**: verifica que `saldo inicial total + créditos aplicados − débitos aplicados = saldo final total`.
- **Resultado**: `LOTE CUADRADO` solo si ambos controles pasan.

Con los datos de ejemplo: 11 leídos, 5 aplicados, 6 rechazados (uno por cada motivo 01 a 06), créditos aplicados 2.375,25 y débitos 5.200,00.

## Requisitos

GnuCOBOL 3.x (o la versión incluida en OpenCobolIDE).

- Debian/Ubuntu: `sudo apt install gnucobol`
- macOS: `brew install gnucobol`
- Windows: OpenCobolIDE, o WSL con Ubuntu

## Compilar y ejecutar

```bash
make run     # compila y ejecuta
make clean   # borra el binario y todos los archivos generados
```

Sin make: `cobc -x -fixed -o lote src/lote.cob`

## OpenCobolIDE

El código está en **formato fijo** (columnas 8-72). Abre `src/lote.cob`, déjalo con "Free format" desmarcado y pulsa Compilar y luego Ejecutar. Los archivos se crean en la carpeta desde donde se ejecuta el programa.

## Conceptos de COBOL usados

- Archivo con dos tipos de registro (`D` y `T`) sobre el mismo `FD`
- Totales de control, validación en cascada con `EVALUATE TRUE`
- `STRING ... INTO` y `WRITE ... FROM` para generar reportes
- Tablas con `OCCURS` para detectar IDs duplicados y acumular por cuenta
