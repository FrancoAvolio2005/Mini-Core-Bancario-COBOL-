# Sistema de Cuentas Bancarias (COBOL)

Núcleo básico de un banco en consola: apertura de cuentas, depósitos, retiros, transferencias y estado de cuenta con historial de movimientos.

## Funciones

1. Abrir cuenta (ahorro o corriente, con depósito inicial opcional). El número de cuenta se genera solo (10 dígitos).
2. Depósito
3. Retiro (valida fondos suficientes)
4. Transferencia entre cuentas, con comisión fija de 1,50 cobrada a la cuenta origen
5. Consulta de saldo
6. Estado de cuenta: fecha, hora, operación, monto y saldo después de cada movimiento
7. Listado de cuentas con total en saldos

## Archivos de datos

- `cuentas.dat`: una línea por cuenta (número, cédula, nombre, tipo, saldo)
- `movimientos.dat`: bitácora de movimientos (DEP, RET, TRS, TRE, COM)

Se crean solos al usar el programa. Los datos persisten entre ejecuciones.

## Requisitos

GnuCOBOL 3.x (o la versión incluida en OpenCobolIDE).

- Debian/Ubuntu: `sudo apt install gnucobol`
- macOS: `brew install gnucobol`
- Windows: OpenCobolIDE, o WSL con Ubuntu

## Compilar y ejecutar

```bash
make run     # compila y ejecuta
make clean   # borra el binario y los datos
```

Sin make: `cobc -x -fixed -o cuentas src/cuentas.cob`

## Prueba rápida

Abrir dos cuentas con 1.000 y 500, depositar 250,50 y retirar 100 en la primera, y transferir 300 a la segunda: saldos finales 849,00 y 800,00 (300 + comisión 1,50 salen de la primera).

## OpenCobolIDE

El código está en **formato fijo** (columnas 8-72). Abre el archivo de `src/`, déjalo con "Free format" desmarcado y pulsa Compilar y luego Ejecutar. Los archivos de datos se crean en la carpeta desde donde se ejecuta el programa.

## Conceptos de COBOL usados

- Tablas con `OCCURS` cargadas desde y guardadas en archivos secuenciales
- `FILE STATUS`, `OPEN EXTEND` para la bitácora
- `ON SIZE ERROR`, `REDEFINES`, `FUNCTION CURRENT-DATE`, `NUMVAL`
