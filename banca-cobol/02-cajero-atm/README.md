# Simulador de Cajero Automático (COBOL)

Cajero con autenticación por PIN, bloqueo de tarjeta, límites de retiro y comprobantes.

## Funciones

- Inicio de sesión con número de cuenta y PIN (3 intentos; al tercero fallido la tarjeta queda **bloqueada**, y el bloqueo se guarda en el archivo)
- Consultar saldo
- Retirar efectivo: múltiplos de 10, máximo 500 por operación y 1.000 por día, con desglose de billetes de 100, 50, 20 y 10
- Depositar
- Cambiar PIN (con confirmación)
- Comprobante con cuenta enmascarada (`******0001`), fecha, saldo y referencia

## Datos de ejemplo

El archivo `cajero.dat` se crea la primera vez con tres cuentas de prueba:

| Cuenta | Titular | PIN | Saldo |
|--------|---------|-----|-------|
| 0100000001 | Maria Perez | 1234 | 5.000,00 |
| 0100000002 | Jose Rodriguez | 4321 | 1.200,50 |
| 0100000003 | Ana Gomez | 1111 | 20.000,00 |

Para restablecer los datos (por ejemplo, desbloquear una tarjeta), borra `cajero.dat` o ejecuta `make clean`.

Nota: en consola el PIN se ve al escribirlo; es un simulador didáctico.

## Requisitos

GnuCOBOL 3.x (o la versión incluida en OpenCobolIDE).

- Debian/Ubuntu: `sudo apt install gnucobol`
- macOS: `brew install gnucobol`
- Windows: OpenCobolIDE, o WSL con Ubuntu

## Compilar y ejecutar

```bash
make run
make clean   # borra el binario y cajero.dat
```

Sin make: `cobc -x -fixed -o cajero src/cajero.cob`

## OpenCobolIDE

El código está en **formato fijo** (columnas 8-72). Abre el archivo de `src/`, déjalo con "Free format" desmarcado y pulsa Compilar y luego Ejecutar. Los archivos de datos se crean en la carpeta desde donde se ejecuta el programa.

## Conceptos de COBOL usados

- `DIVIDE ... GIVING ... REMAINDER` para validar múltiplos y calcular billetes
- Referencia por posición (`CAMPO(7:4)`) para enmascarar la cuenta
- `EVALUATE TRUE` para reglas de negocio, `INITIALIZE`, `INTEGER-PART`
