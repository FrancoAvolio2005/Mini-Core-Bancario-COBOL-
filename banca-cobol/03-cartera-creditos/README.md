# Cartera de Créditos y Provisiones (COBOL)

Módulo de riesgo de crédito: registra préstamos, calcula la cuota, clasifica cada crédito según los días de mora y genera un reporte de provisiones.

## Funciones

1. Registrar crédito (código, cliente, monto, tasa anual, plazo, saldo de capital, días de mora)
2. Listar cartera con cuota mensual (sistema francés), mora y categoría
3. Actualizar los días de mora de un crédito
4. Reporte de provisiones por categoría, en pantalla y en `reporte-cartera.txt`, con índice de morosidad
5. Cargar 6 créditos de ejemplo

## Clasificación (porcentajes de ejemplo, no normativos)

| Cat. | Días de mora | Provisión |
|------|--------------|-----------|
| A Vigente | 0 | 1 % |
| B Observación | 1 a 30 | 5 % |
| C Deficiente | 31 a 60 | 20 % |
| D Dudoso | 61 a 90 | 50 % |
| E Pérdida | más de 90 | 100 % |

El **índice de morosidad** es el saldo con más de 30 días de mora dividido entre el saldo total. Con los 6 créditos de ejemplo da 85,74 % y la provisión total es 33.530,00 (31,45 % de la cartera). Estos porcentajes son didácticos; para uso real deben ajustarse a la normativa vigente.

## Requisitos

GnuCOBOL 3.x (o la versión incluida en OpenCobolIDE).

- Debian/Ubuntu: `sudo apt install gnucobol`
- macOS: `brew install gnucobol`
- Windows: OpenCobolIDE, o WSL con Ubuntu

## Compilar y ejecutar

```bash
make run
make clean   # borra el binario, creditos.dat y el reporte
```

Sin make: `cobc -x -fixed -o cartera src/cartera.cob`

## OpenCobolIDE

El código está en **formato fijo** (columnas 8-72). Abre el archivo de `src/`, déjalo con "Free format" desmarcado y pulsa Compilar y luego Ejecutar. Los archivos de datos se crean en la carpeta desde donde se ejecuta el programa.

## Conceptos de COBOL usados

- `COMPUTE` con exponente para la cuota: `P * i * (1+i)**n / ((1+i)**n - 1)`
- Tablas con `OCCURS` para acumular totales por categoría
- `STRING ... INTO` y `WRITE ... ` para generar un reporte en archivo
- Campos de edición numérica para formato de montos
