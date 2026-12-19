       IDENTIFICATION DIVISION.
       PROGRAM-ID. CARTERA-CREDITOS.
      * Cartera de creditos: cuota, clasificacion por mora y provision.
      * Archivos: creditos.dat y reporte-cartera.txt

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT ARCH-CREDITOS ASSIGN TO "creditos.dat"
               ORGANIZATION IS LINE SEQUENTIAL
               FILE STATUS IS WS-FS.
           SELECT ARCH-REPORTE ASSIGN TO "reporte-cartera.txt"
               ORGANIZATION IS LINE SEQUENTIAL
               FILE STATUS IS WS-FS-REP.

       DATA DIVISION.
       FILE SECTION.
       FD  ARCH-CREDITOS.
       01  REG-CREDITO.
           05 RK-ID           PIC X(8).
           05 RK-CLI          PIC X(25).
           05 RK-MONTO        PIC 9(9)V99.
           05 RK-TASA         PIC 99V99.
           05 RK-PLAZO        PIC 999.
           05 RK-SALDO        PIC 9(9)V99.
           05 RK-MORA         PIC 999.

       FD  ARCH-REPORTE.
       01  REG-REP            PIC X(80).

       WORKING-STORAGE SECTION.
       01  WS-FS              PIC XX.
       01  WS-FS-REP          PIC XX.
       01  WS-FIN             PIC X VALUE "N".
           88 FIN-ARCHIVO     VALUE "S".
       01  WS-OPCION          PIC X VALUE SPACE.
       01  WS-HALLADA-SW      PIC X VALUE "N".
           88 HALLADA         VALUE "S".

      * Tabla de creditos en memoria (maximo 300)
       01  WS-TABLA.
           05 T-CR OCCURS 320 TIMES.
              10 T-ID         PIC X(8).
              10 T-CLI        PIC X(25).
              10 T-MONTO      PIC 9(9)V99.
              10 T-TASA       PIC 99V99.
              10 T-PLAZO      PIC 999.
              10 T-SALDO      PIC 9(9)V99.
              10 T-MORA       PIC 999.
       01  WS-N               PIC 9(3) VALUE 0.
       01  WS-I               PIC 9(3).
       01  WS-J               PIC 9(3).
       01  WS-IDX             PIC 9(3).
       01  WS-BUSCA           PIC X(8).

      * Entrada de datos
       01  WS-ENTRADA         PIC X(40).
       01  WS-PROMPT          PIC X(45).
       01  WS-VAL             PIC S9(12)V9(4).
       01  WS-MAX             PIC 9(12)V9(4).
       01  WS-OK              PIC X VALUE "N".
           88 VALOR-OK        VALUE "S".
       01  WS-CERO            PIC X VALUE "N".
           88 ACEPTA-CERO     VALUE "S".
       01  WS-ENTERO          PIC X VALUE "N".
           88 SOLO-ENTERO     VALUE "S".
       01  WS-ID-TMP          PIC X(8).
       01  WS-CLI-TMP         PIC X(25).
       01  WS-MONTO-TMP       PIC 9(9)V99.
       01  WS-TASA-TMP        PIC 99V99.
       01  WS-PLAZO-TMP       PIC 999.
       01  WS-SALDO-TMP       PIC 9(9)V99.
       01  WS-MORA-TMP        PIC 999.

      * Calculo de cuota (sistema frances)
       01  WS-TASA-MES        PIC 9V9(10).
       01  WS-FACTOR          PIC 9(15)V9(10).
       01  WS-CUOTA           PIC 9(9)V99.

      * Clasificacion por mora (porcentajes de ejemplo, no normativos)
       01  WS-DIAS            PIC 999.
       01  WS-CAT-IDX         PIC 9.
       01  WS-CAT             PIC X.
       01  WS-CAT-TXT         PIC X(14).
       01  WS-PCT             PIC 9V99.
       01  WS-PCT100          PIC 999.
       01  WS-PROV            PIC 9(11)V99.

      * Resumen por categoria
       01  WS-RESUMEN.
           05 S-CAT OCCURS 5 TIMES.
              10 S-CANT       PIC 9(5).
              10 S-SALDO      PIC 9(12)V99.
              10 S-PROV       PIC 9(12)V99.
       01  WS-TOT-CANT        PIC 9(5).
       01  WS-TOT-SALDO       PIC 9(12)V99.
       01  WS-TOT-PROV        PIC 9(12)V99.
       01  WS-VENCIDA         PIC 9(12)V99.
       01  WS-IND-MORA        PIC 999V99.
       01  WS-IND-PROV        PIC 999V99.

      * Lineas de reporte
       01  WS-LINEA           PIC X(80).
       01  WS-LIN-DET.
           05 LD-CAT          PIC X(5).
           05 LD-DESC         PIC X(14).
           05 LD-CANT         PIC ZZZZ9.
           05 FILLER          PIC XX VALUE SPACES.
           05 LD-SALDO        PIC ZZZ,ZZZ,ZZZ,ZZ9.99.
           05 FILLER          PIC XX VALUE SPACES.
           05 LD-PROV         PIC ZZZ,ZZZ,ZZZ,ZZ9.99.
           05 FILLER          PIC XX VALUE SPACES.
           05 LD-PCT          PIC ZZ9.
           05 FILLER          PIC X VALUE "%".

      * Fecha
       01  WS-FECHA-HORA.
           05 FH-FECHA        PIC 9(8).
           05 FH-HORA         PIC 9(6).
           05 FILLER          PIC X(7).
       01  WS-FECHA8          PIC 9(8).
       01  WS-FECHA8-R REDEFINES WS-FECHA8.
           05 F8-ANO          PIC 9(4).
           05 F8-MES          PIC 99.
           05 F8-DIA          PIC 99.

      * Campos de edicion
       01  ED-MONTO           PIC ZZZ,ZZZ,ZZ9.99.
       01  ED-SALDO           PIC ZZZ,ZZZ,ZZ9.99.
       01  ED-CUOTA           PIC ZZZ,ZZZ,ZZ9.99.
       01  ED-MORA            PIC ZZ9.
       01  ED-PCT             PIC ZZ9.99.

       PROCEDURE DIVISION.
       MAIN-LOGIC.
           PERFORM CARGAR-CREDITOS
           PERFORM UNTIL WS-OPCION = "0"
               PERFORM MOSTRAR-MENU
               ACCEPT WS-OPCION
                   ON EXCEPTION
                       DISPLAY "Fin de la entrada."
                       MOVE "0" TO WS-OPCION
               END-ACCEPT
               EVALUATE WS-OPCION
                   WHEN "1" PERFORM REGISTRAR-CREDITO
                   WHEN "2" PERFORM LISTAR-CARTERA
                   WHEN "3" PERFORM ACTUALIZAR-MORA
                   WHEN "4" PERFORM REPORTE-PROVISIONES
                   WHEN "5" PERFORM CARGAR-EJEMPLOS
                   WHEN "0" DISPLAY "Sesion finalizada."
                   WHEN OTHER DISPLAY "Opcion invalida."
               END-EVALUATE
           END-PERFORM
           STOP RUN.

       MOSTRAR-MENU.
           DISPLAY " "
           DISPLAY "=========================================="
           DISPLAY "   BANCO DEMO - CARTERA DE CREDITOS"
           DISPLAY "=========================================="
           DISPLAY "1. Registrar credito"
           DISPLAY "2. Listar cartera"
           DISPLAY "3. Actualizar dias de mora"
           DISPLAY "4. Reporte de provisiones"
           DISPLAY "5. Cargar datos de ejemplo"
           DISPLAY "0. Salir"
           DISPLAY "Opcion: " WITH NO ADVANCING.

      * ------------------------------------------------------------
      * Entrada de datos
      * ------------------------------------------------------------
       LEER-TEXTO.
           DISPLAY FUNCTION TRIM(WS-PROMPT TRAILING) " "
               WITH NO ADVANCING
           ACCEPT WS-ENTRADA
               ON EXCEPTION
                   DISPLAY "Fin de la entrada."
                   STOP RUN
           END-ACCEPT.

       LEER-NUMERO.
           MOVE "N" TO WS-OK
           PERFORM UNTIL VALOR-OK
               PERFORM LEER-TEXTO
               IF FUNCTION TEST-NUMVAL(WS-ENTRADA) NOT = 0
                   DISPLAY "Entrada invalida, use solo numeros."
               ELSE
                   COMPUTE WS-VAL = FUNCTION NUMVAL(WS-ENTRADA)
                   EVALUATE TRUE
                       WHEN WS-VAL < 0
                           DISPLAY "No se permiten valores negativos."
                       WHEN WS-VAL = 0 AND NOT ACEPTA-CERO
                           DISPLAY "El valor debe ser mayor que cero."
                       WHEN SOLO-ENTERO
                            AND WS-VAL NOT = FUNCTION
                                INTEGER-PART(WS-VAL)
                           DISPLAY "Debe ser un numero entero."
                       WHEN WS-VAL > WS-MAX
                           DISPLAY "Valor fuera de rango."
                       WHEN OTHER
                           SET VALOR-OK TO TRUE
                   END-EVALUATE
               END-IF
           END-PERFORM
           MOVE "N" TO WS-CERO
           MOVE "N" TO WS-ENTERO.

      * ------------------------------------------------------------
      * Archivos
      * ------------------------------------------------------------
       BUSCAR-CREDITO.
           PERFORM VARYING WS-IDX FROM 1 BY 1
               UNTIL WS-IDX > WS-N OR T-ID(WS-IDX) = WS-BUSCA
               CONTINUE
           END-PERFORM
           IF WS-IDX > WS-N
               MOVE "N" TO WS-HALLADA-SW
           ELSE
               MOVE "S" TO WS-HALLADA-SW
           END-IF.

       CARGAR-CREDITOS.
           MOVE 0 TO WS-N
           OPEN INPUT ARCH-CREDITOS
           IF WS-FS = "00"
               MOVE "N" TO WS-FIN
               PERFORM UNTIL FIN-ARCHIVO
                   READ ARCH-CREDITOS
                       AT END SET FIN-ARCHIVO TO TRUE
                       NOT AT END
                           IF WS-N < 300
                               ADD 1 TO WS-N
                               MOVE REG-CREDITO TO T-CR(WS-N)
                           END-IF
                   END-READ
               END-PERFORM
               CLOSE ARCH-CREDITOS
           END-IF.

       GUARDAR-CREDITOS.
           OPEN OUTPUT ARCH-CREDITOS
           PERFORM VARYING WS-I FROM 1 BY 1 UNTIL WS-I > WS-N
               MOVE T-CR(WS-I) TO REG-CREDITO
               WRITE REG-CREDITO
           END-PERFORM
           CLOSE ARCH-CREDITOS.

      * ------------------------------------------------------------
      * Calculos
      * ------------------------------------------------------------
       CALCULAR-CUOTA.
           MOVE 0 TO WS-CUOTA
           COMPUTE WS-TASA-MES = WS-TASA-TMP / 100 / 12
           IF WS-TASA-MES = 0
               COMPUTE WS-CUOTA ROUNDED = WS-MONTO-TMP / WS-PLAZO-TMP
           ELSE
               COMPUTE WS-FACTOR = (1 + WS-TASA-MES) ** WS-PLAZO-TMP
                   ON SIZE ERROR
                       DISPLAY "Datos fuera de rango para la cuota."
                       EXIT PARAGRAPH
               END-COMPUTE
               COMPUTE WS-CUOTA ROUNDED =
                   WS-MONTO-TMP * WS-TASA-MES * WS-FACTOR / (WS-FACTOR -
                       1)
           END-IF.

      * Categoria segun dias de mora (entrada WS-DIAS)
       CLASIFICAR.
           EVALUATE TRUE
               WHEN WS-DIAS = 0   MOVE 1 TO WS-CAT-IDX
               WHEN WS-DIAS <= 30 MOVE 2 TO WS-CAT-IDX
               WHEN WS-DIAS <= 60 MOVE 3 TO WS-CAT-IDX
               WHEN WS-DIAS <= 90 MOVE 4 TO WS-CAT-IDX
               WHEN OTHER         MOVE 5 TO WS-CAT-IDX
           END-EVALUATE
           PERFORM CAT-POR-INDICE.

       CAT-POR-INDICE.
           EVALUATE WS-CAT-IDX
               WHEN 1
                   MOVE "A" TO WS-CAT
                   MOVE "Vigente" TO WS-CAT-TXT
                   MOVE 0.01 TO WS-PCT
               WHEN 2
                   MOVE "B" TO WS-CAT
                   MOVE "Observacion" TO WS-CAT-TXT
                   MOVE 0.05 TO WS-PCT
               WHEN 3
                   MOVE "C" TO WS-CAT
                   MOVE "Deficiente" TO WS-CAT-TXT
                   MOVE 0.20 TO WS-PCT
               WHEN 4
                   MOVE "D" TO WS-CAT
                   MOVE "Dudoso" TO WS-CAT-TXT
                   MOVE 0.50 TO WS-PCT
               WHEN OTHER
                   MOVE "E" TO WS-CAT
                   MOVE "Perdida" TO WS-CAT-TXT
                   MOVE 1.00 TO WS-PCT
           END-EVALUATE.

      * ------------------------------------------------------------
      * 1. Registrar credito
      * ------------------------------------------------------------
       REGISTRAR-CREDITO.
           DISPLAY " "
           DISPLAY "--- REGISTRO DE CREDITO ---"
           IF WS-N >= 300
               DISPLAY "Se alcanzo el limite de creditos."
               EXIT PARAGRAPH
           END-IF
           MOVE SPACES TO WS-ENTRADA
           PERFORM UNTIL WS-ENTRADA NOT = SPACES
               MOVE "Codigo del credito (max 8):" TO WS-PROMPT
               PERFORM LEER-TEXTO
           END-PERFORM
           MOVE WS-ENTRADA TO WS-ID-TMP
           MOVE WS-ID-TMP TO WS-BUSCA
           PERFORM BUSCAR-CREDITO
           IF HALLADA
               DISPLAY "Ya existe un credito con ese codigo."
               EXIT PARAGRAPH
           END-IF
           MOVE SPACES TO WS-ENTRADA
           PERFORM UNTIL WS-ENTRADA NOT = SPACES
               MOVE "Cliente:" TO WS-PROMPT
               PERFORM LEER-TEXTO
           END-PERFORM
           MOVE WS-ENTRADA TO WS-CLI-TMP

           MOVE "Monto otorgado:" TO WS-PROMPT
           MOVE 999999999 TO WS-MAX
           PERFORM LEER-NUMERO
           COMPUTE WS-MONTO-TMP ROUNDED = WS-VAL

           MOVE "Tasa anual en % (ej: 18.5):" TO WS-PROMPT
           MOVE "S" TO WS-CERO
           MOVE 99.99 TO WS-MAX
           PERFORM LEER-NUMERO
           COMPUTE WS-TASA-TMP ROUNDED = WS-VAL

           MOVE "Plazo en meses (1-360):" TO WS-PROMPT
           MOVE "S" TO WS-ENTERO
           MOVE 360 TO WS-MAX
           PERFORM LEER-NUMERO
           MOVE WS-VAL TO WS-PLAZO-TMP

           MOVE "Saldo de capital actual:" TO WS-PROMPT
           MOVE WS-MONTO-TMP TO WS-MAX
           PERFORM LEER-NUMERO
           COMPUTE WS-SALDO-TMP ROUNDED = WS-VAL

           MOVE "Dias de mora (0 si esta al dia):" TO WS-PROMPT
           MOVE "S" TO WS-CERO
           MOVE "S" TO WS-ENTERO
           MOVE 999 TO WS-MAX
           PERFORM LEER-NUMERO
           MOVE WS-VAL TO WS-MORA-TMP

           ADD 1 TO WS-N
           MOVE WS-ID-TMP TO T-ID(WS-N)
           MOVE WS-CLI-TMP TO T-CLI(WS-N)
           MOVE WS-MONTO-TMP TO T-MONTO(WS-N)
           MOVE WS-TASA-TMP TO T-TASA(WS-N)
           MOVE WS-PLAZO-TMP TO T-PLAZO(WS-N)
           MOVE WS-SALDO-TMP TO T-SALDO(WS-N)
           MOVE WS-MORA-TMP TO T-MORA(WS-N)
           PERFORM GUARDAR-CREDITOS

           PERFORM CALCULAR-CUOTA
           MOVE WS-CUOTA TO ED-CUOTA
           MOVE WS-MORA-TMP TO WS-DIAS
           PERFORM CLASIFICAR
           DISPLAY " "
           DISPLAY "Credito registrado."
           DISPLAY "Cuota mensual:  " ED-CUOTA
           DISPLAY "Clasificacion:  " WS-CAT " - " WS-CAT-TXT.

      * ------------------------------------------------------------
      * 2. Listar cartera
      * ------------------------------------------------------------
       LISTAR-CARTERA.
           DISPLAY " "
           DISPLAY "--- CARTERA DE CREDITOS ---"
           IF WS-N = 0
               DISPLAY "No hay creditos registrados."
               EXIT PARAGRAPH
           END-IF
           DISPLAY "Codigo   Cliente              Saldo capital"
                   "          Cuota  Mora Cat"
           DISPLAY "------------------------------------------------"
                   "-------------------------"
           PERFORM VARYING WS-I FROM 1 BY 1 UNTIL WS-I > WS-N
               MOVE T-MONTO(WS-I) TO WS-MONTO-TMP
               MOVE T-TASA(WS-I) TO WS-TASA-TMP
               MOVE T-PLAZO(WS-I) TO WS-PLAZO-TMP
               PERFORM CALCULAR-CUOTA
               MOVE T-MORA(WS-I) TO WS-DIAS
               PERFORM CLASIFICAR
               MOVE T-SALDO(WS-I) TO ED-SALDO
               MOVE WS-CUOTA TO ED-CUOTA
               MOVE T-MORA(WS-I) TO ED-MORA
               DISPLAY T-ID(WS-I) " " T-CLI(WS-I)(1:20) " " ED-SALDO " "
                       ED-CUOTA " " ED-MORA "  " WS-CAT
           END-PERFORM
           DISPLAY " "
           DISPLAY "Creditos: " WS-N.

      * ------------------------------------------------------------
      * 3. Actualizar mora
      * ------------------------------------------------------------
       ACTUALIZAR-MORA.
           DISPLAY " "
           DISPLAY "--- ACTUALIZAR DIAS DE MORA ---"
           MOVE "Codigo del credito:" TO WS-PROMPT
           PERFORM LEER-TEXTO
           MOVE WS-ENTRADA TO WS-BUSCA
           PERFORM BUSCAR-CREDITO
           IF NOT HALLADA
               DISPLAY "Credito no encontrado."
               EXIT PARAGRAPH
           END-IF
           MOVE "Nuevos dias de mora:" TO WS-PROMPT
           MOVE "S" TO WS-CERO
           MOVE "S" TO WS-ENTERO
           MOVE 999 TO WS-MAX
           PERFORM LEER-NUMERO
           MOVE WS-VAL TO T-MORA(WS-IDX)
           PERFORM GUARDAR-CREDITOS
           MOVE T-MORA(WS-IDX) TO WS-DIAS
           PERFORM CLASIFICAR
           COMPUTE WS-PROV ROUNDED = T-SALDO(WS-IDX) * WS-PCT
           MOVE WS-PROV TO ED-SALDO
           DISPLAY "Actualizado. Categoria: " WS-CAT " - " WS-CAT-TXT
           DISPLAY "Provision requerida: " ED-SALDO.

      * ------------------------------------------------------------
      * 4. Reporte de provisiones (pantalla y archivo)
      * ------------------------------------------------------------
       EMITIR-LINEA.
           DISPLAY FUNCTION TRIM(WS-LINEA TRAILING)
           MOVE WS-LINEA TO REG-REP
           WRITE REG-REP.

       REPORTE-PROVISIONES.
           DISPLAY " "
           IF WS-N = 0
               DISPLAY "No hay creditos registrados."
               EXIT PARAGRAPH
           END-IF
           PERFORM VARYING WS-J FROM 1 BY 1 UNTIL WS-J > 5
               MOVE 0 TO S-CANT(WS-J) S-SALDO(WS-J) S-PROV(WS-J)
           END-PERFORM
           MOVE 0 TO WS-TOT-CANT WS-TOT-SALDO WS-TOT-PROV WS-VENCIDA
           PERFORM VARYING WS-I FROM 1 BY 1 UNTIL WS-I > WS-N
               MOVE T-MORA(WS-I) TO WS-DIAS
               PERFORM CLASIFICAR
               COMPUTE WS-PROV ROUNDED = T-SALDO(WS-I) * WS-PCT
               ADD 1 TO S-CANT(WS-CAT-IDX)
               ADD T-SALDO(WS-I) TO S-SALDO(WS-CAT-IDX)
               ADD WS-PROV TO S-PROV(WS-CAT-IDX)
               ADD 1 TO WS-TOT-CANT
               ADD T-SALDO(WS-I) TO WS-TOT-SALDO
               ADD WS-PROV TO WS-TOT-PROV
               IF WS-DIAS > 30
                   ADD T-SALDO(WS-I) TO WS-VENCIDA
               END-IF
           END-PERFORM

           OPEN OUTPUT ARCH-REPORTE
           MOVE FUNCTION CURRENT-DATE TO WS-FECHA-HORA
           MOVE FH-FECHA TO WS-FECHA8
           MOVE SPACES TO WS-LINEA
           STRING "REPORTE DE CARTERA Y PROVISIONES - "
                  F8-DIA "/" F8-MES "/" F8-ANO
               DELIMITED BY SIZE INTO WS-LINEA
           END-STRING
           PERFORM EMITIR-LINEA
           MOVE SPACES TO WS-LINEA
           PERFORM EMITIR-LINEA
           MOVE SPACES TO WS-LINEA
           STRING "Cat  " "Descripcion   " "Cant." "  "
                  "     Saldo capital" "  " "         Provision" "    %"
               DELIMITED BY SIZE INTO WS-LINEA
           END-STRING
           PERFORM EMITIR-LINEA
           MOVE ALL "-" TO WS-LINEA(1:72)
           PERFORM EMITIR-LINEA

           PERFORM VARYING WS-J FROM 1 BY 1 UNTIL WS-J > 5
               MOVE WS-J TO WS-CAT-IDX
               PERFORM CAT-POR-INDICE
               MOVE WS-CAT TO LD-CAT
               MOVE WS-CAT-TXT TO LD-DESC
               MOVE S-CANT(WS-J) TO LD-CANT
               MOVE S-SALDO(WS-J) TO LD-SALDO
               MOVE S-PROV(WS-J) TO LD-PROV
               COMPUTE WS-PCT100 = WS-PCT * 100
               MOVE WS-PCT100 TO LD-PCT
               MOVE WS-LIN-DET TO WS-LINEA
               PERFORM EMITIR-LINEA
           END-PERFORM

           IF WS-TOT-SALDO > 0
               COMPUTE WS-IND-MORA ROUNDED =
                   WS-VENCIDA / WS-TOT-SALDO * 100
               COMPUTE WS-IND-PROV ROUNDED =
                   WS-TOT-PROV / WS-TOT-SALDO * 100
           ELSE
               MOVE 0 TO WS-IND-MORA WS-IND-PROV
           END-IF
           MOVE ALL "-" TO WS-LINEA(1:72)
           PERFORM EMITIR-LINEA
           MOVE "TOTAL" TO LD-CAT
           MOVE SPACES TO LD-DESC
           MOVE WS-TOT-CANT TO LD-CANT
           MOVE WS-TOT-SALDO TO LD-SALDO
           MOVE WS-TOT-PROV TO LD-PROV
           MOVE WS-IND-PROV TO LD-PCT
           MOVE WS-LIN-DET TO WS-LINEA
           PERFORM EMITIR-LINEA

           MOVE SPACES TO WS-LINEA
           PERFORM EMITIR-LINEA
           MOVE WS-IND-MORA TO ED-PCT
           MOVE SPACES TO WS-LINEA
           STRING "Indice de morosidad (mora > 30 dias): " ED-PCT "%"
               DELIMITED BY SIZE INTO WS-LINEA
           END-STRING
           PERFORM EMITIR-LINEA
           MOVE WS-IND-PROV TO ED-PCT
           MOVE SPACES TO WS-LINEA
           STRING "Provision sobre cartera total:        " ED-PCT "%"
               DELIMITED BY SIZE INTO WS-LINEA
           END-STRING
           PERFORM EMITIR-LINEA
           MOVE SPACES TO WS-LINEA
           PERFORM EMITIR-LINEA
           MOVE "Nota: porcentajes de ejemplo (didacticos)." TO WS-LINEA
           PERFORM EMITIR-LINEA
           CLOSE ARCH-REPORTE
           DISPLAY " "
           DISPLAY "Reporte guardado en reporte-cartera.txt".

      * ------------------------------------------------------------
      * 5. Datos de ejemplo
      * ------------------------------------------------------------
       CARGAR-EJEMPLOS.
           DISPLAY " "
           IF WS-N > 0
               DISPLAY "Ya hay creditos registrados; no se cargan ejemp"
                   "los."
               EXIT PARAGRAPH
           END-IF
           MOVE "CR000001" TO WS-ID-TMP
           MOVE "Maria Perez" TO WS-CLI-TMP
           MOVE 12000.00 TO WS-MONTO-TMP
           MOVE 18.00 TO WS-TASA-TMP
           MOVE 24 TO WS-PLAZO-TMP
           MOVE 9000.00 TO WS-SALDO-TMP
           MOVE 0 TO WS-MORA-TMP
           PERFORM AGREGAR-EJEMPLO
           MOVE "CR000002" TO WS-ID-TMP
           MOVE "Jose Rodriguez" TO WS-CLI-TMP
           MOVE 5000.00 TO WS-MONTO-TMP
           MOVE 24.00 TO WS-TASA-TMP
           MOVE 12 TO WS-PLAZO-TMP
           MOVE 3200.00 TO WS-SALDO-TMP
           MOVE 15 TO WS-MORA-TMP
           PERFORM AGREGAR-EJEMPLO
           MOVE "CR000003" TO WS-ID-TMP
           MOVE "Comercial Andina C.A." TO WS-CLI-TMP
           MOVE 80000.00 TO WS-MONTO-TMP
           MOVE 15.00 TO WS-TASA-TMP
           MOVE 60 TO WS-PLAZO-TMP
           MOVE 71500.00 TO WS-SALDO-TMP
           MOVE 45 TO WS-MORA-TMP
           PERFORM AGREGAR-EJEMPLO
           MOVE "CR000004" TO WS-ID-TMP
           MOVE "Ana Gomez" TO WS-CLI-TMP
           MOVE 2500.00 TO WS-MONTO-TMP
           MOVE 30.00 TO WS-TASA-TMP
           MOVE 12 TO WS-PLAZO-TMP
           MOVE 1900.00 TO WS-SALDO-TMP
           MOVE 75 TO WS-MORA-TMP
           PERFORM AGREGAR-EJEMPLO
           MOVE "CR000005" TO WS-ID-TMP
           MOVE "Taller Los Altos" TO WS-CLI-TMP
           MOVE 20000.00 TO WS-MONTO-TMP
           MOVE 21.00 TO WS-TASA-TMP
           MOVE 36 TO WS-PLAZO-TMP
           MOVE 18000.00 TO WS-SALDO-TMP
           MOVE 120 TO WS-MORA-TMP
           PERFORM AGREGAR-EJEMPLO
           MOVE "CR000006" TO WS-ID-TMP
           MOVE "Luis Marquez" TO WS-CLI-TMP
           MOVE 7500.00 TO WS-MONTO-TMP
           MOVE 16.00 TO WS-TASA-TMP
           MOVE 24 TO WS-PLAZO-TMP
           MOVE 3000.00 TO WS-SALDO-TMP
           MOVE 0 TO WS-MORA-TMP
           PERFORM AGREGAR-EJEMPLO
           PERFORM GUARDAR-CREDITOS
           DISPLAY "Se cargaron 6 creditos de ejemplo.".

       AGREGAR-EJEMPLO.
           ADD 1 TO WS-N
           MOVE WS-ID-TMP TO T-ID(WS-N)
           MOVE WS-CLI-TMP TO T-CLI(WS-N)
           MOVE WS-MONTO-TMP TO T-MONTO(WS-N)
           MOVE WS-TASA-TMP TO T-TASA(WS-N)
           MOVE WS-PLAZO-TMP TO T-PLAZO(WS-N)
           MOVE WS-SALDO-TMP TO T-SALDO(WS-N)
           MOVE WS-MORA-TMP TO T-MORA(WS-N).
