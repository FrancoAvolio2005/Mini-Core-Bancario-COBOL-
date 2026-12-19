       IDENTIFICATION DIVISION.
       PROGRAM-ID. BANCO-CUENTAS.
      * Sistema basico de cuentas bancarias (consola).
      * Archivos: cuentas.dat y movimientos.dat (texto de ancho fijo).

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT ARCH-CUENTAS ASSIGN TO "cuentas.dat"
               ORGANIZATION IS LINE SEQUENTIAL
               FILE STATUS IS WS-FS.
           SELECT ARCH-MOVS ASSIGN TO "movimientos.dat"
               ORGANIZATION IS LINE SEQUENTIAL
               FILE STATUS IS WS-FS.

       DATA DIVISION.
       FILE SECTION.
       FD  ARCH-CUENTAS.
       01  REG-CUENTA.
           05 RC-NUM          PIC X(10).
           05 RC-CED          PIC X(10).
           05 RC-NOM          PIC X(30).
           05 RC-TIPO         PIC X.
           05 RC-SALDO        PIC 9(11)V99.

       FD  ARCH-MOVS.
       01  REG-MOV.
           05 RM-NUM          PIC X(10).
           05 RM-FECHA        PIC 9(8).
           05 RM-HORA         PIC 9(6).
           05 RM-TIPO         PIC X(3).
           05 RM-MONTO        PIC 9(11)V99.
           05 RM-SALDO        PIC 9(11)V99.

       WORKING-STORAGE SECTION.
       01  WS-FS              PIC XX.
       01  WS-OPCION          PIC X VALUE SPACE.
       01  WS-FIN             PIC X VALUE "N".
           88 FIN-ARCHIVO     VALUE "S".
       01  WS-HALLADA-SW      PIC X VALUE "N".
           88 HALLADA         VALUE "S".

      * Tabla de cuentas en memoria (maximo 200)
       01  WS-TABLA.
           05 T-CTA OCCURS 250 TIMES.
              10 T-NUM        PIC X(10).
              10 T-CED        PIC X(10).
              10 T-NOM        PIC X(30).
              10 T-TIPO       PIC X.
              10 T-SALDO      PIC 9(11)V99.
       01  WS-N               PIC 9(3) VALUE 0.
       01  WS-MAX-CTAS        PIC 9(3) VALUE 200.
       01  WS-I               PIC 9(3).
       01  WS-IDX             PIC 9(3).
       01  WS-IDX-O           PIC 9(3).
       01  WS-IDX-D           PIC 9(3).
       01  WS-BUSCA           PIC X(10).
       01  WS-NUM-N           PIC 9(10).
       01  WS-CONT            PIC 9(5).

      * Entrada de datos
       01  WS-ENTRADA         PIC X(40).
       01  WS-PROMPT          PIC X(45).
       01  WS-VAL             PIC S9(12)V9(4).
       01  WS-MAX             PIC 9(12)V9(4).
       01  WS-OK              PIC X VALUE "N".
           88 VALOR-OK        VALUE "S".
       01  WS-CERO            PIC X VALUE "N".
           88 ACEPTA-CERO     VALUE "S".
       01  WS-MONTO           PIC 9(11)V99.
       01  WS-CED-TMP         PIC X(10).
       01  WS-NOM-TMP         PIC X(30).
       01  WS-TIPO-TMP        PIC X.
       01  WS-TIPO-IN         PIC X.
       01  WS-TIPO-TXT        PIC X(10).
       01  WS-DESCR           PIC X(18).

      * Operaciones
       01  WS-COMISION        PIC 9(3)V99 VALUE 1.50.
       01  WS-TOTAL-DEBITO    PIC 9(11)V99.
       01  WS-TOTAL-SALDOS    PIC 9(13)V99.
       01  WS-MV-CTA          PIC X(10).
       01  WS-MV-TIPO         PIC X(3).
       01  WS-MV-MONTO        PIC 9(11)V99.
       01  WS-MV-SALDO        PIC 9(11)V99.

      * Fecha y hora
       01  WS-FECHA-HORA.
           05 FH-FECHA        PIC 9(8).
           05 FH-HORA         PIC 9(6).
           05 FILLER          PIC X(7).
       01  WS-FECHA8          PIC 9(8).
       01  WS-FECHA8-R REDEFINES WS-FECHA8.
           05 F8-ANO          PIC 9(4).
           05 F8-MES          PIC 99.
           05 F8-DIA          PIC 99.
       01  WS-HORA6           PIC 9(6).
       01  WS-HORA6-R REDEFINES WS-HORA6.
           05 H6-HH           PIC 99.
           05 H6-MM           PIC 99.
           05 H6-SS           PIC 99.

      * Campos de edicion
       01  ED-MONTO           PIC ZZ,ZZZ,ZZZ,ZZ9.99.
       01  ED-SALDO           PIC ZZ,ZZZ,ZZZ,ZZ9.99.
       01  ED-TOTAL           PIC Z,ZZZ,ZZZ,ZZZ,ZZ9.99.

       PROCEDURE DIVISION.
       MAIN-LOGIC.
           PERFORM CARGAR-CUENTAS
           PERFORM UNTIL WS-OPCION = "0"
               PERFORM MOSTRAR-MENU
               ACCEPT WS-OPCION
                   ON EXCEPTION
                       DISPLAY "Fin de la entrada."
                       MOVE "0" TO WS-OPCION
               END-ACCEPT
               EVALUATE WS-OPCION
                   WHEN "1" PERFORM ABRIR-CUENTA
                   WHEN "2" PERFORM DEPOSITAR
                   WHEN "3" PERFORM RETIRAR
                   WHEN "4" PERFORM TRANSFERIR
                   WHEN "5" PERFORM CONSULTAR-SALDO
                   WHEN "6" PERFORM ESTADO-CUENTA
                   WHEN "7" PERFORM LISTAR-CUENTAS
                   WHEN "0" DISPLAY "Sesion finalizada."
                   WHEN OTHER DISPLAY "Opcion invalida."
               END-EVALUATE
           END-PERFORM
           STOP RUN.

       MOSTRAR-MENU.
           DISPLAY " "
           DISPLAY "=========================================="
           DISPLAY "   BANCO DEMO - SISTEMA DE CUENTAS"
           DISPLAY "=========================================="
           DISPLAY "1. Abrir cuenta"
           DISPLAY "2. Deposito"
           DISPLAY "3. Retiro"
           DISPLAY "4. Transferencia entre cuentas"
           DISPLAY "5. Consultar saldo"
           DISPLAY "6. Estado de cuenta (movimientos)"
           DISPLAY "7. Listado de cuentas"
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
                       WHEN WS-VAL > WS-MAX
                           DISPLAY "Valor demasiado grande."
                       WHEN OTHER
                           SET VALOR-OK TO TRUE
                   END-EVALUATE
               END-IF
           END-PERFORM.

       PEDIR-MONTO.
           MOVE 99999999999 TO WS-MAX
           PERFORM LEER-NUMERO
           COMPUTE WS-MONTO ROUNDED = WS-VAL
           MOVE "N" TO WS-CERO.

       PEDIR-CUENTA.
           PERFORM LEER-TEXTO
           MOVE WS-ENTRADA TO WS-BUSCA
           PERFORM BUSCAR-CUENTA
           IF NOT HALLADA
               DISPLAY "Cuenta no encontrada."
           END-IF.

       BUSCAR-CUENTA.
           PERFORM VARYING WS-IDX FROM 1 BY 1
               UNTIL WS-IDX > WS-N OR T-NUM(WS-IDX) = WS-BUSCA
               CONTINUE
           END-PERFORM
           IF WS-IDX > WS-N
               MOVE "N" TO WS-HALLADA-SW
           ELSE
               MOVE "S" TO WS-HALLADA-SW
           END-IF.

       TIPO-A-TEXTO.
           EVALUATE WS-TIPO-IN
               WHEN "A" MOVE "Ahorro" TO WS-TIPO-TXT
               WHEN "C" MOVE "Corriente" TO WS-TIPO-TXT
               WHEN OTHER MOVE "?" TO WS-TIPO-TXT
           END-EVALUATE.

      * ------------------------------------------------------------
      * Archivos
      * ------------------------------------------------------------
       CARGAR-CUENTAS.
           MOVE 0 TO WS-N
           OPEN INPUT ARCH-CUENTAS
           IF WS-FS = "00"
               MOVE "N" TO WS-FIN
               PERFORM UNTIL FIN-ARCHIVO
                   READ ARCH-CUENTAS
                       AT END SET FIN-ARCHIVO TO TRUE
                       NOT AT END
                           IF WS-N < WS-MAX-CTAS
                               ADD 1 TO WS-N
                               MOVE REG-CUENTA TO T-CTA(WS-N)
                           END-IF
                   END-READ
               END-PERFORM
               CLOSE ARCH-CUENTAS
           END-IF.

       GUARDAR-CUENTAS.
           OPEN OUTPUT ARCH-CUENTAS
           PERFORM VARYING WS-I FROM 1 BY 1 UNTIL WS-I > WS-N
               MOVE T-CTA(WS-I) TO REG-CUENTA
               WRITE REG-CUENTA
           END-PERFORM
           CLOSE ARCH-CUENTAS.

       REGISTRAR-MOV.
           MOVE FUNCTION CURRENT-DATE TO WS-FECHA-HORA
           MOVE WS-MV-CTA TO RM-NUM
           MOVE FH-FECHA TO RM-FECHA
           MOVE FH-HORA TO RM-HORA
           MOVE WS-MV-TIPO TO RM-TIPO
           MOVE WS-MV-MONTO TO RM-MONTO
           MOVE WS-MV-SALDO TO RM-SALDO
           OPEN EXTEND ARCH-MOVS
           IF WS-FS = "35"
               OPEN OUTPUT ARCH-MOVS
           END-IF
           WRITE REG-MOV
           CLOSE ARCH-MOVS.

      * ------------------------------------------------------------
      * 1. Abrir cuenta
      * ------------------------------------------------------------
       ABRIR-CUENTA.
           DISPLAY " "
           DISPLAY "--- APERTURA DE CUENTA ---"
           IF WS-N >= WS-MAX-CTAS
               DISPLAY "Se alcanzo el limite de cuentas."
               EXIT PARAGRAPH
           END-IF
           MOVE SPACES TO WS-ENTRADA
           PERFORM UNTIL WS-ENTRADA NOT = SPACES
               MOVE "Cedula del titular:" TO WS-PROMPT
               PERFORM LEER-TEXTO
           END-PERFORM
           MOVE WS-ENTRADA TO WS-CED-TMP
           MOVE SPACES TO WS-ENTRADA
           PERFORM UNTIL WS-ENTRADA NOT = SPACES
               MOVE "Nombre completo:" TO WS-PROMPT
               PERFORM LEER-TEXTO
           END-PERFORM
           MOVE WS-ENTRADA TO WS-NOM-TMP
           MOVE SPACE TO WS-TIPO-TMP
           PERFORM UNTIL WS-TIPO-TMP = "A" OR WS-TIPO-TMP = "C"
               MOVE "Tipo (A=Ahorro, C=Corriente):" TO WS-PROMPT
               PERFORM LEER-TEXTO
               MOVE FUNCTION UPPER-CASE(WS-ENTRADA(1:1)) TO WS-TIPO-TMP
           END-PERFORM
           MOVE "Deposito inicial (0 si no hay):" TO WS-PROMPT
           MOVE "S" TO WS-CERO
           PERFORM PEDIR-MONTO

           ADD 1 TO WS-N
           COMPUTE WS-NUM-N = 100000000 + WS-N
           MOVE WS-NUM-N TO T-NUM(WS-N)
           MOVE WS-CED-TMP TO T-CED(WS-N)
           MOVE WS-NOM-TMP TO T-NOM(WS-N)
           MOVE WS-TIPO-TMP TO T-TIPO(WS-N)
           MOVE WS-MONTO TO T-SALDO(WS-N)
           IF WS-MONTO > 0
               MOVE T-NUM(WS-N) TO WS-MV-CTA
               MOVE "DEP" TO WS-MV-TIPO
               MOVE WS-MONTO TO WS-MV-MONTO
               MOVE WS-MONTO TO WS-MV-SALDO
               PERFORM REGISTRAR-MOV
           END-IF
           PERFORM GUARDAR-CUENTAS
           DISPLAY " "
           DISPLAY "Cuenta creada. Numero: " T-NUM(WS-N).

      * ------------------------------------------------------------
      * 2. Deposito
      * ------------------------------------------------------------
       DEPOSITAR.
           DISPLAY " "
           DISPLAY "--- DEPOSITO ---"
           MOVE "Numero de cuenta:" TO WS-PROMPT
           PERFORM PEDIR-CUENTA
           IF NOT HALLADA
               EXIT PARAGRAPH
           END-IF
           MOVE "Monto a depositar:" TO WS-PROMPT
           PERFORM PEDIR-MONTO
           ADD WS-MONTO TO T-SALDO(WS-IDX)
               ON SIZE ERROR
                   DISPLAY "El deposito excede el saldo maximo."
                   EXIT PARAGRAPH
           END-ADD
           MOVE T-NUM(WS-IDX) TO WS-MV-CTA
           MOVE "DEP" TO WS-MV-TIPO
           MOVE WS-MONTO TO WS-MV-MONTO
           MOVE T-SALDO(WS-IDX) TO WS-MV-SALDO
           PERFORM REGISTRAR-MOV
           PERFORM GUARDAR-CUENTAS
           MOVE T-SALDO(WS-IDX) TO ED-SALDO
           DISPLAY "Deposito exitoso. Nuevo saldo: " ED-SALDO.

      * ------------------------------------------------------------
      * 3. Retiro
      * ------------------------------------------------------------
       RETIRAR.
           DISPLAY " "
           DISPLAY "--- RETIRO ---"
           MOVE "Numero de cuenta:" TO WS-PROMPT
           PERFORM PEDIR-CUENTA
           IF NOT HALLADA
               EXIT PARAGRAPH
           END-IF
           MOVE "Monto a retirar:" TO WS-PROMPT
           PERFORM PEDIR-MONTO
           IF WS-MONTO > T-SALDO(WS-IDX)
               DISPLAY "Fondos insuficientes."
               EXIT PARAGRAPH
           END-IF
           SUBTRACT WS-MONTO FROM T-SALDO(WS-IDX)
           MOVE T-NUM(WS-IDX) TO WS-MV-CTA
           MOVE "RET" TO WS-MV-TIPO
           MOVE WS-MONTO TO WS-MV-MONTO
           MOVE T-SALDO(WS-IDX) TO WS-MV-SALDO
           PERFORM REGISTRAR-MOV
           PERFORM GUARDAR-CUENTAS
           MOVE T-SALDO(WS-IDX) TO ED-SALDO
           DISPLAY "Retiro exitoso. Nuevo saldo: " ED-SALDO.

      * ------------------------------------------------------------
      * 4. Transferencia (con comision fija al origen)
      * ------------------------------------------------------------
       TRANSFERIR.
           DISPLAY " "
           DISPLAY "--- TRANSFERENCIA ---"
           MOVE "Cuenta origen:" TO WS-PROMPT
           PERFORM PEDIR-CUENTA
           IF NOT HALLADA
               EXIT PARAGRAPH
           END-IF
           MOVE WS-IDX TO WS-IDX-O
           MOVE "Cuenta destino:" TO WS-PROMPT
           PERFORM PEDIR-CUENTA
           IF NOT HALLADA
               EXIT PARAGRAPH
           END-IF
           MOVE WS-IDX TO WS-IDX-D
           IF WS-IDX-O = WS-IDX-D
               DISPLAY "La cuenta destino debe ser distinta."
               EXIT PARAGRAPH
           END-IF
           MOVE "Monto a transferir:" TO WS-PROMPT
           PERFORM PEDIR-MONTO
           COMPUTE WS-TOTAL-DEBITO = WS-MONTO + WS-COMISION
           IF WS-TOTAL-DEBITO > T-SALDO(WS-IDX-O)
               MOVE WS-COMISION TO ED-MONTO
               DISPLAY "Fondos insuficientes (comision: " ED-MONTO ")."
               EXIT PARAGRAPH
           END-IF
           ADD WS-MONTO TO T-SALDO(WS-IDX-D)
               ON SIZE ERROR
                   DISPLAY "El destino excede el saldo maximo."
                   EXIT PARAGRAPH
           END-ADD
           SUBTRACT WS-MONTO FROM T-SALDO(WS-IDX-O)

           MOVE T-NUM(WS-IDX-O) TO WS-MV-CTA
           MOVE "TRS" TO WS-MV-TIPO
           MOVE WS-MONTO TO WS-MV-MONTO
           MOVE T-SALDO(WS-IDX-O) TO WS-MV-SALDO
           PERFORM REGISTRAR-MOV

           SUBTRACT WS-COMISION FROM T-SALDO(WS-IDX-O)
           MOVE "COM" TO WS-MV-TIPO
           MOVE WS-COMISION TO WS-MV-MONTO
           MOVE T-SALDO(WS-IDX-O) TO WS-MV-SALDO
           PERFORM REGISTRAR-MOV

           MOVE T-NUM(WS-IDX-D) TO WS-MV-CTA
           MOVE "TRE" TO WS-MV-TIPO
           MOVE WS-MONTO TO WS-MV-MONTO
           MOVE T-SALDO(WS-IDX-D) TO WS-MV-SALDO
           PERFORM REGISTRAR-MOV

           PERFORM GUARDAR-CUENTAS
           DISPLAY "Transferencia exitosa."
           MOVE T-SALDO(WS-IDX-O) TO ED-SALDO
           DISPLAY "Saldo cuenta origen: " ED-SALDO.

      * ------------------------------------------------------------
      * 5. Consultar saldo
      * ------------------------------------------------------------
       CONSULTAR-SALDO.
           DISPLAY " "
           DISPLAY "--- CONSULTA DE SALDO ---"
           MOVE "Numero de cuenta:" TO WS-PROMPT
           PERFORM PEDIR-CUENTA
           IF NOT HALLADA
               EXIT PARAGRAPH
           END-IF
           MOVE T-TIPO(WS-IDX) TO WS-TIPO-IN
           PERFORM TIPO-A-TEXTO
           MOVE T-SALDO(WS-IDX) TO ED-SALDO
           DISPLAY "Titular: " T-NOM(WS-IDX)
           DISPLAY "Tipo:    " WS-TIPO-TXT
           DISPLAY "Saldo:   " ED-SALDO.

      * ------------------------------------------------------------
      * 6. Estado de cuenta
      * ------------------------------------------------------------
       ESTADO-CUENTA.
           DISPLAY " "
           DISPLAY "--- ESTADO DE CUENTA ---"
           MOVE "Numero de cuenta:" TO WS-PROMPT
           PERFORM PEDIR-CUENTA
           IF NOT HALLADA
               EXIT PARAGRAPH
           END-IF
           MOVE T-TIPO(WS-IDX) TO WS-TIPO-IN
           PERFORM TIPO-A-TEXTO
           DISPLAY " "
           DISPLAY "Cuenta:  " T-NUM(WS-IDX) " (" FUNCTION
               TRIM(WS-TIPO-TXT)
                   ")"
           DISPLAY "Titular: " T-NOM(WS-IDX)
           DISPLAY " "
           DISPLAY "Fecha       Hora   Operacion"
                   "                 Monto             Saldo"
           DISPLAY "------------------------------------------------"
                   "----------------------"
           MOVE 0 TO WS-CONT
           OPEN INPUT ARCH-MOVS
           IF WS-FS = "00"
               MOVE "N" TO WS-FIN
               PERFORM UNTIL FIN-ARCHIVO
                   READ ARCH-MOVS
                       AT END SET FIN-ARCHIVO TO TRUE
                       NOT AT END
                           IF RM-NUM = T-NUM(WS-IDX)
                               ADD 1 TO WS-CONT
                               PERFORM MOSTRAR-MOV
                           END-IF
                   END-READ
               END-PERFORM
               CLOSE ARCH-MOVS
           END-IF
           IF WS-CONT = 0
               DISPLAY "Sin movimientos registrados."
           END-IF
           MOVE T-SALDO(WS-IDX) TO ED-SALDO
           DISPLAY " "
           DISPLAY "Saldo actual: " ED-SALDO.

       MOSTRAR-MOV.
           MOVE RM-FECHA TO WS-FECHA8
           MOVE RM-HORA TO WS-HORA6
           EVALUATE RM-TIPO
               WHEN "DEP" MOVE "Deposito" TO WS-DESCR
               WHEN "RET" MOVE "Retiro" TO WS-DESCR
               WHEN "TRS" MOVE "Transf. enviada" TO WS-DESCR
               WHEN "TRE" MOVE "Transf. recibida" TO WS-DESCR
               WHEN "COM" MOVE "Comision" TO WS-DESCR
               WHEN OTHER MOVE RM-TIPO TO WS-DESCR
           END-EVALUATE
           MOVE RM-MONTO TO ED-MONTO
           MOVE RM-SALDO TO ED-SALDO
           DISPLAY F8-DIA "/" F8-MES "/" F8-ANO "  " H6-HH ":" H6-MM
               "  "
                   WS-DESCR " " ED-MONTO " " ED-SALDO.

      * ------------------------------------------------------------
      * 7. Listado de cuentas
      * ------------------------------------------------------------
       LISTAR-CUENTAS.
           DISPLAY " "
           DISPLAY "--- LISTADO DE CUENTAS ---"
           IF WS-N = 0
               DISPLAY "No hay cuentas registradas."
               EXIT PARAGRAPH
           END-IF
           DISPLAY "Cuenta      Titular                        Tipo"
                   "                  Saldo"
           DISPLAY "------------------------------------------------"
                   "-----------------------"
           MOVE 0 TO WS-TOTAL-SALDOS
           PERFORM VARYING WS-I FROM 1 BY 1 UNTIL WS-I > WS-N
               MOVE T-TIPO(WS-I) TO WS-TIPO-IN
               PERFORM TIPO-A-TEXTO
               MOVE T-SALDO(WS-I) TO ED-SALDO
               DISPLAY T-NUM(WS-I) "  " T-NOM(WS-I) " " WS-TIPO-TXT " "
                       ED-SALDO
               ADD T-SALDO(WS-I) TO WS-TOTAL-SALDOS
           END-PERFORM
           MOVE WS-TOTAL-SALDOS TO ED-TOTAL
           DISPLAY " "
           DISPLAY "Cuentas: " WS-N
           DISPLAY "Total en saldos: " ED-TOTAL.
