       IDENTIFICATION DIVISION.
       PROGRAM-ID. CAJERO-ATM.
      * Simulador de cajero automatico (consola).
      * Archivo: cajero.dat (se crea con 3 cuentas de ejemplo).

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT ARCH-TARJETAS ASSIGN TO "cajero.dat"
               ORGANIZATION IS LINE SEQUENTIAL
               FILE STATUS IS WS-FS.

       DATA DIVISION.
       FILE SECTION.
       FD  ARCH-TARJETAS.
       01  REG-TARJETA.
           05 RT-NUM          PIC X(10).
           05 RT-NOM          PIC X(30).
           05 RT-PIN          PIC 9(4).
           05 RT-SALDO        PIC 9(11)V99.
           05 RT-INTENTOS     PIC 9.
           05 RT-ESTADO       PIC X.
           05 RT-RET-DIA      PIC 9(9)V99.
           05 RT-RET-FECHA    PIC 9(8).

       WORKING-STORAGE SECTION.
       01  WS-FS              PIC XX.
       01  WS-FIN             PIC X VALUE "N".
           88 FIN-ARCHIVO     VALUE "S".
       01  WS-SALIR           PIC X VALUE "N".
           88 APAGAR          VALUE "S".
       01  WS-OPCION          PIC X VALUE SPACE.
       01  WS-HALLADA-SW      PIC X VALUE "N".
           88 HALLADA         VALUE "S".
       01  WS-AUTH-SW         PIC X VALUE "N".
           88 AUTENTICADO     VALUE "S".
       01  WS-ABORTA-SW       PIC X VALUE "N".
           88 ABORTA          VALUE "S".

      * Tabla de tarjetas en memoria (maximo 50)
       01  WS-TABLA.
           05 T-TJ OCCURS 60 TIMES.
              10 T-NUM        PIC X(10).
              10 T-NOM        PIC X(30).
              10 T-PIN        PIC 9(4).
              10 T-SALDO      PIC 9(11)V99.
              10 T-INTENTOS   PIC 9.
              10 T-ESTADO     PIC X.
              10 T-RET-DIA    PIC 9(9)V99.
              10 T-RET-FECHA  PIC 9(8).
       01  WS-N               PIC 9(3) VALUE 0.
       01  WS-I               PIC 9(3).
       01  WS-IDX             PIC 9(3).
       01  WS-BUSCA           PIC X(10).

      * Reglas del cajero
       01  WS-MAX-OPERACION   PIC 9(5)V99 VALUE 500.00.
       01  WS-LIMITE-DIARIO   PIC 9(7)V99 VALUE 1000.00.
       01  WS-MAX-INTENTOS    PIC 9 VALUE 3.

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
       01  WS-MONTO           PIC 9(11)V99.
       01  WS-PIN-NUEVO       PIC 9(4).
       01  WS-PIN-REP         PIC 9(4).
       01  WS-INTENTOS-REST   PIC 9.

      * Billetes
       01  WS-COC             PIC 9(9).
       01  WS-RESTO           PIC 9(11)V99.
       01  WS-R1              PIC 9(11)V99.
       01  WS-R2              PIC 9(11)V99.
       01  WS-R3              PIC 9(11)V99.
       01  WS-B100            PIC 9(5).
       01  WS-B50             PIC 9(5).
       01  WS-B20             PIC 9(5).
       01  WS-B10             PIC 9(5).

      * Comprobante
       01  WS-OP-TXT          PIC X(20).
       01  WS-REF-NUM         PIC 9(4) VALUE 0.
       01  WS-CTA-MASK        PIC X(10).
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

       01  ED-MONTO           PIC ZZ,ZZZ,ZZZ,ZZ9.99.
       01  ED-SALDO           PIC ZZ,ZZZ,ZZZ,ZZ9.99.
       01  ED-BILL            PIC ZZZZ9.

       PROCEDURE DIVISION.
       MAIN-LOGIC.
           PERFORM CARGAR-TARJETAS
           PERFORM UNTIL APAGAR
               PERFORM BIENVENIDA
           END-PERFORM
           DISPLAY "Cajero fuera de servicio."
           STOP RUN.

      * ------------------------------------------------------------
      * Pantalla de bienvenida y autenticacion
      * ------------------------------------------------------------
       BIENVENIDA.
           DISPLAY " "
           DISPLAY "=========================================="
           DISPLAY "   CAJERO AUTOMATICO - BANCO DEMO"
           DISPLAY "=========================================="
           DISPLAY "Numero de cuenta (0 = apagar cajero): "
               WITH NO ADVANCING
           ACCEPT WS-BUSCA
               ON EXCEPTION
                   MOVE "0" TO WS-BUSCA
           END-ACCEPT
           IF WS-BUSCA = "0"
               SET APAGAR TO TRUE
               EXIT PARAGRAPH
           END-IF
           PERFORM BUSCAR-TARJETA
           IF NOT HALLADA
               DISPLAY "Tarjeta no reconocida."
               EXIT PARAGRAPH
           END-IF
           IF T-ESTADO(WS-IDX) = "B"
               DISPLAY "Tarjeta bloqueada. Comuniquese con su banco."
               EXIT PARAGRAPH
           END-IF
           PERFORM AUTENTICAR
           IF AUTENTICADO
               PERFORM SESION
           END-IF.

       AUTENTICAR.
           MOVE "N" TO WS-AUTH-SW
           MOVE "N" TO WS-ABORTA-SW
           PERFORM UNTIL AUTENTICADO OR ABORTA
               MOVE "PIN (4 digitos):" TO WS-PROMPT
               MOVE "S" TO WS-CERO
               MOVE "S" TO WS-ENTERO
               MOVE 9999 TO WS-MAX
               PERFORM LEER-NUMERO
               MOVE "N" TO WS-CERO
               MOVE "N" TO WS-ENTERO
               IF WS-VAL = T-PIN(WS-IDX)
                   SET AUTENTICADO TO TRUE
                   MOVE 0 TO T-INTENTOS(WS-IDX)
                   PERFORM GUARDAR-TARJETAS
               ELSE
                   ADD 1 TO T-INTENTOS(WS-IDX)
                   IF T-INTENTOS(WS-IDX) >= WS-MAX-INTENTOS
                       MOVE "B" TO T-ESTADO(WS-IDX)
                       DISPLAY "PIN incorrecto. Tarjeta BLOQUEADA."
                       SET ABORTA TO TRUE
                   ELSE
                       COMPUTE WS-INTENTOS-REST =
                           WS-MAX-INTENTOS - T-INTENTOS(WS-IDX)
                       DISPLAY "PIN incorrecto. Intentos restantes: "
                               WS-INTENTOS-REST
                   END-IF
                   PERFORM GUARDAR-TARJETAS
               END-IF
           END-PERFORM.

      * ------------------------------------------------------------
      * Sesion del cliente
      * ------------------------------------------------------------
       SESION.
           MOVE FUNCTION CURRENT-DATE TO WS-FECHA-HORA
           IF T-RET-FECHA(WS-IDX) NOT = FH-FECHA
               MOVE 0 TO T-RET-DIA(WS-IDX)
               MOVE FH-FECHA TO T-RET-FECHA(WS-IDX)
           END-IF
           DISPLAY " "
           DISPLAY "Bienvenido(a), " FUNCTION TRIM(T-NOM(WS-IDX)
               TRAILING)
           MOVE SPACE TO WS-OPCION
           PERFORM UNTIL WS-OPCION = "0"
               DISPLAY " "
               DISPLAY "1. Consultar saldo"
               DISPLAY "2. Retirar efectivo"
               DISPLAY "3. Depositar"
               DISPLAY "4. Cambiar PIN"
               DISPLAY "0. Terminar (retirar tarjeta)"
               DISPLAY "Opcion: " WITH NO ADVANCING
               ACCEPT WS-OPCION
                   ON EXCEPTION
                       MOVE "0" TO WS-OPCION
               END-ACCEPT
               EVALUATE WS-OPCION
                   WHEN "1" PERFORM CONSULTAR-SALDO
                   WHEN "2" PERFORM RETIRAR
                   WHEN "3" PERFORM DEPOSITAR
                   WHEN "4" PERFORM CAMBIAR-PIN
                   WHEN "0" DISPLAY "Retire su tarjeta. Hasta pronto."
                   WHEN OTHER DISPLAY "Opcion invalida."
               END-EVALUATE
           END-PERFORM.

       CONSULTAR-SALDO.
           MOVE "CONSULTA DE SALDO" TO WS-OP-TXT
           MOVE 0 TO WS-MONTO
           PERFORM COMPROBANTE.

       RETIRAR.
           DISPLAY " "
           DISPLAY "--- RETIRO DE EFECTIVO ---"
           MOVE WS-MAX-OPERACION TO ED-MONTO
           DISPLAY "Maximo por operacion: " ED-MONTO
           COMPUTE WS-RESTO = WS-LIMITE-DIARIO - T-RET-DIA(WS-IDX)
           MOVE WS-RESTO TO ED-MONTO
           DISPLAY "Disponible hoy:       " ED-MONTO
           MOVE "Monto (multiplos de 10):" TO WS-PROMPT
           PERFORM PEDIR-MONTO
           DIVIDE WS-MONTO BY 10 GIVING WS-COC REMAINDER WS-RESTO
           EVALUATE TRUE
               WHEN WS-RESTO NOT = 0
                   DISPLAY "El monto debe ser multiplo de 10."
               WHEN WS-MONTO > WS-MAX-OPERACION
                   DISPLAY "Excede el maximo por operacion."
               WHEN WS-MONTO > T-SALDO(WS-IDX)
                   DISPLAY "Fondos insuficientes."
               WHEN T-RET-DIA(WS-IDX) + WS-MONTO > WS-LIMITE-DIARIO
                   DISPLAY "Excede el limite diario de retiro."
               WHEN OTHER
                   SUBTRACT WS-MONTO FROM T-SALDO(WS-IDX)
                   ADD WS-MONTO TO T-RET-DIA(WS-IDX)
                   PERFORM GUARDAR-TARJETAS
                   PERFORM CALCULAR-BILLETES
                   MOVE "RETIRO DE EFECTIVO" TO WS-OP-TXT
                   PERFORM COMPROBANTE
                   PERFORM MOSTRAR-BILLETES
           END-EVALUATE.

       CALCULAR-BILLETES.
           DIVIDE WS-MONTO BY 100 GIVING WS-B100 REMAINDER WS-R1
           DIVIDE WS-R1 BY 50 GIVING WS-B50 REMAINDER WS-R2
           DIVIDE WS-R2 BY 20 GIVING WS-B20 REMAINDER WS-R3
           DIVIDE WS-R3 BY 10 GIVING WS-B10 REMAINDER WS-RESTO.

       MOSTRAR-BILLETES.
           DISPLAY "Billetes entregados:"
           MOVE WS-B100 TO ED-BILL
           DISPLAY "   de 100: " ED-BILL
           MOVE WS-B50 TO ED-BILL
           DISPLAY "   de  50: " ED-BILL
           MOVE WS-B20 TO ED-BILL
           DISPLAY "   de  20: " ED-BILL
           MOVE WS-B10 TO ED-BILL
           DISPLAY "   de  10: " ED-BILL.

       DEPOSITAR.
           DISPLAY " "
           DISPLAY "--- DEPOSITO ---"
           MOVE "Monto a depositar:" TO WS-PROMPT
           PERFORM PEDIR-MONTO
           ADD WS-MONTO TO T-SALDO(WS-IDX)
               ON SIZE ERROR
                   DISPLAY "El deposito excede el saldo maximo."
                   EXIT PARAGRAPH
           END-ADD
           PERFORM GUARDAR-TARJETAS
           MOVE "DEPOSITO" TO WS-OP-TXT
           PERFORM COMPROBANTE.

       CAMBIAR-PIN.
           DISPLAY " "
           DISPLAY "--- CAMBIO DE PIN ---"
           MOVE "Nuevo PIN (4 digitos):" TO WS-PROMPT
           MOVE "S" TO WS-CERO
           MOVE "S" TO WS-ENTERO
           MOVE 9999 TO WS-MAX
           PERFORM LEER-NUMERO
           MOVE WS-VAL TO WS-PIN-NUEVO
           MOVE "Repita el nuevo PIN:" TO WS-PROMPT
           PERFORM LEER-NUMERO
           MOVE WS-VAL TO WS-PIN-REP
           MOVE "N" TO WS-CERO
           MOVE "N" TO WS-ENTERO
           EVALUATE TRUE
               WHEN WS-PIN-NUEVO NOT = WS-PIN-REP
                   DISPLAY "Los PIN no coinciden. No se hizo el cambio."
               WHEN WS-PIN-NUEVO = T-PIN(WS-IDX)
                   DISPLAY "El nuevo PIN debe ser distinto del actual."
               WHEN OTHER
                   MOVE WS-PIN-NUEVO TO T-PIN(WS-IDX)
                   PERFORM GUARDAR-TARJETAS
                   DISPLAY "PIN actualizado correctamente."
           END-EVALUATE.

      * ------------------------------------------------------------
      * Comprobante (cuenta enmascarada)
      * ------------------------------------------------------------
       COMPROBANTE.
           MOVE FUNCTION CURRENT-DATE TO WS-FECHA-HORA
           MOVE FH-FECHA TO WS-FECHA8
           MOVE FH-HORA TO WS-HORA6
           ADD 1 TO WS-REF-NUM
           MOVE "******" TO WS-CTA-MASK(1:6)
           MOVE T-NUM(WS-IDX)(7:4) TO WS-CTA-MASK(7:4)
           DISPLAY " "
           DISPLAY "------------- COMPROBANTE -------------"
           DISPLAY "Fecha:      " F8-DIA "/" F8-MES "/" F8-ANO " "
                   H6-HH ":" H6-MM
           DISPLAY "Cuenta:     " WS-CTA-MASK
           DISPLAY "Operacion:  " WS-OP-TXT
           IF WS-MONTO > 0
               MOVE WS-MONTO TO ED-MONTO
               DISPLAY "Monto:      " ED-MONTO
           END-IF
           MOVE T-SALDO(WS-IDX) TO ED-SALDO
           DISPLAY "Saldo:      " ED-SALDO
           DISPLAY "Referencia: " H6-HH H6-MM H6-SS "-" WS-REF-NUM
           DISPLAY "---------------------------------------".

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
           END-PERFORM.

       PEDIR-MONTO.
           MOVE 99999999999 TO WS-MAX
           PERFORM LEER-NUMERO
           COMPUTE WS-MONTO ROUNDED = WS-VAL.

      * ------------------------------------------------------------
      * Archivo de tarjetas
      * ------------------------------------------------------------
       BUSCAR-TARJETA.
           PERFORM VARYING WS-IDX FROM 1 BY 1
               UNTIL WS-IDX > WS-N OR T-NUM(WS-IDX) = WS-BUSCA
               CONTINUE
           END-PERFORM
           IF WS-IDX > WS-N
               MOVE "N" TO WS-HALLADA-SW
           ELSE
               MOVE "S" TO WS-HALLADA-SW
           END-IF.

       CARGAR-TARJETAS.
           MOVE 0 TO WS-N
           OPEN INPUT ARCH-TARJETAS
           IF WS-FS = "00"
               MOVE "N" TO WS-FIN
               PERFORM UNTIL FIN-ARCHIVO
                   READ ARCH-TARJETAS
                       AT END SET FIN-ARCHIVO TO TRUE
                       NOT AT END
                           IF WS-N < 50
                               ADD 1 TO WS-N
                               MOVE REG-TARJETA TO T-TJ(WS-N)
                           END-IF
                   END-READ
               END-PERFORM
               CLOSE ARCH-TARJETAS
           END-IF
           IF WS-N = 0
               PERFORM SEMBRAR-DATOS
           END-IF.

       SEMBRAR-DATOS.
           MOVE 3 TO WS-N
           PERFORM VARYING WS-I FROM 1 BY 1 UNTIL WS-I > WS-N
               INITIALIZE T-TJ(WS-I)
               MOVE "A" TO T-ESTADO(WS-I)
           END-PERFORM
           MOVE "0100000001" TO T-NUM(1)
           MOVE "Maria Perez" TO T-NOM(1)
           MOVE 1234 TO T-PIN(1)
           MOVE 5000.00 TO T-SALDO(1)
           MOVE "0100000002" TO T-NUM(2)
           MOVE "Jose Rodriguez" TO T-NOM(2)
           MOVE 4321 TO T-PIN(2)
           MOVE 1200.50 TO T-SALDO(2)
           MOVE "0100000003" TO T-NUM(3)
           MOVE "Ana Gomez" TO T-NOM(3)
           MOVE 1111 TO T-PIN(3)
           MOVE 20000.00 TO T-SALDO(3)
           PERFORM GUARDAR-TARJETAS.

       GUARDAR-TARJETAS.
           OPEN OUTPUT ARCH-TARJETAS
           PERFORM VARYING WS-I FROM 1 BY 1 UNTIL WS-I > WS-N
               MOVE T-TJ(WS-I) TO REG-TARJETA
               WRITE REG-TARJETA
           END-PERFORM
           CLOSE ARCH-TARJETAS.
