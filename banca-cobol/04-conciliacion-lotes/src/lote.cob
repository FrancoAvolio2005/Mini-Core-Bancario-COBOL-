       IDENTIFICATION DIVISION.
       PROGRAM-ID. CONCILIACION-LOTE.
      * Procesamiento por lotes de transacciones bancarias.
      * Lee lote.dat (detalles + registro de control), aplica los
      * movimientos al maestro, separa rechazos y concilia saldos.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT ARCH-MAESTRO ASSIGN TO "maestro.dat"
               ORGANIZATION IS LINE SEQUENTIAL
               FILE STATUS IS WS-FS.
           SELECT ARCH-LOTE ASSIGN TO "lote.dat"
               ORGANIZATION IS LINE SEQUENTIAL
               FILE STATUS IS WS-FS.
           SELECT ARCH-NUEVO ASSIGN TO "maestro-actualizado.dat"
               ORGANIZATION IS LINE SEQUENTIAL
               FILE STATUS IS WS-FS.
           SELECT ARCH-REP ASSIGN TO "reporte-lote.txt"
               ORGANIZATION IS LINE SEQUENTIAL
               FILE STATUS IS WS-FS.
           SELECT ARCH-RECH ASSIGN TO "rechazos.txt"
               ORGANIZATION IS LINE SEQUENTIAL
               FILE STATUS IS WS-FS.

       DATA DIVISION.
       FILE SECTION.
       FD  ARCH-MAESTRO.
       01  REG-MAESTRO.
           05 RM-CTA          PIC X(10).
           05 RM-NOM          PIC X(30).
           05 RM-EST          PIC X.
           05 RM-SALDO        PIC 9(11)V99.

       FD  ARCH-NUEVO.
       01  REG-NUEVO          PIC X(54).

       FD  ARCH-LOTE.
       01  REG-LOTE-DET.
           05 RL-REG          PIC X.
           05 RL-ID           PIC X(8).
           05 RL-CTA          PIC X(10).
           05 RL-TIPO         PIC X.
           05 RL-MONTO        PIC 9(9)V99.
           05 RL-DESCR        PIC X(20).
       01  REG-LOTE-TRL.
           05 RT-REG          PIC X.
           05 RT-CANT         PIC 9(6).
           05 RT-CRED         PIC 9(11)V99.
           05 RT-DEB          PIC 9(11)V99.

       FD  ARCH-REP.
       01  REG-REP            PIC X(100).

       FD  ARCH-RECH.
       01  REG-RECH           PIC X(100).

       WORKING-STORAGE SECTION.
       01  WS-FS              PIC XX.
       01  WS-FIN             PIC X VALUE "N".
           88 FIN-ARCHIVO     VALUE "S".
       01  WS-OPCION          PIC X VALUE SPACE.
       01  WS-HALLADA-SW      PIC X VALUE "N".
           88 HALLADA         VALUE "S".
       01  WS-DUP-SW          PIC X VALUE "N".
           88 ES-DUPLICADO    VALUE "S".
       01  WS-TRL-SW          PIC X VALUE "N".
           88 TRL-PRESENTE    VALUE "S".

      * Maestro de cuentas en memoria (maximo 200)
       01  WS-TABLA.
           05 M-ROW OCCURS 250 TIMES.
              10 M-DATOS.
                 15 M-CTA     PIC X(10).
                 15 M-NOM     PIC X(30).
                 15 M-EST     PIC X.
                 15 M-SALDO   PIC 9(11)V99.
              10 M-INI        PIC 9(11)V99.
              10 M-CRED       PIC 9(11)V99.
              10 M-DEB        PIC 9(11)V99.
       01  WS-NM              PIC 9(3) VALUE 0.
       01  WS-I               PIC 9(3).
       01  WS-IDX             PIC 9(3).
       01  WS-BUSCA           PIC X(10).

      * IDs ya vistos en el lote (deteccion de duplicados)
       01  WS-IDS.
           05 ID-VISTO        PIC X(8) OCCURS 600 TIMES.
       01  WS-NIDS            PIC 9(3) VALUE 0.
       01  WS-K               PIC 9(3).

      * Contadores y totales del proceso
       01  WS-LEIDOS          PIC 9(6).
       01  WS-DETALLES        PIC 9(6).
       01  WS-APLICADOS       PIC 9(6).
       01  WS-RECHAZADOS      PIC 9(6).
       01  WS-SUM-C           PIC 9(11)V99.
       01  WS-SUM-D           PIC 9(11)V99.
       01  WS-APL-C           PIC 9(11)V99.
       01  WS-APL-D           PIC 9(11)V99.
       01  WS-TRL-CANT        PIC 9(6).
       01  WS-TRL-CRED        PIC 9(11)V99.
       01  WS-TRL-DEB         PIC 9(11)V99.
       01  WS-CONTROL-OK-SW   PIC X VALUE "S".
           88 CONTROL-OK      VALUE "S".
       01  WS-TOT-INI         PIC 9(13)V99.
       01  WS-TOT-FIN         PIC 9(13)V99.
       01  WS-ESPERADO        PIC 9(13)V99.
       01  WS-CONC-SW         PIC X VALUE "S".
           88 CONCILIA-OK     VALUE "S".
       01  WS-COD             PIC 99.
       01  WS-MOTIVO          PIC X(30).
       01  WS-RC-TABLA.
           05 WS-RC           PIC 9(5) OCCURS 8 TIMES.

      * Generacion de datos de ejemplo
       01  WS-DESCUADRE-SW    PIC X VALUE "N".
           88 CON-DESCUADRE   VALUE "S".
       01  WS-G-ID            PIC X(8).
       01  WS-G-CTA           PIC X(10).
       01  WS-G-TIPO          PIC X.
       01  WS-G-MONTO         PIC 9(9)V99.
       01  WS-G-DESC          PIC X(20).
       01  WS-G-CANT          PIC 9(6).
       01  WS-G-CRED          PIC 9(11)V99.
       01  WS-G-DEB           PIC 9(11)V99.
       01  WS-G-NOM           PIC X(30).
       01  WS-G-EST           PIC X.
       01  WS-G-SALDO         PIC 9(11)V99.

      * Lineas de salida
       01  WS-LINEA           PIC X(100).
       01  WS-LIN-RECH.
           05 LR-ID           PIC X(8).
           05 FILLER          PIC X VALUE SPACE.
           05 LR-CTA          PIC X(10).
           05 FILLER          PIC X VALUE SPACE.
           05 LR-TIPO         PIC X.
           05 FILLER          PIC X VALUE SPACE.
           05 LR-MONTO        PIC ZZ,ZZZ,ZZZ,ZZ9.99.
           05 FILLER          PIC XX VALUE SPACES.
           05 LR-COD          PIC 99.
           05 FILLER          PIC X VALUE SPACE.
           05 LR-MOT          PIC X(30).
       01  WS-LIN-CTA.
           05 LC-CTA          PIC X(10).
           05 FILLER          PIC X VALUE SPACE.
           05 LC-NOM          PIC X(18).
           05 FILLER          PIC X VALUE SPACE.
           05 LC-INI          PIC ZZZ,ZZZ,ZZ9.99.
           05 FILLER          PIC X VALUE SPACE.
           05 LC-CRED         PIC ZZZ,ZZZ,ZZ9.99.
           05 FILLER          PIC X VALUE SPACE.
           05 LC-DEB          PIC ZZZ,ZZZ,ZZ9.99.
           05 FILLER          PIC X VALUE SPACE.
           05 LC-FIN          PIC ZZZ,ZZZ,ZZ9.99.
       01  ED-N               PIC ZZZ,ZZ9.
       01  ED-N2              PIC ZZZ,ZZ9.
       01  ED-M               PIC ZZ,ZZZ,ZZZ,ZZ9.99.
       01  ED-M2              PIC ZZ,ZZZ,ZZZ,ZZ9.99.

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

       PROCEDURE DIVISION.
       MAIN-LOGIC.
           PERFORM UNTIL WS-OPCION = "0"
               PERFORM MOSTRAR-MENU
               ACCEPT WS-OPCION
                   ON EXCEPTION
                       DISPLAY "Fin de la entrada."
                       MOVE "0" TO WS-OPCION
               END-ACCEPT
               EVALUATE WS-OPCION
                   WHEN "1"
                       MOVE "N" TO WS-DESCUADRE-SW
                       PERFORM GENERAR-EJEMPLOS
                   WHEN "2"
                       MOVE "S" TO WS-DESCUADRE-SW
                       PERFORM GENERAR-EJEMPLOS
                   WHEN "3" PERFORM PROCESAR-LOTE
                   WHEN "4" PERFORM VER-RESULTADOS
                   WHEN "0" DISPLAY "Sesion finalizada."
                   WHEN OTHER DISPLAY "Opcion invalida."
               END-EVALUATE
           END-PERFORM
           STOP RUN.

       MOSTRAR-MENU.
           DISPLAY " "
           DISPLAY "=========================================="
           DISPLAY "   BANCO DEMO - PROCESO DE LOTES"
           DISPLAY "=========================================="
           DISPLAY "1. Generar maestro y lote de ejemplo"
           DISPLAY "2. Generar lote de ejemplo CON descuadre"
           DISPLAY "3. Procesar lote"
           DISPLAY "4. Ver reporte y rechazos"
           DISPLAY "0. Salir"
           DISPLAY "Opcion: " WITH NO ADVANCING.

      * ------------------------------------------------------------
      * Generacion de datos de ejemplo
      * ------------------------------------------------------------
       GENERAR-EJEMPLOS.
           DISPLAY " "
           OPEN OUTPUT ARCH-MAESTRO
           MOVE "0100000001" TO RM-CTA
           MOVE "Maria Perez" TO WS-G-NOM
           MOVE "A" TO WS-G-EST
           MOVE 5000.00 TO WS-G-SALDO
           PERFORM ESCRIBIR-MAESTRO
           MOVE "0100000002" TO RM-CTA
           MOVE "Jose Rodriguez" TO WS-G-NOM
           MOVE 1200.50 TO WS-G-SALDO
           PERFORM ESCRIBIR-MAESTRO
           MOVE "0100000003" TO RM-CTA
           MOVE "Ana Gomez" TO WS-G-NOM
           MOVE 20000.00 TO WS-G-SALDO
           PERFORM ESCRIBIR-MAESTRO
           MOVE "0100000004" TO RM-CTA
           MOVE "Luis Marquez" TO WS-G-NOM
           MOVE "B" TO WS-G-EST
           MOVE 800.00 TO WS-G-SALDO
           PERFORM ESCRIBIR-MAESTRO
           MOVE "0100000005" TO RM-CTA
           MOVE "Taller Los Altos" TO WS-G-NOM
           MOVE "A" TO WS-G-EST
           MOVE 150.00 TO WS-G-SALDO
           PERFORM ESCRIBIR-MAESTRO
           CLOSE ARCH-MAESTRO

           MOVE 0 TO WS-G-CANT WS-G-CRED WS-G-DEB
           OPEN OUTPUT ARCH-LOTE
           MOVE "TX000001" TO WS-G-ID
           MOVE "0100000001" TO WS-G-CTA
           MOVE "C" TO WS-G-TIPO
           MOVE 1500.00 TO WS-G-MONTO
           MOVE "Nomina" TO WS-G-DESC
           PERFORM ESCRIBIR-DETALLE
           MOVE "TX000002" TO WS-G-ID
           MOVE "D" TO WS-G-TIPO
           MOVE 200.00 TO WS-G-MONTO
           MOVE "Pago de servicios" TO WS-G-DESC
           PERFORM ESCRIBIR-DETALLE
           MOVE "TX000003" TO WS-G-ID
           MOVE "0100000002" TO WS-G-CTA
           MOVE 1500.00 TO WS-G-MONTO
           MOVE "Retiro" TO WS-G-DESC
           PERFORM ESCRIBIR-DETALLE
           MOVE "TX000004" TO WS-G-ID
           MOVE "0100000009" TO WS-G-CTA
           MOVE "C" TO WS-G-TIPO
           MOVE 100.00 TO WS-G-MONTO
           MOVE "Deposito" TO WS-G-DESC
           PERFORM ESCRIBIR-DETALLE
           MOVE "TX000005" TO WS-G-ID
           MOVE "0100000003" TO WS-G-CTA
           MOVE "D" TO WS-G-TIPO
           MOVE 5000.00 TO WS-G-MONTO
           MOVE "Pago proveedor" TO WS-G-DESC
           PERFORM ESCRIBIR-DETALLE
           MOVE "TX000006" TO WS-G-ID
           MOVE "0100000004" TO WS-G-CTA
           MOVE "C" TO WS-G-TIPO
           MOVE 300.00 TO WS-G-MONTO
           MOVE "Deposito" TO WS-G-DESC
           PERFORM ESCRIBIR-DETALLE
           MOVE "TX000007" TO WS-G-ID
           MOVE "0100000005" TO WS-G-CTA
           MOVE 75.25 TO WS-G-MONTO
           MOVE "Venta del dia" TO WS-G-DESC
           PERFORM ESCRIBIR-DETALLE
           MOVE "TX000008" TO WS-G-ID
           MOVE "X" TO WS-G-TIPO
           MOVE 10.00 TO WS-G-MONTO
           MOVE "Tipo erroneo" TO WS-G-DESC
           PERFORM ESCRIBIR-DETALLE
           MOVE "TX000009" TO WS-G-ID
           MOVE "0100000002" TO WS-G-CTA
           MOVE "C" TO WS-G-TIPO
           MOVE 0 TO WS-G-MONTO
           MOVE "Monto en cero" TO WS-G-DESC
           PERFORM ESCRIBIR-DETALLE
           MOVE "TX000003" TO WS-G-ID
           MOVE "0100000003" TO WS-G-CTA
           MOVE 50.00 TO WS-G-MONTO
           MOVE "ID repetido" TO WS-G-DESC
           PERFORM ESCRIBIR-DETALLE
           MOVE "TX000011" TO WS-G-ID
           MOVE "0100000002" TO WS-G-CTA
           MOVE 800.00 TO WS-G-MONTO
           MOVE "Transf. recibida" TO WS-G-DESC
           PERFORM ESCRIBIR-DETALLE

           MOVE "T" TO RT-REG
           MOVE WS-G-CANT TO RT-CANT
           MOVE WS-G-CRED TO RT-CRED
           MOVE WS-G-DEB TO RT-DEB
           IF CON-DESCUADRE
               ADD 100.00 TO RT-CRED
           END-IF
           WRITE REG-LOTE-TRL
           CLOSE ARCH-LOTE
           DISPLAY "Se generaron maestro.dat y lote.dat (11 transaccion"
               "es)."
           IF CON-DESCUADRE
               DISPLAY "El registro de control tiene un total de credit"
                   "os"
               DISPLAY "alterado a proposito (+100.00) para probar el c"
                   "ontrol."
           END-IF.

       ESCRIBIR-MAESTRO.
           MOVE WS-G-NOM TO RM-NOM
           MOVE WS-G-EST TO RM-EST
           MOVE WS-G-SALDO TO RM-SALDO
           WRITE REG-MAESTRO.

       ESCRIBIR-DETALLE.
           MOVE "D" TO RL-REG
           MOVE WS-G-ID TO RL-ID
           MOVE WS-G-CTA TO RL-CTA
           MOVE WS-G-TIPO TO RL-TIPO
           MOVE WS-G-MONTO TO RL-MONTO
           MOVE WS-G-DESC TO RL-DESCR
           WRITE REG-LOTE-DET
           ADD 1 TO WS-G-CANT
           IF WS-G-TIPO = "C"
               ADD WS-G-MONTO TO WS-G-CRED
           END-IF
           IF WS-G-TIPO = "D"
               ADD WS-G-MONTO TO WS-G-DEB
           END-IF.

      * ------------------------------------------------------------
      * Proceso del lote
      * ------------------------------------------------------------
       CARGAR-MAESTRO.
           MOVE 0 TO WS-NM
           OPEN INPUT ARCH-MAESTRO
           IF WS-FS = "00"
               MOVE "N" TO WS-FIN
               PERFORM UNTIL FIN-ARCHIVO
                   READ ARCH-MAESTRO
                       AT END SET FIN-ARCHIVO TO TRUE
                       NOT AT END
                           IF WS-NM < 200
                               ADD 1 TO WS-NM
                               MOVE REG-MAESTRO TO M-DATOS(WS-NM)
                               MOVE RM-SALDO TO M-INI(WS-NM)
                               MOVE 0 TO M-CRED(WS-NM) M-DEB(WS-NM)
                           END-IF
                   END-READ
               END-PERFORM
               CLOSE ARCH-MAESTRO
           END-IF.

       BUSCAR-CUENTA.
           PERFORM VARYING WS-IDX FROM 1 BY 1
               UNTIL WS-IDX > WS-NM OR M-CTA(WS-IDX) = WS-BUSCA
               CONTINUE
           END-PERFORM
           IF WS-IDX > WS-NM
               MOVE "N" TO WS-HALLADA-SW
           ELSE
               MOVE "S" TO WS-HALLADA-SW
           END-IF.

       BUSCAR-ID.
           MOVE "N" TO WS-DUP-SW
           PERFORM VARYING WS-K FROM 1 BY 1
               UNTIL WS-K > WS-NIDS OR ID-VISTO(WS-K) = RL-ID
               CONTINUE
           END-PERFORM
           IF WS-K <= WS-NIDS
               SET ES-DUPLICADO TO TRUE
           ELSE
               IF WS-NIDS < 600
                   ADD 1 TO WS-NIDS
                   MOVE RL-ID TO ID-VISTO(WS-NIDS)
               END-IF
           END-IF.

       PROCESAR-LOTE.
           DISPLAY " "
           PERFORM CARGAR-MAESTRO
           IF WS-NM = 0
               DISPLAY "No hay maestro.dat. Use la opcion 1 primero."
               EXIT PARAGRAPH
           END-IF
           OPEN INPUT ARCH-LOTE
           IF WS-FS NOT = "00"
               DISPLAY "No hay lote.dat. Use la opcion 1 primero."
               EXIT PARAGRAPH
           END-IF
           MOVE 0 TO WS-LEIDOS WS-DETALLES WS-APLICADOS WS-RECHAZADOS
           MOVE 0 TO WS-SUM-C WS-SUM-D WS-APL-C WS-APL-D WS-NIDS
           MOVE 0 TO WS-TRL-CANT WS-TRL-CRED WS-TRL-DEB
           MOVE "N" TO WS-TRL-SW
           PERFORM VARYING WS-K FROM 1 BY 1 UNTIL WS-K > 8
               MOVE 0 TO WS-RC(WS-K)
           END-PERFORM

           OPEN OUTPUT ARCH-RECH
           MOVE "RECHAZOS DEL LOTE" TO WS-LINEA
           MOVE WS-LINEA TO REG-RECH
           WRITE REG-RECH
           MOVE "TX-ID    CUENTA     T            MONTO  COD MOTIVO"
               TO REG-RECH
           WRITE REG-RECH
           DISPLAY "Transacciones rechazadas:"
           DISPLAY "TX-ID    CUENTA     T            MONTO  COD MOTIVO"

           MOVE "N" TO WS-FIN
           PERFORM UNTIL FIN-ARCHIVO
               READ ARCH-LOTE
                   AT END SET FIN-ARCHIVO TO TRUE
                   NOT AT END PERFORM TRATAR-REGISTRO
               END-READ
           END-PERFORM
           CLOSE ARCH-LOTE
           CLOSE ARCH-RECH
           IF WS-RECHAZADOS = 0
               DISPLAY "(ninguna)"
           END-IF

           PERFORM GENERAR-ACTUALIZADO
           PERFORM GENERAR-REPORTE
           DISPLAY " "
           DISPLAY "Archivos generados: maestro-actualizado.dat,"
           DISPLAY "reporte-lote.txt y rechazos.txt".

       TRATAR-REGISTRO.
           EVALUATE RL-REG
               WHEN "D"
                   ADD 1 TO WS-LEIDOS
                   PERFORM TRATAR-DETALLE
               WHEN "T"
                   SET TRL-PRESENTE TO TRUE
                   MOVE RT-CANT TO WS-TRL-CANT
                   MOVE RT-CRED TO WS-TRL-CRED
                   MOVE RT-DEB TO WS-TRL-DEB
               WHEN OTHER
                   ADD 1 TO WS-LEIDOS
                   MOVE 7 TO WS-COD
                   PERFORM RECHAZAR
           END-EVALUATE.

       TRATAR-DETALLE.
           ADD 1 TO WS-DETALLES
           IF (RL-TIPO = "C" OR RL-TIPO = "D") AND RL-MONTO IS NUMERIC
               IF RL-TIPO = "C"
                   ADD RL-MONTO TO WS-SUM-C
               ELSE
                   ADD RL-MONTO TO WS-SUM-D
               END-IF
           END-IF
           PERFORM BUSCAR-ID
           MOVE RL-CTA TO WS-BUSCA
           PERFORM BUSCAR-CUENTA
           EVALUATE TRUE
               WHEN RL-TIPO NOT = "C" AND RL-TIPO NOT = "D"
                   MOVE 3 TO WS-COD
                   PERFORM RECHAZAR
               WHEN RL-MONTO IS NOT NUMERIC
                   MOVE 4 TO WS-COD
                   PERFORM RECHAZAR
               WHEN RL-MONTO = 0
                   MOVE 4 TO WS-COD
                   PERFORM RECHAZAR
               WHEN ES-DUPLICADO
                   MOVE 5 TO WS-COD
                   PERFORM RECHAZAR
               WHEN NOT HALLADA
                   MOVE 1 TO WS-COD
                   PERFORM RECHAZAR
               WHEN M-EST(WS-IDX) = "B"
                   MOVE 6 TO WS-COD
                   PERFORM RECHAZAR
               WHEN RL-TIPO = "D" AND RL-MONTO > M-SALDO(WS-IDX)
                   MOVE 2 TO WS-COD
                   PERFORM RECHAZAR
               WHEN OTHER
                   PERFORM APLICAR
           END-EVALUATE.

       APLICAR.
           IF RL-TIPO = "C"
               ADD RL-MONTO TO M-SALDO(WS-IDX)
                   ON SIZE ERROR
                       MOVE 8 TO WS-COD
                       PERFORM RECHAZAR
                       EXIT PARAGRAPH
               END-ADD
               ADD RL-MONTO TO M-CRED(WS-IDX)
               ADD RL-MONTO TO WS-APL-C
           ELSE
               SUBTRACT RL-MONTO FROM M-SALDO(WS-IDX)
               ADD RL-MONTO TO M-DEB(WS-IDX)
               ADD RL-MONTO TO WS-APL-D
           END-IF
           ADD 1 TO WS-APLICADOS.

       MOTIVO-TEXTO.
           EVALUATE WS-COD
               WHEN 1 MOVE "CUENTA NO EXISTE" TO WS-MOTIVO
               WHEN 2 MOVE "FONDOS INSUFICIENTES" TO WS-MOTIVO
               WHEN 3 MOVE "TIPO DE MOVIMIENTO INVALIDO" TO WS-MOTIVO
               WHEN 4 MOVE "MONTO CERO O INVALIDO" TO WS-MOTIVO
               WHEN 5 MOVE "ID DE TRANSACCION DUPLICADO" TO WS-MOTIVO
               WHEN 6 MOVE "CUENTA BLOQUEADA" TO WS-MOTIVO
               WHEN 7 MOVE "REGISTRO INVALIDO" TO WS-MOTIVO
               WHEN 8 MOVE "EXCEDE SALDO MAXIMO" TO WS-MOTIVO
               WHEN OTHER MOVE "MOTIVO DESCONOCIDO" TO WS-MOTIVO
           END-EVALUATE.

       RECHAZAR.
           ADD 1 TO WS-RECHAZADOS
           ADD 1 TO WS-RC(WS-COD)
           PERFORM MOTIVO-TEXTO
           MOVE RL-ID TO LR-ID
           MOVE RL-CTA TO LR-CTA
           MOVE RL-TIPO TO LR-TIPO
           IF RL-MONTO IS NUMERIC
               MOVE RL-MONTO TO LR-MONTO
           ELSE
               MOVE 0 TO LR-MONTO
           END-IF
           MOVE WS-COD TO LR-COD
           MOVE WS-MOTIVO TO LR-MOT
           WRITE REG-RECH FROM WS-LIN-RECH
           DISPLAY WS-LIN-RECH.

       GENERAR-ACTUALIZADO.
           OPEN OUTPUT ARCH-NUEVO
           PERFORM VARYING WS-I FROM 1 BY 1 UNTIL WS-I > WS-NM
               MOVE M-DATOS(WS-I) TO REG-NUEVO
               WRITE REG-NUEVO
           END-PERFORM
           CLOSE ARCH-NUEVO.

      * ------------------------------------------------------------
      * Reporte con control y conciliacion
      * ------------------------------------------------------------
       EMITIR-LINEA.
           DISPLAY FUNCTION TRIM(WS-LINEA TRAILING)
           MOVE WS-LINEA TO REG-REP
           WRITE REG-REP.

       GENERAR-REPORTE.
           OPEN OUTPUT ARCH-REP
           MOVE FUNCTION CURRENT-DATE TO WS-FECHA-HORA
           MOVE FH-FECHA TO WS-FECHA8
           MOVE FH-HORA TO WS-HORA6
           DISPLAY " "
           MOVE SPACES TO WS-LINEA
           STRING "REPORTE DE PROCESAMIENTO DE LOTE - "
                  F8-DIA "/" F8-MES "/" F8-ANO " " H6-HH ":" H6-MM
               DELIMITED BY SIZE INTO WS-LINEA
           END-STRING
           PERFORM EMITIR-LINEA
           MOVE SPACES TO WS-LINEA
           PERFORM EMITIR-LINEA

           MOVE "RESUMEN" TO WS-LINEA
           PERFORM EMITIR-LINEA
           MOVE WS-LEIDOS TO ED-N
           MOVE SPACES TO WS-LINEA
           STRING "  Registros leidos:     " ED-N
               DELIMITED BY SIZE INTO WS-LINEA
           END-STRING
           PERFORM EMITIR-LINEA
           MOVE WS-APLICADOS TO ED-N
           MOVE SPACES TO WS-LINEA
           STRING "  Aplicados:            " ED-N
               DELIMITED BY SIZE INTO WS-LINEA
           END-STRING
           PERFORM EMITIR-LINEA
           MOVE WS-RECHAZADOS TO ED-N
           MOVE SPACES TO WS-LINEA
           STRING "  Rechazados:           " ED-N
               DELIMITED BY SIZE INTO WS-LINEA
           END-STRING
           PERFORM EMITIR-LINEA
           MOVE WS-APL-C TO ED-M
           MOVE SPACES TO WS-LINEA
           STRING "  Creditos aplicados:   " ED-M
               DELIMITED BY SIZE INTO WS-LINEA
           END-STRING
           PERFORM EMITIR-LINEA
           MOVE WS-APL-D TO ED-M
           MOVE SPACES TO WS-LINEA
           STRING "  Debitos aplicados:    " ED-M
               DELIMITED BY SIZE INTO WS-LINEA
           END-STRING
           PERFORM EMITIR-LINEA

           IF WS-RECHAZADOS > 0
               MOVE SPACES TO WS-LINEA
               PERFORM EMITIR-LINEA
               MOVE "RECHAZOS POR MOTIVO" TO WS-LINEA
               PERFORM EMITIR-LINEA
               PERFORM VARYING WS-K FROM 1 BY 1 UNTIL WS-K > 8
                   IF WS-RC(WS-K) > 0
                       MOVE WS-K TO WS-COD
                       PERFORM MOTIVO-TEXTO
                       MOVE WS-RC(WS-K) TO ED-N
                       MOVE SPACES TO WS-LINEA
                       STRING "  " WS-COD " " WS-MOTIVO " " ED-N
                           DELIMITED BY SIZE INTO WS-LINEA
                       END-STRING
                       PERFORM EMITIR-LINEA
                   END-IF
               END-PERFORM
           END-IF

           MOVE SPACES TO WS-LINEA
           PERFORM EMITIR-LINEA
           MOVE "CONTROL DEL LOTE (registro de control vs. lo leido)"
               TO WS-LINEA
           PERFORM EMITIR-LINEA
           MOVE "S" TO WS-CONTROL-OK-SW
           IF NOT TRL-PRESENTE
               MOVE "N" TO WS-CONTROL-OK-SW
               MOVE "  El lote no trae registro de control." TO WS-LINEA
               PERFORM EMITIR-LINEA
           ELSE
               MOVE WS-TRL-CANT TO ED-N
               MOVE WS-DETALLES TO ED-N2
               MOVE SPACES TO WS-LINEA
               IF WS-TRL-CANT = WS-DETALLES
                   STRING "  Cantidad : control " ED-N "  leidos " ED-N2
                       "  OK"
                       DELIMITED BY SIZE INTO WS-LINEA
                   END-STRING
               ELSE
                   MOVE "N" TO WS-CONTROL-OK-SW
                   STRING "  Cantidad : control " ED-N "  leidos " ED-N2
                       "  DIFERENCIA"
                       DELIMITED BY SIZE INTO WS-LINEA
                   END-STRING
               END-IF
               PERFORM EMITIR-LINEA
               MOVE WS-TRL-CRED TO ED-M
               MOVE WS-SUM-C TO ED-M2
               MOVE SPACES TO WS-LINEA
               IF WS-TRL-CRED = WS-SUM-C
                   STRING "  Creditos : control " ED-M "  leidos " ED-M2
                       "  OK"
                       DELIMITED BY SIZE INTO WS-LINEA
                   END-STRING
               ELSE
                   MOVE "N" TO WS-CONTROL-OK-SW
                   STRING "  Creditos : control " ED-M "  leidos " ED-M2
                       "  DIFERENCIA"
                       DELIMITED BY SIZE INTO WS-LINEA
                   END-STRING
               END-IF
               PERFORM EMITIR-LINEA
               MOVE WS-TRL-DEB TO ED-M
               MOVE WS-SUM-D TO ED-M2
               MOVE SPACES TO WS-LINEA
               IF WS-TRL-DEB = WS-SUM-D
                   STRING "  Debitos  : control " ED-M "  leidos " ED-M2
                       "  OK"
                       DELIMITED BY SIZE INTO WS-LINEA
                   END-STRING
               ELSE
                   MOVE "N" TO WS-CONTROL-OK-SW
                   STRING "  Debitos  : control " ED-M "  leidos " ED-M2
                       "  DIFERENCIA"
                       DELIMITED BY SIZE INTO WS-LINEA
                   END-STRING
               END-IF
               PERFORM EMITIR-LINEA
           END-IF

           MOVE SPACES TO WS-LINEA
           PERFORM EMITIR-LINEA
           MOVE "MOVIMIENTO POR CUENTA" TO WS-LINEA
           PERFORM EMITIR-LINEA
           MOVE SPACES TO WS-LINEA
           STRING "Cuenta     Titular             Saldo inicial"
                  "      Creditos       Debitos   Saldo final"
               DELIMITED BY SIZE INTO WS-LINEA
           END-STRING
           PERFORM EMITIR-LINEA
           MOVE ALL "-" TO WS-LINEA(1:89)
           PERFORM EMITIR-LINEA
           MOVE 0 TO WS-TOT-INI WS-TOT-FIN
           PERFORM VARYING WS-I FROM 1 BY 1 UNTIL WS-I > WS-NM
               MOVE M-CTA(WS-I) TO LC-CTA
               MOVE M-NOM(WS-I)(1:18) TO LC-NOM
               MOVE M-INI(WS-I) TO LC-INI
               MOVE M-CRED(WS-I) TO LC-CRED
               MOVE M-DEB(WS-I) TO LC-DEB
               MOVE M-SALDO(WS-I) TO LC-FIN
               MOVE WS-LIN-CTA TO WS-LINEA
               PERFORM EMITIR-LINEA
               ADD M-INI(WS-I) TO WS-TOT-INI
               ADD M-SALDO(WS-I) TO WS-TOT-FIN
           END-PERFORM

           MOVE SPACES TO WS-LINEA
           PERFORM EMITIR-LINEA
           COMPUTE WS-ESPERADO = WS-TOT-INI + WS-APL-C - WS-APL-D
           MOVE "S" TO WS-CONC-SW
           IF WS-ESPERADO NOT = WS-TOT-FIN
               MOVE "N" TO WS-CONC-SW
           END-IF
           MOVE WS-TOT-INI TO ED-M
           MOVE SPACES TO WS-LINEA
           STRING "CONCILIACION  Saldo inicial total:  " ED-M
               DELIMITED BY SIZE INTO WS-LINEA
           END-STRING
           PERFORM EMITIR-LINEA
           MOVE WS-TOT-FIN TO ED-M
           MOVE SPACES TO WS-LINEA
           STRING "              Saldo final total:    " ED-M
               DELIMITED BY SIZE INTO WS-LINEA
           END-STRING
           PERFORM EMITIR-LINEA
           MOVE SPACES TO WS-LINEA
           IF CONCILIA-OK
               MOVE "    inicial + creditos - debitos = final: OK"
                   TO WS-LINEA
           ELSE
               MOVE "    inicial + creditos - debitos: DIFERENCIA"
                   TO WS-LINEA
           END-IF
           PERFORM EMITIR-LINEA

           MOVE SPACES TO WS-LINEA
           PERFORM EMITIR-LINEA
           IF CONTROL-OK AND CONCILIA-OK
               MOVE "RESULTADO: LOTE CUADRADO" TO WS-LINEA
           ELSE
               MOVE "RESULTADO: LOTE CON DESCUADRE - REVISAR" TO
                   WS-LINEA
           END-IF
           PERFORM EMITIR-LINEA
           CLOSE ARCH-REP.

      * ------------------------------------------------------------
      * Ver resultados guardados
      * ------------------------------------------------------------
       VER-RESULTADOS.
           DISPLAY " "
           OPEN INPUT ARCH-REP
           IF WS-FS NOT = "00"
               DISPLAY "Aun no hay reporte. Procese un lote (opcion 3)."
               EXIT PARAGRAPH
           END-IF
           MOVE "N" TO WS-FIN
           PERFORM UNTIL FIN-ARCHIVO
               READ ARCH-REP
                   AT END SET FIN-ARCHIVO TO TRUE
                   NOT AT END DISPLAY FUNCTION TRIM(REG-REP TRAILING)
               END-READ
           END-PERFORM
           CLOSE ARCH-REP
           DISPLAY " "
           OPEN INPUT ARCH-RECH
           IF WS-FS = "00"
               MOVE "N" TO WS-FIN
               PERFORM UNTIL FIN-ARCHIVO
                   READ ARCH-RECH
                       AT END SET FIN-ARCHIVO TO TRUE
                       NOT AT END DISPLAY FUNCTION TRIM(REG-RECH
                           TRAILING)
                   END-READ
               END-PERFORM
               CLOSE ARCH-RECH
           END-IF.
