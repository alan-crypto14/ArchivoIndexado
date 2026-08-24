      ******************************************************************
      * Author:414n
      * Date:
      * Purpose:
      * Tectonics: cobc
      ******************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. ARCHIVO-INDEXADO.
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT ARCH-PRODUCTOS
           ASSIGN TO DISK "PRODUCTOS.DAT"
           ORGANIZATION IS INDEXED
           ACCESS MODE IS DYNAMIC
           RECORD KEY IS CODPRODU
           FILE STATUS IS WS-FILE-STATUS.
       DATA DIVISION.
       FILE SECTION.
       FD ARCH-PRODUCTOS.
       01 PRODUCTO.
           04 CODPRODU          PIC X(30).
           04 FECINI            PIC X(10).
           04 HORINI            PIC X(8).
           04 HORFIN            PIC X(8).
           04 FECPAGO           PIC X(10).
           04 IMPMINSU          PIC X(50).
           04 IMPMAXSU          PIC X(50).
           04 TIPCUPON          PIC XX.
           04 BASECALC          PIC X(20).
           04 FRECPAG           PIC X(20).
           04 CURVAFLO          PIC X(25).
           04 DESTEMI           PIC X(150).
           04 TXTCUPON          PIC X(50).
           04 ORDIRREV          PIC XX.
           04 MULTFASE          PIC XX.
           04 NUMFASE           PIC XX.
           04 TIPOPCIO          PIC X(8).
           04 FECHOPCI          PIC X(20).
           04 PERPETUA          PIC XX.
           04 MAKWHOLE          PIC XX.
           04 FECMAWHO          PIC X(20).
           04 PORCENCU          PIC S9(4)V9(3) DISPLAY.
           04 PORCENTI          PIC S9(4)V9(3) DISPLAY.

       WORKING-STORAGE SECTION.
       01 WS-MENU               PIC 9.
       01 WS-FIN                PIC X VALUE "N".
       01 WS-FILE-STATUS        PIC XX.

       PROCEDURE DIVISION.
       INICIO.
           OPEN I-O ARCH-PRODUCTOS
           IF WS-FILE-STATUS NOT = "00"
           DISPLAY "ERROR AL ABRIR EL ARCHIVO: "
           WS-FILE-STATUS

           STOP RUN

           END-IF

           PERFORM MENU-PRINCIPAL
           UNTIL WS-FIN = "S"
           CLOSE ARCH-PRODUCTOS
           DISPLAY "ARCHIVO CERRADO CORRECTAMENTE."
           STOP RUN.


       MENU-PRINCIPAL.

           DISPLAY " "
           DISPLAY "================================"
           DISPLAY "      MENU DE PRODUCTOS"
           DISPLAY "================================"
           DISPLAY "1. AGREGAR PRODUCTO"
           DISPLAY "2. VER PRODUCTOS"
           DISPLAY "3. SALIR"
           DISPLAY "================================"

           DISPLAY "SELECCIONA UNA OPCION: "

           ACCEPT WS-MENU
           EVALUATE WS-MENU
           WHEN 1
           PERFORM CAPTURAR-DATOS
           WHEN 2
           PERFORM VER-PRODUCTOS
           WHEN 3
           MOVE "S" TO WS-FIN
           WHEN OTHER
           DISPLAY "OPCION NO VALIDA."
           END-EVALUATE.

       CAPTURAR-DATOS.
           DISPLAY " "
           DISPLAY "|================================|"
           DISPLAY "|      CAPTURA DEL PRODUCTO      |"
           DISPLAY "|================================|"

           DISPLAY "CODIGO DE PRODUCTO: "
           ACCEPT CODPRODU
           DISPLAY "FECHA INICIO: "
           ACCEPT FECINI
           DISPLAY "HORA INICIO: "
           ACCEPT HORINI
           DISPLAY "HORA FIN: "
           ACCEPT HORFIN
           DISPLAY "FECHA PAGO: "
           ACCEPT FECPAGO
           DISPLAY "IMPORTE MINIMO SUSCRIPCION: "
           ACCEPT IMPMINSU
           DISPLAY "IMPORTE MAXIMO SUSCRIPCION: "
           ACCEPT IMPMAXSU
           DISPLAY "TIPO CUPON: "
           ACCEPT TIPCUPON
           DISPLAY "BASE DE CALCULO: "
           ACCEPT BASECALC
           DISPLAY "FRECUENCIA PAGO CUPON: "
           ACCEPT FRECPAG
           DISPLAY "CURVA FLOTANTE: "
           ACCEPT CURVAFLO
           DISPLAY "DESTINATARIO DE LA EMISION: "
           ACCEPT DESTEMI
           DISPLAY "TEXTO CUPON / DESCRIPCION: "
           ACCEPT TXTCUPON
           DISPLAY "ORDEN IRREVOCABLE: "
           ACCEPT ORDIRREV
           DISPLAY "MULTIFASE: "
           ACCEPT MULTFASE
           DISPLAY "NUMERO DE FASE: "
           ACCEPT NUMFASE
           DISPLAY "TIPO DE OPCION: "
           ACCEPT TIPOPCIO
           DISPLAY "FECHA DE OPCION: "
           ACCEPT FECHOPCI
           DISPLAY "PERPETUA: "
           ACCEPT PERPETUA
           DISPLAY "MAKE WHOLE: "
           ACCEPT MAKWHOLE
           DISPLAY "FECHA MAKE WHOLE: "
           ACCEPT FECMAWHO
           DISPLAY "PORCENTAJE CUPON: "
           ACCEPT PORCENCU
           DISPLAY "PORCENTAJE TIR: "
           ACCEPT PORCENTI

           WRITE PRODUCTO
           IF WS-FILE-STATUS = "00"
           DISPLAY " "
           DISPLAY "PRODUCTO GUARDADO CORRECTAMENTE."
           ELSE

           DISPLAY " "
           DISPLAY "ERROR AL GUARDAR PRODUCTO: "
           WS-FILE-STATUS
           END-IF.
       VER-PRODUCTOS.

           DISPLAY " "
           DISPLAY "================================"
           DISPLAY "       LISTA DE PRODUCTOS"
           DISPLAY "================================"

           START ARCH-PRODUCTOS
           FIRST
           IF WS-FILE-STATUS = "00"
           PERFORM UNTIL WS-FILE-STATUS NOT = "00"
           READ ARCH-PRODUCTOS
           NEXT RECORD
           AT END
           CONTINUE
           NOT AT END

           DISPLAY " "
           DISPLAY "CODIGO: " CODPRODU
           DISPLAY "FECHA INICIO: " FECINI
           DISPLAY "HORA INICIO: " HORINI
           DISPLAY "HORA FIN: " HORFIN
           DISPLAY "FECHA PAGO: " FECPAGO
           DISPLAY "IMPORTE MINIMO: " IMPMINSU
           DISPLAY "IMPORTE MAXIMO: " IMPMAXSU
           DISPLAY "TIPO CUPON: " TIPCUPON
           DISPLAY "BASE CALCULO: " BASECALC
           DISPLAY "FRECUENCIA PAGO: " FRECPAG
           DISPLAY "CURVA FLOTANTE: " CURVAFLO
           DISPLAY "DESTINATARIO: " DESTEMI
           DISPLAY "DESCRIPCION: " TXTCUPON
           DISPLAY "ORDEN IRREVOCABLE: " ORDIRREV
           DISPLAY "MULTIFASE: " MULTFASE
           DISPLAY "NUMERO DE FASE: " NUMFASE
           DISPLAY "TIPO DE OPCION: " TIPOPCIO
           DISPLAY "FECHA DE OPCION: " FECHOPCI
           DISPLAY "PERPETUA: " PERPETUA
           DISPLAY "MAKE WHOLE: " MAKWHOLE
           DISPLAY "FECHA MAKE WHOLE: " FECMAWHO
           DISPLAY "PORCENTAJE CUPON: "
           PORCENCU
           DISPLAY "PORCENTAJE TIR: "
           PORCENTI
           DISPLAY "--------------------------------"
           END-READ
           END-PERFORM
           ELSE
           DISPLAY "NO SE PUDIERON LEER LOS PRODUCTOS."
           DISPLAY "ESTADO DEL ARCHIVO: "
           WS-FILE-STATUS
           END-IF.
