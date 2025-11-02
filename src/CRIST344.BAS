DECLARE SUB reporte ()
DECLARE SUB resetear ()
DECLARE FUNCTION ansiclr% (qbcolor%)
DECLARE FUNCTION nombrearchivoansi$ ()
DECLARE SUB exportToANSI ()
DECLARE SUB encontrarTXT ()
DECLARE SUB clearTXTlines ()
DECLARE SUB cargarTxt ()
DECLARE SUB printColores ()
DECLARE SUB chColor (nColor%)
DECLARE SUB chColores ()
DECLARE SUB printASCIIchars ()
DECLARE SUB printCharLine ()
DECLARE SUB printCadena ()
DECLARE SUB chCaracter (cChar$, cPos%)
DECLARE SUB chCadena ()
DECLARE SUB printGUI (guiType$)

'==========================================================================
'   CrisTi v3     - Cristal Tiles
'
'   Generate .ans files with a mix of
'   a sequence of colored 'tiled' chars
'   and informative/news text.
'   Useful for text-mode only e-zines
'   to be distributed through telnet BBSs.
'
'   (CC) 2025 - Pol Malvinas
'   úm: @pol_malvinas
'   find me on: The Vault BBS
'==========================================================================
'
'   3.1 - Clean up code     - done
'   3.2 - Line spacing      - done
'   3.3 - Two lines         - done
'   3.31 - More lines...
'
'==========================================================================


CONST f1 = 59, f2 = 60, f3 = 61, f4 = 62, f5 = 63, f6 = 64, f12 = 134
CONST flechaIzq = 75, flechaDer = 77, flechaArr = 72, flechaAba = 80
CONST negro = 0, azul = 1, verde = 2, cian = 3, rojo = 4, magenta = 5, marron = 6, blanco = 7
CONST gris = 8, azulC = 9, verdeC = 10, cianC = 11, rojoC = 12, magentaC = 13, amarillo = 14, blancoC = 15
CONST enter = 13, esc = 27

DIM SHARED cadena AS STRING * 7
DIM SHARED cadena2 AS STRING * 7

DIM SHARED lineas(999) AS STRING
DIM SHARED colores(7) AS INTEGER
DIM SHARED colores2(7) AS INTEGER
DIM SHARED cpagina AS INTEGER
DIM SHARED archivo AS STRING
DIM SHARED archivosexportados(99) AS STRING
DIM SHARED spacing%
DIM SHARED edcad%
DIM t$
DIM rst AS STRING * 1

resetear

CLS

printCadena
printGUI "main"

DO
    t$ = INKEY$
    LOCATE 2, 1
    IF t$ <> "" THEN
        tl% = ASC(LEFT$(t$, 1))
        tr% = ASC(RIGHT$(t$, 1))

        IF tr% = f1 THEN
            chCadena
            printCadena
            printGUI "main"
        ELSEIF tr% = f2 THEN
            chColores
            printCadena
            printGUI "main"
        ELSEIF tr% = f3 THEN
            spacing% = spacing% + 1
            IF spacing% = 6 THEN spacing% = 1
            CLS
            printCadena
            printGUI "main"
        ELSEIF tr% = f4 THEN
            edcad% = 3 - edcad%
            printGUI "main"
        ELSEIF tr% = f6 THEN
            cargarTxt
            printCadena
            printGUI "main"
        ELSEIF tr% = f12 THEN
            resetear
            printCadena
            printGUI "main"
        END IF
    END IF
LOOP UNTIL t$ = CHR$(esc)

FUNCTION ansiclr% (qbcolor%)
    
    SELECT CASE qbcolor%
        CASE 0: ansiclr% = 30
        CASE 1: ansiclr% = 34
        CASE 2: ansiclr% = 32
        CASE 3: ansiclr% = 36
        CASE 4: ansiclr% = 31
        CASE 5: ansiclr% = 35
        CASE 6: ansiclr% = 33
        CASE 7: ansiclr% = 37
        CASE 8: ansiclr% = 90
        CASE 9: ansiclr% = 94
        CASE 10: ansiclr% = 92
        CASE 11: ansiclr% = 96
        CASE 12: ansiclr% = 91
        CASE 13: ansiclr% = 95
        CASE 14: ansiclr% = 93
        CASE 15: ansiclr% = 97
    END SELECT


END FUNCTION

SUB cargarTxt
    DIM linea$, fft$
    DIM cY%, lcnt%, lastsp%

    lcnt% = 1
    cY% = 3
    lastsp% = 0

    IF COMMAND$ <> "" THEN
        archivo = COMMAND$
    ELSE
        encontrarTXT
    END IF
    IF archivo = "" THEN EXIT SUB

    cpagina = 1
    clearTXTlines
    OPEN archivo FOR INPUT AS #1
        DO
            IF lcnt% > 990 THEN EXIT DO
            LINE INPUT #1, linea$
            DO WHILE LEN(linea$) > 50
                FOR i = 1 TO 50
                    IF MID$(linea$, i, 1) = CHR$(32) THEN lastsp% = i
                NEXT i
                IF lastsp% > 0 THEN
                    fft$ = LEFT$(linea$, lastsp%)
                ELSE
                    fft$ = LEFT$(linea$, 50)
                END IF
                lineas(lcnt%) = fft$
                linea$ = RIGHT$(linea$, LEN(linea$) - LEN(fft$))
                lcnt% = lcnt% + 1
                lastsp% = 0
            LOOP
            lineas(lcnt%) = linea$
            lcnt% = lcnt% + 1
        LOOP UNTIL EOF(1)
    CLOSE #1

    cY% = 1
    printCadena
    clearTXTlines
    COLOR blanco
    FOR i = 1 TO lcnt%
        LOCATE cY%, 15
        PRINT lineas(i)
        cY% = cY% + 1
        IF cY% = 23 THEN
            printGUI "exportando"
            exportToANSI
            printGUI "exported"
            SLEEP
            cpagina = cpagina + 1
            cY% = 1
            
            printCadena
            clearTXTlines
        END IF
    NEXT i
    printGUI "exportando"
    exportToANSI
    printGUI "exported"
    SLEEP 2

    reporte

END SUB

SUB chCadena
    DIM x AS INTEGER
    DIM xChar AS INTEGER
    DIM t$

    x = 36
    xChar = 1
   
    CLS
    printCharLine
    printGUI "flechas"
   
    DO
        t$ = INKEY$
        IF t$ <> "" THEN
            tl% = ASC(LEFT$(t$, 1))
            tr% = ASC(RIGHT$(t$, 1))

            IF tr% = flechaDer THEN
                IF x < 42 THEN x = x + 1
                xChar = x - 35
            END IF

            IF tr% = flechaIzq THEN
                IF x > 36 THEN x = x - 1
                xChar = x - 35
            END IF

            printCharLine
            COLOR azulC: LOCATE 16, x: PRINT "^": COLOR blanco

            IF tr% = enter THEN
                CLS
                chCaracter MID$(cadena, xChar, 1), xChar
                    CLS
                    printCharLine
                    printGUI "flechas"

            END IF
        END IF
    LOOP UNTIL t$ = CHR$(esc)

END SUB

SUB chCaracter (cChar$, cPos%)
    DIM nChar%
    DIM aX%, aY%
    COLOR blanco

    printASCIIchars

    aX% = 2
    aY% = 3
    LOCATE aY%, aX%: COLOR cian: PRINT CHR$(94)

    DO
        t$ = INKEY$
        IF t$ <> "" THEN
            tl% = ASC(LEFT$(t$, 1))
            tr% = ASC(RIGHT$(t$, 1))
            LOCATE aY%, aX%: PRINT STRING$(1, 32)
            IF tr% = flechaDer THEN
                IF aX% < 78 THEN aX% = aX% + 2
            ELSEIF tr% = flechaIzq THEN
                IF aX% > 2 THEN aX% = aX% - 2
            ELSEIF tr% = flechaArr THEN
                IF aY% > 3 THEN aY% = aY% - 2
            ELSEIF tr% = flechaAba THEN
                IF aY% < 13 THEN aY% = aY% + 2
            END IF

            nChar% = SCREEN(aY% - 1, aX%)

            LOCATE aY%, aX%: PRINT CHR$(94)

            LOCATE 21, 35
            PRINT "Caracter actual:", cChar$
            LOCATE 22, 35
            PRINT "Nuevo caracter:", CHR$(nChar%)
        END IF
    LOOP UNTIL t$ = CHR$(esc) OR t$ = CHR$(enter)

    IF edcad% = 1 THEN
        MID$(cadena, cPos%, 1) = CHR$(nChar%)
    ELSE
        MID$(cadena2, cPos%, 1) = CHR$(nChar%)
    END IF

END SUB

SUB chColor (nColor%)
    DIM t$
    DIM aX%, aY%
    DIM aColor%
    aX% = 12
    aY% = 15
    aColor% = 0

    CLS

    FOR i = 0 TO 15
        LOCATE aY%, aX%
        COLOR i: PRINT CHR$(219);
        aX% = aX% + 2
    NEXT i
    aX% = 12
    aY% = 16

    LOCATE aY%, aX%
    PRINT CHR$(94)

    printGUI "flechas"

    DO
        t$ = INKEY$
        IF t$ <> "" THEN
            tl% = ASC(LEFT$(t$, 1))
            tr% = ASC(RIGHT$(t$, 1))

            LOCATE aY%, aX%: PRINT STRING$(1, 32)
            IF tr% = flechaIzq THEN
                IF aX% > 12 THEN
                    aX% = aX% - 2
                    aColor% = aColor% - 1
                END IF
            ELSEIF tr% = flechaDer THEN
                IF aX% < 40 THEN
                    aX% = aX% + 2
                    aColor% = aColor% + 1
                END IF
            ELSEIF tr% = enter THEN
                IF edcad% = 1 THEN
                    colores(nColor%) = aColor%
                ELSE
                    colores2(nColor%) = aColor%
                END IF
            END IF
            LOCATE aY%, aX%: PRINT CHR$(94)
        END IF
    LOOP UNTIL t$ = CHR$(enter) OR t$ = CHR$(esc)
END SUB

SUB chColores
    DIM t$
    DIM aX%, aY%, cColor%
    aX% = 12: aY% = 15
    printColores

    aX% = 14: cColor% = 1
    aY% = 16

    LOCATE aY%, aX%
    PRINT CHR$(94)

    printGUI "flechas"

    DO
        t$ = INKEY$
        IF t$ <> "" THEN
            tl% = ASC(LEFT$(t$, 1))
            tr% = ASC(RIGHT$(t$, 1))

            LOCATE aY%, aX%: PRINT STRING$(1, 32)
            IF tr% = flechaIzq THEN
                IF aX% > 14 THEN
                    aX% = aX% - 5
                    cColor% = cColor% - 1
                END IF
            ELSEIF tr% = flechaDer THEN
                IF aX% < 44 THEN
                    aX% = aX% + 5
                    cColor% = cColor% + 1
                END IF
            ELSEIF tr% = enter THEN
                chColor cColor%
                printColores
                printGUI "flechas"
            END IF
            LOCATE aY%, aX%: PRINT CHR$(94)
        END IF
    LOOP UNTIL t$ = CHR$(esc)
END SUB

SUB clearTXTlines
    FOR i = 1 TO 23
        LOCATE i, 15
        PRINT STRING$(50, CHR$(32))
    NEXT i
END SUB

SUB encontrarTXT
    CLS
    PRINT "Estos son los archivos .txt presentes en esta carpeta:"
    SHELL "dir *.txt"
    PRINT "Ingese el nombre completo con extension de un archivo de texto:"
    INPUT archivo
    CLS

END SUB

SUB exportToANSI
    DIM fila%, col%, colorFG%, colorANSI%
    DIM c$, ansiesc$, ansiLine$
    DIM ansilineas(999) AS STRING
    DIM archivoansi AS STRING
    DIM numpag AS STRING

    archivoansi = nombrearchivoansi$
    IF cpagina < 10 THEN
        numpag = "0" + LTRIM$(STR$(cpagina))
    ELSE
        numpag = LTRIM$(STR$(cpagina))
    END IF
    archivoansi = archivoansi + numpag + ".ans"

    ansiesc$ = CHR$(27) + "["
    currentFG% = -1
    currentBG% = -1

    FOR fila% = 1 TO 22
        ansiLine$ = ""
        FOR col% = 1 TO 80
            c$ = CHR$(SCREEN(fila%, col%))
            colorFG% = SCREEN(fila%, col%, 1)
            colorANSI% = ansiclr%(colorFG%)

            ansiLine$ = ansiLine$ + ansiesc$ + LTRIM$(STR$(colorANSI%)) + "m" + c$
        NEXT col%
        ansilineas(fila%) = ansiLine$
    NEXT fila%



    'write to .ans file
    archivosexportados(cpagina) = archivoansi
    OPEN archivoansi FOR OUTPUT AS #1
        FOR fila% = 1 TO 22
            PRINT #1, ansilineas(fila%)
        NEXT fila%
    CLOSE #1
END SUB

FUNCTION nombrearchivoansi$
    DIM np%
    DIM carchivo$

    np% = 0
    FOR i = 1 TO LEN(archivo)
        IF MID$(archivo, i, 1) = "." THEN np% = i
    NEXT i

    IF np% > 0 THEN carchivo$ = LEFT$(archivo, np% - 1)
    IF LEN(carchivo$) > 6 THEN carchivo$ = LEFT$(carchivo$, 6)

    nombrearchivoansi = carchivo$

END FUNCTION

SUB printASCIIchars
    DIM aX%, aY%
    aX% = 2: aY% = 2
    FOR i = 33 TO 254
        LOCATE aY%, aX%
        IF i <> 127 THEN PRINT CHR$(i)
        aX% = aX% + 2
        IF aX% > 78 THEN
            aX% = 2
            aY% = aY% + 2
        END IF
    NEXT i
END SUB

SUB printCadena
    DIM cx%, cadact%

    cadact% = 1
    FOR i = 1 TO 23 STEP spacing%
        cx% = 1
        FOR j = 1 TO 80
            LOCATE i, j

            IF cadact% = 1 THEN
                COLOR colores(cx%)
                PRINT MID$(cadena, cx%, 1)
            ELSE
                COLOR colores2(cx%)
                PRINT MID$(cadena2, cx%, 1)
            END IF
            cx% = cx% + 1
            IF cx% = 8 THEN cx% = 1
        NEXT j
        cadact% = 3 - cadact%
    NEXT i
END SUB

SUB printCharLine
    COLOR blanco
    'CLS
    LOCATE 15, 36
    IF edcad% = 1 THEN PRINT cadena ELSE PRINT cadena2
    LOCATE 16, 36
    PRINT "^^^^^^^"
END SUB

SUB printColores
    DIM aX%, aY%
    aX% = 12: aY% = 15
    CLS
    FOR i = 1 TO 7
        LOCATE aY%, aX%
        COLOR blanco
        IF edcad% = 1 THEN
            PRINT "[ "; : COLOR colores(i): PRINT CHR$(254); : COLOR 7: PRINT " ]";
        ELSE
            PRINT "[ "; : COLOR colores2(i): PRINT CHR$(254); : COLOR 7: PRINT " ]";
        END IF
        aX% = aX% + 5
    NEXT i
END SUB

SUB printGUI (guiType$)

    DIM gui$
    DIM ctX%

    COLOR blanco
    IF guiType$ = "main" THEN
        gui$ = "[F1] chars [F2] colors [F3] spacing (" + LTRIM$(STR$(spacing% - 1)) + ") [F4] chars act:" + LTRIM$(STR$(edcad%)) + " [F6] .txt"
    ELSEIF guiType$ = "flechas" THEN
        gui$ = "<- izq | der ->    [ESC] volver"
    ELSEIF guiType$ = "exported" THEN
        COLOR amarillo
        gui$ = "Pagina:" + STR$(cpagina) + " | Presione una tecla para continuar..."
    ELSEIF guiType$ = "exportando" THEN
        COLOR rojoC
        gui$ = "Trabajando..."
    END IF

    ctX% = 40 - (LEN(gui$) / 2)
    LOCATE 23, ctX%
    PRINT gui$
END SUB

SUB reporte
    CLS
    printCadena
    clearTXTlines
    COLOR amarillo
    LOCATE 3, 16
    PRINT "Cantidad de paginas:", cpagina
    LOCATE 4, 16
    PRINT "======================"
    PRINT ""
    FOR i = 1 TO cpagina
        LOCATE i + 6, 16
        PRINT "¯ " + archivosexportados(i)
    NEXT i
    LOCATE 6 + cpagina + 1, 16
    PRINT ""
    LOCATE 6 + cpagina + 2, 16
    PRINT "----------------------"
    LOCATE 6 + cpagina + 3, 16
    PRINT "Presione cualquier tecla para continuar..."
    SLEEP

END SUB

SUB resetear
    cadena = STRING$(7, 32)
    cadena2 = cadena
    FOR i = 1 TO 7: colores(i) = 7: colores2(i) = colores(i): NEXT i
    FOR i = 1 TO 99: archivosexportados(i) = "": NEXT i
    spacing% = 1
    edcad% = 1

END SUB

