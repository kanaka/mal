IDENTIFICATION DIVISION.
PROGRAM-ID. STEP6-FILE.

ENVIRONMENT DIVISION.
INPUT-OUTPUT SECTION.
FILE-CONTROL.
    SELECT SLURP-FD ASSIGN TO WS-SLURP-FNAME
        ORGANIZATION IS LINE SEQUENTIAL
        FILE STATUS IS WS-SLURP-STATUS.

DATA DIVISION.
FILE SECTION.
FD SLURP-FD.
01 SLURP-RECORD         PIC X(4096).

WORKING-STORAGE SECTION.
01 WS-INPUT         PIC X(8192).
01 WS-OUTPUT        PIC X(8192).
01 WS-EOF           PIC X VALUE 'N'.
01 WS-SLURP-FNAME   PIC X(256).
01 WS-SLURP-STATUS  PIC XX VALUE '00'.

COPY "types.cpy".

PROCEDURE DIVISION.
MAIN-PROGRAM.
    PERFORM ENV-INIT
    PERFORM ENV-INIT-CORE
    *> Self-host 'not'
    MOVE '(def! not (fn* (a) (if a false true)))'
        TO WS-INPUT
    PERFORM MAL-READ
    PERFORM MAL-EVAL
    *> Self-host 'load-file'
    MOVE SPACES TO WS-INPUT
    STRING
        '(def! load-file (fn* (f) '
        '(eval (read-string (str "(do' X'0A' '" '
        '(slurp f) '
        '"' X'0A' 'nil)")))))'
        DELIMITED BY SIZE INTO WS-INPUT
    END-STRING
    PERFORM MAL-READ
    PERFORM MAL-EVAL
    *> If a script filename was passed on the command line,
    *> run (load-file "<file>") and exit without entering REPL.
    ACCEPT WS-CMD-ARG-COUNT FROM ARGUMENT-NUMBER
    IF WS-CMD-ARG-COUNT > 0
        MOVE 1 TO WS-CMD-ARG-INDEX
        DISPLAY WS-CMD-ARG-INDEX UPON ARGUMENT-NUMBER
        ACCEPT WS-CMDLINE-ARG FROM ARGUMENT-VALUE
        MOVE WS-CMDLINE-ARG TO WS-SLURP-FNAME
        PERFORM ENV-INIT-ARGV
        MOVE SPACES TO WS-INPUT
        STRING
            '(load-file "'
            FUNCTION TRIM(WS-SLURP-FNAME)
            '")'
            DELIMITED BY SIZE INTO WS-INPUT
        END-STRING
        PERFORM MAL-READ
        PERFORM MAL-EVAL
        STOP RUN
    END-IF
    PERFORM MAL-REP UNTIL WS-EOF = 'Y'
    STOP RUN.

MAL-REP.
    DISPLAY "user> " WITH NO ADVANCING
    ACCEPT WS-INPUT
        ON EXCEPTION
            MOVE 'Y' TO WS-EOF
        NOT ON EXCEPTION
            PERFORM MAL-READ
            PERFORM MAL-EVAL
            PERFORM MAL-PRINT
    END-ACCEPT.

MAL-READ.
    PERFORM TOKENIZE
    PERFORM READ-FORM.

MAL-EVAL.
    IF WS-AST-ROOT > 0
        PERFORM MAL-EVAL-AST
    END-IF.

MAL-PRINT.
    IF WS-AST-ROOT > 0
        MOVE 'Y' TO WS-PRINT-READABLY
        IF WS-NODE-TYPE(WS-AST-ROOT) = WS-TYPE-THROWN
            MOVE WS-NODE-CHILD(WS-AST-ROOT, 1) TO WS-AST-ROOT
            PERFORM PR-STR
            DISPLAY "Exception: " FUNCTION TRIM(WS-OUTPUT)
        ELSE
            PERFORM PR-STR
            DISPLAY FUNCTION TRIM(WS-OUTPUT)
        END-IF
    END-IF.

*> ============================================================
*> SLURP-FILE - Read file named in WS-STR-RESULT into
*>              WS-STR-RESULT (replaces contents)
*> ============================================================
SLURP-FILE.
    MOVE FUNCTION TRIM(WS-STR-RESULT)
        TO WS-SLURP-FNAME
    MOVE SPACES TO WS-STR-RESULT
    MOVE 1 TO WS-STR-POS
    OPEN INPUT SLURP-FD
    IF WS-SLURP-STATUS NOT = '00'
        DISPLAY "slurp: cannot open " FUNCTION TRIM(
            WS-SLURP-FNAME)
        MOVE SPACES TO WS-STR-RESULT
    ELSE
        PERFORM SLURP-READ-LOOP
            UNTIL WS-SLURP-STATUS NOT = '00'
        CLOSE SLURP-FD
    END-IF.

SLURP-READ-LOOP.
    READ SLURP-FD INTO SLURP-RECORD
        AT END
            MOVE '10' TO WS-SLURP-STATUS
        NOT AT END
            MOVE FUNCTION LENGTH(
                FUNCTION TRIM(SLURP-RECORD))
                TO WS-STR-TEMP-LEN
            IF WS-STR-TEMP-LEN > 0
                MOVE FUNCTION TRIM(SLURP-RECORD)
                    TO WS-STR-RESULT(WS-STR-POS:
                         WS-STR-TEMP-LEN)
                ADD WS-STR-TEMP-LEN TO WS-STR-POS
            END-IF
            *> Add newline separator between lines
            MOVE X'0A' TO WS-STR-RESULT(WS-STR-POS:1)
            ADD 1 TO WS-STR-POS
    END-READ.

COPY "reader.cpy".
COPY "eval.cpy".
COPY "env.cpy".
COPY "printer.cpy".
