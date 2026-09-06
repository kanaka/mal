*> printer.cpy - Print AST back to string

*> ============================================================
*> PR-STR - Convert AST node at WS-AST-ROOT to WS-OUTPUT
*> Fully iterative using explicit stack. No recursive PERFORM.
*> ============================================================
PR-STR.
    MOVE SPACES TO WS-OUTPUT
    MOVE 1 TO WS-PRINT-POS
    MOVE 0 TO WS-PRINT-STACK-PTR
    MOVE WS-AST-ROOT TO WS-PRINT-NODE
    *> If root is an atom, just print it
    IF WS-NODE-TYPE(WS-PRINT-NODE) NOT = WS-TYPE-LIST
        AND WS-NODE-TYPE(WS-PRINT-NODE) NOT = WS-TYPE-VECTOR
        AND WS-NODE-TYPE(WS-PRINT-NODE) NOT = WS-TYPE-MAP
        PERFORM PR-STR-ATOM
    ELSE
        PERFORM PR-STR-SET-DELIMS
        MOVE WS-PRINT-OPEN-CHAR TO WS-OUTPUT(WS-PRINT-POS:1)
        ADD 1 TO WS-PRINT-POS
        ADD 1 TO WS-PRINT-STACK-PTR
        MOVE WS-PRINT-NODE
            TO WS-PRINT-STK-NODE(WS-PRINT-STACK-PTR)
        MOVE 0
            TO WS-PRINT-STK-CHILD(WS-PRINT-STACK-PTR)
        MOVE WS-NODE-CHILD-COUNT(WS-PRINT-NODE)
            TO WS-PRINT-STK-MAX(WS-PRINT-STACK-PTR)
        PERFORM PR-STR-STEP
            UNTIL WS-PRINT-STACK-PTR = 0
    END-IF.

*> One step of the stack machine
PR-STR-STEP.
    *> Read current frame
    MOVE WS-PRINT-STK-NODE(WS-PRINT-STACK-PTR)
        TO WS-PRINT-NODE
    MOVE WS-PRINT-STK-CHILD(WS-PRINT-STACK-PTR)
        TO WS-PRINT-CHILD
    MOVE WS-PRINT-STK-MAX(WS-PRINT-STACK-PTR)
        TO WS-PRINT-CHILD-MAX
    *> All children done? Close paren and pop
    PERFORM PR-STR-SET-DELIMS
    IF WS-PRINT-CHILD >= WS-PRINT-CHILD-MAX
        MOVE WS-PRINT-CLOSE-CHAR TO WS-OUTPUT(WS-PRINT-POS:1)
        ADD 1 TO WS-PRINT-POS
        SUBTRACT 1 FROM WS-PRINT-STACK-PTR
        *> Advance parent's child index
        IF WS-PRINT-STACK-PTR > 0
            ADD 1 TO
                WS-PRINT-STK-CHILD(WS-PRINT-STACK-PTR)
        END-IF
    ELSE
        *> Space before non-first child
        IF WS-PRINT-CHILD > 0
            MOVE ' ' TO WS-OUTPUT(WS-PRINT-POS:1)
            ADD 1 TO WS-PRINT-POS
        END-IF
        *> Get child node index
        ADD 1 TO WS-PRINT-CHILD
        MOVE WS-NODE-CHILD(WS-PRINT-NODE,
             WS-PRINT-CHILD)
             TO WS-CHILD-TEMP
        SUBTRACT 1 FROM WS-PRINT-CHILD
        MOVE WS-CHILD-TEMP TO WS-PRINT-NODE
        IF WS-NODE-TYPE(WS-PRINT-NODE) = WS-TYPE-LIST
            OR WS-NODE-TYPE(WS-PRINT-NODE) = WS-TYPE-VECTOR
            OR WS-NODE-TYPE(WS-PRINT-NODE) = WS-TYPE-MAP
            *> Child is a collection: open delimiter and push frame
            PERFORM PR-STR-SET-DELIMS
            MOVE WS-PRINT-OPEN-CHAR TO WS-OUTPUT(WS-PRINT-POS:1)
            ADD 1 TO WS-PRINT-POS
            ADD 1 TO WS-PRINT-STACK-PTR
            MOVE WS-PRINT-NODE
                TO WS-PRINT-STK-NODE(WS-PRINT-STACk-PTR)
            MOVE 0
                TO WS-PRINT-STK-CHILD(WS-PRINT-STACK-PTR)
            MOVE WS-NODE-CHILD-COUNT(WS-PRINT-NODE)
                TO WS-PRINT-STK-MAX(WS-PRINT-STACK-PTR)
        ELSE
            *> Child is an atom: print and advance
            PERFORM PR-STR-ATOM
            ADD 1 TO
                WS-PRINT-STK-CHILD(WS-PRINT-STACK-PTR)
        END-IF
    END-IF.

PR-STR-ATOM.
    IF WS-NODE-TYPE(WS-PRINT-NODE) = WS-TYPE-ATOM
        *> Decode atom pool slot from node VALUE(1:4)
        MOVE FUNCTION NUMVAL(
             WS-NODE-VALUE(WS-PRINT-NODE)(1:4))
             TO WS-ENV-IDX
        MOVE FUNCTION TRIM(WS-ATOM-VAL(WS-ENV-IDX))
             TO WS-STR-TEMP
        MOVE FUNCTION LENGTH(FUNCTION TRIM(WS-STR-TEMP))
             TO WS-STR-TEMP-LEN
        MOVE SPACES TO WS-PRINT-TEMP
        MOVE '(atom ' TO WS-PRINT-TEMP(1:6)
        IF WS-STR-TEMP-LEN > 0
            MOVE WS-STR-TEMP(1:WS-STR-TEMP-LEN)
                 TO WS-PRINT-TEMP(7:WS-STR-TEMP-LEN)
        END-IF
        COMPUTE WS-PRINT-TEMP-LEN = 7 + WS-STR-TEMP-LEN
        MOVE ')' TO WS-PRINT-TEMP(WS-PRINT-TEMP-LEN:1)
    ELSE IF WS-NODE-TYPE(WS-PRINT-NODE) = WS-TYPE-FN
        MOVE '#<fn>' TO WS-PRINT-TEMP
        MOVE 5 TO WS-PRINT-TEMP-LEN
    ELSE IF WS-NODE-TYPE(WS-PRINT-NODE) = WS-TYPE-MACRO
        MOVE '#<macro>' TO WS-PRINT-TEMP
        MOVE 8 TO WS-PRINT-TEMP-LEN
    ELSE IF WS-NODE-TYPE(WS-PRINT-NODE) = WS-TYPE-STRING
        IF WS-PRINT-READABLY = 'Y'
            *> String: write directly to WS-OUTPUT with escaping
            MOVE '"' TO WS-OUTPUT(WS-PRINT-POS:1)
            ADD 1 TO WS-PRINT-POS
            MOVE FUNCTION TRIM(
                 WS-NODE-VALUE(WS-PRINT-NODE))
                 TO WS-STR-TEMP
            MOVE FUNCTION LENGTH(FUNCTION TRIM(WS-STR-TEMP))
                 TO WS-PRINT-SRC-LEN
            MOVE 1 TO WS-PRINT-SRC-IDX
            PERFORM PR-STR-ESCAPE-LOOP
                UNTIL WS-PRINT-SRC-IDX > WS-PRINT-SRC-LEN
            MOVE '"' TO WS-OUTPUT(WS-PRINT-POS:1)
            ADD 1 TO WS-PRINT-POS
            MOVE 0 TO WS-PRINT-TEMP-LEN
        ELSE
            MOVE FUNCTION TRIM(
                 WS-NODE-VALUE(WS-PRINT-NODE))
                 TO WS-PRINT-TEMP
            MOVE FUNCTION LENGTH(
                 FUNCTION TRIM(WS-PRINT-TEMP))
                 TO WS-PRINT-TEMP-LEN
        END-IF
    ELSE
        IF WS-NODE-TYPE(WS-PRINT-NODE) = WS-TYPE-NIL
            MOVE 'nil' TO WS-PRINT-TEMP
            MOVE 3 TO WS-PRINT-TEMP-LEN
        ELSE
            IF WS-NODE-TYPE(WS-PRINT-NODE) = WS-TYPE-TRUE
                MOVE 'true' TO WS-PRINT-TEMP
                MOVE 4 TO WS-PRINT-TEMP-LEN
            ELSE
                IF WS-NODE-TYPE(WS-PRINT-NODE) = WS-TYPE-FALSE
                    MOVE 'false' TO WS-PRINT-TEMP
                    MOVE 5 TO WS-PRINT-TEMP-LEN
                ELSE IF WS-NODE-TYPE(WS-PRINT-NODE) = WS-TYPE-KEYWORD
                    MOVE ':' TO WS-PRINT-TEMP(1:1)
                    MOVE FUNCTION TRIM(
                         WS-NODE-VALUE(WS-PRINT-NODE))
                         TO WS-STR-TEMP
                    MOVE FUNCTION LENGTH(
                         FUNCTION TRIM(WS-STR-TEMP))
                         TO WS-STR-TEMP-LEN
                    IF WS-STR-TEMP-LEN > 0
                        MOVE WS-STR-TEMP(1:WS-STR-TEMP-LEN)
                            TO WS-PRINT-TEMP(2:WS-STR-TEMP-LEN)
                    END-IF
                    COMPUTE WS-PRINT-TEMP-LEN = WS-STR-TEMP-LEN + 1
                ELSE
                    MOVE FUNCTION TRIM(
                         WS-NODE-VALUE(WS-PRINT-NODE))
                         TO WS-PRINT-TEMP
                    MOVE FUNCTION LENGTH(
                         FUNCTION TRIM(WS-PRINT-TEMP))
                         TO WS-PRINT-TEMP-LEN
                END-IF
            END-IF
        END-IF
    END-IF
    END-IF
    END-IF
    END-IF
    END-IF
    IF WS-PRINT-TEMP-LEN > 0
        MOVE WS-PRINT-TEMP(1:WS-PRINT-TEMP-LEN)
            TO WS-OUTPUT(WS-PRINT-POS:WS-PRINT-TEMP-LEN)
        ADD WS-PRINT-TEMP-LEN TO WS-PRINT-POS
    END-IF.

PR-STR-SET-DELIMS.
    IF WS-NODE-TYPE(WS-PRINT-NODE) = WS-TYPE-VECTOR
        MOVE '[' TO WS-PRINT-OPEN-CHAR
        MOVE ']' TO WS-PRINT-CLOSE-CHAR
    ELSE IF WS-NODE-TYPE(WS-PRINT-NODE) = WS-TYPE-MAP
        MOVE '{' TO WS-PRINT-OPEN-CHAR
        MOVE '}' TO WS-PRINT-CLOSE-CHAR
    ELSE
        MOVE '(' TO WS-PRINT-OPEN-CHAR
        MOVE ')' TO WS-PRINT-CLOSE-CHAR
    END-IF
    END-IF.

*> Escape one character of a string for printing
PR-STR-ESCAPE-LOOP.
    MOVE WS-STR-TEMP(WS-PRINT-SRC-IDX:1)
         TO WS-PRINT-SRC-CHAR
    IF WS-PRINT-SRC-CHAR = '\'
        MOVE '\\' TO WS-OUTPUT(WS-PRINT-POS:2)
        ADD 2 TO WS-PRINT-POS
    ELSE IF WS-PRINT-SRC-CHAR = '"'
        MOVE '\"' TO WS-OUTPUT(WS-PRINT-POS:2)
        ADD 2 TO WS-PRINT-POS
    ELSE IF WS-PRINT-SRC-CHAR = X'0A'
        MOVE '\n' TO WS-OUTPUT(WS-PRINT-POS:2)
        ADD 2 TO WS-PRINT-POS
    ELSE
        MOVE WS-PRINT-SRC-CHAR
             TO WS-OUTPUT(WS-PRINT-POS:1)
        ADD 1 TO WS-PRINT-POS
    END-IF
    END-IF
    END-IF
    ADD 1 TO WS-PRINT-SRC-IDX.
