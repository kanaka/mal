*> env.cpy - Environment management

*> ===========================================================
*> ENV-NEW - Create new env with WS-EVAL-ENV as outer
*> Result: WS-NEW-ENV = index of new environment
*> ===========================================================
ENV-NEW.
    MOVE WS-ENV-NEXT-FREE TO WS-NEW-ENV
    ADD 1 TO WS-ENV-NEXT-FREE
    *> Circular pool: skip slot 1 (global env), recycle 2..64
    IF WS-ENV-NEXT-FREE > 64
        MOVE 2 TO WS-ENV-NEXT-FREE
    END-IF
    MOVE WS-EVAL-ENV TO WS-ENV-OUTER(WS-NEW-ENV)
    MOVE 0 TO WS-ENV-COUNT(WS-NEW-ENV).

*> ===========================================================
*> ENV-SET - Bind WS-ENV-KEY to WS-ENV-VAL in WS-EVAL-ENV
*> ===========================================================
ENV-SET.
    MOVE 'N' TO WS-ENV-FOUND
    PERFORM VARYING WS-ENV-IDX FROM 1 BY 1
        UNTIL WS-ENV-IDX > WS-ENV-COUNT(WS-EVAL-ENV)
            OR WS-ENV-FOUND = 'Y'
        IF FUNCTION TRIM(
            WS-ENV-BIND-KEY(WS-EVAL-ENV, WS-ENV-IDX))
            = FUNCTION TRIM(WS-ENV-KEY)
            MOVE 'Y' TO WS-ENV-FOUND
            MOVE WS-NODE-TYPE(WS-ENV-VAL)
                TO WS-ENV-BIND-TYPE(WS-EVAL-ENV, WS-ENV-IDX)
            IF WS-NODE-TYPE(WS-ENV-VAL) = WS-TYPE-FN
                OR WS-NODE-TYPE(WS-ENV-VAL) = WS-TYPE-MACRO
                OR WS-NODE-TYPE(WS-ENV-VAL) = WS-TYPE-NATIVE
                OR WS-NODE-TYPE(WS-ENV-VAL) = WS-TYPE-LIST
                OR WS-NODE-TYPE(WS-ENV-VAL) = WS-TYPE-VECTOR
                OR WS-NODE-TYPE(WS-ENV-VAL) = WS-TYPE-MAP
                OR WS-NODE-TYPE(WS-ENV-VAL) = WS-TYPE-ATOM
                MOVE SPACES TO WS-ENV-BIND-VAL(
                    WS-EVAL-ENV, WS-ENV-IDX)
                MOVE WS-ENV-VAL TO WS-ENV-BIND-VAL(
                    WS-EVAL-ENV, WS-ENV-IDX)(1:4)
            ELSE
                MOVE WS-NODE-VALUE(WS-ENV-VAL)
                    TO WS-ENV-BIND-VAL(WS-EVAL-ENV, WS-ENV-IDX)
            END-IF
        END-IF
    END-PERFORM
    IF WS-ENV-FOUND = 'N'
        ADD 1 TO WS-ENV-COUNT(WS-EVAL-ENV)
        MOVE WS-ENV-KEY
            TO WS-ENV-BIND-KEY(WS-EVAL-ENV,
                               WS-ENV-COUNT(WS-EVAL-ENV))
        MOVE WS-NODE-TYPE(WS-ENV-VAL)
            TO WS-ENV-BIND-TYPE(WS-EVAL-ENV,
                                WS-ENV-COUNT(WS-EVAL-ENV))
        IF WS-NODE-TYPE(WS-ENV-VAL) = WS-TYPE-FN
            OR WS-NODE-TYPE(WS-ENV-VAL) = WS-TYPE-MACRO
            OR WS-NODE-TYPE(WS-ENV-VAL) = WS-TYPE-NATIVE
            OR WS-NODE-TYPE(WS-ENV-VAL) = WS-TYPE-LIST
            OR WS-NODE-TYPE(WS-ENV-VAL) = WS-TYPE-VECTOR
            OR WS-NODE-TYPE(WS-ENV-VAL) = WS-TYPE-MAP
            OR WS-NODE-TYPE(WS-ENV-VAL) = WS-TYPE-ATOM
            MOVE SPACES TO WS-ENV-BIND-VAL(
                WS-EVAL-ENV,
                WS-ENV-COUNT(WS-EVAL-ENV))
            MOVE WS-ENV-VAL TO WS-ENV-BIND-VAL(
                WS-EVAL-ENV,
                WS-ENV-COUNT(WS-EVAL-ENV))(1:4)
        ELSE
            MOVE WS-NODE-VALUE(WS-ENV-VAL)
                TO WS-ENV-BIND-VAL(WS-EVAL-ENV,
                                   WS-ENV-COUNT(WS-EVAL-ENV))
        END-IF
    END-IF.

*> ===========================================================
*> ENV-GET - Lookup WS-ENV-KEY starting from WS-EVAL-ENV
*> Result: WS-ENV-RESULT = node index of the value
*> ===========================================================
ENV-GET.
    MOVE WS-EVAL-ENV TO WS-ENV-SEARCH
    MOVE 'N' TO WS-ENV-FOUND
    PERFORM ENV-GET-SEARCH
        UNTIL WS-ENV-FOUND = 'Y'
            OR WS-ENV-SEARCH = 0
    IF WS-ENV-FOUND = 'N'
        MOVE WS-NEXT-FREE TO WS-ENV-RESULT
        ADD 1 TO WS-NEXT-FREE
        MOVE WS-TYPE-ERROR TO WS-NODE-TYPE(WS-ENV-RESULT)
        MOVE SPACES TO WS-NODE-VALUE(WS-ENV-RESULT)
        STRING
            "'" DELIMITED BY SIZE
            FUNCTION TRIM(WS-ENV-KEY) DELIMITED BY SIZE
            "' not found" DELIMITED BY SIZE
            INTO WS-NODE-VALUE(WS-ENV-RESULT)
        END-STRING
        MOVE 0 TO WS-NODE-CHILD-COUNT(WS-ENV-RESULT)
        MOVE 0 TO WS-NODE-META(WS-ENV-RESULT)
    END-IF.

ENV-GET-SEARCH.
    PERFORM VARYING WS-ENV-IDX FROM 1 BY 1
        UNTIL WS-ENV-IDX > WS-ENV-COUNT(WS-ENV-SEARCH)
            OR WS-ENV-FOUND = 'Y'
        IF FUNCTION TRIM(
            WS-ENV-BIND-KEY(WS-ENV-SEARCH, WS-ENV-IDX))
            = FUNCTION TRIM(WS-ENV-KEY)
            MOVE 'Y' TO WS-ENV-FOUND
            *> For ref types: binding VAL holds node index
            *> For scalars: reconstruct scratch node from stored type+val
            IF WS-ENV-BIND-TYPE(WS-ENV-SEARCH, WS-ENV-IDX)
                = WS-TYPE-FN
                OR WS-ENV-BIND-TYPE(WS-ENV-SEARCH, WS-ENV-IDX)
                = WS-TYPE-MACRO
                OR WS-ENV-BIND-TYPE(WS-ENV-SEARCH, WS-ENV-IDX)
                = WS-TYPE-NATIVE
                OR WS-ENV-BIND-TYPE(WS-ENV-SEARCH, WS-ENV-IDX)
                = WS-TYPE-LIST
                OR WS-ENV-BIND-TYPE(WS-ENV-SEARCH, WS-ENV-IDX)
                = WS-TYPE-VECTOR
                OR WS-ENV-BIND-TYPE(WS-ENV-SEARCH, WS-ENV-IDX)
                = WS-TYPE-MAP
                OR WS-ENV-BIND-TYPE(WS-ENV-SEARCH, WS-ENV-IDX)
                = WS-TYPE-ATOM
                *> VAL holds 4-char zero-padded node index
                MOVE FUNCTION NUMVAL(
                    WS-ENV-BIND-VAL(WS-ENV-SEARCH, WS-ENV-IDX)
                    (1:4))
                    TO WS-ENV-RESULT
            ELSE
                MOVE WS-ENV-BIND-TYPE(
                    WS-ENV-SEARCH, WS-ENV-IDX)
                    TO WS-NODE-TYPE(WS-SCRATCH)
                MOVE WS-ENV-BIND-VAL(
                    WS-ENV-SEARCH, WS-ENV-IDX)
                    TO WS-NODE-VALUE(WS-SCRATCH)
                MOVE WS-SCRATCH TO WS-ENV-RESULT
            END-IF
        END-IF
    END-PERFORM
    IF WS-ENV-FOUND = 'N'
        MOVE WS-ENV-OUTER(WS-ENV-SEARCH) TO WS-ENV-SEARCH
    END-IF.

*> ===========================================================
*> ENV-INIT - Set up REPL env with native math functions
*> ===========================================================
ENV-INIT.
    MOVE 0 TO WS-EVAL-ENV
    PERFORM ENV-NEW
    MOVE WS-NEW-ENV TO WS-CURRENT-ENV
    MOVE WS-CURRENT-ENV TO WS-EVAL-ENV
    MOVE '+' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE '-' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE '*' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE '/' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE '=' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE '<' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE '<=' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE '>' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE '>=' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE.

ENV-ADD-NATIVE.
    MOVE WS-NEXT-FREE TO WS-ENV-VAL
    ADD 1 TO WS-NEXT-FREE
    MOVE WS-TYPE-NATIVE TO WS-NODE-TYPE(WS-ENV-VAL)
    MOVE SPACES TO WS-NODE-VALUE(WS-ENV-VAL)
    MOVE WS-ENV-KEY TO WS-NODE-VALUE(WS-ENV-VAL)
    PERFORM ENV-SET.

*> ===========================================================
*> ENV-NEW-BINDS - Create env binding params to args
*> Input: WS-EVAL-ENV=outer, WS-ENV-BIND-LIST=params node,
*> WS-ENV-ARG-NODE=call list node (args at child[2+])
*> Result: WS-NEW-ENV with bindings set
*> ===========================================================
ENV-NEW-BINDS.
    PERFORM ENV-NEW
    MOVE WS-NEW-ENV TO WS-EVAL-ENV
    MOVE 1 TO WS-ENV-IDX
    MOVE 2 TO WS-STR-IDX
    PERFORM UNTIL WS-ENV-IDX >
        WS-NODE-CHILD-COUNT(WS-ENV-BIND-LIST)
        MOVE WS-NODE-CHILD(WS-ENV-BIND-LIST, WS-ENV-IDX)
            TO WS-CHILD-TEMP
        IF WS-NODE-TYPE(WS-CHILD-TEMP) = WS-TYPE-SYMBOL
            AND FUNCTION TRIM(WS-NODE-VALUE(WS-CHILD-TEMP)) = '&'
            IF WS-ENV-IDX < WS-NODE-CHILD-COUNT(WS-ENV-BIND-LIST)
                ADD 1 TO WS-ENV-IDX
                MOVE WS-NODE-CHILD(WS-ENV-BIND-LIST, WS-ENV-IDX)
                    TO WS-CHILD-TEMP
                MOVE FUNCTION TRIM(
                    WS-NODE-VALUE(WS-CHILD-TEMP))
                    TO WS-ENV-KEY
                MOVE WS-PERSIST-NEXT-FREE TO WS-ENV-VAL
                SUBTRACT 1 FROM WS-PERSIST-NEXT-FREE
                MOVE WS-TYPE-LIST TO WS-NODE-TYPE(WS-ENV-VAL)
                MOVE SPACES TO WS-NODE-VALUE(WS-ENV-VAL)
                MOVE 0 TO WS-NODE-CHILD-COUNT(WS-ENV-VAL)
                MOVE 0 TO WS-NODE-META(WS-ENV-VAL)
                PERFORM VARYING WS-EVAL-CHILD-NODE FROM WS-STR-IDX BY 1
                    UNTIL WS-EVAL-CHILD-NODE >
                        WS-EVAL-STK-CHILD(WS-ENV-ARG-NODE)
                    MOVE WS-EVAL-CHILD-NODE TO WS-STR-IDX
                    PERFORM ENV-ARG-SLOT-TO-PERSISTENT-NODE
                    ADD 1 TO WS-NODE-CHILD-COUNT(WS-ENV-VAL)
                    MOVE WS-CHILD-TEMP
                        TO WS-NODE-CHILD(WS-ENV-VAL,
                            WS-NODE-CHILD-COUNT(WS-ENV-VAL))
                END-PERFORM
                PERFORM ENV-SET
                MOVE WS-NODE-CHILD-COUNT(WS-ENV-BIND-LIST)
                    TO WS-ENV-IDX
            END-IF
            ADD 1 TO WS-ENV-IDX
        ELSE
            MOVE FUNCTION TRIM(
                WS-NODE-VALUE(WS-CHILD-TEMP))
                TO WS-ENV-KEY
            PERFORM EVAL-ARG-SLOT-TO-NODE
            MOVE WS-CHILD-TEMP TO WS-ENV-VAL
            MOVE WS-ENV-IDX TO WS-EVAL-CALC-RESULT
            PERFORM ENV-SET
            MOVE WS-EVAL-CALC-RESULT TO WS-ENV-IDX
            ADD 1 TO WS-ENV-IDX
            ADD 1 TO WS-STR-IDX
        END-IF
    END-PERFORM.

ENV-ARG-SLOT-TO-PERSISTENT-NODE.
    IF WS-EVAL-STK-ARG-TP(WS-ENV-ARG-NODE, WS-STR-IDX)
        = WS-TYPE-FN
        OR WS-EVAL-STK-ARG-TP(WS-ENV-ARG-NODE, WS-STR-IDX)
        = WS-TYPE-MACRO
        OR WS-EVAL-STK-ARG-TP(WS-ENV-ARG-NODE, WS-STR-IDX)
        = WS-TYPE-NATIVE
        OR WS-EVAL-STK-ARG-TP(WS-ENV-ARG-NODE, WS-STR-IDX)
        = WS-TYPE-LIST
        OR WS-EVAL-STK-ARG-TP(WS-ENV-ARG-NODE, WS-STR-IDX)
        = WS-TYPE-VECTOR
        OR WS-EVAL-STK-ARG-TP(WS-ENV-ARG-NODE, WS-STR-IDX)
        = WS-TYPE-MAP
        OR WS-EVAL-STK-ARG-TP(WS-ENV-ARG-NODE, WS-STR-IDX)
        = WS-TYPE-ATOM
        MOVE FUNCTION NUMVAL(
            WS-EVAL-STK-ARG-VL(WS-ENV-ARG-NODE, WS-STR-IDX)(1:4))
            TO WS-CHILD-TEMP
    ELSE
        MOVE WS-PERSIST-NEXT-FREE TO WS-CHILD-TEMP
        SUBTRACT 1 FROM WS-PERSIST-NEXT-FREE
        MOVE WS-EVAL-STK-ARG-TP(WS-ENV-ARG-NODE, WS-STR-IDX)
            TO WS-NODE-TYPE(WS-CHILD-TEMP)
        MOVE WS-EVAL-STK-ARG-VL(WS-ENV-ARG-NODE, WS-STR-IDX)
            TO WS-NODE-VALUE(WS-CHILD-TEMP)
        MOVE 0 TO WS-NODE-CHILD-COUNT(WS-CHILD-TEMP)
        MOVE 0 TO WS-NODE-META(WS-CHILD-TEMP)
    END-IF.

*> ===========================================================
*> ENV-INIT-CORE - Register the core namespace introduced in step 4
*> ===========================================================
ENV-INIT-CORE.
    MOVE WS-CURRENT-ENV TO WS-EVAL-ENV
    MOVE 'eval' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE 'atom' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE 'atom?' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE 'deref' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE 'reset!' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE 'swap!' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE 'throw' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE 'read-string' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE 'slurp' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE 'str' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE 'pr-str' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE 'prn' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE 'println' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE 'list' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE 'list?' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE 'nil?' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE 'true?' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE 'false?' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE 'symbol?' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE 'keyword?' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE 'vector' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE 'vector?' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE 'map?' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE 'macro?' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE 'sequential?' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE 'vec' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE 'cons' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE 'concat' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE 'apply' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE 'map' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE 'nth' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE 'first' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE 'rest' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE 'hash-map' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE 'assoc' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE 'get' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE 'contains?' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE 'keys' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE 'vals' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE 'symbol' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE 'keyword' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE 'empty?' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE 'count' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    *> Bind *ARGV* as empty list (overwritten by main if args supplied)
    MOVE WS-NEXT-FREE TO WS-ENV-VAL
    ADD 1 TO WS-NEXT-FREE
    MOVE WS-TYPE-LIST TO WS-NODE-TYPE(WS-ENV-VAL)
    MOVE SPACES TO WS-NODE-VALUE(WS-ENV-VAL)
    MOVE 0 TO WS-NODE-CHILD-COUNT(WS-ENV-VAL)
    MOVE '*ARGV*' TO WS-ENV-KEY
    PERFORM ENV-SET.

*> Replace *ARGV* with the command-line arguments after the script name.
ENV-INIT-ARGV.
    MOVE WS-NEXT-FREE TO WS-ENV-VAL
    ADD 1 TO WS-NEXT-FREE
    MOVE WS-TYPE-LIST TO WS-NODE-TYPE(WS-ENV-VAL)
    MOVE SPACES TO WS-NODE-VALUE(WS-ENV-VAL)
    MOVE 0 TO WS-NODE-CHILD-COUNT(WS-ENV-VAL)
    MOVE 0 TO WS-NODE-META(WS-ENV-VAL)
    PERFORM VARYING WS-CMD-ARG-INDEX FROM 2 BY 1
        UNTIL WS-CMD-ARG-INDEX > WS-CMD-ARG-COUNT
        DISPLAY WS-CMD-ARG-INDEX UPON ARGUMENT-NUMBER
        ACCEPT WS-CMDLINE-ARG FROM ARGUMENT-VALUE
        MOVE WS-NEXT-FREE TO WS-CHILD-TEMP
        ADD 1 TO WS-NEXT-FREE
        MOVE WS-TYPE-STRING TO WS-NODE-TYPE(WS-CHILD-TEMP)
        MOVE SPACES TO WS-NODE-VALUE(WS-CHILD-TEMP)
        MOVE FUNCTION TRIM(WS-CMDLINE-ARG)
            TO WS-NODE-VALUE(WS-CHILD-TEMP)
        MOVE 0 TO WS-NODE-CHILD-COUNT(WS-CHILD-TEMP)
        MOVE 0 TO WS-NODE-META(WS-CHILD-TEMP)
        ADD 1 TO WS-NODE-CHILD-COUNT(WS-ENV-VAL)
        MOVE WS-CHILD-TEMP TO WS-NODE-CHILD(
            WS-ENV-VAL, WS-NODE-CHILD-COUNT(WS-ENV-VAL))
    END-PERFORM
    MOVE WS-CURRENT-ENV TO WS-EVAL-ENV
    MOVE '*ARGV*' TO WS-ENV-KEY
    PERFORM ENV-SET.

*> Register the interop and optional core functions used by step A.
ENV-INIT-STEPA.
    MOVE WS-CURRENT-ENV TO WS-EVAL-ENV
    MOVE 'readline' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE 'time-ms' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE 'string?' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE 'number?' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE 'fn?' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE 'seq' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE 'conj' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE 'meta' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE
    MOVE 'with-meta' TO WS-ENV-KEY
    PERFORM ENV-ADD-NATIVE.
