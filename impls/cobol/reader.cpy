*> reader.cpy - Tokenizer and parser

*> ============================================================
*> TOKENIZE - Split WS-INPUT into WS-TOKENS array
*> ============================================================
TOKENIZE.
    MOVE 0 TO WS-TOKEN-COUNT
    MOVE 1 TO WS-CHAR-POS
    PERFORM TOKENIZE-LOOP
        UNTIL WS-CHAR-POS >
            FUNCTION LENGTH(FUNCTION TRIM(WS-INPUT TRAILING))
    MOVE 1 TO WS-TOKEN-POS.

TOKENIZE-LOOP.
    MOVE WS-INPUT(WS-CHAR-POS:1) TO WS-CURRENT-CHAR
    EVALUATE TRUE
        WHEN WS-CURRENT-CHAR = SPACE
            ADD 1 TO WS-CHAR-POS
        WHEN WS-CURRENT-CHAR = X'0A'
            ADD 1 TO WS-CHAR-POS
        WHEN WS-CURRENT-CHAR = X'0D'
            ADD 1 TO WS-CHAR-POS
        WHEN WS-CURRENT-CHAR = X'09'
            ADD 1 TO WS-CHAR-POS
        WHEN WS-CURRENT-CHAR = ','
            ADD 1 TO WS-CHAR-POS
        WHEN WS-CURRENT-CHAR = ';'
            PERFORM TOKEN-COMMENT
        WHEN WS-CURRENT-CHAR = '('
            PERFORM TOKEN-SINGLE-CHAR
        WHEN WS-CURRENT-CHAR = ')'
            PERFORM TOKEN-SINGLE-CHAR
        WHEN WS-CURRENT-CHAR = '['
            PERFORM TOKEN-SINGLE-CHAR
        WHEN WS-CURRENT-CHAR = ']'
            PERFORM TOKEN-SINGLE-CHAR
        WHEN WS-CURRENT-CHAR = '{'
            PERFORM TOKEN-SINGLE-CHAR
        WHEN WS-CURRENT-CHAR = '}'
            PERFORM TOKEN-SINGLE-CHAR
        WHEN WS-CURRENT-CHAR = '@'
            PERFORM TOKEN-SINGLE-CHAR
        WHEN WS-CURRENT-CHAR = X'27'
            PERFORM TOKEN-SINGLE-CHAR
        WHEN WS-CURRENT-CHAR = X'60'
            PERFORM TOKEN-SINGLE-CHAR
        WHEN WS-CURRENT-CHAR = X'5E'
            PERFORM TOKEN-SINGLE-CHAR
        WHEN WS-CURRENT-CHAR = X'7E'
            PERFORM TOKEN-TILDE
        WHEN WS-CURRENT-CHAR = '"'
            PERFORM TOKEN-STRING
        WHEN OTHER
            PERFORM TOKEN-SYMBOL
    END-EVALUATE.

*> Store a single-character token (parens, brackets, braces)
TOKEN-SINGLE-CHAR.
    ADD 1 TO WS-TOKEN-COUNT
    MOVE SPACES TO WS-TOKEN-VALUE(WS-TOKEN-COUNT)
    MOVE WS-CURRENT-CHAR
        TO WS-TOKEN-VALUE(WS-TOKEN-COUNT)
    ADD 1 TO WS-CHAR-POS.

TOKEN-TILDE.
    ADD 1 TO WS-TOKEN-COUNT
    MOVE SPACES TO WS-TOKEN-VALUE(WS-TOKEN-COUNT)
    IF WS-CHAR-POS <
        FUNCTION LENGTH(FUNCTION TRIM(WS-INPUT TRAILING))
        AND WS-INPUT(WS-CHAR-POS + 1:1) = '@'
        MOVE '~@' TO WS-TOKEN-VALUE(WS-TOKEN-COUNT)(1:2)
        ADD 2 TO WS-CHAR-POS
    ELSE
        MOVE '~' TO WS-TOKEN-VALUE(WS-TOKEN-COUNT)
        ADD 1 TO WS-CHAR-POS
    END-IF.

*> Accumulate a multi-character token (symbols, numbers)
TOKEN-SYMBOL.
    MOVE SPACES TO WS-TEMP-TOKEN
    MOVE 0 TO WS-TEMP-TOKEN-LEN
    PERFORM TOKEN-SYMBOL-LOOP
        UNTIL WS-CHAR-POS >
            FUNCTION LENGTH(FUNCTION TRIM(WS-INPUT TRAILING))
        OR WS-CURRENT-CHAR = SPACE
        OR WS-CURRENT-CHAR = X'0A'
        OR WS-CURRENT-CHAR = X'0D'
        OR WS-CURRENT-CHAR = X'09'
        OR WS-CURRENT-CHAR = ','
        OR WS-CURRENT-CHAR = '('
        OR WS-CURRENT-CHAR = ')'
        OR WS-CURRENT-CHAR = '['
        OR WS-CURRENT-CHAR = ']'
        OR WS-CURRENT-CHAR = '{'
        OR WS-CURRENT-CHAR = '}'
        OR WS-CURRENT-CHAR = '@'
        OR WS-CURRENT-CHAR = X'27'
        OR WS-CURRENT-CHAR = X'60'
        OR WS-CURRENT-CHAR = X'5E'
        OR WS-CURRENT-CHAR = X'7E'
    ADD 1 TO WS-TOKEN-COUNT
    MOVE WS-TEMP-TOKEN TO WS-TOKEN-VALUE(WS-TOKEN-COUNT).

TOKEN-SYMBOL-LOOP.
    ADD 1 TO WS-TEMP-TOKEN-LEN
    MOVE WS-CURRENT-CHAR
        TO WS-TEMP-TOKEN(WS-TEMP-TOKEN-LEN:1)
    ADD 1 TO WS-CHAR-POS
    IF WS-CHAR-POS <=
        FUNCTION LENGTH(FUNCTION TRIM(WS-INPUT TRAILING))
        MOVE WS-INPUT(WS-CHAR-POS:1) TO WS-CURRENT-CHAR
    END-IF.

*> Tokenize a double-quoted string (keeps quotes in token)
TOKEN-STRING.
    MOVE SPACES TO WS-TEMP-TOKEN
    MOVE 1 TO WS-TEMP-TOKEN-LEN
    MOVE 'N' TO WS-TOKEN-DONE
    MOVE '"' TO WS-TEMP-TOKEN(1:1)
    ADD 1 TO WS-CHAR-POS
    PERFORM TOKEN-STRING-LOOP
        UNTIL WS-TOKEN-DONE = 'Y'
        OR WS-CHAR-POS >
            FUNCTION LENGTH(FUNCTION TRIM(WS-INPUT TRAILING))
    IF WS-TOKEN-DONE = 'Y'
        ADD 1 TO WS-TOKEN-COUNT
        MOVE WS-TEMP-TOKEN TO WS-TOKEN-VALUE(WS-TOKEN-COUNT)
    ELSE
        DISPLAY "EOF while reading string"
        MOVE 0 TO WS-TOKEN-COUNT
    END-IF.

*> Skip comment text from ; to end of line/input
TOKEN-COMMENT.
    ADD 1 TO WS-CHAR-POS
    PERFORM UNTIL WS-CHAR-POS >
        FUNCTION LENGTH(FUNCTION TRIM(WS-INPUT TRAILING))
        OR WS-INPUT(WS-CHAR-POS:1) = X'0A'
        OR WS-INPUT(WS-CHAR-POS:1) = X'0D'
        ADD 1 TO WS-CHAR-POS
    END-PERFORM.

TOKEN-STRING-LOOP.
    MOVE WS-INPUT(WS-CHAR-POS:1) TO WS-CURRENT-CHAR
    ADD 1 TO WS-CHAR-POS
    *> End on closing quote
    IF WS-CURRENT-CHAR = '"'
        ADD 1 TO WS-TEMP-TOKEN-LEN
        MOVE '"' TO WS-TEMP-TOKEN(WS-TEMP-TOKEN-LEN:1)
        MOVE 'Y' TO WS-TOKEN-DONE
    ELSE IF WS-CURRENT-CHAR = '\'
        *> Escape sequence: peek at next char
        IF WS-CHAR-POS <=
            FUNCTION LENGTH(FUNCTION TRIM(WS-INPUT TRAILING))
            MOVE WS-INPUT(WS-CHAR-POS:1) TO WS-CURRENT-CHAR
            ADD 1 TO WS-CHAR-POS
            ADD 1 TO WS-TEMP-TOKEN-LEN
            IF WS-CURRENT-CHAR = 'n'
                MOVE X'0A'
                    TO WS-TEMP-TOKEN(WS-TEMP-TOKEN-LEN:1)
            ELSE IF WS-CURRENT-CHAR = '\'
                MOVE '\'
                    TO WS-TEMP-TOKEN(WS-TEMP-TOKEN-LEN:1)
            ELSE IF WS-CURRENT-CHAR = '"'
                MOVE '"'
                    TO WS-TEMP-TOKEN(WS-TEMP-TOKEN-LEN:1)
            ELSE
                *> Unknown escape: store as-is
                MOVE WS-CURRENT-CHAR
                    TO WS-TEMP-TOKEN(WS-TEMP-TOKEN-LEN:1)
            END-IF
            END-IF
            END-IF
        END-IF
    ELSE
        ADD 1 TO WS-TEMP-TOKEN-LEN
        MOVE WS-CURRENT-CHAR
            TO WS-TEMP-TOKEN(WS-TEMP-TOKEN-LEN:1)
    END-IF
    END-IF.

*> ============================================================
*> READ-FORM - Parse token at WS-TOKEN-POS into an AST node
*> ============================================================
READ-FORM.
    IF WS-TOKEN-POS > WS-TOKEN-COUNT
        MOVE 0 TO WS-AST-ROOT
    ELSE
        MOVE WS-TOKEN-VALUE(WS-TOKEN-POS)
            TO WS-TEMP-TOKEN
        EVALUATE TRUE
            WHEN WS-TEMP-TOKEN(1:1) = '('
                MOVE ')' TO WS-READ-CLOSE-CHAR
                MOVE WS-TYPE-LIST TO WS-READ-COL-TYPE
                PERFORM READ-LIST
            WHEN WS-TEMP-TOKEN(1:1) = '['
                MOVE ']' TO WS-READ-CLOSE-CHAR
                MOVE WS-TYPE-VECTOR TO WS-READ-COL-TYPE
                PERFORM READ-LIST
            WHEN WS-TEMP-TOKEN(1:1) = '{'
                MOVE '}' TO WS-READ-CLOSE-CHAR
                MOVE WS-TYPE-MAP TO WS-READ-COL-TYPE
                PERFORM READ-LIST
            WHEN FUNCTION TRIM(WS-TEMP-TOKEN) = '@'
                MOVE 'deref' TO WS-ENV-KEY
                PERFORM READ-WRAP-MACRO
            WHEN WS-TEMP-TOKEN(1:1) = X'27'
                MOVE 'quote' TO WS-ENV-KEY
                PERFORM READ-WRAP-MACRO
            WHEN WS-TEMP-TOKEN(1:1) = X'60'
                MOVE 'quasiquote' TO WS-ENV-KEY
                PERFORM READ-WRAP-MACRO
            WHEN WS-TEMP-TOKEN(1:2) = '~@'
                MOVE 'splice-unquote' TO WS-ENV-KEY
                PERFORM READ-WRAP-MACRO
            WHEN WS-TEMP-TOKEN(1:1) = X'7E'
                MOVE 'unquote' TO WS-ENV-KEY
                PERFORM READ-WRAP-MACRO
            WHEN WS-TEMP-TOKEN(1:1) = X'5E'
                PERFORM READ-WITH-META-MACRO
            WHEN OTHER
                PERFORM READ-ATOM
        END-EVALUATE
    END-IF.

*> ============================================================
*> READ-ATOM - Create a leaf node (integer or symbol)
*> ============================================================
READ-ATOM.
    MOVE WS-NEXT-FREE TO WS-CURRENT-NODE
    ADD 1 TO WS-NEXT-FREE
    MOVE SPACES TO WS-NODE-VALUE(WS-CURRENT-NODE)
    MOVE FUNCTION TRIM(WS-TOKEN-VALUE(WS-TOKEN-POS))
        TO WS-NODE-VALUE(WS-CURRENT-NODE)
    MOVE 0 TO WS-NODE-CHILD-COUNT(WS-CURRENT-NODE)
    *> Determine type: if first char is digit or minus
    *> followed by digit, it's an integer
    MOVE WS-NODE-VALUE(WS-CURRENT-NODE)(1:1)
        TO WS-CURRENT-CHAR
    IF WS-CURRENT-CHAR IS NUMERIC
        MOVE WS-TYPE-INT
            TO WS-NODE-TYPE(WS-CURRENT-NODE)
    ELSE IF WS-NODE-VALUE(WS-CURRENT-NODE)(1:1) = '"'
        *> String literal: strip surrounding quotes
        MOVE FUNCTION TRIM(
           WS-NODE-VALUE(WS-CURRENT-NODE))
           TO WS-TEMP-TOKEN
        MOVE FUNCTION LENGTH(
           FUNCTION TRIM(WS-TEMP-TOKEN))
           TO WS-TEMP-TOKEN-LEN
        IF WS-TEMP-TOKEN-LEN > 2
            MOVE WS-TEMP-TOKEN(2:WS-TEMP-TOKEN-LEN - 2)
                TO WS-NODE-VALUE(WS-CURRENT-NODE)
        ELSE
            MOVE SPACES
                TO WS-NODE-VALUE(WS-CURRENT-NODE)
        END-IF
        MOVE WS-TYPE-STRING
            TO WS-NODE-TYPE(WS-CURRENT-NODE)
    ELSE
        IF FUNCTION TRIM(
           WS-NODE-VALUE(WS-CURRENT-NODE))
           = 'nil'
            MOVE WS-TYPE-NIL
                TO WS-NODE-TYPE(WS-CURRENT-NODE)
        ELSE
            IF FUNCTION TRIM(
               WS-NODE-VALUE(WS-CURRENT-NODE))
               = 'true'
                MOVE WS-TYPE-TRUE
                    TO WS-NODE-TYPE(WS-CURRENT-NODE)
            ELSE
                IF FUNCTION TRIM(
                   WS-NODE-VALUE(WS-CURRENT-NODE))
                   = 'false'
                    MOVE WS-TYPE-FALSE
                        TO WS-NODE-TYPE(WS-CURRENT-NODE)
                ELSE
                    IF WS-CURRENT-CHAR = '-'
                        AND WS-NODE-VALUE(
                        WS-CURRENT-NODE)(2:1) IS NUMERIC
                        MOVE WS-TYPE-INT
                            TO WS-NODE-TYPE(WS-CURRENT-NODE)
                    ELSE IF WS-CURRENT-CHAR = ':'
                        MOVE WS-TYPE-KEYWORD
                            TO WS-NODE-TYPE(WS-CURRENT-NODE)
                        MOVE FUNCTION TRIM(
                            WS-NODE-VALUE(WS-CURRENT-NODE))
                            TO WS-TEMP-TOKEN
                        MOVE FUNCTION LENGTH(
                            FUNCTION TRIM(WS-TEMP-TOKEN))
                            TO WS-TEMP-TOKEN-LEN
                        IF WS-TEMP-TOKEN-LEN > 1
                            MOVE WS-TEMP-TOKEN(2:WS-TEMP-TOKEN-LEN - 1)
                                TO WS-NODE-VALUE(WS-CURRENT-NODE)
                        ELSE
                            MOVE SPACES
                                TO WS-NODE-VALUE(WS-CURRENT-NODE)
                        END-IF
                    ELSE
                        MOVE WS-TYPE-SYMBOL
                            TO WS-NODE-TYPE(WS-CURRENT-NODE)
                    END-IF
                    END-IF
                END-IF
            END-IF
        END-IF
    END-IF
    END-IF
    MOVE WS-CURRENT-NODE TO WS-AST-ROOT
    ADD 1 TO WS-TOKEN-POS.

*> ============================================================
*> READ-LIST - Parse tokens between ( and ) into a list node
*> Uses iterative approach (no recursion needed for flat lists,
*> nested lists will need the stack -- added next)
*> ============================================================
READ-LIST.
    ADD 1 TO WS-TOKEN-POS
    MOVE WS-NEXT-FREE TO WS-CURRENT-NODE
    ADD 1 TO WS-NEXT-FREE
    MOVE WS-READ-COL-TYPE TO WS-NODE-TYPE(WS-CURRENT-NODE)
    MOVE SPACES TO WS-NODE-VALUE(WS-CURRENT-NODE)
    MOVE 0 TO WS-NODE-CHILD-COUNT(WS-CURRENT-NODE)
    MOVE 0 TO WS-NODE-META(WS-CURRENT-NODE)
    PERFORM READ-LIST-ITEMS
        UNTIL WS-TOKEN-POS > WS-TOKEN-COUNT
            OR WS-TOKEN-VALUE(WS-TOKEN-POS)(1:1)
                = WS-READ-CLOSE-CHAR
    IF WS-TOKEN-POS > WS-TOKEN-COUNT
        DISPLAY "unbalanced list: EOF"
        MOVE 0 TO WS-AST-ROOT
    ELSE
        ADD 1 TO WS-TOKEN-POS
        MOVE WS-CURRENT-NODE TO WS-AST-ROOT
    END-IF.

READ-LIST-ITEMS.
    *> Push current list node onto stack
    ADD 1 TO WS-READ-STACK-PTR
    MOVE WS-CURRENT-NODE
        TO WS-READ-STACK-NODE(WS-READ-STACK-PTR)
    MOVE WS-READ-CLOSE-CHAR
        TO WS-READ-STACK-CLOSE(WS-READ-STACK-PTR)
    MOVE WS-READ-COL-TYPE
        TO WS-READ-STACK-TYPE(WS-READ-STACK-PTR)
    PERFORM READ-FORM
    *> Pop and restore list node
    MOVE WS-READ-STACK-NODE(WS-READ-STACK-PTR)
        TO WS-CURRENT-NODE
    MOVE WS-READ-STACK-CLOSE(WS-READ-STACK-PTR)
        TO WS-READ-CLOSE-CHAR
    MOVE WS-READ-STACK-TYPE(WS-READ-STACK-PTR)
        TO WS-READ-COL-TYPE
    SUBTRACT 1 FROM WS-READ-STACK-PTR
    *> Store child node index directly in list node
    ADD 1 TO WS-NODE-CHILD-COUNT(WS-CURRENT-NODE)
    MOVE WS-AST-ROOT
        TO WS-NODE-CHILD(WS-CURRENT-NODE,
           WS-NODE-CHILD-COUNT(WS-CURRENT-NODE)).

*> ============================================================
*> READ-WRAP-MACRO - Expand macro token into (<name> form)
*> ============================================================
READ-WRAP-MACRO.
    *> Skip the macro token
    ADD 1 TO WS-TOKEN-POS
    ADD 1 TO WS-READ-MACRO-STACK-PTR
    MOVE WS-ENV-KEY
        TO WS-READ-MACRO-STK-NAME(WS-READ-MACRO-STACK-PTR)
    *> Read the next form
    PERFORM READ-FORM
    *> Build (<macro-name> <form>) list node
    MOVE WS-AST-ROOT TO WS-CHILD-TEMP
    *> Create macro symbol node
    MOVE WS-NEXT-FREE TO WS-CURRENT-NODE
    ADD 1 TO WS-NEXT-FREE
    MOVE WS-TYPE-SYMBOL TO WS-NODE-TYPE(WS-CURRENT-NODE)
    MOVE SPACES TO WS-NODE-VALUE(WS-CURRENT-NODE)
    MOVE WS-READ-MACRO-STK-NAME(WS-READ-MACRO-STACK-PTR)
        TO WS-NODE-VALUE(WS-CURRENT-NODE)
    MOVE 0 TO WS-NODE-CHILD-COUNT(WS-CURRENT-NODE)
    MOVE 0 TO WS-NODE-META(WS-CURRENT-NODE)
    MOVE WS-CURRENT-NODE TO WS-PRINT-SAVE
    *> Create list node (<macro-name> <form>)
    MOVE WS-NEXT-FREE TO WS-CURRENT-NODE
    ADD 1 TO WS-NEXT-FREE
    MOVE WS-TYPE-LIST TO WS-NODE-TYPE(WS-CURRENT-NODE)
    MOVE SPACES TO WS-NODE-VALUE(WS-CURRENT-NODE)
    MOVE 2 TO WS-NODE-CHILD-COUNT(WS-CURRENT-NODE)
    MOVE 0 TO WS-NODE-META(WS-CURRENT-NODE)
    MOVE WS-PRINT-SAVE TO WS-NODE-CHILD(WS-CURRENT-NODE, 1)
    MOVE WS-CHILD-TEMP TO WS-NODE-CHILD(WS-CURRENT-NODE, 2)
    SUBTRACT 1 FROM WS-READ-MACRO-STACK-PTR
    MOVE WS-CURRENT-NODE TO WS-AST-ROOT.

*> ============================================================
*> READ-WITH-META-MACRO - Expand ^meta form to
*>                        (with-meta form meta)
*> ============================================================
READ-WITH-META-MACRO.
    ADD 1 TO WS-TOKEN-POS
    PERFORM READ-FORM
    MOVE WS-AST-ROOT TO WS-PRINT-SAVE
    PERFORM READ-FORM
    MOVE WS-AST-ROOT TO WS-CHILD-TEMP
    MOVE WS-NEXT-FREE TO WS-CURRENT-NODE
    ADD 1 TO WS-NEXT-FREE
    MOVE WS-TYPE-SYMBOL TO WS-NODE-TYPE(WS-CURRENT-NODE)
    MOVE SPACES TO WS-NODE-VALUE(WS-CURRENT-NODE)
    MOVE 'with-meta' TO WS-NODE-VALUE(WS-CURRENT-NODE)
    MOVE 0 TO WS-NODE-CHILD-COUNT(WS-CURRENT-NODE)
    MOVE 0 TO WS-NODE-META(WS-CURRENT-NODE)
    MOVE WS-CURRENT-NODE TO WS-EVAL-RESULT
    MOVE WS-NEXT-FREE TO WS-CURRENT-NODE
    ADD 1 TO WS-NEXT-FREE
    MOVE WS-TYPE-LIST TO WS-NODE-TYPE(WS-CURRENT-NODE)
    MOVE SPACES TO WS-NODE-VALUE(WS-CURRENT-NODE)
    MOVE 3 TO WS-NODE-CHILD-COUNT(WS-CURRENT-NODE)
    MOVE 0 TO WS-NODE-META(WS-CURRENT-NODE)
    MOVE WS-EVAL-RESULT TO WS-NODE-CHILD(WS-CURRENT-NODE, 1)
    MOVE WS-CHILD-TEMP TO WS-NODE-CHILD(WS-CURRENT-NODE, 2)
    MOVE WS-PRINT-SAVE TO WS-NODE-CHILD(WS-CURRENT-NODE, 3)
    MOVE WS-CURRENT-NODE TO WS-AST-ROOT.
