*> types.cpy - Mal type system (node pool)

*> --- Type code constants ---
01 WS-TYPE-STRING       PIC 99 VALUE 0.
01 WS-TYPE-INT          PIC 99 VALUE 1.
01 WS-TYPE-SYMBOL       PIC 99 VALUE 2.
01 WS-TYPE-LIST         PIC 99 VALUE 3.
01 WS-TYPE-NATIVE       PIC 99 VALUE 4.
01 WS-TYPE-NIL          PIC 99 VALUE 5.
01 WS-TYPE-TRUE         PIC 99 VALUE 6.
01 WS-TYPE-FALSE        PIC 99 VALUE 7.
01 WS-TYPE-FN           PIC 99 VALUE 8.
01 WS-TYPE-ATOM         PIC 99 VALUE 9.
01 WS-TYPE-VECTOR       PIC 99 VALUE 10.
01 WS-TYPE-KEYWORD      PIC 99 VALUE 11.
01 WS-TYPE-MAP          PIC 99 VALUE 12.
01 WS-TYPE-MACRO        PIC 99 VALUE 13.
01 WS-TYPE-ERROR        PIC 99 VALUE 14.
01 WS-TYPE-THROWN       PIC 99 VALUE 15.

*> --- Node pool (the "heap") ---
*> WS-NEXT-FREE defined below starting at 2 (node 1 reserved as scratch)

01 WS-NODE-POOL.
    05 WS-NODE OCCURS 4096 TIMES.
        10 WS-NODE-TYPE         PIC 99.
        10 WS-NODE-VALUE        PIC X(8192).
        10 WS-NODE-CHILDREN REDEFINES WS-NODE-VALUE.
            15 WS-NODE-CHILD OCCURS 2048 TIMES
                             PIC 9(4).
        10 WS-NODE-CHILD-COUNT  PIC 9(4).
        10 WS-NODE-META         PIC 9(4).

*> --- Token array (filled by tokenizer) ---
01 WS-TOKEN-COUNT           PIC 9(4) VALUE 0.
01 WS-TOKEN-POS             PIC 9(4) VALUE 1.

01 WS-TOKENS.
    05 WS-TOKEN OCCURS 1024 TIMES.
        10 WS-TOKEN-VALUE           PIC X(256).

*> --- Result pointer (index of root AST node) ---
01 WS-AST-ROOT          PIC 9(4) VALUE 0.

*> --- Temp variables for reader/printer ---
01 WS-CURRENT-CHAR          PIC X.
01 WS-CHAR-POS              PIC 9(4).
01 WS-TEMP-TOKEN            PIC X(256).
01 WS-TEMP-TOKEN-LEN        PIC 9(4).
01 WS-TOKEN-DONE            PIC X VALUE 'N'.
01 WS-READ-CLOSE-CHAR       PIC X VALUE ')'.
01 WS-READ-COL-TYPE         PIC 99 VALUE 3.
01 WS-READ-MACRO-NAME       PIC X(64).
01 WS-READ-MACRO-STACK-PTR  PIC 9(4) VALUE 0.
01 WS-READ-MACRO-STACK.
    05 WS-READ-MACRO-STK-NAME OCCURS 64 TIMES
        PIC X(64).
01 WS-CURRENT-NODE          PIC 9(4).

*> --- Printer temp variables ---
01 WS-PRINT-POS         PIC 9(4).
01 WS-PRINT-NODE        PIC 9(4).
01 WS-PRINT-CHILD       PIC 9(4).
01 WS-PRINT-CHILD-MAX   PIC 9(4).
01 WS-PRINT-TEMP        PIC X(8192).
01 WS-PRINT-TEMP-LEN    PIC 9(4).
01 WS-PRINT-SAVE        PIC 9(4).
01 WS-PRINT-SRC-IDX     PIC 9(4).
01 WS-PRINT-SRC-LEN     PIC 9(4).
01 WS-PRINT-SRC-CHAR    PIC X.
01 WS-PRINT-OPEN-CHAR   PIC X.
01 WS-PRINT-CLOSE-CHAR  PIC X.
01 WS-PRINT-READABLY    PIC X VALUE 'Y'.

*> --- Read stack (for nested lists) ---
01 WS-READ-STACK-PTR        PIC 9(4) VALUE 0.
01 WS-READ-STACK.
    05 WS-READ-STACK-NODE OCCURS 64 TIMES
        PIC 9(4).
01 WS-READ-CLOSE-STACK.
    05 WS-READ-STACK-CLOSE OCCURS 64 TIMES
        PIC X.
01 WS-READ-TYPE-STACK.
    05 WS-READ-STACK-TYPE OCCURS 64 TIMES
        PIC 99.

*> --- Print stack (for nested lists) ---
01 WS-PRINT-STACK-PTR       PIC 9(4) VALUE 0.
01 WS-PRINT-STACK.
    05 WS-PRINT-STK-ENTRY OCCURS 64 TIMES.
        10 WS-PRINT-STK-NODE        PIC 9(4).
        10 WS-PRINT-STK-CHILD       PIC 9(4).
        10 WS-PRINT-STK-MAX         PIC 9(4).

*> --- Quasiquote work stack ---
01 WS-QQ-NODE              PIC 9(4).
01 WS-QQ-RESULT            PIC 9(4).
01 WS-QQ-IDX               PIC 9(4).
01 WS-QQ-COUNT             PIC 9(4).
01 WS-QQ-ITEM              PIC 9(4).
01 WS-QQ-STACK-PTR         PIC 9(4) VALUE 0.
01 WS-QQ-STACK.
    05 WS-QQ-STK-ENTRY OCCURS 64 TIMES.
        10 WS-QQ-STK-NODE   PIC 9(4).
        10 WS-QQ-STK-RESULT PIC 9(4).
        10 WS-QQ-STK-IDX    PIC 9(4).
        10 WS-QQ-STK-COUNT  PIC 9(4).

*> --- Eval working variables ---
01 WS-EVAL-NODE         PIC 9(4).
01 WS-EVAL-RESULT       PIC 9(4).
01 WS-EVAL-FN-NAME      PIC X(256).
01 WS-EVAL-ARG1         PIC S9(9).
01 WS-EVAL-ARG2         PIC S9(9).
01 WS-EVAL-CALC-RESULT  PIC S9(9).
01 WS-EVAL-DISPLAY      PIC -(9)9.
01 WS-EVAL-CHILD-START  PIC 9(4).
01 WS-EVAL-CHILD-COUNT  PIC 9(4).
01 WS-EVAL-CHILD-NODE   PIC 9(4).
01 WS-EVAL-ENV          PIC 9(4).
01 WS-EVAL-MODE         PIC 99.
01 WS-CALL-BASE-FRAME   PIC 9(4).
01 WS-CALL-DUMMY-NODE   PIC 9(4).
01 WS-CALL-SRC-SLOT     PIC 9(4).
01 WS-MAP-WORK-NODE     PIC 9(4).
01 WS-MAP-KEY-NODE      PIC 9(4).
01 WS-MAP-VALUE-NODE    PIC 9(4).

*> --- Eval stack ---
01 WS-EVAL-STACK-PTR    PIC 9(4) VALUE 0.
01 WS-EVAL-STACK.
    05 WS-EVAL-STK-ENTRY OCCURS 64 TIMES.
        10 WS-EVAL-STK-MODE     PIC 99.
        10 WS-EVAL-STK-NODE     PIC 9(4).
        10 WS-EVAL-STK-ENV      PIC 9(4).
        10 WS-EVAL-STK-CHILD    PIC 9(4).
        10 WS-EVAL-STK-EXTRA    PIC 9(4).
        10 WS-EVAL-STK-MARK     PIC 9(4).
        10 WS-EVAL-STK-ARG OCCURS 32 TIMES.
            15 WS-EVAL-STK-ARG-TP PIC 99.
            15 WS-EVAL-STK-ARG-VL PIC X(8192).

*> --- Atom pool (mutable references) ---
01 WS-ATOM-NEXT-FREE    PIC 9(4) VALUE 1.
01 WS-ATOM-POOL.
    05 WS-ATOM-ENTRY OCCURS 64 TIMES.
        10 WS-ATOM-TYPE     PIC 99.
        10 WS-ATOM-VAL      PIC X(8192).

*> --- String concat working vars ---
01 WS-STR-RESULT        PIC X(8192).
01 WS-STR-POS           PIC 9(4).
01 WS-STR-TEMP          PIC X(8192).
01 WS-STR-TEMP-LEN      PIC 9(4).
01 WS-STR-IDX           PIC 9(4).

*> --- Command-line argument working variables ---
01 WS-CMDLINE-ARG       PIC X(256) VALUE SPACES.
01 WS-CMD-ARG-COUNT     PIC 9(4) VALUE 0.
01 WS-CMD-ARG-INDEX     PIC 9(4) VALUE 0.
01 WS-CURRENT-DATE      PIC X(21).
01 WS-LAST-TIME-MS      PIC 9(9) VALUE 0.

*> --- Environment pool ---
*> Node 1 is reserved as scratch result node -- WS-NEXT-FREE starts at 2
01 WS-NEXT-FREE         PIC 9(4) VALUE 2.
01 WS-PERSIST-NEXT-FREE PIC 9(4) VALUE 4096.
01 WS-SCRATCH           PIC 9(4) VALUE 1.
01 WS-ENV-NEXT-FREE     PIC 9(4) VALUE 1.
01 WS-CURRENT-ENV       PIC 9(4) VALUE 0.
01 WS-NEW-ENV           PIC 9(4).
01 WS-ENV-POOL.
    05 WS-ENV OCCURS 64 TIMES.
        10 WS-ENV-OUTER     PIC 9(4).
        10 WS-ENV-COUNT     PIC 9(4).
        10 WS-ENV-BINDINGS.
            15 WS-ENV-BINDING OCCURS 128 TIMES.
                20 WS-ENV-BIND-KEY  PIC X(64).
                20 WS-ENV-BIND-TYPE PIC 99.
                20 WS-ENV-BIND-VAL  PIC X(8192).

*> --- Env working variables ---
01 WS-ENV-KEY           PIC X(64).
01 WS-ENV-VAL           PIC 9(4).
01 WS-ENV-RESULT        PIC 9(4).
01 WS-ENV-SEARCH        PIC 9(4).
01 WS-ENV-FOUND         PIC X VALUE 'N'.
01 WS-ENV-IDX           PIC 9(4).

*> --- Child access temp variable ---
01 WS-CHILD-TEMP       PIC 9(4).

*> --- Argument buffer (evaluated fn call args, avoids AST mutation) ---
01 WS-ARG-COUNT        PIC 9(4).

*> --- Fn application working variables ---
01 WS-ENV-BIND-LIST     PIC 9(4).
01 WS-ENV-ARG-NODE      PIC 9(4).
