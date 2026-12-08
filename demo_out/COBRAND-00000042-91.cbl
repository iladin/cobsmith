       IDENTIFICATION DIVISION.
       PROGRAM-ID. COBRAND-00000042-91.
       AUTHOR. cobsmith.
      *> cobsmith seed=42
       DATA DIVISION.
       WORKING-STORAGE SECTION.
            01 WS-NUM-AZJ32 PIC S9(7) VALUE -9756883.
            01 WS-NUM-UPB4 PIC S999999V9 VALUE -580358.8.
            01 WS-NUM-YTP29 PIC 99 VALUE 95.
            01 WS-CTR-TJZ75 PIC 9(5) VALUE 0.
            01 WS-CTR-JWL15 PIC 9(5) VALUE 0.
            01 WS-CTR-LJG86 PIC 9(5) VALUE 0.
            01 WS-CTR-PVZ20 PIC 9(5) VALUE 0.
            01 WS-CTR-EGP86 PIC 9(5) VALUE 0.
            01 WS-CTR-PTQ21 PIC 9(5) VALUE 0.
            01 WS-CTR-ZZT78 PIC 9(5) VALUE 0.
            01 WS-CTR-GCH93 PIC 9(5) VALUE 0.
            01 WS-CTR-HYR83 PIC 9(5) VALUE 0.
            01 WS-TXT-LJE28 PIC X(20) VALUE "VALUE".
            01 WS-TXT-LDC49 PIC X(5) VALUE "ITEM".
            01 WS-TXT-MMV34 PIC X(20) VALUE "SUM".
            01 WS-GRP-HKC30.
               05 WS-ARR-VMU25-ITEM PIC 9(5)V99 OCCURS 4 TIMES.
            01 WS-SUB-YCB85 PIC 9(3) VALUE 0.
            01 WS-GRP-TZH21.
               05 WS-ARR-JYX83-ITEM PIC 9(4)V99 OCCURS 10 TIMES.
            01 WS-SUB-CVW22 PIC 9(3) VALUE 0.
       PROCEDURE DIVISION.
            COMPUTE WS-NUM-YTP29 = ((WS-NUM-AZJ32 + 4386) - WS-NUM-UPB4
                    * WS-NUM-YTP29).
            PERFORM UNTIL WS-CTR-TJZ75 > 8
                DISPLAY WS-NUM-UPB4 0
                MOVE 7082668 TO WS-NUM-AZJ32
                DISPLAY 994 1
                ADD 1 TO WS-CTR-TJZ75
            END-PERFORM
            PERFORM UNTIL WS-CTR-JWL15 > 6
                DIVIDE WS-NUM-YTP29 BY 65 GIVING WS-NUM-YTP29 REMAINDER
                        WS-NUM-YTP29
                COMPUTE WS-NUM-YTP29 = 9 - (WS-NUM-YTP29 + 245)
                ADD 1 TO WS-CTR-JWL15
            END-PERFORM
            MOVE WS-TXT-MMV34 TO WS-TXT-LJE28.
            MOVE "CODE" TO WS-TXT-MMV34.
            IF WS-CTR-JWL15 <= 6118
                IF WS-NUM-AZJ32 < 3 AND WS-TXT-LJE28 IS EQUAL TO "TOTAL"
                    MULTIPLY WS-NUM-YTP29 BY WS-NUM-YTP29
                    IF WS-CTR-TJZ75 IS EQUAL TO 1 OR WS-TXT-MMV34 IS
                            EQUAL TO "HEADER"
                        SUBTRACT WS-CTR-TJZ75 FROM WS-NUM-UPB4
                    END-IF
                    MOVE WS-CTR-JWL15 TO WS-NUM-YTP29
                END-IF
                MOVE "NAME" TO WS-TXT-LJE28
                IF WS-TXT-LDC49 = "PARTS"
                    COMPUTE WS-NUM-UPB4 = WS-NUM-AZJ32 / 8
                    MOVE "PAYMENT" TO WS-TXT-LJE28
                END-IF
            END-IF
            PERFORM VARYING WS-SUB-YCB85 FROM 1 BY 2 UNTIL WS-SUB-YCB85
                    > 4
                MOVE "RATE" TO WS-TXT-LDC49
                PERFORM UNTIL WS-CTR-LJG86 > 7
                    COMPUTE WS-NUM-UPB4 = WS-CTR-TJZ75
                    ADD 1 TO WS-CTR-LJG86
                END-PERFORM
                COMPUTE WS-NUM-AZJ32 = WS-CTR-JWL15
            END-PERFORM
            MOVE "REPORT" TO WS-TXT-MMV34.
            MOVE "FLAG" TO WS-TXT-LDC49.
            PERFORM P02-LOGIC.
            INSPECT WS-TXT-MMV34 TALLYING WS-NUM-AZJ32 FOR ALL "3".
            MOVE "RUN" TO WS-TXT-LJE28.
        P01-LOGIC.
            COMPUTE WS-NUM-UPB4 = WS-NUM-YTP29 * (1 * WS-NUM-YTP29).
            COMPUTE WS-NUM-AZJ32 = WS-CTR-LJG86 + 5 / 921.
            MOVE "PAYMENT" TO WS-TXT-LJE28.
            PERFORM UNTIL WS-CTR-PVZ20 > 5
                DIVIDE WS-CTR-LJG86 BY 4066 GIVING WS-NUM-UPB4
                ADD 1 TO WS-CTR-PVZ20
            END-PERFORM
            MOVE -3731818 TO WS-NUM-AZJ32.
            DISPLAY "AMOUNT" WS-CTR-TJZ75.
            COMPUTE WS-NUM-AZJ32 = 961 / 75 * WS-NUM-YTP29 + 446.
            PERFORM VARYING WS-SUB-YCB85 FROM 1 BY 1 UNTIL WS-SUB-YCB85
                    > 4
                PERFORM P03-LOGIC
            END-PERFORM
        *> smoke test
            STRING WS-TXT-MMV34 DELIMITED BY SIZE
                   "LINE" DELIMITED BY SIZE
                   INTO WS-TXT-MMV34
            END-STRING
            DISPLAY WS-CTR-LJG86 4.
            STRING WS-TXT-LDC49 DELIMITED BY SIZE
                   "COUNT" DELIMITED BY SIZE
                   INTO WS-TXT-LDC49
            END-STRING
            PERFORM UNTIL WS-CTR-EGP86 > 8
                MULTIPLY WS-NUM-AZJ32 BY WS-CTR-LJG86 GIVING WS-NUM-UPB4
                IF WS-TXT-LJE28 IS NOT EQUAL TO "FIELD" OR WS-TXT-LJE28
                        = "CUSTOMER"
                    DIVIDE WS-NUM-UPB4 BY 9432 GIVING WS-NUM-UPB4
                END-IF
                IF WS-TXT-LJE28 = "FLAG" OR WS-TXT-LDC49 IS NOT EQUAL TO
                        "CODE"
                    PERFORM VARYING WS-SUB-CVW22 FROM 1 BY 1 UNTIL
                            WS-SUB-CVW22 > 10
                        PERFORM UNTIL WS-CTR-PTQ21 > 9
                            COMPUTE WS-NUM-AZJ32 = (WS-CTR-JWL15 / 35 *
                                    WS-ARR-JYX83-ITEM(WS-SUB-CVW22) +
                                    WS-NUM-YTP29)
                            IF WS-CTR-EGP86 IS LESS THAN
                                    WS-ARR-JYX83-ITEM(WS-SUB-CVW22)
                                PERFORM P02-LOGIC
                                PERFORM VARYING WS-SUB-YCB85 FROM 1 BY 1
                                        UNTIL WS-SUB-YCB85 > 4
                                    MOVE WS-TXT-LDC49 TO WS-TXT-LDC49
                                END-PERFORM
                                PERFORM UNTIL WS-CTR-ZZT78 > 5
                                    MOVE WS-CTR-PVZ20 TO WS-NUM-UPB4
                                    MOVE 92 TO WS-NUM-YTP29
                                    ADD 1 TO WS-CTR-ZZT78
                                END-PERFORM
                                ELSE
                                MOVE "COUNT" TO WS-TXT-MMV34
                                PERFORM VARYING WS-SUB-YCB85 FROM 1 BY 1
                                        UNTIL WS-SUB-YCB85 > 4
                                    MOVE WS-CTR-JWL15 TO WS-NUM-UPB4
                                END-PERFORM
                            END-IF
                            ADD 1 TO WS-CTR-PTQ21
                        END-PERFORM
                    END-PERFORM
                END-IF
                ADD 1 TO WS-CTR-EGP86
            END-PERFORM.
        P02-LOGIC.
            COMPUTE WS-NUM-UPB4 = (WS-NUM-UPB4 / 6) / 26.
            SUBTRACT WS-NUM-UPB4 FROM WS-NUM-AZJ32.
            DISPLAY "ACCOUNT".
        P03-LOGIC.
            MULTIPLY WS-NUM-UPB4 BY WS-NUM-UPB4.
            ADD WS-CTR-TJZ75 WS-CTR-ZZT78 TO WS-NUM-AZJ32.
            PERFORM VARYING WS-SUB-YCB85 FROM 1 BY 1 UNTIL WS-SUB-YCB85
                    > 4
                IF WS-NUM-UPB4 IS GREATER THAN
                        WS-ARR-VMU25-ITEM(WS-SUB-YCB85)
                    IF WS-CTR-EGP86 >= 630
                        IF WS-CTR-ZZT78 = WS-NUM-UPB4
                            DIVIDE WS-CTR-PVZ20 BY 8 GIVING WS-NUM-UPB4
                                    REMAINDER WS-NUM-AZJ32
                        END-IF
                    END-IF
                    ELSE
                    PERFORM VARYING WS-SUB-CVW22 FROM 1 BY 2 UNTIL
                            WS-SUB-CVW22 > 10
                        PERFORM UNTIL WS-CTR-GCH93 > 8
                            PERFORM UNTIL WS-CTR-HYR83 > 9
                                MOVE WS-CTR-TJZ75 TO WS-NUM-AZJ32
                                ADD 1 TO WS-CTR-HYR83
                            END-PERFORM
                            ADD 1 TO WS-CTR-GCH93
                        END-PERFORM
                    END-PERFORM
                END-IF
            END-PERFORM.
            STOP RUN.
