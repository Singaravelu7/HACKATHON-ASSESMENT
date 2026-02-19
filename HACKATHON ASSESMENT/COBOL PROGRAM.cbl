       IDENTIFICATION DIVISION.
       PROGRAM-ID. ODPROC.
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT OD-FILE ASSIGN TO 'ODFILE'
           ORGANIZATION IS INDEXED
           ACCESS MODE IS SEQUENTIAL
           RECORD KEY IS ACCT-NO
           FILE STATUS IS FS-CODE.

       DATA DIVISION.
       FILE SECTION.
       FD  OD-FILE.
       01  OD-REC.
           05 ACCT-NO        PIC X(10).
           05 ACCT-TYPE      PIC X(1).
           05 BALANCE        PIC 9(7)V99.

       WORKING-STORAGE SECTION.
       01 FS-CODE            PIC X(2) VALUE '00'.
       01 WS-EOF             PIC X VALUE 'N'.
       01 WS-TOTAL-DEBTS     PIC 9(5) VALUE 0.
       01 WS-OD-CASES        PIC 9(5) VALUE 0.
       01 WS-FAILED          PIC 9(5) VALUE 0.
       01 WS-FEES            PIC 9(7)V99 VALUE 0.
       01 WS-DEBIT-AMT       PIC 9(7)V99 VALUE 3000.

       PROCEDURE DIVISION.

           OPEN I-O OD-FILE.
           IF FS-CODE NOT = '00' AND FS-CODE NOT = '97'
               DISPLAY 'ERROR OPENING OD-FILE. STATUS: ' FS-CODE
               STOP RUN
           END-IF.

           PERFORM UNTIL WS-EOF = 'Y'
               READ OD-FILE
                   AT END
                       MOVE 'Y' TO WS-EOF
                   NOT AT END
                       ADD 1 TO WS-TOTAL-DEBTS

                       IF ACCT-TYPE = 'S'
                           IF BALANCE < WS-DEBIT-AMT
                               ADD 1 TO WS-FAILED
                           ELSE
                               SUBTRACT WS-DEBIT-AMT FROM BALANCE
                               REWRITE OD-REC
                           END-IF

                       ELSE
                           IF BALANCE >= WS-DEBIT-AMT
                               SUBTRACT WS-DEBIT-AMT FROM BALANCE
                               REWRITE OD-REC
                           ELSE
                               IF (WS-DEBIT-AMT - BALANCE) <= 10000
                                   ADD 1 TO WS-OD-CASES
                                   ADD 200 TO WS-FEES
                                   COMPUTE BALANCE =
                                           BALANCE - WS-DEBIT-AMT - 200
                                   REWRITE OD-REC
                                   MOVE 3000 TO WS-DEBIT-AMT
                               ELSE
                                   ADD 1 TO WS-FAILED
                               END-IF
                           END-IF
                       END-IF
               END-READ
           END-PERFORM.

           DISPLAY ' '.
           DISPLAY '-------- OVERDRAFT SUMMARY --------'.
           DISPLAY 'TOTAL DEBITS     : ' WS-TOTAL-DEBTS.
           DISPLAY 'OVERDRAFT CASES  : ' WS-OD-CASES.
           DISPLAY 'FAILED DEBITS    : ' WS-FAILED.
           DISPLAY 'OVERDRAFT FEES   : ' WS-FEES.
           DISPLAY '-----------------------------------'.

           CLOSE OD-FILE.
           STOP RUN.
