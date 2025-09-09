IDENTIFICATION DIVISION.
       PROGRAM-ID. INCOLLEGE.
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT INPUT-FILE ASSIGN TO "InCollege-Input.txt"
           ORGANIZATION IS LINE SEQUENTIAL.
           SELECT OUTPUT-FILE ASSIGN TO "InCollege-Output.txt"
           ORGANIZATION IS LINE SEQUENTIAL.
           SELECT ACCOUNTS-FILE ASSIGN TO "accounts.dat"
           ORGANIZATION IS LINE SEQUENTIAL.
       
       DATA DIVISION.
       FILE SECTION.
       FD INPUT-FILE.
       01 INPUT-VALUE PIC X(80).
       FD OUTPUT-FILE.
       01 OUTPUT-VALUE PIC X(80).
       FD ACCOUNTS-FILE.
       01 ACC-DETAILS.
          05 ACC-USERNAME PIC X(20).
          05 ACC-PASSWORD PIC X(12).
       WORKING-STORAGE SECTION.
       01 WS-STORED-ACCOUNTS.
          05 WS-ACCOUNT OCCURS 5 TIMES.
             10 WS-USERNAME PIC X(20).
             10 WS-PASSWORD PIC X(12).
       01 WS-COUNTERS.
          05 WS-NUM-ACCOUNT PIC 9(2) VALUE 0.
          05 WS-DIGIT-COUNT PIC 9(2) VALUE 0.
          05 WS-CHAR-COUNT PIC 9(2) VALUE 0.
          05 WS-UPPER-COUNT PIC 9(2) VALUE 0.

          05 WS-SPECIAL-COUNT PIC 9(2) VALUE 0.
       
       01 WS-USER-INPUT.
          05 WS-MENU PIC X(2).
          05 WS-INPUT-USERNAME PIC X(20).
          05 WS-INPUT-PASSWORD PIC X(12).
       
       01 WS-TEMP-VARS.
          05 WS-CHAR PIC X.
          05 WS-INDEX PIC 9(2).
          05 WS-PASSWORD-LEN PIC 9(2).
       
       01 WS-FLAGS.
          05 WS-EOF-FLAG PIC X VALUE 'N'.
          05 WS-ACCOUNT-EXISTS PIC X VALUE 'N'.
          05 WS-VALID-PASSWORD PIC X VALUE 'N'.
       01 WS-MESSAGES.
          05 WS-WELCOME-MSG PIC X(30) VALUE "Welcome to InCollege!".
          05 WS-CHOICE1 PIC X(20) VALUE "1. Log In".
          05 WS-CHOICE2 PIC X(25) VALUE "2. Create New Account".
          05 WS-PROMPT-CHOICE PIC X(20) VALUE "Enter your choice: ".
          05 WS-PROMPT-USERNAME PIC X(25) VALUE "Please enter username: ".
          05 WS-PROMPT-PASSWORD PIC X(25) VALUE "Please enter password: ".
          05 WS-SUCCESS-MSG PIC X(40) VALUE "Account successfully created!".
          05 WS-LIMIT-MSG1 PIC X(50) VALUE "All permitted accounts have been created,".
          05 WS-LIMIT-MSG2 PIC X(22) VALUE "please come back later".
          05 WS-EXISTS-MSG PIC X(30) VALUE "Username already exists!".
          05 WS-INVALID-PWD-MSG PIC X(40) VALUE 
             "Password does not meet requirements!".
          05 WS-PWD-REQ-MSG1 PIC X(40) VALUE 
             "Password must be 8-12 characters,".
          05 WS-PASS-REQ-MSG2 PIC X(40) VALUE 
             "contain 1 uppercase, 1 digit,".
          05 WS-PASS-REQ-MSG3 PIC X(30) VALUE 
             "and 1 special character.".
 
       PROCEDURE DIVISION.
       MAIN-PROGRAM.
           PERFORM INITIALIZATION
           PERFORM MAIN-LOOP UNTIL WS-EOF-FLAG = 'Y'
           PERFORM CLEANUP
           STOP RUN.
       
       INITIALIZATION.
           OPEN INPUT INPUT-FILE
           OPEN OUTPUT OUTPUT-FILE
           PERFORM GET-EXISTING-ACCOUNTS
           PERFORM DISPLAY-WELCOME.
       
       GET-EXISTING-ACCOUNTS.
           OPEN INPUT ACCOUNTS-FILE
           MOVE 0 TO WS-NUM-ACCOUNT
           PERFORM UNTIL WS-EOF-FLAG = 'Y' OR WS-NUM-ACCOUNT = 5
               READ ACCOUNTS-FILE
                   AT END MOVE 'Y' TO WS-EOF-FLAG
                   NOT AT END
                       ADD 1 TO WS-NUM-ACCOUNT
                       MOVE ACC-USERNAME TO 
                           WS-USERNAME(WS-NUM-ACCOUNT)
                       MOVE ACC-PASSWORD TO 
                           WS-PASSWORD(WS-NUM-ACCOUNT)
               END-READ
           END-PERFORM
           CLOSE ACCOUNTS-FILE
           MOVE 'N' TO WS-EOF-FLAG.
       
       DISPLAY-WELCOME.
           MOVE WS-WELCOME-MSG TO OUTPUT-VALUE
           WRITE OUTPUT-VALUE
           DISPLAY WS-WELCOME-MSG
           MOVE WS-CHOICE1 TO OUTPUT-VALUE
           WRITE OUTPUT-VALUE
           DISPLAY WS-CHOICE1
           
           MOVE WS-CHOICE2 TO OUTPUT-VALUE
           WRITE OUTPUT-VALUE
           DISPLAY WS-CHOICE2
           MOVE WS-PROMPT-CHOICE TO OUTPUT-VALUE
           WRITE OUTPUT-VALUE
           DISPLAY WS-PROMPT-CHOICE.
       
       MAIN-LOOP.
           READ INPUT-FILE INTO WS-MENU
               AT END MOVE 'Y' TO WS-EOF-FLAG
               NOT AT END
                   IF WS-MENU = "2" OR WS-MENU = "2 "
                       PERFORM CREATE-ACCOUNT-PROCESS
                   ELSE
                       IF WS-MENU = "1" OR WS-MENU = "1 "
                           DISPLAY "Login functionality not implemented yet"
                           MOVE "Login functionality not implemented yet"
                               TO OUTPUT-VALUE
                           WRITE OUTPUT-VALUE
                       ELSE
                           DISPLAY "Invalid choice"
                           MOVE "Invalid choice" TO OUTPUT-VALUE
                           WRITE OUTPUT-VALUE
                       END-IF
                   END-IF
           END-READ.
       CREATE-ACCOUNT-PROCESS.
           IF WS-NUM-ACCOUNT >= 5
               MOVE WS-LIMIT-MSG1 TO OUTPUT-VALUE
               WRITE OUTPUT-VALUE
               DISPLAY WS-LIMIT-MSG1
               MOVE WS-LIMIT-MSG2 TO OUTPUT-VALUE
               WRITE OUTPUT-VALUE
               DISPLAY WS-LIMIT-MSG2
           ELSE
               PERFORM GET-USERNAME
               PERFORM GET-PASSWORD
               IF WS-ACCOUNT-EXISTS = 'N' AND WS-VALID-PASSWORD = 'Y'
                   PERFORM SAVE-USER-ACCOUNT
               END-IF
           END-IF.
       
       GET-USERNAME.
           MOVE WS-PROMPT-USERNAME TO OUTPUT-VALUE
           WRITE OUTPUT-VALUE
           DISPLAY WS-PROMPT-USERNAME
           
           READ INPUT-FILE INTO WS-INPUT-USERNAME
               AT END MOVE 'Y' TO WS-EOF-FLAG
               NOT AT END
                   PERFORM CHECK-EXISTING-USERNAME
           END-READ.
       
       CHECK-EXISTING-USERNAME.
           MOVE 'N' TO WS-ACCOUNT-EXISTS
           PERFORM VARYING WS-INDEX FROM 1 BY 1 
               UNTIL WS-INDEX > WS-NUM-ACCOUNT 
               OR WS-ACCOUNT-EXISTS = 'Y'
               IF WS-INPUT-USERNAME = WS-USERNAME(WS-INDEX)
                   MOVE 'Y' TO WS-ACCOUNT-EXISTS
                   MOVE WS-EXISTS-MSG TO OUTPUT-VALUE
                   WRITE OUTPUT-VALUE
                   DISPLAY WS-EXISTS-MSG
               END-IF
           END-PERFORM.
       
       GET-PASSWORD.
           IF WS-ACCOUNT-EXISTS = 'N'
               MOVE WS-PROMPT-PASSWORD TO OUTPUT-VALUE
               WRITE OUTPUT-VALUE
               DISPLAY WS-PROMPT-PASSWORD
               READ INPUT-FILE INTO WS-INPUT-PASSWORD
                   AT END MOVE 'Y' TO WS-EOF-FLAG
                   NOT AT END
                       PERFORM VALIDATE-PASSWORD
               END-READ
           END-IF.
       
       VALIDATE-PASSWORD.
           MOVE 0 TO WS-CHAR-COUNT
           MOVE 0 TO WS-UPPER-COUNT
           MOVE 0 TO WS-DIGIT-COUNT
           MOVE 0 TO WS-SPECIAL-COUNT
           INSPECT WS-INPUT-PASSWORD TALLYING WS-CHAR-COUNT FOR CHARACTERS
           PERFORM VARYING WS-INDEX FROM 1 BY 1 
               UNTIL WS-INDEX > WS-CHAR-COUNT
               MOVE WS-INPUT-PASSWORD(WS-INDEX:1) TO WS-CHAR
               IF WS-CHAR >= 'A' AND WS-CHAR <= 'Z'
                   ADD 1 TO WS-UPPER-COUNT
               END-IF
               IF WS-CHAR >= '0' AND WS-CHAR <= '9'
                   ADD 1 TO WS-DIGIT-COUNT
               END-IF
               IF WS-CHAR = '!' OR WS-CHAR = '@' OR WS-CHAR = '#' OR
                  WS-CHAR = '$' OR WS-CHAR = '%' OR WS-CHAR = '^' OR
                  WS-CHAR = '&' OR WS-CHAR = '*' OR WS-CHAR = '(' OR
                  WS-CHAR = ')' OR WS-CHAR = '-' OR WS-CHAR = '_' OR
                  WS-CHAR = '=' OR WS-CHAR = '+' OR WS-CHAR = '[' OR
                  WS-CHAR = ']' OR WS-CHAR = '{' OR WS-CHAR = '}' OR
                  WS-CHAR = '|' OR WS-CHAR = '\' OR WS-CHAR = ':' OR
                  WS-CHAR = ';' OR WS-CHAR = '"' OR WS-CHAR = '''' OR
                  WS-CHAR = '<' OR WS-CHAR = '>' OR WS-CHAR = ',' OR
                  WS-CHAR = '.' OR WS-CHAR = '?' OR WS-CHAR = '/' OR
                  WS-CHAR = '~' OR WS-CHAR = '`'
                   ADD 1 TO WS-SPECIAL-COUNT
               END-IF
           END-PERFORM
           
           IF WS-CHAR-COUNT >= 8 AND WS-CHAR-COUNT <= 12 AND
              WS-UPPER-COUNT >= 1 AND WS-DIGIT-COUNT >= 1 AND
              WS-SPECIAL-COUNT >= 1
               MOVE 'Y' TO WS-VALID-PASSWORD
           ELSE
               MOVE 'N' TO WS-VALID-PASSWORD
               MOVE WS-INVALID-PWD-MSG TO OUTPUT-VALUE
               WRITE OUTPUT-VALUE
               DISPLAY WS-INVALID-PWD-MSG
               MOVE WS-PWD-REQ-MSG1 TO OUTPUT-VALUE
               WRITE OUTPUT-VALUE
               DISPLAY WS-PWD-REQ-MSG1
               MOVE WS-PASS-REQ-MSG2 TO OUTPUT-VALUE
               WRITE OUTPUT-VALUE
               DISPLAY WS-PASS-REQ-MSG2
               MOVE WS-PASS-REQ-MSG3 TO OUTPUT-VALUE
               WRITE OUTPUT-VALUE
               DISPLAY WS-PASS-REQ-MSG3
           END-IF.
       
       SAVE-USER-ACCOUNT.
           ADD 1 TO WS-NUM-ACCOUNT
           MOVE WS-INPUT-USERNAME TO WS-USERNAME(WS-NUM-ACCOUNT)
           MOVE WS-INPUT-PASSWORD TO WS-PASSWORD(WS-NUM-ACCOUNT)
           
           OPEN OUTPUT ACCOUNTS-FILE
           PERFORM VARYING WS-INDEX FROM 1 BY 1 
               UNTIL WS-INDEX > WS-NUM-ACCOUNT
               MOVE WS-USERNAME(WS-INDEX) TO ACC-USERNAME
               MOVE WS-PASSWORD(WS-INDEX) TO ACC-PASSWORD
               WRITE ACC-DETAILS
           END-PERFORM
           CLOSE ACCOUNTS-FILE
           
           MOVE WS-SUCCESS-MSG TO OUTPUT-VALUE
           WRITE OUTPUT-VALUE
           DISPLAY WS-SUCCESS-MSG.
       
       CLEANUP.
           CLOSE INPUT-FILE
           CLOSE OUTPUT-FILE.