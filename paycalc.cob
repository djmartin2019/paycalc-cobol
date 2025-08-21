>>SOURCE FORMAT IS FREE
IDENTIFICATION DIVISION.
PROGRAM-ID. PAYCALC.

ENVIRONMENT DIVISION.
CONFIGURATION SECTION.
SPECIAL-NAMES.
    CURRENCY SIGN IS "$".

DATA DIVISION.
WORKING-STORAGE SECTION.
*> raw command-line and tokens
01  CMDLINE               PIC X(256)   VALUE SPACES.
01  ARG1                  PIC X(64)    VALUE SPACES.
01  ARG2                  PIC X(64)    VALUE SPACES.
01  ARG3                  PIC X(64)    VALUE SPACES.

*> string buffers for user input (interactive fallback)
01  RATE-STR              PIC X(64)    VALUE SPACES.
01  HOURS-STR             PIC X(64)    VALUE SPACES.
01  WEEKS-STR             PIC X(64)    VALUE SPACES.

*> numeric values (allow cents)
01  RATE                  PIC 9(7)V99  VALUE 0.
01  HOURS                 PIC 9(4)V99  VALUE 0.
01  WEEKS                 PIC 9(5)V99  VALUE 0.

*> results
01  WEEKLY                PIC 9(11)V99 VALUE 0.
01  MONTHLY               PIC 9(11)V99 VALUE 0.
01  ANNUAL                PIC 9(13)V99 VALUE 0.

*> edited (formatted) output fields
01  E-RATE     PIC $$$,$$$,$$9.99.
01  E-WEEKLY   PIC $$$,$$$,$$9.99.
01  E-MONTHLY  PIC $$$,$$$,$$9.99.
01  E-ANNUAL   PIC $$$,$$$,$$9.99.
01  E-HOURS    PIC Z9.99.
01  E-WEEKS    PIC ZZ9.99.

PROCEDURE DIVISION.
MAIN-LOGIC.
    PERFORM GET-INPUT
    PERFORM DO-CALC
    PERFORM SHOW-OUTPUT
    GOBACK.

GET-INPUT.
    *> Try positional args: rate hours weeks
    ACCEPT CMDLINE FROM COMMAND-LINE
    IF CMDLINE NOT = SPACES
       UNSTRING CMDLINE DELIMITED BY ALL SPACE
                INTO ARG1 ARG2 ARG3
    END-IF

    IF ARG1 NOT = SPACES AND ARG2 NOT = SPACES AND ARG3 NOT = SPACES
       COMPUTE RATE  = FUNCTION NUMVAL(ARG1)
       COMPUTE HOURS = FUNCTION NUMVAL(ARG2)
       COMPUTE WEEKS = FUNCTION NUMVAL(ARG3)
    ELSE
       DISPLAY "paycalc — Hourly → Salary Projection"
       DISPLAY "-----------------------------------"
       PERFORM UNTIL RATE > 0
          DISPLAY "Enter hourly rate (e.g., 35.00): " WITH NO ADVANCING
          ACCEPT RATE-STR
          COMPUTE RATE = FUNCTION NUMVAL(RATE-STR)
       END-PERFORM

       PERFORM UNTIL HOURS > 0
          DISPLAY "Enter weekly hours (e.g., 40): " WITH NO ADVANCING
          ACCEPT HOURS-STR
          COMPUTE HOURS = FUNCTION NUMVAL(HOURS-STR)
       END-PERFORM

       PERFORM UNTIL WEEKS > 0
          DISPLAY "Enter work weeks (e.g., 52 or 50): " WITH NO ADVANCING
          ACCEPT WEEKS-STR
          COMPUTE WEEKS = FUNCTION NUMVAL(WEEKS-STR)
       END-PERFORM
    END-IF

    IF RATE <= 0 OR HOURS <= 0 OR WEEKS <= 0
       PERFORM SHOW-USAGE
       GOBACK
    END-IF.

DO-CALC.
    COMPUTE WEEKLY  ROUNDED = RATE * HOURS
    COMPUTE ANNUAL  ROUNDED = WEEKLY * WEEKS
    COMPUTE MONTHLY ROUNDED = ANNUAL / 12.

SHOW-OUTPUT.
       MOVE RATE     TO E-RATE
       MOVE HOURS    TO E-HOURS
       MOVE WEEKS    TO E-WEEKS
       MOVE WEEKLY   TO E-WEEKLY
       MOVE MONTHLY  TO E-MONTHLY
       MOVE ANNUAL   TO E-ANNUAL
   
       DISPLAY SPACE
       DISPLAY "💼 Compensation Projection"
       DISPLAY "--------------------------"
       DISPLAY "Hourly Rate : " FUNCTION TRIM(E-RATE) " / hr"
       DISPLAY "Weekly Hrs  : " FUNCTION TRIM(E-HOURS) " hrs"
       DISPLAY "Work Weeks  : " FUNCTION TRIM(E-WEEKS) " weeks"
       DISPLAY SPACE
       DISPLAY "Weekly Pay  : " FUNCTION TRIM(E-WEEKLY)
       DISPLAY "Monthly Pay : " FUNCTION TRIM(E-MONTHLY)
       DISPLAY "Annual Pay  : " FUNCTION TRIM(E-ANNUAL)
       DISPLAY SPACE.

SHOW-USAGE.
       DISPLAY SPACE
       DISPLAY "Usage:"
       DISPLAY "  paycalc <rate> <hours-per-week> <work-weeks>"
       DISPLAY SPACE
       DISPLAY "Examples:"
       DISPLAY "  paycalc 50 40 52"
       DISPLAY "  paycalc 35 20 50"
       DISPLAY SPACE.
