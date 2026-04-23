# god
buildings that talk
       IDENTIFICATION DIVISION.
       PROGRAM-ID. BUILDING-WITH-GOD-WINDOWS.
       AUTHOR. EXAMPLE.
       DATE-WRITTEN. 2024.

       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01 WS-COUNTERS.
          05 WS-I PIC 9(02) VALUE 1.
          05 WS-J PIC 9(02) VALUE 1.
          05 WS-K PIC 9(02) VALUE 1.

       01 WS-LINE PIC X(80) VALUE SPACES.

       01 WS-BUILDING-DATA.
          05 WS-BUILDING-WIDTH PIC 9(03) VALUE 60.
          05 WS-BUILDING-HEIGHT PIC 9(03) VALUE 25.
          05 WS-WINDOW-G-X PIC 9(02) VALUE 5.
          05 WS-WINDOW-O-X PIC 9(02) VALUE 25.
          05 WS-WINDOW-D-X PIC 9(02) VALUE 45.
          05 WS-WINDOW-Y PIC 9(02) VALUE 10.
          05 WS-WINDOW-SIZE PIC 9(02) VALUE 9.

       PROCEDURE DIVISION.
       MAIN-PROCEDURE.

           PERFORM DISPLAY-TITLE
           PERFORM DISPLAY-BUILDING
           PERFORM DISPLAY-DESCRIPTION
           STOP RUN.

       DISPLAY-TITLE.
           DISPLAY "========================================" UPON CONSOLE
           DISPLAY "  BUILDING WITH G-O-D SHAPED WINDOWS" UPON CONSOLE
           DISPLAY "========================================" UPON CONSOLE
           DISPLAY SPACES UPON CONSOLE.

       DISPLAY-BUILDING.
           PERFORM VARYING WS-I FROM 1 BY 1 UNTIL WS-I > WS-BUILDING-HEIGHT
               MOVE SPACES TO WS-LINE
               IF WS-I = 1 OR WS-I = WS-BUILDING-HEIGHT
                   PERFORM DISPLAY-BUILDING-ROOF-FLOOR
               ELSE
                   PERFORM DISPLAY-BUILDING-LEVEL
               END-IF
               DISPLAY WS-LINE UPON CONSOLE
           END-PERFORM.

       DISPLAY-BUILDING-ROOF-FLOOR.
           MOVE 1 TO WS-J
           PERFORM VARYING WS-J FROM 1 BY 1 UNTIL WS-J > WS-BUILDING-WIDTH
               MOVE "+" TO WS-LINE(WS-J:1)
               ADD 1 TO WS-J
               MOVE "-" TO WS-LINE(WS-J:1)
           END-PERFORM.

       DISPLAY-BUILDING-LEVEL.
           MOVE "|" TO WS-LINE(1:1)
           MOVE "|" TO WS-LINE(WS-BUILDING-WIDTH:1)

           PERFORM DISPLAY-WINDOWS-FOR-LEVEL.

       DISPLAY-WINDOWS-FOR-LEVEL.
      *    DISPLAY WINDOW G (LETTER G)
           IF WS-I >= WS-WINDOW-Y AND 
              WS-I < (WS-WINDOW-Y + WS-WINDOW-SIZE)
               PERFORM DISPLAY-LETTER-G
           END-IF

      *    DISPLAY WINDOW O (CIRCLE)
           IF WS-I >= WS-WINDOW-Y AND 
              WS-I < (WS-WINDOW-Y + WS-WINDOW-SIZE)
               PERFORM DISPLAY-LETTER-O
           END-IF

      *    DISPLAY WINDOW D (LETTER D)
           IF WS-I >= WS-WINDOW-Y AND 
              WS-I < (WS-WINDOW-Y + WS-WINDOW-SIZE)
               PERFORM DISPLAY-LETTER-D
           END-IF.

       DISPLAY-LETTER-G.
           IF WS-I = WS-WINDOW-Y
      *        TOP OF G
               MOVE "G" TO WS-LINE(WS-WINDOW-G-X:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-G-X + 1:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-G-X + 2:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-G-X + 3:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-G-X + 4:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-G-X + 5:1)
               MOVE "G" TO WS-LINE(WS-WINDOW-G-X + 6:1)
           ELSE IF WS-I = WS-WINDOW-Y + 1
      *        SECOND LINE OF G
               MOVE "G" TO WS-LINE(WS-WINDOW-G-X:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-G-X + 6:1)
           ELSE IF WS-I = WS-WINDOW-Y + 2
      *        THIRD LINE OF G WITH INWARD PART
               MOVE "G" TO WS-LINE(WS-WINDOW-G-X:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-G-X + 2:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-G-X + 4:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-G-X + 6:1)
           ELSE IF WS-I = WS-WINDOW-Y + 3
      *        FOURTH LINE OF G
               MOVE "G" TO WS-LINE(WS-WINDOW-G-X:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-G-X + 3:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-G-X + 4:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-G-X + 5:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-G-X + 6:1)
               MOVE "G" TO WS-LINE(WS-WINDOW-G-X + 7:1)
           ELSE IF WS-I = WS-WINDOW-Y + 4
      *        FIFTH LINE OF G
               MOVE "G" TO WS-LINE(WS-WINDOW-G-X:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-G-X + 6:1)
           ELSE IF WS-I = WS-WINDOW-Y + 5
      *        SIXTH LINE OF G
               MOVE "G" TO WS-LINE(WS-WINDOW-G-X:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-G-X + 2:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-G-X + 4:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-G-X + 6:1)
           ELSE IF WS-I = WS-WINDOW-Y + 6
      *        BOTTOM OF G
               MOVE "G" TO WS-LINE(WS-WINDOW-G-X:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-G-X + 1:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-G-X + 2:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-G-X + 3:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-G-X + 4:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-G-X + 5:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-G-X + 6:1)
               MOVE "G" TO WS-LINE(WS-WINDOW-G-X + 7:1)
           ELSE IF WS-I = WS-WINDOW-Y + 7
      *        SEVENTH LINE OF G
               MOVE "G" TO WS-LINE(WS-WINDOW-G-X:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-G-X + 6:1)
           ELSE IF WS-I = WS-WINDOW-Y + 8
      *        EIGHTH LINE OF G
               MOVE "G" TO WS-LINE(WS-WINDOW-G-X:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-G-X + 1:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-G-X + 2:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-G-X + 3:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-G-X + 4:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-G-X + 5:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-G-X + 6:1)
               MOVE "G" TO WS-LINE(WS-WINDOW-G-X + 7:1)
           END-IF.

       DISPLAY-LETTER-O.
      *    O IS A CIRCLE SHAPE (USING + FOR WINDOW FRAME)
           IF WS-I = WS-WINDOW-Y
      *        TOP OF O
               MOVE "O" TO WS-LINE(WS-WINDOW-O-X:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-O-X + 1:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-O-X + 2:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-O-X + 3:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-O-X + 4:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-O-X + 5:1)
               MOVE "O" TO WS-LINE(WS-WINDOW-O-X + 6:1)
           ELSE IF WS-I = WS-WINDOW-Y + 1
      *        SECOND LINE OF O
               MOVE "O" TO WS-LINE(WS-WINDOW-O-X:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-O-X + 6:1)
           ELSE IF WS-I = WS-WINDOW-Y + 2
      *        THIRD LINE OF O
               MOVE "O" TO WS-LINE(WS-WINDOW-O-X:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-O-X + 6:1)
           ELSE IF WS-I = WS-WINDOW-Y + 3
      *        FOURTH LINE OF O
               MOVE "O" TO WS-LINE(WS-WINDOW-O-X:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-O-X + 6:1)
           ELSE IF WS-I = WS-WINDOW-Y + 4
      *        FIFTH LINE OF O
               MOVE "O" TO WS-LINE(WS-WINDOW-O-X:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-O-X + 6:1)
           ELSE IF WS-I = WS-WINDOW-Y + 5
      *        SIXTH LINE OF O
               MOVE "O" TO WS-LINE(WS-WINDOW-O-X:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-O-X + 6:1)
           ELSE IF WS-I = WS-WINDOW-Y + 6
      *        BOTTOM OF O
               MOVE "O" TO WS-LINE(WS-WINDOW-O-X:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-O-X + 1:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-O-X + 2:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-O-X + 3:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-O-X + 4:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-O-X + 5:1)
               MOVE "O" TO WS-LINE(WS-WINDOW-O-X + 6:1)
           ELSE IF WS-I = WS-WINDOW-Y + 7
      *        SEVENTH LINE OF O
               MOVE "O" TO WS-LINE(WS-WINDOW-O-X:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-O-X + 6:1)
           ELSE IF WS-I = WS-WINDOW-Y + 8
      *        EIGHTH LINE OF O
               MOVE "O" TO WS-LINE(WS-WINDOW-O-X:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-O-X + 1:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-O-X + 2:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-O-X + 3:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-O-X + 4:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-O-X + 5:1)
               MOVE "O" TO WS-LINE(WS-WINDOW-O-X + 6:1)
           END-IF.

       DISPLAY-LETTER-D.
           IF WS-I = WS-WINDOW-Y
      *        TOP OF D
               MOVE "D" TO WS-LINE(WS-WINDOW-D-X:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-D-X + 1:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-D-X + 2:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-D-X + 3:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-D-X + 4:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-D-X + 5:1)
               MOVE "D" TO WS-LINE(WS-WINDOW-D-X + 6:1)
           ELSE IF WS-I = WS-WINDOW-Y + 1
      *        SECOND LINE OF D
               MOVE "D" TO WS-LINE(WS-WINDOW-D-X:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-D-X + 6:1)
           ELSE IF WS-I = WS-WINDOW-Y + 2
      *        THIRD LINE OF D
               MOVE "D" TO WS-LINE(WS-WINDOW-D-X:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-D-X + 6:1)
           ELSE IF WS-I = WS-WINDOW-Y + 3
      *        FOURTH LINE OF D
               MOVE "D" TO WS-LINE(WS-WINDOW-D-X:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-D-X + 4:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-D-X + 5:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-D-X + 6:1)
           ELSE IF WS-I = WS-WINDOW-Y + 4
      *        FIFTH LINE OF D
               MOVE "D" TO WS-LINE(WS-WINDOW-D-X:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-D-X + 3:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-D-X + 6:1)
           ELSE IF WS-I = WS-WINDOW-Y + 5
      *        SIXTH LINE OF D
               MOVE "D" TO WS-LINE(WS-WINDOW-D-X:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-D-X + 2:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-D-X + 6:1)
           ELSE IF WS-I = WS-WINDOW-Y + 6
      *        BOTTOM OF D
               MOVE "D" TO WS-LINE(WS-WINDOW-D-X:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-D-X + 1:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-D-X + 6:1)
           ELSE IF WS-I = WS-WINDOW-Y + 7
      *        SEVENTH LINE OF D
               MOVE "D" TO WS-LINE(WS-WINDOW-D-X:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-D-X + 6:1)
           ELSE IF WS-I = WS-WINDOW-Y + 8
      *        EIGHTH LINE OF D
               MOVE "D" TO WS-LINE(WS-WINDOW-D-X:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-D-X + 1:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-D-X + 2:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-D-X + 3:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-D-X + 4:1)
               MOVE "+" TO WS-LINE(WS-WINDOW-D-X + 5:1)
               MOVE "D" TO WS-LINE(WS-WINDOW-D-X + 6:1)
           END-IF.

       DISPLAY-DESCRIPTION.
           DISPLAY SPACES UPON CONSOLE
           DISPLAY "========================================" UPON CONSOLE
           DISPLAY "  DESCRIPTION:" UPON CONSOLE
           DISPLAY "  This building features windows shaped" UPON CONSOLE
           DISPLAY "  as letters G-O-D from left to right." UPON CONSOLE
           DISPLAY SPACES UPON CONSOLE
           DISPLAY "  WINDOW G: Letter G shape window" UPON CONSOLE
           DISPLAY "  WINDOW O: Circle shape window" UPON CONSOLE
           DISPLAY "  WINDOW D: Letter D shape window" UPON CONSOLE
           DISPLAY SPACES UPON CONSOLE
           DISPLAY "  When viewed from a moving vehicle," UPON CONSOLE
           DISPLAY "  the windows will spell: G O D" UPON CONSOLE
           DISPLAY "========================================" UPON CONSOLE.

       END PROGRAM BUILDING-WITH-GOD-WINDOWS.
