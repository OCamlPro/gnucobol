      *>  This file is part of GnuCOBOL.
      *>
      *>  The GnuCOBOL compiler is free software: you can redistribute
      *>  it and/or modify it under the terms of the GNU General Public
      *>  License as published by the Free Software Foundation, either
      *>  version 3 of the License, or (at your option) any later
      *>  version.
      *>
      *>  GnuCOBOL is distributed in the hope that it will be useful,
      *>  but WITHOUT ANY WARRANTY; without even the implied warranty of
      *>  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
      *>  GNU General Public License for more details.
      *>
      *>  You should have received a copy of the GNU General Public
      *>  License along with GnuCOBOL.
      *>  If not, see <https://www.gnu.org/licenses/>.
       IDENTIFICATION DIVISION.
       PROGRAM-ID. prog2.
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT F ASSIGN "shared.dat"
              ORGANIZATION IS @ORGANIZATION@
              @KEY@
              LOCK MODE IS MANUAL
              FILE STATUS IS FS.
           SELECT G ASSIGN "shared.dat"
              ORGANIZATION IS @ORGANIZATION@
              @KEY2@
              LOCK MODE IS MANUAL
              FILE STATUS IS GS.
       DATA DIVISION.
       FILE SECTION.
       FD  F.
       01  R             PIC X(10).
       FD  G.
       01  GR            PIC X(10).
       WORKING-STORAGE SECTION.
       01  FS            PIC XX.
       01  GS            PIC XX.
       01  P             PIC 999 VALUE 1.
       01  OUT           PIC X(120) VALUE SPACES.
       01  CMD           PIC X(40) VALUE SPACES.
       01  OS-CHECK      PIC X(7).
         88 OS-IS-WINDOWS-OR-DOS VALUES 'WINDOWS' 'FREEDOS'.
       PROCEDURE DIVISION.
           ACCEPT OS-CHECK FROM ENVIRONMENT "COB_ON_CYGWIN"
           IF OS-CHECK = SPACES
              ACCEPT OS-CHECK FROM ENVIRONMENT "OS"
           END-IF
           IF OS-CHECK = SPACES
              ACCEPT OS-CHECK FROM ENVIRONMENT "OS_NAME"
           END-IF
           INSPECT OS-CHECK CONVERTING "werfdosin" TO "WERFDOSIN"
           OPEN OUTPUT F
           MOVE "one" TO R
           WRITE R
           CLOSE F
      *> exclusive connector refuses a second one
           OPEN I-O SHARING WITH NO OTHER F
           OPEN INPUT SHARING WITH ALL OTHER G
           STRING "NU: F=" FS " G=" GS DELIMITED BY SIZE
              INTO OUT POINTER P
           CLOSE F
      *> read-only sharing refuses a writer, accepts a reader
           OPEN INPUT SHARING WITH READ ONLY F
           OPEN I-O SHARING WITH ALL OTHER G
           STRING " | RI: F=" FS " G=" GS DELIMITED BY SIZE
              INTO OUT POINTER P
           OPEN INPUT SHARING WITH ALL OTHER G
           STRING " G=" GS DELIMITED BY SIZE INTO OUT POINTER P
      *> closing the second connector keeps the first one's lock
           CLOSE G
           MOVE "P RI AU AI" TO CMD(8:)
           PERFORM CALL-PROBER
           CLOSE F
           OPEN I-O SHARING WITH ALL OTHER F
           OPEN I-O SHARING WITH ALL OTHER G
           STRING " | AU: F=" FS " G=" GS DELIMITED BY SIZE
              INTO OUT POINTER P
           CLOSE G
           MOVE "P AU NI AU" TO CMD(8:)
           PERFORM CALL-PROBER
           CLOSE F
      *> refused OPEN OUTPUT keeps the file
           OPEN INPUT SHARING WITH ALL OTHER F
           OPEN OUTPUT SHARING WITH ALL OTHER G
           STRING " | AI: F=" FS " G=" GS DELIMITED BY SIZE
              INTO OUT POINTER P
           READ F
           STRING " read=" FS " " R(1:3) DELIMITED BY SIZE
              INTO OUT POINTER P
           CLOSE F
           DISPLAY OUT(1:P - 1)
           STOP RUN.
       CALL-PROBER.
           IF OS-IS-WINDOWS-OR-DOS
              MOVE ".\prog" TO CMD(1:6)
           ELSE
              MOVE "./prog" TO CMD(1:6)
           END-IF
           CALL "SYSTEM" USING CMD.
