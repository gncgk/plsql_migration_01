000100*                                                                 WTGDRISK
000200***      E  R  K  E  N  N  U  N  G  S  T  E  I  L                 WTGDRISK
000300*                                                                 WTGDRISK
000400     SKIP3                                                        WTGDRISK
000500 IDENTIFICATION DIVISION.                                         WTGDRISK
000600 PROGRAM-ID.                     WTGDRISK.                        WTGDRISK
000700     SKIP3                                                        WTGDRISK
000800*                                                                 WTGDRISK
000900*    ERSTELLT VON:     EXTERN/KRAEMER ANDREAS                     WTGDRISK
001000*    ERSTELLT AM :     07.05.2004                                 WTGDRISK
001100*                                                                 WTGDRISK
001200*    BESCHREIBUNG:     RISIKO/KREDITSCHNITTSTELLE                 WTGDRISK
001300*                                                                 WTGDRISK
001400*                                                                 WTGDRISK
001500*                                                                 WTGDRISK
001600     SKIP3                                                        WTGDRISK
001700 TITLE 'RISIKO-SCHNITTSTELLE'                                     WTGDRISK
001800     SKIP3                                                        WTGDRISK
001900*                                                                 WTGDRISK
002000***      M  A  S  C  H  I  N  E  N  T  E  I  L                    WTGDRISK
002100*                                                                 WTGDRISK
002200     SKIP3                                                        WTGDRISK
002300 ENVIRONMENT DIVISION.                                            WTGDRISK
002400     SKIP3                                                        WTGDRISK
002500*                                                                 WTGDRISK
002600***      H A R D W A R E  -  B E S C H R E I B U N G              WTGDRISK
002700*                                                                 WTGDRISK
002800     SKIP3                                                        WTGDRISK
002900 CONFIGURATION SECTION.                                           WTGDRISK
003000     SKIP3                                                        WTGDRISK
003100 SOURCE-COMPUTER.                                                 WTGDRISK
003200     IBM-370                                                      WTGDRISK
003300     .                                                            WTGDRISK
003400 OBJECT-COMPUTER.                                                 WTGDRISK
003500     IBM-370                                                      WTGDRISK
003600     .                                                            WTGDRISK
003700 SPECIAL-NAMES.                                                   WTGDRISK
003800     CONSOLE           IS   CONSOLE                               WTGDRISK
003900     DECIMAL-POINT     IS   COMMA                                 WTGDRISK
004000     .                                                            WTGDRISK
004100     EJECT                                                        WTGDRISK
004200*                                                                 WTGDRISK
004300***      D A T E I  -  S T E U E R U N G                          WTGDRISK
004400*                                                                 WTGDRISK
004500     SKIP3                                                        WTGDRISK
004600 INPUT-OUTPUT SECTION.                                            WTGDRISK
004700     SKIP3                                                        WTGDRISK
004800 FILE-CONTROL.                                                    WTGDRISK
004900     EJECT                                                        WTGDRISK
005000*                                                                 WTGDRISK
005100***      D  A  T  E  N  T  E  I  L                                WTGDRISK
005200*                                                                 WTGDRISK
005300     SKIP3                                                        WTGDRISK
005400 DATA DIVISION.                                                   WTGDRISK
005500     SKIP3                                                        WTGDRISK
005600*                                                                 WTGDRISK
005700***      D A T E I  -  B E S C H R E I B U N G                    WTGDRISK
005800*                                                                 WTGDRISK
005900     SKIP3                                                        WTGDRISK
006000 FILE SECTION.                                                    WTGDRISK
006100     SKIP3                                                        WTGDRISK
006200     EJECT                                                        WTGDRISK
006300*                                                                 WTGDRISK
006400***      D A T E N  -  B E S C H R E I B U N G                    WTGDRISK
006500*                                                                 WTGDRISK
006600     SKIP3                                                        WTGDRISK
006700 WORKING-STORAGE SECTION.                                         WTGDRISK
006800     SKIP3                                                        WTGDRISK
006900*                                                                 WTGDRISK
007000***      ALLGEMEINE FELDER                                        WTGDRISK
007100*                                                                 WTGDRISK
007200     SKIP2                                                        WTGDRISK
007300 01  CJTFIXD.                                                     WTGDRISK
007400                                                                  WTGDRISK
007500     COPY  CJTFIXD  REPLACING  'PROGNAME' BY 'WTGDRISK'.          WTGDRISK
007600     EJECT                                                        WTGDRISK
007700*                                                                 WTGDRISK
007800***      PARAMETERLEISTE DCDATI00  -  DATUMS-ERMITTLUNG           WTGDRISK
007900*                                                                 WTGDRISK
008000     SKIP2                                                        WTGDRISK
008100 01  CDDATI00.                                                    WTGDRISK
008200                                                                  WTGDRISK
008300     COPY  CDDATI00.                                              WTGDRISK
008400     EJECT                                                        WTGDRISK
008500*                                                                 WTGDRISK
008600***      PARAMETERLEISTE DCTE**** -  DATUMS-BERECHNUNG            WTGDRISK
008700*                                                                 WTGDRISK
008800     SKIP2                                                        WTGDRISK
008900     COPY  CDTERMPA.                                              WTGDRISK
009000     EJECT                                                        WTGDRISK
009100*                                                                 WTGDRISK
009200***      HILFSFELDER UND KONSTANTE.                               WTGDRISK
009300*                                                                 WTGDRISK
009400*                                                                 WTGDRISK
009500***      STATUS-CODES FÜR PRÜFEN DATEI-ZUGRIFFE                   WTGDRISK
009600*                                                                 WTGDRISK
009700     SKIP2                                                        WTGDRISK
009800 01  STATUS-CODES.                                                WTGDRISK
009900     SKIP2                                                        WTGDRISK
010000     05  EIN01-STATUS            PIC  X(001)      VALUE '0'.      WTGDRISK
010100       88  EIN01-OKAY            VALUE  '0'.                      WTGDRISK
010200       88  EIN01-EOF             VALUE  '1'.                      WTGDRISK
010300       88  EIN01-NOT             VALUE  '2'.                      WTGDRISK
010400       88  EIN01-DUP             VALUE  '3'.                      WTGDRISK
010500       88  EIN01-NOK             VALUE  '1' THRU '9'.             WTGDRISK
010600     SKIP2                                                        WTGDRISK
010700     EJECT                                                        WTGDRISK
010800     SKIP2                                                        WTGDRISK
010900     SKIP2                                                        WTGDRISK
011000 01  STATUS-CODES.                                                WTGDRISK
011100     SKIP2                                                        WTGDRISK
011200     05  EIN02-STATUS            PIC  X(001)      VALUE '0'.      WTGDRISK
011300       88  EIN02-OKAY            VALUE  '0'.                      WTGDRISK
011400       88  EIN02-EOF             VALUE  '1'.                      WTGDRISK
011500       88  EIN02-NOT             VALUE  '2'.                      WTGDRISK
011600       88  EIN02-DUP             VALUE  '3'.                      WTGDRISK
011700       88  EIN02-NOK             VALUE  '1' THRU '9'.             WTGDRISK
011800     SKIP2                                                        WTGDRISK
011900     EJECT                                                        WTGDRISK
012000     SKIP2                                                        WTGDRISK
012100***      HILFSFELDER UND KONSTANTEN MANDANTENMAPPING              WTGDRISK
012200*                                                                 WTGDRISK
012300     SKIP2                                                        WTGDRISK
012400     COPY CWGKK100.                                               WTGDRISK
012500                                                                  WTGDRISK
012600 01  HF-INST-NR           PIC X(4).                               WTGDRISK
012700 01  HF-SALDO             USAGE COMP-2.                           WTGDRISK
012800 01  HF-DEPOTNUMMER-N     PIC 9(11).                              WTGDRISK
012900 01  HF-DEPOTNUMMER-R     REDEFINES HF-DEPOTNUMMER-N.             WTGDRISK
013000     05  HF-DEPOTNUMMER-C PIC X(11).                              WTGDRISK
013100 01  V00                     PIC S9(004) USAGE COMP.              WTGDRISK
013200 01  V01                     PIC S9(004) USAGE COMP.              WTGDRISK
013300*                                                                 WTGDRISK
013400***      D A T E I  -  V E R A R B E I T U N G                    WTGDRISK
013500*                                                                 WTGDRISK
013600     SKIP3                                                        WTGDRISK
013700*                                                                 WTGDRISK
013800***      PARAMETERLEISTE DCFILE00  -  DATEI-ZUGRIFFE              WTGDRISK
013900*                                                                 WTGDRISK
014000     SKIP2                                                        WTGDRISK
014100 01  CDFILE00.                                                    WTGDRISK
014200                                                                  WTGDRISK
014300     COPY  CDFILE00.                                              WTGDRISK
014400     EJECT                                                        WTGDRISK
014500*                                                                 WTGDRISK
014600***      VERARBEITUNGS-TABELLE DCFILE00  -  DATEI-ZUGRIFFE        WTGDRISK
014700*                                                                 WTGDRISK
014800     SKIP2                                                        WTGDRISK
014900 01  TAB-FILE-D.                                                  WTGDRISK
015000                                                                  WTGDRISK
015100     05  PIC  X(021)             VALUE  'EIN01   ,11, ,000,000'.  WTGDRISK
015200     05  PIC  X(021)             VALUE  'EIN02   ,11, ,000,000'.  WTGDRISK
015300     05  PIC  X(021)             VALUE  'AUS01   ,31, ,000,000'.  WTGDRISK
015400     SKIP2                                                        WTGDRISK
015500     SKIP2                                                        WTGDRISK
015600 01  TAB-FILE-H.                                                  WTGDRISK
015700                                                                  WTGDRISK
015800     05  TAB-FILE-MAX            PIC  9(008)      BINARY          WTGDRISK
015900                                                  VALUE  ZERO.    WTGDRISK
016000     EJECT                                                        WTGDRISK
016100*                                                                 WTGDRISK
016200***      S T R U K T U R  -  B E S C H R E I B U N G              WTGDRISK
016300*                                                                 WTGDRISK
016400     SKIP3                                                        WTGDRISK
016500*                                                                 WTGDRISK
016600***      EIN01   - ALLE DEPOTS MIT SALDEN AUS GEOS                WTGDRISK
016700*                                                                 WTGDRISK
016800     SKIP2                                                        WTGDRISK
016900 01  EIN01.                                                       WTGDRISK
017000                                                                  WTGDRISK
017100     COPY  WGVCRDEP.                                              WTGDRISK
017200     EJECT                                                        WTGDRISK
017300*                                                                 WTGDRISK
017400***      EIN02   - ALLE POSITIONEN AUS GEOS                       WTGDRISK
017500*                                                                 WTGDRISK
017600     SKIP2                                                        WTGDRISK
017700 01  EIN02.                                                       WTGDRISK
017800                                                                  WTGDRISK
017900     COPY  WGVCRPOS.                                              WTGDRISK
018000     EJECT                                                        WTGDRISK
018100*                                                                 WTGDRISK
018200***      AUS01   - ALLE DEPOT-POSITIONEN FüR ALLEGRO              WTGDRISK
018300*                                                                 WTGDRISK
018400     SKIP2                                                        WTGDRISK
018500 01  AUS01.                                                       WTGDRISK
018600                                                                  WTGDRISK
018700     COPY  WGVCRSKO.                                              WTGDRISK
018800     EJECT                                                        WTGDRISK
018900*                                                                 WTGDRISK
019000***      E X T E R N E   D A T E N                                WTGDRISK
019100*                                                                 WTGDRISK
019200     SKIP3                                                        WTGDRISK
019300 LINKAGE SECTION.                                                 WTGDRISK
019400     SKIP3                                                        WTGDRISK
019500     EJECT                                                        WTGDRISK
019600*                                                                 WTGDRISK
019700***      D C F I L E 0 0  -  B E S C H R E I B U N G              WTGDRISK
019800*                                                                 WTGDRISK
019900     SKIP2                                                        WTGDRISK
020000 01  TAB-FILE-S.                                                  WTGDRISK
020100                                                                  WTGDRISK
020200     05  TAB-FILE                OCCURS           1 TO 50         WTGDRISK
020300                                 DEPENDING ON     TAB-FILE-MAX    WTGDRISK
020400                                 INDEXED BY       TFI-I.          WTGDRISK
020500       10  TFI-DDN               PIC  X(008).                     WTGDRISK
020600       10  FILLER                PIC  X(001).                     WTGDRISK
020700       10  TFI-FUNK              PIC  X(001).                     WTGDRISK
020800       10  TFI-SUBF              PIC  X(001).                     WTGDRISK
020900       10  FILLER                PIC  X(001).                     WTGDRISK
021000       10  TFI-SUBFO             PIC  X(001).                     WTGDRISK
021100       10  FILLER                PIC  X(001).                     WTGDRISK
021200       10  TFI-KEYP              PIC  9(003).                     WTGDRISK
021300       10  FILLER                PIC  X(001).                     WTGDRISK
021400       10  TFI-KEYL              PIC  9(003).                     WTGDRISK
021500     EJECT                                                        WTGDRISK
021600*                                                                 WTGDRISK
021700***      P  R  O  Z  E  D  U  R  T  E  I  L                       WTGDRISK
021800*                                                                 WTGDRISK
021900     SKIP3                                                        WTGDRISK
022000 PROCEDURE DIVISION                                               WTGDRISK
022100     .                                                            WTGDRISK
022200     SKIP3                                                        WTGDRISK
022300     EJECT                                                        WTGDRISK
022400*                                                                 WTGDRISK
022500***      H A U P T P R O G R A M M                                WTGDRISK
022600*                                                                 WTGDRISK
022700     SKIP3                                                        WTGDRISK
022800 HAUPTPROGRAMM                                                    WTGDRISK
022900     SECTION.                                                     WTGDRISK
023000                                                                  WTGDRISK
023100     PERFORM      VORLAUF                                         WTGDRISK
023200                                                                  WTGDRISK
023300     PERFORM      READNEXT-EIN01                                  WTGDRISK
023400                                                                  WTGDRISK
023500     PERFORM      READNEXT-EIN02                                  WTGDRISK
023600                                                                  WTGDRISK
023700     PERFORM WITH TEST BEFORE                                     WTGDRISK
023800     UNTIL   EIN01-NOK                                            WTGDRISK
023900        OR   EIN02-NOK                                            WTGDRISK
024000                                                                  WTGDRISK
024100       PERFORM WITH TEST BEFORE                                   WTGDRISK
024200       UNTIL   DEPOT-ID OF EIN01 <= DEPOT-ID OF EIN02             WTGDRISK
024300          OR   EIN02-NOK                                          WTGDRISK
024400                                                                  WTGDRISK
024500         MOVE     0          TO HF-SALDO                          WTGDRISK
024600         PERFORM  MOVE-DATEN                                      WTGDRISK
024700         PERFORM  WRITE-DATEN                                     WTGDRISK
024800*        ADD 1 TO ANZ-POS-OHNE-KONTO                              WTGDRISK
024900                                                                  WTGDRISK
025000         PERFORM  READNEXT-EIN02                                  WTGDRISK
025100                                                                  WTGDRISK
025200       END-PERFORM                                                WTGDRISK
025300                                                                  WTGDRISK
025400       IF DEPOT-ID OF EIN01 = DEPOT-ID OF EIN02                   WTGDRISK
025500         MOVE     DEPOTSALDO OF EIN01 TO HF-SALDO                 WTGDRISK
025600         PERFORM  MOVE-DATEN                                      WTGDRISK
025700         PERFORM  WRITE-DATEN                                     WTGDRISK
025800         PERFORM  READNEXT-EIN02                                  WTGDRISK
025900       ELSE                                                       WTGDRISK
026000         PERFORM  READNEXT-EIN01                                  WTGDRISK
026100       END-IF                                                     WTGDRISK
026200     END-PERFORM                                                  WTGDRISK
026300                                                                  WTGDRISK
026400     PERFORM      SCHLUSSROUTINE                                  WTGDRISK
026500     MOVE         ZEROES                TO     RETURN-CODE        WTGDRISK
026600     STOP         RUN.                                            WTGDRISK
026700     EJECT                                                        WTGDRISK
026800*                                                                 WTGDRISK
026900***      U N T E R P R O G R A M M E                              WTGDRISK
027000*                                                                 WTGDRISK
027100     SKIP3                                                        WTGDRISK
027200*                                                                 WTGDRISK
027300***      V O R L A U F                                            WTGDRISK
027400*                                                                 WTGDRISK
027500     SKIP3                                                        WTGDRISK
027600 VORLAUF                                                          WTGDRISK
027700     SECTION.                                                     WTGDRISK
027800                                                                  WTGDRISK
027900     PERFORM    FIXDATEN-INITIALISIEREN                           WTGDRISK
028000     SET        ENV-BATCH           TO     TRUE                   WTGDRISK
028100                                                                  WTGDRISK
028200     MOVE      'DCDATI00'           TO     PROGRAMM               WTGDRISK
028300     CALL       PROGRAMM            USING  CDDATI00               WTGDRISK
028400                                                                  WTGDRISK
028500     PERFORM    OPEN-DCFILE00                                     WTGDRISK
028600                                                                  WTGDRISK
028700     INITIALIZE EIN01                                             WTGDRISK
028800     INITIALIZE EIN02                                             WTGDRISK
028900     .                                                            WTGDRISK
029000                                                                  WTGDRISK
029100 END-SECTION.                                                     WTGDRISK
029200     EXIT.                                                        WTGDRISK
029300     EJECT                                                        WTGDRISK
029400*                                                                 WTGDRISK
029500***      KUNDEN-FELDER UEBERTRAGEN                                WTGDRISK
029600*                                                                 WTGDRISK
029700     SKIP3                                                        WTGDRISK
029800 MOVE-DATEN                                                       WTGDRISK
029900     SECTION.                                                     WTGDRISK
030000                                                                  WTGDRISK
030100        INITIALIZE AUS01                                          WTGDRISK
030200                                                                  WTGDRISK
030300        SET CONV-GEOS-TO-ALLEGRO TO TRUE                          WTGDRISK
030400        MOVE MAND-ID      OF EIN02 TO GEOS-MAND                   WTGDRISK
030500                                                                  WTGDRISK
030600        MOVE DEPOTNUMMER  OF EIN02 TO HF-DEPOTNUMMER-N            WTGDRISK
030700        MOVE HF-DEPOTNUMMER-C      TO GEOS-NUMMER                 WTGDRISK
030800                                                                  WTGDRISK
030900        PERFORM MAP-MANDANT                                       WTGDRISK
031000        IF CONV-SUCCESSFUL                                        WTGDRISK
031100           MOVE ALLEGRO-INST TO HF-INST-NR                        WTGDRISK
031200        ELSE                                                      WTGDRISK
031300           MOVE SPACES       TO HF-INST-NR                        WTGDRISK
031400        END-IF                                                    WTGDRISK
031500                                                                  WTGDRISK
031600        MOVE  HF-INST-NR              TO INST-NR        OF AUS01  WTGDRISK
031700        MOVE  HF-DEPOTNUMMER-C        TO DEPOTNUMMER    OF AUS01  WTGDRISK
031800        MOVE  HF-SALDO                TO DEPOTSALDO     OF AUS01  WTGDRISK
031900        MOVE  BERICHTS-WHG   OF EIN02 TO BERICHTS-WHG   OF AUS01  WTGDRISK
032000        MOVE  ISIN           OF EIN02 TO ISIN           OF AUS01  WTGDRISK
032100        MOVE  ANZAHL         OF EIN02 TO ANZAHL         OF AUS01  WTGDRISK
032200        MOVE  AKTUELLER-KURS OF EIN02 TO AKTUELLER-KURS OF AUS01  WTGDRISK
032300        MOVE  POSITIONSWERT  OF EIN02 TO POSITIONSWERT  OF AUS01  WTGDRISK
032400        MOVE  POS-WHG-TEXT   OF EIN02 TO POS-WHG        OF AUS01  WTGDRISK
032410                                                                  WTGDRISK
032420        IF    MASSEINHEIT    OF EIN02 = 'STK'                     WTGDRISK
032430        THEN                                                      WTGDRISK
032440          MOVE 'S'                    TO MASSEINHEIT    OF AUS01  WTGDRISK
032441        ELSE                                                      WTGDRISK
032442          MOVE 'P'                    TO MASSEINHEIT    OF AUS01  WTGDRISK
032450        END-IF                                                    WTGDRISK
032500     .                                                            WTGDRISK
032600                                                                  WTGDRISK
032700 END-SECTION.                                                     WTGDRISK
032800     EXIT.                                                        WTGDRISK
032900     EJECT                                                        WTGDRISK
033000*                                                                 WTGDRISK
033100***      MAPPING MANDANTEN-ID                                     WTGDRISK
033200*                                                                 WTGDRISK
033300     SKIP2                                                        WTGDRISK
033400     COPY CWGKK101.                                               WTGDRISK
033500                                                                  WTGDRISK
033600*                                                                 WTGDRISK
033700***      LESEN DEPOTS                                             WTGDRISK
033800*                                                                 WTGDRISK
033900     SKIP2                                                        WTGDRISK
034000 READNEXT-EIN01                                                   WTGDRISK
034100     SECTION.                                                     WTGDRISK
034200                                                                  WTGDRISK
034300     INITIALIZE CDFILE00                                          WTGDRISK
034400     SET        FI00F-READ          TO     TRUE                   WTGDRISK
034500     SET        FI00SF-SEQ          TO     TRUE                   WTGDRISK
034600     MOVE      'EIN01'              TO     FI00U-DDNAME           WTGDRISK
034700                                                                  WTGDRISK
034800     MOVE      'DCFILE00'           TO     PROGRAMM               WTGDRISK
034900     CALL       PROGRAMM            USING  CDFILE00,              WTGDRISK
035000                                           EIN01                  WTGDRISK
035100                                                                  WTGDRISK
035200     MOVE       FI00RC              TO     EIN01-STATUS           WTGDRISK
035300                                                                  WTGDRISK
035400     IF         FI00RC-ABEND                                      WTGDRISK
035500     THEN                                                         WTGDRISK
035600       PERFORM  PROGRAMM-ABBRUCH                                  WTGDRISK
035700     END-IF                                                       WTGDRISK
035800                                                                  WTGDRISK
035900     .                                                            WTGDRISK
036000                                                                  WTGDRISK
036100 END-SECTION.                                                     WTGDRISK
036200     EXIT.                                                        WTGDRISK
036300     EJECT                                                        WTGDRISK
036400*                                                                 WTGDRISK
036500***      LESEN POSITIONEN                                         WTGDRISK
036600*                                                                 WTGDRISK
036700     SKIP2                                                        WTGDRISK
036800 READNEXT-EIN02                                                   WTGDRISK
036900     SECTION.                                                     WTGDRISK
037000                                                                  WTGDRISK
037100     INITIALIZE CDFILE00                                          WTGDRISK
037200     SET        FI00F-READ          TO     TRUE                   WTGDRISK
037300     SET        FI00SF-SEQ          TO     TRUE                   WTGDRISK
037400     MOVE      'EIN02'              TO     FI00U-DDNAME           WTGDRISK
037500                                                                  WTGDRISK
037600     MOVE      'DCFILE00'           TO     PROGRAMM               WTGDRISK
037700     CALL       PROGRAMM            USING  CDFILE00,              WTGDRISK
037800                                           EIN02                  WTGDRISK
037900                                                                  WTGDRISK
038000     MOVE       FI00RC              TO     EIN02-STATUS           WTGDRISK
038100                                                                  WTGDRISK
038200     IF         FI00RC-ABEND                                      WTGDRISK
038300     THEN                                                         WTGDRISK
038400       PERFORM  PROGRAMM-ABBRUCH                                  WTGDRISK
038500     END-IF                                                       WTGDRISK
038600                                                                  WTGDRISK
038700     .                                                            WTGDRISK
038800                                                                  WTGDRISK
038900 END-SECTION.                                                     WTGDRISK
039000     EXIT.                                                        WTGDRISK
039100     EJECT                                                        WTGDRISK
039200*                                                                 WTGDRISK
039300***      S C H L U S S R O U T I N E                              WTGDRISK
039400*                                                                 WTGDRISK
039500     SKIP3                                                        WTGDRISK
039600 SCHLUSSROUTINE                                                   WTGDRISK
039700     SECTION.                                                     WTGDRISK
039800                                                                  WTGDRISK
039900     PERFORM     CLOSE-DCFILE00                                   WTGDRISK
040000                                                                  WTGDRISK
040100     .                                                            WTGDRISK
040200                                                                  WTGDRISK
040300 END-SECTION.                                                     WTGDRISK
040400     EXIT.                                                        WTGDRISK
040500     EJECT                                                        WTGDRISK
040600*                                                                 WTGDRISK
040700***      S T A N D A R D R O U T I N E N                          WTGDRISK
040800*                                                                 WTGDRISK
040900     SKIP3                                                        WTGDRISK
041000*---------------------------------------------------------------* WTGDRISK
041100*    *** ACHTUNG ***                                            * WTGDRISK
041200*    AB DIESEM ZEITPUNKT SIND NUR MEHR STANDARD-ROUTINEN ZU     * WTGDRISK
041300*    KODIEREN, DIE   K E I N E   APPLIKATIONSSPEZIFISCHE        * WTGDRISK
041400*    LOGIK ENTHALTEN DÜRFEN.                                    * WTGDRISK
041500*---------------------------------------------------------------* WTGDRISK
041600     SKIP3                                                        WTGDRISK
041700*                                                                 WTGDRISK
041800***      FIXDATEN INITIALISIEREN                                  WTGDRISK
041900*                                                                 WTGDRISK
042000     SKIP2                                                        WTGDRISK
042100 FIXDATEN-INITIALISIEREN                                          WTGDRISK
042200     SECTION.                                                     WTGDRISK
042300                                                                  WTGDRISK
042400     COPY      UJTFIXD.                                           WTGDRISK
042500     .                                                            WTGDRISK
042600                                                                  WTGDRISK
042700 END-SECTION.                                                     WTGDRISK
042800     EXIT.                                                        WTGDRISK
042900     EJECT                                                        WTGDRISK
043000*                                                                 WTGDRISK
043100***      SCHREIBEN KONTEN-DRUCKDATEI                              WTGDRISK
043200*                                                                 WTGDRISK
043300     SKIP2                                                        WTGDRISK
043400 WRITE-DATEN                                                      WTGDRISK
043500     SECTION.                                                     WTGDRISK
043600                                                                  WTGDRISK
043700     INITIALIZE CDFILE00                                          WTGDRISK
043800     SET        FI00F-WRITE         TO     TRUE                   WTGDRISK
043900     SET        FI00SF-SEQ          TO     TRUE                   WTGDRISK
044000     MOVE      'AUS01  '            TO     FI00U-DDNAME           WTGDRISK
044100                                                                  WTGDRISK
044200     MOVE      'DCFILE00'           TO     PROGRAMM               WTGDRISK
044300     CALL       PROGRAMM            USING  CDFILE00,              WTGDRISK
044400                                           AUS01                  WTGDRISK
044500                                                                  WTGDRISK
044600     IF         FI00RC-ABEND                                      WTGDRISK
044700     THEN                                                         WTGDRISK
044800       PERFORM  PROGRAMM-ABBRUCH                                  WTGDRISK
044900     END-IF                                                       WTGDRISK
045000                                                                  WTGDRISK
045100     .                                                            WTGDRISK
045200                                                                  WTGDRISK
045300 END-SECTION.                                                     WTGDRISK
045400     EXIT.                                                        WTGDRISK
045500     EJECT                                                        WTGDRISK
045600*                                                                 WTGDRISK
045700***      ERÖFFNEN DATEIEN                                         WTGDRISK
045800*                                                                 WTGDRISK
045900     SKIP2                                                        WTGDRISK
046000 OPEN-DCFILE00                                                    WTGDRISK
046100     SECTION.                                                     WTGDRISK
046200                                                                  WTGDRISK
046300     CALL        'DCPTRTAB'       USING    PARM-PTR,              WTGDRISK
046400                                           TAB-FILE-D             WTGDRISK
046500     SET          ADDRESS OF TAB-FILE-S    TO   PARM-PTR          WTGDRISK
046600                                                                  WTGDRISK
046700     COMPUTE      TAB-FILE-MAX      =      LENGTH OF TAB-FILE-D   WTGDRISK
046800                                    /      LENGTH OF TAB-FILE     WTGDRISK
046900                                                                  WTGDRISK
047000                                                                  WTGDRISK
047100     PERFORM      WITH TEST         BEFORE                        WTGDRISK
047200     VARYING      TFI-I             FROM   1  BY  1               WTGDRISK
047300     UNTIL        TFI-I             >      TAB-FILE-MAX           WTGDRISK
047400                                                                  WTGDRISK
047500       MOVE       TFI-FUNK(TFI-I)   TO     FI00FUNK               WTGDRISK
047600       MOVE       TFI-SUBF(TFI-I)   TO     FI00SUBF               WTGDRISK
047700       MOVE       TFI-SUBFO(TFI-I)  TO     FI00SUBF-OPEN          WTGDRISK
047800       MOVE       TFI-DDN(TFI-I)    TO     FI00U-DDNAME           WTGDRISK
047900       MOVE       TFI-KEYP(TFI-I)   TO     FI00U-KEYP             WTGDRISK
048000       MOVE       TFI-KEYL(TFI-I)   TO     FI00U-KEYL             WTGDRISK
048100                                                                  WTGDRISK
048200       MOVE      'DCFILE00'         TO     PROGRAMM               WTGDRISK
048300       CALL       PROGRAMM          USING  CDFILE00               WTGDRISK
048400                                                                  WTGDRISK
048500       IF         FI00RC-ABEND                                    WTGDRISK
048600       THEN                                                       WTGDRISK
048700         PERFORM  PROGRAMM-ABBRUCH                                WTGDRISK
048800       END-IF                                                     WTGDRISK
048900                                                                  WTGDRISK
049000     END-PERFORM                                                  WTGDRISK
049100                                                                  WTGDRISK
049200     .                                                            WTGDRISK
049300                                                                  WTGDRISK
049400 END-SECTION.                                                     WTGDRISK
049500     EXIT.                                                        WTGDRISK
049600     EJECT                                                        WTGDRISK
049700*                                                                 WTGDRISK
049800***      SCHLIESSEN DATEIEN                                       WTGDRISK
049900*                                                                 WTGDRISK
050000     SKIP2                                                        WTGDRISK
050100 CLOSE-DCFILE00                                                   WTGDRISK
050200     SECTION.                                                     WTGDRISK
050300                                                                  WTGDRISK
050400     INITIALIZE CDFILE00                                          WTGDRISK
050500     SET        FI00F-CLOSE-ALL     TO     TRUE                   WTGDRISK
050600                                                                  WTGDRISK
050700     MOVE      'DCFILE00'           TO     PROGRAMM               WTGDRISK
050800     CALL       PROGRAMM            USING  CDFILE00               WTGDRISK
050900                                                                  WTGDRISK
051000     IF         FI00RC-ABEND                                      WTGDRISK
051100     THEN                                                         WTGDRISK
051200       PERFORM  PROGRAMM-ABBRUCH                                  WTGDRISK
051300     END-IF                                                       WTGDRISK
051400                                                                  WTGDRISK
051500     .                                                            WTGDRISK
051600                                                                  WTGDRISK
051700 END-SECTION.                                                     WTGDRISK
051800     EXIT.                                                        WTGDRISK
051900     EJECT                                                        WTGDRISK
052000*                                                                 WTGDRISK
052100***      AUFRUFEN STANDARD FEHLERROUTINEN                         WTGDRISK
052200*                                                                 WTGDRISK
052300     SKIP2                                                        WTGDRISK
052400     METEX-ERROR                                                  WTGDRISK
052500     END-METEX                                                    WTGDRISK
052600     EJECT                                                        WTGDRISK
052700*                                                                 WTGDRISK
052800*                                                                 WTGDRISK
052900*                                                                 WTGDRISK
053000***      PROGRAMMABBRUCH                                          WTGDRISK
053100*                                                                 WTGDRISK
053200     SKIP2                                                        WTGDRISK
053300 PROGRAMM-ABBRUCH                                                 WTGDRISK
053400     SECTION.                                                     WTGDRISK
053500                                                                  WTGDRISK
053600     DISPLAY   PROGNAME,                                          WTGDRISK
053700              ' ABEND: FEHLERHINWEIS AUF SYSPRINT BEACHTEN'       WTGDRISK
053800       UPON    CONSOLE                                            WTGDRISK
053900                                                                  WTGDRISK
054000                                                                  WTGDRISK
054100     EVALUATE  TRUE                                               WTGDRISK
054200                                                                  WTGDRISK
054300       WHEN    DUMP-PRINT                                         WTGDRISK
054400         MOVE  3001                 TO     DUMP-CODE              WTGDRISK
054500         MOVE 'ILBOABN0'            TO     PROGRAMM               WTGDRISK
054600         CALL  PROGRAMM             USING  DUMP-CODE              WTGDRISK
054700                                                                  WTGDRISK
054800       WHEN    OTHER                                              WTGDRISK
054900         MOVE  3001                 TO     RETURN-CODE            WTGDRISK
055000         STOP  RUN                                                WTGDRISK
055100                                                                  WTGDRISK
055200     END-EVALUATE                                                 WTGDRISK
055300                                                                  WTGDRISK
055400     .                                                            WTGDRISK
055500                                                                  WTGDRISK
055600     SKIP3                                                        WTGDRISK
055700     SKIP3                                                        WTGDRISK
055800*                                                                 WTGDRISK
055900***      Q U E L L E N P R O G R A M M E N D E                    WTGDRISK
056000*                                                                 WTGDRISK
056100     SKIP3                                                        WTGDRISK
056200 END PROGRAM  WTGDRISK.                                           WTGDRISK
