000100*                                                                 WTGSKR00
000200***      E  R  K  E  N  N  U  N  G  S  T  E  I  L                 WTGSKR00
000300*                                                                 WTGSKR00
000400     SKIP3                                                        WTGSKR00
000500 IDENTIFICATION DIVISION.                                         WTGSKR00
000600 PROGRAM-ID.                     WTGSKR00.                        WTGSKR00
000700     SKIP3                                                        WTGSKR00
000800*                                                                 WTGSKR00
000900*    ERSTELLT VON:     HEß                                        WTGSKR00
001000*    ERSTELLT AM :     24.11.2015                                 WTGSKR00
001100*                                                                 WTGSKR00
001200*    BESCHREIBUNG:     KONTENREGISTER KAPITAL ZU/ABFLUSS          WTGSKR00
001300*                                                                 WTGSKR00
001400*                                                                 WTGSKR00
001500***************************************************************** WTGSKR00
001600*                     MODIFICATIONS LOG                         * WTGSKR00
001700***************************************************************** WTGSKR00
001800* CODE        AUTHOR       DATE                                 * WTGSKR00
001900* ----------  -----------  ----------  -------------------------- WTGSKR00
002000* ITBC-61453  ERNST D.     2022-03-10  AUSFG-NR              221W WTGSKR00
002100***************************************************************** WTGSKR00
002200*                                                                 WTGSKR00
002300*                                                                 WTGSKR00
002400     SKIP3                                                        WTGSKR00
002500 TITLE 'KONTENREGISTER KAPITAL ZU/ABFLUSS           '             WTGSKR00
002600     SKIP3                                                        WTGSKR00
002700*                                                                 WTGSKR00
002800***      M  A  S  C  H  I  N  E  N  T  E  I  L                    WTGSKR00
002900*                                                                 WTGSKR00
003000     SKIP3                                                        WTGSKR00
003100 ENVIRONMENT DIVISION.                                            WTGSKR00
003200     SKIP3                                                        WTGSKR00
003300*                                                                 WTGSKR00
003400***      H A R D W A R E  -  B E S C H R E I B U N G              WTGSKR00
003500*                                                                 WTGSKR00
003600     SKIP3                                                        WTGSKR00
003700 CONFIGURATION SECTION.                                           WTGSKR00
003800     SKIP3                                                        WTGSKR00
003900 SOURCE-COMPUTER.                                                 WTGSKR00
004000     IBM-370                                                      WTGSKR00
004100     .                                                            WTGSKR00
004200 OBJECT-COMPUTER.                                                 WTGSKR00
004300     IBM-370                                                      WTGSKR00
004400     .                                                            WTGSKR00
004500 SPECIAL-NAMES.                                                   WTGSKR00
004600     CONSOLE           IS   CONSOLE                               WTGSKR00
004700     DECIMAL-POINT     IS   COMMA                                 WTGSKR00
004800     .                                                            WTGSKR00
004900     EJECT                                                        WTGSKR00
005000*                                                                 WTGSKR00
005100***      D  A  T  E  N  T  E  I  L                                WTGSKR00
005200*                                                                 WTGSKR00
005300     SKIP3                                                        WTGSKR00
005400 DATA DIVISION.                                                   WTGSKR00
005500     SKIP3                                                        WTGSKR00
005600*                                                                 WTGSKR00
005700***      D A T E N  -  B E S C H R E I B U N G                    WTGSKR00
005800*                                                                 WTGSKR00
005900     SKIP3                                                        WTGSKR00
006000 WORKING-STORAGE SECTION.                                         WTGSKR00
006100     SKIP3                                                        WTGSKR00
006200*                                                                 WTGSKR00
006300***      ALLGEMEINE FELDER                                        WTGSKR00
006400*                                                                 WTGSKR00
006500     SKIP2                                                        WTGSKR00
006600 01  CJTFIXD.                                                     WTGSKR00
006700                                                                  WTGSKR00
006800     COPY  CJTFIXD  REPLACING  'PROGNAME' BY 'WTGSKR00'.          WTGSKR00
006900     EJECT                                                        WTGSKR00
007000*                                                                 WTGSKR00
007100***      PARAMETERLEISTE DCDATI00  -  DATUMS-ERMITTLUNG           WTGSKR00
007200*                                                                 WTGSKR00
007300     SKIP2                                                        WTGSKR00
007400 01  CDDATI00.                                                    WTGSKR00
007500                                                                  WTGSKR00
007600     COPY  CDDATI00.                                              WTGSKR00
007700     EJECT                                                        WTGSKR00
007800*                                                                 WTGSKR00
007900***      PARAMETERLEISTE DCNUMFLT  -  NUMERISCH FILTER            WTGSKR00
008000*                                                                 WTGSKR00
008100     SKIP2                                                        WTGSKR00
008200 01  CDNUMFLT.                                                    WTGSKR00
008300                                                                  WTGSKR00
008400     COPY  CDNUMFLT.                                              WTGSKR00
008500     EJECT                                                        WTGSKR00
008600*                                                                 WTGSKR00
008700***      HILFSFELDER UND KONSTANTE.                               WTGSKR00
008800*                                                                 WTGSKR00
008900     SKIP2                                                        WTGSKR00
009000 01  HILF-UND-KONST.                                              WTGSKR00
009100                                                                  WTGSKR00
009200     05  HF-LAENGE               PIC S9(009)        BINARY.       WTGSKR00
009300     05  HF-DEPOT                PIC  9(011).                     WTGSKR00
009400     05  HF-REFERENZ             PIC  X(200).                     WTGSKR00
009500                                                                  WTGSKR00
009600*                       *  HILFSFELDER ZUR STRING-BEARBEITUNG     WTGSKR00
009700     05  HF-01                   PIC  X(080).                     WTGSKR00
009800                                                                  WTGSKR00
009900*                       *  RECHENFELDER                           WTGSKR00
010000     05  RF-01                   PIC S9(015)V9(2) PACKED-DECIMAL. WTGSKR00
010100                                                                  WTGSKR00
010200     SKIP3                                                        WTGSKR00
010300     SKIP3                                                        WTGSKR00
010400     EJECT                                                        WTGSKR00
010500*                                                                 WTGSKR00
010600***      ALLGEMEINE PROGRAMMSCHALTER                              WTGSKR00
010700*                                                                 WTGSKR00
010800     SKIP2                                                        WTGSKR00
010900                                                                  WTGSKR00
011000     05  HF-AUSGEBEN-JN          PIC  X(001).                     WTGSKR00
011100       88  AUSGEBEN-J          VALUE 'J'.                         WTGSKR00
011200       88  AUSGEBEN-N          VALUE 'N'.                         WTGSKR00
011300     EJECT                                                        WTGSKR00
011400*                                                                 WTGSKR00
011500***      D A T E I  -  V E R A R B E I T U N G                    WTGSKR00
011600*                                                                 WTGSKR00
011700     SKIP3                                                        WTGSKR00
011800*                                                                 WTGSKR00
011900***      PARAMETERLEISTE DCFILE00  -  DATEI-ZUGRIFFE              WTGSKR00
012000*                                                                 WTGSKR00
012100     SKIP2                                                        WTGSKR00
012200 01  CDFILE00.                                                    WTGSKR00
012300                                                                  WTGSKR00
012400     COPY  CDFILE00.                                              WTGSKR00
012500     EJECT                                                        WTGSKR00
012600*                                                                 WTGSKR00
012700***      VERARBEITUNGS-TABELLE DCFILE00  -  DATEI-ZUGRIFFE        WTGSKR00
012800*                                                                 WTGSKR00
012900     SKIP2                                                        WTGSKR00
013000 01  TAB-FILE-D.                                                  WTGSKR00
013100                                                                  WTGSKR00
013200     05  PIC  X(021)             VALUE  'EIN01   ,11, ,000,000'.  WTGSKR00
013300     05  PIC  X(021)             VALUE  'AUS01   ,31, ,000,000'.  WTGSKR00
013400                                                                  WTGSKR00
013500     SKIP2                                                        WTGSKR00
013600     SKIP2                                                        WTGSKR00
013700 01  TAB-FILE-H.                                                  WTGSKR00
013800                                                                  WTGSKR00
013900     05  TAB-FILE-MAX            PIC  9(008)      BINARY          WTGSKR00
014000                                                  VALUE  ZERO.    WTGSKR00
014100     EJECT                                                        WTGSKR00
014200*                                                                 WTGSKR00
014300***      STATUS-CODES FÜR PRÜFEN DATEI-ZUGRIFFE                   WTGSKR00
014400*                                                                 WTGSKR00
014500     SKIP2                                                        WTGSKR00
014600 01  STATUS-CODES.                                                WTGSKR00
014700     SKIP2                                                        WTGSKR00
014800     05  EIN01-STATUS            PIC  X(001)      VALUE '0'.      WTGSKR00
014900       88  EIN01-OKAY            VALUE  '0'.                      WTGSKR00
015000       88  EIN01-EOF             VALUE  '1'.                      WTGSKR00
015100       88  EIN01-NOT             VALUE  '2'.                      WTGSKR00
015200       88  EIN01-DUP             VALUE  '3'.                      WTGSKR00
015300       88  EIN01-NOK             VALUE  '1' THRU '9'.             WTGSKR00
015400     EJECT                                                        WTGSKR00
015500*                                                                 WTGSKR00
015600***      S T R U K T U R  -  B E S C H R E I B U N G              WTGSKR00
015700*                                                                 WTGSKR00
015800     SKIP3                                                        WTGSKR00
015900*                                                                 WTGSKR00
016000***      EIN01 - DATEN AUS DB2                                    WTGSKR00
016100*                                                                 WTGSKR00
016200     SKIP2                                                        WTGSKR00
016300 01  EBER01.                                                      WTGSKR00
016400*                                                                 WTGSKR00
016500*                       *  INSTITUT 1                             WTGSKR00
016600       15  E01-INST1             PIC  X(004).                     WTGSKR00
016700*                       *  FILLER                                 WTGSKR00
016800       15  FILLER                PIC  X(001).                     WTGSKR00
016900*                       *  DEPOT 1                                WTGSKR00
017000       15  E01-DEPOT1            PIC  X(011).                     WTGSKR00
017100*                       *  FILLER                                 WTGSKR00
017200       15  FILLER                PIC  X(001).                     WTGSKR00
017300*                       *  DATUM                                  WTGSKR00
017400       15  E01-DATUM             PIC  X(008).                     WTGSKR00
017500*                       *  FILLER                                 WTGSKR00
017600       15  FILLER                PIC  X(001).                     WTGSKR00
017700*                       *  BETRAG                                 WTGSKR00
017800       15  E01-BETRAG            PIC  X(020).                     WTGSKR00
017900*                       *  FILLER                                 WTGSKR00
018000       15  FILLER                PIC  X(001).                     WTGSKR00
018100*                       *  INSTITUT 2                             WTGSKR00
018200       15  E01-INST2             PIC  X(004).                     WTGSKR00
018300*                       *  FILLER                                 WTGSKR00
018400       15  FILLER                PIC  X(001).                     WTGSKR00
018500*                       *  DEPOT 2                                WTGSKR00
018600       15  E01-DEPOT2            PIC  X(035).                     WTGSKR00
018700*                       *  FILLER                                 WTGSKR00
018800       15  FILLER                PIC  X(001).                     WTGSKR00
018900*                       *  LIEFER-INSTITUT                        WTGSKR00
019000       15  E01-L-INST            PIC  X(035).                     WTGSKR00
019100*                       *  FILLER                                 WTGSKR00
019200       15  FILLER                PIC  X(001).                     WTGSKR00
019300*                       *  LIEFER-DEPOTBE-BIC                     WTGSKR00
019400       15  E01-L-BIC             PIC  X(035).                     WTGSKR00
019500*                       *  FILLER                                 WTGSKR00
019600       15  FILLER                PIC  X(001).                     WTGSKR00
019700*                       *  PSET                                   WTGSKR00
019800       15  E01-PSET              PIC  X(035).                     WTGSKR00
019900*                       *  FILLER                                 WTGSKR00
020000       15  FILLER                PIC  X(001).                     WTGSKR00
020100*                       *  GESCHAEFTSART                          WTGSKR00
020200       15  E01-GESCHART          PIC  X(004).                     WTGSKR00
020300*                       *  FILLER                                 WTGSKR00
020400       15  FILLER                PIC  X(001).                     WTGSKR00
020500*                       *  POSIT-ID                               WTGSKR00
020600       15  E01-POSIT-ID          PIC  X(016).                     WTGSKR00
020700*                       *  FILLER                                 WTGSKR00
020800       15  FILLER                PIC  X(001).                     WTGSKR00
020900*                       *  AUSFÜHRUNGSNUMMER (NUM 9)              WTGSKR00
021000       15  E01-AUSFG-NR          PIC  9(009).                     WTGSKR00
021100*                       *  FILLER                                 WTGSKR00
021200       15  FILLER                PIC  X(001).                     WTGSKR00
021300                                                                  WTGSKR00
021400     EJECT                                                        WTGSKR00
021500*                                                                 WTGSKR00
021600***      AUS01  DWH-BESTAND                                       WTGSKR00
021700*                                                                 WTGSKR00
021800     SKIP2                                                        WTGSKR00
021900 01  ABER01.                                                      WTGSKR00
022000*                                                                 WTGSKR00
022100*                       *  INSTITUT 1                             WTGSKR00
022200       15  A01-INST1             PIC  X(004).                     WTGSKR00
022300*                       *  FILLER                                 WTGSKR00
022400       15  FILLER                PIC  X(001).                     WTGSKR00
022500*                       *  DEPOT 1                                WTGSKR00
022600       15  A01-DEPOT1            PIC  X(011).                     WTGSKR00
022700*                       *  FILLER                                 WTGSKR00
022800       15  FILLER                PIC  X(001).                     WTGSKR00
022900*                       *  REFERENZ 1                             WTGSKR00
023000       15  A01-REF1              PIC  X(200).                     WTGSKR00
023100*                       *  FILLER                                 WTGSKR00
023200       15  FILLER                PIC  X(001).                     WTGSKR00
023300*                       *  DATUM                                  WTGSKR00
023400       15  A01-DATUM             PIC  X(008).                     WTGSKR00
023500*                       *  FILLER                                 WTGSKR00
023600       15  FILLER                PIC  X(001).                     WTGSKR00
023700*                       *  BETRAG                                 WTGSKR00
023800       15  A01-BETRAG            PIC  X(020).                     WTGSKR00
023900*                       *  FILLER                                 WTGSKR00
024000       15  FILLER                PIC  X(001).                     WTGSKR00
024100*                       *  INSTITUT 2                             WTGSKR00
024200       15  A01-INST2             PIC  X(004).                     WTGSKR00
024300*                       *  FILLER                                 WTGSKR00
024400       15  FILLER                PIC  X(001).                     WTGSKR00
024500*                       *  DEPOT 2                                WTGSKR00
024600       15  A01-DEPOT2            PIC  X(035).                     WTGSKR00
024700*                       *  FILLER                                 WTGSKR00
024800       15  FILLER                PIC  X(001).                     WTGSKR00
024900*                       *  REFERENZ 2                             WTGSKR00
025000       15  A01-REF2              PIC  X(200).                     WTGSKR00
025100*                       *  FILLER                                 WTGSKR00
025200       15  FILLER                PIC  X(001).                     WTGSKR00
025300*                       *  LAND                                   WTGSKR00
025400       15  A01-LAND              PIC  X(002).                     WTGSKR00
025500*                       *  FILLER                                 WTGSKR00
025600       15  FILLER                PIC  X(001).                     WTGSKR00
025700*                       *  POSIT-ID                               WTGSKR00
025800       15  A01-POSIT-ID          PIC  X(032).                     WTGSKR00
025900*                       *  FILLER                                 WTGSKR00
026000       15  FILLER                PIC  X(001).                     WTGSKR00
026100*                       *  AUSFÜHRUNGSNUMMER (NUM 8)              WTGSKR00
026200       15  A01-AUSFG-NR          PIC  9(008).                     WTGSKR00
026300*                       *  FILLER                                 WTGSKR00
026400       15  FILLER                PIC  X(001).                     WTGSKR00
026500     EJECT                                                        WTGSKR00
026600*                                                                 WTGSKR00
026700***      E X T E R N E   D A T E N                                WTGSKR00
026800*                                                                 WTGSKR00
026900     SKIP3                                                        WTGSKR00
027000 LINKAGE SECTION.                                                 WTGSKR00
027100     SKIP3                                                        WTGSKR00
027200*                                                                 WTGSKR00
027300***      D C F I L E 0 0  -  B E S C H R E I B U N G              WTGSKR00
027400*                                                                 WTGSKR00
027500     SKIP2                                                        WTGSKR00
027600 01  TAB-FILE-S.                                                  WTGSKR00
027700                                                                  WTGSKR00
027800     05  TAB-FILE                OCCURS           1 TO 70         WTGSKR00
027900                                 DEPENDING ON     TAB-FILE-MAX    WTGSKR00
028000                                 INDEXED BY       TFI-I.          WTGSKR00
028100       10  TFI-DDN               PIC  X(008).                     WTGSKR00
028200       10  FILLER                PIC  X(001).                     WTGSKR00
028300       10  TFI-FUNK              PIC  X(001).                     WTGSKR00
028400       10  TFI-SUBF              PIC  X(001).                     WTGSKR00
028500       10  FILLER                PIC  X(001).                     WTGSKR00
028600       10  TFI-SUBFO             PIC  X(001).                     WTGSKR00
028700       10  FILLER                PIC  X(001).                     WTGSKR00
028800       10  TFI-KEYP              PIC  9(003).                     WTGSKR00
028900       10  FILLER                PIC  X(001).                     WTGSKR00
029000       10  TFI-KEYL              PIC  9(003).                     WTGSKR00
029100     EJECT                                                        WTGSKR00
029200*                                                                 WTGSKR00
029300***      P  R  O  Z  E  D  U  R  T  E  I  L                       WTGSKR00
029400*                                                                 WTGSKR00
029500     SKIP3                                                        WTGSKR00
029600 PROCEDURE DIVISION                                               WTGSKR00
029700     .                                                            WTGSKR00
029800     SKIP3                                                        WTGSKR00
029900*                                                                 WTGSKR00
030000***      H A U P T P R O G R A M M                                WTGSKR00
030100*                                                                 WTGSKR00
030200     SKIP3                                                        WTGSKR00
030300 HAUPTPROGRAMM                                                    WTGSKR00
030400     SECTION.                                                     WTGSKR00
030500                                                                  WTGSKR00
030600     PERFORM    VORLAUF                                           WTGSKR00
030700                                                                  WTGSKR00
030800     PERFORM    VERARBEITUNG                                      WTGSKR00
030900                                                                  WTGSKR00
031000     PERFORM    SCHLUSSROUTINE                                    WTGSKR00
031100     MOVE       ZEROES                      TO  RETURN-CODE       WTGSKR00
031200     STOP       RUN.                                              WTGSKR00
031300     EJECT                                                        WTGSKR00
031400*                                                                 WTGSKR00
031500***      U N T E R P R O G R A M M E                              WTGSKR00
031600*                                                                 WTGSKR00
031700     SKIP3                                                        WTGSKR00
031800*                                                                 WTGSKR00
031900***      V O R L A U F                                            WTGSKR00
032000*                                                                 WTGSKR00
032100     SKIP3                                                        WTGSKR00
032200 VORLAUF                                                          WTGSKR00
032300     SECTION.                                                     WTGSKR00
032400                                                                  WTGSKR00
032500     PERFORM    FIXDATEN-INITIALISIEREN                           WTGSKR00
032600     SET        ENV-BATCH           TO     TRUE                   WTGSKR00
032700                                                                  WTGSKR00
032800     MOVE      'DCDATI00'           TO     PROGRAMM               WTGSKR00
032900     CALL       PROGRAMM            USING  CDDATI00               WTGSKR00
033000                                                                  WTGSKR00
033100     PERFORM    OPEN-DCFILE00                                     WTGSKR00
033200                                                                  WTGSKR00
033300     .                                                            WTGSKR00
033400                                                                  WTGSKR00
033500 VORLAUF-END.                                                     WTGSKR00
033600     EXIT.                                                        WTGSKR00
033700     EJECT                                                        WTGSKR00
033800*                                                                 WTGSKR00
033900***      VERARBEITUNG                                             WTGSKR00
034000*                                                                 WTGSKR00
034100     SKIP2                                                        WTGSKR00
034200 VERARBEITUNG                                                     WTGSKR00
034300     SECTION.                                                     WTGSKR00
034400                                                                  WTGSKR00
034500     PERFORM        READNEXT-EIN01                                WTGSKR00
034600                                                                  WTGSKR00
034700     PERFORM        WITH TEST BEFORE                              WTGSKR00
034800     UNTIL          EIN01-NOK                                     WTGSKR00
034900                                                                  WTGSKR00
035000       PERFORM      BEFUELLEN-ABER01                              WTGSKR00
035100       IF           AUSGEBEN-J                                    WTGSKR00
035200       THEN                                                       WTGSKR00
035300         PERFORM    WRITE-AUS01                                   WTGSKR00
035400       END-IF                                                     WTGSKR00
035500                                                                  WTGSKR00
035600       PERFORM      READNEXT-EIN01                                WTGSKR00
035700                                                                  WTGSKR00
035800     END-PERFORM                                                  WTGSKR00
035900                                                                  WTGSKR00
036000     .                                                            WTGSKR00
036100                                                                  WTGSKR00
036200 VERARBEITUNG-END.                                                WTGSKR00
036300     EXIT.                                                        WTGSKR00
036400     EJECT                                                        WTGSKR00
036500*                                                                 WTGSKR00
036600***      BEFUELLEN ABER01                                         WTGSKR00
036700*                                                                 WTGSKR00
036800     SKIP3                                                        WTGSKR00
036900 BEFUELLEN-ABER01                                                 WTGSKR00
037000     SECTION.                                                     WTGSKR00
037100                                                                  WTGSKR00
037200     MOVE ALL    X'05'             TO  ABER01                     WTGSKR00
037300     INITIALIZE  ABER01                                           WTGSKR00
037400     INITIALIZE  HF-DEPOT                                         WTGSKR00
037500     INITIALIZE  HF-REFERENZ                                      WTGSKR00
037600     SET         AUSGEBEN-N        TO  TRUE                       WTGSKR00
037700                                                                  WTGSKR00
037800     MOVE        E01-DEPOT2        TO  HF-01                      WTGSKR00
037900     PERFORM     AUFRUF-DCNUMFLT                                  WTGSKR00
038000     MOVE        RF-01             TO  HF-DEPOT                   WTGSKR00
038100                                                                  WTGSKR00
038200     IF          E01-POSIT-ID   NOT =  SPACES                     WTGSKR00
038300     THEN                                                         WTGSKR00
038400       MOVE      16                TO  HF-LAENGE                  WTGSKR00
038500       CALL     'DCKONV21'      USING  E01-POSIT-ID               WTGSKR00
038600                                      ,HF-LAENGE                  WTGSKR00
038700                                      ,A01-POSIT-ID               WTGSKR00
038800     ELSE                                                         WTGSKR00
038900       MOVE      SPACES            TO  A01-POSIT-ID               WTGSKR00
039000     END-IF                                                       WTGSKR00
039100                                                                  WTGSKR00
039200     STRING      E01-L-INST '/' E01-L-BIC '/' E01-PSET            WTGSKR00
039300     DELIMITED BY SIZE                                            WTGSKR00
039400     INTO        HF-REFERENZ                                      WTGSKR00
039500     END-STRING                                                   WTGSKR00
039600                                                                  WTGSKR00
039700     EVALUATE    E01-GESCHART                                     WTGSKR00
039800       WHEN     'FRLI'                                            WTGSKR00
039900       WHEN     'LZ  '                                            WTGSKR00
040000       WHEN     'AF  '                                            WTGSKR00
040100         MOVE    E01-INST1         TO  A01-INST1                  WTGSKR00
040200         MOVE    E01-DEPOT1        TO  A01-DEPOT1                 WTGSKR00
040300         IF      HF-DEPOT       NOT =  ZERO                       WTGSKR00
040400         THEN                                                     WTGSKR00
040500           MOVE  E01-INST2         TO  A01-INST2                  WTGSKR00
040600           MOVE  HF-DEPOT          TO  A01-DEPOT2                 WTGSKR00
040700         END-IF                                                   WTGSKR00
040800         MOVE    HF-REFERENZ       TO  A01-REF2                   WTGSKR00
040900                                                                  WTGSKR00
041000         MOVE    E01-PSET(5:2)     TO  A01-LAND                   WTGSKR00
041100                                                                  WTGSKR00
041200         MOVE    SPACE             TO  E01-BETRAG(1:1)            WTGSKR00
041300                                                                  WTGSKR00
041400         IF      A01-INST1      NOT =  A01-INST2                  WTGSKR00
041500         OR      A01-DEPOT1     NOT =  A01-DEPOT2                 WTGSKR00
041600         THEN                                                     WTGSKR00
041700           SET   AUSGEBEN-J        TO  TRUE                       WTGSKR00
041800         END-IF                                                   WTGSKR00
041900                                                                  WTGSKR00
042000       WHEN      OTHER                                            WTGSKR00
042100         MOVE    E01-INST1         TO  A01-INST2                  WTGSKR00
042200         MOVE    E01-DEPOT1        TO  A01-DEPOT2                 WTGSKR00
042300         IF      HF-DEPOT       NOT =  ZERO                       WTGSKR00
042400         THEN                                                     WTGSKR00
042500           MOVE  E01-INST2         TO  A01-INST1                  WTGSKR00
042600           MOVE  HF-DEPOT          TO  A01-DEPOT1                 WTGSKR00
042700         END-IF                                                   WTGSKR00
042800         MOVE    HF-REFERENZ       TO  A01-REF1                   WTGSKR00
042900                                                                  WTGSKR00
043000         MOVE    E01-PSET(5:2)     TO  A01-LAND                   WTGSKR00
043100         IF      E01-L-BIC(1:4)     = 'BIC:'                      WTGSKR00
043200         THEN                                                     WTGSKR00
043300           MOVE  E01-L-BIC(9:2)    TO  A01-LAND                   WTGSKR00
043400         END-IF                                                   WTGSKR00
043500         IF      A01-LAND           = 'CH'                        WTGSKR00
043600         OR      A01-LAND           = 'LI'                        WTGSKR00
043700         THEN                                                     WTGSKR00
043800           SET   AUSGEBEN-J        TO  TRUE                       WTGSKR00
043900         END-IF                                                   WTGSKR00
044000     END-EVALUATE                                                 WTGSKR00
044100                                                                  WTGSKR00
044200     MOVE        E01-DATUM         TO  A01-DATUM                  WTGSKR00
044300     MOVE        E01-BETRAG        TO  A01-BETRAG                 WTGSKR00
044400     MOVE        E01-AUSFG-NR      TO  A01-AUSFG-NR               WTGSKR00
044500                                                                  WTGSKR00
044600     .                                                            WTGSKR00
044700                                                                  WTGSKR00
044800 BEFUELLEN-ABER01-END.                                            WTGSKR00
044900     EXIT.                                                        WTGSKR00
045000     EJECT                                                        WTGSKR00
045100*                                                                 WTGSKR00
045200***      DCNUMFLT - NUMERISCH FILTERN                             WTGSKR00
045300*                                                                 WTGSKR00
045400     SKIP2                                                        WTGSKR00
045500 AUFRUF-DCNUMFLT                                                  WTGSKR00
045600     SECTION.                                                     WTGSKR00
045700                                                                  WTGSKR00
045800     INITIALIZE   DNUMFLT                                         WTGSKR00
045900                                                                  WTGSKR00
046000     MOVE         HF-01             TO    NUM-UEB-FELD            WTGSKR00
046100     MOVE        'BL,.-'            TO    NUM-UEB-GTZ             WTGSKR00
046200                                                                  WTGSKR00
046300     MOVE        'DCNUMFLT'         TO    PROGRAMM                WTGSKR00
046400                                                                  WTGSKR00
046500     CALL         PROGRAMM          USING KCENV-BATCH,            WTGSKR00
046600                                          CDNUMFLT                WTGSKR00
046700                                                                  WTGSKR00
046800     COMPUTE      RF-01 = NUM-EMPF-ZAHL-P                         WTGSKR00
046900                           / (10 ** NUM-EMPF-ZAHL-ANZKOM)         WTGSKR00
047000                                                                  WTGSKR00
047100     .                                                            WTGSKR00
047200                                                                  WTGSKR00
047300 AUFRUF-DCNUMFLT-END.                                             WTGSKR00
047400     EXIT.                                                        WTGSKR00
047500     EJECT                                                        WTGSKR00
047600                                                                  WTGSKR00
047700*                                                                 WTGSKR00
047800***      S C H L U S S R O U T I N E                              WTGSKR00
047900*                                                                 WTGSKR00
048000     SKIP3                                                        WTGSKR00
048100 SCHLUSSROUTINE                                                   WTGSKR00
048200     SECTION.                                                     WTGSKR00
048300                                                                  WTGSKR00
048400     PERFORM     CLOSE-DCFILE00                                   WTGSKR00
048500                                                                  WTGSKR00
048600     .                                                            WTGSKR00
048700                                                                  WTGSKR00
048800 SCHLUSSROUTINE-END.                                              WTGSKR00
048900     EXIT.                                                        WTGSKR00
049000     EJECT                                                        WTGSKR00
049100**** ************************************************************ WTGSKR00
049200****                                                              WTGSKR00
049300***      HILFS- & TECHNISCHE ROUTINEN                             WTGSKR00
049400****                                                              WTGSKR00
049500**** ************************************************************ WTGSKR00
049600     SKIP2                                                        WTGSKR00
049700*                                                                 WTGSKR00
049800***      S T A N D A R D R O U T I N E N                          WTGSKR00
049900*                                                                 WTGSKR00
050000     SKIP3                                                        WTGSKR00
050100*---------------------------------------------------------------* WTGSKR00
050200*    *** ACHTUNG ***                                            * WTGSKR00
050300*    AB DIESEM ZEITPUNKT SIND NUR MEHR STANDARD-ROUTINEN ZU     * WTGSKR00
050400*    KODIEREN, DIE   K E I N E   APPLIKATIONSSPEZIFISCHE        * WTGSKR00
050500*    LOGIK ENTHALTEN DÜRFEN.                                    * WTGSKR00
050600*---------------------------------------------------------------* WTGSKR00
050700     SKIP3                                                        WTGSKR00
050800*                                                                 WTGSKR00
050900***      FIXDATEN INITIALISIEREN                                  WTGSKR00
051000*                                                                 WTGSKR00
051100     SKIP2                                                        WTGSKR00
051200 FIXDATEN-INITIALISIEREN                                          WTGSKR00
051300     SECTION.                                                     WTGSKR00
051400                                                                  WTGSKR00
051500     COPY      UJTFIXD.                                           WTGSKR00
051600     .                                                            WTGSKR00
051700                                                                  WTGSKR00
051800 FIXDATEN-INITIALISIEREN-END.                                     WTGSKR00
051900     EXIT.                                                        WTGSKR00
052000     EJECT                                                        WTGSKR00
052100*                                                                 WTGSKR00
052200***      LESEN EIN01                                              WTGSKR00
052300*                                                                 WTGSKR00
052400     SKIP2                                                        WTGSKR00
052500 READNEXT-EIN01                                                   WTGSKR00
052600     SECTION.                                                     WTGSKR00
052700                                                                  WTGSKR00
052800     INITIALIZE CDFILE00                                          WTGSKR00
052900     SET        FI00F-READ          TO     TRUE                   WTGSKR00
053000     SET        FI00SF-SEQ          TO     TRUE                   WTGSKR00
053100     MOVE      'EIN01'              TO     FI00U-DDNAME           WTGSKR00
053200                                                                  WTGSKR00
053300     MOVE      'DCFILE00'           TO     PROGRAMM               WTGSKR00
053400     CALL       PROGRAMM            USING  CDFILE00,              WTGSKR00
053500                                           EBER01                 WTGSKR00
053600                                                                  WTGSKR00
053700     MOVE       FI00RC              TO     EIN01-STATUS           WTGSKR00
053800                                                                  WTGSKR00
053900     IF         FI00RC-ABEND                                      WTGSKR00
054000     THEN                                                         WTGSKR00
054100       PERFORM  PROGRAMM-ABBRUCH                                  WTGSKR00
054200     END-IF                                                       WTGSKR00
054300                                                                  WTGSKR00
054400     .                                                            WTGSKR00
054500                                                                  WTGSKR00
054600 READNEXT-EIN01-END.                                              WTGSKR00
054700     EXIT.                                                        WTGSKR00
054800     EJECT                                                        WTGSKR00
054900*                                                                 WTGSKR00
055000***      SCHREIBEN AUS01                                          WTGSKR00
055100*                                                                 WTGSKR00
055200     SKIP2                                                        WTGSKR00
055300 WRITE-AUS01                                                      WTGSKR00
055400     SECTION.                                                     WTGSKR00
055500                                                                  WTGSKR00
055600     INITIALIZE CDFILE00                                          WTGSKR00
055700     SET        FI00F-WRITE         TO     TRUE                   WTGSKR00
055800     SET        FI00SF-SEQ          TO     TRUE                   WTGSKR00
055900     MOVE      'AUS01'              TO     FI00U-DDNAME           WTGSKR00
056000     MOVE       RECLNG              TO     FI00UE-RECL            WTGSKR00
056100                                                                  WTGSKR00
056200     MOVE      'DCFILE00'           TO     PROGRAMM               WTGSKR00
056300     CALL       PROGRAMM            USING  CDFILE00,              WTGSKR00
056400                                           ABER01                 WTGSKR00
056500                                                                  WTGSKR00
056600     IF         FI00RC-ABEND                                      WTGSKR00
056700     THEN                                                         WTGSKR00
056800       PERFORM  PROGRAMM-ABBRUCH                                  WTGSKR00
056900     END-IF                                                       WTGSKR00
057000                                                                  WTGSKR00
057100     .                                                            WTGSKR00
057200                                                                  WTGSKR00
057300 WRITE-AUS01-END.                                                 WTGSKR00
057400     EXIT.                                                        WTGSKR00
057500     EJECT                                                        WTGSKR00
057600*                                                                 WTGSKR00
057700***      ERÖFFNEN DATEIEN                                         WTGSKR00
057800*                                                                 WTGSKR00
057900     SKIP2                                                        WTGSKR00
058000 OPEN-DCFILE00                                                    WTGSKR00
058100     SECTION.                                                     WTGSKR00
058200                                                                  WTGSKR00
058300     CALL        'DCPTRTAB'       USING    PARM-PTR,              WTGSKR00
058400                                           TAB-FILE-D             WTGSKR00
058500     SET          ADDRESS OF TAB-FILE-S    TO   PARM-PTR          WTGSKR00
058600                                                                  WTGSKR00
058700     COMPUTE      TAB-FILE-MAX      =      LENGTH OF TAB-FILE-D   WTGSKR00
058800                                    /      LENGTH OF TAB-FILE     WTGSKR00
058900                                                                  WTGSKR00
059000                                                                  WTGSKR00
059100     PERFORM      WITH TEST         BEFORE                        WTGSKR00
059200     VARYING      TFI-I             FROM   1  BY  1               WTGSKR00
059300     UNTIL        TFI-I             >      TAB-FILE-MAX           WTGSKR00
059400                                                                  WTGSKR00
059500       MOVE       TFI-FUNK(TFI-I)   TO     FI00FUNK               WTGSKR00
059600       MOVE       TFI-SUBF(TFI-I)   TO     FI00SUBF               WTGSKR00
059700       MOVE       TFI-SUBFO(TFI-I)  TO     FI00SUBF-OPEN          WTGSKR00
059800       MOVE       TFI-DDN(TFI-I)    TO     FI00U-DDNAME           WTGSKR00
059900       MOVE       TFI-KEYP(TFI-I)   TO     FI00U-KEYP             WTGSKR00
060000       MOVE       TFI-KEYL(TFI-I)   TO     FI00U-KEYL             WTGSKR00
060100                                                                  WTGSKR00
060200       MOVE      'DCFILE00'         TO     PROGRAMM               WTGSKR00
060300       CALL       PROGRAMM          USING  CDFILE00               WTGSKR00
060400                                                                  WTGSKR00
060500       IF         FI00RC-ABEND                                    WTGSKR00
060600       THEN                                                       WTGSKR00
060700         PERFORM  PROGRAMM-ABBRUCH                                WTGSKR00
060800       END-IF                                                     WTGSKR00
060900                                                                  WTGSKR00
061000     END-PERFORM                                                  WTGSKR00
061100                                                                  WTGSKR00
061200     .                                                            WTGSKR00
061300                                                                  WTGSKR00
061400 OPEN-DCFILE00-END.                                               WTGSKR00
061500     EXIT.                                                        WTGSKR00
061600     EJECT                                                        WTGSKR00
061700*                                                                 WTGSKR00
061800***      SCHLIESSEN DATEIEN                                       WTGSKR00
061900*                                                                 WTGSKR00
062000     SKIP2                                                        WTGSKR00
062100 CLOSE-DCFILE00                                                   WTGSKR00
062200     SECTION.                                                     WTGSKR00
062300                                                                  WTGSKR00
062400     INITIALIZE CDFILE00                                          WTGSKR00
062500     SET        FI00F-CLOSE-ALL     TO     TRUE                   WTGSKR00
062600                                                                  WTGSKR00
062700     MOVE      'DCFILE00'           TO     PROGRAMM               WTGSKR00
062800     CALL       PROGRAMM            USING  CDFILE00               WTGSKR00
062900                                                                  WTGSKR00
063000     IF         FI00RC-ABEND                                      WTGSKR00
063100     THEN                                                         WTGSKR00
063200       PERFORM  PROGRAMM-ABBRUCH                                  WTGSKR00
063300     END-IF                                                       WTGSKR00
063400                                                                  WTGSKR00
063500     .                                                            WTGSKR00
063600                                                                  WTGSKR00
063700 CLOSE-DCFILE00-END.                                              WTGSKR00
063800     EXIT.                                                        WTGSKR00
063900     EJECT                                                        WTGSKR00
064000*                                                                 WTGSKR00
064100***      AUFRUFEN STANDARD FEHLERROUTINEN                         WTGSKR00
064200*                                                                 WTGSKR00
064300     SKIP2                                                        WTGSKR00
064400     METEX-ERROR                                                  WTGSKR00
064500     END-METEX                                                    WTGSKR00
064600     EJECT                                                        WTGSKR00
064700*                                                                 WTGSKR00
064800***      PROGRAMMABBRUCH                                          WTGSKR00
064900*                                                                 WTGSKR00
065000     SKIP2                                                        WTGSKR00
065100 PROGRAMM-ABBRUCH                                                 WTGSKR00
065200     SECTION.                                                     WTGSKR00
065300                                                                  WTGSKR00
065400     DISPLAY   PROGNAME,                                          WTGSKR00
065500              ' ABEND: FEHLERHINWEIS AUF SYSPRINT BEACHTEN'       WTGSKR00
065600       UPON    CONSOLE                                            WTGSKR00
065700                                                                  WTGSKR00
065800                                                                  WTGSKR00
065900     EVALUATE  TRUE                                               WTGSKR00
066000                                                                  WTGSKR00
066100       WHEN    DUMP-PRINT                                         WTGSKR00
066200         MOVE  3001                 TO     DUMP-CODE              WTGSKR00
066300         MOVE 'ILBOABN0'            TO     PROGRAMM               WTGSKR00
066400         CALL  PROGRAMM             USING  DUMP-CODE              WTGSKR00
066500                                                                  WTGSKR00
066600       WHEN    OTHER                                              WTGSKR00
066700         MOVE  3001                 TO     RETURN-CODE            WTGSKR00
066800         STOP  RUN                                                WTGSKR00
066900                                                                  WTGSKR00
067000     END-EVALUATE                                                 WTGSKR00
067100                                                                  WTGSKR00
067200     .                                                            WTGSKR00
067300                                                                  WTGSKR00
067400     SKIP3                                                        WTGSKR00
067500     SKIP3                                                        WTGSKR00
067600     SKIP3                                                        WTGSKR00
067700*                                                                 WTGSKR00
067800***      Q U E L L E N P R O G R A M M E N D E                    WTGSKR00
067900*                                                                 WTGSKR00
068000     SKIP3                                                        WTGSKR00
068100 END PROGRAM  WTGSKR00.                                           WTGSKR00
068200                                                                  WTGSKR00
