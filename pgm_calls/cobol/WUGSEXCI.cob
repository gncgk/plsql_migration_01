000100*                                                                 WUGSEXCI
000200***      E  R  K  E  N  N  U  N  G  S  T  E  I  L                 WUGSEXCI
000300*                                                                 WUGSEXCI
000400     SKIP3                                                        WUGSEXCI
000500 IDENTIFICATION DIVISION.                                         WUGSEXCI
000600 PROGRAM-ID.                     WUGSEXCI.                        WUGSEXCI
000700     SKIP3                                                        WUGSEXCI
000800*                                                                 WUGSEXCI
000900*    ERSTELLT VON:     DD/ERNST D.                                WUGSEXCI
001000*    ERSTELLT AM :     06.04.2017                                 WUGSEXCI
001100*                                                                 WUGSEXCI
001200*    BESCHREIBUNG:     AUFRUF CICS-TRANSAKTION AUS BATCH-JOB.     WUGSEXCI
001300*                      CICS, TRANSAKTION UND PROGRAMM             WUGSEXCI
001400*                      WIRD AUS DER KARTE GELESEN.                WUGSEXCI
001500*                      DATEN FÜR DIE PARM.LEISTE IN EIN01.        WUGSEXCI
001600*                                                                 WUGSEXCI
001700*                                                                 WUGSEXCI
001800***************************************************************** WUGSEXCI
001900*                     MODIFICATIONS LOG                         * WUGSEXCI
002000***************************************************************** WUGSEXCI
002100* CODE        AUTHOR       DATE                                   WUGSEXCI
002200* ----------  -----------  ----------  -------------------------- WUGSEXCI
002300* ITBC-29638  D. ERNST     06.04.2017  NEUERSTELLUNG          172 WUGSEXCI
002400***************************************************************** WUGSEXCI
002500     SKIP3                                                        WUGSEXCI
002600 TITLE 'GEOS - DIVERSE EXCI-AUFRUFE'                              WUGSEXCI
002700     SKIP3                                                        WUGSEXCI
002800*                                                                 WUGSEXCI
002900***      M  A  S  C  H  I  N  E  N  T  E  I  L                    WUGSEXCI
003000*                                                                 WUGSEXCI
003100     SKIP3                                                        WUGSEXCI
003200 ENVIRONMENT DIVISION.                                            WUGSEXCI
003300     SKIP3                                                        WUGSEXCI
003400*                                                                 WUGSEXCI
003500***      H A R D W A R E  -  B E S C H R E I B U N G              WUGSEXCI
003600*                                                                 WUGSEXCI
003700     SKIP3                                                        WUGSEXCI
003800 CONFIGURATION SECTION.                                           WUGSEXCI
003900     SKIP3                                                        WUGSEXCI
004000 SOURCE-COMPUTER.                                                 WUGSEXCI
004100     IBM-370                                                      WUGSEXCI
004200     .                                                            WUGSEXCI
004300 OBJECT-COMPUTER.                                                 WUGSEXCI
004400     IBM-370                                                      WUGSEXCI
004500     .                                                            WUGSEXCI
004600 SPECIAL-NAMES.                                                   WUGSEXCI
004700     CONSOLE           IS   CONSOLE                               WUGSEXCI
004800     DECIMAL-POINT     IS   COMMA                                 WUGSEXCI
004900     .                                                            WUGSEXCI
005000     EJECT                                                        WUGSEXCI
005100*                                                                 WUGSEXCI
005200***      D  A  T  E  N  T  E  I  L                                WUGSEXCI
005300*                                                                 WUGSEXCI
005400     SKIP3                                                        WUGSEXCI
005500 DATA DIVISION.                                                   WUGSEXCI
005600     SKIP3                                                        WUGSEXCI
005700*                                                                 WUGSEXCI
005800***      D A T E N  -  B E S C H R E I B U N G                    WUGSEXCI
005900*                                                                 WUGSEXCI
006000     SKIP3                                                        WUGSEXCI
006100 WORKING-STORAGE SECTION.                                         WUGSEXCI
006200     SKIP3                                                        WUGSEXCI
006300*                                                                 WUGSEXCI
006400***      ALLGEMEINE FELDER                                        WUGSEXCI
006500*                                                                 WUGSEXCI
006600     SKIP2                                                        WUGSEXCI
006700 01  CJTFIXD.                                                     WUGSEXCI
006800                                                                  WUGSEXCI
006900     COPY  CJTFIXD  REPLACING  'PROGNAME' BY 'WUGSEXCI'.          WUGSEXCI
007000     EJECT                                                        WUGSEXCI
007100*                                                                 WUGSEXCI
007200***      PARAMETERLEISTE QA6CEXCI - EXT. CICS INTERFACE (EXCI)    WUGSEXCI
007300*                                                                 WUGSEXCI
007400     SKIP2                                                        WUGSEXCI
007500 01  QAECEXCI.                                                    WUGSEXCI
007600                                                                  WUGSEXCI
007700     COPY  QAECEXCI.                                              WUGSEXCI
007800     EJECT                                                        WUGSEXCI
007900*                                                                 WUGSEXCI
008000***      HILFSFELDER UND KONSTANTE.                               WUGSEXCI
008100*                                                                 WUGSEXCI
008200     SKIP2                                                        WUGSEXCI
008300 01  HILF-UND-KONST.                                              WUGSEXCI
008400                                                                  WUGSEXCI
008500     05  HF-EXCI-PTR             POINTER.                         WUGSEXCI
008600     05  HF-EXCIRESP             PIC  Z(008)9.                    WUGSEXCI
008700     05  HF-EXCIRESP2            PIC  Z(008)9.                    WUGSEXCI
008800     EJECT                                                        WUGSEXCI
008900*                                                                 WUGSEXCI
009000***      D A T E I  -  V E R A R B E I T U N G                    WUGSEXCI
009100*                                                                 WUGSEXCI
009200     SKIP3                                                        WUGSEXCI
009300*                                                                 WUGSEXCI
009400***      PARAMETERLEISTE DCFILE00  -  DATEI-ZUGRIFFE              WUGSEXCI
009500*                                                                 WUGSEXCI
009600     SKIP2                                                        WUGSEXCI
009700 01  CDFILE00.                                                    WUGSEXCI
009800                                                                  WUGSEXCI
009900     COPY  CDFILE00.                                              WUGSEXCI
010000     EJECT                                                        WUGSEXCI
010100*                                                                 WUGSEXCI
010200***      VERARBEITUNGS-TABELLE DCFILE00  -  DATEI-ZUGRIFFE        WUGSEXCI
010300*                                                                 WUGSEXCI
010400     SKIP2                                                        WUGSEXCI
010500 01  TAB-FILE-D.                                                  WUGSEXCI
010600                                                                  WUGSEXCI
010700     05  PIC  X(021)             VALUE  'KARTE   ,11, ,000,000'.  WUGSEXCI
010800     05  PIC  X(021)             VALUE  'EIN01   ,11, ,000,000'.  WUGSEXCI
010900     SKIP2                                                        WUGSEXCI
011000     SKIP2                                                        WUGSEXCI
011100 01  TAB-FILE-H.                                                  WUGSEXCI
011200                                                                  WUGSEXCI
011300     05  TAB-FILE-MAX            PIC  9(008)      BINARY          WUGSEXCI
011400                                                  VALUE  ZERO.    WUGSEXCI
011500     EJECT                                                        WUGSEXCI
011600*                                                                 WUGSEXCI
011700***      STATUS-CODES FÜR PRÜFEN DATEI-ZUGRIFFE                   WUGSEXCI
011800*                                                                 WUGSEXCI
011900     SKIP2                                                        WUGSEXCI
012000 01  STATUS-CODES.                                                WUGSEXCI
012100     SKIP2                                                        WUGSEXCI
012200     05  KARTE-STATUS            PIC  X(001)      VALUE '0'.      WUGSEXCI
012300       88  KARTE-OKAY            VALUE  '0'.                      WUGSEXCI
012400       88  KARTE-EOF             VALUE  '1'.                      WUGSEXCI
012500       88  KARTE-NOT             VALUE  '2'.                      WUGSEXCI
012600       88  KARTE-DUP             VALUE  '3'.                      WUGSEXCI
012700       88  KARTE-NOK             VALUE  '1' THRU '9'.             WUGSEXCI
012800     SKIP2                                                        WUGSEXCI
012900     05  EIN01-STATUS            PIC  X(001)      VALUE '0'.      WUGSEXCI
013000       88  EIN01-OKAY            VALUE  '0'.                      WUGSEXCI
013100       88  EIN01-EOF             VALUE  '1'.                      WUGSEXCI
013200       88  EIN01-NOT             VALUE  '2'.                      WUGSEXCI
013300       88  EIN01-DUP             VALUE  '3'.                      WUGSEXCI
013400       88  EIN01-NOK             VALUE  '1' THRU '9'.             WUGSEXCI
013500     EJECT                                                        WUGSEXCI
013600*                                                                 WUGSEXCI
013700***      S T R U K T U R  -  B E S C H R E I B U N G              WUGSEXCI
013800*                                                                 WUGSEXCI
013900     SKIP3                                                        WUGSEXCI
014000*                                                                 WUGSEXCI
014100***      KARTE  -  STEUERKARTE                                    WUGSEXCI
014200*                                                                 WUGSEXCI
014300     SKIP2                                                        WUGSEXCI
014400 01  K01-STPROT                  PIC  X(022)                      WUGSEXCI
014500         VALUE  'STEUERKARTENPROTOKOLL:'.                         WUGSEXCI
014600                                                                  WUGSEXCI
014700 01  K01-TEXT                    PIC  X(045).                     WUGSEXCI
014800     88  K01-EXIST               VALUE  SPACES.                   WUGSEXCI
014900     88  K01-NOT-EXIST                                            WUGSEXCI
015000         VALUE  'ABEND: KEINE STEUERKARTE EINGELESEN'.            WUGSEXCI
015100     88  K01-DUPLICATE                                            WUGSEXCI
015200         VALUE  'ABEND: ZU VIELE STEUERKARTEN EINGELESEN'.        WUGSEXCI
015300                                                                  WUGSEXCI
015400 01  K01-PRUE                    PIC  X(001).                     WUGSEXCI
015500     88  K01-PRUE-OKAY           VALUE  '0'.                      WUGSEXCI
015600     88  K01-PRUE-ERR            VALUE  '9'.                      WUGSEXCI
015700     SKIP3                                                        WUGSEXCI
015800*                       *  STEUERKARTE                            WUGSEXCI
015900 01  KBER01.                                                      WUGSEXCI
016000     05  K01                     PIC  X(080).                     WUGSEXCI
016100     05  FILLER            REDEFINES  K01.                        WUGSEXCI
016200                                                                  WUGSEXCI
016300*                       *  PROGRAMMIDENTIFIKATION                 WUGSEXCI
016400       10  K01PROG               PIC  X(008).                     WUGSEXCI
016500       10  FILLER                PIC  X(001).                     WUGSEXCI
016600                                                                  WUGSEXCI
016700*                       *  AUFZURUFENDES CICS                     WUGSEXCI
016800       10  K01EXCIAPPLID         PIC  X(008).                     WUGSEXCI
016900       10  FILLER                PIC  X(001).                     WUGSEXCI
017000*                       *  AUFZURUFENDE TRANSAKTION               WUGSEXCI
017100       10  K01EXCITRAN           PIC  X(004).                     WUGSEXCI
017200       10  FILLER                PIC  X(001).                     WUGSEXCI
017300*                       *  AUFZURUFENDES PROGRAMM                 WUGSEXCI
017400       10  K01EXCIPGM            PIC  X(008).                     WUGSEXCI
017500       10  FILLER                PIC  X(049).                     WUGSEXCI
017600     EJECT                                                        WUGSEXCI
017700*                                                                 WUGSEXCI
017800***      EIN01 - DATEN FÜR DIE PARAMETERLEISTE                    WUGSEXCI
017900*                                                                 WUGSEXCI
018000     SKIP2                                                        WUGSEXCI
018100 01  EBER01.                                                      WUGSEXCI
018200                                                                  WUGSEXCI
018300     05  E01-DATEN                 PIC  X(070).                   WUGSEXCI
018400     EJECT                                                        WUGSEXCI
018500*                                                                 WUGSEXCI
018600***      E X T E R N E   D A T E N                                WUGSEXCI
018700*                                                                 WUGSEXCI
018800     SKIP3                                                        WUGSEXCI
018900 LINKAGE SECTION.                                                 WUGSEXCI
019000     SKIP3                                                        WUGSEXCI
019100*                                                                 WUGSEXCI
019200***      D C F I L E 0 0  -  B E S C H R E I B U N G              WUGSEXCI
019300*                                                                 WUGSEXCI
019400     SKIP2                                                        WUGSEXCI
019500 01  TAB-FILE-S.                                                  WUGSEXCI
019600                                                                  WUGSEXCI
019700     05  TAB-FILE                OCCURS           1 TO 50         WUGSEXCI
019800                                 DEPENDING ON     TAB-FILE-MAX    WUGSEXCI
019900                                 INDEXED BY       TFI-I.          WUGSEXCI
020000       10  TFI-DDN               PIC  X(008).                     WUGSEXCI
020100       10  FILLER                PIC  X(001).                     WUGSEXCI
020200       10  TFI-FUNK              PIC  X(001).                     WUGSEXCI
020300       10  TFI-SUBF              PIC  X(001).                     WUGSEXCI
020400       10  FILLER                PIC  X(001).                     WUGSEXCI
020500       10  TFI-SUBFO             PIC  X(001).                     WUGSEXCI
020600       10  FILLER                PIC  X(001).                     WUGSEXCI
020700       10  TFI-KEYP              PIC  9(003).                     WUGSEXCI
020800       10  FILLER                PIC  X(001).                     WUGSEXCI
020900       10  TFI-KEYL              PIC  9(003).                     WUGSEXCI
021000     EJECT                                                        WUGSEXCI
021100*                                                                 WUGSEXCI
021200***      P  R  O  Z  E  D  U  R  T  E  I  L                       WUGSEXCI
021300*                                                                 WUGSEXCI
021400     SKIP3                                                        WUGSEXCI
021500 PROCEDURE DIVISION                                               WUGSEXCI
021600     .                                                            WUGSEXCI
021700     SKIP3                                                        WUGSEXCI
021800*                                                                 WUGSEXCI
021900***      H A U P T P R O G R A M M                                WUGSEXCI
022000*                                                                 WUGSEXCI
022100     SKIP3                                                        WUGSEXCI
022200 HAUPTPROGRAMM                                                    WUGSEXCI
022300     SECTION.                                                     WUGSEXCI
022400                                                                  WUGSEXCI
022500     PERFORM    VORLAUF                                           WUGSEXCI
022600                                                                  WUGSEXCI
022700     PERFORM    VERARBEITUNG                                      WUGSEXCI
022800                                                                  WUGSEXCI
022900     PERFORM    SCHLUSSROUTINE                                    WUGSEXCI
023000                                                                  WUGSEXCI
023100     MOVE       ZEROES                TO     RETURN-CODE          WUGSEXCI
023200     STOP       RUN.                                              WUGSEXCI
023300     EJECT                                                        WUGSEXCI
023400*                                                                 WUGSEXCI
023500***      U N T E R P R O G R A M M E                              WUGSEXCI
023600*                                                                 WUGSEXCI
023700     SKIP3                                                        WUGSEXCI
023800*                                                                 WUGSEXCI
023900***      V O R L A U F                                            WUGSEXCI
024000*                                                                 WUGSEXCI
024100     SKIP3                                                        WUGSEXCI
024200 VORLAUF                                                          WUGSEXCI
024300     SECTION.                                                     WUGSEXCI
024400                                                                  WUGSEXCI
024500     PERFORM    FIXDATEN-INITIALISIEREN                           WUGSEXCI
024600     SET        ENV-BATCH           TO     TRUE                   WUGSEXCI
024700                                                                  WUGSEXCI
024800     PERFORM    OPEN-DCFILE00                                     WUGSEXCI
024900                                                                  WUGSEXCI
025000     PERFORM    STEUERKARTE-VERARBEITEN                           WUGSEXCI
025100                                                                  WUGSEXCI
025200     .                                                            WUGSEXCI
025300                                                                  WUGSEXCI
025400 END-SECTION.                                                     WUGSEXCI
025500     EXIT.                                                        WUGSEXCI
025600     EJECT                                                        WUGSEXCI
025700*                                                                 WUGSEXCI
025800***      HAUPT-VERARBEITUNG: ZUSAMMEN-STRINGEN DER EIN01-DATEN    WUGSEXCI
025900***      IN EXCIMESSAGE, DANN AUFRUF QA6CEXCI                     WUGSEXCI
026000*                                                                 WUGSEXCI
026100     SKIP3                                                        WUGSEXCI
026200 VERARBEITUNG                                                     WUGSEXCI
026300     SECTION.                                                     WUGSEXCI
026400                                                                  WUGSEXCI
026500     PERFORM  STRING-DATEN                                        WUGSEXCI
026600     PERFORM  AUFRUF-QA6CEXCI                                     WUGSEXCI
026700                                                                  WUGSEXCI
026800     .                                                            WUGSEXCI
026900                                                                  WUGSEXCI
027000 END-SECTION.                                                     WUGSEXCI
027100     EXIT.                                                        WUGSEXCI
027200     EJECT                                                        WUGSEXCI
027300*                                                                 WUGSEXCI
027400***      S C H L U S S R O U T I N E                              WUGSEXCI
027500*                                                                 WUGSEXCI
027600     SKIP3                                                        WUGSEXCI
027700 SCHLUSSROUTINE                                                   WUGSEXCI
027800     SECTION.                                                     WUGSEXCI
027900                                                                  WUGSEXCI
028000     PERFORM    CLOSE-DCFILE00                                    WUGSEXCI
028100                                                                  WUGSEXCI
028200     .                                                            WUGSEXCI
028300                                                                  WUGSEXCI
028400 END-SECTION.                                                     WUGSEXCI
028500     EXIT.                                                        WUGSEXCI
028600     EJECT                                                        WUGSEXCI
028700*                                                                 WUGSEXCI
028800***      ZUSAMMEN-STRINGEN DER EIN01-DATEN IN EXCIMESSAGE         WUGSEXCI
028900*                                                                 WUGSEXCI
029000     SKIP3                                                        WUGSEXCI
029100 STRING-DATEN                                                     WUGSEXCI
029200     SECTION.                                                     WUGSEXCI
029300                                                                  WUGSEXCI
029400     MOVE       SPACES            TO  EXCIMESSAGE                 WUGSEXCI
029500                                                                  WUGSEXCI
029600     MOVE       1                 TO  I                           WUGSEXCI
029700     MOVE       LENGTH OF EBER01  TO  J                           WUGSEXCI
029800                                                                  WUGSEXCI
029900     PERFORM    READNEXT-EIN01                                    WUGSEXCI
030000     IF         EIN01-NOK                                         WUGSEXCI
030100     THEN                                                         WUGSEXCI
030200       PERFORM  ERR-EIN01-LEER                                    WUGSEXCI
030300     END-IF                                                       WUGSEXCI
030400                                                                  WUGSEXCI
030500     PERFORM    WITH TEST BEFORE                                  WUGSEXCI
030600     UNTIL      EIN01-NOK                                         WUGSEXCI
030700     OR         I + J - 1          >  LENGTH OF EXCIMESSAGE       WUGSEXCI
030800                                                                  WUGSEXCI
030900       MOVE     EBER01            TO  EXCIMESSAGE(I:J)            WUGSEXCI
031000       ADD      J                 TO  I                           WUGSEXCI
031100                                                                  WUGSEXCI
031200       PERFORM  READNEXT-EIN01                                    WUGSEXCI
031300     END-PERFORM                                                  WUGSEXCI
031400                                                                  WUGSEXCI
031500     IF         EIN01-OKAY                                        WUGSEXCI
031600     THEN                                                         WUGSEXCI
031700       PERFORM  ERR-EIN01-ZU-GROSS                                WUGSEXCI
031800     END-IF                                                       WUGSEXCI
031900                                                                  WUGSEXCI
032000     .                                                            WUGSEXCI
032100                                                                  WUGSEXCI
032200 END-SECTION.                                                     WUGSEXCI
032300     EXIT.                                                        WUGSEXCI
032400     EJECT                                                        WUGSEXCI
032500**** ************************************************************ WUGSEXCI
032600****                                                              WUGSEXCI
032700***      HILFS- UND TECHNISCHE ROUTINEN                           WUGSEXCI
032800****                                                              WUGSEXCI
032900**** ************************************************************ WUGSEXCI
033000     SKIP3                                                        WUGSEXCI
033100*                                                                 WUGSEXCI
033200***      STEUERKARTE VERARBEITEN                                  WUGSEXCI
033300*                                                                 WUGSEXCI
033400     SKIP2                                                        WUGSEXCI
033500 STEUERKARTE-VERARBEITEN                                          WUGSEXCI
033600     SECTION.                                                     WUGSEXCI
033700                                                                  WUGSEXCI
033800     SET            ERROR-OK        TO     TRUE                   WUGSEXCI
033900     SET            K01-NOT-EXIST   TO     TRUE                   WUGSEXCI
034000     MOVE           K01-STPROT      TO     MERRUEB                WUGSEXCI
034100     PERFORM        MERRINFO                                      WUGSEXCI
034200                                                                  WUGSEXCI
034300                                                                  WUGSEXCI
034400     PERFORM        READNEXT-KARTE                                WUGSEXCI
034500                                                                  WUGSEXCI
034600     PERFORM        WITH TEST       BEFORE                        WUGSEXCI
034700     UNTIL          KARTE-NOK                                     WUGSEXCI
034800                                                                  WUGSEXCI
034900       MOVE         SPACES          TO     MERRUEB                WUGSEXCI
035000       STRING      'STEUERKARTE='                                 WUGSEXCI
035100                   '<', KBER01, '>'                               WUGSEXCI
035200                    DELIMITED BY SIZE                             WUGSEXCI
035300         INTO       MERRUEB                                       WUGSEXCI
035400       PERFORM      MERRINFO                                      WUGSEXCI
035500                                                                  WUGSEXCI
035600       IF           K01PROG(1:1)    NOT = '*'                     WUGSEXCI
035700       THEN                                                       WUGSEXCI
035800         IF         K01-EXIST                                     WUGSEXCI
035900         OR         K01-DUPLICATE                                 WUGSEXCI
036000         THEN                                                     WUGSEXCI
036100           SET      K01-DUPLICATE   TO     TRUE                   WUGSEXCI
036200         ELSE                                                     WUGSEXCI
036300           SET      K01-EXIST       TO     TRUE                   WUGSEXCI
036400           PERFORM  STEUERKARTE-PRUEFEN                           WUGSEXCI
036500           PERFORM  STEUERKARTE-UEBERNEHMEN                       WUGSEXCI
036600         END-IF                                                   WUGSEXCI
036700       END-IF                                                     WUGSEXCI
036800                                                                  WUGSEXCI
036900       PERFORM      READNEXT-KARTE                                WUGSEXCI
037000                                                                  WUGSEXCI
037100     END-PERFORM                                                  WUGSEXCI
037200                                                                  WUGSEXCI
037300                                                                  WUGSEXCI
037400     IF             NOT K01-EXIST                                 WUGSEXCI
037500     THEN                                                         WUGSEXCI
037600       SET          ERROR-ERR       TO     TRUE                   WUGSEXCI
037700       MOVE         K01-TEXT        TO     MERRUEB                WUGSEXCI
037800       PERFORM      MERRINFO                                      WUGSEXCI
037900     END-IF                                                       WUGSEXCI
038000                                                                  WUGSEXCI
038100     IF             ERROR-ERR                                     WUGSEXCI
038200     THEN                                                         WUGSEXCI
038300       SET          DUMP-NOPRINT    TO     TRUE                   WUGSEXCI
038400       PERFORM      PROGRAMM-ABBRUCH                              WUGSEXCI
038500     END-IF                                                       WUGSEXCI
038600                                                                  WUGSEXCI
038700     .                                                            WUGSEXCI
038800                                                                  WUGSEXCI
038900 END-SECTION.                                                     WUGSEXCI
039000     EXIT.                                                        WUGSEXCI
039100     EJECT                                                        WUGSEXCI
039200*                                                                 WUGSEXCI
039300***      STEUERKARTE PRÜFEN                                       WUGSEXCI
039400*                                                                 WUGSEXCI
039500     SKIP2                                                        WUGSEXCI
039600 STEUERKARTE-PRUEFEN                                              WUGSEXCI
039700     SECTION.                                                     WUGSEXCI
039800                                                                  WUGSEXCI
039900     SET        K01-PRUE-OKAY       TO     TRUE                   WUGSEXCI
040000                                                                  WUGSEXCI
040100     IF         K01PROG          NOT =     PROGNAME               WUGSEXCI
040200     THEN                                                         WUGSEXCI
040300       SET      K01-PRUE-ERR        TO     TRUE                   WUGSEXCI
040400       SET      ERROR-ERR           TO     TRUE                   WUGSEXCI
040500       MOVE     SPACES              TO     MERRUEB                WUGSEXCI
040600       STRING  'ABEND: PROGRAMMIDENTIFIKATION FEHLERHAFT'         WUGSEXCI
040700               ' - <', K01PROG, '>'                               WUGSEXCI
040800                DELIMITED BY SIZE                                 WUGSEXCI
040900         INTO   MERRUEB                                           WUGSEXCI
041000       PERFORM  MERRINFO                                          WUGSEXCI
041100     END-IF                                                       WUGSEXCI
041200                                                                  WUGSEXCI
041300     IF         K01EXCIAPPLID        =     SPACES                 WUGSEXCI
041400     THEN                                                         WUGSEXCI
041500       SET      K01-PRUE-ERR        TO     TRUE                   WUGSEXCI
041600       SET      ERROR-ERR           TO     TRUE                   WUGSEXCI
041700       MOVE    'ABEND: CICS-NAME LEER'                            WUGSEXCI
041800                                    TO     MERRUEB                WUGSEXCI
041900       PERFORM  MERRINFO                                          WUGSEXCI
042000     END-IF                                                       WUGSEXCI
042100                                                                  WUGSEXCI
042200     IF         K01EXCITRAN          =     SPACES                 WUGSEXCI
042300     AND        K01EXCIPGM           =     SPACES                 WUGSEXCI
042400     THEN                                                         WUGSEXCI
042500       SET      K01-PRUE-ERR        TO     TRUE                   WUGSEXCI
042600       SET      ERROR-ERR           TO     TRUE                   WUGSEXCI
042700       MOVE    'ABEND: TRANSAKTION UND/ODER PROGRAMM ANGEBEN!'    WUGSEXCI
042800                                    TO     MERRUEB                WUGSEXCI
042900       PERFORM  MERRINFO                                          WUGSEXCI
043000     END-IF                                                       WUGSEXCI
043100                                                                  WUGSEXCI
043200     .                                                            WUGSEXCI
043300                                                                  WUGSEXCI
043400 END-SECTION.                                                     WUGSEXCI
043500     EXIT.                                                        WUGSEXCI
043600     EJECT                                                        WUGSEXCI
043700*                                                                 WUGSEXCI
043800***      STEUERKARTE ÜBERNEHMEN                                   WUGSEXCI
043900*                                                                 WUGSEXCI
044000     SKIP2                                                        WUGSEXCI
044100 STEUERKARTE-UEBERNEHMEN                                          WUGSEXCI
044200     SECTION.                                                     WUGSEXCI
044300                                                                  WUGSEXCI
044400     IF         K01-PRUE-OKAY                                     WUGSEXCI
044500     THEN                                                         WUGSEXCI
044600       PERFORM  INIT-EXCI-PARAMETER                               WUGSEXCI
044700     END-IF                                                       WUGSEXCI
044800                                                                  WUGSEXCI
044900     .                                                            WUGSEXCI
045000                                                                  WUGSEXCI
045100 END-SECTION.                                                     WUGSEXCI
045200     EXIT.                                                        WUGSEXCI
045300     EJECT                                                        WUGSEXCI
045400*                                                                 WUGSEXCI
045500***      EXCI-PARAMETER GENERELL UND AUS STEUERKARTE BEFÜLLEN     WUGSEXCI
045600*                                                                 WUGSEXCI
045700     SKIP2                                                        WUGSEXCI
045800 INIT-EXCI-PARAMETER                                              WUGSEXCI
045900     SECTION.                                                     WUGSEXCI
046000                                                                  WUGSEXCI
046100     MOVE  K01EXCIAPPLID       TO  EXCIAPPLID                     WUGSEXCI
046200     MOVE  K01EXCITRAN         TO  EXCITRAN                       WUGSEXCI
046300     MOVE  K01EXCIPGM          TO  EXCIPGM                        WUGSEXCI
046400                                                                  WUGSEXCI
046500     SET   EXCIRC-OKAY         TO  TRUE                           WUGSEXCI
046600                                                                  WUGSEXCI
046700     MOVE  LENGTH OF QAECEXCI  TO  EXCIPLNG                       WUGSEXCI
046800                                                                  WUGSEXCI
046900     SET   HF-EXCI-PTR         TO  ADDRESS OF QAECEXCI            WUGSEXCI
047000                                                                  WUGSEXCI
047100     .                                                            WUGSEXCI
047200                                                                  WUGSEXCI
047300 END-SECTION.                                                     WUGSEXCI
047400     EXIT.                                                        WUGSEXCI
047500     EJECT                                                        WUGSEXCI
047600*                                                                 WUGSEXCI
047700***      ABBRUCH, FALLS EIN01 LEER                                WUGSEXCI
047800*                                                                 WUGSEXCI
047900     SKIP2                                                        WUGSEXCI
048000 ERR-EIN01-LEER                                                   WUGSEXCI
048100     SECTION.                                                     WUGSEXCI
048200                                                                  WUGSEXCI
048300     MOVE    'EIN01 (PARAMETERDATEN) LEER - PROGRAMM-ABBRUCH!'    WUGSEXCI
048400     TO       MERRUEB                                             WUGSEXCI
048500     PERFORM  MERRLOG                                             WUGSEXCI
048600                                                                  WUGSEXCI
048700     PERFORM  SCHLUSSROUTINE                                      WUGSEXCI
048800                                                                  WUGSEXCI
048900     .                                                            WUGSEXCI
049000                                                                  WUGSEXCI
049100 END-SECTION.                                                     WUGSEXCI
049200     EXIT.                                                        WUGSEXCI
049300     EJECT                                                        WUGSEXCI
049400*                                                                 WUGSEXCI
049500***      ABBRUCH, FALLS EIN01 ZU GROSS                            WUGSEXCI
049600*                                                                 WUGSEXCI
049700     SKIP2                                                        WUGSEXCI
049800 ERR-EIN01-ZU-GROSS                                               WUGSEXCI
049900     SECTION.                                                     WUGSEXCI
050000                                                                  WUGSEXCI
050100     MOVE    'EIN01 (PARAMETERDATEN) ZU GROß - PROGRAMM-ABBRUCH!' WUGSEXCI
050200     TO       MERRUEB                                             WUGSEXCI
050300     PERFORM  MERRLOG                                             WUGSEXCI
050400                                                                  WUGSEXCI
050500     PERFORM  SCHLUSSROUTINE                                      WUGSEXCI
050600                                                                  WUGSEXCI
050700     .                                                            WUGSEXCI
050800                                                                  WUGSEXCI
050900 END-SECTION.                                                     WUGSEXCI
051000     EXIT.                                                        WUGSEXCI
051100     EJECT                                                        WUGSEXCI
051200*                                                                 WUGSEXCI
051300***      S T A N D A R D R O U T I N E N                          WUGSEXCI
051400*                                                                 WUGSEXCI
051500     SKIP3                                                        WUGSEXCI
051600*---------------------------------------------------------------* WUGSEXCI
051700*    *** ACHTUNG ***                                            * WUGSEXCI
051800*    AB DIESEM ZEITPUNKT SIND NUR MEHR STANDARD-ROUTINEN ZU     * WUGSEXCI
051900*    KODIEREN, DIE   K E I N E   APPLIKATIONSSPEZIFISCHE        * WUGSEXCI
052000*    LOGIK ENTHALTEN DÜRFEN.                                    * WUGSEXCI
052100*---------------------------------------------------------------* WUGSEXCI
052200     SKIP3                                                        WUGSEXCI
052300*                                                                 WUGSEXCI
052400***      FIXDATEN INITIALISIEREN                                  WUGSEXCI
052500*                                                                 WUGSEXCI
052600     SKIP2                                                        WUGSEXCI
052700 FIXDATEN-INITIALISIEREN                                          WUGSEXCI
052800     SECTION.                                                     WUGSEXCI
052900                                                                  WUGSEXCI
053000     COPY      UJTFIXD.                                           WUGSEXCI
053100     .                                                            WUGSEXCI
053200                                                                  WUGSEXCI
053300 END-SECTION.                                                     WUGSEXCI
053400     EXIT.                                                        WUGSEXCI
053500     EJECT                                                        WUGSEXCI
053600*                                                                 WUGSEXCI
053700***      AUFRUF QA6CEXCI - BATCH TO CICS INTERFACE (EXCI)         WUGSEXCI
053800*                                                                 WUGSEXCI
053900     SKIP2                                                        WUGSEXCI
054000 AUFRUF-QA6CEXCI                                                  WUGSEXCI
054100     SECTION.                                                     WUGSEXCI
054200                                                                  WUGSEXCI
054300     MOVE      'QA6CEXCI'  TO     PROGRAMM                        WUGSEXCI
054400     CALL       PROGRAMM   USING  HF-EXCI-PTR                     WUGSEXCI
054500                                                                  WUGSEXCI
054600     IF         NOT EXCIRC-OKAY                                   WUGSEXCI
054700     THEN                                                         WUGSEXCI
054800       PERFORM  ERR-AUFRUF-QA6CEXCI                               WUGSEXCI
054900     END-IF                                                       WUGSEXCI
055000                                                                  WUGSEXCI
055100     .                                                            WUGSEXCI
055200                                                                  WUGSEXCI
055300 END-SECTION.                                                     WUGSEXCI
055400     EXIT.                                                        WUGSEXCI
055500     EJECT                                                        WUGSEXCI
055600*                                                                 WUGSEXCI
055700***      FEHLER AUFRUF QA6CEXCI                                   WUGSEXCI
055800*                                                                 WUGSEXCI
055900     SKIP2                                                        WUGSEXCI
056000 ERR-AUFRUF-QA6CEXCI                                              WUGSEXCI
056100     SECTION.                                                     WUGSEXCI
056200                                                                  WUGSEXCI
056300     MOVE      'FEHLER AUFRUF QA6CEXCI'                           WUGSEXCI
056400     TO         MERRUEB                                           WUGSEXCI
056500     PERFORM    MERRLOG                                           WUGSEXCI
056600                                                                  WUGSEXCI
056700     IF         EXCIMELD  NOT =  SPACES                           WUGSEXCI
056800     THEN                                                         WUGSEXCI
056900       MOVE    'MESSAGE:'    TO  MERRUEB                          WUGSEXCI
057000       PERFORM  MERRLOG                                           WUGSEXCI
057100                                                                  WUGSEXCI
057200       MOVE     EXCIMELD     TO  MERRUEB                          WUGSEXCI
057300       PERFORM  MERRLOG                                           WUGSEXCI
057400     END-IF                                                       WUGSEXCI
057500                                                                  WUGSEXCI
057600     MOVE       EXCIRESP     TO  HF-EXCIRESP                      WUGSEXCI
057700     MOVE       EXCIRESP2    TO  HF-EXCIRESP2                     WUGSEXCI
057800                                                                  WUGSEXCI
057900     MOVE       SPACES       TO  MERRUEB                          WUGSEXCI
058000     STRING    'EXCIRC    = <'   EXCIRC       '>, '               WUGSEXCI
058100               'EXCIRESP  = <'   HF-EXCIRESP  '>, '               WUGSEXCI
058200               'EXCIRESP2 = <'   HF-EXCIRESP2 '>'                 WUGSEXCI
058300                DELIMITED BY SIZE                                 WUGSEXCI
058400       INTO     MERRUEB                                           WUGSEXCI
058500     END-STRING                                                   WUGSEXCI
058600     PERFORM    MERRLOG                                           WUGSEXCI
058700                                                                  WUGSEXCI
058800     .                                                            WUGSEXCI
058900                                                                  WUGSEXCI
059000 END-SECTION.                                                     WUGSEXCI
059100     EXIT.                                                        WUGSEXCI
059200     EJECT                                                        WUGSEXCI
059300*                                                                 WUGSEXCI
059400***      LESEN STEUERKARTE                                        WUGSEXCI
059500*                                                                 WUGSEXCI
059600     SKIP2                                                        WUGSEXCI
059700 READNEXT-KARTE                                                   WUGSEXCI
059800     SECTION.                                                     WUGSEXCI
059900                                                                  WUGSEXCI
060000     INITIALIZE CDFILE00                                          WUGSEXCI
060100     SET        FI00F-READ          TO     TRUE                   WUGSEXCI
060200     SET        FI00SF-SEQ          TO     TRUE                   WUGSEXCI
060300     MOVE      'KARTE'              TO     FI00U-DDNAME           WUGSEXCI
060400                                                                  WUGSEXCI
060500     MOVE      'DCFILE00'           TO     PROGRAMM               WUGSEXCI
060600     CALL       PROGRAMM            USING  CDFILE00,              WUGSEXCI
060700                                           KBER01                 WUGSEXCI
060800                                                                  WUGSEXCI
060900     MOVE       FI00RC              TO     KARTE-STATUS           WUGSEXCI
061000                                                                  WUGSEXCI
061100     IF         FI00RC-ABEND                                      WUGSEXCI
061200     THEN                                                         WUGSEXCI
061300       PERFORM  PROGRAMM-ABBRUCH                                  WUGSEXCI
061400     END-IF                                                       WUGSEXCI
061500                                                                  WUGSEXCI
061600     .                                                            WUGSEXCI
061700                                                                  WUGSEXCI
061800 END-SECTION.                                                     WUGSEXCI
061900     EXIT.                                                        WUGSEXCI
062000     EJECT                                                        WUGSEXCI
062100*                                                                 WUGSEXCI
062200***      LESEN DATEN FÜR DIE PARAMETERLEISTE                      WUGSEXCI
062300***      DES AUFZURUFENDEN CICS-PROGRAMMS                         WUGSEXCI
062400*                                                                 WUGSEXCI
062500     SKIP2                                                        WUGSEXCI
062600 READNEXT-EIN01                                                   WUGSEXCI
062700     SECTION.                                                     WUGSEXCI
062800                                                                  WUGSEXCI
062900     INITIALIZE CDFILE00                                          WUGSEXCI
063000     SET        FI00F-READ          TO     TRUE                   WUGSEXCI
063100     SET        FI00SF-SEQ          TO     TRUE                   WUGSEXCI
063200     MOVE      'EIN01'              TO     FI00U-DDNAME           WUGSEXCI
063300                                                                  WUGSEXCI
063400     MOVE      'DCFILE00'           TO     PROGRAMM               WUGSEXCI
063500     CALL       PROGRAMM            USING  CDFILE00,              WUGSEXCI
063600                                           EBER01                 WUGSEXCI
063700                                                                  WUGSEXCI
063800     MOVE       FI00RC              TO     EIN01-STATUS           WUGSEXCI
063900                                                                  WUGSEXCI
064000     IF         FI00RC-ABEND                                      WUGSEXCI
064100     THEN                                                         WUGSEXCI
064200       PERFORM  PROGRAMM-ABBRUCH                                  WUGSEXCI
064300     END-IF                                                       WUGSEXCI
064400                                                                  WUGSEXCI
064500     .                                                            WUGSEXCI
064600                                                                  WUGSEXCI
064700 END-SECTION.                                                     WUGSEXCI
064800     EXIT.                                                        WUGSEXCI
064900     EJECT                                                        WUGSEXCI
065000*                                                                 WUGSEXCI
065100***      ERÖFFNEN DATEIEN                                         WUGSEXCI
065200*                                                                 WUGSEXCI
065300     SKIP2                                                        WUGSEXCI
065400 OPEN-DCFILE00                                                    WUGSEXCI
065500     SECTION.                                                     WUGSEXCI
065600                                                                  WUGSEXCI
065700     CALL        'DCPTRTAB'       USING    PARM-PTR,              WUGSEXCI
065800                                           TAB-FILE-D             WUGSEXCI
065900     SET          ADDRESS OF TAB-FILE-S    TO   PARM-PTR          WUGSEXCI
066000                                                                  WUGSEXCI
066100     COMPUTE      TAB-FILE-MAX      =      LENGTH OF TAB-FILE-D   WUGSEXCI
066200                                    /      LENGTH OF TAB-FILE     WUGSEXCI
066300                                                                  WUGSEXCI
066400                                                                  WUGSEXCI
066500     PERFORM      WITH TEST         BEFORE                        WUGSEXCI
066600     VARYING      TFI-I             FROM   1  BY  1               WUGSEXCI
066700     UNTIL        TFI-I             >      TAB-FILE-MAX           WUGSEXCI
066800                                                                  WUGSEXCI
066900       MOVE       TFI-FUNK(TFI-I)   TO     FI00FUNK               WUGSEXCI
067000       MOVE       TFI-SUBF(TFI-I)   TO     FI00SUBF               WUGSEXCI
067100       MOVE       TFI-SUBFO(TFI-I)  TO     FI00SUBF-OPEN          WUGSEXCI
067200       MOVE       TFI-DDN(TFI-I)    TO     FI00U-DDNAME           WUGSEXCI
067300       MOVE       TFI-KEYP(TFI-I)   TO     FI00U-KEYP             WUGSEXCI
067400       MOVE       TFI-KEYL(TFI-I)   TO     FI00U-KEYL             WUGSEXCI
067500                                                                  WUGSEXCI
067600       MOVE      'DCFILE00'         TO     PROGRAMM               WUGSEXCI
067700       CALL       PROGRAMM          USING  CDFILE00               WUGSEXCI
067800                                                                  WUGSEXCI
067900       IF         FI00RC-ABEND                                    WUGSEXCI
068000       THEN                                                       WUGSEXCI
068100         PERFORM  PROGRAMM-ABBRUCH                                WUGSEXCI
068200       END-IF                                                     WUGSEXCI
068300                                                                  WUGSEXCI
068400     END-PERFORM                                                  WUGSEXCI
068500                                                                  WUGSEXCI
068600     .                                                            WUGSEXCI
068700                                                                  WUGSEXCI
068800 END-SECTION.                                                     WUGSEXCI
068900     EXIT.                                                        WUGSEXCI
069000     EJECT                                                        WUGSEXCI
069100*                                                                 WUGSEXCI
069200***      SCHLIESSEN DATEIEN                                       WUGSEXCI
069300*                                                                 WUGSEXCI
069400     SKIP2                                                        WUGSEXCI
069500 CLOSE-DCFILE00                                                   WUGSEXCI
069600     SECTION.                                                     WUGSEXCI
069700                                                                  WUGSEXCI
069800     INITIALIZE CDFILE00                                          WUGSEXCI
069900     SET        FI00F-CLOSE-ALL     TO     TRUE                   WUGSEXCI
070000                                                                  WUGSEXCI
070100     MOVE      'DCFILE00'           TO     PROGRAMM               WUGSEXCI
070200     CALL       PROGRAMM            USING  CDFILE00               WUGSEXCI
070300                                                                  WUGSEXCI
070400     IF         FI00RC-ABEND                                      WUGSEXCI
070500     THEN                                                         WUGSEXCI
070600       PERFORM  PROGRAMM-ABBRUCH                                  WUGSEXCI
070700     END-IF                                                       WUGSEXCI
070800                                                                  WUGSEXCI
070900     .                                                            WUGSEXCI
071000                                                                  WUGSEXCI
071100 END-SECTION.                                                     WUGSEXCI
071200     EXIT.                                                        WUGSEXCI
071300     EJECT                                                        WUGSEXCI
071400*                                                                 WUGSEXCI
071500***      AUFRUFEN STANDARD FEHLERROUTINEN                         WUGSEXCI
071600*                                                                 WUGSEXCI
071700     SKIP2                                                        WUGSEXCI
071800     METEX-ERROR                                                  WUGSEXCI
071900     END-METEX                                                    WUGSEXCI
072000     EJECT                                                        WUGSEXCI
072100*                                                                 WUGSEXCI
072200***      PROGRAMMABBRUCH                                          WUGSEXCI
072300*                                                                 WUGSEXCI
072400     SKIP2                                                        WUGSEXCI
072500 PROGRAMM-ABBRUCH                                                 WUGSEXCI
072600     SECTION.                                                     WUGSEXCI
072700                                                                  WUGSEXCI
072800     DISPLAY   PROGNAME,                                          WUGSEXCI
072900              ' ABEND: FEHLERHINWEIS AUF SYSPRINT BEACHTEN'       WUGSEXCI
073000       UPON    CONSOLE                                            WUGSEXCI
073100                                                                  WUGSEXCI
073200                                                                  WUGSEXCI
073300     EVALUATE  TRUE                                               WUGSEXCI
073400                                                                  WUGSEXCI
073500       WHEN    DUMP-PRINT                                         WUGSEXCI
073600         MOVE  3001                 TO     DUMP-CODE              WUGSEXCI
073700         MOVE 'ILBOABN0'            TO     PROGRAMM               WUGSEXCI
073800         CALL  PROGRAMM             USING  DUMP-CODE              WUGSEXCI
073900                                                                  WUGSEXCI
074000       WHEN    OTHER                                              WUGSEXCI
074100         MOVE  3001                 TO     RETURN-CODE            WUGSEXCI
074200         STOP  RUN                                                WUGSEXCI
074300                                                                  WUGSEXCI
074400     END-EVALUATE                                                 WUGSEXCI
074500                                                                  WUGSEXCI
074600     .                                                            WUGSEXCI
074700                                                                  WUGSEXCI
074800     SKIP3                                                        WUGSEXCI
074900     SKIP3                                                        WUGSEXCI
075000     SKIP3                                                        WUGSEXCI
075100*                                                                 WUGSEXCI
075200***      Q U E L L E N P R O G R A M M E N D E                    WUGSEXCI
075300*                                                                 WUGSEXCI
075400     SKIP3                                                        WUGSEXCI
075500 END PROGRAM  WUGSEXCI.                                           WUGSEXCI
