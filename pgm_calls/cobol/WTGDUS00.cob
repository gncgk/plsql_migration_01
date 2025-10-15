000100*                                                                 WTGDUS00
000200***      E  R  K  E  N  N  U  N  G  S  T  E  I  L                 WTGDUS00
000300*                                                                 WTGDUS00
000400     SKIP3                                                        WTGDUS00
000500 IDENTIFICATION DIVISION.                                         WTGDUS00
000600 PROGRAM-ID.                     WTGDUS00.                        WTGDUS00
000700     SKIP3                                                        WTGDUS00
000800*                                                                 WTGDUS00
000900*    ERSTELLT VON:     MANFRED EINEDER                            WTGDUS00
001000*    ERSTELLT AM :     05.08.2013                                 WTGDUS00
001100*                                                                 WTGDUS00
001200*    BESCHREIBUNG:     MAPPING US QUELLENSTEUER                   WTGDUS00
001300*                                                                 WTGDUS00
001400*                                                                 WTGDUS00
001500*                                                                 WTGDUS00
001600***************************************************************** WTGDUS00
001700*                     MODIFICATIONS LOG                         * WTGDUS00
001800***************************************************************** WTGDUS00
001900* CODE       AUTHOR  DATE       DESCRIPTION                       WTGDUS00
002000* ---------- ------- ---------- ------------------------------    WTGDUS00
002100* ITBC-7846  QQ      07.11.2013 RECOMPILE WEGEN WGD1AKUN          WTGDUS00
002200* ITBC-12066 D.ERNST 23.05.2014 ÄND. EBER01; EBER02: INST IN KNR  WTGDUS00
002300* ITBC-24253 D.ERNST 13.05.2016 RECOMPILE WEGEN WGD1AKUN     163  WTGDUS00
002400* ITBC-58328 D.ERNST 28.10.2021 RECOMP. WG. WGD1AKUN         214W WTGDUS00
002500***************************************************************** WTGDUS00
002600*                                                                 WTGDUS00
002700     SKIP3                                                        WTGDUS00
002800 TITLE 'MAPPING US QUELLENSTEUER'                                 WTGDUS00
002900     SKIP3                                                        WTGDUS00
003000*                                                                 WTGDUS00
003100***      M  A  S  C  H  I  N  E  N  T  E  I  L                    WTGDUS00
003200*                                                                 WTGDUS00
003300     SKIP3                                                        WTGDUS00
003400 ENVIRONMENT DIVISION.                                            WTGDUS00
003500     SKIP3                                                        WTGDUS00
003600*                                                                 WTGDUS00
003700***      H A R D W A R E  -  B E S C H R E I B U N G              WTGDUS00
003800*                                                                 WTGDUS00
003900     SKIP3                                                        WTGDUS00
004000 CONFIGURATION SECTION.                                           WTGDUS00
004100     SKIP3                                                        WTGDUS00
004200 SOURCE-COMPUTER.                                                 WTGDUS00
004300     IBM-370                                                      WTGDUS00
004400     .                                                            WTGDUS00
004500 OBJECT-COMPUTER.                                                 WTGDUS00
004600     IBM-370                                                      WTGDUS00
004700     .                                                            WTGDUS00
004800 SPECIAL-NAMES.                                                   WTGDUS00
004900     CONSOLE           IS   CONSOLE                               WTGDUS00
005000     DECIMAL-POINT     IS   COMMA                                 WTGDUS00
005100     .                                                            WTGDUS00
005200     EJECT                                                        WTGDUS00
005300*                                                                 WTGDUS00
005400***      D  A  T  E  N  T  E  I  L                                WTGDUS00
005500*                                                                 WTGDUS00
005600     SKIP3                                                        WTGDUS00
005700 DATA DIVISION.                                                   WTGDUS00
005800     SKIP3                                                        WTGDUS00
005900*                                                                 WTGDUS00
006000***      D A T E N  -  B E S C H R E I B U N G                    WTGDUS00
006100*                                                                 WTGDUS00
006200     SKIP3                                                        WTGDUS00
006300 WORKING-STORAGE SECTION.                                         WTGDUS00
006400     SKIP3                                                        WTGDUS00
006500*                                                                 WTGDUS00
006600***      ALLGEMEINE FELDER                                        WTGDUS00
006700*                                                                 WTGDUS00
006800     SKIP2                                                        WTGDUS00
006900 01  CJTFIXD.                                                     WTGDUS00
007000                                                                  WTGDUS00
007100     COPY  CJTFIXD  REPLACING  'PROGNAME' BY 'WTGDUS00'.          WTGDUS00
007200     EJECT                                                        WTGDUS00
007300*                                                                 WTGDUS00
007400***      PARAMETERLEISTE DCDATI00  -  DATUMS-ERMITTLUNG           WTGDUS00
007500*                                                                 WTGDUS00
007600     SKIP2                                                        WTGDUS00
007700 01  CDDATI00.                                                    WTGDUS00
007800                                                                  WTGDUS00
007900     COPY  CDDATI00.                                              WTGDUS00
008000     EJECT                                                        WTGDUS00
008100*                                                                 WTGDUS00
008200***      HILFSFELDER UND KONSTANTE.                               WTGDUS00
008300*                                                                 WTGDUS00
008400     SKIP2                                                        WTGDUS00
008500 01  HILF-UND-KONST.                                              WTGDUS00
008600                                                                  WTGDUS00
008700     05 AKUN-KEY.                                                 WTGDUS00
008800       10 AKUN-KEY-INST          PIC  X(004).                     WTGDUS00
008900       10 AKUN-KEY-KNR           PIC  X(008).                     WTGDUS00
009000                                                                  WTGDUS00
009100     05 TB40-KEY.                                                 WTGDUS00
009200       10 TB40-KEY-INST          PIC  X(004).                     WTGDUS00
009300       10 TB40-KEY-KNR           PIC  X(008).                     WTGDUS00
009400     EJECT                                                        WTGDUS00
009500*                                                                 WTGDUS00
009600***      D A T E I  -  V E R A R B E I T U N G                    WTGDUS00
009700*                                                                 WTGDUS00
009800     SKIP3                                                        WTGDUS00
009900*                                                                 WTGDUS00
010000***      PARAMETERLEISTE DCFILE00  -  DATEI-ZUGRIFFE              WTGDUS00
010100*                                                                 WTGDUS00
010200     SKIP2                                                        WTGDUS00
010300 01  CDFILE00.                                                    WTGDUS00
010400                                                                  WTGDUS00
010500     COPY  CDFILE00.                                              WTGDUS00
010600     EJECT                                                        WTGDUS00
010700*                                                                 WTGDUS00
010800***      VERARBEITUNGS-TABELLE DCFILE00  -  DATEI-ZUGRIFFE        WTGDUS00
010900*                                                                 WTGDUS00
011000     SKIP2                                                        WTGDUS00
011100 01  TAB-FILE-D.                                                  WTGDUS00
011200                                                                  WTGDUS00
011300     05  PIC  X(021)             VALUE  'EIN01   ,11, ,000,000'.  WTGDUS00
011400     05  PIC  X(021)             VALUE  'EIN02   ,11, ,000,000'.  WTGDUS00
011500     05  PIC  X(021)             VALUE  'AUS01   ,31, ,000,000'.  WTGDUS00
011600     SKIP2                                                        WTGDUS00
011700     SKIP2                                                        WTGDUS00
011800 01  TAB-FILE-H.                                                  WTGDUS00
011900                                                                  WTGDUS00
012000     05  TAB-FILE-MAX            PIC  9(008)      BINARY          WTGDUS00
012100                                                  VALUE  ZERO.    WTGDUS00
012200     EJECT                                                        WTGDUS00
012300*                                                                 WTGDUS00
012400***      STATUS-CODES FÜR PRÜFEN DATEI-ZUGRIFFE                   WTGDUS00
012500*                                                                 WTGDUS00
012600     SKIP2                                                        WTGDUS00
012700 01  STATUS-CODES.                                                WTGDUS00
012800     SKIP2                                                        WTGDUS00
012900     05  EIN01-STATUS            PIC  X(001)      VALUE '0'.      WTGDUS00
013000       88  EIN01-OKAY            VALUE  '0'.                      WTGDUS00
013100       88  EIN01-EOF             VALUE  '1'.                      WTGDUS00
013200       88  EIN01-NOT             VALUE  '2'.                      WTGDUS00
013300       88  EIN01-DUP             VALUE  '3'.                      WTGDUS00
013400       88  EIN01-NOK             VALUE  '1' THRU '9'.             WTGDUS00
013500     SKIP2                                                        WTGDUS00
013600     05  EIN02-STATUS            PIC  X(001)      VALUE '0'.      WTGDUS00
013700       88  EIN02-OKAY            VALUE  '0'.                      WTGDUS00
013800       88  EIN02-EOF             VALUE  '1'.                      WTGDUS00
013900       88  EIN02-NOT             VALUE  '2'.                      WTGDUS00
014000       88  EIN02-DUP             VALUE  '3'.                      WTGDUS00
014100       88  EIN02-NOK             VALUE  '1' THRU '9'.             WTGDUS00
014200     EJECT                                                        WTGDUS00
014300*                                                                 WTGDUS00
014400***      S T R U K T U R  -  B E S C H R E I B U N G              WTGDUS00
014500*                                                                 WTGDUS00
014600     SKIP3                                                        WTGDUS00
014700*                                                                 WTGDUS00
014800***      EIN01 - ALLE KUNDEN AUS ALLEGRO MIT US QUELLENSTEUER     WTGDUS00
014900*                                                                 WTGDUS00
015000     SKIP2                                                        WTGDUS00
015100 01  EBER01.                                                      WTGDUS00
015200     05  TB40-CUS-ENT            PIC  X(004).                     WTGDUS00
015300     05  TB40-CUS-NUM            PIC  X(008).                     WTGDUS00
015400     05  TB40-W8BEN              PIC  X(001).                     WTGDUS00
015500     05  TB40-W8BEN-E            PIC  X(001).                     WTGDUS00
015600     05  TB40-W8BEN-DATE         PIC  X(010).                     WTGDUS00
015700     05  FILLER                  PIC  X(001).                     WTGDUS00
015800     05  TB40-W8BEN-E-DATE       PIC  X(010).                     WTGDUS00
015900     05  FILLER                  PIC  X(001).                     WTGDUS00
016000     05  TB40-SECURITY           PIC  X(001).                     WTGDUS00
016100     05  TB40-SECURITY-DATE      PIC  X(010).                     WTGDUS00
016200     05  FILLER                  PIC  X(001).                     WTGDUS00
016300     05  TB40-W9                 PIC  X(001).                     WTGDUS00
016400     05  TB40-TIN                PIC  X(009).                     WTGDUS00
016500     05  TB40-WAIVER             PIC  X(001).                     WTGDUS00
016600     05  TB40-CITIZENSHIP        PIC  X(001).                     WTGDUS00
016700     05  TB40-DOCU-EVIDENCE      PIC  X(001).                     WTGDUS00
016800     05  TB40-LEGEND             PIC  X(001).                     WTGDUS00
016900     05  TB40-LEGEND-DATE        PIC  X(010).                     WTGDUS00
017000     05  FILLER                  PIC  X(001).                     WTGDUS00
017100     05  TB40-FINANCIAL          PIC  X(001).                     WTGDUS00
017200     05  TB40-TESTING-DATE       PIC  X(010).                     WTGDUS00
017300     05  FILLER                  PIC  X(001).                     WTGDUS00
017400     05  TB40-US-COMPANY         PIC  X(001).                     WTGDUS00
017500     05  TB40-US-PERSON          PIC  X(003).                     WTGDUS00
017600     05  TB40-EXEMPT-ENTITY      PIC  X(003).                     WTGDUS00
017700     05  TB40-NON-US-STATUS      PIC  X(003).                     WTGDUS00
017800     05  TB40-LEGAL-STATUS       PIC  X(003).                     WTGDUS00
017900     05  TB40-US-OWNERSHIP       PIC  X(001).                     WTGDUS00
018000     05  TB40-EIN                PIC  X(009).                     WTGDUS00
018100     05  TB40-GIIN               PIC  X(019).                     WTGDUS00
018200     05  TB40-SUBKATEGORIE       PIC  X(003).                     WTGDUS00
018300     05  TB40-DOCU-DATE          PIC  X(010).                     WTGDUS00
018400     05  FILLER                  PIC  X(001).                     WTGDUS00
018500     EJECT                                                        WTGDUS00
018600*                                                                 WTGDUS00
018700***      EIN02 - ALLE KUNDEN MIT DEPOTS                           WTGDUS00
018800*                                                                 WTGDUS00
018900     SKIP2                                                        WTGDUS00
019000 01  EBER02.                                                      WTGDUS00
019100                                                                  WTGDUS00
019200     COPY  WGDCAKUN.                                              WTGDUS00
019300     EJECT                                                        WTGDUS00
019400*                                                                 WTGDUS00
019500***      AUS01 - ALLE KUNDEN MIT DEPOTS UND US QUELLENSTEUER      WTGDUS00
019600***              FÜR GEOS                                         WTGDUS00
019700*                                                                 WTGDUS00
019800     SKIP2                                                        WTGDUS00
019900**** LEN ABER01-INIT >= LEN ABER01:                               WTGDUS00
020000 01  ABER01-INIT                 PIC  X(200).                     WTGDUS00
020100     SKIP2                                                        WTGDUS00
020200     SKIP2                                                        WTGDUS00
020300 01  ABER01.                                                      WTGDUS00
020400                                                                  WTGDUS00
020500     COPY  WGDCAKUS.                                              WTGDUS00
020600     EJECT                                                        WTGDUS00
020700*                                                                 WTGDUS00
020800***      E X T E R N E   D A T E N                                WTGDUS00
020900*                                                                 WTGDUS00
021000     SKIP3                                                        WTGDUS00
021100 LINKAGE SECTION.                                                 WTGDUS00
021200     SKIP3                                                        WTGDUS00
021300*                                                                 WTGDUS00
021400***      D C F I L E 0 0  -  B E S C H R E I B U N G              WTGDUS00
021500*                                                                 WTGDUS00
021600     SKIP2                                                        WTGDUS00
021700 01  TAB-FILE-S.                                                  WTGDUS00
021800                                                                  WTGDUS00
021900     05  TAB-FILE                OCCURS           1 TO 50         WTGDUS00
022000                                 DEPENDING ON     TAB-FILE-MAX    WTGDUS00
022100                                 INDEXED BY       TFI-I.          WTGDUS00
022200       10  TFI-DDN               PIC  X(008).                     WTGDUS00
022300       10  FILLER                PIC  X(001).                     WTGDUS00
022400       10  TFI-FUNK              PIC  X(001).                     WTGDUS00
022500       10  TFI-SUBF              PIC  X(001).                     WTGDUS00
022600       10  FILLER                PIC  X(001).                     WTGDUS00
022700       10  TFI-SUBFO             PIC  X(001).                     WTGDUS00
022800       10  FILLER                PIC  X(001).                     WTGDUS00
022900       10  TFI-KEYP              PIC  9(003).                     WTGDUS00
023000       10  FILLER                PIC  X(001).                     WTGDUS00
023100       10  TFI-KEYL              PIC  9(003).                     WTGDUS00
023200     EJECT                                                        WTGDUS00
023300*                                                                 WTGDUS00
023400***      P  R  O  Z  E  D  U  R  T  E  I  L                       WTGDUS00
023500*                                                                 WTGDUS00
023600     SKIP3                                                        WTGDUS00
023700 PROCEDURE DIVISION.                                              WTGDUS00
023800     SKIP3                                                        WTGDUS00
023900*                                                                 WTGDUS00
024000***      H A U P T P R O G R A M M                                WTGDUS00
024100*                                                                 WTGDUS00
024200     SKIP3                                                        WTGDUS00
024300 HAUPTPROGRAMM                                                    WTGDUS00
024400     SECTION.                                                     WTGDUS00
024500                                                                  WTGDUS00
024600     PERFORM        VORLAUF                                       WTGDUS00
024700                                                                  WTGDUS00
024800     PERFORM        LESEN-EIN01                                   WTGDUS00
024900     PERFORM        LESEN-EIN02                                   WTGDUS00
025000                                                                  WTGDUS00
025100     PERFORM        WITH  TEST  BEFORE                            WTGDUS00
025200     UNTIL          EIN01-NOK                                     WTGDUS00
025300                                                                  WTGDUS00
025400       PERFORM      WITH  TEST  BEFORE                            WTGDUS00
025500         UNTIL      EIN02-NOK                                     WTGDUS00
025600            OR      AKUN-KEY >= TB40-KEY                          WTGDUS00
025700                                                                  WTGDUS00
025800         PERFORM    LESEN-EIN02                                   WTGDUS00
025900                                                                  WTGDUS00
026000       END-PERFORM                                                WTGDUS00
026100                                                                  WTGDUS00
026200       IF           EIN02-OKAY                                    WTGDUS00
026300       AND          AKUN-KEY  = TB40-KEY                          WTGDUS00
026400       THEN                                                       WTGDUS00
026500         PERFORM    BEFUELLEN-ABER01                              WTGDUS00
026600         PERFORM    WRITE-AUS01                                   WTGDUS00
026700       END-IF                                                     WTGDUS00
026800                                                                  WTGDUS00
026900       PERFORM      LESEN-EIN01                                   WTGDUS00
027000                                                                  WTGDUS00
027100     END-PERFORM                                                  WTGDUS00
027200                                                                  WTGDUS00
027300     PERFORM        SCHLUSSROUTINE                                WTGDUS00
027400     MOVE           ZEROES                TO     RETURN-CODE      WTGDUS00
027500     STOP           RUN.                                          WTGDUS00
027600     EJECT                                                        WTGDUS00
027700*                                                                 WTGDUS00
027800***      U N T E R P R O G R A M M E                              WTGDUS00
027900*                                                                 WTGDUS00
028000     SKIP3                                                        WTGDUS00
028100*                                                                 WTGDUS00
028200***      V O R L A U F                                            WTGDUS00
028300*                                                                 WTGDUS00
028400     SKIP3                                                        WTGDUS00
028500 VORLAUF                                                          WTGDUS00
028600     SECTION.                                                     WTGDUS00
028700                                                                  WTGDUS00
028800     PERFORM    FIXDATEN-INITIALISIEREN                           WTGDUS00
028900     SET        ENV-BATCH           TO     TRUE                   WTGDUS00
029000                                                                  WTGDUS00
029100     MOVE      'DCDATI00'           TO     PROGRAMM               WTGDUS00
029200     CALL       PROGRAMM            USING  CDDATI00               WTGDUS00
029300                                                                  WTGDUS00
029400     PERFORM    OPEN-DCFILE00                                     WTGDUS00
029500                                                                  WTGDUS00
029600     INITIALIZE EBER01                                            WTGDUS00
029700     INITIALIZE EBER02                                            WTGDUS00
029800                                                                  WTGDUS00
029900     INITIALIZE ABER01                                            WTGDUS00
030000     MOVE      '1800-01-01'         TO     AKUS-W8BEN-DATE        WTGDUS00
030100                                           AKUS-W8BEN-E-DATE      WTGDUS00
030200                                           AKUS-DBA-DATE          WTGDUS00
030300                                           AKUS-NIOFFLEG-DATE     WTGDUS00
030400                                                                  WTGDUS00
030500     MOVE       ABER01              TO     ABER01-INIT            WTGDUS00
030600                                                                  WTGDUS00
030700     .                                                            WTGDUS00
030800                                                                  WTGDUS00
030900 VORLAUF-END.                                                     WTGDUS00
031000     EXIT.                                                        WTGDUS00
031100     EJECT                                                        WTGDUS00
031200*                                                                 WTGDUS00
031300***      LESEN EIN01, BEF. KEYFELDER                              WTGDUS00
031400*                                                                 WTGDUS00
031500     SKIP3                                                        WTGDUS00
031600 LESEN-EIN01                                                      WTGDUS00
031700     SECTION.                                                     WTGDUS00
031800                                                                  WTGDUS00
031900     PERFORM  READNEXT-EIN01                                      WTGDUS00
032000                                                                  WTGDUS00
032100     IF       EIN01-OKAY                                          WTGDUS00
032200     THEN                                                         WTGDUS00
032300       MOVE   TB40-CUS-ENT  TO  TB40-KEY-INST                     WTGDUS00
032400       MOVE   TB40-CUS-NUM  TO  TB40-KEY-KNR                      WTGDUS00
032500     END-IF                                                       WTGDUS00
032600                                                                  WTGDUS00
032700     .                                                            WTGDUS00
032800                                                                  WTGDUS00
032900 LESEN-EIN01-END.                                                 WTGDUS00
033000     EXIT.                                                        WTGDUS00
033100     EJECT                                                        WTGDUS00
033200*                                                                 WTGDUS00
033300***      LESEN EIN02, BEF. KEYFELDER                              WTGDUS00
033400*                                                                 WTGDUS00
033500     SKIP3                                                        WTGDUS00
033600 LESEN-EIN02                                                      WTGDUS00
033700     SECTION.                                                     WTGDUS00
033800                                                                  WTGDUS00
033900     PERFORM  READNEXT-EIN02                                      WTGDUS00
034000                                                                  WTGDUS00
034100**** POS 1-4: INST; POS 5-12: KNR                                 WTGDUS00
034200     IF       EIN02-OKAY                                          WTGDUS00
034300     THEN                                                         WTGDUS00
034400       MOVE   AKUN-KNR      TO  AKUN-KEY                          WTGDUS00
034500     END-IF                                                       WTGDUS00
034600                                                                  WTGDUS00
034700     .                                                            WTGDUS00
034800                                                                  WTGDUS00
034900 LESEN-EIN02-END.                                                 WTGDUS00
035000     EXIT.                                                        WTGDUS00
035100     EJECT                                                        WTGDUS00
035200*                                                                 WTGDUS00
035300***      KUNDEN-FELDER ÜBERTRAGEN                                 WTGDUS00
035400*                                                                 WTGDUS00
035500     SKIP3                                                        WTGDUS00
035600 BEFUELLEN-ABER01                                                 WTGDUS00
035700     SECTION.                                                     WTGDUS00
035800                                                                  WTGDUS00
035900     MOVE    ABER01-INIT            TO  ABER01                    WTGDUS00
036000                                                                  WTGDUS00
036100     MOVE    AKUN-MAND-ID           TO  AKUS-MAND-ID              WTGDUS00
036200     MOVE    AKUN-KEY               TO  AKUS-KNR                  WTGDUS00
036300                                                                  WTGDUS00
036400     IF      TB40-W8BEN          NOT =  LOW-VALUES                WTGDUS00
036500     THEN                                                         WTGDUS00
036600       MOVE  TB40-W8BEN             TO  AKUS-W8BEN                WTGDUS00
036700     END-IF                                                       WTGDUS00
036800                                                                  WTGDUS00
036900     IF      TB40-W8BEN-DATE     NOT = LOW-VALUES                 WTGDUS00
037000     THEN                                                         WTGDUS00
037100       MOVE  TB40-W8BEN-DATE        TO  AKUS-W8BEN-DATE           WTGDUS00
037200     END-IF                                                       WTGDUS00
037300                                                                  WTGDUS00
037400     IF      TB40-W8BEN-E        NOT =  LOW-VALUES                WTGDUS00
037500     THEN                                                         WTGDUS00
037600       MOVE  TB40-W8BEN-E           TO  AKUS-W8BEN-E              WTGDUS00
037700     END-IF                                                       WTGDUS00
037800                                                                  WTGDUS00
037900     IF      TB40-W8BEN-E-DATE   NOT = LOW-VALUES                 WTGDUS00
038000     THEN                                                         WTGDUS00
038100       MOVE  TB40-W8BEN-E-DATE      TO  AKUS-W8BEN-E-DATE         WTGDUS00
038200     END-IF                                                       WTGDUS00
038300                                                                  WTGDUS00
038400     IF      TB40-SECURITY       NOT =  LOW-VALUES                WTGDUS00
038500     THEN                                                         WTGDUS00
038600       MOVE  TB40-SECURITY          TO  AKUS-DBA                  WTGDUS00
038700     END-IF                                                       WTGDUS00
038800                                                                  WTGDUS00
038900     IF      TB40-SECURITY-DATE  NOT =  LOW-VALUES                WTGDUS00
039000     THEN                                                         WTGDUS00
039100       MOVE  TB40-SECURITY-DATE     TO  AKUS-DBA-DATE             WTGDUS00
039200     END-IF                                                       WTGDUS00
039300                                                                  WTGDUS00
039400     IF      TB40-W9             NOT =  LOW-VALUES                WTGDUS00
039500     THEN                                                         WTGDUS00
039600       MOVE  TB40-W9                TO  AKUS-W9                   WTGDUS00
039700     END-IF                                                       WTGDUS00
039800                                                                  WTGDUS00
039900     IF      TB40-TIN            NOT =  LOW-VALUES                WTGDUS00
040000     THEN                                                         WTGDUS00
040100       MOVE  TB40-TIN               TO  AKUS-TIN                  WTGDUS00
040200     END-IF                                                       WTGDUS00
040300                                                                  WTGDUS00
040400     IF      TB40-EIN            NOT =  LOW-VALUES                WTGDUS00
040500     THEN                                                         WTGDUS00
040600       MOVE  TB40-EIN               TO  AKUS-EIN                  WTGDUS00
040700     END-IF                                                       WTGDUS00
040800                                                                  WTGDUS00
040900     IF      TB40-GIIN           NOT =  LOW-VALUES                WTGDUS00
041000     THEN                                                         WTGDUS00
041100       MOVE  TB40-GIIN              TO  AKUS-GIIN                 WTGDUS00
041200     END-IF                                                       WTGDUS00
041300                                                                  WTGDUS00
041400     IF      TB40-LEGEND         NOT =  LOW-VALUES                WTGDUS00
041500     THEN                                                         WTGDUS00
041600       MOVE  TB40-LEGEND            TO  AKUS-NIOFFLEG             WTGDUS00
041700     END-IF                                                       WTGDUS00
041800                                                                  WTGDUS00
041900     IF      TB40-LEGEND-DATE    NOT =  LOW-VALUES                WTGDUS00
042000     THEN                                                         WTGDUS00
042100       MOVE  TB40-LEGEND-DATE       TO  AKUS-NIOFFLEG-DATE        WTGDUS00
042200     END-IF                                                       WTGDUS00
042300                                                                  WTGDUS00
042400     IF      TB40-NON-US-STATUS  NOT =  LOW-VALUES                WTGDUS00
042500     THEN                                                         WTGDUS00
042600       MOVE  TB40-NON-US-STATUS     TO  AKUS-NON-US-STATUS        WTGDUS00
042700     END-IF                                                       WTGDUS00
042800                                                                  WTGDUS00
042900     IF      TB40-WAIVER         NOT =  LOW-VALUES                WTGDUS00
043000     THEN                                                         WTGDUS00
043100       MOVE  TB40-WAIVER            TO  AKUS-WAIVER               WTGDUS00
043200     END-IF                                                       WTGDUS00
043300                                                                  WTGDUS00
043400     IF      TB40-WAIVER         NOT =  LOW-VALUES                WTGDUS00
043500     THEN                                                         WTGDUS00
043600       MOVE  TB40-CITIZENSHIP       TO  AKUS-VERL-US              WTGDUS00
043700     END-IF                                                       WTGDUS00
043800                                                                  WTGDUS00
043900     IF      TB40-US-COMPANY     NOT =  LOW-VALUES                WTGDUS00
044000     THEN                                                         WTGDUS00
044100       MOVE  TB40-US-COMPANY        TO  AKUS-US-GES               WTGDUS00
044200     END-IF                                                       WTGDUS00
044300                                                                  WTGDUS00
044400     IF      TB40-US-PERSON      NOT =  LOW-VALUES                WTGDUS00
044500     THEN                                                         WTGDUS00
044600       MOVE  TB40-US-PERSON         TO  AKUS-AND-US-PERS          WTGDUS00
044700     END-IF                                                       WTGDUS00
044800                                                                  WTGDUS00
044900     .                                                            WTGDUS00
045000                                                                  WTGDUS00
045100 BEFUELLEN-ABER01-END.                                            WTGDUS00
045200     EXIT.                                                        WTGDUS00
045300     EJECT                                                        WTGDUS00
045400*                                                                 WTGDUS00
045500***      S C H L U S S R O U T I N E                              WTGDUS00
045600*                                                                 WTGDUS00
045700     SKIP3                                                        WTGDUS00
045800 SCHLUSSROUTINE                                                   WTGDUS00
045900     SECTION.                                                     WTGDUS00
046000                                                                  WTGDUS00
046100     PERFORM     CLOSE-DCFILE00                                   WTGDUS00
046200                                                                  WTGDUS00
046300     .                                                            WTGDUS00
046400                                                                  WTGDUS00
046500 SCHLUSSROUTINE-END.                                              WTGDUS00
046600     EXIT.                                                        WTGDUS00
046700     EJECT                                                        WTGDUS00
046800*                                                                 WTGDUS00
046900***      S T A N D A R D R O U T I N E N                          WTGDUS00
047000*                                                                 WTGDUS00
047100     SKIP3                                                        WTGDUS00
047200*---------------------------------------------------------------* WTGDUS00
047300*    *** ACHTUNG ***                                            * WTGDUS00
047400*    AB DIESEM ZEITPUNKT SIND NUR MEHR STANDARD-ROUTINEN ZU     * WTGDUS00
047500*    KODIEREN, DIE   K E I N E   APPLIKATIONSSPEZIFISCHE        * WTGDUS00
047600*    LOGIK ENTHALTEN DÜRFEN.                                    * WTGDUS00
047700*---------------------------------------------------------------* WTGDUS00
047800     SKIP3                                                        WTGDUS00
047900*                                                                 WTGDUS00
048000***      FIXDATEN INITIALISIEREN                                  WTGDUS00
048100*                                                                 WTGDUS00
048200     SKIP2                                                        WTGDUS00
048300 FIXDATEN-INITIALISIEREN                                          WTGDUS00
048400     SECTION.                                                     WTGDUS00
048500                                                                  WTGDUS00
048600     COPY      UJTFIXD.                                           WTGDUS00
048700     .                                                            WTGDUS00
048800                                                                  WTGDUS00
048900 END-SECTION.                                                     WTGDUS00
049000     EXIT.                                                        WTGDUS00
049100     EJECT                                                        WTGDUS00
049200*                                                                 WTGDUS00
049300***      LESEN SCHV-STATISTIK-AUSWERTUNGSDATEI                    WTGDUS00
049400*                                                                 WTGDUS00
049500     SKIP2                                                        WTGDUS00
049600 READNEXT-EIN01                                                   WTGDUS00
049700     SECTION.                                                     WTGDUS00
049800                                                                  WTGDUS00
049900     INITIALIZE CDFILE00                                          WTGDUS00
050000     SET        FI00F-READ          TO     TRUE                   WTGDUS00
050100     SET        FI00SF-SEQ          TO     TRUE                   WTGDUS00
050200     MOVE      'EIN01'              TO     FI00U-DDNAME           WTGDUS00
050300                                                                  WTGDUS00
050400     MOVE      'DCFILE00'           TO     PROGRAMM               WTGDUS00
050500     CALL       PROGRAMM            USING  CDFILE00,              WTGDUS00
050600                                           EBER01                 WTGDUS00
050700                                                                  WTGDUS00
050800     MOVE       FI00RC              TO     EIN01-STATUS           WTGDUS00
050900                                                                  WTGDUS00
051000     IF         FI00RC-ABEND                                      WTGDUS00
051100     THEN                                                         WTGDUS00
051200       PERFORM  PROGRAMM-ABBRUCH                                  WTGDUS00
051300     END-IF                                                       WTGDUS00
051400                                                                  WTGDUS00
051500                                                                  WTGDUS00
051600     .                                                            WTGDUS00
051700                                                                  WTGDUS00
051800 READNEXT-EIN01-END.                                              WTGDUS00
051900     EXIT.                                                        WTGDUS00
052000     EJECT                                                        WTGDUS00
052100*                                                                 WTGDUS00
052200***      LESEN SCHV-STATISTIK-AUSWERTUNGSDATEI                    WTGDUS00
052300*                                                                 WTGDUS00
052400     SKIP2                                                        WTGDUS00
052500 READNEXT-EIN02                                                   WTGDUS00
052600     SECTION.                                                     WTGDUS00
052700                                                                  WTGDUS00
052800     INITIALIZE CDFILE00                                          WTGDUS00
052900     SET        FI00F-READ          TO     TRUE                   WTGDUS00
053000     SET        FI00SF-SEQ          TO     TRUE                   WTGDUS00
053100     MOVE      'EIN02'              TO     FI00U-DDNAME           WTGDUS00
053200                                                                  WTGDUS00
053300     MOVE      'DCFILE00'           TO     PROGRAMM               WTGDUS00
053400     CALL       PROGRAMM            USING  CDFILE00,              WTGDUS00
053500                                           EBER02                 WTGDUS00
053600                                                                  WTGDUS00
053700     MOVE       FI00RC              TO     EIN02-STATUS           WTGDUS00
053800                                                                  WTGDUS00
053900     IF         FI00RC-ABEND                                      WTGDUS00
054000     THEN                                                         WTGDUS00
054100       PERFORM  PROGRAMM-ABBRUCH                                  WTGDUS00
054200     END-IF                                                       WTGDUS00
054300                                                                  WTGDUS00
054400     .                                                            WTGDUS00
054500                                                                  WTGDUS00
054600 READNEXT-EIN02-END.                                              WTGDUS00
054700     EXIT.                                                        WTGDUS00
054800     EJECT                                                        WTGDUS00
054900*                                                                 WTGDUS00
055000***      SCHREIBEN KONTEN-DRUCKDATEI                              WTGDUS00
055100*                                                                 WTGDUS00
055200     SKIP2                                                        WTGDUS00
055300 WRITE-AUS01                                                      WTGDUS00
055400     SECTION.                                                     WTGDUS00
055500                                                                  WTGDUS00
055600     INITIALIZE CDFILE00                                          WTGDUS00
055700     SET        FI00F-WRITE         TO     TRUE                   WTGDUS00
055800     SET        FI00SF-SEQ          TO     TRUE                   WTGDUS00
055900     MOVE      'AUS01  '            TO     FI00U-DDNAME           WTGDUS00
056000                                                                  WTGDUS00
056100     MOVE      'DCFILE00'           TO     PROGRAMM               WTGDUS00
056200     CALL       PROGRAMM            USING  CDFILE00,              WTGDUS00
056300                                           ABER01                 WTGDUS00
056400                                                                  WTGDUS00
056500     IF         FI00RC-ABEND                                      WTGDUS00
056600     THEN                                                         WTGDUS00
056700       PERFORM  PROGRAMM-ABBRUCH                                  WTGDUS00
056800     END-IF                                                       WTGDUS00
056900                                                                  WTGDUS00
057000     .                                                            WTGDUS00
057100                                                                  WTGDUS00
057200 WRITE-AUS01-END.                                                 WTGDUS00
057300     EXIT.                                                        WTGDUS00
057400     EJECT                                                        WTGDUS00
057500*                                                                 WTGDUS00
057600***      ERÖFFNEN DATEIEN                                         WTGDUS00
057700*                                                                 WTGDUS00
057800     SKIP2                                                        WTGDUS00
057900 OPEN-DCFILE00                                                    WTGDUS00
058000     SECTION.                                                     WTGDUS00
058100                                                                  WTGDUS00
058200     CALL        'DCPTRTAB'       USING    PARM-PTR,              WTGDUS00
058300                                           TAB-FILE-D             WTGDUS00
058400     SET          ADDRESS OF TAB-FILE-S    TO   PARM-PTR          WTGDUS00
058500                                                                  WTGDUS00
058600     COMPUTE      TAB-FILE-MAX      =      LENGTH OF TAB-FILE-D   WTGDUS00
058700                                    /      LENGTH OF TAB-FILE     WTGDUS00
058800                                                                  WTGDUS00
058900                                                                  WTGDUS00
059000     PERFORM      WITH TEST         BEFORE                        WTGDUS00
059100     VARYING      TFI-I             FROM   1  BY  1               WTGDUS00
059200     UNTIL        TFI-I             >      TAB-FILE-MAX           WTGDUS00
059300                                                                  WTGDUS00
059400       MOVE       TFI-FUNK(TFI-I)   TO     FI00FUNK               WTGDUS00
059500       MOVE       TFI-SUBF(TFI-I)   TO     FI00SUBF               WTGDUS00
059600       MOVE       TFI-SUBFO(TFI-I)  TO     FI00SUBF-OPEN          WTGDUS00
059700       MOVE       TFI-DDN(TFI-I)    TO     FI00U-DDNAME           WTGDUS00
059800       MOVE       TFI-KEYP(TFI-I)   TO     FI00U-KEYP             WTGDUS00
059900       MOVE       TFI-KEYL(TFI-I)   TO     FI00U-KEYL             WTGDUS00
060000                                                                  WTGDUS00
060100       MOVE      'DCFILE00'         TO     PROGRAMM               WTGDUS00
060200       CALL       PROGRAMM          USING  CDFILE00               WTGDUS00
060300                                                                  WTGDUS00
060400       IF         FI00RC-ABEND                                    WTGDUS00
060500       THEN                                                       WTGDUS00
060600         PERFORM  PROGRAMM-ABBRUCH                                WTGDUS00
060700       END-IF                                                     WTGDUS00
060800                                                                  WTGDUS00
060900     END-PERFORM                                                  WTGDUS00
061000                                                                  WTGDUS00
061100     .                                                            WTGDUS00
061200                                                                  WTGDUS00
061300 END-SECTION.                                                     WTGDUS00
061400     EXIT.                                                        WTGDUS00
061500     EJECT                                                        WTGDUS00
061600*                                                                 WTGDUS00
061700***      SCHLIESSEN DATEIEN                                       WTGDUS00
061800*                                                                 WTGDUS00
061900     SKIP2                                                        WTGDUS00
062000 CLOSE-DCFILE00                                                   WTGDUS00
062100     SECTION.                                                     WTGDUS00
062200                                                                  WTGDUS00
062300     INITIALIZE CDFILE00                                          WTGDUS00
062400     SET        FI00F-CLOSE-ALL     TO     TRUE                   WTGDUS00
062500                                                                  WTGDUS00
062600     MOVE      'DCFILE00'           TO     PROGRAMM               WTGDUS00
062700     CALL       PROGRAMM            USING  CDFILE00               WTGDUS00
062800                                                                  WTGDUS00
062900     IF         FI00RC-ABEND                                      WTGDUS00
063000     THEN                                                         WTGDUS00
063100       PERFORM  PROGRAMM-ABBRUCH                                  WTGDUS00
063200     END-IF                                                       WTGDUS00
063300                                                                  WTGDUS00
063400     .                                                            WTGDUS00
063500                                                                  WTGDUS00
063600 END-SECTION.                                                     WTGDUS00
063700     EXIT.                                                        WTGDUS00
063800     EJECT                                                        WTGDUS00
063900*                                                                 WTGDUS00
064000***      AUFRUFEN STANDARD FEHLERROUTINEN                         WTGDUS00
064100*                                                                 WTGDUS00
064200     SKIP2                                                        WTGDUS00
064300     METEX-ERROR                                                  WTGDUS00
064400     END-METEX                                                    WTGDUS00
064500     EJECT                                                        WTGDUS00
064600*                                                                 WTGDUS00
064700***      PROGRAMMABBRUCH                                          WTGDUS00
064800*                                                                 WTGDUS00
064900     SKIP2                                                        WTGDUS00
065000 PROGRAMM-ABBRUCH                                                 WTGDUS00
065100     SECTION.                                                     WTGDUS00
065200                                                                  WTGDUS00
065300     DISPLAY   PROGNAME,                                          WTGDUS00
065400              ' ABEND: FEHLERHINWEIS AUF SYSPRINT BEACHTEN'       WTGDUS00
065500       UPON    CONSOLE                                            WTGDUS00
065600                                                                  WTGDUS00
065700                                                                  WTGDUS00
065800     EVALUATE  TRUE                                               WTGDUS00
065900                                                                  WTGDUS00
066000       WHEN    DUMP-PRINT                                         WTGDUS00
066100         MOVE  3001                 TO     DUMP-CODE              WTGDUS00
066200         MOVE 'ILBOABN0'            TO     PROGRAMM               WTGDUS00
066300         CALL  PROGRAMM             USING  DUMP-CODE              WTGDUS00
066400                                                                  WTGDUS00
066500       WHEN    OTHER                                              WTGDUS00
066600         MOVE  3001                 TO     RETURN-CODE            WTGDUS00
066700         STOP  RUN                                                WTGDUS00
066800                                                                  WTGDUS00
066900     END-EVALUATE                                                 WTGDUS00
067000                                                                  WTGDUS00
067100     .                                                            WTGDUS00
067200     SKIP3                                                        WTGDUS00
067300     SKIP3                                                        WTGDUS00
067400     SKIP3                                                        WTGDUS00
067500*                                                                 WTGDUS00
067600***      Q U E L L E N P R O G R A M M E N D E                    WTGDUS00
067700*                                                                 WTGDUS00
067800                                                                  WTGDUS00
067900 END PROGRAM  WTGDUS00.                                           WTGDUS00
