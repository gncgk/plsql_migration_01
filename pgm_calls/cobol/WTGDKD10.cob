000100*                                                                 WTGDKD10
000200***      E  R  K  E  N  N  U  N  G  S  T  E  I  L                 WTGDKD10
000300*                                                                 WTGDKD10
000400     SKIP3                                                        WTGDKD10
000500 IDENTIFICATION DIVISION.                                         WTGDKD10
000600 PROGRAM-ID.                     WTGDKD10.                        WTGDKD10
000700     SKIP3                                                        WTGDKD10
000800*                                                                 WTGDKD10
000900*    ERSTELLT VON:     DD/ERNST D.                                WTGDKD10
001000*    ERSTELLT AM :     08.07.2020                                 WTGDKD10
001100*                                                                 WTGDKD10
001200*    BESCHREIBUNG:     ERSTELLUNG LADEBESTAND FÜR WGD1AKNC        WTGDKD10
001300*                      FÜR ALLE KUNDEN IN DER WGD1AKUN            WTGDKD10
001400*                                                                 WTGDKD10
001500*                                                                 WTGDKD10
001600*                                                                 WTGDKD10
001700***************************************************************** WTGDKD10
001800*                     MODIFICATIONS LOG                         * WTGDKD10
001900***************************************************************** WTGDKD10
002000* CODE        AUTHOR       DATE                                   WTGDKD10
002100* ----------  -----------  ----------  -------------------------- WTGDKD10
002200* ITBC-49614  D. ERNST     08.07.2020  NEUERSTELLUNG         202W WTGDKD10
002300* ITBC-50635  D. ERNST     22.12.2020  NUR RELEVANTE CONCATS 204W WTGDKD10
002400* ITBC-53906  D. ERNST     22.02.2021  FALL 3: NAT. PERS.    211W WTGDKD10
002500* ITBC-58328  D. ERNST     28.10.2021  RECOMP. WG. WGD1AKUN  214W WTGDKD10
002600***************************************************************** WTGDKD10
002700*                                                                 WTGDKD10
002800     SKIP3                                                        WTGDKD10
002900 TITLE 'GEOS - ERSTELLEN LADEBESTAND WGD1AKNC'                    WTGDKD10
003000     SKIP3                                                        WTGDKD10
003100*                                                                 WTGDKD10
003200***      M  A  S  C  H  I  N  E  N  T  E  I  L                    WTGDKD10
003300*                                                                 WTGDKD10
003400     SKIP3                                                        WTGDKD10
003500 ENVIRONMENT DIVISION.                                            WTGDKD10
003600     SKIP3                                                        WTGDKD10
003700*                                                                 WTGDKD10
003800***      H A R D W A R E  -  B E S C H R E I B U N G              WTGDKD10
003900*                                                                 WTGDKD10
004000     SKIP3                                                        WTGDKD10
004100 CONFIGURATION SECTION.                                           WTGDKD10
004200     SKIP3                                                        WTGDKD10
004300 SOURCE-COMPUTER.                                                 WTGDKD10
004400     IBM-370                                                      WTGDKD10
004500     .                                                            WTGDKD10
004600 OBJECT-COMPUTER.                                                 WTGDKD10
004700     IBM-370                                                      WTGDKD10
004800     .                                                            WTGDKD10
004900 SPECIAL-NAMES.                                                   WTGDKD10
005000     CONSOLE           IS   CONSOLE                               WTGDKD10
005100     DECIMAL-POINT     IS   COMMA                                 WTGDKD10
005200     .                                                            WTGDKD10
005300     EJECT                                                        WTGDKD10
005400*                                                                 WTGDKD10
005500***      D  A  T  E  N  T  E  I  L                                WTGDKD10
005600*                                                                 WTGDKD10
005700     SKIP3                                                        WTGDKD10
005800 DATA DIVISION.                                                   WTGDKD10
005900     SKIP3                                                        WTGDKD10
006000*                                                                 WTGDKD10
006100***      D A T E N  -  B E S C H R E I B U N G                    WTGDKD10
006200*                                                                 WTGDKD10
006300     SKIP3                                                        WTGDKD10
006400 WORKING-STORAGE SECTION.                                         WTGDKD10
006500     SKIP3                                                        WTGDKD10
006600*                                                                 WTGDKD10
006700***      ALLGEMEINE FELDER                                        WTGDKD10
006800*                                                                 WTGDKD10
006900     SKIP2                                                        WTGDKD10
007000 01  CJTFIXD.                                                     WTGDKD10
007100                                                                  WTGDKD10
007200     COPY  CJTFIXD  REPLACING  'PROGNAME' BY 'WTGDKD10'.          WTGDKD10
007300     EJECT                                                        WTGDKD10
007400*                                                                 WTGDKD10
007500***      PARAMETERLEISTE DCDATI00  -  DATUMS-ERMITTLUNG           WTGDKD10
007600*                                                                 WTGDKD10
007700     SKIP2                                                        WTGDKD10
007800 01  CDDATI00.                                                    WTGDKD10
007900                                                                  WTGDKD10
008000     COPY  CDDATI00.                                              WTGDKD10
008100     EJECT                                                        WTGDKD10
008200*                                                                 WTGDKD10
008300***      HILFSFELDER UND KONSTANTE.                               WTGDKD10
008400*                                                                 WTGDKD10
008500     SKIP2                                                        WTGDKD10
008600 01  HILF-UND-KONST.                                              WTGDKD10
008700                                                                  WTGDKD10
008800*                       *  UMFORMATIEREN KEY EIN02 (ENT/KNR)      WTGDKD10
008900     05  HF-E02-KEY.                                              WTGDKD10
009000       10  HF-E02-KEY-ENT        PIC  X(004).                     WTGDKD10
009100       10  FILLER                PIC  X(008).                     WTGDKD10
009200                                                                  WTGDKD10
009300*                       *  UMFORMATIEREN KEY EIN03 (ENT/KNR)      WTGDKD10
009400     05  HF-E03-KEY.                                              WTGDKD10
009500       10  HF-E03-KEY-ENT        PIC  X(004).                     WTGDKD10
009600       10  FILLER                PIC  X(008).                     WTGDKD10
009700                                                                  WTGDKD10
009800*                       *  EIN02 GEFUNDEN                         WTGDKD10
009900     05  SW-EIN02-GEFUNDEN       PIC  X(001).                     WTGDKD10
010000       88  EIN02-GEFUNDEN-J    VALUE 'J'.                         WTGDKD10
010100       88  EIN02-GEFUNDEN-N    VALUE 'N'.                         WTGDKD10
010200                                                                  WTGDKD10
010300*                       *  EIN03 GEFUNDEN                         WTGDKD10
010400     05  SW-EIN03-GEFUNDEN       PIC  X(001).                     WTGDKD10
010500       88  EIN03-GEFUNDEN-J    VALUE 'J'.                         WTGDKD10
010600       88  EIN03-GEFUNDEN-N    VALUE 'N'.                         WTGDKD10
010700     EJECT                                                        WTGDKD10
010800*                                                                 WTGDKD10
010900***      D A T E I  -  V E R A R B E I T U N G                    WTGDKD10
011000*                                                                 WTGDKD10
011100     SKIP3                                                        WTGDKD10
011200*                                                                 WTGDKD10
011300***      PARAMETERLEISTE DCFILE00  -  DATEI-ZUGRIFFE              WTGDKD10
011400*                                                                 WTGDKD10
011500     SKIP2                                                        WTGDKD10
011600 01  CDFILE00.                                                    WTGDKD10
011700                                                                  WTGDKD10
011800     COPY  CDFILE00.                                              WTGDKD10
011900     EJECT                                                        WTGDKD10
012000*                                                                 WTGDKD10
012100***      VERARBEITUNGS-TABELLE DCFILE00  -  DATEI-ZUGRIFFE        WTGDKD10
012200*                                                                 WTGDKD10
012300     SKIP2                                                        WTGDKD10
012400 01  TAB-FILE-D.                                                  WTGDKD10
012500                                                                  WTGDKD10
012600     05  PIC  X(021)             VALUE  'EIN01   ,11, ,000,000'.  WTGDKD10
012700     05  PIC  X(021)             VALUE  'EIN02   ,11, ,000,000'.  WTGDKD10
012800     05  PIC  X(021)             VALUE  'EIN03   ,11, ,000,000'.  WTGDKD10
012900     05  PIC  X(021)             VALUE  'AUS01   ,31, ,000,000'.  WTGDKD10
013000     SKIP2                                                        WTGDKD10
013100     SKIP2                                                        WTGDKD10
013200 01  TAB-FILE-H.                                                  WTGDKD10
013300                                                                  WTGDKD10
013400     05  TAB-FILE-MAX            PIC  9(008)      BINARY          WTGDKD10
013500                                                  VALUE  ZERO.    WTGDKD10
013600     EJECT                                                        WTGDKD10
013700*                                                                 WTGDKD10
013800***      STATUS-CODES FÜR PRÜFEN DATEI-ZUGRIFFE                   WTGDKD10
013900*                                                                 WTGDKD10
014000     SKIP2                                                        WTGDKD10
014100 01  STATUS-CODES.                                                WTGDKD10
014200     SKIP2                                                        WTGDKD10
014300     05  EIN01-STATUS            PIC  X(001)      VALUE '0'.      WTGDKD10
014400       88  EIN01-OKAY            VALUE  '0'.                      WTGDKD10
014500       88  EIN01-EOF             VALUE  '1'.                      WTGDKD10
014600       88  EIN01-NOT             VALUE  '2'.                      WTGDKD10
014700       88  EIN01-DUP             VALUE  '3'.                      WTGDKD10
014800       88  EIN01-NOK             VALUE  '1' THRU '9'.             WTGDKD10
014900     SKIP2                                                        WTGDKD10
015000     05  EIN02-STATUS            PIC  X(001)      VALUE '0'.      WTGDKD10
015100       88  EIN02-OKAY            VALUE  '0'.                      WTGDKD10
015200       88  EIN02-EOF             VALUE  '1'.                      WTGDKD10
015300       88  EIN02-NOT             VALUE  '2'.                      WTGDKD10
015400       88  EIN02-DUP             VALUE  '3'.                      WTGDKD10
015500       88  EIN02-NOK             VALUE  '1' THRU '9'.             WTGDKD10
015600     SKIP2                                                        WTGDKD10
015700     05  EIN03-STATUS            PIC  X(001)      VALUE '0'.      WTGDKD10
015800       88  EIN03-OKAY            VALUE  '0'.                      WTGDKD10
015900       88  EIN03-EOF             VALUE  '1'.                      WTGDKD10
016000       88  EIN03-NOT             VALUE  '2'.                      WTGDKD10
016100       88  EIN03-DUP             VALUE  '3'.                      WTGDKD10
016200       88  EIN03-NOK             VALUE  '1' THRU '9'.             WTGDKD10
016300     EJECT                                                        WTGDKD10
016400*                                                                 WTGDKD10
016500***      S T R U K T U R  -  B E S C H R E I B U N G              WTGDKD10
016600*                                                                 WTGDKD10
016700     SKIP3                                                        WTGDKD10
016800*                                                                 WTGDKD10
016900***      EIN01  -  WGD1AKUN, ALLEGRO-KUNDENBESTAND GEOS           WTGDKD10
017000*                                                                 WTGDKD10
017100     SKIP2                                                        WTGDKD10
017200 01  EBER01.                                                      WTGDKD10
017300                                                                  WTGDKD10
017400     COPY  WGDCAKUN.                                              WTGDKD10
017500     EJECT                                                        WTGDKD10
017600*                                                                 WTGDKD10
017700***      EIN02  -  MIFID-DATEN AUS PE4CB047                       WTGDKD10
017800*                                                                 WTGDKD10
017900     SKIP2                                                        WTGDKD10
018000 01  EBER02.                                                      WTGDKD10
018100                                                                  WTGDKD10
018200     COPY  PEWCSB47 REPLACING ==01  PEWCSB47.== BY ====.          WTGDKD10
018300     EJECT                                                        WTGDKD10
018400*                                                                 WTGDKD10
018500***      EIN03  -  DWH-ABZUG CONCAT                               WTGDKD10
018600*                                                                 WTGDKD10
018700     SKIP2                                                        WTGDKD10
018800 01  EBER03.                                                      WTGDKD10
018900                                                                  WTGDKD10
019000     05  E03-INST                PIC  X(004).                     WTGDKD10
019100     05  E03-KNR                 PIC  X(012).                     WTGDKD10
019200     05  E03-NCI-CONCAT          PIC  X(020).                     WTGDKD10
019300     EJECT                                                        WTGDKD10
019400*                                                                 WTGDKD10
019500***      AUS01  -  LADEBESTAND FÜR WGD1AKNC                       WTGDKD10
019600*                                                                 WTGDKD10
019700     SKIP2                                                        WTGDKD10
019800 01  ABER01.                                                      WTGDKD10
019900                                                                  WTGDKD10
020000     05  FILLER                  PIC  X(001) VALUE '"'.           WTGDKD10
020100     05  A01-MAND-ID             PIC  X(008) VALUE SPACES.        WTGDKD10
020200     05  FILLER                  PIC  X(003) VALUE '","'.         WTGDKD10
020300     05  A01-KNR                 PIC  X(012) VALUE SPACES.        WTGDKD10
020400     05  FILLER                  PIC  X(003) VALUE '","'.         WTGDKD10
020500     05  A01-KENNUNG-NCI         PIC  X(050) VALUE SPACES.        WTGDKD10
020600     05  FILLER                  PIC  X(003) VALUE '","'.         WTGDKD10
020700                                                                  WTGDKD10
020800     05  A01-NCI-NAT-VORG.                                        WTGDKD10
020900       10  A01-NCI-NAT-VORG-LAND PIC  X(002) VALUE SPACES.        WTGDKD10
021000       10  A01-NCI-NAT-VORG-NCI  PIC  X(048) VALUE SPACES.        WTGDKD10
021100                                                                  WTGDKD10
021200     05  FILLER                  PIC  X(003) VALUE '","'.         WTGDKD10
021300     05  A01-NCI-CONCAT          PIC  X(050) VALUE SPACES.        WTGDKD10
021400     05  FILLER                  PIC  X(001) VALUE '"'.           WTGDKD10
021500     EJECT                                                        WTGDKD10
021600*                                                                 WTGDKD10
021700***      E X T E R N E   D A T E N                                WTGDKD10
021800*                                                                 WTGDKD10
021900     SKIP3                                                        WTGDKD10
022000 LINKAGE SECTION.                                                 WTGDKD10
022100     SKIP3                                                        WTGDKD10
022200*                                                                 WTGDKD10
022300***      D C F I L E 0 0  -  B E S C H R E I B U N G              WTGDKD10
022400*                                                                 WTGDKD10
022500     SKIP2                                                        WTGDKD10
022600 01  TAB-FILE-S.                                                  WTGDKD10
022700                                                                  WTGDKD10
022800     05  TAB-FILE                OCCURS           1 TO 50         WTGDKD10
022900                                 DEPENDING ON     TAB-FILE-MAX    WTGDKD10
023000                                 INDEXED BY       TFI-I.          WTGDKD10
023100       10  TFI-DDN               PIC  X(008).                     WTGDKD10
023200       10  FILLER                PIC  X(001).                     WTGDKD10
023300       10  TFI-FUNK              PIC  X(001).                     WTGDKD10
023400       10  TFI-SUBF              PIC  X(001).                     WTGDKD10
023500       10  FILLER                PIC  X(001).                     WTGDKD10
023600       10  TFI-SUBFO             PIC  X(001).                     WTGDKD10
023700       10  FILLER                PIC  X(001).                     WTGDKD10
023800       10  TFI-KEYP              PIC  9(003).                     WTGDKD10
023900       10  FILLER                PIC  X(001).                     WTGDKD10
024000       10  TFI-KEYL              PIC  9(003).                     WTGDKD10
024100     EJECT                                                        WTGDKD10
024200*                                                                 WTGDKD10
024300***      P  R  O  Z  E  D  U  R  T  E  I  L                       WTGDKD10
024400*                                                                 WTGDKD10
024500     SKIP3                                                        WTGDKD10
024600 PROCEDURE DIVISION                                               WTGDKD10
024700     .                                                            WTGDKD10
024800     SKIP3                                                        WTGDKD10
024900*                                                                 WTGDKD10
025000***      H A U P T P R O G R A M M                                WTGDKD10
025100*                                                                 WTGDKD10
025200     SKIP3                                                        WTGDKD10
025300 HAUPTPROGRAMM                                                    WTGDKD10
025400     SECTION.                                                     WTGDKD10
025500                                                                  WTGDKD10
025600     PERFORM  VORLAUF                                             WTGDKD10
025700                                                                  WTGDKD10
025800     PERFORM  VERARBEITUNG                                        WTGDKD10
025900                                                                  WTGDKD10
026000     PERFORM  SCHLUSSROUTINE                                      WTGDKD10
026100     MOVE     ZEROES                TO     RETURN-CODE            WTGDKD10
026200     STOP     RUN.                                                WTGDKD10
026300     EJECT                                                        WTGDKD10
026400*                                                                 WTGDKD10
026500***      U N T E R P R O G R A M M E                              WTGDKD10
026600*                                                                 WTGDKD10
026700     SKIP3                                                        WTGDKD10
026800*                                                                 WTGDKD10
026900***      V O R L A U F                                            WTGDKD10
027000*                                                                 WTGDKD10
027100     SKIP3                                                        WTGDKD10
027200 VORLAUF                                                          WTGDKD10
027300     SECTION.                                                     WTGDKD10
027400                                                                  WTGDKD10
027500     PERFORM    FIXDATEN-INITIALISIEREN                           WTGDKD10
027600     SET        ENV-BATCH           TO     TRUE                   WTGDKD10
027700                                                                  WTGDKD10
027800     MOVE      'DCDATI00'           TO     PROGRAMM               WTGDKD10
027900     CALL       PROGRAMM            USING  CDDATI00               WTGDKD10
028000                                                                  WTGDKD10
028100     PERFORM    OPEN-DCFILE00                                     WTGDKD10
028200                                                                  WTGDKD10
028300     INITIALIZE EBER01, EBER02                                    WTGDKD10
028400                                                                  WTGDKD10
028500**** EIN ERSTES LESEN FÜRS NACHLESEN                              WTGDKD10
028600     PERFORM    LESEN-EIN02                                       WTGDKD10
028700     PERFORM    LESEN-EIN03                                       WTGDKD10
028800                                                                  WTGDKD10
028900     .                                                            WTGDKD10
029000                                                                  WTGDKD10
029100 END-SECTION.                                                     WTGDKD10
029200     EXIT.                                                        WTGDKD10
029300     EJECT                                                        WTGDKD10
029400*                                                                 WTGDKD10
029500***      HAUPT-VERARBEITUNG: LESEN EIN01, DAZULESEN EIN02, 03     WTGDKD10
029600***      UND PRÜFUNG, OB AUSGABE -> GGF. AUSGEBEN                 WTGDKD10
029700*                                                                 WTGDKD10
029800     SKIP3                                                        WTGDKD10
029900 VERARBEITUNG                                                     WTGDKD10
030000     SECTION.                                                     WTGDKD10
030100                                                                  WTGDKD10
030200     PERFORM        READNEXT-EIN01                                WTGDKD10
030300                                                                  WTGDKD10
030400     PERFORM        WITH TEST         BEFORE                      WTGDKD10
030500     UNTIL          EIN01-NOK                                     WTGDKD10
030600                                                                  WTGDKD10
030700       IF           AKUN-NAT NOT = 'XX'                           WTGDKD10
030800       THEN                                                       WTGDKD10
030900         PERFORM    DAZULESEN-EIN02                               WTGDKD10
031000         PERFORM    DAZULESEN-EIN03                               WTGDKD10
031100                                                                  WTGDKD10
031200         PERFORM    VERARBEITUNG-1-SATZ                           WTGDKD10
031300       END-IF                                                     WTGDKD10
031400                                                                  WTGDKD10
031500       PERFORM      READNEXT-EIN01                                WTGDKD10
031600     END-PERFORM                                                  WTGDKD10
031700                                                                  WTGDKD10
031800     .                                                            WTGDKD10
031900                                                                  WTGDKD10
032000 END-SECTION.                                                     WTGDKD10
032100     EXIT.                                                        WTGDKD10
032200     EJECT                                                        WTGDKD10
032300*                                                                 WTGDKD10
032400***      ZU HAUPT-VERARBEITUNG: ERMITTELN FÜR AKTUELLEN SATZ,     WTGDKD10
032500***      OB ER VERARBEITET WIRD UND GGF. AUSGABE AUF AUS01        WTGDKD10
032600*                                                                 WTGDKD10
032700     SKIP3                                                        WTGDKD10
032800 VERARBEITUNG-1-SATZ                                              WTGDKD10
032900     SECTION.                                                     WTGDKD10
033000                                                                  WTGDKD10
033100     EVALUATE   TRUE                                              WTGDKD10
033200**** FALL 1 - ALLES DA:                                           WTGDKD10
033300     WHEN       EIN02-GEFUNDEN-J                                  WTGDKD10
033400     AND        EIN03-GEFUNDEN-J                                  WTGDKD10
033500       PERFORM  BEF-ABER01-1                                      WTGDKD10
033600       PERFORM  WRITE-AUS01                                       WTGDKD10
033700                                                                  WTGDKD10
033800**** FALL 2:                                                      WTGDKD10
033900**** WENN NUR EIN02-SATZ VORHANDEN UND NICHT 'CONCAT' ==>         WTGDKD10
034000**** EIN03 NICHT NÖTIG (DATEN AUS EIN02 REICHEN):                 WTGDKD10
034100     WHEN       EIN02-GEFUNDEN-J                                  WTGDKD10
034200     AND        EIN03-GEFUNDEN-N                                  WTGDKD10
034300     AND        WSB47-IDENT-TYPE  NOT = 'CONCAT'                  WTGDKD10
034400       PERFORM  BEF-ABER01-2                                      WTGDKD10
034500       PERFORM  WRITE-AUS01                                       WTGDKD10
034600                                                                  WTGDKD10
034700**** FALL 3:                                                      WTGDKD10
034800**** WENN NUR EIN03-SATZ VORHANDEN ==> AUTOMATISCH 'CONCAT';      WTGDKD10
034900**** ABER:                                                        WTGDKD10
035000**** *) NUR FÜR NATÜRLICHE PERSONEN (NCBA=SPACES),                WTGDKD10
035100****    UND                                                       WTGDKD10
035200**** *) KEIN CONCAT (==> KEINE AUSGABE) FÜR 6 LÄNDER:             WTGDKD10
035300     WHEN       EIN02-GEFUNDEN-N                                  WTGDKD10
035400     AND        EIN03-GEFUNDEN-J                                  WTGDKD10
035500     AND        AKUN-NCBA =  SPACES                               WTGDKD10
035600     AND   NOT (AKUN-NAT  = 'EE'                                  WTGDKD10
035700                         OR 'ES'                                  WTGDKD10
035800                         OR 'IS'                                  WTGDKD10
035900                         OR 'IT'                                  WTGDKD10
036000                         OR 'MT'                                  WTGDKD10
036100                         OR 'PL')                                 WTGDKD10
036200       PERFORM  BEF-ABER01-3                                      WTGDKD10
036300       PERFORM  WRITE-AUS01                                       WTGDKD10
036400                                                                  WTGDKD10
036500     WHEN       OTHER                                             WTGDKD10
036600       CONTINUE                                                   WTGDKD10
036700     END-EVALUATE                                                 WTGDKD10
036800                                                                  WTGDKD10
036900     .                                                            WTGDKD10
037000                                                                  WTGDKD10
037100 END-SECTION.                                                     WTGDKD10
037200     EXIT.                                                        WTGDKD10
037300     EJECT                                                        WTGDKD10
037400*                                                                 WTGDKD10
037500***      LADEBESTAND ABER01 BEFÜLLEN - FALL 1                     WTGDKD10
037600*                                                                 WTGDKD10
037700     SKIP3                                                        WTGDKD10
037800 BEF-ABER01-1                                                     WTGDKD10
037900     SECTION.                                                     WTGDKD10
038000                                                                  WTGDKD10
038100     MOVE    AKUN-MAND-ID      TO  A01-MAND-ID                    WTGDKD10
038200     MOVE    AKUN-KNR          TO  A01-KNR                        WTGDKD10
038300     MOVE    WSB47-IDENT-TYPE  TO  A01-KENNUNG-NCI                WTGDKD10
038400                                                                  WTGDKD10
038500**** LAND VOR DEN NCI - ABER NUR, WENN NICHT BLANK:               WTGDKD10
038600     IF      WSB47-NCI          =  SPACES                         WTGDKD10
038700     THEN                                                         WTGDKD10
038800       MOVE  SPACES            TO  A01-NCI-NAT-VORG-LAND          WTGDKD10
038900     ELSE                                                         WTGDKD10
039000       MOVE  WSB47-COD-PENAT   TO  A01-NCI-NAT-VORG-LAND          WTGDKD10
039100     END-IF                                                       WTGDKD10
039200                                                                  WTGDKD10
039300**** NCI:                                                         WTGDKD10
039400     MOVE    WSB47-NCI         TO  A01-NCI-NAT-VORG-NCI           WTGDKD10
039500                                                                  WTGDKD10
039600     IF      WSB47-IDENT-TYPE   = 'CONCAT'                        WTGDKD10
039700     THEN                                                         WTGDKD10
039800       MOVE  E03-NCI-CONCAT    TO  A01-NCI-CONCAT                 WTGDKD10
039900     ELSE                                                         WTGDKD10
040000       MOVE  SPACES            TO  A01-NCI-CONCAT                 WTGDKD10
040100     END-IF                                                       WTGDKD10
040200                                                                  WTGDKD10
040300     .                                                            WTGDKD10
040400                                                                  WTGDKD10
040500 END-SECTION.                                                     WTGDKD10
040600     EXIT.                                                        WTGDKD10
040700     EJECT                                                        WTGDKD10
040800*                                                                 WTGDKD10
040900***      LADEBESTAND ABER01 BEFÜLLEN - FALL 2                     WTGDKD10
041000*                                                                 WTGDKD10
041100     SKIP3                                                        WTGDKD10
041200 BEF-ABER01-2                                                     WTGDKD10
041300     SECTION.                                                     WTGDKD10
041400                                                                  WTGDKD10
041500     MOVE    AKUN-MAND-ID      TO  A01-MAND-ID                    WTGDKD10
041600     MOVE    AKUN-KNR          TO  A01-KNR                        WTGDKD10
041700     MOVE    WSB47-IDENT-TYPE  TO  A01-KENNUNG-NCI                WTGDKD10
041800                                                                  WTGDKD10
041900**** LAND VOR DEN NCI - ABER NUR, WENN NICHT BLANK:               WTGDKD10
042000     IF      WSB47-NCI          =  SPACES                         WTGDKD10
042100     THEN                                                         WTGDKD10
042200       MOVE  SPACES            TO  A01-NCI-NAT-VORG-LAND          WTGDKD10
042300     ELSE                                                         WTGDKD10
042400       MOVE  WSB47-COD-PENAT   TO  A01-NCI-NAT-VORG-LAND          WTGDKD10
042500     END-IF                                                       WTGDKD10
042600                                                                  WTGDKD10
042700**** NCI:                                                         WTGDKD10
042800     MOVE    WSB47-NCI         TO  A01-NCI-NAT-VORG-NCI           WTGDKD10
042900                                                                  WTGDKD10
043000     MOVE    SPACES            TO  A01-NCI-CONCAT                 WTGDKD10
043100                                                                  WTGDKD10
043200     .                                                            WTGDKD10
043300                                                                  WTGDKD10
043400 END-SECTION.                                                     WTGDKD10
043500     EXIT.                                                        WTGDKD10
043600     EJECT                                                        WTGDKD10
043700*                                                                 WTGDKD10
043800***      LADEBESTAND ABER01 BEFÜLLEN - FALL 3                     WTGDKD10
043900*                                                                 WTGDKD10
044000     SKIP3                                                        WTGDKD10
044100 BEF-ABER01-3                                                     WTGDKD10
044200     SECTION.                                                     WTGDKD10
044300                                                                  WTGDKD10
044400     MOVE  AKUN-MAND-ID    TO  A01-MAND-ID                        WTGDKD10
044500     MOVE  AKUN-KNR        TO  A01-KNR                            WTGDKD10
044600     MOVE 'CONCAT'         TO  A01-KENNUNG-NCI                    WTGDKD10
044700                                                                  WTGDKD10
044800     MOVE  SPACES          TO  A01-NCI-NAT-VORG-LAND              WTGDKD10
044900     MOVE  SPACES          TO  A01-NCI-NAT-VORG-NCI               WTGDKD10
045000                                                                  WTGDKD10
045100     MOVE  E03-NCI-CONCAT  TO  A01-NCI-CONCAT                     WTGDKD10
045200                                                                  WTGDKD10
045300     .                                                            WTGDKD10
045400                                                                  WTGDKD10
045500 END-SECTION.                                                     WTGDKD10
045600     EXIT.                                                        WTGDKD10
045700     EJECT                                                        WTGDKD10
045800*                                                                 WTGDKD10
045900***      S C H L U S S R O U T I N E                              WTGDKD10
046000*                                                                 WTGDKD10
046100     SKIP3                                                        WTGDKD10
046200 SCHLUSSROUTINE                                                   WTGDKD10
046300     SECTION.                                                     WTGDKD10
046400                                                                  WTGDKD10
046500     PERFORM     CLOSE-DCFILE00                                   WTGDKD10
046600                                                                  WTGDKD10
046700     .                                                            WTGDKD10
046800                                                                  WTGDKD10
046900 END-SECTION.                                                     WTGDKD10
047000     EXIT.                                                        WTGDKD10
047100     EJECT                                                        WTGDKD10
047200**** ************************************************************ WTGDKD10
047300****                                                              WTGDKD10
047400***      HILFS- UND TECHNISCHE ROUTINEN                           WTGDKD10
047500****                                                              WTGDKD10
047600**** ************************************************************ WTGDKD10
047700     SKIP3                                                        WTGDKD10
047800*                                                                 WTGDKD10
047900***      LESEN EIN02 (KEY-FELD BEFÜLLEN)                          WTGDKD10
048000*                                                                 WTGDKD10
048100     SKIP2                                                        WTGDKD10
048200 LESEN-EIN02                                                      WTGDKD10
048300     SECTION.                                                     WTGDKD10
048400                                                                  WTGDKD10
048500     PERFORM  READNEXT-EIN02                                      WTGDKD10
048600                                                                  WTGDKD10
048700     IF       EIN02-OKAY                                          WTGDKD10
048800     THEN                                                         WTGDKD10
048900       MOVE   WSB47-NUM-CUS     TO  HF-E02-KEY                    WTGDKD10
049000       MOVE   WSB47-COD-ENTITY  TO  HF-E02-KEY-ENT                WTGDKD10
049100     ELSE                                                         WTGDKD10
049200       MOVE   ALL '9'           TO  HF-E02-KEY                    WTGDKD10
049300     END-IF                                                       WTGDKD10
049400                                                                  WTGDKD10
049500     .                                                            WTGDKD10
049600                                                                  WTGDKD10
049700 END-SECTION.                                                     WTGDKD10
049800     EXIT.                                                        WTGDKD10
049900     EJECT                                                        WTGDKD10
050000*                                                                 WTGDKD10
050100***      DAZULESEN EIN02 ZU EIN01 (1.LESEN EIN02 IM VORLAUF)      WTGDKD10
050200*                                                                 WTGDKD10
050300     SKIP2                                                        WTGDKD10
050400 DAZULESEN-EIN02                                                  WTGDKD10
050500     SECTION.                                                     WTGDKD10
050600                                                                  WTGDKD10
050700     SET        EIN02-GEFUNDEN-N   TO  TRUE                       WTGDKD10
050800                                                                  WTGDKD10
050900     PERFORM    WITH TEST BEFORE                                  WTGDKD10
051000     UNTIL      EIN02-NOK                                         WTGDKD10
051100     OR         HF-E02-KEY         >=  AKUN-KNR                   WTGDKD10
051200       PERFORM  LESEN-EIN02                                       WTGDKD10
051300     END-PERFORM                                                  WTGDKD10
051400                                                                  WTGDKD10
051500     IF         EIN02-OKAY                                        WTGDKD10
051600     AND        HF-E02-KEY          =  AKUN-KNR                   WTGDKD10
051700     THEN                                                         WTGDKD10
051800       SET      EIN02-GEFUNDEN-J   TO  TRUE                       WTGDKD10
051900     END-IF                                                       WTGDKD10
052000                                                                  WTGDKD10
052100     .                                                            WTGDKD10
052200                                                                  WTGDKD10
052300 END-SECTION.                                                     WTGDKD10
052400     EXIT.                                                        WTGDKD10
052500     EJECT                                                        WTGDKD10
052600*                                                                 WTGDKD10
052700***      LESEN EIN03 (KEY-FELD BEFÜLLEN)                          WTGDKD10
052800*                                                                 WTGDKD10
052900     SKIP2                                                        WTGDKD10
053000 LESEN-EIN03                                                      WTGDKD10
053100     SECTION.                                                     WTGDKD10
053200                                                                  WTGDKD10
053300     PERFORM  READNEXT-EIN03                                      WTGDKD10
053400                                                                  WTGDKD10
053500     IF       EIN03-OKAY                                          WTGDKD10
053600     THEN                                                         WTGDKD10
053700       MOVE   E03-KNR           TO  HF-E03-KEY                    WTGDKD10
053800       MOVE   E03-INST          TO  HF-E03-KEY-ENT                WTGDKD10
053900     ELSE                                                         WTGDKD10
054000       MOVE   ALL '9'           TO  HF-E03-KEY                    WTGDKD10
054100     END-IF                                                       WTGDKD10
054200                                                                  WTGDKD10
054300     .                                                            WTGDKD10
054400                                                                  WTGDKD10
054500 END-SECTION.                                                     WTGDKD10
054600     EXIT.                                                        WTGDKD10
054700     EJECT                                                        WTGDKD10
054800*                                                                 WTGDKD10
054900***      DAZULESEN EIN03 ZU EIN01 (1.LESEN EIN03 IM VORLAUF)      WTGDKD10
055000*                                                                 WTGDKD10
055100     SKIP2                                                        WTGDKD10
055200 DAZULESEN-EIN03                                                  WTGDKD10
055300     SECTION.                                                     WTGDKD10
055400                                                                  WTGDKD10
055500     SET        EIN03-GEFUNDEN-N   TO  TRUE                       WTGDKD10
055600                                                                  WTGDKD10
055700     PERFORM    WITH TEST BEFORE                                  WTGDKD10
055800     UNTIL      EIN03-NOK                                         WTGDKD10
055900     OR         HF-E03-KEY         >=  AKUN-KNR                   WTGDKD10
056000       PERFORM  LESEN-EIN03                                       WTGDKD10
056100     END-PERFORM                                                  WTGDKD10
056200                                                                  WTGDKD10
056300     IF         EIN03-OKAY                                        WTGDKD10
056400     AND        HF-E03-KEY          =  AKUN-KNR                   WTGDKD10
056500     THEN                                                         WTGDKD10
056600       SET      EIN03-GEFUNDEN-J   TO  TRUE                       WTGDKD10
056700     END-IF                                                       WTGDKD10
056800                                                                  WTGDKD10
056900     .                                                            WTGDKD10
057000                                                                  WTGDKD10
057100 END-SECTION.                                                     WTGDKD10
057200     EXIT.                                                        WTGDKD10
057300     EJECT                                                        WTGDKD10
057400*                                                                 WTGDKD10
057500***      S T A N D A R D R O U T I N E N                          WTGDKD10
057600*                                                                 WTGDKD10
057700     SKIP3                                                        WTGDKD10
057800*---------------------------------------------------------------* WTGDKD10
057900*    *** ACHTUNG ***                                            * WTGDKD10
058000*    AB DIESEM ZEITPUNKT SIND NUR MEHR STANDARD-ROUTINEN ZU     * WTGDKD10
058100*    KODIEREN, DIE   K E I N E   APPLIKATIONSSPEZIFISCHE        * WTGDKD10
058200*    LOGIK ENTHALTEN DÜRFEN.                                    * WTGDKD10
058300*---------------------------------------------------------------* WTGDKD10
058400     SKIP3                                                        WTGDKD10
058500*                                                                 WTGDKD10
058600***      FIXDATEN INITIALISIEREN                                  WTGDKD10
058700*                                                                 WTGDKD10
058800     SKIP2                                                        WTGDKD10
058900 FIXDATEN-INITIALISIEREN                                          WTGDKD10
059000     SECTION.                                                     WTGDKD10
059100                                                                  WTGDKD10
059200     COPY      UJTFIXD.                                           WTGDKD10
059300     .                                                            WTGDKD10
059400                                                                  WTGDKD10
059500 END-SECTION.                                                     WTGDKD10
059600     EXIT.                                                        WTGDKD10
059700     EJECT                                                        WTGDKD10
059800*                                                                 WTGDKD10
059900***      LESEN EIN01 - WGD1AKUN, ALLEGRO-KUNDENBESTAND GEOS       WTGDKD10
060000*                                                                 WTGDKD10
060100     SKIP2                                                        WTGDKD10
060200 READNEXT-EIN01                                                   WTGDKD10
060300     SECTION.                                                     WTGDKD10
060400                                                                  WTGDKD10
060500     INITIALIZE CDFILE00                                          WTGDKD10
060600     SET        FI00F-READ          TO     TRUE                   WTGDKD10
060700     SET        FI00SF-SEQ          TO     TRUE                   WTGDKD10
060800     MOVE      'EIN01'              TO     FI00U-DDNAME           WTGDKD10
060900                                                                  WTGDKD10
061000     MOVE      'DCFILE00'           TO     PROGRAMM               WTGDKD10
061100     CALL       PROGRAMM            USING  CDFILE00,              WTGDKD10
061200                                           EBER01                 WTGDKD10
061300                                                                  WTGDKD10
061400     MOVE       FI00RC              TO     EIN01-STATUS           WTGDKD10
061500                                                                  WTGDKD10
061600     IF         FI00RC-ABEND                                      WTGDKD10
061700     THEN                                                         WTGDKD10
061800       PERFORM  PROGRAMM-ABBRUCH                                  WTGDKD10
061900     END-IF                                                       WTGDKD10
062000                                                                  WTGDKD10
062100     .                                                            WTGDKD10
062200                                                                  WTGDKD10
062300 END-SECTION.                                                     WTGDKD10
062400     EXIT.                                                        WTGDKD10
062500     EJECT                                                        WTGDKD10
062600*                                                                 WTGDKD10
062700***      LESEN EIN02 - MIFID-DATEN AUS PE4CB047                   WTGDKD10
062800*                                                                 WTGDKD10
062900     SKIP2                                                        WTGDKD10
063000 READNEXT-EIN02                                                   WTGDKD10
063100     SECTION.                                                     WTGDKD10
063200                                                                  WTGDKD10
063300     INITIALIZE CDFILE00                                          WTGDKD10
063400     SET        FI00F-READ          TO     TRUE                   WTGDKD10
063500     SET        FI00SF-SEQ          TO     TRUE                   WTGDKD10
063600     MOVE      'EIN02'              TO     FI00U-DDNAME           WTGDKD10
063700                                                                  WTGDKD10
063800     MOVE      'DCFILE00'           TO     PROGRAMM               WTGDKD10
063900     CALL       PROGRAMM            USING  CDFILE00,              WTGDKD10
064000                                           EBER02                 WTGDKD10
064100                                                                  WTGDKD10
064200     MOVE       FI00RC              TO     EIN02-STATUS           WTGDKD10
064300                                                                  WTGDKD10
064400     IF         FI00RC-ABEND                                      WTGDKD10
064500     THEN                                                         WTGDKD10
064600       PERFORM  PROGRAMM-ABBRUCH                                  WTGDKD10
064700     END-IF                                                       WTGDKD10
064800                                                                  WTGDKD10
064900     .                                                            WTGDKD10
065000                                                                  WTGDKD10
065100 END-SECTION.                                                     WTGDKD10
065200     EXIT.                                                        WTGDKD10
065300     EJECT                                                        WTGDKD10
065400*                                                                 WTGDKD10
065500***      LESEN EIN03 - DWH-ABZUG CONCAT                           WTGDKD10
065600*                                                                 WTGDKD10
065700     SKIP2                                                        WTGDKD10
065800 READNEXT-EIN03                                                   WTGDKD10
065900     SECTION.                                                     WTGDKD10
066000                                                                  WTGDKD10
066100     INITIALIZE CDFILE00                                          WTGDKD10
066200     SET        FI00F-READ          TO     TRUE                   WTGDKD10
066300     SET        FI00SF-SEQ          TO     TRUE                   WTGDKD10
066400     MOVE      'EIN03'              TO     FI00U-DDNAME           WTGDKD10
066500                                                                  WTGDKD10
066600     MOVE      'DCFILE00'           TO     PROGRAMM               WTGDKD10
066700     CALL       PROGRAMM            USING  CDFILE00,              WTGDKD10
066800                                           EBER03                 WTGDKD10
066900                                                                  WTGDKD10
067000     MOVE       FI00RC              TO     EIN03-STATUS           WTGDKD10
067100                                                                  WTGDKD10
067200     IF         FI00RC-ABEND                                      WTGDKD10
067300     THEN                                                         WTGDKD10
067400       PERFORM  PROGRAMM-ABBRUCH                                  WTGDKD10
067500     END-IF                                                       WTGDKD10
067600                                                                  WTGDKD10
067700     .                                                            WTGDKD10
067800                                                                  WTGDKD10
067900 END-SECTION.                                                     WTGDKD10
068000     EXIT.                                                        WTGDKD10
068100     EJECT                                                        WTGDKD10
068200*                                                                 WTGDKD10
068300***      SCHREIBEN AUS01 - LADEBESTAND FÜR WGD1AKNC               WTGDKD10
068400*                                                                 WTGDKD10
068500     SKIP2                                                        WTGDKD10
068600 WRITE-AUS01                                                      WTGDKD10
068700     SECTION.                                                     WTGDKD10
068800                                                                  WTGDKD10
068900     INITIALIZE CDFILE00                                          WTGDKD10
069000     SET        FI00F-WRITE         TO     TRUE                   WTGDKD10
069100     SET        FI00SF-SEQ          TO     TRUE                   WTGDKD10
069200     MOVE      'AUS01'              TO     FI00U-DDNAME           WTGDKD10
069300                                                                  WTGDKD10
069400     MOVE      'DCFILE00'           TO     PROGRAMM               WTGDKD10
069500     CALL       PROGRAMM            USING  CDFILE00,              WTGDKD10
069600                                           ABER01                 WTGDKD10
069700                                                                  WTGDKD10
069800     IF         FI00RC-ABEND                                      WTGDKD10
069900     THEN                                                         WTGDKD10
070000       PERFORM  PROGRAMM-ABBRUCH                                  WTGDKD10
070100     END-IF                                                       WTGDKD10
070200                                                                  WTGDKD10
070300     .                                                            WTGDKD10
070400                                                                  WTGDKD10
070500 END-SECTION.                                                     WTGDKD10
070600     EXIT.                                                        WTGDKD10
070700     EJECT                                                        WTGDKD10
070800*                                                                 WTGDKD10
070900***      ERÖFFNEN DATEIEN                                         WTGDKD10
071000*                                                                 WTGDKD10
071100     SKIP2                                                        WTGDKD10
071200 OPEN-DCFILE00                                                    WTGDKD10
071300     SECTION.                                                     WTGDKD10
071400                                                                  WTGDKD10
071500     CALL        'DCPTRTAB'       USING    PARM-PTR,              WTGDKD10
071600                                           TAB-FILE-D             WTGDKD10
071700     SET          ADDRESS OF TAB-FILE-S    TO   PARM-PTR          WTGDKD10
071800                                                                  WTGDKD10
071900     COMPUTE      TAB-FILE-MAX      =      LENGTH OF TAB-FILE-D   WTGDKD10
072000                                    /      LENGTH OF TAB-FILE     WTGDKD10
072100                                                                  WTGDKD10
072200                                                                  WTGDKD10
072300     PERFORM      WITH TEST         BEFORE                        WTGDKD10
072400     VARYING      TFI-I             FROM   1  BY  1               WTGDKD10
072500     UNTIL        TFI-I             >      TAB-FILE-MAX           WTGDKD10
072600                                                                  WTGDKD10
072700       MOVE       TFI-FUNK(TFI-I)   TO     FI00FUNK               WTGDKD10
072800       MOVE       TFI-SUBF(TFI-I)   TO     FI00SUBF               WTGDKD10
072900       MOVE       TFI-SUBFO(TFI-I)  TO     FI00SUBF-OPEN          WTGDKD10
073000       MOVE       TFI-DDN(TFI-I)    TO     FI00U-DDNAME           WTGDKD10
073100       MOVE       TFI-KEYP(TFI-I)   TO     FI00U-KEYP             WTGDKD10
073200       MOVE       TFI-KEYL(TFI-I)   TO     FI00U-KEYL             WTGDKD10
073300                                                                  WTGDKD10
073400       MOVE      'DCFILE00'         TO     PROGRAMM               WTGDKD10
073500       CALL       PROGRAMM          USING  CDFILE00               WTGDKD10
073600                                                                  WTGDKD10
073700       IF         FI00RC-ABEND                                    WTGDKD10
073800       THEN                                                       WTGDKD10
073900         PERFORM  PROGRAMM-ABBRUCH                                WTGDKD10
074000       END-IF                                                     WTGDKD10
074100                                                                  WTGDKD10
074200     END-PERFORM                                                  WTGDKD10
074300                                                                  WTGDKD10
074400     .                                                            WTGDKD10
074500                                                                  WTGDKD10
074600 END-SECTION.                                                     WTGDKD10
074700     EXIT.                                                        WTGDKD10
074800     EJECT                                                        WTGDKD10
074900*                                                                 WTGDKD10
075000***      SCHLIESSEN DATEIEN                                       WTGDKD10
075100*                                                                 WTGDKD10
075200     SKIP2                                                        WTGDKD10
075300 CLOSE-DCFILE00                                                   WTGDKD10
075400     SECTION.                                                     WTGDKD10
075500                                                                  WTGDKD10
075600     INITIALIZE CDFILE00                                          WTGDKD10
075700     SET        FI00F-CLOSE-ALL     TO     TRUE                   WTGDKD10
075800                                                                  WTGDKD10
075900     MOVE      'DCFILE00'           TO     PROGRAMM               WTGDKD10
076000     CALL       PROGRAMM            USING  CDFILE00               WTGDKD10
076100                                                                  WTGDKD10
076200     IF         FI00RC-ABEND                                      WTGDKD10
076300     THEN                                                         WTGDKD10
076400       PERFORM  PROGRAMM-ABBRUCH                                  WTGDKD10
076500     END-IF                                                       WTGDKD10
076600                                                                  WTGDKD10
076700     .                                                            WTGDKD10
076800                                                                  WTGDKD10
076900 END-SECTION.                                                     WTGDKD10
077000     EXIT.                                                        WTGDKD10
077100     EJECT                                                        WTGDKD10
077200*                                                                 WTGDKD10
077300***      AUFRUFEN STANDARD FEHLERROUTINEN                         WTGDKD10
077400*                                                                 WTGDKD10
077500     SKIP2                                                        WTGDKD10
077600     METEX-ERROR                                                  WTGDKD10
077700     END-METEX                                                    WTGDKD10
077800     EJECT                                                        WTGDKD10
077900*                                                                 WTGDKD10
078000***      PROGRAMMABBRUCH                                          WTGDKD10
078100*                                                                 WTGDKD10
078200     SKIP2                                                        WTGDKD10
078300 PROGRAMM-ABBRUCH                                                 WTGDKD10
078400     SECTION.                                                     WTGDKD10
078500                                                                  WTGDKD10
078600     DISPLAY   PROGNAME,                                          WTGDKD10
078700              ' ABEND: FEHLERHINWEIS AUF SYSPRINT BEACHTEN'       WTGDKD10
078800       UPON    CONSOLE                                            WTGDKD10
078900                                                                  WTGDKD10
079000                                                                  WTGDKD10
079100     EVALUATE  TRUE                                               WTGDKD10
079200                                                                  WTGDKD10
079300       WHEN    DUMP-PRINT                                         WTGDKD10
079400         MOVE  3001                 TO     DUMP-CODE              WTGDKD10
079500         MOVE 'ILBOABN0'            TO     PROGRAMM               WTGDKD10
079600         CALL  PROGRAMM             USING  DUMP-CODE              WTGDKD10
079700                                                                  WTGDKD10
079800       WHEN    OTHER                                              WTGDKD10
079900         MOVE  3001                 TO     RETURN-CODE            WTGDKD10
080000         STOP  RUN                                                WTGDKD10
080100                                                                  WTGDKD10
080200     END-EVALUATE                                                 WTGDKD10
080300                                                                  WTGDKD10
080400     .                                                            WTGDKD10
080500                                                                  WTGDKD10
080600     SKIP3                                                        WTGDKD10
080700     SKIP3                                                        WTGDKD10
080800     SKIP3                                                        WTGDKD10
080900*                                                                 WTGDKD10
081000***      Q U E L L E N P R O G R A M M E N D E                    WTGDKD10
081100*                                                                 WTGDKD10
081200     SKIP3                                                        WTGDKD10
081300 END PROGRAM  WTGDKD10.                                           WTGDKD10
