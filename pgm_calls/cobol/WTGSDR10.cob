000100*                                                                 WTGSDR10
000200***      E  R  K  E  N  N  U  N  G  S  T  E  I  L                 WTGSDR10
000300*                                                                 WTGSDR10
000400     SKIP3                                                        WTGSDR10
000500 IDENTIFICATION DIVISION.                                         WTGSDR10
000600 PROGRAM-ID.                     WTGSDR10.                        WTGSDR10
000700     SKIP3                                                        WTGSDR10
000800*                                                                 WTGSDR10
000900*    ERSTELLT VON:     DD/OSST/ERNST D.                           WTGSDR10
001000*    ERSTELLT AM :     13.08.2002                                 WTGSDR10
001100*                                                                 WTGSDR10
001200*    BESCHREIBUNG:     NETTO-DATEN-DRUCK                          WTGSDR10
001300*                      AUSGEBEN DER ZWISCHENBESTÄNDEN AUS         WTGSDR10
001400*                      DEN GEOS-TABELLEN INFO/RADR/NDAT/DRUS.     WTGSDR10
001500*                                                                 WTGSDR10
001600*                                                                 WTGSDR10
001700***************************************************************** WTGSDR10
001800*                     MODIFICATIONS LOG                         * WTGSDR10
001900***************************************************************** WTGSDR10
002000* CODE        AUTHOR       DATE                                   WTGSDR10
002100* ----------  -----------  ----------  -------------------------- WTGSDR10
002200* DEM31508    D. ERNST     26.11.2013  MITT.GR,ART:MAND,MAZ2      WTGSDR10
002300* ----------  -----------  ----------  ------------------------- *WTGSDR10
002400* ITBC-18109  D. ERNST     14.04.2015  UGB 'ASP'->'ASPL'     R152 WTGSDR10
002500* ----------  -----------  ----------  ------------------------- *WTGSDR10
002600* ITBC-19886  Heß          18.06.2015  VARB-KZ bei Online auf 9   WTGSDR10
002700* ----------  -----------  ----------  -------------------------  WTGSDR10
002800* ITBC-20644  Heß          22.09.2015  Belegunterdrückung         WTGSDR10
002900* ----------  -----------  ----------  ------------------------- *WTGSDR10
003000* ITBC-21121  Heß          15.01.2016  Belegunterdr. Ausnahmen    WTGSDR10
003100* ----------  -----------  ----------  ------------------------- *WTGSDR10
003200* ITBC-23585  Heß          17.02.2016  UGB 'FAB'->'FABE'    R161W WTGSDR10
003300* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - WTGSDR10
003400*** DEM-919      20.09.2018   AB   BEGIN  (ROSE B.)       R19.1 * WTGSDR10
003500* DESCRIPTION: - MODIFIED TO CHECK FOR PARAMETERIZED TEXTBLOCKS * WTGSDR10
003600*                FOR EACH NETTODATA DOCUMENT AND WRITE THEM IN  * WTGSDR10
003700*                NEW ISIS STRUCTURE.                            * WTGSDR10
003800*  MOD. MARKER: @DEM-919/20.09.2018                             * WTGSDR10
003900*** DEM-919      20.09.2018   AB   END                          * WTGSDR10
004000* ----------  -----------  ----------  -------------------------* WTGSDR10
004100* ITBC-41640  R. Peksa     27.08.2019  Username ermitteln   R193W WTGSDR10
004200* ITBC-45337  D. ERNST     10.12.2019 DEPOT.ORGEH-CODE->COLD 194W WTGSDR10
004300* DEM1596-197 D. ERNST     17.11.2022 INST-09: '036'         231W WTGSDR10
004400* ------------ ----------- ---------- --------------------------- WTGSDR10
004500* DEM1596-5083 D. ERNST    25.05.2023 INST.036 NUR ELBE      232W WTGSDR10
004600***************************************************************** WTGSDR10
004700*                                                                 WTGSDR10
004800     SKIP3                                                        WTGSDR10
004900 TITLE 'NETTO-DATEN-DRUCK: AUSGEBEN ZWISCHENBESTAND'              WTGSDR10
005000     SKIP3                                                        WTGSDR10
005100*                                                                 WTGSDR10
005200***      M  A  S  C  H  I  N  E  N  T  E  I  L                    WTGSDR10
005300*                                                                 WTGSDR10
005400     SKIP3                                                        WTGSDR10
005500 ENVIRONMENT DIVISION.                                            WTGSDR10
005600     SKIP3                                                        WTGSDR10
005700*                                                                 WTGSDR10
005800***      H A R D W A R E  -  B E S C H R E I B U N G              WTGSDR10
005900*                                                                 WTGSDR10
006000     SKIP3                                                        WTGSDR10
006100 CONFIGURATION SECTION.                                           WTGSDR10
006200     SKIP3                                                        WTGSDR10
006300 SOURCE-COMPUTER.                                                 WTGSDR10
006400     IBM-370                                                      WTGSDR10
006500     .                                                            WTGSDR10
006600 OBJECT-COMPUTER.                                                 WTGSDR10
006700     IBM-370                                                      WTGSDR10
006800     .                                                            WTGSDR10
006900 SPECIAL-NAMES.                                                   WTGSDR10
007000     CONSOLE           IS   CONSOLE                               WTGSDR10
007100     DECIMAL-POINT     IS   COMMA                                 WTGSDR10
007200     .                                                            WTGSDR10
007300     EJECT                                                        WTGSDR10
007400*                                                                 WTGSDR10
007500***      D A T E I  -  S T E U E R U N G                          WTGSDR10
007600*                                                                 WTGSDR10
007700     SKIP3                                                        WTGSDR10
007800 INPUT-OUTPUT SECTION.                                            WTGSDR10
007900     SKIP3                                                        WTGSDR10
008000 FILE-CONTROL.                                                    WTGSDR10
008100     SKIP2                                                        WTGSDR10
008200     SELECT  DRUCK1  ASSIGN  TO  DRUCK1                           WTGSDR10
008300       ORGANIZATION  SEQUENTIAL                                   WTGSDR10
008400       ACCESS        SEQUENTIAL                                   WTGSDR10
008500       FILE STATUS   FILE-STATUS-CODE.                            WTGSDR10
008600     EJECT                                                        WTGSDR10
008700*                                                                 WTGSDR10
008800***      D  A  T  E  N  T  E  I  L                                WTGSDR10
008900*                                                                 WTGSDR10
009000     SKIP3                                                        WTGSDR10
009100 DATA DIVISION.                                                   WTGSDR10
009200     SKIP3                                                        WTGSDR10
009300*                                                                 WTGSDR10
009400***      D A T E I  -  B E S C H R E I B U N G                    WTGSDR10
009500*                                                                 WTGSDR10
009600     SKIP3                                                        WTGSDR10
009700 FILE SECTION.                                                    WTGSDR10
009800     SKIP3                                                        WTGSDR10
009900 FD  DRUCK1                                                       WTGSDR10
010000     BLOCK   CONTAINS  000  CHARACTERS                            WTGSDR10
010100     RECORD  CONTAINS  132  CHARACTERS                            WTGSDR10
010200     RECORDING  MODE   F                                          WTGSDR10
010300     REPORT            RD-DRUCK1.                                 WTGSDR10
010400     EJECT                                                        WTGSDR10
010500*                                                                 WTGSDR10
010600***      D A T E N  -  B E S C H R E I B U N G                    WTGSDR10
010700*                                                                 WTGSDR10
010800     SKIP3                                                        WTGSDR10
010900 WORKING-STORAGE SECTION.                                         WTGSDR10
011000     SKIP3                                                        WTGSDR10
011100*                                                                 WTGSDR10
011200***      ALLGEMEINE FELDER                                        WTGSDR10
011300*                                                                 WTGSDR10
011400     SKIP2                                                        WTGSDR10
011500 01  CJTFIXD.                                                     WTGSDR10
011600                                                                  WTGSDR10
011700     COPY  CJTFIXD  REPLACING  'PROGNAME' BY 'WTGSDR10'.          WTGSDR10
011800     EJECT                                                        WTGSDR10
011900*                                                                 WTGSDR10
012000***      DB2 - COMMUNICATION-AREA                                 WTGSDR10
012100*                                                                 WTGSDR10
012200     SKIP2                                                        WTGSDR10
012300     EXEC SQL                                                     WTGSDR10
012400       INCLUDE  SQLCA                                             WTGSDR10
012500     END-EXEC.                                                    WTGSDR10
012600     EJECT                                                        WTGSDR10
012700*                                                                 WTGSDR10
012800***      PARAMETERLEISTE DCDATI00  -  DATUMS-ERMITTLUNG           WTGSDR10
012900*                                                                 WTGSDR10
013000     SKIP2                                                        WTGSDR10
013100 01  CDDATI00.                                                    WTGSDR10
013200                                                                  WTGSDR10
013300     COPY  CDDATI00.                                              WTGSDR10
013400     EJECT                                                        WTGSDR10
013500*                                                                 WTGSDR10
013600***      PARAMETERLEISTE DCNUMFLT  -  NUMERISCH FILTER            WTGSDR10
013700*                                                                 WTGSDR10
013800     SKIP2                                                        WTGSDR10
013900 01  CDNUMFLT.                                                    WTGSDR10
014000                                                                  WTGSDR10
014100     COPY  CDNUMFLT.                                              WTGSDR10
014200     EJECT                                                        WTGSDR10
014300*                                                                 WTGSDR10
014400***      PARAMETERLEISTE WCGSST00  -  ZUGRIFF STEUERTABELLEN      WTGSDR10
014500*                                                                 WTGSDR10
014600     SKIP2                                                        WTGSDR10
014700 01  CWGSST00.                                                    WTGSDR10
014800                                                                  WTGSDR10
014900     COPY  CWGSST00.                                              WTGSDR10
015000     EJECT                                                        WTGSDR10
015100*                                                                 WTGSDR10
015200***      HILFSFELDER UND KONSTANTE.                               WTGSDR10
015300*                                                                 WTGSDR10
015400     SKIP2                                                        WTGSDR10
015500 01  HILF-UND-KONST.                                              WTGSDR10
015600                                                                  WTGSDR10
015700**** ** MAXIMALE ELEMENT-ANZAHL:                                  WTGSDR10
015800     REPLACE   ==R-TV-MAX==   BY  ==150==                         WTGSDR10
015900               ==R-TBU-MAX==  BY  ==150==                         WTGSDR10
016000               ==R-TBUA-MAX== BY  ==150==                         WTGSDR10
016100**** ** PORTOGRUPPEN:                                             WTGSDR10
016200               ==:ERR:==      BY  =='01'==                        WTGSDR10
016300               ==:KST:==      BY  =='02'==                        WTGSDR10
016400               ==:NKV:==      BY  =='03'==                        WTGSDR10
016500               ==:PST:==      BY  =='04'==                        WTGSDR10
016600               ==:EUR:==      BY  =='05'==                        WTGSDR10
016700               ==:UPT:==      BY  =='06'==                        WTGSDR10
016800               ==:SON:==      BY  =='07'==                        WTGSDR10
016900               ==:EXP:==      BY  =='08'==                        WTGSDR10
017000               ==:KGL:==      BY  =='09'==                        WTGSDR10
017100               ==:NGK:==      BY  =='10'==.                       WTGSDR10
017200     SKIP2                                                        WTGSDR10
017300     05  HF-ADRESSE6.                                             WTGSDR10
017400       10  HF-PLZ                PIC  X(004).                     WTGSDR10
017500       10  FILLER                PIC  X(029).                     WTGSDR10
017600       10  HF-VERS               PIC  X(002).                     WTGSDR10
017700                                                                  WTGSDR10
017800     05  HF-RPID-ALT             PIC  X(026).                     WTGSDR10
017900     05  HF-GRUPPE-2             PIC  X(002).                     WTGSDR10
018000     05  HF-GRUPPE-3             PIC  X(003).                     WTGSDR10
018100     05  HF-VAKZ-UPDATE          PIC  X(001).                     WTGSDR10
018200     05  HF-UGB                  PIC  X(004)  VALUE ALL '%'.      WTGSDR10
018300     05  HF-SOVA                 PIC  X(001)  VALUE SPACES.       WTGSDR10
018400                                                                  WTGSDR10
018500     05  HF-O-DDN                PIC  X(008).                     WTGSDR10
018600     05  FILLER            REDEFINES  HF-O-DDN.                   WTGSDR10
018700       10  FILLER                PIC  X(003).                     WTGSDR10
018800       10  HF-DDN                PIC  X(002).                     WTGSDR10
018900       10  FILLER                PIC  X(003).                     WTGSDR10
019000                                                                  WTGSDR10
019100     05  HF-O-DDN-SAVE           PIC  X(008).                     WTGSDR10
019200     05  HF-SDR10-FILE-SAVE      PIC  X(002).                     WTGSDR10
019300                                                                  WTGSDR10
019400     05  HF-SDR-FILE             PIC  X(002).                     WTGSDR10
019500                                                                  WTGSDR10
019600     05  HF-SPRACHE              PIC  X(004).                     WTGSDR10
019700       88  SPRACHE-OKAY        VALUE  'D', 'E'.                   WTGSDR10
019800                                                                  WTGSDR10
019900     05  HF-DUMMY                PIC  X(001).                     WTGSDR10
020000                                                                  WTGSDR10
020100     05  HF-DBL                               COMP-2.             WTGSDR10
020200     05  HF-DBL-X          REDEFINES  HF-DBL                      WTGSDR10
020300                                 PIC  X(008).                     WTGSDR10
020400                                                                  WTGSDR10
020500     05  HF-COLD-SATZ.                                            WTGSDR10
020600       10  HF-COLD-RID           PIC  X(026).                     WTGSDR10
020700       10  FILLER                PIC  X(001)  VALUE X'79'.        WTGSDR10
020800       10  HF-COLD-BTYP          PIC  X(004).                     WTGSDR10
020900       10  FILLER                PIC  X(001)  VALUE X'79'.        WTGSDR10
021000       10  HF-COLD-DNR           PIC  9(011).                     WTGSDR10
021100       10  FILLER                PIC  X(001)  VALUE X'79'.        WTGSDR10
021200       10  HF-COLD-INST          PIC  X(002).                     WTGSDR10
021300       10  FILLER                PIC  X(001)  VALUE X'79'.        WTGSDR10
021400       10  HF-COLD-OE            PIC  X(004).                     WTGSDR10
021500       10  FILLER                PIC  X(001)  VALUE X'79'.        WTGSDR10
021600                                                                  WTGSDR10
021700**** LÄNGE >= L'HF-COLD-SATZ:                                     WTGSDR10
021800     05  HF-COLD-SATZ-INI        PIC  X(300).                     WTGSDR10
021900                                                                  WTGSDR10
022000*                       *  WG4DEPOT-DATEN ERFOLGREICH EINGELESEN  WTGSDR10
022100     05  SW-SEL-WG4DEPOT         PIC X(001)   VALUE SPACE.        WTGSDR10
022200       88  SEL-WG4DEPOT-NOREAD                VALUE '0'.          WTGSDR10
022300       88  SEL-WG4DEPOT-OK                    VALUE 'J'.          WTGSDR10
022400       88  SEL-WG4DEPOT-NOK                   VALUE 'N'.          WTGSDR10
022500                                                                  WTGSDR10
022600*                       *  MAND-ID DES DEPOTS IST 036 (HBA)       WTGSDR10
022700     05  SW-DEPOT-036            PIC  X(001)  VALUE 'N'.          WTGSDR10
022800       88  DEPOT-036-J         VALUE 'J'.                         WTGSDR10
022900       88  DEPOT-036-N         VALUE 'N'.                         WTGSDR10
023000                                                                  WTGSDR10
023100*                       *  Zusatzvereinbarung elektr.Belegversand WTGSDR10
023200     05  HF-ELBE                 PIC X(001)   VALUE SPACE.        WTGSDR10
023300       88  ELBE-J                             VALUE '1'.          WTGSDR10
023400       88  ELBE-N                             VALUE SPACE.        WTGSDR10
023500*                                                                 WTGSDR10
023600*                       *  DRUCK-FELDER                           WTGSDR10
023700     05  DR-RPID                 PIC  X(026).                     WTGSDR10
023800     05  DR-BETY                 PIC  X(004).                     WTGSDR10
023900     05  DR-VERS                 PIC  X(002).                     WTGSDR10
024000                                                                  WTGSDR10
024100     05  DR-TEXT                 PIC  X(079).                     WTGSDR10
024200       88  DR-TEXT-VTAB-NOTF   VALUE                              WTGSDR10
024300          'VERSANDART NICHT IN VERSANDART-TABELLE'.               WTGSDR10
024400       88  DR-TEXT-VTAB-NOTF-K VALUE                              WTGSDR10
024500          'VERSANDART NICHT IN VERSANDART-TABELLE - AUF "02" KORRIWTGSDR10
024600-         'GIERT'.                                                WTGSDR10
024700       88  DR-TEXT-VTAB-NOEX-K VALUE                              WTGSDR10
024800          'KEINE VERSANDART ANGEGEBEN - AUF "02" KORRIGIERT'.     WTGSDR10
024900       88  DR-TEXT-VTAB-ERR    VALUE                              WTGSDR10
025000          'FEHLER VTAB'.                                          WTGSDR10
025100       88  DR-TEXT-NODAT       VALUE                              WTGSDR10
025200          'ONLINE-VA: KEINE DATEN VORHANDEN'.                     WTGSDR10
025300       88  DR-TEXT-SPRACHE     VALUE                              WTGSDR10
025400          'FALSCHE SPRACHE'.                                      WTGSDR10
025500                                                                  WTGSDR10
025600*                       *  ADRESSFELDER FÜR DCHASH00              WTGSDR10
025700     05  HF-ADR.                                                  WTGSDR10
025800       10  HF-ADR1               PIC  X(035).                     WTGSDR10
025900       10  HF-ADR2               PIC  X(035).                     WTGSDR10
026000       10  HF-ADR3               PIC  X(035).                     WTGSDR10
026100       10  HF-ADR4               PIC  X(035).                     WTGSDR10
026200       10  HF-ADR5               PIC  X(035).                     WTGSDR10
026300       10  HF-ADR6               PIC  X(035).                     WTGSDR10
026400                                                                  WTGSDR10
026500*                       *  PARAMETER FÜR DCHASH00                 WTGSDR10
026600     05  HF-KEY                  POINTER.                         WTGSDR10
026700     05  HF-LEN                  PIC S9(009)    BINARY SYNC.      WTGSDR10
026800     05  HF-INITVAL              PIC S9(018)    BINARY SYNC.      WTGSDR10
026900     05  HF-HASH                 PIC S9(018)    BINARY SYNC.      WTGSDR10
027000     05  HF-HASH-CHAR            PIC X(16).                       WTGSDR10
027100                                                                  WTGSDR10
027200*                       *  HILFSFELDER ZUR STRING-BEARBEITUNG     WTGSDR10
027300     05  HF-01                   PIC  X(080).                     WTGSDR10
027400                                                                  WTGSDR10
027500*                       *  RECHENFELDER                           WTGSDR10
027600     05  RF-01                   COMP-2.                          WTGSDR10
027700                                                                  WTGSDR10
027800*                       *  GRUPPENWECHSEL TABELLE                 WTGSDR10
027900*                       *  BELEGUNTERDRÜCKUNG                     WTGSDR10
028000     05  STDA-KEY-ALT            PIC  X(040)    VALUE SPACES.     WTGSDR10
028100                                                                  WTGSDR10
028200     SKIP3                                                        WTGSDR10
028300     SKIP3                                                        WTGSDR10
028400*                       *  KONSTANTE                              WTGSDR10
028500     05  KC-TNAME-VERSAND        PIC  X(018)                      WTGSDR10
028600         VALUE  'VERSANDARTENGRUPPE'.                             WTGSDR10
028700     05  KC-TNAME-MDEP           PIC  X(017)                      WTGSDR10
028800         VALUE  'MAUVE_DEPOT_BAWAG'.                              WTGSDR10
028900     05  KC-DRUS-KEY-DEFAULT     PIC  X(016)                      WTGSDR10
029000         VALUE  '==DEFAULT=='.                                    WTGSDR10
029100*.MC.S @DEM-919/20.09.2018                                        WTGSDR10
029200     05  HF-PARM-TEXT-LEN        PIC  9(004)  VALUE  ZEROES.      WTGSDR10
029300     05  HF-LHASH-CTR            PIC  9(004)  VALUE  ZEROES.      WTGSDR10
029400     05  HF-LSPACE-CTR           PIC  9(004)  VALUE  ZEROES.      WTGSDR10
029500     05  HF-PARM-IDX             PIC  9(003)  VALUE  ZEROES.      WTGSDR10
029600     05  HF-TEXT-UGB             PIC  X(004)  VALUE  SPACES.      WTGSDR10
029700     05  HF-HASHTXT-TEMP         PIC  X(2000) VALUE  SPACES.      WTGSDR10
029800     05  HF-PARM-TEXT-TEMP       PIC  X(2000) VALUE  SPACES.      WTGSDR10
029900     05  HF-PARM-TXT-CTR         PIC  9(004)  VALUE  ZEROES.      WTGSDR10
030000     05  HF-PARM-TXT-REF         PIC  9(004)  VALUE  ZEROES.      WTGSDR10
030100     05  HF-TEXT-LENGTH          PIC  9(004)  VALUE  ZEROES.      WTGSDR10
030200     05  KC-HASH                 PIC  X(001)  VALUE '#'.          WTGSDR10
030300     05  KC-DHASH                PIC  X(002)  VALUE '##'.         WTGSDR10
030400     05  KC-TRENN                PIC  X(001)  VALUE X'79'.        WTGSDR10
030500     05  KC-0100                 PIC  X(004)  VALUE '0100'.       WTGSDR10
030600     05  KC-0110                 PIC  X(004)  VALUE '0110'.       WTGSDR10
030700     05  KC-0101                 PIC  X(004)  VALUE '0101'.       WTGSDR10
030800     05  KC-0109                 PIC  X(004)  VALUE '0109'.       WTGSDR10
030900     05  KC-00997                PIC  X(005)  VALUE '00997'.      WTGSDR10
031000     05  KC-OP-PARM              PIC  X(007)  VALUE 'OP-PARM'.    WTGSDR10
031100     05  KC-FE-PARM              PIC  X(007)  VALUE 'FE-PARM'.    WTGSDR10
031200     05  KC-CL-PARM              PIC  X(007)  VALUE 'CL-PARM'.    WTGSDR10
031300     05  KC-DATUM-MAX            PIC  X(010)  VALUE '2900-01-01'. WTGSDR10
031400     05  KC-PARAM-TXTBLOCK       PIC  X(023)                      WTGSDR10
031500                                 VALUE 'Parameterized Textblock'. WTGSDR10
031600                                                                  WTGSDR10
031700     05  SW-PARAM                PIC  X(001)  VALUE  'N'.         WTGSDR10
031800       88  SW-PARAM-FOUND                     VALUE  'Y'.         WTGSDR10
031900       88  SW-PARAM-NOT-FOUND                 VALUE  'N'.         WTGSDR10
032000                                                                  WTGSDR10
032100     05  SW-WGP1PARM-EOC         PIC  X(001)  VALUE  'N'.         WTGSDR10
032200       88  SW-WGP1PARM-EOC-NO                 VALUE  'N'.         WTGSDR10
032300       88  SW-WGP1PARM-EOC-YES                VALUE  'Y'.         WTGSDR10
032400                                                                  WTGSDR10
032500     05  SW-DHASH                PIC  X(001)  VALUE  'N'.         WTGSDR10
032600       88  SW-DHASH-Y                         VALUE  'Y'.         WTGSDR10
032700       88  SW-DHASH-N                         VALUE  'N'.         WTGSDR10
032800*.MC.E @DEM-919/20.09.2018                                        WTGSDR10
032900     EJECT                                                        WTGSDR10
033000*                                                                 WTGSDR10
033100***      ALLGEMEINE PROGRAMMSCHALTER                              WTGSDR10
033200*                                                                 WTGSDR10
033300     SKIP2                                                        WTGSDR10
033400 01  PROGRAMM-SCHALTER.                                           WTGSDR10
033500                                                                  WTGSDR10
033600*                       *  VERSANDART-EINTRAG GEFUNDEN?           WTGSDR10
033700     05  SW-VTAB-SUCHE           PIC  9(001).                     WTGSDR10
033800       88  VTAB-OKAY           VALUE  0.                          WTGSDR10
033900       88  VTAB-NOTF           VALUE  1.                          WTGSDR10
034000       88  VTAB-NOTF-KORR      VALUE  2.                          WTGSDR10
034100       88  VTAB-NOEX-KORR      VALUE  3.                          WTGSDR10
034200       88  VTAB-NOK            VALUE  1 THRU 9.                   WTGSDR10
034300                                                                  WTGSDR10
034400*                       *  SELECT-DRUCKER: RETURNCODE             WTGSDR10
034500     05  SW-DRUCKER-SEL-STAT     PIC  9(001).                     WTGSDR10
034600       88  DRUCKER-OKAY        VALUE  0.                          WTGSDR10
034700       88  DRUCKER-NOTF        VALUE  1.                          WTGSDR10
034800       88  DRUCKER-NOK         VALUE  1 THRU 9.                   WTGSDR10
034900                                                                  WTGSDR10
035000*                       *  AUSGEBEN COLD-SATZ                     WTGSDR10
035100     05  SW-COLD-JN              PIC  X(001)  VALUE 'J'.          WTGSDR10
035200       88  COLD-J              VALUE 'J'.                         WTGSDR10
035300       88  COLD-N              VALUE 'N'.                         WTGSDR10
035400                                                                  WTGSDR10
035500*                       *  KRITERIEN FÜR AUSGABEFILE              WTGSDR10
035600*                       *  KUVERTIERUNGSART                       WTGSDR10
035700     05  SW-KUVERT               PIC  X(002).                     WTGSDR10
035800       88  KUVERT-AUTO         VALUE 'A4'.                        WTGSDR10
035900       88  KUVERT-MAN          VALUE 'MA'.                        WTGSDR10
036000       88  KUVERT-FAX          VALUE 'FX'.                        WTGSDR10
036100                                                                  WTGSDR10
036200*                       *  ZUSÄTZLICH: AUSGABE ALS PDF            WTGSDR10
036300     05  SW-PDF                  PIC  X(001)  VALUE 'N'.          WTGSDR10
036400       88  PDF-J               VALUE 'J'.                         WTGSDR10
036500       88  PDF-N               VALUE 'N'.                         WTGSDR10
036600                                                                  WTGSDR10
036700*                       *  INSTITUT                               WTGSDR10
036800     05  HF-INST                 PIC  X(008).                     WTGSDR10
036900       88  INST-00             VALUE 'BAWAG', 'SERVICE'.          WTGSDR10
037000       88  INST-10             VALUE 'PSK'.                       WTGSDR10
037100       88  INST-01             VALUE 'SPARDA'.                    WTGSDR10
037200       88  INST-09             VALUE 'EASYBANK', '036'.           WTGSDR10
037300                                                                  WTGSDR10
037400*                       *  BELEGUNTERDRÜCKUNG                     WTGSDR10
037500*         Positionen in hf-beun                                   WTGSDR10
037600*     1 FALL                                                      WTGSDR10
037700*     2 ART                                                       WTGSDR10
037800*     3 ISIN                                                      WTGSDR10
037900*     4 MAND                                                      WTGSDR10
038000*     5 BETRAG                                                    WTGSDR10
038100*     6 OE                                                        WTGSDR10
038200*     7 DNR                                                       WTGSDR10
038300*     8 KNR                                                       WTGSDR10
038400*     9 VERW                                                      WTGSDR10
038500*    10 KURS                                                      WTGSDR10
038600                                                                  WTGSDR10
038700     05  HF-BEUN                 PIC  X(010)    VALUE SPACES.     WTGSDR10
038800*                                       1234567890                WTGSDR10
038900       88  BEUN-J                VALUE 'JJJJJJJJJJ'.              WTGSDR10
039000       88  BEUN-N                VALUE 'NNNNNNNNNN'.              WTGSDR10
039100       88  BEUN-ABRE             VALUE 'NNNNNNNNNN'.              WTGSDR10
039200       88  BEUN-ASPL             VALUE 'NJJJJJJJJJ'.              WTGSDR10
039300       88  BEUN-VAAB             VALUE 'NJNNJNNNJJ'.              WTGSDR10
039400       88  BEUN-STRO             VALUE 'NJJNJJJJJJ'.              WTGSDR10
039500*                                       1234567890                WTGSDR10
039600                                                                  WTGSDR10
039700     05  HF-BEUN-X.                                               WTGSDR10
039800      10 HF-BEUN-FALL            PIC  X(001)    VALUE SPACES.     WTGSDR10
039900       88  BEUN-FALL-J           VALUE 'J'.                       WTGSDR10
040000       88  BEUN-FALL-N           VALUE 'N'.                       WTGSDR10
040100      10 HF-BEUN-ART             PIC  X(001)    VALUE SPACES.     WTGSDR10
040200       88  BEUN-ART-J            VALUE 'J'.                       WTGSDR10
040300       88  BEUN-ART-N            VALUE 'N'.                       WTGSDR10
040400      10 HF-BEUN-ISIN            PIC  X(001)    VALUE SPACES.     WTGSDR10
040500       88  BEUN-ISIN-J           VALUE 'J'.                       WTGSDR10
040600       88  BEUN-ISIN-N           VALUE 'N'.                       WTGSDR10
040700      10 HF-BEUN-MAND            PIC  X(001)    VALUE SPACES.     WTGSDR10
040800       88  BEUN-MAND-J           VALUE 'J'.                       WTGSDR10
040900       88  BEUN-MAND-N           VALUE 'N'.                       WTGSDR10
041000      10 HF-BEUN-BETRAG          PIC  X(001)    VALUE SPACES.     WTGSDR10
041100       88  BEUN-BETRAG-J         VALUE 'J'.                       WTGSDR10
041200       88  BEUN-BETRAG-N         VALUE 'N'.                       WTGSDR10
041300      10 HF-BEUN-OE              PIC  X(001)    VALUE SPACES.     WTGSDR10
041400       88  BEUN-OE-J             VALUE 'J'.                       WTGSDR10
041500       88  BEUN-OE-N             VALUE 'N'.                       WTGSDR10
041600      10 HF-BEUN-DNR             PIC  X(001)    VALUE SPACES.     WTGSDR10
041700       88  BEUN-DNR-J            VALUE 'J'.                       WTGSDR10
041800       88  BEUN-DNR-N            VALUE 'N'.                       WTGSDR10
041900      10 HF-BEUN-KNR             PIC  X(001)    VALUE SPACES.     WTGSDR10
042000       88  BEUN-KNR-J            VALUE 'J'.                       WTGSDR10
042100       88  BEUN-KNR-N            VALUE 'N'.                       WTGSDR10
042200      10 HF-BEUN-VERW            PIC  X(001)    VALUE SPACES.     WTGSDR10
042300       88  BEUN-VERW-J           VALUE 'J'.                       WTGSDR10
042400       88  BEUN-VERW-N           VALUE 'N'.                       WTGSDR10
042500      10 HF-BEUN-KURS            PIC  X(001)    VALUE SPACES.     WTGSDR10
042600       88  BEUN-KURS-J           VALUE 'J'.                       WTGSDR10
042700       88  BEUN-KURS-N           VALUE 'N'.                       WTGSDR10
042800                                                                  WTGSDR10
042900*                       *  BELEGUNTERDRÜCKUNG Ausnahmen           WTGSDR10
043000*         Positionen in hf-beun-ausn                              WTGSDR10
043100*     1 FALL                                                      WTGSDR10
043200*     2 OE                                                        WTGSDR10
043300*     3 DNR                                                       WTGSDR10
043400                                                                  WTGSDR10
043500     05  HF-BEUN-AUSN            PIC  X(003)    VALUE SPACES.     WTGSDR10
043600*                                       123                       WTGSDR10
043700       88  BEUN-AUSN-J           VALUE 'JJJ'.                     WTGSDR10
043800       88  BEUN-AUSN-N           VALUE 'NNN'.                     WTGSDR10
043900*                                       123                       WTGSDR10
044000                                                                  WTGSDR10
044100     05  HF-BEUN-AUSN-X.                                          WTGSDR10
044200      10 HF-BEUN-AUSN-FALL       PIC  X(001)    VALUE SPACES.     WTGSDR10
044300       88  BEUN-AUSN-FALL-J      VALUE 'J'.                       WTGSDR10
044400       88  BEUN-AUSN-FALL-N      VALUE 'N'.                       WTGSDR10
044500      10 HF-BEUN-AUSN-OE         PIC  X(001)    VALUE SPACES.     WTGSDR10
044600       88  BEUN-AUSN-OE-J        VALUE 'J'.                       WTGSDR10
044700       88  BEUN-AUSN-OE-N        VALUE 'N'.                       WTGSDR10
044800      10 HF-BEUN-AUSN-DNR        PIC  X(001)    VALUE SPACES.     WTGSDR10
044900       88  BEUN-AUSN-DNR-J       VALUE 'J'.                       WTGSDR10
045000       88  BEUN-AUSN-DNR-N       VALUE 'N'.                       WTGSDR10
045100                                                                  WTGSDR10
045200*    LESEN VON WGP4BEUN NOTWENDIG?                                WTGSDR10
045300     05  HF-UEBERGEORDNETERBEL   PIC  X(004)    VALUE SPACES.     WTGSDR10
045400       88  WGP4BEUN-J            VALUES 'ABRE', 'VAAB'.           WTGSDR10
045500       88  WGP4BEUN-N            VALUE   SPACES.                  WTGSDR10
045600                                                                  WTGSDR10
045700     05  HF-GESCHAEFTSFALL       PIC  X(004).                     WTGSDR10
045800     05  HF-OE                   PIC  X(004).                     WTGSDR10
045900     05  HF-DEPOTNUMMER          PIC  X(011).                     WTGSDR10
046000     05  HF-GILT-VON             PIC  X(010).                     WTGSDR10
046100     05  HF-GILT-BIS             PIC  X(010).                     WTGSDR10
046200     05  HF-DT-TS-DATUM          PIC  X(010).                     WTGSDR10
046300                                                                  WTGSDR10
046400     EJECT                                                        WTGSDR10
046500*                                                                 WTGSDR10
046600***      VERSANDARTEN-TABELLE                                     WTGSDR10
046700*                                                                 WTGSDR10
046800     SKIP2                                                        WTGSDR10
046900 01  TAB-V-S.                                                     WTGSDR10
047000                                                                  WTGSDR10
047100     05  TAB-V                   OCCURS           0 TO R-TV-MAX   WTGSDR10
047200                                 DEPENDING ON     TV-ANZ          WTGSDR10
047300                                 ASCENDING KEY    TVRSD           WTGSDR10
047400                                 INDEXED BY       TV-I.           WTGSDR10
047500                                                                  WTGSDR10
047600       10  TVRSD                 PIC  X(002)      VALUE  SPACES.  WTGSDR10
047700       10  TVSEG                 PIC  X(007)      VALUE  SPACES.  WTGSDR10
047800       10  TVGRU                 PIC  X(003)      VALUE  SPACES.  WTGSDR10
047900       10  TVUPO                 PIC  X(001)      VALUE  SPACES.  WTGSDR10
048000       10  TVSMIN                PIC  9(005)      PACKED-DECIMAL  WTGSDR10
048100                                                  VALUE  ZERO.    WTGSDR10
048200       10  TVSMAX                PIC  9(005)      PACKED-DECIMAL  WTGSDR10
048300                                                  VALUE  ZERO.    WTGSDR10
048400     SKIP2                                                        WTGSDR10
048500 01  TAB-V-H.                                                     WTGSDR10
048600                                                                  WTGSDR10
048700     05  TV-ANZ                  PIC  9(008)      BINARY SYNC     WTGSDR10
048800                                                  VALUE  ZERO.    WTGSDR10
048900     05  HF-TV-SEITE-X.                                           WTGSDR10
049000       10  HF-TV-SEITE           PIC  9(005).                     WTGSDR10
049100     EJECT                                                        WTGSDR10
049200*                                                                 WTGSDR10
049300***      TABELLE BELEGUNTERDRÜCKUNGEN                             WTGSDR10
049400*                                                                 WTGSDR10
049500     SKIP2                                                        WTGSDR10
049600 01  TAB-BU-S.                                                    WTGSDR10
049700                                                                  WTGSDR10
049800     05  TAB-BU                  OCCURS           0 TO R-TBU-MAX  WTGSDR10
049900                                 DEPENDING ON     TBU-ANZ         WTGSDR10
050000                                 INDEXED BY       TBU-I.          WTGSDR10
050100                                                                  WTGSDR10
050200       10  TBUNAME               PIC  X(040)      VALUE  SPACES.  WTGSDR10
050300       10  TBUGESCHFALL          PIC  X(004)      VALUE  SPACES.  WTGSDR10
050400       10  TBUGESCHART           PIC  X(004)      VALUE  SPACES.  WTGSDR10
050500       10  TBUISIN               PIC  X(012)      VALUE  SPACES.  WTGSDR10
050600       10  TBUMAND               PIC  X(008)      VALUE  SPACES.  WTGSDR10
050700       10  TBUBETRAGVON          COMP-2           VALUE  ZERO.    WTGSDR10
050800       10  TBUBETRAGBIS          COMP-2           VALUE  ZERO.    WTGSDR10
050900       10  TBUOE                 PIC  X(040)      VALUE  SPACES.  WTGSDR10
051000       10  TBUDEPOTNR            PIC  9(011)      VALUE  ZERO.    WTGSDR10
051100       10  TBUKONTONR            PIC  9(011)      VALUE  ZERO.    WTGSDR10
051200       10  TBUVERWAHRART         PIC  X(004)      VALUE  SPACES.  WTGSDR10
051300       10  TBUKURS               COMP-2           VALUE  ZERO.    WTGSDR10
051400       10  TBUGILTVON            PIC  X(010)      VALUE  SPACES.  WTGSDR10
051500       10  TBUGILTBIS            PIC  X(010)      VALUE  SPACES.  WTGSDR10
051600                                                                  WTGSDR10
051700     SKIP2                                                        WTGSDR10
051800 01  TAB-BU-H.                                                    WTGSDR10
051900                                                                  WTGSDR10
052000     05  TBU-ANZ                 PIC  9(008)      BINARY SYNC     WTGSDR10
052100                                                  VALUE  ZERO.    WTGSDR10
052200     05  TAB-BU-ZWI.                                              WTGSDR10
052300       10  ZTBUNAME              PIC  X(040)      VALUE  SPACES.  WTGSDR10
052400       10  ZTBUGESCHFALL         PIC  X(004)      VALUE  SPACES.  WTGSDR10
052500       10  ZTBUGESCHART          PIC  X(004)      VALUE  SPACES.  WTGSDR10
052600       10  ZTBUISIN              PIC  X(012)      VALUE  SPACES.  WTGSDR10
052700       10  ZTBUMAND              PIC  X(008)      VALUE  SPACES.  WTGSDR10
052800       10  ZTBUBETRAGVON         COMP-2           VALUE  ZERO.    WTGSDR10
052900       10  ZTBUBETRAGBIS         COMP-2           VALUE  ZERO.    WTGSDR10
053000       10  ZTBUOE                PIC  X(040)      VALUE  SPACES.  WTGSDR10
053100       10  ZTBUDEPOTNR           PIC  9(011)      VALUE  ZERO.    WTGSDR10
053200       10  ZTBUKONTONR           PIC  9(011)      VALUE  ZERO.    WTGSDR10
053300       10  ZTBUVERWAHRART        PIC  X(004)      VALUE  SPACES.  WTGSDR10
053400       10  ZTBUKURS              COMP-2           VALUE  ZERO.    WTGSDR10
053500       10  ZTBUGILTVON           PIC  X(010)      VALUE  SPACES.  WTGSDR10
053600       10  ZTBUGILTBIS           PIC  X(010)      VALUE  SPACES.  WTGSDR10
053700                                                                  WTGSDR10
053800     EJECT                                                        WTGSDR10
053900*                                                                 WTGSDR10
054000***      TABELLE BELEGUNTERDRÜCKUNGEN - Ausnahmen                 WTGSDR10
054100*                                                                 WTGSDR10
054200     SKIP2                                                        WTGSDR10
054300 01  TAB-BUA-S.                                                   WTGSDR10
054400                                                                  WTGSDR10
054500     05  TAB-BUA                 OCCURS           0 TO R-TBUA-MAX WTGSDR10
054600                                 DEPENDING ON     TBUA-ANZ        WTGSDR10
054700                                 INDEXED BY       TBUA-I.         WTGSDR10
054800                                                                  WTGSDR10
054900       10  TBUAGESCHFALL         PIC  X(004)      VALUE  SPACES.  WTGSDR10
055000       10  TBUAOE                PIC  X(040)      VALUE  SPACES.  WTGSDR10
055100       10  TBUADEPOTNR           PIC  9(011)      VALUE  ZERO.    WTGSDR10
055200                                                                  WTGSDR10
055300     SKIP2                                                        WTGSDR10
055400 01  TAB-BUA-H.                                                   WTGSDR10
055500                                                                  WTGSDR10
055600     05  TBUA-ANZ                PIC  9(008)      BINARY SYNC     WTGSDR10
055700                                                  VALUE  ZERO.    WTGSDR10
055800                                                                  WTGSDR10
055900     EJECT                                                        WTGSDR10
056000*                                                                 WTGSDR10
056100***      D A T E I  -  V E R A R B E I T U N G                    WTGSDR10
056200*                                                                 WTGSDR10
056300     SKIP3                                                        WTGSDR10
056400*                                                                 WTGSDR10
056500***      PARAMETERLEISTE DCFILE00  -  DATEI-ZUGRIFFE              WTGSDR10
056600*                                                                 WTGSDR10
056700     SKIP2                                                        WTGSDR10
056800 01  CDFILE00.                                                    WTGSDR10
056900                                                                  WTGSDR10
057000     COPY  CDFILE00.                                              WTGSDR10
057100     EJECT                                                        WTGSDR10
057200*                                                                 WTGSDR10
057300***      VERARBEITUNGS-TABELLE DCFILE00  -  DATEI-ZUGRIFFE        WTGSDR10
057400*                                                                 WTGSDR10
057500     SKIP2                                                        WTGSDR10
057600 01  TAB-FILE-D.                                                  WTGSDR10
057700                                                                  WTGSDR10
057800     05  PIC  X(021)             VALUE  'KARTE   ,11, ,000,000'.  WTGSDR10
057900     05  PIC  X(021)             VALUE  'AUS01   ,31, ,000,000'.  WTGSDR10
058000     05  PIC  X(021)             VALUE  'AUS02   ,31, ,000,000'.  WTGSDR10
058100     05  PIC  X(021)             VALUE  'AUS03   ,31, ,000,000'.  WTGSDR10
058200     05  PIC  X(021)             VALUE  'AUS04   ,31, ,000,000'.  WTGSDR10
058300     05  PIC  X(021)             VALUE  'AUS05   ,31, ,000,000'.  WTGSDR10
058400     05  PIC  X(021)             VALUE  'AUS06   ,31, ,000,000'.  WTGSDR10
058500     05  PIC  X(021)             VALUE  'AUS07   ,31, ,000,000'.  WTGSDR10
058600     05  PIC  X(021)             VALUE  'AUS08   ,31, ,000,000'.  WTGSDR10
058700     05  PIC  X(021)             VALUE  'AUS09   ,31, ,000,000'.  WTGSDR10
058800     05  PIC  X(021)             VALUE  'AUS10   ,31, ,000,000'.  WTGSDR10
058900     05  PIC  X(021)             VALUE  'AUS11   ,31, ,000,000'.  WTGSDR10
059000     05  PIC  X(021)             VALUE  'AUS12   ,31, ,000,000'.  WTGSDR10
059100     05  PIC  X(021)             VALUE  'AUS13   ,31, ,000,000'.  WTGSDR10
059200     05  PIC  X(021)             VALUE  'AUS14   ,31, ,000,000'.  WTGSDR10
059300     05  PIC  X(021)             VALUE  'AUS15   ,31, ,000,000'.  WTGSDR10
059400     05  PIC  X(021)             VALUE  'AUS16   ,31, ,000,000'.  WTGSDR10
059500     05  PIC  X(021)             VALUE  'AUS17   ,31, ,000,000'.  WTGSDR10
059600     05  PIC  X(021)             VALUE  'AUS18   ,31, ,000,000'.  WTGSDR10
059700     05  PIC  X(021)             VALUE  'AUS19   ,31, ,000,000'.  WTGSDR10
059800     05  PIC  X(021)             VALUE  'AUS20   ,31, ,000,000'.  WTGSDR10
059900     SKIP2                                                        WTGSDR10
060000 01  TAB-FILE-H.                                                  WTGSDR10
060100                                                                  WTGSDR10
060200     05  TAB-FILE-MAX            PIC  9(008)      BINARY          WTGSDR10
060300                                                  VALUE  ZERO.    WTGSDR10
060400     EJECT                                                        WTGSDR10
060500*                                                                 WTGSDR10
060600***      STATUS-CODES FÜR PRÜFEN DATEI-/DB2-ZUGRIFFE              WTGSDR10
060700*                                                                 WTGSDR10
060800     SKIP2                                                        WTGSDR10
060900 01  STATUS-CODES.                                                WTGSDR10
061000     SKIP2                                                        WTGSDR10
061100     05  KARTE-STATUS            PIC  X(001)      VALUE '0'.      WTGSDR10
061200       88  KARTE-OKAY            VALUE  '0'.                      WTGSDR10
061300       88  KARTE-EOF             VALUE  '1'.                      WTGSDR10
061400       88  KARTE-NOT             VALUE  '2'.                      WTGSDR10
061500       88  KARTE-DUP             VALUE  '3'.                      WTGSDR10
061600       88  KARTE-NOK             VALUE  '1' THRU '9'.             WTGSDR10
061700     SKIP2                                                        WTGSDR10
061800     05  CURSOR-AUFRUF           PIC  X(001)      VALUE 'F'.      WTGSDR10
061900       88  CURSOR-FIRST          VALUE  'F'.                      WTGSDR10
062000       88  CURSOR-NEXT           VALUE  'N'.                      WTGSDR10
062100       88  CURSOR-END            VALUE  'E'.                      WTGSDR10
062200     SKIP2                                                        WTGSDR10
062300     05  CURSOR-STATUS           PIC  X(001)      VALUE '0'.      WTGSDR10
062400       88  CURSOR-OKAY           VALUE  '0'.                      WTGSDR10
062500       88  CURSOR-EOF            VALUE  '1'.                      WTGSDR10
062600       88  CURSOR-NOK            VALUE  '1' THRU '9'.             WTGSDR10
062700     SKIP2                                                        WTGSDR10
062800     05  CUR-H01-B-STATUS        PIC  X(001)      VALUE '0'.      WTGSDR10
062900       88  CUR-H01-B-OKAY        VALUE  '0'.                      WTGSDR10
063000       88  CUR-H01-B-EOF         VALUE  '1'.                      WTGSDR10
063100       88  CUR-H01-B-NOK         VALUE  '1' THRU '9'.             WTGSDR10
063200     SKIP2                                                        WTGSDR10
063300     05  CUR-H01-O-STATUS        PIC  X(001)      VALUE '0'.      WTGSDR10
063400       88  CUR-H01-O-OKAY        VALUE  '0'.                      WTGSDR10
063500       88  CUR-H01-O-EOF         VALUE  '1'.                      WTGSDR10
063600       88  CUR-H01-O-NOK         VALUE  '1' THRU '9'.             WTGSDR10
063700     SKIP2                                                        WTGSDR10
063800     05  STDA-00-AUFRUF          PIC  X(001)      VALUE 'F'.      WTGSDR10
063900       88  STDA-00-FIRST         VALUE  'F'.                      WTGSDR10
064000       88  STDA-00-NEXT          VALUE  'N'.                      WTGSDR10
064100       88  STDA-00-END           VALUE  'E'.                      WTGSDR10
064200     SKIP2                                                        WTGSDR10
064300     05  STDA-00-STATUS          PIC  X(001)      VALUE '0'.      WTGSDR10
064400       88  STDA-00-OKAY          VALUE  '0'.                      WTGSDR10
064500       88  STDA-00-NOTF          VALUE  '1'.                      WTGSDR10
064600       88  STDA-00-DUPL          VALUE  '2'.                      WTGSDR10
064700       88  STDA-00-NOT-UNIQUE    VALUE  '3'.                      WTGSDR10
064800       88  STDA-00-PARMERR       VALUE  '8'.                      WTGSDR10
064900       88  STDA-00-ABEND         VALUE  '9'.                      WTGSDR10
065000       88  STDA-00-NOK           VALUE  '1' THRU '9'.             WTGSDR10
065100     SKIP2                                                        WTGSDR10
065200     05  STDA-01-AUFRUF          PIC  X(001)      VALUE 'F'.      WTGSDR10
065300       88  STDA-01-FIRST         VALUE  'F'.                      WTGSDR10
065400       88  STDA-01-NEXT          VALUE  'N'.                      WTGSDR10
065500       88  STDA-01-END           VALUE  'E'.                      WTGSDR10
065600     SKIP2                                                        WTGSDR10
065700     05  STDA-01-STATUS          PIC  X(001)      VALUE '0'.      WTGSDR10
065800       88  STDA-01-OKAY          VALUE  '0'.                      WTGSDR10
065900       88  STDA-01-NOTF          VALUE  '1'.                      WTGSDR10
066000       88  STDA-01-DUPL          VALUE  '2'.                      WTGSDR10
066100       88  STDA-01-NOT-UNIQUE    VALUE  '3'.                      WTGSDR10
066200       88  STDA-01-PARMERR       VALUE  '8'.                      WTGSDR10
066300       88  STDA-01-ABEND         VALUE  '9'.                      WTGSDR10
066400       88  STDA-01-NOK           VALUE  '1' THRU '9'.             WTGSDR10
066500     EJECT                                                        WTGSDR10
066600*                                                                 WTGSDR10
066700***      S T R U K T U R  -  B E S C H R E I B U N G              WTGSDR10
066800*                                                                 WTGSDR10
066900     SKIP3                                                        WTGSDR10
067000*                                                                 WTGSDR10
067100***      KARTE  -  STEUERKARTE                                    WTGSDR10
067200*                                                                 WTGSDR10
067300     SKIP2                                                        WTGSDR10
067400 01  K01-STPROT                  PIC  X(022)                      WTGSDR10
067500         VALUE  'STEUERKARTENPROTOKOLL:'.                         WTGSDR10
067600                                                                  WTGSDR10
067700 01  K01-TEXT                    PIC  X(045).                     WTGSDR10
067800     88  K01-EXIST               VALUE  SPACES.                   WTGSDR10
067900     88  K01-NOT-EXIST                                            WTGSDR10
068000         VALUE  'ABEND: KEINE STEUERKARTE EINGELESEN'.            WTGSDR10
068100     88  K01-DUPLICATE                                            WTGSDR10
068200         VALUE  'ABEND: ZU VIELE STEUERKARTEN EINGELESEN'.        WTGSDR10
068300                                                                  WTGSDR10
068400 01  K01-PRUE                    PIC  X(001).                     WTGSDR10
068500     88  K01-PRUE-OKAY           VALUE  '0'.                      WTGSDR10
068600     88  K01-PRUE-ERR            VALUE  '9'.                      WTGSDR10
068700     SKIP3                                                        WTGSDR10
068800*                       *  STEUERKARTE                            WTGSDR10
068900 01  KBER01.                                                      WTGSDR10
069000     05  K01                     PIC  X(080).                     WTGSDR10
069100     05  FILLER            REDEFINES  K01.                        WTGSDR10
069200                                                                  WTGSDR10
069300*                       *  PROGRAMMIDENTIFIKATION                 WTGSDR10
069400       10  K01PROG               PIC  X(008).                     WTGSDR10
069500       10  FILLER                PIC  X(001).                     WTGSDR10
069600                                                                  WTGSDR10
069700*                       *  REPORT-ID                              WTGSDR10
069800       10  K01RPID               PIC  X(026).                     WTGSDR10
069900         88  K01BATCH          VALUE  SPACES.                     WTGSDR10
070000                                                                  WTGSDR10
070100       10  FILLER                PIC  X(001).                     WTGSDR10
070200                                                                  WTGSDR10
070300*                       *  ÜBERGEORDNETER BELEGTYP                WTGSDR10
070400       10  K01UGB                PIC  X(004).                     WTGSDR10
070500         88  K01UGB-LEER       VALUE  SPACES.                     WTGSDR10
070600                                                                  WTGSDR10
070700       10  FILLER                PIC  X(040).                     WTGSDR10
070800     EJECT                                                        WTGSDR10
070900*                                                                 WTGSDR10
071000***      AUS01..AUS20 - ZWISCHENBESTÄNDE (AUTOM, MAN, FAX, PDF)   WTGSDR10
071100*                                                                 WTGSDR10
071200     SKIP2                                                        WTGSDR10
071300 01  ABER0X.                                                      WTGSDR10
071400                                                                  WTGSDR10
071500     COPY  CWGSDR10.                                              WTGSDR10
071600     EJECT                                                        WTGSDR10
071700*                                                                 WTGSDR10
071800***      ===  DB2  ===                                            WTGSDR10
071900*                                                                 WTGSDR10
072000     SKIP2                                                        WTGSDR10
072100*                                                                 WTGSDR10
072200***      REPORTSPEZIFISCHE DATEN                                  WTGSDR10
072300*                                                                 WTGSDR10
072400     SKIP2                                                        WTGSDR10
072500     EXEC SQL                                                     WTGSDR10
072600       INCLUDE  WGP4INFO                                          WTGSDR10
072700     END-EXEC.                                                    WTGSDR10
072800     EJECT                                                        WTGSDR10
072900*                                                                 WTGSDR10
073000***      REPORTADRESSEN                                           WTGSDR10
073100*                                                                 WTGSDR10
073200     SKIP2                                                        WTGSDR10
073300     EXEC SQL                                                     WTGSDR10
073400       INCLUDE  WGP4RADR                                          WTGSDR10
073500     END-EXEC.                                                    WTGSDR10
073600     EJECT                                                        WTGSDR10
073700*                                                                 WTGSDR10
073800***      ZWISCHENDATEN                                            WTGSDR10
073900*                                                                 WTGSDR10
074000     SKIP2                                                        WTGSDR10
074100     EXEC SQL                                                     WTGSDR10
074200       INCLUDE  WGP4NDAT                                          WTGSDR10
074300     END-EXEC.                                                    WTGSDR10
074400     EJECT                                                        WTGSDR10
074500*                                                                 WTGSDR10
074600***      BLOCKWECHSEL-SCHLÜSSEL                                   WTGSDR10
074700*                                                                 WTGSDR10
074800     SKIP2                                                        WTGSDR10
074900     EXEC SQL                                                     WTGSDR10
075000       INCLUDE  WGP4BLWE                                          WTGSDR10
075100     END-EXEC.                                                    WTGSDR10
075200     EJECT                                                        WTGSDR10
075300*                                                                 WTGSDR10
075400***      DATEN FÜR BELEGUNTERDRÜCKUNG                             WTGSDR10
075500*                                                                 WTGSDR10
075600     SKIP2                                                        WTGSDR10
075700     EXEC SQL                                                     WTGSDR10
075800       INCLUDE  WGP4BEUN                                          WTGSDR10
075900     END-EXEC.                                                    WTGSDR10
076000     EJECT                                                        WTGSDR10
076100*                                                                 WTGSDR10
076200***      DB2-Tabelle DEPOT                                        WTGSDR10
076300*                                                                 WTGSDR10
076400     SKIP2                                                        WTGSDR10
076500     EXEC SQL                                                     WTGSDR10
076600       INCLUDE  WG4DEPOT                                          WTGSDR10
076700     END-EXEC.                                                    WTGSDR10
076800     EJECT                                                        WTGSDR10
076900*                                                                 WTGSDR10
077000***    DB2-Tabelle Zusatzvereinbarungen                           WTGSDR10
077100*                                                                 WTGSDR10
077200     SKIP2                                                        WTGSDR10
077300     EXEC SQL                                                     WTGSDR10
077400       INCLUDE  WG4ZUSVB                                          WTGSDR10
077500     END-EXEC.                                                    WTGSDR10
077600     EJECT                                                        WTGSDR10
077700*                                                                 WTGSDR10
077800***      DRUCKER-USER                                             WTGSDR10
077900*                                                                 WTGSDR10
078000     SKIP2                                                        WTGSDR10
078100     EXEC SQL                                                     WTGSDR10
078200       INCLUDE  WGP4DRUS                                          WTGSDR10
078300     END-EXEC.                                                    WTGSDR10
078400     EJECT                                                        WTGSDR10
078500*                                                                 WTGSDR10
078600***      STEUERUNGSTABELLE                                        WTGSDR10
078700*                                                                 WTGSDR10
078800     SKIP2                                                        WTGSDR10
078900     EXEC SQL                                                     WTGSDR10
079000       INCLUDE  WGM4STDA                                          WTGSDR10
079100     END-EXEC.                                                    WTGSDR10
079200     EJECT                                                        WTGSDR10
079300*.MC.S @DEM-919/20.09.2018                                        WTGSDR10
079400*                                                                 WTGSDR10
079500***      TABLE OF PARAMETERIZED TEXTBLOCKS                        WTGSDR10
079600*                                                                 WTGSDR10
079700     SKIP2                                                        WTGSDR10
079800     EXEC SQL                                                     WTGSDR10
079900       INCLUDE  WGP4PARM                                          WTGSDR10
080000     END-EXEC.                                                    WTGSDR10
080100     EJECT                                                        WTGSDR10
080200*                                                                 WTGSDR10
080300***      WGP1PARM-TEXTBLOCK-ARRAY                                 WTGSDR10
080400*                                                                 WTGSDR10
080500     SKIP2                                                        WTGSDR10
080600 01  PARM-ARRAY.                                                  WTGSDR10
080700     05  PARM-ARRAY-RE           OCCURS           100             WTGSDR10
080800                                 INDEXED BY       PARM-IDX.       WTGSDR10
080900       10  PARM-TEXT-ID          PIC  X(015)      VALUE  SPACES.  WTGSDR10
081000       10  PARM-TEXT.                                             WTGSDR10
081100         15  PARM-TEXT-LEN       PIC S9(004)      USAGE  COMP.    WTGSDR10
081200         15  PARM-TEXT-DET       PIC  X(2000)     VALUE  SPACES.  WTGSDR10
081300     EJECT                                                        WTGSDR10
081400*                                                                 WTGSDR10
081500***      DEFINE CURSOR FOR PARAMETERIZED TEXTBLOCKS               WTGSDR10
081600*                                                                 WTGSDR10
081700     SKIP2                                                        WTGSDR10
081800     EXEC SQL                                                     WTGSDR10
081900       DECLARE      CUR-PARM                                      WTGSDR10
082000         CURSOR FOR                                               WTGSDR10
082100           SELECT   PARM_TEXTBLOCK_ID                             WTGSDR10
082200                   ,PARM_TEXTBLOCK                                WTGSDR10
082300           FROM     WGP1PARM                                      WTGSDR10
082400           WHERE    PARM_INSTITUT      =  :PARM-INSTITUT          WTGSDR10
082500             AND    PARM_GESHAEFTSFALL =  :PARM-GESHAEFTSFALL     WTGSDR10
082600             AND    PARM_DATUM_BIS     =  :KC-DATUM-MAX           WTGSDR10
082700           WITH UR                                                WTGSDR10
082800     END-EXEC.                                                    WTGSDR10
082900     EJECT                                                        WTGSDR10
083000*.MC.E @DEM-919/20.09.2018                                        WTGSDR10
083100*                                                                 WTGSDR10
083200***      E X T E R N E   D A T E N                                WTGSDR10
083300*                                                                 WTGSDR10
083400     SKIP3                                                        WTGSDR10
083500 LINKAGE SECTION.                                                 WTGSDR10
083600     SKIP3                                                        WTGSDR10
083700*                                                                 WTGSDR10
083800***      D C F I L E 0 0  -  B E S C H R E I B U N G              WTGSDR10
083900*                                                                 WTGSDR10
084000     SKIP2                                                        WTGSDR10
084100 01  TAB-FILE-S.                                                  WTGSDR10
084200                                                                  WTGSDR10
084300     05  TAB-FILE                OCCURS           1 TO 50         WTGSDR10
084400                                 DEPENDING ON     TAB-FILE-MAX    WTGSDR10
084500                                 INDEXED BY       TFI-I.          WTGSDR10
084600       10  TFI-DDN               PIC  X(008).                     WTGSDR10
084700       10  FILLER                PIC  X(001).                     WTGSDR10
084800       10  TFI-FUNK              PIC  X(001).                     WTGSDR10
084900       10  TFI-SUBF              PIC  X(001).                     WTGSDR10
085000       10  FILLER                PIC  X(001).                     WTGSDR10
085100       10  TFI-SUBFO             PIC  X(001).                     WTGSDR10
085200       10  FILLER                PIC  X(001).                     WTGSDR10
085300       10  TFI-KEYP              PIC  9(003).                     WTGSDR10
085400       10  FILLER                PIC  X(001).                     WTGSDR10
085500       10  TFI-KEYL              PIC  9(003).                     WTGSDR10
085600     EJECT                                                        WTGSDR10
085700*                                                                 WTGSDR10
085800***      D R U C K  -  B E S C H R E I B U N G                    WTGSDR10
085900*                                                                 WTGSDR10
086000     SKIP3                                                        WTGSDR10
086100 REPORT SECTION.                                                  WTGSDR10
086200     SKIP3                                                        WTGSDR10
086300 RD  RD-DRUCK1                                                    WTGSDR10
086400     LINE  LIMIT     132                                          WTGSDR10
086500     HEADING         001                                          WTGSDR10
086600     FIRST DETAIL    006                                          WTGSDR10
086700     LAST  DETAIL    060                                          WTGSDR10
086800     FOOTING         062                                          WTGSDR10
086900     PAGE  LIMIT     070                                          WTGSDR10
087000     CONTROL         REPORT                                       WTGSDR10
087100     OVERFLOW        REPLACE BY ALL '?'                           WTGSDR10
087200     SUM OVERFLOW    REPLACE BY ALL '?'.                          WTGSDR10
087300     SKIP3                                                        WTGSDR10
087400     SKIP3                                                        WTGSDR10
087500     SKIP3                                                        WTGSDR10
087600*                       *  L I S T E N K O P F                    WTGSDR10
087700 01  D01L1     TYPE  PAGE HEADING.                                WTGSDR10
087800     SKIP3                                                        WTGSDR10
087900     05 LINE   001.                                               WTGSDR10
088000     10 COL    001   VALUE  'GEOS-NETTODATEN-DRUCK -'.            WTGSDR10
088100     10 COL   +002   VALUE  'FEHLERLISTE'.                        WTGSDR10
088200     10 COL   +002   VALUE  'VOM'.                                WTGSDR10
088300     10 COL   +002   PIC     X(010)     SOURCE  DT-DATUM-I.       WTGSDR10
088400     10 COL    110   PIC     X(008)     SOURCE  PROGNAME.         WTGSDR10
088500     10 COL    120   VALUE  'SEITE'.                              WTGSDR10
088600     10 COL    126   PIC     Z(004)9    SOURCE  PAGE-COUNTER      WTGSDR10
088700                                                OF RD-DRUCK1.     WTGSDR10
088800       SKIP3                                                      WTGSDR10
088900     05 LINE  +002.                                               WTGSDR10
089000     10 COL    008   VALUE  'REPORT-ID'.                          WTGSDR10
089100     10 COL    030   VALUE  'BELEGTYP'.                           WTGSDR10
089200     10 COL    040   VALUE  'VERSANDART'.                         WTGSDR10
089300     10 COL    052   VALUE  'KOMMENTAR'.                          WTGSDR10
089400       SKIP3                                                      WTGSDR10
089500       SKIP3                                                      WTGSDR10
089600       SKIP3                                                      WTGSDR10
089700*                       *  D A T E N Z E I L E                    WTGSDR10
089800 01  D01Z1     TYPE  DETAIL.                                      WTGSDR10
089900       SKIP3                                                      WTGSDR10
090000     05 LINE  +001.                                               WTGSDR10
090100     10 COL    001   PIC     X(026)     SOURCE  DR-RPID.          WTGSDR10
090200     10 COL    032   PIC     X(004)     SOURCE  DR-BETY.          WTGSDR10
090300     10 COL    044   PIC     X(002)     SOURCE  DR-VERS.          WTGSDR10
090400     10 COL    052   PIC     X(079)     SOURCE  DR-TEXT.          WTGSDR10
090500       SKIP3                                                      WTGSDR10
090600       SKIP3                                                      WTGSDR10
090700       SKIP3                                                      WTGSDR10
090800*                       *  R E P O R T E N D E                    WTGSDR10
090900 01  D01E1     TYPE  REPORT FOOTING.                              WTGSDR10
091000       SKIP3                                                      WTGSDR10
091100     05 LINE  +002.                                               WTGSDR10
091200     10 COL    110   PIC     X(008)     SOURCE  PROGNAME.         WTGSDR10
091300     10 COL    118   VALUE  ' - ENDE'.                            WTGSDR10
091400     EJECT                                                        WTGSDR10
091500*                                                                 WTGSDR10
091600***      P  R  O  Z  E  D  U  R  T  E  I  L                       WTGSDR10
091700*                                                                 WTGSDR10
091800     SKIP3                                                        WTGSDR10
091900 PROCEDURE DIVISION                                               WTGSDR10
092000     .                                                            WTGSDR10
092100     SKIP3                                                        WTGSDR10
092200     EJECT                                                        WTGSDR10
092300*                                                                 WTGSDR10
092400***      H A U P T P R O G R A M M                                WTGSDR10
092500*                                                                 WTGSDR10
092600     SKIP2                                                        WTGSDR10
092700 HAUPTPROGRAMM                                                    WTGSDR10
092800     SECTION.                                                     WTGSDR10
092900                                                                  WTGSDR10
093000     PERFORM  VORLAUF                                             WTGSDR10
093100                                                                  WTGSDR10
093200     PERFORM  VERARBEITUNG                                        WTGSDR10
093300                                                                  WTGSDR10
093400     PERFORM  SCHLUSSROUTINE                                      WTGSDR10
093500     MOVE     ZEROES                TO     RETURN-CODE            WTGSDR10
093600     STOP     RUN.                                                WTGSDR10
093700     EJECT                                                        WTGSDR10
093800*                                                                 WTGSDR10
093900***      U N T E R P R O G R A M M E                              WTGSDR10
094000*                                                                 WTGSDR10
094100     SKIP3                                                        WTGSDR10
094200*                                                                 WTGSDR10
094300***      V O R L A U F                                            WTGSDR10
094400*                                                                 WTGSDR10
094500     SKIP2                                                        WTGSDR10
094600 VORLAUF                                                          WTGSDR10
094700     SECTION.                                                     WTGSDR10
094800                                                                  WTGSDR10
094900     PERFORM    FIXDATEN-INITIALISIEREN                           WTGSDR10
095000     SET        ENV-BATCH           TO     TRUE                   WTGSDR10
095100                                                                  WTGSDR10
095200     MOVE      'DCDATI00'           TO     PROGRAMM               WTGSDR10
095300     CALL       PROGRAMM            USING  CDDATI00               WTGSDR10
095400                                                                  WTGSDR10
095500     PERFORM    OPEN-DCFILE00                                     WTGSDR10
095600                                                                  WTGSDR10
095700     MOVE      'DRUCK1'             TO     DATASET                WTGSDR10
095800     OPEN       OUTPUT  DRUCK1                                    WTGSDR10
095900     INITIATE   RD-DRUCK1                                         WTGSDR10
096000     PERFORM    MERRDRUK                                          WTGSDR10
096100                                                                  WTGSDR10
096200     PERFORM    STEUERKARTE-VERARBEITEN                           WTGSDR10
096300                                                                  WTGSDR10
096400     INITIALIZE CWGSST00                                          WTGSDR10
096500     MOVE       DT-JHJJMMTT         TO     SST00-DFDAT            WTGSDR10
096600     MOVE       PROGNAME            TO     SST00-USER             WTGSDR10
096700                                                                  WTGSDR10
096800     PERFORM    AUFBAUEN-VERSANDARTEN-TAB                         WTGSDR10
096900                                                                  WTGSDR10
097000     MOVE       DT-TS-DATUM         TO     HF-DT-TS-DATUM         WTGSDR10
097100                                                                  WTGSDR10
097200     IF         K01BATCH                                          WTGSDR10
097300     THEN                                                         WTGSDR10
097400       PERFORM  AUFBAUEN-BEUN-TAB                                 WTGSDR10
097500       PERFORM  AUFBAUEN-BEUN-AUSN-TAB                            WTGSDR10
097600     END-IF                                                       WTGSDR10
097700                                                                  WTGSDR10
097800     INITIALIZE HF-COLD-SATZ                                      WTGSDR10
097900     MOVE       HF-COLD-SATZ        TO     HF-COLD-SATZ-INI       WTGSDR10
098000                                                                  WTGSDR10
098100     .                                                            WTGSDR10
098200                                                                  WTGSDR10
098300 VORLAUF-END.                                                     WTGSDR10
098400     EXIT.                                                        WTGSDR10
098500     EJECT                                                        WTGSDR10
098600*                                                                 WTGSDR10
098700***      HAUPT-VERARBEITUNG: CURSOR LESEN & AUSWERTEN             WTGSDR10
098800*                                                                 WTGSDR10
098900     SKIP2                                                        WTGSDR10
099000 VERARBEITUNG                                                     WTGSDR10
099100     SECTION.                                                     WTGSDR10
099200                                                                  WTGSDR10
099300     MOVE         SPACES        TO  HF-RPID-ALT                   WTGSDR10
099400                                                                  WTGSDR10
099500     SET          CURSOR-FIRST  TO  TRUE                          WTGSDR10
099600     PERFORM      READNEXT-CURSOR                                 WTGSDR10
099700                                                                  WTGSDR10
099800     IF           SDR10-ONLINE                                    WTGSDR10
099900     THEN                                                         WTGSDR10
100000       EVALUATE   TRUE                                            WTGSDR10
100100       WHEN       CURSOR-NOK    PERFORM  ERR-NODATA               WTGSDR10
100200       WHEN       OTHER         PERFORM  DAZULESEN-DRUCKER        WTGSDR10
100300       END-EVALUATE                                               WTGSDR10
100400     END-IF                                                       WTGSDR10
100500                                                                  WTGSDR10
100600     PERFORM      WITH TEST     BEFORE                            WTGSDR10
100700     UNTIL        CURSOR-NOK                                      WTGSDR10
100800                                                                  WTGSDR10
100900       PERFORM    GRUWE-REPORT-ID                                 WTGSDR10
101000                                                                  WTGSDR10
101100       IF         VTAB-OKAY                                       WTGSDR10
101200       THEN                                                       WTGSDR10
101300         PERFORM  AUSGEBEN-CURSOR-DATEN                           WTGSDR10
101400       END-IF                                                     WTGSDR10
101500                                                                  WTGSDR10
101600       PERFORM    READNEXT-CURSOR                                 WTGSDR10
101700                                                                  WTGSDR10
101800       IF         CURSOR-NOK                                      WTGSDR10
101900       AND        VTAB-OKAY                                       WTGSDR10
102000       THEN                                                       WTGSDR10
102100         PERFORM  ABSCHLUSS-VA                                    WTGSDR10
102200       END-IF                                                     WTGSDR10
102300                                                                  WTGSDR10
102400     END-PERFORM                                                  WTGSDR10
102500                                                                  WTGSDR10
102600     .                                                            WTGSDR10
102700                                                                  WTGSDR10
102800 VERARBEITUNG-END.                                                WTGSDR10
102900     EXIT.                                                        WTGSDR10
103000     EJECT                                                        WTGSDR10
103100*                                                                 WTGSDR10
103200***      S C H L U S S R O U T I N E                              WTGSDR10
103300*                                                                 WTGSDR10
103400     SKIP2                                                        WTGSDR10
103500 SCHLUSSROUTINE                                                   WTGSDR10
103600     SECTION.                                                     WTGSDR10
103700                                                                  WTGSDR10
103800     PERFORM     CLOSE-DCFILE00                                   WTGSDR10
103900                                                                  WTGSDR10
104000     MOVE       'DRUCK1'                    TO     DATASET        WTGSDR10
104100                                                                  WTGSDR10
104200     TERMINATE   RD-DRUCK1                                        WTGSDR10
104300     PERFORM     MERRDRUK                                         WTGSDR10
104400     CLOSE       DRUCK1                                           WTGSDR10
104500                                                                  WTGSDR10
104600     .                                                            WTGSDR10
104700                                                                  WTGSDR10
104800 SCHLUSSROUTINE-END.                                              WTGSDR10
104900     EXIT.                                                        WTGSDR10
105000     EJECT                                                        WTGSDR10
105100**** ************************************************************ WTGSDR10
105200****                                                              WTGSDR10
105300***      ERSTE UNTER-EBENE: ROUTINEN FÜR HAUPT-VERARBEITUNG       WTGSDR10
105400****                                                              WTGSDR10
105500**** ************************************************************ WTGSDR10
105600     SKIP2                                                        WTGSDR10
105700*                                                                 WTGSDR10
105800***      DAZULESEN DRUCKER ZUM USER (USER AUS CURSOR)             WTGSDR10
105900*                                                                 WTGSDR10
106000     SKIP2                                                        WTGSDR10
106100 DAZULESEN-DRUCKER                                                WTGSDR10
106200     SECTION.                                                     WTGSDR10
106300                                                                  WTGSDR10
106400     PERFORM    SELECT-DRUCKER                                    WTGSDR10
106500                                                                  WTGSDR10
106600     IF         DRUCKER-NOK                                       WTGSDR10
106700     THEN                                                         WTGSDR10
106800       PERFORM  SELECT-DRUCKER-DEFAULT                            WTGSDR10
106900     END-IF                                                       WTGSDR10
107000                                                                  WTGSDR10
107100     .                                                            WTGSDR10
107200                                                                  WTGSDR10
107300 DAZULESEN-DRUCKER-END.                                           WTGSDR10
107400     EXIT.                                                        WTGSDR10
107500     EJECT                                                        WTGSDR10
107600*                                                                 WTGSDR10
107700***      NEUE (OD. ERSTE) REPORT-ID: GRUWE-VA                     WTGSDR10
107800*                                                                 WTGSDR10
107900     SKIP2                                                        WTGSDR10
108000 GRUWE-REPORT-ID                                                  WTGSDR10
108100     SECTION.                                                     WTGSDR10
108200                                                                  WTGSDR10
108300     IF             REPORT-ID OF WGP4INFO  NOT =  HF-RPID-ALT     WTGSDR10
108400     THEN                                                         WTGSDR10
108500       MOVE         HF-COLD-SATZ-INI          TO  HF-COLD-SATZ    WTGSDR10
108600       SET          SEL-WG4DEPOT-NOREAD       TO  TRUE            WTGSDR10
108700       SET          DEPOT-036-N               TO  TRUE            WTGSDR10
108800                                                                  WTGSDR10
108900       PERFORM      ERM-PLZ-VERSANDART                            WTGSDR10
109000       PERFORM      DAZULESEN-VTAB                                WTGSDR10
109100                                                                  WTGSDR10
109200       IF           VTAB-OKAY                                     WTGSDR10
109300       THEN                                                       WTGSDR10
109400         IF         HF-RPID-ALT  NOT =  SPACES                    WTGSDR10
109500         THEN                                                     WTGSDR10
109600           PERFORM  UPDATE-INFO-VAKZ                              WTGSDR10
109700         END-IF                                                   WTGSDR10
109800                                                                  WTGSDR10
109900         PERFORM    KORRIGIEREN-GRUPPE                            WTGSDR10
110000         PERFORM    KORRIGIEREN-PLZ                               WTGSDR10
110100                                                                  WTGSDR10
110200         PERFORM    ERMITTELN-AUSGABEFILE                         WTGSDR10
110300         PERFORM    ERMITTELN-OB-PDF                              WTGSDR10
110400                                                                  WTGSDR10
110500         SET        COLD-J                    TO  TRUE            WTGSDR10
110600       END-IF                                                     WTGSDR10
110700                                                                  WTGSDR10
110800       MOVE         REPORT-ID OF WGP4INFO     TO  HF-RPID-ALT     WTGSDR10
110900     END-IF                                                       WTGSDR10
111000                                                                  WTGSDR10
111100     .                                                            WTGSDR10
111200                                                                  WTGSDR10
111300 GRUWE-REPORT-ID-END.                                             WTGSDR10
111400     EXIT.                                                        WTGSDR10
111500     EJECT                                                        WTGSDR10
111600*                                                                 WTGSDR10
111700***      AUFBEREITEN & AUSGEBEN DATEN EINES CURSOR-SATZES         WTGSDR10
111800*                                                                 WTGSDR10
111900     SKIP2                                                        WTGSDR10
112000 AUSGEBEN-CURSOR-DATEN                                            WTGSDR10
112100     SECTION.                                                     WTGSDR10
112200                                                                  WTGSDR10
112300     MOVE       UEBERGEORDNETERBEL      TO  SDR10-UGB             WTGSDR10
112400                                                                  WTGSDR10
112500     PERFORM    UMSCHLUESSELN-GRUPPE                              WTGSDR10
112600     MOVE       HF-GRUPPE-2             TO  SDR10-GRUPPE          WTGSDR10
112700                                                                  WTGSDR10
112800     MOVE       HF-VERS                 TO  SDR10-VERSANDART      WTGSDR10
112900     MOVE       HF-PLZ                  TO  SDR10-PLZ             WTGSDR10
113000     MOVE       REPORT-ID  OF WGP4INFO  TO  SDR10-REPORT-ID       WTGSDR10
113100                                                                  WTGSDR10
113200     PERFORM    ERSTELLEN-ADRESSSUROGAT                           WTGSDR10
113300                                                                  WTGSDR10
113400     IF         SDR10-ONLINE                                      WTGSDR10
113500     THEN                                                         WTGSDR10
113600       MOVE     DRUCKER                 TO  SDR10-DRUCKER         WTGSDR10
113700     ELSE                                                         WTGSDR10
113800       MOVE     ALL '#'                 TO  SDR10-DRUCKER         WTGSDR10
113900     END-IF                                                       WTGSDR10
114000                                                                  WTGSDR10
114100     MOVE       HF-SDR-FILE             TO  SDR10-FILE            WTGSDR10
114200                                                                  WTGSDR10
114300     PERFORM    AUFBEREITEN-SPRACHE                               WTGSDR10
114400     MOVE       HF-SPRACHE              TO  SDR10-SPRACHE         WTGSDR10
114500                                                                  WTGSDR10
114600*    ITBC-41640                                                   WTGSDR10
114700     MOVE       USERNAME OF WGP4INFO    TO  SDR10-USERNAME        WTGSDR10
114800                                                                  WTGSDR10
114900     PERFORM    CHK-AUSGEBEN-COLD                                 WTGSDR10
115000                                                                  WTGSDR10
115100**** AUSGEBEN-COLD ERMITTELT DIE DNR:                             WTGSDR10
115200     MOVE       HF-COLD-DNR             TO  SDR10-DNR             WTGSDR10
115300                                                                  WTGSDR10
115400**** AUSGEBEN-COLD VERÄNDERT REIHF., STRUKTNR. UND DETAILDAT:     WTGSDR10
115500     MOVE       REIHENFOLGE             TO  SDR10-REIHENFOLGE     WTGSDR10
115600     MOVE       STRUKTURNUMMER          TO  SDR10-STRUKTNR        WTGSDR10
115700                                                                  WTGSDR10
115800     MOVE       DETAILDAT-LEN           TO  SDR10-DETAILDAT-LNG   WTGSDR10
115900     MOVE       DETAILDAT-TEXT(1:DETAILDAT-LEN)                   WTGSDR10
116000     TO         SDR10-DETAILDAT-TXT                               WTGSDR10
116100                                                                  WTGSDR10
116200     IF         PDF-J                                             WTGSDR10
116300     THEN                                                         WTGSDR10
116400       PERFORM  WRITE-FILE-PDF                                    WTGSDR10
116500       IF       KUVERT-FAX                                        WTGSDR10
116600       THEN                                                       WTGSDR10
116700          PERFORM  WRITE-AUS0X                                    WTGSDR10
116800       END-IF                                                     WTGSDR10
116900     ELSE                                                         WTGSDR10
117000       PERFORM  WRITE-AUS0X                                       WTGSDR10
117100     END-IF                                                       WTGSDR10
117200                                                                  WTGSDR10
117300     .                                                            WTGSDR10
117400                                                                  WTGSDR10
117500 AUSGEBEN-CURSOR-DATEN-END.                                       WTGSDR10
117600     EXIT.                                                        WTGSDR10
117700     EJECT                                                        WTGSDR10
117800*                                                                 WTGSDR10
117900***      NACH LETZTEM CURSOR-SATZ: VERARBEITUNGEN F. ABSCHLUSS    WTGSDR10
118000*                                                                 WTGSDR10
118100     SKIP2                                                        WTGSDR10
118200 ABSCHLUSS-VA                                                     WTGSDR10
118300     SECTION.                                                     WTGSDR10
118400                                                                  WTGSDR10
118500     IF         HF-RPID-ALT  NOT =  SPACES                        WTGSDR10
118600     THEN                                                         WTGSDR10
118700       PERFORM  UPDATE-INFO-VAKZ                                  WTGSDR10
118800     END-IF                                                       WTGSDR10
118900                                                                  WTGSDR10
119000     .                                                            WTGSDR10
119100                                                                  WTGSDR10
119200 ABSCHLUSS-VA-END.                                                WTGSDR10
119300     EXIT.                                                        WTGSDR10
119400     EJECT                                                        WTGSDR10
119500**** ************************************************************ WTGSDR10
119600****                                                              WTGSDR10
119700***      ZWEITE UNTER-EBENE: ROUTINEN FÜR DETAIL-VERARBEITUNG     WTGSDR10
119800****                                                              WTGSDR10
119900**** ************************************************************ WTGSDR10
120000     SKIP2                                                        WTGSDR10
120100**** ************************************************************ WTGSDR10
120200***      ROUTINEN ZU "GRUWE-REPORT-ID"                            WTGSDR10
120300**** ************************************************************ WTGSDR10
120400     SKIP2                                                        WTGSDR10
120500*                                                                 WTGSDR10
120600***      ERMITTELN POSTLEITZAHL UND VERSANDART                    WTGSDR10
120700***      -> FÜR DAZULESEN-VTAB                                    WTGSDR10
120800*                                                                 WTGSDR10
120900     SKIP2                                                        WTGSDR10
121000 ERM-PLZ-VERSANDART                                               WTGSDR10
121100     SECTION.                                                     WTGSDR10
121200                                                                  WTGSDR10
121300     MOVE      ADRESSE6    TO  HF-ADRESSE6                        WTGSDR10
121400                                                                  WTGSDR10
121500     EVALUATE  TRUE                                               WTGSDR10
121600**** SONDER-VA - MANCHE BELEGTYPEN BEKOMMEN EIGENE VERSANDART:    WTGSDR10
121700     WHEN      BELEGTYP     = 'DKES'                              WTGSDR10
121800       MOVE    SPACES      TO  HF-PLZ                             WTGSDR10
121900       MOVE   'X8'         TO  HF-VERS                            WTGSDR10
122000                                                                  WTGSDR10
122100**** SONDER-VA - NICHT KUVERTIERBAR IM BATCH = FEHLER:            WTGSDR10
122200     WHEN     (BELEGTYP     = 'STBL' OR 'ZINS' OR 'DAGR')         WTGSDR10
122300     AND       K01BATCH                                           WTGSDR10
122400       MOVE    SPACES      TO  HF-PLZ                             WTGSDR10
122500       MOVE   '02'         TO  HF-VERS                            WTGSDR10
122600     END-EVALUATE                                                 WTGSDR10
122700                                                                  WTGSDR10
122800     .                                                            WTGSDR10
122900                                                                  WTGSDR10
123000 ERM-PLZ-VERSANDART-END.                                          WTGSDR10
123100     EXIT.                                                        WTGSDR10
123200     EJECT                                                        WTGSDR10
123300*                                                                 WTGSDR10
123400***      DAZULESEN VTAB ZUM CURSOR-SATZ (KEY: TVRSD = HF-VERS)    WTGSDR10
123500*                                                                 WTGSDR10
123600     SKIP2                                                        WTGSDR10
123700 DAZULESEN-VTAB                                                   WTGSDR10
123800     SECTION.                                                     WTGSDR10
123900                                                                  WTGSDR10
124000     SEARCH  ALL    TAB-V                                         WTGSDR10
124100     AT      END                                                  WTGSDR10
124200**** NOT-FOUND KOMMT ZU DEN ERR-BELEGEN (VA=02):                  WTGSDR10
124300       SET          VTAB-NOTF-KORR  TO  TRUE                      WTGSDR10
124400       PERFORM      ERR-VTAB                                      WTGSDR10
124500                                                                  WTGSDR10
124600       MOVE        '02'             TO  HF-VERS                   WTGSDR10
124700                                                                  WTGSDR10
124800       SEARCH  ALL  TAB-V                                         WTGSDR10
124900       AT      END                                                WTGSDR10
125000         SET        VTAB-NOTF       TO  TRUE                      WTGSDR10
125100         PERFORM    ERR-VTAB                                      WTGSDR10
125200                                                                  WTGSDR10
125300       WHEN         TVRSD(TV-I)      =  HF-VERS                   WTGSDR10
125400         SET        VTAB-OKAY       TO  TRUE                      WTGSDR10
125500       END-SEARCH                                                 WTGSDR10
125600                                                                  WTGSDR10
125700     WHEN           TVRSD(TV-I)      =  HF-VERS                   WTGSDR10
125800       SET          VTAB-OKAY       TO  TRUE                      WTGSDR10
125900     END-SEARCH                                                   WTGSDR10
126000                                                                  WTGSDR10
126100     .                                                            WTGSDR10
126200                                                                  WTGSDR10
126300 DAZULESEN-VTAB-END.                                              WTGSDR10
126400     EXIT.                                                        WTGSDR10
126500     EJECT                                                        WTGSDR10
126600*                                                                 WTGSDR10
126700***      AUSGABEFILE ERMITTELN (HF-O-DDN)                         WTGSDR10
126800*                                                                 WTGSDR10
126900     SKIP2                                                        WTGSDR10
127000 ERMITTELN-AUSGABEFILE                                            WTGSDR10
127100     SECTION.                                                     WTGSDR10
127200                                                                  WTGSDR10
127300     PERFORM    ERM-KUVERT                                        WTGSDR10
127400     PERFORM    ERM-INST                                          WTGSDR10
127500                                                                  WTGSDR10
127600     PERFORM    ERM-FILE-BAT                                      WTGSDR10
127700                                                                  WTGSDR10
127800     IF         SDR10-ONLINE                                      WTGSDR10
127900     THEN                                                         WTGSDR10
128000       PERFORM  ERM-FILE-ONL                                      WTGSDR10
128100     END-IF                                                       WTGSDR10
128200                                                                  WTGSDR10
128300     .                                                            WTGSDR10
128400                                                                  WTGSDR10
128500 ERMITTELN-AUSGABEFILE-END.                                       WTGSDR10
128600     EXIT.                                                        WTGSDR10
128700     EJECT                                                        WTGSDR10
128800*                                                                 WTGSDR10
128900***      KUVERTIERUNGS-ART ERMITTELN                              WTGSDR10
129000*                                                                 WTGSDR10
129100     SKIP2                                                        WTGSDR10
129200 ERM-KUVERT                                                       WTGSDR10
129300     SECTION.                                                     WTGSDR10
129400                                                                  WTGSDR10
129500     EVALUATE   TRUE                                              WTGSDR10
129600     WHEN       TVSEG(TV-I)   = 'MANUELL'                         WTGSDR10
129700     WHEN       BELEGBERICHT  = 'BER'                             WTGSDR10
129800       SET      KUVERT-MAN   TO  TRUE                             WTGSDR10
129900                                                                  WTGSDR10
130000     WHEN      (TVSEG(TV-I)   = 'FAX' AND K01BATCH)               WTGSDR10
130100       SET      KUVERT-FAX   TO  TRUE                             WTGSDR10
130200                                                                  WTGSDR10
130300     WHEN       OTHER                                             WTGSDR10
130400       SET      KUVERT-AUTO  TO  TRUE                             WTGSDR10
130500     END-EVALUATE                                                 WTGSDR10
130600                                                                  WTGSDR10
130700     .                                                            WTGSDR10
130800                                                                  WTGSDR10
130900 ERM-KUVERT-END.                                                  WTGSDR10
131000     EXIT.                                                        WTGSDR10
131100     EJECT                                                        WTGSDR10
131200*                                                                 WTGSDR10
131300***      PRÜFEN, OB AUSGABE ALS PDF                               WTGSDR10
131400*                                                                 WTGSDR10
131500     SKIP2                                                        WTGSDR10
131600 ERMITTELN-OB-PDF                                                 WTGSDR10
131700     SECTION.                                                     WTGSDR10
131800                                                                  WTGSDR10
131900     SET        PDF-N                     TO  TRUE                WTGSDR10
132000                                                                  WTGSDR10
132100     IF         K01BATCH                                          WTGSDR10
132200     THEN                                                         WTGSDR10
132300       PERFORM  ERM-OB-PDF-BAT                                    WTGSDR10
132400     END-IF                                                       WTGSDR10
132500                                                                  WTGSDR10
132600     .                                                            WTGSDR10
132700                                                                  WTGSDR10
132800 ERMITTELN-OB-PDF-END.                                            WTGSDR10
132900     EXIT.                                                        WTGSDR10
133000     EJECT                                                        WTGSDR10
133100*                                                                 WTGSDR10
133200***      FALLS BATCH: PRÜFEN, OB PDF                              WTGSDR10
133300*                                                                 WTGSDR10
133400     SKIP2                                                        WTGSDR10
133500 ERM-OB-PDF-BAT                                                   WTGSDR10
133600     SECTION.                                                     WTGSDR10
133700                                                                  WTGSDR10
133800**** ERMITTELN DNR WIE BEI COLD-DNR:                              WTGSDR10
133900     IF         BLWESCHL-DNR-I         =  'V'                     WTGSDR10
134000     THEN                                                         WTGSDR10
134100       MOVE     BLWESCHL-DNR           TO  HF-DBL-X               WTGSDR10
134200       COMPUTE  HF-COLD-DNR ROUNDED    =   HF-DBL                 WTGSDR10
134300     ELSE                                                         WTGSDR10
134400       MOVE     ZERO                   TO  HF-COLD-DNR            WTGSDR10
134500     END-IF                                                       WTGSDR10
134600                                                                  WTGSDR10
134700     MOVE       KC-TNAME-MDEP          TO  SST00-I-TNAME          WTGSDR10
134800     MOVE      'DEPOTNUMMER'           TO  SST00-I-ANAME          WTGSDR10
134900     MOVE       HF-COLD-DNR(1:)        TO  SST00-I-KEY            WTGSDR10
135000                                                                  WTGSDR10
135100     SET        SST00-ZUG-STDA-SE-00   TO  TRUE                   WTGSDR10
135200     PERFORM    AUFRUF-WCGSST00                                   WTGSDR10
135300                                                                  WTGSDR10
135400     IF         SST00-RC-OKAY                                     WTGSDR10
135500     THEN                                                         WTGSDR10
135600       SET      PDF-J                  TO  TRUE                   WTGSDR10
135700     END-IF                                                       WTGSDR10
135800                                                                  WTGSDR10
135900     .                                                            WTGSDR10
136000                                                                  WTGSDR10
136100 ERM-OB-PDF-BAT-END.                                              WTGSDR10
136200     EXIT.                                                        WTGSDR10
136300     EJECT                                                        WTGSDR10
136400*                                                                 WTGSDR10
136500***      INSTITUT ERMITTELN                                       WTGSDR10
136600*                                                                 WTGSDR10
136700     SKIP2                                                        WTGSDR10
136800 ERM-INST                                                         WTGSDR10
136900     SECTION.                                                     WTGSDR10
137000                                                                  WTGSDR10
137100     MOVE  MAND-ID OF WGP4INFO  TO  HF-INST                       WTGSDR10
137200                                                                  WTGSDR10
137300     .                                                            WTGSDR10
137400                                                                  WTGSDR10
137500 ERM-INST-END.                                                    WTGSDR10
137600     EXIT.                                                        WTGSDR10
137700     EJECT                                                        WTGSDR10
137800*                                                                 WTGSDR10
137900***      AUSGABEFILE ERMITTELN (HF-O-DDN) FÜR BATCH-VA            WTGSDR10
138000*                                                                 WTGSDR10
138100     SKIP2                                                        WTGSDR10
138200 ERM-FILE-BAT                                                     WTGSDR10
138300     SECTION.                                                     WTGSDR10
138400                                                                  WTGSDR10
138500     EVALUATE TRUE         ALSO  TRUE                             WTGSDR10
138600     WHEN     KUVERT-AUTO  ALSO  INST-00                          WTGSDR10
138700       MOVE  'AUS01'   TO  HF-O-DDN                               WTGSDR10
138800                                                                  WTGSDR10
138900     WHEN     KUVERT-AUTO  ALSO  INST-10                          WTGSDR10
139000       MOVE  'AUS02'   TO  HF-O-DDN                               WTGSDR10
139100                                                                  WTGSDR10
139200     WHEN     KUVERT-AUTO  ALSO  INST-01                          WTGSDR10
139300       MOVE  'AUS03'   TO  HF-O-DDN                               WTGSDR10
139400                                                                  WTGSDR10
139500     WHEN     KUVERT-AUTO  ALSO  INST-09                          WTGSDR10
139600       MOVE  'AUS04'   TO  HF-O-DDN                               WTGSDR10
139700                                                                  WTGSDR10
139800     WHEN     KUVERT-MAN   ALSO  INST-00                          WTGSDR10
139900       MOVE  'AUS05'   TO  HF-O-DDN                               WTGSDR10
140000                                                                  WTGSDR10
140100     WHEN     KUVERT-MAN   ALSO  INST-10                          WTGSDR10
140200       MOVE  'AUS06'   TO  HF-O-DDN                               WTGSDR10
140300                                                                  WTGSDR10
140400     WHEN     KUVERT-MAN   ALSO  INST-01                          WTGSDR10
140500       MOVE  'AUS07'   TO  HF-O-DDN                               WTGSDR10
140600                                                                  WTGSDR10
140700     WHEN     KUVERT-MAN   ALSO  INST-09                          WTGSDR10
140800       MOVE  'AUS08'   TO  HF-O-DDN                               WTGSDR10
140900                                                                  WTGSDR10
141000     WHEN     KUVERT-FAX   ALSO  INST-00                          WTGSDR10
141100       MOVE  'AUS09'   TO  HF-O-DDN                               WTGSDR10
141200                                                                  WTGSDR10
141300     WHEN     KUVERT-FAX   ALSO  INST-10                          WTGSDR10
141400       MOVE  'AUS10'   TO  HF-O-DDN                               WTGSDR10
141500                                                                  WTGSDR10
141600     WHEN     KUVERT-FAX   ALSO  INST-01                          WTGSDR10
141700       MOVE  'AUS11'   TO  HF-O-DDN                               WTGSDR10
141800                                                                  WTGSDR10
141900     WHEN     KUVERT-FAX   ALSO  INST-09                          WTGSDR10
142000       MOVE  'AUS12'   TO  HF-O-DDN                               WTGSDR10
142100                                                                  WTGSDR10
142200     WHEN     OTHER                                               WTGSDR10
142300       MOVE   SPACES   TO  HF-O-DDN                               WTGSDR10
142400     END-EVALUATE                                                 WTGSDR10
142500                                                                  WTGSDR10
142600**** SICHERN FÜR AUSGABE:                                         WTGSDR10
142700     MOVE     HF-DDN   TO  HF-SDR-FILE                            WTGSDR10
142800                                                                  WTGSDR10
142900     .                                                            WTGSDR10
143000                                                                  WTGSDR10
143100 ERM-FILE-BAT-END.                                                WTGSDR10
143200     EXIT.                                                        WTGSDR10
143300     EJECT                                                        WTGSDR10
143400*                                                                 WTGSDR10
143500***      AUSGABEFILE ERMITTELN (HF-O-DDN) FÜR ONLINE-VA           WTGSDR10
143600*                                                                 WTGSDR10
143700     SKIP2                                                        WTGSDR10
143800 ERM-FILE-ONL                                                     WTGSDR10
143900     SECTION.                                                     WTGSDR10
144000                                                                  WTGSDR10
144100     EVALUATE TRUE                                                WTGSDR10
144200     WHEN     KUVERT-AUTO                                         WTGSDR10
144300       MOVE  'AUS01'   TO  HF-O-DDN                               WTGSDR10
144400                                                                  WTGSDR10
144500     WHEN     KUVERT-MAN                                          WTGSDR10
144600       MOVE  'AUS05'   TO  HF-O-DDN                               WTGSDR10
144700                                                                  WTGSDR10
144800     WHEN     OTHER                                               WTGSDR10
144900       MOVE   SPACES   TO  HF-O-DDN                               WTGSDR10
145000     END-EVALUATE                                                 WTGSDR10
145100                                                                  WTGSDR10
145200     .                                                            WTGSDR10
145300                                                                  WTGSDR10
145400 ERM-FILE-ONL-END.                                                WTGSDR10
145500     EXIT.                                                        WTGSDR10
145600     EJECT                                                        WTGSDR10
145700*                                                                 WTGSDR10
145800***      GGF. VA-GRUPPE KORRIGIEREN                               WTGSDR10
145900*                                                                 WTGSDR10
146000     SKIP2                                                        WTGSDR10
146100 KORRIGIEREN-GRUPPE                                               WTGSDR10
146200     SECTION.                                                     WTGSDR10
146300                                                                  WTGSDR10
146400     EVALUATE TRUE                                                WTGSDR10
146500     WHEN     HF-VERS                     = 'X7'                  WTGSDR10
146600     AND      MAND-ID       OF  WGP4INFO  = 'PSK'                 WTGSDR10
146700     AND      BELEGBERICHT  OF  WGP4INFO  = 'BEL'                 WTGSDR10
146800       MOVE  'KGL'          TO  HF-GRUPPE-3                       WTGSDR10
146900                                                                  WTGSDR10
147000     WHEN     OTHER                                               WTGSDR10
147100       MOVE   TVGRU(TV-I)   TO  HF-GRUPPE-3                       WTGSDR10
147200     END-EVALUATE                                                 WTGSDR10
147300                                                                  WTGSDR10
147400     .                                                            WTGSDR10
147500                                                                  WTGSDR10
147600 KORRIGIEREN-GRUPPE-END.                                          WTGSDR10
147700     EXIT.                                                        WTGSDR10
147800     EJECT                                                        WTGSDR10
147900*                                                                 WTGSDR10
148000***      GGF. PLZ KORRIGIEREN                                     WTGSDR10
148100*                                                                 WTGSDR10
148200     SKIP2                                                        WTGSDR10
148300 KORRIGIEREN-PLZ                                                  WTGSDR10
148400     SECTION.                                                     WTGSDR10
148500                                                                  WTGSDR10
148600     EVALUATE HF-VERS                                             WTGSDR10
148700     WHEN    '43'     MOVE  'RE  '               TO  HF-PLZ       WTGSDR10
148800     WHEN    '44'     MOVE  'KP  '               TO  HF-PLZ       WTGSDR10
148900     WHEN    '45'     MOVE  'MVSS'               TO  HF-PLZ       WTGSDR10
149000     WHEN    '48'     MOVE  'TAW '               TO  HF-PLZ       WTGSDR10
149100     WHEN    'X8'     MOVE   SPACES              TO  HF-PLZ       WTGSDR10
149200     END-EVALUATE                                                 WTGSDR10
149300                                                                  WTGSDR10
149400     EVALUATE HF-PLZ  ALSO   MAND-ID OF WGP4INFO                  WTGSDR10
149500     WHEN    '1916'   ALSO  'PSK'   MOVE '036'   TO  HF-PLZ       WTGSDR10
149600     WHEN    '1911'   ALSO  'PSK'   MOVE '037'   TO  HF-PLZ       WTGSDR10
149700     WHEN    '1921'   ALSO  'PSK'   MOVE '040'   TO  HF-PLZ       WTGSDR10
149800     WHEN    '1915'   ALSO  'PSK'   MOVE '041'   TO  HF-PLZ       WTGSDR10
149900     WHEN    '1913'   ALSO  'PSK'   MOVE '044'   TO  HF-PLZ       WTGSDR10
150000     WHEN    '1907'   ALSO  'PSK'   MOVE '050'   TO  HF-PLZ       WTGSDR10
150100     WHEN    '1905'   ALSO  'PSK'   MOVE '054'   TO  HF-PLZ       WTGSDR10
150200     WHEN    '1914'   ALSO  'PSK'   MOVE '069'   TO  HF-PLZ       WTGSDR10
150300     WHEN    '1912'   ALSO  'PSK'   MOVE '070'   TO  HF-PLZ       WTGSDR10
150400     WHEN    '1918'   ALSO  'PSK'   MOVE '071'   TO  HF-PLZ       WTGSDR10
150500     WHEN    '1815'   ALSO  'PSK'   MOVE '072'   TO  HF-PLZ       WTGSDR10
150600     WHEN    '1919'   ALSO  'PSK'   MOVE '100'   TO  HF-PLZ       WTGSDR10
150700     WHEN    '1909'   ALSO  'PSK'   MOVE '171'   TO  HF-PLZ       WTGSDR10
150800     WHEN    '1920'   ALSO  'PSK'   MOVE '274'   TO  HF-PLZ       WTGSDR10
150900     WHEN    '1930'   ALSO  'PSK'   MOVE '276'   TO  HF-PLZ       WTGSDR10
151000     WHEN    '1970'   ALSO  'PSK'   MOVE '381'   TO  HF-PLZ       WTGSDR10
151100     WHEN    '1940'   ALSO  'PSK'   MOVE '434'   TO  HF-PLZ       WTGSDR10
151200     WHEN    '1950'   ALSO  'PSK'   MOVE '570'   TO  HF-PLZ       WTGSDR10
151300     WHEN    '1960'   ALSO  'PSK'   MOVE '668'   TO  HF-PLZ       WTGSDR10
151400     WHEN    '1967'   ALSO  'PSK'   MOVE '712'   TO  HF-PLZ       WTGSDR10
151500     WHEN    '1980'   ALSO  'PSK'   MOVE '860'   TO  HF-PLZ       WTGSDR10
151600     WHEN    '1990'   ALSO  'PSK'   MOVE '963'   TO  HF-PLZ       WTGSDR10
151700                                                                  WTGSDR10
151800     WHEN     SPACES  ALSO  'PSK'   MOVE 'TAKP'  TO  HF-PLZ       WTGSDR10
151900     WHEN     SPACES  ALSO   ANY,                                 WTGSDR10
152000     WHEN    '001'    ALSO   ANY    MOVE 'TAW'   TO  HF-PLZ       WTGSDR10
152100     END-EVALUATE                                                 WTGSDR10
152200                                                                  WTGSDR10
152300     .                                                            WTGSDR10
152400                                                                  WTGSDR10
152500 KORRIGIEREN-PLZ-END.                                             WTGSDR10
152600     EXIT.                                                        WTGSDR10
152700     EJECT                                                        WTGSDR10
152800**** ************************************************************ WTGSDR10
152900***      ROUTINEN ZU "AUSGEBEN-CURSOR-DATEN"                      WTGSDR10
153000**** ************************************************************ WTGSDR10
153100     SKIP2                                                        WTGSDR10
153200*                                                                 WTGSDR10
153300***      UMSCHLÜSSELN GRUPPE IN 2-STELLIGEN WERT                  WTGSDR10
153400*                                                                 WTGSDR10
153500     SKIP2                                                        WTGSDR10
153600 UMSCHLUESSELN-GRUPPE                                             WTGSDR10
153700     SECTION.                                                     WTGSDR10
153800                                                                  WTGSDR10
153900     EVALUATE  HF-GRUPPE-3                                        WTGSDR10
154000     WHEN     'ERR'   MOVE  :ERR:   TO  HF-GRUPPE-2               WTGSDR10
154100     WHEN     'KST'   MOVE  :KST:   TO  HF-GRUPPE-2               WTGSDR10
154200     WHEN     'NKV'   MOVE  :NKV:   TO  HF-GRUPPE-2               WTGSDR10
154300     WHEN     'PST'   MOVE  :PST:   TO  HF-GRUPPE-2               WTGSDR10
154400     WHEN     'EUR'   MOVE  :EUR:   TO  HF-GRUPPE-2               WTGSDR10
154500     WHEN     'UPT'   MOVE  :UPT:   TO  HF-GRUPPE-2               WTGSDR10
154600     WHEN     'SON'   MOVE  :SON:   TO  HF-GRUPPE-2               WTGSDR10
154700     WHEN     'EXP'   MOVE  :EXP:   TO  HF-GRUPPE-2               WTGSDR10
154800     WHEN     'KGL'   MOVE  :KGL:   TO  HF-GRUPPE-2               WTGSDR10
154900     WHEN     'NGK'   MOVE  :NGK:   TO  HF-GRUPPE-2               WTGSDR10
155000     WHEN      OTHER  MOVE  SPACES  TO  HF-GRUPPE-2               WTGSDR10
155100     END-EVALUATE                                                 WTGSDR10
155200                                                                  WTGSDR10
155300     .                                                            WTGSDR10
155400                                                                  WTGSDR10
155500 UMSCHLUESSELN-GRUPPE-END.                                        WTGSDR10
155600     EXIT.                                                        WTGSDR10
155700     EJECT                                                        WTGSDR10
155800*                                                                 WTGSDR10
155900***      ERSTELLEN SUROGAT AUS ADRESSE1-ADRESSE6                  WTGSDR10
156000*                                                                 WTGSDR10
156100     SKIP2                                                        WTGSDR10
156200 ERSTELLEN-ADRESSSUROGAT                                          WTGSDR10
156300     SECTION.                                                     WTGSDR10
156400                                                                  WTGSDR10
156500     MOVE      ADRESSE1             TO  HF-ADR1                   WTGSDR10
156600     MOVE      ADRESSE2             TO  HF-ADR2                   WTGSDR10
156700     MOVE      ADRESSE3             TO  HF-ADR3                   WTGSDR10
156800     MOVE      ADRESSE4             TO  HF-ADR4                   WTGSDR10
156900     MOVE      ADRESSE5             TO  HF-ADR5                   WTGSDR10
157000     MOVE      ADRESSE6             TO  HF-ADR6                   WTGSDR10
157100                                                                  WTGSDR10
157200     SET       HF-KEY               TO  ADDRESS OF HF-ADR         WTGSDR10
157300     MOVE      210                  TO  HF-LEN                    WTGSDR10
157400     MOVE      ZERO                 TO  HF-INITVAL                WTGSDR10
157500                                        HF-HASH                   WTGSDR10
157600                                                                  WTGSDR10
157700     PERFORM   AUFRUF-DCHASH64                                    WTGSDR10
157800                                                                  WTGSDR10
157900     MOVE      HF-HASH-CHAR         TO  SDR10-ADRESSE             WTGSDR10
158000                                                                  WTGSDR10
158100     .                                                            WTGSDR10
158200                                                                  WTGSDR10
158300 ERSTELLEN-ADRESSSUROGAT-END.                                     WTGSDR10
158400     EXIT.                                                        WTGSDR10
158500     EJECT                                                        WTGSDR10
158600*                                                                 WTGSDR10
158700***      AUFBEREITEN SPRACHE                                      WTGSDR10
158800*                                                                 WTGSDR10
158900     SKIP2                                                        WTGSDR10
159000 AUFBEREITEN-SPRACHE                                              WTGSDR10
159100     SECTION.                                                     WTGSDR10
159200                                                                  WTGSDR10
159300     MOVE       SPRACHE OF WGP4RADR  TO  HF-SPRACHE               WTGSDR10
159400                                                                  WTGSDR10
159500     IF         NOT SPRACHE-OKAY                                  WTGSDR10
159600     THEN                                                         WTGSDR10
159700       MOVE     'D'                  TO  HF-SPRACHE               WTGSDR10
159800       PERFORM  ERR-SPRACHE                                       WTGSDR10
159900     END-IF                                                       WTGSDR10
160000                                                                  WTGSDR10
160100     .                                                            WTGSDR10
160200                                                                  WTGSDR10
160300 AUFBEREITEN-SPRACHE-END.                                         WTGSDR10
160400     EXIT.                                                        WTGSDR10
160500     EJECT                                                        WTGSDR10
160600*                                                                 WTGSDR10
160700***      AUSGEBEN STEUERDATEN FÜR ARCHIVIERUNG 'COLD'             WTGSDR10
160800***      WIRD VOR DEM 1. SATZ DES JEW. DRUCKS AUSGEGEBEN.         WTGSDR10
160900***      REIHF., STRUKTNR.:=0; DETAILDAT:=COLD-STEUERDATEN;       WTGSDR10
161000***      RESTLICHE FELDER UNVERÄNDERT                             WTGSDR10
161100*                                                                 WTGSDR10
161200     SKIP2                                                        WTGSDR10
161300*                                                                 WTGSDR10
161400***      Ausgeben Header-Satz                                     WTGSDR10
161500***      AUSGEBEN DATEN FÜR ARCHIVIERUNG 'COLD'                   WTGSDR10
161600*                                                                 WTGSDR10
161700     SKIP2                                                        WTGSDR10
161800 CHK-AUSGEBEN-COLD                                                WTGSDR10
161900     SECTION.                                                     WTGSDR10
162000                                                                  WTGSDR10
162100     IF         COLD-J                                            WTGSDR10
162200     THEN                                                         WTGSDR10
162300       PERFORM  BEF-COLD-SATZ                                     WTGSDR10
162400                                                                  WTGSDR10
162500       MOVE     HF-COLD-DNR             TO  SDR10-DNR             WTGSDR10
162600       MOVE     ZERO                    TO  SDR10-REIHENFOLGE     WTGSDR10
162700       MOVE     ZERO                    TO  SDR10-STRUKTNR        WTGSDR10
162800                                                                  WTGSDR10
162900       MOVE     HF-COLD-SATZ            TO  SDR10-DETAILDAT-TXT   WTGSDR10
163000       MOVE     LENGTH OF HF-COLD-SATZ  TO  SDR10-DETAILDAT-LNG   WTGSDR10
163100*                                                                 WTGSDR10
163200***  Bei Batch und Belegunterdrückung:                            WTGSDR10
163300*        Ausgabe nach AUS17 bis AUS20                             WTGSDR10
163400                                                                  WTGSDR10
163500       SET ELBE-N TO TRUE                                         WTGSDR10
163600                                                                  WTGSDR10
163700       IF  K01RPID = SPACES                                       WTGSDR10
163800       THEN                                                       WTGSDR10
163900         PERFORM    PRUEFEN-BEUN                                  WTGSDR10
164000                                                                  WTGSDR10
164100         IF         BEUN-J                                        WTGSDR10
164200         THEN                                                     WTGSDR10
164300           PERFORM  PRUEFEN-BEUN-AUSN                             WTGSDR10
164400                                                                  WTGSDR10
164500           IF       BEUN-J                                        WTGSDR10
164600           THEN                                                   WTGSDR10
164700             SET    ELBE-J              TO TRUE                   WTGSDR10
164800           END-IF                                                 WTGSDR10
164900         END-IF                                                   WTGSDR10
165000                                                                  WTGSDR10
165100                                                                  WTGSDR10
165200       END-IF                                                     WTGSDR10
165300                                                                  WTGSDR10
165400*                                                                 WTGSDR10
165500***  Bei Batch und ZUSVB "ohne Belegversand":                     WTGSDR10
165600*        Ausgabe nach AUS17 bis AUS20                             WTGSDR10
165700                                                                  WTGSDR10
165800       IF   K01RPID = SPACES                                      WTGSDR10
165900       AND  ELBE-N                                                WTGSDR10
166000       AND (HF-INST             = 'EASYBANK'                      WTGSDR10
166100            OR                                                    WTGSDR10
166200            (UEBERGEORDNETERBEL = 'ABRE' OR 'ASPL' OR             WTGSDR10
166300                                  'VAAB' OR 'STRO')               WTGSDR10
166400           )                                                      WTGSDR10
166500       THEN                                                       WTGSDR10
166600         PERFORM    PRUEFEN-ELBE                                  WTGSDR10
166700       END-IF                                                     WTGSDR10
166800                                                                  WTGSDR10
166900       IF  ELBE-J                                                 WTGSDR10
167000       THEN                                                       WTGSDR10
167100         EVALUATE TRUE                                            WTGSDR10
167200           WHEN   INST-00                                         WTGSDR10
167300             MOVE 'AUS17' TO HF-O-DDN                             WTGSDR10
167400           WHEN   INST-10                                         WTGSDR10
167500             MOVE 'AUS18' TO HF-O-DDN                             WTGSDR10
167600           WHEN   INST-01                                         WTGSDR10
167700             MOVE 'AUS19' TO HF-O-DDN                             WTGSDR10
167800           WHEN   INST-09                                         WTGSDR10
167900             MOVE 'AUS20' TO HF-O-DDN                             WTGSDR10
168000           WHEN   OTHER                                           WTGSDR10
168100             MOVE SPACES  TO HF-O-DDN                             WTGSDR10
168200         END-EVALUATE                                             WTGSDR10
168300         MOVE     HF-DDN  TO SDR10-FILE                           WTGSDR10
168400       END-IF                                                     WTGSDR10
168500*                                                                 WTGSDR10
168600*** STRO-Belege Easybank generell auf AUS20 ausgeben              WTGSDR10
168700*                                                                 WTGSDR10
168800       IF  K01RPID = SPACES                                       WTGSDR10
168900       AND UEBERGEORDNETERBEL = 'STRO'                            WTGSDR10
169000       AND INST-09                                                WTGSDR10
169100       THEN                                                       WTGSDR10
169200         SET   ELBE-J TO TRUE                                     WTGSDR10
169300         MOVE 'AUS20' TO HF-O-DDN                                 WTGSDR10
169400         MOVE  HF-DDN TO SDR10-FILE                               WTGSDR10
169500       END-IF                                                     WTGSDR10
169600                                                                  WTGSDR10
169700       IF       PDF-J                                             WTGSDR10
169800       THEN                                                       WTGSDR10
169900         PERFORM  WRITE-FILE-PDF                                  WTGSDR10
170000         IF       KUVERT-FAX                                      WTGSDR10
170100         THEN                                                     WTGSDR10
170200            PERFORM  WRITE-AUS0X                                  WTGSDR10
170300         END-IF                                                   WTGSDR10
170400       ELSE                                                       WTGSDR10
170500         PERFORM  WRITE-AUS0X                                     WTGSDR10
170600       END-IF                                                     WTGSDR10
170700*.MC.S @DEM-919/20.09.2018                                        WTGSDR10
170800       IF         SDR10-STRUKTNR       =  ZERO                    WTGSDR10
170900       THEN                                                       WTGSDR10
171000         PERFORM  CHECK-PARAM-TEXTBLOCK                           WTGSDR10
171100       END-IF                                                     WTGSDR10
171200*.MC.E @DEM-919/20.09.2018                                        WTGSDR10
171300                                                                  WTGSDR10
171400       SET      COLD-N                  TO  TRUE                  WTGSDR10
171500     END-IF                                                       WTGSDR10
171600                                                                  WTGSDR10
171700     .                                                            WTGSDR10
171800                                                                  WTGSDR10
171900 CHK-AUSGEBEN-COLD-END.                                           WTGSDR10
172000     EXIT.                                                        WTGSDR10
172100     EJECT                                                        WTGSDR10
172200*                                                                 WTGSDR10
172300***      BEFÜLLEN STEUERDATEN FÜR ARCHIVIERUNG 'COLD'             WTGSDR10
172400*                                                                 WTGSDR10
172500     SKIP2                                                        WTGSDR10
172600 BEF-COLD-SATZ                                                    WTGSDR10
172700     SECTION.                                                     WTGSDR10
172800                                                                  WTGSDR10
172900     MOVE       REPORT-ID OF WGP4INFO  TO  HF-COLD-RID            WTGSDR10
173000     MOVE       BELEGTYP               TO  HF-COLD-BTYP           WTGSDR10
173100                                                                  WTGSDR10
173200**** BEI COLD BLEIBT DER BELEGTYP WIE IM GEOS:                    WTGSDR10
173300     IF         HF-COLD-BTYP           =  'ASPL'                  WTGSDR10
173400     THEN                                                         WTGSDR10
173500       MOVE    'ASP'                   TO  HF-COLD-BTYP           WTGSDR10
173600     END-IF                                                       WTGSDR10
173700                                                                  WTGSDR10
173800     IF         HF-COLD-BTYP           =  'FABE'                  WTGSDR10
173900     THEN                                                         WTGSDR10
174000       MOVE    'FAB'                   TO  HF-COLD-BTYP           WTGSDR10
174100     END-IF                                                       WTGSDR10
174200                                                                  WTGSDR10
174300     IF         BLWESCHL-DNR-I         =  'V'                     WTGSDR10
174400     THEN                                                         WTGSDR10
174500       MOVE     BLWESCHL-DNR           TO  HF-DBL-X               WTGSDR10
174600       COMPUTE  HF-COLD-DNR ROUNDED    =   HF-DBL                 WTGSDR10
174700     ELSE                                                         WTGSDR10
174800       MOVE     ZERO                   TO  HF-COLD-DNR            WTGSDR10
174900     END-IF                                                       WTGSDR10
175000                                                                  WTGSDR10
175100     EVALUATE   TRUE                                              WTGSDR10
175200     WHEN       INST-00  MOVE '00'     TO  HF-COLD-INST           WTGSDR10
175300     WHEN       INST-10  MOVE '10'     TO  HF-COLD-INST           WTGSDR10
175400     WHEN       INST-01  MOVE '01'     TO  HF-COLD-INST           WTGSDR10
175500     WHEN       INST-09  MOVE '09'     TO  HF-COLD-INST           WTGSDR10
175600     WHEN       OTHER    MOVE  SPACES  TO  HF-COLD-INST           WTGSDR10
175700     END-EVALUATE                                                 WTGSDR10
175800                                                                  WTGSDR10
175900     EVALUATE   TRUE                                              WTGSDR10
176000     WHEN       NOT (BLWESCHL-ORGC     =   SPACES OR LOW-VALUE)   WTGSDR10
176100       MOVE     BLWESCHL-ORGC          TO  HF-COLD-OE             WTGSDR10
176200                                                                  WTGSDR10
176300     WHEN       OTHER                                             WTGSDR10
176400       MOVE     HF-INST                TO MAND-ID OF WG4DEPOT     WTGSDR10
176500       MOVE     HF-COLD-DNR            TO NUMMER  OF WG4DEPOT     WTGSDR10
176600       PERFORM  SELECT-WG4DEPOT                                   WTGSDR10
176700                                                                  WTGSDR10
176800       IF       NOT SEL-WG4DEPOT-OK                               WTGSDR10
176900       AND      HF-INST = 'EASYBANK'                              WTGSDR10
177000       THEN                                                       WTGSDR10
177100         MOVE  '036'                   TO MAND-ID OF WG4DEPOT     WTGSDR10
177200         PERFORM  SELECT-WG4DEPOT                                 WTGSDR10
177300                                                                  WTGSDR10
177400         IF       SEL-WG4DEPOT-OK                                 WTGSDR10
177500         THEN                                                     WTGSDR10
177600           SET    DEPOT-036-J          TO TRUE                    WTGSDR10
177700         END-IF                                                   WTGSDR10
177800       END-IF                                                     WTGSDR10
177900                                                                  WTGSDR10
178000       IF       SEL-WG4DEPOT-OK                                   WTGSDR10
178100       THEN                                                       WTGSDR10
178200         MOVE   ORGEH-CODE OF WG4DEPOT TO HF-COLD-OE              WTGSDR10
178300       END-IF                                                     WTGSDR10
178400                                                                  WTGSDR10
178500     END-EVALUATE                                                 WTGSDR10
178600                                                                  WTGSDR10
178700     .                                                            WTGSDR10
178800                                                                  WTGSDR10
178900 BEF-COLD-SATZ-END.                                               WTGSDR10
179000     EXIT.                                                        WTGSDR10
179100     EJECT                                                        WTGSDR10
179200*                                                                 WTGSDR10
179300***      TABELLE BELEGUNTERDRÜCKUNGEN AUFBAUEN                    WTGSDR10
179400*                                                                 WTGSDR10
179500     SKIP2                                                        WTGSDR10
179600 AUFBAUEN-BEUN-TAB                                                WTGSDR10
179700     SECTION.                                                     WTGSDR10
179800                                                                  WTGSDR10
179900     PERFORM      OPEN-CUR-BEUN                                   WTGSDR10
180000                                                                  WTGSDR10
180100     PERFORM      FETCH-CUR-BEUN                                  WTGSDR10
180200                                                                  WTGSDR10
180300     IF           SQLCODE           =   ZERO                      WTGSDR10
180400     THEN                                                         WTGSDR10
180500       MOVE       STDA-KEY OF WGM4STDA  TO  STDA-KEY-ALT          WTGSDR10
180600     END-IF                                                       WTGSDR10
180700                                                                  WTGSDR10
180800     PERFORM      WITH TEST BEFORE                                WTGSDR10
180900     UNTIL        SQLCODE           =  +100                       WTGSDR10
181000                                                                  WTGSDR10
181100       EVALUATE   STDA-ANAME OF WGM4STDA                          WTGSDR10
181200         WHEN    'NAME'                                           WTGSDR10
181300           MOVE   STDA-VALUE OF WGM4STDA  TO  ZTBUNAME            WTGSDR10
181400         WHEN    'GESCHAEFTSFALL'                                 WTGSDR10
181500           MOVE   STDA-VALUE OF WGM4STDA  TO  ZTBUGESCHFALL       WTGSDR10
181600         WHEN    'GESCHAEFTSART'                                  WTGSDR10
181700           MOVE   STDA-VALUE OF WGM4STDA  TO  ZTBUGESCHART        WTGSDR10
181800         WHEN    'ISIN'                                           WTGSDR10
181900           MOVE   STDA-VALUE OF WGM4STDA  TO  ZTBUISIN            WTGSDR10
182000         WHEN    'MANDANT'                                        WTGSDR10
182100           MOVE   STDA-VALUE OF WGM4STDA  TO  ZTBUMAND            WTGSDR10
182200         WHEN    'BETRAG_VON'                                     WTGSDR10
182300           IF     STDA-VALUE OF WGM4STDA  =   SPACES              WTGSDR10
182400           THEN                                                   WTGSDR10
182500             MOVE -1,0E+20                TO  ZTBUBETRAGVON       WTGSDR10
182600           ELSE                                                   WTGSDR10
182700             MOVE STDA-VALUE OF WGM4STDA  TO  HF-01               WTGSDR10
182800             PERFORM    AUFRUF-DCNUMFLT                           WTGSDR10
182900             MOVE RF-01                   TO  ZTBUBETRAGVON       WTGSDR10
183000           END-IF                                                 WTGSDR10
183100         WHEN    'BETRAG_BIS'                                     WTGSDR10
183200           IF     STDA-VALUE OF WGM4STDA  =   SPACES              WTGSDR10
183300           THEN                                                   WTGSDR10
183400             MOVE +1,0E+20                TO  ZTBUBETRAGBIS       WTGSDR10
183500           ELSE                                                   WTGSDR10
183600             MOVE STDA-VALUE OF WGM4STDA  TO  HF-01               WTGSDR10
183700             PERFORM    AUFRUF-DCNUMFLT                           WTGSDR10
183800             MOVE RF-01                   TO  ZTBUBETRAGBIS       WTGSDR10
183900           END-IF                                                 WTGSDR10
184000         WHEN    'OE'                                             WTGSDR10
184100           MOVE   STDA-VALUE OF WGM4STDA  TO  ZTBUOE              WTGSDR10
184200         WHEN    'DEPOTNUMMER'                                    WTGSDR10
184300           IF     STDA-VALUE OF WGM4STDA  =   SPACES              WTGSDR10
184400           THEN                                                   WTGSDR10
184500             MOVE ZERO                    TO  ZTBUDEPOTNR         WTGSDR10
184600           ELSE                                                   WTGSDR10
184700             MOVE STDA-VALUE OF WGM4STDA  TO  HF-01               WTGSDR10
184800             PERFORM    AUFRUF-DCNUMFLT                           WTGSDR10
184900             MOVE RF-01                   TO  ZTBUDEPOTNR         WTGSDR10
185000           END-IF                                                 WTGSDR10
185100         WHEN    'KONTONUMMER'                                    WTGSDR10
185200           IF     STDA-VALUE OF WGM4STDA  =   SPACES              WTGSDR10
185300           THEN                                                   WTGSDR10
185400             MOVE ZERO                    TO  ZTBUKONTONR         WTGSDR10
185500           ELSE                                                   WTGSDR10
185600             MOVE STDA-VALUE OF WGM4STDA  TO  HF-01               WTGSDR10
185700             PERFORM    AUFRUF-DCNUMFLT                           WTGSDR10
185800             MOVE RF-01                   TO  ZTBUKONTONR         WTGSDR10
185900           END-IF                                                 WTGSDR10
186000         WHEN    'VERWAHRART'                                     WTGSDR10
186100           MOVE   STDA-VALUE OF WGM4STDA  TO  ZTBUVERWAHRART      WTGSDR10
186200         WHEN    'KURS'                                           WTGSDR10
186300           IF     STDA-VALUE OF WGM4STDA  =   SPACES              WTGSDR10
186400           THEN                                                   WTGSDR10
186500             MOVE -1,0E+20                TO  ZTBUKURS            WTGSDR10
186600           ELSE                                                   WTGSDR10
186700             MOVE STDA-VALUE OF WGM4STDA  TO  HF-01               WTGSDR10
186800             PERFORM    AUFRUF-DCNUMFLT                           WTGSDR10
186900             MOVE RF-01                   TO  ZTBUKURS            WTGSDR10
187000           END-IF                                                 WTGSDR10
187100         WHEN    'GILT_VON'                                       WTGSDR10
187200           MOVE   STDA-VALUE OF WGM4STDA  TO  ZTBUGILTVON         WTGSDR10
187300         WHEN    'GILT_BIS'                                       WTGSDR10
187400           MOVE   STDA-VALUE OF WGM4STDA  TO  ZTBUGILTBIS         WTGSDR10
187500         WHEN     OTHER                                           WTGSDR10
187600           CONTINUE                                               WTGSDR10
187700       END-EVALUATE                                               WTGSDR10
187800                                                                  WTGSDR10
187900       PERFORM    FETCH-CUR-BEUN                                  WTGSDR10
188000                                                                  WTGSDR10
188100       IF         STDA-KEY OF WGM4STDA     NOT=  STDA-KEY-ALT     WTGSDR10
188200       OR         SQLCODE                  =    +100              WTGSDR10
188300       THEN                                                       WTGSDR10
188400         IF      (ZTBUGILTVON              <=    DT-TS-DATUM      WTGSDR10
188500         OR       ZTBUGILTVON              =     SPACES)          WTGSDR10
188600         AND     (ZTBUGILTBIS              >=    DT-TS-DATUM      WTGSDR10
188700         OR       ZTBUGILTBIS              =     SPACES)          WTGSDR10
188800         THEN                                                     WTGSDR10
188900           ADD    1                        TO    TBU-ANZ          WTGSDR10
189000           MOVE   TAB-BU-ZWI               TO    TAB-BU(TBU-ANZ)  WTGSDR10
189100         END-IF                                                   WTGSDR10
189200         MOVE     STDA-KEY OF WGM4STDA     TO    STDA-KEY-ALT     WTGSDR10
189300         INITIALIZE  TAB-BU-ZWI                                   WTGSDR10
189400       END-IF                                                     WTGSDR10
189500                                                                  WTGSDR10
189600     END-PERFORM                                                  WTGSDR10
189700                                                                  WTGSDR10
189800     PERFORM      CLOSE-CUR-BEUN                                  WTGSDR10
189900                                                                  WTGSDR10
190000     .                                                            WTGSDR10
190100                                                                  WTGSDR10
190200 AUFBAUEN-BEUN-TAB-END.                                           WTGSDR10
190300     EXIT.                                                        WTGSDR10
190400     EJECT                                                        WTGSDR10
190500*                                                                 WTGSDR10
190600***      TABELLE BELEGUNTERDRÜCKUNGEN AUSNAHMEN AUFBAUEN          WTGSDR10
190700*                                                                 WTGSDR10
190800     SKIP2                                                        WTGSDR10
190900 AUFBAUEN-BEUN-AUSN-TAB                                           WTGSDR10
191000     SECTION.                                                     WTGSDR10
191100                                                                  WTGSDR10
191200     PERFORM      OPEN-CUR-BEUN-AUSN                              WTGSDR10
191300                                                                  WTGSDR10
191400     MOVE         ZERO                TO  TBUA-ANZ                WTGSDR10
191500                                                                  WTGSDR10
191600     PERFORM      FETCH-CUR-BEUN-AUSN                             WTGSDR10
191700                                                                  WTGSDR10
191800     PERFORM      WITH TEST BEFORE                                WTGSDR10
191900     UNTIL        SQLCODE             =  +100                     WTGSDR10
192000                                                                  WTGSDR10
192100       ADD        1                   TO  TBUA-ANZ                WTGSDR10
192200                                                                  WTGSDR10
192300       MOVE       HF-GESCHAEFTSFALL   TO  TBUAGESCHFALL (TBUA-ANZ)WTGSDR10
192400                                                                  WTGSDR10
192500       MOVE       HF-OE               TO  TBUAOE        (TBUA-ANZ)WTGSDR10
192600                                                                  WTGSDR10
192700       MOVE       HF-DEPOTNUMMER      TO  HF-01                   WTGSDR10
192800       PERFORM    AUFRUF-DCNUMFLT                                 WTGSDR10
192900       MOVE       RF-01               TO  TBUADEPOTNR   (TBUA-ANZ)WTGSDR10
193000                                                                  WTGSDR10
193100       PERFORM    FETCH-CUR-BEUN-AUSN                             WTGSDR10
193200                                                                  WTGSDR10
193300     END-PERFORM                                                  WTGSDR10
193400                                                                  WTGSDR10
193500     PERFORM      CLOSE-CUR-BEUN-AUSN                             WTGSDR10
193600                                                                  WTGSDR10
193700     .                                                            WTGSDR10
193800                                                                  WTGSDR10
193900 AUFBAUEN-BEUN-AUSN-TAB-END.                                      WTGSDR10
194000     EXIT.                                                        WTGSDR10
194100     EJECT                                                        WTGSDR10
194200*                                                                 WTGSDR10
194300***  PRÜFEN BELEGUNTERDRÜCKUNG                                    WTGSDR10
194400*                                                                 WTGSDR10
194500 PRUEFEN-BEUN                                                     WTGSDR10
194600     SECTION.                                                     WTGSDR10
194700                                                                  WTGSDR10
194800     MOVE        UEBERGEORDNETERBEL  TO HF-UEBERGEORDNETERBEL     WTGSDR10
194900     INITIALIZE  WGP4BEUN                                         WTGSDR10
195000     IF          WGP4BEUN-J                                       WTGSDR10
195100     THEN                                                         WTGSDR10
195200       PERFORM   SELECT-BEUN                                      WTGSDR10
195300     ELSE                                                         WTGSDR10
195400       MOVE      ZERO                TO SQLCODE                   WTGSDR10
195500     END-IF                                                       WTGSDR10
195600                                                                  WTGSDR10
195700     IF          SQLCODE             =  ZERO                      WTGSDR10
195800     THEN                                                         WTGSDR10
195900       SET       BEUN-N              TO TRUE                      WTGSDR10
196000       MOVE      HF-BEUN             TO HF-BEUN-X                 WTGSDR10
196100                                                                  WTGSDR10
196200       SET       TBU-I               TO 1                         WTGSDR10
196300       PERFORM   WITH TEST BEFORE                                 WTGSDR10
196400       UNTIL     TBU-I               >  TBU-ANZ                   WTGSDR10
196500       OR        BEUN-J                                           WTGSDR10
196600         EVALUATE  UEBERGEORDNETERBEL                             WTGSDR10
196700           WHEN   'ABRE'                                          WTGSDR10
196800             SET   BEUN-ABRE         TO TRUE                      WTGSDR10
196900           WHEN   'ASPL'                                          WTGSDR10
197000             SET   BEUN-ASPL         TO TRUE                      WTGSDR10
197100           WHEN   'VAAB'                                          WTGSDR10
197200             SET   BEUN-VAAB         TO TRUE                      WTGSDR10
197300           WHEN   'STRO'                                          WTGSDR10
197400             SET   BEUN-STRO         TO TRUE                      WTGSDR10
197500           WHEN    OTHER                                          WTGSDR10
197600*            ES WIRD KEINE PRÜFUNG DURCHGEFÜHRT                   WTGSDR10
197700             SET   BEUN-J            TO TRUE                      WTGSDR10
197800         END-EVALUATE                                             WTGSDR10
197900         MOVE    HF-BEUN             TO HF-BEUN-X                 WTGSDR10
198000         IF      TBUGESCHFALL(TBU-I) =  HF-UEBERGEORDNETERBEL     WTGSDR10
198100         OR      TBUGESCHFALL(TBU-I) =  BELEGTYP OF WGP4INFO      WTGSDR10
198200         THEN                                                     WTGSDR10
198300           SET     BEUN-FALL-J       TO TRUE                      WTGSDR10
198400           PERFORM PRUEFEN-BEUN-KRITERIEN                         WTGSDR10
198500         END-IF                                                   WTGSDR10
198600         SET     TBU-I               UP BY 1                      WTGSDR10
198700       END-PERFORM                                                WTGSDR10
198800     END-IF                                                       WTGSDR10
198900                                                                  WTGSDR10
199000     .                                                            WTGSDR10
199100                                                                  WTGSDR10
199200 PRUEFEN-BEUN-END.                                                WTGSDR10
199300     EXIT.                                                        WTGSDR10
199400     EJECT                                                        WTGSDR10
199500*                                                                 WTGSDR10
199600***  PRÜFEN BELEGUNTERDRÜCKUNG  EINZELNE KRITERIEN                WTGSDR10
199700*                                                                 WTGSDR10
199800 PRUEFEN-BEUN-KRITERIEN                                           WTGSDR10
199900     SECTION.                                                     WTGSDR10
200000                                                                  WTGSDR10
200100     IF    (TBUGESCHART  (TBU-I)  = GESCHAEFTSART OF WGP4BEUN     WTGSDR10
200200     OR     TBUGESCHART  (TBU-I)  = SPACES)                       WTGSDR10
200300     AND    BEUN-ART-N                                            WTGSDR10
200400     THEN                                                         WTGSDR10
200500       SET  BEUN-ART-J                TO TRUE                     WTGSDR10
200600     END-IF                                                       WTGSDR10
200700                                                                  WTGSDR10
200800     IF    (TBUISIN      (TBU-I)  = ISIN          OF WGP4BEUN     WTGSDR10
200900     OR     TBUISIN      (TBU-I)  = SPACES)                       WTGSDR10
201000     AND    BEUN-ISIN-N                                           WTGSDR10
201100     THEN                                                         WTGSDR10
201200       SET  BEUN-ISIN-J               TO TRUE                     WTGSDR10
201300     END-IF                                                       WTGSDR10
201400                                                                  WTGSDR10
201500     IF    (TBUMAND      (TBU-I)  = MAND-ID       OF WGP4INFO     WTGSDR10
201600     OR     TBUMAND      (TBU-I)  = SPACES)                       WTGSDR10
201700     AND    BEUN-MAND-N                                           WTGSDR10
201800     THEN                                                         WTGSDR10
201900       SET  BEUN-MAND-J               TO TRUE                     WTGSDR10
202000     END-IF                                                       WTGSDR10
202100                                                                  WTGSDR10
202200     IF    (BETRAG OF WGP4BEUN  >= TBUBETRAGVON(TBU-I)            WTGSDR10
202300     AND    BETRAG OF WGP4BEUN  <= TBUBETRAGBIS(TBU-I))           WTGSDR10
202400     AND    BEUN-BETRAG-N                                         WTGSDR10
202500     THEN                                                         WTGSDR10
202600       SET  BEUN-BETRAG-J             TO TRUE                     WTGSDR10
202700     END-IF                                                       WTGSDR10
202800                                                                  WTGSDR10
202900     IF    (TBUOE        (TBU-I)  = OE            OF WGP4BEUN     WTGSDR10
203000     OR     TBUOE        (TBU-I)  = SPACES)                       WTGSDR10
203100     AND    BEUN-OE-N                                             WTGSDR10
203200     THEN                                                         WTGSDR10
203300       SET  BEUN-OE-J                 TO TRUE                     WTGSDR10
203400     END-IF                                                       WTGSDR10
203500                                                                  WTGSDR10
203600     IF    (TBUDEPOTNR   (TBU-I)  = DEPOTNR       OF WGP4BEUN     WTGSDR10
203700     OR     TBUDEPOTNR   (TBU-I)  = ZERO)                         WTGSDR10
203800     AND    BEUN-DNR-N                                            WTGSDR10
203900     THEN                                                         WTGSDR10
204000       SET  BEUN-DNR-J                TO TRUE                     WTGSDR10
204100     END-IF                                                       WTGSDR10
204200                                                                  WTGSDR10
204300     IF    (TBUKONTONR   (TBU-I)  = KONTONR       OF WGP4BEUN     WTGSDR10
204400     OR     TBUKONTONR   (TBU-I)  = ZERO)                         WTGSDR10
204500     AND    BEUN-KNR-N                                            WTGSDR10
204600     THEN                                                         WTGSDR10
204700       SET  BEUN-KNR-J                TO TRUE                     WTGSDR10
204800     END-IF                                                       WTGSDR10
204900                                                                  WTGSDR10
205000     IF    (TBUVERWAHRART(TBU-I)  = VERWAHRART    OF WGP4BEUN     WTGSDR10
205100     OR     TBUVERWAHRART(TBU-I)  = SPACES)                       WTGSDR10
205200     AND    BEUN-VERW-N                                           WTGSDR10
205300     THEN                                                         WTGSDR10
205400       SET  BEUN-VERW-J               TO TRUE                     WTGSDR10
205500     END-IF                                                       WTGSDR10
205600                                                                  WTGSDR10
205700     IF    (TBUKURS      (TBU-I)  > KURS          OF WGP4BEUN     WTGSDR10
205800     OR     TBUKURS      (TBU-I)  = -1,0E+20)                     WTGSDR10
205900     AND    BEUN-KURS-N                                           WTGSDR10
206000     THEN                                                         WTGSDR10
206100       SET  BEUN-KURS-J               TO TRUE                     WTGSDR10
206200     END-IF                                                       WTGSDR10
206300                                                                  WTGSDR10
206400     MOVE   HF-BEUN-X                 TO HF-BEUN                  WTGSDR10
206500                                                                  WTGSDR10
206600     .                                                            WTGSDR10
206700                                                                  WTGSDR10
206800 PRUEFEN-BEUN-KRITERIEN-END.                                      WTGSDR10
206900     EXIT.                                                        WTGSDR10
207000     EJECT                                                        WTGSDR10
207100*                                                                 WTGSDR10
207200***      PRÜFEN, OB EINE AUSNAHME ZUR BELEGUNTERDRÜCKUNG VORHANDENWTGSDR10
207300*                                                                 WTGSDR10
207400     SKIP2                                                        WTGSDR10
207500 PRUEFEN-BEUN-AUSN                                                WTGSDR10
207600     SECTION.                                                     WTGSDR10
207700                                                                  WTGSDR10
207800     SET        BEUN-AUSN-N           TO TRUE                     WTGSDR10
207900     MOVE       HF-BEUN-AUSN          TO HF-BEUN-AUSN-X           WTGSDR10
208000                                                                  WTGSDR10
208100     SET        TBUA-I                TO 1                        WTGSDR10
208200     PERFORM    WITH TEST BEFORE                                  WTGSDR10
208300     UNTIL      TBUA-I                >  TBUA-ANZ                 WTGSDR10
208400     OR         BEUN-AUSN-J                                       WTGSDR10
208500                                                                  WTGSDR10
208600       SET      BEUN-AUSN-N           TO TRUE                     WTGSDR10
208700       MOVE     HF-BEUN-AUSN          TO HF-BEUN-AUSN-X           WTGSDR10
208800                                                                  WTGSDR10
208900       IF       TBUAGESCHFALL(TBUA-I) =  UEBERGEORDNETERBEL       WTGSDR10
209000       OR       TBUAGESCHFALL(TBUA-I) =  BELEGTYP                 WTGSDR10
209100       OR       TBUAGESCHFALL(TBUA-I) =  SPACES                   WTGSDR10
209200       THEN                                                       WTGSDR10
209300         SET    BEUN-AUSN-FALL-J      TO TRUE                     WTGSDR10
209400       END-IF                                                     WTGSDR10
209500                                                                  WTGSDR10
209600       IF       TBUAOE       (TBUA-I) =  OE          OF WGP4BEUN  WTGSDR10
209700       OR       TBUAOE       (TBUA-I) =  SPACES                   WTGSDR10
209800       THEN                                                       WTGSDR10
209900         SET    BEUN-AUSN-OE-J        TO TRUE                     WTGSDR10
210000       END-IF                                                     WTGSDR10
210100                                                                  WTGSDR10
210200       IF       TBUADEPOTNR  (TBUA-I) =  DEPOTNR     OF WGP4BEUN  WTGSDR10
210300       OR       TBUADEPOTNR  (TBUA-I) =  ZEROES                   WTGSDR10
210400       THEN                                                       WTGSDR10
210500         SET    BEUN-AUSN-DNR-J       TO TRUE                     WTGSDR10
210600       END-IF                                                     WTGSDR10
210700                                                                  WTGSDR10
210800       MOVE     HF-BEUN-AUSN-X        TO HF-BEUN-AUSN             WTGSDR10
210900                                                                  WTGSDR10
211000       SET      TBUA-I   UP BY 1                                  WTGSDR10
211100                                                                  WTGSDR10
211200     END-PERFORM                                                  WTGSDR10
211300                                                                  WTGSDR10
211400     IF         BEUN-AUSN-J                                       WTGSDR10
211500     THEN                                                         WTGSDR10
211600       SET      BEUN-N                TO TRUE                     WTGSDR10
211700     END-IF                                                       WTGSDR10
211800                                                                  WTGSDR10
211900     .                                                            WTGSDR10
212000                                                                  WTGSDR10
212100 PRUEFEN-BEUN-AUSN-END.                                           WTGSDR10
212200     EXIT.                                                        WTGSDR10
212300     EJECT                                                        WTGSDR10
212400*.MC.S @DEM-919/20.09.2018                                        WTGSDR10
212500*                                                                 WTGSDR10
212600***      CHECK IF THE DOCUMENT HAS PARAMETERIZED TEXTBLOCKS.      WTGSDR10
212700***      IF YES, THEN WRITE INTO NEW ISIS STRUCTURE 997.          WTGSDR10
212800*                                                                 WTGSDR10
212900     SKIP2                                                        WTGSDR10
213000 CHECK-PARAM-TEXTBLOCK                                            WTGSDR10
213100     SECTION.                                                     WTGSDR10
213200                                                                  WTGSDR10
213300     IF            SDR10-UGB           =  HF-TEXT-UGB             WTGSDR10
213400     THEN                                                         WTGSDR10
213500       IF          SW-PARAM-FOUND                                 WTGSDR10
213600       THEN                                                       WTGSDR10
213700         PERFORM   GET-SAVED-TEXTBLOCKS                           WTGSDR10
213800       END-IF                                                     WTGSDR10
213900     ELSE                                                         WTGSDR10
214000       INITIALIZE  PARM-ARRAY                                     WTGSDR10
214100                                                                  WTGSDR10
214200       PERFORM     GET-WGP1PARM-TEXTBLOCKS                        WTGSDR10
214300                                                                  WTGSDR10
214400       IF          SW-PARAM-FOUND                                 WTGSDR10
214500       THEN                                                       WTGSDR10
214600         PERFORM   GET-SAVED-TEXTBLOCKS                           WTGSDR10
214700       END-IF                                                     WTGSDR10
214800     END-IF                                                       WTGSDR10
214900                                                                  WTGSDR10
215000     MOVE          SDR10-UGB          TO  HF-TEXT-UGB             WTGSDR10
215100                                                                  WTGSDR10
215200     CONTINUE.                                                    WTGSDR10
215300                                                                  WTGSDR10
215400 CHECK-PARAM-TEXTBLOCK-END.                                       WTGSDR10
215500     EXIT.                                                        WTGSDR10
215600     EJECT                                                        WTGSDR10
215700*                                                                 WTGSDR10
215800***      GET TEXTBLOCKS FROM WGP1PARM TABLE.                      WTGSDR10
215900*                                                                 WTGSDR10
216000     SKIP2                                                        WTGSDR10
216100 GET-WGP1PARM-TEXTBLOCKS                                          WTGSDR10
216200     SECTION.                                                     WTGSDR10
216300                                                                  WTGSDR10
216400     SET        PARM-IDX              TO  1                       WTGSDR10
216500     SET        SW-PARAM-NOT-FOUND    TO  TRUE                    WTGSDR10
216600                                                                  WTGSDR10
216700     PERFORM    OPEN-CUR-PARM                                     WTGSDR10
216800                                                                  WTGSDR10
216900     PERFORM    FETCH-CUR-PARM                                    WTGSDR10
217000                                                                  WTGSDR10
217100     PERFORM    WITH TEST BEFORE                                  WTGSDR10
217200       UNTIL    SW-WGP1PARM-EOC-YES                               WTGSDR10
217300                                                                  WTGSDR10
217400       SET      SW-PARAM-FOUND        TO  TRUE                    WTGSDR10
217500                                                                  WTGSDR10
217600       MOVE     PARM-TEXTBLOCK-ID     TO  PARM-TEXT-ID(PARM-IDX)  WTGSDR10
217700       MOVE     PARM-TEXTBLOCK-LEN    TO  PARM-TEXT-LEN(PARM-IDX) WTGSDR10
217800       MOVE     PARM-TEXTBLOCK-TEXT   TO  PARM-TEXT-DET(PARM-IDX) WTGSDR10
217900                                                                  WTGSDR10
218000       SET      PARM-IDX           UP BY  1                       WTGSDR10
218100                                                                  WTGSDR10
218200       PERFORM  FETCH-CUR-PARM                                    WTGSDR10
218300                                                                  WTGSDR10
218400     END-PERFORM                                                  WTGSDR10
218500                                                                  WTGSDR10
218600     PERFORM    CLOSE-CUR-PARM                                    WTGSDR10
218700                                                                  WTGSDR10
218800     CONTINUE.                                                    WTGSDR10
218900                                                                  WTGSDR10
219000 GET-WGP1PARM-TEXTBLOCKS-END.                                     WTGSDR10
219100     EXIT.                                                        WTGSDR10
219200     EJECT                                                        WTGSDR10
219300*                                                                 WTGSDR10
219400***      OPEN CURSOR FOR PARAMETERIZED TEXTBLOCKS                 WTGSDR10
219500*                                                                 WTGSDR10
219600     SKIP2                                                        WTGSDR10
219700 OPEN-CUR-PARM                                                    WTGSDR10
219800     SECTION.                                                     WTGSDR10
219900                                                                  WTGSDR10
220000     INITIALIZE  DCL1PARM                                         WTGSDR10
220100                                                                  WTGSDR10
220200     SET          SW-WGP1PARM-EOC-NO  TO  TRUE                    WTGSDR10
220300                                                                  WTGSDR10
220400     MOVE         KC-OP-PARM          TO  DB2-ZUGRIFF             WTGSDR10
220500                                                                  WTGSDR10
220600     EVALUATE     TRUE                                            WTGSDR10
220700                                                                  WTGSDR10
220800       WHEN       INST-00                                         WTGSDR10
220900         MOVE     KC-0100             TO  PARM-INSTITUT           WTGSDR10
221000                                                                  WTGSDR10
221100       WHEN       INST-10                                         WTGSDR10
221200         MOVE     KC-0110             TO  PARM-INSTITUT           WTGSDR10
221300                                                                  WTGSDR10
221400       WHEN       INST-01                                         WTGSDR10
221500         MOVE     KC-0101             TO  PARM-INSTITUT           WTGSDR10
221600                                                                  WTGSDR10
221700       WHEN       INST-09                                         WTGSDR10
221800         MOVE     KC-0109             TO  PARM-INSTITUT           WTGSDR10
221900                                                                  WTGSDR10
222000     END-EVALUATE                                                 WTGSDR10
222100                                                                  WTGSDR10
222200     MOVE         SDR10-UGB           TO  PARM-GESHAEFTSFALL      WTGSDR10
222300                                                                  WTGSDR10
222400     EXEC SQL                                                     WTGSDR10
222500       OPEN       CUR-PARM                                        WTGSDR10
222600     END-EXEC                                                     WTGSDR10
222700                                                                  WTGSDR10
222800     EVALUATE     SQLCODE                                         WTGSDR10
222900                                                                  WTGSDR10
223000       WHEN       ZERO                                            WTGSDR10
223100         CONTINUE                                                 WTGSDR10
223200                                                                  WTGSDR10
223300       WHEN       OTHER                                           WTGSDR10
223400         PERFORM  MERRDB2                                         WTGSDR10
223500                                                                  WTGSDR10
223600         SET      DUMP-NOPRINT        TO  TRUE                    WTGSDR10
223700                                                                  WTGSDR10
223800         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR10
223900                                                                  WTGSDR10
224000     END-EVALUATE                                                 WTGSDR10
224100                                                                  WTGSDR10
224200     CONTINUE.                                                    WTGSDR10
224300                                                                  WTGSDR10
224400 OPEN-CUR-PARM-END.                                               WTGSDR10
224500     EXIT.                                                        WTGSDR10
224600     EJECT                                                        WTGSDR10
224700*                                                                 WTGSDR10
224800***      FETCH PARAMETERIZED TEXTBLOCKS FROM CUR-PARM             WTGSDR10
224900*                                                                 WTGSDR10
225000     SKIP2                                                        WTGSDR10
225100 FETCH-CUR-PARM                                                   WTGSDR10
225200     SECTION.                                                     WTGSDR10
225300                                                                  WTGSDR10
225400     MOVE         KC-FE-PARM          TO  DB2-ZUGRIFF             WTGSDR10
225500                                                                  WTGSDR10
225600     EXEC SQL                                                     WTGSDR10
225700       FETCH      CUR-PARM                                        WTGSDR10
225800         INTO    :PARM-TEXTBLOCK-ID                               WTGSDR10
225900                ,:PARM-TEXTBLOCK                                  WTGSDR10
226000     END-EXEC                                                     WTGSDR10
226100                                                                  WTGSDR10
226200     EVALUATE     SQLCODE                                         WTGSDR10
226300       WHEN       ZERO                                            WTGSDR10
226400         CONTINUE                                                 WTGSDR10
226500                                                                  WTGSDR10
226600       WHEN      +100                                             WTGSDR10
226700         SET      SW-WGP1PARM-EOC-YES TO  TRUE                    WTGSDR10
226800                                                                  WTGSDR10
226900       WHEN       OTHER                                           WTGSDR10
227000         PERFORM  MERRDB2                                         WTGSDR10
227100                                                                  WTGSDR10
227200         SET      DUMP-NOPRINT        TO  TRUE                    WTGSDR10
227300                                                                  WTGSDR10
227400         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR10
227500                                                                  WTGSDR10
227600     END-EVALUATE                                                 WTGSDR10
227700                                                                  WTGSDR10
227800     CONTINUE.                                                    WTGSDR10
227900                                                                  WTGSDR10
228000 FETCH-CUR-PARM-END.                                              WTGSDR10
228100     EXIT.                                                        WTGSDR10
228200     EJECT                                                        WTGSDR10
228300*                                                                 WTGSDR10
228400***      CLOSE CURSOR FOR PARAMETERIZED TEXTBLOCKS                WTGSDR10
228500*                                                                 WTGSDR10
228600     SKIP2                                                        WTGSDR10
228700 CLOSE-CUR-PARM                                                   WTGSDR10
228800     SECTION.                                                     WTGSDR10
228900                                                                  WTGSDR10
229000     MOVE         KC-CL-PARM    TO  DB2-ZUGRIFF                   WTGSDR10
229100                                                                  WTGSDR10
229200     EXEC SQL                                                     WTGSDR10
229300       CLOSE      CUR-PARM                                        WTGSDR10
229400     END-EXEC                                                     WTGSDR10
229500                                                                  WTGSDR10
229600     EVALUATE     SQLCODE                                         WTGSDR10
229700                                                                  WTGSDR10
229800       WHEN       ZERO                                            WTGSDR10
229900         CONTINUE                                                 WTGSDR10
230000                                                                  WTGSDR10
230100       WHEN       OTHER                                           WTGSDR10
230200         PERFORM  MERRDB2                                         WTGSDR10
230300                                                                  WTGSDR10
230400         SET      DUMP-NOPRINT  TO  TRUE                          WTGSDR10
230500                                                                  WTGSDR10
230600         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR10
230700                                                                  WTGSDR10
230800     END-EVALUATE                                                 WTGSDR10
230900                                                                  WTGSDR10
231000     CONTINUE.                                                    WTGSDR10
231100                                                                  WTGSDR10
231200 CLOSE-CUR-PARM-END.                                              WTGSDR10
231300     EXIT.                                                        WTGSDR10
231400     EJECT                                                        WTGSDR10
231500*                                                                 WTGSDR10
231600***      GET SAVED TEXTBLOCKS FROM INTERNAL TABLE AND WRITE       WTGSDR10
231700***      THEM INTO NEW ISIS-STRUCTURE 997.                        WTGSDR10
231800*                                                                 WTGSDR10
231900     SKIP2                                                        WTGSDR10
232000 GET-SAVED-TEXTBLOCKS                                             WTGSDR10
232100     SECTION.                                                     WTGSDR10
232200                                                                  WTGSDR10
232300     PERFORM  WITH TEST BEFORE                                    WTGSDR10
232400     VARYING  HF-PARM-IDX                                         WTGSDR10
232500        FROM  1                       BY  1                       WTGSDR10
232600       UNTIL  HF-PARM-IDX             >=  PARM-IDX                WTGSDR10
232700                                                                  WTGSDR10
232800       MOVE   KC-00997                TO  SDR10-STRUKTNR          WTGSDR10
232900       MOVE   SPACES                  TO  SDR10-DETAILDAT         WTGSDR10
233000       MOVE   KC-PARAM-TXTBLOCK                                   WTGSDR10
233100         TO   SDR10-DETAILDAT-TXT(1:30)                           WTGSDR10
233200       MOVE   KC-TRENN                                            WTGSDR10
233300         TO   SDR10-DETAILDAT-TXT(31:1)                           WTGSDR10
233400       MOVE   PARM-TEXT-ID(HF-PARM-IDX)                           WTGSDR10
233500         TO   SDR10-DETAILDAT-TXT(32:15)                          WTGSDR10
233600       MOVE   KC-TRENN                                            WTGSDR10
233700         TO   SDR10-DETAILDAT-TXT(47:1)                           WTGSDR10
233800                                                                  WTGSDR10
233900       MOVE   PARM-TEXT-DET(HF-PARM-IDX)                          WTGSDR10
234000             (1:PARM-TEXT-LEN(HF-PARM-IDX))                       WTGSDR10
234100                                      TO  HF-HASHTXT-TEMP         WTGSDR10
234200                                                                  WTGSDR10
234300       PERFORM  FORMAT-PARAM-TEXTBLOCK                            WTGSDR10
234400                                                                  WTGSDR10
234500     END-PERFORM                                                  WTGSDR10
234600                                                                  WTGSDR10
234700     CONTINUE.                                                    WTGSDR10
234800                                                                  WTGSDR10
234900 GET-SAVED-TEXTBLOCKS-END.                                        WTGSDR10
235000     EXIT.                                                        WTGSDR10
235100     EJECT                                                        WTGSDR10
235200*                                                                 WTGSDR10
235300***      FORMAT THE PARAMETERIZED TEXTBLOCKS.                     WTGSDR10
235400*                                                                 WTGSDR10
235500     SKIP2                                                        WTGSDR10
235600 FORMAT-PARAM-TEXTBLOCK                                           WTGSDR10
235700     SECTION.                                                     WTGSDR10
235800                                                                  WTGSDR10
235900* REMOVE LEADING HASH                                             WTGSDR10
236000     INITIALIZE  HF-LHASH-CTR                                     WTGSDR10
236100                 HF-PARM-TEXT-TEMP                                WTGSDR10
236200                                                                  WTGSDR10
236300     INSPECT   HF-HASHTXT-TEMP  TALLYING  HF-LHASH-CTR            WTGSDR10
236400         FOR   LEADING                    KC-HASH                 WTGSDR10
236500                                                                  WTGSDR10
236600     MOVE      HF-HASHTXT-TEMP(HF-LHASH-CTR+ 1:)                  WTGSDR10
236700                                      TO  HF-PARM-TEXT-TEMP       WTGSDR10
236800                                                                  WTGSDR10
236900* COMPUTE LENGTH OF HF-PARM-TEXT-TEMP                             WTGSDR10
237000     MOVE      ZEROES                 TO  HF-LSPACE-CTR           WTGSDR10
237100                                                                  WTGSDR10
237200     INSPECT   FUNCTION          REVERSE (HF-PARM-TEXT-TEMP)      WTGSDR10
237300     TALLYING  HF-LSPACE-CTR         FOR  LEADING SPACES          WTGSDR10
237400                                                                  WTGSDR10
237500     COMPUTE   HF-PARM-TEXT-LEN        =  LENGTH  OF              WTGSDR10
237600                                          HF-PARM-TEXT-TEMP       WTGSDR10
237700                                       -  HF-LSPACE-CTR           WTGSDR10
237800                                                                  WTGSDR10
237900* CHECK FOR '##' TO REFORMAT THE PARAMETERIZED TEXTBLOCK          WTGSDR10
238000     MOVE           ZEROES            TO  HF-PARM-TXT-CTR         WTGSDR10
238100                                          HF-TEXT-LENGTH          WTGSDR10
238200     MOVE           1                 TO  HF-PARM-TXT-REF         WTGSDR10
238300                                                                  WTGSDR10
238400     SET            SW-DHASH-N        TO  TRUE                    WTGSDR10
238500                                                                  WTGSDR10
238600     PERFORM        WITH TEST BEFORE                              WTGSDR10
238700     VARYING        HF-PARM-TXT-CTR                               WTGSDR10
238800     FROM           1                 BY  1                       WTGSDR10
238900     UNTIL          HF-PARM-TXT-CTR   >=  HF-PARM-TEXT-LEN        WTGSDR10
239000     OR             HF-PARM-TXT-CTR   >=  LENGTH  OF              WTGSDR10
239100                                          HF-PARM-TEXT-TEMP       WTGSDR10
239200                                                                  WTGSDR10
239300       ADD          1                 TO  HF-TEXT-LENGTH          WTGSDR10
239400                                                                  WTGSDR10
239500       IF           HF-PARM-TEXT-TEMP(HF-PARM-TXT-CTR:2)          WTGSDR10
239600                                       =  KC-DHASH                WTGSDR10
239700       THEN                                                       WTGSDR10
239800         IF         SW-DHASH-Y                                    WTGSDR10
239900         THEN                                                     WTGSDR10
240000           MOVE     SPACES            TO  SDR10-DETAILDAT-TXT(48:)WTGSDR10
240100           MOVE     KC-TRENN          TO  SDR10-DETAILDAT-TXT(48+ WTGSDR10
240200                               LENGTH OF  HF-PARM-TEXT-TEMP:1)    WTGSDR10
240300                                                                  WTGSDR10
240400           MOVE                LENGTH OF  HF-PARM-TEXT-TEMP       WTGSDR10
240500                                      TO  SDR10-DETAILDAT-LNG     WTGSDR10
240600                                                                  WTGSDR10
240700           PERFORM  WRITE-AUS0X                                   WTGSDR10
240800                                                                  WTGSDR10
240900           COMPUTE  HF-PARM-TXT-REF    =  HF-PARM-TXT-CTR + 2     WTGSDR10
241000                                                                  WTGSDR10
241100           MOVE     ZEROES            TO  HF-TEXT-LENGTH          WTGSDR10
241200                                                                  WTGSDR10
241300           ADD      1                 TO  HF-PARM-TXT-CTR         WTGSDR10
241400         ELSE                                                     WTGSDR10
241500           MOVE     SPACES            TO  SDR10-DETAILDAT-TXT(48:)WTGSDR10
241600           MOVE     HF-PARM-TEXT-TEMP(HF-PARM-TXT-REF             WTGSDR10
241700                                     :HF-TEXT-LENGTH - 1)         WTGSDR10
241800                                      TO  SDR10-DETAILDAT-TXT(48:)WTGSDR10
241900           MOVE     KC-TRENN          TO  SDR10-DETAILDAT-TXT(48+ WTGSDR10
242000                               LENGTH OF  HF-PARM-TEXT-TEMP:1)    WTGSDR10
242100                                                                  WTGSDR10
242200           MOVE                LENGTH OF  HF-PARM-TEXT-TEMP       WTGSDR10
242300                                      TO  SDR10-DETAILDAT-LNG     WTGSDR10
242400                                                                  WTGSDR10
242500           PERFORM  WRITE-AUS0X                                   WTGSDR10
242600                                                                  WTGSDR10
242700           COMPUTE  HF-PARM-TXT-REF    =  HF-PARM-TXT-CTR + 2     WTGSDR10
242800                                                                  WTGSDR10
242900           MOVE     ZEROES            TO  HF-TEXT-LENGTH          WTGSDR10
243000                                                                  WTGSDR10
243100           ADD      1                 TO  HF-PARM-TXT-CTR         WTGSDR10
243200                                                                  WTGSDR10
243300           SET      SW-DHASH-Y        TO  TRUE                    WTGSDR10
243400         END-IF                                                   WTGSDR10
243500       ELSE                                                       WTGSDR10
243600         SET        SW-DHASH-N        TO  TRUE                    WTGSDR10
243700       END-IF                                                     WTGSDR10
243800                                                                  WTGSDR10
243900     END-PERFORM                                                  WTGSDR10
244000                                                                  WTGSDR10
244100     MOVE           SPACES            TO  SDR10-DETAILDAT-TXT(48:)WTGSDR10
244200     MOVE           HF-PARM-TEXT-TEMP(HF-PARM-TXT-REF:)           WTGSDR10
244300                                      TO  SDR10-DETAILDAT-TXT(48:)WTGSDR10
244400     MOVE           KC-TRENN          TO  SDR10-DETAILDAT-TXT(48+ WTGSDR10
244500                               LENGTH OF  HF-PARM-TEXT-TEMP:1)    WTGSDR10
244600                                                                  WTGSDR10
244700     MOVE                      LENGTH OF  HF-PARM-TEXT-TEMP       WTGSDR10
244800                                      TO  SDR10-DETAILDAT-LNG     WTGSDR10
244900                                                                  WTGSDR10
245000     PERFORM        WRITE-AUS0X                                   WTGSDR10
245100                                                                  WTGSDR10
245200     CONTINUE.                                                    WTGSDR10
245300                                                                  WTGSDR10
245400 FORMAT-PARAM-TEXTBLOCK-END.                                      WTGSDR10
245500     EXIT.                                                        WTGSDR10
245600     EJECT                                                        WTGSDR10
245700*.MC.E @DEM-919/20.09.2018                                        WTGSDR10
245800                                                                  WTGSDR10
245900**** ************************************************************ WTGSDR10
246000****                                                              WTGSDR10
246100***      TECHNISCHE ROUTINEN                                      WTGSDR10
246200****                                                              WTGSDR10
246300**** ************************************************************ WTGSDR10
246400     SKIP2                                                        WTGSDR10
246500*                                                                 WTGSDR10
246600***      CURSOR LESEN: H01-B ODER H01-O, JE NACH VERARB.-ART      WTGSDR10
246700*                                                                 WTGSDR10
246800     SKIP2                                                        WTGSDR10
246900 READNEXT-CURSOR                                                  WTGSDR10
247000     SECTION.                                                     WTGSDR10
247100                                                                  WTGSDR10
247200     IF      CURSOR-FIRST                                         WTGSDR10
247300     THEN                                                         WTGSDR10
247400       IF    SDR10-ONLINE  PERFORM  OPEN-CUR-H01-O                WTGSDR10
247500       ELSE                PERFORM  OPEN-CUR-H01-B   END-IF       WTGSDR10
247600                                                                  WTGSDR10
247700       SET   CURSOR-NEXT   TO       TRUE                          WTGSDR10
247800     END-IF                                                       WTGSDR10
247900                                                                  WTGSDR10
248000     IF      SDR10-ONLINE  PERFORM  FETCH-CUR-H01-O               WTGSDR10
248100     ELSE                  PERFORM  FETCH-CUR-H01-B  END-IF       WTGSDR10
248200                                                                  WTGSDR10
248300     IF      CURSOR-NOK                                           WTGSDR10
248400     THEN                                                         WTGSDR10
248500       IF    SDR10-ONLINE  PERFORM  CLOSE-CUR-H01-O               WTGSDR10
248600       ELSE                PERFORM  CLOSE-CUR-H01-B  END-IF       WTGSDR10
248700     END-IF                                                       WTGSDR10
248800                                                                  WTGSDR10
248900     .                                                            WTGSDR10
249000                                                                  WTGSDR10
249100 READNEXT-CURSOR-END.                                             WTGSDR10
249200     EXIT.                                                        WTGSDR10
249300     EJECT                                                        WTGSDR10
249400*                                                                 WTGSDR10
249500***      VERSANDARTEN-TABELLE AUS STEUERTAB-DATEN AUFBAUEN        WTGSDR10
249600*                                                                 WTGSDR10
249700     SKIP2                                                        WTGSDR10
249800 AUFBAUEN-VERSANDARTEN-TAB                                        WTGSDR10
249900     SECTION.                                                     WTGSDR10
250000                                                                  WTGSDR10
250100     MOVE         ZERO              TO  TV-ANZ                    WTGSDR10
250200     MOVE         KC-TNAME-VERSAND  TO  SST00-I-TNAME             WTGSDR10
250300                                                                  WTGSDR10
250400     SET          STDA-01-FIRST     TO  TRUE                      WTGSDR10
250500     PERFORM      READNEXT-STDA-01                                WTGSDR10
250600                                                                  WTGSDR10
250700     PERFORM      WITH TEST     BEFORE                            WTGSDR10
250800     UNTIL        STDA-01-NOK                                     WTGSDR10
250900     OR           TV-ANZ > R-TV-MAX                               WTGSDR10
251000       MOVE       STDA-KEY OF WGMCSTDA TO  SST00-I-KEY            WTGSDR10
251100                                                                  WTGSDR10
251200       SET        STDA-00-FIRST     TO  TRUE                      WTGSDR10
251300       PERFORM    READNEXT-STDA-00                                WTGSDR10
251400                                                                  WTGSDR10
251500       ADD        1                 TO  TV-ANZ                    WTGSDR10
251600                                                                  WTGSDR10
251700       PERFORM    WITH TEST     BEFORE                            WTGSDR10
251800       UNTIL      STDA-00-NOK                                     WTGSDR10
251900         PERFORM  BEF-VERSANDARTEN-TAB                            WTGSDR10
252000         PERFORM  READNEXT-STDA-00                                WTGSDR10
252100       END-PERFORM                                                WTGSDR10
252200                                                                  WTGSDR10
252300       PERFORM    READNEXT-STDA-01                                WTGSDR10
252400                                                                  WTGSDR10
252500     END-PERFORM                                                  WTGSDR10
252600                                                                  WTGSDR10
252700     IF           TV-ANZ > R-TV-MAX                               WTGSDR10
252800     THEN                                                         WTGSDR10
252900       PERFORM    ERR-TV-ANZ                                      WTGSDR10
253000     END-IF                                                       WTGSDR10
253100                                                                  WTGSDR10
253200     .                                                            WTGSDR10
253300                                                                  WTGSDR10
253400 AUFBAUEN-VERSANDARTEN-TAB-END.                                   WTGSDR10
253500     EXIT.                                                        WTGSDR10
253600     EJECT                                                        WTGSDR10
253700*                                                                 WTGSDR10
253800***      VERSANDARTEN-TABELLE AUS STEUERTAB-DATEN BEFÜLLEN        WTGSDR10
253900*                                                                 WTGSDR10
254000     SKIP2                                                        WTGSDR10
254100 BEF-VERSANDARTEN-TAB                                             WTGSDR10
254200     SECTION.                                                     WTGSDR10
254300                                                                  WTGSDR10
254400     EVALUATE STDA-REIHENFOLGE OF WGMCSTDA                        WTGSDR10
254500     WHEN     1                                                   WTGSDR10
254600       MOVE   FUNCTION UPPER-CASE(STDA-VALUE OF  WGMCSTDA)        WTGSDR10
254700                                               TO  TVRSD (TV-ANZ) WTGSDR10
254800                                                                  WTGSDR10
254900     WHEN     2                                                   WTGSDR10
255000       MOVE   FUNCTION UPPER-CASE(STDA-VALUE OF WGMCSTDA)         WTGSDR10
255100                                               TO  TVSEG (TV-ANZ) WTGSDR10
255200                                                                  WTGSDR10
255300     WHEN     3                                                   WTGSDR10
255400       MOVE   FUNCTION UPPER-CASE(STDA-VALUE OF  WGMCSTDA)        WTGSDR10
255500                                               TO  TVGRU (TV-ANZ) WTGSDR10
255600                                                                  WTGSDR10
255700     WHEN     4                                                   WTGSDR10
255800       MOVE   FUNCTION UPPER-CASE(STDA-VALUE OF WGMCSTDA)         WTGSDR10
255900                                               TO  TVUPO (TV-ANZ) WTGSDR10
256000                                                                  WTGSDR10
256100     WHEN     5                                                   WTGSDR10
256200       MOVE   STDA-VALUE OF WGMCSTDA           TO  HF-TV-SEITE-X  WTGSDR10
256300       MOVE   HF-TV-SEITE                      TO  TVSMIN(TV-ANZ) WTGSDR10
256400                                                                  WTGSDR10
256500     WHEN     6                                                   WTGSDR10
256600       MOVE   STDA-VALUE OF WGMCSTDA           TO  HF-TV-SEITE-X  WTGSDR10
256700       MOVE   HF-TV-SEITE                      TO  TVSMAX(TV-ANZ) WTGSDR10
256800                                                                  WTGSDR10
256900     WHEN     OTHER                                               WTGSDR10
257000       CONTINUE                                                   WTGSDR10
257100     END-EVALUATE                                                 WTGSDR10
257200                                                                  WTGSDR10
257300     .                                                            WTGSDR10
257400                                                                  WTGSDR10
257500 BEF-VERSANDARTEN-TAB-END.                                        WTGSDR10
257600     EXIT.                                                        WTGSDR10
257700     EJECT                                                        WTGSDR10
257800*                                                                 WTGSDR10
257900***      VERSANDARTENTABELLE LESEN: DATEN ZU KEYS                 WTGSDR10
258000*                                                                 WTGSDR10
258100     SKIP2                                                        WTGSDR10
258200 READNEXT-STDA-00                                                 WTGSDR10
258300     SECTION.                                                     WTGSDR10
258400                                                                  WTGSDR10
258500     EVALUATE TRUE                                                WTGSDR10
258600     WHEN     STDA-00-FIRST                                       WTGSDR10
258700       SET    SST00-AUF-NORM        TO  TRUE                      WTGSDR10
258800       SET    STDA-00-NEXT          TO  TRUE                      WTGSDR10
258900                                                                  WTGSDR10
259000     WHEN     STDA-00-NEXT                                        WTGSDR10
259100       SET    SST00-AUF-FOLGE       TO  TRUE                      WTGSDR10
259200                                                                  WTGSDR10
259300     WHEN     STDA-00-END                                         WTGSDR10
259400       SET    SST00-AUF-ENDE        TO  TRUE                      WTGSDR10
259500                                                                  WTGSDR10
259600     WHEN     OTHER                 CONTINUE                      WTGSDR10
259700     END-EVALUATE                                                 WTGSDR10
259800                                                                  WTGSDR10
259900     SET      SST00-ZUG-STDA-FE-00  TO  TRUE                      WTGSDR10
260000     PERFORM  AUFRUF-WCGSST00                                     WTGSDR10
260100                                                                  WTGSDR10
260200     MOVE     SST00-RC              TO  STDA-00-STATUS            WTGSDR10
260300                                                                  WTGSDR10
260400     .                                                            WTGSDR10
260500                                                                  WTGSDR10
260600 READNEXT-STDA-00-END.                                            WTGSDR10
260700     EXIT.                                                        WTGSDR10
260800     EJECT                                                        WTGSDR10
260900*                                                                 WTGSDR10
261000***      VERSANDARTENTABELLE LESEN: NUR KEYS                      WTGSDR10
261100*                                                                 WTGSDR10
261200     SKIP2                                                        WTGSDR10
261300 READNEXT-STDA-01                                                 WTGSDR10
261400     SECTION.                                                     WTGSDR10
261500                                                                  WTGSDR10
261600     EVALUATE TRUE                                                WTGSDR10
261700     WHEN     STDA-01-FIRST                                       WTGSDR10
261800       SET    SST00-AUF-NORM        TO  TRUE                      WTGSDR10
261900       SET    STDA-01-NEXT          TO  TRUE                      WTGSDR10
262000                                                                  WTGSDR10
262100     WHEN     STDA-01-NEXT                                        WTGSDR10
262200       SET    SST00-AUF-FOLGE       TO  TRUE                      WTGSDR10
262300                                                                  WTGSDR10
262400     WHEN     STDA-01-END                                         WTGSDR10
262500       SET    SST00-AUF-ENDE        TO  TRUE                      WTGSDR10
262600                                                                  WTGSDR10
262700     WHEN     OTHER                 CONTINUE                      WTGSDR10
262800     END-EVALUATE                                                 WTGSDR10
262900                                                                  WTGSDR10
263000     SET      SST00-ZUG-STDA-FE-01  TO  TRUE                      WTGSDR10
263100     PERFORM  AUFRUF-WCGSST00                                     WTGSDR10
263200                                                                  WTGSDR10
263300     MOVE     SST00-RC              TO  STDA-01-STATUS            WTGSDR10
263400                                                                  WTGSDR10
263500     .                                                            WTGSDR10
263600                                                                  WTGSDR10
263700 READNEXT-STDA-01-END.                                            WTGSDR10
263800     EXIT.                                                        WTGSDR10
263900     EJECT                                                        WTGSDR10
264000*                                                                 WTGSDR10
264100***      AUSGABE ALS PDF:                                         WTGSDR10
264200***      AUSGABEFILE ERMITTELN (HF-O-DDN) UND SCHREIBEN           WTGSDR10
264300***      DA DIE AUSGABE ZUSÄTZLICH ERFOLGT: RESTORE DDN           WTGSDR10
264400*                                                                 WTGSDR10
264500     SKIP2                                                        WTGSDR10
264600 WRITE-FILE-PDF                                                   WTGSDR10
264700     SECTION.                                                     WTGSDR10
264800                                                                  WTGSDR10
264900**** SAVE:                                                        WTGSDR10
265000     MOVE     HF-O-DDN            TO  HF-O-DDN-SAVE               WTGSDR10
265100     MOVE     SDR10-FILE          TO  HF-SDR10-FILE-SAVE          WTGSDR10
265200                                                                  WTGSDR10
265300                                                                  WTGSDR10
265400**** ERM. FILENAME & WRITE:                                       WTGSDR10
265500     EVALUATE TRUE                                                WTGSDR10
265600     WHEN     INST-00                                             WTGSDR10
265700       MOVE  'AUS13'              TO  HF-O-DDN                    WTGSDR10
265800                                                                  WTGSDR10
265900     WHEN     INST-10                                             WTGSDR10
266000       MOVE  'AUS14'              TO  HF-O-DDN                    WTGSDR10
266100                                                                  WTGSDR10
266200     WHEN     INST-01                                             WTGSDR10
266300       MOVE  'AUS15'              TO  HF-O-DDN                    WTGSDR10
266400                                                                  WTGSDR10
266500     WHEN     INST-09                                             WTGSDR10
266600       MOVE  'AUS16'              TO  HF-O-DDN                    WTGSDR10
266700                                                                  WTGSDR10
266800     WHEN     OTHER                                               WTGSDR10
266900       MOVE   SPACES              TO  HF-O-DDN                    WTGSDR10
267000     END-EVALUATE                                                 WTGSDR10
267100                                                                  WTGSDR10
267200     MOVE     HF-DDN              TO  SDR10-FILE                  WTGSDR10
267300                                                                  WTGSDR10
267400     PERFORM  WRITE-AUS0X                                         WTGSDR10
267500                                                                  WTGSDR10
267600**** RESTORE:                                                     WTGSDR10
267700     MOVE     HF-O-DDN-SAVE       TO  HF-O-DDN                    WTGSDR10
267800     MOVE     HF-SDR10-FILE-SAVE  TO  SDR10-FILE                  WTGSDR10
267900                                                                  WTGSDR10
268000     .                                                            WTGSDR10
268100                                                                  WTGSDR10
268200 WRITE-FILE-PDF-END.                                              WTGSDR10
268300     EXIT.                                                        WTGSDR10
268400     EJECT                                                        WTGSDR10
268500*                                                                 WTGSDR10
268600***      STEUERKARTE VERARBEITEN                                  WTGSDR10
268700*                                                                 WTGSDR10
268800     SKIP2                                                        WTGSDR10
268900 STEUERKARTE-VERARBEITEN                                          WTGSDR10
269000     SECTION.                                                     WTGSDR10
269100                                                                  WTGSDR10
269200     SET            ERROR-OK        TO     TRUE                   WTGSDR10
269300     SET            K01-NOT-EXIST   TO     TRUE                   WTGSDR10
269400     MOVE           K01-STPROT      TO     MERRUEB                WTGSDR10
269500     PERFORM        MERRINFO                                      WTGSDR10
269600                                                                  WTGSDR10
269700                                                                  WTGSDR10
269800     PERFORM        READNEXT-KARTE                                WTGSDR10
269900                                                                  WTGSDR10
270000     PERFORM        WITH TEST       BEFORE                        WTGSDR10
270100     UNTIL          KARTE-NOK                                     WTGSDR10
270200                                                                  WTGSDR10
270300       MOVE         SPACES          TO     MERRUEB                WTGSDR10
270400       STRING      'STEUERKARTE='                                 WTGSDR10
270500                   '<', KBER01, '>'                               WTGSDR10
270600                    DELIMITED BY SIZE                             WTGSDR10
270700         INTO       MERRUEB                                       WTGSDR10
270800       PERFORM      MERRINFO                                      WTGSDR10
270900                                                                  WTGSDR10
271000       IF           K01PROG(1:1)    NOT = '*'                     WTGSDR10
271100       THEN                                                       WTGSDR10
271200         IF         K01-EXIST                                     WTGSDR10
271300         OR         K01-DUPLICATE                                 WTGSDR10
271400         THEN                                                     WTGSDR10
271500           SET      K01-DUPLICATE   TO     TRUE                   WTGSDR10
271600         ELSE                                                     WTGSDR10
271700           SET      K01-EXIST       TO     TRUE                   WTGSDR10
271800           PERFORM  STEUERKARTE-PRUEFEN                           WTGSDR10
271900           PERFORM  STEUERKARTE-UEBERNEHMEN                       WTGSDR10
272000         END-IF                                                   WTGSDR10
272100       END-IF                                                     WTGSDR10
272200                                                                  WTGSDR10
272300       PERFORM      READNEXT-KARTE                                WTGSDR10
272400                                                                  WTGSDR10
272500     END-PERFORM                                                  WTGSDR10
272600                                                                  WTGSDR10
272700                                                                  WTGSDR10
272800     IF             NOT K01-EXIST                                 WTGSDR10
272900     THEN                                                         WTGSDR10
273000       SET          ERROR-ERR       TO     TRUE                   WTGSDR10
273100       MOVE         K01-TEXT        TO     MERRUEB                WTGSDR10
273200       PERFORM      MERRINFO                                      WTGSDR10
273300     END-IF                                                       WTGSDR10
273400                                                                  WTGSDR10
273500     IF             ERROR-ERR                                     WTGSDR10
273600     THEN                                                         WTGSDR10
273700       SET          DUMP-NOPRINT    TO     TRUE                   WTGSDR10
273800       PERFORM      PROGRAMM-ABBRUCH                              WTGSDR10
273900     END-IF                                                       WTGSDR10
274000                                                                  WTGSDR10
274100     .                                                            WTGSDR10
274200                                                                  WTGSDR10
274300 STEUERKARTE-VERARBEITEN-END.                                     WTGSDR10
274400     EXIT.                                                        WTGSDR10
274500     EJECT                                                        WTGSDR10
274600*                                                                 WTGSDR10
274700***      STEUERKARTE PRÜFEN                                       WTGSDR10
274800*                                                                 WTGSDR10
274900     SKIP2                                                        WTGSDR10
275000 STEUERKARTE-PRUEFEN                                              WTGSDR10
275100     SECTION.                                                     WTGSDR10
275200                                                                  WTGSDR10
275300     SET          K01-PRUE-OKAY       TO     TRUE                 WTGSDR10
275400                                                                  WTGSDR10
275500                                                                  WTGSDR10
275600     IF           K01PROG             NOT =  PROGNAME             WTGSDR10
275700     THEN                                                         WTGSDR10
275800       SET        K01-PRUE-ERR        TO     TRUE                 WTGSDR10
275900       SET        ERROR-ERR           TO     TRUE                 WTGSDR10
276000       MOVE       SPACES              TO     MERRUEB              WTGSDR10
276100       STRING    'ABEND: PROGRAMMIDENTIFIKATION FEHLERHAFT'       WTGSDR10
276200                 ' - <', K01PROG, '>'                             WTGSDR10
276300                  DELIMITED BY SIZE                               WTGSDR10
276400         INTO     MERRUEB                                         WTGSDR10
276500       PERFORM    MERRINFO                                        WTGSDR10
276600     END-IF                                                       WTGSDR10
276700                                                                  WTGSDR10
276800                                                                  WTGSDR10
276900     IF           K01RPID             NOT =  SPACES               WTGSDR10
277000     THEN                                                         WTGSDR10
277100       MOVE       K01RPID             TO     HF-TIMESTAMP         WTGSDR10
277200                                                                  WTGSDR10
277300       MOVE CORR  HF-TS-DATUM         TO     HF-JHJJMMTT          WTGSDR10
277400       MOVE CORR  HF-TS-ZEIT          TO     HF-HHMMSSHS          WTGSDR10
277500                                                                  WTGSDR10
277600       EVALUATE   TRUE                                            WTGSDR10
277700       WHEN       HF-JHJJMMTT         NOT    NUMERIC              WTGSDR10
277800       WHEN       HF-HHMMSSHS         NOT    NUMERIC              WTGSDR10
277900       WHEN       I7 OF HF-TS-ZEIT    NOT    NUMERIC              WTGSDR10
278000       WHEN       I1 OF HF-TIMESTAMP  NOT =  '-'                  WTGSDR10
278100       WHEN       I2 OF HF-TIMESTAMP  NOT =  '-'                  WTGSDR10
278200       WHEN       I3 OF HF-TIMESTAMP  NOT =  '-'                  WTGSDR10
278300       WHEN       I4 OF HF-TIMESTAMP  NOT =  '.'                  WTGSDR10
278400       WHEN       I5 OF HF-TIMESTAMP  NOT =  '.'                  WTGSDR10
278500       WHEN       I6 OF HF-TIMESTAMP  NOT =  '.'                  WTGSDR10
278600         SET      K01-PRUE-ERR        TO     TRUE                 WTGSDR10
278700         SET      ERROR-ERR           TO     TRUE                 WTGSDR10
278800                                                                  WTGSDR10
278900         MOVE     SPACES              TO     MERRUEB              WTGSDR10
279000         STRING  'ABEND: REPORT-ID HAT FALSCHES FORMAT'           WTGSDR10
279100                 ' - <', K01RPID, '>'                             WTGSDR10
279200                  DELIMITED BY SIZE                               WTGSDR10
279300           INTO   MERRUEB                                         WTGSDR10
279400         PERFORM  MERRINFO                                        WTGSDR10
279500                                                                  WTGSDR10
279600       WHEN       OTHER                                           WTGSDR10
279700         CONTINUE                                                 WTGSDR10
279800       END-EVALUATE                                               WTGSDR10
279900                                                                  WTGSDR10
280000     END-IF                                                       WTGSDR10
280100                                                                  WTGSDR10
280200     .                                                            WTGSDR10
280300                                                                  WTGSDR10
280400 STEUERKARTE-PRUEFEN-END.                                         WTGSDR10
280500     EXIT.                                                        WTGSDR10
280600     EJECT                                                        WTGSDR10
280700*                                                                 WTGSDR10
280800***      STEUERKARTE ÜBERNEHMEN                                   WTGSDR10
280900*                                                                 WTGSDR10
281000     SKIP2                                                        WTGSDR10
281100 STEUERKARTE-UEBERNEHMEN                                          WTGSDR10
281200     SECTION.                                                     WTGSDR10
281300                                                                  WTGSDR10
281400     IF          K01-PRUE-OKAY                                    WTGSDR10
281500     THEN                                                         WTGSDR10
281600                                                                  WTGSDR10
281700       IF        K01BATCH                                         WTGSDR10
281800       THEN                                                       WTGSDR10
281900         SET     SDR10-BATCH   TO  TRUE                           WTGSDR10
282000         MOVE   '1'            TO  HF-VAKZ-UPDATE                 WTGSDR10
282100                                                                  WTGSDR10
282200         IF      K01UGB-LEER                                      WTGSDR10
282300         THEN                                                     WTGSDR10
282400           MOVE  ALL '%'       TO  HF-UGB                         WTGSDR10
282500         ELSE                                                     WTGSDR10
282600           MOVE  K01UGB        TO  HF-UGB                         WTGSDR10
282700         END-IF                                                   WTGSDR10
282800                                                                  WTGSDR10
282900       ELSE                                                       WTGSDR10
283000         SET     SDR10-ONLINE  TO  TRUE                           WTGSDR10
283100         MOVE   '9'            TO  HF-VAKZ-UPDATE                 WTGSDR10
283200       END-IF                                                     WTGSDR10
283300                                                                  WTGSDR10
283400     END-IF                                                       WTGSDR10
283500                                                                  WTGSDR10
283600     .                                                            WTGSDR10
283700                                                                  WTGSDR10
283800 STEUERKARTE-UEBERNEHMEN-END.                                     WTGSDR10
283900     EXIT.                                                        WTGSDR10
284000     EJECT                                                        WTGSDR10
284100*                                                                 WTGSDR10
284200***      DRUCK 1: EINE ZEILE AUSGEBEN                             WTGSDR10
284300*                                                                 WTGSDR10
284400     SKIP2                                                        WTGSDR10
284500 DRUCKEN-DRUCK1                                                   WTGSDR10
284600     SECTION.                                                     WTGSDR10
284700                                                                  WTGSDR10
284800     MOVE     'DRUCK1'            TO     DATASET                  WTGSDR10
284900     GENERATE  D01Z1                                              WTGSDR10
285000     PERFORM   MERRDRUK                                           WTGSDR10
285100                                                                  WTGSDR10
285200     .                                                            WTGSDR10
285300                                                                  WTGSDR10
285400 DRUCKEN-DRUCK1-END.                                              WTGSDR10
285500     EXIT.                                                        WTGSDR10
285600     EJECT                                                        WTGSDR10
285700**** ************************************************************ WTGSDR10
285800****                                                              WTGSDR10
285900***      FEHLER-ROUTINEN                                          WTGSDR10
286000****                                                              WTGSDR10
286100**** ************************************************************ WTGSDR10
286200     SKIP2                                                        WTGSDR10
286300*                                                                 WTGSDR10
286400***      AUFBAUEN VTAB: ZU VIELE ELEMENTE                         WTGSDR10
286500*                                                                 WTGSDR10
286600     SKIP2                                                        WTGSDR10
286700 ERR-TV-ANZ                                                       WTGSDR10
286800     SECTION.                                                     WTGSDR10
286900                                                                  WTGSDR10
287000     MOVE    'ÜBERLAUF VERSANDART-TABELLE! BITTE ERWEITERN!'      WTGSDR10
287100     TO       MERRUEB                                             WTGSDR10
287200     PERFORM  MERRLOG                                             WTGSDR10
287300                                                                  WTGSDR10
287400     SET      DUMP-NOPRINT  TO  TRUE                              WTGSDR10
287500     PERFORM  PROGRAMM-ABBRUCH                                    WTGSDR10
287600                                                                  WTGSDR10
287700     .                                                            WTGSDR10
287800                                                                  WTGSDR10
287900 ERR-TV-ANZ-END.                                                  WTGSDR10
288000     EXIT.                                                        WTGSDR10
288100     EJECT                                                        WTGSDR10
288200*                                                                 WTGSDR10
288300***      FEHLER BEIM DAZULESEN VTAB: KEINE VERSANDART GEFUNDEN    WTGSDR10
288400*                                                                 WTGSDR10
288500     SKIP2                                                        WTGSDR10
288600 ERR-VTAB                                                         WTGSDR10
288700     SECTION.                                                     WTGSDR10
288800                                                                  WTGSDR10
288900     MOVE     REPORT-ID OF WGP4INFO  TO  DR-RPID                  WTGSDR10
289000     MOVE     BELEGTYP  OF WGP4INFO  TO  DR-BETY                  WTGSDR10
289100     MOVE     HF-VERS                TO  DR-VERS                  WTGSDR10
289200     SET      DR-TEXT-VTAB-NOTF      TO  TRUE                     WTGSDR10
289300                                                                  WTGSDR10
289400     EVALUATE TRUE                                                WTGSDR10
289500     WHEN     VTAB-NOTF                                           WTGSDR10
289600       SET    DR-TEXT-VTAB-NOTF      TO  TRUE                     WTGSDR10
289700                                                                  WTGSDR10
289800     WHEN     VTAB-NOTF-KORR                                      WTGSDR10
289900       SET    DR-TEXT-VTAB-NOTF-K    TO  TRUE                     WTGSDR10
290000                                                                  WTGSDR10
290100     WHEN     VTAB-NOEX-KORR                                      WTGSDR10
290200       SET    DR-TEXT-VTAB-NOEX-K    TO  TRUE                     WTGSDR10
290300                                                                  WTGSDR10
290400     WHEN     OTHER                                               WTGSDR10
290500       SET    DR-TEXT-VTAB-ERR       TO  TRUE                     WTGSDR10
290600     END-EVALUATE                                                 WTGSDR10
290700                                                                  WTGSDR10
290800     PERFORM  DRUCKEN-DRUCK1                                      WTGSDR10
290900                                                                  WTGSDR10
291000     .                                                            WTGSDR10
291100                                                                  WTGSDR10
291200 ERR-VTAB-END.                                                    WTGSDR10
291300     EXIT.                                                        WTGSDR10
291400     EJECT                                                        WTGSDR10
291500*                                                                 WTGSDR10
291600***      FEHLER ONLINE: KEIN SATZ GEFUNDEN                        WTGSDR10
291700*                                                                 WTGSDR10
291800     SKIP2                                                        WTGSDR10
291900 ERR-NODATA                                                       WTGSDR10
292000     SECTION.                                                     WTGSDR10
292100                                                                  WTGSDR10
292200     MOVE        K01RPID           TO  DR-RPID                    WTGSDR10
292300     INITIALIZE  DR-BETY, DR-VERS                                 WTGSDR10
292400     SET         DR-TEXT-NODAT     TO  TRUE                       WTGSDR10
292500                                                                  WTGSDR10
292600     PERFORM     DRUCKEN-DRUCK1                                   WTGSDR10
292700                                                                  WTGSDR10
292800     .                                                            WTGSDR10
292900                                                                  WTGSDR10
293000 ERR-NODATA-END.                                                  WTGSDR10
293100     EXIT.                                                        WTGSDR10
293200     EJECT                                                        WTGSDR10
293300*                                                                 WTGSDR10
293400***      FALSCHE SPRACHE                                          WTGSDR10
293500*                                                                 WTGSDR10
293600     SKIP2                                                        WTGSDR10
293700 ERR-SPRACHE                                                      WTGSDR10
293800     SECTION.                                                     WTGSDR10
293900                                                                  WTGSDR10
294000     MOVE     REPORT-ID OF WGP4INFO  TO  DR-RPID                  WTGSDR10
294100     MOVE     BELEGTYP  OF WGP4INFO  TO  DR-BETY                  WTGSDR10
294200     MOVE     SPACES                 TO  DR-VERS                  WTGSDR10
294300     SET      DR-TEXT-SPRACHE        TO  TRUE                     WTGSDR10
294400                                                                  WTGSDR10
294500     PERFORM  DRUCKEN-DRUCK1                                      WTGSDR10
294600                                                                  WTGSDR10
294700     .                                                            WTGSDR10
294800                                                                  WTGSDR10
294900 ERR-SPRACHE-END.                                                 WTGSDR10
295000     EXIT.                                                        WTGSDR10
295100     EJECT                                                        WTGSDR10
295200*                                                                 WTGSDR10
295300***      S T A N D A R D R O U T I N E N                          WTGSDR10
295400*                                                                 WTGSDR10
295500     SKIP3                                                        WTGSDR10
295600*---------------------------------------------------------------* WTGSDR10
295700*    *** ACHTUNG ***                                            * WTGSDR10
295800*    AB DIESEM ZEITPUNKT SIND NUR MEHR STANDARD-ROUTINEN ZU     * WTGSDR10
295900*    KODIEREN, DIE   K E I N E   APPLIKATIONSSPEZIFISCHE        * WTGSDR10
296000*    LOGIK ENTHALTEN DÜRFEN.                                    * WTGSDR10
296100*---------------------------------------------------------------* WTGSDR10
296200     SKIP3                                                        WTGSDR10
296300*                                                                 WTGSDR10
296400***      FIXDATEN INITIALISIEREN                                  WTGSDR10
296500*                                                                 WTGSDR10
296600     SKIP2                                                        WTGSDR10
296700 FIXDATEN-INITIALISIEREN                                          WTGSDR10
296800     SECTION.                                                     WTGSDR10
296900                                                                  WTGSDR10
297000     COPY      UJTFIXD.                                           WTGSDR10
297100     .                                                            WTGSDR10
297200                                                                  WTGSDR10
297300 FIXDATEN-INITIALISIEREN-END.                                     WTGSDR10
297400     EXIT.                                                        WTGSDR10
297500     EJECT                                                        WTGSDR10
297600*                                                                 WTGSDR10
297700***      STANDARDAUFRUF WCGSST00                                  WTGSDR10
297800*                                                                 WTGSDR10
297900     SKIP2                                                        WTGSDR10
298000 AUFRUF-WCGSST00                                                  WTGSDR10
298100     SECTION.                                                     WTGSDR10
298200                                                                  WTGSDR10
298300     MOVE 'WCGSST00'          TO  PROGRAMM                        WTGSDR10
298400                                                                  WTGSDR10
298500     CALL  PROGRAMM        USING  KCENV-BATCH, CWGSST00           WTGSDR10
298600                                                                  WTGSDR10
298700     IF    SST00-RC-PARMERR                                       WTGSDR10
298800     OR    SST00-RC-ABEND                                         WTGSDR10
298900     THEN                                                         WTGSDR10
299000       MOVE     SST00-MELD    TO  MERRUEB                         WTGSDR10
299100       PERFORM  MERRLOG                                           WTGSDR10
299200                                                                  WTGSDR10
299300       SET      DUMP-NOPRINT  TO     TRUE                         WTGSDR10
299400       PERFORM  PROGRAMM-ABBRUCH                                  WTGSDR10
299500     END-IF                                                       WTGSDR10
299600                                                                  WTGSDR10
299700     .                                                            WTGSDR10
299800                                                                  WTGSDR10
299900 AUFRUF-WCGSST00-END.                                             WTGSDR10
300000     EXIT.                                                        WTGSDR10
300100     EJECT                                                        WTGSDR10
300200*                                                                 WTGSDR10
300300***      DCNUMFLT - NUMERISCH FILTERN                             WTGSDR10
300400*                                                                 WTGSDR10
300500     SKIP2                                                        WTGSDR10
300600 AUFRUF-DCNUMFLT                                                  WTGSDR10
300700     SECTION.                                                     WTGSDR10
300800                                                                  WTGSDR10
300900     INITIALIZE   DNUMFLT                                         WTGSDR10
301000                                                                  WTGSDR10
301100     MOVE         HF-01             TO    NUM-UEB-FELD            WTGSDR10
301200     MOVE        'BL,.-'            TO    NUM-UEB-GTZ             WTGSDR10
301300                                                                  WTGSDR10
301400     MOVE        'DCNUMFLT'         TO    PROGRAMM                WTGSDR10
301500                                                                  WTGSDR10
301600     CALL         PROGRAMM          USING KCENV-BATCH,            WTGSDR10
301700                                          CDNUMFLT                WTGSDR10
301800                                                                  WTGSDR10
301900     COMPUTE      RF-01 = NUM-EMPF-ZAHL-P                         WTGSDR10
302000                           / (10 ** NUM-EMPF-ZAHL-ANZKOM)         WTGSDR10
302100                                                                  WTGSDR10
302200     .                                                            WTGSDR10
302300                                                                  WTGSDR10
302400 AUFRUF-DCNUMFLT-END.                                             WTGSDR10
302500     EXIT.                                                        WTGSDR10
302600     EJECT                                                        WTGSDR10
302700*                                                                 WTGSDR10
302800***      AUFRUF DCHASH64                                          WTGSDR10
302900*                                                                 WTGSDR10
303000     SKIP2                                                        WTGSDR10
303100 AUFRUF-DCHASH64                                                  WTGSDR10
303200     SECTION.                                                     WTGSDR10
303300                                                                  WTGSDR10
303400     MOVE 'DCHASH64'          TO  PROGRAMM                        WTGSDR10
303500                                                                  WTGSDR10
303600     CALL  PROGRAMM   USING  BY CONTENT    HF-KEY                 WTGSDR10
303700                                           HF-LEN                 WTGSDR10
303800                                           HF-INITVAL             WTGSDR10
303900                             BY REFERENCE  HF-HASH                WTGSDR10
304000                                           HF-HASH-CHAR           WTGSDR10
304100                                                                  WTGSDR10
304200     .                                                            WTGSDR10
304300                                                                  WTGSDR10
304400 AUFRUF-DCHASH64-END.                                             WTGSDR10
304500     EXIT.                                                        WTGSDR10
304600     EJECT                                                        WTGSDR10
304700*                                                                 WTGSDR10
304800***      LESEN STEUERKARTE                                        WTGSDR10
304900*                                                                 WTGSDR10
305000     SKIP2                                                        WTGSDR10
305100 READNEXT-KARTE                                                   WTGSDR10
305200     SECTION.                                                     WTGSDR10
305300                                                                  WTGSDR10
305400     INITIALIZE CDFILE00                                          WTGSDR10
305500     SET        FI00F-READ          TO     TRUE                   WTGSDR10
305600     SET        FI00SF-SEQ          TO     TRUE                   WTGSDR10
305700     MOVE      'KARTE'              TO     FI00U-DDNAME           WTGSDR10
305800                                                                  WTGSDR10
305900     MOVE      'DCFILE00'           TO     PROGRAMM               WTGSDR10
306000     CALL       PROGRAMM            USING  CDFILE00,              WTGSDR10
306100                                           KBER01                 WTGSDR10
306200                                                                  WTGSDR10
306300     MOVE       FI00RC              TO     KARTE-STATUS           WTGSDR10
306400                                                                  WTGSDR10
306500     IF         FI00RC-ABEND                                      WTGSDR10
306600     THEN                                                         WTGSDR10
306700       PERFORM  PROGRAMM-ABBRUCH                                  WTGSDR10
306800     END-IF                                                       WTGSDR10
306900                                                                  WTGSDR10
307000     .                                                            WTGSDR10
307100                                                                  WTGSDR10
307200 READNEXT-KARTE-END.                                              WTGSDR10
307300     EXIT.                                                        WTGSDR10
307400     EJECT                                                        WTGSDR10
307500*                                                                 WTGSDR10
307600***      SCHREIBEN FILE (EINES VON AUS01..AUS16)                  WTGSDR10
307700***      HF-O-DDN MUSS VORHER BEFÜLLT WERDEN!                     WTGSDR10
307800*                                                                 WTGSDR10
307900     SKIP2                                                        WTGSDR10
308000 WRITE-AUS0X                                                      WTGSDR10
308100     SECTION.                                                     WTGSDR10
308200                                                                  WTGSDR10
308300     INITIALIZE CDFILE00                                          WTGSDR10
308400     SET        FI00F-WRITE         TO     TRUE                   WTGSDR10
308500     SET        FI00SF-SEQ          TO     TRUE                   WTGSDR10
308600     MOVE       HF-O-DDN            TO     FI00U-DDNAME           WTGSDR10
308700                                                                  WTGSDR10
308800     MOVE      'DCFILE00'           TO     PROGRAMM               WTGSDR10
308900     CALL       PROGRAMM            USING  CDFILE00,              WTGSDR10
309000                                           ABER0X                 WTGSDR10
309100                                                                  WTGSDR10
309200     IF         FI00RC-ABEND                                      WTGSDR10
309300     THEN                                                         WTGSDR10
309400       PERFORM  PROGRAMM-ABBRUCH                                  WTGSDR10
309500     END-IF                                                       WTGSDR10
309600                                                                  WTGSDR10
309700     .                                                            WTGSDR10
309800                                                                  WTGSDR10
309900 WRITE-AUS0X-END.                                                 WTGSDR10
310000     EXIT.                                                        WTGSDR10
310100     EJECT                                                        WTGSDR10
310200*                                                                 WTGSDR10
310300***      ERÖFFNEN DATEIEN                                         WTGSDR10
310400*                                                                 WTGSDR10
310500     SKIP2                                                        WTGSDR10
310600 OPEN-DCFILE00                                                    WTGSDR10
310700     SECTION.                                                     WTGSDR10
310800                                                                  WTGSDR10
310900     CALL        'DCPTRTAB'       USING    PARM-PTR,              WTGSDR10
311000                                           TAB-FILE-D             WTGSDR10
311100     SET          ADDRESS OF TAB-FILE-S    TO   PARM-PTR          WTGSDR10
311200                                                                  WTGSDR10
311300     COMPUTE      TAB-FILE-MAX      =      LENGTH OF TAB-FILE-D   WTGSDR10
311400                                    /      LENGTH OF TAB-FILE     WTGSDR10
311500                                                                  WTGSDR10
311600                                                                  WTGSDR10
311700     PERFORM      WITH TEST         BEFORE                        WTGSDR10
311800     VARYING      TFI-I             FROM   1  BY  1               WTGSDR10
311900     UNTIL        TFI-I             >      TAB-FILE-MAX           WTGSDR10
312000                                                                  WTGSDR10
312100       MOVE       TFI-FUNK(TFI-I)   TO     FI00FUNK               WTGSDR10
312200       MOVE       TFI-SUBF(TFI-I)   TO     FI00SUBF               WTGSDR10
312300       MOVE       TFI-SUBFO(TFI-I)  TO     FI00SUBF-OPEN          WTGSDR10
312400       MOVE       TFI-DDN(TFI-I)    TO     FI00U-DDNAME           WTGSDR10
312500       MOVE       TFI-KEYP(TFI-I)   TO     FI00U-KEYP             WTGSDR10
312600       MOVE       TFI-KEYL(TFI-I)   TO     FI00U-KEYL             WTGSDR10
312700                                                                  WTGSDR10
312800       MOVE      'DCFILE00'         TO     PROGRAMM               WTGSDR10
312900       CALL       PROGRAMM          USING  CDFILE00               WTGSDR10
313000                                                                  WTGSDR10
313100       IF         FI00RC-ABEND                                    WTGSDR10
313200       THEN                                                       WTGSDR10
313300         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR10
313400       END-IF                                                     WTGSDR10
313500                                                                  WTGSDR10
313600     END-PERFORM                                                  WTGSDR10
313700                                                                  WTGSDR10
313800     .                                                            WTGSDR10
313900                                                                  WTGSDR10
314000 OPEN-DCFILE00-END.                                               WTGSDR10
314100     EXIT.                                                        WTGSDR10
314200     EJECT                                                        WTGSDR10
314300*                                                                 WTGSDR10
314400***      SCHLIESSEN DATEIEN                                       WTGSDR10
314500*                                                                 WTGSDR10
314600     SKIP2                                                        WTGSDR10
314700 CLOSE-DCFILE00                                                   WTGSDR10
314800     SECTION.                                                     WTGSDR10
314900                                                                  WTGSDR10
315000     INITIALIZE CDFILE00                                          WTGSDR10
315100     SET        FI00F-CLOSE-ALL     TO     TRUE                   WTGSDR10
315200                                                                  WTGSDR10
315300     MOVE      'DCFILE00'           TO     PROGRAMM               WTGSDR10
315400     CALL       PROGRAMM            USING  CDFILE00               WTGSDR10
315500                                                                  WTGSDR10
315600     IF         FI00RC-ABEND                                      WTGSDR10
315700     THEN                                                         WTGSDR10
315800       PERFORM  PROGRAMM-ABBRUCH                                  WTGSDR10
315900     END-IF                                                       WTGSDR10
316000                                                                  WTGSDR10
316100     .                                                            WTGSDR10
316200                                                                  WTGSDR10
316300 CLOSE-DCFILE00-END.                                              WTGSDR10
316400     EXIT.                                                        WTGSDR10
316500     EJECT                                                        WTGSDR10
316600**** ************************************************************ WTGSDR10
316700****                                                              WTGSDR10
316800***      DB2-ROUTINEN                                             WTGSDR10
316900****                                                              WTGSDR10
317000**** ************************************************************ WTGSDR10
317100     SKIP2                                                        WTGSDR10
317200*                                                                 WTGSDR10
317300***      DEFINIEREN HAUPT-VA-CURSOR BATCH                         WTGSDR10
317400*                                                                 WTGSDR10
317500     SKIP2                                                        WTGSDR10
317600     EXEC SQL                                                     WTGSDR10
317700       DECLARE       CUR-H01-B                                    WTGSDR10
317800         CURSOR FOR                                               WTGSDR10
317900           SELECT    A.REPORT_ID                                  WTGSDR10
318000                    ,A.BELEGTYP                                   WTGSDR10
318100                    ,A.UEBERGEORDNETERBEL                         WTGSDR10
318200                    ,A.MAND_ID                                    WTGSDR10
318300                    ,A.BELEGBERICHT                               WTGSDR10
318400                    ,B.ADRESSE1                                   WTGSDR10
318500                    ,B.ADRESSE2                                   WTGSDR10
318600                    ,B.ADRESSE3                                   WTGSDR10
318700                    ,B.ADRESSE4                                   WTGSDR10
318800                    ,B.ADRESSE5                                   WTGSDR10
318900                    ,B.ADRESSE6                                   WTGSDR10
319000                    ,B.SPRACHE                                    WTGSDR10
319100                    ,C.REIHENFOLGE                                WTGSDR10
319200                    ,C.STRUKTURNUMMER                             WTGSDR10
319300                    ,C.DETAILDAT                                  WTGSDR10
319400                    ,D.BLWESCHL_DNR_I                             WTGSDR10
319500                    ,D.BLWESCHL_DNR                               WTGSDR10
319600                    ,D.BLWESCHL_ORGC                              WTGSDR10
319700                                                                  WTGSDR10
319800           FROM      WGP4INFO A                                   WTGSDR10
319900                    ,WGP4RADR B                                   WTGSDR10
320000                    ,WGP4NDAT C                                   WTGSDR10
320100                    ,WGP4BLWE D                                   WTGSDR10
320200                                                                  WTGSDR10
320300           WHERE     A.DRUCKVARIANTE         =  'N'               WTGSDR10
320400           AND       A.VARB_KZ              IN ('0', '1')         WTGSDR10
320500           AND       A.UEBERGEORDNETERBEL LIKE  :HF-UGB           WTGSDR10
320600           AND       A.REPORT_ID             = B.REPORT_ID        WTGSDR10
320700           AND       A.REPORT_ID             = C.REPORT_ID        WTGSDR10
320800           AND       A.REPORT_ID             = D.REPORT_ID        WTGSDR10
320900                                                                  WTGSDR10
321000           ORDER BY  A.BELEGTYP                                   WTGSDR10
321100                    ,A.REPORT_ID                                  WTGSDR10
321200     END-EXEC.                                                    WTGSDR10
321300                                                                  WTGSDR10
321400**** FALLS IN DER RADR >1 SATZ ZUR REPORT-ID IST:                 WTGSDR10
321500**** BEDINGUNG ERGÄNZEN:                                          WTGSDR10
321600*+++       AND       B.ORIGINAL      =   '1'                      WTGSDR10
321700**** ********************************************                 WTGSDR10
321800                                                                  WTGSDR10
321900     EJECT                                                        WTGSDR10
322000*                                                                 WTGSDR10
322100***      ERÖFFNEN HAUPT-VA-CURSOR BATCH                           WTGSDR10
322200*                                                                 WTGSDR10
322300     SKIP2                                                        WTGSDR10
322400 OPEN-CUR-H01-B                                                   WTGSDR10
322500     SECTION.                                                     WTGSDR10
322600                                                                  WTGSDR10
322700     MOVE        'OP-H01-B'     TO  DB2-ZUGRIFF                   WTGSDR10
322800                                                                  WTGSDR10
322900     EXEC SQL                                                     WTGSDR10
323000       OPEN       CUR-H01-B                                       WTGSDR10
323100     END-EXEC                                                     WTGSDR10
323200                                                                  WTGSDR10
323300                                                                  WTGSDR10
323400     EVALUATE     SQLCODE                                         WTGSDR10
323500       WHEN       ZERO                                            WTGSDR10
323600         CONTINUE                                                 WTGSDR10
323700       WHEN       OTHER                                           WTGSDR10
323800         PERFORM  MERRDB2                                         WTGSDR10
323900                                                                  WTGSDR10
324000         SET      DUMP-NOPRINT  TO  TRUE                          WTGSDR10
324100         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR10
324200     END-EVALUATE                                                 WTGSDR10
324300                                                                  WTGSDR10
324400     .                                                            WTGSDR10
324500                                                                  WTGSDR10
324600 OPEN-CUR-H01-B-END.                                              WTGSDR10
324700     EXIT.                                                        WTGSDR10
324800     EJECT                                                        WTGSDR10
324900*                                                                 WTGSDR10
325000***      LESEN HAUPT-VA-CURSOR BATCH                              WTGSDR10
325100*                                                                 WTGSDR10
325200     SKIP2                                                        WTGSDR10
325300 FETCH-CUR-H01-B                                                  WTGSDR10
325400     SECTION.                                                     WTGSDR10
325500                                                                  WTGSDR10
325600     MOVE  'FE-H01-B'             TO  DB2-ZUGRIFF                 WTGSDR10
325700                                                                  WTGSDR10
325800                                                                  WTGSDR10
325900     EXEC SQL                                                     WTGSDR10
326000       FETCH      CUR-H01-B                                       WTGSDR10
326100         INTO    :WGP4INFO.REPORT-ID                              WTGSDR10
326200               , :BELEGTYP                                        WTGSDR10
326300               , :UEBERGEORDNETERBEL                              WTGSDR10
326400               , :WGP4INFO.MAND-ID                                WTGSDR10
326500               , :BELEGBERICHT                                    WTGSDR10
326600               , :ADRESSE1                                        WTGSDR10
326700               , :ADRESSE2                                        WTGSDR10
326800               , :ADRESSE3                                        WTGSDR10
326900               , :ADRESSE4                                        WTGSDR10
327000               , :ADRESSE5                                        WTGSDR10
327100               , :ADRESSE6                                        WTGSDR10
327200               , :SPRACHE                                         WTGSDR10
327300               , :REIHENFOLGE                                     WTGSDR10
327400               , :STRUKTURNUMMER                                  WTGSDR10
327500               , :DETAILDAT                                       WTGSDR10
327600               , :BLWESCHL-DNR-I                                  WTGSDR10
327700               , :BLWESCHL-DNR                                    WTGSDR10
327800               , :BLWESCHL-ORGC                                   WTGSDR10
327900     END-EXEC                                                     WTGSDR10
328000                                                                  WTGSDR10
328100                                                                  WTGSDR10
328200     EVALUATE     SQLCODE                                         WTGSDR10
328300       WHEN       ZERO                                            WTGSDR10
328400         SET      CURSOR-OKAY     TO  TRUE                        WTGSDR10
328500         SET      CUR-H01-B-OKAY  TO  TRUE                        WTGSDR10
328600                                                                  WTGSDR10
328700**** UGB 4STELLIG, DAMIT IN WTGSDR-15 KEIN BLANK ZWISCHEN DEM UGB WTGSDR10
328800**** 'HF-ANF-LISTNR-UGB' UND DRUCK-KZ 'ANF-LISTNR-BO' ENTSTEHT.   WTGSDR10
328900**** (ISIS-VORVERARB. BRICHT NACH BLANK AB => IGNORIERT DRUCK-KZ) WTGSDR10
329000         IF       BELEGTYP            = 'ASP'                     WTGSDR10
329100         THEN                                                     WTGSDR10
329200           MOVE  'ASPL'           TO  BELEGTYP                    WTGSDR10
329300         END-IF                                                   WTGSDR10
329400                                                                  WTGSDR10
329500         IF       UEBERGEORDNETERBEL  = 'ASP'                     WTGSDR10
329600         THEN                                                     WTGSDR10
329700           MOVE  'ASPL'           TO  UEBERGEORDNETERBEL          WTGSDR10
329800         END-IF                                                   WTGSDR10
329900                                                                  WTGSDR10
330000         IF       BELEGTYP            = 'FAB'                     WTGSDR10
330100         THEN                                                     WTGSDR10
330200           MOVE  'FABE'           TO  BELEGTYP                    WTGSDR10
330300         END-IF                                                   WTGSDR10
330400                                                                  WTGSDR10
330500         IF       UEBERGEORDNETERBEL  = 'FAB'                     WTGSDR10
330600         THEN                                                     WTGSDR10
330700           MOVE  'FABE'           TO  UEBERGEORDNETERBEL          WTGSDR10
330800         END-IF                                                   WTGSDR10
330900                                                                  WTGSDR10
331000       WHEN      +100                                             WTGSDR10
331100         SET      CURSOR-EOF      TO  TRUE                        WTGSDR10
331200         SET      CUR-H01-B-EOF   TO  TRUE                        WTGSDR10
331300                                                                  WTGSDR10
331400       WHEN       OTHER                                           WTGSDR10
331500         PERFORM  MERRDB2                                         WTGSDR10
331600                                                                  WTGSDR10
331700         SET      DUMP-NOPRINT    TO  TRUE                        WTGSDR10
331800         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR10
331900     END-EVALUATE                                                 WTGSDR10
332000                                                                  WTGSDR10
332100     .                                                            WTGSDR10
332200                                                                  WTGSDR10
332300 FETCH-CUR-H01-B-END.                                             WTGSDR10
332400     EXIT.                                                        WTGSDR10
332500     EJECT                                                        WTGSDR10
332600*                                                                 WTGSDR10
332700***      SCHLIESSEN HAUPT-VA-CURSOR BATCH                         WTGSDR10
332800*                                                                 WTGSDR10
332900     SKIP2                                                        WTGSDR10
333000 CLOSE-CUR-H01-B                                                  WTGSDR10
333100     SECTION.                                                     WTGSDR10
333200                                                                  WTGSDR10
333300     MOVE        'CL-H01-B'     TO  DB2-ZUGRIFF                   WTGSDR10
333400                                                                  WTGSDR10
333500     EXEC SQL                                                     WTGSDR10
333600       CLOSE      CUR-H01-B                                       WTGSDR10
333700     END-EXEC                                                     WTGSDR10
333800                                                                  WTGSDR10
333900                                                                  WTGSDR10
334000     EVALUATE     SQLCODE                                         WTGSDR10
334100       WHEN       ZERO                                            WTGSDR10
334200         CONTINUE                                                 WTGSDR10
334300       WHEN       OTHER                                           WTGSDR10
334400         PERFORM  MERRDB2                                         WTGSDR10
334500                                                                  WTGSDR10
334600         SET      DUMP-NOPRINT  TO  TRUE                          WTGSDR10
334700         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR10
334800     END-EVALUATE                                                 WTGSDR10
334900                                                                  WTGSDR10
335000     .                                                            WTGSDR10
335100                                                                  WTGSDR10
335200 CLOSE-CUR-H01-B-END.                                             WTGSDR10
335300     EXIT.                                                        WTGSDR10
335400     EJECT                                                        WTGSDR10
335500*                                                                 WTGSDR10
335600***      DEFINIEREN HAUPT-VA-CURSOR ONLINE                        WTGSDR10
335700*                                                                 WTGSDR10
335800     SKIP2                                                        WTGSDR10
335900     EXEC SQL                                                     WTGSDR10
336000       DECLARE       CUR-H01-O                                    WTGSDR10
336100         CURSOR FOR                                               WTGSDR10
336200           SELECT    A.REPORT_ID                                  WTGSDR10
336300                    ,A.BELEGTYP                                   WTGSDR10
336400                    ,A.UEBERGEORDNETERBEL                         WTGSDR10
336500                    ,A.MAND_ID                                    WTGSDR10
336600                    ,A.BELEGBERICHT                               WTGSDR10
336700                    ,A.USERNAME                                   WTGSDR10
336800                    ,B.ADRESSE1                                   WTGSDR10
336900                    ,B.ADRESSE2                                   WTGSDR10
337000                    ,B.ADRESSE3                                   WTGSDR10
337100                    ,B.ADRESSE4                                   WTGSDR10
337200                    ,B.ADRESSE5                                   WTGSDR10
337300                    ,B.ADRESSE6                                   WTGSDR10
337400                    ,B.SPRACHE                                    WTGSDR10
337500                    ,C.REIHENFOLGE                                WTGSDR10
337600                    ,C.STRUKTURNUMMER                             WTGSDR10
337700                    ,C.DETAILDAT                                  WTGSDR10
337800                    ,D.BLWESCHL_DNR_I                             WTGSDR10
337900                    ,D.BLWESCHL_DNR                               WTGSDR10
338000                    ,D.BLWESCHL_ORGC                              WTGSDR10
338100                                                                  WTGSDR10
338200           FROM      WGP4INFO A                                   WTGSDR10
338300                    ,WGP4RADR B                                   WTGSDR10
338400                    ,WGP4NDAT C                                   WTGSDR10
338500                    ,WGP4BLWE D                                   WTGSDR10
338600                                                                  WTGSDR10
338700           WHERE     A.REPORT_ID     =   :K01RPID                 WTGSDR10
338800           AND       A.DRUCKVARIANTE =   'N'                      WTGSDR10
338900           AND       A.VARB_KZ       IN ('0', '1')                WTGSDR10
339000           AND       A.REPORT_ID     =    B.REPORT_ID             WTGSDR10
339100           AND       A.REPORT_ID     =    C.REPORT_ID             WTGSDR10
339200           AND       A.REPORT_ID     =    D.REPORT_ID             WTGSDR10
339300     END-EXEC.                                                    WTGSDR10
339400                                                                  WTGSDR10
339500**** FALLS IN DER RADR >1 SATZ ZUR REPORT-ID IST:                 WTGSDR10
339600**** BEDINGUNG ERGÄNZEN:                                          WTGSDR10
339700*+++       AND       B.ORIGINAL      =   '1'                      WTGSDR10
339800**** ********************************************                 WTGSDR10
339900                                                                  WTGSDR10
340000     EJECT                                                        WTGSDR10
340100*                                                                 WTGSDR10
340200***      ERÖFFNEN HAUPT-VA-CURSOR ONLINE                          WTGSDR10
340300*                                                                 WTGSDR10
340400     SKIP2                                                        WTGSDR10
340500 OPEN-CUR-H01-O                                                   WTGSDR10
340600     SECTION.                                                     WTGSDR10
340700                                                                  WTGSDR10
340800     MOVE        'OP-H01-O'     TO  DB2-ZUGRIFF                   WTGSDR10
340900                                                                  WTGSDR10
341000     EXEC SQL                                                     WTGSDR10
341100       OPEN       CUR-H01-O                                       WTGSDR10
341200     END-EXEC                                                     WTGSDR10
341300                                                                  WTGSDR10
341400                                                                  WTGSDR10
341500     EVALUATE     SQLCODE                                         WTGSDR10
341600       WHEN       ZERO                                            WTGSDR10
341700         CONTINUE                                                 WTGSDR10
341800       WHEN       OTHER                                           WTGSDR10
341900         PERFORM  MERRDB2                                         WTGSDR10
342000                                                                  WTGSDR10
342100         SET      DUMP-NOPRINT  TO  TRUE                          WTGSDR10
342200         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR10
342300     END-EVALUATE                                                 WTGSDR10
342400                                                                  WTGSDR10
342500     .                                                            WTGSDR10
342600                                                                  WTGSDR10
342700 OPEN-CUR-H01-O-END.                                              WTGSDR10
342800     EXIT.                                                        WTGSDR10
342900     EJECT                                                        WTGSDR10
343000*                                                                 WTGSDR10
343100***      LESEN HAUPT-VA-CURSOR ONLINE                             WTGSDR10
343200*                                                                 WTGSDR10
343300     SKIP2                                                        WTGSDR10
343400 FETCH-CUR-H01-O                                                  WTGSDR10
343500     SECTION.                                                     WTGSDR10
343600                                                                  WTGSDR10
343700     MOVE  'FE-H01-O'             TO  DB2-ZUGRIFF                 WTGSDR10
343800                                                                  WTGSDR10
343900                                                                  WTGSDR10
344000     EXEC SQL                                                     WTGSDR10
344100       FETCH      CUR-H01-O                                       WTGSDR10
344200         INTO    :WGP4INFO.REPORT-ID                              WTGSDR10
344300               , :BELEGTYP                                        WTGSDR10
344400               , :UEBERGEORDNETERBEL                              WTGSDR10
344500               , :WGP4INFO.MAND-ID                                WTGSDR10
344600               , :BELEGBERICHT                                    WTGSDR10
344700               , :WGP4INFO.USERNAME                               WTGSDR10
344800               , :ADRESSE1                                        WTGSDR10
344900               , :ADRESSE2                                        WTGSDR10
345000               , :ADRESSE3                                        WTGSDR10
345100               , :ADRESSE4                                        WTGSDR10
345200               , :ADRESSE5                                        WTGSDR10
345300               , :ADRESSE6                                        WTGSDR10
345400               , :SPRACHE                                         WTGSDR10
345500               , :REIHENFOLGE                                     WTGSDR10
345600               , :STRUKTURNUMMER                                  WTGSDR10
345700               , :DETAILDAT                                       WTGSDR10
345800               , :BLWESCHL-DNR-I                                  WTGSDR10
345900               , :BLWESCHL-DNR                                    WTGSDR10
346000               , :BLWESCHL-ORGC                                   WTGSDR10
346100     END-EXEC                                                     WTGSDR10
346200                                                                  WTGSDR10
346300                                                                  WTGSDR10
346400     EVALUATE     SQLCODE                                         WTGSDR10
346500       WHEN       ZERO                                            WTGSDR10
346600         SET      CURSOR-OKAY     TO  TRUE                        WTGSDR10
346700         SET      CUR-H01-O-OKAY  TO  TRUE                        WTGSDR10
346800                                                                  WTGSDR10
346900       WHEN      +100                                             WTGSDR10
347000         SET      CURSOR-EOF      TO  TRUE                        WTGSDR10
347100         SET      CUR-H01-O-EOF   TO  TRUE                        WTGSDR10
347200                                                                  WTGSDR10
347300       WHEN       OTHER                                           WTGSDR10
347400         PERFORM  MERRDB2                                         WTGSDR10
347500                                                                  WTGSDR10
347600         SET      DUMP-NOPRINT    TO  TRUE                        WTGSDR10
347700         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR10
347800     END-EVALUATE                                                 WTGSDR10
347900                                                                  WTGSDR10
348000     .                                                            WTGSDR10
348100                                                                  WTGSDR10
348200 FETCH-CUR-H01-O-END.                                             WTGSDR10
348300     EXIT.                                                        WTGSDR10
348400     EJECT                                                        WTGSDR10
348500*                                                                 WTGSDR10
348600***      SCHLIESSEN HAUPT-VA-CURSOR ONLINE                        WTGSDR10
348700*                                                                 WTGSDR10
348800     SKIP2                                                        WTGSDR10
348900 CLOSE-CUR-H01-O                                                  WTGSDR10
349000     SECTION.                                                     WTGSDR10
349100                                                                  WTGSDR10
349200     MOVE        'CL-H01-O'     TO  DB2-ZUGRIFF                   WTGSDR10
349300                                                                  WTGSDR10
349400     EXEC SQL                                                     WTGSDR10
349500       CLOSE      CUR-H01-O                                       WTGSDR10
349600     END-EXEC                                                     WTGSDR10
349700                                                                  WTGSDR10
349800                                                                  WTGSDR10
349900     EVALUATE     SQLCODE                                         WTGSDR10
350000       WHEN       ZERO                                            WTGSDR10
350100         CONTINUE                                                 WTGSDR10
350200       WHEN       OTHER                                           WTGSDR10
350300         PERFORM  MERRDB2                                         WTGSDR10
350400                                                                  WTGSDR10
350500         SET      DUMP-NOPRINT  TO  TRUE                          WTGSDR10
350600         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR10
350700     END-EVALUATE                                                 WTGSDR10
350800                                                                  WTGSDR10
350900     .                                                            WTGSDR10
351000                                                                  WTGSDR10
351100 CLOSE-CUR-H01-O-END.                                             WTGSDR10
351200     EXIT.                                                        WTGSDR10
351300     EJECT                                                        WTGSDR10
351400                                                                  WTGSDR10
351500*                                                                 WTGSDR10
351600***      DEFINIEREN CURSOR BELEGUNTERDRÜCKUNGEN                   WTGSDR10
351700*                                                                 WTGSDR10
351800     SKIP2                                                        WTGSDR10
351900     EXEC SQL                                                     WTGSDR10
352000       DECLARE       CUR-BEUN                                     WTGSDR10
352100         CURSOR FOR                                               WTGSDR10
352200                                                                  WTGSDR10
352300           SELECT   STDA_KEY                                      WTGSDR10
352400                   ,STDA_ANAME                                    WTGSDR10
352500                   ,STDA_VALUE                                    WTGSDR10
352600           FROM     WGM4STDA                                      WTGSDR10
352700           WHERE    STDA_TNAME   =  'BELEGUNTERDR'                WTGSDR10
352800           ORDER BY STDA_KEY                                      WTGSDR10
352900                   ,STDA_REIHENFOLGE                              WTGSDR10
353000                                                                  WTGSDR10
353100           WITH UR                                                WTGSDR10
353200     END-EXEC.                                                    WTGSDR10
353300     EJECT                                                        WTGSDR10
353400*                                                                 WTGSDR10
353500***      ÖFFNEN CURSOR BELEGUNTERDRÜCKUNGEN                       WTGSDR10
353600*                                                                 WTGSDR10
353700     SKIP2                                                        WTGSDR10
353800 OPEN-CUR-BEUN                                                    WTGSDR10
353900     SECTION.                                                     WTGSDR10
354000                                                                  WTGSDR10
354100     MOVE        'OP-BEUN '     TO  DB2-ZUGRIFF                   WTGSDR10
354200                                                                  WTGSDR10
354300     EXEC SQL                                                     WTGSDR10
354400       OPEN       CUR-BEUN                                        WTGSDR10
354500     END-EXEC                                                     WTGSDR10
354600                                                                  WTGSDR10
354700                                                                  WTGSDR10
354800     EVALUATE     SQLCODE                                         WTGSDR10
354900       WHEN       ZERO                                            WTGSDR10
355000         CONTINUE                                                 WTGSDR10
355100       WHEN       OTHER                                           WTGSDR10
355200         PERFORM  MERRDB2                                         WTGSDR10
355300                                                                  WTGSDR10
355400         SET      DUMP-NOPRINT  TO  TRUE                          WTGSDR10
355500         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR10
355600     END-EVALUATE                                                 WTGSDR10
355700                                                                  WTGSDR10
355800     .                                                            WTGSDR10
355900                                                                  WTGSDR10
356000 OPEN-CUR-BEUN-END.                                               WTGSDR10
356100     EXIT.                                                        WTGSDR10
356200     EJECT                                                        WTGSDR10
356300*                                                                 WTGSDR10
356400***      LESEN CURSOR BELEGUNTERDRÜCKUNGEN                        WTGSDR10
356500*                                                                 WTGSDR10
356600     SKIP2                                                        WTGSDR10
356700 FETCH-CUR-BEUN                                                   WTGSDR10
356800     SECTION.                                                     WTGSDR10
356900                                                                  WTGSDR10
357000     MOVE  'FE-BEUN'              TO  DB2-ZUGRIFF                 WTGSDR10
357100                                                                  WTGSDR10
357200                                                                  WTGSDR10
357300     EXEC SQL                                                     WTGSDR10
357400       FETCH      CUR-BEUN                                        WTGSDR10
357500         INTO    :WGM4STDA.STDA-KEY                               WTGSDR10
357600                ,:WGM4STDA.STDA-ANAME                             WTGSDR10
357700                ,:WGM4STDA.STDA-VALUE                             WTGSDR10
357800     END-EXEC                                                     WTGSDR10
357900                                                                  WTGSDR10
358000                                                                  WTGSDR10
358100     EVALUATE     SQLCODE                                         WTGSDR10
358200       WHEN      +100                                             WTGSDR10
358300       WHEN       ZERO                                            WTGSDR10
358400         CONTINUE                                                 WTGSDR10
358500       WHEN       OTHER                                           WTGSDR10
358600         PERFORM  MERRDB2                                         WTGSDR10
358700                                                                  WTGSDR10
358800         SET      DUMP-NOPRINT   TO  TRUE                         WTGSDR10
358900         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR10
359000     END-EVALUATE                                                 WTGSDR10
359100                                                                  WTGSDR10
359200     .                                                            WTGSDR10
359300                                                                  WTGSDR10
359400 FETCH-CUR-BEUN-END.                                              WTGSDR10
359500     EXIT.                                                        WTGSDR10
359600     EJECT                                                        WTGSDR10
359700*                                                                 WTGSDR10
359800***      SCHLIESSEN CURSOR BELEGUNTERDRÜCKUNGEN                   WTGSDR10
359900*                                                                 WTGSDR10
360000     SKIP2                                                        WTGSDR10
360100 CLOSE-CUR-BEUN                                                   WTGSDR10
360200     SECTION.                                                     WTGSDR10
360300                                                                  WTGSDR10
360400     MOVE        'CL-BEUN'      TO  DB2-ZUGRIFF                   WTGSDR10
360500                                                                  WTGSDR10
360600     EXEC SQL                                                     WTGSDR10
360700       CLOSE      CUR-BEUN                                        WTGSDR10
360800     END-EXEC                                                     WTGSDR10
360900                                                                  WTGSDR10
361000                                                                  WTGSDR10
361100     EVALUATE     SQLCODE                                         WTGSDR10
361200       WHEN       ZERO                                            WTGSDR10
361300         CONTINUE                                                 WTGSDR10
361400       WHEN       OTHER                                           WTGSDR10
361500         PERFORM  MERRDB2                                         WTGSDR10
361600                                                                  WTGSDR10
361700         SET      DUMP-NOPRINT  TO  TRUE                          WTGSDR10
361800         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR10
361900     END-EVALUATE                                                 WTGSDR10
362000                                                                  WTGSDR10
362100     .                                                            WTGSDR10
362200                                                                  WTGSDR10
362300 CLOSE-CUR-BEUN-END.                                              WTGSDR10
362400     EXIT.                                                        WTGSDR10
362500     EJECT                                                        WTGSDR10
362600*                                                                 WTGSDR10
362700***      DEFINIEREN CURSOR BELEGUNTERDRÜCKUNGEN - AUSNAHMEN       WTGSDR10
362800*                                                                 WTGSDR10
362900     SKIP2                                                        WTGSDR10
363000     EXEC SQL                                                     WTGSDR10
363100       DECLARE       CUR-BEUN-AUSN                                WTGSDR10
363200         CURSOR FOR                                               WTGSDR10
363300                                                                  WTGSDR10
363400           SELECT  A.STDA_VALUE                                   WTGSDR10
363500                  ,B.STDA_VALUE                                   WTGSDR10
363600                  ,C.STDA_VALUE                                   WTGSDR10
363700                  ,D.STDA_VALUE                                   WTGSDR10
363800                  ,E.STDA_VALUE                                   WTGSDR10
363900           FROM    WGM4STDA A                                     WTGSDR10
364000                  ,WGM4STDA B                                     WTGSDR10
364100                  ,WGM4STDA C                                     WTGSDR10
364200                  ,WGM4STDA D                                     WTGSDR10
364300                  ,WGM4STDA E                                     WTGSDR10
364400           WHERE  A.STDA_KEY     =   B.STDA_KEY                   WTGSDR10
364500           AND    A.STDA_KEY     =   C.STDA_KEY                   WTGSDR10
364600           AND    A.STDA_KEY     =   D.STDA_KEY                   WTGSDR10
364700           AND    A.STDA_KEY     =   E.STDA_KEY                   WTGSDR10
364800           AND    A.STDA_TNAME   =  'BELEGUNTERDR_AUSN'           WTGSDR10
364900           AND    A.STDA_TNAME   =   B.STDA_TNAME                 WTGSDR10
365000           AND    A.STDA_TNAME   =   C.STDA_TNAME                 WTGSDR10
365100           AND    A.STDA_TNAME   =   D.STDA_TNAME                 WTGSDR10
365200           AND    A.STDA_TNAME   =   E.STDA_TNAME                 WTGSDR10
365300           AND    A.STDA_ANAME   =  'GESCHAEFTSFALL'              WTGSDR10
365400           AND    B.STDA_ANAME   =  'OE'                          WTGSDR10
365500           AND    C.STDA_ANAME   =  'DEPOTNUMMER'                 WTGSDR10
365600           AND    D.STDA_ANAME   =  'GILT_VON'                    WTGSDR10
365700           AND    E.STDA_ANAME   =  'GILT_BIS'                    WTGSDR10
365800*              VON-DATUM + BIS-DATUM                              WTGSDR10
365900           AND  ((D.STDA_VALUE   <= :HF-DT-TS-DATUM               WTGSDR10
366000           AND    E.STDA_VALUE   >= :HF-DT-TS-DATUM)              WTGSDR10
366100*              NUR VON-DATUM                                      WTGSDR10
366200           OR    (D.STDA_VALUE   <= :HF-DT-TS-DATUM               WTGSDR10
366300           AND    E.STDA_VALUE   =  '')                           WTGSDR10
366400*              NUR BIS-DATUM                                      WTGSDR10
366500           OR    (D.STDA_VALUE   =  ''                            WTGSDR10
366600           AND    E.STDA_VALUE   >= :HF-DT-TS-DATUM)              WTGSDR10
366700*              KEIN DATUM                                         WTGSDR10
366800           OR    (D.STDA_VALUE   =  ''                            WTGSDR10
366900           AND    E.STDA_VALUE   =  ''))                          WTGSDR10
367000     END-EXEC.                                                    WTGSDR10
367100     EJECT                                                        WTGSDR10
367200*                                                                 WTGSDR10
367300***      ÖFFNEN CURSOR BELEGUNTERDRÜCKUNGEN - Ausnahmen           WTGSDR10
367400*                                                                 WTGSDR10
367500     SKIP2                                                        WTGSDR10
367600 OPEN-CUR-BEUN-AUSN                                               WTGSDR10
367700     SECTION.                                                     WTGSDR10
367800                                                                  WTGSDR10
367900     MOVE        'OP-BEUN-AUSN '     TO  DB2-ZUGRIFF              WTGSDR10
368000                                                                  WTGSDR10
368100     EXEC SQL                                                     WTGSDR10
368200       OPEN       CUR-BEUN-AUSN                                   WTGSDR10
368300     END-EXEC                                                     WTGSDR10
368400                                                                  WTGSDR10
368500                                                                  WTGSDR10
368600     EVALUATE     SQLCODE                                         WTGSDR10
368700       WHEN       ZERO                                            WTGSDR10
368800         CONTINUE                                                 WTGSDR10
368900       WHEN       OTHER                                           WTGSDR10
369000         PERFORM  MERRDB2                                         WTGSDR10
369100                                                                  WTGSDR10
369200         SET      DUMP-NOPRINT  TO  TRUE                          WTGSDR10
369300         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR10
369400     END-EVALUATE                                                 WTGSDR10
369500                                                                  WTGSDR10
369600     .                                                            WTGSDR10
369700                                                                  WTGSDR10
369800 OPEN-CUR-BEUN-AUSN-END.                                          WTGSDR10
369900     EXIT.                                                        WTGSDR10
370000     EJECT                                                        WTGSDR10
370100*                                                                 WTGSDR10
370200***      LESEN CURSOR BELEGUNTERDRÜCKUNGEN - Ausnahmen            WTGSDR10
370300*                                                                 WTGSDR10
370400     SKIP2                                                        WTGSDR10
370500 FETCH-CUR-BEUN-AUSN                                              WTGSDR10
370600     SECTION.                                                     WTGSDR10
370700                                                                  WTGSDR10
370800     MOVE  'FE-BEUN-AUSN'          TO  DB2-ZUGRIFF                WTGSDR10
370900                                                                  WTGSDR10
371000                                                                  WTGSDR10
371100     EXEC SQL                                                     WTGSDR10
371200       FETCH      CUR-BEUN-AUSN                                   WTGSDR10
371300         INTO    :HF-GESCHAEFTSFALL                               WTGSDR10
371400                ,:HF-OE                                           WTGSDR10
371500                ,:HF-DEPOTNUMMER                                  WTGSDR10
371600                ,:HF-GILT-VON                                     WTGSDR10
371700                ,:HF-GILT-BIS                                     WTGSDR10
371800     END-EXEC                                                     WTGSDR10
371900                                                                  WTGSDR10
372000                                                                  WTGSDR10
372100     EVALUATE     SQLCODE                                         WTGSDR10
372200       WHEN      +100                                             WTGSDR10
372300       WHEN       ZERO                                            WTGSDR10
372400         CONTINUE                                                 WTGSDR10
372500       WHEN       OTHER                                           WTGSDR10
372600         PERFORM  MERRDB2                                         WTGSDR10
372700                                                                  WTGSDR10
372800         SET      DUMP-NOPRINT   TO  TRUE                         WTGSDR10
372900         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR10
373000     END-EVALUATE                                                 WTGSDR10
373100                                                                  WTGSDR10
373200     .                                                            WTGSDR10
373300                                                                  WTGSDR10
373400 FETCH-CUR-BEUN-AUSN-END.                                         WTGSDR10
373500     EXIT.                                                        WTGSDR10
373600     EJECT                                                        WTGSDR10
373700*                                                                 WTGSDR10
373800***      SCHLIESSEN CURSOR BELEGUNTERDRÜCKUNGEN - Ausnahmen       WTGSDR10
373900*                                                                 WTGSDR10
374000     SKIP2                                                        WTGSDR10
374100 CLOSE-CUR-BEUN-AUSN                                              WTGSDR10
374200     SECTION.                                                     WTGSDR10
374300                                                                  WTGSDR10
374400     MOVE        'CL-BEUN-AUSN'      TO  DB2-ZUGRIFF              WTGSDR10
374500                                                                  WTGSDR10
374600     EXEC SQL                                                     WTGSDR10
374700       CLOSE      CUR-BEUN-AUSN                                   WTGSDR10
374800     END-EXEC                                                     WTGSDR10
374900                                                                  WTGSDR10
375000                                                                  WTGSDR10
375100     EVALUATE     SQLCODE                                         WTGSDR10
375200       WHEN       ZERO                                            WTGSDR10
375300         CONTINUE                                                 WTGSDR10
375400       WHEN       OTHER                                           WTGSDR10
375500         PERFORM  MERRDB2                                         WTGSDR10
375600                                                                  WTGSDR10
375700         SET      DUMP-NOPRINT  TO  TRUE                          WTGSDR10
375800         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR10
375900     END-EVALUATE                                                 WTGSDR10
376000                                                                  WTGSDR10
376100     .                                                            WTGSDR10
376200                                                                  WTGSDR10
376300 CLOSE-CUR-BEUN-AUSN-END.                                         WTGSDR10
376400     EXIT.                                                        WTGSDR10
376500     EJECT                                                        WTGSDR10
376600*                                                                 WTGSDR10
376700***  Prüfen auf Zusatzvereinbarung "Elektronischer Belegversand"  WTGSDR10
376800*                                                                 WTGSDR10
376900 PRUEFEN-ELBE                                                     WTGSDR10
377000     SECTION.                                                     WTGSDR10
377100                                                                  WTGSDR10
377200     SET         ELBE-N            TO  TRUE                       WTGSDR10
377300                                                                  WTGSDR10
377400**** DAMIT WIR NICHT UNNÖTIG NOCHMALS LESEN: NUR WENN NOREAD      WTGSDR10
377500     IF          SEL-WG4DEPOT-NOREAD                              WTGSDR10
377600     THEN                                                         WTGSDR10
377700       MOVE      HF-INST           TO  MAND-ID OF WG4DEPOT        WTGSDR10
377800       MOVE      HF-COLD-DNR       TO  NUMMER  OF WG4DEPOT        WTGSDR10
377900       PERFORM   SELECT-WG4DEPOT                                  WTGSDR10
378000                                                                  WTGSDR10
378100       IF        NOT SEL-WG4DEPOT-OK                              WTGSDR10
378200       AND       HF-INST = 'EASYBANK'                             WTGSDR10
378300       THEN                                                       WTGSDR10
378400         MOVE   '036'              TO  MAND-ID OF WG4DEPOT        WTGSDR10
378500         PERFORM SELECT-WG4DEPOT                                  WTGSDR10
378600                                                                  WTGSDR10
378700         IF      SEL-WG4DEPOT-OK                                  WTGSDR10
378800         THEN                                                     WTGSDR10
378900           SET   DEPOT-036-J       TO  TRUE                       WTGSDR10
379000         END-IF                                                   WTGSDR10
379100       END-IF                                                     WTGSDR10
379200                                                                  WTGSDR10
379300     END-IF                                                       WTGSDR10
379400                                                                  WTGSDR10
379500**** DATEN VON DIESEM LESEN ODER AUS BEF-COLD-SATZ:               WTGSDR10
379600     IF          SEL-WG4DEPOT-OK                                  WTGSDR10
379700     THEN                                                         WTGSDR10
379800       EVALUATE  TRUE                                             WTGSDR10
379900       WHEN      DEPOT-036-J                                      WTGSDR10
380000         SET     ELBE-J            TO  TRUE                       WTGSDR10
380100                                                                  WTGSDR10
380200       WHEN     (UEBERGEORDNETERBEL = 'ABRE' OR 'ASPL' OR         WTGSDR10
380300                                      'VAAB' OR 'STRO')           WTGSDR10
380400         MOVE    DEPOT-ID OF WG4DEPOT                             WTGSDR10
380500         TO      DEPOT-ID OF WGCZUSVB                             WTGSDR10
380600         PERFORM ABFRAGE-ELBE                                     WTGSDR10
380700       END-EVALUATE                                               WTGSDR10
380800     END-IF                                                       WTGSDR10
380900                                                                  WTGSDR10
381000     .                                                            WTGSDR10
381100                                                                  WTGSDR10
381200 PRUEFEN-ELBE-END.                                                WTGSDR10
381300     EXIT.                                                        WTGSDR10
381400     EJECT                                                        WTGSDR10
381500*                                                                 WTGSDR10
381600***  Ermitteln Depot-Nr. für Zugriff auf ZUSVB                    WTGSDR10
381700*                                                                 WTGSDR10
381800 SELECT-WG4DEPOT                                                  WTGSDR10
381900     SECTION.                                                     WTGSDR10
382000                                                                  WTGSDR10
382100     MOVE      'SE-WG4DEPOT'     TO   DB2-ZUGRIFF                 WTGSDR10
382200                                                                  WTGSDR10
382300     EXEC SQL                                                     WTGSDR10
382400       SELECT   DEPOT_ID                                          WTGSDR10
382500               ,DEPOT_SYSSTATUS                                   WTGSDR10
382600               ,ORGEH_CODE                                        WTGSDR10
382700               ,BETREUENDE_STELLE                                 WTGSDR10
382800               ,DEVISENDOMIZIL                                    WTGSDR10
382900               ,STEUERDOMIZIL                                     WTGSDR10
383000               ,STAATSBUERGERSCHFT                                WTGSDR10
383100               ,UST_QUALITAET                                     WTGSDR10
383200               ,BEZEICHNUNG_1                                     WTGSDR10
383300               ,CHAR(EROEFFNUNGS_DATUM,ISO)                       WTGSDR10
383400       INTO    :WG4DEPOT.DEPOT-ID                                 WTGSDR10
383500              ,:WG4DEPOT.DEPOT-SYSSTATUS                          WTGSDR10
383600              ,:WG4DEPOT.ORGEH-CODE                               WTGSDR10
383700              ,:WG4DEPOT.BETREUENDE-STELLE                        WTGSDR10
383800              ,:WG4DEPOT.DEVISENDOMIZIL                           WTGSDR10
383900              ,:WG4DEPOT.STEUERDOMIZIL                            WTGSDR10
384000              ,:WG4DEPOT.STAATSBUERGERSCHFT                       WTGSDR10
384100              ,:WG4DEPOT.UST-QUALITAET                            WTGSDR10
384200              ,:WG4DEPOT.BEZEICHNUNG-1                            WTGSDR10
384300              ,:WG4DEPOT.EROEFFNUNGS-DATUM                        WTGSDR10
384400       FROM     WG4DEPOT                                          WTGSDR10
384500       WHERE    NUMMER            =  :WG4DEPOT.NUMMER             WTGSDR10
384600         AND    MAND_ID           =  :WG4DEPOT.MAND-ID            WTGSDR10
384700         AND    DEPOT_DELKEY      =   0                           WTGSDR10
384800         AND    DEPOT_SYSSTATUS   IN (0, 1)                       WTGSDR10
384900     END-EXEC.                                                    WTGSDR10
385000                                                                  WTGSDR10
385100     EVALUATE   SQLCODE                                           WTGSDR10
385200     WHEN       ZERO                                              WTGSDR10
385300       SET      SEL-WG4DEPOT-OK  TO   TRUE                        WTGSDR10
385400                                                                  WTGSDR10
385500     WHEN      +100                                               WTGSDR10
385600       SET      SEL-WG4DEPOT-NOK TO   TRUE                        WTGSDR10
385700                                                                  WTGSDR10
385800     WHEN       OTHER                                             WTGSDR10
385900       PERFORM  DB2-ERROR-HANDLE                                  WTGSDR10
386000     END-EVALUATE                                                 WTGSDR10
386100     .                                                            WTGSDR10
386200                                                                  WTGSDR10
386300 SELECT-WG4DEPOT-END.                                             WTGSDR10
386400     EXIT.                                                        WTGSDR10
386500     EJECT                                                        WTGSDR10
386600*                                                                 WTGSDR10
386700***      Zugriff auf  ZUSVB                                       WTGSDR10
386800*                                                                 WTGSDR10
386900     SKIP3                                                        WTGSDR10
387000 ABFRAGE-ELBE                                                     WTGSDR10
387100     SECTION.                                                     WTGSDR10
387200                                                                  WTGSDR10
387300     MOVE      'ABFRAGE-ZUSVB-ELBE'  TO  DB2-ZUGRIFF              WTGSDR10
387400                                                                  WTGSDR10
387500     EXEC SQL                                                     WTGSDR10
387600     SELECT    'X'                                                WTGSDR10
387700       INTO    :HF-DUMMY                                          WTGSDR10
387800       FROM     WG4ZUSVB                                          WTGSDR10
387900       WHERE    DEPOT_ID            =  :WGCZUSVB.DEPOT-ID         WTGSDR10
388000       AND      MITTEILUNGS_GRUPPE  =  'MAND'                     WTGSDR10
388100       AND      MITTEILUNGS_ART     =  'MAZ2'                     WTGSDR10
388200       AND      ZUSVB_SYSSTATUS     =   0                         WTGSDR10
388300       AND      ZUSVB_DELKEY        =   0                         WTGSDR10
388400       AND      CURRENT_DATE BETWEEN GILT_VON AND GILT_BIS        WTGSDR10
388500     FETCH      FIRST ROW ONLY                                    WTGSDR10
388600     WITH       UR                                                WTGSDR10
388700     END-EXEC                                                     WTGSDR10
388800                                                                  WTGSDR10
388900     EVALUATE   SQLCODE                                           WTGSDR10
389000     WHEN       ZERO                                              WTGSDR10
389100       SET      ELBE-J               TO  TRUE                     WTGSDR10
389200                                                                  WTGSDR10
389300     WHEN      +100                                               WTGSDR10
389400       CONTINUE                                                   WTGSDR10
389500                                                                  WTGSDR10
389600     WHEN       OTHER                                             WTGSDR10
389700       PERFORM  DB2-ERROR-HANDLE                                  WTGSDR10
389800     END-EVALUATE                                                 WTGSDR10
389900                                                                  WTGSDR10
390000     .                                                            WTGSDR10
390100                                                                  WTGSDR10
390200 ABFRAGE-ELBE-END.                                                WTGSDR10
390300     EXIT.                                                        WTGSDR10
390400     EJECT                                                        WTGSDR10
390500*                                                                 WTGSDR10
390600***      DAZULESEN WERTE ZUR BELEGUNTERDRÜCKUNG                   WTGSDR10
390700*                                                                 WTGSDR10
390800     SKIP2                                                        WTGSDR10
390900 SELECT-BEUN                                                      WTGSDR10
391000     SECTION.                                                     WTGSDR10
391100                                                                  WTGSDR10
391200     MOVE        'SE-BEUN'        TO  DB2-ZUGRIFF                 WTGSDR10
391300                                                                  WTGSDR10
391400     EXEC SQL                                                     WTGSDR10
391500       SELECT     GESCHAEFTSFALL                                  WTGSDR10
391600                 ,GESCHAEFTSART                                   WTGSDR10
391700                 ,ISIN                                            WTGSDR10
391800                 ,MAND_ID                                         WTGSDR10
391900                 ,BETRAG                                          WTGSDR10
392000                 ,OE                                              WTGSDR10
392100                 ,DEPOTNR                                         WTGSDR10
392200                 ,KONTONR                                         WTGSDR10
392300                 ,VERWAHRART                                      WTGSDR10
392400                 ,KURS                                            WTGSDR10
392500       INTO      :WGP4BEUN.GESCHAEFTSFALL                         WTGSDR10
392600                ,:WGP4BEUN.GESCHAEFTSART                          WTGSDR10
392700                ,:WGP4BEUN.ISIN                                   WTGSDR10
392800                ,:WGP4BEUN.MAND-ID                                WTGSDR10
392900                ,:WGP4BEUN.BETRAG                                 WTGSDR10
393000                ,:WGP4BEUN.OE                                     WTGSDR10
393100                ,:WGP4BEUN.DEPOTNR                                WTGSDR10
393200                ,:WGP4BEUN.KONTONR                                WTGSDR10
393300                ,:WGP4BEUN.VERWAHRART                             WTGSDR10
393400                ,:WGP4BEUN.KURS                                   WTGSDR10
393500       FROM       WGP4BEUN                                        WTGSDR10
393600       WHERE      REPORT_ID       =  :WGP4INFO.REPORT-ID          WTGSDR10
393700     END-EXEC.                                                    WTGSDR10
393800                                                                  WTGSDR10
393900     EVALUATE     SQLCODE                                         WTGSDR10
394000       WHEN       ZERO                                            WTGSDR10
394100       WHEN      +100                                             WTGSDR10
394200         CONTINUE                                                 WTGSDR10
394300                                                                  WTGSDR10
394400       WHEN       OTHER                                           WTGSDR10
394500         PERFORM  MERRDB2                                         WTGSDR10
394600                                                                  WTGSDR10
394700         SET      DUMP-NOPRINT    TO  TRUE                        WTGSDR10
394800         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR10
394900     END-EVALUATE                                                 WTGSDR10
395000                                                                  WTGSDR10
395100     .                                                            WTGSDR10
395200                                                                  WTGSDR10
395300 SELECT-BEUN-END.                                                 WTGSDR10
395400     EXIT.                                                        WTGSDR10
395500     EJECT                                                        WTGSDR10
395600*                                                                 WTGSDR10
395700***      ERMITTELN DRUCKER ZUM USER (ÜBER INFO.REPORT-ID)         WTGSDR10
395800*                                                                 WTGSDR10
395900     SKIP2                                                        WTGSDR10
396000 SELECT-DRUCKER                                                   WTGSDR10
396100     SECTION.                                                     WTGSDR10
396200                                                                  WTGSDR10
396300     MOVE        'SE-DRUCKER'     TO  DB2-ZUGRIFF                 WTGSDR10
396400                                                                  WTGSDR10
396500     EXEC SQL                                                     WTGSDR10
396600       SELECT     B.DRUCKER                                       WTGSDR10
396700       INTO      :WGP4DRUS.DRUCKER                                WTGSDR10
396800       FROM       WGP4INFO A                                      WTGSDR10
396900               ,  WGP4DRUS B                                      WTGSDR10
397000       WHERE      A.REPORT_ID     =  :K01RPID                     WTGSDR10
397100       AND        A.USERNAME      =   B.USERNAME                  WTGSDR10
397200     END-EXEC.                                                    WTGSDR10
397300                                                                  WTGSDR10
397400     EVALUATE     SQLCODE                                         WTGSDR10
397500       WHEN       ZERO                                            WTGSDR10
397600         SET      DRUCKER-OKAY    TO  TRUE                        WTGSDR10
397700                                                                  WTGSDR10
397800       WHEN      +100                                             WTGSDR10
397900         SET      DRUCKER-NOTF    TO  TRUE                        WTGSDR10
398000                                                                  WTGSDR10
398100       WHEN       OTHER                                           WTGSDR10
398200         PERFORM  MERRDB2                                         WTGSDR10
398300                                                                  WTGSDR10
398400         SET      DUMP-NOPRINT    TO  TRUE                        WTGSDR10
398500         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR10
398600     END-EVALUATE                                                 WTGSDR10
398700                                                                  WTGSDR10
398800     .                                                            WTGSDR10
398900                                                                  WTGSDR10
399000 SELECT-DRUCKER-END.                                              WTGSDR10
399100     EXIT.                                                        WTGSDR10
399200     EJECT                                                        WTGSDR10
399300*                                                                 WTGSDR10
399400***      ERMITTELN DEFAULT-DRUCKER (ÜBER DEFAULT-USER)            WTGSDR10
399500***      EINTRAG MUSS VORHANDEN SEIN                              WTGSDR10
399600*                                                                 WTGSDR10
399700     SKIP2                                                        WTGSDR10
399800 SELECT-DRUCKER-DEFAULT                                           WTGSDR10
399900     SECTION.                                                     WTGSDR10
400000                                                                  WTGSDR10
400100     MOVE        'SE-DRUCKER-DEFAULT'  TO  DB2-ZUGRIFF            WTGSDR10
400200                                                                  WTGSDR10
400300     EXEC SQL                                                     WTGSDR10
400400       SELECT     A.DRUCKER                                       WTGSDR10
400500       INTO      :WGP4DRUS.DRUCKER                                WTGSDR10
400600       FROM       WGP4DRUS A                                      WTGSDR10
400700       WHERE      A.USERNAME = :KC-DRUS-KEY-DEFAULT               WTGSDR10
400800     END-EXEC.                                                    WTGSDR10
400900                                                                  WTGSDR10
401000     EVALUATE     SQLCODE                                         WTGSDR10
401100       WHEN       ZERO                                            WTGSDR10
401200         SET      DRUCKER-OKAY         TO  TRUE                   WTGSDR10
401300                                                                  WTGSDR10
401400       WHEN       OTHER                                           WTGSDR10
401500         PERFORM  MERRDB2                                         WTGSDR10
401600                                                                  WTGSDR10
401700         SET      DUMP-NOPRINT         TO  TRUE                   WTGSDR10
401800         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR10
401900     END-EVALUATE                                                 WTGSDR10
402000                                                                  WTGSDR10
402100     .                                                            WTGSDR10
402200                                                                  WTGSDR10
402300 SELECT-DRUCKER-DEFAULT-END.                                      WTGSDR10
402400     EXIT.                                                        WTGSDR10
402500     EJECT                                                        WTGSDR10
402600*                                                                 WTGSDR10
402700***      UPDATE WGP4INFO: VERARBEITUNGSKENNZ. AUF 1 SETZEN        WTGSDR10
402800***      ACHTUNG: ES WIRD DAS GRUWE-FELD-ALT VERWENDET            WTGSDR10
402900***               (KEINE ALLGEMEIN VERWENDBARE QUERY)!            WTGSDR10
403000*                                                                 WTGSDR10
403100     SKIP2                                                        WTGSDR10
403200 UPDATE-INFO-VAKZ                                                 WTGSDR10
403300     SECTION.                                                     WTGSDR10
403400                                                                  WTGSDR10
403500     MOVE        'UP-INFO-VAKZ'  TO  DB2-ZUGRIFF                  WTGSDR10
403600                                                                  WTGSDR10
403700     EXEC SQL                                                     WTGSDR10
403800       UPDATE     WGP4INFO                                        WTGSDR10
403900       SET        VARB_KZ            = :HF-VAKZ-UPDATE            WTGSDR10
404000                 ,VERARBEITUNGSZEIT  =  CURRENT TIMESTAMP         WTGSDR10
404100       WHERE      REPORT_ID          = :HF-RPID-ALT               WTGSDR10
404200     END-EXEC                                                     WTGSDR10
404300                                                                  WTGSDR10
404400                                                                  WTGSDR10
404500     EVALUATE     SQLCODE                                         WTGSDR10
404600       WHEN       ZERO                                            WTGSDR10
404700         CONTINUE                                                 WTGSDR10
404800       WHEN       OTHER                                           WTGSDR10
404900         PERFORM  MERRDB2                                         WTGSDR10
405000                                                                  WTGSDR10
405100         SET      DUMP-NOPRINT   TO  TRUE                         WTGSDR10
405200         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR10
405300     END-EVALUATE                                                 WTGSDR10
405400                                                                  WTGSDR10
405500     .                                                            WTGSDR10
405600                                                                  WTGSDR10
405700 UPDATE-INFO-VAKZ-END.                                            WTGSDR10
405800     EXIT.                                                        WTGSDR10
405900     EJECT                                                        WTGSDR10
406000*                                                                 WTGSDR10
406100***      AUFRUFEN STANDARD FEHLERROUTINEN                         WTGSDR10
406200*                                                                 WTGSDR10
406300     SKIP2                                                        WTGSDR10
406400     METEX-ERROR                                                  WTGSDR10
406500       DB2                                                        WTGSDR10
406600       REPORT                                                     WTGSDR10
406700     END-METEX                                                    WTGSDR10
406800     EJECT                                                        WTGSDR10
406900*                                                                 WTGSDR10
407000***      PROGRAMMABBRUCH                                          WTGSDR10
407100*                                                                 WTGSDR10
407200     SKIP2                                                        WTGSDR10
407300 PROGRAMM-ABBRUCH                                                 WTGSDR10
407400     SECTION.                                                     WTGSDR10
407500                                                                  WTGSDR10
407600     DISPLAY   PROGNAME,                                          WTGSDR10
407700              ' ABEND: FEHLERHINWEIS AUF SYSPRINT BEACHTEN'       WTGSDR10
407800       UPON    CONSOLE                                            WTGSDR10
407900                                                                  WTGSDR10
408000                                                                  WTGSDR10
408100     EVALUATE  TRUE                                               WTGSDR10
408200                                                                  WTGSDR10
408300       WHEN    DUMP-PRINT                                         WTGSDR10
408400         MOVE  3001                 TO     DUMP-CODE              WTGSDR10
408500         MOVE 'ILBOABN0'            TO     PROGRAMM               WTGSDR10
408600         CALL  PROGRAMM             USING  DUMP-CODE              WTGSDR10
408700                                                                  WTGSDR10
408800       WHEN    OTHER                                              WTGSDR10
408900         MOVE  3001                 TO     RETURN-CODE            WTGSDR10
409000         STOP  RUN                                                WTGSDR10
409100                                                                  WTGSDR10
409200     END-EVALUATE                                                 WTGSDR10
409300                                                                  WTGSDR10
409400     .                                                            WTGSDR10
409500*                                                                 WTGSDR10
409600***      FEHLERBEHANDLUNG - DB2 (PROGRAMM-ABBRUCH!)               WTGSDR10
409700*                                                                 WTGSDR10
409800     SKIP2                                                        WTGSDR10
409900 DB2-ERROR-HANDLE                                                 WTGSDR10
410000     SECTION.                                                     WTGSDR10
410100     PERFORM MERRDB2                                              WTGSDR10
410200     PERFORM PROGRAMM-ABBRUCH                                     WTGSDR10
410300     .                                                            WTGSDR10
410400 SECTION-END.                                                     WTGSDR10
410500     EXIT.                                                        WTGSDR10
410600     EJECT                                                        WTGSDR10
410700                                                                  WTGSDR10
410800     SKIP3                                                        WTGSDR10
410900     SKIP3                                                        WTGSDR10
411000     SKIP3                                                        WTGSDR10
411100*                                                                 WTGSDR10
411200***      Q U E L L E N P R O G R A M M E N D E                    WTGSDR10
411300*                                                                 WTGSDR10
411400     SKIP3                                                        WTGSDR10
411500 END PROGRAM  WTGSDR10.                                           WTGSDR10
