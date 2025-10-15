000100*                                                                 WTGSDR00
000200***      E  R  K  E  N  N  U  N  G  S  T  E  I  L                 WTGSDR00
000300*                                                                 WTGSDR00
000400      SKIP3                                                       WTGSDR00
000500 IDENTIFICATION DIVISION.                                         WTGSDR00
000600 PROGRAM-ID.                     WTGSDR00.                        WTGSDR00
000700     SKIP3                                                        WTGSDR00
000800*                                                                 WTGSDR00
000900*    ERSTELLT VON:     DD/K4/ERNST D.                             WTGSDR00
001000*    ERSTELLT AM :     23.07.2002                                 WTGSDR00
001100*                                                                 WTGSDR00
001200*    BESCHREIBUNG:     AUSWERTUNG DRUCKTABELLEN FÜR ZEILENDRUCK:  WTGSDR00
001300*                      -> AUSGABE ZWISCHENBESTAND FÜR WTGSDR05    WTGSDR00
001400*                      (TABELLEN WURDEN VON WCGSDR00 BEFÜLLT)     WTGSDR00
001500*                                                                 WTGSDR00
001600******************************************************************WTGSDR00
001700*                     MODIFICATIONS LOG                          *WTGSDR00
001800******************************************************************WTGSDR00
001900* CODE        AUTHOR       DATE                                  *WTGSDR00
002000* ----------  -----------  ----------  ------------------------- *WTGSDR00
002100* T137888     ZB           19.06.2012  GEOS-Derivate:            *WTGSDR00
002200*                                      Report-Umstellung auf pdf *WTGSDR00
002300*                                                                 WTGSDR00
002400* ----------  -----------  ----------  ------------------------- *WTGSDR00
002500* DEM31508    D. ERNST     26.11.2013  MITT.GR,ART:MAND,MAZ2      WTGSDR00
002600* ----------  -----------  ----------  ------------------------- *WTGSDR00
002700* ITBC-16645  D. ERNST     26.02.2015  DGEB, DGBH                 WTGSDR00
002800* ----------  -----------  ----------  ------------------------- *WTGSDR00
002900* ITBC-19886  Heß          18.06.2015  VARB-KZ bei Online auf 9   WTGSDR00
003000* ----------  -----------  ----------  ------------------------- *WTGSDR00
003100* ITBC-20644  Heß          15.09.2015  Belegunterdrückung         WTGSDR00
003200* ----------  -----------  ----------  ------------------------- *WTGSDR00
003300* ITBC-22315  D. ERNST     11.11.2015  QR-/BARCODE           R161 WTGSDR00
003400* ----------  -----------  ----------  ------------------------- *WTGSDR00
003500* ITBC-21121  Heß          15.01.2016  Belegunterdr. Ausnahmen    WTGSDR00
003600*             D. ERNST     01.03.2016  SELECT-BARC-TEXT:          WTGSDR00
003700*                                      LEN, -811             161W WTGSDR00
003800* ----------  -----------  ----------  -------------------------- WTGSDR00
003900* ITBC-24253  D. ERNST     11.05.2016  ELBE F. AVIS, AVIV     163 WTGSDR00
004000* ----------  -----------  ----------  -------------------------- WTGSDR00
004100* ITBC-27236  D. ERNST     04.11.2016  HF-COLD-KZ-BEI-LEI    164W WTGSDR00
004200* ----------  -----------  ----------  -------------------------- WTGSDR00
004300* ITBC-29291  D. ERNST     07.03.2017  ELBE F. 4 DUAN-BTYPEN 171W WTGSDR00
004400* ----------  -----------  ----------  -------------------------- WTGSDR00
004500* ITBC-41640  R. PEKSA     23.08.2019  USERNAME FÜR SECURE-PRINT  WTGSDR00
004600*                                                            193W WTGSDR00
004700* ----------  -----------  ----------  -------------------------- WTGSDR00
004800* ITBC-45337  D. ERNST     13.12.2019  HF-COLD-DEP-OE        194W WTGSDR00
004900* ITBC-66197  D. ERNST     08.03.2023  INST '036'            231W WTGSDR00
005000* ------------ ----------- ---------- --------------------------- WTGSDR00
005100* DEM1596-5083 D. ERNST    25.05.2023 INST.036 NUR ELBE      232W WTGSDR00
005200* ------------ ----------- ---------- --------------------------- WTGSDR00
005300* ITBC-67631   D. ERNST    06.06.2023 ONLINE: KUVERT              WTGSDR00
005400*                                     AUTO/FAX/ELBE->AUS01   232W WTGSDR00
005500******************************************************************WTGSDR00
005600*                                                                 WTGSDR00
005700     SKIP3                                                        WTGSDR00
005800 TITLE 'GEOS-ZEILENDRUCK: AUSGEBEN ZWISCHENBESTAND'               WTGSDR00
005900     SKIP3                                                        WTGSDR00
006000*                                                                 WTGSDR00
006100***      M  A  S  C  H  I  N  E  N  T  E  I  L                    WTGSDR00
006200*                                                                 WTGSDR00
006300     SKIP3                                                        WTGSDR00
006400 ENVIRONMENT DIVISION.                                            WTGSDR00
006500     SKIP3                                                        WTGSDR00
006600*                                                                 WTGSDR00
006700***      H A R D W A R E  -  B E S C H R E I B U N G              WTGSDR00
006800*                                                                 WTGSDR00
006900     SKIP3                                                        WTGSDR00
007000 CONFIGURATION SECTION.                                           WTGSDR00
007100     SKIP3                                                        WTGSDR00
007200 SOURCE-COMPUTER.                                                 WTGSDR00
007300     IBM-370                                                      WTGSDR00
007400     .                                                            WTGSDR00
007500 OBJECT-COMPUTER.                                                 WTGSDR00
007600     IBM-370                                                      WTGSDR00
007700     .                                                            WTGSDR00
007800 SPECIAL-NAMES.                                                   WTGSDR00
007900     CONSOLE           IS   CONSOLE                               WTGSDR00
008000     DECIMAL-POINT     IS   COMMA                                 WTGSDR00
008100     .                                                            WTGSDR00
008200     EJECT                                                        WTGSDR00
008300*                                                                 WTGSDR00
008400***      D A T E I  -  S T E U E R U N G                          WTGSDR00
008500*                                                                 WTGSDR00
008600     SKIP3                                                        WTGSDR00
008700 INPUT-OUTPUT SECTION.                                            WTGSDR00
008800     SKIP3                                                        WTGSDR00
008900 FILE-CONTROL.                                                    WTGSDR00
009000     SKIP2                                                        WTGSDR00
009100     SELECT  DRUCK1  ASSIGN  TO  DRUCK1                           WTGSDR00
009200       ORGANIZATION  SEQUENTIAL                                   WTGSDR00
009300       ACCESS        SEQUENTIAL                                   WTGSDR00
009400       FILE STATUS   FILE-STATUS-CODE.                            WTGSDR00
009500     EJECT                                                        WTGSDR00
009600*                                                                 WTGSDR00
009700***      D  A  T  E  N  T  E  I  L                                WTGSDR00
009800*                                                                 WTGSDR00
009900     SKIP3                                                        WTGSDR00
010000 DATA DIVISION.                                                   WTGSDR00
010100     SKIP3                                                        WTGSDR00
010200*                                                                 WTGSDR00
010300***      D A T E I  -  B E S C H R E I B U N G                    WTGSDR00
010400*                                                                 WTGSDR00
010500     SKIP3                                                        WTGSDR00
010600 FILE SECTION.                                                    WTGSDR00
010700     SKIP3                                                        WTGSDR00
010800 FD  DRUCK1                                                       WTGSDR00
010900     BLOCK   CONTAINS  000  CHARACTERS                            WTGSDR00
011000     RECORD  CONTAINS  132  CHARACTERS                            WTGSDR00
011100     RECORDING  MODE   F                                          WTGSDR00
011200     REPORT            RD-DRUCK1.                                 WTGSDR00
011300     EJECT                                                        WTGSDR00
011400*                                                                 WTGSDR00
011500***      D A T E N  -  B E S C H R E I B U N G                    WTGSDR00
011600*                                                                 WTGSDR00
011700     SKIP3                                                        WTGSDR00
011800 WORKING-STORAGE SECTION.                                         WTGSDR00
011900     SKIP3                                                        WTGSDR00
012000*                                                                 WTGSDR00
012100***      ALLGEMEINE FELDER                                        WTGSDR00
012200*                                                                 WTGSDR00
012300     SKIP2                                                        WTGSDR00
012400 01  CJTFIXD.                                                     WTGSDR00
012500                                                                  WTGSDR00
012600     COPY  CJTFIXD  REPLACING  'PROGNAME' BY 'WTGSDR00'.          WTGSDR00
012700     EJECT                                                        WTGSDR00
012800*                                                                 WTGSDR00
012900***      DB2 - COMMUNICATION-AREA                                 WTGSDR00
013000*                                                                 WTGSDR00
013100     SKIP2                                                        WTGSDR00
013200     EXEC SQL                                                     WTGSDR00
013300       INCLUDE  SQLCA                                             WTGSDR00
013400     END-EXEC.                                                    WTGSDR00
013500     EJECT                                                        WTGSDR00
013600*                                                                 WTGSDR00
013700***      PARAMETERLEISTE DCDATI00  -  DATUMS-ERMITTLUNG           WTGSDR00
013800*                                                                 WTGSDR00
013900     SKIP2                                                        WTGSDR00
014000 01  CDDATI00.                                                    WTGSDR00
014100                                                                  WTGSDR00
014200     COPY  CDDATI00.                                              WTGSDR00
014300     EJECT                                                        WTGSDR00
014400*                                                                 WTGSDR00
014500***      PARAMETERLEISTE WCGSST00  -  ZUGRIFF STEUERTABELLEN      WTGSDR00
014600*                                                                 WTGSDR00
014700     SKIP2                                                        WTGSDR00
014800 01  CWGSST00.                                                    WTGSDR00
014900                                                                  WTGSDR00
015000     COPY  CWGSST00.                                              WTGSDR00
015100     EJECT                                                        WTGSDR00
015200*                                                                 WTGSDR00
015300***      PARAMETERLEISTE DCTABVI0  -  TABELLENVERARBEITUNG        WTGSDR00
015400*                                                                 WTGSDR00
015500     SKIP2                                                        WTGSDR00
015600 01  CTABVI00.                                                    WTGSDR00
015700                                                                  WTGSDR00
015800     COPY  CTABVI00.                                              WTGSDR00
015900     EJECT                                                        WTGSDR00
016000*                                                                 WTGSDR00
016100***      HILFSFELDER UND KONSTANTE.                               WTGSDR00
016200*                                                                 WTGSDR00
016300     SKIP2                                                        WTGSDR00
016400 01  HILF-UND-KONST.                                              WTGSDR00
016500                                                                  WTGSDR00
016600**** ** MAXIMALE ELEMENT-ANZAHL VERSANDARTEN-TABELLE:             WTGSDR00
016700     REPLACE   ==:TV-MAX:==     BY  ==150==                       WTGSDR00
016800               ==:TBU-MAX:==    BY  ==150==                       WTGSDR00
016900**** ** MAXIMALE ELEMENT-ANZAHL DEPOTNUMMERN-TABELLE:             WTGSDR00
017000               ==:TDNL-MAX:==   BY  ==300000==                    WTGSDR00
017100**** ** PORTOGRUPPEN:                                             WTGSDR00
017200               ==:ERR:==        BY  =='01'==                      WTGSDR00
017300               ==:KST:==        BY  =='02'==                      WTGSDR00
017400               ==:NKV:==        BY  =='03'==                      WTGSDR00
017500               ==:HND:==        BY  =='04'==                      WTGSDR00
017600               ==:PST:==        BY  =='05'==                      WTGSDR00
017700               ==:EUR:==        BY  =='06'==                      WTGSDR00
017800               ==:UPT:==        BY  =='07'==                      WTGSDR00
017900               ==:SON:==        BY  =='08'==                      WTGSDR00
018000               ==:EXP:==        BY  =='09'==                      WTGSDR00
018100               ==:KGL:==        BY  =='10'==                      WTGSDR00
018200               ==:NGK:==        BY  =='11'==                      WTGSDR00
018300               .                                                  WTGSDR00
018400     SKIP2                                                        WTGSDR00
018500     05  HF-X4                   PIC  X(004).                     WTGSDR00
018600                                                                  WTGSDR00
018700     05  HF-RPID-ALT             PIC  X(026).                     WTGSDR00
018800     05  HF-GRUPPE               PIC  X(003).                     WTGSDR00
018900     05  HF-GRUPPE-2             PIC  X(002).                     WTGSDR00
019000                                                                  WTGSDR00
019100     05  HF-UGB                  PIC  X(004).                     WTGSDR00
019200     05  HF-VAKZ1                PIC  X(001).                     WTGSDR00
019300     05  HF-VAKZ2                PIC  X(001).                     WTGSDR00
019400     05  HF-VAKZ-UPDATE          PIC  X(001).                     WTGSDR00
019500     05  HF-KARTE-DRUCKER        PIC  X(015).                     WTGSDR00
019600                                                                  WTGSDR00
019700     05  HF-O-DDN                PIC  X(008).                     WTGSDR00
019800     05  FILLER            REDEFINES  HF-O-DDN.                   WTGSDR00
019900       10  FILLER                PIC  X(003).                     WTGSDR00
020000       10  HF-DDN                PIC  X(002).                     WTGSDR00
020100       10  FILLER                PIC  X(003).                     WTGSDR00
020200                                                                  WTGSDR00
020300     05  HF-SDR-FILE             PIC  X(002).                     WTGSDR00
020400                                                                  WTGSDR00
020500     05  HF-O-DDN-SAVE           PIC  X(008).                     WTGSDR00
020600     05  HF-SDR00-FILE-SAVE      PIC  X(002).                     WTGSDR00
020700                                                                  WTGSDR00
020800     05  HF-ADR-5                PIC  X(012).                     WTGSDR00
020900                                                                  WTGSDR00
021000     05  HF-DAT.                                                  WTGSDR00
021100       10  HF-DAT-TT.                                             WTGSDR00
021200         15  HF-DAT-TT-Z         PIC  X(001).                     WTGSDR00
021300         15  HF-DAT-TT-E         PIC  X(001).                     WTGSDR00
021400       10  FILLER                PIC  X(001)  VALUE '.'.          WTGSDR00
021500       10  HF-DAT-MM.                                             WTGSDR00
021600         15  HF-DAT-MM-Z         PIC  X(001).                     WTGSDR00
021700         15  HF-DAT-MM-E         PIC  X(001).                     WTGSDR00
021800       10  FILLER                PIC  X(001)  VALUE '.'.          WTGSDR00
021900       10  HF-DAT-JHJJ           PIC  X(004).                     WTGSDR00
022000                                                                  WTGSDR00
022100     05  HF-DNR-DIS              PIC  9(011).                     WTGSDR00
022200                                                                  WTGSDR00
022300**** ACHTUNG: LÄNGE WIE SDR00-TEXT!                               WTGSDR00
022400     05  HF-BARC-INIT            PIC  X(180).                     WTGSDR00
022500                                                                  WTGSDR00
022600     05  HF-TEXT-REPORT-ID       PIC  X(026).                     WTGSDR00
022700     05  HF-TEXT-XPOS            PIC S9(5)V USAGE COMP-3.         WTGSDR00
022800     05  HF-TEXT-YPOS            PIC S9(5)V USAGE COMP-3.         WTGSDR00
022900     05  HF-TEXT-LEN-VON         PIC S9(5)V USAGE COMP-3.         WTGSDR00
023000     05  HF-TEXT-LEN-BIS         PIC S9(5)V USAGE COMP-3.         WTGSDR00
023100     05  HF-TEXT-ZEILENTEXT      PIC  X(180).                     WTGSDR00
023200                                                                  WTGSDR00
023300     05  HF-TEXT-ABRDAT          PIC  X(010).                     WTGSDR00
023400     05  FILLER            REDEFINES  HF-TEXT-ABRDAT.             WTGSDR00
023500       10  HF-TEXT-ABRDAT-1      PIC  X(001).                     WTGSDR00
023600       10  HF-TEXT-ABRDAT-2      PIC  X(001).                     WTGSDR00
023700       10  HF-TEXT-ABRDAT-3      PIC  X(001).                     WTGSDR00
023800       10  HF-TEXT-ABRDAT-4      PIC  X(001).                     WTGSDR00
023900       10  HF-TEXT-ABRDAT-5      PIC  X(001).                     WTGSDR00
024000       10  HF-TEXT-ABRDAT-6      PIC  X(001).                     WTGSDR00
024100       10  HF-TEXT-ABRDAT-7      PIC  X(001).                     WTGSDR00
024200       10  HF-TEXT-ABRDAT-8      PIC  X(001).                     WTGSDR00
024300       10  HF-TEXT-ABRDAT-9      PIC  X(001).                     WTGSDR00
024400       10  HF-TEXT-ABRDAT-10     PIC  X(001).                     WTGSDR00
024500                                                                  WTGSDR00
024600     05  HF-COLD-SATZ.                                            WTGSDR00
024700       10  HF-COLD-RID           PIC  X(026).                     WTGSDR00
024800       10  FILLER                PIC  X(001)  VALUE SPACES.       WTGSDR00
024900       10  HF-COLD-BTYP          PIC  X(004).                     WTGSDR00
025000       10  FILLER                PIC  X(001)  VALUE SPACES.       WTGSDR00
025100       10  HF-COLD-DNR           PIC  9(011).                     WTGSDR00
025200       10  FILLER                PIC  X(001)  VALUE SPACES.       WTGSDR00
025300       10  HF-COLD-INST          PIC  X(002).                     WTGSDR00
025400       10  FILLER                PIC  X(001)  VALUE SPACES.       WTGSDR00
025500       10  HF-COLD-KZ-BEI-LEI    PIC  X(001).                     WTGSDR00
025600       10  FILLER                PIC  X(001)  VALUE SPACES.       WTGSDR00
025700       10  HF-COLD-DEP-OE        PIC  X(004).                     WTGSDR00
025800                                                                  WTGSDR00
025900     05  HF-PSK-ADR-ZEI-NR       PIC  9(003)  PACKED-DECIMAL      WTGSDR00
026000                                              VALUE ZERO.         WTGSDR00
026100                                                                  WTGSDR00
026200     05  HF-DBL                               COMP-2.             WTGSDR00
026300     05  HF-DBL-X          REDEFINES  HF-DBL                      WTGSDR00
026400                                 PIC  X(008).                     WTGSDR00
026500                                                                  WTGSDR00
026600     05  HF-SPRACHE-B            PIC S9(004)  BINARY SYNC.        WTGSDR00
026700     05  HF-SPRACHE              PIC  X(001).                     WTGSDR00
026800                                                                  WTGSDR00
026900**** BLWE / POSTLEITZAHL UND VERSANDART:                          WTGSDR00
027000     05  HF-BLWESCHL             PIC  X(035).                     WTGSDR00
027100                                                                  WTGSDR00
027200     05  HF-BLWESCHL-ADR   REDEFINES  HF-BLWESCHL.                WTGSDR00
027300       10  HF-PLZ-ADR            PIC  X(004).                     WTGSDR00
027400       10  FILLER                PIC  X(029).                     WTGSDR00
027500       10  HF-VERS-ADR           PIC  X(002).                     WTGSDR00
027600                                                                  WTGSDR00
027700     05  HF-BLWESCHL-EOE   REDEFINES  HF-BLWESCHL.                WTGSDR00
027800       10  HF-PLZ-EOE            PIC  X(008).                     WTGSDR00
027900       10  FILLER                PIC  X(027).                     WTGSDR00
028000                                                                  WTGSDR00
028100     05  HF-PLZ                  PIC  X(008).                     WTGSDR00
028200     05  HF-VERS                 PIC  X(002).                     WTGSDR00
028300                                                                  WTGSDR00
028400     05  HF-KV22                 PIC S9(004)  BINARY SYNC.        WTGSDR00
028500     05  HF-KV22-LEN             PIC  9(009)  BINARY SYNC         WTGSDR00
028600                                              VALUE  2.           WTGSDR00
028700                                                                  WTGSDR00
028800*                       *  BELEGUNTERDRÜCKUNG                     WTGSDR00
028900     05  HF-UGB-ALT              PIC  X(004)  VALUE LOW-VALUES.   WTGSDR00
029000     05  HF-BTYP-ALT             PIC  X(004)  VALUE LOW-VALUES.   WTGSDR00
029100     05  HF-BU-NAME              PIC  X(040).                     WTGSDR00
029200     05  HF-GESCHAEFTSFALL       PIC  X(004).                     WTGSDR00
029300     05  HF-MANDANT              PIC  X(008).                     WTGSDR00
029400     05  HF-GILT-VON             PIC  X(010).                     WTGSDR00
029500     05  HF-GILT-BIS             PIC  X(010).                     WTGSDR00
029600     05  HF-DT-TS-DATUM          PIC  X(010).                     WTGSDR00
029700     05  HF-BEUN-JN              PIC  X(001).                     WTGSDR00
029800      88 BEUN-J                  VALUE 'J'.                       WTGSDR00
029900      88 BEUN-N                  VALUE 'N'.                       WTGSDR00
030000                                                                  WTGSDR00
030100*                       *  KONVERTIEREN ZU BIT-DARST. (DCKONV22)  WTGSDR00
030200                                                                  WTGSDR00
030300     05  HF-KV22-BITS.                                            WTGSDR00
030400       10  HF-KV22-HI-BITS       PIC  9(008).                     WTGSDR00
030500       10  FILLER          REDEFINES  HF-KV22-HI-BITS.            WTGSDR00
030600         15  HF-KV22-HIBIT-128   PIC  9(001).                     WTGSDR00
030700         15  HF-KV22-HIBIT-64    PIC  9(001).                     WTGSDR00
030800         15  HF-KV22-HIBIT-32    PIC  9(001).                     WTGSDR00
030900         15  HF-KV22-HIBIT-16    PIC  9(001).                     WTGSDR00
031000         15  HF-KV22-HIBIT-08    PIC  9(001).                     WTGSDR00
031100         15  HF-KV22-HIBIT-04    PIC  9(001).                     WTGSDR00
031200         15  HF-KV22-HIBIT-02    PIC  9(001).                     WTGSDR00
031300         15  HF-KV22-HIBIT-01    PIC  9(001).                     WTGSDR00
031400                                                                  WTGSDR00
031500       10  HF-KV22-LO-BITS       PIC  9(008).                     WTGSDR00
031600       10  FILLER          REDEFINES  HF-KV22-LO-BITS.            WTGSDR00
031700         15  HF-KV22-LOBIT-128   PIC  9(001).                     WTGSDR00
031800         15  HF-KV22-LOBIT-64    PIC  9(001).                     WTGSDR00
031900         15  HF-KV22-LOBIT-32    PIC  9(001).                     WTGSDR00
032000         15  HF-KV22-LOBIT-16    PIC  9(001).                     WTGSDR00
032100         15  HF-KV22-LOBIT-08    PIC  9(001).                     WTGSDR00
032200         15  HF-KV22-LOBIT-04    PIC  9(001).                     WTGSDR00
032300         15  HF-KV22-LOBIT-02    PIC  9(001).                     WTGSDR00
032400         15  HF-KV22-LOBIT-01    PIC  9(001).                     WTGSDR00
032500                                                                  WTGSDR00
032600*                      *  - DCTABVI0-RC                           WTGSDR00
032700     05  HF-CTBIFEKZ-X2.                                          WTGSDR00
032800       10 HF-CTBIFEKZ-X          PIC  X(001).                     WTGSDR00
032900       10 FILLER                 PIC  X(001)      VALUE X'0F'.    WTGSDR00
033000     05  HF-CTBIFEKZ-P     REDEFINES  HF-CTBIFEKZ-X2.             WTGSDR00
033100       10 FILLER                 PIC  9(003)      PACKED-DECIMAL. WTGSDR00
033200                                                                  WTGSDR00
033300     05  HF-CTBIFEKZ-N           PIC  9(003).                     WTGSDR00
033400     05  FILLER            REDEFINES  HF-CTBIFEKZ-N.              WTGSDR00
033500       10 FILLER                 PIC  9(001).                     WTGSDR00
033600       10 HF-CTBIFEKZ            PIC  9(002).                     WTGSDR00
033700                                                                  WTGSDR00
033800*                       *  DB2-HILFS-FELDER                       WTGSDR00
033900     05  HF-SEITEN-ANZ           PIC S9(005)V     PACKED-DECIMAL. WTGSDR00
034000*                       *  Zusatzvereinbarung elektr.Belegversand WTGSDR00
034100*                       *  oder Belegunterdrückung                WTGSDR00
034200     05  HF-ELBE                 PIC X(001)       VALUE SPACE.    WTGSDR00
034300       88  ELBE-J                                 VALUE '1'.      WTGSDR00
034400       88  ELBE-N                                 VALUE SPACE.    WTGSDR00
034500                                                                  WTGSDR00
034600     05  SW-ZUSVB-VORH           PIC X(001)       VALUE SPACE.    WTGSDR00
034700       88  ZUSVB-VORH-J                           VALUE 'J'.      WTGSDR00
034800       88  ZUSVB-VORH-N                           VALUE 'N'.      WTGSDR00
034900                                                                  WTGSDR00
035000*                       *  WG4DEPOT-DATEN ERFOLGREICH EINGELESEN  WTGSDR00
035100     05  SW-SEL-WG4DEPOT         PIC X(001)   VALUE SPACE.        WTGSDR00
035200       88  SEL-WG4DEPOT-NOREAD                VALUE '0'.          WTGSDR00
035300       88  SEL-WG4DEPOT-OK                    VALUE 'J'.          WTGSDR00
035400       88  SEL-WG4DEPOT-NOK                   VALUE 'N'.          WTGSDR00
035500                                                                  WTGSDR00
035600     05  HF-SEL-DUMMY            PIC  X(001).                     WTGSDR00
035700                                                                  WTGSDR00
035800*                       *  DRUCK-FELDER                           WTGSDR00
035900     05  DR-RPID                 PIC  X(026).                     WTGSDR00
036000     05  DR-BETY                 PIC  X(004).                     WTGSDR00
036100     05  DR-VERS                 PIC  X(002).                     WTGSDR00
036200                                                                  WTGSDR00
036300     05  DR-TEXT                 PIC  X(079).                     WTGSDR00
036400       88  DR-TEXT-VTAB-NOTF   VALUE                              WTGSDR00
036500          'VERSANDART NICHT IN VERSANDART-TABELLE'.               WTGSDR00
036600       88  DR-TEXT-VTAB-NOTF-K VALUE                              WTGSDR00
036700          'VERSANDART NICHT IN VERSANDART-TABELLE - AUF "02" KORRIWTGSDR00
036800-         'GIERT'.                                                WTGSDR00
036900       88  DR-TEXT-VTAB-NOEX-K VALUE                              WTGSDR00
037000          'KEINE VERSANDART ANGEGEBEN - AUF "02" KORRIGIERT'.     WTGSDR00
037100       88  DR-TEXT-VTAB-ERR    VALUE                              WTGSDR00
037200          'FEHLER VTAB'.                                          WTGSDR00
037300       88  DR-TEXT-NODAT       VALUE                              WTGSDR00
037400          'ONLINE-VA: KEINE DATEN VORHANDEN'.                     WTGSDR00
037500       88  DR-TEXT-SPRACHE     VALUE                              WTGSDR00
037600          'FALSCHE SPRACHE'.                                      WTGSDR00
037700     SKIP3                                                        WTGSDR00
037800     SKIP3                                                        WTGSDR00
037900*                       *  KONSTANTE                              WTGSDR00
038000     05  KC-TNAME-VERSAND        PIC  X(018)                      WTGSDR00
038100         VALUE  'VERSANDARTENGRUPPE'.                             WTGSDR00
038200     05  KC-TNAME-MDEP           PIC  X(017)                      WTGSDR00
038300         VALUE  'MAUVE_DEPOT_BAWAG'.                              WTGSDR00
038400     05  KC-DRUS-KEY-DEFAULT     PIC  X(016)                      WTGSDR00
038500         VALUE  '==DEFAULT=='.                                    WTGSDR00
038600                                                                  WTGSDR00
038700     05  KC-GSVERS               PIC  X(010)                      WTGSDR00
038800                               VALUE 'GS-VERSAND'.                WTGSDR00
038900                                                                  WTGSDR00
039000                                                                  WTGSDR00
039100     05  KC-STPOST-G             PIC  X(012)                      WTGSDR00
039200                               VALUE 'STAMMPOSTAMT'.              WTGSDR00
039300                                                                  WTGSDR00
039400     05  KC-STPOST-K             PIC  X(012)                      WTGSDR00
039500                               VALUE 'Stammpostamt'.              WTGSDR00
039600                                                                  WTGSDR00
039700     05  KC-ZT-PBON.                                              WTGSDR00
039800       10  FILLER                PIC  X(010)                      WTGSDR00
039900                               VALUE 'Privatbon'.                 WTGSDR00
040000       10  HF-ZT-PBON-DNR        PIC  Z(007).                     WTGSDR00
040100                                                                  WTGSDR00
040200     05  KC-ZT-WBON.                                              WTGSDR00
040300       10  FILLER                PIC  X(015)                      WTGSDR00
040400                               VALUE 'Wertpapier-Bon'.            WTGSDR00
040500       10  HF-ZT-WBON-DNR        PIC  Z(007).                     WTGSDR00
040600                                                                  WTGSDR00
040700     05  KC-ZT-VPLA.                                              WTGSDR00
040800       10  FILLER                PIC  X(020)                      WTGSDR00
040900                               VALUE 'Privat-Vorsorgeplan'.       WTGSDR00
041000       10  HF-ZT-VPLA-DNR        PIC  Z(007).                     WTGSDR00
041100                                                                  WTGSDR00
041200     05  KC-ZT-NDEP.                                              WTGSDR00
041300       10  FILLER                PIC  X(013)                      WTGSDR00
041400                               VALUE 'Nummerndepot'.              WTGSDR00
041500       10  HF-ZT-NDEP-DNR        PIC  Z(007).                     WTGSDR00
041600                                                                  WTGSDR00
041700     05  KC-ZT-EFFK.                                              WTGSDR00
041800       10  FILLER                PIC  X(015)                      WTGSDR00
041900                               VALUE 'Effektenschein'.            WTGSDR00
042000       10  HF-ZT-EFFK-DNR        PIC  Z(007).                     WTGSDR00
042100                                                                  WTGSDR00
042200     05  KC-ZT-EKG.                                               WTGSDR00
042300       10  FILLER                PIC  X(004)                      WTGSDR00
042400                               VALUE 'EKG'.                       WTGSDR00
042500       10  HF-ZT-EKG-DNR         PIC  Z(007).                     WTGSDR00
042600                                                                  WTGSDR00
042700     05  KC-ZT-DNRT.                                              WTGSDR00
042800       10  FILLER                PIC  X(013)                      WTGSDR00
042900                               VALUE 'Depotnummer:'.              WTGSDR00
043000       10  HF-ZT-DNRT-DNR        PIC  Z(011).                     WTGSDR00
043100     EJECT                                                        WTGSDR00
043200*                                                                 WTGSDR00
043300***      ALLGEMEINE PROGRAMMSCHALTER                              WTGSDR00
043400*                                                                 WTGSDR00
043500     SKIP2                                                        WTGSDR00
043600 01  PROGRAMM-SCHALTER.                                           WTGSDR00
043700                                                                  WTGSDR00
043800*                       *  VERSANDART-EINTRAG GEFUNDEN?           WTGSDR00
043900     05  HF-VTAB-SUCHE           PIC  9(001)  VALUE 1.            WTGSDR00
044000       88  VTAB-OKAY           VALUE  0.                          WTGSDR00
044100       88  VTAB-NOTF           VALUE  1.                          WTGSDR00
044200       88  VTAB-NOTF-KORR      VALUE  2.                          WTGSDR00
044300       88  VTAB-NOEX-KORR      VALUE  3.                          WTGSDR00
044400       88  VTAB-NOK            VALUE  1 THRU 9.                   WTGSDR00
044500                                                                  WTGSDR00
044600*                       *  SELECT-DRUCKER: RETURNCODE             WTGSDR00
044700     05  HF-DRUCKER-SEL-STAT     PIC  9(001)  VALUE 1.            WTGSDR00
044800       88  DRUCKER-OKAY        VALUE  0.                          WTGSDR00
044900       88  DRUCKER-NOTF        VALUE  1.                          WTGSDR00
045000       88  DRUCKER-NOK         VALUE  1 THRU 9.                   WTGSDR00
045100                                                                  WTGSDR00
045200*                       *  AUSGEBEN BARCODE                       WTGSDR00
045300     05  HF-BARC-JN              PIC  X(001)  VALUE 'J'.          WTGSDR00
045400       88  BARC-J              VALUE 'J'.                         WTGSDR00
045500       88  BARC-N              VALUE 'N'.                         WTGSDR00
045600                                                                  WTGSDR00
045700*                       *  AUSGEBEN COLD-SATZ                     WTGSDR00
045800     05  HF-COLD-JN              PIC  X(001)  VALUE 'J'.          WTGSDR00
045900       88  COLD-J              VALUE 'J'.                         WTGSDR00
046000       88  COLD-N              VALUE 'N'.                         WTGSDR00
046100                                                                  WTGSDR00
046200*                       *  KRITERIEN FÜR AUSGABEFILE              WTGSDR00
046300*                       *  KUVERTIERUNGSART                       WTGSDR00
046400     05  HF-KUVERT               PIC  X(002).                     WTGSDR00
046500       88  KUVERT-AUTO         VALUE 'A4'.                        WTGSDR00
046600       88  KUVERT-MAN          VALUE 'MA'.                        WTGSDR00
046700       88  KUVERT-FAX          VALUE 'FX'.                        WTGSDR00
046800       88  KUVERT-ELBE         VALUE 'EL'.                        WTGSDR00
046900                                                                  WTGSDR00
047000*                       *  MAND-ID DES DEPOTS IST 036 (HBA)       WTGSDR00
047100     05  SW-DEPOT-036            PIC  X(001)  VALUE 'N'.          WTGSDR00
047200       88  DEPOT-036-J         VALUE 'J'.                         WTGSDR00
047300       88  DEPOT-036-N         VALUE 'N'.                         WTGSDR00
047400                                                                  WTGSDR00
047500*                       *  ZUSÄTZLICH: AUSGABE ALS PDF            WTGSDR00
047600     05  SW-PDF                  PIC  X(001)  VALUE 'N'.          WTGSDR00
047700       88  PDF-J               VALUE 'J'.                         WTGSDR00
047800       88  PDF-N               VALUE 'N'.                         WTGSDR00
047900                                                                  WTGSDR00
048000*                       *  PAPIERFORMAT (HOCH/QUER)               WTGSDR00
048100     05  HF-PFMT                 PIC  X(001).                     WTGSDR00
048200       88  PFMT-H              VALUE 'H'.                         WTGSDR00
048300       88  PFMT-Q              VALUE 'Q'.                         WTGSDR00
048400                                                                  WTGSDR00
048500*                       *  INSTITUT                               WTGSDR00
048600     05  HF-INST                 PIC  X(008).                     WTGSDR00
048700       88  INST-00             VALUE 'BAWAG', 'SERVICE'.          WTGSDR00
048800       88  INST-10             VALUE 'PSK'.                       WTGSDR00
048900       88  INST-01             VALUE 'SPARDA'.                    WTGSDR00
049000       88  INST-09             VALUE 'EASYBANK', '036'.           WTGSDR00
049100                                                                  WTGSDR00
049200*                       *  ÜBERGEORDNETER BELEG                   WTGSDR00
049300*                       *  -> ACHTUNG: BEI 'ELBE':                WTGSDR00
049400*                       *     *ALLE* ZUGEHÖRIGEN BELEGTYPEN       WTGSDR00
049500*                       *     AUCH BEI 'ELBE-BELEG-TYP' EINTRAGEN!WTGSDR00
049600     05  HF-BELEG-UEB            PIC  X(004).                     WTGSDR00
049700       88  ELBE-BELEG-UEB      VALUE 'DAKL'                       WTGSDR00
049800                                     'DUAN'                       WTGSDR00
049900                                     'AVIS'                       WTGSDR00
050000                                     'AVIV'                       WTGSDR00
050100                                     'AVIA'.                      WTGSDR00
050200                                                                  WTGSDR00
050300*                       *  BELEGTYP                               WTGSDR00
050400*                       *  -> ACHTUNG: BEI 'ELBE' DEN ZUGEHÖRIGEN WTGSDR00
050500*                       *     ÜBERGEORDNETEN BELEGTYP AUCH BEI    WTGSDR00
050600*                       *    'ELBE-BELEG-UEB' EINTRAGEN!          WTGSDR00
050700     05  HF-BELEG-TYP            PIC  X(004).                     WTGSDR00
050800       88  ELBE-BELEG-TYP      VALUE 'DAKL'                       WTGSDR00
050900                                     'DAUB'                       WTGSDR00
051000                                     'DERE'                       WTGSDR00
051100                                     'DLIE'                       WTGSDR00
051200                                     'DREC'                       WTGSDR00
051300                                     'AVIS'                       WTGSDR00
051400                                     'AVIV'                       WTGSDR00
051500                                     'AVIA'.                      WTGSDR00
051600     EJECT                                                        WTGSDR00
051700*                                                                 WTGSDR00
051800***      TABELLEN-HILFSFELDER                                     WTGSDR00
051900*                                                                 WTGSDR00
052000     SKIP3                                                        WTGSDR00
052100 01  TAB-H.                                                       WTGSDR00
052200                                                                  WTGSDR00
052300     05  TDNL-ANZ-ALLOC          PIC S9(009)  BINARY VALUE ZERO.  WTGSDR00
052400     05  TDNL-ANZ-AKT            PIC S9(009)  BINARY VALUE ZERO.  WTGSDR00
052500     EJECT                                                        WTGSDR00
052600*                                                                 WTGSDR00
052700***      VERSANDARTEN-TABELLE                                     WTGSDR00
052800*                                                                 WTGSDR00
052900     SKIP2                                                        WTGSDR00
053000 01  TAB-V-S.                                                     WTGSDR00
053100                                                                  WTGSDR00
053200     05  TAB-V                   OCCURS           0 TO :TV-MAX:   WTGSDR00
053300                                 DEPENDING ON     TV-ANZ          WTGSDR00
053400                                 ASCENDING KEY    TVRSD           WTGSDR00
053500                                 INDEXED BY       TV-I.           WTGSDR00
053600                                                                  WTGSDR00
053700       10  TVRSD                 PIC  X(002)      VALUE  SPACES.  WTGSDR00
053800       10  TVSEG                 PIC  X(007)      VALUE  SPACES.  WTGSDR00
053900       10  TVGRU                 PIC  X(003)      VALUE  SPACES.  WTGSDR00
054000       10  TVUPO                 PIC  X(001)      VALUE  SPACES.  WTGSDR00
054100       10  TVSMIN                PIC  9(005)      PACKED-DECIMAL  WTGSDR00
054200                                                  VALUE  ZERO.    WTGSDR00
054300       10  TVSMAX                PIC  9(005)      PACKED-DECIMAL  WTGSDR00
054400                                                  VALUE  ZERO.    WTGSDR00
054500     SKIP2                                                        WTGSDR00
054600 01  TAB-V-H.                                                     WTGSDR00
054700                                                                  WTGSDR00
054800     05  TV-ANZ                  PIC  9(008)      BINARY SYNC     WTGSDR00
054900                                                  VALUE  ZERO.    WTGSDR00
055000     05  HF-TV-SEITE-X.                                           WTGSDR00
055100       10  HF-TV-SEITE           PIC  9(005).                     WTGSDR00
055200     EJECT                                                        WTGSDR00
055300*                                                                 WTGSDR00
055400***      TABELLE BELEGUNTERDRÜCKUNGEN                             WTGSDR00
055500*                                                                 WTGSDR00
055600     SKIP2                                                        WTGSDR00
055700 01  TAB-BU-S.                                                    WTGSDR00
055800                                                                  WTGSDR00
055900     05  TAB-BU                  OCCURS           0 TO :TBU-MAX:  WTGSDR00
056000                                 DEPENDING ON     TBU-ANZ         WTGSDR00
056100                                 INDEXED BY       TBU-I.          WTGSDR00
056200                                                                  WTGSDR00
056300       10  TBUNAME               PIC  X(040)      VALUE  SPACES.  WTGSDR00
056400       10  TBUGESCHFALL          PIC  X(004)      VALUE  SPACES.  WTGSDR00
056500       10  TBUMANDANT            PIC  X(008)      VALUE  SPACES.  WTGSDR00
056600       10  TBUGILTVON            PIC  X(010)      VALUE  SPACES.  WTGSDR00
056700       10  TBUGILTBIS            PIC  X(010)      VALUE  SPACES.  WTGSDR00
056800                                                                  WTGSDR00
056900     SKIP2                                                        WTGSDR00
057000 01  TAB-BU-H.                                                    WTGSDR00
057100                                                                  WTGSDR00
057200     05  TBU-ANZ                 PIC  9(008)      BINARY SYNC     WTGSDR00
057300                                                  VALUE  ZERO.    WTGSDR00
057400     EJECT                                                        WTGSDR00
057500*                                                                 WTGSDR00
057600***      TABELLE BELEGUNTERDRÜCKUNGEN - AUSNAHMEN                 WTGSDR00
057700*                                                                 WTGSDR00
057800     SKIP2                                                        WTGSDR00
057900 01  TAB-BUA-S.                                                   WTGSDR00
058000                                                                  WTGSDR00
058100     05  TAB-BUA                 OCCURS           0 TO :TBU-MAX:  WTGSDR00
058200                                 DEPENDING ON     TBUA-ANZ        WTGSDR00
058300                                 INDEXED BY       TBUA-I.         WTGSDR00
058400                                                                  WTGSDR00
058500       10  TBUAGESCHFALL         PIC  X(004)      VALUE  SPACES.  WTGSDR00
058600                                                                  WTGSDR00
058700     SKIP2                                                        WTGSDR00
058800 01  TAB-BUA-H.                                                   WTGSDR00
058900                                                                  WTGSDR00
059000     05  TBUA-ANZ                PIC  9(008)      BINARY SYNC     WTGSDR00
059100                                                  VALUE  ZERO.    WTGSDR00
059200     EJECT                                                        WTGSDR00
059300*                                                                 WTGSDR00
059400***      D A T E I  -  V E R A R B E I T U N G                    WTGSDR00
059500*                                                                 WTGSDR00
059600     SKIP3                                                        WTGSDR00
059700*                                                                 WTGSDR00
059800***      PARAMETERLEISTE DCFILE00  -  DATEI-ZUGRIFFE              WTGSDR00
059900*                                                                 WTGSDR00
060000     SKIP2                                                        WTGSDR00
060100 01  CDFILE00.                                                    WTGSDR00
060200                                                                  WTGSDR00
060300     COPY  CDFILE00.                                              WTGSDR00
060400     EJECT                                                        WTGSDR00
060500*                                                                 WTGSDR00
060600***      VERARBEITUNGS-TABELLE DCFILE00  -  DATEI-ZUGRIFFE        WTGSDR00
060700*                                                                 WTGSDR00
060800     SKIP2                                                        WTGSDR00
060900 01  TAB-FILE-D.                                                  WTGSDR00
061000                                                                  WTGSDR00
061100     05  PIC  X(021)             VALUE  'KARTE   ,11, ,000,000'.  WTGSDR00
061200     05  PIC  X(021)             VALUE  'EIN01   ,11, ,000,000'.  WTGSDR00
061300     05  PIC  X(021)             VALUE  'AUS01   ,31, ,000,000'.  WTGSDR00
061400     05  PIC  X(021)             VALUE  'AUS02   ,31, ,000,000'.  WTGSDR00
061500     05  PIC  X(021)             VALUE  'AUS03   ,31, ,000,000'.  WTGSDR00
061600     05  PIC  X(021)             VALUE  'AUS04   ,31, ,000,000'.  WTGSDR00
061700     05  PIC  X(021)             VALUE  'AUS05   ,31, ,000,000'.  WTGSDR00
061800     05  PIC  X(021)             VALUE  'AUS06   ,31, ,000,000'.  WTGSDR00
061900     05  PIC  X(021)             VALUE  'AUS07   ,31, ,000,000'.  WTGSDR00
062000     05  PIC  X(021)             VALUE  'AUS08   ,31, ,000,000'.  WTGSDR00
062100     05  PIC  X(021)             VALUE  'AUS09   ,31, ,000,000'.  WTGSDR00
062200     05  PIC  X(021)             VALUE  'AUS10   ,31, ,000,000'.  WTGSDR00
062300     05  PIC  X(021)             VALUE  'AUS11   ,31, ,000,000'.  WTGSDR00
062400     05  PIC  X(021)             VALUE  'AUS12   ,31, ,000,000'.  WTGSDR00
062500     05  PIC  X(021)             VALUE  'AUS13   ,31, ,000,000'.  WTGSDR00
062600     05  PIC  X(021)             VALUE  'AUS14   ,31, ,000,000'.  WTGSDR00
062700     05  PIC  X(021)             VALUE  'AUS15   ,31, ,000,000'.  WTGSDR00
062800     05  PIC  X(021)             VALUE  'AUS16   ,31, ,000,000'.  WTGSDR00
062900     05  PIC  X(021)             VALUE  'AUS17   ,31, ,000,000'.  WTGSDR00
063000     05  PIC  X(021)             VALUE  'AUS18   ,31, ,000,000'.  WTGSDR00
063100     05  PIC  X(021)             VALUE  'AUS19   ,31, ,000,000'.  WTGSDR00
063200     05  PIC  X(021)             VALUE  'AUS20   ,31, ,000,000'.  WTGSDR00
063300     05  PIC  X(021)             VALUE  'AUS21   ,31, ,000,000'.  WTGSDR00
063400     05  PIC  X(021)             VALUE  'AUS22   ,31, ,000,000'.  WTGSDR00
063500     05  PIC  X(021)             VALUE  'AUS23   ,31, ,000,000'.  WTGSDR00
063600     05  PIC  X(021)             VALUE  'AUS24   ,31, ,000,000'.  WTGSDR00
063700     05  PIC  X(021)             VALUE  'AUS25   ,31, ,000,000'.  WTGSDR00
063800     05  PIC  X(021)             VALUE  'AUS26   ,31, ,000,000'.  WTGSDR00
063900     05  PIC  X(021)             VALUE  'AUS27   ,31, ,000,000'.  WTGSDR00
064000     05  PIC  X(021)             VALUE  'AUS28   ,31, ,000,000'.  WTGSDR00
064100     SKIP2                                                        WTGSDR00
064200 01  TAB-FILE-H.                                                  WTGSDR00
064300                                                                  WTGSDR00
064400     05  TAB-FILE-MAX            PIC  9(008)      BINARY          WTGSDR00
064500                                                  VALUE  ZERO.    WTGSDR00
064600     EJECT                                                        WTGSDR00
064700*                                                                 WTGSDR00
064800***      STATUS-CODES FÜR PRÜFEN DATEI-/DB2-ZUGRIFFE              WTGSDR00
064900*                                                                 WTGSDR00
065000     SKIP2                                                        WTGSDR00
065100 01  STATUS-CODES.                                                WTGSDR00
065200     SKIP2                                                        WTGSDR00
065300     05  KARTE-STATUS            PIC  X(001)      VALUE '0'.      WTGSDR00
065400       88  KARTE-OKAY            VALUE  '0'.                      WTGSDR00
065500       88  KARTE-EOF             VALUE  '1'.                      WTGSDR00
065600       88  KARTE-NOT             VALUE  '2'.                      WTGSDR00
065700       88  KARTE-DUP             VALUE  '3'.                      WTGSDR00
065800       88  KARTE-NOK             VALUE  '1' THRU '9'.             WTGSDR00
065900     SKIP2                                                        WTGSDR00
066000     05  EIN01-STATUS            PIC  X(001)      VALUE '0'.      WTGSDR00
066100       88  EIN01-OKAY            VALUE  '0'.                      WTGSDR00
066200       88  EIN01-EOF             VALUE  '1'.                      WTGSDR00
066300       88  EIN01-NOT             VALUE  '2'.                      WTGSDR00
066400       88  EIN01-DUP             VALUE  '3'.                      WTGSDR00
066500       88  EIN01-NOK             VALUE  '1' THRU '9'.             WTGSDR00
066600     SKIP2                                                        WTGSDR00
066700     05  CURSOR-AUFRUF           PIC  X(001)      VALUE 'F'.      WTGSDR00
066800       88  CURSOR-FIRST          VALUE  'F'.                      WTGSDR00
066900       88  CURSOR-NEXT           VALUE  'N'.                      WTGSDR00
067000       88  CURSOR-END            VALUE  'E'.                      WTGSDR00
067100     SKIP2                                                        WTGSDR00
067200     05  CURSOR-STATUS           PIC  X(001)      VALUE '0'.      WTGSDR00
067300       88  CURSOR-OKAY           VALUE  '0'.                      WTGSDR00
067400       88  CURSOR-EOF            VALUE  '1'.                      WTGSDR00
067500       88  CURSOR-NOK            VALUE  '1' THRU '9'.             WTGSDR00
067600     SKIP2                                                        WTGSDR00
067700     05  CUR-H01-B-STATUS        PIC  X(001)      VALUE '0'.      WTGSDR00
067800       88  CUR-H01-B-OKAY        VALUE  '0'.                      WTGSDR00
067900       88  CUR-H01-B-EOF         VALUE  '1'.                      WTGSDR00
068000       88  CUR-H01-B-NOK         VALUE  '1' THRU '9'.             WTGSDR00
068100     SKIP2                                                        WTGSDR00
068200     05  CUR-H01-O-STATUS        PIC  X(001)      VALUE '0'.      WTGSDR00
068300       88  CUR-H01-O-OKAY        VALUE  '0'.                      WTGSDR00
068400       88  CUR-H01-O-EOF         VALUE  '1'.                      WTGSDR00
068500       88  CUR-H01-O-NOK         VALUE  '1' THRU '9'.             WTGSDR00
068600     SKIP2                                                        WTGSDR00
068700     05  STDA-00-AUFRUF          PIC  X(001)      VALUE 'F'.      WTGSDR00
068800       88  STDA-00-FIRST         VALUE  'F'.                      WTGSDR00
068900       88  STDA-00-NEXT          VALUE  'N'.                      WTGSDR00
069000       88  STDA-00-END           VALUE  'E'.                      WTGSDR00
069100     SKIP2                                                        WTGSDR00
069200     05  STDA-00-STATUS          PIC  X(001)      VALUE '0'.      WTGSDR00
069300       88  STDA-00-OKAY          VALUE  '0'.                      WTGSDR00
069400       88  STDA-00-NOTF          VALUE  '1'.                      WTGSDR00
069500       88  STDA-00-DUPL          VALUE  '2'.                      WTGSDR00
069600       88  STDA-00-NOT-UNIQUE    VALUE  '3'.                      WTGSDR00
069700       88  STDA-00-PARMERR       VALUE  '8'.                      WTGSDR00
069800       88  STDA-00-ABEND         VALUE  '9'.                      WTGSDR00
069900       88  STDA-00-NOK           VALUE  '1' THRU '9'.             WTGSDR00
070000     SKIP2                                                        WTGSDR00
070100     05  STDA-01-AUFRUF          PIC  X(001)      VALUE 'F'.      WTGSDR00
070200       88  STDA-01-FIRST         VALUE  'F'.                      WTGSDR00
070300       88  STDA-01-NEXT          VALUE  'N'.                      WTGSDR00
070400       88  STDA-01-END           VALUE  'E'.                      WTGSDR00
070500     SKIP2                                                        WTGSDR00
070600     05  STDA-01-STATUS          PIC  X(001)      VALUE '0'.      WTGSDR00
070700       88  STDA-01-OKAY          VALUE  '0'.                      WTGSDR00
070800       88  STDA-01-NOTF          VALUE  '1'.                      WTGSDR00
070900       88  STDA-01-DUPL          VALUE  '2'.                      WTGSDR00
071000       88  STDA-01-NOT-UNIQUE    VALUE  '3'.                      WTGSDR00
071100       88  STDA-01-PARMERR       VALUE  '8'.                      WTGSDR00
071200       88  STDA-01-ABEND         VALUE  '9'.                      WTGSDR00
071300       88  STDA-01-NOK           VALUE  '1' THRU '9'.             WTGSDR00
071400     EJECT                                                        WTGSDR00
071500*                                                                 WTGSDR00
071600***      S T R U K T U R  -  B E S C H R E I B U N G              WTGSDR00
071700*                                                                 WTGSDR00
071800     SKIP3                                                        WTGSDR00
071900*                                                                 WTGSDR00
072000***      KARTE  -  STEUERKARTE                                    WTGSDR00
072100*                                                                 WTGSDR00
072200     SKIP2                                                        WTGSDR00
072300 01  K01-STPROT                  PIC  X(022)                      WTGSDR00
072400         VALUE  'STEUERKARTENPROTOKOLL:'.                         WTGSDR00
072500                                                                  WTGSDR00
072600 01  K01-TEXT                    PIC  X(045).                     WTGSDR00
072700     88  K01-EXIST               VALUE  SPACES.                   WTGSDR00
072800     88  K01-NOT-EXIST                                            WTGSDR00
072900         VALUE  'ABEND: KEINE STEUERKARTE EINGELESEN'.            WTGSDR00
073000     88  K01-DUPLICATE                                            WTGSDR00
073100         VALUE  'ABEND: ZU VIELE STEUERKARTEN EINGELESEN'.        WTGSDR00
073200                                                                  WTGSDR00
073300 01  K01-PRUE                    PIC  X(001).                     WTGSDR00
073400     88  K01-PRUE-OKAY           VALUE  '0'.                      WTGSDR00
073500     88  K01-PRUE-ERR            VALUE  '9'.                      WTGSDR00
073600     SKIP3                                                        WTGSDR00
073700*                       *  STEUERKARTE                            WTGSDR00
073800 01  KBER01.                                                      WTGSDR00
073900     05  K01                     PIC  X(080).                     WTGSDR00
074000     05  FILLER            REDEFINES  K01.                        WTGSDR00
074100                                                                  WTGSDR00
074200*                       *  PROGRAMMIDENTIFIKATION                 WTGSDR00
074300       10  K01PROG               PIC  X(008).                     WTGSDR00
074400       10  FILLER                PIC  X(001).                     WTGSDR00
074500                                                                  WTGSDR00
074600*                       *  REPORT-ID                              WTGSDR00
074700       10  K01RPID               PIC  X(026).                     WTGSDR00
074800         88  K01BATCH          VALUE  SPACES.                     WTGSDR00
074900                                                                  WTGSDR00
075000       10  FILLER                PIC  X(001).                     WTGSDR00
075100                                                                  WTGSDR00
075200*                       *  ÜBERGEORDNETER BELEGTYP                WTGSDR00
075300       10  K01UGB                PIC  X(004).                     WTGSDR00
075400       10  FILLER                PIC  X(001).                     WTGSDR00
075500                                                                  WTGSDR00
075600*                       *  VERARBEITUNGSKENNZEICHEN               WTGSDR00
075700       10  K01VAKZ               PIC  X(001).                     WTGSDR00
075800       10  FILLER                PIC  X(001).                     WTGSDR00
075900                                                                  WTGSDR00
076000*                       *  DRUCKER                                WTGSDR00
076100       10  K01DRUCKER            PIC  X(015).                     WTGSDR00
076200       10  FILLER                PIC  X(022).                     WTGSDR00
076300     EJECT                                                        WTGSDR00
076400*                                                                 WTGSDR00
076500***      EIN01 - DEPOTNUMMERN ZU KUNDEN OHNE LEI                  WTGSDR00
076600*                                                                 WTGSDR00
076700     SKIP2                                                        WTGSDR00
076800 01  EBER01.                                                      WTGSDR00
076900                                                                  WTGSDR00
077000     05  E01-DNR                 PIC  9(011).                     WTGSDR00
077100     EJECT                                                        WTGSDR00
077200*                                                                 WTGSDR00
077300***      AUS01..AUS24 - ZWISCHENBESTÄNDE (AUTOM, MAN, FAX, PDF)   WTGSDR00
077400*                                                                 WTGSDR00
077500     SKIP2                                                        WTGSDR00
077600 01  ABER0X.                                                      WTGSDR00
077700                                                                  WTGSDR00
077800     COPY  CWGSDR00.                                              WTGSDR00
077900     EJECT                                                        WTGSDR00
078000*                                                                 WTGSDR00
078100***      ===  DB2  ===                                            WTGSDR00
078200*                                                                 WTGSDR00
078300     SKIP2                                                        WTGSDR00
078400*                                                                 WTGSDR00
078500***      REPORTSPEZIFISCHE DATEN                                  WTGSDR00
078600*                                                                 WTGSDR00
078700     SKIP2                                                        WTGSDR00
078800     EXEC SQL                                                     WTGSDR00
078900       INCLUDE  WGP4INFO                                          WTGSDR00
079000     END-EXEC.                                                    WTGSDR00
079100     EJECT                                                        WTGSDR00
079200*                                                                 WTGSDR00
079300***      BLOCKWECHSELDATEN                                        WTGSDR00
079400*                                                                 WTGSDR00
079500     SKIP2                                                        WTGSDR00
079600     EXEC SQL                                                     WTGSDR00
079700       INCLUDE  WGP4BLWE                                          WTGSDR00
079800     END-EXEC.                                                    WTGSDR00
079900     EJECT                                                        WTGSDR00
080000*                                                                 WTGSDR00
080100***      ZEILENDATEN                                              WTGSDR00
080200*                                                                 WTGSDR00
080300     SKIP2                                                        WTGSDR00
080400     EXEC SQL                                                     WTGSDR00
080500       INCLUDE  WGP4TEXT                                          WTGSDR00
080600     END-EXEC.                                                    WTGSDR00
080700     EJECT                                                        WTGSDR00
080800*                                                                 WTGSDR00
080900***      DRUCKER-USER                                             WTGSDR00
081000*                                                                 WTGSDR00
081100     SKIP2                                                        WTGSDR00
081200     EXEC SQL                                                     WTGSDR00
081300       INCLUDE  WGP4DRUS                                          WTGSDR00
081400     END-EXEC.                                                    WTGSDR00
081500     EJECT                                                        WTGSDR00
081600*                                                                 WTGSDR00
081700***      DB2-Tabelle DEPOT                                        WTGSDR00
081800*                                                                 WTGSDR00
081900     SKIP2                                                        WTGSDR00
082000     EXEC SQL                                                     WTGSDR00
082100       INCLUDE  WG4DEPOT                                          WTGSDR00
082200     END-EXEC.                                                    WTGSDR00
082300     EJECT                                                        WTGSDR00
082400*                                                                 WTGSDR00
082500***    DB2-Tabelle Zusatzvereinbarungen                           WTGSDR00
082600*                                                                 WTGSDR00
082700     SKIP2                                                        WTGSDR00
082800     EXEC SQL                                                     WTGSDR00
082900       INCLUDE  WG4ZUSVB                                          WTGSDR00
083000     END-EXEC.                                                    WTGSDR00
083100     EJECT                                                        WTGSDR00
083200*                                                                 WTGSDR00
083300***    DB2-Tabelle Steuerungstabellen                             WTGSDR00
083400*                                                                 WTGSDR00
083500     SKIP2                                                        WTGSDR00
083600     EXEC SQL                                                     WTGSDR00
083700       INCLUDE  WGM4STDA                                          WTGSDR00
083800     END-EXEC.                                                    WTGSDR00
083900     EJECT                                                        WTGSDR00
084000*                                                                 WTGSDR00
084100***      GEOS DATENPOOL - ALLEGRO KUNDEN / DEPOT                  WTGSDR00
084200*                                                                 WTGSDR00
084300     SKIP2                                                        WTGSDR00
084400     EXEC SQL                                                     WTGSDR00
084500       INCLUDE  WGD4AKDP                                          WTGSDR00
084600     END-EXEC.                                                    WTGSDR00
084700     EJECT                                                        WTGSDR00
084800*                                                                 WTGSDR00
084900***      GEOS DATENPOOL - ALLEGRO KUNDEN                          WTGSDR00
085000*                                                                 WTGSDR00
085100     SKIP2                                                        WTGSDR00
085200     EXEC SQL                                                     WTGSDR00
085300       INCLUDE  WGD4AKUN                                          WTGSDR00
085400     END-EXEC.                                                    WTGSDR00
085500     EJECT                                                        WTGSDR00
085600*                                                                 WTGSDR00
085700***      E X T E R N E   D A T E N                                WTGSDR00
085800*                                                                 WTGSDR00
085900     SKIP3                                                        WTGSDR00
086000 LINKAGE SECTION.                                                 WTGSDR00
086100     SKIP3                                                        WTGSDR00
086200*                                                                 WTGSDR00
086300***      D C F I L E 0 0  -  B E S C H R E I B U N G              WTGSDR00
086400*                                                                 WTGSDR00
086500     SKIP2                                                        WTGSDR00
086600 01  TAB-FILE-S.                                                  WTGSDR00
086700                                                                  WTGSDR00
086800     05  TAB-FILE                OCCURS           1 TO 50         WTGSDR00
086900                                 DEPENDING ON     TAB-FILE-MAX    WTGSDR00
087000                                 INDEXED BY       TFI-I.          WTGSDR00
087100       10  TFI-DDN               PIC  X(008).                     WTGSDR00
087200       10  FILLER                PIC  X(001).                     WTGSDR00
087300       10  TFI-FUNK              PIC  X(001).                     WTGSDR00
087400       10  TFI-SUBF              PIC  X(001).                     WTGSDR00
087500       10  FILLER                PIC  X(001).                     WTGSDR00
087600       10  TFI-SUBFO             PIC  X(001).                     WTGSDR00
087700       10  FILLER                PIC  X(001).                     WTGSDR00
087800       10  TFI-KEYP              PIC  9(003).                     WTGSDR00
087900       10  FILLER                PIC  X(001).                     WTGSDR00
088000       10  TFI-KEYL              PIC  9(003).                     WTGSDR00
088100     EJECT                                                        WTGSDR00
088200*                                                                 WTGSDR00
088300***      TABELLE 'DEPOTNUMMERN FÜR LEI'                           WTGSDR00
088400*                                                                 WTGSDR00
088500     SKIP2                                                        WTGSDR00
088600 01  TAB-DNL-S.                                                   WTGSDR00
088700                                                                  WTGSDR00
088800     05  TAB-DNL                 OCCURS           0 TO :TDNL-MAX: WTGSDR00
088900                                 DEPENDING ON     TDNL-ANZ-AKT    WTGSDR00
089000                                 ASCENDING KEY    TDNL-KEY        WTGSDR00
089100                                 INDEXED BY       TDNL-I.         WTGSDR00
089200                                                                  WTGSDR00
089300       10  TDNL-KEY.                                              WTGSDR00
089400         15  TDNL-DNR            PIC  9(011).                     WTGSDR00
089500     EJECT                                                        WTGSDR00
089600*                                                                 WTGSDR00
089700***      D R U C K  -  B E S C H R E I B U N G                    WTGSDR00
089800*                                                                 WTGSDR00
089900     SKIP3                                                        WTGSDR00
090000 REPORT SECTION.                                                  WTGSDR00
090100     SKIP3                                                        WTGSDR00
090200 RD  RD-DRUCK1                                                    WTGSDR00
090300     LINE  LIMIT     132                                          WTGSDR00
090400     HEADING         001                                          WTGSDR00
090500     FIRST DETAIL    006                                          WTGSDR00
090600     LAST  DETAIL    060                                          WTGSDR00
090700     FOOTING         062                                          WTGSDR00
090800     PAGE  LIMIT     070                                          WTGSDR00
090900     CONTROL         REPORT                                       WTGSDR00
091000     OVERFLOW        REPLACE BY ALL '?'                           WTGSDR00
091100     SUM OVERFLOW    REPLACE BY ALL '?'.                          WTGSDR00
091200     SKIP3                                                        WTGSDR00
091300     SKIP3                                                        WTGSDR00
091400     SKIP3                                                        WTGSDR00
091500*                       *  L I S T E N K O P F                    WTGSDR00
091600 01  D01L1     TYPE  PAGE HEADING.                                WTGSDR00
091700     SKIP3                                                        WTGSDR00
091800     05 LINE   001.                                               WTGSDR00
091900     10 COL    001   VALUE  'GEOS-ZEILENDRUCK -'.                 WTGSDR00
092000     10 COL   +002   VALUE  'FEHLERLISTE'.                        WTGSDR00
092100     10 COL   +002   VALUE  'VOM'.                                WTGSDR00
092200     10 COL   +002   PIC     X(010)     SOURCE  DT-DATUM-I.       WTGSDR00
092300     10 COL    110   PIC     X(008)     SOURCE  PROGNAME.         WTGSDR00
092400     10 COL    120   VALUE  'SEITE'.                              WTGSDR00
092500     10 COL    126   PIC     Z(004)9    SOURCE  PAGE-COUNTER      WTGSDR00
092600                                                OF RD-DRUCK1.     WTGSDR00
092700       SKIP3                                                      WTGSDR00
092800     05 LINE  +002.                                               WTGSDR00
092900     10 COL    008   VALUE  'REPORT-ID'.                          WTGSDR00
093000     10 COL    030   VALUE  'BELEGTYP'.                           WTGSDR00
093100     10 COL    040   VALUE  'VERSANDART'.                         WTGSDR00
093200     10 COL    052   VALUE  'KOMMENTAR'.                          WTGSDR00
093300       SKIP3                                                      WTGSDR00
093400       SKIP3                                                      WTGSDR00
093500       SKIP3                                                      WTGSDR00
093600*                       *  D A T E N Z E I L E                    WTGSDR00
093700 01  D01Z1     TYPE  DETAIL.                                      WTGSDR00
093800       SKIP3                                                      WTGSDR00
093900     05 LINE  +001.                                               WTGSDR00
094000     10 COL    001   PIC     X(026)     SOURCE  DR-RPID.          WTGSDR00
094100     10 COL    032   PIC     X(004)     SOURCE  DR-BETY.          WTGSDR00
094200                                                                  WTGSDR00
094300     10 COL    044   PIC     X(002)     SOURCE  DR-VERS           WTGSDR00
094400                     ABSENT  WHEN       VTAB-NOEX-KORR.           WTGSDR00
094500                                                                  WTGSDR00
094600     10 COL    052   PIC     X(079)     SOURCE  DR-TEXT.          WTGSDR00
094700       SKIP3                                                      WTGSDR00
094800       SKIP3                                                      WTGSDR00
094900       SKIP3                                                      WTGSDR00
095000*                       *  R E P O R T E N D E                    WTGSDR00
095100 01  D01E1     TYPE  REPORT FOOTING.                              WTGSDR00
095200       SKIP3                                                      WTGSDR00
095300     05 LINE  +002.                                               WTGSDR00
095400     10 COL    110   PIC     X(008)     SOURCE  PROGNAME.         WTGSDR00
095500     10 COL    118   VALUE  ' - ENDE'.                            WTGSDR00
095600     EJECT                                                        WTGSDR00
095700*                                                                 WTGSDR00
095800***      P  R  O  Z  E  D  U  R  T  E  I  L                       WTGSDR00
095900*                                                                 WTGSDR00
096000     SKIP3                                                        WTGSDR00
096100 PROCEDURE DIVISION                                               WTGSDR00
096200     .                                                            WTGSDR00
096300     SKIP3                                                        WTGSDR00
096400     EJECT                                                        WTGSDR00
096500*                                                                 WTGSDR00
096600***      H A U P T P R O G R A M M                                WTGSDR00
096700*                                                                 WTGSDR00
096800     SKIP2                                                        WTGSDR00
096900 HAUPTPROGRAMM                                                    WTGSDR00
097000     SECTION.                                                     WTGSDR00
097100                                                                  WTGSDR00
097200     PERFORM  VORLAUF                                             WTGSDR00
097300                                                                  WTGSDR00
097400     PERFORM  VERARBEITUNG                                        WTGSDR00
097500                                                                  WTGSDR00
097600     PERFORM  SCHLUSSROUTINE                                      WTGSDR00
097700     MOVE     ZEROES                TO     RETURN-CODE            WTGSDR00
097800     STOP     RUN.                                                WTGSDR00
097900     EJECT                                                        WTGSDR00
098000*                                                                 WTGSDR00
098100***      U N T E R P R O G R A M M E                              WTGSDR00
098200*                                                                 WTGSDR00
098300     SKIP3                                                        WTGSDR00
098400*                                                                 WTGSDR00
098500***      V O R L A U F                                            WTGSDR00
098600*                                                                 WTGSDR00
098700     SKIP2                                                        WTGSDR00
098800 VORLAUF                                                          WTGSDR00
098900     SECTION.                                                     WTGSDR00
099000                                                                  WTGSDR00
099100     PERFORM    FIXDATEN-INITIALISIEREN                           WTGSDR00
099200     SET        ENV-BATCH           TO     TRUE                   WTGSDR00
099300                                                                  WTGSDR00
099400     MOVE      'DCDATI00'           TO     PROGRAMM               WTGSDR00
099500     CALL       PROGRAMM            USING  CDDATI00               WTGSDR00
099600                                                                  WTGSDR00
099700     MOVE       DT-TS-DATUM         TO     HF-DT-TS-DATUM         WTGSDR00
099800                                                                  WTGSDR00
099900     MOVE       ALL ';'             TO     SDR00-BARC             WTGSDR00
100000     INITIALIZE                            SDR00-BARC             WTGSDR00
100100     MOVE       SDR00-BARC          TO     HF-BARC-INIT           WTGSDR00
100200                                                                  WTGSDR00
100300     PERFORM    OPEN-DCFILE00                                     WTGSDR00
100400                                                                  WTGSDR00
100500     MOVE      'DRUCK1'             TO     DATASET                WTGSDR00
100600     OPEN       OUTPUT  DRUCK1                                    WTGSDR00
100700     INITIATE   RD-DRUCK1                                         WTGSDR00
100800     PERFORM    MERRDRUK                                          WTGSDR00
100900                                                                  WTGSDR00
101000     PERFORM    STEUERKARTE-VERARBEITEN                           WTGSDR00
101100                                                                  WTGSDR00
101200     INITIALIZE CWGSST00                                          WTGSDR00
101300     MOVE       DT-JHJJMMTT         TO     SST00-DFDAT            WTGSDR00
101400     MOVE       PROGNAME            TO     SST00-USER             WTGSDR00
101500                                                                  WTGSDR00
101600     PERFORM    AUFBAUEN-VERSANDARTEN-TAB                         WTGSDR00
101700                                                                  WTGSDR00
101800     MOVE       ZERO                TO     TDNL-ANZ-AKT           WTGSDR00
101900                                           TDNL-ANZ-ALLOC         WTGSDR00
102000                                                                  WTGSDR00
102100     IF         K01BATCH                                          WTGSDR00
102200     THEN                                                         WTGSDR00
102300       PERFORM  AUFBAUEN-BEUN-TAB                                 WTGSDR00
102400       PERFORM  AUFBAUEN-BEUN-AUSN-TAB                            WTGSDR00
102500       PERFORM  AUFBAUEN-TAB-DNL                                  WTGSDR00
102600     END-IF                                                       WTGSDR00
102700                                                                  WTGSDR00
102800     .                                                            WTGSDR00
102900                                                                  WTGSDR00
103000 VORLAUF-END.                                                     WTGSDR00
103100     EXIT.                                                        WTGSDR00
103200     EJECT                                                        WTGSDR00
103300*                                                                 WTGSDR00
103400***      HAUPT-VERARBEITUNG: CURSOR LESEN & AUSWERTEN             WTGSDR00
103500*                                                                 WTGSDR00
103600     SKIP2                                                        WTGSDR00
103700 VERARBEITUNG                                                     WTGSDR00
103800     SECTION.                                                     WTGSDR00
103900                                                                  WTGSDR00
104000     MOVE         SPACES        TO  HF-RPID-ALT                   WTGSDR00
104100                                                                  WTGSDR00
104200     SET          CURSOR-FIRST  TO  TRUE                          WTGSDR00
104300     PERFORM      READNEXT-CURSOR                                 WTGSDR00
104400                                                                  WTGSDR00
104500     IF           SDR00-ONLINE                                    WTGSDR00
104600     THEN                                                         WTGSDR00
104700       EVALUATE   TRUE                                            WTGSDR00
104800       WHEN       CURSOR-NOK    PERFORM  ERR-NODATA               WTGSDR00
104900       WHEN       OTHER         PERFORM  DAZULESEN-DRUCKER        WTGSDR00
105000       END-EVALUATE                                               WTGSDR00
105100     END-IF                                                       WTGSDR00
105200                                                                  WTGSDR00
105300     PERFORM      WITH TEST     BEFORE                            WTGSDR00
105400     UNTIL        CURSOR-NOK                                      WTGSDR00
105500                                                                  WTGSDR00
105600       PERFORM    GRUWE-REPORT-ID                                 WTGSDR00
105700                                                                  WTGSDR00
105800       IF         VTAB-OKAY                                       WTGSDR00
105900       THEN                                                       WTGSDR00
106000         PERFORM  AUSGEBEN-CURSOR-DATEN                           WTGSDR00
106100       END-IF                                                     WTGSDR00
106200                                                                  WTGSDR00
106300       PERFORM    READNEXT-CURSOR                                 WTGSDR00
106400                                                                  WTGSDR00
106500       IF         CURSOR-NOK                                      WTGSDR00
106600       AND        VTAB-OKAY                                       WTGSDR00
106700       THEN                                                       WTGSDR00
106800         PERFORM  ABSCHLUSS-VA                                    WTGSDR00
106900       END-IF                                                     WTGSDR00
107000                                                                  WTGSDR00
107100     END-PERFORM                                                  WTGSDR00
107200                                                                  WTGSDR00
107300     .                                                            WTGSDR00
107400                                                                  WTGSDR00
107500 VERARBEITUNG-END.                                                WTGSDR00
107600     EXIT.                                                        WTGSDR00
107700     EJECT                                                        WTGSDR00
107800*                                                                 WTGSDR00
107900***      S C H L U S S R O U T I N E                              WTGSDR00
108000*                                                                 WTGSDR00
108100     SKIP2                                                        WTGSDR00
108200 SCHLUSSROUTINE                                                   WTGSDR00
108300     SECTION.                                                     WTGSDR00
108400                                                                  WTGSDR00
108500     PERFORM     CLOSE-DCFILE00                                   WTGSDR00
108600                                                                  WTGSDR00
108700     MOVE       'DRUCK1'                    TO     DATASET        WTGSDR00
108800                                                                  WTGSDR00
108900     TERMINATE   RD-DRUCK1                                        WTGSDR00
109000     PERFORM     MERRDRUK                                         WTGSDR00
109100     CLOSE       DRUCK1                                           WTGSDR00
109200                                                                  WTGSDR00
109300     .                                                            WTGSDR00
109400                                                                  WTGSDR00
109500 SCHLUSSROUTINE-END.                                              WTGSDR00
109600     EXIT.                                                        WTGSDR00
109700     EJECT                                                        WTGSDR00
109800*                                                                 WTGSDR00
109900***      NEUE (OD. ERSTE) REPORT-ID: GRUWE-VA                     WTGSDR00
110000*                                                                 WTGSDR00
110100     SKIP2                                                        WTGSDR00
110200 GRUWE-REPORT-ID                                                  WTGSDR00
110300     SECTION.                                                     WTGSDR00
110400                                                                  WTGSDR00
110500     IF             REPORT-ID OF WGP4INFO  NOT =  HF-RPID-ALT     WTGSDR00
110600     THEN                                                         WTGSDR00
110700       SET          SEL-WG4DEPOT-NOREAD        TO TRUE            WTGSDR00
110800                                                                  WTGSDR00
110900       MOVE         UEBERGEORDNETERBEL         TO HF-BELEG-UEB    WTGSDR00
111000       MOVE         BELEGTYP                   TO HF-BELEG-TYP    WTGSDR00
111100       PERFORM      ERM-DNR                                       WTGSDR00
111200       PERFORM      ERM-PLZ-VERSANDART                            WTGSDR00
111300       PERFORM      DAZULESEN-VTAB                                WTGSDR00
111400                                                                  WTGSDR00
111500       IF           VTAB-OKAY                                     WTGSDR00
111600       THEN                                                       WTGSDR00
111700         PERFORM    INIT-DIVERSE-FELDER                           WTGSDR00
111800         PERFORM    SELECT-ANZ-SEITE                              WTGSDR00
111900                                                                  WTGSDR00
112000         IF         HF-RPID-ALT            NOT =  SPACES          WTGSDR00
112100         THEN                                                     WTGSDR00
112200           PERFORM  UPDATE-INFO-VAKZ                              WTGSDR00
112300         END-IF                                                   WTGSDR00
112400                                                                  WTGSDR00
112500         PERFORM    KORRIGIEREN-GRUPPE                            WTGSDR00
112600         PERFORM    KORRIGIEREN-PLZ                               WTGSDR00
112700                                                                  WTGSDR00
112800         PERFORM    ERM-INST                                      WTGSDR00
112900                                                                  WTGSDR00
113000         MOVE       HF-INST               TO  MAND-ID OF WG4DEPOT WTGSDR00
113100         MOVE       HF-DNR-DIS            TO  NUMMER  OF WG4DEPOT WTGSDR00
113200         PERFORM    SELECT-WG4DEPOT                               WTGSDR00
113300                                                                  WTGSDR00
113400         IF         SQLCODE           NOT =   ZERO                WTGSDR00
113500         AND        HF-INST               =  'EASYBANK'           WTGSDR00
113600         THEN                                                     WTGSDR00
113700           MOVE    '036'                  TO  MAND-ID OF WG4DEPOT WTGSDR00
113800           PERFORM  SELECT-WG4DEPOT                               WTGSDR00
113900                                                                  WTGSDR00
114000           IF       SQLCODE               =   ZERO                WTGSDR00
114100           THEN                                                   WTGSDR00
114200             SET    DEPOT-036-J           TO  TRUE                WTGSDR00
114300           END-IF                                                 WTGSDR00
114400         END-IF                                                   WTGSDR00
114500                                                                  WTGSDR00
114600         PERFORM    ERMITTELN-AUSGABEFILE                         WTGSDR00
114700         PERFORM    ERMITTELN-OB-PDF                              WTGSDR00
114800       END-IF                                                     WTGSDR00
114900                                                                  WTGSDR00
115000       MOVE         REPORT-ID OF WGP4INFO  TO  HF-RPID-ALT        WTGSDR00
115100     END-IF                                                       WTGSDR00
115200                                                                  WTGSDR00
115300     .                                                            WTGSDR00
115400                                                                  WTGSDR00
115500 GRUWE-REPORT-ID-END.                                             WTGSDR00
115600     EXIT.                                                        WTGSDR00
115700     EJECT                                                        WTGSDR00
115800*                                                                 WTGSDR00
115900***      AUFBEREITEN & AUSGEBEN DATEN EINES CURSOR-SATZES         WTGSDR00
116000*                                                                 WTGSDR00
116100     SKIP2                                                        WTGSDR00
116200 AUSGEBEN-CURSOR-DATEN                                            WTGSDR00
116300     SECTION.                                                     WTGSDR00
116400                                                                  WTGSDR00
116500     PERFORM    UMSCHLUESSELN-GRUPPE                              WTGSDR00
116600     MOVE       HF-GRUPPE-2             TO  SDR00-GRUPPE          WTGSDR00
116700                                                                  WTGSDR00
116800     MOVE       HF-VERS                 TO  SDR00-VERSANDART      WTGSDR00
116900     MOVE       HF-PLZ                  TO  SDR00-PLZ             WTGSDR00
117000     MOVE       REPORT-ID  OF WGP4INFO  TO  SDR00-REPORT-ID       WTGSDR00
117100     IF         SDR00-ONLINE                                      WTGSDR00
117200     THEN                                                         WTGSDR00
117300       MOVE     DRUCKER                 TO  SDR00-DRUCKER         WTGSDR00
117400     ELSE                                                         WTGSDR00
117500       MOVE     HF-KARTE-DRUCKER        TO  SDR00-DRUCKER         WTGSDR00
117600     END-IF                                                       WTGSDR00
117700                                                                  WTGSDR00
117800     MOVE       HF-SDR-FILE             TO  SDR00-FILE            WTGSDR00
117900                                                                  WTGSDR00
118000     PERFORM    AUFBEREITEN-SPRACHE                               WTGSDR00
118100     MOVE       HF-SPRACHE              TO  SDR00-SPRACHE         WTGSDR00
118200                                                                  WTGSDR00
118300     MOVE       BELEGTYP                TO  SDR00-BELEGTYP        WTGSDR00
118400     MOVE       UEBERGEORDNETERBEL      TO  SDR00-UGB             WTGSDR00
118500                                                                  WTGSDR00
118600     MOVE       HF-DNR-DIS              TO  SDR00-DNR             WTGSDR00
118700                                                                  WTGSDR00
118800*    ITBC-41640                                                   WTGSDR00
118900     MOVE       USERNAME OF WGP4INFO    TO  SDR00-USERNAME        WTGSDR00
119000                                                                  WTGSDR00
119100     PERFORM    CHK-AUSGEBEN-BARCODE                              WTGSDR00
119200     PERFORM    CHK-AUSGEBEN-COLD                                 WTGSDR00
119300                                                                  WTGSDR00
119400**** AUSGEBEN-COLD VERÄNDERT SEITE, X-, YPOS, FORMAT UND TEXT:    WTGSDR00
119500     MOVE       SEITE                   TO  SDR00-SEITE           WTGSDR00
119600     MOVE       XPOS                    TO  SDR00-XPOS            WTGSDR00
119700     MOVE       YPOS                    TO  SDR00-YPOS            WTGSDR00
119800                                                                  WTGSDR00
119900     PERFORM    AUFBEREITEN-FORMAT                                WTGSDR00
120000     MOVE       HF-KV22-BITS            TO  SDR00-FORMAT          WTGSDR00
120100                                                                  WTGSDR00
120200     PERFORM    KORRIGIEREN-TEXT                                  WTGSDR00
120300     MOVE       ZEILENTEXT              TO  SDR00-TEXT            WTGSDR00
120400                                                                  WTGSDR00
120500                                                                  WTGSDR00
120600*     PDF + EINIGE BELEGTYPEN NICHT AUF AUS0X AUSGEBEN            WTGSDR00
120700     IF           PDF-J                                           WTGSDR00
120800     AND        ( BELEGTYP      = 'DERE'                          WTGSDR00
120900     OR           BELEGTYP      = 'DGBH'                          WTGSDR00
121000     OR           BELEGTYP      = 'DGEB'                          WTGSDR00
121100     OR           BELEGTYP      = 'MARK'                          WTGSDR00
121200     OR           BELEGTYP      = 'VERF'                          WTGSDR00
121300     OR           BELEGTYP      = 'MAUE' )                        WTGSDR00
121400     THEN                                                         WTGSDR00
121500       CONTINUE                                                   WTGSDR00
121600     ELSE                                                         WTGSDR00
121700       PERFORM  WRITE-AUS0X                                       WTGSDR00
121800     END-IF                                                       WTGSDR00
121900                                                                  WTGSDR00
122000     IF         PDF-J                                             WTGSDR00
122100     THEN                                                         WTGSDR00
122200       PERFORM  WRITE-FILE-PDF                                    WTGSDR00
122300     END-IF                                                       WTGSDR00
122400                                                                  WTGSDR00
122500     .                                                            WTGSDR00
122600                                                                  WTGSDR00
122700 AUSGEBEN-CURSOR-DATEN-END.                                       WTGSDR00
122800     EXIT.                                                        WTGSDR00
122900     EJECT                                                        WTGSDR00
123000*                                                                 WTGSDR00
123100***      NACH LETZTEM CURSOR-SATZ: VERARBEITUNGEN F. ABSCHLUSS    WTGSDR00
123200*                                                                 WTGSDR00
123300     SKIP2                                                        WTGSDR00
123400 ABSCHLUSS-VA                                                     WTGSDR00
123500     SECTION.                                                     WTGSDR00
123600                                                                  WTGSDR00
123700     IF         HF-RPID-ALT  NOT =  SPACES                        WTGSDR00
123800     THEN                                                         WTGSDR00
123900       PERFORM  UPDATE-INFO-VAKZ                                  WTGSDR00
124000     END-IF                                                       WTGSDR00
124100                                                                  WTGSDR00
124200     .                                                            WTGSDR00
124300                                                                  WTGSDR00
124400 ABSCHLUSS-VA-END.                                                WTGSDR00
124500     EXIT.                                                        WTGSDR00
124600     EJECT                                                        WTGSDR00
124700**** ************************************************************ WTGSDR00
124800****                                                              WTGSDR00
124900***      ZWEITE UNTER-EBENE: ROUTINEN FÜR DETAIL-VERARBEITUNG     WTGSDR00
125000****                                                              WTGSDR00
125100**** ************************************************************ WTGSDR00
125200     SKIP2                                                        WTGSDR00
125300**** ************************************************************ WTGSDR00
125400***      ROUTINEN ZU "GRUWE-REPORT-ID"                            WTGSDR00
125500**** ************************************************************ WTGSDR00
125600     SKIP2                                                        WTGSDR00
125700*                                                                 WTGSDR00
125800***      ZU BEGINN EINES JEDEN REPORTS MÜSSEN WIR DIE DEPOTNUMMER WTGSDR00
125900***      ERMITTELN. DIESE BLEIBT FÜR DEN GESAMTEN REPORT GLEICH   WTGSDR00
126000*                                                                 WTGSDR00
126100     SKIP2                                                        WTGSDR00
126200 ERM-DNR                                                          WTGSDR00
126300     SECTION.                                                     WTGSDR00
126400                                                                  WTGSDR00
126500     MOVE       ZERO                TO  HF-DNR-DIS                WTGSDR00
126600                                                                  WTGSDR00
126700     IF         BLWESCHL-DNR-I      =  'V'                        WTGSDR00
126800     THEN                                                         WTGSDR00
126900       EVALUATE TRUE                                              WTGSDR00
127000       WHEN     BLWESCHL-DNR(1:11)  NUMERIC                       WTGSDR00
127100         MOVE   BLWESCHL-DNR(1:11)  TO  HF-DNR-DIS                WTGSDR00
127200       WHEN     BLWESCHL-DNR(1:10)  NUMERIC                       WTGSDR00
127300         MOVE   BLWESCHL-DNR(1:10)  TO  HF-DNR-DIS                WTGSDR00
127400       WHEN     BLWESCHL-DNR(1:9)   NUMERIC                       WTGSDR00
127500         MOVE   BLWESCHL-DNR(1:9)   TO  HF-DNR-DIS                WTGSDR00
127600       WHEN     BLWESCHL-DNR(1:7)   NUMERIC                       WTGSDR00
127700         MOVE   BLWESCHL-DNR(1:7)   TO  HF-DNR-DIS                WTGSDR00
127800       WHEN     OTHER                                             WTGSDR00
127900         MOVE   BLWESCHL-DNR        TO  HF-DBL-X                  WTGSDR00
128000         MOVE   HF-DBL              TO  HF-DNR-DIS                WTGSDR00
128100       END-EVALUATE                                               WTGSDR00
128200     END-IF                                                       WTGSDR00
128300                                                                  WTGSDR00
128400     .                                                            WTGSDR00
128500                                                                  WTGSDR00
128600 ERM-DNR-END.                                                     WTGSDR00
128700     EXIT.                                                        WTGSDR00
128800     EJECT                                                        WTGSDR00
128900*                                                                 WTGSDR00
129000***      ERMITTELN POSTLEITZAHL UND VERSANDART AUS BLWE, BZW.     WTGSDR00
129100***      AUS DIVERSEN ANDEREN KRITERIEN                           WTGSDR00
129200***      -> VERSANDART IST FÜR DAZULESEN-VTAB                     WTGSDR00
129300*                                                                 WTGSDR00
129400     SKIP2                                                        WTGSDR00
129500 ERM-PLZ-VERSANDART                                               WTGSDR00
129600     SECTION.                                                     WTGSDR00
129700                                                                  WTGSDR00
129800**** ACHTUNG: WHEN-ZWEIGE NICHT VERTAUSCHEN!                      WTGSDR00
129900     EVALUATE       TRUE                                          WTGSDR00
130000**** SONDER-VA - MANCHE BELEGTYPEN BEKOMMEN EIGENE VERS./PLZ:     WTGSDR00
130100     WHEN           BELEGTYP          = ('DKES' OR 'DQST')        WTGSDR00
130200       MOVE         SPACES           TO  HF-PLZ                   WTGSDR00
130300       MOVE        'X8'              TO  HF-VERS                  WTGSDR00
130400                                                                  WTGSDR00
130500**** SONDER-VA - NICHT KUVERTIERBAR IM BATCH = FEHLER:            WTGSDR00
130600     WHEN           BELEGTYP          = ('STBL' OR 'ZINS' OR      WTGSDR00
130700                                         'DAGR')                  WTGSDR00
130800     AND            K01BATCH                                      WTGSDR00
130900       MOVE         SPACES           TO  HF-PLZ                   WTGSDR00
131000       MOVE        '02'              TO  HF-VERS                  WTGSDR00
131100                                                                  WTGSDR00
131200**** DEFAULT: PLZ & VERSANDART AUS BLWESCHL-ADR:                  WTGSDR00
131300     WHEN           BLWESCHL-ADR-I    = 'V'                       WTGSDR00
131400       MOVE         BLWESCHL-ADR     TO  HF-BLWESCHL              WTGSDR00
131500       MOVE         HF-PLZ-ADR       TO  HF-PLZ                   WTGSDR00
131600       MOVE         HF-VERS-ADR      TO  HF-VERS                  WTGSDR00
131700                                                                  WTGSDR00
131800**** KEIN BLWESCHL-ADR => PLZ AUS BLWESCHL-EOE, VA='X7':          WTGSDR00
131900     WHEN           BLWESCHL-EOE-I    = 'V'                       WTGSDR00
132000       MOVE         BLWESCHL-EOE     TO  HF-BLWESCHL              WTGSDR00
132100       MOVE         HF-PLZ-EOE       TO  HF-PLZ                   WTGSDR00
132200       MOVE        'X7'              TO  HF-VERS                  WTGSDR00
132300                                                                  WTGSDR00
132400     WHEN           OTHER                                         WTGSDR00
132500**** 'KEINE VERSAND-ART' KOMMT ZU DEN ERR-BELEGEN (VA=02):        WTGSDR00
132600       MOVE         SPACES           TO  HF-PLZ                   WTGSDR00
132700       MOVE        '02'              TO  HF-VERS                  WTGSDR00
132800                                                                  WTGSDR00
132900**** FEHLERMELD. NUR BEI BELEGEN (BERICHTE BRAUCHEN KEINE VERS.): WTGSDR00
133000       IF           BELEGBERICHT      = 'BEL'                     WTGSDR00
133100       THEN                                                       WTGSDR00
133200         SET        VTAB-NOEX-KORR   TO  TRUE                     WTGSDR00
133300         PERFORM    ERR-VTAB                                      WTGSDR00
133400       END-IF                                                     WTGSDR00
133500     END-EVALUATE                                                 WTGSDR00
133600                                                                  WTGSDR00
133700     .                                                            WTGSDR00
133800                                                                  WTGSDR00
133900 ERM-PLZ-VERSANDART-END.                                          WTGSDR00
134000     EXIT.                                                        WTGSDR00
134100     EJECT                                                        WTGSDR00
134200*                                                                 WTGSDR00
134300***      LESEN VTAB ZUR VERSANDART (KEY: TVRSD = HF-VERS)         WTGSDR00
134400*                                                                 WTGSDR00
134500     SKIP2                                                        WTGSDR00
134600 DAZULESEN-VTAB                                                   WTGSDR00
134700     SECTION.                                                     WTGSDR00
134800                                                                  WTGSDR00
134900     SEARCH  ALL    TAB-V                                         WTGSDR00
135000     AT      END                                                  WTGSDR00
135100**** NOT-FOUND KOMMT ZU DEN ERR-BELEGEN (VA=02):                  WTGSDR00
135200       SET          VTAB-NOTF-KORR   TO  TRUE                     WTGSDR00
135300       PERFORM      ERR-VTAB                                      WTGSDR00
135400                                                                  WTGSDR00
135500       MOVE        '02'              TO  HF-VERS                  WTGSDR00
135600                                                                  WTGSDR00
135700       SEARCH  ALL  TAB-V                                         WTGSDR00
135800       AT      END                                                WTGSDR00
135900         SET        VTAB-NOTF        TO  TRUE                     WTGSDR00
136000         PERFORM    ERR-VTAB                                      WTGSDR00
136100                                                                  WTGSDR00
136200       WHEN         TVRSD(TV-I)       =  HF-VERS                  WTGSDR00
136300         SET        VTAB-OKAY        TO  TRUE                     WTGSDR00
136400       END-SEARCH                                                 WTGSDR00
136500                                                                  WTGSDR00
136600     WHEN           TVRSD(TV-I)       =  HF-VERS                  WTGSDR00
136700       SET          VTAB-OKAY        TO  TRUE                     WTGSDR00
136800     END-SEARCH                                                   WTGSDR00
136900                                                                  WTGSDR00
137000     .                                                            WTGSDR00
137100                                                                  WTGSDR00
137200 DAZULESEN-VTAB-END.                                              WTGSDR00
137300     EXIT.                                                        WTGSDR00
137400     EJECT                                                        WTGSDR00
137500*                                                                 WTGSDR00
137600***      VTAB: GRUPPE KORRIGIEREN                                 WTGSDR00
137700*                                                                 WTGSDR00
137800     SKIP2                                                        WTGSDR00
137900 KORRIGIEREN-GRUPPE                                               WTGSDR00
138000     SECTION.                                                     WTGSDR00
138100                                                                  WTGSDR00
138200     EVALUATE TRUE                                                WTGSDR00
138300     WHEN TVUPO(TV-I)         = 'J'                               WTGSDR00
138400     AND      HF-SEITEN-ANZ  >=  TVSMIN(TV-I)                     WTGSDR00
138500     AND      HF-SEITEN-ANZ  <=  TVSMAX(TV-I)                     WTGSDR00
138600       MOVE  'UPT'           TO  HF-GRUPPE                        WTGSDR00
138700                                                                  WTGSDR00
138800     WHEN     TVUPO(TV-I)     = 'J'                               WTGSDR00
138900     AND      HF-SEITEN-ANZ  >   TVSMAX(TV-I)                     WTGSDR00
139000       MOVE  'HND'           TO  HF-GRUPPE                        WTGSDR00
139100                                                                  WTGSDR00
139200     WHEN     HF-VERS         = 'X7'                              WTGSDR00
139300     AND      MAND-ID OF WGP4INFO = 'PSK'                         WTGSDR00
139400     AND      BELEGBERICHT    = 'BEL'                             WTGSDR00
139500       MOVE  'KGL'           TO  HF-GRUPPE                        WTGSDR00
139600                                                                  WTGSDR00
139700     WHEN     OTHER                                               WTGSDR00
139800       MOVE   TVGRU(TV-I)    TO  HF-GRUPPE                        WTGSDR00
139900     END-EVALUATE                                                 WTGSDR00
140000                                                                  WTGSDR00
140100     .                                                            WTGSDR00
140200                                                                  WTGSDR00
140300 KORRIGIEREN-GRUPPE-END.                                          WTGSDR00
140400     EXIT.                                                        WTGSDR00
140500     EJECT                                                        WTGSDR00
140600*                                                                 WTGSDR00
140700***      KORRIGIEREN PLZ - ABHÄNGIG VON DIV. KRITERIEN.           WTGSDR00
140800***      AM BESTEN NACH "KORR.GRUPPE" DURCHFÜHREN: ES GAB         WTGSDR00
140900***      SCHON ANFORDERUNGEN, WO DIE PLZ VON DER GRUPPE ABH. WAR! WTGSDR00
141000*                                                                 WTGSDR00
141100     SKIP2                                                        WTGSDR00
141200 KORRIGIEREN-PLZ                                                  WTGSDR00
141300     SECTION.                                                     WTGSDR00
141400                                                                  WTGSDR00
141500     EVALUATE HF-VERS                                             WTGSDR00
141600     WHEN    '43'     MOVE  'RE  '               TO  HF-PLZ       WTGSDR00
141700     WHEN    '44'     MOVE  'KP  '               TO  HF-PLZ       WTGSDR00
141800     WHEN    '45'     MOVE  'MVSS'               TO  HF-PLZ       WTGSDR00
141900     WHEN    '48'     MOVE  'TAW '               TO  HF-PLZ       WTGSDR00
142000     WHEN    'X8'     MOVE   SPACES              TO  HF-PLZ       WTGSDR00
142100     END-EVALUATE                                                 WTGSDR00
142200                                                                  WTGSDR00
142300     EVALUATE BELEGTYP                                            WTGSDR00
142400     WHEN    'OLIE'   MOVE  'TAWL'               TO  HF-PLZ       WTGSDR00
142500     WHEN    'ABJG'   MOVE  'TAWL'               TO  HF-PLZ       WTGSDR00
142600     END-EVALUATE                                                 WTGSDR00
142700                                                                  WTGSDR00
142800     IF       HF-PLZ(1:4) = '001-'                                WTGSDR00
142900     THEN                                                         WTGSDR00
143000       MOVE   HF-PLZ(5:4)                        TO  HF-X4        WTGSDR00
143100       MOVE   HF-X4                              TO  HF-PLZ       WTGSDR00
143200     END-IF                                                       WTGSDR00
143300                                                                  WTGSDR00
143400     EVALUATE HF-PLZ  ALSO   MAND-ID OF WGP4INFO                  WTGSDR00
143500     WHEN    '1916'   ALSO  'PSK'   MOVE '036'   TO  HF-PLZ       WTGSDR00
143600     WHEN    '1911'   ALSO  'PSK'   MOVE '037'   TO  HF-PLZ       WTGSDR00
143700     WHEN    '1921'   ALSO  'PSK'   MOVE '040'   TO  HF-PLZ       WTGSDR00
143800     WHEN    '1915'   ALSO  'PSK'   MOVE '041'   TO  HF-PLZ       WTGSDR00
143900     WHEN    '1913'   ALSO  'PSK'   MOVE '044'   TO  HF-PLZ       WTGSDR00
144000     WHEN    '1907'   ALSO  'PSK'   MOVE '050'   TO  HF-PLZ       WTGSDR00
144100     WHEN    '1905'   ALSO  'PSK'   MOVE '054'   TO  HF-PLZ       WTGSDR00
144200     WHEN    '1914'   ALSO  'PSK'   MOVE '069'   TO  HF-PLZ       WTGSDR00
144300     WHEN    '1912'   ALSO  'PSK'   MOVE '070'   TO  HF-PLZ       WTGSDR00
144400     WHEN    '1918'   ALSO  'PSK'   MOVE '071'   TO  HF-PLZ       WTGSDR00
144500     WHEN    '1815'   ALSO  'PSK'   MOVE '072'   TO  HF-PLZ       WTGSDR00
144600     WHEN    '1919'   ALSO  'PSK'   MOVE '100'   TO  HF-PLZ       WTGSDR00
144700     WHEN    '1909'   ALSO  'PSK'   MOVE '171'   TO  HF-PLZ       WTGSDR00
144800     WHEN    '1920'   ALSO  'PSK'   MOVE '274'   TO  HF-PLZ       WTGSDR00
144900     WHEN    '1930'   ALSO  'PSK'   MOVE '276'   TO  HF-PLZ       WTGSDR00
145000     WHEN    '1970'   ALSO  'PSK'   MOVE '381'   TO  HF-PLZ       WTGSDR00
145100     WHEN    '1940'   ALSO  'PSK'   MOVE '434'   TO  HF-PLZ       WTGSDR00
145200     WHEN    '1950'   ALSO  'PSK'   MOVE '570'   TO  HF-PLZ       WTGSDR00
145300     WHEN    '1960'   ALSO  'PSK'   MOVE '668'   TO  HF-PLZ       WTGSDR00
145400     WHEN    '1967'   ALSO  'PSK'   MOVE '712'   TO  HF-PLZ       WTGSDR00
145500     WHEN    '1980'   ALSO  'PSK'   MOVE '860'   TO  HF-PLZ       WTGSDR00
145600     WHEN    '1990'   ALSO  'PSK'   MOVE '963'   TO  HF-PLZ       WTGSDR00
145700                                                                  WTGSDR00
145800     WHEN     SPACES  ALSO  'PSK'   MOVE 'TAKP'  TO  HF-PLZ       WTGSDR00
145900     WHEN     SPACES  ALSO   ANY,                                 WTGSDR00
146000     WHEN    '001'    ALSO   ANY    MOVE 'TAW'   TO  HF-PLZ       WTGSDR00
146100     END-EVALUATE                                                 WTGSDR00
146200                                                                  WTGSDR00
146300     .                                                            WTGSDR00
146400                                                                  WTGSDR00
146500 KORRIGIEREN-PLZ-END.                                             WTGSDR00
146600     EXIT.                                                        WTGSDR00
146700     EJECT                                                        WTGSDR00
146800*                                                                 WTGSDR00
146900***      AUSGABEFILE ERMITTELN (HF-O-DDN)                         WTGSDR00
147000*                                                                 WTGSDR00
147100     SKIP2                                                        WTGSDR00
147200 ERMITTELN-AUSGABEFILE                                            WTGSDR00
147300     SECTION.                                                     WTGSDR00
147400                                                                  WTGSDR00
147500     PERFORM    ERM-ELBE                                          WTGSDR00
147600     PERFORM    ERM-KUVERT                                        WTGSDR00
147700     PERFORM    ERM-PFMT                                          WTGSDR00
147800                                                                  WTGSDR00
147900     PERFORM    ERM-FILE-BAT                                      WTGSDR00
148000                                                                  WTGSDR00
148100     IF         SDR00-ONLINE                                      WTGSDR00
148200     THEN                                                         WTGSDR00
148300       PERFORM  ERM-FILE-ONL                                      WTGSDR00
148400     END-IF                                                       WTGSDR00
148500                                                                  WTGSDR00
148600     .                                                            WTGSDR00
148700                                                                  WTGSDR00
148800 ERMITTELN-AUSGABEFILE-END.                                       WTGSDR00
148900     EXIT.                                                        WTGSDR00
149000     EJECT                                                        WTGSDR00
149100*                                                                 WTGSDR00
149200***      ERMITTELN, OB ELEKTRONISCHER BELEGVERSAND (ELBE)         WTGSDR00
149300***      HELLOBANK (MAND-ID 036): IMMER                           WTGSDR00
149400***      SONST: ZUSATZVEREINBARUNG ODER BELEGUNTERDRÜCKUNG        WTGSDR00
149500*                                                                 WTGSDR00
149600     SKIP2                                                        WTGSDR00
149700 ERM-ELBE                                                         WTGSDR00
149800     SECTION.                                                     WTGSDR00
149900                                                                  WTGSDR00
150000     EVALUATE     TRUE                                            WTGSDR00
150100     WHEN         DEPOT-036-J                                     WTGSDR00
150200       SET        ELBE-J       TO  TRUE                           WTGSDR00
150300                                                                  WTGSDR00
150400     WHEN         OTHER                                           WTGSDR00
150500       SET        ELBE-N       TO  TRUE                           WTGSDR00
150600                                                                  WTGSDR00
150700       IF         K01BATCH                                        WTGSDR00
150800       AND       (ELBE-BELEG-UEB                                  WTGSDR00
150900              AND ELBE-BELEG-TYP)                                 WTGSDR00
151000       THEN                                                       WTGSDR00
151100         PERFORM  PRUEFEN-ELBE                                    WTGSDR00
151200       END-IF                                                     WTGSDR00
151300                                                                  WTGSDR00
151400       PERFORM    PRUEFEN-BEUN                                    WTGSDR00
151500                                                                  WTGSDR00
151600       IF         BEUN-J                                          WTGSDR00
151700       THEN                                                       WTGSDR00
151800         PERFORM  PRUEFEN-BEUN-AUSN                               WTGSDR00
151900       END-IF                                                     WTGSDR00
152000                                                                  WTGSDR00
152100       IF         BEUN-J                                          WTGSDR00
152200       THEN                                                       WTGSDR00
152300         SET      ELBE-J       TO  TRUE                           WTGSDR00
152400       END-IF                                                     WTGSDR00
152500                                                                  WTGSDR00
152600     END-EVALUATE                                                 WTGSDR00
152700                                                                  WTGSDR00
152800     .                                                            WTGSDR00
152900                                                                  WTGSDR00
153000 ERM-ELBE-END.                                                    WTGSDR00
153100     EXIT.                                                        WTGSDR00
153200     EJECT                                                        WTGSDR00
153300*                                                                 WTGSDR00
153400***      KUVERTIERUNGS-ART ERMITTELN                              WTGSDR00
153500*                                                                 WTGSDR00
153600     SKIP2                                                        WTGSDR00
153700 ERM-KUVERT                                                       WTGSDR00
153800     SECTION.                                                     WTGSDR00
153900                                                                  WTGSDR00
154000     EVALUATE TRUE                                                WTGSDR00
154100     WHEN     ELBE-J                                              WTGSDR00
154200       SET    KUVERT-ELBE  TO  TRUE                               WTGSDR00
154300                                                                  WTGSDR00
154400     WHEN     TVSEG(TV-I)   = 'MANUELL'                           WTGSDR00
154500     WHEN     BELEGBERICHT  = 'BER'                               WTGSDR00
154600       SET    KUVERT-MAN   TO  TRUE                               WTGSDR00
154700                                                                  WTGSDR00
154800*+++ *** FAX IST BIS AUF WEITERES DEAKTIVIERT! ***                WTGSDR00
154900*+++ WHEN     TVSEG(TV-I)   = 'FAX'                               WTGSDR00
155000*+++ AND      K01BATCH                                            WTGSDR00
155100*+++   SET    KUVERT-FAX   TO  TRUE                               WTGSDR00
155200                                                                  WTGSDR00
155300     WHEN     OTHER                                               WTGSDR00
155400       SET    KUVERT-AUTO  TO  TRUE                               WTGSDR00
155500     END-EVALUATE                                                 WTGSDR00
155600                                                                  WTGSDR00
155700     .                                                            WTGSDR00
155800                                                                  WTGSDR00
155900 ERM-KUVERT-END.                                                  WTGSDR00
156000     EXIT.                                                        WTGSDR00
156100     EJECT                                                        WTGSDR00
156200*                                                                 WTGSDR00
156300***      PAPIERFORMAT ERMITTELN                                   WTGSDR00
156400*                                                                 WTGSDR00
156500     SKIP2                                                        WTGSDR00
156600 ERM-PFMT                                                         WTGSDR00
156700     SECTION.                                                     WTGSDR00
156800                                                                  WTGSDR00
156900     IF     PAPIERFMT  =  'A4H'                                   WTGSDR00
157000     THEN                                                         WTGSDR00
157100       SET  PFMT-H    TO   TRUE                                   WTGSDR00
157200     ELSE                                                         WTGSDR00
157300       SET  PFMT-Q    TO   TRUE                                   WTGSDR00
157400     END-IF                                                       WTGSDR00
157500                                                                  WTGSDR00
157600     .                                                            WTGSDR00
157700                                                                  WTGSDR00
157800 ERM-PFMT-END.                                                    WTGSDR00
157900     EXIT.                                                        WTGSDR00
158000     EJECT                                                        WTGSDR00
158100*                                                                 WTGSDR00
158200***      INSTITUT ERMITTELN                                       WTGSDR00
158300*                                                                 WTGSDR00
158400     SKIP2                                                        WTGSDR00
158500 ERM-INST                                                         WTGSDR00
158600     SECTION.                                                     WTGSDR00
158700                                                                  WTGSDR00
158800     MOVE  MAND-ID OF WGP4INFO  TO  HF-INST                       WTGSDR00
158900                                                                  WTGSDR00
159000     .                                                            WTGSDR00
159100                                                                  WTGSDR00
159200 ERM-INST-END.                                                    WTGSDR00
159300     EXIT.                                                        WTGSDR00
159400     EJECT                                                        WTGSDR00
159500*                                                                 WTGSDR00
159600***      AUSGABEFILE ERMITTELN (HF-O-DDN) FÜR BATCH-VA            WTGSDR00
159700*                                                                 WTGSDR00
159800     SKIP2                                                        WTGSDR00
159900 ERM-FILE-BAT                                                     WTGSDR00
160000     SECTION.                                                     WTGSDR00
160100                                                                  WTGSDR00
160200     EVALUATE TRUE         ALSO  TRUE    ALSO  TRUE               WTGSDR00
160300     WHEN     KUVERT-AUTO  ALSO  PFMT-H  ALSO  INST-00            WTGSDR00
160400       MOVE  'AUS01'   TO  HF-O-DDN                               WTGSDR00
160500                                                                  WTGSDR00
160600     WHEN     KUVERT-AUTO  ALSO  PFMT-H  ALSO  INST-10            WTGSDR00
160700       MOVE  'AUS02'   TO  HF-O-DDN                               WTGSDR00
160800                                                                  WTGSDR00
160900     WHEN     KUVERT-AUTO  ALSO  PFMT-H  ALSO  INST-01            WTGSDR00
161000       MOVE  'AUS03'   TO  HF-O-DDN                               WTGSDR00
161100                                                                  WTGSDR00
161200     WHEN     KUVERT-AUTO  ALSO  PFMT-H  ALSO  INST-09            WTGSDR00
161300       MOVE  'AUS04'   TO  HF-O-DDN                               WTGSDR00
161400                                                                  WTGSDR00
161500     WHEN     KUVERT-AUTO  ALSO  PFMT-Q  ALSO  INST-00            WTGSDR00
161600       MOVE  'AUS05'   TO  HF-O-DDN                               WTGSDR00
161700                                                                  WTGSDR00
161800     WHEN     KUVERT-AUTO  ALSO  PFMT-Q  ALSO  INST-10            WTGSDR00
161900       MOVE  'AUS06'   TO  HF-O-DDN                               WTGSDR00
162000                                                                  WTGSDR00
162100     WHEN     KUVERT-AUTO  ALSO  PFMT-Q  ALSO  INST-01            WTGSDR00
162200       MOVE  'AUS07'   TO  HF-O-DDN                               WTGSDR00
162300                                                                  WTGSDR00
162400     WHEN     KUVERT-AUTO  ALSO  PFMT-Q  ALSO  INST-09            WTGSDR00
162500       MOVE  'AUS08'   TO  HF-O-DDN                               WTGSDR00
162600                                                                  WTGSDR00
162700     WHEN     KUVERT-MAN   ALSO  PFMT-H  ALSO  INST-00            WTGSDR00
162800       MOVE  'AUS09'   TO  HF-O-DDN                               WTGSDR00
162900                                                                  WTGSDR00
163000     WHEN     KUVERT-MAN   ALSO  PFMT-H  ALSO  INST-10            WTGSDR00
163100       MOVE  'AUS10'   TO  HF-O-DDN                               WTGSDR00
163200                                                                  WTGSDR00
163300     WHEN     KUVERT-MAN   ALSO  PFMT-H  ALSO  INST-01            WTGSDR00
163400       MOVE  'AUS11'   TO  HF-O-DDN                               WTGSDR00
163500                                                                  WTGSDR00
163600     WHEN     KUVERT-MAN   ALSO  PFMT-H  ALSO  INST-09            WTGSDR00
163700       MOVE  'AUS12'   TO  HF-O-DDN                               WTGSDR00
163800                                                                  WTGSDR00
163900     WHEN     KUVERT-MAN   ALSO  PFMT-Q  ALSO  INST-00            WTGSDR00
164000       MOVE  'AUS13'   TO  HF-O-DDN                               WTGSDR00
164100                                                                  WTGSDR00
164200     WHEN     KUVERT-MAN   ALSO  PFMT-Q  ALSO  INST-10            WTGSDR00
164300       MOVE  'AUS14'   TO  HF-O-DDN                               WTGSDR00
164400                                                                  WTGSDR00
164500     WHEN     KUVERT-MAN   ALSO  PFMT-Q  ALSO  INST-01            WTGSDR00
164600       MOVE  'AUS15'   TO  HF-O-DDN                               WTGSDR00
164700                                                                  WTGSDR00
164800     WHEN     KUVERT-MAN   ALSO  PFMT-Q  ALSO  INST-09            WTGSDR00
164900       MOVE  'AUS16'   TO  HF-O-DDN                               WTGSDR00
165000                                                                  WTGSDR00
165100     WHEN     KUVERT-FAX   ALSO  ANY     ALSO  INST-00            WTGSDR00
165200       MOVE  'AUS17'   TO  HF-O-DDN                               WTGSDR00
165300                                                                  WTGSDR00
165400     WHEN     KUVERT-FAX   ALSO  ANY     ALSO  INST-10            WTGSDR00
165500       MOVE  'AUS18'   TO  HF-O-DDN                               WTGSDR00
165600                                                                  WTGSDR00
165700     WHEN     KUVERT-FAX   ALSO  ANY     ALSO  INST-01            WTGSDR00
165800       MOVE  'AUS19'   TO  HF-O-DDN                               WTGSDR00
165900                                                                  WTGSDR00
166000     WHEN     KUVERT-FAX   ALSO  ANY     ALSO  INST-09            WTGSDR00
166100       MOVE  'AUS20'   TO  HF-O-DDN                               WTGSDR00
166200                                                                  WTGSDR00
166300*     'AUS21' - 'AUS24' sind die PDF-Files                        WTGSDR00
166400*     diese werden zusätzlich ausgegeben und werden daher         WTGSDR00
166500*     hier nicht festgelegt                                       WTGSDR00
166600                                                                  WTGSDR00
166700     WHEN     KUVERT-ELBE  ALSO  ANY     ALSO  INST-00            WTGSDR00
166800       MOVE  'AUS25'   TO  HF-O-DDN                               WTGSDR00
166900                                                                  WTGSDR00
167000     WHEN     KUVERT-ELBE  ALSO  ANY     ALSO  INST-10            WTGSDR00
167100       MOVE  'AUS26'   TO  HF-O-DDN                               WTGSDR00
167200                                                                  WTGSDR00
167300     WHEN     KUVERT-ELBE  ALSO  ANY     ALSO  INST-01            WTGSDR00
167400       MOVE  'AUS27'   TO  HF-O-DDN                               WTGSDR00
167500                                                                  WTGSDR00
167600     WHEN     KUVERT-ELBE  ALSO  ANY     ALSO  INST-09            WTGSDR00
167700       MOVE  'AUS28'   TO  HF-O-DDN                               WTGSDR00
167800                                                                  WTGSDR00
167900     WHEN     OTHER                                               WTGSDR00
168000       MOVE   SPACES   TO  HF-O-DDN                               WTGSDR00
168100     END-EVALUATE                                                 WTGSDR00
168200                                                                  WTGSDR00
168300**** SICHERN FÜR AUSGABE:                                         WTGSDR00
168400     MOVE     HF-DDN   TO  HF-SDR-FILE                            WTGSDR00
168500                                                                  WTGSDR00
168600     .                                                            WTGSDR00
168700                                                                  WTGSDR00
168800 ERM-FILE-BAT-END.                                                WTGSDR00
168900     EXIT.                                                        WTGSDR00
169000     EJECT                                                        WTGSDR00
169100*                                                                 WTGSDR00
169200***      AUSGABEFILE ERMITTELN (HF-O-DDN) FÜR ONLINE-VA           WTGSDR00
169300*                                                                 WTGSDR00
169400     SKIP2                                                        WTGSDR00
169500 ERM-FILE-ONL                                                     WTGSDR00
169600     SECTION.                                                     WTGSDR00
169700                                                                  WTGSDR00
169800     EVALUATE TRUE                                                WTGSDR00
169900     WHEN     KUVERT-MAN                                          WTGSDR00
170000       MOVE  'AUS09'   TO  HF-O-DDN                               WTGSDR00
170100                                                                  WTGSDR00
170200     WHEN     OTHER                                               WTGSDR00
170300       MOVE  'AUS01'   TO  HF-O-DDN                               WTGSDR00
170400     END-EVALUATE                                                 WTGSDR00
170500                                                                  WTGSDR00
170600     .                                                            WTGSDR00
170700                                                                  WTGSDR00
170800 ERM-FILE-ONL-END.                                                WTGSDR00
170900     EXIT.                                                        WTGSDR00
171000     EJECT                                                        WTGSDR00
171100*                                                                 WTGSDR00
171200***      PRÜFEN, OB AUSGABE ALS PDF                               WTGSDR00
171300*                                                                 WTGSDR00
171400     SKIP2                                                        WTGSDR00
171500 ERMITTELN-OB-PDF                                                 WTGSDR00
171600     SECTION.                                                     WTGSDR00
171700                                                                  WTGSDR00
171800     SET        PDF-N                     TO  TRUE                WTGSDR00
171900                                                                  WTGSDR00
172000     IF         K01BATCH                                          WTGSDR00
172100     THEN                                                         WTGSDR00
172200       PERFORM  ERM-OB-PDF-BAT                                    WTGSDR00
172300     END-IF                                                       WTGSDR00
172400                                                                  WTGSDR00
172500     .                                                            WTGSDR00
172600                                                                  WTGSDR00
172700 ERMITTELN-OB-PDF-END.                                            WTGSDR00
172800     EXIT.                                                        WTGSDR00
172900     EJECT                                                        WTGSDR00
173000*                                                                 WTGSDR00
173100***      FALLS BATCH: PRÜFEN, OB PDF                              WTGSDR00
173200*                                                                 WTGSDR00
173300     SKIP2                                                        WTGSDR00
173400 ERM-OB-PDF-BAT                                                   WTGSDR00
173500     SECTION.                                                     WTGSDR00
173600                                                                  WTGSDR00
173700     MOVE       KC-TNAME-MDEP          TO  SST00-I-TNAME          WTGSDR00
173800     MOVE      'DEPOTNUMMER'           TO  SST00-I-ANAME          WTGSDR00
173900     MOVE       HF-DNR-DIS(1:)         TO  SST00-I-KEY            WTGSDR00
174000                                                                  WTGSDR00
174100     SET        SST00-ZUG-STDA-SE-00   TO  TRUE                   WTGSDR00
174200     PERFORM    AUFRUF-WCGSST00                                   WTGSDR00
174300                                                                  WTGSDR00
174400     IF         SST00-RC-OKAY                                     WTGSDR00
174500     THEN                                                         WTGSDR00
174600       SET      PDF-J                  TO  TRUE                   WTGSDR00
174700     END-IF                                                       WTGSDR00
174800*T#137888.S                                                       WTGSDR00
174900     IF           BELEGTYP      = 'DGBH'                          WTGSDR00
175000     OR           BELEGTYP      = 'DGEB'                          WTGSDR00
175100     OR           BELEGTYP      = 'MARK'                          WTGSDR00
175200     OR           BELEGTYP      = 'VERF'                          WTGSDR00
175300     OR           BELEGTYP      = 'MAUE'                          WTGSDR00
175400     THEN                                                         WTGSDR00
175500       SET      PDF-J                  TO  TRUE                   WTGSDR00
175600     END-IF                                                       WTGSDR00
175700*T#137888.E                                                       WTGSDR00
175800                                                                  WTGSDR00
175900     .                                                            WTGSDR00
176000                                                                  WTGSDR00
176100 ERM-OB-PDF-BAT-END.                                              WTGSDR00
176200     EXIT.                                                        WTGSDR00
176300     EJECT                                                        WTGSDR00
176400**** ************************************************************ WTGSDR00
176500***      ROUTINEN ZU "AUSGEBEN-CURSOR-DATEN"                      WTGSDR00
176600**** ************************************************************ WTGSDR00
176700     SKIP2                                                        WTGSDR00
176800*                                                                 WTGSDR00
176900***      AUSGEBEN DATEN FÜR BARCODE                               WTGSDR00
177000*                                                                 WTGSDR00
177100     SKIP2                                                        WTGSDR00
177200 CHK-AUSGEBEN-BARCODE                                             WTGSDR00
177300     SECTION.                                                     WTGSDR00
177400                                                                  WTGSDR00
177500     IF           BARC-J                                          WTGSDR00
177600     THEN                                                         WTGSDR00
177700       PERFORM    BEF-BARC-SATZ                                   WTGSDR00
177800                                                                  WTGSDR00
177900       MOVE       ZERO          TO  SDR00-SEITE                   WTGSDR00
178000       MOVE       ZERO          TO  SDR00-XPOS                    WTGSDR00
178100       MOVE       ZERO          TO  SDR00-YPOS                    WTGSDR00
178200       MOVE      'BARCODE'      TO  SDR00-FORMAT                  WTGSDR00
178300                                                                  WTGSDR00
178400*     PDF + EINIGE BELEGTYPEN NICHT AUF AUS0X AUSGEBEN            WTGSDR00
178500       IF         PDF-J                                           WTGSDR00
178600       AND      ( BELEGTYP      = 'DERE'                          WTGSDR00
178700       OR         BELEGTYP      = 'DGBH'                          WTGSDR00
178800       OR         BELEGTYP      = 'DGEB'                          WTGSDR00
178900       OR         BELEGTYP      = 'MARK'                          WTGSDR00
179000       OR         BELEGTYP      = 'VERF'                          WTGSDR00
179100       OR         BELEGTYP      = 'MAUE' )                        WTGSDR00
179200       THEN                                                       WTGSDR00
179300         CONTINUE                                                 WTGSDR00
179400       ELSE                                                       WTGSDR00
179500         PERFORM  WRITE-AUS0X                                     WTGSDR00
179600       END-IF                                                     WTGSDR00
179700                                                                  WTGSDR00
179800       IF         PDF-J                                           WTGSDR00
179900       THEN                                                       WTGSDR00
180000         PERFORM  WRITE-FILE-PDF                                  WTGSDR00
180100       END-IF                                                     WTGSDR00
180200                                                                  WTGSDR00
180300       SET        BARC-N        TO  TRUE                          WTGSDR00
180400     END-IF                                                       WTGSDR00
180500                                                                  WTGSDR00
180600     .                                                            WTGSDR00
180700                                                                  WTGSDR00
180800 CHK-AUSGEBEN-BARCODE-END.                                        WTGSDR00
180900     EXIT.                                                        WTGSDR00
181000     EJECT                                                        WTGSDR00
181100*                                                                 WTGSDR00
181200***      BEFÜLLEN STEUERDATEN FÜR QR-/BARCODE-SATZ                WTGSDR00
181300*                                                                 WTGSDR00
181400     SKIP2                                                        WTGSDR00
181500 BEF-BARC-SATZ                                                    WTGSDR00
181600     SECTION.                                                     WTGSDR00
181700                                                                  WTGSDR00
181800     MOVE       HF-BARC-INIT  TO  SDR00-BARC                      WTGSDR00
181900     MOVE       HF-DNR-DIS    TO  SDR00-BARCDNR                   WTGSDR00
182000                                                                  WTGSDR00
182100     EVALUATE   BELEGTYP                                          WTGSDR00
182200     WHEN      'AUAU'                                             WTGSDR00
182300       PERFORM  BEF-BARC-BLWE-DAT                                 WTGSDR00
182400       MOVE    '020'          TO  SDR00-BARCGFALL                 WTGSDR00
182500       PERFORM  BEF-BARC-INST                                     WTGSDR00
182600                                                                  WTGSDR00
182700     WHEN      'AUFB'                                             WTGSDR00
182800       PERFORM  BEF-BARC-BLWE-DAT                                 WTGSDR00
182900       MOVE    '022'          TO  SDR00-BARCGFALL                 WTGSDR00
183000       PERFORM  BEF-BARC-INST                                     WTGSDR00
183100                                                                  WTGSDR00
183200     WHEN      'AUFH'                                             WTGSDR00
183300       PERFORM  BEF-BARC-BLWE-DAT                                 WTGSDR00
183400       MOVE    '024'          TO  SDR00-BARCGFALL                 WTGSDR00
183500       PERFORM  BEF-BARC-INST                                     WTGSDR00
183600                                                                  WTGSDR00
183700     WHEN      'AVIS'                                             WTGSDR00
183800       PERFORM  BEF-BARC-AVIS-DAT                                 WTGSDR00
183900       MOVE    '027'          TO  SDR00-BARCGFALL                 WTGSDR00
184000       PERFORM  BEF-BARC-INST                                     WTGSDR00
184100                                                                  WTGSDR00
184200     WHEN      'DUAU'                                             WTGSDR00
184300       PERFORM  BEF-BARC-DUAU-DAT                                 WTGSDR00
184400       MOVE    '039'          TO  SDR00-BARCGFALL                 WTGSDR00
184500       PERFORM  BEF-BARC-INST                                     WTGSDR00
184600                                                                  WTGSDR00
184700     WHEN      'VERE'                                             WTGSDR00
184800       PERFORM  BEF-BARC-VERE-DAT                                 WTGSDR00
184900       MOVE    '045'          TO  SDR00-BARCGFALL                 WTGSDR00
185000       PERFORM  BEF-BARC-INST                                     WTGSDR00
185100                                                                  WTGSDR00
185200     WHEN       OTHER                                             WTGSDR00
185300       CONTINUE                                                   WTGSDR00
185400     END-EVALUATE                                                 WTGSDR00
185500                                                                  WTGSDR00
185600     .                                                            WTGSDR00
185700                                                                  WTGSDR00
185800 BEF-BARC-SATZ-END.                                               WTGSDR00
185900     EXIT.                                                        WTGSDR00
186000     EJECT                                                        WTGSDR00
186100*                                                                 WTGSDR00
186200***      BARCODE: BEFÜLLEN ABRECHNUNGSDATUM AUS BLWE              WTGSDR00
186300*                                                                 WTGSDR00
186400     SKIP2                                                        WTGSDR00
186500 BEF-BARC-BLWE-DAT                                                WTGSDR00
186600     SECTION.                                                     WTGSDR00
186700                                                                  WTGSDR00
186800     IF           BLWESCHL-AFDT-I      =  'V'                     WTGSDR00
186900     THEN                                                         WTGSDR00
187000       MOVE       BLWESCHL-AFDT        TO  HF-TS-DATUM            WTGSDR00
187100       MOVE CORR  HF-TS-DATUM          TO  HF-TTMMJHJJ-I          WTGSDR00
187200       MOVE       HF-TTMMJHJJ-I        TO  SDR00-BARCABRDAT       WTGSDR00
187300     ELSE                                                         WTGSDR00
187400       MOVE      '01.01.0001'          TO  SDR00-BARCABRDAT       WTGSDR00
187500     END-IF                                                       WTGSDR00
187600                                                                  WTGSDR00
187700     .                                                            WTGSDR00
187800                                                                  WTGSDR00
187900 BEF-BARC-BLWE-DAT-END.                                           WTGSDR00
188000     EXIT.                                                        WTGSDR00
188100     EJECT                                                        WTGSDR00
188200*                                                                 WTGSDR00
188300***      BARCODE: BEFÜLLEN ABR.DATUM BEI BELEGTYP "AVIS" -        WTGSDR00
188400***      DATEN AUS TEXTZEILE PARSEN.                              WTGSDR00
188500*                                                                 WTGSDR00
188600     SKIP2                                                        WTGSDR00
188700 BEF-BARC-AVIS-DAT                                                WTGSDR00
188800     SECTION.                                                     WTGSDR00
188900                                                                  WTGSDR00
189000     MOVE      '01.01.0001'            TO  SDR00-BARCABRDAT       WTGSDR00
189100                                                                  WTGSDR00
189200**** SATZ MIT ABR-DAT SUCHEN:                                     WTGSDR00
189300     MOVE       REPORT-ID OF WGP4INFO  TO  HF-TEXT-REPORT-ID      WTGSDR00
189400     MOVE       01                     TO  HF-TEXT-XPOS           WTGSDR00
189500     MOVE       78                     TO  HF-TEXT-YPOS           WTGSDR00
189600     MOVE       08                     TO  HF-TEXT-LEN-VON        WTGSDR00
189700     MOVE       10                     TO  HF-TEXT-LEN-BIS        WTGSDR00
189800     PERFORM    SELECT-BARC-TEXT                                  WTGSDR00
189900                                                                  WTGSDR00
190000     IF         HF-TEXT-ZEILENTEXT  NOT =  SPACES                 WTGSDR00
190100     THEN                                                         WTGSDR00
190200       MOVE     HF-TEXT-ZEILENTEXT(1:10)                          WTGSDR00
190300       TO       HF-TEXT-ABRDAT                                    WTGSDR00
190400                                                                  WTGSDR00
190500**** TAG & MONAT WIRD GGF. 1STELLIG ANGELIEFERT->2ST.:            WTGSDR00
190600       PERFORM  UMFORMATIEREN-GEOS-DAT                            WTGSDR00
190700       IF       GEFUNDEN                                          WTGSDR00
190800       THEN                                                       WTGSDR00
190900         MOVE   HF-DAT                 TO  SDR00-BARCABRDAT       WTGSDR00
191000       END-IF                                                     WTGSDR00
191100     END-IF                                                       WTGSDR00
191200                                                                  WTGSDR00
191300     .                                                            WTGSDR00
191400                                                                  WTGSDR00
191500 BEF-BARC-AVIS-DAT-END.                                           WTGSDR00
191600     EXIT.                                                        WTGSDR00
191700     EJECT                                                        WTGSDR00
191800*                                                                 WTGSDR00
191900***      BARCODE: BEFÜLLEN ABR.DATUM BEI BELEGTYP "DUAU" -        WTGSDR00
192000***      DATEN AUS TEXTZEILE PARSEN. BSP: "12345678-T.M.JHJJ"     WTGSDR00
192100*                                                                 WTGSDR00
192200     SKIP2                                                        WTGSDR00
192300 BEF-BARC-DUAU-DAT                                                WTGSDR00
192400     SECTION.                                                     WTGSDR00
192500                                                                  WTGSDR00
192600     MOVE      '01.01.0001'            TO  SDR00-BARCABRDAT       WTGSDR00
192700                                                                  WTGSDR00
192800**** SATZ MIT ABR-DAT SUCHEN:                                     WTGSDR00
192900     MOVE       REPORT-ID OF WGP4INFO  TO  HF-TEXT-REPORT-ID      WTGSDR00
193000     MOVE       52                     TO  HF-TEXT-XPOS           WTGSDR00
193100     MOVE       07                     TO  HF-TEXT-YPOS           WTGSDR00
193200     MOVE       17                     TO  HF-TEXT-LEN-VON        WTGSDR00
193300     MOVE       19                     TO  HF-TEXT-LEN-BIS        WTGSDR00
193400     PERFORM    SELECT-BARC-TEXT                                  WTGSDR00
193500                                                                  WTGSDR00
193600     IF         HF-TEXT-ZEILENTEXT  NOT =  SPACES                 WTGSDR00
193700     THEN                                                         WTGSDR00
193800**** ABRECHNUNGSNUMMER: POS1 BIS '-' (NICHT BENÖTIGT)             WTGSDR00
193900       PERFORM  WITH TEST BEFORE                                  WTGSDR00
194000       VARYING  I    FROM 1 BY 1                                  WTGSDR00
194100       UNTIL    I >  LENGTH OF HF-TEXT-ZEILENTEXT                 WTGSDR00
194200       OR       HF-TEXT-ZEILENTEXT(I:1) = '-'                     WTGSDR00
194300         CONTINUE                                                 WTGSDR00
194400       END-PERFORM                                                WTGSDR00
194500                                                                  WTGSDR00
194600       MOVE     HF-TEXT-ZEILENTEXT(I + 1:10)                      WTGSDR00
194700       TO       HF-TEXT-ABRDAT                                    WTGSDR00
194800                                                                  WTGSDR00
194900**** TAG & MONAT WIRD GGF. 1STELLIG ANGELIEFERT->2ST.:            WTGSDR00
195000       PERFORM  UMFORMATIEREN-GEOS-DAT                            WTGSDR00
195100       IF       GEFUNDEN                                          WTGSDR00
195200       THEN                                                       WTGSDR00
195300         MOVE   HF-DAT                 TO  SDR00-BARCABRDAT       WTGSDR00
195400       END-IF                                                     WTGSDR00
195500     END-IF                                                       WTGSDR00
195600                                                                  WTGSDR00
195700     .                                                            WTGSDR00
195800                                                                  WTGSDR00
195900 BEF-BARC-DUAU-DAT-END.                                           WTGSDR00
196000     EXIT.                                                        WTGSDR00
196100     EJECT                                                        WTGSDR00
196200*                                                                 WTGSDR00
196300***      BARCODE: BEFÜLLEN ABR.DATUM BEI BELEGTYP "VERE" -        WTGSDR00
196400***      DATEN AUS TEXTZEILE PARSEN.                              WTGSDR00
196500*                                                                 WTGSDR00
196600     SKIP2                                                        WTGSDR00
196700 BEF-BARC-VERE-DAT                                                WTGSDR00
196800     SECTION.                                                     WTGSDR00
196900                                                                  WTGSDR00
197000     MOVE      '01.01.0001'            TO  SDR00-BARCABRDAT       WTGSDR00
197100                                                                  WTGSDR00
197200**** SATZ MIT ABR-DAT SUCHEN:                                     WTGSDR00
197300     MOVE       REPORT-ID OF WGP4INFO  TO  HF-TEXT-REPORT-ID      WTGSDR00
197400     MOVE       01                     TO  HF-TEXT-XPOS           WTGSDR00
197500     MOVE       78                     TO  HF-TEXT-YPOS           WTGSDR00
197600     MOVE       08                     TO  HF-TEXT-LEN-VON        WTGSDR00
197700     MOVE       10                     TO  HF-TEXT-LEN-BIS        WTGSDR00
197800     PERFORM    SELECT-BARC-TEXT                                  WTGSDR00
197900                                                                  WTGSDR00
198000     IF         HF-TEXT-ZEILENTEXT  NOT =  SPACES                 WTGSDR00
198100     THEN                                                         WTGSDR00
198200       MOVE     HF-TEXT-ZEILENTEXT(1:10)                          WTGSDR00
198300       TO       HF-TEXT-ABRDAT                                    WTGSDR00
198400                                                                  WTGSDR00
198500**** TAG & MONAT WIRD GGF. 1STELLIG ANGELIEFERT->2ST.:            WTGSDR00
198600       PERFORM  UMFORMATIEREN-GEOS-DAT                            WTGSDR00
198700       IF       GEFUNDEN                                          WTGSDR00
198800       THEN                                                       WTGSDR00
198900         MOVE   HF-DAT                 TO  SDR00-BARCABRDAT       WTGSDR00
199000       END-IF                                                     WTGSDR00
199100     END-IF                                                       WTGSDR00
199200                                                                  WTGSDR00
199300     .                                                            WTGSDR00
199400                                                                  WTGSDR00
199500 BEF-BARC-VERE-DAT-END.                                           WTGSDR00
199600     EXIT.                                                        WTGSDR00
199700     EJECT                                                        WTGSDR00
199800*                                                                 WTGSDR00
199900***      BARCODE: UMFORMATIEREN DATUM GEOS-FORMAT -> TT.MM.JHJJ   WTGSDR00
200000*                                                                 WTGSDR00
200100     SKIP2                                                        WTGSDR00
200200 UMFORMATIEREN-GEOS-DAT                                           WTGSDR00
200300     SECTION.                                                     WTGSDR00
200400                                                                  WTGSDR00
200500     SET      NICHT-GEFUNDEN       TO  TRUE                       WTGSDR00
200600                                                                  WTGSDR00
200700     EVALUATE TRUE                                                WTGSDR00
200800**** DIESE STELLEN MÜSSEN BEI JEDEM DATUMSFORMAT NUMERISCH SEIN:  WTGSDR00
200900     WHEN     HF-TEXT-ABRDAT-1     NOT NUMERIC                    WTGSDR00
201000     WHEN     HF-TEXT-ABRDAT-7     NOT NUMERIC                    WTGSDR00
201100     WHEN     HF-TEXT-ABRDAT-8     NOT NUMERIC                    WTGSDR00
201200       CONTINUE                                                   WTGSDR00
201300                                                                  WTGSDR00
201400**** TT.M.JHJJ:                                                   WTGSDR00
201500     WHEN     HF-TEXT-ABRDAT-3      = '.'                         WTGSDR00
201600     AND      HF-TEXT-ABRDAT-5      = '.'                         WTGSDR00
201700       MOVE   HF-TEXT-ABRDAT-1     TO  HF-DAT-TT-Z                WTGSDR00
201800       MOVE   HF-TEXT-ABRDAT-2     TO  HF-DAT-TT-E                WTGSDR00
201900       MOVE   ZERO                 TO  HF-DAT-MM-Z                WTGSDR00
202000       MOVE   HF-TEXT-ABRDAT-4     TO  HF-DAT-MM-E                WTGSDR00
202100       MOVE   HF-TEXT-ABRDAT(6:4)  TO  HF-DAT-JHJJ                WTGSDR00
202200       SET    GEFUNDEN             TO  TRUE                       WTGSDR00
202300**** T.M.JHJJ:                                                    WTGSDR00
202400     WHEN     HF-TEXT-ABRDAT-2      = '.'                         WTGSDR00
202500     AND      HF-TEXT-ABRDAT-4      = '.'                         WTGSDR00
202600       MOVE   ZERO                 TO  HF-DAT-TT-Z                WTGSDR00
202700       MOVE   HF-TEXT-ABRDAT-1     TO  HF-DAT-TT-E                WTGSDR00
202800       MOVE   ZERO                 TO  HF-DAT-MM-Z                WTGSDR00
202900       MOVE   HF-TEXT-ABRDAT-3     TO  HF-DAT-MM-E                WTGSDR00
203000       MOVE   HF-TEXT-ABRDAT(5:4)  TO  HF-DAT-JHJJ                WTGSDR00
203100       SET    GEFUNDEN             TO  TRUE                       WTGSDR00
203200**** TT.MM.JHJJ:                                                  WTGSDR00
203300     WHEN     HF-TEXT-ABRDAT-3      = '.'                         WTGSDR00
203400     AND      HF-TEXT-ABRDAT-6      = '.'                         WTGSDR00
203500       MOVE   HF-TEXT-ABRDAT       TO  SDR00-BARCABRDAT           WTGSDR00
203600**** T.MM.JHJJ:                                                   WTGSDR00
203700     WHEN     HF-TEXT-ABRDAT-2      = '.'                         WTGSDR00
203800     AND      HF-TEXT-ABRDAT-5      = '.'                         WTGSDR00
203900       MOVE   ZERO                 TO  HF-DAT-TT-Z                WTGSDR00
204000       MOVE   HF-TEXT-ABRDAT-1     TO  HF-DAT-TT-E                WTGSDR00
204100       MOVE   HF-TEXT-ABRDAT-3     TO  HF-DAT-MM-Z                WTGSDR00
204200       MOVE   HF-TEXT-ABRDAT-4     TO  HF-DAT-MM-E                WTGSDR00
204300       MOVE   HF-TEXT-ABRDAT(6:4)  TO  HF-DAT-JHJJ                WTGSDR00
204400       MOVE   HF-DAT               TO  SDR00-BARCABRDAT           WTGSDR00
204500                                                                  WTGSDR00
204600     WHEN     OTHER                                               WTGSDR00
204700       CONTINUE                                                   WTGSDR00
204800     END-EVALUATE                                                 WTGSDR00
204900                                                                  WTGSDR00
205000     .                                                            WTGSDR00
205100                                                                  WTGSDR00
205200 UMFORMATIEREN-GEOS-DAT-END.                                      WTGSDR00
205300     EXIT.                                                        WTGSDR00
205400     EJECT                                                        WTGSDR00
205500*                                                                 WTGSDR00
205600***      BARCODE: BEFÜLLEN INSTITUT                               WTGSDR00
205700*                                                                 WTGSDR00
205800     SKIP2                                                        WTGSDR00
205900 BEF-BARC-INST                                                    WTGSDR00
206000     SECTION.                                                     WTGSDR00
206100                                                                  WTGSDR00
206200     EVALUATE   TRUE                                              WTGSDR00
206300     WHEN       INST-00  MOVE '0100'   TO  SDR00-BARCMAND         WTGSDR00
206400     WHEN       INST-10  MOVE '0110'   TO  SDR00-BARCMAND         WTGSDR00
206500     WHEN       INST-01  MOVE '0101'   TO  SDR00-BARCMAND         WTGSDR00
206600     WHEN       INST-09  MOVE '0109'   TO  SDR00-BARCMAND         WTGSDR00
206700     WHEN       OTHER    MOVE  SPACES  TO  SDR00-BARCMAND         WTGSDR00
206800     END-EVALUATE                                                 WTGSDR00
206900                                                                  WTGSDR00
207000     .                                                            WTGSDR00
207100                                                                  WTGSDR00
207200 BEF-BARC-INST-END.                                               WTGSDR00
207300     EXIT.                                                        WTGSDR00
207400     EJECT                                                        WTGSDR00
207500*                                                                 WTGSDR00
207600***      AUSGEBEN STEUERDATEN FÜR ARCHIVIERUNG 'COLD'             WTGSDR00
207700***      WIRD VOR DEM 1. SATZ DES JEW. DRUCKS AUSGEGEBEN.         WTGSDR00
207800***      SEITE,XPOS,YPOS,FMT:=0; TEXT:=COLD-STEUERDATEN;          WTGSDR00
207900***      RESTLICHE FELDER UNVERÄNDERT                             WTGSDR00
208000***      *ACHTUNG:* PDF-LOGIK FÜR BARCODE- UND COLD-SATZ          WTGSDR00
208100***                 IMMER GEMEINSAM ÄNDERN!                       WTGSDR00
208200*                                                                 WTGSDR00
208300     SKIP2                                                        WTGSDR00
208400*                                                                 WTGSDR00
208500***      AUSGEBEN DATEN FÜR 'COLD'                                WTGSDR00
208600*                                                                 WTGSDR00
208700     SKIP2                                                        WTGSDR00
208800 CHK-AUSGEBEN-COLD                                                WTGSDR00
208900     SECTION.                                                     WTGSDR00
209000                                                                  WTGSDR00
209100     IF           COLD-J                                          WTGSDR00
209200     THEN                                                         WTGSDR00
209300       PERFORM    BEF-COLD-SATZ                                   WTGSDR00
209400                                                                  WTGSDR00
209500       MOVE       ZERO          TO  SDR00-SEITE                   WTGSDR00
209600       MOVE       ZERO          TO  SDR00-XPOS                    WTGSDR00
209700       MOVE       ZERO          TO  SDR00-YPOS                    WTGSDR00
209800       MOVE       ZERO          TO  SDR00-FORMAT                  WTGSDR00
209900       MOVE       HF-COLD-SATZ  TO  SDR00-TEXT                    WTGSDR00
210000                                                                  WTGSDR00
210100*     PDF + EINIGE BELEGTYPEN NICHT AUF AUS0X AUSGEBEN            WTGSDR00
210200       IF         PDF-J                                           WTGSDR00
210300       AND      ( BELEGTYP      = 'DERE'                          WTGSDR00
210400       OR         BELEGTYP      = 'DGBH'                          WTGSDR00
210500       OR         BELEGTYP      = 'DGEB'                          WTGSDR00
210600       OR         BELEGTYP      = 'MARK'                          WTGSDR00
210700       OR         BELEGTYP      = 'VERF'                          WTGSDR00
210800       OR         BELEGTYP      = 'MAUE' )                        WTGSDR00
210900       THEN                                                       WTGSDR00
211000         CONTINUE                                                 WTGSDR00
211100       ELSE                                                       WTGSDR00
211200         PERFORM  WRITE-AUS0X                                     WTGSDR00
211300       END-IF                                                     WTGSDR00
211400                                                                  WTGSDR00
211500       IF         PDF-J                                           WTGSDR00
211600       THEN                                                       WTGSDR00
211700         PERFORM  WRITE-FILE-PDF                                  WTGSDR00
211800       END-IF                                                     WTGSDR00
211900                                                                  WTGSDR00
212000       SET        COLD-N        TO  TRUE                          WTGSDR00
212100     END-IF                                                       WTGSDR00
212200                                                                  WTGSDR00
212300     .                                                            WTGSDR00
212400                                                                  WTGSDR00
212500 CHK-AUSGEBEN-COLD-END.                                           WTGSDR00
212600     EXIT.                                                        WTGSDR00
212700     EJECT                                                        WTGSDR00
212800*                                                                 WTGSDR00
212900***      BEFÜLLEN STEUERDATEN FÜR ARCHIVIERUNG 'COLD'             WTGSDR00
213000*                                                                 WTGSDR00
213100     SKIP2                                                        WTGSDR00
213200 BEF-COLD-SATZ                                                    WTGSDR00
213300     SECTION.                                                     WTGSDR00
213400                                                                  WTGSDR00
213500     MOVE       REPORT-ID OF WGP4INFO  TO  HF-COLD-RID            WTGSDR00
213600     MOVE       BELEGTYP               TO  HF-COLD-BTYP           WTGSDR00
213700     MOVE       HF-DNR-DIS             TO  HF-COLD-DNR            WTGSDR00
213800                                                                  WTGSDR00
213900     EVALUATE   TRUE                                              WTGSDR00
214000     WHEN       INST-00  MOVE '00'     TO  HF-COLD-INST           WTGSDR00
214100     WHEN       INST-10  MOVE '10'     TO  HF-COLD-INST           WTGSDR00
214200     WHEN       INST-01  MOVE '01'     TO  HF-COLD-INST           WTGSDR00
214300     WHEN       INST-09  MOVE '09'     TO  HF-COLD-INST           WTGSDR00
214400     WHEN       OTHER    MOVE  SPACES  TO  HF-COLD-INST           WTGSDR00
214500     END-EVALUATE                                                 WTGSDR00
214600                                                                  WTGSDR00
214700     MOVE       SPACES                 TO  HF-COLD-KZ-BEI-LEI     WTGSDR00
214800                                                                  WTGSDR00
214900     IF         K01BATCH                                          WTGSDR00
215000     AND        HF-BELEG-UEB            = 'DAKL'                  WTGSDR00
215100     AND        TDNL-ANZ-AKT            >  ZERO                   WTGSDR00
215200     THEN                                                         WTGSDR00
215300       SEARCH   ALL TAB-DNL                                       WTGSDR00
215400       AT END   CONTINUE                                          WTGSDR00
215500       WHEN     TDNL-KEY(TDNL-I)        =  HF-COLD-DNR            WTGSDR00
215600         MOVE  'J'                     TO  HF-COLD-KZ-BEI-LEI     WTGSDR00
215700       END-SEARCH                                                 WTGSDR00
215800     END-IF                                                       WTGSDR00
215900                                                                  WTGSDR00
216000     IF         SEL-WG4DEPOT-OK                                   WTGSDR00
216100     THEN                                                         WTGSDR00
216200       MOVE     ORGEH-CODE OF WG4DEPOT  TO  HF-COLD-DEP-OE        WTGSDR00
216300     ELSE                                                         WTGSDR00
216400       MOVE     SPACES                  TO  HF-COLD-DEP-OE        WTGSDR00
216500     END-IF                                                       WTGSDR00
216600                                                                  WTGSDR00
216700     .                                                            WTGSDR00
216800                                                                  WTGSDR00
216900 BEF-COLD-SATZ-END.                                               WTGSDR00
217000     EXIT.                                                        WTGSDR00
217100     EJECT                                                        WTGSDR00
217200*                                                                 WTGSDR00
217300***      AUFBEREITEN FORMAT: GEZONTE BIT-DARSTELLUNG              WTGSDR00
217400*                                                                 WTGSDR00
217500     SKIP2                                                        WTGSDR00
217600 AUFBEREITEN-FORMAT                                               WTGSDR00
217700     SECTION.                                                     WTGSDR00
217800                                                                  WTGSDR00
217900     MOVE  FORMAT              TO  HF-KV22                        WTGSDR00
218000                                                                  WTGSDR00
218100     MOVE 'DCKONV22'           TO  PROGRAMM                       WTGSDR00
218200     CALL  PROGRAMM  USING     BY  CONTENT    HF-KV22             WTGSDR00
218300                               BY  CONTENT    HF-KV22-LEN         WTGSDR00
218400                               BY  REFERENCE  HF-KV22-BITS        WTGSDR00
218500                                                                  WTGSDR00
218600     .                                                            WTGSDR00
218700                                                                  WTGSDR00
218800 AUFBEREITEN-FORMAT-END.                                          WTGSDR00
218900     EXIT.                                                        WTGSDR00
219000     EJECT                                                        WTGSDR00
219100*                                                                 WTGSDR00
219200***      KORRIGIEREN ZEILENTEXT, FALLS MAND=PSK & DIV. KRIT.      WTGSDR00
219300*                                                                 WTGSDR00
219400     SKIP2                                                        WTGSDR00
219500 KORRIGIEREN-TEXT                                                 WTGSDR00
219600     SECTION.                                                     WTGSDR00
219700                                                                  WTGSDR00
219800     IF         MAND-ID OF WGP4INFO   = 'PSK'                     WTGSDR00
219900     THEN                                                         WTGSDR00
220000       EVALUATE TRUE                                              WTGSDR00
220100       WHEN     HF-PSK-ADR-ZEI-NR  =  ZERO                        WTGSDR00
220200       AND      ZEILENTEXT         =  KC-STPOST-G                 WTGSDR00
220300         MOVE   4                 TO  HF-PSK-ADR-ZEI-NR           WTGSDR00
220400         MOVE   KC-STPOST-K       TO  HF-ADR-5                    WTGSDR00
220500                                                                  WTGSDR00
220600       WHEN     HF-PSK-ADR-ZEI-NR  =  ZERO                        WTGSDR00
220700       AND      ZEILENTEXT         =  KC-GSVERS                   WTGSDR00
220800         MOVE   4                 TO  HF-PSK-ADR-ZEI-NR           WTGSDR00
220900                                                                  WTGSDR00
221000       WHEN    (HF-PSK-ADR-ZEI-NR >=  4  AND  <= 6)               WTGSDR00
221100         ADD    1                 TO  HF-PSK-ADR-ZEI-NR           WTGSDR00
221200                                                                  WTGSDR00
221300       WHEN     OTHER                 CONTINUE                    WTGSDR00
221400       END-EVALUATE                                               WTGSDR00
221500     END-IF                                                       WTGSDR00
221600                                                                  WTGSDR00
221700                                                                  WTGSDR00
221800     EVALUATE   TRUE                                              WTGSDR00
221900     WHEN       HF-PSK-ADR-ZEI-NR  =  4                           WTGSDR00
222000       PERFORM  KORR-ADR-4                                        WTGSDR00
222100                                                                  WTGSDR00
222200     WHEN       HF-PSK-ADR-ZEI-NR  =  5                           WTGSDR00
222300     AND        HF-ADR-5       NOT =  SPACES                      WTGSDR00
222400       MOVE     HF-ADR-5          TO  ZEILENTEXT                  WTGSDR00
222500                                                                  WTGSDR00
222600     WHEN       OTHER                 CONTINUE                    WTGSDR00
222700     END-EVALUATE                                                 WTGSDR00
222800                                                                  WTGSDR00
222900     .                                                            WTGSDR00
223000                                                                  WTGSDR00
223100 KORRIGIEREN-TEXT-END.                                            WTGSDR00
223200     EXIT.                                                        WTGSDR00
223300     EJECT                                                        WTGSDR00
223400*                                                                 WTGSDR00
223500***      KORRIGIEREN ADRESSE, 4. ZEILE                            WTGSDR00
223600*                                                                 WTGSDR00
223700     SKIP2                                                        WTGSDR00
223800 KORR-ADR-4                                                       WTGSDR00
223900     SECTION.                                                     WTGSDR00
224000                                                                  WTGSDR00
224100     EVALUATE HF-DNR-DIS                                          WTGSDR00
224200     WHEN     1700000       THRU  1849999                         WTGSDR00
224300     WHEN     3500000       THRU  3879999                         WTGSDR00
224400       MOVE   HF-DNR-DIS      TO  HF-ZT-PBON-DNR                  WTGSDR00
224500       MOVE   KC-ZT-PBON      TO  ZEILENTEXT                      WTGSDR00
224600                                                                  WTGSDR00
224700     WHEN     1850000       THRU  1879999                         WTGSDR00
224800     WHEN     1950000       THRU  1999999                         WTGSDR00
224900       MOVE   HF-DNR-DIS      TO  HF-ZT-WBON-DNR                  WTGSDR00
225000       MOVE   KC-ZT-WBON      TO  ZEILENTEXT                      WTGSDR00
225100                                                                  WTGSDR00
225200     WHEN     1880000       THRU  1949999                         WTGSDR00
225300     WHEN     3880000       THRU  3949999                         WTGSDR00
225400       MOVE   HF-DNR-DIS      TO  HF-ZT-EFFK-DNR                  WTGSDR00
225500       MOVE   KC-ZT-EFFK      TO  ZEILENTEXT                      WTGSDR00
225600                                                                  WTGSDR00
225700     WHEN     7600000       THRU  7629999                         WTGSDR00
225800       MOVE   HF-DNR-DIS      TO  HF-ZT-VPLA-DNR                  WTGSDR00
225900       MOVE   KC-ZT-VPLA      TO  ZEILENTEXT                      WTGSDR00
226000                                                                  WTGSDR00
226100     WHEN     8100000       THRU  8409999                         WTGSDR00
226200       MOVE   HF-DNR-DIS      TO  HF-ZT-NDEP-DNR                  WTGSDR00
226300       MOVE   KC-ZT-NDEP      TO  ZEILENTEXT                      WTGSDR00
226400                                                                  WTGSDR00
226500     WHEN     8500000       THRU  8579999                         WTGSDR00
226600       MOVE   HF-DNR-DIS      TO  HF-ZT-EKG-DNR                   WTGSDR00
226700       MOVE   KC-ZT-EKG       TO  ZEILENTEXT                      WTGSDR00
226800                                                                  WTGSDR00
226900     WHEN     OTHER                                               WTGSDR00
227000       MOVE   HF-DNR-DIS      TO  HF-ZT-DNRT-DNR                  WTGSDR00
227100       MOVE   KC-ZT-DNRT      TO  ZEILENTEXT                      WTGSDR00
227200     END-EVALUATE                                                 WTGSDR00
227300                                                                  WTGSDR00
227400     .                                                            WTGSDR00
227500                                                                  WTGSDR00
227600 KORR-ADR-4-END.                                                  WTGSDR00
227700     EXIT.                                                        WTGSDR00
227800     EJECT                                                        WTGSDR00
227900*                                                                 WTGSDR00
228000***      AUSGABE ALS PDF:                                         WTGSDR00
228100***      AUSGABEFILE ERMITTELN (HF-O-DDN) UND SCHREIBEN           WTGSDR00
228200***      DA DIE AUSGABE ZUSÄTZLICH ERFOLGT: RESTORE DDN           WTGSDR00
228300*                                                                 WTGSDR00
228400     SKIP2                                                        WTGSDR00
228500 WRITE-FILE-PDF                                                   WTGSDR00
228600     SECTION.                                                     WTGSDR00
228700                                                                  WTGSDR00
228800**** SAVE:                                                        WTGSDR00
228900     MOVE     HF-O-DDN            TO  HF-O-DDN-SAVE               WTGSDR00
229000     MOVE     SDR00-FILE          TO  HF-SDR00-FILE-SAVE          WTGSDR00
229100                                                                  WTGSDR00
229200**** ERM. FILENAME & WRITE:                                       WTGSDR00
229300     EVALUATE TRUE                                                WTGSDR00
229400     WHEN     INST-00                                             WTGSDR00
229500       MOVE  'AUS21'              TO  HF-O-DDN                    WTGSDR00
229600                                                                  WTGSDR00
229700     WHEN     INST-10                                             WTGSDR00
229800       MOVE  'AUS22'              TO  HF-O-DDN                    WTGSDR00
229900                                                                  WTGSDR00
230000     WHEN     INST-01                                             WTGSDR00
230100       MOVE  'AUS23'              TO  HF-O-DDN                    WTGSDR00
230200                                                                  WTGSDR00
230300     WHEN     INST-09                                             WTGSDR00
230400       MOVE  'AUS24'              TO  HF-O-DDN                    WTGSDR00
230500                                                                  WTGSDR00
230600     WHEN     OTHER                                               WTGSDR00
230700       MOVE   SPACES              TO  HF-O-DDN                    WTGSDR00
230800     END-EVALUATE                                                 WTGSDR00
230900                                                                  WTGSDR00
231000     MOVE     HF-DDN              TO  SDR00-FILE                  WTGSDR00
231100                                                                  WTGSDR00
231200     PERFORM  WRITE-AUS0X                                         WTGSDR00
231300                                                                  WTGSDR00
231400**** RESTORE:                                                     WTGSDR00
231500     MOVE     HF-O-DDN-SAVE       TO  HF-O-DDN                    WTGSDR00
231600     MOVE     HF-SDR00-FILE-SAVE  TO  SDR00-FILE                  WTGSDR00
231700                                                                  WTGSDR00
231800     .                                                            WTGSDR00
231900                                                                  WTGSDR00
232000 WRITE-FILE-PDF-END.                                              WTGSDR00
232100     EXIT.                                                        WTGSDR00
232200     EJECT                                                        WTGSDR00
232300**** ************************************************************ WTGSDR00
232400****                                                              WTGSDR00
232500***      TECHNISCHE UND HILFS-ROUTINEN                            WTGSDR00
232600****                                                              WTGSDR00
232700**** ************************************************************ WTGSDR00
232800     SKIP2                                                        WTGSDR00
232900**** ************************************************************ WTGSDR00
233000***      ROUTINEN ZUM VORLAUF                                     WTGSDR00
233100**** ************************************************************ WTGSDR00
233200     SKIP2                                                        WTGSDR00
233300*                                                                 WTGSDR00
233400***      STEUERKARTE VERARBEITEN                                  WTGSDR00
233500*                                                                 WTGSDR00
233600     SKIP2                                                        WTGSDR00
233700 STEUERKARTE-VERARBEITEN                                          WTGSDR00
233800     SECTION.                                                     WTGSDR00
233900                                                                  WTGSDR00
234000     SET            ERROR-OK        TO     TRUE                   WTGSDR00
234100     SET            K01-NOT-EXIST   TO     TRUE                   WTGSDR00
234200     MOVE           K01-STPROT      TO     MERRUEB                WTGSDR00
234300     PERFORM        MERRINFO                                      WTGSDR00
234400                                                                  WTGSDR00
234500     PERFORM        READNEXT-KARTE                                WTGSDR00
234600                                                                  WTGSDR00
234700     PERFORM        WITH TEST       BEFORE                        WTGSDR00
234800     UNTIL          KARTE-NOK                                     WTGSDR00
234900                                                                  WTGSDR00
235000       MOVE         SPACES          TO     MERRUEB                WTGSDR00
235100       STRING      'STEUERKARTE='                                 WTGSDR00
235200                   '<', KBER01, '>'                               WTGSDR00
235300                    DELIMITED BY SIZE                             WTGSDR00
235400         INTO       MERRUEB                                       WTGSDR00
235500       PERFORM      MERRINFO                                      WTGSDR00
235600                                                                  WTGSDR00
235700       IF           K01PROG(1:1)    NOT = '*'                     WTGSDR00
235800       THEN                                                       WTGSDR00
235900         IF         K01-EXIST                                     WTGSDR00
236000         OR         K01-DUPLICATE                                 WTGSDR00
236100         THEN                                                     WTGSDR00
236200           SET      K01-DUPLICATE   TO     TRUE                   WTGSDR00
236300         ELSE                                                     WTGSDR00
236400           SET      K01-EXIST       TO     TRUE                   WTGSDR00
236500           PERFORM  STEUERKARTE-PRUEFEN                           WTGSDR00
236600           PERFORM  STEUERKARTE-UEBERNEHMEN                       WTGSDR00
236700         END-IF                                                   WTGSDR00
236800       END-IF                                                     WTGSDR00
236900                                                                  WTGSDR00
237000       PERFORM      READNEXT-KARTE                                WTGSDR00
237100                                                                  WTGSDR00
237200     END-PERFORM                                                  WTGSDR00
237300                                                                  WTGSDR00
237400                                                                  WTGSDR00
237500     IF             NOT K01-EXIST                                 WTGSDR00
237600     THEN                                                         WTGSDR00
237700       SET          ERROR-ERR       TO     TRUE                   WTGSDR00
237800       MOVE         K01-TEXT        TO     MERRUEB                WTGSDR00
237900       PERFORM      MERRINFO                                      WTGSDR00
238000     END-IF                                                       WTGSDR00
238100                                                                  WTGSDR00
238200     IF             ERROR-ERR                                     WTGSDR00
238300     THEN                                                         WTGSDR00
238400       SET          DUMP-NOPRINT    TO     TRUE                   WTGSDR00
238500       PERFORM      PROGRAMM-ABBRUCH                              WTGSDR00
238600     END-IF                                                       WTGSDR00
238700                                                                  WTGSDR00
238800     .                                                            WTGSDR00
238900                                                                  WTGSDR00
239000 STEUERKARTE-VERARBEITEN-END.                                     WTGSDR00
239100     EXIT.                                                        WTGSDR00
239200     EJECT                                                        WTGSDR00
239300*                                                                 WTGSDR00
239400***      STEUERKARTE PRÜFEN                                       WTGSDR00
239500*                                                                 WTGSDR00
239600     SKIP2                                                        WTGSDR00
239700 STEUERKARTE-PRUEFEN                                              WTGSDR00
239800     SECTION.                                                     WTGSDR00
239900                                                                  WTGSDR00
240000     SET          K01-PRUE-OKAY       TO     TRUE                 WTGSDR00
240100                                                                  WTGSDR00
240200                                                                  WTGSDR00
240300     IF           K01PROG             NOT =  PROGNAME             WTGSDR00
240400     THEN                                                         WTGSDR00
240500       SET        K01-PRUE-ERR        TO     TRUE                 WTGSDR00
240600       SET        ERROR-ERR           TO     TRUE                 WTGSDR00
240700       MOVE       SPACES              TO     MERRUEB              WTGSDR00
240800       STRING    'ABEND: PROGRAMMIDENTIFIKATION FEHLERHAFT'       WTGSDR00
240900                 ' - <', K01PROG, '>'                             WTGSDR00
241000                  DELIMITED BY SIZE                               WTGSDR00
241100         INTO     MERRUEB                                         WTGSDR00
241200       PERFORM    MERRINFO                                        WTGSDR00
241300     END-IF                                                       WTGSDR00
241400                                                                  WTGSDR00
241500                                                                  WTGSDR00
241600     IF           K01RPID             NOT =  SPACES               WTGSDR00
241700     THEN                                                         WTGSDR00
241800       MOVE       K01RPID             TO     HF-TIMESTAMP         WTGSDR00
241900                                                                  WTGSDR00
242000       MOVE CORR  HF-TS-DATUM         TO     HF-JHJJMMTT          WTGSDR00
242100       MOVE CORR  HF-TS-ZEIT          TO     HF-HHMMSSHS          WTGSDR00
242200                                                                  WTGSDR00
242300       EVALUATE   TRUE                                            WTGSDR00
242400       WHEN       HF-JHJJMMTT         NOT    NUMERIC              WTGSDR00
242500       WHEN       HF-HHMMSSHS         NOT    NUMERIC              WTGSDR00
242600       WHEN       I7 OF HF-TS-ZEIT    NOT    NUMERIC              WTGSDR00
242700       WHEN       I1 OF HF-TIMESTAMP  NOT =  '-'                  WTGSDR00
242800       WHEN       I2 OF HF-TIMESTAMP  NOT =  '-'                  WTGSDR00
242900       WHEN       I3 OF HF-TIMESTAMP  NOT =  '-'                  WTGSDR00
243000       WHEN       I4 OF HF-TIMESTAMP  NOT =  '.'                  WTGSDR00
243100       WHEN       I5 OF HF-TIMESTAMP  NOT =  '.'                  WTGSDR00
243200       WHEN       I6 OF HF-TIMESTAMP  NOT =  '.'                  WTGSDR00
243300         SET      K01-PRUE-ERR        TO     TRUE                 WTGSDR00
243400         SET      ERROR-ERR           TO     TRUE                 WTGSDR00
243500                                                                  WTGSDR00
243600         MOVE     SPACES              TO     MERRUEB              WTGSDR00
243700         STRING  'ABEND: REPORT-ID HAT FALSCHES FORMAT'           WTGSDR00
243800                 ' - <', K01RPID, '>'                             WTGSDR00
243900                  DELIMITED BY SIZE                               WTGSDR00
244000           INTO   MERRUEB                                         WTGSDR00
244100         PERFORM  MERRINFO                                        WTGSDR00
244200                                                                  WTGSDR00
244300       WHEN       OTHER                                           WTGSDR00
244400         CONTINUE                                                 WTGSDR00
244500       END-EVALUATE                                               WTGSDR00
244600                                                                  WTGSDR00
244700     END-IF                                                       WTGSDR00
244800                                                                  WTGSDR00
244900     .                                                            WTGSDR00
245000                                                                  WTGSDR00
245100 STEUERKARTE-PRUEFEN-END.                                         WTGSDR00
245200     EXIT.                                                        WTGSDR00
245300     EJECT                                                        WTGSDR00
245400*                                                                 WTGSDR00
245500***      STEUERKARTE ÜBERNEHMEN                                   WTGSDR00
245600*                                                                 WTGSDR00
245700     SKIP2                                                        WTGSDR00
245800 STEUERKARTE-UEBERNEHMEN                                          WTGSDR00
245900     SECTION.                                                     WTGSDR00
246000                                                                  WTGSDR00
246100     IF       K01-PRUE-OKAY                                       WTGSDR00
246200     THEN                                                         WTGSDR00
246300                                                                  WTGSDR00
246400       IF     K01BATCH                                            WTGSDR00
246500       THEN                                                       WTGSDR00
246600         SET  SDR00-BATCH   TO  TRUE                              WTGSDR00
246700         MOVE '1'           TO  HF-VAKZ-UPDATE                    WTGSDR00
246800       ELSE                                                       WTGSDR00
246900         SET  SDR00-ONLINE  TO  TRUE                              WTGSDR00
247000         MOVE '9'           TO  HF-VAKZ-UPDATE                    WTGSDR00
247100       END-IF                                                     WTGSDR00
247200                                                                  WTGSDR00
247300       IF     K01UGB        =   SPACES OR LOW-VALUE               WTGSDR00
247400       THEN                                                       WTGSDR00
247500         MOVE ALL '%'       TO  HF-UGB                            WTGSDR00
247600       ELSE                                                       WTGSDR00
247700         MOVE K01UGB        TO  HF-UGB                            WTGSDR00
247800       END-IF                                                     WTGSDR00
247900                                                                  WTGSDR00
248000       IF     K01VAKZ       =   SPACES OR LOW-VALUE               WTGSDR00
248100       THEN                                                       WTGSDR00
248200         MOVE '0'           TO  HF-VAKZ1                          WTGSDR00
248300         MOVE '1'           TO  HF-VAKZ2                          WTGSDR00
248400       ELSE                                                       WTGSDR00
248500         MOVE K01VAKZ       TO  HF-VAKZ1                          WTGSDR00
248600                                HF-VAKZ2                          WTGSDR00
248700       END-IF                                                     WTGSDR00
248800                                                                  WTGSDR00
248900       IF     K01DRUCKER    =   SPACES OR LOW-VALUE               WTGSDR00
249000       THEN                                                       WTGSDR00
249100         MOVE ALL '#'       TO  HF-KARTE-DRUCKER                  WTGSDR00
249200       ELSE                                                       WTGSDR00
249300         MOVE K01DRUCKER    TO  HF-KARTE-DRUCKER                  WTGSDR00
249400       END-IF                                                     WTGSDR00
249500                                                                  WTGSDR00
249600     END-IF                                                       WTGSDR00
249700                                                                  WTGSDR00
249800     .                                                            WTGSDR00
249900                                                                  WTGSDR00
250000 STEUERKARTE-UEBERNEHMEN-END.                                     WTGSDR00
250100     EXIT.                                                        WTGSDR00
250200     EJECT                                                        WTGSDR00
250300*                                                                 WTGSDR00
250400***      VERSANDARTEN-TABELLE AUS STEUERTAB-DATEN AUFBAUEN        WTGSDR00
250500*                                                                 WTGSDR00
250600     SKIP2                                                        WTGSDR00
250700 AUFBAUEN-VERSANDARTEN-TAB                                        WTGSDR00
250800     SECTION.                                                     WTGSDR00
250900                                                                  WTGSDR00
251000     MOVE         ZERO              TO  TV-ANZ                    WTGSDR00
251100     MOVE         KC-TNAME-VERSAND  TO  SST00-I-TNAME             WTGSDR00
251200                                                                  WTGSDR00
251300     SET          STDA-01-FIRST     TO  TRUE                      WTGSDR00
251400     PERFORM      READNEXT-STDA-01                                WTGSDR00
251500                                                                  WTGSDR00
251600     PERFORM      WITH TEST     BEFORE                            WTGSDR00
251700     UNTIL        STDA-01-NOK                                     WTGSDR00
251800     OR           TV-ANZ > :TV-MAX:                               WTGSDR00
251900       MOVE       STDA-KEY OF  WGMCSTDA TO  SST00-I-KEY           WTGSDR00
252000                                                                  WTGSDR00
252100       SET        STDA-00-FIRST     TO  TRUE                      WTGSDR00
252200       PERFORM    READNEXT-STDA-00                                WTGSDR00
252300                                                                  WTGSDR00
252400       ADD        1                 TO  TV-ANZ                    WTGSDR00
252500                                                                  WTGSDR00
252600       PERFORM    WITH TEST     BEFORE                            WTGSDR00
252700       UNTIL      STDA-00-NOK                                     WTGSDR00
252800         PERFORM  BEF-VERSANDARTEN-TAB                            WTGSDR00
252900         PERFORM  READNEXT-STDA-00                                WTGSDR00
253000       END-PERFORM                                                WTGSDR00
253100                                                                  WTGSDR00
253200       PERFORM    READNEXT-STDA-01                                WTGSDR00
253300                                                                  WTGSDR00
253400     END-PERFORM                                                  WTGSDR00
253500                                                                  WTGSDR00
253600     IF           TV-ANZ > :TV-MAX:                               WTGSDR00
253700     THEN                                                         WTGSDR00
253800       PERFORM    ERR-TV-ANZ                                      WTGSDR00
253900     END-IF                                                       WTGSDR00
254000                                                                  WTGSDR00
254100     .                                                            WTGSDR00
254200                                                                  WTGSDR00
254300 AUFBAUEN-VERSANDARTEN-TAB-END.                                   WTGSDR00
254400     EXIT.                                                        WTGSDR00
254500     EJECT                                                        WTGSDR00
254600*                                                                 WTGSDR00
254700***      VERSANDARTENTABELLE LESEN: DATEN ZU KEYS                 WTGSDR00
254800*                                                                 WTGSDR00
254900     SKIP2                                                        WTGSDR00
255000 READNEXT-STDA-00                                                 WTGSDR00
255100     SECTION.                                                     WTGSDR00
255200                                                                  WTGSDR00
255300     EVALUATE TRUE                                                WTGSDR00
255400     WHEN     STDA-00-FIRST                                       WTGSDR00
255500       SET    SST00-AUF-NORM        TO  TRUE                      WTGSDR00
255600       SET    STDA-00-NEXT          TO  TRUE                      WTGSDR00
255700                                                                  WTGSDR00
255800     WHEN     STDA-00-NEXT                                        WTGSDR00
255900       SET    SST00-AUF-FOLGE       TO  TRUE                      WTGSDR00
256000                                                                  WTGSDR00
256100     WHEN     STDA-00-END                                         WTGSDR00
256200       SET    SST00-AUF-ENDE        TO  TRUE                      WTGSDR00
256300                                                                  WTGSDR00
256400     WHEN     OTHER                 CONTINUE                      WTGSDR00
256500     END-EVALUATE                                                 WTGSDR00
256600                                                                  WTGSDR00
256700     SET      SST00-ZUG-STDA-FE-00  TO  TRUE                      WTGSDR00
256800     PERFORM  AUFRUF-WCGSST00                                     WTGSDR00
256900                                                                  WTGSDR00
257000     MOVE     SST00-RC              TO  STDA-00-STATUS            WTGSDR00
257100                                                                  WTGSDR00
257200     .                                                            WTGSDR00
257300                                                                  WTGSDR00
257400 READNEXT-STDA-00-END.                                            WTGSDR00
257500     EXIT.                                                        WTGSDR00
257600     EJECT                                                        WTGSDR00
257700*                                                                 WTGSDR00
257800***      VERSANDARTENTABELLE LESEN: NUR KEYS                      WTGSDR00
257900*                                                                 WTGSDR00
258000     SKIP2                                                        WTGSDR00
258100 READNEXT-STDA-01                                                 WTGSDR00
258200     SECTION.                                                     WTGSDR00
258300                                                                  WTGSDR00
258400     EVALUATE TRUE                                                WTGSDR00
258500     WHEN     STDA-01-FIRST                                       WTGSDR00
258600       SET    SST00-AUF-NORM        TO  TRUE                      WTGSDR00
258700       SET    STDA-01-NEXT          TO  TRUE                      WTGSDR00
258800                                                                  WTGSDR00
258900     WHEN     STDA-01-NEXT                                        WTGSDR00
259000       SET    SST00-AUF-FOLGE       TO  TRUE                      WTGSDR00
259100                                                                  WTGSDR00
259200     WHEN     STDA-01-END                                         WTGSDR00
259300       SET    SST00-AUF-ENDE        TO  TRUE                      WTGSDR00
259400                                                                  WTGSDR00
259500     WHEN     OTHER                 CONTINUE                      WTGSDR00
259600     END-EVALUATE                                                 WTGSDR00
259700                                                                  WTGSDR00
259800     SET      SST00-ZUG-STDA-FE-01  TO  TRUE                      WTGSDR00
259900     PERFORM  AUFRUF-WCGSST00                                     WTGSDR00
260000                                                                  WTGSDR00
260100     MOVE     SST00-RC              TO  STDA-01-STATUS            WTGSDR00
260200                                                                  WTGSDR00
260300     .                                                            WTGSDR00
260400                                                                  WTGSDR00
260500 READNEXT-STDA-01-END.                                            WTGSDR00
260600     EXIT.                                                        WTGSDR00
260700     EJECT                                                        WTGSDR00
260800*                                                                 WTGSDR00
260900***      VERSANDARTEN-TABELLE AUS STEUERTAB-DATEN BEFÜLLEN        WTGSDR00
261000*                                                                 WTGSDR00
261100     SKIP2                                                        WTGSDR00
261200 BEF-VERSANDARTEN-TAB                                             WTGSDR00
261300     SECTION.                                                     WTGSDR00
261400                                                                  WTGSDR00
261500     EVALUATE STDA-REIHENFOLGE OF  WGMCSTDA                       WTGSDR00
261600     WHEN     1                                                   WTGSDR00
261700       MOVE   FUNCTION UPPER-CASE(STDA-VALUE OF WGMCSTDA)         WTGSDR00
261800                                               TO  TVRSD (TV-ANZ) WTGSDR00
261900                                                                  WTGSDR00
262000     WHEN     2                                                   WTGSDR00
262100       MOVE   FUNCTION UPPER-CASE(STDA-VALUE OF WGMCSTDA)         WTGSDR00
262200                                               TO  TVSEG (TV-ANZ) WTGSDR00
262300                                                                  WTGSDR00
262400     WHEN     3                                                   WTGSDR00
262500       MOVE   FUNCTION UPPER-CASE(STDA-VALUE OF WGMCSTDA)         WTGSDR00
262600                                               TO  TVGRU (TV-ANZ) WTGSDR00
262700                                                                  WTGSDR00
262800     WHEN     4                                                   WTGSDR00
262900       MOVE   FUNCTION UPPER-CASE(STDA-VALUE OF WGMCSTDA)         WTGSDR00
263000                                               TO  TVUPO (TV-ANZ) WTGSDR00
263100                                                                  WTGSDR00
263200     WHEN     5                                                   WTGSDR00
263300       MOVE   STDA-VALUE OF  WGMCSTDA          TO  HF-TV-SEITE-X  WTGSDR00
263400       MOVE   HF-TV-SEITE                      TO  TVSMIN(TV-ANZ) WTGSDR00
263500                                                                  WTGSDR00
263600     WHEN     6                                                   WTGSDR00
263700       MOVE   STDA-VALUE OF  WGMCSTDA          TO  HF-TV-SEITE-X  WTGSDR00
263800       MOVE   HF-TV-SEITE                      TO  TVSMAX(TV-ANZ) WTGSDR00
263900                                                                  WTGSDR00
264000     WHEN     OTHER                                               WTGSDR00
264100       CONTINUE                                                   WTGSDR00
264200     END-EVALUATE                                                 WTGSDR00
264300                                                                  WTGSDR00
264400     .                                                            WTGSDR00
264500                                                                  WTGSDR00
264600 BEF-VERSANDARTEN-TAB-END.                                        WTGSDR00
264700     EXIT.                                                        WTGSDR00
264800     EJECT                                                        WTGSDR00
264900*                                                                 WTGSDR00
265000***      TABELLE BELEGUNTERDRÜCKUNGEN AUFBAUEN                    WTGSDR00
265100*                                                                 WTGSDR00
265200     SKIP2                                                        WTGSDR00
265300 AUFBAUEN-BEUN-TAB                                                WTGSDR00
265400     SECTION.                                                     WTGSDR00
265500                                                                  WTGSDR00
265600     PERFORM      OPEN-CUR-BEUN                                   WTGSDR00
265700                                                                  WTGSDR00
265800     PERFORM      FETCH-CUR-BEUN                                  WTGSDR00
265900                                                                  WTGSDR00
266000     PERFORM      WITH TEST BEFORE                                WTGSDR00
266100     UNTIL        SQLCODE           =  +100                       WTGSDR00
266200                                                                  WTGSDR00
266300       ADD        1                 TO  TBU-ANZ                   WTGSDR00
266400                                                                  WTGSDR00
266500       MOVE       HF-BU-NAME        TO  TBUNAME     (TBU-ANZ)     WTGSDR00
266600       MOVE       HF-GESCHAEFTSFALL TO  TBUGESCHFALL(TBU-ANZ)     WTGSDR00
266700       MOVE       HF-MANDANT        TO  TBUMANDANT  (TBU-ANZ)     WTGSDR00
266800       MOVE       HF-GILT-VON       TO  TBUGILTVON  (TBU-ANZ)     WTGSDR00
266900       MOVE       HF-GILT-BIS       TO  TBUGILTBIS  (TBU-ANZ)     WTGSDR00
267000                                                                  WTGSDR00
267100       PERFORM    FETCH-CUR-BEUN                                  WTGSDR00
267200     END-PERFORM                                                  WTGSDR00
267300                                                                  WTGSDR00
267400     PERFORM      CLOSE-CUR-BEUN                                  WTGSDR00
267500                                                                  WTGSDR00
267600     .                                                            WTGSDR00
267700                                                                  WTGSDR00
267800 AUFBAUEN-BEUN-TAB-END.                                           WTGSDR00
267900     EXIT.                                                        WTGSDR00
268000     EJECT                                                        WTGSDR00
268100*                                                                 WTGSDR00
268200***      TABELLE BELEGUNTERDRÜCKUNGEN-AUSNAHMEN AUFBAUEN          WTGSDR00
268300*                                                                 WTGSDR00
268400     SKIP2                                                        WTGSDR00
268500 AUFBAUEN-BEUN-AUSN-TAB                                           WTGSDR00
268600     SECTION.                                                     WTGSDR00
268700                                                                  WTGSDR00
268800     PERFORM      OPEN-CUR-BEUN-AUSN                              WTGSDR00
268900                                                                  WTGSDR00
269000     PERFORM      FETCH-CUR-BEUN-AUSN                             WTGSDR00
269100                                                                  WTGSDR00
269200     PERFORM      WITH TEST BEFORE                                WTGSDR00
269300     UNTIL        SQLCODE           =  +100                       WTGSDR00
269400                                                                  WTGSDR00
269500       ADD        1                 TO  TBUA-ANZ                  WTGSDR00
269600                                                                  WTGSDR00
269700       MOVE       HF-GESCHAEFTSFALL TO  TBUAGESCHFALL(TBUA-ANZ)   WTGSDR00
269800                                                                  WTGSDR00
269900       PERFORM    FETCH-CUR-BEUN-AUSN                             WTGSDR00
270000     END-PERFORM                                                  WTGSDR00
270100                                                                  WTGSDR00
270200     PERFORM      CLOSE-CUR-BEUN-AUSN                             WTGSDR00
270300                                                                  WTGSDR00
270400     .                                                            WTGSDR00
270500                                                                  WTGSDR00
270600 AUFBAUEN-BEUN-AUSN-TAB-END.                                      WTGSDR00
270700     EXIT.                                                        WTGSDR00
270800     EJECT                                                        WTGSDR00
270900*                                                                 WTGSDR00
271000***      DNR-LEI-TABELLE AUS EIN01 AUFBAUEN                       WTGSDR00
271100*                                                                 WTGSDR00
271200     SKIP2                                                        WTGSDR00
271300 AUFBAUEN-TAB-DNL                                                 WTGSDR00
271400     SECTION.                                                     WTGSDR00
271500                                                                  WTGSDR00
271600     MOVE        ZERO                TO  TDNL-ANZ-AKT             WTGSDR00
271700                                         TDNL-ANZ-ALLOC           WTGSDR00
271800                                                                  WTGSDR00
271900     INITIALIZE  CTABVI00                                         WTGSDR00
272000     MOVE       -1                   TO  CTBIADDR-B               WTGSDR00
272100     MOVE        1                   TO  CTBIATE                  WTGSDR00
272200                                                                  WTGSDR00
272300     PERFORM     READNEXT-EIN01                                   WTGSDR00
272400                                                                  WTGSDR00
272500     PERFORM     WITH TEST BEFORE                                 WTGSDR00
272600     UNTIL       EIN01-NOK                                        WTGSDR00
272700       ADD       1                   TO  TDNL-ANZ-AKT             WTGSDR00
272800                                                                  WTGSDR00
272900       IF        TDNL-ANZ-AKT         >  TDNL-ANZ-ALLOC           WTGSDR00
273000       THEN                                                       WTGSDR00
273100         PERFORM TAB-DNL-ERWEITERN                                WTGSDR00
273200       END-IF                                                     WTGSDR00
273300                                                                  WTGSDR00
273400       MOVE      EBER01              TO  TDNL-KEY(TDNL-ANZ-AKT)   WTGSDR00
273500                                                                  WTGSDR00
273600       PERFORM   READNEXT-EIN01                                   WTGSDR00
273700     END-PERFORM                                                  WTGSDR00
273800                                                                  WTGSDR00
273900     .                                                            WTGSDR00
274000                                                                  WTGSDR00
274100 END-SECTION.                                                     WTGSDR00
274200     EXIT.                                                        WTGSDR00
274300     EJECT                                                        WTGSDR00
274400*                                                                 WTGSDR00
274500***      TAB-DNL ERSTMALIG AUFBAUEN BZW. ERWEITERN                WTGSDR00
274600*                                                                 WTGSDR00
274700     SKIP2                                                        WTGSDR00
274800 TAB-DNL-ERWEITERN                                                WTGSDR00
274900     SECTION.                                                     WTGSDR00
275000                                                                  WTGSDR00
275100     MOVE      'EXPA'                 TO  CTBIFUNC                WTGSDR00
275200     MOVE       LENGTH OF TAB-DNL     TO  CTBILTE                 WTGSDR00
275300                                                                  WTGSDR00
275400     PERFORM    AUFRUF-DCTABVI0                                   WTGSDR00
275500                                                                  WTGSDR00
275600     COMPUTE    TDNL-ANZ-ALLOC        =  (CTBIEND-B - CTBIADDR-B) WTGSDR00
275700                                      /   LENGTH OF TAB-DNL       WTGSDR00
275800                                                                  WTGSDR00
275900     IF         TDNL-ANZ-ALLOC        > :TDNL-MAX:                WTGSDR00
276000     THEN                                                         WTGSDR00
276100       PERFORM  ERR-ABEND-TAB-DNL                                 WTGSDR00
276200     ELSE                                                         WTGSDR00
276300       SET      ADDRESS OF TAB-DNL-S  TO  CTBIADDR                WTGSDR00
276400     END-IF                                                       WTGSDR00
276500                                                                  WTGSDR00
276600     .                                                            WTGSDR00
276700                                                                  WTGSDR00
276800 END-SECTION.                                                     WTGSDR00
276900     EXIT.                                                        WTGSDR00
277000     EJECT                                                        WTGSDR00
277100**** ************************************************************ WTGSDR00
277200***      ROUTINEN ZUR HAUPTVERARBEITUNG                           WTGSDR00
277300**** ************************************************************ WTGSDR00
277400     SKIP2                                                        WTGSDR00
277500*                                                                 WTGSDR00
277600***      CURSOR LESEN: H01-B ODER H01-O, JE NACH VERARB.-ART      WTGSDR00
277700*                                                                 WTGSDR00
277800     SKIP2                                                        WTGSDR00
277900 READNEXT-CURSOR                                                  WTGSDR00
278000     SECTION.                                                     WTGSDR00
278100                                                                  WTGSDR00
278200     IF      CURSOR-FIRST                                         WTGSDR00
278300     THEN                                                         WTGSDR00
278400       IF    SDR00-ONLINE  PERFORM  OPEN-CUR-H01-O                WTGSDR00
278500       ELSE                PERFORM  OPEN-CUR-H01-B   END-IF       WTGSDR00
278600                                                                  WTGSDR00
278700       SET   CURSOR-NEXT   TO       TRUE                          WTGSDR00
278800     END-IF                                                       WTGSDR00
278900                                                                  WTGSDR00
279000     IF      SDR00-ONLINE  PERFORM  FETCH-CUR-H01-O               WTGSDR00
279100     ELSE                  PERFORM  FETCH-CUR-H01-B  END-IF       WTGSDR00
279200                                                                  WTGSDR00
279300     IF      CURSOR-NOK                                           WTGSDR00
279400     THEN                                                         WTGSDR00
279500       IF    SDR00-ONLINE  PERFORM  CLOSE-CUR-H01-O               WTGSDR00
279600       ELSE                PERFORM  CLOSE-CUR-H01-B  END-IF       WTGSDR00
279700     END-IF                                                       WTGSDR00
279800                                                                  WTGSDR00
279900     .                                                            WTGSDR00
280000                                                                  WTGSDR00
280100 READNEXT-CURSOR-END.                                             WTGSDR00
280200     EXIT.                                                        WTGSDR00
280300     EJECT                                                        WTGSDR00
280400*                                                                 WTGSDR00
280500***      DAZULESEN DRUCKER ZUM USER (USER AUS CURSOR)             WTGSDR00
280600*                                                                 WTGSDR00
280700     SKIP2                                                        WTGSDR00
280800 DAZULESEN-DRUCKER                                                WTGSDR00
280900     SECTION.                                                     WTGSDR00
281000                                                                  WTGSDR00
281100     PERFORM    SELECT-DRUCKER                                    WTGSDR00
281200                                                                  WTGSDR00
281300     IF         DRUCKER-NOK                                       WTGSDR00
281400     THEN                                                         WTGSDR00
281500       PERFORM  SELECT-DRUCKER-DEFAULT                            WTGSDR00
281600     END-IF                                                       WTGSDR00
281700                                                                  WTGSDR00
281800     .                                                            WTGSDR00
281900                                                                  WTGSDR00
282000 DAZULESEN-DRUCKER-END.                                           WTGSDR00
282100     EXIT.                                                        WTGSDR00
282200     EJECT                                                        WTGSDR00
282300*                                                                 WTGSDR00
282400***      UMSCHLÜSSELN GRUPPE IN 2-STELLIGEN WERT                  WTGSDR00
282500*                                                                 WTGSDR00
282600     SKIP2                                                        WTGSDR00
282700 UMSCHLUESSELN-GRUPPE                                             WTGSDR00
282800     SECTION.                                                     WTGSDR00
282900                                                                  WTGSDR00
283000     EVALUATE  HF-GRUPPE                                          WTGSDR00
283100     WHEN     'ERR'  MOVE  :ERR:  TO  HF-GRUPPE-2                 WTGSDR00
283200     WHEN     'KST'  MOVE  :KST:  TO  HF-GRUPPE-2                 WTGSDR00
283300     WHEN     'NKV'  MOVE  :NKV:  TO  HF-GRUPPE-2                 WTGSDR00
283400     WHEN     'HND'  MOVE  :HND:  TO  HF-GRUPPE-2                 WTGSDR00
283500     WHEN     'PST'  MOVE  :PST:  TO  HF-GRUPPE-2                 WTGSDR00
283600     WHEN     'EUR'  MOVE  :EUR:  TO  HF-GRUPPE-2                 WTGSDR00
283700     WHEN     'UPT'  MOVE  :UPT:  TO  HF-GRUPPE-2                 WTGSDR00
283800     WHEN     'SON'  MOVE  :SON:  TO  HF-GRUPPE-2                 WTGSDR00
283900     WHEN     'EXP'  MOVE  :EXP:  TO  HF-GRUPPE-2                 WTGSDR00
284000     WHEN     'KGL'  MOVE  :KGL:  TO  HF-GRUPPE-2                 WTGSDR00
284100     WHEN     'NGK'  MOVE  :NGK:  TO  HF-GRUPPE-2                 WTGSDR00
284200     WHEN      OTHER CONTINUE                                     WTGSDR00
284300     END-EVALUATE                                                 WTGSDR00
284400                                                                  WTGSDR00
284500     .                                                            WTGSDR00
284600                                                                  WTGSDR00
284700 UMSCHLUESSELN-GRUPPE-END.                                        WTGSDR00
284800     EXIT.                                                        WTGSDR00
284900     EJECT                                                        WTGSDR00
285000*                                                                 WTGSDR00
285100***      AUFBEREITEN SPRACHE                                      WTGSDR00
285200*                                                                 WTGSDR00
285300     SKIP2                                                        WTGSDR00
285400 AUFBEREITEN-SPRACHE                                              WTGSDR00
285500     SECTION.                                                     WTGSDR00
285600                                                                  WTGSDR00
285700     MOVE       SPRACHEN              TO  HF-SPRACHE-B            WTGSDR00
285800                                                                  WTGSDR00
285900     EVALUATE   HF-SPRACHE-B                                      WTGSDR00
286000     WHEN       08                                                WTGSDR00
286100       MOVE     'D'                   TO  HF-SPRACHE              WTGSDR00
286200                                                                  WTGSDR00
286300     WHEN       16                                                WTGSDR00
286400       MOVE     'E'                   TO  HF-SPRACHE              WTGSDR00
286500                                                                  WTGSDR00
286600     WHEN       OTHER                                             WTGSDR00
286700       MOVE     'D'                   TO  HF-SPRACHE              WTGSDR00
286800       SET      ERROR-ERR             TO  TRUE                    WTGSDR00
286900       PERFORM  ERR-SPRACHE                                       WTGSDR00
287000     END-EVALUATE                                                 WTGSDR00
287100                                                                  WTGSDR00
287200     .                                                            WTGSDR00
287300                                                                  WTGSDR00
287400 AUFBEREITEN-SPRACHE-END.                                         WTGSDR00
287500     EXIT.                                                        WTGSDR00
287600     EJECT                                                        WTGSDR00
287700*                                                                 WTGSDR00
287800***      NEUE REPORT-ID: DIVERSE FELDER INITIALISIEREN            WTGSDR00
287900*                                                                 WTGSDR00
288000     SKIP2                                                        WTGSDR00
288100 INIT-DIVERSE-FELDER                                              WTGSDR00
288200     SECTION.                                                     WTGSDR00
288300                                                                  WTGSDR00
288400     IF   (BELEGTYP      =  'AVIS' OR 'AUFH' OR 'AUAU'            WTGSDR00
288500                        OR  'AUFB' OR 'DUAU' OR 'VERE')           WTGSDR00
288600     THEN                                                         WTGSDR00
288700       SET BARC-J       TO  TRUE                                  WTGSDR00
288800     ELSE                                                         WTGSDR00
288900       SET BARC-N       TO  TRUE                                  WTGSDR00
289000     END-IF                                                       WTGSDR00
289100                                                                  WTGSDR00
289200     SET   COLD-J       TO  TRUE                                  WTGSDR00
289300     SET   DEPOT-036-N  TO  TRUE                                  WTGSDR00
289400     MOVE  ZERO         TO  HF-PSK-ADR-ZEI-NR                     WTGSDR00
289500     MOVE  SPACES       TO  HF-ADR-5                              WTGSDR00
289600                                                                  WTGSDR00
289700     .                                                            WTGSDR00
289800                                                                  WTGSDR00
289900 INIT-DIVERSE-FELDER-END.                                         WTGSDR00
290000     EXIT.                                                        WTGSDR00
290100     EJECT                                                        WTGSDR00
290200*                                                                 WTGSDR00
290300***      DRUCK 1: EINE ZEILE AUSGEBEN                             WTGSDR00
290400*                                                                 WTGSDR00
290500     SKIP2                                                        WTGSDR00
290600 DRUCKEN-DRUCK1                                                   WTGSDR00
290700     SECTION.                                                     WTGSDR00
290800                                                                  WTGSDR00
290900     MOVE     'DRUCK1'            TO     DATASET                  WTGSDR00
291000     GENERATE  D01Z1                                              WTGSDR00
291100     PERFORM   MERRDRUK                                           WTGSDR00
291200                                                                  WTGSDR00
291300     .                                                            WTGSDR00
291400                                                                  WTGSDR00
291500 DRUCKEN-DRUCK1-END.                                              WTGSDR00
291600     EXIT.                                                        WTGSDR00
291700     EJECT                                                        WTGSDR00
291800*                                                                 WTGSDR00
291900***      PRÜFEN AUF ZUSATZVEREINBARUNG                            WTGSDR00
292000***      "ELEKTRONISCHER BELEGVERSAND"                            WTGSDR00
292100*                                                                 WTGSDR00
292200     SKIP2                                                        WTGSDR00
292300 PRUEFEN-ELBE                                                     WTGSDR00
292400     SECTION.                                                     WTGSDR00
292500                                                                  WTGSDR00
292600     EVALUATE  HF-BELEG-UEB  ALSO  HF-BELEG-TYP                   WTGSDR00
292700     WHEN     'DAKL'         ALSO 'DAKL'                          WTGSDR00
292800     WHEN     'DUAN'         ALSO 'DAUB'                          WTGSDR00
292900     WHEN     'DUAN'         ALSO 'DERE'                          WTGSDR00
293000     WHEN     'DUAN'         ALSO 'DLIE'                          WTGSDR00
293100     WHEN     'DUAN'         ALSO 'DREC'                          WTGSDR00
293200       PERFORM PRUEFEN-ELBE-DAKL-DUAN                             WTGSDR00
293300                                                                  WTGSDR00
293400     WHEN     'AVIS'         ALSO 'AVIS'                          WTGSDR00
293500     WHEN     'AVIV'         ALSO 'AVIV'                          WTGSDR00
293600     WHEN     'AVIA'         ALSO 'AVIA'                          WTGSDR00
293700       PERFORM PRUEFEN-ELBE-AVISO                                 WTGSDR00
293800                                                                  WTGSDR00
293900     WHEN      OTHER                                              WTGSDR00
294000       CONTINUE                                                   WTGSDR00
294100     END-EVALUATE                                                 WTGSDR00
294200                                                                  WTGSDR00
294300     .                                                            WTGSDR00
294400                                                                  WTGSDR00
294500 PRUEFEN-ELBE-END.                                                WTGSDR00
294600     EXIT.                                                        WTGSDR00
294700     EJECT                                                        WTGSDR00
294800*                                                                 WTGSDR00
294900***      PRÜFEN, OB ELEKTRONISCHER BELEG - FÜR DAKL UND 4 DUANS:  WTGSDR00
295000***      NUR PRÜFEN AUF ZUSATZVEREINBARUNG                        WTGSDR00
295100***      "ELEKTRONISCHER BELEGVERSAND"                            WTGSDR00
295200*                                                                 WTGSDR00
295300     SKIP2                                                        WTGSDR00
295400 PRUEFEN-ELBE-DAKL-DUAN                                           WTGSDR00
295500     SECTION.                                                     WTGSDR00
295600                                                                  WTGSDR00
295700     PERFORM   PRUEFEN-ELBE-ZUSVB                                 WTGSDR00
295800                                                                  WTGSDR00
295900     .                                                            WTGSDR00
296000                                                                  WTGSDR00
296100 PRUEFEN-ELBE-DAKL-DUAN-END.                                      WTGSDR00
296200     EXIT.                                                        WTGSDR00
296300     EJECT                                                        WTGSDR00
296400*                                                                 WTGSDR00
296500***      PRÜFEN, OB ELEKTRONISCHER BELEG - FÜR AVIS, AVIV, AVIA:  WTGSDR00
296600***      PRÜFEN AUF ZUSATZVEREINBARUNG                            WTGSDR00
296700***      "ELEKTRONISCHER BELEGVERSAND", UND AUSSERDEM:            WTGSDR00
296800***      SUCHEN E-MAIL (->ELBE-JA, FALLS VORHANDEN)               WTGSDR00
296900*                                                                 WTGSDR00
297000     SKIP2                                                        WTGSDR00
297100 PRUEFEN-ELBE-AVISO                                               WTGSDR00
297200     SECTION.                                                     WTGSDR00
297300                                                                  WTGSDR00
297400     PERFORM  PRUEFEN-ELBE-ZUSVB                                  WTGSDR00
297500                                                                  WTGSDR00
297600     MOVE     HF-INST     TO  AKDP-MAND-ID                        WTGSDR00
297700     MOVE     HF-DNR-DIS  TO  AKDP-DNR                            WTGSDR00
297800                                                                  WTGSDR00
297900     PERFORM  SELECT-EMAIL                                        WTGSDR00
298000                                                                  WTGSDR00
298100     IF       SQLCODE  NOT =  ZERO                                WTGSDR00
298200     AND      HF-INST      = 'EASYBANK'                           WTGSDR00
298300     THEN                                                         WTGSDR00
298400       MOVE  '036'        TO  AKDP-MAND-ID                        WTGSDR00
298500       PERFORM  SELECT-EMAIL                                      WTGSDR00
298600     END-IF                                                       WTGSDR00
298700                                                                  WTGSDR00
298800**** KONTROLLE NUR BEI BIS DAHIN UMGESTELLTEN ELBE-J-VERSAND:     WTGSDR00
298900     IF       ELBE-J                                              WTGSDR00
299000**** EASYBANK SOLL UNVERÄNDERT BLEIBEN:                           WTGSDR00
299100     AND     (NOT (HF-INST  = 'EASYBANK' OR '036'))               WTGSDR00
299200**** KEINE EMAIL ZUM KUNDEN BEI ALLEN MANDANTEN<>EASYBANK:        WTGSDR00
299300     AND      SQLCODE  NOT =  ZERO                                WTGSDR00
299400     THEN                                                         WTGSDR00
299500**** ==> WIR STELLEN AUF POSTVERSAND UM:                          WTGSDR00
299600       SET    ELBE-N      TO  TRUE                                WTGSDR00
299700     END-IF                                                       WTGSDR00
299800                                                                  WTGSDR00
299900     .                                                            WTGSDR00
300000                                                                  WTGSDR00
300100 PRUEFEN-ELBE-AVISO-END.                                          WTGSDR00
300200     EXIT.                                                        WTGSDR00
300300     EJECT                                                        WTGSDR00
300400*                                                                 WTGSDR00
300500***      ROUTINE FÜR DAKL, AVISO:                                 WTGSDR00
300600***      PRÜFEN, OB ELEKTRONISCHER BELEG:                         WTGSDR00
300700***      ZUSATZVEREINBARUNG "ELEKTRONISCHER BELEGVERSAND" -> JA   WTGSDR00
300800*                                                                 WTGSDR00
300900     SKIP2                                                        WTGSDR00
301000 PRUEFEN-ELBE-ZUSVB                                               WTGSDR00
301100     SECTION.                                                     WTGSDR00
301200                                                                  WTGSDR00
301300     IF        SEL-WG4DEPOT-OK                                    WTGSDR00
301400     THEN                                                         WTGSDR00
301500       MOVE    DEPOT-ID OF WG4DEPOT  TO  DEPOT-ID OF WGCZUSVB     WTGSDR00
301600       PERFORM SELECT-WG4ZUSVB-VORH                               WTGSDR00
301700                                                                  WTGSDR00
301800       IF      ZUSVB-VORH-J                                       WTGSDR00
301900       THEN                                                       WTGSDR00
302000         SET   ELBE-J                TO  TRUE                     WTGSDR00
302100       END-IF                                                     WTGSDR00
302200                                                                  WTGSDR00
302300     END-IF                                                       WTGSDR00
302400                                                                  WTGSDR00
302500     .                                                            WTGSDR00
302600                                                                  WTGSDR00
302700 PRUEFEN-ELBE-ZUSVB-END.                                          WTGSDR00
302800     EXIT.                                                        WTGSDR00
302900     EJECT                                                        WTGSDR00
303000*                                                                 WTGSDR00
303100***      ERMITTELN DEPOT-NR. FÜR ZUGRIFF AUF ZUSVB                WTGSDR00
303200*                                                                 WTGSDR00
303300     SKIP2                                                        WTGSDR00
303400 SELECT-WG4DEPOT                                                  WTGSDR00
303500     SECTION.                                                     WTGSDR00
303600                                                                  WTGSDR00
303700     MOVE      'SE-WG4DEPOT'     TO   DB2-ZUGRIFF                 WTGSDR00
303800                                                                  WTGSDR00
303900     EXEC SQL                                                     WTGSDR00
304000       SELECT   DEPOT_ID                                          WTGSDR00
304100               ,ORGEH_CODE                                        WTGSDR00
304200       INTO    :WG4DEPOT.DEPOT-ID                                 WTGSDR00
304300              ,:WG4DEPOT.ORGEH-CODE                               WTGSDR00
304400       FROM     WG4DEPOT                                          WTGSDR00
304500       WHERE    NUMMER            =  :WG4DEPOT.NUMMER             WTGSDR00
304600         AND    MAND_ID           =  :WG4DEPOT.MAND-ID            WTGSDR00
304700         AND    DEPOT_DELKEY      =   0                           WTGSDR00
304800         AND    DEPOT_SYSSTATUS   IN (0, 1)                       WTGSDR00
304900     END-EXEC.                                                    WTGSDR00
305000                                                                  WTGSDR00
305100     EVALUATE   SQLCODE                                           WTGSDR00
305200     WHEN       ZERO                                              WTGSDR00
305300       SET      SEL-WG4DEPOT-OK  TO   TRUE                        WTGSDR00
305400                                                                  WTGSDR00
305500     WHEN      +100                                               WTGSDR00
305600       SET      SEL-WG4DEPOT-NOK TO   TRUE                        WTGSDR00
305700                                                                  WTGSDR00
305800     WHEN       OTHER                                             WTGSDR00
305900       PERFORM  DB2-ERROR-HANDLE                                  WTGSDR00
306000     END-EVALUATE                                                 WTGSDR00
306100                                                                  WTGSDR00
306200     .                                                            WTGSDR00
306300                                                                  WTGSDR00
306400 END-SECTION.                                                     WTGSDR00
306500     EXIT.                                                        WTGSDR00
306600     EJECT                                                        WTGSDR00
306700*                                                                 WTGSDR00
306800***      ZUGRIFF AUF  ZUSVB                                       WTGSDR00
306900*                                                                 WTGSDR00
307000     SKIP2                                                        WTGSDR00
307100 SELECT-WG4ZUSVB-VORH                                             WTGSDR00
307200     SECTION.                                                     WTGSDR00
307300                                                                  WTGSDR00
307400     MOVE      'SEL-WG4ZUSVB-VORH' TO   DB2-ZUGRIFF               WTGSDR00
307500                                                                  WTGSDR00
307600     EXEC SQL                                                     WTGSDR00
307700     SELECT    'X'                                                WTGSDR00
307800       INTO    :HF-SEL-DUMMY                                      WTGSDR00
307900       FROM     WG4ZUSVB                                          WTGSDR00
308000       WHERE    DEPOT_ID            =  :WGCZUSVB.DEPOT-ID         WTGSDR00
308100       AND      MITTEILUNGS_GRUPPE  =  'MAND'                     WTGSDR00
308200       AND      MITTEILUNGS_ART     =  'MAZ2'                     WTGSDR00
308300       AND      ZUSVB_SYSSTATUS     =   0                         WTGSDR00
308400       AND      ZUSVB_DELKEY        =   0                         WTGSDR00
308500       AND      CURRENT_DATE BETWEEN GILT_VON AND GILT_BIS        WTGSDR00
308600       FETCH    FIRST ROW ONLY                                    WTGSDR00
308700     END-EXEC                                                     WTGSDR00
308800                                                                  WTGSDR00
308900     EVALUATE   SQLCODE                                           WTGSDR00
309000     WHEN       ZERO                                              WTGSDR00
309100       SET      ZUSVB-VORH-J       TO   TRUE                      WTGSDR00
309200                                                                  WTGSDR00
309300     WHEN      +100                                               WTGSDR00
309400       SET      ZUSVB-VORH-N       TO   TRUE                      WTGSDR00
309500                                                                  WTGSDR00
309600     WHEN       OTHER                                             WTGSDR00
309700       PERFORM  DB2-ERROR-HANDLE                                  WTGSDR00
309800     END-EVALUATE                                                 WTGSDR00
309900                                                                  WTGSDR00
310000     .                                                            WTGSDR00
310100                                                                  WTGSDR00
310200 END-SECTION.                                                     WTGSDR00
310300     EXIT.                                                        WTGSDR00
310400     EJECT                                                        WTGSDR00
310500*                                                                 WTGSDR00
310600***      KUNDEN-E-MAIL ÜBER AKDP.DNR AUS AKUN ERMITTELN           WTGSDR00
310700*                                                                 WTGSDR00
310800     SKIP2                                                        WTGSDR00
310900 SELECT-EMAIL                                                     WTGSDR00
311000     SECTION.                                                     WTGSDR00
311100                                                                  WTGSDR00
311200     MOVE     'SE-EMAIL'        TO  DB2-ZUGRIFF                   WTGSDR00
311300                                                                  WTGSDR00
311400     EXEC SQL                                                     WTGSDR00
311500       SELECT  AKUN_EMAIL                                         WTGSDR00
311600       INTO   :AKUN-EMAIL                                         WTGSDR00
311700       FROM    WGD4AKDP                                           WTGSDR00
311800              ,WGD4AKUN                                           WTGSDR00
311900       WHERE   AKDP_MAND_ID      = :AKDP-MAND-ID                  WTGSDR00
312000       AND     AKDP_DNR          = :AKDP-DNR                      WTGSDR00
312100       AND     AKDP_BEZ_KZ       = 'H'                            WTGSDR00
312200       AND     AKDP_MAND_ID      =  AKUN_MAND_ID                  WTGSDR00
312300       AND     AKDP_KNR          =  AKUN_KNR                      WTGSDR00
312400       AND     AKUN_EMAIL       <> ''                             WTGSDR00
312500       FETCH   FIRST ROW ONLY                                     WTGSDR00
312600       WITH    UR                                                 WTGSDR00
312700     END-EXEC.                                                    WTGSDR00
312800                                                                  WTGSDR00
312900                                                                  WTGSDR00
313000     EVALUATE   SQLCODE                                           WTGSDR00
313100     WHEN       ZERO                                              WTGSDR00
313200     WHEN      +100                                               WTGSDR00
313300       CONTINUE                                                   WTGSDR00
313400                                                                  WTGSDR00
313500     WHEN       OTHER                                             WTGSDR00
313600       PERFORM  MERRDB2                                           WTGSDR00
313700       PERFORM  PROGRAMM-ABBRUCH                                  WTGSDR00
313800     END-EVALUATE                                                 WTGSDR00
313900                                                                  WTGSDR00
314000     .                                                            WTGSDR00
314100                                                                  WTGSDR00
314200 END-SECTION.                                                     WTGSDR00
314300     EXIT.                                                        WTGSDR00
314400     EJECT                                                        WTGSDR00
314500*                                                                 WTGSDR00
314600***      SELECT FÜR ERMITTELN BARCODE-DATEN AUS DEM DRUCKTEXT     WTGSDR00
314700*                                                                 WTGSDR00
314800     SKIP2                                                        WTGSDR00
314900 SELECT-BARC-TEXT                                                 WTGSDR00
315000     SECTION.                                                     WTGSDR00
315100                                                                  WTGSDR00
315200     MOVE        'SELECT-BARC-TEXT  ' TO  DB2-ZUGRIFF             WTGSDR00
315300                                                                  WTGSDR00
315400     EXEC SQL                                                     WTGSDR00
315500     SELECT       ZEILENTEXT                                      WTGSDR00
315600       INTO      :HF-TEXT-ZEILENTEXT                              WTGSDR00
315700       FROM       WGP4TEXT                                        WTGSDR00
315800       WHERE      REPORT_ID           =  :HF-TEXT-REPORT-ID       WTGSDR00
315900       AND        SEITE               =   1                       WTGSDR00
316000       AND        XPOS                =  :HF-TEXT-XPOS            WTGSDR00
316100       AND        YPOS                =  :HF-TEXT-YPOS            WTGSDR00
316200       AND        LEN           BETWEEN  :HF-TEXT-LEN-VON         WTGSDR00
316300                                    AND  :HF-TEXT-LEN-BIS         WTGSDR00
316400     END-EXEC                                                     WTGSDR00
316500                                                                  WTGSDR00
316600     EVALUATE     SQLCODE                                         WTGSDR00
316700     WHEN         ZERO                                            WTGSDR00
316800       CONTINUE                                                   WTGSDR00
316900     WHEN        +100                                             WTGSDR00
317000     WHEN        -811                                             WTGSDR00
317100       MOVE       SPACES              TO  HF-TEXT-ZEILENTEXT      WTGSDR00
317200     WHEN         OTHER                                           WTGSDR00
317300       PERFORM    DB2-ERROR-HANDLE                                WTGSDR00
317400     END-EVALUATE                                                 WTGSDR00
317500                                                                  WTGSDR00
317600     .                                                            WTGSDR00
317700                                                                  WTGSDR00
317800 SELECT-BARC-TEXT-END.                                            WTGSDR00
317900     EXIT.                                                        WTGSDR00
318000     EJECT                                                        WTGSDR00
318100*                                                                 WTGSDR00
318200***      PRÜFEN, OB EINE BELEGUNTERDRÜCKUNG VORHANDEN IST         WTGSDR00
318300*                                                                 WTGSDR00
318400     SKIP2                                                        WTGSDR00
318500 PRUEFEN-BEUN                                                     WTGSDR00
318600     SECTION.                                                     WTGSDR00
318700                                                                  WTGSDR00
318800     SET          BEUN-N             TO  TRUE                     WTGSDR00
318900                                                                  WTGSDR00
319000     SET          TBU-I              TO  1                        WTGSDR00
319100     PERFORM      WITH TEST BEFORE                                WTGSDR00
319200     UNTIL        TBU-I              >   TBU-ANZ                  WTGSDR00
319300     OR           BEUN-J                                          WTGSDR00
319400       IF       ((TBUGESCHFALL(TBU-I) =  UEBERGEORDNETERBEL       WTGSDR00
319500       OR         TBUGESCHFALL(TBU-I) =  BELEGTYP)                WTGSDR00
319600       AND        TBUMANDANT  (TBU-I) =  MAND-ID OF WGP4INFO)     WTGSDR00
319700       OR       ((TBUGESCHFALL(TBU-I) =  UEBERGEORDNETERBEL       WTGSDR00
319800       OR         TBUGESCHFALL(TBU-I) =  BELEGTYP)                WTGSDR00
319900       AND        TBUMANDANT  (TBU-I) =  SPACES)                  WTGSDR00
320000       THEN                                                       WTGSDR00
320100         SET      BEUN-J             TO  TRUE                     WTGSDR00
320200       END-IF                                                     WTGSDR00
320300       SET        TBU-I  UP BY 1                                  WTGSDR00
320400     END-PERFORM                                                  WTGSDR00
320500                                                                  WTGSDR00
320600     .                                                            WTGSDR00
320700                                                                  WTGSDR00
320800 PRUEFEN-BEUN-END.                                                WTGSDR00
320900     EXIT.                                                        WTGSDR00
321000     EJECT                                                        WTGSDR00
321100*                                                                 WTGSDR00
321200***      PRÜFEN, OB EINE AUSNAHME ZUR BELEGUNTERDRÜCKUNG VORHANDENWTGSDR00
321300*                                                                 WTGSDR00
321400     SKIP2                                                        WTGSDR00
321500 PRUEFEN-BEUN-AUSN                                                WTGSDR00
321600     SECTION.                                                     WTGSDR00
321700                                                                  WTGSDR00
321800     SET          TBUA-I               TO  1                      WTGSDR00
321900     PERFORM      WITH TEST BEFORE                                WTGSDR00
322000     UNTIL        TBUA-I                >  TBUA-ANZ               WTGSDR00
322100     OR           BEUN-N                                          WTGSDR00
322200       IF         TBUAGESCHFALL(TBUA-I) =  UEBERGEORDNETERBEL     WTGSDR00
322300       OR         TBUAGESCHFALL(TBUA-I) =  BELEGTYP               WTGSDR00
322400       THEN                                                       WTGSDR00
322500         SET      BEUN-N               TO  TRUE                   WTGSDR00
322600       END-IF                                                     WTGSDR00
322700       SET        TBUA-I  UP BY 1                                 WTGSDR00
322800     END-PERFORM                                                  WTGSDR00
322900                                                                  WTGSDR00
323000     .                                                            WTGSDR00
323100                                                                  WTGSDR00
323200 PRUEFEN-BEUN-AUSN-END.                                           WTGSDR00
323300     EXIT.                                                        WTGSDR00
323400     EJECT                                                        WTGSDR00
323500**** ************************************************************ WTGSDR00
323600****                                                              WTGSDR00
323700***      FEHLER-ROUTINEN                                          WTGSDR00
323800****                                                              WTGSDR00
323900**** ************************************************************ WTGSDR00
324000     SKIP2                                                        WTGSDR00
324100*                                                                 WTGSDR00
324200***      AUFBAUEN VTAB: ZU VIELE ELEMENTE                         WTGSDR00
324300*                                                                 WTGSDR00
324400     SKIP2                                                        WTGSDR00
324500 ERR-TV-ANZ                                                       WTGSDR00
324600     SECTION.                                                     WTGSDR00
324700                                                                  WTGSDR00
324800     MOVE    'ÜBERLAUF VERSANDART-TABELLE! BITTE ERWEITERN!'      WTGSDR00
324900     TO       MERRUEB                                             WTGSDR00
325000     PERFORM  MERRLOG                                             WTGSDR00
325100                                                                  WTGSDR00
325200     SET      DUMP-NOPRINT    TO     TRUE                         WTGSDR00
325300     PERFORM  PROGRAMM-ABBRUCH                                    WTGSDR00
325400                                                                  WTGSDR00
325500     .                                                            WTGSDR00
325600                                                                  WTGSDR00
325700 ERR-TV-ANZ-END.                                                  WTGSDR00
325800     EXIT.                                                        WTGSDR00
325900     EJECT                                                        WTGSDR00
326000*                                                                 WTGSDR00
326100***      FEHLER BEIM DAZULESEN VTAB: KEINE VERSANDART GEFUNDEN    WTGSDR00
326200*                                                                 WTGSDR00
326300     SKIP2                                                        WTGSDR00
326400 ERR-VTAB                                                         WTGSDR00
326500     SECTION.                                                     WTGSDR00
326600                                                                  WTGSDR00
326700     MOVE     REPORT-ID OF WGP4INFO  TO  DR-RPID                  WTGSDR00
326800     MOVE     BELEGTYP               TO  DR-BETY                  WTGSDR00
326900     MOVE     HF-VERS                TO  DR-VERS                  WTGSDR00
327000                                                                  WTGSDR00
327100     EVALUATE TRUE                                                WTGSDR00
327200     WHEN     VTAB-NOTF                                           WTGSDR00
327300       SET    DR-TEXT-VTAB-NOTF      TO  TRUE                     WTGSDR00
327400                                                                  WTGSDR00
327500     WHEN     VTAB-NOTF-KORR                                      WTGSDR00
327600       SET    DR-TEXT-VTAB-NOTF-K    TO  TRUE                     WTGSDR00
327700                                                                  WTGSDR00
327800     WHEN     VTAB-NOEX-KORR                                      WTGSDR00
327900       SET    DR-TEXT-VTAB-NOEX-K    TO  TRUE                     WTGSDR00
328000                                                                  WTGSDR00
328100     WHEN     OTHER                                               WTGSDR00
328200       SET    DR-TEXT-VTAB-ERR       TO  TRUE                     WTGSDR00
328300     END-EVALUATE                                                 WTGSDR00
328400                                                                  WTGSDR00
328500     PERFORM  DRUCKEN-DRUCK1                                      WTGSDR00
328600                                                                  WTGSDR00
328700     .                                                            WTGSDR00
328800                                                                  WTGSDR00
328900 ERR-VTAB-END.                                                    WTGSDR00
329000     EXIT.                                                        WTGSDR00
329100     EJECT                                                        WTGSDR00
329200*                                                                 WTGSDR00
329300***      TAB-DNL ERWEITERN: ZU VIELE ELEMENTE (ABEND)             WTGSDR00
329400*                                                                 WTGSDR00
329500     SKIP2                                                        WTGSDR00
329600 ERR-ABEND-TAB-DNL                                                WTGSDR00
329700     SECTION.                                                     WTGSDR00
329800                                                                  WTGSDR00
329900     MOVE    'ÜBERLAUF TAB-DNL, BITTE ERWEITERN!'                 WTGSDR00
330000     TO       MERRUEB                                             WTGSDR00
330100     PERFORM  MERRLOG                                             WTGSDR00
330200                                                                  WTGSDR00
330300     SET      DUMP-NOPRINT  TO  TRUE                              WTGSDR00
330400     PERFORM  PROGRAMM-ABBRUCH                                    WTGSDR00
330500                                                                  WTGSDR00
330600     .                                                            WTGSDR00
330700                                                                  WTGSDR00
330800 END-SECTION.                                                     WTGSDR00
330900     EXIT.                                                        WTGSDR00
331000     EJECT                                                        WTGSDR00
331100*                                                                 WTGSDR00
331200***      FEHLER ONLINE: KEIN SATZ GEFUNDEN                        WTGSDR00
331300*                                                                 WTGSDR00
331400     SKIP2                                                        WTGSDR00
331500 ERR-NODATA                                                       WTGSDR00
331600     SECTION.                                                     WTGSDR00
331700                                                                  WTGSDR00
331800     MOVE        K01RPID        TO  DR-RPID                       WTGSDR00
331900     INITIALIZE  DR-BETY, DR-VERS                                 WTGSDR00
332000     SET         DR-TEXT-NODAT  TO  TRUE                          WTGSDR00
332100                                                                  WTGSDR00
332200     PERFORM     DRUCKEN-DRUCK1                                   WTGSDR00
332300                                                                  WTGSDR00
332400     .                                                            WTGSDR00
332500                                                                  WTGSDR00
332600 ERR-NODATA-END.                                                  WTGSDR00
332700     EXIT.                                                        WTGSDR00
332800     EJECT                                                        WTGSDR00
332900*                                                                 WTGSDR00
333000***      FALSCHE SPRACHE                                          WTGSDR00
333100*                                                                 WTGSDR00
333200     SKIP2                                                        WTGSDR00
333300 ERR-SPRACHE                                                      WTGSDR00
333400     SECTION.                                                     WTGSDR00
333500                                                                  WTGSDR00
333600     MOVE     REPORT-ID OF WGP4INFO  TO  DR-RPID                  WTGSDR00
333700     MOVE     BELEGTYP               TO  DR-BETY                  WTGSDR00
333800     MOVE     SPACES                 TO  DR-VERS                  WTGSDR00
333900     SET      DR-TEXT-SPRACHE        TO  TRUE                     WTGSDR00
334000                                                                  WTGSDR00
334100     PERFORM  DRUCKEN-DRUCK1                                      WTGSDR00
334200                                                                  WTGSDR00
334300     .                                                            WTGSDR00
334400                                                                  WTGSDR00
334500 ERR-SPRACHE-END.                                                 WTGSDR00
334600     EXIT.                                                        WTGSDR00
334700     EJECT                                                        WTGSDR00
334800*                                                                 WTGSDR00
334900***      S T A N D A R D R O U T I N E N                          WTGSDR00
335000*                                                                 WTGSDR00
335100     SKIP3                                                        WTGSDR00
335200*---------------------------------------------------------------* WTGSDR00
335300*    *** ACHTUNG ***                                            * WTGSDR00
335400*    AB DIESEM ZEITPUNKT SIND NUR MEHR STANDARD-ROUTINEN ZU     * WTGSDR00
335500*    KODIEREN, DIE   K E I N E   APPLIKATIONSSPEZIFISCHE        * WTGSDR00
335600*    LOGIK ENTHALTEN DÜRFEN.                                    * WTGSDR00
335700*---------------------------------------------------------------* WTGSDR00
335800     SKIP3                                                        WTGSDR00
335900*                                                                 WTGSDR00
336000***      FIXDATEN INITIALISIEREN                                  WTGSDR00
336100*                                                                 WTGSDR00
336200     SKIP2                                                        WTGSDR00
336300 FIXDATEN-INITIALISIEREN                                          WTGSDR00
336400     SECTION.                                                     WTGSDR00
336500                                                                  WTGSDR00
336600     COPY      UJTFIXD.                                           WTGSDR00
336700     .                                                            WTGSDR00
336800                                                                  WTGSDR00
336900 FIXDATEN-INITIALISIEREN-END.                                     WTGSDR00
337000     EXIT.                                                        WTGSDR00
337100     EJECT                                                        WTGSDR00
337200*                                                                 WTGSDR00
337300***      STANDARDAUFRUF WCGSST00                                  WTGSDR00
337400*                                                                 WTGSDR00
337500     SKIP2                                                        WTGSDR00
337600 AUFRUF-WCGSST00                                                  WTGSDR00
337700     SECTION.                                                     WTGSDR00
337800                                                                  WTGSDR00
337900     MOVE 'WCGSST00'          TO  PROGRAMM                        WTGSDR00
338000                                                                  WTGSDR00
338100     CALL  PROGRAMM        USING  KCENV-BATCH, CWGSST00           WTGSDR00
338200                                                                  WTGSDR00
338300     IF    SST00-RC-PARMERR                                       WTGSDR00
338400     OR    SST00-RC-ABEND                                         WTGSDR00
338500     THEN                                                         WTGSDR00
338600       MOVE     SST00-MELD    TO  MERRUEB                         WTGSDR00
338700       PERFORM  MERRLOG                                           WTGSDR00
338800                                                                  WTGSDR00
338900       SET      DUMP-NOPRINT  TO     TRUE                         WTGSDR00
339000       PERFORM  PROGRAMM-ABBRUCH                                  WTGSDR00
339100     END-IF                                                       WTGSDR00
339200                                                                  WTGSDR00
339300     .                                                            WTGSDR00
339400                                                                  WTGSDR00
339500 AUFRUF-WCGSST00-END.                                             WTGSDR00
339600     EXIT.                                                        WTGSDR00
339700     EJECT                                                        WTGSDR00
339800*                                                                 WTGSDR00
339900***      STANDARD-AUFRUF DCTABVI0 (BATCH/CICS)                    WTGSDR00
340000*                                                                 WTGSDR00
340100     SKIP2                                                        WTGSDR00
340200 AUFRUF-DCTABVI0                                                  WTGSDR00
340300     SECTION.                                                     WTGSDR00
340400                                                                  WTGSDR00
340500     MOVE      'DCTABVI0'           TO  PROGRAMM                  WTGSDR00
340600                                                                  WTGSDR00
340700     CALL       PROGRAMM         USING  CTABVI00                  WTGSDR00
340800                                                                  WTGSDR00
340900     IF         NOT CTBIFE00                                      WTGSDR00
341000     THEN                                                         WTGSDR00
341100       PERFORM  ERR-DCTABVI0                                      WTGSDR00
341200     END-IF                                                       WTGSDR00
341300                                                                  WTGSDR00
341400     .                                                            WTGSDR00
341500                                                                  WTGSDR00
341600 END-SECTION.                                                     WTGSDR00
341700     EXIT.                                                        WTGSDR00
341800     EJECT                                                        WTGSDR00
341900*                                                                 WTGSDR00
342000***      FEHLER AUFRUF DCTABVI0 (PROGRAMM-ABBRUCH!)               WTGSDR00
342100*                                                                 WTGSDR00
342200     SKIP2                                                        WTGSDR00
342300 ERR-DCTABVI0                                                     WTGSDR00
342400     SECTION.                                                     WTGSDR00
342500                                                                  WTGSDR00
342600     MOVE     CTBIFEKZ          TO   HF-CTBIFEKZ-X                WTGSDR00
342700     MOVE     HF-CTBIFEKZ-P     TO   HF-CTBIFEKZ-N                WTGSDR00
342800                                                                  WTGSDR00
342900     MOVE     SPACES            TO   MERRUEB                      WTGSDR00
343000     STRING  'AUFRUF DCTABVI0: RC=<' HF-CTBIFEKZ '>'              WTGSDR00
343100              DELIMITED BY SIZE                                   WTGSDR00
343200     INTO     MERRUEB                                             WTGSDR00
343300     PERFORM  MERRLOG                                             WTGSDR00
343400                                                                  WTGSDR00
343500     SET      DUMP-NOPRINT      TO   TRUE                         WTGSDR00
343600     PERFORM  PROGRAMM-ABBRUCH                                    WTGSDR00
343700                                                                  WTGSDR00
343800     .                                                            WTGSDR00
343900                                                                  WTGSDR00
344000 END-SECTION.                                                     WTGSDR00
344100     EXIT.                                                        WTGSDR00
344200     EJECT                                                        WTGSDR00
344300*                                                                 WTGSDR00
344400***      LESEN STEUERKARTE                                        WTGSDR00
344500*                                                                 WTGSDR00
344600     SKIP2                                                        WTGSDR00
344700 READNEXT-KARTE                                                   WTGSDR00
344800     SECTION.                                                     WTGSDR00
344900                                                                  WTGSDR00
345000     INITIALIZE CDFILE00                                          WTGSDR00
345100     SET        FI00F-READ          TO     TRUE                   WTGSDR00
345200     SET        FI00SF-SEQ          TO     TRUE                   WTGSDR00
345300     MOVE      'KARTE'              TO     FI00U-DDNAME           WTGSDR00
345400                                                                  WTGSDR00
345500     MOVE      'DCFILE00'           TO     PROGRAMM               WTGSDR00
345600     CALL       PROGRAMM            USING  CDFILE00,              WTGSDR00
345700                                           KBER01                 WTGSDR00
345800                                                                  WTGSDR00
345900     MOVE       FI00RC              TO     KARTE-STATUS           WTGSDR00
346000                                                                  WTGSDR00
346100     IF         FI00RC-ABEND                                      WTGSDR00
346200     THEN                                                         WTGSDR00
346300       PERFORM  PROGRAMM-ABBRUCH                                  WTGSDR00
346400     END-IF                                                       WTGSDR00
346500                                                                  WTGSDR00
346600     .                                                            WTGSDR00
346700                                                                  WTGSDR00
346800 END-SECTION.                                                     WTGSDR00
346900     EXIT.                                                        WTGSDR00
347000     EJECT                                                        WTGSDR00
347100*                                                                 WTGSDR00
347200***      LESEN DEPOTNUMMERN FÜR LEI                               WTGSDR00
347300*                                                                 WTGSDR00
347400     SKIP2                                                        WTGSDR00
347500 READNEXT-EIN01                                                   WTGSDR00
347600     SECTION.                                                     WTGSDR00
347700                                                                  WTGSDR00
347800     INITIALIZE CDFILE00                                          WTGSDR00
347900     SET        FI00F-READ          TO     TRUE                   WTGSDR00
348000     SET        FI00SF-SEQ          TO     TRUE                   WTGSDR00
348100     MOVE      'EIN01'              TO     FI00U-DDNAME           WTGSDR00
348200                                                                  WTGSDR00
348300     MOVE      'DCFILE00'           TO     PROGRAMM               WTGSDR00
348400     CALL       PROGRAMM            USING  CDFILE00,              WTGSDR00
348500                                           EBER01                 WTGSDR00
348600                                                                  WTGSDR00
348700     MOVE       FI00RC              TO     EIN01-STATUS           WTGSDR00
348800                                                                  WTGSDR00
348900     IF         FI00RC-ABEND                                      WTGSDR00
349000     THEN                                                         WTGSDR00
349100       PERFORM  PROGRAMM-ABBRUCH                                  WTGSDR00
349200     END-IF                                                       WTGSDR00
349300                                                                  WTGSDR00
349400     .                                                            WTGSDR00
349500                                                                  WTGSDR00
349600 END-SECTION.                                                     WTGSDR00
349700     EXIT.                                                        WTGSDR00
349800     EJECT                                                        WTGSDR00
349900*                                                                 WTGSDR00
350000***      SCHREIBEN AUSGABE-FILE (EINES VON AUS01..AUS24)          WTGSDR00
350100***      HF-O-DDN MUSS VORHER BEFÜLLT WERDEN!                     WTGSDR00
350200*                                                                 WTGSDR00
350300     SKIP2                                                        WTGSDR00
350400 WRITE-AUS0X                                                      WTGSDR00
350500     SECTION.                                                     WTGSDR00
350600                                                                  WTGSDR00
350700     INITIALIZE CDFILE00                                          WTGSDR00
350800     SET        FI00F-WRITE         TO     TRUE                   WTGSDR00
350900     SET        FI00SF-SEQ          TO     TRUE                   WTGSDR00
351000     MOVE       HF-O-DDN            TO     FI00U-DDNAME           WTGSDR00
351100                                                                  WTGSDR00
351200     MOVE      'DCFILE00'           TO     PROGRAMM               WTGSDR00
351300     CALL       PROGRAMM            USING  CDFILE00,              WTGSDR00
351400                                           ABER0X                 WTGSDR00
351500     IF         FI00RC-ABEND                                      WTGSDR00
351600     THEN                                                         WTGSDR00
351700       PERFORM  PROGRAMM-ABBRUCH                                  WTGSDR00
351800     END-IF                                                       WTGSDR00
351900                                                                  WTGSDR00
352000     .                                                            WTGSDR00
352100                                                                  WTGSDR00
352200 WRITE-AUS0X-END.                                                 WTGSDR00
352300     EXIT.                                                        WTGSDR00
352400     EJECT                                                        WTGSDR00
352500*                                                                 WTGSDR00
352600***      ERÖFFNEN DATEIEN                                         WTGSDR00
352700*                                                                 WTGSDR00
352800     SKIP2                                                        WTGSDR00
352900 OPEN-DCFILE00                                                    WTGSDR00
353000     SECTION.                                                     WTGSDR00
353100                                                                  WTGSDR00
353200     CALL        'DCPTRTAB'       USING    PARM-PTR,              WTGSDR00
353300                                           TAB-FILE-D             WTGSDR00
353400     SET          ADDRESS OF TAB-FILE-S    TO   PARM-PTR          WTGSDR00
353500                                                                  WTGSDR00
353600     COMPUTE      TAB-FILE-MAX      =      LENGTH OF TAB-FILE-D   WTGSDR00
353700                                    /      LENGTH OF TAB-FILE     WTGSDR00
353800                                                                  WTGSDR00
353900     PERFORM      WITH TEST         BEFORE                        WTGSDR00
354000     VARYING      TFI-I             FROM   1  BY  1               WTGSDR00
354100     UNTIL        TFI-I             >      TAB-FILE-MAX           WTGSDR00
354200                                                                  WTGSDR00
354300       MOVE       TFI-FUNK(TFI-I)   TO     FI00FUNK               WTGSDR00
354400       MOVE       TFI-SUBF(TFI-I)   TO     FI00SUBF               WTGSDR00
354500       MOVE       TFI-SUBFO(TFI-I)  TO     FI00SUBF-OPEN          WTGSDR00
354600       MOVE       TFI-DDN(TFI-I)    TO     FI00U-DDNAME           WTGSDR00
354700       MOVE       TFI-KEYP(TFI-I)   TO     FI00U-KEYP             WTGSDR00
354800       MOVE       TFI-KEYL(TFI-I)   TO     FI00U-KEYL             WTGSDR00
354900                                                                  WTGSDR00
355000       MOVE      'DCFILE00'         TO     PROGRAMM               WTGSDR00
355100       CALL       PROGRAMM          USING  CDFILE00               WTGSDR00
355200                                                                  WTGSDR00
355300       IF         FI00RC-ABEND                                    WTGSDR00
355400       THEN                                                       WTGSDR00
355500         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR00
355600       END-IF                                                     WTGSDR00
355700                                                                  WTGSDR00
355800     END-PERFORM                                                  WTGSDR00
355900                                                                  WTGSDR00
356000     .                                                            WTGSDR00
356100                                                                  WTGSDR00
356200 OPEN-DCFILE00-END.                                               WTGSDR00
356300     EXIT.                                                        WTGSDR00
356400     EJECT                                                        WTGSDR00
356500*                                                                 WTGSDR00
356600***      SCHLIESSEN DATEIEN                                       WTGSDR00
356700*                                                                 WTGSDR00
356800     SKIP2                                                        WTGSDR00
356900 CLOSE-DCFILE00                                                   WTGSDR00
357000     SECTION.                                                     WTGSDR00
357100                                                                  WTGSDR00
357200     INITIALIZE CDFILE00                                          WTGSDR00
357300     SET        FI00F-CLOSE-ALL     TO     TRUE                   WTGSDR00
357400                                                                  WTGSDR00
357500     MOVE      'DCFILE00'           TO     PROGRAMM               WTGSDR00
357600     CALL       PROGRAMM            USING  CDFILE00               WTGSDR00
357700                                                                  WTGSDR00
357800     IF         FI00RC-ABEND                                      WTGSDR00
357900     THEN                                                         WTGSDR00
358000       PERFORM  PROGRAMM-ABBRUCH                                  WTGSDR00
358100     END-IF                                                       WTGSDR00
358200                                                                  WTGSDR00
358300     .                                                            WTGSDR00
358400                                                                  WTGSDR00
358500 CLOSE-DCFILE00-END.                                              WTGSDR00
358600     EXIT.                                                        WTGSDR00
358700     EJECT                                                        WTGSDR00
358800**** ************************************************************ WTGSDR00
358900****                                                              WTGSDR00
359000***      DB2-ROUTINEN                                             WTGSDR00
359100****                                                              WTGSDR00
359200**** ************************************************************ WTGSDR00
359300     SKIP2                                                        WTGSDR00
359400*                                                                 WTGSDR00
359500***      DEFINIEREN HAUPT-VA-CURSOR BATCH                         WTGSDR00
359600*                                                                 WTGSDR00
359700     SKIP2                                                        WTGSDR00
359800     EXEC SQL                                                     WTGSDR00
359900       DECLARE       CUR-H01-B                                    WTGSDR00
360000         CURSOR FOR                                               WTGSDR00
360100           SELECT  A.REPORT_ID                                    WTGSDR00
360200                 , A.BELEGTYP                                     WTGSDR00
360300                 , A.UEBERGEORDNETERBEL                           WTGSDR00
360400                 , A.PAPIERFMT                                    WTGSDR00
360500                 , A.BELEGBERICHT                                 WTGSDR00
360600                 , A.MAND_ID                                      WTGSDR00
360700                 , A.SPRACHEN                                     WTGSDR00
360800* ITBC-41640: Bei der Batchverarbeitung bleibt der Username leer. WTGSDR00
360900                 , CHAR ('         ')                             WTGSDR00
361000                 , B.BLWESCHL_DNR_I                               WTGSDR00
361100                 , B.BLWESCHL_DNR                                 WTGSDR00
361200                 , B.BLWESCHL_ADR_I                               WTGSDR00
361300                 , B.BLWESCHL_ADR                                 WTGSDR00
361400                 , B.BLWESCHL_EOE_I                               WTGSDR00
361500                 , B.BLWESCHL_EOE                                 WTGSDR00
361600                 , B.BLWESCHL_AFDT_I                              WTGSDR00
361700                 , B.BLWESCHL_AFDT                                WTGSDR00
361800                 , C.SEITE                                        WTGSDR00
361900                 , C.XPOS                                         WTGSDR00
362000                 , C.YPOS                                         WTGSDR00
362100                 , C.FORMAT                                       WTGSDR00
362200                 , C.ZEILENTEXT                                   WTGSDR00
362300           FROM    WGP4INFO A                                     WTGSDR00
362400                 , WGP4BLWE B                                     WTGSDR00
362500                 , WGP4TEXT C                                     WTGSDR00
362600           WHERE   A.DRUCKVARIANTE  =  'Z'                        WTGSDR00
362700           AND     A.VARB_KZ       IN (:HF-VAKZ1, :HF-VAKZ2)      WTGSDR00
362800           AND     A.UEBERGEORDNETERBEL LIKE :HF-UGB              WTGSDR00
362900           AND     A.REPORT_ID      = B.REPORT_ID                 WTGSDR00
363000           AND     A.REPORT_ID      = C.REPORT_ID                 WTGSDR00
363100           ORDER   BY                                             WTGSDR00
363200                   A.BELEGTYP                                     WTGSDR00
363300                 , A.REPORT_ID                                    WTGSDR00
363400                 , C.SEITE                                        WTGSDR00
363500                 , C.YPOS                                         WTGSDR00
363600                 , C.XPOS                                         WTGSDR00
363700     END-EXEC.                                                    WTGSDR00
363800     EJECT                                                        WTGSDR00
363900*                                                                 WTGSDR00
364000***      ERÖFFNEN HAUPT-VA-CURSOR BATCH                           WTGSDR00
364100*                                                                 WTGSDR00
364200     SKIP2                                                        WTGSDR00
364300 OPEN-CUR-H01-B                                                   WTGSDR00
364400     SECTION.                                                     WTGSDR00
364500                                                                  WTGSDR00
364600     MOVE        'OP-H01-B'     TO  DB2-ZUGRIFF                   WTGSDR00
364700                                                                  WTGSDR00
364800     EXEC SQL                                                     WTGSDR00
364900       OPEN       CUR-H01-B                                       WTGSDR00
365000     END-EXEC                                                     WTGSDR00
365100                                                                  WTGSDR00
365200                                                                  WTGSDR00
365300     EVALUATE     SQLCODE                                         WTGSDR00
365400       WHEN       ZERO                                            WTGSDR00
365500         CONTINUE                                                 WTGSDR00
365600       WHEN       OTHER                                           WTGSDR00
365700         PERFORM  MERRDB2                                         WTGSDR00
365800                                                                  WTGSDR00
365900         SET      DUMP-NOPRINT  TO  TRUE                          WTGSDR00
366000         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR00
366100     END-EVALUATE                                                 WTGSDR00
366200                                                                  WTGSDR00
366300     .                                                            WTGSDR00
366400                                                                  WTGSDR00
366500 OPEN-CUR-H01-B-END.                                              WTGSDR00
366600     EXIT.                                                        WTGSDR00
366700     EJECT                                                        WTGSDR00
366800*                                                                 WTGSDR00
366900***      LESEN HAUPT-VA-CURSOR BATCH                              WTGSDR00
367000*                                                                 WTGSDR00
367100     SKIP2                                                        WTGSDR00
367200 FETCH-CUR-H01-B                                                  WTGSDR00
367300     SECTION.                                                     WTGSDR00
367400       MOVE  'FE-H01-B'             TO  DB2-ZUGRIFF               WTGSDR00
367500                                                                  WTGSDR00
367600                                                                  WTGSDR00
367700     EXEC SQL                                                     WTGSDR00
367800       FETCH      CUR-H01-B                                       WTGSDR00
367900         INTO    :WGP4INFO.REPORT-ID                              WTGSDR00
368000               , :WGP4INFO.BELEGTYP                               WTGSDR00
368100               , :WGP4INFO.UEBERGEORDNETERBEL                     WTGSDR00
368200               , :WGP4INFO.PAPIERFMT                              WTGSDR00
368300               , :WGP4INFO.BELEGBERICHT                           WTGSDR00
368400               , :WGP4INFO.MAND-ID                                WTGSDR00
368500               , :WGP4INFO.SPRACHEN                               WTGSDR00
368600               , :WGP4INFO.USERNAME                               WTGSDR00
368700               , :WGP4BLWE.BLWESCHL-DNR-I                         WTGSDR00
368800               , :WGP4BLWE.BLWESCHL-DNR                           WTGSDR00
368900               , :WGP4BLWE.BLWESCHL-ADR-I                         WTGSDR00
369000               , :WGP4BLWE.BLWESCHL-ADR                           WTGSDR00
369100               , :WGP4BLWE.BLWESCHL-EOE-I                         WTGSDR00
369200               , :WGP4BLWE.BLWESCHL-EOE                           WTGSDR00
369300               , :WGP4BLWE.BLWESCHL-AFDT-I                        WTGSDR00
369400               , :WGP4BLWE.BLWESCHL-AFDT                          WTGSDR00
369500               , :WGP4TEXT.SEITE                                  WTGSDR00
369600               , :WGP4TEXT.XPOS                                   WTGSDR00
369700               , :WGP4TEXT.YPOS                                   WTGSDR00
369800               , :WGP4TEXT.FORMAT                                 WTGSDR00
369900               , :WGP4TEXT.ZEILENTEXT                             WTGSDR00
370000     END-EXEC                                                     WTGSDR00
370100                                                                  WTGSDR00
370200                                                                  WTGSDR00
370300     EVALUATE     SQLCODE                                         WTGSDR00
370400       WHEN       ZERO                                            WTGSDR00
370500         SET      CURSOR-OKAY     TO  TRUE                        WTGSDR00
370600         SET      CUR-H01-B-OKAY  TO  TRUE                        WTGSDR00
370700                                                                  WTGSDR00
370800       WHEN      +100                                             WTGSDR00
370900         SET      CURSOR-EOF      TO  TRUE                        WTGSDR00
371000         SET      CUR-H01-B-EOF   TO  TRUE                        WTGSDR00
371100                                                                  WTGSDR00
371200       WHEN       OTHER                                           WTGSDR00
371300         PERFORM  MERRDB2                                         WTGSDR00
371400                                                                  WTGSDR00
371500         SET      DUMP-NOPRINT    TO  TRUE                        WTGSDR00
371600         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR00
371700     END-EVALUATE                                                 WTGSDR00
371800                                                                  WTGSDR00
371900     .                                                            WTGSDR00
372000                                                                  WTGSDR00
372100 FETCH-CUR-H01-B-END.                                             WTGSDR00
372200     EXIT.                                                        WTGSDR00
372300     EJECT                                                        WTGSDR00
372400*                                                                 WTGSDR00
372500***      SCHLIESSEN HAUPT-VA-CURSOR BATCH                         WTGSDR00
372600*                                                                 WTGSDR00
372700     SKIP2                                                        WTGSDR00
372800 CLOSE-CUR-H01-B                                                  WTGSDR00
372900     SECTION.                                                     WTGSDR00
373000                                                                  WTGSDR00
373100     MOVE        'CL-H01-B'     TO  DB2-ZUGRIFF                   WTGSDR00
373200                                                                  WTGSDR00
373300     EXEC SQL                                                     WTGSDR00
373400       CLOSE      CUR-H01-B                                       WTGSDR00
373500     END-EXEC                                                     WTGSDR00
373600                                                                  WTGSDR00
373700                                                                  WTGSDR00
373800     EVALUATE     SQLCODE                                         WTGSDR00
373900       WHEN       ZERO                                            WTGSDR00
374000         CONTINUE                                                 WTGSDR00
374100       WHEN       OTHER                                           WTGSDR00
374200         PERFORM  MERRDB2                                         WTGSDR00
374300                                                                  WTGSDR00
374400         SET      DUMP-NOPRINT  TO  TRUE                          WTGSDR00
374500         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR00
374600     END-EVALUATE                                                 WTGSDR00
374700                                                                  WTGSDR00
374800     .                                                            WTGSDR00
374900                                                                  WTGSDR00
375000 CLOSE-CUR-H01-B-END.                                             WTGSDR00
375100     EXIT.                                                        WTGSDR00
375200     EJECT                                                        WTGSDR00
375300*                                                                 WTGSDR00
375400***      DEFINIEREN HAUPT-VA-CURSOR ONLINE                        WTGSDR00
375500*                                                                 WTGSDR00
375600     SKIP2                                                        WTGSDR00
375700     EXEC SQL                                                     WTGSDR00
375800       DECLARE       CUR-H01-O                                    WTGSDR00
375900         CURSOR FOR                                               WTGSDR00
376000                                                                  WTGSDR00
376100           SELECT  A.REPORT_ID                                    WTGSDR00
376200                 , A.BELEGTYP                                     WTGSDR00
376300                 , A.UEBERGEORDNETERBEL                           WTGSDR00
376400                 , A.PAPIERFMT                                    WTGSDR00
376500                 , A.BELEGBERICHT                                 WTGSDR00
376600                 , A.MAND_ID                                      WTGSDR00
376700                 , A.SPRACHEN                                     WTGSDR00
376800*                  ITBC-41640                                     WTGSDR00
376900                 , A.USERNAME                                     WTGSDR00
377000                 , B.BLWESCHL_DNR_I                               WTGSDR00
377100                 , B.BLWESCHL_DNR                                 WTGSDR00
377200                 , B.BLWESCHL_ADR_I                               WTGSDR00
377300                 , B.BLWESCHL_ADR                                 WTGSDR00
377400                 , B.BLWESCHL_EOE_I                               WTGSDR00
377500                 , B.BLWESCHL_EOE                                 WTGSDR00
377600                 , B.BLWESCHL_AFDT_I                              WTGSDR00
377700                 , B.BLWESCHL_AFDT                                WTGSDR00
377800                 , C.SEITE                                        WTGSDR00
377900                 , C.XPOS                                         WTGSDR00
378000                 , C.YPOS                                         WTGSDR00
378100                 , C.FORMAT                                       WTGSDR00
378200                 , C.ZEILENTEXT                                   WTGSDR00
378300           FROM    WGP4INFO A                                     WTGSDR00
378400                 , WGP4BLWE B                                     WTGSDR00
378500                 , WGP4TEXT C                                     WTGSDR00
378600           WHERE   A.REPORT_ID      = :K01RPID                    WTGSDR00
378700           AND     A.DRUCKVARIANTE  =  'Z'                        WTGSDR00
378800           AND     A.VARB_KZ       IN ('0', '1')                  WTGSDR00
378900           AND     A.REPORT_ID      =  B.REPORT_ID                WTGSDR00
379000           AND     A.REPORT_ID      =  C.REPORT_ID                WTGSDR00
379100           ORDER   BY                                             WTGSDR00
379200                   A.BELEGTYP                                     WTGSDR00
379300                 , A.REPORT_ID                                    WTGSDR00
379400                 , C.SEITE                                        WTGSDR00
379500                 , C.YPOS                                         WTGSDR00
379600                 , C.XPOS                                         WTGSDR00
379700     END-EXEC.                                                    WTGSDR00
379800     EJECT                                                        WTGSDR00
379900*                                                                 WTGSDR00
380000***      ERÖFFNEN HAUPT-VA-CURSOR ONLINE                          WTGSDR00
380100*                                                                 WTGSDR00
380200     SKIP2                                                        WTGSDR00
380300 OPEN-CUR-H01-O                                                   WTGSDR00
380400     SECTION.                                                     WTGSDR00
380500                                                                  WTGSDR00
380600     MOVE        'OP-H01-O'     TO  DB2-ZUGRIFF                   WTGSDR00
380700                                                                  WTGSDR00
380800     EXEC SQL                                                     WTGSDR00
380900       OPEN       CUR-H01-O                                       WTGSDR00
381000     END-EXEC                                                     WTGSDR00
381100                                                                  WTGSDR00
381200                                                                  WTGSDR00
381300     EVALUATE     SQLCODE                                         WTGSDR00
381400       WHEN       ZERO                                            WTGSDR00
381500         CONTINUE                                                 WTGSDR00
381600       WHEN       OTHER                                           WTGSDR00
381700         PERFORM  MERRDB2                                         WTGSDR00
381800                                                                  WTGSDR00
381900         SET      DUMP-NOPRINT  TO  TRUE                          WTGSDR00
382000         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR00
382100     END-EVALUATE                                                 WTGSDR00
382200                                                                  WTGSDR00
382300     .                                                            WTGSDR00
382400                                                                  WTGSDR00
382500 OPEN-CUR-H01-O-END.                                              WTGSDR00
382600     EXIT.                                                        WTGSDR00
382700     EJECT                                                        WTGSDR00
382800*                                                                 WTGSDR00
382900***      LESEN HAUPT-VA-CURSOR ONLINE                             WTGSDR00
383000*                                                                 WTGSDR00
383100     SKIP2                                                        WTGSDR00
383200 FETCH-CUR-H01-O                                                  WTGSDR00
383300     SECTION.                                                     WTGSDR00
383400                                                                  WTGSDR00
383500     MOVE  'FE-H01-O'             TO  DB2-ZUGRIFF                 WTGSDR00
383600                                                                  WTGSDR00
383700                                                                  WTGSDR00
383800     EXEC SQL                                                     WTGSDR00
383900       FETCH      CUR-H01-O                                       WTGSDR00
384000         INTO    :WGP4INFO.REPORT-ID                              WTGSDR00
384100               , :WGP4INFO.BELEGTYP                               WTGSDR00
384200               , :WGP4INFO.UEBERGEORDNETERBEL                     WTGSDR00
384300               , :WGP4INFO.PAPIERFMT                              WTGSDR00
384400               , :WGP4INFO.BELEGBERICHT                           WTGSDR00
384500               , :WGP4INFO.MAND-ID                                WTGSDR00
384600               , :WGP4INFO.SPRACHEN                               WTGSDR00
384700               , :WGP4INFO.USERNAME                               WTGSDR00
384800               , :WGP4BLWE.BLWESCHL-DNR-I                         WTGSDR00
384900               , :WGP4BLWE.BLWESCHL-DNR                           WTGSDR00
385000               , :WGP4BLWE.BLWESCHL-ADR-I                         WTGSDR00
385100               , :WGP4BLWE.BLWESCHL-ADR                           WTGSDR00
385200               , :WGP4BLWE.BLWESCHL-EOE-I                         WTGSDR00
385300               , :WGP4BLWE.BLWESCHL-EOE                           WTGSDR00
385400               , :WGP4BLWE.BLWESCHL-AFDT-I                        WTGSDR00
385500               , :WGP4BLWE.BLWESCHL-AFDT                          WTGSDR00
385600               , :WGP4TEXT.SEITE                                  WTGSDR00
385700               , :WGP4TEXT.XPOS                                   WTGSDR00
385800               , :WGP4TEXT.YPOS                                   WTGSDR00
385900               , :WGP4TEXT.FORMAT                                 WTGSDR00
386000               , :WGP4TEXT.ZEILENTEXT                             WTGSDR00
386100     END-EXEC                                                     WTGSDR00
386200                                                                  WTGSDR00
386300                                                                  WTGSDR00
386400     EVALUATE     SQLCODE                                         WTGSDR00
386500       WHEN       ZERO                                            WTGSDR00
386600         SET      CURSOR-OKAY     TO  TRUE                        WTGSDR00
386700         SET      CUR-H01-O-OKAY  TO  TRUE                        WTGSDR00
386800                                                                  WTGSDR00
386900       WHEN      +100                                             WTGSDR00
387000         SET      CURSOR-EOF      TO  TRUE                        WTGSDR00
387100         SET      CUR-H01-O-EOF   TO  TRUE                        WTGSDR00
387200                                                                  WTGSDR00
387300       WHEN       OTHER                                           WTGSDR00
387400         PERFORM  MERRDB2                                         WTGSDR00
387500                                                                  WTGSDR00
387600         SET      DUMP-NOPRINT    TO  TRUE                        WTGSDR00
387700         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR00
387800     END-EVALUATE                                                 WTGSDR00
387900                                                                  WTGSDR00
388000     .                                                            WTGSDR00
388100                                                                  WTGSDR00
388200 FETCH-CUR-H01-O-END.                                             WTGSDR00
388300     EXIT.                                                        WTGSDR00
388400     EJECT                                                        WTGSDR00
388500*                                                                 WTGSDR00
388600***      SCHLIESSEN HAUPT-VA-CURSOR ONLINE                        WTGSDR00
388700*                                                                 WTGSDR00
388800     SKIP2                                                        WTGSDR00
388900 CLOSE-CUR-H01-O                                                  WTGSDR00
389000     SECTION.                                                     WTGSDR00
389100                                                                  WTGSDR00
389200     MOVE        'CL-H01-O'     TO  DB2-ZUGRIFF                   WTGSDR00
389300                                                                  WTGSDR00
389400     EXEC SQL                                                     WTGSDR00
389500       CLOSE      CUR-H01-O                                       WTGSDR00
389600     END-EXEC                                                     WTGSDR00
389700                                                                  WTGSDR00
389800                                                                  WTGSDR00
389900     EVALUATE     SQLCODE                                         WTGSDR00
390000       WHEN       ZERO                                            WTGSDR00
390100         CONTINUE                                                 WTGSDR00
390200       WHEN       OTHER                                           WTGSDR00
390300         PERFORM  MERRDB2                                         WTGSDR00
390400                                                                  WTGSDR00
390500         SET      DUMP-NOPRINT  TO  TRUE                          WTGSDR00
390600         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR00
390700     END-EVALUATE                                                 WTGSDR00
390800                                                                  WTGSDR00
390900     .                                                            WTGSDR00
391000                                                                  WTGSDR00
391100 CLOSE-CUR-H01-O-END.                                             WTGSDR00
391200     EXIT.                                                        WTGSDR00
391300     EJECT                                                        WTGSDR00
391400*                                                                 WTGSDR00
391500***      DEFINIEREN CURSOR BELEGUNTERDRÜCKUNGEN                   WTGSDR00
391600*                                                                 WTGSDR00
391700     SKIP2                                                        WTGSDR00
391800     EXEC SQL                                                     WTGSDR00
391900       DECLARE       CUR-BEUN                                     WTGSDR00
392000         CURSOR FOR                                               WTGSDR00
392100                                                                  WTGSDR00
392200           SELECT  A.STDA_VALUE                                   WTGSDR00
392300                  ,B.STDA_VALUE                                   WTGSDR00
392400                  ,C.STDA_VALUE                                   WTGSDR00
392500                  ,D.STDA_VALUE                                   WTGSDR00
392600                  ,E.STDA_VALUE                                   WTGSDR00
392700           FROM    WGM4STDA A                                     WTGSDR00
392800                  ,WGM4STDA B                                     WTGSDR00
392900                  ,WGM4STDA C                                     WTGSDR00
393000                  ,WGM4STDA D                                     WTGSDR00
393100                  ,WGM4STDA E                                     WTGSDR00
393200           WHERE  A.STDA_KEY     =   B.STDA_KEY                   WTGSDR00
393300           AND    A.STDA_KEY     =   C.STDA_KEY                   WTGSDR00
393400           AND    A.STDA_KEY     =   D.STDA_KEY                   WTGSDR00
393500           AND    A.STDA_KEY     =   E.STDA_KEY                   WTGSDR00
393600           AND    A.STDA_TNAME   =  'BELEGUNTERDR'                WTGSDR00
393700           AND    A.STDA_TNAME   =   B.STDA_TNAME                 WTGSDR00
393800           AND    A.STDA_TNAME   =   C.STDA_TNAME                 WTGSDR00
393900           AND    A.STDA_TNAME   =   D.STDA_TNAME                 WTGSDR00
394000           AND    A.STDA_TNAME   =   E.STDA_TNAME                 WTGSDR00
394100           AND    A.STDA_ANAME   =  'NAME'                        WTGSDR00
394200           AND    B.STDA_ANAME   =  'GESCHAEFTSFALL'              WTGSDR00
394300           AND    C.STDA_ANAME   =  'MANDANT'                     WTGSDR00
394400           AND    D.STDA_ANAME   =  'GILT_VON'                    WTGSDR00
394500           AND    E.STDA_ANAME   =  'GILT_BIS'                    WTGSDR00
394600*              VON-DATUM + BIS-DATUM                              WTGSDR00
394700           AND  ((D.STDA_VALUE   <= :HF-DT-TS-DATUM               WTGSDR00
394800           AND    E.STDA_VALUE   >= :HF-DT-TS-DATUM)              WTGSDR00
394900*              NUR VON-DATUM                                      WTGSDR00
395000           OR    (D.STDA_VALUE   <= :HF-DT-TS-DATUM               WTGSDR00
395100           AND    E.STDA_VALUE   =  '')                           WTGSDR00
395200*              NUR BIS-DATUM                                      WTGSDR00
395300           OR    (D.STDA_VALUE   =  ''                            WTGSDR00
395400           AND    E.STDA_VALUE   >= :HF-DT-TS-DATUM)              WTGSDR00
395500*              KEIN DATUM                                         WTGSDR00
395600           OR    (E.STDA_VALUE   =  ''                            WTGSDR00
395700           AND    E.STDA_VALUE   =  ''))                          WTGSDR00
395800     END-EXEC.                                                    WTGSDR00
395900     EJECT                                                        WTGSDR00
396000*                                                                 WTGSDR00
396100***      ÖFFNEN CURSOR BELEGUNTERDRÜCKUNGEN                       WTGSDR00
396200*                                                                 WTGSDR00
396300     SKIP2                                                        WTGSDR00
396400 OPEN-CUR-BEUN                                                    WTGSDR00
396500     SECTION.                                                     WTGSDR00
396600                                                                  WTGSDR00
396700     MOVE        'OP-BEUN '     TO  DB2-ZUGRIFF                   WTGSDR00
396800                                                                  WTGSDR00
396900     EXEC SQL                                                     WTGSDR00
397000       OPEN       CUR-BEUN                                        WTGSDR00
397100     END-EXEC                                                     WTGSDR00
397200                                                                  WTGSDR00
397300                                                                  WTGSDR00
397400     EVALUATE     SQLCODE                                         WTGSDR00
397500       WHEN       ZERO                                            WTGSDR00
397600         CONTINUE                                                 WTGSDR00
397700       WHEN       OTHER                                           WTGSDR00
397800         PERFORM  MERRDB2                                         WTGSDR00
397900                                                                  WTGSDR00
398000         SET      DUMP-NOPRINT  TO  TRUE                          WTGSDR00
398100         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR00
398200     END-EVALUATE                                                 WTGSDR00
398300                                                                  WTGSDR00
398400     .                                                            WTGSDR00
398500                                                                  WTGSDR00
398600 OPEN-CUR-BEUN-END.                                               WTGSDR00
398700     EXIT.                                                        WTGSDR00
398800     EJECT                                                        WTGSDR00
398900*                                                                 WTGSDR00
399000***      LESEN CURSOR BELEGUNTERDRÜCKUNGEN                        WTGSDR00
399100*                                                                 WTGSDR00
399200     SKIP2                                                        WTGSDR00
399300 FETCH-CUR-BEUN                                                   WTGSDR00
399400     SECTION.                                                     WTGSDR00
399500                                                                  WTGSDR00
399600     MOVE  'FE-BEUN'              TO  DB2-ZUGRIFF                 WTGSDR00
399700                                                                  WTGSDR00
399800                                                                  WTGSDR00
399900     EXEC SQL                                                     WTGSDR00
400000       FETCH      CUR-BEUN                                        WTGSDR00
400100         INTO    :HF-BU-NAME                                      WTGSDR00
400200                ,:HF-GESCHAEFTSFALL                               WTGSDR00
400300                ,:HF-MANDANT                                      WTGSDR00
400400                ,:HF-GILT-VON                                     WTGSDR00
400500                ,:HF-GILT-BIS                                     WTGSDR00
400600     END-EXEC                                                     WTGSDR00
400700                                                                  WTGSDR00
400800                                                                  WTGSDR00
400900     EVALUATE     SQLCODE                                         WTGSDR00
401000       WHEN      +100                                             WTGSDR00
401100       WHEN       ZERO                                            WTGSDR00
401200         CONTINUE                                                 WTGSDR00
401300       WHEN       OTHER                                           WTGSDR00
401400         PERFORM  MERRDB2                                         WTGSDR00
401500                                                                  WTGSDR00
401600         SET      DUMP-NOPRINT   TO  TRUE                         WTGSDR00
401700         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR00
401800     END-EVALUATE                                                 WTGSDR00
401900                                                                  WTGSDR00
402000     .                                                            WTGSDR00
402100                                                                  WTGSDR00
402200 FETCH-CUR-BEUN-END.                                              WTGSDR00
402300     EXIT.                                                        WTGSDR00
402400     EJECT                                                        WTGSDR00
402500*                                                                 WTGSDR00
402600***      SCHLIESSEN CURSOR BELEGUNTERDRÜCKUNGEN                   WTGSDR00
402700*                                                                 WTGSDR00
402800     SKIP2                                                        WTGSDR00
402900 CLOSE-CUR-BEUN                                                   WTGSDR00
403000     SECTION.                                                     WTGSDR00
403100                                                                  WTGSDR00
403200     MOVE        'CL-BEUN'      TO  DB2-ZUGRIFF                   WTGSDR00
403300                                                                  WTGSDR00
403400     EXEC SQL                                                     WTGSDR00
403500       CLOSE      CUR-BEUN                                        WTGSDR00
403600     END-EXEC                                                     WTGSDR00
403700                                                                  WTGSDR00
403800                                                                  WTGSDR00
403900     EVALUATE     SQLCODE                                         WTGSDR00
404000       WHEN       ZERO                                            WTGSDR00
404100         CONTINUE                                                 WTGSDR00
404200       WHEN       OTHER                                           WTGSDR00
404300         PERFORM  MERRDB2                                         WTGSDR00
404400                                                                  WTGSDR00
404500         SET      DUMP-NOPRINT  TO  TRUE                          WTGSDR00
404600         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR00
404700     END-EVALUATE                                                 WTGSDR00
404800                                                                  WTGSDR00
404900     .                                                            WTGSDR00
405000                                                                  WTGSDR00
405100 CLOSE-CUR-BEUN-END.                                              WTGSDR00
405200     EXIT.                                                        WTGSDR00
405300     EJECT                                                        WTGSDR00
405400*                                                                 WTGSDR00
405500***      DEFINIEREN CURSOR BELEGUNTERDRÜCKUNGEN - AUSNAHMEN       WTGSDR00
405600*                                                                 WTGSDR00
405700     SKIP2                                                        WTGSDR00
405800     EXEC SQL                                                     WTGSDR00
405900       DECLARE       CUR-BEUN-AUSN                                WTGSDR00
406000         CURSOR FOR                                               WTGSDR00
406100                                                                  WTGSDR00
406200           SELECT  A.STDA_VALUE                                   WTGSDR00
406300                  ,B.STDA_VALUE                                   WTGSDR00
406400                  ,C.STDA_VALUE                                   WTGSDR00
406500           FROM    WGM4STDA A                                     WTGSDR00
406600                  ,WGM4STDA B                                     WTGSDR00
406700                  ,WGM4STDA C                                     WTGSDR00
406800           WHERE  A.STDA_KEY     =   B.STDA_KEY                   WTGSDR00
406900           AND    A.STDA_KEY     =   C.STDA_KEY                   WTGSDR00
407000           AND    A.STDA_TNAME   =  'BELEGUNTERDR_AUSN'           WTGSDR00
407100           AND    A.STDA_TNAME   =   B.STDA_TNAME                 WTGSDR00
407200           AND    A.STDA_TNAME   =   C.STDA_TNAME                 WTGSDR00
407300           AND    A.STDA_ANAME   =  'GESCHAEFTSFALL'              WTGSDR00
407400           AND    B.STDA_ANAME   =  'GILT_VON'                    WTGSDR00
407500           AND    C.STDA_ANAME   =  'GILT_BIS'                    WTGSDR00
407600*              VON-DATUM + BIS-DATUM                              WTGSDR00
407700           AND  ((B.STDA_VALUE   <= :HF-DT-TS-DATUM               WTGSDR00
407800           AND    C.STDA_VALUE   >= :HF-DT-TS-DATUM)              WTGSDR00
407900*              NUR VON-DATUM                                      WTGSDR00
408000           OR    (B.STDA_VALUE   <= :HF-DT-TS-DATUM               WTGSDR00
408100           AND    C.STDA_VALUE   =  '')                           WTGSDR00
408200*              NUR BIS-DATUM                                      WTGSDR00
408300           OR    (B.STDA_VALUE   =  ''                            WTGSDR00
408400           AND    C.STDA_VALUE   >= :HF-DT-TS-DATUM)              WTGSDR00
408500*              KEIN DATUM                                         WTGSDR00
408600           OR    (B.STDA_VALUE   =  ''                            WTGSDR00
408700           AND    C.STDA_VALUE   =  ''))                          WTGSDR00
408800     END-EXEC.                                                    WTGSDR00
408900     EJECT                                                        WTGSDR00
409000*                                                                 WTGSDR00
409100***      ÖFFNEN CURSOR BELEGUNTERDRÜCKUNGEN - Ausnahmen           WTGSDR00
409200*                                                                 WTGSDR00
409300     SKIP2                                                        WTGSDR00
409400 OPEN-CUR-BEUN-AUSN                                               WTGSDR00
409500     SECTION.                                                     WTGSDR00
409600                                                                  WTGSDR00
409700     MOVE        'OP-BEUN-AUSN '     TO  DB2-ZUGRIFF              WTGSDR00
409800                                                                  WTGSDR00
409900     EXEC SQL                                                     WTGSDR00
410000       OPEN       CUR-BEUN-AUSN                                   WTGSDR00
410100     END-EXEC                                                     WTGSDR00
410200                                                                  WTGSDR00
410300                                                                  WTGSDR00
410400     EVALUATE     SQLCODE                                         WTGSDR00
410500       WHEN       ZERO                                            WTGSDR00
410600         CONTINUE                                                 WTGSDR00
410700       WHEN       OTHER                                           WTGSDR00
410800         PERFORM  MERRDB2                                         WTGSDR00
410900                                                                  WTGSDR00
411000         SET      DUMP-NOPRINT  TO  TRUE                          WTGSDR00
411100         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR00
411200     END-EVALUATE                                                 WTGSDR00
411300                                                                  WTGSDR00
411400     .                                                            WTGSDR00
411500                                                                  WTGSDR00
411600 OPEN-CUR-BEUN-AUSN-END.                                          WTGSDR00
411700     EXIT.                                                        WTGSDR00
411800     EJECT                                                        WTGSDR00
411900*                                                                 WTGSDR00
412000***      LESEN CURSOR BELEGUNTERDRÜCKUNGEN - Ausnahmen            WTGSDR00
412100*                                                                 WTGSDR00
412200     SKIP2                                                        WTGSDR00
412300 FETCH-CUR-BEUN-AUSN                                              WTGSDR00
412400     SECTION.                                                     WTGSDR00
412500                                                                  WTGSDR00
412600     MOVE  'FE-BEUN-AUSN'          TO  DB2-ZUGRIFF                WTGSDR00
412700                                                                  WTGSDR00
412800                                                                  WTGSDR00
412900     EXEC SQL                                                     WTGSDR00
413000       FETCH      CUR-BEUN-AUSN                                   WTGSDR00
413100         INTO    :HF-GESCHAEFTSFALL                               WTGSDR00
413200                ,:HF-GILT-VON                                     WTGSDR00
413300                ,:HF-GILT-BIS                                     WTGSDR00
413400     END-EXEC                                                     WTGSDR00
413500                                                                  WTGSDR00
413600                                                                  WTGSDR00
413700     EVALUATE     SQLCODE                                         WTGSDR00
413800       WHEN      +100                                             WTGSDR00
413900       WHEN       ZERO                                            WTGSDR00
414000         CONTINUE                                                 WTGSDR00
414100       WHEN       OTHER                                           WTGSDR00
414200         PERFORM  MERRDB2                                         WTGSDR00
414300                                                                  WTGSDR00
414400         SET      DUMP-NOPRINT   TO  TRUE                         WTGSDR00
414500         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR00
414600     END-EVALUATE                                                 WTGSDR00
414700                                                                  WTGSDR00
414800     .                                                            WTGSDR00
414900                                                                  WTGSDR00
415000 FETCH-CUR-BEUN-AUSN-END.                                         WTGSDR00
415100     EXIT.                                                        WTGSDR00
415200     EJECT                                                        WTGSDR00
415300*                                                                 WTGSDR00
415400***      SCHLIESSEN CURSOR BELEGUNTERDRÜCKUNGEN - Ausnahmen       WTGSDR00
415500*                                                                 WTGSDR00
415600     SKIP2                                                        WTGSDR00
415700 CLOSE-CUR-BEUN-AUSN                                              WTGSDR00
415800     SECTION.                                                     WTGSDR00
415900                                                                  WTGSDR00
416000     MOVE        'CL-BEUN-AUSN'      TO  DB2-ZUGRIFF              WTGSDR00
416100                                                                  WTGSDR00
416200     EXEC SQL                                                     WTGSDR00
416300       CLOSE      CUR-BEUN-AUSN                                   WTGSDR00
416400     END-EXEC                                                     WTGSDR00
416500                                                                  WTGSDR00
416600                                                                  WTGSDR00
416700     EVALUATE     SQLCODE                                         WTGSDR00
416800       WHEN       ZERO                                            WTGSDR00
416900         CONTINUE                                                 WTGSDR00
417000       WHEN       OTHER                                           WTGSDR00
417100         PERFORM  MERRDB2                                         WTGSDR00
417200                                                                  WTGSDR00
417300         SET      DUMP-NOPRINT  TO  TRUE                          WTGSDR00
417400         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR00
417500     END-EVALUATE                                                 WTGSDR00
417600                                                                  WTGSDR00
417700     .                                                            WTGSDR00
417800                                                                  WTGSDR00
417900 CLOSE-CUR-BEUN-AUSN-END.                                         WTGSDR00
418000     EXIT.                                                        WTGSDR00
418100     EJECT                                                        WTGSDR00
418200*                                                                 WTGSDR00
418300***      ERMITTELN DRUCKER ZUM USER (ÜBER INFO.REPORT-ID)         WTGSDR00
418400*                                                                 WTGSDR00
418500     SKIP2                                                        WTGSDR00
418600 SELECT-DRUCKER                                                   WTGSDR00
418700     SECTION.                                                     WTGSDR00
418800                                                                  WTGSDR00
418900     MOVE        'SE-DRUCKER'     TO  DB2-ZUGRIFF                 WTGSDR00
419000                                                                  WTGSDR00
419100     EXEC SQL                                                     WTGSDR00
419200       SELECT     B.DRUCKER                                       WTGSDR00
419300       INTO      :WGP4DRUS.DRUCKER                                WTGSDR00
419400       FROM       WGP4INFO A                                      WTGSDR00
419500               ,  WGP4DRUS B                                      WTGSDR00
419600       WHERE      A.REPORT_ID     =  :K01RPID                     WTGSDR00
419700       AND        A.USERNAME      =   B.USERNAME                  WTGSDR00
419800     END-EXEC.                                                    WTGSDR00
419900                                                                  WTGSDR00
420000     EVALUATE     SQLCODE                                         WTGSDR00
420100       WHEN       ZERO                                            WTGSDR00
420200         SET      DRUCKER-OKAY    TO  TRUE                        WTGSDR00
420300                                                                  WTGSDR00
420400       WHEN      +100                                             WTGSDR00
420500         SET      DRUCKER-NOTF    TO  TRUE                        WTGSDR00
420600                                                                  WTGSDR00
420700       WHEN       OTHER                                           WTGSDR00
420800         PERFORM  MERRDB2                                         WTGSDR00
420900                                                                  WTGSDR00
421000         SET      DUMP-NOPRINT    TO  TRUE                        WTGSDR00
421100         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR00
421200     END-EVALUATE                                                 WTGSDR00
421300                                                                  WTGSDR00
421400     .                                                            WTGSDR00
421500                                                                  WTGSDR00
421600 SELECT-DRUCKER-END.                                              WTGSDR00
421700     EXIT.                                                        WTGSDR00
421800     EJECT                                                        WTGSDR00
421900*                                                                 WTGSDR00
422000***      ERMITTELN DEFAULT-DRUCKER (ÜBER DEFAULT-USER)            WTGSDR00
422100***      EINTRAG MUSS VORHANDEN SEIN                              WTGSDR00
422200*                                                                 WTGSDR00
422300     SKIP2                                                        WTGSDR00
422400 SELECT-DRUCKER-DEFAULT                                           WTGSDR00
422500     SECTION.                                                     WTGSDR00
422600                                                                  WTGSDR00
422700     MOVE        'SE-DRUCKER-DEFAULT'  TO  DB2-ZUGRIFF            WTGSDR00
422800                                                                  WTGSDR00
422900     EXEC SQL                                                     WTGSDR00
423000       SELECT     A.DRUCKER                                       WTGSDR00
423100       INTO      :WGP4DRUS.DRUCKER                                WTGSDR00
423200       FROM       WGP4DRUS A                                      WTGSDR00
423300       WHERE      A.USERNAME = :KC-DRUS-KEY-DEFAULT               WTGSDR00
423400     END-EXEC.                                                    WTGSDR00
423500                                                                  WTGSDR00
423600     EVALUATE     SQLCODE                                         WTGSDR00
423700       WHEN       ZERO                                            WTGSDR00
423800         SET      DRUCKER-OKAY         TO  TRUE                   WTGSDR00
423900                                                                  WTGSDR00
424000       WHEN       OTHER                                           WTGSDR00
424100         PERFORM  MERRDB2                                         WTGSDR00
424200                                                                  WTGSDR00
424300         SET      DUMP-NOPRINT         TO  TRUE                   WTGSDR00
424400         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR00
424500     END-EVALUATE                                                 WTGSDR00
424600                                                                  WTGSDR00
424700     .                                                            WTGSDR00
424800                                                                  WTGSDR00
424900 SELECT-DRUCKER-DEFAULT-END.                                      WTGSDR00
425000     EXIT.                                                        WTGSDR00
425100     EJECT                                                        WTGSDR00
425200*                                                                 WTGSDR00
425300***      ERMITTELN SEITENANZAHL ZUR JEW. REPORT-ID                WTGSDR00
425400*                                                                 WTGSDR00
425500     SKIP2                                                        WTGSDR00
425600 SELECT-ANZ-SEITE                                                 WTGSDR00
425700     SECTION.                                                     WTGSDR00
425800                                                                  WTGSDR00
425900     MOVE        'SE-ANZ-SEITE'  TO  DB2-ZUGRIFF                  WTGSDR00
426000                                                                  WTGSDR00
426100     EXEC SQL                                                     WTGSDR00
426200       SELECT     VALUE(MAX(SEITE), 0)                            WTGSDR00
426300       INTO      :HF-SEITEN-ANZ                                   WTGSDR00
426400       FROM       WGP4TEXT                                        WTGSDR00
426500       WHERE      REPORT_ID = :WGP4INFO.REPORT-ID                 WTGSDR00
426600     END-EXEC                                                     WTGSDR00
426700                                                                  WTGSDR00
426800                                                                  WTGSDR00
426900     EVALUATE     SQLCODE                                         WTGSDR00
427000       WHEN       ZERO                                            WTGSDR00
427100         CONTINUE                                                 WTGSDR00
427200       WHEN       OTHER                                           WTGSDR00
427300         PERFORM  MERRDB2                                         WTGSDR00
427400                                                                  WTGSDR00
427500         SET      DUMP-NOPRINT   TO  TRUE                         WTGSDR00
427600         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR00
427700     END-EVALUATE                                                 WTGSDR00
427800                                                                  WTGSDR00
427900     .                                                            WTGSDR00
428000                                                                  WTGSDR00
428100 SELECT-ANZ-SEITE-END.                                            WTGSDR00
428200     EXIT.                                                        WTGSDR00
428300     EJECT                                                        WTGSDR00
428400*                                                                 WTGSDR00
428500***      UPDATE WGP4INFO: VERARBEITUNGSKENNZ. AUF 1 SETZEN        WTGSDR00
428600***      ACHTUNG: ES WIRD DAS GRUWE-FELD-ALT VERWENDET            WTGSDR00
428700***               (KEINE ALLGEMEIN VERWENDBARE QUERY)!            WTGSDR00
428800*                                                                 WTGSDR00
428900     SKIP2                                                        WTGSDR00
429000 UPDATE-INFO-VAKZ                                                 WTGSDR00
429100     SECTION.                                                     WTGSDR00
429200                                                                  WTGSDR00
429300     MOVE        'UP-INFO-VAKZ'  TO  DB2-ZUGRIFF                  WTGSDR00
429400                                                                  WTGSDR00
429500     EXEC SQL                                                     WTGSDR00
429600       UPDATE     WGP4INFO                                        WTGSDR00
429700       SET        VARB_KZ            = :HF-VAKZ-UPDATE            WTGSDR00
429800                 ,VERARBEITUNGSZEIT  =  CURRENT TIMESTAMP         WTGSDR00
429900       WHERE      REPORT_ID          = :HF-RPID-ALT               WTGSDR00
430000     END-EXEC                                                     WTGSDR00
430100                                                                  WTGSDR00
430200                                                                  WTGSDR00
430300     EVALUATE     SQLCODE                                         WTGSDR00
430400       WHEN       ZERO                                            WTGSDR00
430500         CONTINUE                                                 WTGSDR00
430600       WHEN       OTHER                                           WTGSDR00
430700         PERFORM  MERRDB2                                         WTGSDR00
430800                                                                  WTGSDR00
430900         SET      DUMP-NOPRINT   TO  TRUE                         WTGSDR00
431000         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR00
431100     END-EVALUATE                                                 WTGSDR00
431200                                                                  WTGSDR00
431300     .                                                            WTGSDR00
431400                                                                  WTGSDR00
431500 UPDATE-INFO-VAKZ-END.                                            WTGSDR00
431600     EXIT.                                                        WTGSDR00
431700     EJECT                                                        WTGSDR00
431800*                                                                 WTGSDR00
431900***      AUFRUFEN STANDARD FEHLERROUTINEN                         WTGSDR00
432000*                                                                 WTGSDR00
432100     SKIP2                                                        WTGSDR00
432200     METEX-ERROR                                                  WTGSDR00
432300       DB2                                                        WTGSDR00
432400       REPORT                                                     WTGSDR00
432500     END-METEX                                                    WTGSDR00
432600     EJECT                                                        WTGSDR00
432700*                                                                 WTGSDR00
432800***      PROGRAMMABBRUCH                                          WTGSDR00
432900*                                                                 WTGSDR00
433000     SKIP2                                                        WTGSDR00
433100 PROGRAMM-ABBRUCH                                                 WTGSDR00
433200     SECTION.                                                     WTGSDR00
433300                                                                  WTGSDR00
433400     DISPLAY   PROGNAME,                                          WTGSDR00
433500              ' ABEND: FEHLERHINWEIS AUF SYSPRINT BEACHTEN'       WTGSDR00
433600       UPON    CONSOLE                                            WTGSDR00
433700                                                                  WTGSDR00
433800                                                                  WTGSDR00
433900     EVALUATE  TRUE                                               WTGSDR00
434000                                                                  WTGSDR00
434100       WHEN    DUMP-PRINT                                         WTGSDR00
434200         MOVE  3001                 TO     DUMP-CODE              WTGSDR00
434300         MOVE 'ILBOABN0'            TO     PROGRAMM               WTGSDR00
434400         CALL  PROGRAMM             USING  DUMP-CODE              WTGSDR00
434500                                                                  WTGSDR00
434600       WHEN    OTHER                                              WTGSDR00
434700         MOVE  3001                 TO     RETURN-CODE            WTGSDR00
434800         STOP  RUN                                                WTGSDR00
434900                                                                  WTGSDR00
435000     END-EVALUATE                                                 WTGSDR00
435100                                                                  WTGSDR00
435200     .                                                            WTGSDR00
435300*                                                                 WTGSDR00
435400***      FEHLERBEHANDLUNG - DB2 (PROGRAMM-ABBRUCH!)               WTGSDR00
435500*                                                                 WTGSDR00
435600     SKIP2                                                        WTGSDR00
435700 DB2-ERROR-HANDLE                                                 WTGSDR00
435800     SECTION.                                                     WTGSDR00
435900     PERFORM MERRDB2                                              WTGSDR00
436000     PERFORM PROGRAMM-ABBRUCH                                     WTGSDR00
436100     .                                                            WTGSDR00
436200 SECTION-END.                                                     WTGSDR00
436300     EXIT.                                                        WTGSDR00
436400     EJECT                                                        WTGSDR00
436500                                                                  WTGSDR00
436600     SKIP3                                                        WTGSDR00
436700     SKIP3                                                        WTGSDR00
436800     SKIP3                                                        WTGSDR00
436900*                                                                 WTGSDR00
437000***      Q U E L L E N P R O G R A M M E N D E                    WTGSDR00
437100*                                                                 WTGSDR00
437200     SKIP3                                                        WTGSDR00
437300 END PROGRAM WTGSDR00.                                            WTGSDR00
437400                                                                  WTGSDR00
