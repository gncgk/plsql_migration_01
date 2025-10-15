000100*                                                                 WTGSDR20
000200***      E  R  K  E  N  N  U  N  G  S  T  E  I  L                 WTGSDR20
000300*                                                                 WTGSDR20
000400*    SKIP3                                                        WTGSDR20
000500 IDENTIFICATION DIVISION.                                         WTGSDR20
000600 PROGRAM-ID.                     WTGSDR20.                        WTGSDR20
000700     SKIP3                                                        WTGSDR20
000800*                                                                 WTGSDR20
000900*    ERSTELLT VON:     HEß                                        WTGSDR20
001000*    ERSTELLT AM :     18.08.2009                                 WTGSDR20
001100*                                                                 WTGSDR20
001200*    BESCHREIBUNG:     NETTO-DATEN: AUSGABE ISIS-FILE FÜR         WTGSDR20
001300*                      FOLGENDE BELEGARTEN:                       WTGSDR20
001400*                      HINT, EAUF, ADAT, VAAB, VAAU               WTGSDR20
001500*                                                                 WTGSDR20
001600*                                                                 WTGSDR20
001700******************************************************************WTGSDR20
001800*                     MODIFICATIONS LOG                          *WTGSDR20
001900******************************************************************WTGSDR20
002000*** P#73874      03.08.2012   X5   BEGIN                  R12.4W *WTGSDR20
002100*  DESCRIPTION:  Capital Gain Tax:                               *WTGSDR20
002200*                Balancing of losses / Tax Reporting             *WTGSDR20
002300*                Beleg für Verlustausgleich (VAAB und VAAU)      *WTGSDR20
002400*** P#73874      03.08.2012   X5   END                           *WTGSDR20
002500* ----------  -----------  ----------  -------------------------- WTGSDR20
002600* DEM31508    D. ERNST     26.11.2013  MITT.GR,ART:MAND,MAZ2      WTGSDR20
002700* ----------  -----------  ----------  -------------------------- WTGSDR20
002800*** ITBC-10325   20.02.2014   KRAUS-REBERNIG  BEGIN       R14.1W *WTGSDR20
002900*  DESCRIPTION:  Erweiterung der Header-Daten um 'BANNERDR' und  *WTGSDR20
003000*                'BARCODE' für EAUF und ADAT.                    *WTGSDR20
003100*** ITBC-10325   20.02.2014   KRAUS-REBERNIG  END                *WTGSDR20
003200* ----------  -----------  ----------  -------------------------- WTGSDR20
003300* ITBC-14301  D. ERNST     04.09.2014  ANF-LISTNR-BO NACH ELBE    WTGSDR20
003400*                                      WIEDER AUF B/O RÜCKSETZEN  WTGSDR20
003500* ----------  -----------  ----------  -------------------------  WTGSDR20
003600* ITBC-20644  Heß          22.09.2015  Belegunterdrückung         WTGSDR20
003700* ----------  -----------  ----------  ------------------------- *WTGSDR20
003800* ITBC-21121  Heß          15.02.2016  Belegunterdr. Ausnahmen    WTGSDR20
003900* ----------  -----------  ----------  ------------------------- *WTGSDR20
004000* ITBC-54743  Forooghi     31.03.2021  Endzeichen AUS06-09  R21.1WWTGSDR20
004100* ----------  -----------  ----------  ------------------------- *WTGSDR20
004200* DEM1596-197 D. ERNST     17.11.2022 INST-09: '036'         231W WTGSDR20
004300* ------------ ----------- ---------- --------------------------- WTGSDR20
004400* DEM1596-5083 D. ERNST    25.05.2023 INST.036 NUR ELBE      232W WTGSDR20
004500******************************************************************WTGSDR20
004600*                                                                 WTGSDR20
004700     SKIP3                                                        WTGSDR20
004800 TITLE 'NETTO-DATEN: AUSGABE ISIS-FILE                          ' WTGSDR20
004900     SKIP3                                                        WTGSDR20
005000*                                                                 WTGSDR20
005100***      M  A  S  C  H  I  N  E  N  T  E  I  L                    WTGSDR20
005200*                                                                 WTGSDR20
005300     SKIP3                                                        WTGSDR20
005400 ENVIRONMENT DIVISION.                                            WTGSDR20
005500     SKIP3                                                        WTGSDR20
005600*                                                                 WTGSDR20
005700***      H A R D W A R E  -  B E S C H R E I B U N G              WTGSDR20
005800*                                                                 WTGSDR20
005900     SKIP3                                                        WTGSDR20
006000 CONFIGURATION SECTION.                                           WTGSDR20
006100     SKIP3                                                        WTGSDR20
006200 SOURCE-COMPUTER.                                                 WTGSDR20
006300     IBM-370                                                      WTGSDR20
006400     .                                                            WTGSDR20
006500 OBJECT-COMPUTER.                                                 WTGSDR20
006600     IBM-370                                                      WTGSDR20
006700     .                                                            WTGSDR20
006800 SPECIAL-NAMES.                                                   WTGSDR20
006900     CONSOLE           IS   CONSOLE                               WTGSDR20
007000     DECIMAL-POINT     IS   COMMA                                 WTGSDR20
007100     .                                                            WTGSDR20
007200     EJECT                                                        WTGSDR20
007300*                                                                 WTGSDR20
007400***      D  A  T  E  N  T  E  I  L                                WTGSDR20
007500*                                                                 WTGSDR20
007600     SKIP3                                                        WTGSDR20
007700 DATA DIVISION.                                                   WTGSDR20
007800     SKIP3                                                        WTGSDR20
007900*                                                                 WTGSDR20
008000***      D A T E N  -  B E S C H R E I B U N G                    WTGSDR20
008100*                                                                 WTGSDR20
008200     SKIP3                                                        WTGSDR20
008300 WORKING-STORAGE SECTION.                                         WTGSDR20
008400     SKIP3                                                        WTGSDR20
008500*                                                                 WTGSDR20
008600***      ALLGEMEINE FELDER                                        WTGSDR20
008700*                                                                 WTGSDR20
008800     SKIP2                                                        WTGSDR20
008900 01  CJTFIXD.                                                     WTGSDR20
009000                                                                  WTGSDR20
009100     COPY  CJTFIXD  REPLACING  'PROGNAME' BY 'WTGSDR20'.          WTGSDR20
009200     EJECT                                                        WTGSDR20
009300*                                                                 WTGSDR20
009400***      DB2 - COMMUNICATION-AREA                                 WTGSDR20
009500*                                                                 WTGSDR20
009600     SKIP2                                                        WTGSDR20
009700     EXEC SQL                                                     WTGSDR20
009800       INCLUDE  SQLCA                                             WTGSDR20
009900     END-EXEC.                                                    WTGSDR20
010000     EJECT                                                        WTGSDR20
010100*                                                                 WTGSDR20
010200***      PARAMETERLEISTE DCDATI00  -  DATUMS-ERMITTLUNG           WTGSDR20
010300*                                                                 WTGSDR20
010400     SKIP2                                                        WTGSDR20
010500 01  CDDATI00.                                                    WTGSDR20
010600                                                                  WTGSDR20
010700     COPY  CDDATI00.                                              WTGSDR20
010800     EJECT                                                        WTGSDR20
010900*                                                                 WTGSDR20
011000***      PARAMETERLEISTE DCNUMFLT  -  NUMERISCH FILTER            WTGSDR20
011100*                                                                 WTGSDR20
011200     SKIP2                                                        WTGSDR20
011300 01  CDNUMFLT.                                                    WTGSDR20
011400                                                                  WTGSDR20
011500     COPY  CDNUMFLT.                                              WTGSDR20
011600     EJECT                                                        WTGSDR20
011700*                                                                 WTGSDR20
011800***      HILFSFELDER UND KONSTANTE.                               WTGSDR20
011900*                                                                 WTGSDR20
012000     SKIP2                                                        WTGSDR20
012100 01  HILF-UND-KONST.                                              WTGSDR20
012200                                                                  WTGSDR20
012300*                       *  HILFSFELDER ZUR STRING-BEARBEITUNG     WTGSDR20
012400     05  HF-01                   PIC  X(080).                     WTGSDR20
012500                                                                  WTGSDR20
012600     05  HF-DUMMY                PIC  X(001).                     WTGSDR20
012700                                                                  WTGSDR20
012800*                       *  DRUCKER AUS KARTE                      WTGSDR20
012900     05  HF-DRUCKER              PIC  X(015).                     WTGSDR20
013000                                                                  WTGSDR20
013100*                       *  GRUPPENWECHSEL PORTOGRUPPE             WTGSDR20
013200*                       *  BEI BELEG EAUF, ADAT                   WTGSDR20
013300     05  HF-PORTO-02             PIC  9(002)      VALUE  ZERO.    WTGSDR20
013400     05  HF-PORTO-03             PIC  9(002)      VALUE  ZERO.    WTGSDR20
013500     05  HF-PORTO-04             PIC  9(002)      VALUE  ZERO.    WTGSDR20
013600     05  HF-PORTO-05             PIC  9(002)      VALUE  ZERO.    WTGSDR20
013700                                                                  WTGSDR20
013800*                       *  AUSGABEBESTAND                         WTGSDR20
013900     05  HF-AUSXX                PIC  X(005).                     WTGSDR20
014000                                                                  WTGSDR20
014100*                       *  ALTE REPORT-ID (GRUWE)                 WTGSDR20
014200     05  HF-REPORT-ALT           PIC  X(026)      VALUE  SPACES.  WTGSDR20
014300                                                                  WTGSDR20
014400*                       *  ZU VERARBEITENDE REPORT-ID             WTGSDR20
014500     05  HF-REPORT-ID            PIC  X(026).                     WTGSDR20
014600                                                                  WTGSDR20
014700*                       *  ZU VERARBEITENDE BELEGTPYEN            WTGSDR20
014800*                       *  DIESE MÜSSEN WENN WEITERE TYPEN        WTGSDR20
014900*                       *  VERARBEITET WERDEN SOLLEN ERWEITERT    WTGSDR20
015000*                       *  WERDEN                                 WTGSDR20
015100*                       *  !!!AUCH IM CURSOR-BATCH!!!             WTGSDR20
015200*                       *  !!!AUCH BEI K01BTYP-OK!!!              WTGSDR20
015300     05  HF-BTYP1                PIC  X(004)      VALUE 'HINT'.   WTGSDR20
015400     05  HF-BTYP2                PIC  X(004)      VALUE 'EAUF'.   WTGSDR20
015500     05  HF-BTYP3                PIC  X(004)      VALUE 'ADAT'.   WTGSDR20
015600     05  HF-BTYP4                PIC  X(004)      VALUE 'VAAB'.   WTGSDR20
015700     05  HF-BTYP5                PIC  X(004)      VALUE 'VAAU'.   WTGSDR20
015800                                                                  WTGSDR20
015900*                       *  SCHALTER                               WTGSDR20
016000                                                                  WTGSDR20
016100*                       *  DRUCK AUS BATCH OD CICS?               WTGSDR20
016200     05  HF-DRUCK-BC             PIC  X(001).                     WTGSDR20
016300       88 DRUCK-AUS-BATCH        VALUE 'B'.                       WTGSDR20
016400       88 DRUCK-AUS-CICS         VALUE 'C'.                       WTGSDR20
016500                                                                  WTGSDR20
016600*                       *  ERSTER SATZ FÜR AUSXX?                 WTGSDR20
016700     05  HF-ERSTER-AUS01         PIC  X(001)      VALUE 'J'.      WTGSDR20
016800       88 HF-ERSTER-AUS01-J      VALUE 'J'.                       WTGSDR20
016900       88 HF-ERSTER-AUS01-N      VALUE 'N'.                       WTGSDR20
017000                                                                  WTGSDR20
017100     05  HF-ERSTER-AUS02         PIC  X(001)      VALUE 'J'.      WTGSDR20
017200       88 HF-ERSTER-AUS02-J      VALUE 'J'.                       WTGSDR20
017300       88 HF-ERSTER-AUS02-N      VALUE 'N'.                       WTGSDR20
017400                                                                  WTGSDR20
017500     05  HF-ERSTER-AUS03         PIC  X(001)      VALUE 'J'.      WTGSDR20
017600       88 HF-ERSTER-AUS03-J      VALUE 'J'.                       WTGSDR20
017700       88 HF-ERSTER-AUS03-N      VALUE 'N'.                       WTGSDR20
017800                                                                  WTGSDR20
017900     05  HF-ERSTER-AUS04         PIC  X(001)      VALUE 'J'.      WTGSDR20
018000       88 HF-ERSTER-AUS04-J      VALUE 'J'.                       WTGSDR20
018100       88 HF-ERSTER-AUS04-N      VALUE 'N'.                       WTGSDR20
018200                                                                  WTGSDR20
018300     05  HF-ERSTER-AUS05         PIC  X(001)      VALUE 'J'.      WTGSDR20
018400       88 HF-ERSTER-AUS05-J      VALUE 'J'.                       WTGSDR20
018500       88 HF-ERSTER-AUS05-N      VALUE 'N'.                       WTGSDR20
018600                                                                  WTGSDR20
018700     05  HF-ERSTER-AUS06         PIC  X(001)      VALUE 'J'.      WTGSDR20
018800       88 HF-ERSTER-AUS06-J      VALUE 'J'.                       WTGSDR20
018900       88 HF-ERSTER-AUS06-N      VALUE 'N'.                       WTGSDR20
019000                                                                  WTGSDR20
019100     05  HF-ERSTER-AUS07         PIC  X(001)      VALUE 'J'.      WTGSDR20
019200       88 HF-ERSTER-AUS07-J      VALUE 'J'.                       WTGSDR20
019300       88 HF-ERSTER-AUS07-N      VALUE 'N'.                       WTGSDR20
019400                                                                  WTGSDR20
019500     05  HF-ERSTER-AUS08         PIC  X(001)      VALUE 'J'.      WTGSDR20
019600       88 HF-ERSTER-AUS08-J      VALUE 'J'.                       WTGSDR20
019700       88 HF-ERSTER-AUS08-N      VALUE 'N'.                       WTGSDR20
019800                                                                  WTGSDR20
019900     05  HF-ERSTER-AUS09         PIC  X(001)      VALUE 'J'.      WTGSDR20
020000       88 HF-ERSTER-AUS09-J      VALUE 'J'.                       WTGSDR20
020100       88 HF-ERSTER-AUS09-N      VALUE 'N'.                       WTGSDR20
020200                                                                  WTGSDR20
020300                                                                  WTGSDR20
020400*                       *  GRUPPENWECHSEL ÜBER PORTOGRUPPE?       WTGSDR20
020500     05  HF-PORTO-JN             PIC  X(001).                     WTGSDR20
020600       88 HF-PORTO-J             VALUE 'J'.                       WTGSDR20
020700       88 HF-PORTO-N             VALUE 'N'.                       WTGSDR20
020800                                                                  WTGSDR20
020900*                       *  HEADER AUSGEBEN?                       WTGSDR20
021000     05  HF-HEADER-JN            PIC  X(001).                     WTGSDR20
021100       88 HF-HEADER-J            VALUE 'J'.                       WTGSDR20
021200       88 HF-HEADER-N            VALUE 'N'.                       WTGSDR20
021300                                                                  WTGSDR20
021400*                       *  SQL-CODES                              WTGSDR20
021500     05  HF-SQL-BATCH            PIC S9(9) BINARY.                WTGSDR20
021600     05  HF-SQL-CICS             PIC S9(9) BINARY.                WTGSDR20
021700                                                                  WTGSDR20
021800*                       *  GRUPPENWECHSEL TABELLE                 WTGSDR20
021900*                       *  BELEGUNTERDRÜCKUNG                     WTGSDR20
022000     05  STDA-KEY-ALT            PIC  X(040)    VALUE SPACES.     WTGSDR20
022100                                                                  WTGSDR20
022200*                       *  RECHENFELDER                           WTGSDR20
022300     05  RF-01                   PIC S9(015)V9(2) PACKED-DECIMAL. WTGSDR20
022400     05  RF-02                   PIC  ZZZZZZ.ZZZ.ZZ9,99.          WTGSDR20
022500     SKIP3                                                        WTGSDR20
022600     SKIP3                                                        WTGSDR20
022700*                       *  Zusatzvereinbarung elektr.Belegversand WTGSDR20
022800     05  HF-ELBE                 PIC X(001)   VALUE SPACE.        WTGSDR20
022900       88  ELBE-J                             VALUE '1'.          WTGSDR20
023000       88  ELBE-N                             VALUE SPACE.        WTGSDR20
023100                                                                  WTGSDR20
023200*                       *  MAND-ID DES DEPOTS IST 036 (HBA)       WTGSDR20
023300     05  SW-DEPOT-036            PIC  X(001)  VALUE 'N'.          WTGSDR20
023400       88  DEPOT-036-J         VALUE 'J'.                         WTGSDR20
023500       88  DEPOT-036-N         VALUE 'N'.                         WTGSDR20
023600                                                                  WTGSDR20
023700*                       *  Depot-Nr. aus WGP4BLWE                 WTGSDR20
023800     05  HF-DNR-DBL              COMP-2.                          WTGSDR20
023900     05  HF-DNR-X          REDEFINES  HF-DNR-DBL                  WTGSDR20
024000                                 PIC  X(008).                     WTGSDR20
024100                                                                  WTGSDR20
024200*                       *  BELEGUNTERDRÜCKUNG                     WTGSDR20
024300*         Positionen in hf-beun                                   WTGSDR20
024400*     1 FALL                                                      WTGSDR20
024500*     2 ART                                                       WTGSDR20
024600*     3 ISIN                                                      WTGSDR20
024700*     4 MAND                                                      WTGSDR20
024800*     5 BETRAG                                                    WTGSDR20
024900*     6 OE                                                        WTGSDR20
025000*     7 DNR                                                       WTGSDR20
025100*     8 KNR                                                       WTGSDR20
025200*     9 VERW                                                      WTGSDR20
025300*    10 KURS                                                      WTGSDR20
025400                                                                  WTGSDR20
025500     05  HF-BEUN                 PIC  X(010)    VALUE SPACES.     WTGSDR20
025600*                                       1234567890                WTGSDR20
025700       88  BEUN-J                VALUE 'JJJJJJJJJJ'.              WTGSDR20
025800       88  BEUN-N                VALUE 'NNNNNNNNNN'.              WTGSDR20
025900       88  BEUN-HINT             VALUE 'NJJJJJJJJJ'.              WTGSDR20
026000       88  BEUN-EAUF             VALUE 'NJNNJNNJJJ'.              WTGSDR20
026100       88  BEUN-ADAT             VALUE 'NJNNJNNJJJ'.              WTGSDR20
026200       88  BEUN-VAAB             VALUE 'NJNNJNNNJJ'.              WTGSDR20
026300*                                       1234567890                WTGSDR20
026400     05  HF-BEUN-X.                                               WTGSDR20
026500      10 HF-BEUN-FALL            PIC  X(001)    VALUE SPACES.     WTGSDR20
026600       88  BEUN-FALL-J           VALUE 'J'.                       WTGSDR20
026700       88  BEUN-FALL-N           VALUE 'N'.                       WTGSDR20
026800      10 HF-BEUN-ART             PIC  X(001)    VALUE SPACES.     WTGSDR20
026900       88  BEUN-ART-J            VALUE 'J'.                       WTGSDR20
027000       88  BEUN-ART-N            VALUE 'N'.                       WTGSDR20
027100      10 HF-BEUN-ISIN            PIC  X(001)    VALUE SPACES.     WTGSDR20
027200       88  BEUN-ISIN-J           VALUE 'J'.                       WTGSDR20
027300       88  BEUN-ISIN-N           VALUE 'N'.                       WTGSDR20
027400      10 HF-BEUN-MAND            PIC  X(001)    VALUE SPACES.     WTGSDR20
027500       88  BEUN-MAND-J           VALUE 'J'.                       WTGSDR20
027600       88  BEUN-MAND-N           VALUE 'N'.                       WTGSDR20
027700      10 HF-BEUN-BETRAG          PIC  X(001)    VALUE SPACES.     WTGSDR20
027800       88  BEUN-BETRAG-J         VALUE 'J'.                       WTGSDR20
027900       88  BEUN-BETRAG-N         VALUE 'N'.                       WTGSDR20
028000      10 HF-BEUN-OE              PIC  X(001)    VALUE SPACES.     WTGSDR20
028100       88  BEUN-OE-J             VALUE 'J'.                       WTGSDR20
028200       88  BEUN-OE-N             VALUE 'N'.                       WTGSDR20
028300      10 HF-BEUN-DNR             PIC  X(001)    VALUE SPACES.     WTGSDR20
028400       88  BEUN-DNR-J            VALUE 'J'.                       WTGSDR20
028500       88  BEUN-DNR-N            VALUE 'N'.                       WTGSDR20
028600      10 HF-BEUN-KNR             PIC  X(001)    VALUE SPACES.     WTGSDR20
028700       88  BEUN-KNR-J            VALUE 'J'.                       WTGSDR20
028800       88  BEUN-KNR-N            VALUE 'N'.                       WTGSDR20
028900      10 HF-BEUN-VERW            PIC  X(001)    VALUE SPACES.     WTGSDR20
029000       88  BEUN-VERW-J           VALUE 'J'.                       WTGSDR20
029100       88  BEUN-VERW-N           VALUE 'N'.                       WTGSDR20
029200      10 HF-BEUN-KURS            PIC  X(001)    VALUE SPACES.     WTGSDR20
029300       88  BEUN-KURS-J           VALUE 'J'.                       WTGSDR20
029400       88  BEUN-KURS-N           VALUE 'N'.                       WTGSDR20
029500                                                                  WTGSDR20
029600*    LESEN VON WGP4BEUN NOTWENDIG?                                WTGSDR20
029700     05  HF-UEBERGEORDNETERBEL   PIC  X(004)    VALUE SPACES.     WTGSDR20
029800       88  WGP4BEUN-J            VALUES 'EAUF', 'ADAT', 'VAAB'.   WTGSDR20
029900       88  WGP4BEUN-N            VALUE   SPACES.                  WTGSDR20
030000                                                                  WTGSDR20
030100     05  HF-GESCHAEFTSFALL       PIC  X(004).                     WTGSDR20
030200     05  HF-OE                   PIC  X(004).                     WTGSDR20
030300     05  HF-DEPOTNUMMER          PIC  X(011).                     WTGSDR20
030400     05  HF-GILT-VON             PIC  X(010).                     WTGSDR20
030500     05  HF-GILT-BIS             PIC  X(010).                     WTGSDR20
030600     05  HF-DT-TS-DATUM          PIC  X(010).                     WTGSDR20
030700                                                                  WTGSDR20
030800*                       *  KONSTANTE                              WTGSDR20
030900*                                                                 WTGSDR20
031000*                       *  DEFAULT-DRUCKER                        WTGSDR20
031100     05  KC-DRUS-KEY-DEFAULT     PIC  X(016)                      WTGSDR20
031200         VALUE  '==DEFAULT=='.                                    WTGSDR20
031300                                                                  WTGSDR20
031400*                       *  ANFANGS-BANNER                         WTGSDR20
031500     05  KC-ANF-HEADER           PIC  X(009)                      WTGSDR20
031600         VALUE '#####0AA`'.                                       WTGSDR20
031700                                                                  WTGSDR20
031800*                       *  INSTITUT                               WTGSDR20
031900     05  KC-ANF-INST             PIC  X(011)                      WTGSDR20
032000         VALUE 'INSTITUT`X`'.                                     WTGSDR20
032100                                                                  WTGSDR20
032200     05  FILLER            REDEFINES  KC-ANF-INST.                WTGSDR20
032300       10  FILLER                PIC  X(009).                     WTGSDR20
032400       10  ANF-INST              PIC  X(001).                     WTGSDR20
032500         88  ANF-INST-BAWAG    VALUE  '0'.                        WTGSDR20
032600         88  ANF-INST-PSK      VALUE  'P'.                        WTGSDR20
032700         88  ANF-INST-SPARD    VALUE  '1'.                        WTGSDR20
032800         88  ANF-INST-EASY     VALUE  '9'.                        WTGSDR20
032900       10  FILLER                PIC  X(001).                     WTGSDR20
033000                                                                  WTGSDR20
033100*                       *  LISTNR                                 WTGSDR20
033200     05  KC-ANF-LISTNR           PIC  X(021)                      WTGSDR20
033300         VALUE 'LISTNR`WTGSDR20UUUUO`'.                           WTGSDR20
033400                                                                  WTGSDR20
033500     05  FILLER            REDEFINES  KC-ANF-LISTNR.              WTGSDR20
033600       10  FILLER                PIC  X(007).                     WTGSDR20
033700       10  HF-ANF-LISTNR-PROG    PIC  X(008).                     WTGSDR20
033800       10  HF-ANF-LISTNR-UGB     PIC  X(003).                     WTGSDR20
033900       10  ANF-LISTNR-BO         PIC  X(002).                     WTGSDR20
034000         88  ANF-LISTNR-BAT    VALUE  'B`'.                       WTGSDR20
034100         88  ANF-LISTNR-ONL    VALUE  'O`'.                       WTGSDR20
034200         88  ANF-LISTNR-ELBE   VALUE  'P`'.                       WTGSDR20
034300                                                                  WTGSDR20
034400*                       *  BANNERDR                               WTGSDR20
034500     05  KC-ANF-BANN             PIC  X(011)                      WTGSDR20
034600         VALUE 'BANNERDR`X`'.                                     WTGSDR20
034700                                                                  WTGSDR20
034800     05  FILLER            REDEFINES  KC-ANF-BANN.                WTGSDR20
034900       10  FILLER                PIC  X(009).                     WTGSDR20
035000       10  ANF-BANN              PIC  X(001).                     WTGSDR20
035100         88  ANF-BANN-YES      VALUE  'Y'.                        WTGSDR20
035200         88  ANF-BANN-NO       VALUE  'N'.                        WTGSDR20
035300       10  FILLER                PIC  X(001).                     WTGSDR20
035400                                                                  WTGSDR20
035500*                       *  BARCODE                                WTGSDR20
035600     05  KC-ANF-BARC             PIC  X(010)                      WTGSDR20
035700         VALUE 'BARCODE`X`'.                                      WTGSDR20
035800                                                                  WTGSDR20
035900     05  FILLER            REDEFINES  KC-ANF-BARC.                WTGSDR20
036000       10  FILLER                PIC  X(008).                     WTGSDR20
036100       10  ANF-BARC              PIC  X(001).                     WTGSDR20
036200         88  ANF-BARC-YES      VALUE  'Y'.                        WTGSDR20
036300         88  ANF-BARC-NO       VALUE  'N'.                        WTGSDR20
036400       10  FILLER                PIC  X(001).                     WTGSDR20
036500                                                                  WTGSDR20
036600*                       *  DRUCKER                                WTGSDR20
036700     05  KC-ANF-PRINTER          PIC  X(027)                      WTGSDR20
036800         VALUE 'PRINTER`XXXXXXXXXXXXXXX````'.                     WTGSDR20
036900                                                                  WTGSDR20
037000     05  FILLER            REDEFINES  KC-ANF-PRINTER.             WTGSDR20
037100       10  FILLER                PIC  X(008).                     WTGSDR20
037200       10  HF-ANF-PRINTERNAME    PIC  X(015).                     WTGSDR20
037300       10  FILLER                PIC  X(004).                     WTGSDR20
037400                                                                  WTGSDR20
037500*                       *  PROGRAMM                               WTGSDR20
037600     05  KC-ANF-PROG             PIC  X(018)                      WTGSDR20
037700         VALUE 'PROGRAMM`WTGSDR20`'.                              WTGSDR20
037800                                                                  WTGSDR20
037900*                       *  JOBTYP                                 WTGSDR20
038000     05  KC-ANF-JOBTYP           PIC  X(009)                      WTGSDR20
038100         VALUE 'JOBTYP`P`'.                                       WTGSDR20
038200                                                                  WTGSDR20
038300     05  FILLER            REDEFINES  KC-ANF-JOBTYP.              WTGSDR20
038400       10  FILLER                PIC  X(007).                     WTGSDR20
038500       10  ANF-JOBTYP            PIC  X(001).                     WTGSDR20
038600         88  ANF-JOBTYP-PROD   VALUE  'P'.                        WTGSDR20
038700       10  FILLER                PIC  X(001).                     WTGSDR20
038800                                                                  WTGSDR20
038900*                       *  ENDE BANNER                            WTGSDR20
039000     05  KC-ANF-TAIL             PIC  X(009)                      WTGSDR20
039100         VALUE '#####0AE`'.                                       WTGSDR20
039200                                                                  WTGSDR20
039300     05  KC-END-TAIL             PIC  X(009)                      WTGSDR20
039400         VALUE '#####0EE`'.                                       WTGSDR20
039500                                                                  WTGSDR20
039600*                       *  TRENN-BANNER                           WTGSDR20
039700     05  KC-TRE1-HEADER          PIC  X(009)                      WTGSDR20
039800         VALUE '#####1AA`'.                                       WTGSDR20
039900                                                                  WTGSDR20
040000     05  KC-TRE1-TAIL            PIC  X(009)                      WTGSDR20
040100         VALUE '#####1AE`'.                                       WTGSDR20
040200                                                                  WTGSDR20
040300     05  KC-TRE-PORTOGRU         PIC  X(013)                      WTGSDR20
040400         VALUE 'PORTOGRU`XXX`'.                                   WTGSDR20
040500                                                                  WTGSDR20
040600     05  FILLER            REDEFINES  KC-TRE-PORTOGRU.            WTGSDR20
040700       10  FILLER                PIC  X(009).                     WTGSDR20
040800       10  HF-TRE-PORTOGRU       PIC  X(003).                     WTGSDR20
040900       10  FILLER                PIC  X(001).                     WTGSDR20
041000                                                                  WTGSDR20
041100     05  KC-TRE-COM0             PIC  X(025)                      WTGSDR20
041200         VALUE 'COMMENT0`XXXXXXXXXXXXXXX`'.                       WTGSDR20
041300                                                                  WTGSDR20
041400     05  FILLER            REDEFINES  KC-TRE-COM0.                WTGSDR20
041500       10  FILLER                PIC  X(009).                     WTGSDR20
041600       10  HF-TRE-COM0           PIC  X(016).                     WTGSDR20
041700         88  TRE-COM0-LEER     VALUE '`'.                         WTGSDR20
041800         88  TRE-COM0-GR       VALUE 'PORTOGRUPPE`'.              WTGSDR20
041900                                                                  WTGSDR20
042000     EJECT                                                        WTGSDR20
042100*                                                                 WTGSDR20
042200***      TABELLE BELEGUNTERDRÜCKUNGEN                             WTGSDR20
042300*                                                                 WTGSDR20
042400     SKIP2                                                        WTGSDR20
042500 01  TAB-BU-S.                                                    WTGSDR20
042600                                                                  WTGSDR20
042700     05  TAB-BU                  OCCURS           0 TO 150        WTGSDR20
042800                                 DEPENDING ON     TBU-ANZ         WTGSDR20
042900                                 INDEXED BY       TBU-I.          WTGSDR20
043000                                                                  WTGSDR20
043100       10  TBUNAME               PIC  X(040)      VALUE  SPACES.  WTGSDR20
043200       10  TBUGESCHFALL          PIC  X(004)      VALUE  SPACES.  WTGSDR20
043300       10  TBUGESCHART           PIC  X(004)      VALUE  SPACES.  WTGSDR20
043400       10  TBUISIN               PIC  X(012)      VALUE  SPACES.  WTGSDR20
043500       10  TBUMAND               PIC  X(008)      VALUE  SPACES.  WTGSDR20
043600       10  TBUBETRAGVON          COMP-2           VALUE  ZERO.    WTGSDR20
043700       10  TBUBETRAGBIS          COMP-2           VALUE  ZERO.    WTGSDR20
043800       10  TBUOE                 PIC  X(040)      VALUE  SPACES.  WTGSDR20
043900       10  TBUDEPOTNR            PIC  9(011)      VALUE  ZERO.    WTGSDR20
044000       10  TBUKONTONR            PIC  9(011)      VALUE  ZERO.    WTGSDR20
044100       10  TBUVERWAHRART         PIC  X(004)      VALUE  SPACES.  WTGSDR20
044200       10  TBUKURS               COMP-2           VALUE  ZERO.    WTGSDR20
044300       10  TBUGILTVON            PIC  X(010)      VALUE  SPACES.  WTGSDR20
044400       10  TBUGILTBIS            PIC  X(010)      VALUE  SPACES.  WTGSDR20
044500                                                                  WTGSDR20
044600     SKIP2                                                        WTGSDR20
044700 01  TAB-BU-H.                                                    WTGSDR20
044800                                                                  WTGSDR20
044900     05  TBU-ANZ                 PIC  9(008)      BINARY SYNC     WTGSDR20
045000                                                  VALUE  ZERO.    WTGSDR20
045100     05  TAB-BU-ZWI.                                              WTGSDR20
045200       10  ZTBUNAME              PIC  X(040)      VALUE  SPACES.  WTGSDR20
045300       10  ZTBUGESCHFALL         PIC  X(004)      VALUE  SPACES.  WTGSDR20
045400       10  ZTBUGESCHART          PIC  X(004)      VALUE  SPACES.  WTGSDR20
045500       10  ZTBUISIN              PIC  X(012)      VALUE  SPACES.  WTGSDR20
045600       10  ZTBUMAND              PIC  X(008)      VALUE  SPACES.  WTGSDR20
045700       10  ZTBUBETRAGVON         COMP-2           VALUE  ZERO.    WTGSDR20
045800       10  ZTBUBETRAGBIS         COMP-2           VALUE  ZERO.    WTGSDR20
045900       10  ZTBUOE                PIC  X(040)      VALUE  SPACES.  WTGSDR20
046000       10  ZTBUDEPOTNR           PIC  9(011)      VALUE  ZERO.    WTGSDR20
046100       10  ZTBUKONTONR           PIC  9(011)      VALUE  ZERO.    WTGSDR20
046200       10  ZTBUVERWAHRART        PIC  X(004)      VALUE  SPACES.  WTGSDR20
046300       10  ZTBUKURS              COMP-2           VALUE  ZERO.    WTGSDR20
046400       10  ZTBUGILTVON           PIC  X(010)      VALUE  SPACES.  WTGSDR20
046500       10  ZTBUGILTBIS           PIC  X(010)      VALUE  SPACES.  WTGSDR20
046600                                                                  WTGSDR20
046700     EJECT                                                        WTGSDR20
046800*                                                                 WTGSDR20
046900***      TABELLE BELEGUNTERDRÜCKUNGEN - Ausnahmen                 WTGSDR20
047000*                                                                 WTGSDR20
047100     SKIP2                                                        WTGSDR20
047200 01  TAB-BUA-S.                                                   WTGSDR20
047300                                                                  WTGSDR20
047400     05  TAB-BUA                 OCCURS           0 TO 150        WTGSDR20
047500                                 DEPENDING ON     TBUA-ANZ        WTGSDR20
047600                                 INDEXED BY       TBUA-I.         WTGSDR20
047700                                                                  WTGSDR20
047800       10  TBUAGESCHFALL         PIC  X(004)      VALUE  SPACES.  WTGSDR20
047900       10  TBUAOE                PIC  X(040)      VALUE  SPACES.  WTGSDR20
048000       10  TBUADEPOTNR           PIC  9(011)      VALUE  ZERO.    WTGSDR20
048100                                                                  WTGSDR20
048200     SKIP2                                                        WTGSDR20
048300 01  TAB-BUA-H.                                                   WTGSDR20
048400                                                                  WTGSDR20
048500     05  TBUA-ANZ                PIC  9(008)      BINARY SYNC     WTGSDR20
048600                                                  VALUE  ZERO.    WTGSDR20
048700                                                                  WTGSDR20
048800     EJECT                                                        WTGSDR20
048900                                                                  WTGSDR20
049000*                                                                 WTGSDR20
049100***      D A T E I  -  V E R A R B E I T U N G                    WTGSDR20
049200*                                                                 WTGSDR20
049300     SKIP3                                                        WTGSDR20
049400*                                                                 WTGSDR20
049500***      PARAMETERLEISTE DCFILE00  -  DATEI-ZUGRIFFE              WTGSDR20
049600*                                                                 WTGSDR20
049700     SKIP2                                                        WTGSDR20
049800 01  CDFILE00.                                                    WTGSDR20
049900                                                                  WTGSDR20
050000     COPY  CDFILE00.                                              WTGSDR20
050100     EJECT                                                        WTGSDR20
050200*                                                                 WTGSDR20
050300***      VERARBEITUNGS-TABELLE DCFILE00  -  DATEI-ZUGRIFFE        WTGSDR20
050400*                                                                 WTGSDR20
050500     SKIP2                                                        WTGSDR20
050600 01  TAB-FILE-D.                                                  WTGSDR20
050700                                                                  WTGSDR20
050800     05  PIC  X(021)             VALUE  'KARTE   ,11, ,000,000'.  WTGSDR20
050900     05  PIC  X(021)             VALUE  'AUS01   ,31,V,000,000'.  WTGSDR20
051000     05  PIC  X(021)             VALUE  'AUS02   ,31,V,000,000'.  WTGSDR20
051100     05  PIC  X(021)             VALUE  'AUS03   ,31,V,000,000'.  WTGSDR20
051200     05  PIC  X(021)             VALUE  'AUS04   ,31,V,000,000'.  WTGSDR20
051300     05  PIC  X(021)             VALUE  'AUS05   ,31,V,000,000'.  WTGSDR20
051400     05  PIC  X(021)             VALUE  'AUS06   ,31,V,000,000'.  WTGSDR20
051500     05  PIC  X(021)             VALUE  'AUS07   ,31,V,000,000'.  WTGSDR20
051600     05  PIC  X(021)             VALUE  'AUS08   ,31,V,000,000'.  WTGSDR20
051700     05  PIC  X(021)             VALUE  'AUS09   ,31,V,000,000'.  WTGSDR20
051800                                                                  WTGSDR20
051900     SKIP2                                                        WTGSDR20
052000 01  TAB-FILE-H.                                                  WTGSDR20
052100                                                                  WTGSDR20
052200     05  TAB-FILE-MAX            PIC  9(008)      BINARY          WTGSDR20
052300                                                  VALUE  ZERO.    WTGSDR20
052400     EJECT                                                        WTGSDR20
052500*                                                                 WTGSDR20
052600***      STATUS-CODES FÜR PRÜFEN DATEI-ZUGRIFFE                   WTGSDR20
052700*                                                                 WTGSDR20
052800     SKIP2                                                        WTGSDR20
052900 01  STATUS-CODES.                                                WTGSDR20
053000     SKIP2                                                        WTGSDR20
053100     05  KARTE-STATUS            PIC  X(001)      VALUE '0'.      WTGSDR20
053200       88  KARTE-OKAY            VALUE  '0'.                      WTGSDR20
053300       88  KARTE-EOF             VALUE  '1'.                      WTGSDR20
053400       88  KARTE-NOT             VALUE  '2'.                      WTGSDR20
053500       88  KARTE-DUP             VALUE  '3'.                      WTGSDR20
053600       88  KARTE-NOK             VALUE  '1' THRU '9'.             WTGSDR20
053700     EJECT                                                        WTGSDR20
053800*                                                                 WTGSDR20
053900***      S T R U K T U R  -  B E S C H R E I B U N G              WTGSDR20
054000*                                                                 WTGSDR20
054100     SKIP3                                                        WTGSDR20
054200*                                                                 WTGSDR20
054300***      KARTE  -  STEUERKARTE                                    WTGSDR20
054400*                                                                 WTGSDR20
054500     SKIP2                                                        WTGSDR20
054600 01  K01-STPROT                  PIC  X(022)                      WTGSDR20
054700         VALUE  'STEUERKARTENPROTOKOLL:'.                         WTGSDR20
054800                                                                  WTGSDR20
054900 01  K01-TEXT                    PIC  X(045).                     WTGSDR20
055000     88  K01-EXIST               VALUE  SPACES.                   WTGSDR20
055100     88  K01-NOT-EXIST                                            WTGSDR20
055200         VALUE  'ABEND: KEINE STEUERKARTE EINGELESEN'.            WTGSDR20
055300     88  K01-DUPLICATE                                            WTGSDR20
055400         VALUE  'ABEND: ZU VIELE STEUERKARTEN EINGELESEN'.        WTGSDR20
055500                                                                  WTGSDR20
055600 01  K01-PRUE                    PIC  X(001).                     WTGSDR20
055700     88  K01-PRUE-OKAY           VALUE  '0'.                      WTGSDR20
055800     88  K01-PRUE-ERR            VALUE  '9'.                      WTGSDR20
055900     SKIP3                                                        WTGSDR20
056000*                       *  STEUERKARTE                            WTGSDR20
056100 01  KBER01.                                                      WTGSDR20
056200     05  K01                     PIC  X(080).                     WTGSDR20
056300     05  FILLER            REDEFINES  K01.                        WTGSDR20
056400                                                                  WTGSDR20
056500*                       *  PROGRAMMIDENTIFIKATION                 WTGSDR20
056600       10  K01PROG               PIC  X(008).                     WTGSDR20
056700       10  FILLER                PIC  X(001).                     WTGSDR20
056800                                                                  WTGSDR20
056900*                       *  REPORT-ID                              WTGSDR20
057000       10  K01REPORT-ID          PIC  X(026).                     WTGSDR20
057100       10  FILLER                PIC  X(001).                     WTGSDR20
057200                                                                  WTGSDR20
057300*                       *  BELEGTYP                               WTGSDR20
057400       10  K01BTYP               PIC  X(004).                     WTGSDR20
057500         88 K01BTYP-OK           VALUES 'HINT', 'EAUF', 'ADAT',   WTGSDR20
057600                                        'VAAB', 'VAAU', SPACES.   WTGSDR20
057700         88 K01BTYP-WERT         VALUES 'HINT', 'EAUF', 'ADAT',   WTGSDR20
057800                                        'VAAB', 'VAAU'.           WTGSDR20
057900       10  FILLER                PIC  X(001).                     WTGSDR20
058000*                       *  DRUCKER                                WTGSDR20
058100       10  K01DRUCKER            PIC  X(015).                     WTGSDR20
058200*                       *  REST                                   WTGSDR20
058300       10  FILLER                PIC  X(024).                     WTGSDR20
058400     EJECT                                                        WTGSDR20
058500*                                                                 WTGSDR20
058600***      AUS01  -  ISIS-FILE                                      WTGSDR20
058700*                                                                 WTGSDR20
058800     SKIP2                                                        WTGSDR20
058900 01  ABERXX.                                                      WTGSDR20
059000     05  AXX                     PIC  X(4000).                    WTGSDR20
059100     05  FILLER            REDEFINES  AXX.                        WTGSDR20
059200                                                                  WTGSDR20
059300*                       *  DATEN                                  WTGSDR20
059400       10  AXXDATEN              PIC  X(4000).                    WTGSDR20
059500     EJECT                                                        WTGSDR20
059600*                                                                 WTGSDR20
059700***      NETTODATEN - INFO                                        WTGSDR20
059800*                                                                 WTGSDR20
059900     SKIP2                                                        WTGSDR20
060000     EXEC SQL                                                     WTGSDR20
060100       INCLUDE  WGP4INFO                                          WTGSDR20
060200     END-EXEC.                                                    WTGSDR20
060300     EJECT                                                        WTGSDR20
060400*                                                                 WTGSDR20
060500***      NETTODATEN - DATEN                                       WTGSDR20
060600*                                                                 WTGSDR20
060700     SKIP2                                                        WTGSDR20
060800     EXEC SQL                                                     WTGSDR20
060900       INCLUDE  WGP4NDAT                                          WTGSDR20
061000     END-EXEC.                                                    WTGSDR20
061100     EJECT                                                        WTGSDR20
061200*                                                                 WTGSDR20
061300***      BLOCKWECHSEL-SCHLÜSSEL                                   WTGSDR20
061400*                                                                 WTGSDR20
061500     SKIP2                                                        WTGSDR20
061600     EXEC SQL                                                     WTGSDR20
061700       INCLUDE  WGP4BLWE                                          WTGSDR20
061800     END-EXEC.                                                    WTGSDR20
061900     EJECT                                                        WTGSDR20
062000*                                                                 WTGSDR20
062100***      BELEGUNTERDRÜCKUNG                                       WTGSDR20
062200*                                                                 WTGSDR20
062300     SKIP2                                                        WTGSDR20
062400     EXEC SQL                                                     WTGSDR20
062500       INCLUDE  WGP4BEUN                                          WTGSDR20
062600     END-EXEC.                                                    WTGSDR20
062700     EJECT                                                        WTGSDR20
062800*                                                                 WTGSDR20
062900***      DB2-Tabelle DEPOT                                        WTGSDR20
063000*                                                                 WTGSDR20
063100     SKIP2                                                        WTGSDR20
063200     EXEC SQL                                                     WTGSDR20
063300       INCLUDE  WG4DEPOT                                          WTGSDR20
063400     END-EXEC.                                                    WTGSDR20
063500     EJECT                                                        WTGSDR20
063600*                                                                 WTGSDR20
063700***    DB2-Tabelle Zusatzvereinbarungen                           WTGSDR20
063800*                                                                 WTGSDR20
063900     SKIP2                                                        WTGSDR20
064000     EXEC SQL                                                     WTGSDR20
064100       INCLUDE  WG4ZUSVB                                          WTGSDR20
064200     END-EXEC.                                                    WTGSDR20
064300     EJECT                                                        WTGSDR20
064400*                                                                 WTGSDR20
064500***      DRUCKER-USER                                             WTGSDR20
064600*                                                                 WTGSDR20
064700     SKIP2                                                        WTGSDR20
064800     EXEC SQL                                                     WTGSDR20
064900       INCLUDE  WGP4DRUS                                          WTGSDR20
065000     END-EXEC.                                                    WTGSDR20
065100     EJECT                                                        WTGSDR20
065200*                                                                 WTGSDR20
065300***      STEUERUNGSTABELLEN                                       WTGSDR20
065400*                                                                 WTGSDR20
065500     SKIP2                                                        WTGSDR20
065600     EXEC SQL                                                     WTGSDR20
065700       INCLUDE  WGM4STDA                                          WTGSDR20
065800     END-EXEC.                                                    WTGSDR20
065900     EJECT                                                        WTGSDR20
066000*                                                                 WTGSDR20
066100***      E X T E R N E   D A T E N                                WTGSDR20
066200*                                                                 WTGSDR20
066300     SKIP3                                                        WTGSDR20
066400 LINKAGE SECTION.                                                 WTGSDR20
066500     SKIP3                                                        WTGSDR20
066600     EJECT                                                        WTGSDR20
066700*                                                                 WTGSDR20
066800***      D C F I L E 0 0  -  B E S C H R E I B U N G              WTGSDR20
066900*                                                                 WTGSDR20
067000     SKIP2                                                        WTGSDR20
067100 01  TAB-FILE-S.                                                  WTGSDR20
067200                                                                  WTGSDR20
067300     05  TAB-FILE                OCCURS           1 TO 50         WTGSDR20
067400                                 DEPENDING ON     TAB-FILE-MAX    WTGSDR20
067500                                 INDEXED BY       TFI-I.          WTGSDR20
067600       10  TFI-DDN               PIC  X(008).                     WTGSDR20
067700       10  FILLER                PIC  X(001).                     WTGSDR20
067800       10  TFI-FUNK              PIC  X(001).                     WTGSDR20
067900       10  TFI-SUBF              PIC  X(001).                     WTGSDR20
068000       10  FILLER                PIC  X(001).                     WTGSDR20
068100       10  TFI-SUBFO             PIC  X(001).                     WTGSDR20
068200       10  FILLER                PIC  X(001).                     WTGSDR20
068300       10  TFI-KEYP              PIC  9(003).                     WTGSDR20
068400       10  FILLER                PIC  X(001).                     WTGSDR20
068500       10  TFI-KEYL              PIC  9(003).                     WTGSDR20
068600     EJECT                                                        WTGSDR20
068700*                                                                 WTGSDR20
068800***      P  R  O  Z  E  D  U  R  T  E  I  L                       WTGSDR20
068900*                                                                 WTGSDR20
069000     SKIP3                                                        WTGSDR20
069100 PROCEDURE DIVISION                                               WTGSDR20
069200     .                                                            WTGSDR20
069300     SKIP3                                                        WTGSDR20
069400     EJECT                                                        WTGSDR20
069500*                                                                 WTGSDR20
069600***      H A U P T P R O G R A M M                                WTGSDR20
069700*                                                                 WTGSDR20
069800     SKIP3                                                        WTGSDR20
069900 HAUPTPROGRAMM                                                    WTGSDR20
070000     SECTION.                                                     WTGSDR20
070100                                                                  WTGSDR20
070200     PERFORM  VORLAUF                                             WTGSDR20
070300                                                                  WTGSDR20
070400     IF           DRUCK-AUS-BATCH                                 WTGSDR20
070500     THEN                                                         WTGSDR20
070600       PERFORM    VA-BATCH                                        WTGSDR20
070700     ELSE                                                         WTGSDR20
070800       PERFORM    VA-CICS                                         WTGSDR20
070900     END-IF                                                       WTGSDR20
071000                                                                  WTGSDR20
071100     PERFORM  AUSGEBEN-ENDE                                       WTGSDR20
071200                                                                  WTGSDR20
071300     PERFORM  SCHLUSSROUTINE                                      WTGSDR20
071400     MOVE     ZEROES                TO     RETURN-CODE            WTGSDR20
071500     STOP     RUN.                                                WTGSDR20
071600     EJECT                                                        WTGSDR20
071700*                                                                 WTGSDR20
071800***      U N T E R P R O G R A M M E                              WTGSDR20
071900*                                                                 WTGSDR20
072000     SKIP3                                                        WTGSDR20
072100*                                                                 WTGSDR20
072200***      V O R L A U F                                            WTGSDR20
072300*                                                                 WTGSDR20
072400     SKIP3                                                        WTGSDR20
072500 VORLAUF                                                          WTGSDR20
072600     SECTION.                                                     WTGSDR20
072700                                                                  WTGSDR20
072800     PERFORM    FIXDATEN-INITIALISIEREN                           WTGSDR20
072900     SET        ENV-BATCH           TO     TRUE                   WTGSDR20
073000                                                                  WTGSDR20
073100     MOVE      'DCDATI00'           TO     PROGRAMM               WTGSDR20
073200     CALL       PROGRAMM            USING  CDDATI00               WTGSDR20
073300                                                                  WTGSDR20
073400     PERFORM    OPEN-DCFILE00                                     WTGSDR20
073500                                                                  WTGSDR20
073600     PERFORM    STEUERKARTE-VERARBEITEN                           WTGSDR20
073700                                                                  WTGSDR20
073800     MOVE       DT-TS-DATUM         TO     HF-DT-TS-DATUM         WTGSDR20
073900                                                                  WTGSDR20
074000     IF         DRUCK-AUS-BATCH                                   WTGSDR20
074100     THEN                                                         WTGSDR20
074200       PERFORM  AUFBAUEN-BEUN-TAB                                 WTGSDR20
074300       PERFORM  AUFBAUEN-BEUN-AUSN-TAB                            WTGSDR20
074400     END-IF                                                       WTGSDR20
074500                                                                  WTGSDR20
074600     .                                                            WTGSDR20
074700                                                                  WTGSDR20
074800 VORLAUF-END.                                                     WTGSDR20
074900     EXIT.                                                        WTGSDR20
075000     EJECT                                                        WTGSDR20
075100*                                                                 WTGSDR20
075200***      V E R A R B E I T U N G   D R U C K   A U S   B A T C H  WTGSDR20
075300*                                                                 WTGSDR20
075400     SKIP3                                                        WTGSDR20
075500 VA-BATCH                                                         WTGSDR20
075600     SECTION.                                                     WTGSDR20
075700                                                                  WTGSDR20
075800     PERFORM        OPEN-CUR-BATCH                                WTGSDR20
075900     PERFORM        FETCH-CUR-BATCH                               WTGSDR20
076000                                                                  WTGSDR20
076100     PERFORM        WITH TEST BEFORE                              WTGSDR20
076200     UNTIL          HF-SQL-BATCH           =    +100              WTGSDR20
076300                                                                  WTGSDR20
076400       IF           REPORT-ID OF WGP4INFO  NOT = HF-REPORT-ALT    WTGSDR20
076500       THEN                                                       WTGSDR20
076600         IF         HF-REPORT-ALT          NOT = SPACES           WTGSDR20
076700         THEN                                                     WTGSDR20
076800           PERFORM  UPDATE-INFO-BATCH                             WTGSDR20
076900         END-IF                                                   WTGSDR20
077000                                                                  WTGSDR20
077100         MOVE       REPORT-ID OF WGP4INFO  TO    HF-REPORT-ALT    WTGSDR20
077200                                                                  WTGSDR20
077300***  BELEGUNTERDRÜCKUNG:                                          WTGSDR20
077400                                                                  WTGSDR20
077500         SET ELBE-N TO TRUE                                       WTGSDR20
077600                                                                  WTGSDR20
077700         PERFORM    PRUEFEN-BEUN                                  WTGSDR20
077800         IF         BEUN-J                                        WTGSDR20
077900         THEN                                                     WTGSDR20
078000           PERFORM  PRUEFEN-BEUN-AUSN                             WTGSDR20
078100           IF       BEUN-J                                        WTGSDR20
078200           THEN                                                   WTGSDR20
078300             SET    ELBE-J                 TO    TRUE             WTGSDR20
078400           END-IF                                                 WTGSDR20
078500         END-IF                                                   WTGSDR20
078600                                                                  WTGSDR20
078700***  ELEKTRONISCHER BELEGVERSAND                                  WTGSDR20
078800         IF         ELBE-N                                        WTGSDR20
078900         AND   (    MAND-ID OF WGP4INFO   = 'EASYBANK'            WTGSDR20
079000                 OR                                               WTGSDR20
079100                    UEBERGEORDNETERBEL    = 'EAUF'                WTGSDR20
079200               )                                                  WTGSDR20
079300         THEN                                                     WTGSDR20
079400           PERFORM  SELECT-BLWE                                   WTGSDR20
079500           PERFORM  PRUEFEN-ELBE                                  WTGSDR20
079600         END-IF                                                   WTGSDR20
079700                                                                  WTGSDR20
079800         PERFORM    ERMITTELN-ABERXX                              WTGSDR20
079900         PERFORM    BEFUELLEN-HEADER                              WTGSDR20
080000                                                                  WTGSDR20
080100         PERFORM    BEFUELLEN-GRUWE-PORTO                         WTGSDR20
080200       END-IF                                                     WTGSDR20
080300                                                                  WTGSDR20
080400       PERFORM      BEFUELLEN-ABERXX                              WTGSDR20
080500       PERFORM      AUSGEBEN-ABERXX                               WTGSDR20
080600                                                                  WTGSDR20
080700       PERFORM      FETCH-CUR-BATCH                               WTGSDR20
080800     END-PERFORM                                                  WTGSDR20
080900                                                                  WTGSDR20
081000     PERFORM        CLOSE-CUR-BATCH                               WTGSDR20
081100                                                                  WTGSDR20
081200     IF             HF-REPORT-ALT          NOT = SPACES           WTGSDR20
081300     THEN                                                         WTGSDR20
081400       PERFORM      UPDATE-INFO-BATCH                             WTGSDR20
081500     END-IF                                                       WTGSDR20
081600                                                                  WTGSDR20
081700     .                                                            WTGSDR20
081800                                                                  WTGSDR20
081900 VA-BATCH-END.                                                    WTGSDR20
082000     EXIT.                                                        WTGSDR20
082100     EJECT                                                        WTGSDR20
082200*                                                                 WTGSDR20
082300***      V E R A R B E I T U N G   D R U C K   A U S   C I C S    WTGSDR20
082400*                                                                 WTGSDR20
082500     SKIP3                                                        WTGSDR20
082600 VA-CICS                                                          WTGSDR20
082700     SECTION.                                                     WTGSDR20
082800                                                                  WTGSDR20
082900     SET            ELBE-N                 TO    TRUE             WTGSDR20
083000                                                                  WTGSDR20
083100     PERFORM        SELECT-INFO                                   WTGSDR20
083200                                                                  WTGSDR20
083300     PERFORM        ERMITTELN-ABERXX                              WTGSDR20
083400     PERFORM        BEFUELLEN-HEADER                              WTGSDR20
083500                                                                  WTGSDR20
083600     PERFORM        OPEN-CUR-CICS                                 WTGSDR20
083700     PERFORM        FETCH-CUR-CICS                                WTGSDR20
083800                                                                  WTGSDR20
083900     PERFORM        BEFUELLEN-GRUWE-PORTO                         WTGSDR20
084000                                                                  WTGSDR20
084100     PERFORM        WITH TEST BEFORE                              WTGSDR20
084200     UNTIL          HF-SQL-CICS            =    +100              WTGSDR20
084300                                                                  WTGSDR20
084400       PERFORM      BEFUELLEN-ABERXX                              WTGSDR20
084500       PERFORM      AUSGEBEN-ABERXX                               WTGSDR20
084600                                                                  WTGSDR20
084700       PERFORM      FETCH-CUR-CICS                                WTGSDR20
084800     END-PERFORM                                                  WTGSDR20
084900                                                                  WTGSDR20
085000     PERFORM        CLOSE-CUR-CICS                                WTGSDR20
085100                                                                  WTGSDR20
085200     IF             VARB-KZ OF WGP4INFO  <  '9'                   WTGSDR20
085300     THEN                                                         WTGSDR20
085400       PERFORM      UPDATE-INFO-CICS                              WTGSDR20
085500     END-IF                                                       WTGSDR20
085600                                                                  WTGSDR20
085700     .                                                            WTGSDR20
085800                                                                  WTGSDR20
085900 VA-CICS-END.                                                     WTGSDR20
086000     EXIT.                                                        WTGSDR20
086100     EJECT                                                        WTGSDR20
086200*                                                                 WTGSDR20
086300***      S C H L U S S R O U T I N E                              WTGSDR20
086400*                                                                 WTGSDR20
086500     SKIP3                                                        WTGSDR20
086600 SCHLUSSROUTINE                                                   WTGSDR20
086700     SECTION.                                                     WTGSDR20
086800                                                                  WTGSDR20
086900     PERFORM     CLOSE-DCFILE00                                   WTGSDR20
087000                                                                  WTGSDR20
087100     .                                                            WTGSDR20
087200                                                                  WTGSDR20
087300 SCHLUSSROUTINE-END.                                              WTGSDR20
087400     EXIT.                                                        WTGSDR20
087500     EJECT                                                        WTGSDR20
087600*                                                                 WTGSDR20
087700***      STEUERKARTE VERARBEITEN                                  WTGSDR20
087800*                                                                 WTGSDR20
087900     SKIP2                                                        WTGSDR20
088000 STEUERKARTE-VERARBEITEN                                          WTGSDR20
088100     SECTION.                                                     WTGSDR20
088200                                                                  WTGSDR20
088300     SET            ERROR-OK        TO     TRUE                   WTGSDR20
088400     SET            K01-NOT-EXIST   TO     TRUE                   WTGSDR20
088500     MOVE           K01-STPROT      TO     MERRUEB                WTGSDR20
088600     PERFORM        MERRINFO                                      WTGSDR20
088700                                                                  WTGSDR20
088800                                                                  WTGSDR20
088900     PERFORM        READNEXT-KARTE                                WTGSDR20
089000                                                                  WTGSDR20
089100     PERFORM        WITH TEST       BEFORE                        WTGSDR20
089200     UNTIL          KARTE-NOK                                     WTGSDR20
089300                                                                  WTGSDR20
089400       MOVE         SPACES          TO     MERRUEB                WTGSDR20
089500       STRING      'STEUERKARTE='                                 WTGSDR20
089600                   '<', KBER01, '>'                               WTGSDR20
089700                    DELIMITED BY SIZE                             WTGSDR20
089800         INTO       MERRUEB                                       WTGSDR20
089900       PERFORM      MERRINFO                                      WTGSDR20
090000                                                                  WTGSDR20
090100       IF           K01PROG(1:1)    NOT = '*'                     WTGSDR20
090200       THEN                                                       WTGSDR20
090300         IF         K01-EXIST                                     WTGSDR20
090400         OR         K01-DUPLICATE                                 WTGSDR20
090500         THEN                                                     WTGSDR20
090600           SET      K01-DUPLICATE   TO     TRUE                   WTGSDR20
090700         ELSE                                                     WTGSDR20
090800           SET      K01-EXIST       TO     TRUE                   WTGSDR20
090900           PERFORM  STEUERKARTE-PRUEFEN                           WTGSDR20
091000           PERFORM  STEUERKARTE-UEBERNEHMEN                       WTGSDR20
091100         END-IF                                                   WTGSDR20
091200       END-IF                                                     WTGSDR20
091300                                                                  WTGSDR20
091400       PERFORM      READNEXT-KARTE                                WTGSDR20
091500                                                                  WTGSDR20
091600     END-PERFORM                                                  WTGSDR20
091700                                                                  WTGSDR20
091800                                                                  WTGSDR20
091900     IF             NOT K01-EXIST                                 WTGSDR20
092000     THEN                                                         WTGSDR20
092100       SET          ERROR-ERR       TO     TRUE                   WTGSDR20
092200       MOVE         K01-TEXT        TO     MERRUEB                WTGSDR20
092300       PERFORM      MERRINFO                                      WTGSDR20
092400     END-IF                                                       WTGSDR20
092500                                                                  WTGSDR20
092600     IF             ERROR-ERR                                     WTGSDR20
092700     THEN                                                         WTGSDR20
092800       SET          DUMP-NOPRINT    TO     TRUE                   WTGSDR20
092900       PERFORM      PROGRAMM-ABBRUCH                              WTGSDR20
093000     END-IF                                                       WTGSDR20
093100                                                                  WTGSDR20
093200     .                                                            WTGSDR20
093300                                                                  WTGSDR20
093400 END-SECTION.                                                     WTGSDR20
093500     EXIT.                                                        WTGSDR20
093600     EJECT                                                        WTGSDR20
093700*                                                                 WTGSDR20
093800***      STEUERKARTE PRÜFEN                                       WTGSDR20
093900*                                                                 WTGSDR20
094000     SKIP2                                                        WTGSDR20
094100 STEUERKARTE-PRUEFEN                                              WTGSDR20
094200     SECTION.                                                     WTGSDR20
094300                                                                  WTGSDR20
094400     SET          K01-PRUE-OKAY       TO     TRUE                 WTGSDR20
094500                                                                  WTGSDR20
094600     IF           K01PROG             NOT =  PROGNAME             WTGSDR20
094700     THEN                                                         WTGSDR20
094800       SET        K01-PRUE-ERR        TO     TRUE                 WTGSDR20
094900       SET        ERROR-ERR           TO     TRUE                 WTGSDR20
095000       MOVE       SPACES              TO     MERRUEB              WTGSDR20
095100       STRING    'ABEND: PROGRAMMIDENTIFIKATION FEHLERHAFT'       WTGSDR20
095200                 ' - <', K01PROG, '>'                             WTGSDR20
095300                  DELIMITED BY SIZE                               WTGSDR20
095400         INTO     MERRUEB                                         WTGSDR20
095500       PERFORM    MERRINFO                                        WTGSDR20
095600     END-IF                                                       WTGSDR20
095700                                                                  WTGSDR20
095800                                                                  WTGSDR20
095900     IF           K01REPORT-ID        =      SPACES               WTGSDR20
096000     THEN                                                         WTGSDR20
096100       SET        DRUCK-AUS-BATCH     TO     TRUE                 WTGSDR20
096200     ELSE                                                         WTGSDR20
096300       SET        DRUCK-AUS-CICS      TO     TRUE                 WTGSDR20
096400       PERFORM    PRUEFEN-REPORT-ID                               WTGSDR20
096500                                                                  WTGSDR20
096600       IF         SQLCODE             =     -181                  WTGSDR20
096700       OR         SQLCODE             =     -180                  WTGSDR20
096800       THEN                                                       WTGSDR20
096900         SET      K01-PRUE-ERR        TO     TRUE                 WTGSDR20
097000         SET      ERROR-ERR           TO     TRUE                 WTGSDR20
097100         MOVE     SPACES              TO     MERRUEB              WTGSDR20
097200         STRING  'ABEND: REPORT-ID NICHT GÜLTIG'                  WTGSDR20
097300                 ' - <', K01REPORT-ID, '>'                        WTGSDR20
097400                  DELIMITED BY SIZE                               WTGSDR20
097500           INTO   MERRUEB                                         WTGSDR20
097600         PERFORM  MERRINFO                                        WTGSDR20
097700       END-IF                                                     WTGSDR20
097800     END-IF                                                       WTGSDR20
097900                                                                  WTGSDR20
098000                                                                  WTGSDR20
098100     IF           DRUCK-AUS-BATCH                                 WTGSDR20
098200     AND          NOT  K01BTYP-OK                                 WTGSDR20
098300     THEN                                                         WTGSDR20
098400       SET        K01-PRUE-ERR        TO     TRUE                 WTGSDR20
098500       SET        ERROR-ERR           TO     TRUE                 WTGSDR20
098600       MOVE       SPACES              TO     MERRUEB              WTGSDR20
098700       STRING    'ABEND: BELEGTYP UNGÜLTIG'                       WTGSDR20
098800                 ' - <', K01BTYP, '>'                             WTGSDR20
098900                  DELIMITED BY SIZE                               WTGSDR20
099000         INTO     MERRUEB                                         WTGSDR20
099100       PERFORM    MERRINFO                                        WTGSDR20
099200     END-IF                                                       WTGSDR20
099300                                                                  WTGSDR20
099400     .                                                            WTGSDR20
099500                                                                  WTGSDR20
099600 STEUERKARTE-PRUEFEN-END.                                         WTGSDR20
099700     EXIT.                                                        WTGSDR20
099800     EJECT                                                        WTGSDR20
099900*                                                                 WTGSDR20
100000***      STEUERKARTE ÜBERNEHMEN                                   WTGSDR20
100100*                                                                 WTGSDR20
100200     SKIP2                                                        WTGSDR20
100300 STEUERKARTE-UEBERNEHMEN                                          WTGSDR20
100400     SECTION.                                                     WTGSDR20
100500                                                                  WTGSDR20
100600     IF  K01-PRUE-OKAY                                            WTGSDR20
100700     THEN                                                         WTGSDR20
100800                                                                  WTGSDR20
100900       MOVE       K01REPORT-ID        TO     HF-REPORT-ID         WTGSDR20
101000       IF         K01BTYP-WERT                                    WTGSDR20
101100       THEN                                                       WTGSDR20
101200         MOVE     K01BTYP             TO     HF-BTYP1             WTGSDR20
101300                                             HF-BTYP2             WTGSDR20
101400                                             HF-BTYP3             WTGSDR20
101500                                             HF-BTYP4             WTGSDR20
101600                                             HF-BTYP5             WTGSDR20
101700       END-IF                                                     WTGSDR20
101800       MOVE       K01DRUCKER          TO     HF-DRUCKER           WTGSDR20
101900                                                                  WTGSDR20
102000     END-IF                                                       WTGSDR20
102100                                                                  WTGSDR20
102200     .                                                            WTGSDR20
102300                                                                  WTGSDR20
102400 STEUERKARTE-UEBERNEHMEN-END.                                     WTGSDR20
102500     EXIT.                                                        WTGSDR20
102600     EJECT                                                        WTGSDR20
102700*                                                                 WTGSDR20
102800***      ERMITTELN WELCHER AUSGABEBESTAND                         WTGSDR20
102900*                                                                 WTGSDR20
103000     SKIP2                                                        WTGSDR20
103100 ERMITTELN-ABERXX                                                 WTGSDR20
103200     SECTION.                                                     WTGSDR20
103300                                                                  WTGSDR20
103400     EVALUATE       TRUE                                          WTGSDR20
103500       WHEN         UEBERGEORDNETERBEL      =     'HINT'          WTGSDR20
103600         MOVE      'AUS01'                  TO     HF-AUSXX       WTGSDR20
103700                                                                  WTGSDR20
103800       WHEN         ELBE-J                                        WTGSDR20
103900         EVALUATE   MAND-ID OF WGP4INFO                           WTGSDR20
104000           WHEN    'BAWAG'                                        WTGSDR20
104100             MOVE  'AUS06'                  TO     HF-AUSXX       WTGSDR20
104200           WHEN    'PSK'                                          WTGSDR20
104300             MOVE  'AUS07'                  TO     HF-AUSXX       WTGSDR20
104400           WHEN    'EASYBANK'                                     WTGSDR20
104500           WHEN    'EASY'                                         WTGSDR20
104600             MOVE  'AUS08'                  TO     HF-AUSXX       WTGSDR20
104700           WHEN    'SPARDA'                                       WTGSDR20
104800             MOVE  'AUS09'                  TO     HF-AUSXX       WTGSDR20
104900           WHEN     OTHER                                         WTGSDR20
105000             MOVE  'AUS06'                  TO     HF-AUSXX       WTGSDR20
105100         END-EVALUATE                                             WTGSDR20
105200                                                                  WTGSDR20
105300       WHEN         OTHER                                         WTGSDR20
105400         EVALUATE   MAND-ID OF WGP4INFO                           WTGSDR20
105500           WHEN    'BAWAG'                                        WTGSDR20
105600             MOVE  'AUS02'                  TO     HF-AUSXX       WTGSDR20
105700           WHEN    'PSK'                                          WTGSDR20
105800             MOVE  'AUS03'                  TO     HF-AUSXX       WTGSDR20
105900           WHEN    'EASYBANK'                                     WTGSDR20
106000           WHEN    'EASY'                                         WTGSDR20
106100             MOVE  'AUS04'                  TO     HF-AUSXX       WTGSDR20
106200           WHEN    'SPARDA'                                       WTGSDR20
106300             MOVE  'AUS05'                  TO     HF-AUSXX       WTGSDR20
106400           WHEN     OTHER                                         WTGSDR20
106500             MOVE  'AUS02'                  TO     HF-AUSXX       WTGSDR20
106600         END-EVALUATE                                             WTGSDR20
106700     END-EVALUATE                                                 WTGSDR20
106800                                                                  WTGSDR20
106900     .                                                            WTGSDR20
107000                                                                  WTGSDR20
107100 ERMITTELN-ABERXX-END.                                            WTGSDR20
107200     EXIT.                                                        WTGSDR20
107300     EJECT                                                        WTGSDR20
107400*                                                                 WTGSDR20
107500***      B E F Ü L L E N   H E A D E R                            WTGSDR20
107600*                                                                 WTGSDR20
107700     SKIP2                                                        WTGSDR20
107800 BEFUELLEN-HEADER                                                 WTGSDR20
107900     SECTION.                                                     WTGSDR20
108000                                                                  WTGSDR20
108100     SET        HF-HEADER-N         TO     TRUE                   WTGSDR20
108200                                                                  WTGSDR20
108300**** ACHTUNG: WHEN-ZWEIGE NICHT VERTAUSCHEN!                      WTGSDR20
108400     EVALUATE   TRUE                                              WTGSDR20
108500       WHEN     ELBE-J                                            WTGSDR20
108600         SET    ANF-LISTNR-ELBE     TO     TRUE                   WTGSDR20
108700       WHEN     DRUCK-AUS-BATCH                                   WTGSDR20
108800         SET    ANF-LISTNR-BAT      TO     TRUE                   WTGSDR20
108900       WHEN     OTHER                                             WTGSDR20
109000         SET    ANF-LISTNR-ONL      TO     TRUE                   WTGSDR20
109100     END-EVALUATE                                                 WTGSDR20
109200                                                                  WTGSDR20
109300     EVALUATE   HF-AUSXX          ALSO     TRUE                   WTGSDR20
109400       WHEN    'AUS01'            ALSO     HF-ERSTER-AUS01-J      WTGSDR20
109500         SET    HF-ERSTER-AUS01-N   TO     TRUE                   WTGSDR20
109600         SET    HF-HEADER-J         TO     TRUE                   WTGSDR20
109700         SET    ANF-INST-BAWAG      TO     TRUE                   WTGSDR20
109800         MOVE  'HIN'                TO     HF-ANF-LISTNR-UGB      WTGSDR20
109900                                                                  WTGSDR20
110000       WHEN    'AUS02'            ALSO     HF-ERSTER-AUS02-J      WTGSDR20
110100         SET    HF-ERSTER-AUS02-N   TO     TRUE                   WTGSDR20
110200         SET    HF-HEADER-J         TO     TRUE                   WTGSDR20
110300         SET    ANF-INST-BAWAG      TO     TRUE                   WTGSDR20
110400         SET    ANF-BANN-YES        TO     TRUE                   WTGSDR20
110500         SET    ANF-BARC-YES        TO     TRUE                   WTGSDR20
110600         EVALUATE UEBERGEORDNETERBEL                              WTGSDR20
110700           WHEN  'EAUF'                                           WTGSDR20
110800            MOVE 'EAU'              TO     HF-ANF-LISTNR-UGB      WTGSDR20
110900           WHEN  'ADAT'                                           WTGSDR20
111000            MOVE 'ADA'              TO     HF-ANF-LISTNR-UGB      WTGSDR20
111100           WHEN  'VAAB'                                           WTGSDR20
111200           WHEN  'VAAU'                                           WTGSDR20
111300            MOVE 'VAA'              TO     HF-ANF-LISTNR-UGB      WTGSDR20
111400         END-EVALUATE                                             WTGSDR20
111500                                                                  WTGSDR20
111600       WHEN    'AUS03'            ALSO     HF-ERSTER-AUS03-J      WTGSDR20
111700         SET    HF-ERSTER-AUS03-N   TO     TRUE                   WTGSDR20
111800         SET    HF-HEADER-J         TO     TRUE                   WTGSDR20
111900         SET    ANF-INST-PSK        TO     TRUE                   WTGSDR20
112000         SET    ANF-BANN-YES        TO     TRUE                   WTGSDR20
112100         SET    ANF-BARC-YES        TO     TRUE                   WTGSDR20
112200         EVALUATE UEBERGEORDNETERBEL                              WTGSDR20
112300           WHEN  'EAUF'                                           WTGSDR20
112400            MOVE 'EAU'              TO     HF-ANF-LISTNR-UGB      WTGSDR20
112500           WHEN  'ADAT'                                           WTGSDR20
112600            MOVE 'ADA'              TO     HF-ANF-LISTNR-UGB      WTGSDR20
112700           WHEN  'VAAB'                                           WTGSDR20
112800           WHEN  'VAAU'                                           WTGSDR20
112900            MOVE 'VAA'              TO     HF-ANF-LISTNR-UGB      WTGSDR20
113000         END-EVALUATE                                             WTGSDR20
113100                                                                  WTGSDR20
113200       WHEN    'AUS04'            ALSO     HF-ERSTER-AUS04-J      WTGSDR20
113300         SET    HF-ERSTER-AUS04-N   TO     TRUE                   WTGSDR20
113400         SET    HF-HEADER-J         TO     TRUE                   WTGSDR20
113500         SET    ANF-INST-EASY       TO     TRUE                   WTGSDR20
113600         SET    ANF-BANN-YES        TO     TRUE                   WTGSDR20
113700         SET    ANF-BARC-YES        TO     TRUE                   WTGSDR20
113800         EVALUATE UEBERGEORDNETERBEL                              WTGSDR20
113900           WHEN  'EAUF'                                           WTGSDR20
114000            MOVE 'EAU'              TO     HF-ANF-LISTNR-UGB      WTGSDR20
114100           WHEN  'ADAT'                                           WTGSDR20
114200            MOVE 'ADA'              TO     HF-ANF-LISTNR-UGB      WTGSDR20
114300           WHEN  'VAAB'                                           WTGSDR20
114400           WHEN  'VAAU'                                           WTGSDR20
114500            MOVE 'VAA'              TO     HF-ANF-LISTNR-UGB      WTGSDR20
114600         END-EVALUATE                                             WTGSDR20
114700                                                                  WTGSDR20
114800       WHEN    'AUS05'            ALSO     HF-ERSTER-AUS05-J      WTGSDR20
114900         SET    HF-ERSTER-AUS05-N   TO     TRUE                   WTGSDR20
115000         SET    HF-HEADER-J         TO     TRUE                   WTGSDR20
115100         SET    ANF-INST-SPARD      TO     TRUE                   WTGSDR20
115200         SET    ANF-BANN-YES        TO     TRUE                   WTGSDR20
115300         SET    ANF-BARC-YES        TO     TRUE                   WTGSDR20
115400         EVALUATE UEBERGEORDNETERBEL                              WTGSDR20
115500           WHEN  'EAUF'                                           WTGSDR20
115600            MOVE 'EAU'              TO     HF-ANF-LISTNR-UGB      WTGSDR20
115700           WHEN  'ADAT'                                           WTGSDR20
115800            MOVE 'ADA'              TO     HF-ANF-LISTNR-UGB      WTGSDR20
115900           WHEN  'VAAB'                                           WTGSDR20
116000           WHEN  'VAAU'                                           WTGSDR20
116100            MOVE 'VAA'              TO     HF-ANF-LISTNR-UGB      WTGSDR20
116200         END-EVALUATE                                             WTGSDR20
116300       WHEN    'AUS06'            ALSO     HF-ERSTER-AUS06-J      WTGSDR20
116400         SET    HF-ERSTER-AUS06-N   TO     TRUE                   WTGSDR20
116500         SET    HF-HEADER-J         TO     TRUE                   WTGSDR20
116600         SET    ANF-INST-BAWAG      TO     TRUE                   WTGSDR20
116700         SET    ANF-BANN-NO         TO     TRUE                   WTGSDR20
116800         SET    ANF-BARC-NO         TO     TRUE                   WTGSDR20
116900         EVALUATE UEBERGEORDNETERBEL                              WTGSDR20
117000           WHEN  'EAUF'                                           WTGSDR20
117100            MOVE 'EAU'              TO     HF-ANF-LISTNR-UGB      WTGSDR20
117200           WHEN  'ADAT'                                           WTGSDR20
117300            MOVE 'ADA'              TO     HF-ANF-LISTNR-UGB      WTGSDR20
117400           WHEN  'VAAB'                                           WTGSDR20
117500           WHEN  'VAAU'                                           WTGSDR20
117600            MOVE 'VAA'              TO     HF-ANF-LISTNR-UGB      WTGSDR20
117700         END-EVALUATE                                             WTGSDR20
117800                                                                  WTGSDR20
117900       WHEN    'AUS07'            ALSO     HF-ERSTER-AUS07-J      WTGSDR20
118000         SET    HF-ERSTER-AUS07-N   TO     TRUE                   WTGSDR20
118100         SET    HF-HEADER-J         TO     TRUE                   WTGSDR20
118200         SET    ANF-INST-PSK        TO     TRUE                   WTGSDR20
118300         SET    ANF-BANN-NO         TO     TRUE                   WTGSDR20
118400         SET    ANF-BARC-NO         TO     TRUE                   WTGSDR20
118500         EVALUATE UEBERGEORDNETERBEL                              WTGSDR20
118600           WHEN  'EAUF'                                           WTGSDR20
118700            MOVE 'EAU'              TO     HF-ANF-LISTNR-UGB      WTGSDR20
118800           WHEN  'ADAT'                                           WTGSDR20
118900            MOVE 'ADA'              TO     HF-ANF-LISTNR-UGB      WTGSDR20
119000           WHEN  'VAAB'                                           WTGSDR20
119100           WHEN  'VAAU'                                           WTGSDR20
119200            MOVE 'VAA'              TO     HF-ANF-LISTNR-UGB      WTGSDR20
119300         END-EVALUATE                                             WTGSDR20
119400                                                                  WTGSDR20
119500       WHEN    'AUS08'            ALSO     HF-ERSTER-AUS08-J      WTGSDR20
119600         SET    HF-ERSTER-AUS08-N   TO     TRUE                   WTGSDR20
119700         SET    HF-HEADER-J         TO     TRUE                   WTGSDR20
119800         SET    ANF-INST-EASY       TO     TRUE                   WTGSDR20
119900         SET    ANF-BANN-NO         TO     TRUE                   WTGSDR20
120000         SET    ANF-BARC-NO         TO     TRUE                   WTGSDR20
120100         EVALUATE UEBERGEORDNETERBEL                              WTGSDR20
120200           WHEN  'EAUF'                                           WTGSDR20
120300            MOVE 'EAU'              TO     HF-ANF-LISTNR-UGB      WTGSDR20
120400           WHEN  'ADAT'                                           WTGSDR20
120500            MOVE 'ADA'              TO     HF-ANF-LISTNR-UGB      WTGSDR20
120600           WHEN  'VAAB'                                           WTGSDR20
120700           WHEN  'VAAU'                                           WTGSDR20
120800            MOVE 'VAA'              TO     HF-ANF-LISTNR-UGB      WTGSDR20
120900         END-EVALUATE                                             WTGSDR20
121000                                                                  WTGSDR20
121100       WHEN    'AUS09'            ALSO     HF-ERSTER-AUS09-J      WTGSDR20
121200         SET    HF-ERSTER-AUS09-N   TO     TRUE                   WTGSDR20
121300         SET    HF-HEADER-J         TO     TRUE                   WTGSDR20
121400         SET    ANF-INST-SPARD      TO     TRUE                   WTGSDR20
121500         SET    ANF-BANN-NO         TO     TRUE                   WTGSDR20
121600         SET    ANF-BARC-NO         TO     TRUE                   WTGSDR20
121700         EVALUATE UEBERGEORDNETERBEL                              WTGSDR20
121800           WHEN  'EAUF'                                           WTGSDR20
121900            MOVE 'EAU'              TO     HF-ANF-LISTNR-UGB      WTGSDR20
122000           WHEN  'ADAT'                                           WTGSDR20
122100            MOVE 'ADA'              TO     HF-ANF-LISTNR-UGB      WTGSDR20
122200           WHEN  'VAAB'                                           WTGSDR20
122300           WHEN  'VAAU'                                           WTGSDR20
122400            MOVE 'VAA'              TO     HF-ANF-LISTNR-UGB      WTGSDR20
122500         END-EVALUATE                                             WTGSDR20
122600     END-EVALUATE                                                 WTGSDR20
122700                                                                  WTGSDR20
122800     IF         HF-HEADER-J                                       WTGSDR20
122900     THEN                                                         WTGSDR20
123000       MOVE     KC-ANF-HEADER            TO     ABERXX            WTGSDR20
123100       MOVE     LENGTH OF KC-ANF-HEADER  TO     RECLNG            WTGSDR20
123200       PERFORM  WRITE-AUSXX                                       WTGSDR20
123300                                                                  WTGSDR20
123400       MOVE     KC-ANF-INST              TO     ABERXX            WTGSDR20
123500       MOVE     LENGTH OF KC-ANF-INST    TO     RECLNG            WTGSDR20
123600       PERFORM  WRITE-AUSXX                                       WTGSDR20
123700                                                                  WTGSDR20
123800       MOVE     KC-ANF-LISTNR            TO     ABERXX            WTGSDR20
123900       MOVE     LENGTH OF KC-ANF-LISTNR  TO     RECLNG            WTGSDR20
124000       PERFORM  WRITE-AUSXX                                       WTGSDR20
124100                                                                  WTGSDR20
124200       IF   (UEBERGEORDNETERBEL      =  'EAUF'                    WTGSDR20
124300       OR    UEBERGEORDNETERBEL      =  'ADAT')                   WTGSDR20
124400       AND   HF-AUSXX            NOT =  'AUS01'                   WTGSDR20
124500       THEN                                                       WTGSDR20
124600         MOVE     KC-ANF-BANN              TO     ABERXX          WTGSDR20
124700         MOVE     LENGTH OF KC-ANF-BANN    TO     RECLNG          WTGSDR20
124800         PERFORM  WRITE-AUSXX                                     WTGSDR20
124900                                                                  WTGSDR20
125000         MOVE     KC-ANF-BARC              TO     ABERXX          WTGSDR20
125100         MOVE     LENGTH OF KC-ANF-BARC    TO     RECLNG          WTGSDR20
125200         PERFORM  WRITE-AUSXX                                     WTGSDR20
125300       END-IF                                                     WTGSDR20
125400                                                                  WTGSDR20
125500       PERFORM  ERMITTELN-DRUCKER                                 WTGSDR20
125600                                                                  WTGSDR20
125700       MOVE     KC-ANF-PRINTER           TO     ABERXX            WTGSDR20
125800       MOVE     LENGTH OF KC-ANF-PRINTER TO     RECLNG            WTGSDR20
125900       PERFORM  WRITE-AUSXX                                       WTGSDR20
126000                                                                  WTGSDR20
126100       MOVE     KC-ANF-PROG              TO     ABERXX            WTGSDR20
126200       MOVE     LENGTH OF KC-ANF-PROG    TO     RECLNG            WTGSDR20
126300       PERFORM  WRITE-AUSXX                                       WTGSDR20
126400                                                                  WTGSDR20
126500       MOVE     KC-ANF-JOBTYP            TO     ABERXX            WTGSDR20
126600       MOVE     LENGTH OF KC-ANF-JOBTYP  TO     RECLNG            WTGSDR20
126700       PERFORM  WRITE-AUSXX                                       WTGSDR20
126800                                                                  WTGSDR20
126900       MOVE     KC-ANF-TAIL              TO     ABERXX            WTGSDR20
127000       MOVE     LENGTH OF KC-ANF-TAIL    TO     RECLNG            WTGSDR20
127100       PERFORM  WRITE-AUSXX                                       WTGSDR20
127200     END-IF                                                       WTGSDR20
127300                                                                  WTGSDR20
127400     .                                                            WTGSDR20
127500                                                                  WTGSDR20
127600 BEFUELLEN-HEADER-END.                                            WTGSDR20
127700     EXIT.                                                        WTGSDR20
127800     EJECT                                                        WTGSDR20
127900*                                                                 WTGSDR20
128000***      B E F Ü L L E N   GRUPPENWECHSEL PORTOGRUPPE             WTGSDR20
128100*                                                                 WTGSDR20
128200     SKIP2                                                        WTGSDR20
128300 BEFUELLEN-GRUWE-PORTO                                            WTGSDR20
128400     SECTION.                                                     WTGSDR20
128500                                                                  WTGSDR20
128600     SET         HF-PORTO-N          TO     TRUE                  WTGSDR20
128700                                                                  WTGSDR20
128800     EVALUATE    HF-AUSXX                                         WTGSDR20
128900       WHEN     'AUS02'                                           WTGSDR20
129000         IF      HF-PORTO-02     NOT =      STRUKTURNUMMER        WTGSDR20
129100         THEN                                                     WTGSDR20
129200           SET   HF-PORTO-J          TO     TRUE                  WTGSDR20
129300           MOVE  STRUKTURNUMMER      TO     HF-PORTO-02           WTGSDR20
129400         END-IF                                                   WTGSDR20
129500                                                                  WTGSDR20
129600       WHEN     'AUS03'                                           WTGSDR20
129700         IF      HF-PORTO-03     NOT =      STRUKTURNUMMER        WTGSDR20
129800         THEN                                                     WTGSDR20
129900           SET   HF-PORTO-J          TO     TRUE                  WTGSDR20
130000           MOVE  STRUKTURNUMMER      TO     HF-PORTO-03           WTGSDR20
130100         END-IF                                                   WTGSDR20
130200                                                                  WTGSDR20
130300       WHEN     'AUS04'                                           WTGSDR20
130400         IF      HF-PORTO-04     NOT =      STRUKTURNUMMER        WTGSDR20
130500         THEN                                                     WTGSDR20
130600           SET   HF-PORTO-J          TO     TRUE                  WTGSDR20
130700           MOVE  STRUKTURNUMMER      TO     HF-PORTO-04           WTGSDR20
130800         END-IF                                                   WTGSDR20
130900                                                                  WTGSDR20
131000       WHEN     'AUS05'                                           WTGSDR20
131100         IF      HF-PORTO-05     NOT =      STRUKTURNUMMER        WTGSDR20
131200         THEN                                                     WTGSDR20
131300           SET   HF-PORTO-J          TO     TRUE                  WTGSDR20
131400           MOVE  STRUKTURNUMMER      TO     HF-PORTO-05           WTGSDR20
131500         END-IF                                                   WTGSDR20
131600     END-EVALUATE                                                 WTGSDR20
131700                                                                  WTGSDR20
131800     IF          HF-PORTO-J                                       WTGSDR20
131900     THEN                                                         WTGSDR20
132000       MOVE      KC-TRE1-HEADER           TO     ABERXX           WTGSDR20
132100       MOVE      LENGTH OF KC-TRE1-HEADER TO     RECLNG           WTGSDR20
132200       PERFORM   WRITE-AUSXX                                      WTGSDR20
132300                                                                  WTGSDR20
132400       SET       TRE-COM0-LEER            TO     TRUE             WTGSDR20
132500       MOVE      KC-TRE-COM0              TO     ABERXX           WTGSDR20
132600       MOVE      LENGTH OF KC-TRE-COM0    TO     RECLNG           WTGSDR20
132700       PERFORM   WRITE-AUSXX                                      WTGSDR20
132800                                                                  WTGSDR20
132900       SET       TRE-COM0-GR              TO     TRUE             WTGSDR20
133000       MOVE      KC-TRE-COM0              TO     ABERXX           WTGSDR20
133100       MOVE      LENGTH OF KC-TRE-COM0    TO     RECLNG           WTGSDR20
133200       PERFORM   WRITE-AUSXX                                      WTGSDR20
133300                                                                  WTGSDR20
133400       SET       TRE-COM0-LEER            TO     TRUE             WTGSDR20
133500       MOVE      KC-TRE-COM0              TO     ABERXX           WTGSDR20
133600       MOVE      LENGTH OF KC-TRE-COM0    TO     RECLNG           WTGSDR20
133700       PERFORM   WRITE-AUSXX                                      WTGSDR20
133800       PERFORM   WRITE-AUSXX                                      WTGSDR20
133900                                                                  WTGSDR20
134000       EVALUATE  STRUKTURNUMMER                                   WTGSDR20
134100         WHEN    01                                               WTGSDR20
134200           MOVE 'ERR'                TO     HF-TRE-PORTOGRU       WTGSDR20
134300         WHEN    02                                               WTGSDR20
134400           MOVE 'KST'                TO     HF-TRE-PORTOGRU       WTGSDR20
134500         WHEN    03                                               WTGSDR20
134600           MOVE 'NKV'                TO     HF-TRE-PORTOGRU       WTGSDR20
134700         WHEN    04                                               WTGSDR20
134800           MOVE 'PST'                TO     HF-TRE-PORTOGRU       WTGSDR20
134900         WHEN    05                                               WTGSDR20
135000           MOVE 'EUR'                TO     HF-TRE-PORTOGRU       WTGSDR20
135100         WHEN    06                                               WTGSDR20
135200           MOVE 'UPT'                TO     HF-TRE-PORTOGRU       WTGSDR20
135300         WHEN    07                                               WTGSDR20
135400           MOVE 'SON'                TO     HF-TRE-PORTOGRU       WTGSDR20
135500         WHEN    08                                               WTGSDR20
135600           MOVE 'EXP'                TO     HF-TRE-PORTOGRU       WTGSDR20
135700         WHEN    09                                               WTGSDR20
135800           MOVE 'KGL'                TO     HF-TRE-PORTOGRU       WTGSDR20
135900         WHEN    10                                               WTGSDR20
136000           MOVE 'NGK'                TO     HF-TRE-PORTOGRU       WTGSDR20
136100       END-EVALUATE                                               WTGSDR20
136200                                                                  WTGSDR20
136300       MOVE      KC-TRE-PORTOGRU            TO     ABERXX         WTGSDR20
136400       MOVE      LENGTH OF KC-TRE-PORTOGRU  TO     RECLNG         WTGSDR20
136500       PERFORM   WRITE-AUSXX                                      WTGSDR20
136600                                                                  WTGSDR20
136700       MOVE      KC-TRE1-TAIL               TO     ABERXX         WTGSDR20
136800       MOVE      LENGTH OF KC-TRE1-TAIL     TO     RECLNG         WTGSDR20
136900       PERFORM   WRITE-AUSXX                                      WTGSDR20
137000                                                                  WTGSDR20
137100     END-IF                                                       WTGSDR20
137200                                                                  WTGSDR20
137300     .                                                            WTGSDR20
137400                                                                  WTGSDR20
137500 BEFUELLEN-GRUWE-PORTO-END.                                       WTGSDR20
137600     EXIT.                                                        WTGSDR20
137700     EJECT                                                        WTGSDR20
137800*                                                                 WTGSDR20
137900***      AUSGEBEN ENDE-ZEILE                                      WTGSDR20
138000*                                                                 WTGSDR20
138100     SKIP2                                                        WTGSDR20
138200 AUSGEBEN-ENDE                                                    WTGSDR20
138300     SECTION.                                                     WTGSDR20
138400                                                                  WTGSDR20
138500     MOVE       KC-END-TAIL             TO   ABERXX               WTGSDR20
138600     MOVE       LENGTH OF KC-TRE1-TAIL  TO   RECLNG               WTGSDR20
138700                                                                  WTGSDR20
138800     IF         HF-ERSTER-AUS01-N                                 WTGSDR20
138900     THEN                                                         WTGSDR20
139000       MOVE    'AUS01'                  TO   HF-AUSXX             WTGSDR20
139100       PERFORM  WRITE-AUSXX                                       WTGSDR20
139200     END-IF                                                       WTGSDR20
139300                                                                  WTGSDR20
139400     IF         HF-ERSTER-AUS02-N                                 WTGSDR20
139500     THEN                                                         WTGSDR20
139600       MOVE    'AUS02'                  TO   HF-AUSXX             WTGSDR20
139700       PERFORM  WRITE-AUSXX                                       WTGSDR20
139800     END-IF                                                       WTGSDR20
139900                                                                  WTGSDR20
140000     IF         HF-ERSTER-AUS03-N                                 WTGSDR20
140100     THEN                                                         WTGSDR20
140200       MOVE    'AUS03'                  TO   HF-AUSXX             WTGSDR20
140300       PERFORM  WRITE-AUSXX                                       WTGSDR20
140400     END-IF                                                       WTGSDR20
140500                                                                  WTGSDR20
140600     IF         HF-ERSTER-AUS04-N                                 WTGSDR20
140700     THEN                                                         WTGSDR20
140800       MOVE    'AUS04'                  TO   HF-AUSXX             WTGSDR20
140900       PERFORM  WRITE-AUSXX                                       WTGSDR20
141000     END-IF                                                       WTGSDR20
141100                                                                  WTGSDR20
141200     IF         HF-ERSTER-AUS05-N                                 WTGSDR20
141300     THEN                                                         WTGSDR20
141400       MOVE    'AUS05'                  TO   HF-AUSXX             WTGSDR20
141500       PERFORM  WRITE-AUSXX                                       WTGSDR20
141600     END-IF                                                       WTGSDR20
141700                                                                  WTGSDR20
141800     IF         HF-ERSTER-AUS06-N                                 WTGSDR20
141900     THEN                                                         WTGSDR20
142000       MOVE    'AUS06'                  TO   HF-AUSXX             WTGSDR20
142100       PERFORM  WRITE-AUSXX                                       WTGSDR20
142200     END-IF                                                       WTGSDR20
142300                                                                  WTGSDR20
142400     IF         HF-ERSTER-AUS07-N                                 WTGSDR20
142500     THEN                                                         WTGSDR20
142600       MOVE    'AUS07'                  TO   HF-AUSXX             WTGSDR20
142700       PERFORM  WRITE-AUSXX                                       WTGSDR20
142800     END-IF                                                       WTGSDR20
142900                                                                  WTGSDR20
143000     IF         HF-ERSTER-AUS08-N                                 WTGSDR20
143100     THEN                                                         WTGSDR20
143200       MOVE    'AUS08'                  TO   HF-AUSXX             WTGSDR20
143300       PERFORM  WRITE-AUSXX                                       WTGSDR20
143400     END-IF                                                       WTGSDR20
143500                                                                  WTGSDR20
143600     IF         HF-ERSTER-AUS09-N                                 WTGSDR20
143700     THEN                                                         WTGSDR20
143800       MOVE    'AUS09'                  TO   HF-AUSXX             WTGSDR20
143900       PERFORM  WRITE-AUSXX                                       WTGSDR20
144000     END-IF                                                       WTGSDR20
144100                                                                  WTGSDR20
144200     .                                                            WTGSDR20
144300                                                                  WTGSDR20
144400 AUSGEBEN-ENDE-END.                                               WTGSDR20
144500     EXIT.                                                        WTGSDR20
144600     EJECT                                                        WTGSDR20
144700*                                                                 WTGSDR20
144800***      E R M I T T E L N - D R U C K E R                        WTGSDR20
144900*                                                                 WTGSDR20
145000     SKIP2                                                        WTGSDR20
145100 ERMITTELN-DRUCKER                                                WTGSDR20
145200     SECTION.                                                     WTGSDR20
145300                                                                  WTGSDR20
145400     IF         DRUCK-AUS-BATCH                                   WTGSDR20
145500     THEN                                                         WTGSDR20
145600       MOVE     HF-DRUCKER            TO     HF-ANF-PRINTERNAME   WTGSDR20
145700     ELSE                                                         WTGSDR20
145800       PERFORM  SELECT-DRUCKER                                    WTGSDR20
145900       MOVE     DRUCKER OF WGP4DRUS   TO     HF-ANF-PRINTERNAME   WTGSDR20
146000     END-IF                                                       WTGSDR20
146100                                                                  WTGSDR20
146200                                                                  WTGSDR20
146300     .                                                            WTGSDR20
146400                                                                  WTGSDR20
146500 ERMITTELN-DRUCKER-END.                                           WTGSDR20
146600     EXIT.                                                        WTGSDR20
146700     EJECT                                                        WTGSDR20
146800*                                                                 WTGSDR20
146900***      B E F Ü L L E N   D A T E N                              WTGSDR20
147000*                                                                 WTGSDR20
147100     SKIP2                                                        WTGSDR20
147200 BEFUELLEN-ABERXX                                                 WTGSDR20
147300     SECTION.                                                     WTGSDR20
147400                                                                  WTGSDR20
147500     MOVE     SPACES                TO     ABERXX                 WTGSDR20
147600                                                                  WTGSDR20
147700     MOVE     DETAILDAT-TEXT(1:DETAILDAT-LEN)                     WTGSDR20
147800                                    TO     ABERXX                 WTGSDR20
147900     MOVE     DETAILDAT-LEN         TO     RECLNG                 WTGSDR20
148000                                                                  WTGSDR20
148100     .                                                            WTGSDR20
148200                                                                  WTGSDR20
148300 BEFUELLEN-ABERXX-END.                                            WTGSDR20
148400     EXIT.                                                        WTGSDR20
148500     EJECT                                                        WTGSDR20
148600*                                                                 WTGSDR20
148700***      A U S G E B E N   A B E R 0 1                            WTGSDR20
148800*                                                                 WTGSDR20
148900     SKIP2                                                        WTGSDR20
149000 AUSGEBEN-ABERXX                                                  WTGSDR20
149100     SECTION.                                                     WTGSDR20
149200                                                                  WTGSDR20
149300     PERFORM  WRITE-AUSXX                                         WTGSDR20
149400                                                                  WTGSDR20
149500     .                                                            WTGSDR20
149600                                                                  WTGSDR20
149700 AUSGEBEN-ABERXX-END.                                             WTGSDR20
149800     EXIT.                                                        WTGSDR20
149900     EJECT                                                        WTGSDR20
150000*                                                                 WTGSDR20
150100***      TABELLE BELEGUNTERDRÜCKUNGEN AUFBAUEN                    WTGSDR20
150200*                                                                 WTGSDR20
150300     SKIP2                                                        WTGSDR20
150400 AUFBAUEN-BEUN-TAB                                                WTGSDR20
150500     SECTION.                                                     WTGSDR20
150600                                                                  WTGSDR20
150700     PERFORM      OPEN-CUR-BEUN                                   WTGSDR20
150800                                                                  WTGSDR20
150900     PERFORM      FETCH-CUR-BEUN                                  WTGSDR20
151000                                                                  WTGSDR20
151100     IF           SQLCODE           =   ZERO                      WTGSDR20
151200     THEN                                                         WTGSDR20
151300       MOVE       STDA-KEY OF WGM4STDA  TO  STDA-KEY-ALT          WTGSDR20
151400     END-IF                                                       WTGSDR20
151500                                                                  WTGSDR20
151600     PERFORM      WITH TEST BEFORE                                WTGSDR20
151700     UNTIL        SQLCODE           =  +100                       WTGSDR20
151800                                                                  WTGSDR20
151900       EVALUATE   STDA-ANAME OF WGM4STDA                          WTGSDR20
152000         WHEN    'NAME'                                           WTGSDR20
152100           MOVE   STDA-VALUE OF WGM4STDA  TO  ZTBUNAME            WTGSDR20
152200         WHEN    'GESCHAEFTSFALL'                                 WTGSDR20
152300           MOVE   STDA-VALUE OF WGM4STDA  TO  ZTBUGESCHFALL       WTGSDR20
152400         WHEN    'GESCHAEFTSART'                                  WTGSDR20
152500           MOVE   STDA-VALUE OF WGM4STDA  TO  ZTBUGESCHART        WTGSDR20
152600         WHEN    'ISIN'                                           WTGSDR20
152700           MOVE   STDA-VALUE OF WGM4STDA  TO  ZTBUISIN            WTGSDR20
152800         WHEN    'MANDANT'                                        WTGSDR20
152900           MOVE   STDA-VALUE OF WGM4STDA  TO  ZTBUMAND            WTGSDR20
153000         WHEN    'BETRAG_VON'                                     WTGSDR20
153100           IF     STDA-VALUE OF WGM4STDA  =   SPACES              WTGSDR20
153200           THEN                                                   WTGSDR20
153300             MOVE -1,0E+20                TO  ZTBUBETRAGVON       WTGSDR20
153400           ELSE                                                   WTGSDR20
153500             MOVE STDA-VALUE OF WGM4STDA  TO  HF-01               WTGSDR20
153600             PERFORM    AUFRUF-DCNUMFLT                           WTGSDR20
153700             MOVE RF-01                   TO  ZTBUBETRAGVON       WTGSDR20
153800           END-IF                                                 WTGSDR20
153900         WHEN    'BETRAG_BIS'                                     WTGSDR20
154000           IF     STDA-VALUE OF WGM4STDA  =   SPACES              WTGSDR20
154100           THEN                                                   WTGSDR20
154200             MOVE +1,0E+20                TO  ZTBUBETRAGBIS       WTGSDR20
154300           ELSE                                                   WTGSDR20
154400             MOVE STDA-VALUE OF WGM4STDA  TO  HF-01               WTGSDR20
154500             PERFORM    AUFRUF-DCNUMFLT                           WTGSDR20
154600             MOVE RF-01                   TO  ZTBUBETRAGBIS       WTGSDR20
154700           END-IF                                                 WTGSDR20
154800         WHEN    'OE'                                             WTGSDR20
154900           MOVE   STDA-VALUE OF WGM4STDA  TO  ZTBUOE              WTGSDR20
155000         WHEN    'DEPOTNUMMER'                                    WTGSDR20
155100           IF     STDA-VALUE OF WGM4STDA  =   SPACES              WTGSDR20
155200           THEN                                                   WTGSDR20
155300             MOVE ZERO                    TO  ZTBUDEPOTNR         WTGSDR20
155400           ELSE                                                   WTGSDR20
155500             MOVE STDA-VALUE OF WGM4STDA  TO  ZTBUDEPOTNR         WTGSDR20
155600           END-IF                                                 WTGSDR20
155700         WHEN    'KONTONUMMER'                                    WTGSDR20
155800           IF     STDA-VALUE OF WGM4STDA  =   SPACES              WTGSDR20
155900           THEN                                                   WTGSDR20
156000             MOVE ZERO                    TO  ZTBUKONTONR         WTGSDR20
156100           ELSE                                                   WTGSDR20
156200             MOVE STDA-VALUE OF WGM4STDA  TO  ZTBUKONTONR         WTGSDR20
156300           END-IF                                                 WTGSDR20
156400         WHEN    'VERWAHRART'                                     WTGSDR20
156500           MOVE   STDA-VALUE OF WGM4STDA  TO  ZTBUVERWAHRART      WTGSDR20
156600         WHEN    'KURS'                                           WTGSDR20
156700           IF     STDA-VALUE OF WGM4STDA  =   SPACES              WTGSDR20
156800           THEN                                                   WTGSDR20
156900             MOVE -1,0E+20                TO  ZTBUKURS            WTGSDR20
157000           ELSE                                                   WTGSDR20
157100             MOVE STDA-VALUE OF WGM4STDA  TO  HF-01               WTGSDR20
157200             PERFORM    AUFRUF-DCNUMFLT                           WTGSDR20
157300             MOVE RF-01                   TO  ZTBUKURS            WTGSDR20
157400           END-IF                                                 WTGSDR20
157500         WHEN    'GILT_VON'                                       WTGSDR20
157600           MOVE   STDA-VALUE OF WGM4STDA  TO  ZTBUGILTVON         WTGSDR20
157700         WHEN    'GILT_BIS'                                       WTGSDR20
157800           MOVE   STDA-VALUE OF WGM4STDA  TO  ZTBUGILTBIS         WTGSDR20
157900         WHEN     OTHER                                           WTGSDR20
158000           CONTINUE                                               WTGSDR20
158100       END-EVALUATE                                               WTGSDR20
158200                                                                  WTGSDR20
158300       PERFORM    FETCH-CUR-BEUN                                  WTGSDR20
158400                                                                  WTGSDR20
158500       IF         STDA-KEY OF WGM4STDA     NOT=  STDA-KEY-ALT     WTGSDR20
158600       OR         SQLCODE                  =    +100              WTGSDR20
158700       THEN                                                       WTGSDR20
158800         IF      (ZTBUGILTVON              <=    DT-TS-DATUM      WTGSDR20
158900         OR       ZTBUGILTVON              =     SPACES)          WTGSDR20
159000         AND     (ZTBUGILTBIS              >=    DT-TS-DATUM      WTGSDR20
159100         OR       ZTBUGILTBIS              =     SPACES)          WTGSDR20
159200         THEN                                                     WTGSDR20
159300           ADD    1                        TO    TBU-ANZ          WTGSDR20
159400           MOVE   TAB-BU-ZWI               TO    TAB-BU(TBU-ANZ)  WTGSDR20
159500         END-IF                                                   WTGSDR20
159600         MOVE     STDA-KEY OF WGM4STDA     TO    STDA-KEY-ALT     WTGSDR20
159700         INITIALIZE  TAB-BU-ZWI                                   WTGSDR20
159800       END-IF                                                     WTGSDR20
159900                                                                  WTGSDR20
160000     END-PERFORM                                                  WTGSDR20
160100                                                                  WTGSDR20
160200     PERFORM      CLOSE-CUR-BEUN                                  WTGSDR20
160300                                                                  WTGSDR20
160400     .                                                            WTGSDR20
160500                                                                  WTGSDR20
160600 AUFBAUEN-BEUN-TAB-END.                                           WTGSDR20
160700     EXIT.                                                        WTGSDR20
160800     EJECT                                                        WTGSDR20
160900                                                                  WTGSDR20
161000*                                                                 WTGSDR20
161100***      TABELLE BELEGUNTERDRÜCKUNGEN AUSNAHMEN AUFBAUEN          WTGSDR20
161200*                                                                 WTGSDR20
161300     SKIP2                                                        WTGSDR20
161400 AUFBAUEN-BEUN-AUSN-TAB                                           WTGSDR20
161500     SECTION.                                                     WTGSDR20
161600                                                                  WTGSDR20
161700     PERFORM      OPEN-CUR-BEUN-AUSN                              WTGSDR20
161800                                                                  WTGSDR20
161900     MOVE         ZERO                TO  TBUA-ANZ                WTGSDR20
162000                                                                  WTGSDR20
162100     PERFORM      FETCH-CUR-BEUN-AUSN                             WTGSDR20
162200                                                                  WTGSDR20
162300     PERFORM      WITH TEST BEFORE                                WTGSDR20
162400     UNTIL        SQLCODE             =  +100                     WTGSDR20
162500                                                                  WTGSDR20
162600       ADD        1                   TO  TBUA-ANZ                WTGSDR20
162700                                                                  WTGSDR20
162800       MOVE       HF-GESCHAEFTSFALL   TO  TBUAGESCHFALL (TBUA-ANZ)WTGSDR20
162900                                                                  WTGSDR20
163000       MOVE       HF-OE               TO  TBUAOE        (TBUA-ANZ)WTGSDR20
163100                                                                  WTGSDR20
163200       MOVE       HF-DEPOTNUMMER      TO  HF-01                   WTGSDR20
163300       PERFORM    AUFRUF-DCNUMFLT                                 WTGSDR20
163400       MOVE       RF-01               TO  TBUADEPOTNR   (TBUA-ANZ)WTGSDR20
163500                                                                  WTGSDR20
163600       PERFORM    FETCH-CUR-BEUN-AUSN                             WTGSDR20
163700                                                                  WTGSDR20
163800     END-PERFORM                                                  WTGSDR20
163900                                                                  WTGSDR20
164000     PERFORM      CLOSE-CUR-BEUN-AUSN                             WTGSDR20
164100                                                                  WTGSDR20
164200     .                                                            WTGSDR20
164300                                                                  WTGSDR20
164400 AUFBAUEN-BEUN-AUSN-TAB-END.                                      WTGSDR20
164500     EXIT.                                                        WTGSDR20
164600     EJECT                                                        WTGSDR20
164700                                                                  WTGSDR20
164800*                                                                 WTGSDR20
164900***  PRÜFEN BELEGUNTERDRÜCKUNG                                    WTGSDR20
165000*                                                                 WTGSDR20
165100 PRUEFEN-BEUN                                                     WTGSDR20
165200     SECTION.                                                     WTGSDR20
165300                                                                  WTGSDR20
165400     MOVE        UEBERGEORDNETERBEL  TO HF-UEBERGEORDNETERBEL     WTGSDR20
165500     INITIALIZE  WGP4BEUN                                         WTGSDR20
165600     IF          WGP4BEUN-J                                       WTGSDR20
165700     THEN                                                         WTGSDR20
165800       PERFORM   SELECT-BEUN                                      WTGSDR20
165900     ELSE                                                         WTGSDR20
166000       MOVE      ZERO                TO SQLCODE                   WTGSDR20
166100     END-IF                                                       WTGSDR20
166200                                                                  WTGSDR20
166300     IF          SQLCODE             =  ZERO                      WTGSDR20
166400     THEN                                                         WTGSDR20
166500       SET       BEUN-N              TO TRUE                      WTGSDR20
166600       MOVE      HF-BEUN             TO HF-BEUN-X                 WTGSDR20
166700                                                                  WTGSDR20
166800       SET       TBU-I               TO 1                         WTGSDR20
166900       PERFORM   WITH TEST BEFORE                                 WTGSDR20
167000       UNTIL     TBU-I               >  TBU-ANZ                   WTGSDR20
167100       OR        BEUN-J                                           WTGSDR20
167200         EVALUATE  UEBERGEORDNETERBEL                             WTGSDR20
167300           WHEN   'HINT'                                          WTGSDR20
167400             SET   BEUN-HINT         TO TRUE                      WTGSDR20
167500           WHEN   'EAUF'                                          WTGSDR20
167600             SET   BEUN-EAUF         TO TRUE                      WTGSDR20
167700           WHEN   'ADAT'                                          WTGSDR20
167800             SET   BEUN-ADAT         TO TRUE                      WTGSDR20
167900           WHEN   'VAAB'                                          WTGSDR20
168000             SET   BEUN-VAAB         TO TRUE                      WTGSDR20
168100           WHEN    OTHER                                          WTGSDR20
168200*            ES WIRD KEINE PRÜFUNG DURCHGEFÜHRT                   WTGSDR20
168300             SET   BEUN-J            TO TRUE                      WTGSDR20
168400         END-EVALUATE                                             WTGSDR20
168500         MOVE    HF-BEUN             TO HF-BEUN-X                 WTGSDR20
168600         IF      TBUGESCHFALL(TBU-I) =  HF-UEBERGEORDNETERBEL     WTGSDR20
168700         OR      TBUGESCHFALL(TBU-I) =  BELEGTYP OF WGP4INFO      WTGSDR20
168800         THEN                                                     WTGSDR20
168900           SET     BEUN-FALL-J       TO TRUE                      WTGSDR20
169000           PERFORM PRUEFEN-BEUN-KRITERIEN                         WTGSDR20
169100         END-IF                                                   WTGSDR20
169200         SET     TBU-I               UP BY 1                      WTGSDR20
169300       END-PERFORM                                                WTGSDR20
169400     END-IF                                                       WTGSDR20
169500                                                                  WTGSDR20
169600     .                                                            WTGSDR20
169700                                                                  WTGSDR20
169800 PRUEFEN-BEUN-END.                                                WTGSDR20
169900     EXIT.                                                        WTGSDR20
170000     EJECT                                                        WTGSDR20
170100*                                                                 WTGSDR20
170200***  PRÜFEN BELEGUNTERDRÜCKUNG  EINZELNE KRITERIEN                WTGSDR20
170300*                                                                 WTGSDR20
170400 PRUEFEN-BEUN-KRITERIEN                                           WTGSDR20
170500     SECTION.                                                     WTGSDR20
170600                                                                  WTGSDR20
170700     IF    (TBUGESCHART  (TBU-I)  = GESCHAEFTSART OF WGP4BEUN     WTGSDR20
170800     OR     TBUGESCHART  (TBU-I)  = SPACES)                       WTGSDR20
170900     AND    BEUN-ART-N                                            WTGSDR20
171000     THEN                                                         WTGSDR20
171100       SET  BEUN-ART-J                TO TRUE                     WTGSDR20
171200     END-IF                                                       WTGSDR20
171300                                                                  WTGSDR20
171400     IF    (TBUISIN      (TBU-I)  = ISIN          OF WGP4BEUN     WTGSDR20
171500     OR     TBUISIN      (TBU-I)  = SPACES)                       WTGSDR20
171600     AND    BEUN-ISIN-N                                           WTGSDR20
171700     THEN                                                         WTGSDR20
171800       SET  BEUN-ISIN-J               TO TRUE                     WTGSDR20
171900     END-IF                                                       WTGSDR20
172000                                                                  WTGSDR20
172100     IF    (TBUMAND      (TBU-I)  = MAND-ID       OF WGP4INFO     WTGSDR20
172200     OR     TBUMAND      (TBU-I)  = SPACES)                       WTGSDR20
172300     AND    BEUN-MAND-N                                           WTGSDR20
172400     THEN                                                         WTGSDR20
172500       SET  BEUN-MAND-J               TO TRUE                     WTGSDR20
172600     END-IF                                                       WTGSDR20
172700                                                                  WTGSDR20
172800     IF    (BETRAG OF WGP4BEUN  >= TBUBETRAGVON(TBU-I)            WTGSDR20
172900     AND    BETRAG OF WGP4BEUN  <= TBUBETRAGBIS(TBU-I))           WTGSDR20
173000     AND    BEUN-BETRAG-N                                         WTGSDR20
173100     THEN                                                         WTGSDR20
173200       SET  BEUN-BETRAG-J             TO TRUE                     WTGSDR20
173300     END-IF                                                       WTGSDR20
173400                                                                  WTGSDR20
173500     IF    (TBUOE        (TBU-I)  = OE            OF WGP4BEUN     WTGSDR20
173600     OR     TBUOE        (TBU-I)  = SPACES)                       WTGSDR20
173700     AND    BEUN-OE-N                                             WTGSDR20
173800     THEN                                                         WTGSDR20
173900       SET  BEUN-OE-J                 TO TRUE                     WTGSDR20
174000     END-IF                                                       WTGSDR20
174100                                                                  WTGSDR20
174200     IF    (TBUDEPOTNR   (TBU-I)  = DEPOTNR       OF WGP4BEUN     WTGSDR20
174300     OR     TBUDEPOTNR   (TBU-I)  = ZERO)                         WTGSDR20
174400     AND    BEUN-DNR-N                                            WTGSDR20
174500     THEN                                                         WTGSDR20
174600       SET  BEUN-DNR-J                TO TRUE                     WTGSDR20
174700     END-IF                                                       WTGSDR20
174800                                                                  WTGSDR20
174900     IF    (TBUKONTONR   (TBU-I)  = KONTONR       OF WGP4BEUN     WTGSDR20
175000     OR     TBUKONTONR   (TBU-I)  = ZERO)                         WTGSDR20
175100     AND    BEUN-KNR-N                                            WTGSDR20
175200     THEN                                                         WTGSDR20
175300       SET  BEUN-KNR-J                TO TRUE                     WTGSDR20
175400     END-IF                                                       WTGSDR20
175500                                                                  WTGSDR20
175600     IF    (TBUVERWAHRART(TBU-I)  = VERWAHRART    OF WGP4BEUN     WTGSDR20
175700     OR     TBUVERWAHRART(TBU-I)  = SPACES)                       WTGSDR20
175800     AND    BEUN-VERW-N                                           WTGSDR20
175900     THEN                                                         WTGSDR20
176000       SET  BEUN-VERW-J               TO TRUE                     WTGSDR20
176100     END-IF                                                       WTGSDR20
176200                                                                  WTGSDR20
176300     IF    (TBUKURS      (TBU-I)  > KURS          OF WGP4BEUN     WTGSDR20
176400     OR     TBUKURS      (TBU-I)  = -1,0E+20)                     WTGSDR20
176500     AND    BEUN-KURS-N                                           WTGSDR20
176600     THEN                                                         WTGSDR20
176700       SET  BEUN-KURS-J               TO TRUE                     WTGSDR20
176800     END-IF                                                       WTGSDR20
176900                                                                  WTGSDR20
177000     MOVE   HF-BEUN-X                 TO HF-BEUN                  WTGSDR20
177100                                                                  WTGSDR20
177200     .                                                            WTGSDR20
177300                                                                  WTGSDR20
177400 PRUEFEN-BEUN-KRITERIEN-END.                                      WTGSDR20
177500     EXIT.                                                        WTGSDR20
177600     EJECT                                                        WTGSDR20
177700*                                                                 WTGSDR20
177800***      PRÜFEN, OB EINE AUSNAHME ZUR BELEGUNTERDRÜCKUNG VORHANDENWTGSDR20
177900*                                                                 WTGSDR20
178000     SKIP2                                                        WTGSDR20
178100 PRUEFEN-BEUN-AUSN                                                WTGSDR20
178200     SECTION.                                                     WTGSDR20
178300                                                                  WTGSDR20
178400     SET        TBUA-I                TO 1                        WTGSDR20
178500     PERFORM    WITH TEST BEFORE                                  WTGSDR20
178600     UNTIL      TBUA-I                >  TBUA-ANZ                 WTGSDR20
178700                                                                  WTGSDR20
178800       IF       TBUAGESCHFALL(TBUA-I) =  UEBERGEORDNETERBEL       WTGSDR20
178900       OR       TBUAGESCHFALL(TBUA-I) =  BELEGTYP                 WTGSDR20
179000       THEN                                                       WTGSDR20
179100         SET    BEUN-FALL-N           TO TRUE                     WTGSDR20
179200       END-IF                                                     WTGSDR20
179300                                                                  WTGSDR20
179400       IF       TBUAOE       (TBUA-I) = OE           OF WGP4BEUN  WTGSDR20
179500       THEN                                                       WTGSDR20
179600         SET    BEUN-OE-N             TO TRUE                     WTGSDR20
179700       END-IF                                                     WTGSDR20
179800                                                                  WTGSDR20
179900       IF       TBUADEPOTNR  (TBUA-I) = DEPOTNR      OF WGP4BEUN  WTGSDR20
180000       THEN                                                       WTGSDR20
180100         SET    BEUN-DNR-N            TO TRUE                     WTGSDR20
180200       END-IF                                                     WTGSDR20
180300                                                                  WTGSDR20
180400       SET      TBUA-I   UP BY 1                                  WTGSDR20
180500                                                                  WTGSDR20
180600     END-PERFORM                                                  WTGSDR20
180700                                                                  WTGSDR20
180800     MOVE     HF-BEUN-X               TO HF-BEUN                  WTGSDR20
180900                                                                  WTGSDR20
181000     .                                                            WTGSDR20
181100                                                                  WTGSDR20
181200 PRUEFEN-BEUN-AUSN-END.                                           WTGSDR20
181300     EXIT.                                                        WTGSDR20
181400     EJECT                                                        WTGSDR20
181500*                                                                 WTGSDR20
181600***      DCNUMFLT - NUMERISCH FILTERN                             WTGSDR20
181700*                                                                 WTGSDR20
181800     SKIP2                                                        WTGSDR20
181900 AUFRUF-DCNUMFLT                                                  WTGSDR20
182000     SECTION.                                                     WTGSDR20
182100                                                                  WTGSDR20
182200     INITIALIZE   DNUMFLT                                         WTGSDR20
182300                                                                  WTGSDR20
182400     MOVE         HF-01             TO    NUM-UEB-FELD            WTGSDR20
182500     MOVE        'BL,.-'            TO    NUM-UEB-GTZ             WTGSDR20
182600                                                                  WTGSDR20
182700     MOVE        'DCNUMFLT'         TO    PROGRAMM                WTGSDR20
182800                                                                  WTGSDR20
182900     CALL         PROGRAMM          USING KCENV-BATCH,            WTGSDR20
183000                                          CDNUMFLT                WTGSDR20
183100                                                                  WTGSDR20
183200     COMPUTE      RF-01 = NUM-EMPF-ZAHL-P                         WTGSDR20
183300                           / (10 ** NUM-EMPF-ZAHL-ANZKOM)         WTGSDR20
183400                                                                  WTGSDR20
183500     .                                                            WTGSDR20
183600                                                                  WTGSDR20
183700 AUFRUF-DCNUMFLT-END.                                             WTGSDR20
183800     EXIT.                                                        WTGSDR20
183900     EJECT                                                        WTGSDR20
184000*                                                                 WTGSDR20
184100***      S T A N D A R D R O U T I N E N                          WTGSDR20
184200*                                                                 WTGSDR20
184300     SKIP3                                                        WTGSDR20
184400*---------------------------------------------------------------* WTGSDR20
184500*    *** ACHTUNG ***                                            * WTGSDR20
184600*    AB DIESEM ZEITPUNKT SIND NUR MEHR STANDARD-ROUTINEN ZU     * WTGSDR20
184700*    KODIEREN, DIE   K E I N E   APPLIKATIONSSPEZIFISCHE        * WTGSDR20
184800*    LOGIK ENTHALTEN DÜRFEN.                                    * WTGSDR20
184900*---------------------------------------------------------------* WTGSDR20
185000     SKIP3                                                        WTGSDR20
185100*                                                                 WTGSDR20
185200***      FIXDATEN INITIALISIEREN                                  WTGSDR20
185300*                                                                 WTGSDR20
185400     SKIP2                                                        WTGSDR20
185500 FIXDATEN-INITIALISIEREN                                          WTGSDR20
185600     SECTION.                                                     WTGSDR20
185700                                                                  WTGSDR20
185800     COPY      UJTFIXD.                                           WTGSDR20
185900     .                                                            WTGSDR20
186000                                                                  WTGSDR20
186100 END-SECTION.                                                     WTGSDR20
186200     EXIT.                                                        WTGSDR20
186300     EJECT                                                        WTGSDR20
186400*                                                                 WTGSDR20
186500***      LESEN STEUERKARTE                                        WTGSDR20
186600*                                                                 WTGSDR20
186700     SKIP2                                                        WTGSDR20
186800 READNEXT-KARTE                                                   WTGSDR20
186900     SECTION.                                                     WTGSDR20
187000                                                                  WTGSDR20
187100     INITIALIZE CDFILE00                                          WTGSDR20
187200     SET        FI00F-READ          TO     TRUE                   WTGSDR20
187300     SET        FI00SF-SEQ          TO     TRUE                   WTGSDR20
187400     MOVE      'KARTE'              TO     FI00U-DDNAME           WTGSDR20
187500                                                                  WTGSDR20
187600     MOVE      'DCFILE00'           TO     PROGRAMM               WTGSDR20
187700     CALL       PROGRAMM            USING  CDFILE00,              WTGSDR20
187800                                           KBER01                 WTGSDR20
187900                                                                  WTGSDR20
188000     MOVE       FI00RC              TO     KARTE-STATUS           WTGSDR20
188100                                                                  WTGSDR20
188200     IF         FI00RC-ABEND                                      WTGSDR20
188300     THEN                                                         WTGSDR20
188400       PERFORM  PROGRAMM-ABBRUCH                                  WTGSDR20
188500     END-IF                                                       WTGSDR20
188600                                                                  WTGSDR20
188700     .                                                            WTGSDR20
188800                                                                  WTGSDR20
188900 END-SECTION.                                                     WTGSDR20
189000     EXIT.                                                        WTGSDR20
189100     EJECT                                                        WTGSDR20
189200*                                                                 WTGSDR20
189300***      SCHREIBEN ISIS-FILE                                      WTGSDR20
189400*                                                                 WTGSDR20
189500     SKIP2                                                        WTGSDR20
189600 WRITE-AUSXX                                                      WTGSDR20
189700     SECTION.                                                     WTGSDR20
189800                                                                  WTGSDR20
189900     INITIALIZE CDFILE00                                          WTGSDR20
190000     SET        FI00F-WRITE         TO     TRUE                   WTGSDR20
190100     SET        FI00SF-SEQ          TO     TRUE                   WTGSDR20
190200     MOVE       HF-AUSXX            TO     FI00U-DDNAME           WTGSDR20
190300     MOVE       RECLNG              TO     FI00UE-RECL            WTGSDR20
190400                                                                  WTGSDR20
190500     MOVE      'DCFILE00'           TO     PROGRAMM               WTGSDR20
190600     CALL       PROGRAMM            USING  CDFILE00,              WTGSDR20
190700                                           ABERXX                 WTGSDR20
190800                                                                  WTGSDR20
190900     IF         FI00RC-ABEND                                      WTGSDR20
191000     THEN                                                         WTGSDR20
191100       PERFORM  PROGRAMM-ABBRUCH                                  WTGSDR20
191200     END-IF                                                       WTGSDR20
191300                                                                  WTGSDR20
191400     .                                                            WTGSDR20
191500                                                                  WTGSDR20
191600 WRITE-AUS01-END.                                                 WTGSDR20
191700     EXIT.                                                        WTGSDR20
191800     EJECT                                                        WTGSDR20
191900*                                                                 WTGSDR20
192000***      ERÖFFNEN DATEIEN                                         WTGSDR20
192100*                                                                 WTGSDR20
192200     SKIP2                                                        WTGSDR20
192300 OPEN-DCFILE00                                                    WTGSDR20
192400     SECTION.                                                     WTGSDR20
192500                                                                  WTGSDR20
192600     CALL        'DCPTRTAB'       USING    PARM-PTR,              WTGSDR20
192700                                           TAB-FILE-D             WTGSDR20
192800     SET          ADDRESS OF TAB-FILE-S    TO   PARM-PTR          WTGSDR20
192900                                                                  WTGSDR20
193000     COMPUTE      TAB-FILE-MAX      =      LENGTH OF TAB-FILE-D   WTGSDR20
193100                                    /      LENGTH OF TAB-FILE     WTGSDR20
193200                                                                  WTGSDR20
193300                                                                  WTGSDR20
193400     PERFORM      WITH TEST         BEFORE                        WTGSDR20
193500     VARYING      TFI-I             FROM   1  BY  1               WTGSDR20
193600     UNTIL        TFI-I             >      TAB-FILE-MAX           WTGSDR20
193700                                                                  WTGSDR20
193800       MOVE       TFI-FUNK(TFI-I)   TO     FI00FUNK               WTGSDR20
193900       MOVE       TFI-SUBF(TFI-I)   TO     FI00SUBF               WTGSDR20
194000       MOVE       TFI-SUBFO(TFI-I)  TO     FI00SUBF-OPEN          WTGSDR20
194100       MOVE       TFI-DDN(TFI-I)    TO     FI00U-DDNAME           WTGSDR20
194200       MOVE       TFI-KEYP(TFI-I)   TO     FI00U-KEYP             WTGSDR20
194300       MOVE       TFI-KEYL(TFI-I)   TO     FI00U-KEYL             WTGSDR20
194400                                                                  WTGSDR20
194500       MOVE      'DCFILE00'         TO     PROGRAMM               WTGSDR20
194600       CALL       PROGRAMM          USING  CDFILE00               WTGSDR20
194700                                                                  WTGSDR20
194800       IF         FI00RC-ABEND                                    WTGSDR20
194900       THEN                                                       WTGSDR20
195000         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR20
195100       END-IF                                                     WTGSDR20
195200                                                                  WTGSDR20
195300     END-PERFORM                                                  WTGSDR20
195400                                                                  WTGSDR20
195500     .                                                            WTGSDR20
195600                                                                  WTGSDR20
195700 OPEN-DCFILE00-END.                                               WTGSDR20
195800     EXIT.                                                        WTGSDR20
195900     EJECT                                                        WTGSDR20
196000*                                                                 WTGSDR20
196100***      SCHLIESSEN DATEIEN                                       WTGSDR20
196200*                                                                 WTGSDR20
196300     SKIP2                                                        WTGSDR20
196400 CLOSE-DCFILE00                                                   WTGSDR20
196500     SECTION.                                                     WTGSDR20
196600                                                                  WTGSDR20
196700     INITIALIZE CDFILE00                                          WTGSDR20
196800     SET        FI00F-CLOSE-ALL     TO     TRUE                   WTGSDR20
196900                                                                  WTGSDR20
197000     MOVE      'DCFILE00'           TO     PROGRAMM               WTGSDR20
197100     CALL       PROGRAMM            USING  CDFILE00               WTGSDR20
197200                                                                  WTGSDR20
197300     IF         FI00RC-ABEND                                      WTGSDR20
197400     THEN                                                         WTGSDR20
197500       PERFORM  PROGRAMM-ABBRUCH                                  WTGSDR20
197600     END-IF                                                       WTGSDR20
197700                                                                  WTGSDR20
197800     .                                                            WTGSDR20
197900                                                                  WTGSDR20
198000 CLOSE-DCFILE00-END.                                              WTGSDR20
198100     EXIT.                                                        WTGSDR20
198200     EJECT                                                        WTGSDR20
198300*                                                                 WTGSDR20
198400***      PRÜFEN REPORT-ID (GÜLTIGER TIMESTAMP?)                   WTGSDR20
198500***      DIE SET-ANWEISUNG LIEFERT SQLCODE -181 WENN              WTGSDR20
198600***      HF-REPORT-ID KEINEN GÜLTIGEN TIMESTAMP ENTHÄLT           WTGSDR20
198700*                                                                 WTGSDR20
198800     SKIP2                                                        WTGSDR20
198900 PRUEFEN-REPORT-ID                                                WTGSDR20
199000     SECTION.                                                     WTGSDR20
199100                                                                  WTGSDR20
199200     MOVE  'PR-REPORT-ID    '       TO     DB2-ZUGRIFF            WTGSDR20
199300                                                                  WTGSDR20
199400                                                                  WTGSDR20
199500     EXEC SQL                                                     WTGSDR20
199600       SET    :HF-REPORT-ID  = TIMESTAMP(:K01REPORT-ID)           WTGSDR20
199700     END-EXEC                                                     WTGSDR20
199800                                                                  WTGSDR20
199900                                                                  WTGSDR20
200000     EVALUATE     SQLCODE                                         WTGSDR20
200100       WHEN       ZERO                                            WTGSDR20
200200       WHEN      -180                                             WTGSDR20
200300       WHEN      -181                                             WTGSDR20
200400         CONTINUE                                                 WTGSDR20
200500       WHEN       OTHER                                           WTGSDR20
200600         PERFORM  MERRDB2                                         WTGSDR20
200700         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR20
200800     END-EVALUATE                                                 WTGSDR20
200900                                                                  WTGSDR20
201000     .                                                            WTGSDR20
201100                                                                  WTGSDR20
201200 PRUEFEN-REPORT-ID-END.                                           WTGSDR20
201300     EXIT.                                                        WTGSDR20
201400     EJECT                                                        WTGSDR20
201500*                                                                 WTGSDR20
201600***      DEFINIEREN CURSOR DRUCK AUS BATCH                        WTGSDR20
201700*                                                                 WTGSDR20
201800     SKIP2                                                        WTGSDR20
201900     EXEC SQL                                                     WTGSDR20
202000       DECLARE       CUR-BATCH                                    WTGSDR20
202100         CURSOR FOR                                               WTGSDR20
202200           SELECT    I.REPORT_ID                                  WTGSDR20
202300                    ,I.UEBERGEORDNETERBEL                         WTGSDR20
202400                    ,I.MAND_ID                                    WTGSDR20
202500                    ,I.USERNAME                                   WTGSDR20
202600                    ,N.STRUKTURNUMMER                             WTGSDR20
202700                    ,N.DETAILDAT                                  WTGSDR20
202800           FROM      WGP4INFO I                                   WTGSDR20
202900                    ,WGP4NDAT N                                   WTGSDR20
203000           WHERE     I.REPORT_ID          =   N.REPORT_ID         WTGSDR20
203100           AND       I.UEBERGEORDNETERBEL IN (:HF-BTYP1           WTGSDR20
203200                                             ,:HF-BTYP2           WTGSDR20
203300                                             ,:HF-BTYP3           WTGSDR20
203400                                             ,:HF-BTYP4           WTGSDR20
203500                                             ,:HF-BTYP5)          WTGSDR20
203600           AND       I.VARB_KZ            IN ('0','1')            WTGSDR20
203700           ORDER BY  N.STRUKTURNUMMER                             WTGSDR20
203800                    ,I.REPORT_ID                                  WTGSDR20
203900                    ,N.REIHENFOLGE                                WTGSDR20
204000           WITH UR                                                WTGSDR20
204100     END-EXEC.                                                    WTGSDR20
204200                                                                  WTGSDR20
204300*                                                                 WTGSDR20
204400***      ÖFFNEN CURSOR DRUCK AUS BATCH                            WTGSDR20
204500*                                                                 WTGSDR20
204600 OPEN-CUR-BATCH                                                   WTGSDR20
204700     SECTION.                                                     WTGSDR20
204800                                                                  WTGSDR20
204900     MOVE  'OP-CUR-BATCH         '       TO     DB2-ZUGRIFF       WTGSDR20
205000                                                                  WTGSDR20
205100     EXEC SQL                                                     WTGSDR20
205200       OPEN       CUR-BATCH                                       WTGSDR20
205300     END-EXEC                                                     WTGSDR20
205400                                                                  WTGSDR20
205500     EVALUATE     SQLCODE                                         WTGSDR20
205600       WHEN       ZERO                                            WTGSDR20
205700         CONTINUE                                                 WTGSDR20
205800       WHEN       OTHER                                           WTGSDR20
205900         PERFORM  MERRDB2                                         WTGSDR20
206000         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR20
206100     END-EVALUATE                                                 WTGSDR20
206200                                                                  WTGSDR20
206300     .                                                            WTGSDR20
206400                                                                  WTGSDR20
206500 OPEN-CUR-BATCH-END.                                              WTGSDR20
206600     EXIT.                                                        WTGSDR20
206700     EJECT                                                        WTGSDR20
206800*                                                                 WTGSDR20
206900***      LESEN CURSOR DRUCK AUS BATCH                             WTGSDR20
207000*                                                                 WTGSDR20
207100     SKIP2                                                        WTGSDR20
207200 FETCH-CUR-BATCH                                                  WTGSDR20
207300     SECTION.                                                     WTGSDR20
207400                                                                  WTGSDR20
207500     MOVE  'FE-CUR-BATCH         '       TO     DB2-ZUGRIFF       WTGSDR20
207600                                                                  WTGSDR20
207700                                                                  WTGSDR20
207800     EXEC SQL                                                     WTGSDR20
207900       FETCH      CUR-BATCH                                       WTGSDR20
208000         INTO    :WGP4INFO.REPORT-ID                              WTGSDR20
208100                ,:WGP4INFO.UEBERGEORDNETERBEL                     WTGSDR20
208200                ,:WGP4INFO.MAND-ID                                WTGSDR20
208300                ,:WGP4INFO.USERNAME                               WTGSDR20
208400                ,:WGP4NDAT.STRUKTURNUMMER                         WTGSDR20
208500                ,:WGP4NDAT.DETAILDAT                              WTGSDR20
208600     END-EXEC                                                     WTGSDR20
208700                                                                  WTGSDR20
208800                                                                  WTGSDR20
208900     EVALUATE     SQLCODE                                         WTGSDR20
209000       WHEN       ZERO                                            WTGSDR20
209100       WHEN      +100                                             WTGSDR20
209200         MOVE     SQLCODE           TO     HF-SQL-BATCH           WTGSDR20
209300       WHEN       OTHER                                           WTGSDR20
209400         PERFORM  MERRDB2                                         WTGSDR20
209500         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR20
209600     END-EVALUATE                                                 WTGSDR20
209700                                                                  WTGSDR20
209800     .                                                            WTGSDR20
209900                                                                  WTGSDR20
210000 FETCH-CUR-BATCH-END.                                             WTGSDR20
210100     EXIT.                                                        WTGSDR20
210200     EJECT                                                        WTGSDR20
210300*                                                                 WTGSDR20
210400***      SCHLIESSEN CURSOR DRUCK AUS BATCH                        WTGSDR20
210500*                                                                 WTGSDR20
210600     SKIP2                                                        WTGSDR20
210700 CLOSE-CUR-BATCH                                                  WTGSDR20
210800     SECTION.                                                     WTGSDR20
210900                                                                  WTGSDR20
211000     MOVE  'CL-CUR-BATCH         '       TO     DB2-ZUGRIFF       WTGSDR20
211100                                                                  WTGSDR20
211200                                                                  WTGSDR20
211300     EXEC SQL                                                     WTGSDR20
211400       CLOSE      CUR-BATCH                                       WTGSDR20
211500     END-EXEC                                                     WTGSDR20
211600                                                                  WTGSDR20
211700                                                                  WTGSDR20
211800     EVALUATE     SQLCODE                                         WTGSDR20
211900       WHEN       ZERO                                            WTGSDR20
212000         CONTINUE                                                 WTGSDR20
212100       WHEN       OTHER                                           WTGSDR20
212200         PERFORM  MERRDB2                                         WTGSDR20
212300         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR20
212400     END-EVALUATE                                                 WTGSDR20
212500                                                                  WTGSDR20
212600     .                                                            WTGSDR20
212700                                                                  WTGSDR20
212800 CLOSE-CUR-BATCH-END.                                             WTGSDR20
212900     EXIT.                                                        WTGSDR20
213000     EJECT                                                        WTGSDR20
213100*                                                                 WTGSDR20
213200***      SELECT WGP4INFO                                          WTGSDR20
213300*                                                                 WTGSDR20
213400     SKIP2                                                        WTGSDR20
213500 SELECT-INFO                                                      WTGSDR20
213600     SECTION.                                                     WTGSDR20
213700                                                                  WTGSDR20
213800     MOVE  'SEL-INFO        '       TO     DB2-ZUGRIFF            WTGSDR20
213900                                                                  WTGSDR20
214000     SKIP2                                                        WTGSDR20
214100     EXEC SQL                                                     WTGSDR20
214200           SELECT    REPORT_ID                                    WTGSDR20
214300                    ,UEBERGEORDNETERBEL                           WTGSDR20
214400                    ,MAND_ID                                      WTGSDR20
214500                    ,VARB_KZ                                      WTGSDR20
214600           INTO      :WGP4INFO.REPORT-ID                          WTGSDR20
214700                    ,:WGP4INFO.UEBERGEORDNETERBEL                 WTGSDR20
214800                    ,:WGP4INFO.MAND-ID                            WTGSDR20
214900                    ,:WGP4INFO.VARB-KZ                            WTGSDR20
215000           FROM      WGP4INFO                                     WTGSDR20
215100           WHERE     REPORT_ID   =  :HF-REPORT-ID                 WTGSDR20
215200           WITH UR                                                WTGSDR20
215300     END-EXEC                                                     WTGSDR20
215400                                                                  WTGSDR20
215500     EVALUATE     SQLCODE                                         WTGSDR20
215600       WHEN       ZERO                                            WTGSDR20
215700       WHEN      +100                                             WTGSDR20
215800         CONTINUE                                                 WTGSDR20
215900       WHEN       OTHER                                           WTGSDR20
216000         PERFORM  MERRDB2                                         WTGSDR20
216100         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR20
216200     END-EVALUATE                                                 WTGSDR20
216300                                                                  WTGSDR20
216400     .                                                            WTGSDR20
216500                                                                  WTGSDR20
216600 SELECT-INFO-END.                                                 WTGSDR20
216700     EXIT.                                                        WTGSDR20
216800     EJECT                                                        WTGSDR20
216900*                                                                 WTGSDR20
217000***      SELECT WGP4BLWE                                          WTGSDR20
217100*                                                                 WTGSDR20
217200     SKIP2                                                        WTGSDR20
217300 SELECT-BLWE                                                      WTGSDR20
217400     SECTION.                                                     WTGSDR20
217500                                                                  WTGSDR20
217600     MOVE  'SEL-BLWE        '       TO     DB2-ZUGRIFF            WTGSDR20
217700                                                                  WTGSDR20
217800     MOVE   SPACES                  TO     BLWESCHL-DNR-I         WTGSDR20
217900                                                                  WTGSDR20
218000     SKIP2                                                        WTGSDR20
218100     EXEC SQL                                                     WTGSDR20
218200           SELECT    REPORT_ID                                    WTGSDR20
218300                    ,BLWESCHL_DNR_I                               WTGSDR20
218400                    ,BLWESCHL_DNR                                 WTGSDR20
218500           INTO      :WGP4BLWE.REPORT-ID                          WTGSDR20
218600                    ,:WGP4BLWE.BLWESCHL-DNR-I                     WTGSDR20
218700                    ,:WGP4BLWE.BLWESCHL-DNR                       WTGSDR20
218800           FROM      WGP4BLWE                                     WTGSDR20
218900           WHERE     REPORT_ID   =  :WGP4INFO.REPORT-ID           WTGSDR20
219000           WITH UR                                                WTGSDR20
219100     END-EXEC                                                     WTGSDR20
219200                                                                  WTGSDR20
219300     EVALUATE     SQLCODE                                         WTGSDR20
219400       WHEN       ZERO                                            WTGSDR20
219500       WHEN      +100                                             WTGSDR20
219600         CONTINUE                                                 WTGSDR20
219700       WHEN       OTHER                                           WTGSDR20
219800         CONTINUE                                                 WTGSDR20
219900*        PERFORM  MERRDB2                                         WTGSDR20
220000*        PERFORM  PROGRAMM-ABBRUCH                                WTGSDR20
220100     END-EVALUATE                                                 WTGSDR20
220200                                                                  WTGSDR20
220300     .                                                            WTGSDR20
220400                                                                  WTGSDR20
220500 SELECT-BLWE-END.                                                 WTGSDR20
220600     EXIT.                                                        WTGSDR20
220700     EJECT                                                        WTGSDR20
220800                                                                  WTGSDR20
220900*                                                                 WTGSDR20
221000***      DEFINIEREN CURSOR DRUCK AUS CICS                         WTGSDR20
221100*                                                                 WTGSDR20
221200     SKIP2                                                        WTGSDR20
221300     EXEC SQL                                                     WTGSDR20
221400       DECLARE       CUR-CICS                                     WTGSDR20
221500         CURSOR FOR                                               WTGSDR20
221600           SELECT    DETAILDAT                                    WTGSDR20
221700                    ,STRUKTURNUMMER                               WTGSDR20
221800           FROM      WGP4NDAT                                     WTGSDR20
221900           WHERE     REPORT_ID   =  :HF-REPORT-ID                 WTGSDR20
222000           ORDER BY  STRUKTURNUMMER                               WTGSDR20
222100                    ,REIHENFOLGE                                  WTGSDR20
222200           WITH UR                                                WTGSDR20
222300     END-EXEC.                                                    WTGSDR20
222400     EJECT                                                        WTGSDR20
222500*                                                                 WTGSDR20
222600***      ÖFFNEN CURSOR DRUCK AUS CICS                             WTGSDR20
222700*                                                                 WTGSDR20
222800     SKIP2                                                        WTGSDR20
222900 OPEN-CUR-CICS                                                    WTGSDR20
223000     SECTION.                                                     WTGSDR20
223100                                                                  WTGSDR20
223200     MOVE  'OP-CUR-CICS     '       TO     DB2-ZUGRIFF            WTGSDR20
223300                                                                  WTGSDR20
223400     EXEC SQL                                                     WTGSDR20
223500       OPEN       CUR-CICS                                        WTGSDR20
223600     END-EXEC                                                     WTGSDR20
223700                                                                  WTGSDR20
223800     EVALUATE     SQLCODE                                         WTGSDR20
223900       WHEN       ZERO                                            WTGSDR20
224000         CONTINUE                                                 WTGSDR20
224100       WHEN       OTHER                                           WTGSDR20
224200         PERFORM  MERRDB2                                         WTGSDR20
224300         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR20
224400     END-EVALUATE                                                 WTGSDR20
224500                                                                  WTGSDR20
224600     .                                                            WTGSDR20
224700                                                                  WTGSDR20
224800 OPEN-CUR-CICS-END.                                               WTGSDR20
224900     EXIT.                                                        WTGSDR20
225000     EJECT                                                        WTGSDR20
225100*                                                                 WTGSDR20
225200***      LESEN CURSOR DRUCK AUS CICS                              WTGSDR20
225300*                                                                 WTGSDR20
225400     SKIP2                                                        WTGSDR20
225500 FETCH-CUR-CICS                                                   WTGSDR20
225600     SECTION.                                                     WTGSDR20
225700                                                                  WTGSDR20
225800     MOVE  'FE-CUR-CICS     '       TO     DB2-ZUGRIFF            WTGSDR20
225900                                                                  WTGSDR20
226000                                                                  WTGSDR20
226100     EXEC SQL                                                     WTGSDR20
226200       FETCH      CUR-CICS                                        WTGSDR20
226300         INTO    :DETAILDAT                                       WTGSDR20
226400                ,:STRUKTURNUMMER                                  WTGSDR20
226500     END-EXEC                                                     WTGSDR20
226600                                                                  WTGSDR20
226700                                                                  WTGSDR20
226800     EVALUATE     SQLCODE                                         WTGSDR20
226900       WHEN       ZERO                                            WTGSDR20
227000       WHEN      +100                                             WTGSDR20
227100         MOVE     SQLCODE           TO     HF-SQL-CICS            WTGSDR20
227200       WHEN       OTHER                                           WTGSDR20
227300         PERFORM  MERRDB2                                         WTGSDR20
227400         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR20
227500     END-EVALUATE                                                 WTGSDR20
227600                                                                  WTGSDR20
227700     .                                                            WTGSDR20
227800                                                                  WTGSDR20
227900 FETCH-CUR-CICS-END.                                              WTGSDR20
228000     EXIT.                                                        WTGSDR20
228100     EJECT                                                        WTGSDR20
228200*                                                                 WTGSDR20
228300***      SCHLIESSEN CURSOR DRUCK AUS CICS                         WTGSDR20
228400*                                                                 WTGSDR20
228500     SKIP2                                                        WTGSDR20
228600 CLOSE-CUR-CICS                                                   WTGSDR20
228700     SECTION.                                                     WTGSDR20
228800                                                                  WTGSDR20
228900     MOVE  'CL-CUR-CICS     '       TO     DB2-ZUGRIFF            WTGSDR20
229000                                                                  WTGSDR20
229100     EXEC SQL                                                     WTGSDR20
229200       CLOSE      CUR-CICS                                        WTGSDR20
229300     END-EXEC                                                     WTGSDR20
229400                                                                  WTGSDR20
229500                                                                  WTGSDR20
229600     EVALUATE     SQLCODE                                         WTGSDR20
229700       WHEN       ZERO                                            WTGSDR20
229800         CONTINUE                                                 WTGSDR20
229900       WHEN       OTHER                                           WTGSDR20
230000         PERFORM  MERRDB2                                         WTGSDR20
230100         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR20
230200     END-EVALUATE                                                 WTGSDR20
230300                                                                  WTGSDR20
230400     .                                                            WTGSDR20
230500                                                                  WTGSDR20
230600 CLOSE-CUR-CICS-END.                                              WTGSDR20
230700     EXIT.                                                        WTGSDR20
230800     EJECT                                                        WTGSDR20
230900*                                                                 WTGSDR20
231000***      DEFINIEREN CURSOR BELEGUNTERDRÜCKUNGEN                   WTGSDR20
231100*                                                                 WTGSDR20
231200     SKIP2                                                        WTGSDR20
231300     EXEC SQL                                                     WTGSDR20
231400       DECLARE       CUR-BEUN                                     WTGSDR20
231500         CURSOR FOR                                               WTGSDR20
231600                                                                  WTGSDR20
231700           SELECT   STDA_KEY                                      WTGSDR20
231800                   ,STDA_ANAME                                    WTGSDR20
231900                   ,STDA_VALUE                                    WTGSDR20
232000           FROM     WGM4STDA                                      WTGSDR20
232100           WHERE    STDA_TNAME   =  'BELEGUNTERDR'                WTGSDR20
232200           ORDER BY STDA_KEY                                      WTGSDR20
232300                   ,STDA_REIHENFOLGE                              WTGSDR20
232400                                                                  WTGSDR20
232500           WITH UR                                                WTGSDR20
232600     END-EXEC.                                                    WTGSDR20
232700     EJECT                                                        WTGSDR20
232800*                                                                 WTGSDR20
232900***      ÖFFNEN CURSOR BELEGUNTERDRÜCKUNGEN                       WTGSDR20
233000*                                                                 WTGSDR20
233100     SKIP2                                                        WTGSDR20
233200 OPEN-CUR-BEUN                                                    WTGSDR20
233300     SECTION.                                                     WTGSDR20
233400                                                                  WTGSDR20
233500     MOVE        'OP-BEUN '     TO  DB2-ZUGRIFF                   WTGSDR20
233600                                                                  WTGSDR20
233700     EXEC SQL                                                     WTGSDR20
233800       OPEN       CUR-BEUN                                        WTGSDR20
233900     END-EXEC                                                     WTGSDR20
234000                                                                  WTGSDR20
234100                                                                  WTGSDR20
234200     EVALUATE     SQLCODE                                         WTGSDR20
234300       WHEN       ZERO                                            WTGSDR20
234400         CONTINUE                                                 WTGSDR20
234500       WHEN       OTHER                                           WTGSDR20
234600         PERFORM  MERRDB2                                         WTGSDR20
234700                                                                  WTGSDR20
234800         SET      DUMP-NOPRINT  TO  TRUE                          WTGSDR20
234900         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR20
235000     END-EVALUATE                                                 WTGSDR20
235100                                                                  WTGSDR20
235200     .                                                            WTGSDR20
235300                                                                  WTGSDR20
235400 OPEN-CUR-BEUN-END.                                               WTGSDR20
235500     EXIT.                                                        WTGSDR20
235600     EJECT                                                        WTGSDR20
235700*                                                                 WTGSDR20
235800***      LESEN CURSOR BELEGUNTERDRÜCKUNGEN                        WTGSDR20
235900*                                                                 WTGSDR20
236000     SKIP2                                                        WTGSDR20
236100 FETCH-CUR-BEUN                                                   WTGSDR20
236200     SECTION.                                                     WTGSDR20
236300                                                                  WTGSDR20
236400     MOVE  'FE-BEUN'              TO  DB2-ZUGRIFF                 WTGSDR20
236500                                                                  WTGSDR20
236600                                                                  WTGSDR20
236700     EXEC SQL                                                     WTGSDR20
236800       FETCH      CUR-BEUN                                        WTGSDR20
236900         INTO    :WGM4STDA.STDA-KEY                               WTGSDR20
237000                ,:WGM4STDA.STDA-ANAME                             WTGSDR20
237100                ,:WGM4STDA.STDA-VALUE                             WTGSDR20
237200     END-EXEC                                                     WTGSDR20
237300                                                                  WTGSDR20
237400                                                                  WTGSDR20
237500     EVALUATE     SQLCODE                                         WTGSDR20
237600       WHEN      +100                                             WTGSDR20
237700       WHEN       ZERO                                            WTGSDR20
237800         CONTINUE                                                 WTGSDR20
237900       WHEN       OTHER                                           WTGSDR20
238000         PERFORM  MERRDB2                                         WTGSDR20
238100                                                                  WTGSDR20
238200         SET      DUMP-NOPRINT   TO  TRUE                         WTGSDR20
238300         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR20
238400     END-EVALUATE                                                 WTGSDR20
238500                                                                  WTGSDR20
238600     .                                                            WTGSDR20
238700                                                                  WTGSDR20
238800 FETCH-CUR-BEUN-END.                                              WTGSDR20
238900     EXIT.                                                        WTGSDR20
239000     EJECT                                                        WTGSDR20
239100*                                                                 WTGSDR20
239200***      SCHLIESSEN CURSOR BELEGUNTERDRÜCKUNGEN                   WTGSDR20
239300*                                                                 WTGSDR20
239400     SKIP2                                                        WTGSDR20
239500 CLOSE-CUR-BEUN                                                   WTGSDR20
239600     SECTION.                                                     WTGSDR20
239700                                                                  WTGSDR20
239800     MOVE        'CL-BEUN'      TO  DB2-ZUGRIFF                   WTGSDR20
239900                                                                  WTGSDR20
240000     EXEC SQL                                                     WTGSDR20
240100       CLOSE      CUR-BEUN                                        WTGSDR20
240200     END-EXEC                                                     WTGSDR20
240300                                                                  WTGSDR20
240400                                                                  WTGSDR20
240500     EVALUATE     SQLCODE                                         WTGSDR20
240600       WHEN       ZERO                                            WTGSDR20
240700         CONTINUE                                                 WTGSDR20
240800       WHEN       OTHER                                           WTGSDR20
240900         PERFORM  MERRDB2                                         WTGSDR20
241000                                                                  WTGSDR20
241100         SET      DUMP-NOPRINT  TO  TRUE                          WTGSDR20
241200         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR20
241300     END-EVALUATE                                                 WTGSDR20
241400                                                                  WTGSDR20
241500     .                                                            WTGSDR20
241600                                                                  WTGSDR20
241700 CLOSE-CUR-BEUN-END.                                              WTGSDR20
241800     EXIT.                                                        WTGSDR20
241900     EJECT                                                        WTGSDR20
242000*                                                                 WTGSDR20
242100***      DEFINIEREN CURSOR BELEGUNTERDRÜCKUNGEN - AUSNAHMEN       WTGSDR20
242200*                                                                 WTGSDR20
242300     SKIP2                                                        WTGSDR20
242400     EXEC SQL                                                     WTGSDR20
242500       DECLARE       CUR-BEUN-AUSN                                WTGSDR20
242600         CURSOR FOR                                               WTGSDR20
242700                                                                  WTGSDR20
242800           SELECT  A.STDA_VALUE                                   WTGSDR20
242900                  ,B.STDA_VALUE                                   WTGSDR20
243000                  ,C.STDA_VALUE                                   WTGSDR20
243100                  ,D.STDA_VALUE                                   WTGSDR20
243200                  ,E.STDA_VALUE                                   WTGSDR20
243300           FROM    WGM4STDA A                                     WTGSDR20
243400                  ,WGM4STDA B                                     WTGSDR20
243500                  ,WGM4STDA C                                     WTGSDR20
243600                  ,WGM4STDA D                                     WTGSDR20
243700                  ,WGM4STDA E                                     WTGSDR20
243800           WHERE  A.STDA_KEY     =   B.STDA_KEY                   WTGSDR20
243900           AND    A.STDA_KEY     =   C.STDA_KEY                   WTGSDR20
244000           AND    A.STDA_KEY     =   D.STDA_KEY                   WTGSDR20
244100           AND    A.STDA_KEY     =   E.STDA_KEY                   WTGSDR20
244200           AND    A.STDA_TNAME   =  'BELEGUNTERDR_AUSN'           WTGSDR20
244300           AND    A.STDA_TNAME   =   B.STDA_TNAME                 WTGSDR20
244400           AND    A.STDA_TNAME   =   C.STDA_TNAME                 WTGSDR20
244500           AND    A.STDA_TNAME   =   D.STDA_TNAME                 WTGSDR20
244600           AND    A.STDA_TNAME   =   E.STDA_TNAME                 WTGSDR20
244700           AND    A.STDA_ANAME   =  'GESCHAEFTSFALL'              WTGSDR20
244800           AND    B.STDA_ANAME   =  'OE'                          WTGSDR20
244900           AND    C.STDA_ANAME   =  'DEPOTNUMMER'                 WTGSDR20
245000           AND    D.STDA_ANAME   =  'GILT_VON'                    WTGSDR20
245100           AND    E.STDA_ANAME   =  'GILT_BIS'                    WTGSDR20
245200*              VON-DATUM + BIS-DATUM                              WTGSDR20
245300           AND  ((D.STDA_VALUE   <= :HF-DT-TS-DATUM               WTGSDR20
245400           AND    E.STDA_VALUE   >= :HF-DT-TS-DATUM)              WTGSDR20
245500*              NUR VON-DATUM                                      WTGSDR20
245600           OR    (D.STDA_VALUE   <= :HF-DT-TS-DATUM               WTGSDR20
245700           AND    E.STDA_VALUE   =  '')                           WTGSDR20
245800*              NUR BIS-DATUM                                      WTGSDR20
245900           OR    (D.STDA_VALUE   =  ''                            WTGSDR20
246000           AND    E.STDA_VALUE   >= :HF-DT-TS-DATUM)              WTGSDR20
246100*              KEIN DATUM                                         WTGSDR20
246200           OR    (D.STDA_VALUE   =  ''                            WTGSDR20
246300           AND    E.STDA_VALUE   =  ''))                          WTGSDR20
246400     END-EXEC.                                                    WTGSDR20
246500     EJECT                                                        WTGSDR20
246600*                                                                 WTGSDR20
246700***      ÖFFNEN CURSOR BELEGUNTERDRÜCKUNGEN - Ausnahmen           WTGSDR20
246800*                                                                 WTGSDR20
246900     SKIP2                                                        WTGSDR20
247000 OPEN-CUR-BEUN-AUSN                                               WTGSDR20
247100     SECTION.                                                     WTGSDR20
247200                                                                  WTGSDR20
247300     MOVE        'OP-BEUN-AUSN '     TO  DB2-ZUGRIFF              WTGSDR20
247400                                                                  WTGSDR20
247500     EXEC SQL                                                     WTGSDR20
247600       OPEN       CUR-BEUN-AUSN                                   WTGSDR20
247700     END-EXEC                                                     WTGSDR20
247800                                                                  WTGSDR20
247900                                                                  WTGSDR20
248000     EVALUATE     SQLCODE                                         WTGSDR20
248100       WHEN       ZERO                                            WTGSDR20
248200         CONTINUE                                                 WTGSDR20
248300       WHEN       OTHER                                           WTGSDR20
248400         PERFORM  MERRDB2                                         WTGSDR20
248500                                                                  WTGSDR20
248600         SET      DUMP-NOPRINT  TO  TRUE                          WTGSDR20
248700         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR20
248800     END-EVALUATE                                                 WTGSDR20
248900                                                                  WTGSDR20
249000     .                                                            WTGSDR20
249100                                                                  WTGSDR20
249200 OPEN-CUR-BEUN-AUSN-END.                                          WTGSDR20
249300     EXIT.                                                        WTGSDR20
249400     EJECT                                                        WTGSDR20
249500*                                                                 WTGSDR20
249600***      LESEN CURSOR BELEGUNTERDRÜCKUNGEN - Ausnahmen            WTGSDR20
249700*                                                                 WTGSDR20
249800     SKIP2                                                        WTGSDR20
249900 FETCH-CUR-BEUN-AUSN                                              WTGSDR20
250000     SECTION.                                                     WTGSDR20
250100                                                                  WTGSDR20
250200     MOVE  'FE-BEUN-AUSN'          TO  DB2-ZUGRIFF                WTGSDR20
250300                                                                  WTGSDR20
250400                                                                  WTGSDR20
250500     EXEC SQL                                                     WTGSDR20
250600       FETCH      CUR-BEUN-AUSN                                   WTGSDR20
250700         INTO    :HF-GESCHAEFTSFALL                               WTGSDR20
250800                ,:HF-OE                                           WTGSDR20
250900                ,:HF-DEPOTNUMMER                                  WTGSDR20
251000                ,:HF-GILT-VON                                     WTGSDR20
251100                ,:HF-GILT-BIS                                     WTGSDR20
251200     END-EXEC                                                     WTGSDR20
251300                                                                  WTGSDR20
251400                                                                  WTGSDR20
251500     EVALUATE     SQLCODE                                         WTGSDR20
251600       WHEN      +100                                             WTGSDR20
251700       WHEN       ZERO                                            WTGSDR20
251800         CONTINUE                                                 WTGSDR20
251900       WHEN       OTHER                                           WTGSDR20
252000         PERFORM  MERRDB2                                         WTGSDR20
252100                                                                  WTGSDR20
252200         SET      DUMP-NOPRINT   TO  TRUE                         WTGSDR20
252300         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR20
252400     END-EVALUATE                                                 WTGSDR20
252500                                                                  WTGSDR20
252600     .                                                            WTGSDR20
252700                                                                  WTGSDR20
252800 FETCH-CUR-BEUN-AUSN-END.                                         WTGSDR20
252900     EXIT.                                                        WTGSDR20
253000     EJECT                                                        WTGSDR20
253100*                                                                 WTGSDR20
253200***      SCHLIESSEN CURSOR BELEGUNTERDRÜCKUNGEN - Ausnahmen       WTGSDR20
253300*                                                                 WTGSDR20
253400     SKIP2                                                        WTGSDR20
253500 CLOSE-CUR-BEUN-AUSN                                              WTGSDR20
253600     SECTION.                                                     WTGSDR20
253700                                                                  WTGSDR20
253800     MOVE        'CL-BEUN-AUSN'      TO  DB2-ZUGRIFF              WTGSDR20
253900                                                                  WTGSDR20
254000     EXEC SQL                                                     WTGSDR20
254100       CLOSE      CUR-BEUN-AUSN                                   WTGSDR20
254200     END-EXEC                                                     WTGSDR20
254300                                                                  WTGSDR20
254400                                                                  WTGSDR20
254500     EVALUATE     SQLCODE                                         WTGSDR20
254600       WHEN       ZERO                                            WTGSDR20
254700         CONTINUE                                                 WTGSDR20
254800       WHEN       OTHER                                           WTGSDR20
254900         PERFORM  MERRDB2                                         WTGSDR20
255000                                                                  WTGSDR20
255100         SET      DUMP-NOPRINT  TO  TRUE                          WTGSDR20
255200         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR20
255300     END-EVALUATE                                                 WTGSDR20
255400                                                                  WTGSDR20
255500     .                                                            WTGSDR20
255600                                                                  WTGSDR20
255700 CLOSE-CUR-BEUN-AUSN-END.                                         WTGSDR20
255800     EXIT.                                                        WTGSDR20
255900     EJECT                                                        WTGSDR20
256000*                                                                 WTGSDR20
256100***  Prüfen auf Zusatzvereinbarung "Elektronischer Belegversand"  WTGSDR20
256200*                                                                 WTGSDR20
256300 PRUEFEN-ELBE                                                     WTGSDR20
256400     SECTION.                                                     WTGSDR20
256500                                                                  WTGSDR20
256600     IF            BLWESCHL-DNR-I        = 'V'                    WTGSDR20
256700     THEN                                                         WTGSDR20
256800       SET         DEPOT-036-N           TO TRUE                  WTGSDR20
256900                                                                  WTGSDR20
257000       MOVE        MAND-ID OF WGP4INFO   TO MAND-ID OF WG4DEPOT   WTGSDR20
257100                                                                  WTGSDR20
257200       MOVE        BLWESCHL-DNR          TO HF-DNR-X              WTGSDR20
257300       COMPUTE     HF-DNR-DBL ROUNDED    =  HF-DNR-DBL            WTGSDR20
257400       MOVE        HF-DNR-DBL            TO NUMMER  OF WG4DEPOT   WTGSDR20
257500                                                                  WTGSDR20
257600       PERFORM     SELECT-WG4DEPOT                                WTGSDR20
257700                                                                  WTGSDR20
257800       IF          SQLCODE           NOT =  ZERO                  WTGSDR20
257900       AND         MAND-ID OF WGP4INFO   = 'EASYBANK'             WTGSDR20
258000       THEN                                                       WTGSDR20
258100         MOVE     '036'                  TO MAND-ID OF WG4DEPOT   WTGSDR20
258200         PERFORM   SELECT-WG4DEPOT                                WTGSDR20
258300         IF        SQLCODE               =  ZERO                  WTGSDR20
258400         THEN                                                     WTGSDR20
258500           SET     DEPOT-036-J           TO TRUE                  WTGSDR20
258600         END-IF                                                   WTGSDR20
258700       END-IF                                                     WTGSDR20
258800                                                                  WTGSDR20
258900       IF          SQLCODE               =  ZERO                  WTGSDR20
259000       THEN                                                       WTGSDR20
259100         EVALUATE  TRUE                                           WTGSDR20
259200         WHEN      DEPOT-036-J                                    WTGSDR20
259300           SET     ELBE-J                TO TRUE                  WTGSDR20
259400                                                                  WTGSDR20
259500**** ELBE PRÜFEN NUR BEI EAUF:                                    WTGSDR20
259600         WHEN      UEBERGEORDNETERBEL    = 'EAUF'                 WTGSDR20
259700           MOVE    DEPOT-ID OF WG4DEPOT  TO DEPOT-ID OF WGCZUSVB  WTGSDR20
259800           PERFORM ABFRAGE-ELBE                                   WTGSDR20
259900         END-EVALUATE                                             WTGSDR20
260000       END-IF                                                     WTGSDR20
260100                                                                  WTGSDR20
260200     END-IF                                                       WTGSDR20
260300     .                                                            WTGSDR20
260400                                                                  WTGSDR20
260500 END-SECTION.                                                     WTGSDR20
260600     EXIT.                                                        WTGSDR20
260700     EJECT                                                        WTGSDR20
260800*                                                                 WTGSDR20
260900***  Ermitteln Depot-Nr. für Zugriff auf ZUSVB                    WTGSDR20
261000*                                                                 WTGSDR20
261100 SELECT-WG4DEPOT                                                  WTGSDR20
261200     SECTION.                                                     WTGSDR20
261300                                                                  WTGSDR20
261400     MOVE      'SE-WG4DEPOT'     TO   DB2-ZUGRIFF                 WTGSDR20
261500                                                                  WTGSDR20
261600     EXEC SQL                                                     WTGSDR20
261700       SELECT   DEPOT_ID                                          WTGSDR20
261800               ,DEPOT_SYSSTATUS                                   WTGSDR20
261900               ,ORGEH_CODE                                        WTGSDR20
262000               ,BETREUENDE_STELLE                                 WTGSDR20
262100               ,DEVISENDOMIZIL                                    WTGSDR20
262200               ,STEUERDOMIZIL                                     WTGSDR20
262300               ,STAATSBUERGERSCHFT                                WTGSDR20
262400               ,UST_QUALITAET                                     WTGSDR20
262500               ,BEZEICHNUNG_1                                     WTGSDR20
262600               ,CHAR(EROEFFNUNGS_DATUM,ISO)                       WTGSDR20
262700       INTO    :WG4DEPOT.DEPOT-ID                                 WTGSDR20
262800              ,:WG4DEPOT.DEPOT-SYSSTATUS                          WTGSDR20
262900              ,:WG4DEPOT.ORGEH-CODE                               WTGSDR20
263000              ,:WG4DEPOT.BETREUENDE-STELLE                        WTGSDR20
263100              ,:WG4DEPOT.DEVISENDOMIZIL                           WTGSDR20
263200              ,:WG4DEPOT.STEUERDOMIZIL                            WTGSDR20
263300              ,:WG4DEPOT.STAATSBUERGERSCHFT                       WTGSDR20
263400              ,:WG4DEPOT.UST-QUALITAET                            WTGSDR20
263500              ,:WG4DEPOT.BEZEICHNUNG-1                            WTGSDR20
263600              ,:WG4DEPOT.EROEFFNUNGS-DATUM                        WTGSDR20
263700       FROM     WG4DEPOT                                          WTGSDR20
263800       WHERE    NUMMER            =  :WG4DEPOT.NUMMER             WTGSDR20
263900         AND    MAND_ID           =  :WG4DEPOT.MAND-ID            WTGSDR20
264000         AND    DEPOT_DELKEY      =   0                           WTGSDR20
264100         AND    DEPOT_SYSSTATUS   IN (0, 1)                       WTGSDR20
264200       FETCH    FIRST ROW ONLY                                    WTGSDR20
264300       WITH     UR                                                WTGSDR20
264400     END-EXEC.                                                    WTGSDR20
264500                                                                  WTGSDR20
264600     EVALUATE   SQLCODE                                           WTGSDR20
264700     WHEN       ZERO                                              WTGSDR20
264800     WHEN      +100                                               WTGSDR20
264900       CONTINUE                                                   WTGSDR20
265000     WHEN       OTHER                                             WTGSDR20
265100       PERFORM  MERRDB2                                           WTGSDR20
265200                                                                  WTGSDR20
265300       SET      DUMP-NOPRINT         TO  TRUE                     WTGSDR20
265400       PERFORM  PROGRAMM-ABBRUCH                                  WTGSDR20
265500     END-EVALUATE                                                 WTGSDR20
265600     .                                                            WTGSDR20
265700                                                                  WTGSDR20
265800 END-SECTION.                                                     WTGSDR20
265900     EXIT.                                                        WTGSDR20
266000     EJECT                                                        WTGSDR20
266100                                                                  WTGSDR20
266200*                                                                 WTGSDR20
266300***      Zugriff auf  ZUSVB                                       WTGSDR20
266400*                                                                 WTGSDR20
266500     SKIP3                                                        WTGSDR20
266600 ABFRAGE-ELBE                                                     WTGSDR20
266700     SECTION.                                                     WTGSDR20
266800                                                                  WTGSDR20
266900     MOVE        'ABFRAGE-ZUSVB-ELBE'  TO  DB2-ZUGRIFF            WTGSDR20
267000                                                                  WTGSDR20
267100     EXEC SQL                                                     WTGSDR20
267200     SELECT      'X'                                              WTGSDR20
267300       INTO      :HF-DUMMY                                        WTGSDR20
267400       FROM       WG4ZUSVB                                        WTGSDR20
267500       WHERE      DEPOT_ID            =  :WGCZUSVB.DEPOT-ID       WTGSDR20
267600       AND        MITTEILUNGS_GRUPPE  =  'MAND'                   WTGSDR20
267700       AND        MITTEILUNGS_ART     =  'MAZ2'                   WTGSDR20
267800       AND        ZUSVB_SYSSTATUS     =   0                       WTGSDR20
267900       AND        ZUSVB_DELKEY        =   0                       WTGSDR20
268000       AND        CURRENT_DATE BETWEEN GILT_VON AND GILT_BIS      WTGSDR20
268100     FETCH        FIRST ROW ONLY                                  WTGSDR20
268200     WITH         UR                                              WTGSDR20
268300     END-EXEC                                                     WTGSDR20
268400                                                                  WTGSDR20
268500     EVALUATE     SQLCODE                                         WTGSDR20
268600     WHEN         ZERO                                            WTGSDR20
268700       SET        ELBE-J               TO  TRUE                   WTGSDR20
268800                                                                  WTGSDR20
268900     WHEN        +100                                             WTGSDR20
269000       SET        ELBE-N               TO  TRUE                   WTGSDR20
269100                                                                  WTGSDR20
269200     WHEN         OTHER                                           WTGSDR20
269300       PERFORM    MERRDB2                                         WTGSDR20
269400                                                                  WTGSDR20
269500       SET        DUMP-NOPRINT         TO  TRUE                   WTGSDR20
269600       PERFORM    PROGRAMM-ABBRUCH                                WTGSDR20
269700     END-EVALUATE                                                 WTGSDR20
269800                                                                  WTGSDR20
269900     .                                                            WTGSDR20
270000                                                                  WTGSDR20
270100 END-SECTION.                                                     WTGSDR20
270200     EXIT.                                                        WTGSDR20
270300     EJECT                                                        WTGSDR20
270400                                                                  WTGSDR20
270500*                                                                 WTGSDR20
270600***      ERMITTELN DRUCKER ZUM USER (ÜBER INFO.REPORT-ID)         WTGSDR20
270700*                                                                 WTGSDR20
270800     SKIP2                                                        WTGSDR20
270900 SELECT-DRUCKER                                                   WTGSDR20
271000     SECTION.                                                     WTGSDR20
271100                                                                  WTGSDR20
271200     MOVE        'SE-DRUCKER'     TO  DB2-ZUGRIFF                 WTGSDR20
271300                                                                  WTGSDR20
271400     EXEC SQL                                                     WTGSDR20
271500       SELECT     B.DRUCKER                                       WTGSDR20
271600       INTO      :WGP4DRUS.DRUCKER                                WTGSDR20
271700       FROM       WGP4INFO A                                      WTGSDR20
271800               ,  WGP4DRUS B                                      WTGSDR20
271900       WHERE      A.REPORT_ID     =  :HF-REPORT-ID                WTGSDR20
272000       AND        A.USERNAME      =   B.USERNAME                  WTGSDR20
272100     END-EXEC.                                                    WTGSDR20
272200                                                                  WTGSDR20
272300     EVALUATE     SQLCODE                                         WTGSDR20
272400       WHEN       ZERO                                            WTGSDR20
272500         CONTINUE                                                 WTGSDR20
272600                                                                  WTGSDR20
272700       WHEN      +100                                             WTGSDR20
272800         PERFORM  SELECT-DRUCKER-DEFAULT                          WTGSDR20
272900                                                                  WTGSDR20
273000       WHEN       OTHER                                           WTGSDR20
273100         PERFORM  MERRDB2                                         WTGSDR20
273200                                                                  WTGSDR20
273300         SET      DUMP-NOPRINT    TO  TRUE                        WTGSDR20
273400         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR20
273500     END-EVALUATE                                                 WTGSDR20
273600     .                                                            WTGSDR20
273700                                                                  WTGSDR20
273800 SELECT-DRUCKER-END.                                              WTGSDR20
273900     EXIT.                                                        WTGSDR20
274000     EJECT                                                        WTGSDR20
274100                                                                  WTGSDR20
274200*                                                                 WTGSDR20
274300***      ERMITTELN DEFAULT-DRUCKER (ÜBER DEFAULT-USER)            WTGSDR20
274400***      EINTRAG MUSS VORHANDEN SEIN                              WTGSDR20
274500*                                                                 WTGSDR20
274600     SKIP2                                                        WTGSDR20
274700 SELECT-DRUCKER-DEFAULT                                           WTGSDR20
274800     SECTION.                                                     WTGSDR20
274900                                                                  WTGSDR20
275000     MOVE        'SE-DRUCKER-DEFAULT'  TO  DB2-ZUGRIFF            WTGSDR20
275100                                                                  WTGSDR20
275200     EXEC SQL                                                     WTGSDR20
275300       SELECT     A.DRUCKER                                       WTGSDR20
275400       INTO      :WGP4DRUS.DRUCKER                                WTGSDR20
275500       FROM       WGP4DRUS A                                      WTGSDR20
275600       WHERE      A.USERNAME = :KC-DRUS-KEY-DEFAULT               WTGSDR20
275700     END-EXEC.                                                    WTGSDR20
275800                                                                  WTGSDR20
275900     EVALUATE     SQLCODE                                         WTGSDR20
276000       WHEN       ZERO                                            WTGSDR20
276100         CONTINUE                                                 WTGSDR20
276200                                                                  WTGSDR20
276300       WHEN       OTHER                                           WTGSDR20
276400         PERFORM  MERRDB2                                         WTGSDR20
276500                                                                  WTGSDR20
276600         SET      DUMP-NOPRINT         TO  TRUE                   WTGSDR20
276700         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR20
276800     END-EVALUATE                                                 WTGSDR20
276900                                                                  WTGSDR20
277000     .                                                            WTGSDR20
277100                                                                  WTGSDR20
277200 SELECT-DRUCKER-DEFAULT-END.                                      WTGSDR20
277300     EXIT.                                                        WTGSDR20
277400     EJECT                                                        WTGSDR20
277500*                                                                 WTGSDR20
277600***      SETZEN VERARBEITUNGSKENNZEICHEN WGP1INFO                 WTGSDR20
277700*                                                                 WTGSDR20
277800     SKIP2                                                        WTGSDR20
277900 UPDATE-INFO-BATCH                                                WTGSDR20
278000     SECTION.                                                     WTGSDR20
278100                                                                  WTGSDR20
278200     MOVE  'UP-INFO-BATCH   '       TO     DB2-ZUGRIFF            WTGSDR20
278300                                                                  WTGSDR20
278400     EXEC SQL                                                     WTGSDR20
278500       UPDATE     WGP4INFO                                        WTGSDR20
278600       SET        VARB_KZ            =    '1'                     WTGSDR20
278700                 ,VERARBEITUNGSZEIT  =     CURRENT TIMESTAMP      WTGSDR20
278800       WHERE      REPORT_ID          =    :HF-REPORT-ALT          WTGSDR20
278900     END-EXEC                                                     WTGSDR20
279000                                                                  WTGSDR20
279100                                                                  WTGSDR20
279200     EVALUATE     SQLCODE                                         WTGSDR20
279300       WHEN       ZERO                                            WTGSDR20
279400         CONTINUE                                                 WTGSDR20
279500       WHEN       OTHER                                           WTGSDR20
279600         PERFORM  MERRDB2                                         WTGSDR20
279700         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR20
279800     END-EVALUATE                                                 WTGSDR20
279900                                                                  WTGSDR20
280000     .                                                            WTGSDR20
280100                                                                  WTGSDR20
280200 UPDATE-INFO-BATCH-END.                                           WTGSDR20
280300     EXIT.                                                        WTGSDR20
280400     EJECT                                                        WTGSDR20
280500*                                                                 WTGSDR20
280600***      DAZULESEN WERTE ZUR BELEGUNTERDRÜCKUNG                   WTGSDR20
280700*                                                                 WTGSDR20
280800     SKIP2                                                        WTGSDR20
280900 SELECT-BEUN                                                      WTGSDR20
281000     SECTION.                                                     WTGSDR20
281100                                                                  WTGSDR20
281200     MOVE        'SE-BEUN'        TO  DB2-ZUGRIFF                 WTGSDR20
281300                                                                  WTGSDR20
281400     EXEC SQL                                                     WTGSDR20
281500       SELECT     GESCHAEFTSFALL                                  WTGSDR20
281600                 ,GESCHAEFTSART                                   WTGSDR20
281700                 ,ISIN                                            WTGSDR20
281800                 ,MAND_ID                                         WTGSDR20
281900                 ,BETRAG                                          WTGSDR20
282000                 ,OE                                              WTGSDR20
282100                 ,DEPOTNR                                         WTGSDR20
282200                 ,KONTONR                                         WTGSDR20
282300                 ,VERWAHRART                                      WTGSDR20
282400                 ,KURS                                            WTGSDR20
282500       INTO      :WGP4BEUN.GESCHAEFTSFALL                         WTGSDR20
282600                ,:WGP4BEUN.GESCHAEFTSART                          WTGSDR20
282700                ,:WGP4BEUN.ISIN                                   WTGSDR20
282800                ,:WGP4BEUN.MAND-ID                                WTGSDR20
282900                ,:WGP4BEUN.BETRAG                                 WTGSDR20
283000                ,:WGP4BEUN.OE                                     WTGSDR20
283100                ,:WGP4BEUN.DEPOTNR                                WTGSDR20
283200                ,:WGP4BEUN.KONTONR                                WTGSDR20
283300                ,:WGP4BEUN.VERWAHRART                             WTGSDR20
283400                ,:WGP4BEUN.KURS                                   WTGSDR20
283500       FROM       WGP4BEUN                                        WTGSDR20
283600       WHERE      REPORT_ID       =  :WGP4INFO.REPORT-ID          WTGSDR20
283700     END-EXEC.                                                    WTGSDR20
283800                                                                  WTGSDR20
283900     EVALUATE     SQLCODE                                         WTGSDR20
284000       WHEN       ZERO                                            WTGSDR20
284100       WHEN      +100                                             WTGSDR20
284200         CONTINUE                                                 WTGSDR20
284300                                                                  WTGSDR20
284400       WHEN       OTHER                                           WTGSDR20
284500         PERFORM  MERRDB2                                         WTGSDR20
284600                                                                  WTGSDR20
284700         SET      DUMP-NOPRINT    TO  TRUE                        WTGSDR20
284800         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR20
284900     END-EVALUATE                                                 WTGSDR20
285000                                                                  WTGSDR20
285100     .                                                            WTGSDR20
285200                                                                  WTGSDR20
285300 SELECT-BEUN-END.                                                 WTGSDR20
285400     EXIT.                                                        WTGSDR20
285500     EJECT                                                        WTGSDR20
285600*                                                                 WTGSDR20
285700***      SETZEN VERARBEITUNGSKENNZEICHEN WGP1INFO                 WTGSDR20
285800*                                                                 WTGSDR20
285900     SKIP2                                                        WTGSDR20
286000 UPDATE-INFO-CICS                                                 WTGSDR20
286100     SECTION.                                                     WTGSDR20
286200                                                                  WTGSDR20
286300     MOVE  'UP-INFO-CICS    '       TO     DB2-ZUGRIFF            WTGSDR20
286400                                                                  WTGSDR20
286500     EXEC SQL                                                     WTGSDR20
286600       UPDATE     WGP4INFO                                        WTGSDR20
286700       SET        VARB_KZ            =    '9'                     WTGSDR20
286800                 ,VERARBEITUNGSZEIT  =     CURRENT TIMESTAMP      WTGSDR20
286900       WHERE      REPORT_ID          =    :HF-REPORT-ID           WTGSDR20
287000     END-EXEC                                                     WTGSDR20
287100                                                                  WTGSDR20
287200     EVALUATE     SQLCODE                                         WTGSDR20
287300       WHEN       ZERO                                            WTGSDR20
287400         CONTINUE                                                 WTGSDR20
287500       WHEN       OTHER                                           WTGSDR20
287600         PERFORM  MERRDB2                                         WTGSDR20
287700         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR20
287800     END-EVALUATE                                                 WTGSDR20
287900                                                                  WTGSDR20
288000     .                                                            WTGSDR20
288100                                                                  WTGSDR20
288200 UPDATE-INFO-CICS-END.                                            WTGSDR20
288300     EXIT.                                                        WTGSDR20
288400     EJECT                                                        WTGSDR20
288500*                                                                 WTGSDR20
288600***      AUFRUFEN STANDARD FEHLERROUTINEN                         WTGSDR20
288700*                                                                 WTGSDR20
288800     SKIP2                                                        WTGSDR20
288900     METEX-ERROR                                                  WTGSDR20
289000       DB2                                                        WTGSDR20
289100     END-METEX                                                    WTGSDR20
289200     EJECT                                                        WTGSDR20
289300*                                                                 WTGSDR20
289400***      PROGRAMMABBRUCH                                          WTGSDR20
289500*                                                                 WTGSDR20
289600     SKIP2                                                        WTGSDR20
289700 PROGRAMM-ABBRUCH                                                 WTGSDR20
289800     SECTION.                                                     WTGSDR20
289900                                                                  WTGSDR20
290000     DISPLAY   PROGNAME,                                          WTGSDR20
290100              ' ABEND: FEHLERHINWEIS AUF SYSPRINT BEACHTEN'       WTGSDR20
290200       UPON    CONSOLE                                            WTGSDR20
290300                                                                  WTGSDR20
290400                                                                  WTGSDR20
290500     EVALUATE  TRUE                                               WTGSDR20
290600                                                                  WTGSDR20
290700       WHEN    DUMP-PRINT                                         WTGSDR20
290800         MOVE  3001                 TO     DUMP-CODE              WTGSDR20
290900         MOVE  1                    TO     I                      WTGSDR20
291000         MOVE 'CEE3ABD'             TO     PROGRAMM               WTGSDR20
291100         CALL  PROGRAMM             USING  DUMP-CODE, I           WTGSDR20
291200                                                                  WTGSDR20
291300       WHEN    OTHER                                              WTGSDR20
291400         MOVE  3001                 TO     RETURN-CODE            WTGSDR20
291500         STOP  RUN                                                WTGSDR20
291600                                                                  WTGSDR20
291700     END-EVALUATE                                                 WTGSDR20
291800                                                                  WTGSDR20
291900     .                                                            WTGSDR20
292000     SKIP3                                                        WTGSDR20
292100     SKIP3                                                        WTGSDR20
292200     SKIP3                                                        WTGSDR20
292300*                                                                 WTGSDR20
292400***      Q U E L L E N P R O G R A M M E N D E                    WTGSDR20
292500*                                                                 WTGSDR20
292600     SKIP3                                                        WTGSDR20
292700 END PROGRAM  WTGSDR20.                                           WTGSDR20
