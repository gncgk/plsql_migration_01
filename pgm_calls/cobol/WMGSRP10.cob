000100*                                                                 WMGSRP10
000200***      E  R  K  E  N  N  U  N  G  S  T  E  I  L                 WMGSRP10
000300*                                                                 WMGSRP10
000400     SKIP3                                                        WMGSRP10
000500 IDENTIFICATION DIVISION.                                         WMGSRP10
000600 PROGRAM-ID.                     WMGSRP10.                        WMGSRP10
000700     SKIP3                                                        WMGSRP10
000800*                                                                 WMGSRP10
000900*    ERSTELLT VON:     OSSM/CAFOUREK BERNHARD                     WMGSRP10
001000*    ERSTELLT AM :     09.01.2003                                 WMGSRP10
001100*                                                                 WMGSRP10
001200*    BESCHREIBUNG:     DAS PROGRAMM LIEST 2 DATENPOOL VIEWS AUS   WMGSRP10
001300*                      UND BEFUELLT EINE ZWISCHENTABELLE FUER     WMGSRP10
001400*                      EINE ACCESS-AUSWERTUNG.                    WMGSRP10
001500*                                                                 WMGSRP10
001600***  LZ, 20.07.04:     CR001: SPEZIELLES MAPPING                  WMGSRP10
001700***                           OENACE FUER KAGS                    WMGSRP10
001800*                                                                 WMGSRP10
001900*                                                                 WMGSRP10
002000     SKIP3                                                        WMGSRP10
002100 TITLE 'VORPROGRAMM ZU REPORT G353 - UMSÄTZE BUNDESANLEIHEN     ' WMGSRP10
002200     SKIP3                                                        WMGSRP10
002300*                                                                 WMGSRP10
002400***      M  A  S  C  H  I  N  E  N  T  E  I  L                    WMGSRP10
002500*                                                                 WMGSRP10
002600     SKIP3                                                        WMGSRP10
002700 ENVIRONMENT DIVISION.                                            WMGSRP10
002800     SKIP3                                                        WMGSRP10
002900*                                                                 WMGSRP10
003000***      H A R D W A R E  -  B E S C H R E I B U N G              WMGSRP10
003100*                                                                 WMGSRP10
003200     SKIP3                                                        WMGSRP10
003300 CONFIGURATION SECTION.                                           WMGSRP10
003400     SKIP3                                                        WMGSRP10
003500 SOURCE-COMPUTER.                                                 WMGSRP10
003600     IBM-370                                                      WMGSRP10
003700     .                                                            WMGSRP10
003800 OBJECT-COMPUTER.                                                 WMGSRP10
003900     IBM-370                                                      WMGSRP10
004000     .                                                            WMGSRP10
004100 SPECIAL-NAMES.                                                   WMGSRP10
004200     CONSOLE           IS   CONSOLE                               WMGSRP10
004300     DECIMAL-POINT     IS   COMMA                                 WMGSRP10
004400     .                                                            WMGSRP10
004500     EJECT                                                        WMGSRP10
004600*                                                                 WMGSRP10
004700***      D A T E I  -  S T E U E R U N G                          WMGSRP10
004800*                                                                 WMGSRP10
004900     SKIP3                                                        WMGSRP10
005000 INPUT-OUTPUT SECTION.                                            WMGSRP10
005100     SKIP3                                                        WMGSRP10
005200 FILE-CONTROL.                                                    WMGSRP10
005300     SKIP2                                                        WMGSRP10
005400     SELECT  DRUCK1  ASSIGN  TO  DRUCK1                           WMGSRP10
005500       ORGANIZATION  SEQUENTIAL                                   WMGSRP10
005600       ACCESS        SEQUENTIAL                                   WMGSRP10
005700       FILE STATUS   FILE-STATUS-CODE.                            WMGSRP10
005800     SKIP2                                                        WMGSRP10
005900     EJECT                                                        WMGSRP10
006000*                                                                 WMGSRP10
006100***      D  A  T  E  N  T  E  I  L                                WMGSRP10
006200*                                                                 WMGSRP10
006300     SKIP3                                                        WMGSRP10
006400 DATA DIVISION.                                                   WMGSRP10
006500     SKIP3                                                        WMGSRP10
006600*                                                                 WMGSRP10
006700***      D A T E I  -  B E S C H R E I B U N G                    WMGSRP10
006800*                                                                 WMGSRP10
006900     SKIP3                                                        WMGSRP10
007000 FILE SECTION.                                                    WMGSRP10
007100     SKIP3                                                        WMGSRP10
007200 FD  DRUCK1                                                       WMGSRP10
007300     BLOCK   CONTAINS  000  CHARACTERS                            WMGSRP10
007400     RECORD  CONTAINS  132  CHARACTERS                            WMGSRP10
007500     RECORDING  MODE   F                                          WMGSRP10
007600     REPORT            RD-DRUCK1.                                 WMGSRP10
007700     EJECT                                                        WMGSRP10
007800*                                                                 WMGSRP10
007900***      D A T E N  -  B E S C H R E I B U N G                    WMGSRP10
008000*                                                                 WMGSRP10
008100     SKIP3                                                        WMGSRP10
008200 WORKING-STORAGE SECTION.                                         WMGSRP10
008300     SKIP3                                                        WMGSRP10
008400     REPLACE  =='DSNHLI'==  BY  =='DSNHLI2'==.                    WMGSRP10
008500*                                                                 WMGSRP10
008600***      ALLGEMEINE FELDER                                        WMGSRP10
008700*                                                                 WMGSRP10
008800     SKIP2                                                        WMGSRP10
008900 01  CJTFIXD.                                                     WMGSRP10
009000                                                                  WMGSRP10
009100     COPY  CJTFIXD  REPLACING  'PROGNAME' BY 'WMGSRP10'.          WMGSRP10
009200     EJECT                                                        WMGSRP10
009300*                                                                 WMGSRP10
009400***      DB2 - COMMUNICATION-AREA                                 WMGSRP10
009500*                                                                 WMGSRP10
009600     SKIP2                                                        WMGSRP10
009700     EXEC SQL                                                     WMGSRP10
009800       INCLUDE  SQLCA                                             WMGSRP10
009900     END-EXEC.                                                    WMGSRP10
010000     EJECT                                                        WMGSRP10
010100*                                                                 WMGSRP10
010200***      PARAMETERLEISTE DCDATI00  -  DATUMS-ERMITTLUNG           WMGSRP10
010300*                                                                 WMGSRP10
010400     SKIP2                                                        WMGSRP10
010500 01  CDDATI00.                                                    WMGSRP10
010600                                                                  WMGSRP10
010700     COPY  CDDATI00.                                              WMGSRP10
010800     EJECT                                                        WMGSRP10
010900*                                                                 WMGSRP10
011000***      PARAMETERLEISTE DCTE**** -  DATUMS-BERECHNUNG            WMGSRP10
011100*                                                                 WMGSRP10
011200     SKIP2                                                        WMGSRP10
011300     COPY  CDTERMPA.                                              WMGSRP10
011400     EJECT                                                        WMGSRP10
011500*                                                                 WMGSRP10
011600***      PARAMETERLEISTE CWGKK061                                 WMGSRP10
011700*                                                                 WMGSRP10
011800     SKIP2                                                        WMGSRP10
011900 01  CWGKK061.                                                    WMGSRP10
012000                                                                  WMGSRP10
012100     COPY  CWGKK061.                                              WMGSRP10
012200     EJECT                                                        WMGSRP10
012300*                                                                 WMGSRP10
012400***      PARAMETERLEISTE CWGKK000  -  AUFRUF MANDANTENPROGRAMME   WMGSRP10
012500*                                                                 WMGSRP10
012600     SKIP2                                                        WMGSRP10
012700 01  CWGKK000.                                                    WMGSRP10
012800                                                                  WMGSRP10
012900     COPY  CWGKK000.                                              WMGSRP10
013000     EJECT                                                        WMGSRP10
013100*                                                                 WMGSRP10
013200***      PARAMETERLEISTE CWG11042                                 WMGSRP10
013300*                                                                 WMGSRP10
013400     SKIP2                                                        WMGSRP10
013500 01  CWG11042.                                                    WMGSRP10
013600                                                                  WMGSRP10
013700     COPY  CWG11042.                                              WMGSRP10
013800     EJECT                                                        WMGSRP10
013900*                                                                 WMGSRP10
014000***      CALL ATTACHEMENT FACILITY                                WMGSRP10
014100*                                                                 WMGSRP10
014200     SKIP2                                                        WMGSRP10
014300 01  CDDB2CAF.                                                    WMGSRP10
014400                                                                  WMGSRP10
014500     COPY  CDDB2CAF.                                              WMGSRP10
014600     EJECT                                                        WMGSRP10
014700*                                                                 WMGSRP10
014800***      GENERELLE PARAMETERLEISTE DER GEOS-ROUTINEN              WMGSRP10
014900*                                                                 WMGSRP10
015000     SKIP2                                                        WMGSRP10
015100 01  CWRAMREC.                                                    WMGSRP10
015200                                                                  WMGSRP10
015300     COPY  CWRAMREC.                                              WMGSRP10
015400     EJECT                                                        WMGSRP10
015500*                                                                 WMGSRP10
015600***      PARAMETERLEISTE WCGSKV00  (DATENKONVERTIERUNG)           WMGSRP10
015700*                                                                 WMGSRP10
015800     SKIP2                                                        WMGSRP10
015900 01  CWGSKV00.                                                    WMGSRP10
016000                                                                  WMGSRP10
016100     COPY  CWGSKV00.                                              WMGSRP10
016200     EJECT                                                        WMGSRP10
016300*                                                                 WMGSRP10
016400***      DATEN FüR DIE UTILITIES UWGSKVCG, UWGSKVGC               WMGSRP10
016500*                                                                 WMGSRP10
016600     SKIP2                                                        WMGSRP10
016700 01  CWGSKVWS.                                                    WMGSRP10
016800                                                                  WMGSRP10
016900     COPY CWGSKVWS.                                               WMGSRP10
017000     EJECT                                                        WMGSRP10
017100*** GEOS-ALLEGRO INTEGRATION - BEGIN - LZ                         WMGSRP10
017200*                                                                 WMGSRP10
017300***      PARAMETERLEISTE CWGKA000 - PROGRAMMAUSWAHL PSK           WMGSRP10
017400*                                                                 WMGSRP10
017500 01  CWGKA000.                                                    WMGSRP10
017600     COPY  CWGKA000.                                              WMGSRP10
017700     EJECT                                                        WMGSRP10
017800*** GEOS-ALLEGRO INTEGRATION - END - LZ                           WMGSRP10
017900*                                                                 WMGSRP10
018000***      GEOS-DATEN                                               WMGSRP10
018100*                                                                 WMGSRP10
018200     SKIP2                                                        WMGSRP10
018300 01  HF-GEOS-DATEN.                                               WMGSRP10
018400   05  HF-GEOS-DATEN-LEN        PIC S9(004)  BINARY.              WMGSRP10
018500   05  HF-GEOS-DATEN-TEXT       PIC  X(1000).                     WMGSRP10
018600     SKIP2                                                        WMGSRP10
018700 01  HF-GEOS-DATEN2.                                              WMGSRP10
018800   05  HF-GEOS-DATEN2-LEN       PIC S9(004)  BINARY.              WMGSRP10
018900   05  HF-GEOS-DATEN2-TEXT      PIC  X(1000).                     WMGSRP10
019000     EJECT                                                        WMGSRP10
019100*                                                                 WMGSRP10
019200***      HILFSFELDER UND KONSTANTE.                               WMGSRP10
019300*                                                                 WMGSRP10
019400     SKIP2                                                        WMGSRP10
019500 01  HILF-UND-KONST.                                              WMGSRP10
019600                                                                  WMGSRP10
019700*                       *  HILFSFELD BANL-KEY                           10
019701     05  HF-BANL-ID              PIC S9(5)V USAGE COMP-3.         WMGSRP10
019710                                                                  WMGSRP10
019720*                       *  HILFSFELDER ZUR DRUCKAUSGABE           WMGSRP10
019800     05  HF-GA1.                                                  WMGSRP10
019900       10  HF-GA1-LEN            PIC S9(004) USAGE COMP.          WMGSRP10
020000       10  HF-GA1-TEXT           PIC  X(002).                     WMGSRP10
020100     05  HF-DDOM                 PIC  X(004).                     WMGSRP10
020200     05  HF-MAND1                PIC  X(008).                     WMGSRP10
020300     05  HF-DEPOTID              PIC  X(016).                     WMGSRP10
020400     05  HF-NUMMER1              USAGE COMP-2.                    WMGSRP10
020500     05  HF-AUSID                PIC  X(016).                     WMGSRP10
020600     05  HF-MENGE1               USAGE COMP-2.                    WMGSRP10
020700     05  HF-SLPERSST             PIC  X(002).                     WMGSRP10
020800     05  HF-SLBERUF              PIC  X(008).                     WMGSRP10
020900     05  HF-VERSTAT1             PIC  X(004).                     WMGSRP10
021000     05  HF-DEPO1ART             PIC  X(004).                     WMGSRP10
021100     05  HF-DEPO2ART             PIC  X(004).                     WMGSRP10
021200     05  HF-RLZ.                                                  WMGSRP10
021300       10  HF-RLZ-LEN            PIC S9(004) USAGE COMP.          WMGSRP10
021400       10  HF-RLZ-TEXT           PIC  X(001).                     WMGSRP10
021500     05  HF-BRANCHE              PIC  X(004).                     WMGSRP10
021600     05  HF-WP-ART               PIC  X(004).                     WMGSRP10
021700     05  HF-MELDUNG              PIC  X(028).                     WMGSRP10
021800                                                                  WMGSRP10
021900     05  HF-IND-DDOM             PIC S9(004) USAGE COMP.          WMGSRP10
022000     05  HF-IND-SL-PERSST        PIC S9(004) USAGE COMP.          WMGSRP10
022100     05  HF-IND-SL-BERUF         PIC S9(004) USAGE COMP.          WMGSRP10
022200     05  HF-IND-RLZ              PIC S9(004) USAGE COMP.          WMGSRP10
022300                                                                  WMGSRP10
022400     05  HF-LENGTH               PIC S9(004) BINARY VALUE ZEROES. WMGSRP10
022500                                                                  WMGSRP10
022600*                       *  KONSTANTE                              WMGSRP10
022700     05  KC-803                  PIC  X(013)                      WMGSRP10
022800                 VALUE 'DUPLICATE KEY'.                           WMGSRP10
022900     SKIP3                                                        WMGSRP10
023000     EJECT                                                        WMGSRP10
023100*                                                                 WMGSRP10
023200***      D A T E I  -  V E R A R B E I T U N G                    WMGSRP10
023300*                                                                 WMGSRP10
023400*                                                                 WMGSRP10
023500***      STATUS-CODES FÜR PRÜFEN DATEI-ZUGRIFFE                   WMGSRP10
023600*                                                                 WMGSRP10
023700     SKIP2                                                        WMGSRP10
023800 01  STATUS-CODES.                                                WMGSRP10
023900     SKIP2                                                        WMGSRP10
024000     05  SCHALTER-WGV4A353       PIC  9(01)      VALUE 0.         WMGSRP10
024100       88  CUR-A353-OK                           VALUE 0.         WMGSRP10
024200       88  CUR-A353-EOF                          VALUE 1.         WMGSRP10
024300       88  CUR-A353-NOT                          VALUE 2.         WMGSRP10
024400       88  CUR-A353-FIR                          VALUE 3.         WMGSRP10
024500       88  CUR-A353-ERR                          VALUE 9.         WMGSRP10
024600*    SKIP2                                                        WMGSRP10
024700*    05  SCHALTER-WGV4B353       PIC  9(01)      VALUE 0.         WMGSRP10
024800*      88  CUR-B353-OK                           VALUE 0.         WMGSRP10
024900*      88  CUR-B353-EOF                          VALUE 1.         WMGSRP10
025000*      88  CUR-B353-NOT                          VALUE 2.         WMGSRP10
025100*      88  CUR-B353-FIR                          VALUE 3.         WMGSRP10
025200*      88  CUR-B353-ERR                          VALUE 9.         WMGSRP10
025300     EJECT                                                        WMGSRP10
025400*                                                                 WMGSRP10
025500***      S T R U K T U R  -  B E S C H R E I B U N G              WMGSRP10
025600*                                                                 WMGSRP10
025700     SKIP3                                                        WMGSRP10
025800*                                                                 WMGSRP10
025900***      VIEW WGV3A353                                            WMGSRP10
026000*                                                                 WMGSRP10
026100     SKIP2                                                        WMGSRP10
026200     EXEC SQL                                                     WMGSRP10
026300       INCLUDE  WGV4A353                                          WMGSRP10
026400     END-EXEC.                                                    WMGSRP10
026500     EJECT                                                        WMGSRP10
026600*                                                                 WMGSRP10
026700***      VIEW WGV3B353                                            WMGSRP10
026800*                                                                 WMGSRP10
026900*    SKIP2                                                        WMGSRP10
027000*    EXEC SQL                                                     WMGSRP10
027100*      INCLUDE  WGV4B353                                          WMGSRP10
027200*    END-EXEC.                                                    WMGSRP10
027300*    EJECT                                                        WMGSRP10
027400*                                                                 WMGSRP10
027500***      ZWISCHENTABELLE FUER ACCESS-AUSWERTUNG                   WMGSRP10
027600*                                                                 WMGSRP10
027700     SKIP2                                                        WMGSRP10
027800     EXEC SQL                                                     WMGSRP10
027900       INCLUDE  WGD4BANL                                          WMGSRP10
028000     END-EXEC.                                                    WMGSRP10
028100     EJECT                                                        WMGSRP10
028200*                                                                 WMGSRP10
028300***      E X T E R N E   D A T E N                                WMGSRP10
028400*                                                                 WMGSRP10
028500     SKIP3                                                        WMGSRP10
028600 LINKAGE SECTION.                                                 WMGSRP10
028700     SKIP3                                                        WMGSRP10
028800     EJECT                                                        WMGSRP10
028900*                                                                 WMGSRP10
029000***      DATEN FüR DAS UTILITY UWGSKVGC                           WMGSRP10
029100*                                                                 WMGSRP10
029200     SKIP2                                                        WMGSRP10
029300     COPY CWGSKVLS.                                               WMGSRP10
029400     EJECT                                                        WMGSRP10
029500*                                                                 WMGSRP10
029600***      OUTPUT-STRUKTUREN DER KONVERTIERTEN GEOS-DATEN           WMGSRP10
029700*                                                                 WMGSRP10
029800     SKIP2                                                        WMGSRP10
029900*                                                                 WMGSRP10
030000***      STRAT-STRUKTUR NR. 11043                                 WMGSRP10
030100*                                                                 WMGSRP10
030200     SKIP2                                                        WMGSRP10
030300 01  CWG11043.                                                    WMGSRP10
030400                                                                  WMGSRP10
030500     COPY  CWG11043.                                              WMGSRP10
030600     EJECT                                                        WMGSRP10
030700*                                                                 WMGSRP10
030800***      D R U C K  -  B E S C H R E I B U N G                    WMGSRP10
030900*                                                                 WMGSRP10
031000     SKIP3                                                        WMGSRP10
031100 REPORT SECTION.                                                  WMGSRP10
031200     SKIP3                                                        WMGSRP10
031300 RD  RD-DRUCK1                                                    WMGSRP10
031400     LINE  LIMIT     132                                          WMGSRP10
031500     HEADING         001                                          WMGSRP10
031600     FIRST DETAIL    006                                          WMGSRP10
031700     LAST  DETAIL    060                                          WMGSRP10
031800     FOOTING         062                                          WMGSRP10
031900     PAGE  LIMIT     070                                          WMGSRP10
032000     CONTROL         REPORT                                       WMGSRP10
032100     OVERFLOW        REPLACE BY ALL '?'                           WMGSRP10
032200     SUM OVERFLOW    REPLACE BY ALL '?'.                          WMGSRP10
032300     SKIP3                                                        WMGSRP10
032400     SKIP3                                                        WMGSRP10
032500     SKIP3                                                        WMGSRP10
032600*                       *  L I S T E N K O P F                    WMGSRP10
032700 01  D01L1     TYPE  PAGE HEADING.                                WMGSRP10
032800     SKIP3                                                        WMGSRP10
032900     05 LINE   001.                                               WMGSRP10
033000     10 COL    001   VALUE  'FEHLERLISTE VOM VORPROGRAMM'.        WMGSRP10
033100     10 COL   +002   VALUE  'ZU REPORT G353 VOM'.                 WMGSRP10
033200     10 COL   +002   PIC     X(010)     SOURCE  DT-DATUM-I.       WMGSRP10
033300     10 COL    092   PIC     X(016)     SOURCE  EMPFNAME.         WMGSRP10
033400     10 COL    110   PIC     X(008)     SOURCE  PROGNAME.         WMGSRP10
033500     10 COL    120   VALUE  'SEITE'.                              WMGSRP10
033600     10 COL    126   PIC     Z(004)9    SOURCE  PAGE-COUNTER      WMGSRP10
033700                                                OF RD-DRUCK1.     WMGSRP10
033800       SKIP3                                                      WMGSRP10
033900     05 LINE  +002.                                               WMGSRP10
034000     10 COL    001   VALUE  'MANDANT'.                            WMGSRP10
034100     10 COL    011   VALUE  'DEPOT-ID'.                           WMGSRP10
034200     10 COL    029   VALUE  'NUMMER'.                             WMGSRP10
034300     10 COL    040   VALUE  'AUSFG-ID'.                           WMGSRP10
034400     10 COL    049   VALUE  'DEPO1-ART'.                          WMGSRP10
034500     10 COL    060   VALUE  'DEPO2-ART'.                          WMGSRP10
034600     10 COL    071   VALUE  'RLZ'.                                WMGSRP10
034700     10 COL    076   VALUE  'MENGE'.                              WMGSRP10
034800     10 COL    094   VALUE  'DOMIZIL'.                            WMGSRP10
034900     10 COL    103   VALUE  'MELDUNG'.                            WMGSRP10
035000       SKIP3                                                      WMGSRP10
035100     05 LINE  +001.                                               WMGSRP10
035200       SKIP3                                                      WMGSRP10
035300       SKIP3                                                      WMGSRP10
035400*                       *  D A T E N Z E I L E                    WMGSRP10
035500 01  D01Z1     TYPE  DETAIL.                                      WMGSRP10
035600       SKIP3                                                      WMGSRP10
035700     05 LINE  +001.                                               WMGSRP10
035800     10 COL    001   PIC     X(008)     SOURCE  HF-MAND1.         WMGSRP10
035900     10 COL    011   PIC     X(016)     SOURCE  HF-DEPOTID.       WMGSRP10
036000     10 COL    029   PIC     9(010)     SOURCE  HF-NUMMER1.       WMGSRP10
036100     10 COL    040   PIC     9(008)     SOURCE  HF-AUSID.         WMGSRP10
036200     10 COL    049   PIC     X(004)     SOURCE  HF-DEPO1ART.      WMGSRP10
036300     10 COL    060   PIC     X(004)     SOURCE  HF-DEPO2ART.      WMGSRP10
036400     10 COL    071   PIC     X(001)     SOURCE  HF-RLZ-TEXT.      WMGSRP10
036500     10 COL    076   PIC     Z(015)9    SOURCE  HF-MENGE1.        WMGSRP10
036600     10 COL    094   PIC     X(004)     SOURCE  HF-DDOM.          WMGSRP10
036700     10 COL    103   PIC     X(028)     SOURCE  HF-MELDUNG.       WMGSRP10
036800       SKIP3                                                      WMGSRP10
036900       SKIP3                                                      WMGSRP10
037000       SKIP3                                                      WMGSRP10
037100*                       *  N U L L M E L D U N G                  WMGSRP10
037200 01  D01E0     TYPE  DETAIL.                                      WMGSRP10
037300       SKIP3                                                      WMGSRP10
037400     05 LINE  +001.                                               WMGSRP10
037500     10 COL    110   VALUE  'KEINE DATEN AUSGEWÄHLT'.             WMGSRP10
037600       SKIP3                                                      WMGSRP10
037700       SKIP3                                                      WMGSRP10
037800       SKIP3                                                      WMGSRP10
037900*                       *  R E P O R T E N D E                    WMGSRP10
038000 01  D01E1     TYPE  REPORT FOOTING.                              WMGSRP10
038100       SKIP3                                                      WMGSRP10
038200     05 LINE  +002.                                               WMGSRP10
038300     10 COL    110   PIC     X(008)     SOURCE  PROGNAME.         WMGSRP10
038400     10 COL    118   VALUE  ' - ENDE'.                            WMGSRP10
038500     EJECT                                                        WMGSRP10
038600*                                                                 WMGSRP10
038700***      P  R  O  Z  E  D  U  R  T  E  I  L                       WMGSRP10
038800*                                                                 WMGSRP10
038900     SKIP3                                                        WMGSRP10
039000 PROCEDURE DIVISION                                               WMGSRP10
039100     .                                                            WMGSRP10
039200     SKIP3                                                        WMGSRP10
039300     EJECT                                                        WMGSRP10
039400*                                                                 WMGSRP10
039500***      H A U P T P R O G R A M M                                WMGSRP10
039600*                                                                 WMGSRP10
039700     SKIP3                                                        WMGSRP10
039800 HAUPTPROGRAMM                                                    WMGSRP10
039900     SECTION.                                                     WMGSRP10
040000                                                                  WMGSRP10
040100     PERFORM  VORLAUF                                             WMGSRP10
040200                                                                  WMGSRP10
040300     MOVE         1                 TO       HF-BANL-ID           WMGSRP10
040400                                                                  WMGSRP10
040500     PERFORM      OPEN-CUR-A353                                   WMGSRP10
040600     PERFORM      FETCH-CUR-A353                                  WMGSRP10
040700                                                                  WMGSRP10
040800     PERFORM      WITH TEST         BEFORE                        WMGSRP10
040900     UNTIL        CUR-A353-EOF                                    WMGSRP10
041000                                                                  WMGSRP10
041100       PERFORM    VERARBEITUNG-VIEW                               WMGSRP10
041200       PERFORM    FETCH-CUR-A353                                  WMGSRP10
041300                                                                  WMGSRP10
041400     END-PERFORM                                                  WMGSRP10
041500                                                                  WMGSRP10
041600     PERFORM      CLOSE-CUR-A353                                  WMGSRP10
041700                                                                  WMGSRP10
041800*    PERFORM      OPEN-CUR-B353                                   WMGSRP10
041900*    PERFORM      FETCH-CUR-B353                                  WMGSRP10
042000*                                                                 WMGSRP10
042100*    PERFORM      WITH TEST         BEFORE                        WMGSRP10
042200*    UNTIL        CUR-B353-EOF                                    WMGSRP10
042300*                                                                 WMGSRP10
042400*      PERFORM    VERARBEITUNG-VIEW                               WMGSRP10
042500*      PERFORM    FETCH-CUR-B353                                  WMGSRP10
042600*                                                                 WMGSRP10
042700*    END-PERFORM                                                  WMGSRP10
042800*                                                                 WMGSRP10
042900*    PERFORM      CLOSE-CUR-B353                                  WMGSRP10
043000                                                                  WMGSRP10
043100                                                                  WMGSRP10
043200     PERFORM  SCHLUSSROUTINE                                      WMGSRP10
043300     MOVE     ZEROES                TO     RETURN-CODE            WMGSRP10
043400     STOP     RUN.                                                WMGSRP10
043500     EJECT                                                        WMGSRP10
043600*                                                                 WMGSRP10
043700***      U N T E R P R O G R A M M E                              WMGSRP10
043800*                                                                 WMGSRP10
043900     SKIP3                                                        WMGSRP10
044000*                                                                 WMGSRP10
044100***      V O R L A U F                                            WMGSRP10
044200*                                                                 WMGSRP10
044300     SKIP3                                                        WMGSRP10
044400 VORLAUF                                                          WMGSRP10
044500     SECTION.                                                     WMGSRP10
044600                                                                  WMGSRP10
044700     PERFORM    FIXDATEN-INITIALISIEREN                           WMGSRP10
044800     SET        ENV-BATCH           TO     TRUE                   WMGSRP10
044900                                                                  WMGSRP10
045000     MOVE      'DCDATI00'           TO     PROGRAMM               WMGSRP10
045100     CALL       PROGRAMM            USING  CDDATI00               WMGSRP10
045200                                                                  WMGSRP10
045300     MOVE      'DRUCK1'             TO     DATASET                WMGSRP10
045400     OPEN       OUTPUT  DRUCK1                                    WMGSRP10
045500     INITIATE   RD-DRUCK1                                         WMGSRP10
045600     PERFORM    MERRDRUK                                          WMGSRP10
045700                                                                  WMGSRP10
045800     INITIALIZE CWGSKV00                                          WMGSRP10
045900                                                                  WMGSRP10
046000     SET        DBCFF-CON           TO     TRUE                   WMGSRP10
046100                                                                  WMGSRP10
046200     MOVE      'DCDB2CAF'           TO     PROGRAMM               WMGSRP10
046300     CALL       PROGRAMM            USING  CDDB2CAF               WMGSRP10
046400                                                                  WMGSRP10
046500     IF         DBCFRC-OKAY                                       WMGSRP10
046600     THEN                                                         WMGSRP10
046700       CONTINUE                                                   WMGSRP10
046800     ELSE                                                         WMGSRP10
046900       DISPLAY "DB2CAF FEHLERHAFT"                                WMGSRP10
047000     END-IF                                                       WMGSRP10
047100                                                                  WMGSRP10
047200     .                                                            WMGSRP10
047300                                                                  WMGSRP10
047400 END-SECTION.                                                     WMGSRP10
047500     EXIT.                                                        WMGSRP10
047600     EJECT                                                        WMGSRP10
047700*                                                                 WMGSRP10
047800***      S C H L U S S R O U T I N E                              WMGSRP10
047900*                                                                 WMGSRP10
048000     SKIP3                                                        WMGSRP10
048100 SCHLUSSROUTINE                                                   WMGSRP10
048200     SECTION.                                                     WMGSRP10
048300                                                                  WMGSRP10
048400     MOVE       'DRUCK1'                    TO     DATASET        WMGSRP10
048500                                                                  WMGSRP10
048600     IF          LINE-COUNTER OF RD-DRUCK1  =      ZERO           WMGSRP10
048700     THEN                                                         WMGSRP10
048800       GENERATE  D01E0                                            WMGSRP10
048900       PERFORM   MERRDRUK                                         WMGSRP10
049000     END-IF                                                       WMGSRP10
049100                                                                  WMGSRP10
049200     TERMINATE   RD-DRUCK1                                        WMGSRP10
049300     PERFORM     MERRDRUK                                         WMGSRP10
049400     CLOSE       DRUCK1                                           WMGSRP10
049500                                                                  WMGSRP10
049600     SET        DBCFF-DIS           TO     TRUE                   WMGSRP10
049700                                                                  WMGSRP10
049800     MOVE       'DCDB2CAF'          TO     PROGRAMM               WMGSRP10
049900     CALL       PROGRAMM            USING  CDDB2CAF               WMGSRP10
050000                                                                  WMGSRP10
050100     IF         DBCFRC-OKAY                                       WMGSRP10
050200     THEN                                                         WMGSRP10
050300       CONTINUE                                                   WMGSRP10
050400     ELSE                                                         WMGSRP10
050500       DISPLAY "DB2CAF FEHLERHAFT"                                WMGSRP10
050600     END-IF                                                       WMGSRP10
050700                                                                  WMGSRP10
050800     .                                                            WMGSRP10
050900                                                                  WMGSRP10
051000 END-SECTION.                                                     WMGSRP10
051100     EXIT.                                                        WMGSRP10
051200     EJECT                                                        WMGSRP10
051300*                                                                 WMGSRP10
051400***      VERARBEITUNG WGV4A353 UND WGV4B353                       WMGSRP10
051500*                                                                 WMGSRP10
051600     SKIP2                                                        WMGSRP10
051700 VERARBEITUNG-VIEW                                                WMGSRP10
051800     SECTION.                                                     WMGSRP10
051900                                                                  WMGSRP10
052000     MOVE           SPACES               TO      HF-BRANCHE       WMGSRP10
052100                                                                  WMGSRP10
052200     IF             HF-VERSTAT1          =       'ANLE'           WMGSRP10
052300     OR             HF-VERSTAT1          =       'ANON'           WMGSRP10
052400     THEN                                                         WMGSRP10
052500       MOVE         'PRIV'               TO       HF-BRANCHE      WMGSRP10
052600     ELSE                                                         WMGSRP10
052700       IF           HF-DEPO1ART          =       'NOST'           WMGSRP10
052800       AND          HF-DEPO2ART          =       'NOST'           WMGSRP10
052900       THEN                                                       WMGSRP10
053000         MOVE       'NOST'               TO       HF-BRANCHE      WMGSRP10
053100       ELSE                                                       WMGSRP10
053200         IF         HF-MAND1             =       'PSK'            WMGSRP10
053300         AND        PSK-TARGET-KIS                                WMGSRP10
053400         THEN                                                     WMGSRP10
053500           PERFORM  BEFUELLEN-CWG11042                            WMGSRP10
053600           PERFORM  AUFRUF-WCGKKP10                               WMGSRP10
053700         ELSE                                                     WMGSRP10
053800           IF       HF-DEPO1ART          =       'AKAG'           WMGSRP10
053900           OR       HF-DEPO1ART          =       'BKAG'           WMGSRP10
054000             MOVE   'KAG'                TO       HF-BRANCHE      WMGSRP10
054100           ELSE                                                   WMGSRP10
054200              PERFORM  AUFRUF-WCGKK061                            WMGSRP10
054300           END-IF                                                 WMGSRP10
054400         END-IF                                                   WMGSRP10
054500       END-IF                                                     WMGSRP10
054600     END-IF                                                       WMGSRP10
054700                                                                  WMGSRP10
054800     IF             HF-BRANCHE           NOT =    SPACES          WMGSRP10
054900     THEN                                                         WMGSRP10
055000       ADD          1                    TO       HF-BANL-ID      WMGSRP10
055100       PERFORM      INSERT-WGD4BANL                               WMGSRP10
055200     END-IF                                                       WMGSRP10
055300                                                                  WMGSRP10
055400     .                                                            WMGSRP10
055500                                                                  WMGSRP10
055600 END-SECTION.                                                     WMGSRP10
055700     EXIT.                                                        WMGSRP10
055800     EJECT                                                        WMGSRP10
055900*                                                                 WMGSRP10
056000***      AUFRUFEN WCGKKP10                                        WMGSRP10
056100*                                                                 WMGSRP10
056200     SKIP2                                                        WMGSRP10
056300 AUFRUF-WCGKKP10                                                  WMGSRP10
056400     SECTION.                                                     WMGSRP10
056500                                                                  WMGSRP10
056600     PERFORM     BEFUELLEN-RAMREC                                 WMGSRP10
056700     SET         K000-RAMREC           TO   ADDRESS OF CWRAMREC   WMGSRP10
056800     SET         K000-STRUKT1          TO   ADDRESS OF CWG11042   WMGSRP10
056900                                                                  WMGSRP10
057000     MOVE        'WCGKKP10'            TO   PROGRAMM              WMGSRP10
057100     CALL        PROGRAMM            USING  KCENV-BATCH           WMGSRP10
057200                                            CWGKK000              WMGSRP10
057300                                                                  WMGSRP10
057400                                                                  WMGSRP10
057500     PERFORM     VERARBEITEN-WCGKKP10-OUTPUT                      WMGSRP10
057600                                                                  WMGSRP10
057700     .                                                            WMGSRP10
057800                                                                  WMGSRP10
057900 END-SECTION.                                                     WMGSRP10
058000     EXIT.                                                        WMGSRP10
058100     EJECT                                                        WMGSRP10
058200*                                                                 WMGSRP10
058300***      BEFüLLEN RAMREC  (ALLGEMEINE GEOS-SCHNITTSTELLE)         WMGSRP10
058400*                                                                 WMGSRP10
058500     SKIP2                                                        WMGSRP10
058600 BEFUELLEN-RAMREC                                                 WMGSRP10
058700     SECTION.                                                     WMGSRP10
058800                                                                  WMGSRP10
058900     MOVE        LOW-VALUE           TO  CWRAMREC                 WMGSRP10
059000     MOVE      X'02'                 TO  RAMREC-PRGTYPE           WMGSRP10
059100     MOVE       'SRR'                TO  RAMREC-HDR               WMGSRP10
059200     MOVE        KV00-GEOS-LEN       TO  RAMREC-SIZE-I            WMGSRP10
059300     MOVE        1                   TO  RAMREC-REC-I             WMGSRP10
059400     ADD         8  TO  LENGTH OF CWG11042  GIVING  HF-LENGTH     WMGSRP10
059500     MOVE        HF-LENGTH           TO  RAMREC-ALLOC             WMGSRP10
059600                                                                  WMGSRP10
059700     SET         RAMREC-PTR-DATA-I   TO  KV00-GEOS-PTR            WMGSRP10
059800     SET         RAMREC-PTR-DATA-O   TO  ADDRESS OF HF-GEOS-DATEN2WMGSRP10
059900                                                                  WMGSRP10
060000     .                                                            WMGSRP10
060100                                                                  WMGSRP10
060200 END-SECTION.                                                     WMGSRP10
060300     EXIT.                                                        WMGSRP10
060400     EJECT                                                        WMGSRP10
060500*                                                                 WMGSRP10
060600***      BEFüLLEN INPUT-STRUKTUREN DER GEOS-MODULE                WMGSRP10
060700*                                                                 WMGSRP10
060800     SKIP2                                                        WMGSRP10
060900 BEFUELLEN-CWG11042                                               WMGSRP10
061000     SECTION.                                                     WMGSRP10
061100                                                                  WMGSRP10
061200     INITIALIZE   CWG11042                                        WMGSRP10
061300                                                                  WMGSRP10
061400     MOVE         11042       TO  WG11042-NR                      WMGSRP10
061500                                                                  WMGSRP10
061600     MOVE        'V'          TO  FUNKTIONSCODE-I OF CWG11042     WMGSRP10
061700     MOVE         'ONBM'      TO  FUNKTIONSCODE   OF CWG11042     WMGSRP10
061800                                                                  WMGSRP10
061900     MOVE        'V'          TO  MAND-ID-I OF CWG11042           WMGSRP10
062000     MOVE         HF-MAND1    TO  MAND-ID   OF CWG11042           WMGSRP10
062100                                                                  WMGSRP10
062200     MOVE        'V'          TO  DEPOT-ID-I OF CWG11042          WMGSRP10
062300     MOVE         HF-DEPOTID  TO  DEPOT-ID   OF CWG11042          WMGSRP10
062400                                                                  WMGSRP10
062500     MOVE        'V'          TO  DEPOT-NR-I OF CWG11042          WMGSRP10
062600     MOVE         HF-NUMMER1  TO  DEPOT-NR   OF CWG11042          WMGSRP10
062700                                                                  WMGSRP10
062800     MOVE        'D'          TO  KONTR-ID-I                      WMGSRP10
062900     MOVE        'D'          TO  KUERZEL-I                       WMGSRP10
063000                                                                  WMGSRP10
063100     INITIALIZE  KV00-WS                                          WMGSRP10
063200     COPY      UWGSKVCG REPLACING ==:STRUKT:== BY ==CWG11042==.   WMGSRP10
063300                                                                  WMGSRP10
063400                                                                  WMGSRP10
063500     SET        KV00-KONV-COPY2GEOS TO  TRUE                      WMGSRP10
063600     SET        KV00-ERG-SPACE-PTR  TO  ADDRESS OF HF-GEOS-DATEN  WMGSRP10
063700     MOVE       100                 TO  KV00-ERG-SPACE-LEN        WMGSRP10
063800                                                                  WMGSRP10
063900     PERFORM    AUFRUF-WCGSKV00                                   WMGSRP10
064000                                                                  WMGSRP10
064100     .                                                            WMGSRP10
064200                                                                  WMGSRP10
064300 END-SECTION.                                                     WMGSRP10
064400     EXIT.                                                        WMGSRP10
064500     EJECT                                                        WMGSRP10
064600*                                                                 WMGSRP10
064700***      VERARBEITEN DER OUTPUT-DATEN VON WCGKKP10                WMGSRP10
064800*                                                                 WMGSRP10
064900     SKIP2                                                        WMGSRP10
065000 VERARBEITEN-WCGKKP10-OUTPUT                                      WMGSRP10
065100     SECTION.                                                     WMGSRP10
065200                                                                  WMGSRP10
065300     SET            KV00-KONV-GEOS2COPY  TO  TRUE                 WMGSRP10
065400     SET            KV00-GEOS-PTR        TO  RAMREC-PTR-DATA-O    WMGSRP10
065500     MOVE           RAMREC-SIZE-O        TO  KV00-GEOS-LEN        WMGSRP10
065600                                                                  WMGSRP10
065700     PERFORM        AUFRUF-WCGSKV00                               WMGSRP10
065800                                                                  WMGSRP10
065900     INITIALIZE     KV00-WS                                       WMGSRP10
066000     PERFORM        READNEXT-INPUT-COPY                           WMGSRP10
066100                                                                  WMGSRP10
066200     PERFORM        WITH TEST  BEFORE                             WMGSRP10
066300     UNTIL          NOT  KV00-GC-OKAY                             WMGSRP10
066400                                                                  WMGSRP10
066500       EVALUATE     KV00-STRUKT-NR                                WMGSRP10
066600                                                                  WMGSRP10
066700         WHEN       11043                                         WMGSRP10
066800           SET      ADDRESS OF CWG11043    TO   KV00-STRUKT-ADR   WMGSRP10
066900           IF       OENB-ANLEGERGR-I       =    'V'               WMGSRP10
067000           THEN                                                   WMGSRP10
067100             MOVE   OENB-ANLEGERGR         TO   HF-BRANCHE        WMGSRP10
067200           END-IF                                                 WMGSRP10
067300                                                                  WMGSRP10
067400         WHEN       OTHER                                         WMGSRP10
067500           CONTINUE                                               WMGSRP10
067600                                                                  WMGSRP10
067700       END-EVALUATE                                               WMGSRP10
067800                                                                  WMGSRP10
067900       PERFORM      READNEXT-INPUT-COPY                           WMGSRP10
068000                                                                  WMGSRP10
068100     END-PERFORM                                                  WMGSRP10
068200                                                                  WMGSRP10
068300     .                                                            WMGSRP10
068400                                                                  WMGSRP10
068500 END-SECTION.                                                     WMGSRP10
068600     EXIT.                                                        WMGSRP10
068700     EJECT                                                        WMGSRP10
068800*                                                                 WMGSRP10
068900***      UTILITY UWGSKVGC: READNEXT COPYBOOK (STRUKT-NR. & ADR.)  WMGSRP10
069000*                                                                 WMGSRP10
069100     SKIP2                                                        WMGSRP10
069200 READNEXT-INPUT-COPY                                              WMGSRP10
069300     SECTION.                                                     WMGSRP10
069400                                                                  WMGSRP10
069500     COPY      UWGSKVGC.                                          WMGSRP10
069600                                                                  WMGSRP10
069700     .                                                            WMGSRP10
069800                                                                  WMGSRP10
069900 END-SECTION.                                                     WMGSRP10
070000     EXIT.                                                        WMGSRP10
070100     EJECT                                                        WMGSRP10
070200*                                                                 WMGSRP10
070300***      AUFRUF WCGSKV00                                          WMGSRP10
070400*                                                                 WMGSRP10
070500     SKIP2                                                        WMGSRP10
070600 AUFRUF-WCGSKV00                                                  WMGSRP10
070700     SECTION.                                                     WMGSRP10
070800                                                                  WMGSRP10
070900     MOVE      'WCGSKV00'             TO   PROGRAMM               WMGSRP10
071000     CALL       PROGRAMM              USING KCENV-BATCH           WMGSRP10
071100                                            CWGSKV00              WMGSRP10
071200                                                                  WMGSRP10
071300                                                                  WMGSRP10
071400     IF    NOT  KV00-RC-OKAY                                      WMGSRP10
071500     AND   NOT  KV00-RC-WARNING                                   WMGSRP10
071600     THEN                                                         WMGSRP10
071700                                                                  WMGSRP10
071800       MOVE     KV00-MELD             TO   MERRUEB                WMGSRP10
071900       PERFORM  MERRLOG                                           WMGSRP10
072000       PERFORM  PROGRAMM-ABBRUCH                                  WMGSRP10
072100                                                                  WMGSRP10
072200     END-IF                                                       WMGSRP10
072300                                                                  WMGSRP10
072400     .                                                            WMGSRP10
072500                                                                  WMGSRP10
072600 END-SECTION.                                                     WMGSRP10
072700     EXIT.                                                        WMGSRP10
072800     EJECT                                                        WMGSRP10
072900*                                                                 WMGSRP10
073000***      AUFRUFEN WCGKK061                                        WMGSRP10
073100*                                                                 WMGSRP10
073200     SKIP2                                                        WMGSRP10
073300 AUFRUF-WCGKK061                                                  WMGSRP10
073400     SECTION.                                                     WMGSRP10
073500                                                                  WMGSRP10
073600     MOVE        HF-SLBERUF            TO   OENACE                WMGSRP10
073700*    MOVE        HF-SLPERSST           TO   A33RFLSLC             WMGSRP10
073800                                                                  WMGSRP10
073900     MOVE        'WCGKK061'            TO   PROGRAMM              WMGSRP10
074000     CALL        PROGRAMM            USING  KCENV-BATCH           WMGSRP10
074100                                            CWGKK061              WMGSRP10
074200                                                                  WMGSRP10
074300                                                                  WMGSRP10
074400     MOVE        SZOENB-ANLEGERGR      TO   HF-BRANCHE            WMGSRP10
074500                                                                  WMGSRP10
074600     .                                                            WMGSRP10
074700                                                                  WMGSRP10
074800 END-SECTION.                                                     WMGSRP10
074900     EXIT.                                                        WMGSRP10
075000     EJECT                                                        WMGSRP10
075100*                                                                 WMGSRP10
075200***      INSERT WGD4BANL                                          WMGSRP10
075300*                                                                 WMGSRP10
075400     SKIP2                                                        WMGSRP10
075500 INSERT-WGD4BANL                                                  WMGSRP10
075600     SECTION.                                                     WMGSRP10
075700                                                                  WMGSRP10
075800     MOVE  'INSERT WGD4BANL'        TO     DB2-ZUGRIFF            WMGSRP10
075900                                                                  WMGSRP10
076000                                                                  WMGSRP10
076100     EXEC SQL                                                     WMGSRP10
076200       INSERT  INTO  WGD4BANL                                     WMGSRP10
076300              (BANL_ID                                            WMGSRP10
076400              ,GA                                                 WMGSRP10
076500              ,AUSFG_ID                                           WMGSRP10
076600              ,RLZ                                                WMGSRP10
076700              ,MENGE                                              WMGSRP10
076800              ,DEVISENDOMIZIL                                     WMGSRP10
076900              ,BRANCHE                                            WMGSRP10
077000              ,WP_ART)                                            WMGSRP10
077100       VALUES (:HF-BANL-ID                                        WMGSRP10
077200              ,:HF-GA1-TEXT                                       WMGSRP10
077300              ,:HF-AUSID                                          WMGSRP10
077400              ,:HF-RLZ-TEXT                                       WMGSRP10
077500              ,:HF-MENGE1                                         WMGSRP10
077600              ,:HF-DDOM                                           WMGSRP10
077700              ,:HF-BRANCHE                                        WMGSRP10
077800              ,:HF-WP-ART)                                        WMGSRP10
077900     END-EXEC                                                     WMGSRP10
078000                                                                  WMGSRP10
078100                                                                  WMGSRP10
078200     EVALUATE     SQLCODE                                         WMGSRP10
078300       WHEN       ZERO                                            WMGSRP10
078400         CONTINUE                                                 WMGSRP10
078500       WHEN       -803                                            WMGSRP10
078600         MOVE     SPACES        TO      HF-MELDUNG                WMGSRP10
078700         MOVE     KC-803        TO      HF-MELDUNG                WMGSRP10
078800         GENERATE D01Z1                                           WMGSRP10
078900         PERFORM  MERRDRUK                                        WMGSRP10
079000       WHEN       OTHER                                           WMGSRP10
079100         MOVE     SPACES        TO      HF-MELDUNG                WMGSRP10
079200         GENERATE D01Z1                                           WMGSRP10
079300         PERFORM  MERRDRUK                                        WMGSRP10
079400         PERFORM  MERRDB2                                         WMGSRP10
079500     END-EVALUATE                                                 WMGSRP10
079600                                                                  WMGSRP10
079700     .                                                            WMGSRP10
079800                                                                  WMGSRP10
079900 END-SECTION.                                                     WMGSRP10
080000     EXIT.                                                        WMGSRP10
080100     EJECT                                                        WMGSRP10
080200*                                                                 WMGSRP10
080300***      S T A N D A R D R O U T I N E N                          WMGSRP10
080400*                                                                 WMGSRP10
080500     SKIP3                                                        WMGSRP10
080600*---------------------------------------------------------------* WMGSRP10
080700*    *** ACHTUNG ***                                            * WMGSRP10
080800*    AB DIESEM ZEITPUNKT SIND NUR MEHR STANDARD-ROUTINEN ZU     * WMGSRP10
080900*    KODIEREN, DIE   K E I N E   APPLIKATIONSSPEZIFISCHE        * WMGSRP10
081000*    LOGIK ENTHALTEN DÜRFEN.                                    * WMGSRP10
081100*---------------------------------------------------------------* WMGSRP10
081200     SKIP3                                                        WMGSRP10
081300*                                                                 WMGSRP10
081400***      FIXDATEN INITIALISIEREN                                  WMGSRP10
081500*                                                                 WMGSRP10
081600     SKIP2                                                        WMGSRP10
081700 FIXDATEN-INITIALISIEREN                                          WMGSRP10
081800     SECTION.                                                     WMGSRP10
081900                                                                  WMGSRP10
082000     COPY      UJTFIXD.                                           WMGSRP10
082100     .                                                            WMGSRP10
082200                                                                  WMGSRP10
082300 END-SECTION.                                                     WMGSRP10
082400     EXIT.                                                        WMGSRP10
082500     EJECT                                                        WMGSRP10
082600*                                                                 WMGSRP10
082700***      DEFINIEREN CURSOR CUR-A353                               WMGSRP10
082800*                                                                 WMGSRP10
082900     SKIP2                                                        WMGSRP10
083000     EXEC SQL                                                     WMGSRP10
083100       DECLARE       CUR-A353                                     WMGSRP10
083200         CURSOR FOR                                               WMGSRP10
083300           SELECT    GA1,                                         WMGSRP10
083400                     DDOM,                                        WMGSRP10
083500                     MAND1,                                       WMGSRP10
083600                     DEPOT_ID1,                                   WMGSRP10
083700                     NUMMER1,                                     WMGSRP10
083800                     AUSFG_ID,                                    WMGSRP10
083900                     MENGE1,                                      WMGSRP10
084000                     SL_PERSST,                                   WMGSRP10
084100                     SL_BERUF,                                    WMGSRP10
084200                     VERTRAUL_STATUS1,                            WMGSRP10
084300                     DEPO1_ART,                                   WMGSRP10
084400                     DEPO2_ART,                                   WMGSRP10
084500                     RLZ,                                         WMGSRP10
084600                     WP_ART                                       WMGSRP10
084700             FROM    WGV4A353                                     WMGSRP10
084800     END-EXEC.                                                    WMGSRP10
084900     EJECT                                                        WMGSRP10
085000*                                                                 WMGSRP10
085100***      ERÖFFNEN CURSOR CUR-A353                                 WMGSRP10
085200*                                                                 WMGSRP10
085300     SKIP2                                                        WMGSRP10
085400 OPEN-CUR-A353                                                    WMGSRP10
085500     SECTION.                                                     WMGSRP10
085600                                                                  WMGSRP10
085700     MOVE  'OPEN CUR-A353 '         TO     DB2-ZUGRIFF            WMGSRP10
085800                                                                  WMGSRP10
085900                                                                  WMGSRP10
086000     EXEC SQL                                                     WMGSRP10
086100       OPEN       CUR-A353                                        WMGSRP10
086200     END-EXEC                                                     WMGSRP10
086300                                                                  WMGSRP10
086400                                                                  WMGSRP10
086500     EVALUATE     SQLCODE                                         WMGSRP10
086600       WHEN       ZERO                                            WMGSRP10
086700         CONTINUE                                                 WMGSRP10
086800       WHEN       OTHER                                           WMGSRP10
086900         PERFORM  MERRDB2                                         WMGSRP10
087000         PERFORM  PROGRAMM-ABBRUCH                                WMGSRP10
087100     END-EVALUATE                                                 WMGSRP10
087200                                                                  WMGSRP10
087300     .                                                            WMGSRP10
087400                                                                  WMGSRP10
087500 END-SECTION.                                                     WMGSRP10
087600     EXIT.                                                        WMGSRP10
087700     EJECT                                                        WMGSRP10
087800*                                                                 WMGSRP10
087900***      LESEN CUR-A353                                           WMGSRP10
088000*                                                                 WMGSRP10
088100     SKIP2                                                        WMGSRP10
088200 FETCH-CUR-A353                                                   WMGSRP10
088300     SECTION.                                                     WMGSRP10
088400                                                                  WMGSRP10
088500     MOVE  'FETCH CUR-A353'         TO     DB2-ZUGRIFF            WMGSRP10
088600                                                                  WMGSRP10
088700                                                                  WMGSRP10
088800     EXEC SQL                                                     WMGSRP10
088900       FETCH      CUR-A353                                        WMGSRP10
089000         INTO    :HF-GA1-TEXT,                                    WMGSRP10
089100                 :HF-DDOM      :HF-IND-DDOM,                      WMGSRP10
089200                 :HF-MAND1,                                       WMGSRP10
089300                 :HF-DEPOTID,                                     WMGSRP10
089400                 :HF-NUMMER1,                                     WMGSRP10
089500                 :HF-AUSID,                                       WMGSRP10
089600                 :HF-MENGE1,                                      WMGSRP10
089700                 :HF-SLPERSST  :HF-IND-SL-PERSST,                 WMGSRP10
089800                 :HF-SLBERUF   :HF-IND-SL-BERUF,                  WMGSRP10
089900                 :HF-VERSTAT1,                                    WMGSRP10
090000                 :HF-DEPO1ART,                                    WMGSRP10
090100                 :HF-DEPO2ART,                                    WMGSRP10
090200                 :HF-RLZ-TEXT  :HF-IND-RLZ,                       WMGSRP10
090300                 :HF-WP-ART                                       WMGSRP10
090400     END-EXEC                                                     WMGSRP10
090500                                                                  WMGSRP10
090600                                                                  WMGSRP10
090700     EVALUATE     SQLCODE                                         WMGSRP10
090800       WHEN       ZERO                                            WMGSRP10
090900         SET      CUR-A353-OK       TO      TRUE                  WMGSRP10
091000       WHEN      +100                                             WMGSRP10
091100         SET      CUR-A353-EOF      TO      TRUE                  WMGSRP10
091200       WHEN       OTHER                                           WMGSRP10
091300         PERFORM  MERRDB2                                         WMGSRP10
091400         PERFORM  PROGRAMM-ABBRUCH                                WMGSRP10
091500     END-EVALUATE                                                 WMGSRP10
091600                                                                  WMGSRP10
091700     .                                                            WMGSRP10
091800                                                                  WMGSRP10
091900 END-SECTION.                                                     WMGSRP10
092000     EXIT.                                                        WMGSRP10
092100     EJECT                                                        WMGSRP10
092200*                                                                 WMGSRP10
092300***      SCHLIESSEN CURSOR CUR-A353                               WMGSRP10
092400*                                                                 WMGSRP10
092500     SKIP2                                                        WMGSRP10
092600 CLOSE-CUR-A353                                                   WMGSRP10
092700     SECTION.                                                     WMGSRP10
092800                                                                  WMGSRP10
092900     MOVE  'CLOSE CUR-A353'         TO     DB2-ZUGRIFF            WMGSRP10
093000                                                                  WMGSRP10
093100                                                                  WMGSRP10
093200     EXEC SQL                                                     WMGSRP10
093300       CLOSE      CUR-A353                                        WMGSRP10
093400     END-EXEC                                                     WMGSRP10
093500                                                                  WMGSRP10
093600                                                                  WMGSRP10
093700     EVALUATE     SQLCODE                                         WMGSRP10
093800       WHEN       ZERO                                            WMGSRP10
093900         CONTINUE                                                 WMGSRP10
094000       WHEN       OTHER                                           WMGSRP10
094100         PERFORM  MERRDB2                                         WMGSRP10
094200         PERFORM  PROGRAMM-ABBRUCH                                WMGSRP10
094300     END-EVALUATE                                                 WMGSRP10
094400                                                                  WMGSRP10
094500     .                                                            WMGSRP10
094600                                                                  WMGSRP10
094700 END-SECTION.                                                     WMGSRP10
094800     EXIT.                                                        WMGSRP10
094900     EJECT                                                        WMGSRP10
095000*                                                                 WMGSRP10
095100***      DEFINIEREN CURSOR CUR-B353                               WMGSRP10
095200*                                                                 WMGSRP10
095300*    SKIP2                                                        WMGSRP10
095400*    EXEC SQL                                                     WMGSRP10
095500*      DECLARE       CUR-B353                                     WMGSRP10
095600*        CURSOR FOR                                               WMGSRP10
095700*          SELECT    GA1,                                         WMGSRP10
095800*                    DDOM,                                        WMGSRP10
095900*                    MAND1,                                       WMGSRP10
096000*                    DEPOT_ID1,                                   WMGSRP10
096100*                    NUMMER1,                                     WMGSRP10
096200*                    AUSFG_ID,                                    WMGSRP10
096300*                    MENGE1,                                      WMGSRP10
096400*                    SL_PERSST,                                   WMGSRP10
096500*                    SL_BERUF,                                    WMGSRP10
096600*                    VERTRAUL_STATUS1,                            WMGSRP10
096700*                    DEPO1_ART,                                   WMGSRP10
096800*                    DEPO2_ART,                                   WMGSRP10
096900*                    RLZ                                          WMGSRP10
097000*            FROM    WGV4B353                                     WMGSRP10
097100*    END-EXEC.                                                    WMGSRP10
097200*    EJECT                                                        WMGSRP10
097300*                                                                 WMGSRP10
097400***      ERÖFFNEN CURSOR CUR-B353                                 WMGSRP10
097500*                                                                 WMGSRP10
097600*    SKIP2                                                        WMGSRP10
097700*OPEN-CUR-B353                                                    WMGSRP10
097800*    SECTION.                                                     WMGSRP10
097900*                                                                 WMGSRP10
098000*    MOVE  'OPEN CUR-B353 '         TO     DB2-ZUGRIFF            WMGSRP10
098100*                                                                 WMGSRP10
098200*                                                                 WMGSRP10
098300*    EXEC SQL                                                     WMGSRP10
098400*      OPEN       CUR-B353                                        WMGSRP10
098500*    END-EXEC                                                     WMGSRP10
098600*                                                                 WMGSRP10
098700*                                                                 WMGSRP10
098800*    EVALUATE     SQLCODE                                         WMGSRP10
098900*      WHEN       ZERO                                            WMGSRP10
099000*        CONTINUE                                                 WMGSRP10
099100*      WHEN       OTHER                                           WMGSRP10
099200*        PERFORM  MERRDB2                                         WMGSRP10
099300*        PERFORM  PROGRAMM-ABBRUCH                                WMGSRP10
099400*    END-EVALUATE                                                 WMGSRP10
099500*                                                                 WMGSRP10
099600*    .                                                            WMGSRP10
099700*                                                                 WMGSRP10
099800*END-SECTION.                                                     WMGSRP10
099900*    EXIT.                                                        WMGSRP10
100000*    EJECT                                                        WMGSRP10
100100*                                                                 WMGSRP10
100200***      LESEN CUR-B353                                           WMGSRP10
100300*                                                                 WMGSRP10
100400*    SKIP2                                                        WMGSRP10
100500*FETCH-CUR-B353                                                   WMGSRP10
100600*    SECTION.                                                     WMGSRP10
100700*                                                                 WMGSRP10
100800*    MOVE  'FETCH CUR-B353'         TO     DB2-ZUGRIFF            WMGSRP10
100900*                                                                 WMGSRP10
101000*                                                                 WMGSRP10
101100*    EXEC SQL                                                     WMGSRP10
101200*      FETCH      CUR-B353                                        WMGSRP10
101300*        INTO    :HF-GA1-TEXT,                                    WMGSRP10
101400*                :HF-DDOM      :HF-IND-DDOM,                      WMGSRP10
101500*                :HF-MAND1,                                       WMGSRP10
101600*                :HF-DEPOTID,                                     WMGSRP10
101700*                :HF-NUMMER1,                                     WMGSRP10
101800*                :HF-AUSID,                                       WMGSRP10
101900*                :HF-MENGE1,                                      WMGSRP10
102000*                :HF-SLPERSST  :HF-IND-SL-PERSST,                 WMGSRP10
102100*                :HF-SLBERUF   :HF-IND-SL-BERUF,                  WMGSRP10
102200*                :HF-VERSTAT1,                                    WMGSRP10
102300*                :HF-DEPO1ART,                                    WMGSRP10
102400*                :HF-DEPO2ART,                                    WMGSRP10
102500*                :HF-RLZ-TEXT  :HF-IND-RLZ                        WMGSRP10
102600*    END-EXEC                                                     WMGSRP10
102700*                                                                 WMGSRP10
102800*                                                                 WMGSRP10
102900*    EVALUATE     SQLCODE                                         WMGSRP10
103000*      WHEN       ZERO                                            WMGSRP10
103100*        SET      CUR-B353-OK       TO     TRUE                   WMGSRP10
103200*      WHEN      +100                                             WMGSRP10
103300*        SET      CUR-B353-EOF      TO     TRUE                   WMGSRP10
103400*      WHEN       OTHER                                           WMGSRP10
103500*        PERFORM  MERRDB2                                         WMGSRP10
103600*        PERFORM  PROGRAMM-ABBRUCH                                WMGSRP10
103700*    END-EVALUATE                                                 WMGSRP10
103800*                                                                 WMGSRP10
103900*    .                                                            WMGSRP10
104000*                                                                 WMGSRP10
104100*END-SECTION.                                                     WMGSRP10
104200*    EXIT.                                                        WMGSRP10
104300*    EJECT                                                        WMGSRP10
104400*                                                                 WMGSRP10
104500***      SCHLIESSEN CURSOR CUR-B353                               WMGSRP10
104600*                                                                 WMGSRP10
104700*    SKIP2                                                        WMGSRP10
104800*CLOSE-CUR-B353                                                   WMGSRP10
104900*    SECTION.                                                     WMGSRP10
105000*                                                                 WMGSRP10
105100*    MOVE  'CLOSE CUR-B353'         TO     DB2-ZUGRIFF            WMGSRP10
105200*                                                                 WMGSRP10
105300*                                                                 WMGSRP10
105400*    EXEC SQL                                                     WMGSRP10
105500*      CLOSE      CUR-B353                                        WMGSRP10
105600*    END-EXEC                                                     WMGSRP10
105700*                                                                 WMGSRP10
105800*                                                                 WMGSRP10
105900*    EVALUATE     SQLCODE                                         WMGSRP10
106000*      WHEN       ZERO                                            WMGSRP10
106100*        CONTINUE                                                 WMGSRP10
106200*      WHEN       OTHER                                           WMGSRP10
106300*        PERFORM  MERRDB2                                         WMGSRP10
106400*        PERFORM  PROGRAMM-ABBRUCH                                WMGSRP10
106500*    END-EVALUATE                                                 WMGSRP10
106600*                                                                 WMGSRP10
106700*    .                                                            WMGSRP10
106800*                                                                 WMGSRP10
106900*END-SECTION.                                                     WMGSRP10
107000*    EXIT.                                                        WMGSRP10
107100*    EJECT                                                        WMGSRP10
107200*                                                                 WMGSRP10
107300***      AUFRUFEN STANDARD FEHLERROUTINEN                         WMGSRP10
107400*                                                                 WMGSRP10
107500     SKIP2                                                        WMGSRP10
107600     METEX-ERROR                                                  WMGSRP10
107700       DB2                                                        WMGSRP10
107800       REPORT                                                     WMGSRP10
107900     END-METEX                                                    WMGSRP10
108000     EJECT                                                        WMGSRP10
108100*                                                                 WMGSRP10
108200***      PROGRAMMABBRUCH                                          WMGSRP10
108300*                                                                 WMGSRP10
108400     SKIP2                                                        WMGSRP10
108500 PROGRAMM-ABBRUCH                                                 WMGSRP10
108600     SECTION.                                                     WMGSRP10
108700                                                                  WMGSRP10
108800     DISPLAY   PROGNAME,                                          WMGSRP10
108900              ' ABEND: FEHLERHINWEIS AUF SYSPRINT BEACHTEN'       WMGSRP10
109000       UPON    CONSOLE                                            WMGSRP10
109100                                                                  WMGSRP10
109200                                                                  WMGSRP10
109300     EVALUATE  TRUE                                               WMGSRP10
109400                                                                  WMGSRP10
109500       WHEN    DUMP-PRINT                                         WMGSRP10
109600         MOVE  3001                 TO     DUMP-CODE              WMGSRP10
109700         MOVE 'ILBOABN0'            TO     PROGRAMM               WMGSRP10
109800         CALL  PROGRAMM             USING  DUMP-CODE              WMGSRP10
109900                                                                  WMGSRP10
110000       WHEN    OTHER                                              WMGSRP10
110100         MOVE  3001                 TO     RETURN-CODE            WMGSRP10
110200         STOP  RUN                                                WMGSRP10
110300                                                                  WMGSRP10
110400     END-EVALUATE                                                 WMGSRP10
110500                                                                  WMGSRP10
110600     .                                                            WMGSRP10
110700                                                                  WMGSRP10
110800     SKIP3                                                        WMGSRP10
110900     SKIP3                                                        WMGSRP10
111000     SKIP3                                                        WMGSRP10
111100*                                                                 WMGSRP10
111200***      Q U E L L E N P R O G R A M M E N D E                    WMGSRP10
111300*                                                                 WMGSRP10
111400     SKIP3                                                        WMGSRP10
111500 END PROGRAM  WMGSRP10.                                           WMGSRP10
