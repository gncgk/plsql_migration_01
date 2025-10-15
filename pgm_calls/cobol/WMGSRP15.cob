000100*                                                                 WMGSRP15
000200***      E  R  K  E  N  N  U  N  G  S  T  E  I  L                 WMGSRP15
000300*                                                                 WMGSRP15
000400     SKIP3                                                        WMGSRP15
000500 IDENTIFICATION DIVISION.                                         WMGSRP15
000600 PROGRAM-ID.                     WMGSRP15.                        WMGSRP15
000700     SKIP3                                                        WMGSRP15
000800*                                                                 WMGSRP15
000900*    ERSTELLT VON:     OSSM/CAFOUREK BERNHARD                     WMGSRP15
001000*    ERSTELLT AM :     10.01.2003                                 WMGSRP15
001100*                                                                 WMGSRP15
001200*    BESCHREIBUNG:     DAS PROGRAMM LIEST 1 DATENPOOL VIEW  AUS   WMGSRP15
001300*                      UND BEFUELLT EINE ZWISCHENTABELLE FUER     WMGSRP15
001400*                      EINE ACCESS-AUSWERTUNG.                    WMGSRP15
001500*                                                                 WMGSRP15
001510***  LZ, 20.07.04:     CR001: SPEZIELLES MAPPING                          
001520***                           OENACE FUER KAGS                            
001600*                                                                 WMGSRP15
001700*                                                                 WMGSRP15
001800     SKIP3                                                        WMGSRP15
001900 TITLE 'VORPROGRAMM ZU REPORT G455                              ' WMGSRP15
002000     SKIP3                                                        WMGSRP15
002100*                                                                 WMGSRP15
002200***      M  A  S  C  H  I  N  E  N  T  E  I  L                    WMGSRP15
002300*                                                                 WMGSRP15
002400     SKIP3                                                        WMGSRP15
002500 ENVIRONMENT DIVISION.                                            WMGSRP15
002600     SKIP3                                                        WMGSRP15
002700*                                                                 WMGSRP15
002800***      H A R D W A R E  -  B E S C H R E I B U N G              WMGSRP15
002900*                                                                 WMGSRP15
003000     SKIP3                                                        WMGSRP15
003100 CONFIGURATION SECTION.                                           WMGSRP15
003200     SKIP3                                                        WMGSRP15
003300 SOURCE-COMPUTER.                                                 WMGSRP15
003400     IBM-370                                                      WMGSRP15
003500     .                                                            WMGSRP15
003600 OBJECT-COMPUTER.                                                 WMGSRP15
003700     IBM-370                                                      WMGSRP15
003800     .                                                            WMGSRP15
003900 SPECIAL-NAMES.                                                   WMGSRP15
004000     CONSOLE           IS   CONSOLE                               WMGSRP15
004100     DECIMAL-POINT     IS   COMMA                                 WMGSRP15
004200     .                                                            WMGSRP15
004300     EJECT                                                        WMGSRP15
004400*                                                                 WMGSRP15
004500***      D A T E I  -  S T E U E R U N G                          WMGSRP15
004600*                                                                 WMGSRP15
004700     SKIP3                                                        WMGSRP15
004800 INPUT-OUTPUT SECTION.                                            WMGSRP15
004900     SKIP3                                                        WMGSRP15
005000 FILE-CONTROL.                                                    WMGSRP15
005100     SKIP2                                                        WMGSRP15
005200     SELECT  DRUCK1  ASSIGN  TO  DRUCK1                           WMGSRP15
005300       ORGANIZATION  SEQUENTIAL                                   WMGSRP15
005400       ACCESS        SEQUENTIAL                                   WMGSRP15
005500       FILE STATUS   FILE-STATUS-CODE.                            WMGSRP15
005600     SKIP2                                                        WMGSRP15
005700     EJECT                                                        WMGSRP15
005800*                                                                 WMGSRP15
005900***      D  A  T  E  N  T  E  I  L                                WMGSRP15
006000*                                                                 WMGSRP15
006100     SKIP3                                                        WMGSRP15
006200 DATA DIVISION.                                                   WMGSRP15
006300     SKIP3                                                        WMGSRP15
006400*                                                                 WMGSRP15
006500***      D A T E I  -  B E S C H R E I B U N G                    WMGSRP15
006600*                                                                 WMGSRP15
006700     SKIP3                                                        WMGSRP15
006800 FILE SECTION.                                                    WMGSRP15
006900     SKIP3                                                        WMGSRP15
007000 FD  DRUCK1                                                       WMGSRP15
007100     BLOCK   CONTAINS  000  CHARACTERS                            WMGSRP15
007200     RECORD  CONTAINS  132  CHARACTERS                            WMGSRP15
007300     RECORDING  MODE   F                                          WMGSRP15
007400     REPORT            RD-DRUCK1.                                 WMGSRP15
007500     EJECT                                                        WMGSRP15
007600*                                                                 WMGSRP15
007700***      D A T E N  -  B E S C H R E I B U N G                    WMGSRP15
007800*                                                                 WMGSRP15
007900     SKIP3                                                        WMGSRP15
008000 WORKING-STORAGE SECTION.                                         WMGSRP15
008100     SKIP3                                                        WMGSRP15
008200     REPLACE  =='DSNHLI'==  BY  =='DSNHLI2'==.                    WMGSRP15
008300*                                                                 WMGSRP15
008400***      ALLGEMEINE FELDER                                        WMGSRP15
008500*                                                                 WMGSRP15
008600     SKIP2                                                        WMGSRP15
008700 01  CJTFIXD.                                                     WMGSRP15
008800                                                                  WMGSRP15
008900     COPY  CJTFIXD  REPLACING  'PROGNAME' BY 'WMGSRP15'.          WMGSRP15
009000     EJECT                                                        WMGSRP15
009100*                                                                 WMGSRP15
009200***      DB2 - COMMUNICATION-AREA                                 WMGSRP15
009300*                                                                 WMGSRP15
009400     SKIP2                                                        WMGSRP15
009500     EXEC SQL                                                     WMGSRP15
009600       INCLUDE  SQLCA                                             WMGSRP15
009700     END-EXEC.                                                    WMGSRP15
009800     EJECT                                                        WMGSRP15
009900*                                                                 WMGSRP15
010000***      PARAMETERLEISTE DCDATI00  -  DATUMS-ERMITTLUNG           WMGSRP15
010100*                                                                 WMGSRP15
010200     SKIP2                                                        WMGSRP15
010300 01  CDDATI00.                                                    WMGSRP15
010400                                                                  WMGSRP15
010500     COPY  CDDATI00.                                              WMGSRP15
010600     EJECT                                                        WMGSRP15
010700*                                                                 WMGSRP15
010800***      PARAMETERLEISTE DCTE**** -  DATUMS-BERECHNUNG            WMGSRP15
010900*                                                                 WMGSRP15
011000     SKIP2                                                        WMGSRP15
011100     COPY  CDTERMPA.                                              WMGSRP15
011200     EJECT                                                        WMGSRP15
011300*                                                                 WMGSRP15
011400***      PARAMETERLEISTE CWGKK061                                 WMGSRP15
011500*                                                                 WMGSRP15
011600     SKIP2                                                        WMGSRP15
011700 01  CWGKK061.                                                    WMGSRP15
011800                                                                  WMGSRP15
011900     COPY  CWGKK061.                                              WMGSRP15
012000     EJECT                                                        WMGSRP15
012100*                                                                 WMGSRP15
012200***      PARAMETERLEISTE CWGKK000  -  AUFRUF MANDANTENPROGRAMME   WMGSRP15
012300*                                                                 WMGSRP15
012400     SKIP2                                                        WMGSRP15
012500 01  CWGKK000.                                                    WMGSRP15
012600                                                                  WMGSRP15
012700     COPY  CWGKK000.                                              WMGSRP15
012800     EJECT                                                        WMGSRP15
012900*                                                                 WMGSRP15
013000***      PARAMETERLEISTE CWG11042                                 WMGSRP15
013100*                                                                 WMGSRP15
013200     SKIP2                                                        WMGSRP15
013300 01  CWG11042.                                                    WMGSRP15
013400                                                                  WMGSRP15
013500     COPY  CWG11042.                                              WMGSRP15
013600     EJECT                                                        WMGSRP15
013700*                                                                 WMGSRP15
013800***      CALL ATTACHEMENT FACILITY                                WMGSRP15
013900*                                                                 WMGSRP15
014000 01  CDDB2CAF.                                                    WMGSRP15
014100                                                                  WMGSRP15
014200     COPY  CDDB2CAF.                                              WMGSRP15
014300     EJECT                                                        WMGSRP15
014400*                                                                 WMGSRP15
014500***      GENERELLE PARAMETERLEISTE DER GEOS-ROUTINEN              WMGSRP15
014600*                                                                 WMGSRP15
014700     SKIP2                                                        WMGSRP15
014800 01  CWRAMREC.                                                    WMGSRP15
014900                                                                  WMGSRP15
015000     COPY  CWRAMREC.                                              WMGSRP15
015100     EJECT                                                        WMGSRP15
015200*                                                                 WMGSRP15
015300***      PARAMETERLEISTE WCGSKV00  (DATENKONVERTIERUNG)           WMGSRP15
015400*                                                                 WMGSRP15
015500     SKIP2                                                        WMGSRP15
015600 01  CWGSKV00.                                                    WMGSRP15
015700                                                                  WMGSRP15
015800     COPY  CWGSKV00.                                              WMGSRP15
015900     EJECT                                                        WMGSRP15
016000*                                                                 WMGSRP15
016100***      DATEN FüR DIE UTILITIES UWGSKVCG, UWGSKVGC               WMGSRP15
016200*                                                                 WMGSRP15
016300     SKIP2                                                        WMGSRP15
016400 01  CWGSKVWS.                                                    WMGSRP15
016500                                                                  WMGSRP15
016600     COPY CWGSKVWS.                                               WMGSRP15
016700     EJECT                                                        WMGSRP15
016710*** GEOS-ALLEGRO INTEGRATION - BEGIN - LZ                                 
016720*                                                                         
016730***      PARAMETERLEISTE CWGKA000 - PROGRAMMAUSWAHL PSK                   
016740*                                                                         
016750 01  CWGKA000.                                                            
016760     COPY  CWGKA000.                                                      
016770     EJECT                                                                
016780*** GEOS-ALLEGRO INTEGRATION - END - LZ                                   
016800*                                                                 WMGSRP15
016900***      GEOS-DATEN                                               WMGSRP15
017000*                                                                 WMGSRP15
017100 01  HF-GEOS-DATEN.                                               WMGSRP15
017200   05  HF-GEOS-DATEN-LEN        PIC S9(004)  BINARY.              WMGSRP15
017300   05  HF-GEOS-DATEN-TEXT       PIC  X(1000).                     WMGSRP15
017400 01  HF-GEOS-DATEN2.                                              WMGSRP15
017500   05  HF-GEOS-DATEN2-LEN       PIC S9(004)  BINARY.              WMGSRP15
017600   05  HF-GEOS-DATEN2-TEXT      PIC  X(1000).                     WMGSRP15
017700*                                                                 WMGSRP15
017800***      HILFSFELDER UND KONSTANTE.                               WMGSRP15
017900*                                                                 WMGSRP15
018000     SKIP2                                                        WMGSRP15
018100 01  HILF-UND-KONST.                                              WMGSRP15
018200                                                                  WMGSRP15
018300*                       *  HILFSFELDER ZUR STRING-BEARBEITUNG     WMGSRP15
018400     05  HF-MAND                 PIC  X(008).                     WMGSRP15
018500     05  HF-DEPOTID              PIC  X(016).                     WMGSRP15
018600     05  HF-DEPOTNR              PIC  X(011).                     WMGSRP15
018601***, LZ, CR001, ADD                                                       
018610     05  HF-DEPOTART             PIC  X(004).                     WMGSRP15
018700     05  HF-VOLUMEN              USAGE COMP-2.                    WMGSRP15
018800     05  HF-VERSTAT              PIC  X(004).                     WMGSRP15
018900     05  HF-BERUF.                                                WMGSRP15
018910       10  HF-BERUF-LEN          PIC S9(004) USAGE COMP.                  
018920       10  HF-BERUF-TEXT         PIC  X(008).                             
019000     05  HF-PERSST.                                               WMGSRP15
019010       10  HF-PERSST-LEN         PIC S9(004) USAGE COMP.                  
019020       10  HF-PERSST-TEXT        PIC  X(002).                             
019100     05  HF-BRANCHE              PIC  X(004).                     WMGSRP15
019200     05  HF-MELDUNG              PIC  X(028).                     WMGSRP15
019300                                                                  WMGSRP15
019400     05  HF-LENGTH               PIC S9(004) BINARY VALUE ZEROES. WMGSRP15
019500                                                                  WMGSRP15
019600*                       *  KONSTANTE                              WMGSRP15
019700     05  KC-803                  PIC  X(013)                      WMGSRP15
019800                 VALUE 'DUPLICATE KEY'.                           WMGSRP15
019900                                                                  WMGSRP15
020000     SKIP3                                                        WMGSRP15
020100     SKIP3                                                        WMGSRP15
020200                                                                  WMGSRP15
020300*                       *  KONSTANTE                              WMGSRP15
020400     05  KC-MELD01               PIC  X(080).                     WMGSRP15
020500     EJECT                                                        WMGSRP15
020600*                                                                 WMGSRP15
020700***      D A T E I  -  V E R A R B E I T U N G                    WMGSRP15
020800*                                                                 WMGSRP15
020900*                                                                 WMGSRP15
021000***      STATUS-CODES FÜR PRÜFEN DATEI-ZUGRIFFE                   WMGSRP15
021100*                                                                 WMGSRP15
021200     SKIP2                                                        WMGSRP15
021300 01  STATUS-CODES.                                                WMGSRP15
021400     SKIP2                                                        WMGSRP15
021500     05  SCHALTER-WGV4A455       PIC  9(01)      VALUE 0.         WMGSRP15
021600       88  CUR-A455-OK                           VALUE 0.         WMGSRP15
021700       88  CUR-A455-EOF                          VALUE 1.         WMGSRP15
021800       88  CUR-A455-NOT                          VALUE 2.         WMGSRP15
021900       88  CUR-A455-FIR                          VALUE 3.         WMGSRP15
022000       88  CUR-A455-ERR                          VALUE 9.         WMGSRP15
022100     EJECT                                                        WMGSRP15
022200*                                                                 WMGSRP15
022300***      S T R U K T U R  -  B E S C H R E I B U N G              WMGSRP15
022400*                                                                 WMGSRP15
022500     SKIP3                                                        WMGSRP15
022600*                                                                 WMGSRP15
022700***      VIEW WGV3A455                                            WMGSRP15
022800*                                                                 WMGSRP15
022900     SKIP2                                                        WMGSRP15
023000     EXEC SQL                                                     WMGSRP15
023100       INCLUDE  WGV4A455                                          WMGSRP15
023200     END-EXEC.                                                    WMGSRP15
023300     EJECT                                                        WMGSRP15
023400*                                                                 WMGSRP15
023500***      ZWISCHENTABELLE FUER ACCESS-AUSWERTUNG                   WMGSRP15
023600*                                                                 WMGSRP15
023700     SKIP2                                                        WMGSRP15
023800     EXEC SQL                                                     WMGSRP15
023900       INCLUDE  WGD4ANGR                                          WMGSRP15
024000     END-EXEC.                                                    WMGSRP15
024100     EJECT                                                        WMGSRP15
024200*                                                                 WMGSRP15
024300***      E X T E R N E   D A T E N                                WMGSRP15
024400*                                                                 WMGSRP15
024500     SKIP3                                                        WMGSRP15
024600 LINKAGE SECTION.                                                 WMGSRP15
024700     SKIP3                                                        WMGSRP15
024800     EJECT                                                        WMGSRP15
024900*                                                                 WMGSRP15
025000***      DATEN FüR DAS UTILITY UWGSKVGC                           WMGSRP15
025100*                                                                 WMGSRP15
025200     SKIP2                                                        WMGSRP15
025300     COPY CWGSKVLS.                                               WMGSRP15
025400     EJECT                                                        WMGSRP15
025500*                                                                 WMGSRP15
025600***      OUTPUT-STRUKTUREN DER KONVERTIERTEN GEOS-DATEN           WMGSRP15
025700*                                                                 WMGSRP15
025800     SKIP2                                                        WMGSRP15
025900*                                                                 WMGSRP15
026000***      STRAT-STRUKTUR NR. 11043                                 WMGSRP15
026100*                                                                 WMGSRP15
026200     SKIP2                                                        WMGSRP15
026300 01  CWG11043.                                                    WMGSRP15
026400                                                                  WMGSRP15
026500     COPY  CWG11043.                                              WMGSRP15
026600     EJECT                                                        WMGSRP15
026700*                                                                 WMGSRP15
026800***      D R U C K  -  B E S C H R E I B U N G                    WMGSRP15
026900*                                                                 WMGSRP15
027000     SKIP3                                                        WMGSRP15
027100 REPORT SECTION.                                                  WMGSRP15
027200     SKIP3                                                        WMGSRP15
027300 RD  RD-DRUCK1                                                    WMGSRP15
027400     LINE  LIMIT     132                                          WMGSRP15
027500     HEADING         001                                          WMGSRP15
027600     FIRST DETAIL    006                                          WMGSRP15
027700     LAST  DETAIL    060                                          WMGSRP15
027800     FOOTING         062                                          WMGSRP15
027900     PAGE  LIMIT     070                                          WMGSRP15
028000     CONTROL         REPORT                                       WMGSRP15
028100     OVERFLOW        REPLACE BY ALL '?'                           WMGSRP15
028200     SUM OVERFLOW    REPLACE BY ALL '?'.                          WMGSRP15
028300     SKIP3                                                        WMGSRP15
028400     SKIP3                                                        WMGSRP15
028500     SKIP3                                                        WMGSRP15
028600*                       *  L I S T E N K O P F                    WMGSRP15
028700 01  D01L1     TYPE  PAGE HEADING.                                WMGSRP15
028800     SKIP3                                                        WMGSRP15
028900     05 LINE   001.                                               WMGSRP15
029000     10 COL    001   VALUE  'FEHLERLISTE VOM VORPROGRAMM'.        WMGSRP15
029100     10 COL   +002   VALUE  'ZU REPORT G455 VOM'.                 WMGSRP15
029200     10 COL   +002   PIC     X(010)     SOURCE  DT-DATUM-I.       WMGSRP15
029300     10 COL    092   PIC     X(016)     SOURCE  EMPFNAME.         WMGSRP15
029400     10 COL    110   PIC     X(008)     SOURCE  PROGNAME.         WMGSRP15
029500     10 COL    120   VALUE  'SEITE'.                              WMGSRP15
029600     10 COL    126   PIC     Z(004)9    SOURCE  PAGE-COUNTER      WMGSRP15
029700                                                OF RD-DRUCK1.     WMGSRP15
029800       SKIP3                                                      WMGSRP15
029900     05 LINE  +002.                                               WMGSRP15
030000     10 COL    001   VALUE  'MANDANT'.                            WMGSRP15
030100     10 COL    012   VALUE  'DEPOT ID'.                           WMGSRP15
030200     10 COL    031   VALUE  'DEPOTNUMMER'.                        WMGSRP15
030300     10 COL    045   VALUE  'VOLUMEN'.                            WMGSRP15
030400     10 COL    056   VALUE  'BERUF'.                              WMGSRP15
030500     10 COL    064   VALUE  'PERSST'.                             WMGSRP15
030600     10 COL    072   VALUE  'MELDUNG'.                            WMGSRP15
030700       SKIP3                                                      WMGSRP15
030800     05 LINE  +001.                                               WMGSRP15
030900       SKIP3                                                      WMGSRP15
031000       SKIP3                                                      WMGSRP15
031100*                       *  D A T E N Z E I L E                    WMGSRP15
031200 01  D01Z1     TYPE  DETAIL.                                      WMGSRP15
031300       SKIP3                                                      WMGSRP15
031400     05 LINE  +001.                                               WMGSRP15
031500     10 COL    001   PIC     X(008)     SOURCE  HF-MAND.          WMGSRP15
031600     10 COL    012   PIC     X(016)     SOURCE  HF-DEPOTID.       WMGSRP15
031610* LZ, ÄNDERUNG NACHGEZOGEN LT. HR. SPRING, 05.07.04                       
031700*    10 COL    031   PIC     9(010)     SOURCE  HF-DEPOTNR.       WMGSRP15
031710     10 COL    031   PIC     9(011)     SOURCE  HF-DEPOTNR.       WMGSRP15
031800     10 COL    045   PIC     9(008)     SOURCE  HF-VOLUMEN.       WMGSRP15
031900     10 COL    056   PIC     X(008)     SOURCE  HF-BERUF-TEXT.    WMGSRP15
032000     10 COL    064   PIC     X(004)     SOURCE  HF-PERSST-TEXT.   WMGSRP15
032100     10 COL    072   PIC     X(028)     SOURCE  HF-MELDUNG.       WMGSRP15
032200       SKIP3                                                      WMGSRP15
032300       SKIP3                                                      WMGSRP15
032400       SKIP3                                                      WMGSRP15
032500*                       *  N U L L M E L D U N G                  WMGSRP15
032600 01  D01E0     TYPE  DETAIL.                                      WMGSRP15
032700       SKIP3                                                      WMGSRP15
032800     05 LINE  +001.                                               WMGSRP15
032900     10 COL    110   VALUE  'KEINE DATEN AUSGEWÄHLT'.             WMGSRP15
033000       SKIP3                                                      WMGSRP15
033100       SKIP3                                                      WMGSRP15
033200       SKIP3                                                      WMGSRP15
033300*                       *  R E P O R T E N D E                    WMGSRP15
033400 01  D01E1     TYPE  REPORT FOOTING.                              WMGSRP15
033500       SKIP3                                                      WMGSRP15
033600     05 LINE  +002.                                               WMGSRP15
033700     10 COL    110   PIC     X(008)     SOURCE  PROGNAME.         WMGSRP15
033800     10 COL    118   VALUE  ' - ENDE'.                            WMGSRP15
033900     EJECT                                                        WMGSRP15
034000*                                                                 WMGSRP15
034100***      P  R  O  Z  E  D  U  R  T  E  I  L                       WMGSRP15
034200*                                                                 WMGSRP15
034300     SKIP3                                                        WMGSRP15
034400 PROCEDURE DIVISION                                               WMGSRP15
034500     .                                                            WMGSRP15
034600     SKIP3                                                        WMGSRP15
034700     EJECT                                                        WMGSRP15
034800*                                                                 WMGSRP15
034900***      H A U P T P R O G R A M M                                WMGSRP15
035000*                                                                 WMGSRP15
035100     SKIP3                                                        WMGSRP15
035200 HAUPTPROGRAMM                                                    WMGSRP15
035300     SECTION.                                                     WMGSRP15
035400                                                                  WMGSRP15
035500     PERFORM  VORLAUF                                             WMGSRP15
035600                                                                  WMGSRP15
035700                                                                  WMGSRP15
035800     PERFORM      OPEN-CUR-A455                                   WMGSRP15
035900     PERFORM      FETCH-CUR-A455                                  WMGSRP15
036000                                                                  WMGSRP15
036100     PERFORM      WITH TEST         BEFORE                        WMGSRP15
036200     UNTIL        CUR-A455-EOF                                    WMGSRP15
036300                                                                  WMGSRP15
036400       PERFORM    VERARBEITUNG-WGV4A455                           WMGSRP15
036500       PERFORM    FETCH-CUR-A455                                  WMGSRP15
036600                                                                  WMGSRP15
036700     END-PERFORM                                                  WMGSRP15
036800                                                                  WMGSRP15
036900     PERFORM      CLOSE-CUR-A455                                  WMGSRP15
037000                                                                  WMGSRP15
037100                                                                  WMGSRP15
037200     PERFORM  SCHLUSSROUTINE                                      WMGSRP15
037300     MOVE     ZEROES                TO     RETURN-CODE            WMGSRP15
037400     STOP     RUN.                                                WMGSRP15
037500     EJECT                                                        WMGSRP15
037600*                                                                 WMGSRP15
037700***      U N T E R P R O G R A M M E                              WMGSRP15
037800*                                                                 WMGSRP15
037900     SKIP3                                                        WMGSRP15
038000*                                                                 WMGSRP15
038100***      V O R L A U F                                            WMGSRP15
038200*                                                                 WMGSRP15
038300     SKIP3                                                        WMGSRP15
038400 VORLAUF                                                          WMGSRP15
038500     SECTION.                                                     WMGSRP15
038600                                                                  WMGSRP15
038700     PERFORM    FIXDATEN-INITIALISIEREN                           WMGSRP15
038800     SET        ENV-BATCH           TO     TRUE                   WMGSRP15
038900                                                                  WMGSRP15
039000     MOVE      'DCDATI00'           TO     PROGRAMM               WMGSRP15
039100     CALL       PROGRAMM            USING  CDDATI00               WMGSRP15
039200                                                                  WMGSRP15
039300     MOVE      'DRUCK1'             TO     DATASET                WMGSRP15
039400     OPEN       OUTPUT  DRUCK1                                    WMGSRP15
039500     INITIATE   RD-DRUCK1                                         WMGSRP15
039600     PERFORM    MERRDRUK                                          WMGSRP15
039700                                                                  WMGSRP15
039800     INITIALIZE CWGSKV00                                          WMGSRP15
039900                                                                  WMGSRP15
040000     SET        DBCFF-CON           TO     TRUE                   WMGSRP15
040100                                                                  WMGSRP15
040200     MOVE       'DCDB2CAF'          TO     PROGRAMM               WMGSRP15
040300     CALL       PROGRAMM            USING  CDDB2CAF               WMGSRP15
040400                                                                  WMGSRP15
040500     IF         DBCFRC-OKAY                                       WMGSRP15
040600     THEN                                                         WMGSRP15
040700       CONTINUE                                                   WMGSRP15
040800     ELSE                                                         WMGSRP15
040900       DISPLAY "DB2CAF FEHLERHAFT"                                WMGSRP15
041000     END-IF                                                       WMGSRP15
041100                                                                  WMGSRP15
041200     .                                                            WMGSRP15
041300                                                                  WMGSRP15
041400 END-SECTION.                                                     WMGSRP15
041500     EXIT.                                                        WMGSRP15
041600     EJECT                                                        WMGSRP15
041700*                                                                 WMGSRP15
041800***      S C H L U S S R O U T I N E                              WMGSRP15
041900*                                                                 WMGSRP15
042000     SKIP3                                                        WMGSRP15
042100 SCHLUSSROUTINE                                                   WMGSRP15
042200     SECTION.                                                     WMGSRP15
042300                                                                  WMGSRP15
042400     MOVE       'DRUCK1'                    TO     DATASET        WMGSRP15
042500                                                                  WMGSRP15
042600     IF          LINE-COUNTER OF RD-DRUCK1  =      ZERO           WMGSRP15
042700     THEN                                                         WMGSRP15
042800       GENERATE  D01E0                                            WMGSRP15
042900       PERFORM   MERRDRUK                                         WMGSRP15
043000     END-IF                                                       WMGSRP15
043100                                                                  WMGSRP15
043200     TERMINATE   RD-DRUCK1                                        WMGSRP15
043300     PERFORM     MERRDRUK                                         WMGSRP15
043400     CLOSE       DRUCK1                                           WMGSRP15
043500                                                                  WMGSRP15
043600     SET        DBCFF-DIS           TO     TRUE                   WMGSRP15
043700                                                                  WMGSRP15
043800     MOVE       'DCDB2CAF'          TO     PROGRAMM               WMGSRP15
043900     CALL       PROGRAMM            USING  CDDB2CAF               WMGSRP15
044000                                                                  WMGSRP15
044100     IF         DBCFRC-OKAY                                       WMGSRP15
044200     THEN                                                         WMGSRP15
044300       CONTINUE                                                   WMGSRP15
044400     ELSE                                                         WMGSRP15
044500       DISPLAY "DB2CAF FEHLERHAFT"                                WMGSRP15
044600     END-IF                                                       WMGSRP15
044700                                                                  WMGSRP15
044800     .                                                            WMGSRP15
044900                                                                  WMGSRP15
045000 END-SECTION.                                                     WMGSRP15
045100     EXIT.                                                        WMGSRP15
045200     EJECT                                                        WMGSRP15
045300*                                                                 WMGSRP15
045400***      VERARBEITUNG WGV4A455                                    WMGSRP15
045500*                                                                 WMGSRP15
045600     SKIP2                                                        WMGSRP15
045700 VERARBEITUNG-WGV4A455                                            WMGSRP15
045800     SECTION.                                                     WMGSRP15
045900                                                                  WMGSRP15
046000     MOVE         SPACES               TO      HF-BRANCHE         WMGSRP15
046100                                                                  WMGSRP15
046200     IF           HF-VERSTAT           =       'ANLE'             WMGSRP15
046300     OR           HF-VERSTAT           =       'ANON'             WMGSRP15
046400     THEN                                                         WMGSRP15
046500       MOVE       'PRIV'               TO       HF-BRANCHE        WMGSRP15
046600     ELSE                                                         WMGSRP15
046710       IF         HF-MAND              =       'PSK'              WMGSRP15
046720       AND        PSK-TARGET-KIS                                          
046800       THEN                                                       WMGSRP15
046900         PERFORM  BEFUELLEN-CWG11042                              WMGSRP15
047000         PERFORM  AUFRUF-WCGKKP10                                 WMGSRP15
047100       ELSE                                                       WMGSRP15
047110*** LZ, CR001, ADD BEGIN                                                  
047120           IF    HF-DEPOTART     =       'AKAG'                           
047140              OR HF-DEPOTART     =       'BKAG'                           
047160              MOVE  'KAG'              TO      HF-BRANCHE                 
047170           ELSE                                                           
047180*** LZ, CR001, ADD END                                                    
047200              PERFORM  AUFRUF-WCGKK061                                  15
047210           END-IF                                                         
047300       END-IF                                                     WMGSRP15
047400     END-IF                                                       WMGSRP15
047500                                                                  WMGSRP15
047600     IF           HF-BRANCHE           NOT =    SPACES            WMGSRP15
047700     THEN                                                         WMGSRP15
047800       PERFORM    INSERT-WGD4ANGR                                 WMGSRP15
047900     END-IF                                                       WMGSRP15
048000                                                                  WMGSRP15
048100     .                                                            WMGSRP15
048200                                                                  WMGSRP15
048300 END-SECTION.                                                     WMGSRP15
048400     EXIT.                                                        WMGSRP15
048500     EJECT                                                        WMGSRP15
048600*                                                                 WMGSRP15
048700***      AUFRUFEN WCGKKP10                                        WMGSRP15
048800*                                                                 WMGSRP15
048900     SKIP2                                                        WMGSRP15
049000 AUFRUF-WCGKKP10                                                  WMGSRP15
049100     SECTION.                                                     WMGSRP15
049200                                                                  WMGSRP15
049300     PERFORM     BEFUELLEN-RAMREC                                 WMGSRP15
049400     SET         K000-RAMREC           TO   ADDRESS OF CWRAMREC   WMGSRP15
049500     SET         K000-STRUKT1          TO   ADDRESS OF CWG11042   WMGSRP15
049600                                                                  WMGSRP15
049700     MOVE        'WCGKKP10'            TO   PROGRAMM              WMGSRP15
049800     CALL        PROGRAMM            USING  KCENV-BATCH           WMGSRP15
049900                                            CWGKK000              WMGSRP15
050000                                                                  WMGSRP15
050100                                                                  WMGSRP15
050110     IF          RAMREC-SIZE-O         NOT =   ZERO                       
050120     THEN                                                                 
050200       PERFORM   VERARBEITEN-WCGKKP10-OUTPUT                      WMGSRP15
050201     ELSE                                                                 
050202       MOVE      SPACES                TO    HF-BRANCHE                   
050210     END-IF                                                               
050300                                                                  WMGSRP15
050400     .                                                            WMGSRP15
050500                                                                  WMGSRP15
050600 END-SECTION.                                                     WMGSRP15
050700     EXIT.                                                        WMGSRP15
050800     EJECT                                                        WMGSRP15
050900*                                                                 WMGSRP15
051000***      BEFüLLEN RAMREC  (ALLGEMEINE GEOS-SCHNITTSTELLE)         WMGSRP15
051100*                                                                 WMGSRP15
051200     SKIP2                                                        WMGSRP15
051300 BEFUELLEN-RAMREC                                                 WMGSRP15
051400     SECTION.                                                     WMGSRP15
051500                                                                  WMGSRP15
051600     MOVE        LOW-VALUE             TO  CWRAMREC               WMGSRP15
051700     MOVE      X'02'                   TO  RAMREC-PRGTYPE         WMGSRP15
051800     MOVE       'SRR'                  TO  RAMREC-HDR             WMGSRP15
051900     MOVE        KV00-GEOS-LEN         TO  RAMREC-SIZE-I          WMGSRP15
052000     MOVE        1                     TO  RAMREC-REC-I           WMGSRP15
052100     ADD         8  TO  LENGTH OF CWG11042  GIVING  HF-LENGTH     WMGSRP15
052200     MOVE        HF-LENGTH             TO  RAMREC-ALLOC           WMGSRP15
052300                                                                  WMGSRP15
052400     SET         RAMREC-PTR-DATA-I  TO  KV00-GEOS-PTR             WMGSRP15
052500     SET         RAMREC-PTR-DATA-O  TO  ADDRESS OF HF-GEOS-DATEN2 WMGSRP15
052600                                                                  WMGSRP15
052700     .                                                            WMGSRP15
052800                                                                  WMGSRP15
052900 END-SECTION.                                                     WMGSRP15
053000     EXIT.                                                        WMGSRP15
053100     EJECT                                                        WMGSRP15
053200*                                                                 WMGSRP15
053300***      BEFüLLEN INPUT-STRUKTUREN DER GEOS-MODULE                WMGSRP15
053400*                                                                 WMGSRP15
053500     SKIP2                                                        WMGSRP15
053600 BEFUELLEN-CWG11042                                               WMGSRP15
053700     SECTION.                                                     WMGSRP15
053800                                                                  WMGSRP15
053900     INITIALIZE   CWG11042                                        WMGSRP15
054000                                                                  WMGSRP15
054100     MOVE         11042       TO  WG11042-NR                      WMGSRP15
054200                                                                  WMGSRP15
054300     MOVE        'V'          TO  FUNKTIONSCODE-I OF CWG11042     WMGSRP15
054400     MOVE         'ONBM'      TO  FUNKTIONSCODE   OF CWG11042     WMGSRP15
054500                                                                  WMGSRP15
054600     MOVE        'V'          TO  MAND-ID-I OF CWG11042           WMGSRP15
054700     MOVE         HF-MAND     TO  MAND-ID   OF CWG11042           WMGSRP15
054800                                                                  WMGSRP15
054900     MOVE        'V'          TO  DEPOT-ID-I OF CWG11042          WMGSRP15
055000     MOVE         HF-DEPOTID  TO  DEPOT-ID   OF CWG11042          WMGSRP15
055100                                                                  WMGSRP15
055200     MOVE        'V'          TO  DEPOT-NR-I OF CWG11042          WMGSRP15
055300     MOVE         HF-DEPOTNR  TO  DEPOT-NR   OF CWG11042          WMGSRP15
055400                                                                  WMGSRP15
055500     MOVE        'D'          TO  KONTR-ID-I                      WMGSRP15
055600     MOVE        'D'          TO  KUERZEL-I                       WMGSRP15
055700                                                                  WMGSRP15
055800     INITIALIZE  KV00-WS                                          WMGSRP15
055900     COPY      UWGSKVCG REPLACING ==:STRUKT:== BY ==CWG11042==.   WMGSRP15
056000                                                                  WMGSRP15
056100     SET        KV00-KONV-COPY2GEOS TO  TRUE                      WMGSRP15
056200     SET        KV00-ERG-SPACE-PTR  TO  ADDRESS OF HF-GEOS-DATEN  WMGSRP15
056300     MOVE       100                 TO  KV00-ERG-SPACE-LEN        WMGSRP15
056400                                                                  WMGSRP15
056500     PERFORM      AUFRUF-WCGSKV00                                 WMGSRP15
056600                                                                  WMGSRP15
056700     .                                                            WMGSRP15
056800                                                                  WMGSRP15
056900 END-SECTION.                                                     WMGSRP15
057000     EXIT.                                                        WMGSRP15
057100     EJECT                                                        WMGSRP15
057200*                                                                 WMGSRP15
057300***      VERARBEITEN DER OUTPUT-DATEN VON WCGKKP10                WMGSRP15
057400*                                                                 WMGSRP15
057500     SKIP2                                                        WMGSRP15
057600 VERARBEITEN-WCGKKP10-OUTPUT                                      WMGSRP15
057700     SECTION.                                                     WMGSRP15
057800                                                                  WMGSRP15
057910     SET            KV00-KONV-GEOS2COPY  TO  TRUE                 WMGSRP15
058000     SET            KV00-GEOS-PTR        TO  RAMREC-PTR-DATA-O    WMGSRP15
058110     MOVE           RAMREC-SIZE-O        TO  KV00-GEOS-LEN        WMGSRP15
058200                                                                  WMGSRP15
058300     PERFORM        AUFRUF-WCGSKV00                               WMGSRP15
058400                                                                  WMGSRP15
058500     INITIALIZE     KV00-WS                                       WMGSRP15
058600                                                                  WMGSRP15
058700     PERFORM        READNEXT-INPUT-COPY                           WMGSRP15
058800                                                                  WMGSRP15
058900     PERFORM        WITH TEST  BEFORE                             WMGSRP15
059000     UNTIL          NOT  KV00-GC-OKAY                             WMGSRP15
059100                                                                  WMGSRP15
059200       EVALUATE     KV00-STRUKT-NR                                WMGSRP15
059300                                                                  WMGSRP15
059400         WHEN       11043                                         WMGSRP15
059500           SET      ADDRESS OF CWG11043    TO   KV00-STRUKT-ADR   WMGSRP15
059600           IF       OENB-ANLEGERGR-I       =    'V'               WMGSRP15
059700           THEN                                                   WMGSRP15
059800             MOVE   OENB-ANLEGERGR         TO   HF-BRANCHE        WMGSRP15
059900           END-IF                                                 WMGSRP15
060000                                                                  WMGSRP15
060100         WHEN       OTHER                                         WMGSRP15
060200           CONTINUE                                               WMGSRP15
060300                                                                  WMGSRP15
060400       END-EVALUATE                                               WMGSRP15
060500                                                                  WMGSRP15
060600       PERFORM      READNEXT-INPUT-COPY                           WMGSRP15
060700                                                                  WMGSRP15
060800     END-PERFORM                                                  WMGSRP15
060900                                                                  WMGSRP15
061000     .                                                            WMGSRP15
061100                                                                  WMGSRP15
061200 END-SECTION.                                                     WMGSRP15
061300     EXIT.                                                        WMGSRP15
061400     EJECT                                                        WMGSRP15
061500*                                                                 WMGSRP15
061600***      UTILITY UWGSKVGC: READNEXT COPYBOOK (STRUKT-NR. & ADR.)  WMGSRP15
061700*                                                                 WMGSRP15
061800     SKIP2                                                        WMGSRP15
061900 READNEXT-INPUT-COPY                                              WMGSRP15
062000     SECTION.                                                     WMGSRP15
062100                                                                  WMGSRP15
062200     COPY      UWGSKVGC.                                          WMGSRP15
062300                                                                  WMGSRP15
062400     .                                                            WMGSRP15
062500                                                                  WMGSRP15
062600 END-SECTION.                                                     WMGSRP15
062700     EXIT.                                                        WMGSRP15
062800     EJECT                                                        WMGSRP15
062900*                                                                 WMGSRP15
063000***      AUFRUF WCGSKV00                                          WMGSRP15
063100*                                                                 WMGSRP15
063200     SKIP2                                                        WMGSRP15
063300 AUFRUF-WCGSKV00                                                  WMGSRP15
063400     SECTION.                                                     WMGSRP15
063500                                                                  WMGSRP15
063600     MOVE      'WCGSKV00'             TO   PROGRAMM               WMGSRP15
063700     CALL       PROGRAMM              USING KCENV-BATCH           WMGSRP15
063800                                            CWGSKV00              WMGSRP15
063900                                                                  WMGSRP15
064000                                                                  WMGSRP15
064100     IF    NOT  KV00-RC-OKAY                                      WMGSRP15
064200     AND   NOT  KV00-RC-WARNING                                   WMGSRP15
064300     THEN                                                         WMGSRP15
064400                                                                  WMGSRP15
064500       MOVE     KV00-MELD             TO   MERRUEB                WMGSRP15
064600       PERFORM  MERRLOG                                           WMGSRP15
064700       PERFORM  PROGRAMM-ABBRUCH                                  WMGSRP15
064800                                                                  WMGSRP15
064900     END-IF                                                       WMGSRP15
065000                                                                  WMGSRP15
065100     .                                                            WMGSRP15
065200                                                                  WMGSRP15
065300 END-SECTION.                                                     WMGSRP15
065400     EXIT.                                                        WMGSRP15
065500     EJECT                                                        WMGSRP15
065600*                                                                 WMGSRP15
065700***      AUFRUFEN WCGKK061                                        WMGSRP15
065800*                                                                 WMGSRP15
065900     SKIP2                                                        WMGSRP15
066000 AUFRUF-WCGKK061                                                  WMGSRP15
066100     SECTION.                                                     WMGSRP15
066200                                                                  WMGSRP15
066300     MOVE        HF-BERUF-TEXT         TO   OENACE                WMGSRP15
066400*    MOVE        HF-PERSST-TEXT        TO   A33RFLSLC             WMGSRP15
066500                                                                  WMGSRP15
066600     MOVE        'WCGKK061'            TO   PROGRAMM              WMGSRP15
066700     CALL        PROGRAMM            USING  KCENV-BATCH           WMGSRP15
066800                                            CWGKK061              WMGSRP15
066900                                                                  WMGSRP15
067000                                                                  WMGSRP15
067100     MOVE        SZOENB-ANLEGERGR      TO   HF-BRANCHE            WMGSRP15
067200                                                                  WMGSRP15
067300     .                                                            WMGSRP15
067400                                                                  WMGSRP15
067500 END-SECTION.                                                     WMGSRP15
067600     EXIT.                                                        WMGSRP15
067700     EJECT                                                        WMGSRP15
067800*                                                                 WMGSRP15
067900***      INSERT WGD4ANGR                                          WMGSRP15
068000*                                                                 WMGSRP15
068100     SKIP2                                                        WMGSRP15
068200 INSERT-WGD4ANGR                                                  WMGSRP15
068300     SECTION.                                                     WMGSRP15
068400                                                                  WMGSRP15
068500     MOVE  'INSERT WGD4ANGR'        TO     DB2-ZUGRIFF            WMGSRP15
068600                                                                  WMGSRP15
068700                                                                  WMGSRP15
068800     EXEC SQL                                                     WMGSRP15
068900       INSERT  INTO  WGD4ANGR                                     WMGSRP15
069000              (MAND_ID,                                           WMGSRP15
069100               VOLUMEN,                                           WMGSRP15
069200               DEPOTNUMMER,                                       WMGSRP15
069300               ANL_GR)                                            WMGSRP15
069400       VALUES (:HF-MAND,                                          WMGSRP15
069500               :HF-VOLUMEN,                                       WMGSRP15
069600               :HF-DEPOTNR,                                       WMGSRP15
069700               :HF-BRANCHE)                                       WMGSRP15
069800     END-EXEC                                                     WMGSRP15
069900                                                                  WMGSRP15
070000                                                                  WMGSRP15
070100     EVALUATE     SQLCODE                                         WMGSRP15
070200       WHEN       ZERO                                            WMGSRP15
070300         CONTINUE                                                 WMGSRP15
070400       WHEN       -803                                            WMGSRP15
070500         MOVE     SPACES        TO      HF-MELDUNG                WMGSRP15
070600         MOVE     KC-803        TO      HF-MELDUNG                WMGSRP15
070700         GENERATE D01Z1                                           WMGSRP15
070800         PERFORM  MERRDRUK                                        WMGSRP15
070900       WHEN       OTHER                                           WMGSRP15
071000         MOVE     SPACES        TO      HF-MELDUNG                WMGSRP15
071100         GENERATE D01Z1                                           WMGSRP15
071200         PERFORM  MERRDRUK                                        WMGSRP15
071300         PERFORM  MERRDB2                                         WMGSRP15
071400     END-EVALUATE                                                 WMGSRP15
071500                                                                  WMGSRP15
071600     .                                                            WMGSRP15
071700                                                                  WMGSRP15
071800 END-SECTION.                                                     WMGSRP15
071900     EXIT.                                                        WMGSRP15
072000     EJECT                                                        WMGSRP15
072100*                                                                 WMGSRP15
072200***      S T A N D A R D R O U T I N E N                          WMGSRP15
072300*                                                                 WMGSRP15
072400     SKIP3                                                        WMGSRP15
072500*---------------------------------------------------------------* WMGSRP15
072600*    *** ACHTUNG ***                                            * WMGSRP15
072700*    AB DIESEM ZEITPUNKT SIND NUR MEHR STANDARD-ROUTINEN ZU     * WMGSRP15
072800*    KODIEREN, DIE   K E I N E   APPLIKATIONSSPEZIFISCHE        * WMGSRP15
072900*    LOGIK ENTHALTEN DÜRFEN.                                    * WMGSRP15
073000*---------------------------------------------------------------* WMGSRP15
073100     SKIP3                                                        WMGSRP15
073200*                                                                 WMGSRP15
073300***      FIXDATEN INITIALISIEREN                                  WMGSRP15
073400*                                                                 WMGSRP15
073500     SKIP2                                                        WMGSRP15
073600 FIXDATEN-INITIALISIEREN                                          WMGSRP15
073700     SECTION.                                                     WMGSRP15
073800                                                                  WMGSRP15
073900     COPY      UJTFIXD.                                           WMGSRP15
074000     .                                                            WMGSRP15
074100                                                                  WMGSRP15
074200 END-SECTION.                                                     WMGSRP15
074300     EXIT.                                                        WMGSRP15
074400     EJECT                                                        WMGSRP15
074500*                                                                 WMGSRP15
074600***      DEFINIEREN CURSOR CUR-A455                               WMGSRP15
074700*                                                                 WMGSRP15
074800     SKIP2                                                        WMGSRP15
074900     EXEC SQL                                                     WMGSRP15
075000       DECLARE       CUR-A455                                     WMGSRP15
075100         CURSOR FOR                                               WMGSRP15
075200           SELECT    MAND_ID,                                     WMGSRP15
075300                     DEPOT_ID,                                    WMGSRP15
075400                     DEPOTNUMMER,                                 WMGSRP15
075410                     DEPOT_ART,                                         15
075500                     VOLUMEN,                                     WMGSRP15
075600                     VERTRAUL_STATUS,                             WMGSRP15
075700                     BERUF,                                       WMGSRP15
075800                     PERSST                                       WMGSRP15
075900             FROM    WGV4A455                                     WMGSRP15
076000     END-EXEC.                                                    WMGSRP15
076100     EJECT                                                        WMGSRP15
076200*                                                                 WMGSRP15
076300***      ERÖFFNEN CURSOR CUR-A455                                 WMGSRP15
076400*                                                                 WMGSRP15
076500     SKIP2                                                        WMGSRP15
076600 OPEN-CUR-A455                                                    WMGSRP15
076700     SECTION.                                                     WMGSRP15
076800                                                                  WMGSRP15
076900     MOVE  'OPEN CUR-A455 '         TO     DB2-ZUGRIFF            WMGSRP15
077000                                                                  WMGSRP15
077100                                                                  WMGSRP15
077200     EXEC SQL                                                     WMGSRP15
077300       OPEN       CUR-A455                                        WMGSRP15
077400     END-EXEC                                                     WMGSRP15
077500                                                                  WMGSRP15
077600                                                                  WMGSRP15
077700     EVALUATE     SQLCODE                                         WMGSRP15
077800       WHEN       ZERO                                            WMGSRP15
077900         CONTINUE                                                 WMGSRP15
078000       WHEN       OTHER                                           WMGSRP15
078100         PERFORM  MERRDB2                                         WMGSRP15
078200         PERFORM  PROGRAMM-ABBRUCH                                WMGSRP15
078300     END-EVALUATE                                                 WMGSRP15
078400                                                                  WMGSRP15
078500     .                                                            WMGSRP15
078600                                                                  WMGSRP15
078700 END-SECTION.                                                     WMGSRP15
078800     EXIT.                                                        WMGSRP15
078900     EJECT                                                        WMGSRP15
079000*                                                                 WMGSRP15
079100***      LESEN CUR-A455                                           WMGSRP15
079200*                                                                 WMGSRP15
079300     SKIP2                                                        WMGSRP15
079400 FETCH-CUR-A455                                                   WMGSRP15
079500     SECTION.                                                     WMGSRP15
079600                                                                  WMGSRP15
079700     MOVE  'FETCH CUR-A455'         TO     DB2-ZUGRIFF            WMGSRP15
079800                                                                  WMGSRP15
079900                                                                  WMGSRP15
080000     EXEC SQL                                                     WMGSRP15
080100       FETCH      CUR-A455                                        WMGSRP15
080200         INTO    :HF-MAND,                                        WMGSRP15
080300                 :HF-DEPOTID,                                     WMGSRP15
080400                 :HF-DEPOTNR,                                     WMGSRP15
080410                 :HF-DEPOTART,                                          15
080500                 :HF-VOLUMEN,                                     WMGSRP15
080600                 :HF-VERSTAT,                                     WMGSRP15
080700                 :HF-BERUF-TEXT,                                  WMGSRP15
080800                 :HF-PERSST-TEXT                                  WMGSRP15
080900     END-EXEC                                                     WMGSRP15
081000                                                                  WMGSRP15
081100                                                                  WMGSRP15
081200     EVALUATE     SQLCODE                                         WMGSRP15
081300       WHEN       ZERO                                            WMGSRP15
081400         SET      CUR-A455-OK       TO      TRUE                  WMGSRP15
081500       WHEN      +100                                             WMGSRP15
081600         SET      CUR-A455-EOF      TO      TRUE                  WMGSRP15
081700       WHEN       OTHER                                           WMGSRP15
081800         PERFORM  MERRDB2                                         WMGSRP15
081900         PERFORM  PROGRAMM-ABBRUCH                                WMGSRP15
082000     END-EVALUATE                                                 WMGSRP15
082010     MOVE         LENGTH OF PERSST-TEXT  TO  HF-PERSST-LEN                
082100                                                                  WMGSRP15
082200     .                                                            WMGSRP15
082300                                                                  WMGSRP15
082400 END-SECTION.                                                     WMGSRP15
082500     EXIT.                                                        WMGSRP15
082600     EJECT                                                        WMGSRP15
082700*                                                                 WMGSRP15
082800***      SCHLIESSEN CURSOR CUR-A455                               WMGSRP15
082900*                                                                 WMGSRP15
083000     SKIP2                                                        WMGSRP15
083100 CLOSE-CUR-A455                                                   WMGSRP15
083200     SECTION.                                                     WMGSRP15
083300                                                                  WMGSRP15
083400     MOVE  'CLOSE CUR-A455'         TO     DB2-ZUGRIFF            WMGSRP15
083500                                                                  WMGSRP15
083600                                                                  WMGSRP15
083700     EXEC SQL                                                     WMGSRP15
083800       CLOSE      CUR-A455                                        WMGSRP15
083900     END-EXEC                                                     WMGSRP15
084000                                                                  WMGSRP15
084100                                                                  WMGSRP15
084200     EVALUATE     SQLCODE                                         WMGSRP15
084300       WHEN       ZERO                                            WMGSRP15
084400         CONTINUE                                                 WMGSRP15
084500       WHEN       OTHER                                           WMGSRP15
084600         PERFORM  MERRDB2                                         WMGSRP15
084700         PERFORM  PROGRAMM-ABBRUCH                                WMGSRP15
084800     END-EVALUATE                                                 WMGSRP15
084900                                                                  WMGSRP15
085000     .                                                            WMGSRP15
085100                                                                  WMGSRP15
085200 END-SECTION.                                                     WMGSRP15
085300     EXIT.                                                        WMGSRP15
085400     EJECT                                                        WMGSRP15
085500***      AUFRUFEN STANDARD FEHLERROUTINEN                         WMGSRP15
085600*                                                                 WMGSRP15
085700     SKIP2                                                        WMGSRP15
085800     METEX-ERROR                                                  WMGSRP15
085900       DB2                                                        WMGSRP15
086000       REPORT                                                     WMGSRP15
086100     END-METEX                                                    WMGSRP15
086200     EJECT                                                        WMGSRP15
086300*                                                                 WMGSRP15
086400***      PROGRAMMABBRUCH                                          WMGSRP15
086500*                                                                 WMGSRP15
086600     SKIP2                                                        WMGSRP15
086700 PROGRAMM-ABBRUCH                                                 WMGSRP15
086800     SECTION.                                                     WMGSRP15
086900                                                                  WMGSRP15
087000     DISPLAY   PROGNAME,                                          WMGSRP15
087100              ' ABEND: FEHLERHINWEIS AUF SYSPRINT BEACHTEN'       WMGSRP15
087200       UPON    CONSOLE                                            WMGSRP15
087300                                                                  WMGSRP15
087400                                                                  WMGSRP15
087500     EVALUATE  TRUE                                               WMGSRP15
087600                                                                  WMGSRP15
087700       WHEN    DUMP-PRINT                                         WMGSRP15
087800         MOVE  3001                 TO     DUMP-CODE              WMGSRP15
087900         MOVE 'ILBOABN0'            TO     PROGRAMM               WMGSRP15
088000         CALL  PROGRAMM             USING  DUMP-CODE              WMGSRP15
088100                                                                  WMGSRP15
088200       WHEN    OTHER                                              WMGSRP15
088300         MOVE  3001                 TO     RETURN-CODE            WMGSRP15
088400         STOP  RUN                                                WMGSRP15
088500                                                                  WMGSRP15
088600     END-EVALUATE                                                 WMGSRP15
088700                                                                  WMGSRP15
088800     .                                                            WMGSRP15
088900                                                                  WMGSRP15
089000     SKIP3                                                        WMGSRP15
089100     SKIP3                                                        WMGSRP15
089200     SKIP3                                                        WMGSRP15
089300*                                                                 WMGSRP15
089400***      Q U E L L E N P R O G R A M M E N D E                    WMGSRP15
089500*                                                                 WMGSRP15
089600     SKIP3                                                        WMGSRP15
089700 END PROGRAM  WMGSRP15.                                           WMGSRP15
