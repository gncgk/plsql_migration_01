000100*                                                                 WMOENB00
000200***      E  R  K  E  N  N  U  N  G  S  T  E  I  L                 WMOENB00
000300*                                                                 WMOENB00
000400     SKIP3                                                        WMOENB00
000500 IDENTIFICATION DIVISION.                                         WMOENB00
000600 PROGRAM-ID.                     WMOENB00.                        WMOENB00
000700     SKIP3                                                        WMOENB00
000800*                                                                 WMOENB00
000900*    ERSTELLT VON:     DD/ERNST D.                                WMOENB00
001000*    ERSTELLT AM :     28.10.2021                                 WMOENB00
001100*                                                                 WMOENB00
001200*                                                                 WMOENB00
001300*    BESCHREIBUNG:     SPEICHERN OENB-DATEN ANALOG DWH-TABELLE    WMOENB00
001400*                      LDR_SSD_OENB_BPSK_MASTER_DAT.              WMOENB00
001500*                      INPUT IST ABER NICHT DWH, SONDERN DIREKT   WMOENB00
001600*                      DAS FILE VON OENB.                         WMOENB00
001700*                      HIER: UMFORMATIERUNG CSV IN COBOL-COPY     WMOENB00
001800*                                                                 WMOENB00
001900*                                                                 WMOENB00
002000***************************************************************** WMOENB00
002100* CODE        AUTHOR       DATE        DESCRIPTION                WMOENB00
002200* ----------  -----------  ----------  -------------------------- WMOENB00
002300* ITBC-58297  D. ERNST     28.10.2021  NEUERSTELLUNG         214W WMOENB00
002400***************************************************************** WMOENB00
002500     SKIP3                                                        WMOENB00
002600 TITLE 'GEOS - OENB-BPSK-MASTER-DAT ANALOG DWH - CSV TO COPY'     WMOENB00
002700     SKIP3                                                        WMOENB00
002800*                                                                 WMOENB00
002900***      M  A  S  C  H  I  N  E  N  T  E  I  L                    WMOENB00
003000*                                                                 WMOENB00
003100     SKIP3                                                        WMOENB00
003200 ENVIRONMENT DIVISION.                                            WMOENB00
003300     SKIP3                                                        WMOENB00
003400*                                                                 WMOENB00
003500***      H A R D W A R E  -  B E S C H R E I B U N G              WMOENB00
003600*                                                                 WMOENB00
003700     SKIP3                                                        WMOENB00
003800 CONFIGURATION SECTION.                                           WMOENB00
003900     SKIP3                                                        WMOENB00
004000 SOURCE-COMPUTER.                                                 WMOENB00
004100     IBM-370                                                      WMOENB00
004200     .                                                            WMOENB00
004300 OBJECT-COMPUTER.                                                 WMOENB00
004400     IBM-370                                                      WMOENB00
004500     .                                                            WMOENB00
004600 SPECIAL-NAMES.                                                   WMOENB00
004700     CONSOLE           IS   CONSOLE                               WMOENB00
004800     DECIMAL-POINT     IS   COMMA                                 WMOENB00
004900     .                                                            WMOENB00
005000     EJECT                                                        WMOENB00
005100*                                                                 WMOENB00
005200***      D  A  T  E  N  T  E  I  L                                WMOENB00
005300*                                                                 WMOENB00
005400     SKIP3                                                        WMOENB00
005500 DATA DIVISION.                                                   WMOENB00
005600     SKIP3                                                        WMOENB00
005700*                                                                 WMOENB00
005800***      D A T E N  -  B E S C H R E I B U N G                    WMOENB00
005900*                                                                 WMOENB00
006000     SKIP3                                                        WMOENB00
006100 WORKING-STORAGE SECTION.                                         WMOENB00
006200     SKIP3                                                        WMOENB00
006300*                                                                 WMOENB00
006400***      ALLGEMEINE FELDER                                        WMOENB00
006500*                                                                 WMOENB00
006600     SKIP2                                                        WMOENB00
006700 01  CJTFIXD.                                                     WMOENB00
006800                                                                  WMOENB00
006900     COPY  CJTFIXD  REPLACING  'PROGNAME' BY 'WMOENB00'.          WMOENB00
007000     EJECT                                                        WMOENB00
007100*                                                                 WMOENB00
007200***      PARAMETERLEISTE DCDATI00  -  DATUMS-ERMITTLUNG           WMOENB00
007300*                                                                 WMOENB00
007400     SKIP2                                                        WMOENB00
007500 01  CDDATI00.                                                    WMOENB00
007600                                                                  WMOENB00
007700     COPY  CDDATI00.                                              WMOENB00
007800     EJECT                                                        WMOENB00
007900*                                                                 WMOENB00
008000***      DCNUMFLT - NUMERISCHE AUFBEREITUNG                       WMOENB00
008100*                                                                 WMOENB00
008200     SKIP2                                                        WMOENB00
008300 01  CDNUMFLT.                                                    WMOENB00
008400                                                                  WMOENB00
008500     COPY CDNUMFLT.                                               WMOENB00
008600     EJECT                                                        WMOENB00
008700*                                                                 WMOENB00
008800***      HILFSFELDER UND KONSTANTE.                               WMOENB00
008900*                                                                 WMOENB00
009000     SKIP2                                                        WMOENB00
009100 01  HILF-UND-KONST.                                              WMOENB00
009200                                                                  WMOENB00
009300**** FÜR DCNUMFLT:                                                WMOENB00
009400     05  HF-NUMF-IN              PIC  X(035).                     WMOENB00
009500     05  RF-NUMF-OUT             COMP-2.                          WMOENB00
009600                                                                  WMOENB00
009700     05  HF-IDENTNUMMER-N9       PIC  9(009)    VALUE ZERO.       WMOENB00
009800                                                                  WMOENB00
009900     05  KC-HEADER               PIC  X(023)                      WMOENB00
010000                               VALUE 'IN;Sitzland;EsvgSektor;'.   WMOENB00
010100     EJECT                                                        WMOENB00
010200*                                                                 WMOENB00
010300***      D A T E I  -  V E R A R B E I T U N G                    WMOENB00
010400*                                                                 WMOENB00
010500     SKIP3                                                        WMOENB00
010600*                                                                 WMOENB00
010700***      PARAMETERLEISTE DCFILE00  -  DATEI-ZUGRIFFE              WMOENB00
010800*                                                                 WMOENB00
010900     SKIP2                                                        WMOENB00
011000 01  CDFILE00.                                                    WMOENB00
011100                                                                  WMOENB00
011200     COPY  CDFILE00.                                              WMOENB00
011300     EJECT                                                        WMOENB00
011400*                                                                 WMOENB00
011500***      VERARBEITUNGS-TABELLE DCFILE00  -  DATEI-ZUGRIFFE        WMOENB00
011600*                                                                 WMOENB00
011700     SKIP2                                                        WMOENB00
011800 01  TAB-FILE-D.                                                  WMOENB00
011900                                                                  WMOENB00
012000     05  PIC  X(021)             VALUE  'EIN01   ,11, ,000,000'.  WMOENB00
012100     05  PIC  X(021)             VALUE  'AUS01   ,31, ,000,000'.  WMOENB00
012200     SKIP2                                                        WMOENB00
012300     SKIP2                                                        WMOENB00
012400 01  TAB-FILE-H.                                                  WMOENB00
012500                                                                  WMOENB00
012600     05  TAB-FILE-MAX            PIC  9(008)      BINARY          WMOENB00
012700                                                  VALUE  ZERO.    WMOENB00
012800     EJECT                                                        WMOENB00
012900*                                                                 WMOENB00
013000***      STATUS-CODES FÜR PRÜFEN DATEI-/DB2-ZUGRIFFE              WMOENB00
013100*                                                                 WMOENB00
013200     SKIP2                                                        WMOENB00
013300 01  STATUS-CODES.                                                WMOENB00
013400     SKIP2                                                        WMOENB00
013500     05  EIN01-STATUS            PIC  X(001)      VALUE '0'.      WMOENB00
013600       88  EIN01-OKAY            VALUE  '0'.                      WMOENB00
013700       88  EIN01-EOF             VALUE  '1'.                      WMOENB00
013800       88  EIN01-NOT             VALUE  '2'.                      WMOENB00
013900       88  EIN01-DUP             VALUE  '3'.                      WMOENB00
014000       88  EIN01-NOK             VALUE  '1' THRU '9'.             WMOENB00
014100     EJECT                                                        WMOENB00
014200*                                                                 WMOENB00
014300***      S T R U K T U R  -  B E S C H R E I B U N G              WMOENB00
014400*                                                                 WMOENB00
014500     SKIP3                                                        WMOENB00
014600*                                                                 WMOENB00
014700***      EIN01 - EINGABEBEREICH OENB.CSV                          WMOENB00
014800*                                                                 WMOENB00
014900     SKIP2                                                        WMOENB00
015000 01  EBER01.                                                      WMOENB00
015100                                                                  WMOENB00
015200     05  EBER01-REC              PIC  X(700).                     WMOENB00
015300     EJECT                                                        WMOENB00
015400*                                                                 WMOENB00
015500***      WORKBEREICH  - ZUR ZERLEGUNG EBER01                      WMOENB00
015600*                                                                 WMOENB00
015700     SKIP2                                                        WMOENB00
015800 01  WBER01.                                                      WMOENB00
015900                                                                  WMOENB00
016000     05  W01-IDENTNUMMER         PIC  X(008).                     WMOENB00
016100     05  W01-SITZLAND            PIC  X(002).                     WMOENB00
016200     05  W01-ESVGSEKTOR          PIC  X(005).                     WMOENB00
016300     05  W01-BWGSEKTOR           PIC  X(003).                     WMOENB00
016400     05  W01-OENACE              PIC  X(006).                     WMOENB00
016500     05  W01-BANKENSEKTOR        PIC  X(003).                     WMOENB00
016600     05  W01-BLZ                 PIC  X(005).                     WMOENB00
016700     05  W01-RECHTSFORM          PIC  X(030).                     WMOENB00
016800     05  W01-DOMKZ               PIC  X(001).                     WMOENB00
016900     05  W01-ANERKANNTEBOERSE    PIC  X(001).                     WMOENB00
017000     05  W01-MVEKZ               PIC  X(001).                     WMOENB00
017100     05  W01-LUKZ                PIC  X(001).                     WMOENB00
017200     05  W01-INTORG              PIC  X(002).                     WMOENB00
017300     05  W01-LEI                 PIC  X(020).                     WMOENB00
017400     05  W01-BUNDESLAND          PIC  X(001).                     WMOENB00
017500     05  W01-INH                 PIC  X(008).                     WMOENB00
017600     05  W01-SME                 PIC  X(002).                     WMOENB00
017700     05  W01-SMEDAT              PIC  X(004).                     WMOENB00
017800     05  W01-IDENTIFIKATOR       PIC  X(015).                     WMOENB00
017900     05  W01-EMITTENTNR          PIC  X(006).                     WMOENB00
018000     05  W01-EMITTENTNR1         PIC  X(006).                     WMOENB00
018100     05  W01-EMITTENTNR2         PIC  X(006).                     WMOENB00
018200     05  W01-ARTINST             PIC  X(003).                     WMOENB00
018300     05  W01-DEPOTGRUPPE         PIC  X(003).                     WMOENB00
018400     05  W01-ACJURPERSON         PIC  X(001).                     WMOENB00
018500     05  W01-OTHERIDENTIFIER     PIC  X(100).                     WMOENB00
018600     05  W01-OTHERIDENTIFIER1    PIC  X(100).                     WMOENB00
018700     05  W01-OTHERIDENTIFIER2    PIC  X(100).                     WMOENB00
018800     05  W01-OTHERIDENTIFIER3    PIC  X(100).                     WMOENB00
018900     05  W01-OTHERIDENTIFIER4    PIC  X(100).                     WMOENB00
019000     EJECT                                                        WMOENB00
019100*                                                                 WMOENB00
019200***      AUS01 - ZWISCHENDATEI FÜR WMOENB10                       WMOENB00
019300*                                                                 WMOENB00
019400     SKIP2                                                        WMOENB00
019500 01  ABER01.                                                      WMOENB00
019600                                                                  WMOENB00
019700     05  A01-IDENTNUMMER         PIC  X(009).                     WMOENB00
019800     05  A01-DOMKZ               PIC  X(001).                     WMOENB00
019900     EJECT                                                        WMOENB00
020000*                                                                 WMOENB00
020100***      E X T E R N E   D A T E N                                WMOENB00
020200*                                                                 WMOENB00
020300     SKIP3                                                        WMOENB00
020400 LINKAGE SECTION.                                                 WMOENB00
020500     SKIP3                                                        WMOENB00
020600*                                                                 WMOENB00
020700***      D C F I L E 0 0  -  B E S C H R E I B U N G              WMOENB00
020800*                                                                 WMOENB00
020900     SKIP2                                                        WMOENB00
021000 01  TAB-FILE-S.                                                  WMOENB00
021100                                                                  WMOENB00
021200     05  TAB-FILE                OCCURS           1 TO 50         WMOENB00
021300                                 DEPENDING ON     TAB-FILE-MAX    WMOENB00
021400                                 INDEXED BY       TFI-I.          WMOENB00
021500       10  TFI-DDN               PIC  X(008).                     WMOENB00
021600       10  FILLER                PIC  X(001).                     WMOENB00
021700       10  TFI-FUNK              PIC  X(001).                     WMOENB00
021800       10  TFI-SUBF              PIC  X(001).                     WMOENB00
021900       10  FILLER                PIC  X(001).                     WMOENB00
022000       10  TFI-SUBFO             PIC  X(001).                     WMOENB00
022100       10  FILLER                PIC  X(001).                     WMOENB00
022200       10  TFI-KEYP              PIC  9(003).                     WMOENB00
022300       10  FILLER                PIC  X(001).                     WMOENB00
022400       10  TFI-KEYL              PIC  9(003).                     WMOENB00
022500     EJECT                                                        WMOENB00
022600*                                                                 WMOENB00
022700***      P  R  O  Z  E  D  U  R  T  E  I  L                       WMOENB00
022800*                                                                 WMOENB00
022900     SKIP3                                                        WMOENB00
023000 PROCEDURE DIVISION                                               WMOENB00
023100     .                                                            WMOENB00
023200     SKIP3                                                        WMOENB00
023300*                                                                 WMOENB00
023400***      H A U P T P R O G R A M M                                WMOENB00
023500*                                                                 WMOENB00
023600     SKIP3                                                        WMOENB00
023700 HAUPTPROGRAMM                                                    WMOENB00
023800     SECTION.                                                     WMOENB00
023900                                                                  WMOENB00
024000     PERFORM  VORLAUF                                             WMOENB00
024100                                                                  WMOENB00
024200     PERFORM  VERARBEITUNG                                        WMOENB00
024300                                                                  WMOENB00
024400     PERFORM  SCHLUSSROUTINE                                      WMOENB00
024500     MOVE     ZEROES                TO     RETURN-CODE            WMOENB00
024600     STOP     RUN.                                                WMOENB00
024700     EJECT                                                        WMOENB00
024800*                                                                 WMOENB00
024900***      U N T E R P R O G R A M M E                              WMOENB00
025000*                                                                 WMOENB00
025100     SKIP3                                                        WMOENB00
025200*                                                                 WMOENB00
025300***      V O R L A U F                                            WMOENB00
025400*                                                                 WMOENB00
025500     SKIP3                                                        WMOENB00
025600 VORLAUF                                                          WMOENB00
025700     SECTION.                                                     WMOENB00
025800                                                                  WMOENB00
025900     PERFORM    FIXDATEN-INITIALISIEREN                           WMOENB00
026000     SET        ENV-BATCH           TO     TRUE                   WMOENB00
026100                                                                  WMOENB00
026200     MOVE      'DCDATI00'           TO     PROGRAMM               WMOENB00
026300     CALL       PROGRAMM            USING  CDDATI00               WMOENB00
026400                                                                  WMOENB00
026500     PERFORM    OPEN-DCFILE00                                     WMOENB00
026600                                                                  WMOENB00
026700     INITIALIZE EBER01                                            WMOENB00
026800                                                                  WMOENB00
026900     .                                                            WMOENB00
027000                                                                  WMOENB00
027100 END-SECTION.                                                     WMOENB00
027200     EXIT.                                                        WMOENB00
027300     EJECT                                                        WMOENB00
027400*                                                                 WMOENB00
027500***      HAUPT-VERARBEITUNG: EIN01 LESEN                          WMOENB00
027600***      UND EINIGE DATEN AUF AUS01 AUSGEBEN                      WMOENB00
027700*                                                                 WMOENB00
027800     SKIP3                                                        WMOENB00
027900 VERARBEITUNG                                                     WMOENB00
028000     SECTION.                                                     WMOENB00
028100                                                                  WMOENB00
028200     PERFORM      READNEXT-EIN01                                  WMOENB00
028300                                                                  WMOENB00
028400     PERFORM      WITH TEST  BEFORE                               WMOENB00
028500     UNTIL        EIN01-NOK                                       WMOENB00
028600       IF         EBER01(4 : LENGTH OF KC-HEADER)                 WMOENB00
028700       NOT =      KC-HEADER                                       WMOENB00
028800       THEN                                                       WMOENB00
028900         PERFORM  UNSTRING-EIN01                                  WMOENB00
029000         PERFORM  BEFUELLEN-ABER01                                WMOENB00
029100         PERFORM  WRITE-AUS01                                     WMOENB00
029200       END-IF                                                     WMOENB00
029300                                                                  WMOENB00
029400       PERFORM    READNEXT-EIN01                                  WMOENB00
029500     END-PERFORM                                                  WMOENB00
029600                                                                  WMOENB00
029700     .                                                            WMOENB00
029800                                                                  WMOENB00
029900 END-SECTION.                                                     WMOENB00
030000     EXIT.                                                        WMOENB00
030100     EJECT                                                        WMOENB00
030200*                                                                 WMOENB00
030300***      S C H L U S S R O U T I N E                              WMOENB00
030400*                                                                 WMOENB00
030500     SKIP3                                                        WMOENB00
030600 SCHLUSSROUTINE                                                   WMOENB00
030700     SECTION.                                                     WMOENB00
030800                                                                  WMOENB00
030900     PERFORM    CLOSE-DCFILE00                                    WMOENB00
031000                                                                  WMOENB00
031100     .                                                            WMOENB00
031200                                                                  WMOENB00
031300 END-SECTION.                                                     WMOENB00
031400     EXIT.                                                        WMOENB00
031500     EJECT                                                        WMOENB00
031600*                                                                 WMOENB00
031700***      EBER01 AUF DIE EINZELNEN FELDER AUFTEILEN                WMOENB00
031800*                                                                 WMOENB00
031900     SKIP3                                                        WMOENB00
032000 UNSTRING-EIN01                                                   WMOENB00
032100     SECTION.                                                     WMOENB00
032200                                                                  WMOENB00
032300     MOVE  SPACES  TO  WBER01                                     WMOENB00
032400                                                                  WMOENB00
032500     UNSTRING          EBER01                                     WMOENB00
032600       DELIMITED   BY ';'                                         WMOENB00
032700       INTO                                                       WMOENB00
032800         W01-IDENTNUMMER                                          WMOENB00
032900         W01-SITZLAND                                             WMOENB00
033000         W01-ESVGSEKTOR                                           WMOENB00
033100         W01-BWGSEKTOR                                            WMOENB00
033200         W01-OENACE                                               WMOENB00
033300         W01-BANKENSEKTOR                                         WMOENB00
033400         W01-BLZ                                                  WMOENB00
033500         W01-RECHTSFORM                                           WMOENB00
033600         W01-DOMKZ                                                WMOENB00
033700         W01-ANERKANNTEBOERSE                                     WMOENB00
033800         W01-MVEKZ                                                WMOENB00
033900         W01-LUKZ                                                 WMOENB00
034000         W01-INTORG                                               WMOENB00
034100         W01-LEI                                                  WMOENB00
034200         W01-BUNDESLAND                                           WMOENB00
034300         W01-INH                                                  WMOENB00
034400         W01-SME                                                  WMOENB00
034500         W01-SMEDAT                                               WMOENB00
034600         W01-IDENTIFIKATOR                                        WMOENB00
034700         W01-EMITTENTNR                                           WMOENB00
034800         W01-EMITTENTNR1                                          WMOENB00
034900         W01-EMITTENTNR2                                          WMOENB00
035000         W01-ARTINST                                              WMOENB00
035100         W01-DEPOTGRUPPE                                          WMOENB00
035200         W01-ACJURPERSON                                          WMOENB00
035300         W01-OTHERIDENTIFIER                                      WMOENB00
035400         W01-OTHERIDENTIFIER1                                     WMOENB00
035500         W01-OTHERIDENTIFIER2                                     WMOENB00
035600         W01-OTHERIDENTIFIER3                                     WMOENB00
035700         W01-OTHERIDENTIFIER4                                     WMOENB00
035800     END-UNSTRING                                                 WMOENB00
035900                                                                  WMOENB00
036000     .                                                            WMOENB00
036100                                                                  WMOENB00
036200 END-SECTION.                                                     WMOENB00
036300     EXIT.                                                        WMOENB00
036400     EJECT                                                        WMOENB00
036500*                                                                 WMOENB00
036600***      BEFÜLLEN ABER01 AUS EINZELNEN FELDERN VON EIN01          WMOENB00
036700*                                                                 WMOENB00
036800     SKIP3                                                        WMOENB00
036900 BEFUELLEN-ABER01                                                 WMOENB00
037000     SECTION.                                                     WMOENB00
037100                                                                  WMOENB00
037200     IF         W01-IDENTNUMMER     =  SPACES                     WMOENB00
037300     THEN                                                         WMOENB00
037400       MOVE     SPACES             TO  A01-IDENTNUMMER            WMOENB00
037500                                                                  WMOENB00
037600     ELSE                                                         WMOENB00
037700       MOVE     W01-IDENTNUMMER    TO  HF-NUMF-IN                 WMOENB00
037800       PERFORM  AUFRUF-DCNUMFLT                                   WMOENB00
037900       MOVE     RF-NUMF-OUT        TO  HF-IDENTNUMMER-N9          WMOENB00
038000       MOVE     HF-IDENTNUMMER-N9  TO  A01-IDENTNUMMER            WMOENB00
038100     END-IF                                                       WMOENB00
038200                                                                  WMOENB00
038300     MOVE       W01-DOMKZ          TO  A01-DOMKZ                  WMOENB00
038400                                                                  WMOENB00
038500     .                                                            WMOENB00
038600                                                                  WMOENB00
038700 END-SECTION.                                                     WMOENB00
038800     EXIT.                                                        WMOENB00
038900     EJECT                                                        WMOENB00
039000*                                                                 WMOENB00
039100***      S T A N D A R D R O U T I N E N                          WMOENB00
039200*                                                                 WMOENB00
039300     SKIP3                                                        WMOENB00
039400*---------------------------------------------------------------* WMOENB00
039500*    *** ACHTUNG ***                                            * WMOENB00
039600*    AB DIESEM ZEITPUNKT SIND NUR MEHR STANDARD-ROUTINEN ZU     * WMOENB00
039700*    KODIEREN, DIE   K E I N E   APPLIKATIONSSPEZIFISCHE        * WMOENB00
039800*    LOGIK ENTHALTEN DÜRFEN.                                    * WMOENB00
039900*---------------------------------------------------------------* WMOENB00
040000     SKIP3                                                        WMOENB00
040100*                                                                 WMOENB00
040200***      FIXDATEN INITIALISIEREN                                  WMOENB00
040300*                                                                 WMOENB00
040400     SKIP2                                                        WMOENB00
040500 FIXDATEN-INITIALISIEREN                                          WMOENB00
040600     SECTION.                                                     WMOENB00
040700                                                                  WMOENB00
040800     COPY      UJTFIXD.                                           WMOENB00
040900     .                                                            WMOENB00
041000                                                                  WMOENB00
041100 END-SECTION.                                                     WMOENB00
041200     EXIT.                                                        WMOENB00
041300     EJECT                                                        WMOENB00
041400*                                                                 WMOENB00
041500***      DCNUMFLT - NUMERISCH FILTERN                             WMOENB00
041600*                                                                 WMOENB00
041700     SKIP2                                                        WMOENB00
041800 AUFRUF-DCNUMFLT                                                  WMOENB00
041900     SECTION.                                                     WMOENB00
042000                                                                  WMOENB00
042100     INITIALIZE   DNUMFLT                                         WMOENB00
042200                                                                  WMOENB00
042300     MOVE         HF-NUMF-IN        TO    NUM-UEB-FELD            WMOENB00
042400     MOVE        'BL,.-'            TO    NUM-UEB-GTZ             WMOENB00
042500                                                                  WMOENB00
042600     MOVE        'DCNUMFLT'         TO    PROGRAMM                WMOENB00
042700                                                                  WMOENB00
042800     CALL         PROGRAMM          USING KCENV-BATCH,            WMOENB00
042900                                          CDNUMFLT                WMOENB00
043000                                                                  WMOENB00
043100     IF           NUM-EMPF-RC-OK                                  WMOENB00
043200     AND          NUM-EMPF-RC-TRZ-OK                              WMOENB00
043300     AND          NUM-EMPF-RC-ZAHL-OK                             WMOENB00
043400     THEN                                                         WMOENB00
043500       COMPUTE    RF-NUMF-OUT                                     WMOENB00
043600               =  NUM-EMPF-ZAHL-P                                 WMOENB00
043700               / (10 ** NUM-EMPF-ZAHL-ANZKOM)                     WMOENB00
043800                                                                  WMOENB00
043900     ELSE                                                         WMOENB00
044000       MOVE       NUM-EMPF-FTXT     TO    MERRUEB                 WMOENB00
044100       PERFORM    MERRLOG                                         WMOENB00
044200       MOVE       NUM-UEB-FELD      TO    MERRUEB                 WMOENB00
044300       PERFORM    MERRLOG                                         WMOENB00
044400       SET        DUMP-NOPRINT      TO    TRUE                    WMOENB00
044500       PERFORM    PROGRAMM-ABBRUCH                                WMOENB00
044600     END-IF                                                       WMOENB00
044700                                                                  WMOENB00
044800     .                                                            WMOENB00
044900                                                                  WMOENB00
045000 END-SECTION.                                                     WMOENB00
045100     EXIT.                                                        WMOENB00
045200     EJECT                                                        WMOENB00
045300*                                                                 WMOENB00
045400***      LESEN CSV-FILE MIT OENB-DATEN                            WMOENB00
045500*                                                                 WMOENB00
045600     SKIP2                                                        WMOENB00
045700 READNEXT-EIN01                                                   WMOENB00
045800     SECTION.                                                     WMOENB00
045900                                                                  WMOENB00
046000     INITIALIZE CDFILE00                                          WMOENB00
046100     SET        FI00F-READ          TO     TRUE                   WMOENB00
046200     SET        FI00SF-SEQ          TO     TRUE                   WMOENB00
046300     MOVE      'EIN01'              TO     FI00U-DDNAME           WMOENB00
046400                                                                  WMOENB00
046500     MOVE      'DCFILE00'           TO     PROGRAMM               WMOENB00
046600     CALL       PROGRAMM            USING  CDFILE00,              WMOENB00
046700                                           EBER01                 WMOENB00
046800                                                                  WMOENB00
046900     MOVE       FI00RC              TO     EIN01-STATUS           WMOENB00
047000                                                                  WMOENB00
047100     IF         FI00RC-ABEND                                      WMOENB00
047200     THEN                                                         WMOENB00
047300       PERFORM  PROGRAMM-ABBRUCH                                  WMOENB00
047400     END-IF                                                       WMOENB00
047500                                                                  WMOENB00
047600     .                                                            WMOENB00
047700                                                                  WMOENB00
047800 END-SECTION.                                                     WMOENB00
047900     EXIT.                                                        WMOENB00
048000     EJECT                                                        WMOENB00
048100*                                                                 WMOENB00
048200***      SCHREIBEN ZWISCHENDATEI FÜR WMOENB10                     WMOENB00
048300*                                                                 WMOENB00
048400     SKIP2                                                        WMOENB00
048500 WRITE-AUS01                                                      WMOENB00
048600     SECTION.                                                     WMOENB00
048700                                                                  WMOENB00
048800     INITIALIZE CDFILE00                                          WMOENB00
048900     SET        FI00F-WRITE         TO     TRUE                   WMOENB00
049000     SET        FI00SF-SEQ          TO     TRUE                   WMOENB00
049100     MOVE      'AUS01'              TO     FI00U-DDNAME           WMOENB00
049200                                                                  WMOENB00
049300     MOVE      'DCFILE00'           TO     PROGRAMM               WMOENB00
049400     CALL       PROGRAMM            USING  CDFILE00,              WMOENB00
049500                                           ABER01                 WMOENB00
049600                                                                  WMOENB00
049700     IF         FI00RC-ABEND                                      WMOENB00
049800     THEN                                                         WMOENB00
049900       PERFORM  PROGRAMM-ABBRUCH                                  WMOENB00
050000     END-IF                                                       WMOENB00
050100                                                                  WMOENB00
050200     .                                                            WMOENB00
050300                                                                  WMOENB00
050400 END-SECTION.                                                     WMOENB00
050500     EXIT.                                                        WMOENB00
050600     EJECT                                                        WMOENB00
050700*                                                                 WMOENB00
050800***      ERÖFFNEN DATEIEN                                         WMOENB00
050900*                                                                 WMOENB00
051000     SKIP2                                                        WMOENB00
051100 OPEN-DCFILE00                                                    WMOENB00
051200     SECTION.                                                     WMOENB00
051300                                                                  WMOENB00
051400     CALL        'DCPTRTAB'       USING    PARM-PTR,              WMOENB00
051500                                           TAB-FILE-D             WMOENB00
051600     SET          ADDRESS OF TAB-FILE-S    TO   PARM-PTR          WMOENB00
051700                                                                  WMOENB00
051800     COMPUTE      TAB-FILE-MAX      =      LENGTH OF TAB-FILE-D   WMOENB00
051900                                    /      LENGTH OF TAB-FILE     WMOENB00
052000                                                                  WMOENB00
052100                                                                  WMOENB00
052200     PERFORM      WITH TEST         BEFORE                        WMOENB00
052300     VARYING      TFI-I             FROM   1  BY  1               WMOENB00
052400     UNTIL        TFI-I             >      TAB-FILE-MAX           WMOENB00
052500                                                                  WMOENB00
052600       MOVE       TFI-FUNK(TFI-I)   TO     FI00FUNK               WMOENB00
052700       MOVE       TFI-SUBF(TFI-I)   TO     FI00SUBF               WMOENB00
052800       MOVE       TFI-SUBFO(TFI-I)  TO     FI00SUBF-OPEN          WMOENB00
052900       MOVE       TFI-DDN(TFI-I)    TO     FI00U-DDNAME           WMOENB00
053000       MOVE       TFI-KEYP(TFI-I)   TO     FI00U-KEYP             WMOENB00
053100       MOVE       TFI-KEYL(TFI-I)   TO     FI00U-KEYL             WMOENB00
053200                                                                  WMOENB00
053300       MOVE      'DCFILE00'         TO     PROGRAMM               WMOENB00
053400       CALL       PROGRAMM          USING  CDFILE00               WMOENB00
053500                                                                  WMOENB00
053600       IF         FI00RC-ABEND                                    WMOENB00
053700       THEN                                                       WMOENB00
053800         PERFORM  PROGRAMM-ABBRUCH                                WMOENB00
053900       END-IF                                                     WMOENB00
054000                                                                  WMOENB00
054100     END-PERFORM                                                  WMOENB00
054200                                                                  WMOENB00
054300     .                                                            WMOENB00
054400                                                                  WMOENB00
054500 END-SECTION.                                                     WMOENB00
054600     EXIT.                                                        WMOENB00
054700     EJECT                                                        WMOENB00
054800*                                                                 WMOENB00
054900***      SCHLIESSEN DATEIEN                                       WMOENB00
055000*                                                                 WMOENB00
055100     SKIP2                                                        WMOENB00
055200 CLOSE-DCFILE00                                                   WMOENB00
055300     SECTION.                                                     WMOENB00
055400                                                                  WMOENB00
055500     INITIALIZE CDFILE00                                          WMOENB00
055600     SET        FI00F-CLOSE-ALL     TO     TRUE                   WMOENB00
055700                                                                  WMOENB00
055800     MOVE      'DCFILE00'           TO     PROGRAMM               WMOENB00
055900     CALL       PROGRAMM            USING  CDFILE00               WMOENB00
056000                                                                  WMOENB00
056100     IF         FI00RC-ABEND                                      WMOENB00
056200     THEN                                                         WMOENB00
056300       PERFORM  PROGRAMM-ABBRUCH                                  WMOENB00
056400     END-IF                                                       WMOENB00
056500                                                                  WMOENB00
056600     .                                                            WMOENB00
056700                                                                  WMOENB00
056800 END-SECTION.                                                     WMOENB00
056900     EXIT.                                                        WMOENB00
057000     EJECT                                                        WMOENB00
057100*                                                                 WMOENB00
057200***      AUFRUFEN STANDARD FEHLERROUTINEN                         WMOENB00
057300*                                                                 WMOENB00
057400     SKIP2                                                        WMOENB00
057500     METEX-ERROR                                                  WMOENB00
057600     END-METEX                                                    WMOENB00
057700     EJECT                                                        WMOENB00
057800*                                                                 WMOENB00
057900***      PROGRAMMABBRUCH                                          WMOENB00
058000*                                                                 WMOENB00
058100     SKIP2                                                        WMOENB00
058200 PROGRAMM-ABBRUCH                                                 WMOENB00
058300     SECTION.                                                     WMOENB00
058400                                                                  WMOENB00
058500     DISPLAY   PROGNAME,                                          WMOENB00
058600              ' ABEND: FEHLERHINWEIS AUF SYSPRINT BEACHTEN'       WMOENB00
058700       UPON    CONSOLE                                            WMOENB00
058800                                                                  WMOENB00
058900                                                                  WMOENB00
059000     EVALUATE  TRUE                                               WMOENB00
059100                                                                  WMOENB00
059200       WHEN    DUMP-PRINT                                         WMOENB00
059300         MOVE  3001                 TO     DUMP-CODE              WMOENB00
059400         MOVE  1                    TO     I                      WMOENB00
059500         MOVE 'CEE3ABD'             TO     PROGRAMM               WMOENB00
059600         CALL  PROGRAMM             USING  DUMP-CODE, I           WMOENB00
059700                                                                  WMOENB00
059800       WHEN    OTHER                                              WMOENB00
059900         MOVE  3001                 TO     RETURN-CODE            WMOENB00
060000         STOP  RUN                                                WMOENB00
060100                                                                  WMOENB00
060200     END-EVALUATE                                                 WMOENB00
060300                                                                  WMOENB00
060400     .                                                            WMOENB00
060500                                                                  WMOENB00
060600     SKIP3                                                        WMOENB00
060700     SKIP3                                                        WMOENB00
060800     SKIP3                                                        WMOENB00
060900*                                                                 WMOENB00
061000***      Q U E L L E N P R O G R A M M E N D E                    WMOENB00
061100*                                                                 WMOENB00
061200     SKIP3                                                        WMOENB00
061300 END PROGRAM  WMOENB00.                                           WMOENB00
