000100*                                                                 WTGSDR19
000200***      E  R  K  E  N  N  U  N  G  S  T  E  I  L                 WTGSDR19
000300*                                                                 WTGSDR19
000400     SKIP3                                                        WTGSDR19
000500 IDENTIFICATION DIVISION.                                         WTGSDR19
000600 PROGRAM-ID.                     WTGSDR19.                        WTGSDR19
000700     SKIP3                                                        WTGSDR19
000800*                                                                 WTGSDR19
000900*    ERSTELLT VON:     HEß                                        WTGSDR19
001000*    ERSTELLT AM :     18.08.2009                                 WTGSDR19
001100*                                                                 WTGSDR19
001200*    BESCHREIBUNG:     NETTO-DATEN: AUSGABE ISIS-FILE FÜR         WTGSDR19
001300*                      FOLGENDE BELEGARTEN:                       WTGSDR19
001400*                      HINT, EAUF                                 WTGSDR19
001500*                                                                 WTGSDR19
001600*                                                                 WTGSDR19
001700*                                                                 WTGSDR19
001800     SKIP3                                                        WTGSDR19
001900 TITLE 'NETTO-DATEN: BEFUELLEN WGP1NDAT/WGP1INFO                ' WTGSDR19
002000     SKIP3                                                        WTGSDR19
      ******************************************************************        
      *                     MODIFICATIONS LOG                          *        
      ******************************************************************        
      * ITBC-44264  R. Peksa     17.04.2020  Stücke Vorzg. Aktien  201W         
      *-----------  -----------  ----------  --------------------------         
                                                                                
                                                                                
002100*                                                                 WTGSDR19
002200***      M  A  S  C  H  I  N  E  N  T  E  I  L                    WTGSDR19
002300*                                                                 WTGSDR19
002400     SKIP3                                                        WTGSDR19
002500 ENVIRONMENT DIVISION.                                            WTGSDR19
002600     SKIP3                                                        WTGSDR19
002700*                                                                 WTGSDR19
002800***      H A R D W A R E  -  B E S C H R E I B U N G              WTGSDR19
002900*                                                                 WTGSDR19
003000     SKIP3                                                        WTGSDR19
003100 CONFIGURATION SECTION.                                           WTGSDR19
003200     SKIP3                                                        WTGSDR19
003300 SOURCE-COMPUTER.                                                 WTGSDR19
003400     IBM-370                                                      WTGSDR19
003500     .                                                            WTGSDR19
003600 OBJECT-COMPUTER.                                                 WTGSDR19
003700     IBM-370                                                      WTGSDR19
003800     .                                                            WTGSDR19
003900 SPECIAL-NAMES.                                                   WTGSDR19
004000     CONSOLE           IS   CONSOLE                               WTGSDR19
004100     DECIMAL-POINT     IS   COMMA                                 WTGSDR19
004200     .                                                            WTGSDR19
004300     EJECT                                                        WTGSDR19
004400*                                                                 WTGSDR19
004500***      D  A  T  E  N  T  E  I  L                                WTGSDR19
004600*                                                                 WTGSDR19
004700     SKIP3                                                        WTGSDR19
004800 DATA DIVISION.                                                   WTGSDR19
004900     SKIP3                                                        WTGSDR19
005000*                                                                 WTGSDR19
005100***      D A T E N  -  B E S C H R E I B U N G                    WTGSDR19
005200*                                                                 WTGSDR19
005300     SKIP3                                                        WTGSDR19
005400 WORKING-STORAGE SECTION.                                         WTGSDR19
005500     SKIP3                                                        WTGSDR19
005600*                                                                 WTGSDR19
005700***      ALLGEMEINE FELDER                                        WTGSDR19
005800*                                                                 WTGSDR19
005900     SKIP2                                                        WTGSDR19
006000 01  CJTFIXD.                                                     WTGSDR19
006100                                                                  WTGSDR19
006200     COPY  CJTFIXD  REPLACING  'PROGNAME' BY 'WTGSDR19'.          WTGSDR19
006300     EJECT                                                        WTGSDR19
006400*                                                                 WTGSDR19
006500***      DB2 - COMMUNICATION-AREA                                 WTGSDR19
006600*                                                                 WTGSDR19
006700     SKIP2                                                        WTGSDR19
006800     EXEC SQL                                                     WTGSDR19
006900       INCLUDE  SQLCA                                             WTGSDR19
007000     END-EXEC.                                                    WTGSDR19
007100     EJECT                                                        WTGSDR19
007200*                                                                 WTGSDR19
007300***      PARAMETERLEISTE DCDATI00  -  DATUMS-ERMITTLUNG           WTGSDR19
007400*                                                                 WTGSDR19
007500     SKIP2                                                        WTGSDR19
007600 01  CDDATI00.                                                    WTGSDR19
007700                                                                  WTGSDR19
007800     COPY  CDDATI00.                                              WTGSDR19
007900     EJECT                                                        WTGSDR19
008000*                                                                 WTGSDR19
008100***      HILFSFELDER UND KONSTANTE.                               WTGSDR19
008200*                                                                 WTGSDR19
008300     SKIP2                                                        WTGSDR19
008400 01  HILF-UND-KONST.                                              WTGSDR19
008500                                                                  WTGSDR19
008600*                       *  HILFSFELDER ZUR STRING-BEARBEITUNG     WTGSDR19
008700     05  HF-01                   PIC  X(080).                     WTGSDR19
008800     05  HF-02                   PIC  X(040)      JUST RIGHT.     WTGSDR19
008900                                                                  WTGSDR19
009000     05  HF-DETAILDAT.                                            WTGSDR19
009100       49  HF-DETAILDAT-LEN      PIC S9(004)  BINARY.             WTGSDR19
009200       49  HF-DETAILDAT-TEXT     PIC  X(4050).                    WTGSDR19
009300                                                                  WTGSDR19
009400*                       *  GRUPPENWECHSELFELDER                   WTGSDR19
009500     05  HF-E01-ISIN-ALT         PIC  X(012)   VALUE LOW-VALUE.   WTGSDR19
009600     05  HF-E01-HV-ALT           PIC  X(050)   VALUE LOW-VALUE.   WTGSDR19
009700                                                                  WTGSDR19
009800*                       *  ZU VERARBEITENDE REPORT-ID             WTGSDR19
009900     05  HF-REPORT-ID            PIC  X(026) VALUE LOW-VALUES.    WTGSDR19
010000                                                                  WTGSDR19
010100*                       *  ISIS SUMMENSÄTZE                       WTGSDR19
010200*                                                                 WTGSDR19
010300***      SATZART 05                                               WTGSDR19
010400*                                                                 WTGSDR19
010500     05 HF-ISIS-05.                                               WTGSDR19
010600       10 ISIS-05-NDAT           PIC  9(005).                     WTGSDR19
010700       10 FILLER                 PIC  X(001).                     WTGSDR19
010800       10 ISIS-05-SPRACHE        PIC  X(001).                     WTGSDR19
010900       10 FILLER                 PIC  X(001).                     WTGSDR19
011000       10 ISIS-05-ISIS           PIC  9(002).                     WTGSDR19
011100       10 FILLER                 PIC  X(001).                     WTGSDR19
011200       10 ISIS-05-ISIN           PIC  X(035).                     WTGSDR19
011300       10 FILLER                 PIC  X(001).                     WTGSDR19
011400       10 ISIS-05-SUMME          PIC  9(009).                     WTGSDR19
011500       10 FILLER                 PIC  X(001).                     WTGSDR19
011600                                                                  WTGSDR19
011700       SKIP3                                                      WTGSDR19
011800*                                                                 WTGSDR19
011900***      SATZART 99                                               WTGSDR19
012000*                                                                 WTGSDR19
012100     05 HF-ISIS-99.                                               WTGSDR19
012200       10 ISIS-99-NDAT           PIC  9(005).                     WTGSDR19
012300       10 FILLER                 PIC  X(001).                     WTGSDR19
012400       10 ISIS-99-SPRACHE        PIC  X(001).                     WTGSDR19
012500       10 FILLER                 PIC  X(001).                     WTGSDR19
012600       10 ISIS-99-ISIS           PIC  9(002).                     WTGSDR19
012700       10 FILLER                 PIC  X(001).                     WTGSDR19
012800       10 ISIS-99-SUMME          PIC  9(009).                     WTGSDR19
012900       10 FILLER                 PIC  X(001).                     WTGSDR19
013000                                                                  WTGSDR19
013100     EJECT                                                        WTGSDR19
013200                                                                  WTGSDR19
013300*                       *  RECHENFELDER                           WTGSDR19
013400     05  RF-SUMME-ISIN           PIC  9(015)      PACKED-DECIMAL  WTGSDR19
013500                                                  VALUE ZERO.     WTGSDR19
013600     05  RF-SUMME-GESAMT         PIC  9(015)      PACKED-DECIMAL  WTGSDR19
013700                                                  VALUE ZERO.     WTGSDR19
013800                                                                  WTGSDR19
013900     05  RF-01                   PIC S9(015)V9(2) PACKED-DECIMAL. WTGSDR19
014000     05  RF-02                   PIC  ZZZZZZ.ZZZ.ZZ9,99.          WTGSDR19
014100                                                                  WTGSDR19
      *    ITBC-44264: Hilfsfelder für Vorzugsaktien                            
           05 VZAK.                                                             
             10 IDENT                  PIC  X(019) VALUE SPACES.                
             10 FI-ID                  PIC  X(016) VALUE SPACES.                
             10 DEPOTNR                USAGE COMP-2.                            
             10 DISP-DEPNR             PIC  9(016) VALUE ZERO.                  
             10 SALDO-GILT             PIC  X(007) VALUE SPACES.                
             10 IND-SALDO-GILT         PIC S9(004) COMP VALUE ZERO.             
                                                                                
                                                                                
014500*                       *  KONSTANTE                              WTGSDR19
014600*                                                                 WTGSDR19
014700                                                                  WTGSDR19
014800     EJECT                                                        WTGSDR19
014900*                                                                 WTGSDR19
015000***      D A T E I  -  V E R A R B E I T U N G                    WTGSDR19
015100*                                                                 WTGSDR19
015200     SKIP3                                                        WTGSDR19
015300*                                                                 WTGSDR19
015400***      PARAMETERLEISTE DCFILE00  -  DATEI-ZUGRIFFE              WTGSDR19
015500*                                                                 WTGSDR19
015600     SKIP2                                                        WTGSDR19
015700 01  CDFILE00.                                                    WTGSDR19
015800                                                                  WTGSDR19
015900     COPY  CDFILE00.                                              WTGSDR19
016000     EJECT                                                        WTGSDR19
016100*                                                                 WTGSDR19
016200***      VERARBEITUNGS-TABELLE DCFILE00  -  DATEI-ZUGRIFFE        WTGSDR19
016300*                                                                 WTGSDR19
016400     SKIP2                                                        WTGSDR19
016500 01  TAB-FILE-D.                                                  WTGSDR19
016600                                                                  WTGSDR19
016700     05  PIC  X(021)             VALUE  'EIN01   ,11,V,000,000'.  WTGSDR19
016800     SKIP2                                                        WTGSDR19
016900     SKIP2                                                        WTGSDR19
017000 01  TAB-FILE-H.                                                  WTGSDR19
017100                                                                  WTGSDR19
017200     05  TAB-FILE-MAX            PIC  9(008)      BINARY          WTGSDR19
017300                                                  VALUE  ZERO.    WTGSDR19
017400     EJECT                                                        WTGSDR19
017500*                                                                 WTGSDR19
017600***      STATUS-CODES FÜR PRÜFEN DATEI-ZUGRIFFE                   WTGSDR19
017700*                                                                 WTGSDR19
017800     SKIP2                                                        WTGSDR19
017900 01  STATUS-CODES.                                                WTGSDR19
018000     SKIP2                                                        WTGSDR19
018100     05  EIN01-STATUS            PIC  X(001)      VALUE '0'.      WTGSDR19
018200       88  EIN01-OKAY            VALUE  '0'.                      WTGSDR19
018300       88  EIN01-EOF             VALUE  '1'.                      WTGSDR19
018400       88  EIN01-NOT             VALUE  '2'.                      WTGSDR19
018500       88  EIN01-DUP             VALUE  '3'.                      WTGSDR19
018600       88  EIN01-NOK             VALUE  '1' THRU '9'.             WTGSDR19
018700     EJECT                                                        WTGSDR19
018800*                                                                 WTGSDR19
018900***      S T R U K T U R  -  B E S C H R E I B U N G              WTGSDR19
019000*                                                                 WTGSDR19
019100     SKIP3                                                        WTGSDR19
019200*                                                                 WTGSDR19
019300***      EIN01  -  DATENSAETZE AUS WCGSDR24                       WTGSDR19
019400*                                                                 WTGSDR19
019500     SKIP2                                                        WTGSDR19
019600 01  EBER01.                                                      WTGSDR19
019700   05  E01                       PIC  X(4092).                    WTGSDR19
019800   05  FILLER                    REDEFINES E01.                   WTGSDR19
019900       10  E01-KEY.                                               WTGSDR19
020000         15  E01-HV.                                              WTGSDR19
020100           20 E01-DATUM          PIC  X(010).                     WTGSDR19
020200           20 E01-ZEIT           PIC  X(005).                     WTGSDR19
020300           20 E01-EMI            PIC  X(035).                     WTGSDR19
020400         15  E01-ISIN            PIC  X(012).                     WTGSDR19
020500         15  E01-DNR             PIC  9(011).                     WTGSDR19
020600         15  E01-SORT            PIC  9(005).                     WTGSDR19
020700         15  E01-ISIS            PIC  9(002).                     WTGSDR19
020800       10  E01-STIMMEN           PIC  9(007).                     WTGSDR19
020900       10  E01-DATEN-LEN         PIC  9(005).                     WTGSDR19
021000       10  E01-DATEN             PIC  X(4000).                    WTGSDR19
021100   05  FILLER                    REDEFINES E01.                   WTGSDR19
021200     10 E01-00-K-DATUM           PIC  X(010).                     WTGSDR19
021300     10 E01-00-K-ZEIT            PIC  X(005).                     WTGSDR19
021400     10 E01-00-K-EMI             PIC  X(035).                     WTGSDR19
021500     10 E01-00-K-ISIN            PIC  X(012).                     WTGSDR19
021600     10 E01-00-K-DNR             PIC  9(011).                     WTGSDR19
021700     10 E01-00-K-SORT            PIC  9(005).                     WTGSDR19
021800     10 E01-00-K-ISIS            PIC  9(002).                     WTGSDR19
021900     10 E01-00-BELEGTYP          PIC  X(004).                     WTGSDR19
022000     10 E01-00-UEBERBELEG        PIC  X(004).                     WTGSDR19
022100     10 E01-00-PAPIERFMT         PIC  X(004).                     WTGSDR19
022200     10 E01-00-PRODUKT           PIC  X(004).                     WTGSDR19
022300     10 E01-00-MRPAR-ID          PIC  X(016).                     WTGSDR19
022400     10 E01-00-ANZAHL            PIC  9(005).                     WTGSDR19
022500     10 E01-00-USERNAME          PIC  X(016).                     WTGSDR19
022600     10 E01-00-ORGEH-CODE        PIC  X(012).                     WTGSDR19
022700     10 E01-00-ORGEH-CODE-U      PIC  X(012).                     WTGSDR19
022800     10 E01-00-KURZBEZ           PIC  X(025).                     WTGSDR19
022900     10 E01-00-KUERZEL           PIC  X(008).                     WTGSDR19
023000     10 E01-00-KOSTEN            PIC  X(001).                     WTGSDR19
023100     10 E01-00-BELEGBERICHT      PIC  X(004).                     WTGSDR19
023200     10 E01-00-SPRACHEN          PIC  9(011).                     WTGSDR19
023300     10 E01-00-DATUMVON          PIC  X(010).                     WTGSDR19
023400     10 E01-00-DATUMBIS          PIC  X(010).                     WTGSDR19
023500     10 E01-00-MAND-ID           PIC  X(008).                     WTGSDR19
023600     10 E01-00-DRUCKDATUM        PIC  X(010).                     WTGSDR19
023700     10 E01-00-DRUCKVAR          PIC  X(001).                     WTGSDR19
023800     10 E01-00-VARB-KZ           PIC  X(001).                     WTGSDR19
         05  FILLER                    REDEFINES E01.                           
           10 FILLER                   PIC  X(162).                             
           10 E01-02-MENGE             PIC  X(007).                             
           10 FILLER                   PIC  X(3923).                            
023900                                                                  WTGSDR19
024000     EJECT                                                        WTGSDR19
024100*                                                                 WTGSDR19
024200***      NETTODATEN - INFO                                        WTGSDR19
024300*                                                                 WTGSDR19
024400     SKIP2                                                        WTGSDR19
024500     EXEC SQL                                                     WTGSDR19
024600       INCLUDE  WGP4INFO                                          WTGSDR19
024700     END-EXEC.                                                    WTGSDR19
024800     EJECT                                                        WTGSDR19
024900*                                                                 WTGSDR19
025000***      NETTODATEN - DATEN                                       WTGSDR19
025100*                                                                 WTGSDR19
025200     SKIP2                                                        WTGSDR19
025300     EXEC SQL                                                     WTGSDR19
025400       INCLUDE  WGP4NDAT                                          WTGSDR19
025500     END-EXEC.                                                    WTGSDR19
025600     EJECT                                                        WTGSDR19
                                                                                
                                                                                
                                                                                
                                                                                
025700*                                                                 WTGSDR19
025800***      E X T E R N E   D A T E N                                WTGSDR19
025900*                                                                 WTGSDR19
026000     SKIP3                                                        WTGSDR19
026100 LINKAGE SECTION.                                                 WTGSDR19
026200     SKIP3                                                        WTGSDR19
026300     EJECT                                                        WTGSDR19
026400*                                                                 WTGSDR19
026500***      D C F I L E 0 0  -  B E S C H R E I B U N G              WTGSDR19
026600*                                                                 WTGSDR19
026700     SKIP2                                                        WTGSDR19
026800 01  TAB-FILE-S.                                                  WTGSDR19
026900                                                                  WTGSDR19
027000     05  TAB-FILE                OCCURS           1 TO 50         WTGSDR19
027100                                 DEPENDING ON     TAB-FILE-MAX    WTGSDR19
027200                                 INDEXED BY       TFI-I.          WTGSDR19
027300       10  TFI-DDN               PIC  X(008).                     WTGSDR19
027400       10  FILLER                PIC  X(001).                     WTGSDR19
027500       10  TFI-FUNK              PIC  X(001).                     WTGSDR19
027600       10  TFI-SUBF              PIC  X(001).                     WTGSDR19
027700       10  FILLER                PIC  X(001).                     WTGSDR19
027800       10  TFI-SUBFO             PIC  X(001).                     WTGSDR19
027900       10  FILLER                PIC  X(001).                     WTGSDR19
028000       10  TFI-KEYP              PIC  9(003).                     WTGSDR19
028100       10  FILLER                PIC  X(001).                     WTGSDR19
028200       10  TFI-KEYL              PIC  9(003).                     WTGSDR19
028300     EJECT                                                        WTGSDR19
028400*                                                                 WTGSDR19
028500***      P  R  O  Z  E  D  U  R  T  E  I  L                       WTGSDR19
028600*                                                                 WTGSDR19
028700     SKIP3                                                        WTGSDR19
028800 PROCEDURE DIVISION                                               WTGSDR19
028900     .                                                            WTGSDR19
029000     SKIP3                                                        WTGSDR19
029100     EJECT                                                        WTGSDR19
029200*                                                                 WTGSDR19
029300***      H A U P T P R O G R A M M                                WTGSDR19
029400*                                                                 WTGSDR19
029500     SKIP3                                                        WTGSDR19
029600 HAUPTPROGRAMM                                                    WTGSDR19
029700     SECTION.                                                     WTGSDR19
                                                                                
029800                                                                  WTGSDR19
029900     PERFORM  VORLAUF                                             WTGSDR19
030000                                                                  WTGSDR19
030100     PERFORM    READNEXT-EIN01                                    WTGSDR19
030200                                                                  WTGSDR19
030300********************                                              WTGSDR19
030400     IF         EIN01-OKAY                                        WTGSDR19
030500     AND        E01-ISIS            =     '00'                    WTGSDR19
030600     THEN                                                         WTGSDR19
030700       PERFORM  BEFUELLEN-INFO                                    WTGSDR19
030800       PERFORM  TRY-INSERT-WGP4INFO                               WTGSDR19
030900       PERFORM  READNEXT-EIN01                                    WTGSDR19
031000     END-IF                                                       WTGSDR19
031100                                                                  WTGSDR19
031200     IF         EIN01-OKAY                                        WTGSDR19
031300     THEN                                                         WTGSDR19
031400       MOVE     E01-HV              TO     HF-E01-HV-ALT          WTGSDR19
031500     END-IF                                                       WTGSDR19
031600********************                                              WTGSDR19
031700                                                                  WTGSDR19
031800     PERFORM    WITH TEST BEFORE                                  WTGSDR19
031900     UNTIL      EIN01-NOK                                                 
      *      ITBC-44264                                                         
             IF BELEGTYP OF WGP4INFO      = 'HINT'                              
             THEN                                                               
               PERFORM  MENGE-VORZUGSAKTIE                                      
             END-IF                                                             
                                                                                
032000       PERFORM  VA-WGP1NDAT                                       WTGSDR19
032100       PERFORM  READNEXT-EIN01                                    WTGSDR19
032200     END-PERFORM                                                  WTGSDR19
032300                                                                  WTGSDR19
032400     IF         HF-REPORT-ID          NOT =  LOW-VALUES           WTGSDR19
032500     THEN                                                         WTGSDR19
032600       PERFORM  AUSGEBEN-SUMME-ISIN                               WTGSDR19
032700       PERFORM  AUSGEBEN-SUMME-GESAMT                             WTGSDR19
032800     END-IF                                                       WTGSDR19
032900                                                                  WTGSDR19
033000     PERFORM    SCHLUSSROUTINE                                    WTGSDR19
033100     MOVE       ZEROES                TO     RETURN-CODE          WTGSDR19
033200     STOP       RUN.                                              WTGSDR19
033300     EJECT                                                        WTGSDR19
033400*                                                                 WTGSDR19
033500***      U N T E R P R O G R A M M E                              WTGSDR19
033600*                                                                 WTGSDR19
033700     SKIP3                                                        WTGSDR19
033800*                                                                 WTGSDR19
033900***      V O R L A U F                                            WTGSDR19
034000*                                                                 WTGSDR19
034100     SKIP3                                                        WTGSDR19
034200 VORLAUF                                                          WTGSDR19
034300     SECTION.                                                     WTGSDR19
034400                                                                  WTGSDR19
034500     PERFORM    FIXDATEN-INITIALISIEREN                           WTGSDR19
034600     SET        ENV-BATCH           TO     TRUE                   WTGSDR19
034700                                                                  WTGSDR19
034800     MOVE      'DCDATI00'           TO     PROGRAMM               WTGSDR19
034900     CALL       PROGRAMM            USING  CDDATI00               WTGSDR19
035000                                                                  WTGSDR19
035100     PERFORM    OPEN-DCFILE00                                     WTGSDR19
035200                                                                  WTGSDR19
035300     MOVE       ZERO                TO     REIHENFOLGE            WTGSDR19
035400                                                                  WTGSDR19
035500     PERFORM    INIT-05                                           WTGSDR19
035600     PERFORM    INIT-99                                           WTGSDR19
035700                                                                  WTGSDR19
035800     .                                                            WTGSDR19
035900                                                                  WTGSDR19
036000 VORLAUF-END.                                                     WTGSDR19
036100     EXIT.                                                        WTGSDR19
036200     EJECT                                                        WTGSDR19
036300*                                                                 WTGSDR19
036400***      V E R A R B E I T U N G   W G P 1 I N F O                WTGSDR19
036500*                                                                 WTGSDR19
036600     SKIP3                                                        WTGSDR19
036700 BEFUELLEN-INFO                                                   WTGSDR19
036800     SECTION.                                                     WTGSDR19
036900                                                                  WTGSDR19
037000     MOVE       E01-00-BELEGTYP      TO  BELEGTYP                 WTGSDR19
037100     MOVE       E01-00-UEBERBELEG    TO  UEBERGEORDNETERBEL       WTGSDR19
037200     MOVE       E01-00-PAPIERFMT     TO  PAPIERFMT                WTGSDR19
037300     MOVE       E01-00-PRODUKT       TO  PRODUKT                  WTGSDR19
037400     MOVE       E01-00-MRPAR-ID      TO  MRPAR-ID                 WTGSDR19
037500     MOVE       E01-00-ANZAHL        TO  ANZAHL                   WTGSDR19
037600     MOVE       E01-00-USERNAME      TO  USERNAME                 WTGSDR19
037700     MOVE       E01-00-ORGEH-CODE    TO  ORGEH-CODE               WTGSDR19
037800     MOVE       E01-00-ORGEH-CODE-U  TO  ORGEH-CODE-USER          WTGSDR19
037900     MOVE       E01-00-KURZBEZ       TO  KURZBEZEICHNUNG          WTGSDR19
038000     MOVE       E01-00-KUERZEL       TO  KUERZEL                  WTGSDR19
038100     MOVE       E01-00-KOSTEN        TO  KOSTEN                   WTGSDR19
038200     MOVE       E01-00-BELEGBERICHT  TO  BELEGBERICHT             WTGSDR19
038300     MOVE       E01-00-SPRACHEN      TO  SPRACHEN                 WTGSDR19
038400     MOVE       E01-00-DATUMVON      TO  DATUMVON                 WTGSDR19
038500     MOVE       E01-00-DATUMBIS      TO  DATUMBIS                 WTGSDR19
038600     MOVE       E01-00-MAND-ID       TO  MAND-ID                  WTGSDR19
038700     MOVE       E01-00-DRUCKDATUM    TO  DRUCKDATUM               WTGSDR19
038800     MOVE       E01-00-DRUCKVAR      TO  DRUCKVARIANTE            WTGSDR19
038900     MOVE       E01-00-VARB-KZ       TO  VARB-KZ                  WTGSDR19
039000                                                                  WTGSDR19
039100     .                                                            WTGSDR19
039200                                                                  WTGSDR19
039300 BEFUELLEN-INFO-END.                                              WTGSDR19
039400     EXIT.                                                        WTGSDR19
039500     EJECT                                                        WTGSDR19
039600*                                                                 WTGSDR19
039700***      V E R A R B E I T U N G   N E T T O D A T E N            WTGSDR19
039800*                                                                 WTGSDR19
039900     SKIP3                                                        WTGSDR19
040000 VA-WGP1NDAT                                                      WTGSDR19
040100     SECTION.                                                     WTGSDR19
040200                                                                  WTGSDR19
040300     IF           E01-HV                >  HF-E01-HV-ALT          WTGSDR19
040400     THEN                                                         WTGSDR19
040500       PERFORM    AUSGEBEN-SUMME-ISIN                             WTGSDR19
040600       PERFORM    AUSGEBEN-SUMME-GESAMT                           WTGSDR19
040700                                                                  WTGSDR19
040800       MOVE       E01-HV                TO HF-E01-HV-ALT          WTGSDR19
040900       MOVE       LOW-VALUES            TO HF-E01-ISIN-ALT        WTGSDR19
041000       PERFORM    TRY-INSERT-WGP4INFO                             WTGSDR19
041100     END-IF                                                       WTGSDR19
041200                                                                  WTGSDR19
041300     IF           E01-ISIS              =  02                     WTGSDR19
041400     THEN                                                         WTGSDR19
041500       IF         HF-E01-ISIN-ALT       =  LOW-VALUES             WTGSDR19
041600       THEN                                                       WTGSDR19
041700         MOVE     E01-ISIN              TO HF-E01-ISIN-ALT        WTGSDR19
041800       ELSE                                                       WTGSDR19
041900         PERFORM  AUSGEBEN-SUMME-ISIN                             WTGSDR19
042000         MOVE     E01-ISIN              TO HF-E01-ISIN-ALT        WTGSDR19
042100       END-IF                                                     WTGSDR19
042200     END-IF                                                       WTGSDR19
042300                                                                  WTGSDR19
042400     MOVE         E01-DATEN             TO  HF-DETAILDAT-TEXT     WTGSDR19
042500     MOVE         E01-DATEN-LEN         TO  HF-DETAILDAT-LEN      WTGSDR19
042600     PERFORM      BEFUELLEN-NDAT                                  WTGSDR19
042700     PERFORM      INSERT-WGP4NDAT                                 WTGSDR19
042800                                                                  WTGSDR19
042900     ADD          E01-STIMMEN           TO RF-SUMME-ISIN          WTGSDR19
043000                                           RF-SUMME-GESAMT        WTGSDR19
043100                                                                  WTGSDR19
043200                                                                  WTGSDR19
043300     .                                                            WTGSDR19
043400                                                                  WTGSDR19
043500 VA-WGP1NDAT-END.                                                 WTGSDR19
043600     EXIT.                                                        WTGSDR19
043700     EJECT                                                        WTGSDR19
043800*                                                                 WTGSDR19
043900***      B E F U E L L E N - N D A T                              WTGSDR19
044000*                                                                 WTGSDR19
044100     SKIP3                                                        WTGSDR19
044200 BEFUELLEN-NDAT                                                   WTGSDR19
044300     SECTION.                                                     WTGSDR19
044400                                                                  WTGSDR19
044500     MOVE       HF-REPORT-ID       TO  REPORT-ID      OF WGP4NDAT WTGSDR19
044600     ADD        1                  TO  REIHENFOLGE    OF WGP4NDAT WTGSDR19
044700     MOVE       ZERO               TO  STRUKTURNUMMER OF WGP4NDAT WTGSDR19
044800     MOVE       HF-DETAILDAT       TO  DETAILDAT                  WTGSDR19
044900                                                                  WTGSDR19
045000     .                                                            WTGSDR19
045100                                                                  WTGSDR19
045200 BEFUELLEN-NDAT-END.                                              WTGSDR19
045300     EXIT.                                                        WTGSDR19
045400     EJECT                                                        WTGSDR19
045500*                                                                 WTGSDR19
045600***      AUSGEBEN SUMMENSATZ ISIN (SATZART 05)                    WTGSDR19
045700*                                                                 WTGSDR19
045800     SKIP2                                                        WTGSDR19
045900 AUSGEBEN-SUMME-ISIN                                              WTGSDR19
046000     SECTION.                                                     WTGSDR19
046100                                                                  WTGSDR19
046200     MOVE     RF-SUMME-ISIN    TO  ISIS-05-SUMME                  WTGSDR19
046300     MOVE     HF-E01-ISIN-ALT  TO  ISIS-05-ISIN                   WTGSDR19
046400                                                                  WTGSDR19
046500     MOVE     HF-ISIS-05       TO  HF-DETAILDAT-TEXT              WTGSDR19
046600     MOVE     57               TO  HF-DETAILDAT-LEN               WTGSDR19
046700                                                                  WTGSDR19
046800     PERFORM  BEFUELLEN-NDAT                                      WTGSDR19
046900     PERFORM  INSERT-WGP4NDAT                                     WTGSDR19
047000                                                                  WTGSDR19
047100     MOVE     ZERO             TO  RF-SUMME-ISIN                  WTGSDR19
047200                                                                  WTGSDR19
047300     .                                                            WTGSDR19
047400                                                                  WTGSDR19
047500 AUSGEBEN-SUMME-ISIN-END.                                         WTGSDR19
047600     EXIT.                                                        WTGSDR19
047700     EJECT                                                        WTGSDR19
047800*                                                                 WTGSDR19
047900***      AUSGEBEN SUMMENSATZ GESAMTSUMME (SATZART 99)             WTGSDR19
048000*                                                                 WTGSDR19
048100     SKIP2                                                        WTGSDR19
048200 AUSGEBEN-SUMME-GESAMT                                            WTGSDR19
048300     SECTION.                                                     WTGSDR19
048400                                                                  WTGSDR19
048500     MOVE    '00054'           TO  ISIS-99-NDAT                   WTGSDR19
048600     MOVE    'D'               TO  ISIS-99-SPRACHE                WTGSDR19
048700     MOVE     99               TO  ISIS-99-ISIS                   WTGSDR19
048800     MOVE     RF-SUMME-GESAMT  TO  ISIS-99-SUMME                  WTGSDR19
048900                                                                  WTGSDR19
049000     MOVE     HF-ISIS-99       TO  HF-DETAILDAT-TEXT              WTGSDR19
049100     MOVE     21               TO  HF-DETAILDAT-LEN               WTGSDR19
049200                                                                  WTGSDR19
049300     PERFORM  BEFUELLEN-NDAT                                      WTGSDR19
049400     PERFORM  INSERT-WGP4NDAT                                     WTGSDR19
049500                                                                  WTGSDR19
049600     MOVE     ZERO             TO  RF-SUMME-GESAMT                WTGSDR19
049700     MOVE     ZERO             TO  REIHENFOLGE                    WTGSDR19
049800                                                                  WTGSDR19
049900     .                                                            WTGSDR19
050000                                                                  WTGSDR19
050100 AUSGEBEN-SUMME-GESAMT-END.                                       WTGSDR19
050200     EXIT.                                                        WTGSDR19
050300     EJECT                                                        WTGSDR19
                                                                                
                                                                                
      *                                                                         
      *    ITBC-44264: Bei einer Vorzugsaktie soll die Menge der                
      *    Positionen anstatt der Stimmrechte ausgegeben werden.                
      *                                                                         
           SKIP2                                                                
       MENGE-VORZUGSAKTIE SECTION.                                              
           SKIP2                                                                
                                                                                
           MOVE SPACES              TO FI-ID OF VZAK                            
           MOVE SPACES              TO IDENT OF VZAK                            
           MOVE ZERO                TO DEPOTNR OF VZAK                          
           MOVE ZERO                TO DISP-DEPNR OF VZAK                       
           MOVE SPACES              TO SALDO-GILT OF VZAK                       
           MOVE ZERO                TO IND-SALDO-GILT OF VZAK                   
                                                                                
           IF E01-ISIS                    = 3                                   
           THEN                                                                 
             MOVE E01-00-K-ISIN           TO IDENT OF VZAK                      
             PERFORM SELECT-VORZUGSAKTIE                                        
           END-IF                                                               
                                                                                
           IF     FI-ID OF VZAK NOT       = SPACES                              
           AND    E01-00-K-DNR            > 0                                   
           THEN                                                                 
             MOVE E01-00-K-DNR            TO DISP-DEPNR OF VZAK                 
             MOVE DISP-DEPNR OF VZAK      TO DEPOTNR OF VZAK                    
             PERFORM SELECT-POSIT-SALDO-GILT                                    
             IF IND-SALDO-GILT = -1                                             
             THEN                                                               
               MOVE '0000000'             TO E01-02-MENGE                       
             ELSE                                                               
               MOVE SALDO-GILT OF VZAK    TO E01-02-MENGE                       
               MOVE SALDO-GILT OF VZAK    TO E01-STIMMEN                        
             END-IF                                                             
           END-IF                                                               
                                                                                
           CONTINUE.                                                            
      * END MENGE-VORZUGSAKTIE                                                  
                                                                                
                                                                                
      *                                                                         
      *    Feststellen ob es sich um eine Vorzugsaktie handelt                  
      *                                                                         
           SKIP2                                                                
       SELECT-VORZUGSAKTIE SECTION.                                             
           SKIP2                                                                
                                                                                
           MOVE  'SELECT-VORZUGSAKTIE' TO     DB2-ZUGRIFF                       
                                                                                
           EXEC SQL                                                             
             SELECT WPX.FI_ID                                                   
                                                                                
             INTO    :VZAK.FI-ID                                                
                                                                                
             FROM IDENT IDENTX                                                  
                                                                                
             INNER JOIN WP WPX                                                  
             ON WPX.WP_TST_BIS = IDENTX.IDENT_TST_BIS                           
             AND WPX.FI_ID = IDENTX.FK_ID                                       
             AND WPX.WERTPAPIER_TYP = 'AKT'                                     
             AND WPX.WERTPAPIER_ART = 'VZAK'                                    
                                                                                
             WHERE IDENTX.IDENT = :VZAK.IDENT                                   
             AND IDENTX.SCHEMA = 'ISIN'                                         
             AND IDENTX.FK_TYP = 5737                                           
             AND IDENTX.IDENT_DELKEY = 0                                        
             AND IDENTX.IDENT_TST_BIS = '2800-12-31-23.59.59.000000'            
                                                                                
             WITH UR                                                            
           END-EXEC                                                             
                                                                                
           EVALUATE     SQLCODE                                                 
             WHEN       ZERO                                                    
               CONTINUE                                                         
                                                                                
             WHEN      +100                                                     
               MOVE     SPACES                   TO  FI-ID OF VZAK              
                                                                                
             WHEN       OTHER                                                   
               PERFORM  MERRDB2                                                 
               PERFORM  PROGRAMM-ABBRUCH                                        
           END-EVALUATE                                                         
                                                                                
           CONTINUE.                                                            
      * END SELECT-VORZUGSAKTIE                                                 
                                                                                
                                                                                
      *                                                                         
      *    Menge zu Depot und FI ermitteln                                      
      *                                                                         
           SKIP2                                                                
       SELECT-POSIT-SALDO-GILT SECTION.                                         
           SKIP2                                                                
                                                                                
           MOVE  'SELECT-POSIT-SALDO-GILT' TO     DB2-ZUGRIFF                   
                                                                                
           EXEC SQL                                                             
             SELECT RIGHT (                                                     
                      DIGITS (                                                  
                        INT    (                                                
                          ROUND (                                               
                            SUM   (POSITX.SALDO_GILT                            
                                  ), 0                                          
                                )                                               
                               )                                                
                             ), 7                                               
                           )                                                    
                                                                                
             INTO :VZAK.SALDO-GILT :VZAK.IND-SALDO-GILT                         
                                                                                
             FROM DEPOT DEPOTX                                                  
                                                                                
             INNER JOIN WGD1POSI POSITX                                         
             ON POSITX.DEPOT_ID = DEPOTX.DEPOT_ID                               
             AND POSITX.FI_ID = :VZAK.FI-ID                                     
                                                                                
             WHERE DEPOTX.NUMMER = :VZAK.DEPOTNR                                
             AND DEPOTX.DEPOT_DELKEY = 0                                        
             AND POSITX.SALDO_GILT > 0                                          
                                                                                
             WITH UR                                                            
                                                                                
           END-EXEC                                                             
                                                                                
           EVALUATE     SQLCODE                                                 
             WHEN       ZERO                                                    
               CONTINUE                                                         
                                                                                
             WHEN      +100                                                     
               MOVE     0                   TO  SALDO-GILT OF VZAK              
                                                                                
             WHEN       OTHER                                                   
               PERFORM  MERRDB2                                                 
               PERFORM  PROGRAMM-ABBRUCH                                        
           END-EVALUATE                                                         
                                                                                
           CONTINUE.                                                            
      * END SELECT-POSIT-SALDO-GILT                                             
                                                                                
                                                                                
                                                                                
                                                                                
050400*                                                                 WTGSDR19
050500***      INITIALISIEREN SATZART 05                                WTGSDR19
050600*                                                                 WTGSDR19
050700     SKIP2                                                        WTGSDR19
050800 INIT-05                                                          WTGSDR19
050900     SECTION.                                                     WTGSDR19
051000                                                                  WTGSDR19
051100     MOVE ALL   X'79'              TO  HF-ISIS-05                 WTGSDR19
051200     MOVE        '00054'           TO  ISIS-05-NDAT               WTGSDR19
051300     MOVE        'D'               TO  ISIS-05-SPRACHE            WTGSDR19
051400     MOVE         05               TO  ISIS-05-ISIS               WTGSDR19
051500     MOVE         ZERO             TO  ISIS-05-SUMME              WTGSDR19
051600                                                                  WTGSDR19
051700     .                                                            WTGSDR19
051800                                                                  WTGSDR19
051900 INIT-05-END.                                                     WTGSDR19
052000     EXIT.                                                        WTGSDR19
052100     EJECT                                                        WTGSDR19
052200*                                                                 WTGSDR19
052300***      INITIALISIEREN SATZART 99                                WTGSDR19
052400*                                                                 WTGSDR19
052500     SKIP2                                                        WTGSDR19
052600 INIT-99                                                          WTGSDR19
052700     SECTION.                                                     WTGSDR19
052800                                                                  WTGSDR19
052900     MOVE ALL   X'79'              TO  HF-ISIS-99                 WTGSDR19
053000     MOVE        '00054'           TO  ISIS-99-NDAT               WTGSDR19
053100     MOVE        'D'               TO  ISIS-99-SPRACHE            WTGSDR19
053200     MOVE         99               TO  ISIS-99-ISIS               WTGSDR19
053300     MOVE         ZERO             TO  ISIS-99-SUMME              WTGSDR19
053400                                                                  WTGSDR19
053500     .                                                            WTGSDR19
053600                                                                  WTGSDR19
053700 INIT-99-END.                                                     WTGSDR19
053800     EXIT.                                                        WTGSDR19
053900     EJECT                                                        WTGSDR19
054000*                                                                 WTGSDR19
054100***      S C H L U S S R O U T I N E                              WTGSDR19
054200*                                                                 WTGSDR19
054300     SKIP3                                                        WTGSDR19
054400 SCHLUSSROUTINE                                                   WTGSDR19
054500     SECTION.                                                     WTGSDR19
054600                                                                  WTGSDR19
054700     PERFORM     CLOSE-DCFILE00                                   WTGSDR19
054800                                                                  WTGSDR19
054900                                                                  WTGSDR19
055000     .                                                            WTGSDR19
055100                                                                  WTGSDR19
055200 SCHLUSSROUTINE-END.                                              WTGSDR19
055300     EXIT.                                                        WTGSDR19
055400     EJECT                                                        WTGSDR19
055500*                                                                 WTGSDR19
055600***      S T A N D A R D R O U T I N E N                          WTGSDR19
055700*                                                                 WTGSDR19
055800     SKIP3                                                        WTGSDR19
055900*---------------------------------------------------------------* WTGSDR19
056000*    *** ACHTUNG ***                                            * WTGSDR19
056100*    AB DIESEM ZEITPUNKT SIND NUR MEHR STANDARD-ROUTINEN ZU     * WTGSDR19
056200*    KODIEREN, DIE   K E I N E   APPLIKATIONSSPEZIFISCHE        * WTGSDR19
056300*    LOGIK ENTHALTEN DÜRFEN.                                    * WTGSDR19
056400*---------------------------------------------------------------* WTGSDR19
056500     SKIP3                                                        WTGSDR19
056600*                                                                 WTGSDR19
056700***      FIXDATEN INITIALISIEREN                                  WTGSDR19
056800*                                                                 WTGSDR19
056900     SKIP2                                                        WTGSDR19
057000 FIXDATEN-INITIALISIEREN                                          WTGSDR19
057100     SECTION.                                                     WTGSDR19
057200                                                                  WTGSDR19
057300     COPY      UJTFIXD.                                           WTGSDR19
057400     .                                                            WTGSDR19
057500                                                                  WTGSDR19
057600 END-SECTION.                                                     WTGSDR19
057700     EXIT.                                                        WTGSDR19
057800     EJECT                                                        WTGSDR19
057900*                                                                 WTGSDR19
058000***      LESEN EIN01                                              WTGSDR19
058100*                                                                 WTGSDR19
058200     SKIP2                                                        WTGSDR19
058300 READNEXT-EIN01                                                   WTGSDR19
058400     SECTION.                                                     WTGSDR19
058500                                                                  WTGSDR19
058600     MOVE       SPACES              TO     EBER01                 WTGSDR19
058700                                                                  WTGSDR19
058800     INITIALIZE CDFILE00                                          WTGSDR19
058900     SET        FI00F-READ          TO     TRUE                   WTGSDR19
059000     SET        FI00SF-SEQ          TO     TRUE                   WTGSDR19
059100     MOVE      'EIN01'              TO     FI00U-DDNAME           WTGSDR19
059200                                                                  WTGSDR19
059300     MOVE      'DCFILE00'           TO     PROGRAMM               WTGSDR19
059400     CALL       PROGRAMM            USING  CDFILE00,              WTGSDR19
059500                                           EBER01                 WTGSDR19
059600                                                                  WTGSDR19
059700     MOVE       FI00RC              TO     EIN01-STATUS           WTGSDR19
059800                                                                  WTGSDR19
059900     IF         FI00RC-ABEND                                      WTGSDR19
060000     THEN                                                         WTGSDR19
060100       PERFORM  PROGRAMM-ABBRUCH                                  WTGSDR19
060200     END-IF                                                       WTGSDR19
060300                                                                  WTGSDR19
060400     .                                                            WTGSDR19
060500                                                                  WTGSDR19
060600 READNEXT-EIN01-END.                                              WTGSDR19
060700     EXIT.                                                        WTGSDR19
060800     EJECT                                                        WTGSDR19
060900*                                                                 WTGSDR19
061000***      ERÖFFNEN DATEIEN                                         WTGSDR19
061100*                                                                 WTGSDR19
061200     SKIP2                                                        WTGSDR19
061300 OPEN-DCFILE00                                                    WTGSDR19
061400     SECTION.                                                     WTGSDR19
061500                                                                  WTGSDR19
061600     CALL        'DCPTRTAB'       USING    PARM-PTR,              WTGSDR19
061700                                           TAB-FILE-D             WTGSDR19
061800     SET          ADDRESS OF TAB-FILE-S    TO   PARM-PTR          WTGSDR19
061900                                                                  WTGSDR19
062000     COMPUTE      TAB-FILE-MAX      =      LENGTH OF TAB-FILE-D   WTGSDR19
062100                                    /      LENGTH OF TAB-FILE     WTGSDR19
062200                                                                  WTGSDR19
062300                                                                  WTGSDR19
062400     PERFORM      WITH TEST         BEFORE                        WTGSDR19
062500     VARYING      TFI-I             FROM   1  BY  1               WTGSDR19
062600     UNTIL        TFI-I             >      TAB-FILE-MAX           WTGSDR19
062700                                                                  WTGSDR19
062800       MOVE       TFI-FUNK(TFI-I)   TO     FI00FUNK               WTGSDR19
062900       MOVE       TFI-SUBF(TFI-I)   TO     FI00SUBF               WTGSDR19
063000       MOVE       TFI-SUBFO(TFI-I)  TO     FI00SUBF-OPEN          WTGSDR19
063100       MOVE       TFI-DDN(TFI-I)    TO     FI00U-DDNAME           WTGSDR19
063200       MOVE       TFI-KEYP(TFI-I)   TO     FI00U-KEYP             WTGSDR19
063300       MOVE       TFI-KEYL(TFI-I)   TO     FI00U-KEYL             WTGSDR19
063400                                                                  WTGSDR19
063500       MOVE      'DCFILE00'         TO     PROGRAMM               WTGSDR19
063600       CALL       PROGRAMM          USING  CDFILE00               WTGSDR19
063700                                                                  WTGSDR19
063800       IF         FI00RC-ABEND                                    WTGSDR19
063900       THEN                                                       WTGSDR19
064000         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR19
064100       END-IF                                                     WTGSDR19
064200                                                                  WTGSDR19
064300     END-PERFORM                                                  WTGSDR19
064400                                                                  WTGSDR19
064500     .                                                            WTGSDR19
064600                                                                  WTGSDR19
064700 OPEN-DCFILE00-END.                                               WTGSDR19
064800     EXIT.                                                        WTGSDR19
064900     EJECT                                                        WTGSDR19
065000*                                                                 WTGSDR19
065100***      SCHLIESSEN DATEIEN                                       WTGSDR19
065200*                                                                 WTGSDR19
065300     SKIP2                                                        WTGSDR19
065400 CLOSE-DCFILE00                                                   WTGSDR19
065500     SECTION.                                                     WTGSDR19
065600                                                                  WTGSDR19
065700     INITIALIZE CDFILE00                                          WTGSDR19
065800     SET        FI00F-CLOSE-ALL     TO     TRUE                   WTGSDR19
065900                                                                  WTGSDR19
066000     MOVE      'DCFILE00'           TO     PROGRAMM               WTGSDR19
066100     CALL       PROGRAMM            USING  CDFILE00               WTGSDR19
066200                                                                  WTGSDR19
066300     IF         FI00RC-ABEND                                      WTGSDR19
066400     THEN                                                         WTGSDR19
066500       PERFORM  PROGRAMM-ABBRUCH                                  WTGSDR19
066600     END-IF                                                       WTGSDR19
066700                                                                  WTGSDR19
066800     .                                                            WTGSDR19
066900                                                                  WTGSDR19
067000 CLOSE-DCFILE00-END.                                              WTGSDR19
067100     EXIT.                                                        WTGSDR19
067200     EJECT                                                        WTGSDR19
067300*                                                                 WTGSDR19
067400***      AKT. TIMESTAMP ERMITTELN                                 WTGSDR19
067500*                                                                 WTGSDR19
067600     SKIP2                                                        WTGSDR19
067700 SET-CURRENT-TS                                                   WTGSDR19
067800     SECTION.                                                     WTGSDR19
067900                                                                  WTGSDR19
068000     MOVE     'SET-CURR-TS'  TO  DB2-ZUGRIFF                      WTGSDR19
068100                                                                  WTGSDR19
068200     EXEC SQL                                                     WTGSDR19
068300       SET    :HF-REPORT-ID  = CURRENT TIMESTAMP                  WTGSDR19
068400     END-EXEC                                                     WTGSDR19
068500                                                                  WTGSDR19
068600     PERFORM   CHK-SQLCODE-OK                                     WTGSDR19
068700                                                                  WTGSDR19
068800     .                                                            WTGSDR19
068900                                                                  WTGSDR19
069000 SET-CURRENT-TS-END.                                              WTGSDR19
069100     EXIT.                                                        WTGSDR19
069200     EJECT                                                        WTGSDR19
069300*                                                                 WTGSDR19
069400***      INSERT WGP4INFO, BIS NICHT MEHR DUPL. KEY (OD. >999MAL): WTGSDR19
069500***      IMMER NEUER TIMESTAMP                                    WTGSDR19
069600*                                                                 WTGSDR19
069700     SKIP2                                                        WTGSDR19
069800 TRY-INSERT-WGP4INFO                                              WTGSDR19
069900     SECTION.                                                     WTGSDR19
070000                                                                  WTGSDR19
070100     PERFORM    SET-CURRENT-TS                                    WTGSDR19
070200     MOVE       HF-REPORT-ID   TO  REPORT-ID OF WGP4INFO          WTGSDR19
070300     PERFORM    INSERT-WGP4INFO                                   WTGSDR19
070400                                                                  WTGSDR19
070500     PERFORM    WITH TEST   BEFORE                                WTGSDR19
070600     VARYING I  FROM 1      BY 1                                  WTGSDR19
070700     UNTIL      SQLCODE     =  ZERO                               WTGSDR19
070800     OR         I           >  999                                WTGSDR19
070900       PERFORM  SET-CURRENT-TS                                    WTGSDR19
071000       MOVE     HF-REPORT-ID   TO  REPORT-ID OF WGP4INFO          WTGSDR19
071100                                                                  WTGSDR19
071200       PERFORM  INSERT-WGP4INFO                                   WTGSDR19
071300     END-PERFORM                                                  WTGSDR19
071400                                                                  WTGSDR19
071500                                                                  WTGSDR19
071600     IF         SQLCODE     NOT =  ZERO                           WTGSDR19
071700     THEN                                                         WTGSDR19
071800       PERFORM  MERRDB2                                           WTGSDR19
071900                                                                  WTGSDR19
072000       PERFORM  SCHLUSSROUTINE                                    WTGSDR19
072100     END-IF                                                       WTGSDR19
072200                                                                  WTGSDR19
072300     .                                                            WTGSDR19
072400                                                                  WTGSDR19
072500 TRY-INSERT-WGP4INFO-END.                                         WTGSDR19
072600     EXIT.                                                        WTGSDR19
072700     EJECT                                                        WTGSDR19
072800*                                                                 WTGSDR19
072900***      INSERT INFO                                              WTGSDR19
073000*                                                                 WTGSDR19
073100     SKIP2                                                        WTGSDR19
073200 INSERT-WGP4INFO                                                  WTGSDR19
073300     SECTION.                                                     WTGSDR19
073400                                                                  WTGSDR19
073500     MOVE     'INS-INFO'        TO  DB2-ZUGRIFF                   WTGSDR19
073600                                                                  WTGSDR19
073700     EXEC SQL                                                     WTGSDR19
073800       INSERT                                                     WTGSDR19
073900         INTO  WGP4INFO                                           WTGSDR19
074000             ( REPORT_ID                                          WTGSDR19
074100              ,BELEGTYP                                           WTGSDR19
074200              ,UEBERGEORDNETERBEL                                 WTGSDR19
074300              ,PAPIERFMT                                          WTGSDR19
074400              ,PRODUKT                                            WTGSDR19
074500              ,MRPAR_ID                                           WTGSDR19
074600              ,ANZAHL                                             WTGSDR19
074700              ,USERNAME                                           WTGSDR19
074800              ,ORGEH_CODE                                         WTGSDR19
074900              ,ORGEH_CODE_USER                                    WTGSDR19
075000              ,KURZBEZEICHNUNG                                    WTGSDR19
075100              ,KUERZEL                                            WTGSDR19
075200              ,KOSTEN                                             WTGSDR19
075300              ,BELEGBERICHT                                       WTGSDR19
075400              ,SPRACHEN                                           WTGSDR19
075500              ,DATUMVON                                           WTGSDR19
075600              ,DATUMBIS                                           WTGSDR19
075700              ,MAND_ID                                            WTGSDR19
075800              ,DRUCKDATUM                                         WTGSDR19
075900              ,DRUCKVARIANTE                                      WTGSDR19
076000              ,VARB_KZ                                            WTGSDR19
076100              ,VERARBEITUNGSZEIT                                  WTGSDR19
076200             )                                                    WTGSDR19
076300         VALUES                                                   WTGSDR19
076400             (:WGP4INFO.REPORT-ID                                 WTGSDR19
076500             ,:WGP4INFO.BELEGTYP                                  WTGSDR19
076600             ,:WGP4INFO.UEBERGEORDNETERBEL                        WTGSDR19
076700             ,:WGP4INFO.PAPIERFMT                                 WTGSDR19
076800             ,:WGP4INFO.PRODUKT                                   WTGSDR19
076900             ,:WGP4INFO.MRPAR-ID                                  WTGSDR19
077000             ,:WGP4INFO.ANZAHL                                    WTGSDR19
077100             ,:WGP4INFO.USERNAME                                  WTGSDR19
077200             ,:WGP4INFO.ORGEH-CODE                                WTGSDR19
077300             ,:WGP4INFO.ORGEH-CODE-USER                           WTGSDR19
077400             ,:WGP4INFO.KURZBEZEICHNUNG                           WTGSDR19
077500             ,:WGP4INFO.KUERZEL                                   WTGSDR19
077600             ,:WGP4INFO.KOSTEN                                    WTGSDR19
077700             ,:WGP4INFO.BELEGBERICHT                              WTGSDR19
077800             ,:WGP4INFO.SPRACHEN                                  WTGSDR19
077900             ,:WGP4INFO.DATUMVON                                  WTGSDR19
078000             ,:WGP4INFO.DATUMBIS                                  WTGSDR19
078100             ,:WGP4INFO.MAND-ID                                   WTGSDR19
078200             ,:WGP4INFO.DRUCKDATUM                                WTGSDR19
078300             ,:WGP4INFO.DRUCKVARIANTE                             WTGSDR19
078400             ,:WGP4INFO.VARB-KZ                                   WTGSDR19
078500             , CURRENT TIMESTAMP                                  WTGSDR19
078600             )                                                    WTGSDR19
078700     END-EXEC                                                     WTGSDR19
078800                                                                  WTGSDR19
078900     PERFORM   CHK-SQLCODE-OK-DUPL                                WTGSDR19
079000                                                                  WTGSDR19
079100     .                                                            WTGSDR19
079200                                                                  WTGSDR19
079300 INSERT-WGP4INFO-END.                                             WTGSDR19
079400     EXIT.                                                        WTGSDR19
079500     EJECT                                                        WTGSDR19
079600*                                                                 WTGSDR19
079700***      INSERT NDAT                                              WTGSDR19
079800*                                                                 WTGSDR19
079900     SKIP2                                                        WTGSDR19
080000 INSERT-WGP4NDAT                                                  WTGSDR19
080100     SECTION.                                                     WTGSDR19
080200                                                                  WTGSDR19
080300     MOVE     'INS-NDAT' TO  DB2-ZUGRIFF                          WTGSDR19
080400                                                                  WTGSDR19
080500     EXEC SQL                                                     WTGSDR19
080600       INSERT                                                     WTGSDR19
080700         INTO  WGP4NDAT                                           WTGSDR19
080800             ( REPORT_ID                                          WTGSDR19
080900              ,REIHENFOLGE                                        WTGSDR19
081000              ,STRUKTURNUMMER                                     WTGSDR19
081100              ,DETAILDAT                                          WTGSDR19
081200             )                                                    WTGSDR19
081300         VALUES                                                   WTGSDR19
081400             (:WGP4NDAT.REPORT-ID                                 WTGSDR19
081500             ,:WGP4NDAT.REIHENFOLGE                               WTGSDR19
081600             ,:WGP4NDAT.STRUKTURNUMMER                            WTGSDR19
081700             ,:WGP4NDAT.DETAILDAT                                 WTGSDR19
081800             )                                                    WTGSDR19
081900     END-EXEC                                                     WTGSDR19
082000                                                                  WTGSDR19
082100     PERFORM   CHK-SQLCODE-OK                                     WTGSDR19
082200                                                                  WTGSDR19
082300     .                                                            WTGSDR19
082400                                                                  WTGSDR19
082500 INSERT-WGP4NDAT-END.                                             WTGSDR19
082600     EXIT.                                                        WTGSDR19
082700     EJECT                                                        WTGSDR19
082800*                                                                 WTGSDR19
082900***      SQLCODE PRÜFEN - NUR 0 ERLAUBT                           WTGSDR19
083000*                                                                 WTGSDR19
083100     SKIP2                                                        WTGSDR19
083200 CHK-SQLCODE-OK                                                   WTGSDR19
083300     SECTION.                                                     WTGSDR19
083400                                                                  WTGSDR19
083500     EVALUATE     SQLCODE                                         WTGSDR19
083600       WHEN       ZERO                                            WTGSDR19
083700         CONTINUE                                                 WTGSDR19
083800                                                                  WTGSDR19
083900       WHEN       OTHER                                           WTGSDR19
084000         PERFORM  MERRDB2                                         WTGSDR19
084100         PERFORM  SCHLUSSROUTINE                                  WTGSDR19
084200     END-EVALUATE                                                 WTGSDR19
084300                                                                  WTGSDR19
084400     .                                                            WTGSDR19
084500                                                                  WTGSDR19
084600 CHK-SQLCODE-OK-END.                                              WTGSDR19
084700     EXIT.                                                        WTGSDR19
084800     EJECT                                                        WTGSDR19
084900*                                                                 WTGSDR19
085000***      SQLCODE PRÜFEN - 0, DUPL.KEY ERLAUBT                     WTGSDR19
085100*                                                                 WTGSDR19
085200     SKIP2                                                        WTGSDR19
085300 CHK-SQLCODE-OK-DUPL                                              WTGSDR19
085400     SECTION.                                                     WTGSDR19
085500                                                                  WTGSDR19
085600     EVALUATE     SQLCODE                                         WTGSDR19
085700       WHEN       ZERO                                            WTGSDR19
085800       WHEN       -803                                            WTGSDR19
085900         CONTINUE                                                 WTGSDR19
086000                                                                  WTGSDR19
086100       WHEN       OTHER                                           WTGSDR19
086200         PERFORM  MERRDB2                                         WTGSDR19
086300         PERFORM  SCHLUSSROUTINE                                  WTGSDR19
086400     END-EVALUATE                                                 WTGSDR19
086500                                                                  WTGSDR19
086600     .                                                            WTGSDR19
086700                                                                  WTGSDR19
086800 CHK-SQLCODE-OK-DUPL-END.                                         WTGSDR19
086900     EXIT.                                                        WTGSDR19
087000*                                                                 WTGSDR19
087100***      AUFRUFEN STANDARD FEHLERROUTINEN                         WTGSDR19
087200*                                                                 WTGSDR19
087300     SKIP2                                                        WTGSDR19
087400     METEX-ERROR                                                  WTGSDR19
087500       DB2                                                        WTGSDR19
087600     END-METEX                                                    WTGSDR19
087700     EJECT                                                        WTGSDR19
087800*                                                                 WTGSDR19
087900***      PROGRAMMABBRUCH                                          WTGSDR19
088000*                                                                 WTGSDR19
088100     SKIP2                                                        WTGSDR19
088200 PROGRAMM-ABBRUCH                                                 WTGSDR19
088300     SECTION.                                                     WTGSDR19
088400                                                                  WTGSDR19
088500     DISPLAY   PROGNAME,                                          WTGSDR19
088600              ' ABEND: FEHLERHINWEIS AUF SYSPRINT BEACHTEN'       WTGSDR19
088700       UPON    CONSOLE                                            WTGSDR19
088800                                                                  WTGSDR19
088900                                                                  WTGSDR19
089000     EVALUATE  TRUE                                               WTGSDR19
089100                                                                  WTGSDR19
089200       WHEN    DUMP-PRINT                                         WTGSDR19
089300         MOVE  3001                 TO     DUMP-CODE              WTGSDR19
089400         MOVE 'ILBOABN0'            TO     PROGRAMM               WTGSDR19
089500         CALL  PROGRAMM             USING  DUMP-CODE              WTGSDR19
089600                                                                  WTGSDR19
089700       WHEN    OTHER                                              WTGSDR19
089800         MOVE  3001                 TO     RETURN-CODE            WTGSDR19
089900         STOP  RUN                                                WTGSDR19
090000                                                                  WTGSDR19
090100     END-EVALUATE                                                 WTGSDR19
090200                                                                  WTGSDR19
090300     .                                                            WTGSDR19
090400                                                                  WTGSDR19
090500     SKIP3                                                        WTGSDR19
090600     SKIP3                                                        WTGSDR19
090700     SKIP3                                                        WTGSDR19
090800*                                                                 WTGSDR19
090900***      Q U E L L E N P R O G R A M M E N D E                    WTGSDR19
091000*                                                                 WTGSDR19
091100     SKIP3                                                        WTGSDR19
091200 END PROGRAM  WTGSDR19.                                           WTGSDR19
