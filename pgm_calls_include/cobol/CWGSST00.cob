000100******************************************************************CWGSST00
000200* LÄNGE=420                                                      *CWGSST00
000300*                   C O P Y   C W G S S T 0 0                    *CWGSST00
000400*                                                                *CWGSST00
000500*                    PARAMETERLEISTE WCGSST00                    *CWGSST00
000600*                                                                *CWGSST00
000700******************************************************************CWGSST00
000800* D. ERNST / 12.09.2002 / DWGS: GEOS SCHNITTSTELLEN              *CWGSST00
000900*----------------------------------------------------------------*CWGSST00
001000*                                                                *CWGSST00
001100*                       *  PARAMETERLEISTE                       *CWGSST00
001200     05  WGSST00.                                                 **000001
001300*                                                                *CWGSST00
001400*                                                                *CWGSST00
001500*                                                                *CWGSST00
001600*----------------  Ü B E R G A B E F E L D E R  -----------------*CWGSST00
001700*                                                                *CWGSST00
001800*                                                                *CWGSST00
001900*                       *  ÜBERGABEFELDER                        *CWGSST00
002000           10  SST00-UEB.                                         **000001
002100*                                                                *CWGSST00
002200*                       *  AUFRUF                                *CWGSST00
002300*                       *    "N" - NORMALAUFRUF                  *CWGSST00
002400*                       *    "F" - FOLGEAUFRUF                   *CWGSST00
002500*                       *    (CURSORVERARBEITUNG)                *CWGSST00
002600*                       *    "E" - ENDEAUFRUF (ENDE BEI          *CWGSST00
002700*                       *    CURSORVERARBEITUNG)                 *CWGSST00
002800             15  SST00-AUF       PIC  X(001).                     **000001
002900               88  SST00-AUF-NORM                                 CWGSST00
003000                                 VALUE  'N'.                      CWGSST00
003100               88  SST00-AUF-FOLGE                                CWGSST00
003200                                 VALUE  'F'.                      CWGSST00
003300               88  SST00-AUF-ENDE                                 CWGSST00
003400                                 VALUE  'E'.                      CWGSST00
003500*                                                                *CWGSST00
003600*                       *  ZUGRIFF                               *CWGSST00
003700*                       *    "STTAFE00" - LESEN ALLE STTA-SÄTZE  *CWGSST00
003800*                       *    "STTASE00" - LESEN 1 STTA-SATZ      *CWGSST00
003900*                       *    (TNAME)                             *CWGSST00
004000*                       *    "STTAIN00" - EINFÜGEN STTA-SATZ     *CWGSST00
004100*                       *    "STTAUP00" - ÄNDERN BESTIMMTEN STTA-*CWGSST00
004200*                       *    SATZ                                *CWGSST00
004300*                       *    "STTADE00" - LÖSCHEN BESTIMMTEN     *CWGSST00
004400*                       *    STTA-SATZ                           *CWGSST00
004500*                       *    "STTHFE00" - LESEN ALLE STTH-SÄTZE  *CWGSST00
004600*                       *    "STTHSE00" - LESEN 1 STTH-SATZ      *CWGSST00
004700*                       *    (TNAME, TS)                         *CWGSST00
004800*                       *    "STTHIN00" - EINFÜGEN STTH-SATZ     *CWGSST00
004900*                       *    "STTHUP00" - ÄNDERN BESTIMMTEN STTH-*CWGSST00
005000*                       *    SATZ                                *CWGSST00
005100*                       *    "STTHDE00" - LÖSCHEN BESTIMMTEN     *CWGSST00
005200*                       *    STTH-SATZ                           *CWGSST00
005300*                       *    "STAAFE00" - LESEN ALLE STAA-SÄTZE  *CWGSST00
005400*                       *    "STAASE00" - LESEN 1 STAA-SATZ      *CWGSST00
005500*                       *    (TNAME, ANAME)                      *CWGSST00
005600*                       *    "STAAIN00" - EINFÜGEN STAA-SATZ     *CWGSST00
005700*                       *    "STAAIN01" - EINFÜGEN STAA-SATZ, ,  *CWGSST00
005800*                       *    NACHZIEHEN VIRT.                    *CWGSST00
005900*                       *    ZEILE, ARCHIV.                      *CWGSST00
006000*                       *    "STAAUP00" - ÄNDERN BESTIMMTEN STAA-*CWGSST00
006100*                       *    SATZ                                *CWGSST00
006200*                       *    "STAAUP01" - ÄND. 1 STAA-SATZ,      *CWGSST00
006300*                       *    NACHZIEHEN VIRT. ZEILE,             *CWGSST00
006400*                       *    ARCHIV.                             *CWGSST00
006500*                       *    "STAADE00" - LÖSCHEN BESTIMMTEN     *CWGSST00
006600*                       *    STAA-SATZ                           *CWGSST00
006700*                       *    "STAADE01" - LÖSCHEN BEST. STAA-    *CWGSST00
006800*                       *    SATZ, AKT. VIRT. ZEILE,             *CWGSST00
006900*                       *    ARCHIV.                             *CWGSST00
007000*                       *    "STAADE02" - LÖSCHEN VIRT. ZEILE,   *CWGSST00
007100*                       *    ARCHIV.                             *CWGSST00
007200*                       *    "STAHFE00" - LESEN ALLE STAH-SÄTZE  *CWGSST00
007300*                       *    "STAHSE00" - LESEN 1 STAH-SATZ      *CWGSST00
007400*                       *    (TNAME, ANAME, TS)                  *CWGSST00
007500*                       *    "STAHIN00" - EINFÜGEN STAH-SATZ     *CWGSST00
007600*                       *    "STAHUP00" - ÄNDERN BESTIMMTEN STAH-*CWGSST00
007700*                       *    SATZ                                *CWGSST00
007800*                       *    "STAHDE00" - LÖSCHEN BESTIMMTEN     *CWGSST00
007900*                       *    STAH-SATZ                           *CWGSST00
008000*                       *    "STDAFE00" - LESEN ALLE STDA-SÄTZE  *CWGSST00
008100*                       *    "STDAFE01" - SUCHEN ALLE STDA-KEYS  *CWGSST00
008200*                       *    "STDAFE02" - LESEN STDA-SÄTZE,      *CWGSST00
008300*                       *    BELIEBIGES KEYFELD                  *CWGSST00
008400*                       *    "STDASE00" - LESEN 1 STDA-SATZ      *CWGSST00
008500*                       *    (TNAME, KEY, ANAME)                 *CWGSST00
008600*                       *    "STDAIN00" - EINFÜGEN STDA-SATZ     *CWGSST00
008700*                       *    "STDAIN01" - EINFÜGEN STDA-SATZ,    *CWGSST00
008800*                       *    NACHZIEHEN VIRT. ZEILE,             *CWGSST00
008900*                       *    ARCHIV.                             *CWGSST00
009000*                       *    "STDAUP00" - ÄNDERN BESTIMMTEN STDA-*CWGSST00
009100*                       *    SATZ                                *CWGSST00
009200*                       *    "STDAUP01" - ÄND. 1 STDA-SATZ,      *CWGSST00
009300*                       *    NACHZIEHEN VIRT. ZEILE,             *CWGSST00
009400*                       *    ARCHIV.                             *CWGSST00
009500*                       *    "STDADE00" - LÖSCHEN BESTIMMTEN     *CWGSST00
009600*                       *    STDA-SATZ                           *CWGSST00
009700*                       *    "STDADE01" - LÖSCHEN BEST. STAA-    *CWGSST00
009800*                       *    SATZ, AKT. VIRT. ZEILE,             *CWGSST00
009900*                       *    ARCHIV.                             *CWGSST00
010000*                       *    "STDADE02" - LÖSCHEN VIRT. ZEILE,   *CWGSST00
010100*                       *    ARCHIV.                             *CWGSST00
010200*                       *    "STDHFE00" - LESEN ALLE STDH-SÄTZE  *CWGSST00
010300*                       *    "STDHSE00" - LESEN 1 STDH-SATZ      *CWGSST00
010400*                       *    (TNAME, KEY, ANAME, TS)             *CWGSST00
010500*                       *    "STDHIN00" - EINFÜGEN STDH-SATZ     *CWGSST00
010600*                       *    "STDHUP00" - ÄNDERN BESTIMMTEN STDH-*CWGSST00
010700*                       *    SATZ                                *CWGSST00
010800*                       *    "STDHDE00" - LÖSCHEN BESTIMMTEN     *CWGSST00
010900*                       *    STDH-SATZ                           *CWGSST00
011000*                       *    "VIRTZEIL" - FETCH: DATEN UND       *CWGSST00
011100*                       *    ATTRIBUTE ZU 1 VIRT. ZEILE          *CWGSST00
011200*                       *    "NURKEY00" - FETCH: NUR KEYS AUS    *CWGSST00
011300*                       *    STDA/H                              *CWGSST00
011400*                       *    "ANZATT00" - SELECT: ANZAHL         *CWGSST00
011500*                       *    ATTRIBUTE                           *CWGSST00
011600             15  SST00-ZUG       PIC  X(008).                     **000002
011700*                                                                *CWGSST00
011800*                                                                *CWGSST00
011900*------------------------  STTA-TABELLE  ------------------------*CWGSST00
012000*                                                                *CWGSST00
012100*                                                                *CWGSST00
012200               88  SST00-ZUG-STTA-FE-00                           CWGSST00
012300                                 VALUE  'STTAFE00'.               CWGSST00
012400               88  SST00-ZUG-STTA-SE-00                           CWGSST00
012500                                 VALUE  'STTASE00'.               CWGSST00
012600               88  SST00-ZUG-STTA-IN-00                           CWGSST00
012700                                 VALUE  'STTAIN00'.               CWGSST00
012800               88  SST00-ZUG-STTA-UP-00                           CWGSST00
012900                                 VALUE  'STTAUP00'.               CWGSST00
013000               88  SST00-ZUG-STTA-DE-00                           CWGSST00
013100                                 VALUE  'STTADE00'.               CWGSST00
013200*                                                                *CWGSST00
013300*                                                                *CWGSST00
013400*------------------------  STTH-TABELLE  ------------------------*CWGSST00
013500*                                                                *CWGSST00
013600*                                                                *CWGSST00
013700               88  SST00-ZUG-STTH-FE-00                           CWGSST00
013800                                 VALUE  'STTHFE00'.               CWGSST00
013900               88  SST00-ZUG-STTH-SE-00                           CWGSST00
014000                                 VALUE  'STTHSE00'.               CWGSST00
014100               88  SST00-ZUG-STTH-IN-00                           CWGSST00
014200                                 VALUE  'STTHIN00'.               CWGSST00
014300               88  SST00-ZUG-STTH-UP-00                           CWGSST00
014400                                 VALUE  'STTHUP00'.               CWGSST00
014500               88  SST00-ZUG-STTH-DE-00                           CWGSST00
014600                                 VALUE  'STTHDE00'.               CWGSST00
014700*                                                                *CWGSST00
014800*                                                                *CWGSST00
014900*------------------------  STAA-TABELLE  ------------------------*CWGSST00
015000*                                                                *CWGSST00
015100*                                                                *CWGSST00
015200               88  SST00-ZUG-STAA-FE-00                           CWGSST00
015300                                 VALUE  'STAAFE00'.               CWGSST00
015400               88  SST00-ZUG-STAA-SE-00                           CWGSST00
015500                                 VALUE  'STAASE00'.               CWGSST00
015600               88  SST00-ZUG-STAA-IN-00                           CWGSST00
015700                                 VALUE  'STAAIN00'.               CWGSST00
015800               88  SST00-ZUG-STAA-IN-01                           CWGSST00
015900                                 VALUE  'STAAIN01'.               CWGSST00
016000               88  SST00-ZUG-STAA-UP-00                           CWGSST00
016100                                 VALUE  'STAAUP00'.               CWGSST00
016200               88  SST00-ZUG-STAA-UP-01                           CWGSST00
016300                                 VALUE  'STAAUP01'.               CWGSST00
016400               88  SST00-ZUG-STAA-DE-00                           CWGSST00
016500                                 VALUE  'STAADE00'.               CWGSST00
016600               88  SST00-ZUG-STAA-DE-01                           CWGSST00
016700                                 VALUE  'STAADE01'.               CWGSST00
016800               88  SST00-ZUG-STAA-DE-02                           CWGSST00
016900                                 VALUE  'STAADE02'.               CWGSST00
017000*                                                                *CWGSST00
017100*                                                                *CWGSST00
017200*------------------------  STAH-TABELLE  ------------------------*CWGSST00
017300*                                                                *CWGSST00
017400*                                                                *CWGSST00
017500               88  SST00-ZUG-STAH-FE-00                           CWGSST00
017600                                 VALUE  'STAHFE00'.               CWGSST00
017700               88  SST00-ZUG-STAH-SE-00                           CWGSST00
017800                                 VALUE  'STAHSE00'.               CWGSST00
017900               88  SST00-ZUG-STAH-IN-00                           CWGSST00
018000                                 VALUE  'STAHIN00'.               CWGSST00
018100               88  SST00-ZUG-STAH-UP-00                           CWGSST00
018200                                 VALUE  'STAHUP00'.               CWGSST00
018300               88  SST00-ZUG-STAH-DE-00                           CWGSST00
018400                                 VALUE  'STAHDE00'.               CWGSST00
018500*                                                                *CWGSST00
018600*                                                                *CWGSST00
018700*------------------------  STDA-TABELLE  ------------------------*CWGSST00
018800*                                                                *CWGSST00
018900*                                                                *CWGSST00
019000               88  SST00-ZUG-STDA-FE-00                           CWGSST00
019100                                 VALUE  'STDAFE00'.               CWGSST00
019200               88  SST00-ZUG-STDA-FE-01                           CWGSST00
019300                                 VALUE  'STDAFE01'.               CWGSST00
019400               88  SST00-ZUG-STDA-FE-02                           CWGSST00
019500                                 VALUE  'STDAFE02'.               CWGSST00
019600               88  SST00-ZUG-STDA-SE-00                           CWGSST00
019700                                 VALUE  'STDASE00'.               CWGSST00
019800               88  SST00-ZUG-STDA-IN-00                           CWGSST00
019900                                 VALUE  'STDAIN00'.               CWGSST00
020000               88  SST00-ZUG-STDA-IN-01                           CWGSST00
020100                                 VALUE  'STDAIN01'.               CWGSST00
020200               88  SST00-ZUG-STDA-UP-00                           CWGSST00
020300                                 VALUE  'STDAUP00'.               CWGSST00
020400               88  SST00-ZUG-STDA-UP-01                           CWGSST00
020500                                 VALUE  'STDAUP01'.               CWGSST00
020600               88  SST00-ZUG-STDA-DE-00                           CWGSST00
020700                                 VALUE  'STDADE00'.               CWGSST00
020800               88  SST00-ZUG-STDA-DE-01                           CWGSST00
020900                                 VALUE  'STDADE01'.               CWGSST00
021000               88  SST00-ZUG-STDA-DE-02                           CWGSST00
021100                                 VALUE  'STDADE02'.               CWGSST00
021200*                                                                *CWGSST00
021300*                                                                *CWGSST00
021400*------------------------  STDH-TABELLE  ------------------------*CWGSST00
021500*                                                                *CWGSST00
021600*                                                                *CWGSST00
021700               88  SST00-ZUG-STDH-FE-00                           CWGSST00
021800                                 VALUE  'STDHFE00'.               CWGSST00
021900               88  SST00-ZUG-STDH-SE-00                           CWGSST00
022000                                 VALUE  'STDHSE00'.               CWGSST00
022100               88  SST00-ZUG-STDH-IN-00                           CWGSST00
022200                                 VALUE  'STDHIN00'.               CWGSST00
022300               88  SST00-ZUG-STDH-UP-00                           CWGSST00
022400                                 VALUE  'STDHUP00'.               CWGSST00
022500               88  SST00-ZUG-STDH-DE-00                           CWGSST00
022600                                 VALUE  'STDHDE00'.               CWGSST00
022700*                                                                *CWGSST00
022800*                                                                *CWGSST00
022900*---------------------  FUNKTIONSZUGRIFFE:  ---------------------*CWGSST00
023000*                                                                *CWGSST00
023100*                                                                *CWGSST00
023200               88  SST00-ZUG-VZ  VALUE  'VIRTZEIL'.               CWGSST00
023300               88  SST00-ZUG-NUR-KEY                              CWGSST00
023400                                 VALUE  'NURKEY00'.               CWGSST00
023500               88  SST00-ZUG-ANZ-ATT                              CWGSST00
023600                                 VALUE  'ANZATT00'.               CWGSST00
023700*                                                                *CWGSST00
023800*                                                                *CWGSST00
023900*-----------------------------  *  ------------------------------*CWGSST00
024000*                                                                *CWGSST00
024100*                                                                *CWGSST00
024200*                       *  RESERVE                               *CWGSST00
024300             15  FILLER          PIC  X(021).                     **000010
024400*                                                                *CWGSST00
024500*                                                                *CWGSST00
024600*------------------  ALLGEMEINE ÜBERGABEDATEN  ------------------*CWGSST00
024700*                                                                *CWGSST00
024800*                                                                *CWGSST00
024900*                       *  DURCHFÜHRUNGSDATUM  (JHJJMMTT)        *CWGSST00
025000             15  SST00-DFDAT.                                     **000031
025100*                       *    JAHRHUNDERT                         *CWGSST00
025200               20  JH            PIC  9(002).                     **000031
025300*                       *    JAHR                                *CWGSST00
025400               20  JJ            PIC  9(002).                     **000033
025500*                       *    MONAT                               *CWGSST00
025600               20  MM            PIC  9(002).                     **000035
025700*                       *    TAG                                 *CWGSST00
025800               20  TT            PIC  9(002).                     **000037
025900*                                                                *CWGSST00
026000*                       *  NAME AUFRUF. PROG. ODER CICS-USER     *CWGSST00
026100             15  SST00-USER      PIC  X(008).                     **000039
026200*                                                                *CWGSST00
026300*                                                                *CWGSST00
026400*--------------------------  KEYDATEN  --------------------------*CWGSST00
026500*                                                                *CWGSST00
026600*                                                                *CWGSST00
026700*                       *  FIXE KEYS                             *CWGSST00
026800             15  SST00-KEY-FIX.                                   **000047
026900*                       *    TABELLEN-NAME                       *CWGSST00
027000               20  SST00-I-TNAME PIC  X(018).                     **000047
027100*                       *    ATTRIBUTS-NAME                      *CWGSST00
027200               20  SST00-I-ANAME PIC  X(018).                     **000065
027300*                       *    KEY-WERT                            *CWGSST00
027400               20  SST00-I-KEY   PIC  X(040).                     **000083
027500*                       *    AUSWAHL-TIMESTAMP (UNTERGRENZE)     *CWGSST00
027600               20  SST00-TS-UG   PIC  X(026).                     **000123
027700*                       *    AUSWAHL-TIMESTAMP (OBERGRENZE)      *CWGSST00
027800               20  SST00-TS-OG   PIC  X(026).                     **000149
027900*                                                                *CWGSST00
028000*                       *    ARCHIVIEREN ALTEN DS BEI UPD/DEL?   *CWGSST00
028100*                       *      "J" - JA, ARCHIVIEREN             *CWGSST00
028200               20  SST00-ARC     PIC  X(001).                     **000175
028300                 88  SST00-ARC-J VALUE  'J'.                      CWGSST00
028400*                                                                *CWGSST00
028500*                       *    REIHENFOLGE DES ATTRIBUTS           *CWGSST00
028600               20  SST00-I-REIHENFOLGE                            **000176
028700                                 PIC  9(005)      PACKED-DECIMAL. CWGSST00
028800*                                                                *CWGSST00
028900*                                                                *CWGSST00
029000*-----------------------------  *  ------------------------------*CWGSST00
029100*                                                                *CWGSST00
029200*                                                                *CWGSST00
029300*                       *    RESERVE                             *CWGSST00
029400               20  FILLER        PIC  X(042).                     **000179
029500*                                                                *CWGSST00
029600*                                                                *CWGSST00
029700*-----------------------------  *  ------------------------------*CWGSST00
029800*                                                                *CWGSST00
029900*                                                                *CWGSST00
030000*                       *  EMPFANGSFELDER                        *CWGSST00
030100           10  SST00-EMPF.                                        **000221
030200*                                                                *CWGSST00
030300*                       *  EMPFANGSDATEN FÜR ALLE ZUGRIFFE       *CWGSST00
030400             15  SST00-EMPF-ALLGEMEIN.                            **000221
030500*                       *    SQL RETURN-CODE                     *CWGSST00
030600               20  SST00-SQLCODE PIC  9(003)-.                    **000221
030700*                       *    SQL RETURN-CODE FÜR INSERT          *CWGSST00
030800*                       *    HISTORISCHE TAB.                    *CWGSST00
030900               20  SST00-SQLCODE-ARC                              **000225
031000                                 PIC  9(003)-.                    CWGSST00
031100*                                                                *CWGSST00
031200*                       *    RETURN-CODE                         *CWGSST00
031300*                       *      "0" - OKAY                        *CWGSST00
031400*                       *      "1" - NOT FOUND                   *CWGSST00
031500*                       *      "2" - DUPLICATE KEY               *CWGSST00
031600*                       *      "3" - NOT UNIQUE SELECT           *CWGSST00
031700*                       *      "8" - FEHLERHAFTE PARAMETERLEISTE *CWGSST00
031800*                       *      "9" - ABNORMALES ENDE             *CWGSST00
031900               20  SST00-RC      PIC  9(001).                     **000229
032000                 88  SST00-RC-OKAY                                CWGSST00
032100                                 VALUE  0.                        CWGSST00
032200                 88  SST00-RC-NOTF                                CWGSST00
032300                                 VALUE  1.                        CWGSST00
032400                 88  SST00-RC-DUPL                                CWGSST00
032500                                 VALUE  2.                        CWGSST00
032600                 88  SST00-RC-NOT-UNIQUE                          CWGSST00
032700                                 VALUE  3.                        CWGSST00
032800                 88  SST00-RC-PARMERR                             CWGSST00
032900                                 VALUE  8.                        CWGSST00
033000                 88  SST00-RC-ABEND                               CWGSST00
033100                                 VALUE  9.                        CWGSST00
033200*                       *    MELDUNGSTEXT                        *CWGSST00
033300               20  SST00-MELD    PIC  X(079).                     **000230
033400*                                                                *CWGSST00
033500*                                                                *CWGSST00
033600*                                                                *CWGSST00
033700*------------------  SPEZIELLE EMPFANGSDATEN  -------------------*CWGSST00
033800*------------------  = FÜR ZUG-VZ, -NUR-KEY =  ------------------*CWGSST00
033900*                                                                *CWGSST00
034000*                                                                *CWGSST00
034100*                       *  ANZAHL DER ATTRIBUTE                  *CWGSST00
034200             15  SST00-ANZ-ATT   PIC  9(005).                     **000309
034300*                       *  REIHENFOLGE DES ATTRIBUTS             *CWGSST00
034400             15  SST00-REIHENFOLGE                                **000314
034500                                 PIC  9(005)      PACKED-DECIMAL. CWGSST00
034600*                       *  TAB-HERKUNFT: A, H                    *CWGSST00
034700             15  SST00-HKZ       PIC  X(001).                     **000317
034800*                       *  WERT DES ATTRIBUTS                    *CWGSST00
034900             15  SST00-VALUE     PIC  X(040).                     **000318
035000*                       *  WERT DES ATTRIBUTS / INDIKATOR-VAR.   *CWGSST00
035100             15  SST00-VALUE-IND PIC S9(005)V     PACKED-DECIMAL. **000358
035200*                       *  ATTRIBUT-NAME                         *CWGSST00
035300             15  SST00-ANAME     PIC  X(018).                     **000361
035400*                       *  VERPFLICHTENDE EINGABE                *CWGSST00
035500             15  SST00-KZ-MAND   PIC  X(001).                     **000379
035600*                       *  DATENFORMAT                           *CWGSST00
035700             15  SST00-FORMAT    PIC  X(003).                     **000380
035800*                       *  LÄNGE                                 *CWGSST00
035900             15  SST00-LENGTH    PIC  9(003)      PACKED-DECIMAL. **000383
036000*                       *  PRÄZISION FÜR NUM. FELD               *CWGSST00
036100             15  SST00-PREC      PIC  9(003)      PACKED-DECIMAL. **000385
036200*                                                                *CWGSST00
036300*                                                                *CWGSST00
036400*-----------------------------  *  ------------------------------*CWGSST00
036500*                                                                *CWGSST00
036600*                                                                *CWGSST00
036700*                       *  RESERVE                               *CWGSST00
036800             15  FILLER          PIC  X(034).                     **000387
036900*                                                                *CWGSST00
037000*                                                                *CWGSST00
037100*-----------------------  DATENBEREICHE  ------------------------*CWGSST00
037200*                                                                *CWGSST00
037300*                                                                *CWGSST00
037400*                       *  DATENBEREICHE                         *CWGSST00
037500       07  SST00-DATEN-BEREICHE.                                  **000000
037600*                                                                *CWGSST00
037700*                                                                *CWGSST00
037800*------------------------  STTA-TABELLE  ------------------------*CWGSST00
037900*                                                                *CWGSST00
038000*                                                                *CWGSST00
038100*                       *  *                                     *CWGSST00
038200         09  WGMCSTTA.                                            **000000
038300*                                                                *CWGSST00
038400*                       *  COPY WGMCSTTA                         *CWGSST00
038500           COPY  WGMCSTTA.                                        **000000
038600*                                                                *CWGSST00
038700*                                                                *CWGSST00
038800*------------------------  STTH-TABELLE  ------------------------*CWGSST00
038900*                                                                *CWGSST00
039000*                                                                *CWGSST00
039100*                       *  *                                     *CWGSST00
039200         09  WGMCSTTH.                                            **000000
039300*                                                                *CWGSST00
039400*                       *  COPY WGMCSTTH                         *CWGSST00
039500           COPY  WGMCSTTH.                                        **000000
039600*                                                                *CWGSST00
039700*                                                                *CWGSST00
039800*------------------------  STAA-TABELLE  ------------------------*CWGSST00
039900*                                                                *CWGSST00
040000*                                                                *CWGSST00
040100*                       *  *                                     *CWGSST00
040200         09  WGMCSTAA.                                            **000000
040300*                                                                *CWGSST00
040400*                       *  COPY WGMCSTAA                         *CWGSST00
040500           COPY  WGMCSTAA.                                        **000000
040600*                                                                *CWGSST00
040700*                                                                *CWGSST00
040800*------------------------  STAH-TABELLE  ------------------------*CWGSST00
040900*                                                                *CWGSST00
041000*                                                                *CWGSST00
041100*                       *  *                                     *CWGSST00
041200         09  WGMCSTAH.                                            **000000
041300*                                                                *CWGSST00
041400*                       *  COPY WGMCSTAH                         *CWGSST00
041500           COPY  WGMCSTAH.                                        **000000
041600*                                                                *CWGSST00
041700*                                                                *CWGSST00
041800*------------------------  STDA-TABELLE  ------------------------*CWGSST00
041900*                                                                *CWGSST00
042000*                                                                *CWGSST00
042100*                       *  *                                     *CWGSST00
042200         09  WGMCSTDA.                                            **000000
042300*                                                                *CWGSST00
042400*                       *  COPY WGMCSTDA                         *CWGSST00
042500           COPY  WGMCSTDA.                                        **000000
042600*                                                                *CWGSST00
042700*                                                                *CWGSST00
042800*------------------------  STDH-TABELLE  ------------------------*CWGSST00
042900*                                                                *CWGSST00
043000*                                                                *CWGSST00
043100*                       *  *                                     *CWGSST00
043200         09  WGMCSTDH.                                            **000000
043300*                                                                *CWGSST00
043400*                       *  COPY WGMCSTDH                         *CWGSST00
043500           COPY  WGMCSTDH.                                        **000000
043600*                                                                *CWGSST00
043700******************************************************************CWGSST00
