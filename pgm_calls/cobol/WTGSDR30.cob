000100 CBL NOOPT                                                        WTGSDR30
000200*                                                                 WTGSDR30
000300***      E  R  K  E  N  N  U  N  G  S  T  E  I  L                 WTGSDR30
000400*                                                                 WTGSDR30
000500     SKIP3                                                        WTGSDR30
000600 IDENTIFICATION DIVISION.                                         WTGSDR30
000700 PROGRAM-ID.                     WTGSDR30.                        WTGSDR30
000800     SKIP3                                                        WTGSDR30
000900*                                                                 WTGSDR30
001000*    ERSTELLT VON:     ACCENTURE.                                 WTGSDR30
001100*    ERSTELLT AM :     14.03.2017.                                WTGSDR30
001200*                                                                 WTGSDR30
001300*    BESCHREIBUNG:     NETTO-DATEN-DRUCK                          WTGSDR30
001400*                      AUSGEBEN DER ZWISCHENBESTÄNDEN AUS         WTGSDR30
001500*                      DEN GEOS-TABELLEN INFO/RADR/NDAT/DRUS.     WTGSDR30
001600*                                                                 WTGSDR30
001700*                                                                 WTGSDR30
001800******************************************************************WTGSDR30
001900*                     MODIFICATIONS LOG                          *WTGSDR30
002000******************************************************************WTGSDR30
002100*** ITBC-30054   14.03.2017   B7   BEGIN  (EARL R.)       R17.2W *WTGSDR30
002200*  DESCRIPTION:  INITIAL CREATION                                *WTGSDR30
002300*  MOD. MARKER:  -                                               *WTGSDR30
002400*** ITBC-30054   14.03.2017   B7   END                           *WTGSDR30
002500* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -*WTGSDR30
002600*** DEM-919      06.07.2017   AB   BEGIN  (ROSE B.)       R17.3W *WTGSDR30
002700*  DESCRIPTION: - MODIFIED TO ACCEPT SYSIN ENTITY PARAMETER      *WTGSDR30
002800*               - MODIFIED SUCH THAT RECORDS FOR AUS05 MUST BE   *WTGSDR30
002900*                 WRITTEN INTO AUS03                             *WTGSDR30
003000*               - ENHANCED THE HANDLING OF FILE-PROCESSING       *WTGSDR30
003100*  MOD. MARKER: @DEM-919/06.07.2017                              *WTGSDR30
003200*** DEM-919      06.07.2017   AB   END                           *WTGSDR30
003300* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -*WTGSDR30
003400*** ITBC-33441   15.02.2018   AB   BEGIN  (ROSE B.)       R17.4W *WTGSDR30
003500*  DESCRIPTION: - MODIFIED TO CORRECT WRITING OF VERL DOCUMENTS  *WTGSDR30
003600*                 INTO AUS02 AND AUS03 BASED ON DEPOT SETTING.   *WTGSDR30
003700*  MOD. MARKER: @ITBC-33441/15.02.2018                           *WTGSDR30
003800*** ITBC-33441   15.02.2018   AB   END                           *WTGSDR30
003900* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -*WTGSDR30
004000*   ITBC-39471   03.01.2019   QQ          (Heß)           R183W  *WTGSDR30
004100*  DESCRIPTION: - AVISO auf Papier wenn keine                    *WTGSDR30
004200*                 Mail-Adresse vorhanden                         *WTGSDR30
004300* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -*WTGSDR30
004400*    ITBC-39751  10.01.2019   FE          (ERNST)         R183W  *WTGSDR30
004500*                @ITBC-39751  STEUERKARTE EXTRA EINLESEN,        *WTGSDR30
004600*                             AUSXX FB/VB JE NACH KARTEN-EINTRAG *WTGSDR30
004700* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -*WTGSDR30
004800*   BIL-4481     30.01.2019   JL          (GEYER)         R183W  *WTGSDR30
004900*                @BIL-4481    OE in COLD Record                  *WTGSDR30
005000* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -*WTGSDR30
005100*** DEM-919      20.09.2018   AB   BEGIN  (ROSE B.)       R19.1  *WTGSDR30
005200*  DESCRIPTION: - MODIFIED TO CHECK FOR PARAMETERIZED TEXTBLOCKS *WTGSDR30
005300*                 FOR EACH NETTODATA DOCUMENT AND WRITE THEM IN  *WTGSDR30
005400*                 NEW ISIS STRUCTURE.                            *WTGSDR30
005500*               - MODIFIED TO CHECK IF THE DUAN SUBDOCUMENT MUST *WTGSDR30
005600*                 BE WRITTEN INTO AUS02 OR AUS03.                *WTGSDR30
005700*               - MODIFIED TO INCLUDE REIHENFOLGE FIELD IN THE   *WTGSDR30
005800*                 SORTING OF FETCHED RECORDS.                    *WTGSDR30
005900*               - MODIFIED TO INCLUDE NEW LISTNR FOR DAKL TO     *WTGSDR30
006000*                 SEPARATE THE DOCUMENT INTO DIFFERENT ENVELOPES.*WTGSDR30
006100*  MOD. MARKER: @DEM-919/20.09.2018                              *WTGSDR30
006200*** DEM-919      20.09.2018   AB   END                           *WTGSDR30
006300* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -*WTGSDR30
006400*** ITBC-40799   18.03.2019   AB   BEGIN  (ROSE B.)       R19.1W *WTGSDR30
006500*  DESCRIPTION: - MODIFIED SUCH THAT ERTRAG DOCUMENTS THAT HAVE  *WTGSDR30
006600*                 WP-TYP = 'FOND' WITH S-160 (KEST-NEUBESTAND)   *WTGSDR30
006700*                 WILL BE WRITTEN INTO AUS02 WHILE THOSE WITHOUT *WTGSDR30
006800*                 S-160 WILL BE WRITTEN INTO AUS03.              *WTGSDR30
006900*  MOD. MARKER: @ITBC-40799/18.03.2019                           *WTGSDR30
007000*** ITBC-40799   18.03.2019   AB   END                           *WTGSDR30
007100* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -*WTGSDR30
007200* ITBC-41640     09.09.2019   AL   RECOMPILE WEGEN CWGSDR10      *WTGSDR30
007300* ITBC-45337     10.12.2019   FE   DEPOT.ORGEH-CODE->COLD    194W WTGSDR30
007400* ITBC-45574     17.12.2019   AL   Belegversand DUAN         194W WTGSDR30
007500* ITBC-46461     09.01.2020   AL   Kein Beleg anonyme Depots 201  WTGSDR30
007600* ITBC-44315     06.02.2020   AL   Steuertab. bei DUAN       201W WTGSDR30
007700* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -*WTGSDR30
007800* ITBC-52601     26.01.2021   QQ   Aviso Ertrag/Dividende         WTGSDR30
007900*                                  nicht an Privatperson     204W WTGSDR30
008000* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -*WTGSDR30
008100* ITBC-55062     12.04.2021   AD   Depotauszüge Postversender     WTGSDR30
008200*                                  in der PSK                211W WTGSDR30
008300* - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -*WTGSDR30
008400* ITBC-61784     06.04.2022   FE   ERM-FILE-BAT/EXPO         221W WTGSDR30
008500* DEM1596-348:   17.08.2022   FE   DEBC INDUCEMENTS          224W WTGSDR30
008600* DEM1596-197    17.11.2022   FE   INST-09: '036'            231W WTGSDR30
008700* DEM1596-5083   25.05.2023   FE   INST.036 NUR ELBE         232W WTGSDR30
008800******************************************************************WTGSDR30
008900     SKIP3                                                        WTGSDR30
009000 TITLE 'NETTO-DATEN-DRUCK: AUSGEBEN ZWISCHENBESTAND'              WTGSDR30
009100     SKIP3                                                        WTGSDR30
009200*                                                                 WTGSDR30
009300***      M  A  S  C  H  I  N  E  N  T  E  I  L                    WTGSDR30
009400*                                                                 WTGSDR30
009500     SKIP3                                                        WTGSDR30
009600 ENVIRONMENT DIVISION.                                            WTGSDR30
009700     SKIP3                                                        WTGSDR30
009800*                                                                 WTGSDR30
009900***      H A R D W A R E  -  B E S C H R E I B U N G              WTGSDR30
010000*                                                                 WTGSDR30
010100     SKIP3                                                        WTGSDR30
010200 CONFIGURATION SECTION.                                           WTGSDR30
010300     SKIP3                                                        WTGSDR30
010400 SOURCE-COMPUTER.                                                 WTGSDR30
010500     IBM-370                                                      WTGSDR30
010600     .                                                            WTGSDR30
010700 OBJECT-COMPUTER.                                                 WTGSDR30
010800     IBM-370                                                      WTGSDR30
010900     .                                                            WTGSDR30
011000 SPECIAL-NAMES.                                                   WTGSDR30
011100     CONSOLE           IS   CONSOLE                               WTGSDR30
011200     DECIMAL-POINT     IS   COMMA                                 WTGSDR30
011300     .                                                            WTGSDR30
011400     EJECT                                                        WTGSDR30
011500*                                                                 WTGSDR30
011600***      D A T E I  -  S T E U E R U N G                          WTGSDR30
011700*                                                                 WTGSDR30
011800     SKIP3                                                        WTGSDR30
011900 INPUT-OUTPUT SECTION.                                            WTGSDR30
012000     SKIP3                                                        WTGSDR30
012100 FILE-CONTROL.                                                    WTGSDR30
012200     SKIP2                                                        WTGSDR30
012300     SELECT  DRUCK1  ASSIGN  TO  DRUCK1                           WTGSDR30
012400       ORGANIZATION  SEQUENTIAL                                   WTGSDR30
012500       ACCESS        SEQUENTIAL                                   WTGSDR30
012600       FILE STATUS   FILE-STATUS-CODE.                            WTGSDR30
012700     EJECT                                                        WTGSDR30
012800*                                                                 WTGSDR30
012900***      D  A  T  E  N  T  E  I  L                                WTGSDR30
013000*                                                                 WTGSDR30
013100     SKIP3                                                        WTGSDR30
013200 DATA DIVISION.                                                   WTGSDR30
013300     SKIP3                                                        WTGSDR30
013400*                                                                 WTGSDR30
013500***      D A T E I  -  B E S C H R E I B U N G                    WTGSDR30
013600*                                                                 WTGSDR30
013700     SKIP3                                                        WTGSDR30
013800 FILE SECTION.                                                    WTGSDR30
013900     SKIP3                                                        WTGSDR30
014000 FD  DRUCK1                                                       WTGSDR30
014100     BLOCK   CONTAINS  000  CHARACTERS                            WTGSDR30
014200     RECORD  CONTAINS  132  CHARACTERS                            WTGSDR30
014300     RECORDING  MODE   F                                          WTGSDR30
014400     REPORT            RD-DRUCK1.                                 WTGSDR30
014500     EJECT                                                        WTGSDR30
014600*                                                                 WTGSDR30
014700***      D A T E N  -  B E S C H R E I B U N G                    WTGSDR30
014800*                                                                 WTGSDR30
014900     SKIP3                                                        WTGSDR30
015000 WORKING-STORAGE SECTION.                                         WTGSDR30
015100     SKIP3                                                        WTGSDR30
015200*                                                                 WTGSDR30
015300***      ALLGEMEINE FELDER                                        WTGSDR30
015400*                                                                 WTGSDR30
015500     SKIP2                                                        WTGSDR30
015600 01  CJTFIXD.                                                     WTGSDR30
015700                                                                  WTGSDR30
015800     COPY  CJTFIXD  REPLACING  'PROGNAME' BY 'WTGSDR30'.          WTGSDR30
015900     EJECT                                                        WTGSDR30
016000*                                                                 WTGSDR30
016100***      DB2 - COMMUNICATION-AREA                                 WTGSDR30
016200*                                                                 WTGSDR30
016300     SKIP2                                                        WTGSDR30
016400     EXEC SQL                                                     WTGSDR30
016500       INCLUDE  SQLCA                                             WTGSDR30
016600     END-EXEC.                                                    WTGSDR30
016700     EJECT                                                        WTGSDR30
016800*                                                                 WTGSDR30
016900***      PARAMETERLEISTE DCDATI00  -  DATUMS-ERMITTLUNG           WTGSDR30
017000*                                                                 WTGSDR30
017100     SKIP2                                                        WTGSDR30
017200 01  CDDATI00.                                                    WTGSDR30
017300                                                                  WTGSDR30
017400     COPY  CDDATI00.                                              WTGSDR30
017500     EJECT                                                        WTGSDR30
017600*                                                                 WTGSDR30
017700***      PARAMETERLEISTE DCNUMFLT  -  NUMERISCH FILTER            WTGSDR30
017800*                                                                 WTGSDR30
017900     SKIP2                                                        WTGSDR30
018000 01  CDNUMFLT.                                                    WTGSDR30
018100                                                                  WTGSDR30
018200     COPY  CDNUMFLT.                                              WTGSDR30
018300     EJECT                                                        WTGSDR30
018400*                                                                 WTGSDR30
018500***      PARAMETERLEISTE WCGSST00  -  ZUGRIFF STEUERTABELLEN      WTGSDR30
018600*                                                                 WTGSDR30
018700     SKIP2                                                        WTGSDR30
018800 01  CWGSST00.                                                    WTGSDR30
018900                                                                  WTGSDR30
019000     COPY  CWGSST00.                                              WTGSDR30
019100     EJECT                                                        WTGSDR30
019200*                                                                 WTGSDR30
019300***      HILFSFELDER UND KONSTANTE.                               WTGSDR30
019400*                                                                 WTGSDR30
019500     SKIP2                                                        WTGSDR30
019600 01  HILF-UND-KONST.                                              WTGSDR30
019700                                                                  WTGSDR30
019800**** ** MAXIMALE ELEMENT-ANZAHL:                                  WTGSDR30
019900     REPLACE   ==R-TV-MAX==   BY  ==150==                         WTGSDR30
020000               ==R-TBU-MAX==  BY  ==150==                         WTGSDR30
020100               ==R-TBUA-MAX== BY  ==150==                         WTGSDR30
020200**** ** ANZAHL DER EINXX/AUSXX FILE-PAARE (XX=01 BIS ANZFI):      WTGSDR30
020300               ==:ANZFI:==        BY  ==20==                      WTGSDR30
020400**** ** ERM. RECORD-LÄNGE MIT OFFSET VON SDR15-DATEN:             WTGSDR30
020500               ==:RECL-DAT:==     BY  ==COMPUTE RECLNG = 1 ==     WTGSDR30
020600**** ** ERM. RECORD-LÄNGE MIT OFFSET VON SDR15-DETAILDAT:         WTGSDR30
020700               ==:RECL-DETAIL:==  BY  ==COMPUTE RECLNG = 9 ==     WTGSDR30
020800**** ** PORTOGRUPPEN:                                             WTGSDR30
020900               ==:ERR:==      BY  =='01'==                        WTGSDR30
021000               ==:KST:==      BY  =='02'==                        WTGSDR30
021100               ==:NKV:==      BY  =='03'==                        WTGSDR30
021200               ==:PST:==      BY  =='04'==                        WTGSDR30
021300               ==:EUR:==      BY  =='05'==                        WTGSDR30
021400               ==:UPT:==      BY  =='06'==                        WTGSDR30
021500               ==:SON:==      BY  =='07'==                        WTGSDR30
021600               ==:EXP:==      BY  =='08'==                        WTGSDR30
021700               ==:KGL:==      BY  =='09'==                        WTGSDR30
021800               ==:NGK:==      BY  =='10'==.                       WTGSDR30
021900     SKIP2                                                        WTGSDR30
022000*                       *  INPUT-PLZ ALS GS-NR:                   WTGSDR30
022100     05  EXX-GSNR.                                                WTGSDR30
022200       10  FILLER                PIC  X(003).                     WTGSDR30
022300       10  EXX-GSNR-4            PIC  X(001).                     WTGSDR30
022400                                                                  WTGSDR30
022500     05  HF-ADRESSE6.                                             WTGSDR30
022600       10  HF-PLZ                PIC  X(004).                     WTGSDR30
022700       10  FILLER                PIC  X(029).                     WTGSDR30
022800       10  HF-VERS               PIC  X(002).                     WTGSDR30
022900                                                                  WTGSDR30
023000     05  HF-RPID-ALT             PIC  X(026).                     WTGSDR30
023100     05  HF-GRUPPE-2             PIC  X(002).                     WTGSDR30
023200     05  HF-GRUPPE-3             PIC  X(003).                     WTGSDR30
023300     05  HF-VAKZ-UPDATE          PIC  X(001).                     WTGSDR30
023400     05  HF-UGB                  PIC  X(004)  VALUE ALL '%'.      WTGSDR30
023500     05  HF-SOVA                 PIC  X(001)  VALUE SPACES.       WTGSDR30
023600*.MC.S @DEM-919/06.07.2017                                        WTGSDR30
023700     05  HF-SYSIN-MAND-ID        PIC  X(008)  VALUE SPACES.       WTGSDR30
023800*.MC.E @DEM-919/06.07.2017                                        WTGSDR30
023900                                                                  WTGSDR30
024000     05  HF-O-DDN                PIC  X(008).                     WTGSDR30
024100     05  FILLER            REDEFINES  HF-O-DDN.                   WTGSDR30
024200       10  FILLER                PIC  X(003).                     WTGSDR30
024300       10  HF-DDN                PIC  X(002).                     WTGSDR30
024400       10  FILLER                PIC  X(003).                     WTGSDR30
024500                                                                  WTGSDR30
024600     05  HF-O-DDN-SAVE           PIC  X(008).                     WTGSDR30
024700     05  HF-SDR10-FILE-SAVE      PIC  X(002).                     WTGSDR30
024800*.MC.S @ITBC-33441/15.02.2018                                     WTGSDR30
024900     05  HF-AUS02-UGB-SAVE       PIC  X(004).                     WTGSDR30
025000     05  HF-AUS03-UGB-SAVE       PIC  X(004).                     WTGSDR30
025100     05  HF-AUS04-UGB-SAVE       PIC  X(004).                     WTGSDR30
025200*.MC.E @ITBC-33441/15.02.2018                                     WTGSDR30
025300*.MC.S @DEM-919/20.09.2018                                        WTGSDR30
025400     05  HF-AUS05-UGB-SAVE       PIC  X(004).                     WTGSDR30
025500     05  HF-AUS06-UGB-SAVE       PIC  X(004).                     WTGSDR30
025600     05  HF-PARM-TEXT-LEN        PIC  9(004)  VALUE  ZEROES.      WTGSDR30
025700     05  HF-LHASH-CTR            PIC  9(004)  VALUE  ZEROES.      WTGSDR30
025800     05  HF-LSPACE-CTR           PIC  9(004)  VALUE  ZEROES.      WTGSDR30
025900     05  HF-PARM-IDX             PIC  9(003)  VALUE  ZEROES.      WTGSDR30
026000     05  HF-TEXT-UGB             PIC  X(004)  VALUE  SPACES.      WTGSDR30
026100     05  HF-HASHTXT-TEMP         PIC  X(2000) VALUE  SPACES.      WTGSDR30
026200     05  HF-PARM-TEXT-TEMP       PIC  X(2000) VALUE  SPACES.      WTGSDR30
026300     05  HF-PARM-TXT-CTR         PIC  9(004)  VALUE  ZEROES.      WTGSDR30
026400     05  HF-PARM-TXT-REF         PIC  9(004)  VALUE  ZEROES.      WTGSDR30
026500     05  HF-TEXT-LENGTH          PIC  9(004)  VALUE  ZEROES.      WTGSDR30
026600     05  HF-FAEL-PAY-FUNC        PIC  X(009)  VALUE  SPACES.      WTGSDR30
026700     05  HF-STRUKTURNUMMER       PIC S9(004)  USAGE  COMP.        WTGSDR30
026800     05  HF-DETAILDAT.                                            WTGSDR30
026900       10  HF-DETAILDAT-LEN      PIC S9(004)  USAGE  COMP.        WTGSDR30
027000       10  HF-DETAILDAT-TEXT     PIC  X(4000).                    WTGSDR30
027100*.MC.E @DEM-919/20.09.2018                                        WTGSDR30
027200*.MC.S @ITBC-40799/18.03.2019                                     WTGSDR30
027300     05  HF-ERTR-WERTPAPIERTYP   PIC  X(004)  VALUE  SPACES.      WTGSDR30
027400*.MC.E @ITBC-40799/18.03.2019                                     WTGSDR30
027500                                                                  WTGSDR30
027600     05  HF-SDR-FILE             PIC  X(002).                     WTGSDR30
027700                                                                  WTGSDR30
027800     05  HF-SPRACHE              PIC  X(004).                     WTGSDR30
027900       88  SPRACHE-OKAY        VALUE  'D', 'E'.                   WTGSDR30
028000                                                                  WTGSDR30
028100     05  HF-DUMMY                PIC  X(001).                     WTGSDR30
028200                                                                  WTGSDR30
028300     05  HF-DBL                               COMP-2.             WTGSDR30
028400     05  HF-DBL-X          REDEFINES  HF-DBL                      WTGSDR30
028500                                 PIC  X(008).                     WTGSDR30
028600                                                                  WTGSDR30
028700     05  HF-COLD-SATZ.                                            WTGSDR30
028800       10  HF-COLD-PBTYP         PIC  X(004).                     WTGSDR30
028900       10  FILLER                PIC  X(001)  VALUE '`'.          WTGSDR30
029000       10  HF-COLD-BTYP          PIC  X(004).                     WTGSDR30
029100       10  FILLER                PIC  X(001)  VALUE '`'.          WTGSDR30
029200       10  HF-COLD-KUERZEL       PIC  X(004).                     WTGSDR30
029300       10  FILLER                PIC  X(001)  VALUE '`'.          WTGSDR30
029400       10  HF-COLD-DNR           PIC  9(011).                     WTGSDR30
029500       10  HF-COLD-DNR-X         REDEFINES HF-COLD-DNR            WTGSDR30
029600                                 PIC  X(011).                     WTGSDR30
029700       10  FILLER                PIC  X(001)  VALUE '`'.          WTGSDR30
029800       10  HF-COLD-RID           PIC  X(026).                     WTGSDR30
029900       10  FILLER                PIC  X(001)  VALUE '`'.          WTGSDR30
030000       10  HF-COLD-PORTOGRU      PIC  X(003).                     WTGSDR30
030100                                                                  WTGSDR30
030200       10  FILLER                PIC  X(009)  VALUE '`0`0`0`0`'.  WTGSDR30
030300       10  HF-COLD-OE            PIC  X(004).                     WTGSDR30
030400       10  FILLER                PIC  X(001)  VALUE '`'.          WTGSDR30
030500                                                                  WTGSDR30
030600**** LÄNGE >= L'HF-COLD-SATZ:                                     WTGSDR30
030700     05  HF-COLD-SATZ-INI        PIC  X(300).                     WTGSDR30
030800                                                                  WTGSDR30
030900*                       *  Zusatzvereinbarung elektr.Belegversand WTGSDR30
031000     05  HF-ELBE                 PIC X(001)   VALUE SPACE.        WTGSDR30
031100       88  ELBE-J                             VALUE '1'.          WTGSDR30
031200       88  ELBE-N                             VALUE SPACE.        WTGSDR30
031300                                                                  WTGSDR30
031400*                       *  MAND-ID DES DEPOTS IST 036 (HBA)       WTGSDR30
031500     05  SW-DEPOT-036            PIC  X(001)  VALUE 'N'.          WTGSDR30
031600       88  DEPOT-036-J         VALUE 'J'.                         WTGSDR30
031700       88  DEPOT-036-N         VALUE 'N'.                         WTGSDR30
031800                                                                  WTGSDR30
031900*                       *  Aviso Ertrag/Dividende + Privatkunde   WTGSDR30
032000     05  HF-avdi-privat          PIC X(001)   VALUE SPACE.        WTGSDR30
032100       88  AVDI-PRIVAT-J                      VALUE '1'.          WTGSDR30
032200       88  AVDI-PRIVAT-N                      VALUE SPACE.        WTGSDR30
032300                                                                  WTGSDR30
032400*                       *  WG4DEPOT-DATEN ERFOLGREICH EINGELESEN  WTGSDR30
032500     05  SW-SEL-WG4DEPOT         PIC X(001)   VALUE SPACE.        WTGSDR30
032600       88  SEL-WG4DEPOT-NOREAD                VALUE '0'.          WTGSDR30
032700       88  SEL-WG4DEPOT-OK                    VALUE 'J'.          WTGSDR30
032800       88  SEL-WG4DEPOT-NOK                   VALUE 'N'.          WTGSDR30
032900                                                                  WTGSDR30
033000     05  HF-GRU-ZAEHLER.                                          WTGSDR30
033100       10  HF-ZAE-PST            PIC  9(005).                     WTGSDR30
033200       10  HF-ZAE-UPT            PIC  9(005).                     WTGSDR30
033300       10  HF-ZAE-EUR            PIC  9(005).                     WTGSDR30
033400       10  HF-ZAE-SON            PIC  9(005).                     WTGSDR30
033500       10  HF-ZAE-EXP            PIC  9(005).                     WTGSDR30
033600*                       *  DRUCK-FELDER                           WTGSDR30
033700     05  DR-RPID                 PIC  X(026).                     WTGSDR30
033800     05  DR-BETY                 PIC  X(004).                     WTGSDR30
033900     05  DR-VERS                 PIC  X(002).                     WTGSDR30
034000                                                                  WTGSDR30
034100     05  DR-TEXT                 PIC  X(079).                     WTGSDR30
034200       88  DR-TEXT-VTAB-NOTF   VALUE                              WTGSDR30
034300          'VERSANDART NICHT IN VERSANDART-TABELLE'.               WTGSDR30
034400       88  DR-TEXT-VTAB-NOTF-K VALUE                              WTGSDR30
034500          'VERSANDART NICHT IN VERSANDART-TABELLE - AUF "02" KORRIWTGSDR30
034600-         'GIERT'.                                                WTGSDR30
034700       88  DR-TEXT-VTAB-NOEX-K VALUE                              WTGSDR30
034800          'KEINE VERSANDART ANGEGEBEN - AUF "02" KORRIGIERT'.     WTGSDR30
034900       88  DR-TEXT-VTAB-ERR    VALUE                              WTGSDR30
035000          'FEHLER VTAB'.                                          WTGSDR30
035100       88  DR-TEXT-NODAT       VALUE                              WTGSDR30
035200          'ONLINE-VA: KEINE DATEN VORHANDEN'.                     WTGSDR30
035300       88  DR-TEXT-SPRACHE     VALUE                              WTGSDR30
035400          'FALSCHE SPRACHE'.                                      WTGSDR30
035500                                                                  WTGSDR30
035600*                       *  ADRESSFELDER FÜR DCHASH00              WTGSDR30
035700     05  HF-ADR.                                                  WTGSDR30
035800       10  HF-ADR1               PIC  X(035).                     WTGSDR30
035900       10  HF-ADR2               PIC  X(035).                     WTGSDR30
036000       10  HF-ADR3               PIC  X(035).                     WTGSDR30
036100       10  HF-ADR4               PIC  X(035).                     WTGSDR30
036200       10  HF-ADR5               PIC  X(035).                     WTGSDR30
036300       10  HF-ADR6               PIC  X(035).                     WTGSDR30
036400                                                                  WTGSDR30
036500*                       *  PARAMETER FÜR DCHASH00                 WTGSDR30
036600     05  HF-KEY                  POINTER.                         WTGSDR30
036700     05  HF-LEN                  PIC S9(009)    BINARY SYNC.      WTGSDR30
036800     05  HF-INITVAL              PIC S9(018)    BINARY SYNC.      WTGSDR30
036900     05  HF-HASH                 PIC S9(018)    BINARY SYNC.      WTGSDR30
037000     05  HF-HASH-CHAR            PIC X(16).                       WTGSDR30
037100                                                                  WTGSDR30
037200*                       *  HILFSFELDER ZUR STRING-BEARBEITUNG     WTGSDR30
037300     05  HF-01                   PIC  X(080).                     WTGSDR30
037400                                                                  WTGSDR30
037500*                       *  RECHENFELDER                           WTGSDR30
037600     05  RF-01                   COMP-2.                          WTGSDR30
037700                                                                  WTGSDR30
037800*                       *  GRUPPENWECHSEL TABELLE                 WTGSDR30
037900*                       *  BELEGUNTERDRÜCKUNG                     WTGSDR30
038000     05  STDA-KEY-ALT            PIC  X(040)    VALUE SPACES.     WTGSDR30
038100*                       *  GRUWE-VERGLEICHS-FELDER:               WTGSDR30
038200*                       *  +) ÜBERGEORDNETER BELEGTYP             WTGSDR30
038300     05  HF-UGB-ALT              PIC  X(004).                     WTGSDR30
038400*                       *  +) PLZ                                 WTGSDR30
038500     05  HF-PLZ-ALT              PIC  X(004).                     WTGSDR30
038600     05  FILLER            REDEFINES  HF-PLZ-ALT.                 WTGSDR30
038700       10  HF-GSNR-ALT           PIC  X(004).                     WTGSDR30
038800*                       *  +) GRUPPE                              WTGSDR30
038900     05  HF-GRUPPE-ALT           PIC  X(002).                     WTGSDR30
039000*                                                                 WTGSDR30
039100     05  HF-DNR-FND-SW           PIC  X(001)      VALUE 'N'.      WTGSDR30
039200         88  HF-DNR-FND-SW-Y                      VALUE 'Y'.      WTGSDR30
039300         88  HF-DNR-FND-SW-N                      VALUE 'N'.      WTGSDR30
039400     05  HF-DNR-CTR              PIC  9(004)      VALUE ZEROES.   WTGSDR30
039500     05  HF-DNR-CTR-1            PIC  9(004)      VALUE ZEROES.   WTGSDR30
039600     05  HF-DNR-CTR-ST           PIC  9(004)      VALUE ZEROES.   WTGSDR30
039700                                                                  WTGSDR30
039800     SKIP3                                                        WTGSDR30
039900     SKIP3                                                        WTGSDR30
040000*                       *  KONSTANTE                              WTGSDR30
040100     05  KC-TNAME-VERSAND        PIC  X(018)                      WTGSDR30
040200         VALUE  'VERSANDARTENGRUPPE'.                             WTGSDR30
040300     05  KC-TNAME-MDEP           PIC  X(017)                      WTGSDR30
040400         VALUE  'MAUVE_DEPOT_BAWAG'.                              WTGSDR30
040500     05  KC-DRUS-KEY-DEFAULT     PIC  X(016)                      WTGSDR30
040600         VALUE  '==DEFAULT=='.                                    WTGSDR30
040700     EJECT                                                        WTGSDR30
040800*                       *  KONSTANTE                              WTGSDR30
040900     05  KC-TRENN                PIC  X(001)      VALUE X'79'.    WTGSDR30
041000                                                                  WTGSDR30
041100*                       *  PORTOGRUPPEN-ZÄHLER                    WTGSDR30
041200     05  KC-KUVANZ               PIC  X(005)      VALUE 'KUVAN'.  WTGSDR30
041300                                                                  WTGSDR30
041400*                       *  ANFANGS-BANNER                         WTGSDR30
041500     05  KC-ANF-HEADER           PIC  X(009)                      WTGSDR30
041600         VALUE '#####0AA`'.                                       WTGSDR30
041700                                                                  WTGSDR30
041800     05  KC-ANF-INST             PIC  X(014)                      WTGSDR30
041900         VALUE 'INSTITUT`XXXX`'.                                  WTGSDR30
042000                                                                  WTGSDR30
042100     05  FILLER            REDEFINES  KC-ANF-INST.                WTGSDR30
042200       10  FILLER                PIC  X(009).                     WTGSDR30
042300       10  ANF-INST              PIC  X(004).                     WTGSDR30
042400         88  ANF-INST-BAWAG    VALUE  '0100'.                     WTGSDR30
042500         88  ANF-INST-PSK      VALUE  '0110'.                     WTGSDR30
042600         88  ANF-INST-SPARD    VALUE  '0101'.                     WTGSDR30
042700         88  ANF-INST-EASY     VALUE  '0109'.                     WTGSDR30
042800       10  FILLER                PIC  X(001).                     WTGSDR30
042900                                                                  WTGSDR30
043000     05  KC-ANF-KNOTEN           PIC  X(009)                      WTGSDR30
043100         VALUE 'KNOTEN`1`'.                                       WTGSDR30
043200                                                                  WTGSDR30
043300     05  FILLER            REDEFINES  KC-ANF-KNOTEN.              WTGSDR30
043400       10  FILLER                PIC  X(007).                     WTGSDR30
043500       10  ANF-KNOTEN            PIC  X(001).                     WTGSDR30
043600         88  ANF-KNOTEN-WIEN   VALUE  '1'.                        WTGSDR30
043700       10  FILLER                PIC  X(001).                     WTGSDR30
043800                                                                  WTGSDR30
043900     05  KC-ANF-LISTNR           PIC  X(018)                      WTGSDR30
044000         VALUE 'LISTNR`GEONET0001`'.                              WTGSDR30
044100                                                                  WTGSDR30
044200     05  FILLER            REDEFINES  KC-ANF-LISTNR.              WTGSDR30
044300       10  FILLER                PIC  X(007).                     WTGSDR30
044400       10  HF-ANF-LISTNR-GEO     PIC  X(003).                     WTGSDR30
044500       10  HF-ANF-LISTNR-NET     PIC  X(003).                     WTGSDR30
044600       10  HF-ANF-LISTNR-NUM     PIC  X(004).                     WTGSDR30
044700*            * ONLINE + ARCHIVING                                 WTGSDR30
044800         88  HF-ANF-LISTNR-NUM-OA             VALUE '0001'.       WTGSDR30
044900*            * BATCH + ARCHIVING                                  WTGSDR30
045000         88  HF-ANF-LISTNR-NUM-BA             VALUE '0002'.       WTGSDR30
045100*            * ONLY ARCHIVING (ONLINE + BATCH)                    WTGSDR30
045200         88  HF-ANF-LISTNR-NUM-A              VALUE '0003'.       WTGSDR30
045300*.MC.S @DEM-919/06.07.2017                                        WTGSDR30
045400*            * FAX                                                WTGSDR30
045500         88  HF-ANF-LISTNR-NUM-FAX            VALUE '0004'.       WTGSDR30
045600*.MC.E @DEM-919/06.07.2017                                        WTGSDR30
045700       10  FILLER                PIC  X(001).                     WTGSDR30
045800                                                                  WTGSDR30
045900*.MC.S @DEM-919/20.09.2018                                        WTGSDR30
046000**** LISTNR - NEUES FORMAT:                                       WTGSDR30
046100     05  KC-ANF-LISTNR-N         PIC  X(020) VALUE                WTGSDR30
046200                                'LISTNR`GEONETPCXXXX`'.           WTGSDR30
046300                                                                  WTGSDR30
046400     05  FILLER            REDEFINES  KC-ANF-LISTNR-N.            WTGSDR30
046500       10  FILLER                PIC  X(007).                     WTGSDR30
046600       10  FILLER                PIC  X(003).                     WTGSDR30
046700       10  FILLER                PIC  X(003).                     WTGSDR30
046800       10  HF-ANF-LISTNR-N-TYP   PIC  X(002).                     WTGSDR30
046900*            * ONLINE + ARCHIVING                                 WTGSDR30
047000         88  HF-ANF-LISTNR-N-TYP-PC   VALUE 'PC'.                 WTGSDR30
047100*            * BATCH + ARCHIVING                                  WTGSDR30
047200         88  HF-ANF-LISTNR-N-TYP-PV   VALUE 'PV'.                 WTGSDR30
047300*            * ONLY ARCHIVING                                     WTGSDR30
047400         88  HF-ANF-LISTNR-N-TYP-AR   VALUE 'AR'.                 WTGSDR30
047500                                                                  WTGSDR30
047600       10  HF-ANF-LISTNR-N-UGB   PIC  X(004).                     WTGSDR30
047700       10  FILLER                PIC  X(001).                     WTGSDR30
047800*.MC.E @DEM-919/20.09.2018                                        WTGSDR30
047900                                                                  WTGSDR30
048000     05  KC-ANF-PRINTER          PIC  X(024)                      WTGSDR30
048100         VALUE 'PRINTER`XXXXXXXXXXXXXXX`'.                        WTGSDR30
048200                                                                  WTGSDR30
048300     05  FILLER            REDEFINES  KC-ANF-PRINTER.             WTGSDR30
048400       10  FILLER                PIC  X(008).                     WTGSDR30
048500       10  HF-ANF-PRINTERNAME    PIC  X(015).                     WTGSDR30
048600       10  FILLER                PIC  X(001).                     WTGSDR30
048700                                                                  WTGSDR30
048800     05  KC-ANF-PERSNR           PIC  X(015)                      WTGSDR30
048900         VALUE 'PERSNR`0000000`'.                                 WTGSDR30
049000                                                                  WTGSDR30
049100     05  FILLER            REDEFINES  KC-ANF-PERSNR.              WTGSDR30
049200       10  FILLER                PIC  X(007).                     WTGSDR30
049300       10  ANF-PERSNR.                                            WTGSDR30
049400           15  ANF-PERSNR-P      PIC  X(001).                     WTGSDR30
049500           15  ANF-PERSNR-VALUE  PIC  X(006).                     WTGSDR30
049600       10  FILLER                PIC  X(001).                     WTGSDR30
049700                                                                  WTGSDR30
049800     05  KC-ANF-FORMNR           PIC  X(010)                      WTGSDR30
049900         VALUE 'FORMNR`01`'.                                      WTGSDR30
050000                                                                  WTGSDR30
050100     05  FILLER            REDEFINES  KC-ANF-FORMNR.              WTGSDR30
050200       10  FILLER                PIC  X(007).                     WTGSDR30
050300       10  ANF-FORMNR            PIC  X(002).                     WTGSDR30
050400         88  ANF-FORMNR-01     VALUE  '01'.                       WTGSDR30
050500       10  FILLER                PIC  X(001).                     WTGSDR30
050600                                                                  WTGSDR30
050700     05  KC-ANF-DOCFMT           PIC  X(011)                      WTGSDR30
050800         VALUE 'DOCFORMAT``'.                                     WTGSDR30
050900                                                                  WTGSDR30
051000     05  FILLER            REDEFINES  KC-ANF-DOCFMT.              WTGSDR30
051100       10  FILLER                PIC  X(011).                     WTGSDR30
051200                                                                  WTGSDR30
051300     05  KC-ANF-TAIL             PIC  X(009)                      WTGSDR30
051400         VALUE '#####0AE`'.                                       WTGSDR30
051500                                                                  WTGSDR30
051600*                       *  ENDE-BANNER                            WTGSDR30
051700     05  KC-END-TAIL             PIC  X(009)                      WTGSDR30
051800         VALUE '#####0EE`'.                                       WTGSDR30
051900                                                                  WTGSDR30
052000*                       *  TRENN-BANNER                           WTGSDR30
052100     05  KC-TRE1-HEADER          PIC  X(009)                      WTGSDR30
052200         VALUE '#####1AA`'.                                       WTGSDR30
052300                                                                  WTGSDR30
052400     05  KC-TRE1-TAIL            PIC  X(009)                      WTGSDR30
052500         VALUE '#####1AE`'.                                       WTGSDR30
052600                                                                  WTGSDR30
052700     05  KC-TRE2-HEADER          PIC  X(009)                      WTGSDR30
052800         VALUE '#####2AA`'.                                       WTGSDR30
052900                                                                  WTGSDR30
053000     05  KC-TRE2-TAIL            PIC  X(009)                      WTGSDR30
053100         VALUE '#####2AE`'.                                       WTGSDR30
053200                                                                  WTGSDR30
053300     05  KC-TRE-GSNR             PIC  X(010)                      WTGSDR30
053400         VALUE 'GSNR`XXXX`'.                                      WTGSDR30
053500                                                                  WTGSDR30
053600     05  FILLER            REDEFINES  KC-TRE-GSNR.                WTGSDR30
053700       10  FILLER                PIC  X(005).                     WTGSDR30
053800       10  HF-TRE-GSNR.                                           WTGSDR30
053900         15  FILLER              PIC  X(003).                     WTGSDR30
054000         15  HF-TRE-GSNR-4       PIC  X(001).                     WTGSDR30
054100       10  FILLER                PIC  X(001).                     WTGSDR30
054200                                                                  WTGSDR30
054300     05  KC-TRE-PORTOGRU         PIC  X(013)                      WTGSDR30
054400         VALUE 'PORTOGRU`XXX`'.                                   WTGSDR30
054500                                                                  WTGSDR30
054600     05  FILLER            REDEFINES  KC-TRE-PORTOGRU.            WTGSDR30
054700       10  FILLER                PIC  X(009).                     WTGSDR30
054800       10  HF-TRE-PORTOGRU       PIC  X(003).                     WTGSDR30
054900       10  FILLER                PIC  X(001).                     WTGSDR30
055000                                                                  WTGSDR30
055100     05  KC-TRE-COM0             PIC  X(025)                      WTGSDR30
055200         VALUE 'COMMENT0`XXXXXXXXXXXXXXX`'.                       WTGSDR30
055300                                                                  WTGSDR30
055400     05  FILLER            REDEFINES  KC-TRE-COM0.                WTGSDR30
055500       10  FILLER                PIC  X(009).                     WTGSDR30
055600       10  HF-TRE-COM0           PIC  X(016).                     WTGSDR30
055700         88  TRE-COM0-LEER     VALUE '`'.                         WTGSDR30
055800         88  TRE-COM0-GS       VALUE 'GESCHÄFTSSTELLE`'.          WTGSDR30
055900         88  TRE-COM0-GR       VALUE 'PORTOGRUPPE`'.              WTGSDR30
056000         88  TRE-COM0-PL       VALUE 'POSTLEITZAHLEN`'.           WTGSDR30
056100         88  TRE-COM0-BT       VALUE 'BELEGTYP XXXX`'.            WTGSDR30
056200**** BELEGTYP:                                                    WTGSDR30
056300       10  FILLER          REDEFINES  HF-TRE-COM0.                WTGSDR30
056400         15  FILLER              PIC  X(009).                     WTGSDR30
056500         15  HF-TRE-COM0-BT      PIC  X(004).                     WTGSDR30
056600         15  FILLER              PIC  X(003).                     WTGSDR30
056700                                                                  WTGSDR30
056800*.MC.S @DEM-919/20.09.2018                                        WTGSDR30
056900     05  KC-HASH                 PIC  X(001) VALUE '#'.           WTGSDR30
057000     05  KC-DHASH                PIC  X(002) VALUE '##'.          WTGSDR30
057100     05  KC-DAKL                 PIC  X(004) VALUE 'DAKL'.        WTGSDR30
057200     05  KC-DUAN                 PIC  X(004) VALUE 'DUAN'.        WTGSDR30
057300     05  KC-FAEL                 PIC  X(004) VALUE 'FAEL'.        WTGSDR30
057400     05  KC-FLAG                 PIC  X(004) VALUE 'FLAG'.        WTGSDR30
057500     05  KC-0100                 PIC  X(004) VALUE '0100'.        WTGSDR30
057600     05  KC-0110                 PIC  X(004) VALUE '0110'.        WTGSDR30
057700     05  KC-0101                 PIC  X(004) VALUE '0101'.        WTGSDR30
057800     05  KC-0109                 PIC  X(004) VALUE '0109'.        WTGSDR30
057900     05  KC-00997                PIC  X(005) VALUE '00997'.       WTGSDR30
058000     05  KC-OP-PARM              PIC  X(007) VALUE 'OP-PARM'.     WTGSDR30
058100     05  KC-FE-PARM              PIC  X(007) VALUE 'FE-PARM'.     WTGSDR30
058200     05  KC-CL-PARM              PIC  X(007) VALUE 'CL-PARM'.     WTGSDR30
058300     05  KC-AUS05                PIC  X(005) VALUE 'AUS05'.       WTGSDR30
058400     05  KC-AUS06                PIC  X(005) VALUE 'AUS06'.       WTGSDR30
058500     05  KC-DATUM-MAX            PIC  X(010) VALUE '2900-01-01'.  WTGSDR30
058600     05  KC-SE-WGP4NDAT          PIC  X(011) VALUE 'SE-WGP4NDAT'. WTGSDR30
058700     05  KC-GEKUENDIGT           PIC  X(009) VALUE 'gekündigt'.   WTGSDR30
058800     05  KC-NETDATA-ARC          PIC  X(017)                      WTGSDR30
058900                                 VALUE 'NETDATA-PRINT-ARC'.       WTGSDR30
059000     05  KC-PARAM-TXTBLOCK       PIC  X(023)                      WTGSDR30
059100                                 VALUE 'Parameterized Textblock'. WTGSDR30
059200*.MC.E @DEM-919/20.09.2018                                        WTGSDR30
059300*.MC.S @ITBC-40799/18.03.2019                                     WTGSDR30
059400     05  KC-ERTR                 PIC  X(004) VALUE 'ERTR'.        WTGSDR30
059500     05  KC-FOND                 PIC  X(004) VALUE 'FOND'.        WTGSDR30
059600     05  KC-SE-WGP4NDAT-80       PIC  X(014)                      WTGSDR30
059700                                 VALUE 'SE-WGP4NDAT-80'.          WTGSDR30
059800     05  KC-SE-WGP4NDAT-160      PIC  X(015)                      WTGSDR30
059900                                 VALUE 'SE-WGP4NDAT-160'.         WTGSDR30
060000*.MC.E @ITBC-40799/18.03.2019                                     WTGSDR30
060100     05  KC-DCDATI00             PIC  X(008) VALUE 'DCDATI00'.    WTGSDR30
060200     05  KC-DCNUMFLT             PIC  X(008) VALUE 'DCNUMFLT'.    WTGSDR30
060300     05  KC-DCHASH64             PIC  X(008) VALUE 'DCHASH64'.    WTGSDR30
060400     05  KC-DCFILE00             PIC  X(008) VALUE 'DCFILE00'.    WTGSDR30
060500     05  KC-DCPTRTAB             PIC  X(008) VALUE 'DCPTRTAB'.    WTGSDR30
060600     05  KC-ILBOABN0             PIC  X(008) VALUE 'ILBOABN0'.    WTGSDR30
060700     05  KC-WCGSST00             PIC  X(008) VALUE 'WCGSST00'.    WTGSDR30
060800     05  KC-DRUCK1               PIC  X(006) VALUE 'DRUCK1'.      WTGSDR30
060900     05  KC-KARTE                PIC  X(005) VALUE 'KARTE'.       WTGSDR30
061000     05  KC-AUS01                PIC  X(005) VALUE 'AUS01'.       WTGSDR30
061100     05  KC-AUS02                PIC  X(005) VALUE 'AUS02'.       WTGSDR30
061200     05  KC-AUS03                PIC  X(005) VALUE 'AUS03'.       WTGSDR30
061300     05  KC-AUS04                PIC  X(005) VALUE 'AUS04'.       WTGSDR30
061400*.MC.S @DEM-919/06.07.2017                                        WTGSDR30
061500**** 05  KC-AUS05                PIC  X(005) VALUE 'AUS05'.       WTGSDR30
061600*.MC.E @DEM-919/06.07.2017                                        WTGSDR30
061700     05  KC-XBB                  PIC  X(001) VALUE X'BB'.         WTGSDR30
061800     05  KC-1                    PIC  X(001) VALUE '1'.           WTGSDR30
061900     05  KC-9                    PIC  X(001) VALUE '9'.           WTGSDR30
062000     05  KC-DASH                 PIC  X(001) VALUE '-'.           WTGSDR30
062100     05  KC-ASTERISK             PIC  X(001) VALUE '*'.           WTGSDR30
062200     05  KC-PERIOD               PIC  X(001) VALUE '.'.           WTGSDR30
062300     05  KC-LT                   PIC  X(001) VALUE '<'.           WTGSDR30
062400     05  KC-GT                   PIC  X(001) VALUE '>'.           WTGSDR30
062500     05  KC-D                    PIC  X(001) VALUE 'D'.           WTGSDR30
062600     05  KC-V                    PIC  X(001) VALUE 'V'.           WTGSDR30
062700     05  KC-01                   PIC  X(002) VALUE '01'.          WTGSDR30
062800     05  KC-02                   PIC  X(002) VALUE '02'.          WTGSDR30
062900     05  KC-03                   PIC  X(002) VALUE '03'.          WTGSDR30
063000     05  KC-04                   PIC  X(002) VALUE '04'.          WTGSDR30
063100     05  KC-05                   PIC  X(002) VALUE '05'.          WTGSDR30
063200     05  KC-43                   PIC  X(002) VALUE '43'.          WTGSDR30
063300     05  KC-44                   PIC  X(002) VALUE '44'.          WTGSDR30
063400     05  KC-45                   PIC  X(002) VALUE '45'.          WTGSDR30
063500     05  KC-48                   PIC  X(002) VALUE '48'.          WTGSDR30
063600     05  KC-OE                   PIC  X(002) VALUE 'OE'.          WTGSDR30
063700     05  KC-X7                   PIC  X(002) VALUE 'X7'.          WTGSDR30
063800     05  KC-X8                   PIC  X(002) VALUE 'X8'.          WTGSDR30
063900     05  KC-001                  PIC  X(003) VALUE '001'.         WTGSDR30
064000     05  KC-036                  PIC  X(003) VALUE '036'.         WTGSDR30
064100     05  KC-037                  PIC  X(003) VALUE '037'.         WTGSDR30
064200     05  KC-040                  PIC  X(003) VALUE '040'.         WTGSDR30
064300     05  KC-041                  PIC  X(003) VALUE '041'.         WTGSDR30
064400     05  KC-044                  PIC  X(003) VALUE '044'.         WTGSDR30
064500     05  KC-050                  PIC  X(003) VALUE '050'.         WTGSDR30
064600     05  KC-054                  PIC  X(003) VALUE '054'.         WTGSDR30
064700     05  KC-069                  PIC  X(003) VALUE '069'.         WTGSDR30
064800     05  KC-070                  PIC  X(003) VALUE '070'.         WTGSDR30
064900     05  KC-071                  PIC  X(003) VALUE '071'.         WTGSDR30
065000     05  KC-072                  PIC  X(003) VALUE '072'.         WTGSDR30
065100     05  KC-100                  PIC  X(003) VALUE '100'.         WTGSDR30
065200     05  KC-171                  PIC  X(003) VALUE '171'.         WTGSDR30
065300     05  KC-274                  PIC  X(003) VALUE '274'.         WTGSDR30
065400     05  KC-276                  PIC  X(003) VALUE '276'.         WTGSDR30
065500     05  KC-381                  PIC  X(003) VALUE '381'.         WTGSDR30
065600     05  KC-434                  PIC  X(003) VALUE '434'.         WTGSDR30
065700     05  KC-570                  PIC  X(003) VALUE '570'.         WTGSDR30
065800     05  KC-668                  PIC  X(003) VALUE '668'.         WTGSDR30
065900     05  KC-712                  PIC  X(003) VALUE '712'.         WTGSDR30
066000     05  KC-860                  PIC  X(003) VALUE '860'.         WTGSDR30
066100     05  KC-963                  PIC  X(003) VALUE '963'.         WTGSDR30
066200     05  KC-ASP                  PIC  X(003) VALUE 'ASP'.         WTGSDR30
066300     05  KC-BEL                  PIC  X(003) VALUE 'BEL'.         WTGSDR30
066400     05  KC-BER                  PIC  X(003) VALUE 'BER'.         WTGSDR30
066500     05  KC-ERR                  PIC  X(003) VALUE 'ERR'.         WTGSDR30
066600     05  KC-EUR                  PIC  X(003) VALUE 'EUR'.         WTGSDR30
066700     05  KC-EXP                  PIC  X(003) VALUE 'EXP'.         WTGSDR30
066800     05  KC-FAB                  PIC  X(003) VALUE 'FAB'.         WTGSDR30
066900     05  KC-FAX                  PIC  X(003) VALUE 'FAX'.         WTGSDR30
067000     05  KC-KGL                  PIC  X(003) VALUE 'KGL'.         WTGSDR30
067100     05  KC-KST                  PIC  X(003) VALUE 'KST'.         WTGSDR30
067200     05  KC-NGK                  PIC  X(003) VALUE 'NGK'.         WTGSDR30
067300     05  KC-NKV                  PIC  X(003) VALUE 'NKV'.         WTGSDR30
067400     05  KC-PSK                  PIC  X(003) VALUE 'PSK'.         WTGSDR30
067500     05  KC-PST                  PIC  X(003) VALUE 'PST'.         WTGSDR30
067600     05  KC-SON                  PIC  X(003) VALUE 'SON'.         WTGSDR30
067700     05  KC-UPT                  PIC  X(003) VALUE 'UPT'.         WTGSDR30
067800     05  KC-1815                 PIC  X(004) VALUE '1815'.        WTGSDR30
067900     05  KC-1905                 PIC  X(004) VALUE '1905'.        WTGSDR30
068000     05  KC-1907                 PIC  X(004) VALUE '1907'.        WTGSDR30
068100     05  KC-1909                 PIC  X(004) VALUE '1909'.        WTGSDR30
068200     05  KC-1911                 PIC  X(004) VALUE '1911'.        WTGSDR30
068300     05  KC-1912                 PIC  X(004) VALUE '1912'.        WTGSDR30
068400     05  KC-1913                 PIC  X(004) VALUE '1913'.        WTGSDR30
068500     05  KC-1914                 PIC  X(004) VALUE '1914'.        WTGSDR30
068600     05  KC-1915                 PIC  X(004) VALUE '1915'.        WTGSDR30
068700     05  KC-1916                 PIC  X(004) VALUE '1916'.        WTGSDR30
068800     05  KC-1918                 PIC  X(004) VALUE '1918'.        WTGSDR30
068900     05  KC-1919                 PIC  X(004) VALUE '1919'.        WTGSDR30
069000     05  KC-1920                 PIC  X(004) VALUE '1920'.        WTGSDR30
069100     05  KC-1921                 PIC  X(004) VALUE '1921'.        WTGSDR30
069200     05  KC-1930                 PIC  X(004) VALUE '1930'.        WTGSDR30
069300     05  KC-1940                 PIC  X(004) VALUE '1940'.        WTGSDR30
069400     05  KC-1950                 PIC  X(004) VALUE '1950'.        WTGSDR30
069500     05  KC-1960                 PIC  X(004) VALUE '1960'.        WTGSDR30
069600     05  KC-1967                 PIC  X(004) VALUE '1967'.        WTGSDR30
069700     05  KC-1970                 PIC  X(004) VALUE '1970'.        WTGSDR30
069800     05  KC-1980                 PIC  X(004) VALUE '1980'.        WTGSDR30
069900     05  KC-1990                 PIC  X(004) VALUE '1990'.        WTGSDR30
070000     05  KC-ABRE                 PIC  X(004) VALUE 'ABRE'.        WTGSDR30
070100     05  KC-ASPL                 PIC  X(004) VALUE 'ASPL'.        WTGSDR30
070200     05  KC-FABE                 PIC  X(004) VALUE 'FABE'.        WTGSDR30
070300     05  KC-ISIN                 PIC  X(004) VALUE 'ISIN'.        WTGSDR30
070400     05  KC-KP                   PIC  X(004) VALUE 'KP  '.        WTGSDR30
070500     05  KC-KURS                 PIC  X(004) VALUE 'KURS'.        WTGSDR30
070600     05  KC-MAND                 PIC  X(004) VALUE 'MAND'.        WTGSDR30
070700     05  KC-MAZ2                 PIC  X(004) VALUE 'MAZ2'.        WTGSDR30
070800     05  KC-MVSS                 PIC  X(004) VALUE 'MVSS'.        WTGSDR30
070900     05  KC-NAME                 PIC  X(004) VALUE 'NAME'.        WTGSDR30
071000     05  KC-RE                   PIC  X(004) VALUE 'RE  '.        WTGSDR30
071100     05  KC-STRO                 PIC  X(004) VALUE 'STRO'.        WTGSDR30
071200     05  KC-TAKP                 PIC  X(004) VALUE 'TAKP'.        WTGSDR30
071300     05  KC-TAW                  PIC  X(004) VALUE 'TAW '.        WTGSDR30
071400     05  KC-VAAB                 PIC  X(004) VALUE 'VAAB'.        WTGSDR30
071500     05  KC-BLXXX                PIC  X(005) VALUE 'BL,.-'.       WTGSDR30
071600     05  KC-MANDANT              PIC  X(007) VALUE 'MANDANT'.     WTGSDR30
071700     05  KC-MANUELL              PIC  X(007) VALUE 'MANUELL'.     WTGSDR30
071800     05  KC-FORMKEY              PIC  X(008) VALUE 'FORMKEY`'.    WTGSDR30
071900     05  KC-GILT-BIS             PIC  X(008) VALUE 'GILT_BIS'.    WTGSDR30
072000     05  KC-GILT-VON             PIC  X(008) VALUE 'GILT_VON'.    WTGSDR30
072100     05  KC-BETRAG-BIS           PIC  X(010) VALUE 'BETRAG_BIS'.  WTGSDR30
072200     05  KC-BETRAG-VON           PIC  X(010) VALUE 'BETRAG_VON'.  WTGSDR30
072300     05  KC-VERWAHRART           PIC  X(010) VALUE 'VERWAHRART'.  WTGSDR30
072400     05  KC-DEPOTNUMMER          PIC  X(011) VALUE 'DEPOTNUMMER'. WTGSDR30
072500     05  KC-KONTONUMMER          PIC  X(011) VALUE 'KONTONUMMER'. WTGSDR30
072600     05  KC-STEUERKARTE          PIC  X(012) VALUE 'STEUERKARTE='.WTGSDR30
072700     05  KC-GESCHAEFTSART        PIC  X(013)                      WTGSDR30
072800         VALUE 'GESCHAEFTSART'.                                   WTGSDR30
072900     05  KC-GESCHAEFTSFALL       PIC  X(014)                      WTGSDR30
073000         VALUE 'GESCHAEFTSFALL'.                                  WTGSDR30
073100                                                                  WTGSDR30
073200     05  KC-OP-BEUN              PIC  X(007) VALUE 'OP-BEUN'.     WTGSDR30
073300     05  KC-FE-BEUN              PIC  X(007) VALUE 'FE-BEUN'.     WTGSDR30
073400     05  KC-CL-BEUN              PIC  X(007) VALUE 'CL-BEUN'.     WTGSDR30
073500     05  KC-SE-BEUN              PIC  X(007) VALUE 'SE-BEUN'.     WTGSDR30
073600     05  KC-OP-H01-B             PIC  X(008) VALUE 'OP-H01-B'.    WTGSDR30
073700     05  KC-FE-H01-B             PIC  X(008) VALUE 'FE-H01-B'.    WTGSDR30
073800     05  KC-CL-H01-B             PIC  X(008) VALUE 'CL-H01-B'.    WTGSDR30
073900     05  KC-OP-H01-O             PIC  X(008) VALUE 'OP-H01-O'.    WTGSDR30
074000     05  KC-FE-H01-O             PIC  X(008) VALUE 'FE-H01-O'.    WTGSDR30
074100     05  KC-CL-H01-O             PIC  X(008) VALUE 'CL-H01-O'.    WTGSDR30
074200     05  KC-OP-BEUN-AUSN         PIC  X(012) VALUE 'OP-BEUN-AUSN'.WTGSDR30
074300     05  KC-FE-BEUN-AUSN         PIC  X(012) VALUE 'FE-BEUN-AUSN'.WTGSDR30
074400     05  KC-CL-BEUN-AUSN         PIC  X(012) VALUE 'CL-BEUN-AUSN'.WTGSDR30
074500     05  KC-UP-INFO-VAKZ         PIC  X(012) VALUE 'UP-INFO-VAKZ'.WTGSDR30
074600     05  KC-SE-DRUCKER           PIC  X(010) VALUE 'SE-DRUCKER'.  WTGSDR30
074700     05  KC-SE-WG4DEPOT          PIC  X(011) VALUE 'SE-WG4DEPOT'. WTGSDR30
074800     05  KC-SE-DRUCKER-DEF       PIC  X(018)                      WTGSDR30
074900         VALUE 'SE-DRUCKER-DEFAULT'.                              WTGSDR30
075000     05  KC-ABFRAGE-ZUSVB-ELBE   PIC  X(018)                      WTGSDR30
075100         VALUE 'ABFRAGE-ZUSVB-ELBE'.                              WTGSDR30
075200                                                                  WTGSDR30
075300     05  KC-ABEND-REPORT-ID      PIC  X(039)                      WTGSDR30
075400         VALUE 'ABEND: REPORT-ID HAT FALSCHES FORMAT - '.         WTGSDR30
075500     05  KC-ABEND-PROG-FEH       PIC  X(043)                      WTGSDR30
075600         VALUE 'ABEND: PROGRAMMIDENTIFIKATION FEHLERHAFT - '.     WTGSDR30
075700     05  KC-ABEND-FEH-AUF        PIC  X(043)                      WTGSDR30
075800         VALUE ' ABEND: FEHLERHINWEIS AUF SYSPRINT BEACHTEN'.     WTGSDR30
075900     05  KC-ABEND-UBERLAUF       PIC  X(045)                      WTGSDR30
076000         VALUE 'ÜBERLAUF VERSANDART-TABELLE! BITTE ERWEITERN!'.   WTGSDR30
076100     EJECT                                                        WTGSDR30
076200*                                                                 WTGSDR30
076300***      ALLGEMEINE PROGRAMMSCHALTER                              WTGSDR30
076400*                                                                 WTGSDR30
076500     SKIP2                                                        WTGSDR30
076600 01  PROGRAMM-SCHALTER.                                           WTGSDR30
076700                                                                  WTGSDR30
076800*                       *  VERSANDART-EINTRAG GEFUNDEN?           WTGSDR30
076900     05  SW-VTAB-SUCHE           PIC  9(001).                     WTGSDR30
077000       88  VTAB-OKAY           VALUE  0.                          WTGSDR30
077100       88  VTAB-NOTF           VALUE  1.                          WTGSDR30
077200       88  VTAB-NOTF-KORR      VALUE  2.                          WTGSDR30
077300       88  VTAB-NOEX-KORR      VALUE  3.                          WTGSDR30
077400       88  VTAB-NOK            VALUE  1 THRU 9.                   WTGSDR30
077500                                                                  WTGSDR30
077600*                       *  SELECT-DRUCKER: RETURNCODE             WTGSDR30
077700     05  SW-DRUCKER-SEL-STAT     PIC  9(001).                     WTGSDR30
077800       88  DRUCKER-OKAY        VALUE  0.                          WTGSDR30
077900       88  DRUCKER-NOTF        VALUE  1.                          WTGSDR30
078000       88  DRUCKER-NOK         VALUE  1 THRU 9.                   WTGSDR30
078100                                                                  WTGSDR30
078200*                       *  AUSGEBEN COLD-SATZ                     WTGSDR30
078300     05  SW-COLD-JN              PIC  X(001)  VALUE 'J'.          WTGSDR30
078400       88  COLD-J              VALUE 'J'.                         WTGSDR30
078500       88  COLD-N              VALUE 'N'.                         WTGSDR30
078600                                                                  WTGSDR30
078700*                       *  KRITERIEN FÜR AUSGABEFILE              WTGSDR30
078800*                       *  KUVERTIERUNGSART                       WTGSDR30
078900     05  SW-KUVERT               PIC  X(002).                     WTGSDR30
079000       88  KUVERT-AUTO         VALUE 'A4'.                        WTGSDR30
079100       88  KUVERT-MAN          VALUE 'MA'.                        WTGSDR30
079200       88  KUVERT-FAX          VALUE 'FX'.                        WTGSDR30
079300                                                                  WTGSDR30
079400*                       *  ZUSÄTZLICH: AUSGABE ALS PDF            WTGSDR30
079500*.MC.S @DEM-919/06.07.2017                                        WTGSDR30
079600* SWITCH FOR SPECIAL DEPOT MAUVE                                  WTGSDR30
079700**** 05  SW-PDF                  PIC  X(001)  VALUE 'N'.          WTGSDR30
079800****   88  PDF-J               VALUE 'J'.                         WTGSDR30
079900****   88  PDF-N               VALUE 'N'.                         WTGSDR30
080000     05  SW-MAUVE                PIC  X(001)  VALUE 'N'.          WTGSDR30
080100       88  MAUVE-J                            VALUE 'J'.          WTGSDR30
080200       88  MAUVE-N                            VALUE 'N'.          WTGSDR30
080300* FOR WRITING END-TAIL OF FILE                                    WTGSDR30
080400     05  SW-WRITE-AUS01          PIC  X(001)  VALUE  SPACES.      WTGSDR30
080500       88  SW-WRITE-AUS01-Y                   VALUE 'Y'.          WTGSDR30
080600       88  SW-WRITE-AUS01-N                   VALUE 'N'.          WTGSDR30
080700                                                                  WTGSDR30
080800     05  SW-WRITE-AUS02          PIC  X(001)  VALUE  SPACES.      WTGSDR30
080900       88  SW-WRITE-AUS02-Y                   VALUE 'Y'.          WTGSDR30
081000       88  SW-WRITE-AUS02-N                   VALUE 'N'.          WTGSDR30
081100                                                                  WTGSDR30
081200     05  SW-WRITE-AUS03          PIC  X(001)  VALUE  SPACES.      WTGSDR30
081300       88  SW-WRITE-AUS03-Y                   VALUE 'Y'.          WTGSDR30
081400       88  SW-WRITE-AUS03-N                   VALUE 'N'.          WTGSDR30
081500                                                                  WTGSDR30
081600     05  SW-WRITE-AUS04          PIC  X(001)  VALUE  SPACES.      WTGSDR30
081700       88  SW-WRITE-AUS04-Y                   VALUE 'Y'.          WTGSDR30
081800       88  SW-WRITE-AUS04-N                   VALUE 'N'.          WTGSDR30
081900*.MC.E @DEM-919/06.07.2017                                        WTGSDR30
082000*.MC.S @DEM-919/20.09.2018                                        WTGSDR30
082100     05  SW-WRITE-AUS05          PIC  X(001)  VALUE  SPACES.      WTGSDR30
082200       88  SW-WRITE-AUS05-Y                   VALUE 'Y'.          WTGSDR30
082300       88  SW-WRITE-AUS05-N                   VALUE 'N'.          WTGSDR30
082400                                                                  WTGSDR30
082500     05  SW-WRITE-AUS06          PIC  X(001)  VALUE  SPACES.      WTGSDR30
082600       88  SW-WRITE-AUS06-Y                   VALUE 'Y'.          WTGSDR30
082700       88  SW-WRITE-AUS06-N                   VALUE 'N'.          WTGSDR30
082800                                                                  WTGSDR30
082900     05  SW-PARAM                PIC  X(001)  VALUE  'N'.         WTGSDR30
083000       88  SW-PARAM-FOUND                     VALUE  'Y'.         WTGSDR30
083100       88  SW-PARAM-NOT-FOUND                 VALUE  'N'.         WTGSDR30
083200                                                                  WTGSDR30
083300     05  SW-WGP1PARM-EOC         PIC  X(001)  VALUE  'N'.         WTGSDR30
083400       88  SW-WGP1PARM-EOC-NO                 VALUE  'N'.         WTGSDR30
083500       88  SW-WGP1PARM-EOC-YES                VALUE  'Y'.         WTGSDR30
083600                                                                  WTGSDR30
083700     05  SW-DHASH                PIC  X(001)  VALUE  'N'.         WTGSDR30
083800       88  SW-DHASH-Y                         VALUE  'Y'.         WTGSDR30
083900       88  SW-DHASH-N                         VALUE  'N'.         WTGSDR30
084000                                                                  WTGSDR30
084100     05  SW-NETDATA-PRINT        PIC  X(001)  VALUE  'N'.         WTGSDR30
084200       88  SW-NETDATA-PRINT-J                 VALUE  'J'.         WTGSDR30
084300       88  SW-NETDATA-PRINT-N                 VALUE  'N'.         WTGSDR30
084400                                                                  WTGSDR30
084500     05  SW-NDAT                 PIC  X(001)  VALUE  'N'.         WTGSDR30
084600       88  SW-NDAT-FOUND                      VALUE  'J'.         WTGSDR30
084700       88  SW-NDAT-NOT-FOUND                  VALUE  'N'.         WTGSDR30
084800*.MC.E @DEM-919/20.09.2018                                        WTGSDR30
084900                                                                  WTGSDR30
085000*                       *  INSTITUT                               WTGSDR30
085100     05  HF-INST                 PIC  X(008).                     WTGSDR30
085200       88  INST-00             VALUE 'BAWAG', 'SERVICE'.          WTGSDR30
085300       88  INST-10             VALUE 'PSK'.                       WTGSDR30
085400       88  INST-01             VALUE 'SPARDA'.                    WTGSDR30
085500       88  INST-09             VALUE 'EASYBANK'.                  WTGSDR30
085600                                                                  WTGSDR30
085700     05  FILE-ART                PIC  X(001).                     WTGSDR30
085800       88  FILE-AUTOMATISCH    VALUE 'A'.                         WTGSDR30
085900       88  FILE-MANUELL        VALUE 'M'.                         WTGSDR30
086000       88  FILE-FAX            VALUE 'F'.                         WTGSDR30
086100       88  FILE-PDF            VALUE 'P'.                         WTGSDR30
086200       88  FILE-ELBE           VALUE 'E'.                         WTGSDR30
086300                                                                  WTGSDR30
086400*                       *  BELEGUNTERDRÜCKUNG                     WTGSDR30
086500*         Positionen in hf-beun                                   WTGSDR30
086600*     1 FALL                                                      WTGSDR30
086700*     2 ART                                                       WTGSDR30
086800*     3 ISIN                                                      WTGSDR30
086900*     4 MAND                                                      WTGSDR30
087000*     5 BETRAG                                                    WTGSDR30
087100*     6 OE                                                        WTGSDR30
087200*     7 DNR                                                       WTGSDR30
087300*     8 KNR                                                       WTGSDR30
087400*     9 VERW                                                      WTGSDR30
087500*    10 KURS                                                      WTGSDR30
087600                                                                  WTGSDR30
087700     05  HF-BEUN                 PIC  X(010)    VALUE SPACES.     WTGSDR30
087800*                                       1234567890                WTGSDR30
087900       88  BEUN-J                VALUE 'JJJJJJJJJJ'.              WTGSDR30
088000       88  BEUN-N                VALUE 'NNNNNNNNNN'.              WTGSDR30
088100       88  BEUN-ABRE             VALUE 'NNNNNNNNNN'.              WTGSDR30
088200       88  BEUN-ASPL             VALUE 'NJJJJJJJJJ'.              WTGSDR30
088300       88  BEUN-VAAB             VALUE 'NJNNJNNNJJ'.              WTGSDR30
088400       88  BEUN-STRO             VALUE 'NJJNJJJJJJ'.              WTGSDR30
088500*                                       1234567890                WTGSDR30
088600                                                                  WTGSDR30
088700     05  HF-BEUN-X.                                               WTGSDR30
088800      10 HF-BEUN-FALL            PIC  X(001)    VALUE SPACES.     WTGSDR30
088900       88  BEUN-FALL-J           VALUE 'J'.                       WTGSDR30
089000       88  BEUN-FALL-N           VALUE 'N'.                       WTGSDR30
089100      10 HF-BEUN-ART             PIC  X(001)    VALUE SPACES.     WTGSDR30
089200       88  BEUN-ART-J            VALUE 'J'.                       WTGSDR30
089300       88  BEUN-ART-N            VALUE 'N'.                       WTGSDR30
089400      10 HF-BEUN-ISIN            PIC  X(001)    VALUE SPACES.     WTGSDR30
089500       88  BEUN-ISIN-J           VALUE 'J'.                       WTGSDR30
089600       88  BEUN-ISIN-N           VALUE 'N'.                       WTGSDR30
089700      10 HF-BEUN-MAND            PIC  X(001)    VALUE SPACES.     WTGSDR30
089800       88  BEUN-MAND-J           VALUE 'J'.                       WTGSDR30
089900       88  BEUN-MAND-N           VALUE 'N'.                       WTGSDR30
090000      10 HF-BEUN-BETRAG          PIC  X(001)    VALUE SPACES.     WTGSDR30
090100       88  BEUN-BETRAG-J         VALUE 'J'.                       WTGSDR30
090200       88  BEUN-BETRAG-N         VALUE 'N'.                       WTGSDR30
090300      10 HF-BEUN-OE              PIC  X(001)    VALUE SPACES.     WTGSDR30
090400       88  BEUN-OE-J             VALUE 'J'.                       WTGSDR30
090500       88  BEUN-OE-N             VALUE 'N'.                       WTGSDR30
090600      10 HF-BEUN-DNR             PIC  X(001)    VALUE SPACES.     WTGSDR30
090700       88  BEUN-DNR-J            VALUE 'J'.                       WTGSDR30
090800       88  BEUN-DNR-N            VALUE 'N'.                       WTGSDR30
090900      10 HF-BEUN-KNR             PIC  X(001)    VALUE SPACES.     WTGSDR30
091000       88  BEUN-KNR-J            VALUE 'J'.                       WTGSDR30
091100       88  BEUN-KNR-N            VALUE 'N'.                       WTGSDR30
091200      10 HF-BEUN-VERW            PIC  X(001)    VALUE SPACES.     WTGSDR30
091300       88  BEUN-VERW-J           VALUE 'J'.                       WTGSDR30
091400       88  BEUN-VERW-N           VALUE 'N'.                       WTGSDR30
091500      10 HF-BEUN-KURS            PIC  X(001)    VALUE SPACES.     WTGSDR30
091600       88  BEUN-KURS-J           VALUE 'J'.                       WTGSDR30
091700       88  BEUN-KURS-N           VALUE 'N'.                       WTGSDR30
091800                                                                  WTGSDR30
091900*                       *  BELEGUNTERDRÜCKUNG Ausnahmen           WTGSDR30
092000*         Positionen in hf-beun-ausn                              WTGSDR30
092100*     1 FALL                                                      WTGSDR30
092200*     2 OE                                                        WTGSDR30
092300*     3 DNR                                                       WTGSDR30
092400                                                                  WTGSDR30
092500     05  HF-BEUN-AUSN            PIC  X(003)    VALUE SPACES.     WTGSDR30
092600*                                       123                       WTGSDR30
092700       88  BEUN-AUSN-J           VALUE 'JJJ'.                     WTGSDR30
092800       88  BEUN-AUSN-N           VALUE 'NNN'.                     WTGSDR30
092900*                                       123                       WTGSDR30
093000                                                                  WTGSDR30
093100     05  HF-BEUN-AUSN-X.                                          WTGSDR30
093200      10 HF-BEUN-AUSN-FALL       PIC  X(001)    VALUE SPACES.     WTGSDR30
093300       88  BEUN-AUSN-FALL-J      VALUE 'J'.                       WTGSDR30
093400       88  BEUN-AUSN-FALL-N      VALUE 'N'.                       WTGSDR30
093500      10 HF-BEUN-AUSN-OE         PIC  X(001)    VALUE SPACES.     WTGSDR30
093600       88  BEUN-AUSN-OE-J        VALUE 'J'.                       WTGSDR30
093700       88  BEUN-AUSN-OE-N        VALUE 'N'.                       WTGSDR30
093800      10 HF-BEUN-AUSN-DNR        PIC  X(001)    VALUE SPACES.     WTGSDR30
093900       88  BEUN-AUSN-DNR-J       VALUE 'J'.                       WTGSDR30
094000       88  BEUN-AUSN-DNR-N       VALUE 'N'.                       WTGSDR30
094100                                                                  WTGSDR30
094200*    LESEN VON WGP4BEUN NOTWENDIG?                                WTGSDR30
094300     05  HF-UEBERGEORDNETERBEL   PIC  X(004)    VALUE SPACES.     WTGSDR30
094400       88  WGP4BEUN-J            VALUES 'ABRE', 'VAAB'.           WTGSDR30
094500       88  WGP4BEUN-N            VALUE   SPACES.                  WTGSDR30
094600                                                                  WTGSDR30
094700     05  HF-GESCHAEFTSFALL       PIC  X(004).                     WTGSDR30
094800     05  HF-OE                   PIC  X(004).                     WTGSDR30
094900     05  HF-DEPOTNUMMER          PIC  X(011).                     WTGSDR30
095000     05  HF-GILT-VON             PIC  X(010).                     WTGSDR30
095100     05  HF-GILT-BIS             PIC  X(010).                     WTGSDR30
095200     05  HF-DT-TS-DATUM          PIC  X(010).                     WTGSDR30
095300                                                                  WTGSDR30
095400     EJECT                                                        WTGSDR30
095500*.MC.S @DEM-919/20.09.2018                                        WTGSDR30
095600*                                                                 WTGSDR30
095700***      WGP1PARM-TEXTBLOCK-ARRAY                                 WTGSDR30
095800*                                                                 WTGSDR30
095900     SKIP2                                                        WTGSDR30
096000 01  PARM-ARRAY.                                                  WTGSDR30
096100                                                                  WTGSDR30
096200     05  PARM-ARRAY-RE           OCCURS           100             WTGSDR30
096300                                 INDEXED BY       PARM-IDX.       WTGSDR30
096400                                                                  WTGSDR30
096500       10  PARM-TEXT-ID          PIC  X(015)      VALUE  SPACES.  WTGSDR30
096600       10  PARM-TEXT.                                             WTGSDR30
096700         15  PARM-TEXT-LEN       PIC S9(004)      USAGE  COMP.    WTGSDR30
096800         15  PARM-TEXT-DET       PIC  X(2000)     VALUE  SPACES.  WTGSDR30
096900     EJECT                                                        WTGSDR30
097000*.MC.E @DEM-919/20.09.2018                                        WTGSDR30
097100*                                                                 WTGSDR30
097200***      VERSANDARTEN-TABELLE                                     WTGSDR30
097300*                                                                 WTGSDR30
097400     SKIP2                                                        WTGSDR30
097500 01  TAB-V-S.                                                     WTGSDR30
097600                                                                  WTGSDR30
097700     05  TAB-V                   OCCURS           0 TO R-TV-MAX   WTGSDR30
097800                                 DEPENDING ON     TV-ANZ          WTGSDR30
097900                                 ASCENDING KEY    TVRSD           WTGSDR30
098000                                 INDEXED BY       TV-I.           WTGSDR30
098100                                                                  WTGSDR30
098200       10  TVRSD                 PIC  X(002)      VALUE  SPACES.  WTGSDR30
098300       10  TVSEG                 PIC  X(007)      VALUE  SPACES.  WTGSDR30
098400       10  TVGRU                 PIC  X(003)      VALUE  SPACES.  WTGSDR30
098500       10  TVUPO                 PIC  X(001)      VALUE  SPACES.  WTGSDR30
098600       10  TVSMIN                PIC  9(005)      PACKED-DECIMAL  WTGSDR30
098700                                                  VALUE  ZERO.    WTGSDR30
098800       10  TVSMAX                PIC  9(005)      PACKED-DECIMAL  WTGSDR30
098900                                                  VALUE  ZERO.    WTGSDR30
099000     SKIP2                                                        WTGSDR30
099100 01  TAB-V-H.                                                     WTGSDR30
099200                                                                  WTGSDR30
099300     05  TV-ANZ                  PIC  9(008)      BINARY SYNC     WTGSDR30
099400                                                  VALUE  ZERO.    WTGSDR30
099500     05  HF-TV-SEITE-X.                                           WTGSDR30
099600       10  HF-TV-SEITE           PIC  9(005).                     WTGSDR30
099700     EJECT                                                        WTGSDR30
099800*                                                                 WTGSDR30
099900***      TABELLE BELEGUNTERDRÜCKUNGEN                             WTGSDR30
100000*                                                                 WTGSDR30
100100     SKIP2                                                        WTGSDR30
100200 01  TAB-BU-S.                                                    WTGSDR30
100300                                                                  WTGSDR30
100400     05  TAB-BU                  OCCURS           0 TO R-TBU-MAX  WTGSDR30
100500                                 DEPENDING ON     TBU-ANZ         WTGSDR30
100600                                 INDEXED BY       TBU-I.          WTGSDR30
100700                                                                  WTGSDR30
100800       10  TBUNAME               PIC  X(040)      VALUE  SPACES.  WTGSDR30
100900       10  TBUGESCHFALL          PIC  X(004)      VALUE  SPACES.  WTGSDR30
101000       10  TBUGESCHART           PIC  X(004)      VALUE  SPACES.  WTGSDR30
101100       10  TBUISIN               PIC  X(012)      VALUE  SPACES.  WTGSDR30
101200       10  TBUMAND               PIC  X(008)      VALUE  SPACES.  WTGSDR30
101300       10  TBUBETRAGVON          COMP-2           VALUE  ZERO.    WTGSDR30
101400       10  TBUBETRAGBIS          COMP-2           VALUE  ZERO.    WTGSDR30
101500       10  TBUOE                 PIC  X(040)      VALUE  SPACES.  WTGSDR30
101600       10  TBUDEPOTNR            PIC  9(011)      VALUE  ZERO.    WTGSDR30
101700       10  TBUKONTONR            PIC  9(011)      VALUE  ZERO.    WTGSDR30
101800       10  TBUVERWAHRART         PIC  X(004)      VALUE  SPACES.  WTGSDR30
101900       10  TBUKURS               COMP-2           VALUE  ZERO.    WTGSDR30
102000       10  TBUGILTVON            PIC  X(010)      VALUE  SPACES.  WTGSDR30
102100       10  TBUGILTBIS            PIC  X(010)      VALUE  SPACES.  WTGSDR30
102200                                                                  WTGSDR30
102300     SKIP2                                                        WTGSDR30
102400 01  TAB-BU-H.                                                    WTGSDR30
102500                                                                  WTGSDR30
102600     05  TBU-ANZ                 PIC  9(008)      BINARY SYNC     WTGSDR30
102700                                                  VALUE  ZERO.    WTGSDR30
102800     05  TAB-BU-ZWI.                                              WTGSDR30
102900       10  ZTBUNAME              PIC  X(040)      VALUE  SPACES.  WTGSDR30
103000       10  ZTBUGESCHFALL         PIC  X(004)      VALUE  SPACES.  WTGSDR30
103100       10  ZTBUGESCHART          PIC  X(004)      VALUE  SPACES.  WTGSDR30
103200       10  ZTBUISIN              PIC  X(012)      VALUE  SPACES.  WTGSDR30
103300       10  ZTBUMAND              PIC  X(008)      VALUE  SPACES.  WTGSDR30
103400       10  ZTBUBETRAGVON         COMP-2           VALUE  ZERO.    WTGSDR30
103500       10  ZTBUBETRAGBIS         COMP-2           VALUE  ZERO.    WTGSDR30
103600       10  ZTBUOE                PIC  X(040)      VALUE  SPACES.  WTGSDR30
103700       10  ZTBUDEPOTNR           PIC  9(011)      VALUE  ZERO.    WTGSDR30
103800       10  ZTBUKONTONR           PIC  9(011)      VALUE  ZERO.    WTGSDR30
103900       10  ZTBUVERWAHRART        PIC  X(004)      VALUE  SPACES.  WTGSDR30
104000       10  ZTBUKURS              COMP-2           VALUE  ZERO.    WTGSDR30
104100       10  ZTBUGILTVON           PIC  X(010)      VALUE  SPACES.  WTGSDR30
104200       10  ZTBUGILTBIS           PIC  X(010)      VALUE  SPACES.  WTGSDR30
104300                                                                  WTGSDR30
104400     EJECT                                                        WTGSDR30
104500*                                                                 WTGSDR30
104600***      TABELLE BELEGUNTERDRÜCKUNGEN - Ausnahmen                 WTGSDR30
104700*                                                                 WTGSDR30
104800     SKIP2                                                        WTGSDR30
104900 01  TAB-BUA-S.                                                   WTGSDR30
105000                                                                  WTGSDR30
105100     05  TAB-BUA                 OCCURS           0 TO R-TBUA-MAX WTGSDR30
105200                                 DEPENDING ON     TBUA-ANZ        WTGSDR30
105300                                 INDEXED BY       TBUA-I.         WTGSDR30
105400                                                                  WTGSDR30
105500       10  TBUAGESCHFALL         PIC  X(004)      VALUE  SPACES.  WTGSDR30
105600       10  TBUAOE                PIC  X(040)      VALUE  SPACES.  WTGSDR30
105700       10  TBUADEPOTNR           PIC  9(011)      VALUE  ZERO.    WTGSDR30
105800                                                                  WTGSDR30
105900     SKIP2                                                        WTGSDR30
106000 01  TAB-BUA-H.                                                   WTGSDR30
106100                                                                  WTGSDR30
106200     05  TBUA-ANZ                PIC  9(008)      BINARY SYNC     WTGSDR30
106300                                                  VALUE  ZERO.    WTGSDR30
106400                                                                  WTGSDR30
106500     EJECT                                                        WTGSDR30
106600*                                                                 WTGSDR30
106700***      D A T E I  -  V E R A R B E I T U N G                    WTGSDR30
106800*                                                                 WTGSDR30
106900     SKIP3                                                        WTGSDR30
107000*                                                                 WTGSDR30
107100***      PARAMETERLEISTE DCFILE00  -  DATEI-ZUGRIFFE              WTGSDR30
107200*                                                                 WTGSDR30
107300     SKIP2                                                        WTGSDR30
107400 01  CDFILE00.                                                    WTGSDR30
107500                                                                  WTGSDR30
107600     COPY  CDFILE00.                                              WTGSDR30
107700     EJECT                                                        WTGSDR30
107800*                                                                 WTGSDR30
107900***      VERARBEITUNGS-TABELLE DCFILE00  -  DATEI-ZUGRIFFE        WTGSDR30
108000*                                                                 WTGSDR30
108100     SKIP2                                                        WTGSDR30
108200 01  TAB-FILE-D.                                                  WTGSDR30
108300                                                                  WTGSDR30
108400**** @ITBC-39751 ANF                                              WTGSDR30
108500**** KARTE WIRD EXTRA GEÖFFNET                                    WTGSDR30
108600**** @ITBC-39751 END                                              WTGSDR30
108700     05  PIC  X(021)             VALUE  'AUS01   ,31, ,000,000'.  WTGSDR30
108800     05  PIC  X(021)             VALUE  'AUS02   ,31, ,000,000'.  WTGSDR30
108900     05  PIC  X(021)             VALUE  'AUS03   ,31, ,000,000'.  WTGSDR30
109000     05  PIC  X(021)             VALUE  'AUS04   ,31, ,000,000'.  WTGSDR30
109100*.MC.S @DEM-919/20.09.2018                                        WTGSDR30
109200     05  PIC  X(021)             VALUE  'AUS05   ,31, ,000,000'.  WTGSDR30
109300     05  PIC  X(021)             VALUE  'AUS06   ,31, ,000,000'.  WTGSDR30
109400*.MC.E @DEM-919/20.09.2018                                        WTGSDR30
109500*.MC.S @DEM-919/06.07.2017                                        WTGSDR30
109600**** 05  PIC  X(021)             VALUE  'AUS05   ,31, ,000,000'.  WTGSDR30
109700*.MC.E @DEM-919/06.07.2017                                        WTGSDR30
109800     SKIP2                                                        WTGSDR30
109900**** @ITBC-39751 ANF                                              WTGSDR30
110000**** VARIANTE MIT FILE-FORMAT AUSXX = VB:                         WTGSDR30
110100 01  TAB-FILE-D-VB.                                               WTGSDR30
110200                                                                  WTGSDR30
110300**** KARTE WIRD EXTRA GEÖFFNET                                    WTGSDR30
110400     05  PIC  X(021)             VALUE  'AUS01   ,31,V,000,000'.  WTGSDR30
110500     05  PIC  X(021)             VALUE  'AUS02   ,31,V,000,000'.  WTGSDR30
110600     05  PIC  X(021)             VALUE  'AUS03   ,31,V,000,000'.  WTGSDR30
110700     05  PIC  X(021)             VALUE  'AUS04   ,31,V,000,000'.  WTGSDR30
110800**** @ITBC-39751 END                                              WTGSDR30
110900*.MC.S @DEM-919/20.09.2018                                        WTGSDR30
111000     05  PIC  X(021)             VALUE  'AUS05   ,31,V,000,000'.  WTGSDR30
111100     05  PIC  X(021)             VALUE  'AUS06   ,31,V,000,000'.  WTGSDR30
111200*.MC.E @DEM-919/20.09.2018                                        WTGSDR30
111300     SKIP2                                                        WTGSDR30
111400 01  TAB-FILE-H.                                                  WTGSDR30
111500                                                                  WTGSDR30
111600     05  TAB-FILE-MAX            PIC  9(008)      BINARY          WTGSDR30
111700                                                  VALUE  ZERO.    WTGSDR30
111800 01  TAB-FILE-HEADER.                                             WTGSDR30
111900                                                                  WTGSDR30
112000*.MC.S @DEM-919/06.07.2017                                        WTGSDR30
112100**** 05  TAB-FH                  OCCURS 6 TIMES                   WTGSDR30
112200*.MC.S @DEM-919/20.09.2018                                        WTGSDR30
112300**** 05  TAB-FH                  OCCURS 5 TIMES                   WTGSDR30
112400     05  TAB-FH                  OCCURS 7 TIMES                   WTGSDR30
112500*.MC.E @DEM-919/20.09.2018                                        WTGSDR30
112600*.MC.E @DEM-919/06.07.2017                                        WTGSDR30
112700                                 INDEXED BY TFH-I.                WTGSDR30
112800                                                                  WTGSDR30
112900       10  TAB-FILE-HEAD         PIC  X(001)      VALUE SPACES.   WTGSDR30
113000                                                                  WTGSDR30
113100     EJECT                                                        WTGSDR30
113200*                                                                 WTGSDR30
113300***      STATUS-CODES FÜR PRÜFEN DATEI-/DB2-ZUGRIFFE              WTGSDR30
113400*                                                                 WTGSDR30
113500     SKIP2                                                        WTGSDR30
113600 01  STATUS-CODES.                                                WTGSDR30
113700     SKIP2                                                        WTGSDR30
113800     05  KARTE-STATUS            PIC  X(001)      VALUE '0'.      WTGSDR30
113900       88  KARTE-OKAY            VALUE  '0'.                      WTGSDR30
114000       88  KARTE-EOF             VALUE  '1'.                      WTGSDR30
114100       88  KARTE-NOT             VALUE  '2'.                      WTGSDR30
114200       88  KARTE-DUP             VALUE  '3'.                      WTGSDR30
114300       88  KARTE-NOK             VALUE  '1' THRU '9'.             WTGSDR30
114400     SKIP2                                                        WTGSDR30
114500     05  CURSOR-AUFRUF           PIC  X(001)      VALUE 'F'.      WTGSDR30
114600       88  CURSOR-FIRST          VALUE  'F'.                      WTGSDR30
114700       88  CURSOR-NEXT           VALUE  'N'.                      WTGSDR30
114800       88  CURSOR-END            VALUE  'E'.                      WTGSDR30
114900     SKIP2                                                        WTGSDR30
115000     05  CURSOR-STATUS           PIC  X(001)      VALUE '0'.      WTGSDR30
115100       88  CURSOR-OKAY           VALUE  '0'.                      WTGSDR30
115200       88  CURSOR-EOF            VALUE  '1'.                      WTGSDR30
115300       88  CURSOR-NOK            VALUE  '1' THRU '9'.             WTGSDR30
115400     SKIP2                                                        WTGSDR30
115500     05  CUR-H01-B-STATUS        PIC  X(001)      VALUE '0'.      WTGSDR30
115600       88  CUR-H01-B-OKAY        VALUE  '0'.                      WTGSDR30
115700       88  CUR-H01-B-EOF         VALUE  '1'.                      WTGSDR30
115800       88  CUR-H01-B-NOK         VALUE  '1' THRU '9'.             WTGSDR30
115900     SKIP2                                                        WTGSDR30
116000     05  CUR-H01-O-STATUS        PIC  X(001)      VALUE '0'.      WTGSDR30
116100       88  CUR-H01-O-OKAY        VALUE  '0'.                      WTGSDR30
116200       88  CUR-H01-O-EOF         VALUE  '1'.                      WTGSDR30
116300       88  CUR-H01-O-NOK         VALUE  '1' THRU '9'.             WTGSDR30
116400     SKIP2                                                        WTGSDR30
116500     05  STDA-00-AUFRUF          PIC  X(001)      VALUE 'F'.      WTGSDR30
116600       88  STDA-00-FIRST         VALUE  'F'.                      WTGSDR30
116700       88  STDA-00-NEXT          VALUE  'N'.                      WTGSDR30
116800       88  STDA-00-END           VALUE  'E'.                      WTGSDR30
116900     SKIP2                                                        WTGSDR30
117000     05  STDA-00-STATUS          PIC  X(001)      VALUE '0'.      WTGSDR30
117100       88  STDA-00-OKAY          VALUE  '0'.                      WTGSDR30
117200       88  STDA-00-NOTF          VALUE  '1'.                      WTGSDR30
117300       88  STDA-00-DUPL          VALUE  '2'.                      WTGSDR30
117400       88  STDA-00-NOT-UNIQUE    VALUE  '3'.                      WTGSDR30
117500       88  STDA-00-PARMERR       VALUE  '8'.                      WTGSDR30
117600       88  STDA-00-ABEND         VALUE  '9'.                      WTGSDR30
117700       88  STDA-00-NOK           VALUE  '1' THRU '9'.             WTGSDR30
117800     SKIP2                                                        WTGSDR30
117900     05  STDA-01-AUFRUF          PIC  X(001)      VALUE 'F'.      WTGSDR30
118000       88  STDA-01-FIRST         VALUE  'F'.                      WTGSDR30
118100       88  STDA-01-NEXT          VALUE  'N'.                      WTGSDR30
118200       88  STDA-01-END           VALUE  'E'.                      WTGSDR30
118300     SKIP2                                                        WTGSDR30
118400     05  STDA-01-STATUS          PIC  X(001)      VALUE '0'.      WTGSDR30
118500       88  STDA-01-OKAY          VALUE  '0'.                      WTGSDR30
118600       88  STDA-01-NOTF          VALUE  '1'.                      WTGSDR30
118700       88  STDA-01-DUPL          VALUE  '2'.                      WTGSDR30
118800       88  STDA-01-NOT-UNIQUE    VALUE  '3'.                      WTGSDR30
118900       88  STDA-01-PARMERR       VALUE  '8'.                      WTGSDR30
119000       88  STDA-01-ABEND         VALUE  '9'.                      WTGSDR30
119100       88  STDA-01-NOK           VALUE  '1' THRU '9'.             WTGSDR30
119200     EJECT                                                        WTGSDR30
119300*                                                                 WTGSDR30
119400***      S T R U K T U R  -  B E S C H R E I B U N G              WTGSDR30
119500*                                                                 WTGSDR30
119600     SKIP3                                                        WTGSDR30
119700*                                                                 WTGSDR30
119800***      KARTE  -  STEUERKARTE                                    WTGSDR30
119900*                                                                 WTGSDR30
120000     SKIP2                                                        WTGSDR30
120100 01  K01-STPROT                  PIC  X(022)                      WTGSDR30
120200         VALUE  'STEUERKARTENPROTOKOLL:'.                         WTGSDR30
120300                                                                  WTGSDR30
120400 01  K01-TEXT                    PIC  X(045).                     WTGSDR30
120500     88  K01-EXIST               VALUE  SPACES.                   WTGSDR30
120600     88  K01-NOT-EXIST                                            WTGSDR30
120700         VALUE  'ABEND: KEINE STEUERKARTE EINGELESEN'.            WTGSDR30
120800     88  K01-DUPLICATE                                            WTGSDR30
120900         VALUE  'ABEND: ZU VIELE STEUERKARTEN EINGELESEN'.        WTGSDR30
121000                                                                  WTGSDR30
121100 01  K01-PRUE                    PIC  X(001).                     WTGSDR30
121200     88  K01-PRUE-OKAY           VALUE  '0'.                      WTGSDR30
121300     88  K01-PRUE-ERR            VALUE  '9'.                      WTGSDR30
121400     SKIP3                                                        WTGSDR30
121500*                       *  STEUERKARTE                            WTGSDR30
121600 01  KBER01.                                                      WTGSDR30
121700     05  K01                     PIC  X(080).                     WTGSDR30
121800     05  FILLER            REDEFINES  K01.                        WTGSDR30
121900                                                                  WTGSDR30
122000*                       *  PROGRAMMIDENTIFIKATION                 WTGSDR30
122100       10  K01PROG               PIC  X(008).                     WTGSDR30
122200       10  FILLER                PIC  X(001).                     WTGSDR30
122300                                                                  WTGSDR30
122400*                       *  REPORT-ID                              WTGSDR30
122500       10  K01RPID               PIC  X(026).                     WTGSDR30
122600         88  K01BATCH          VALUE  SPACES.                     WTGSDR30
122700                                                                  WTGSDR30
122800       10  FILLER                PIC  X(001).                     WTGSDR30
122900                                                                  WTGSDR30
123000*                       *  ÜBERGEORDNETER BELEGTYP                WTGSDR30
123100       10  K01UGB                PIC  X(004).                     WTGSDR30
123200         88  K01UGB-LEER       VALUE  SPACES.                     WTGSDR30
123300                                                                  WTGSDR30
123400       10  FILLER                PIC  X(001).                     WTGSDR30
123500*                       *  VERARBEITUNGSKENNZEICHEN               WTGSDR30
123600       10  K01VAKZ               PIC  X(001).                     WTGSDR30
123700       10  FILLER                PIC  X(001).                     WTGSDR30
123800*                       *  DRUCKER                                WTGSDR30
123900       10  K01DRUCKER            PIC  X(015).                     WTGSDR30
124000       10  FILLER                PIC  X(001).                     WTGSDR30
124100**** @ITBC-39751 ANF                                              WTGSDR30
124200*                       *  FILE-FORMAT: V (VB), BLANK (FB)        WTGSDR30
124300       10  K01FILEFMT            PIC  X(001).                     WTGSDR30
124400**** @ITBC-39751 END                                              WTGSDR30
124500       10  FILLER                PIC  X(020).                     WTGSDR30
124600     EJECT                                                        WTGSDR30
124700*                                                                 WTGSDR30
124800***      AUS01..AUS05 - ZWISCHENBESTÄNDE (AUTOM, MAN, FAX, PDF)   WTGSDR30
124900*                                                                 WTGSDR30
125000     SKIP2                                                        WTGSDR30
125100 01  ABER0X.                                                      WTGSDR30
125200                                                                  WTGSDR30
125300     COPY  CWGSDR10.                                              WTGSDR30
125400     EJECT                                                        WTGSDR30
125500                                                                  WTGSDR30
125600*                                                                 WTGSDR30
125700***      AUS01..AUS05 - PAPYRUS-DRUCKDATEN (ALLE FILES)           WTGSDR30
125800*                                                                 WTGSDR30
125900     SKIP2                                                        WTGSDR30
126000 01  ABERXX.                                                      WTGSDR30
126100                                                                  WTGSDR30
126200     COPY  CWGSDR15.                                              WTGSDR30
126300     EJECT                                                        WTGSDR30
126400*                                                                 WTGSDR30
126500***      ===  DB2  ===                                            WTGSDR30
126600*                                                                 WTGSDR30
126700     SKIP2                                                        WTGSDR30
126800*                                                                 WTGSDR30
126900***      REPORTSPEZIFISCHE DATEN                                  WTGSDR30
127000*                                                                 WTGSDR30
127100     SKIP2                                                        WTGSDR30
127200     EXEC SQL                                                     WTGSDR30
127300       INCLUDE  WGP4INFO                                          WTGSDR30
127400     END-EXEC.                                                    WTGSDR30
127500     EJECT                                                        WTGSDR30
127600*                                                                 WTGSDR30
127700***      REPORTADRESSEN                                           WTGSDR30
127800*                                                                 WTGSDR30
127900     SKIP2                                                        WTGSDR30
128000     EXEC SQL                                                     WTGSDR30
128100       INCLUDE  WGP4RADR                                          WTGSDR30
128200     END-EXEC.                                                    WTGSDR30
128300     EJECT                                                        WTGSDR30
128400*                                                                 WTGSDR30
128500***      ZWISCHENDATEN                                            WTGSDR30
128600*                                                                 WTGSDR30
128700     SKIP2                                                        WTGSDR30
128800     EXEC SQL                                                     WTGSDR30
128900       INCLUDE  WGP4NDAT                                          WTGSDR30
129000     END-EXEC.                                                    WTGSDR30
129100     EJECT                                                        WTGSDR30
129200*                                                                 WTGSDR30
129300***      BLOCKWECHSEL-SCHLÜSSEL                                   WTGSDR30
129400*                                                                 WTGSDR30
129500     SKIP2                                                        WTGSDR30
129600     EXEC SQL                                                     WTGSDR30
129700       INCLUDE  WGP4BLWE                                          WTGSDR30
129800     END-EXEC.                                                    WTGSDR30
129900     EJECT                                                        WTGSDR30
130000*                                                                 WTGSDR30
130100***      DATEN FÜR BELEGUNTERDRÜCKUNG                             WTGSDR30
130200*                                                                 WTGSDR30
130300     SKIP2                                                        WTGSDR30
130400     EXEC SQL                                                     WTGSDR30
130500       INCLUDE  WGP4BEUN                                          WTGSDR30
130600     END-EXEC.                                                    WTGSDR30
130700     EJECT                                                        WTGSDR30
130800*                                                                 WTGSDR30
130900***      DB2-Tabelle DEPOT                                        WTGSDR30
131000*                                                                 WTGSDR30
131100     SKIP2                                                        WTGSDR30
131200     EXEC SQL                                                     WTGSDR30
131300       INCLUDE  WG4DEPOT                                          WTGSDR30
131400     END-EXEC.                                                    WTGSDR30
131500     EJECT                                                        WTGSDR30
131600*                                                                 WTGSDR30
131700***    DB2-Tabelle Zusatzvereinbarungen                           WTGSDR30
131800*                                                                 WTGSDR30
131900     SKIP2                                                        WTGSDR30
132000     EXEC SQL                                                     WTGSDR30
132100       INCLUDE  WG4ZUSVB                                          WTGSDR30
132200     END-EXEC.                                                    WTGSDR30
132300     EJECT                                                        WTGSDR30
132400*                                                                 WTGSDR30
132500***      DRUCKER-USER                                             WTGSDR30
132600*                                                                 WTGSDR30
132700     SKIP2                                                        WTGSDR30
132800     EXEC SQL                                                     WTGSDR30
132900       INCLUDE  WGP4DRUS                                          WTGSDR30
133000     END-EXEC.                                                    WTGSDR30
133100     EJECT                                                        WTGSDR30
133200*                                                                 WTGSDR30
133300***      STEUERUNGSTABELLE                                        WTGSDR30
133400*                                                                 WTGSDR30
133500     SKIP2                                                        WTGSDR30
133600     EXEC SQL                                                     WTGSDR30
133700       INCLUDE  WGM4STDA                                          WTGSDR30
133800     END-EXEC.                                                    WTGSDR30
133900     EJECT                                                        WTGSDR30
134000*                                                                 WTGSDR30
134100***      Datenpool - Kunden                                       WTGSDR30
134200*                                                                 WTGSDR30
134300     SKIP2                                                        WTGSDR30
134400     EXEC SQL                                                     WTGSDR30
134500       INCLUDE  WGD4AKUN                                          WTGSDR30
134600     END-EXEC.                                                    WTGSDR30
134700     EJECT                                                        WTGSDR30
134800*                                                                 WTGSDR30
134900***      Datenpool - Kunden <-> Depots                            WTGSDR30
135000*                                                                 WTGSDR30
135100     SKIP2                                                        WTGSDR30
135200     EXEC SQL                                                     WTGSDR30
135300       INCLUDE  WGD4AKDP                                          WTGSDR30
135400     END-EXEC.                                                    WTGSDR30
135500     EJECT                                                        WTGSDR30
135600*.MC.S @DEM-919/20.09.2018                                        WTGSDR30
135700*                                                                 WTGSDR30
135800***      TABLE OF PARAMETERIZED TEXTBLOCKS                        WTGSDR30
135900*                                                                 WTGSDR30
136000     SKIP2                                                        WTGSDR30
136100     EXEC SQL                                                     WTGSDR30
136200       INCLUDE  WGP4PARM                                          WTGSDR30
136300     END-EXEC.                                                    WTGSDR30
136400     EJECT                                                        WTGSDR30
136500*.MC.E @DEM-919/20.09.2018                                        WTGSDR30
136600*                                                                 WTGSDR30
136700***      E X T E R N E   D A T E N                                WTGSDR30
136800*                                                                 WTGSDR30
136900     SKIP3                                                        WTGSDR30
137000**** ************************************************************ WTGSDR30
137100****                                                              WTGSDR30
137200***      DB2-ROUTINEN                                             WTGSDR30
137300****                                                              WTGSDR30
137400**** ************************************************************ WTGSDR30
137500     SKIP2                                                        WTGSDR30
137600*                                                                 WTGSDR30
137700***      DEFINIEREN HAUPT-VA-CURSOR BATCH                         WTGSDR30
137800*                                                                 WTGSDR30
137900     SKIP2                                                        WTGSDR30
138000     EXEC SQL                                                     WTGSDR30
138100       DECLARE       CUR-H01-B                                    WTGSDR30
138200         CURSOR FOR                                               WTGSDR30
138300           SELECT    A.REPORT_ID                                  WTGSDR30
138400                    ,A.BELEGTYP                                   WTGSDR30
138500                    ,A.UEBERGEORDNETERBEL                         WTGSDR30
138600                    ,A.MAND_ID                                    WTGSDR30
138700                    ,A.BELEGBERICHT                               WTGSDR30
138800                    ,A.KUERZEL                                    WTGSDR30
138900                    ,B.ADRESSE1                                   WTGSDR30
139000                    ,B.ADRESSE2                                   WTGSDR30
139100                    ,B.ADRESSE3                                   WTGSDR30
139200                    ,B.ADRESSE4                                   WTGSDR30
139300                    ,B.ADRESSE5                                   WTGSDR30
139400                    ,B.ADRESSE6                                   WTGSDR30
139500                    ,B.SPRACHE                                    WTGSDR30
139600                    ,C.REIHENFOLGE                                WTGSDR30
139700                    ,C.STRUKTURNUMMER                             WTGSDR30
139800                    ,C.DETAILDAT                                  WTGSDR30
139900                    ,D.BLWESCHL_DNR_I                             WTGSDR30
140000                    ,D.BLWESCHL_DNR                               WTGSDR30
140100                    ,D.BLWESCHL_ORGC                              WTGSDR30
140200                                                                  WTGSDR30
140300           FROM      WGP4INFO A                                   WTGSDR30
140400                    ,WGP4RADR B                                   WTGSDR30
140500                    ,WGP4NDAT C                                   WTGSDR30
140600                    ,WGP4BLWE D                                   WTGSDR30
140700                                                                  WTGSDR30
140800           WHERE     A.DRUCKVARIANTE         =  'S'               WTGSDR30
140900           AND       A.VARB_KZ              IN ('0', '1')         WTGSDR30
141000           AND       A.UEBERGEORDNETERBEL LIKE  :HF-UGB           WTGSDR30
141100           AND       A.REPORT_ID             = B.REPORT_ID        WTGSDR30
141200           AND       A.REPORT_ID             = C.REPORT_ID        WTGSDR30
141300           AND       A.REPORT_ID             = D.REPORT_ID        WTGSDR30
141400*.MC.S @DEM-919/06.07.2017                                        WTGSDR30
141500           AND       A.MAND_ID               =  :HF-SYSIN-MAND-ID WTGSDR30
141600*.MC.E @DEM-919/06.07.2017                                        WTGSDR30
141700                                                                  WTGSDR30
141800           ORDER BY  A.BELEGTYP                                   WTGSDR30
141900                    ,A.REPORT_ID                                  WTGSDR30
142000*.MC.S @DEM-919/20.09.2018                                        WTGSDR30
142100                    ,C.REIHENFOLGE                                WTGSDR30
142200*.MC.E @DEM-919/20.09.2018                                        WTGSDR30
142300     END-EXEC.                                                    WTGSDR30
142400                                                                  WTGSDR30
142500**** FALLS IN DER RADR >1 SATZ ZUR REPORT-ID IST:                 WTGSDR30
142600**** BEDINGUNG ERGÄNZEN:                                          WTGSDR30
142700*+++       AND       B.ORIGINAL      =   '1'                      WTGSDR30
142800**** ********************************************                 WTGSDR30
142900                                                                  WTGSDR30
143000     EJECT                                                        WTGSDR30
143100*                                                                 WTGSDR30
143200***      DEFINIEREN HAUPT-VA-CURSOR ONLINE                        WTGSDR30
143300*                                                                 WTGSDR30
143400     SKIP2                                                        WTGSDR30
143500     EXEC SQL                                                     WTGSDR30
143600       DECLARE       CUR-H01-O                                    WTGSDR30
143700         CURSOR FOR                                               WTGSDR30
143800           SELECT    A.REPORT_ID                                  WTGSDR30
143900                    ,A.BELEGTYP                                   WTGSDR30
144000                    ,A.UEBERGEORDNETERBEL                         WTGSDR30
144100                    ,A.MAND_ID                                    WTGSDR30
144200                    ,A.BELEGBERICHT                               WTGSDR30
144300                    ,A.KUERZEL                                    WTGSDR30
144400                    ,B.ADRESSE1                                   WTGSDR30
144500                    ,B.ADRESSE2                                   WTGSDR30
144600                    ,B.ADRESSE3                                   WTGSDR30
144700                    ,B.ADRESSE4                                   WTGSDR30
144800                    ,B.ADRESSE5                                   WTGSDR30
144900                    ,B.ADRESSE6                                   WTGSDR30
145000                    ,B.SPRACHE                                    WTGSDR30
145100                    ,C.REIHENFOLGE                                WTGSDR30
145200                    ,C.STRUKTURNUMMER                             WTGSDR30
145300                    ,C.DETAILDAT                                  WTGSDR30
145400                    ,D.BLWESCHL_DNR_I                             WTGSDR30
145500                    ,D.BLWESCHL_DNR                               WTGSDR30
145600                    ,D.BLWESCHL_ORGC                              WTGSDR30
145700                                                                  WTGSDR30
145800           FROM      WGP4INFO A                                   WTGSDR30
145900                    ,WGP4RADR B                                   WTGSDR30
146000                    ,WGP4NDAT C                                   WTGSDR30
146100                    ,WGP4BLWE D                                   WTGSDR30
146200                                                                  WTGSDR30
146300           WHERE     A.REPORT_ID     =   :K01RPID                 WTGSDR30
146400           AND       A.DRUCKVARIANTE =   'S'                      WTGSDR30
146500           AND       A.VARB_KZ       IN ('0', '1')                WTGSDR30
146600           AND       A.REPORT_ID     =    B.REPORT_ID             WTGSDR30
146700           AND       A.REPORT_ID     =    C.REPORT_ID             WTGSDR30
146800           AND       A.REPORT_ID     =    D.REPORT_ID             WTGSDR30
146900*.MC.S @DEM-919/20.09.2018                                        WTGSDR30
147000           ORDER BY  C.REIHENFOLGE                                WTGSDR30
147100*.MC.E @DEM-919/20.09.2018                                        WTGSDR30
147200     END-EXEC.                                                    WTGSDR30
147300                                                                  WTGSDR30
147400**** FALLS IN DER RADR >1 SATZ ZUR REPORT-ID IST:                 WTGSDR30
147500**** BEDINGUNG ERGÄNZEN:                                          WTGSDR30
147600*+++       AND       B.ORIGINAL      =   '1'                      WTGSDR30
147700**** ********************************************                 WTGSDR30
147800     EJECT                                                        WTGSDR30
147900*                                                                 WTGSDR30
148000***      DEFINIEREN CURSOR BELEGUNTERDRÜCKUNGEN                   WTGSDR30
148100*                                                                 WTGSDR30
148200     SKIP2                                                        WTGSDR30
148300     EXEC SQL                                                     WTGSDR30
148400       DECLARE       CUR-BEUN                                     WTGSDR30
148500         CURSOR FOR                                               WTGSDR30
148600                                                                  WTGSDR30
148700           SELECT   STDA_KEY                                      WTGSDR30
148800                   ,STDA_ANAME                                    WTGSDR30
148900                   ,STDA_VALUE                                    WTGSDR30
149000           FROM     WGM4STDA                                      WTGSDR30
149100           WHERE    STDA_TNAME   =  'BELEGUNTERDR'                WTGSDR30
149200           ORDER BY STDA_KEY                                      WTGSDR30
149300                   ,STDA_REIHENFOLGE                              WTGSDR30
149400                                                                  WTGSDR30
149500           WITH UR                                                WTGSDR30
149600     END-EXEC.                                                    WTGSDR30
149700     EJECT                                                        WTGSDR30
149800*                                                                 WTGSDR30
149900***      DEFINIEREN CURSOR BELEGUNTERDRÜCKUNGEN - AUSNAHMEN       WTGSDR30
150000*                                                                 WTGSDR30
150100     SKIP2                                                        WTGSDR30
150200     EXEC SQL                                                     WTGSDR30
150300       DECLARE       CUR-BEUN-AUSN                                WTGSDR30
150400         CURSOR FOR                                               WTGSDR30
150500                                                                  WTGSDR30
150600           SELECT  A.STDA_VALUE                                   WTGSDR30
150700                  ,B.STDA_VALUE                                   WTGSDR30
150800                  ,C.STDA_VALUE                                   WTGSDR30
150900                  ,D.STDA_VALUE                                   WTGSDR30
151000                  ,E.STDA_VALUE                                   WTGSDR30
151100           FROM    WGM4STDA A                                     WTGSDR30
151200                  ,WGM4STDA B                                     WTGSDR30
151300                  ,WGM4STDA C                                     WTGSDR30
151400                  ,WGM4STDA D                                     WTGSDR30
151500                  ,WGM4STDA E                                     WTGSDR30
151600           WHERE  A.STDA_KEY     =   B.STDA_KEY                   WTGSDR30
151700           AND    A.STDA_KEY     =   C.STDA_KEY                   WTGSDR30
151800           AND    A.STDA_KEY     =   D.STDA_KEY                   WTGSDR30
151900           AND    A.STDA_KEY     =   E.STDA_KEY                   WTGSDR30
152000           AND    A.STDA_TNAME   =  'BELEGUNTERDR_AUSN'           WTGSDR30
152100           AND    A.STDA_TNAME   =   B.STDA_TNAME                 WTGSDR30
152200           AND    A.STDA_TNAME   =   C.STDA_TNAME                 WTGSDR30
152300           AND    A.STDA_TNAME   =   D.STDA_TNAME                 WTGSDR30
152400           AND    A.STDA_TNAME   =   E.STDA_TNAME                 WTGSDR30
152500           AND    A.STDA_ANAME   =  'GESCHAEFTSFALL'              WTGSDR30
152600           AND    B.STDA_ANAME   =  'OE'                          WTGSDR30
152700           AND    C.STDA_ANAME   =  'DEPOTNUMMER'                 WTGSDR30
152800           AND    D.STDA_ANAME   =  'GILT_VON'                    WTGSDR30
152900           AND    E.STDA_ANAME   =  'GILT_BIS'                    WTGSDR30
153000*              VON-DATUM + BIS-DATUM                              WTGSDR30
153100           AND  ((D.STDA_VALUE   <= :HF-DT-TS-DATUM               WTGSDR30
153200           AND    E.STDA_VALUE   >= :HF-DT-TS-DATUM)              WTGSDR30
153300*              NUR VON-DATUM                                      WTGSDR30
153400           OR    (D.STDA_VALUE   <= :HF-DT-TS-DATUM               WTGSDR30
153500           AND    E.STDA_VALUE   =  '')                           WTGSDR30
153600*              NUR BIS-DATUM                                      WTGSDR30
153700           OR    (D.STDA_VALUE   =  ''                            WTGSDR30
153800           AND    E.STDA_VALUE   >= :HF-DT-TS-DATUM)              WTGSDR30
153900*              KEIN DATUM                                         WTGSDR30
154000           OR    (D.STDA_VALUE   =  ''                            WTGSDR30
154100           AND    E.STDA_VALUE   =  ''))                          WTGSDR30
154200     END-EXEC.                                                    WTGSDR30
154300     EJECT                                                        WTGSDR30
154400*.MC.S @DEM-919/20.09.2018                                        WTGSDR30
154500*                                                                 WTGSDR30
154600***      DEFINE CURSOR FOR PARAMETERIZED TEXTBLOCKS               WTGSDR30
154700*                                                                 WTGSDR30
154800     SKIP2                                                        WTGSDR30
154900     EXEC SQL                                                     WTGSDR30
155000       DECLARE      CUR-PARM                                      WTGSDR30
155100         CURSOR FOR                                               WTGSDR30
155200                                                                  WTGSDR30
155300           SELECT   PARM_TEXTBLOCK_ID                             WTGSDR30
155400                   ,PARM_TEXTBLOCK                                WTGSDR30
155500           FROM     WGP1PARM                                      WTGSDR30
155600           WHERE    PARM_INSTITUT      =  :PARM-INSTITUT          WTGSDR30
155700             AND    PARM_GESHAEFTSFALL =  :PARM-GESHAEFTSFALL     WTGSDR30
155800             AND    PARM_DATUM_BIS     =  :KC-DATUM-MAX           WTGSDR30
155900                                                                  WTGSDR30
156000           WITH UR                                                WTGSDR30
156100     END-EXEC.                                                    WTGSDR30
156200     EJECT                                                        WTGSDR30
156300*.MC.E @DEM-919/20.09.2018                                        WTGSDR30
156400 LINKAGE SECTION.                                                 WTGSDR30
156500     SKIP3                                                        WTGSDR30
156600*                                                                 WTGSDR30
156700***      D C F I L E 0 0  -  B E S C H R E I B U N G              WTGSDR30
156800*                                                                 WTGSDR30
156900     SKIP2                                                        WTGSDR30
157000 01  TAB-FILE-S.                                                  WTGSDR30
157100                                                                  WTGSDR30
157200     05  TAB-FILE                OCCURS           1 TO 50         WTGSDR30
157300                                 DEPENDING ON     TAB-FILE-MAX    WTGSDR30
157400                                 INDEXED BY       TFI-I.          WTGSDR30
157500       10  TFI-DDN               PIC  X(008).                     WTGSDR30
157600       10  FILLER                PIC  X(001).                     WTGSDR30
157700       10  TFI-FUNK              PIC  X(001).                     WTGSDR30
157800       10  TFI-SUBF              PIC  X(001).                     WTGSDR30
157900       10  FILLER                PIC  X(001).                     WTGSDR30
158000       10  TFI-SUBFO             PIC  X(001).                     WTGSDR30
158100       10  FILLER                PIC  X(001).                     WTGSDR30
158200       10  TFI-KEYP              PIC  9(003).                     WTGSDR30
158300       10  FILLER                PIC  X(001).                     WTGSDR30
158400       10  TFI-KEYL              PIC  9(003).                     WTGSDR30
158500     EJECT                                                        WTGSDR30
158600*                                                                 WTGSDR30
158700***      D R U C K  -  B E S C H R E I B U N G                    WTGSDR30
158800*                                                                 WTGSDR30
158900     SKIP3                                                        WTGSDR30
159000 REPORT SECTION.                                                  WTGSDR30
159100     SKIP3                                                        WTGSDR30
159200 RD  RD-DRUCK1                                                    WTGSDR30
159300     LINE  LIMIT     132                                          WTGSDR30
159400     HEADING         001                                          WTGSDR30
159500     FIRST DETAIL    006                                          WTGSDR30
159600     LAST  DETAIL    060                                          WTGSDR30
159700     FOOTING         062                                          WTGSDR30
159800     PAGE  LIMIT     070                                          WTGSDR30
159900     CONTROL         REPORT                                       WTGSDR30
160000     OVERFLOW        REPLACE BY ALL '?'                           WTGSDR30
160100     SUM OVERFLOW    REPLACE BY ALL '?'.                          WTGSDR30
160200     SKIP3                                                        WTGSDR30
160300     SKIP3                                                        WTGSDR30
160400     SKIP3                                                        WTGSDR30
160500*                       *  L I S T E N K O P F                    WTGSDR30
160600 01  D01L1     TYPE  PAGE HEADING.                                WTGSDR30
160700     SKIP3                                                        WTGSDR30
160800     05 LINE   001.                                               WTGSDR30
160900     10 COL    001   VALUE  'GEOS-NETTODATEN-DRUCK -'.            WTGSDR30
161000     10 COL   +002   VALUE  'FEHLERLISTE'.                        WTGSDR30
161100     10 COL   +002   VALUE  'VOM'.                                WTGSDR30
161200     10 COL   +002   PIC     X(010)     SOURCE  DT-DATUM-I.       WTGSDR30
161300     10 COL    110   PIC     X(008)     SOURCE  PROGNAME.         WTGSDR30
161400     10 COL    120   VALUE  'SEITE'.                              WTGSDR30
161500     10 COL    126   PIC     Z(004)9    SOURCE  PAGE-COUNTER      WTGSDR30
161600                                                OF RD-DRUCK1.     WTGSDR30
161700       SKIP3                                                      WTGSDR30
161800     05 LINE  +002.                                               WTGSDR30
161900     10 COL    008   VALUE  'REPORT-ID'.                          WTGSDR30
162000     10 COL    030   VALUE  'BELEGTYP'.                           WTGSDR30
162100     10 COL    040   VALUE  'VERSANDART'.                         WTGSDR30
162200     10 COL    052   VALUE  'KOMMENTAR'.                          WTGSDR30
162300       SKIP3                                                      WTGSDR30
162400       SKIP3                                                      WTGSDR30
162500       SKIP3                                                      WTGSDR30
162600*                       *  D A T E N Z E I L E                    WTGSDR30
162700 01  D01Z1     TYPE  DETAIL.                                      WTGSDR30
162800       SKIP3                                                      WTGSDR30
162900     05 LINE  +001.                                               WTGSDR30
163000     10 COL    001   PIC     X(026)     SOURCE  DR-RPID.          WTGSDR30
163100     10 COL    032   PIC     X(004)     SOURCE  DR-BETY.          WTGSDR30
163200     10 COL    044   PIC     X(002)     SOURCE  DR-VERS.          WTGSDR30
163300     10 COL    052   PIC     X(079)     SOURCE  DR-TEXT.          WTGSDR30
163400       SKIP3                                                      WTGSDR30
163500       SKIP3                                                      WTGSDR30
163600       SKIP3                                                      WTGSDR30
163700*                       *  R E P O R T E N D E                    WTGSDR30
163800 01  D01E1     TYPE  REPORT FOOTING.                              WTGSDR30
163900       SKIP3                                                      WTGSDR30
164000     05 LINE  +002.                                               WTGSDR30
164100     10 COL    110   PIC     X(008)     SOURCE  PROGNAME.         WTGSDR30
164200     10 COL    118   VALUE  ' - ENDE'.                            WTGSDR30
164300     EJECT                                                        WTGSDR30
164400*                                                                 WTGSDR30
164500***      P  R  O  Z  E  D  U  R  T  E  I  L                       WTGSDR30
164600*                                                                 WTGSDR30
164700     SKIP3                                                        WTGSDR30
164800 PROCEDURE DIVISION                                               WTGSDR30
164900     .                                                            WTGSDR30
165000     SKIP3                                                        WTGSDR30
165100     EJECT                                                        WTGSDR30
165200*                                                                 WTGSDR30
165300***      H A U P T P R O G R A M M                                WTGSDR30
165400*                                                                 WTGSDR30
165500     SKIP2                                                        WTGSDR30
165600 HAUPTPROGRAMM                                                    WTGSDR30
165700     SECTION.                                                     WTGSDR30
165800                                                                  WTGSDR30
165900     PERFORM  VORLAUF                                             WTGSDR30
166000                                                                  WTGSDR30
166100     PERFORM  VERARBEITUNG                                        WTGSDR30
166200                                                                  WTGSDR30
166300     PERFORM  SCHLUSSROUTINE                                      WTGSDR30
166400     MOVE     ZEROES                TO     RETURN-CODE            WTGSDR30
166500     STOP     RUN.                                                WTGSDR30
166600     EJECT                                                        WTGSDR30
166700*                                                                 WTGSDR30
166800***      U N T E R P R O G R A M M E                              WTGSDR30
166900*                                                                 WTGSDR30
167000     SKIP3                                                        WTGSDR30
167100*                                                                 WTGSDR30
167200***      V O R L A U F                                            WTGSDR30
167300*                                                                 WTGSDR30
167400     SKIP2                                                        WTGSDR30
167500 VORLAUF                                                          WTGSDR30
167600     SECTION.                                                     WTGSDR30
167700                                                                  WTGSDR30
167800     PERFORM    FIXDATEN-INITIALISIEREN                           WTGSDR30
167900     SET        ENV-BATCH           TO     TRUE                   WTGSDR30
168000                                                                  WTGSDR30
168100     MOVE       KC-DCDATI00         TO     PROGRAMM               WTGSDR30
168200     CALL       PROGRAMM            USING  CDDATI00               WTGSDR30
168300                                                                  WTGSDR30
168400**** @ITBC-39751 ANF                                              WTGSDR30
168500**** KARTE WIRD SEPARAT GEÖFFNET:                                 WTGSDR30
168600     PERFORM    OPEN-KARTE                                        WTGSDR30
168700     PERFORM    STEUERKARTE-VERARBEITEN                           WTGSDR30
168800                                                                  WTGSDR30
168900**** JE NACH EINTRAG IN KARTE: AUSGABE MIT FB/VB ÖFFNEN:          WTGSDR30
169000**** @ITBC-39751 END                                              WTGSDR30
169100     PERFORM    OPEN-DCFILE00                                     WTGSDR30
169200                                                                  WTGSDR30
169300     INITIALIZE ABERXX                                            WTGSDR30
169400                                                                  WTGSDR30
169500     MOVE       KC-DRUCK1           TO     DATASET                WTGSDR30
169600     OPEN       OUTPUT  DRUCK1                                    WTGSDR30
169700     INITIATE   RD-DRUCK1                                         WTGSDR30
169800     PERFORM    MERRDRUK                                          WTGSDR30
169900                                                                  WTGSDR30
170000     INITIALIZE CWGSST00                                          WTGSDR30
170100     MOVE       DT-JHJJMMTT         TO     SST00-DFDAT            WTGSDR30
170200     MOVE       PROGNAME            TO     SST00-USER             WTGSDR30
170300                                                                  WTGSDR30
170400     PERFORM    AUFBAUEN-VERSANDARTEN-TAB                         WTGSDR30
170500                                                                  WTGSDR30
170600     MOVE       DT-TS-DATUM         TO     HF-DT-TS-DATUM         WTGSDR30
170700                                                                  WTGSDR30
170800     IF         K01BATCH                                          WTGSDR30
170900     THEN                                                         WTGSDR30
171000*.MC.S @DEM-919/06.07.2017                                        WTGSDR30
171100       ACCEPT   HF-SYSIN-MAND-ID  FROM     SYSIN                  WTGSDR30
171200       MOVE     SPACES              TO     MERRUEB                WTGSDR30
171300       STRING  'SYSIN-PARAMETER='                                 WTGSDR30
171400               '<', HF-SYSIN-MAND-ID, '>'                         WTGSDR30
171500                DELIMITED           BY     SIZE                   WTGSDR30
171600          INTO  MERRUEB                                           WTGSDR30
171700       PERFORM  MERRINFO                                          WTGSDR30
171800*.MC.E @DEM-919/06.07.2017                                        WTGSDR30
171900       PERFORM  AUFBAUEN-BEUN-TAB                                 WTGSDR30
172000       PERFORM  AUFBAUEN-BEUN-AUSN-TAB                            WTGSDR30
172100     END-IF                                                       WTGSDR30
172200*.MC.S @DEM-919/06.07.2017                                        WTGSDR30
172300     SET        SW-WRITE-AUS01-N    TO     TRUE                   WTGSDR30
172400     SET        SW-WRITE-AUS02-N    TO     TRUE                   WTGSDR30
172500     SET        SW-WRITE-AUS03-N    TO     TRUE                   WTGSDR30
172600     SET        SW-WRITE-AUS04-N    TO     TRUE                   WTGSDR30
172700*.MC.E @DEM-919/06.07.2017                                        WTGSDR30
172800*.MC.S @DEM-919/20.09.2018                                        WTGSDR30
172900     SET        SW-WRITE-AUS05-N    TO     TRUE                   WTGSDR30
173000     SET        SW-WRITE-AUS06-N    TO     TRUE                   WTGSDR30
173100*.MC.E @DEM-919/20.09.2018                                        WTGSDR30
173200                                                                  WTGSDR30
173300     INITIALIZE HF-COLD-SATZ                                      WTGSDR30
173400     MOVE       HF-COLD-SATZ        TO     HF-COLD-SATZ-INI       WTGSDR30
173500                                                                  WTGSDR30
173600                                                                  WTGSDR30
173700     .                                                            WTGSDR30
173800                                                                  WTGSDR30
173900 VORLAUF-END.                                                     WTGSDR30
174000     EXIT.                                                        WTGSDR30
174100     EJECT                                                        WTGSDR30
174200*                                                                 WTGSDR30
174300***      HAUPT-VERARBEITUNG: CURSOR LESEN & AUSWERTEN             WTGSDR30
174400*                                                                 WTGSDR30
174500     SKIP2                                                        WTGSDR30
174600 VERARBEITUNG                                                     WTGSDR30
174700     SECTION.                                                     WTGSDR30
174800                                                                  WTGSDR30
174900     MOVE         SPACES        TO  HF-RPID-ALT                   WTGSDR30
175000                                                                  WTGSDR30
175100     SET          CURSOR-FIRST  TO  TRUE                          WTGSDR30
175200     PERFORM      READNEXT-CURSOR                                 WTGSDR30
175300                                                                  WTGSDR30
175400     IF           NOT K01BATCH                                    WTGSDR30
175500     THEN                                                         WTGSDR30
175600       EVALUATE   TRUE                                            WTGSDR30
175700       WHEN       CURSOR-NOK    PERFORM  ERR-NODATA               WTGSDR30
175800       WHEN       OTHER         PERFORM  DAZULESEN-DRUCKER        WTGSDR30
175900       END-EVALUATE                                               WTGSDR30
176000     END-IF                                                       WTGSDR30
176100                                                                  WTGSDR30
176200     PERFORM      WITH TEST     BEFORE                            WTGSDR30
176300     UNTIL        CURSOR-NOK                                      WTGSDR30
176400                                                                  WTGSDR30
176500       PERFORM    GRUWE-UGB                                       WTGSDR30
176600       PERFORM    GRUWE-REPORT-ID                                 WTGSDR30
176700                                                                  WTGSDR30
176800       IF         VTAB-OKAY                                       WTGSDR30
176900       THEN                                                       WTGSDR30
177000         PERFORM  AUSGEBEN-CURSOR-DATEN                           WTGSDR30
177100       END-IF                                                     WTGSDR30
177200                                                                  WTGSDR30
177300       PERFORM    READNEXT-CURSOR                                 WTGSDR30
177400                                                                  WTGSDR30
177500       IF         CURSOR-NOK                                      WTGSDR30
177600       AND        VTAB-OKAY                                       WTGSDR30
177700       THEN                                                       WTGSDR30
177800         PERFORM  ABSCHLUSS-VA                                    WTGSDR30
177900*.MC.S @DEM-919/06.07.2017                                        WTGSDR30
178000****     PERFORM  AUSGEBEN-END-BANNER                             WTGSDR30
178100*.MC.E @DEM-919/06.07.2017                                        WTGSDR30
178200       END-IF                                                     WTGSDR30
178300                                                                  WTGSDR30
178400     END-PERFORM                                                  WTGSDR30
178500*.MC.S @DEM-919/06.07.2017                                        WTGSDR30
178600* WRITE TAIL-END TO EVERY FILE WITH ENTRIES                       WTGSDR30
178700     IF           SW-WRITE-AUS01-Y                                WTGSDR30
178800     THEN                                                         WTGSDR30
178900       MOVE       KC-AUS01            TO  HF-O-DDN                WTGSDR30
179000       PERFORM    AUSGEBEN-END-BANNER                             WTGSDR30
179100     END-IF                                                       WTGSDR30
179200                                                                  WTGSDR30
179300     IF           SW-WRITE-AUS02-Y                                WTGSDR30
179400     THEN                                                         WTGSDR30
179500       MOVE       KC-AUS02            TO  HF-O-DDN                WTGSDR30
179600       PERFORM    AUSGEBEN-END-BANNER                             WTGSDR30
179700     END-IF                                                       WTGSDR30
179800                                                                  WTGSDR30
179900     IF           SW-WRITE-AUS03-Y                                WTGSDR30
180000     THEN                                                         WTGSDR30
180100       MOVE       KC-AUS03            TO  HF-O-DDN                WTGSDR30
180200       PERFORM    AUSGEBEN-END-BANNER                             WTGSDR30
180300     END-IF                                                       WTGSDR30
180400                                                                  WTGSDR30
180500     IF           SW-WRITE-AUS04-Y                                WTGSDR30
180600     THEN                                                         WTGSDR30
180700       MOVE       KC-AUS04            TO  HF-O-DDN                WTGSDR30
180800       PERFORM    AUSGEBEN-END-BANNER                             WTGSDR30
180900     END-IF                                                       WTGSDR30
181000*.MC.E @DEM-919/06.07.2017                                        WTGSDR30
181100*.MC.S @DEM-919/20.09.2018                                        WTGSDR30
181200     IF           SW-WRITE-AUS05-Y                                WTGSDR30
181300     THEN                                                         WTGSDR30
181400       MOVE       KC-AUS05            TO  HF-O-DDN                WTGSDR30
181500       PERFORM    AUSGEBEN-END-BANNER                             WTGSDR30
181600     END-IF                                                       WTGSDR30
181700                                                                  WTGSDR30
181800     IF           SW-WRITE-AUS06-Y                                WTGSDR30
181900     THEN                                                         WTGSDR30
182000       MOVE       KC-AUS06            TO  HF-O-DDN                WTGSDR30
182100       PERFORM    AUSGEBEN-END-BANNER                             WTGSDR30
182200     END-IF                                                       WTGSDR30
182300*.MC.E @DEM-919/20.09.2018                                        WTGSDR30
182400     .                                                            WTGSDR30
182500                                                                  WTGSDR30
182600 VERARBEITUNG-END.                                                WTGSDR30
182700     EXIT.                                                        WTGSDR30
182800     EJECT                                                        WTGSDR30
182900*                                                                 WTGSDR30
183000***      S C H L U S S R O U T I N E                              WTGSDR30
183100*                                                                 WTGSDR30
183200     SKIP2                                                        WTGSDR30
183300 SCHLUSSROUTINE                                                   WTGSDR30
183400     SECTION.                                                     WTGSDR30
183500                                                                  WTGSDR30
183600     PERFORM     CLOSE-DCFILE00                                   WTGSDR30
183700                                                                  WTGSDR30
183800     MOVE        KC-DRUCK1                  TO     DATASET        WTGSDR30
183900                                                                  WTGSDR30
184000     TERMINATE   RD-DRUCK1                                        WTGSDR30
184100     PERFORM     MERRDRUK                                         WTGSDR30
184200     CLOSE       DRUCK1                                           WTGSDR30
184300     .                                                            WTGSDR30
184400                                                                  WTGSDR30
184500 SCHLUSSROUTINE-END.                                              WTGSDR30
184600     EXIT.                                                        WTGSDR30
184700     EJECT                                                        WTGSDR30
184800**** ************************************************************ WTGSDR30
184900****                                                              WTGSDR30
185000***      ERSTE UNTER-EBENE: ROUTINEN FÜR HAUPT-VERARBEITUNG       WTGSDR30
185100****                                                              WTGSDR30
185200**** ************************************************************ WTGSDR30
185300     SKIP2                                                        WTGSDR30
185400*                                                                 WTGSDR30
185500***      DAZULESEN DRUCKER ZUM USER (USER AUS CURSOR)             WTGSDR30
185600*                                                                 WTGSDR30
185700     SKIP2                                                        WTGSDR30
185800 DAZULESEN-DRUCKER                                                WTGSDR30
185900     SECTION.                                                     WTGSDR30
186000                                                                  WTGSDR30
186100     PERFORM    SELECT-DRUCKER                                    WTGSDR30
186200                                                                  WTGSDR30
186300     IF         DRUCKER-NOK                                       WTGSDR30
186400     THEN                                                         WTGSDR30
186500       PERFORM  SELECT-DRUCKER-DEFAULT                            WTGSDR30
186600     END-IF                                                       WTGSDR30
186700     .                                                            WTGSDR30
186800                                                                  WTGSDR30
186900 DAZULESEN-DRUCKER-END.                                           WTGSDR30
187000     EXIT.                                                        WTGSDR30
187100     EJECT                                                        WTGSDR30
187200*                                                                 WTGSDR30
187300***      NEUE (OD. ERSTE) REPORT-ID: GRUWE-VA                     WTGSDR30
187400*                                                                 WTGSDR30
187500     SKIP2                                                        WTGSDR30
187600 GRUWE-REPORT-ID                                                  WTGSDR30
187700     SECTION.                                                     WTGSDR30
187800                                                                  WTGSDR30
187900     IF             REPORT-ID OF WGP4INFO  NOT =  HF-RPID-ALT     WTGSDR30
188000     THEN                                                         WTGSDR30
188100       MOVE         HF-COLD-SATZ-INI          TO  HF-COLD-SATZ    WTGSDR30
188200       SET          SEL-WG4DEPOT-NOREAD       TO  TRUE            WTGSDR30
188300       SET          DEPOT-036-N               TO  TRUE            WTGSDR30
188400                                                                  WTGSDR30
188500       MOVE         ADRESSE6                  TO  HF-ADRESSE6     WTGSDR30
188600       PERFORM      DAZULESEN-VTAB                                WTGSDR30
188700                                                                  WTGSDR30
188800       IF           VTAB-OKAY                                     WTGSDR30
188900       THEN                                                       WTGSDR30
189000         IF         HF-RPID-ALT  NOT =  SPACES                    WTGSDR30
189100         THEN                                                     WTGSDR30
189200           PERFORM  UPDATE-INFO-VAKZ                              WTGSDR30
189300         END-IF                                                   WTGSDR30
189400                                                                  WTGSDR30
189500         PERFORM    KORRIGIEREN-GRUPPE                            WTGSDR30
189600         PERFORM    KORRIGIEREN-PLZ                               WTGSDR30
189700                                                                  WTGSDR30
189800         SET        COLD-J                    TO  TRUE            WTGSDR30
189900         PERFORM    BEF-COLD-SATZ                                 WTGSDR30
190000                                                                  WTGSDR30
190100         PERFORM    ERMITTELN-AUSGABEFILE                         WTGSDR30
190200*.MC.S @DEM-919/06.07.2017                                        WTGSDR30
190300****     PERFORM    ERMITTELN-OB-PDF                              WTGSDR30
190400*.MC.E @DEM-919/06.07.2017                                        WTGSDR30
190500       END-IF                                                     WTGSDR30
190600                                                                  WTGSDR30
190700       PERFORM      NEUE-REPORT-ID                                WTGSDR30
190800       EVALUATE     TRUE                                          WTGSDR30
190900**** KEIN STEUERBELEG, TRENNBANNER BEI ONLINE:                    WTGSDR30
191000       WHEN         NOT K01BATCH                                  WTGSDR30
191100         CONTINUE                                                 WTGSDR30
191200                                                                  WTGSDR30
191300       WHEN         FILE-AUTOMATISCH                              WTGSDR30
191400       WHEN         FILE-FAX                                      WTGSDR30
191500       WHEN         FILE-PDF                                      WTGSDR30
191600       WHEN         FILE-ELBE                                     WTGSDR30
191700         PERFORM    GRUWE-STEUERBELEG                             WTGSDR30
191800                                                                  WTGSDR30
191900       WHEN         OTHER                                         WTGSDR30
192000         PERFORM    GRUWE-TRENNBANNER                             WTGSDR30
192100       END-EVALUATE                                               WTGSDR30
192200                                                                  WTGSDR30
192300       MOVE         REPORT-ID OF WGP4INFO     TO  HF-RPID-ALT     WTGSDR30
192400     END-IF                                                       WTGSDR30
192500     .                                                            WTGSDR30
192600                                                                  WTGSDR30
192700 GRUWE-REPORT-ID-END.                                             WTGSDR30
192800     EXIT.                                                        WTGSDR30
192900     EJECT                                                        WTGSDR30
193000*                                                                 WTGSDR30
193100***      AUSGABE DES ANFANGSBANNERS                               WTGSDR30
193200*                                                                 WTGSDR30
193300     SKIP3                                                        WTGSDR30
193400 AUSGEBEN-ANF-BANNER                                              WTGSDR30
193500     SECTION.                                                     WTGSDR30
193600                                                                  WTGSDR30
193700     PERFORM    BEF-ANF-BANNER                                    WTGSDR30
193800     MOVE       KC-ANF-HEADER   TO  SDR15-DATEN                   WTGSDR30
193900     :RECL-DAT:                  +  LENGTH OF KC-ANF-HEADER       WTGSDR30
194000     PERFORM    WRITE-AUSXX                                       WTGSDR30
194100                                                                  WTGSDR30
194200     MOVE       KC-ANF-INST     TO  SDR15-DATEN                   WTGSDR30
194300     :RECL-DAT:                  +  LENGTH OF KC-ANF-INST         WTGSDR30
194400     PERFORM    WRITE-AUSXX                                       WTGSDR30
194500                                                                  WTGSDR30
194600     MOVE       KC-ANF-KNOTEN   TO  SDR15-DATEN                   WTGSDR30
194700     :RECL-DAT:                  +  LENGTH OF KC-ANF-KNOTEN       WTGSDR30
194800     PERFORM    WRITE-AUSXX                                       WTGSDR30
194900                                                                  WTGSDR30
195000*.MC.S @DEM-919/20.09.2018                                        WTGSDR30
195100     EVALUATE   UEBERGEORDNETERBEL                                WTGSDR30
195200     WHEN      'DAKL'                                             WTGSDR30
195300     WHEN      'DEBC'                                             WTGSDR30
195400       MOVE     KC-ANF-LISTNR-N TO  SDR15-DATEN                   WTGSDR30
195500       :RECL-DAT:                +  LENGTH OF KC-ANF-LISTNR-N     WTGSDR30
195600                                                                  WTGSDR30
195700     WHEN       OTHER                                             WTGSDR30
195800*.MC.E @DEM-919/20.09.2018                                        WTGSDR30
195900       MOVE     KC-ANF-LISTNR   TO  SDR15-DATEN                   WTGSDR30
196000       :RECL-DAT:                +  LENGTH OF KC-ANF-LISTNR       WTGSDR30
196100*.MC.S @DEM-919/20.09.2018                                        WTGSDR30
196200     END-EVALUATE                                                 WTGSDR30
196300*.MC.E @DEM-919/20.09.2018                                        WTGSDR30
196400     PERFORM    WRITE-AUSXX                                       WTGSDR30
196500                                                                  WTGSDR30
196600     IF         NOT K01BATCH                                      WTGSDR30
196700     THEN                                                         WTGSDR30
196800       MOVE     KC-ANF-PRINTER  TO  SDR15-DATEN                   WTGSDR30
196900       :RECL-DAT:                +  LENGTH OF KC-ANF-PRINTER      WTGSDR30
197000       PERFORM  WRITE-AUSXX                                       WTGSDR30
197100                                                                  WTGSDR30
197200       MOVE     KC-ANF-PERSNR   TO  SDR15-DATEN                   WTGSDR30
197300       :RECL-DAT:                +  LENGTH OF KC-ANF-PERSNR       WTGSDR30
197400       PERFORM  WRITE-AUSXX                                       WTGSDR30
197500     END-IF                                                       WTGSDR30
197600                                                                  WTGSDR30
197700     MOVE       KC-ANF-FORMNR   TO  SDR15-DATEN                   WTGSDR30
197800     :RECL-DAT:                  +  LENGTH OF KC-ANF-FORMNR       WTGSDR30
197900     PERFORM    WRITE-AUSXX                                       WTGSDR30
198000                                                                  WTGSDR30
198100     MOVE       KC-ANF-DOCFMT   TO  SDR15-DATEN                   WTGSDR30
198200     :RECL-DAT:                  +  LENGTH OF KC-ANF-DOCFMT       WTGSDR30
198300     PERFORM    WRITE-AUSXX                                       WTGSDR30
198400                                                                  WTGSDR30
198500     MOVE       KC-ANF-TAIL     TO  SDR15-DATEN                   WTGSDR30
198600     :RECL-DAT:                  +  LENGTH OF KC-ANF-TAIL         WTGSDR30
198700     PERFORM    WRITE-AUSXX                                       WTGSDR30
198800                                                                  WTGSDR30
198900     MOVE       SDR10-UGB       TO  HF-UGB-ALT                    WTGSDR30
199000*.MC.S @ITBC-33441/15.02.2018                                     WTGSDR30
199100**** PERFORM    AUSGEBEN-TRENNBANNER-L1-BT                        WTGSDR30
199200*.MC.E @ITBC-33441/15.02.2018                                     WTGSDR30
199300     .                                                            WTGSDR30
199400                                                                  WTGSDR30
199500 AUSGEBEN-ANF-BANNER-END.                                         WTGSDR30
199600     EXIT.                                                        WTGSDR30
199700     EJECT                                                        WTGSDR30
199800*                                                                 WTGSDR30
199900***      BEFÜLLEN DER EINZELNEN STRINGS DES ANFANGSBANNERS        WTGSDR30
200000*                                                                 WTGSDR30
200100     SKIP3                                                        WTGSDR30
200200 BEF-ANF-BANNER                                                   WTGSDR30
200300     SECTION.                                                     WTGSDR30
200400                                                                  WTGSDR30
200500     IF        K01BATCH                                           WTGSDR30
200600     THEN                                                         WTGSDR30
200700*.MC.S @DEM-919/06.07.2017                                        WTGSDR30
200800* CHANGE CRITERIA FOR VALUE OF LISTNR                             WTGSDR30
200900****     FÜR DEBC: NUR AUS02, 03. EIGENER UGB 'ZUWE' FÜR ISIS!    WTGSDR30
201000**** NUR FÜR DAKL: AUS05 STATT 02, AUS06 STATT 03                 WTGSDR30
201100       EVALUATE  HF-O-DDN  ALSO  UEBERGEORDNETERBEL               WTGSDR30
201200         WHEN    KC-AUS02  ALSO 'DEBC'                            WTGSDR30
201300           MOVE 'ZUWE'                   TO  HF-ANF-LISTNR-N-UGB  WTGSDR30
201400           SET   HF-ANF-LISTNR-N-TYP-PV  TO  TRUE                 WTGSDR30
201500                                                                  WTGSDR30
201600         WHEN    KC-AUS02  ALSO  ANY                              WTGSDR30
201700           SET   HF-ANF-LISTNR-NUM-BA    TO  TRUE                 WTGSDR30
201800                                                                  WTGSDR30
201900         WHEN    KC-AUS03  ALSO 'DEBC'                            WTGSDR30
202000           MOVE 'ZUWE'                   TO  HF-ANF-LISTNR-N-UGB  WTGSDR30
202100           SET   HF-ANF-LISTNR-N-TYP-AR  TO  TRUE                 WTGSDR30
202200                                                                  WTGSDR30
202300         WHEN    KC-AUS03  ALSO  ANY                              WTGSDR30
202400           SET   HF-ANF-LISTNR-NUM-A     TO  TRUE                 WTGSDR30
202500                                                                  WTGSDR30
202600         WHEN    KC-AUS04  ALSO  ANY                              WTGSDR30
202700           SET   HF-ANF-LISTNR-NUM-FAX   TO  TRUE                 WTGSDR30
202800*.MC.S @DEM-919/20.09.2018                                        WTGSDR30
202900         WHEN    KC-AUS05  ALSO  ANY                              WTGSDR30
203000           MOVE 'DAKL'                   TO  HF-ANF-LISTNR-N-UGB  WTGSDR30
203100           SET   HF-ANF-LISTNR-N-TYP-PV  TO  TRUE                 WTGSDR30
203200                                                                  WTGSDR30
203300         WHEN    KC-AUS06  ALSO  ANY                              WTGSDR30
203400           MOVE 'DAKL'                   TO  HF-ANF-LISTNR-N-UGB  WTGSDR30
203500           SET   HF-ANF-LISTNR-N-TYP-AR  TO  TRUE                 WTGSDR30
203600*.MC.E @DEM-919/20.09.2018                                        WTGSDR30
203700       END-EVALUATE                                               WTGSDR30
203800*.MC.E @DEM-919/06.07.2017                                        WTGSDR30
203900                                                                  WTGSDR30
204000     ELSE                                                         WTGSDR30
204100       MOVE      SDR10-DRUCKER           TO  HF-ANF-PRINTERNAME   WTGSDR30
204200*.MC.S @DEM-919/20.09.2018                                        WTGSDR30
204300       EVALUATE  UEBERGEORDNETERBEL                               WTGSDR30
204400       WHEN     'DAKL'                                            WTGSDR30
204500         MOVE   'DAKL'                   TO  HF-ANF-LISTNR-N-UGB  WTGSDR30
204600         SET     HF-ANF-LISTNR-N-TYP-PC  TO  TRUE                 WTGSDR30
204700                                                                  WTGSDR30
204800       WHEN     'DEBC'                                            WTGSDR30
204900         MOVE   'ZUWE'                   TO  HF-ANF-LISTNR-N-UGB  WTGSDR30
205000         SET     HF-ANF-LISTNR-N-TYP-PC  TO  TRUE                 WTGSDR30
205100                                                                  WTGSDR30
205200       WHEN      OTHER                                            WTGSDR30
205300*.MC.E @DEM-919/20.09.2018                                        WTGSDR30
205400         SET     HF-ANF-LISTNR-NUM-OA    TO  TRUE                 WTGSDR30
205500*.MC.S @DEM-919/20.09.2018                                        WTGSDR30
205600       END-EVALUATE                                               WTGSDR30
205700*.MC.E @DEM-919/20.09.2018                                        WTGSDR30
205800     END-IF                                                       WTGSDR30
205900                                                                  WTGSDR30
206000     .                                                            WTGSDR30
206100                                                                  WTGSDR30
206200 BEF-ANF-BANNER-END.                                              WTGSDR30
206300     EXIT.                                                        WTGSDR30
206400     EJECT                                                        WTGSDR30
206500*                                                                 WTGSDR30
206600***      AUSGABE DES ENDE-BANNERS                                 WTGSDR30
206700*                                                                 WTGSDR30
206800     SKIP3                                                        WTGSDR30
206900 AUSGEBEN-END-BANNER                                              WTGSDR30
207000     SECTION.                                                     WTGSDR30
207100                                                                  WTGSDR30
207200     MOVE     KC-END-TAIL    TO  SDR15-DATEN                      WTGSDR30
207300     :RECL-DAT:               +  LENGTH OF KC-END-TAIL            WTGSDR30
207400                                                                  WTGSDR30
207500     PERFORM  WRITE-AUSXX                                         WTGSDR30
207600     .                                                            WTGSDR30
207700                                                                  WTGSDR30
207800 AUSGEBEN-END-BANNER-END.                                         WTGSDR30
207900     EXIT.                                                        WTGSDR30
208000     EJECT                                                        WTGSDR30
208100*                                                                 WTGSDR30
208200***      AUSGABE DES TRENN-BANNERS LEVEL 1 -                      WTGSDR30
208300***      NUR PORTOGRUPPE                                          WTGSDR30
208400*                                                                 WTGSDR30
208500     SKIP3                                                        WTGSDR30
208600 AUSGEBEN-TRENNBANNER-L1-PG                                       WTGSDR30
208700     SECTION.                                                     WTGSDR30
208800                                                                  WTGSDR30
208900     MOVE     KC-TRE1-HEADER  TO  SDR15-DATEN                     WTGSDR30
209000     :RECL-DAT:                +  LENGTH OF KC-TRE1-HEADER        WTGSDR30
209100     PERFORM  WRITE-AUSXX                                         WTGSDR30
209200                                                                  WTGSDR30
209300     SET      TRE-COM0-LEER   TO  TRUE                            WTGSDR30
209400     MOVE     KC-TRE-COM0     TO  SDR15-DATEN                     WTGSDR30
209500     :RECL-DAT:                +  LENGTH OF KC-TRE-COM0           WTGSDR30
209600     PERFORM  WRITE-AUSXX                                         WTGSDR30
209700                                                                  WTGSDR30
209800     SET      TRE-COM0-GR     TO  TRUE                            WTGSDR30
209900     MOVE     KC-TRE-COM0     TO  SDR15-DATEN                     WTGSDR30
210000     :RECL-DAT:                +  LENGTH OF KC-TRE-COM0           WTGSDR30
210100     PERFORM  WRITE-AUSXX                                         WTGSDR30
210200                                                                  WTGSDR30
210300     SET      TRE-COM0-LEER   TO  TRUE                            WTGSDR30
210400     MOVE     KC-TRE-COM0     TO  SDR15-DATEN                     WTGSDR30
210500     :RECL-DAT:                +  LENGTH OF KC-TRE-COM0           WTGSDR30
210600     PERFORM  WRITE-AUSXX                                         WTGSDR30
210700     PERFORM  WRITE-AUSXX                                         WTGSDR30
210800                                                                  WTGSDR30
210900     PERFORM  UMSCHLUESSELN-GRUPPE                                WTGSDR30
211000     MOVE     HF-GRUPPE-3     TO  HF-TRE-PORTOGRU                 WTGSDR30
211100     MOVE     KC-TRE-PORTOGRU TO  SDR15-DATEN                     WTGSDR30
211200     :RECL-DAT:                +  LENGTH OF KC-TRE-PORTOGRU       WTGSDR30
211300     PERFORM  WRITE-AUSXX                                         WTGSDR30
211400                                                                  WTGSDR30
211500     MOVE     KC-TRE1-TAIL    TO  SDR15-DATEN                     WTGSDR30
211600     :RECL-DAT:                +  LENGTH OF KC-TRE1-TAIL          WTGSDR30
211700     PERFORM  WRITE-AUSXX                                         WTGSDR30
211800     .                                                            WTGSDR30
211900                                                                  WTGSDR30
212000 AUSGEBEN-TRENNBANNER-L1-PG-END.                                  WTGSDR30
212100     EXIT.                                                        WTGSDR30
212200     EJECT                                                        WTGSDR30
212300*                                                                 WTGSDR30
212400***      AUSGABE DES TRENN-BANNERS LEVEL 1 -                      WTGSDR30
212500***      GESCHÄFTSSTELLE UND PORTOGRUPPE                          WTGSDR30
212600*                                                                 WTGSDR30
212700     SKIP3                                                        WTGSDR30
212800 AUSGEBEN-TRENNBANNER-L1-GS                                       WTGSDR30
212900     SECTION.                                                     WTGSDR30
213000                                                                  WTGSDR30
213100     MOVE     KC-TRE1-HEADER  TO  SDR15-DATEN                     WTGSDR30
213200     :RECL-DAT:                +  LENGTH OF KC-TRE1-HEADER        WTGSDR30
213300     PERFORM  WRITE-AUSXX                                         WTGSDR30
213400                                                                  WTGSDR30
213500     SET      TRE-COM0-GS     TO  TRUE                            WTGSDR30
213600     MOVE     KC-TRE-COM0     TO  SDR15-DATEN                     WTGSDR30
213700     :RECL-DAT:                +  LENGTH OF KC-TRE-COM0           WTGSDR30
213800     PERFORM  WRITE-AUSXX                                         WTGSDR30
213900                                                                  WTGSDR30
214000     SET      TRE-COM0-GR     TO  TRUE                            WTGSDR30
214100     MOVE     KC-TRE-COM0     TO  SDR15-DATEN                     WTGSDR30
214200     :RECL-DAT:                +  LENGTH OF KC-TRE-COM0           WTGSDR30
214300     PERFORM  WRITE-AUSXX                                         WTGSDR30
214400                                                                  WTGSDR30
214500     SET      TRE-COM0-LEER   TO  TRUE                            WTGSDR30
214600     MOVE     KC-TRE-COM0     TO  SDR15-DATEN                     WTGSDR30
214700     :RECL-DAT:                +  LENGTH OF KC-TRE-COM0           WTGSDR30
214800     PERFORM  WRITE-AUSXX                                         WTGSDR30
214900     PERFORM  WRITE-AUSXX                                         WTGSDR30
215000                                                                  WTGSDR30
215100     MOVE     EXX-GSNR        TO  HF-TRE-GSNR                     WTGSDR30
215200     IF       EXX-GSNR-4       =  KC-XBB                          WTGSDR30
215300     THEN                                                         WTGSDR30
215400       MOVE   SPACES          TO  HF-TRE-GSNR-4                   WTGSDR30
215500     END-IF                                                       WTGSDR30
215600     MOVE     KC-TRE-GSNR     TO  SDR15-DATEN                     WTGSDR30
215700     :RECL-DAT:                +  LENGTH OF KC-TRE-GSNR           WTGSDR30
215800     PERFORM  WRITE-AUSXX                                         WTGSDR30
215900                                                                  WTGSDR30
216000     PERFORM  UMSCHLUESSELN-GRUPPE                                WTGSDR30
216100     MOVE     HF-GRUPPE-3     TO  HF-TRE-PORTOGRU                 WTGSDR30
216200     MOVE     KC-TRE-PORTOGRU TO  SDR15-DATEN                     WTGSDR30
216300     :RECL-DAT:                +  LENGTH OF KC-TRE-PORTOGRU       WTGSDR30
216400     PERFORM  WRITE-AUSXX                                         WTGSDR30
216500                                                                  WTGSDR30
216600     MOVE     KC-TRE1-TAIL    TO  SDR15-DATEN                     WTGSDR30
216700     :RECL-DAT:                +  LENGTH OF KC-TRE1-TAIL          WTGSDR30
216800     PERFORM  WRITE-AUSXX                                         WTGSDR30
216900     .                                                            WTGSDR30
217000                                                                  WTGSDR30
217100 AUSGEBEN-TRENNBANNER-L1-GS-END.                                  WTGSDR30
217200     EXIT.                                                        WTGSDR30
217300     EJECT                                                        WTGSDR30
217400*                                                                 WTGSDR30
217500***      AUSGABE DES TRENN-BANNERS LEVEL 1 - POSTLEITZAHL         WTGSDR30
217600*                                                                 WTGSDR30
217700     SKIP3                                                        WTGSDR30
217800 AUSGEBEN-TRENNBANNER-L1-PL                                       WTGSDR30
217900     SECTION.                                                     WTGSDR30
218000                                                                  WTGSDR30
218100     MOVE     KC-TRE1-HEADER  TO  SDR15-DATEN                     WTGSDR30
218200     :RECL-DAT:                +  LENGTH OF KC-TRE1-HEADER        WTGSDR30
218300     PERFORM  WRITE-AUSXX                                         WTGSDR30
218400                                                                  WTGSDR30
218500     SET      TRE-COM0-PL     TO  TRUE                            WTGSDR30
218600     MOVE     KC-TRE-COM0     TO  SDR15-DATEN                     WTGSDR30
218700     :RECL-DAT:                +  LENGTH OF KC-TRE-COM0           WTGSDR30
218800     PERFORM  WRITE-AUSXX                                         WTGSDR30
218900                                                                  WTGSDR30
219000     SET      TRE-COM0-GR     TO  TRUE                            WTGSDR30
219100     MOVE     KC-TRE-COM0     TO  SDR15-DATEN                     WTGSDR30
219200     :RECL-DAT:                +  LENGTH OF KC-TRE-COM0           WTGSDR30
219300     PERFORM  WRITE-AUSXX                                         WTGSDR30
219400                                                                  WTGSDR30
219500     SET      TRE-COM0-LEER   TO  TRUE                            WTGSDR30
219600     MOVE     KC-TRE-COM0     TO  SDR15-DATEN                     WTGSDR30
219700     :RECL-DAT:                +  LENGTH OF KC-TRE-COM0           WTGSDR30
219800     PERFORM  WRITE-AUSXX                                         WTGSDR30
219900     PERFORM  WRITE-AUSXX                                         WTGSDR30
220000                                                                  WTGSDR30
220100     PERFORM  UMSCHLUESSELN-GRUPPE                                WTGSDR30
220200     MOVE     HF-GRUPPE-3     TO  HF-TRE-PORTOGRU                 WTGSDR30
220300     MOVE     KC-TRE-PORTOGRU TO  SDR15-DATEN                     WTGSDR30
220400     :RECL-DAT:                +  LENGTH OF KC-TRE-PORTOGRU       WTGSDR30
220500     PERFORM  WRITE-AUSXX                                         WTGSDR30
220600                                                                  WTGSDR30
220700     MOVE     KC-TRE1-TAIL    TO  SDR15-DATEN                     WTGSDR30
220800     :RECL-DAT:                +  LENGTH OF KC-TRE1-TAIL          WTGSDR30
220900     PERFORM  WRITE-AUSXX                                         WTGSDR30
221000     .                                                            WTGSDR30
221100                                                                  WTGSDR30
221200 AUSGEBEN-TRENNBANNER-L1-PL-END.                                  WTGSDR30
221300     EXIT.                                                        WTGSDR30
221400     EJECT                                                        WTGSDR30
221500*                                                                 WTGSDR30
221600***      AUSGABE DES TRENN-BANNERS LEVEL 1 - BELEGTYP             WTGSDR30
221700*                                                                 WTGSDR30
221800     SKIP3                                                        WTGSDR30
221900 AUSGEBEN-TRENNBANNER-L1-BT                                       WTGSDR30
222000     SECTION.                                                     WTGSDR30
222100                                                                  WTGSDR30
222200     MOVE     KC-TRE1-HEADER  TO  SDR15-DATEN                     WTGSDR30
222300     :RECL-DAT:                +  LENGTH OF KC-TRE1-HEADER        WTGSDR30
222400     PERFORM  WRITE-AUSXX                                         WTGSDR30
222500                                                                  WTGSDR30
222600     SET      TRE-COM0-BT     TO  TRUE                            WTGSDR30
222700     MOVE     SDR10-UGB       TO  HF-TRE-COM0-BT                  WTGSDR30
222800     MOVE     KC-TRE-COM0     TO  SDR15-DATEN                     WTGSDR30
222900     :RECL-DAT:                +  LENGTH OF KC-TRE-COM0           WTGSDR30
223000     PERFORM  WRITE-AUSXX                                         WTGSDR30
223100                                                                  WTGSDR30
223200     SET      TRE-COM0-LEER   TO  TRUE                            WTGSDR30
223300     MOVE     KC-TRE-COM0     TO  SDR15-DATEN                     WTGSDR30
223400     :RECL-DAT:                +  LENGTH OF KC-TRE-COM0           WTGSDR30
223500     PERFORM  WRITE-AUSXX                                         WTGSDR30
223600     PERFORM  WRITE-AUSXX                                         WTGSDR30
223700                                                                  WTGSDR30
223800     MOVE     KC-TRE1-TAIL    TO  SDR15-DATEN                     WTGSDR30
223900     :RECL-DAT:                +  LENGTH OF KC-TRE1-TAIL          WTGSDR30
224000     PERFORM  WRITE-AUSXX                                         WTGSDR30
224100     .                                                            WTGSDR30
224200                                                                  WTGSDR30
224300 AUSGEBEN-TRENNBANNER-L1-BT-END.                                  WTGSDR30
224400     EXIT.                                                        WTGSDR30
224500     EJECT                                                        WTGSDR30
224600*                                                                 WTGSDR30
224700***      AKTIONEN BEI NEUER REPORT-ID                             WTGSDR30
224800*                                                                 WTGSDR30
224900     SKIP2                                                        WTGSDR30
225000 NEUE-REPORT-ID                                                   WTGSDR30
225100     SECTION.                                                     WTGSDR30
225200                                                                  WTGSDR30
225300     EVALUATE  SDR10-GRUPPE                                       WTGSDR30
225400     WHEN     :PST:                                               WTGSDR30
225500       ADD     1     TO  HF-ZAE-PST                               WTGSDR30
225600                                                                  WTGSDR30
225700     WHEN     :EUR:                                               WTGSDR30
225800       ADD     1     TO  HF-ZAE-EUR                               WTGSDR30
225900                                                                  WTGSDR30
226000     WHEN     :UPT:                                               WTGSDR30
226100       ADD     1     TO  HF-ZAE-UPT                               WTGSDR30
226200                                                                  WTGSDR30
226300     WHEN     :SON:                                               WTGSDR30
226400       ADD     1     TO  HF-ZAE-SON                               WTGSDR30
226500                                                                  WTGSDR30
226600     WHEN     :EXP:                                               WTGSDR30
226700       ADD     1     TO  HF-ZAE-EXP                               WTGSDR30
226800                                                                  WTGSDR30
226900     WHEN      OTHER     CONTINUE                                 WTGSDR30
227000     END-EVALUATE                                                 WTGSDR30
227100     .                                                            WTGSDR30
227200                                                                  WTGSDR30
227300 NEUE-REPORT-ID-END.                                              WTGSDR30
227400     EXIT.                                                        WTGSDR30
227500     EJECT                                                        WTGSDR30
227600*                                                                 WTGSDR30
227700***      CHECK AUF GRUPPENWECHSEL: AUSGABE STEUERBELEG ?          WTGSDR30
227800*                                                                 WTGSDR30
227900     SKIP2                                                        WTGSDR30
228000 GRUWE-STEUERBELEG                                                WTGSDR30
228100     SECTION.                                                     WTGSDR30
228200                                                                  WTGSDR30
228300     EVALUATE   TRUE                                              WTGSDR30
228400     WHEN       HF-RPID-ALT       =  LOW-VALUE                    WTGSDR30
228500     WHEN      (SDR10-GRUPPE  NOT =  HF-GRUPPE-ALT)               WTGSDR30
228600     AND NOT                                                      WTGSDR30
228700         (     (HF-GRUPPE-ALT     =  :PST: OR :UPT:)              WTGSDR30
228800           AND (SDR10-GRUPPE      =  :PST: OR :UPT:)              WTGSDR30
228900         )                                                        WTGSDR30
229000                                                                  WTGSDR30
229100       PERFORM  AUSGEBEN-TRENNBANNER-L1-PG                        WTGSDR30
229200                                                                  WTGSDR30
229300     END-EVALUATE                                                 WTGSDR30
229400     .                                                            WTGSDR30
229500                                                                  WTGSDR30
229600 GRUWE-STEUERBELEG-END.                                           WTGSDR30
229700     EXIT.                                                        WTGSDR30
229800     EJECT                                                        WTGSDR30
229900*                                                                 WTGSDR30
230000***      AUFBEREITEN & AUSGEBEN DATEN EINES CURSOR-SATZES         WTGSDR30
230100*                                                                 WTGSDR30
230200     SKIP2                                                        WTGSDR30
230300 AUSGEBEN-CURSOR-DATEN                                            WTGSDR30
230400     SECTION.                                                     WTGSDR30
230500                                                                  WTGSDR30
230600     MOVE       UEBERGEORDNETERBEL      TO  SDR10-UGB             WTGSDR30
230700                                                                  WTGSDR30
230800     PERFORM    UMSCHLUESSELN-GRUPPE                              WTGSDR30
230900     MOVE       HF-GRUPPE-2             TO  SDR10-GRUPPE          WTGSDR30
231000                                                                  WTGSDR30
231100     MOVE       HF-VERS                 TO  SDR10-VERSANDART      WTGSDR30
231200     MOVE       HF-PLZ                  TO  SDR10-PLZ             WTGSDR30
231300*.MC.S @DEM-919/06.07.2017                                        WTGSDR30
231400                                            EXX-GSNR              WTGSDR30
231500*.MC.E @DEM-919/06.07.2017                                        WTGSDR30
231600     MOVE       REPORT-ID  OF WGP4INFO  TO  SDR10-REPORT-ID       WTGSDR30
231700                                                                  WTGSDR30
231800     PERFORM    ERSTELLEN-ADRESSSUROGAT                           WTGSDR30
231900                                                                  WTGSDR30
232000     IF         NOT K01BATCH                                      WTGSDR30
232100     THEN                                                         WTGSDR30
232200       MOVE     DRUCKER                 TO  SDR10-DRUCKER         WTGSDR30
232300     ELSE                                                         WTGSDR30
232400       MOVE     ALL '#'                 TO  SDR10-DRUCKER         WTGSDR30
232500     END-IF                                                       WTGSDR30
232600                                                                  WTGSDR30
232700     MOVE       HF-SDR-FILE             TO  SDR10-FILE            WTGSDR30
232800     PERFORM    FILENAMEN-DECODIEREN                              WTGSDR30
232900                                                                  WTGSDR30
233000     PERFORM    AUFBEREITEN-SPRACHE                               WTGSDR30
233100     MOVE       HF-SPRACHE              TO  SDR10-SPRACHE         WTGSDR30
233200                                                                  WTGSDR30
233300     PERFORM    CHK-AUSGEBEN-COLD                                 WTGSDR30
233400                                                                  WTGSDR30
233500**** AUSGEBEN-COLD ERMITTELT DIE DNR:                             WTGSDR30
233600     MOVE       HF-COLD-DNR             TO  SDR10-DNR             WTGSDR30
233700                                                                  WTGSDR30
233800**** AUSGEBEN-COLD VERÄNDERT REIHF., STRUKTNR. UND DETAILDAT:     WTGSDR30
233900     MOVE       REIHENFOLGE             TO  SDR10-REIHENFOLGE     WTGSDR30
234000     MOVE       STRUKTURNUMMER          TO  SDR10-STRUKTNR        WTGSDR30
234100                                                                  WTGSDR30
234200     MOVE       DETAILDAT-LEN           TO  SDR10-DETAILDAT-LNG   WTGSDR30
234300     MOVE       DETAILDAT-TEXT(1:DETAILDAT-LEN)                   WTGSDR30
234400     TO         SDR10-DETAILDAT-TXT                               WTGSDR30
234500                                                                  WTGSDR30
234600*.MC.S @DEM-919/06.07.2017                                        WTGSDR30
234700**** IF         PDF-J                                             WTGSDR30
234800**** THEN                                                         WTGSDR30
234900****   PERFORM  WRITE-FILE-PDF                                    WTGSDR30
235000****   IF       KUVERT-FAX                                        WTGSDR30
235100****   THEN                                                       WTGSDR30
235200****      PERFORM  BEF-SCHREIBEN-AUSXX                            WTGSDR30
235300****   END-IF                                                     WTGSDR30
235400**** ELSE                                                         WTGSDR30
235500****   PERFORM  BEF-SCHREIBEN-AUSXX                               WTGSDR30
235600**** END-IF                                                       WTGSDR30
235700                                                                  WTGSDR30
235800     PERFORM    BEF-SCHREIBEN-AUSXX                               WTGSDR30
235900*.MC.E @DEM-919/06.07.2017                                        WTGSDR30
236000     .                                                            WTGSDR30
236100                                                                  WTGSDR30
236200 AUSGEBEN-CURSOR-DATEN-END.                                       WTGSDR30
236300     EXIT.                                                        WTGSDR30
236400     EJECT                                                        WTGSDR30
236500*                                                                 WTGSDR30
236600***      FILENAMEN IN VERSCHIEDENE EIGENSCHAFTEN DECODIEREN       WTGSDR30
236700*                                                                 WTGSDR30
236800     SKIP3                                                        WTGSDR30
236900 FILENAMEN-DECODIEREN                                             WTGSDR30
237000     SECTION.                                                     WTGSDR30
237100                                                                  WTGSDR30
237200     EVALUATE  SDR10-FILE                                         WTGSDR30
237300     WHEN      KC-01                                              WTGSDR30
237400       SET     FILE-AUTOMATISCH  TO  TRUE                         WTGSDR30
237500     WHEN      KC-02                                              WTGSDR30
237600       SET     FILE-MANUELL      TO  TRUE                         WTGSDR30
237700     WHEN      KC-03                                              WTGSDR30
237800       SET     FILE-FAX          TO  TRUE                         WTGSDR30
237900     WHEN      KC-04                                              WTGSDR30
238000       SET     FILE-PDF          TO  TRUE                         WTGSDR30
238100     WHEN      KC-05                                              WTGSDR30
238200       SET     FILE-ELBE         TO  TRUE                         WTGSDR30
238300     WHEN      OTHER             CONTINUE                         WTGSDR30
238400     END-EVALUATE                                                 WTGSDR30
238500                                                                  WTGSDR30
238600     EVALUATE TRUE                                                WTGSDR30
238700     WHEN      INST-00                                            WTGSDR30
238800       SET     ANF-INST-BAWAG    TO  TRUE                         WTGSDR30
238900     WHEN      INST-10                                            WTGSDR30
239000       SET     ANF-INST-PSK      TO  TRUE                         WTGSDR30
239100     WHEN      INST-01                                            WTGSDR30
239200       SET     ANF-INST-SPARD    TO  TRUE                         WTGSDR30
239300     WHEN      INST-09                                            WTGSDR30
239400       SET     ANF-INST-EASY     TO  TRUE                         WTGSDR30
239500     WHEN      OTHER             CONTINUE                         WTGSDR30
239600     END-EVALUATE                                                 WTGSDR30
239700     .                                                            WTGSDR30
239800                                                                  WTGSDR30
239900 FILENAMEN-DECODIEREN-END.                                        WTGSDR30
240000     EXIT.                                                        WTGSDR30
240100     EJECT                                                        WTGSDR30
240200*                                                                 WTGSDR30
240300***      NACH LETZTEM CURSOR-SATZ: VERARBEITUNGEN F. ABSCHLUSS    WTGSDR30
240400*                                                                 WTGSDR30
240500     SKIP2                                                        WTGSDR30
240600 ABSCHLUSS-VA                                                     WTGSDR30
240700     SECTION.                                                     WTGSDR30
240800                                                                  WTGSDR30
240900     IF         HF-RPID-ALT  NOT =  SPACES                        WTGSDR30
241000     THEN                                                         WTGSDR30
241100       PERFORM  UPDATE-INFO-VAKZ                                  WTGSDR30
241200     END-IF                                                       WTGSDR30
241300     .                                                            WTGSDR30
241400                                                                  WTGSDR30
241500 ABSCHLUSS-VA-END.                                                WTGSDR30
241600     EXIT.                                                        WTGSDR30
241700     EJECT                                                        WTGSDR30
241800**** ************************************************************ WTGSDR30
241900****                                                              WTGSDR30
242000***      ZWEITE UNTER-EBENE: ROUTINEN FÜR DETAIL-VERARBEITUNG     WTGSDR30
242100****                                                              WTGSDR30
242200**** ************************************************************ WTGSDR30
242300     SKIP2                                                        WTGSDR30
242400**** ************************************************************ WTGSDR30
242500***      ROUTINEN ZU "GRUWE-REPORT-ID"                            WTGSDR30
242600**** ************************************************************ WTGSDR30
242700     SKIP2                                                        WTGSDR30
242800 DAZULESEN-VTAB                                                   WTGSDR30
242900     SECTION.                                                     WTGSDR30
243000                                                                  WTGSDR30
243100     SEARCH  ALL    TAB-V                                         WTGSDR30
243200     AT      END                                                  WTGSDR30
243300**** NOT-FOUND KOMMT ZU DEN ERR-BELEGEN (VA=02):                  WTGSDR30
243400       SET          VTAB-NOTF-KORR  TO  TRUE                      WTGSDR30
243500       PERFORM      ERR-VTAB                                      WTGSDR30
243600                                                                  WTGSDR30
243700       MOVE         KC-02           TO  HF-VERS                   WTGSDR30
243800                                                                  WTGSDR30
243900       SEARCH  ALL  TAB-V                                         WTGSDR30
244000       AT      END                                                WTGSDR30
244100         SET        VTAB-NOTF       TO  TRUE                      WTGSDR30
244200         PERFORM    ERR-VTAB                                      WTGSDR30
244300                                                                  WTGSDR30
244400       WHEN         TVRSD(TV-I)      =  HF-VERS                   WTGSDR30
244500         SET        VTAB-OKAY       TO  TRUE                      WTGSDR30
244600       END-SEARCH                                                 WTGSDR30
244700                                                                  WTGSDR30
244800     WHEN           TVRSD(TV-I)      =  HF-VERS                   WTGSDR30
244900       SET          VTAB-OKAY       TO  TRUE                      WTGSDR30
245000     END-SEARCH                                                   WTGSDR30
245100     .                                                            WTGSDR30
245200                                                                  WTGSDR30
245300 DAZULESEN-VTAB-END.                                              WTGSDR30
245400     EXIT.                                                        WTGSDR30
245500     EJECT                                                        WTGSDR30
245600*                                                                 WTGSDR30
245700***      AUSGABEFILE ERMITTELN (HF-O-DDN)                         WTGSDR30
245800*                                                                 WTGSDR30
245900     SKIP2                                                        WTGSDR30
246000 ERMITTELN-AUSGABEFILE                                            WTGSDR30
246100     SECTION.                                                     WTGSDR30
246200                                                                  WTGSDR30
246300     PERFORM    ERM-KUVERT                                        WTGSDR30
246400     PERFORM    ERM-INST                                          WTGSDR30
246500                                                                  WTGSDR30
246600     PERFORM    ERM-FILE-BAT                                      WTGSDR30
246700                                                                  WTGSDR30
246800     IF         NOT K01BATCH                                      WTGSDR30
246900     THEN                                                         WTGSDR30
247000       PERFORM  ERM-FILE-ONL                                      WTGSDR30
247100     END-IF                                                       WTGSDR30
247200                                                                  WTGSDR30
247300     .                                                            WTGSDR30
247400                                                                  WTGSDR30
247500 ERMITTELN-AUSGABEFILE-END.                                       WTGSDR30
247600     EXIT.                                                        WTGSDR30
247700     EJECT                                                        WTGSDR30
247800*                                                                 WTGSDR30
247900***      KUVERTIERUNGS-ART ERMITTELN                              WTGSDR30
248000*                                                                 WTGSDR30
248100     SKIP2                                                        WTGSDR30
248200 ERM-KUVERT                                                       WTGSDR30
248300     SECTION.                                                     WTGSDR30
248400                                                                  WTGSDR30
248500     EVALUATE   TRUE                                              WTGSDR30
248600     WHEN       TVSEG(TV-I)   =  KC-MANUELL                       WTGSDR30
248700     WHEN       BELEGBERICHT  =  KC-BER                           WTGSDR30
248800       SET      KUVERT-MAN   TO  TRUE                             WTGSDR30
248900                                                                  WTGSDR30
249000     WHEN      (TVSEG(TV-I)   =  KC-FAX AND K01BATCH)             WTGSDR30
249100       SET      KUVERT-FAX   TO  TRUE                             WTGSDR30
249200                                                                  WTGSDR30
249300     WHEN       OTHER                                             WTGSDR30
249400       SET      KUVERT-AUTO  TO  TRUE                             WTGSDR30
249500     END-EVALUATE                                                 WTGSDR30
249600     .                                                            WTGSDR30
249700                                                                  WTGSDR30
249800 ERM-KUVERT-END.                                                  WTGSDR30
249900     EXIT.                                                        WTGSDR30
250000     EJECT                                                        WTGSDR30
250100*                                                                 WTGSDR30
250200***      PRÜFEN, OB AUSGABE ALS PDF                               WTGSDR30
250300*                                                                 WTGSDR30
250400     SKIP2                                                        WTGSDR30
250500 ERMITTELN-OB-PDF                                                 WTGSDR30
250600     SECTION.                                                     WTGSDR30
250700                                                                  WTGSDR30
250800*.MC.S @DEM-919/06.07.2017                                        WTGSDR30
250900**** SET        PDF-N                     TO  TRUE                WTGSDR30
251000     SET        MAUVE-N                   TO  TRUE                WTGSDR30
251100*.MC.E @DEM-919/06.07.2017                                        WTGSDR30
251200                                                                  WTGSDR30
251300     IF         K01BATCH                                          WTGSDR30
251400     THEN                                                         WTGSDR30
251500*.MC.S @DEM-919/06.07.2017                                        WTGSDR30
251600****   PERFORM  ERM-OB-PDF-BAT                                    WTGSDR30
251700       PERFORM  PRUEFEN-MAUVE                                     WTGSDR30
251800*.MC.E @DEM-919/06.07.2017                                        WTGSDR30
251900     END-IF                                                       WTGSDR30
252000     .                                                            WTGSDR30
252100                                                                  WTGSDR30
252200 ERMITTELN-OB-PDF-END.                                            WTGSDR30
252300     EXIT.                                                        WTGSDR30
252400     EJECT                                                        WTGSDR30
252500*                                                                 WTGSDR30
252600***      FALLS BATCH: PRÜFEN, OB PDF                              WTGSDR30
252700*                                                                 WTGSDR30
252800     SKIP2                                                        WTGSDR30
252900*.MC.S @DEM-919/06.07.2017                                        WTGSDR30
253000*ERM-OB-PDF-BAT                                                   WTGSDR30
253100 PRUEFEN-MAUVE                                                    WTGSDR30
253200*.MC.E @DEM-919/06.07.2017                                        WTGSDR30
253300     SECTION.                                                     WTGSDR30
253400                                                                  WTGSDR30
253500**** ERMITTELN DNR WIE BEI COLD-DNR:                              WTGSDR30
253600     IF         BLWESCHL-DNR-I         =   KC-V                   WTGSDR30
253700     THEN                                                         WTGSDR30
253800       PERFORM  CONV-STR-NUM                                      WTGSDR30
253900       IF  HF-COLD-DNR =  ZEROES                                  WTGSDR30
254000       THEN                                                       WTGSDR30
254100         MOVE     BLWESCHL-DNR         TO  HF-DBL-X               WTGSDR30
254200         COMPUTE  HF-COLD-DNR ROUNDED  =   HF-DBL                 WTGSDR30
254300       END-IF                                                     WTGSDR30
254400     ELSE                                                         WTGSDR30
254500       MOVE     ZERO                   TO  HF-COLD-DNR            WTGSDR30
254600     END-IF                                                       WTGSDR30
254700                                                                  WTGSDR30
254800     MOVE       KC-TNAME-MDEP          TO  SST00-I-TNAME          WTGSDR30
254900     MOVE       KC-DEPOTNUMMER         TO  SST00-I-ANAME          WTGSDR30
255000     MOVE       HF-COLD-DNR(1:)        TO  SST00-I-KEY            WTGSDR30
255100                                                                  WTGSDR30
255200     SET        SST00-ZUG-STDA-SE-00   TO  TRUE                   WTGSDR30
255300     PERFORM    AUFRUF-WCGSST00                                   WTGSDR30
255400                                                                  WTGSDR30
255500     IF         SST00-RC-OKAY                                     WTGSDR30
255600     THEN                                                         WTGSDR30
255700*.MC.S @DEM-919/06.07.2017                                        WTGSDR30
255800****   SET      PDF-J                  TO  TRUE                   WTGSDR30
255900       SET      MAUVE-J                TO  TRUE                   WTGSDR30
256000*.MC.E @DEM-919/06.07.2017                                        WTGSDR30
256100     END-IF                                                       WTGSDR30
256200     .                                                            WTGSDR30
256300                                                                  WTGSDR30
256400 ERM-OB-PDF-BAT-END.                                              WTGSDR30
256500     EXIT.                                                        WTGSDR30
256600     EJECT                                                        WTGSDR30
256700*                                                                 WTGSDR30
256800***      INSTITUT ERMITTELN                                       WTGSDR30
256900*                                                                 WTGSDR30
257000     SKIP2                                                        WTGSDR30
257100 ERM-INST                                                         WTGSDR30
257200     SECTION.                                                     WTGSDR30
257300                                                                  WTGSDR30
257400     MOVE  MAND-ID OF WGP4INFO  TO  HF-INST                       WTGSDR30
257500     .                                                            WTGSDR30
257600                                                                  WTGSDR30
257700 ERM-INST-END.                                                    WTGSDR30
257800     EXIT.                                                        WTGSDR30
257900     EJECT                                                        WTGSDR30
258000*                                                                 WTGSDR30
258100***      AUSGABEFILE ERMITTELN (HF-O-DDN) FÜR BATCH-VA            WTGSDR30
258200*.MC.S @DEM-919/06.07.2017                                        WTGSDR30
258300* AUS02 - PRINT AND ARCHIVE                                       WTGSDR30
258400* AUS03 - ARCHIVE ONLY (IN CASE OF ELBE, BEUN, AND MAUVE DEPOTS)  WTGSDR30
258500* AUS04 - FAX                                                     WTGSDR30
258600*.MC.E @DEM-919/06.07.2017                                        WTGSDR30
258700*                                                                 WTGSDR30
258800     SKIP2                                                        WTGSDR30
258900 ERM-FILE-BAT                                                     WTGSDR30
259000     SECTION.                                                     WTGSDR30
259100                                                                  WTGSDR30
259200     EVALUATE TRUE                                                WTGSDR30
259300     WHEN     KUVERT-AUTO                                         WTGSDR30
259400*.MC.S @DEM-919/06.07.2017                                        WTGSDR30
259500****   MOVE   KC-AUS01 TO  HF-O-DDN                               WTGSDR30
259600*.MC.E @DEM-919/06.07.2017                                        WTGSDR30
259700     WHEN     KUVERT-MAN                                          WTGSDR30
259800       MOVE   KC-AUS02 TO  HF-O-DDN                               WTGSDR30
259900**** ITBC-61784: EXPOST-DRUCKE IN DIE ARCHIVIERUNG STATT FAX:     WTGSDR30
260000**** DEM1596-348:INDUCEMENTS   IN DIE ARCHIVIERUNG STATT FAX:     WTGSDR30
260100     WHEN     KUVERT-FAX                                          WTGSDR30
260200     AND     (UEBERGEORDNETERBEL = 'EXPO' OR 'DEBC')              WTGSDR30
260300       MOVE   KC-AUS03 TO  HF-O-DDN                               WTGSDR30
260400     WHEN     KUVERT-FAX                                          WTGSDR30
260500*.MC.S @DEM-919/06.07.2017                                        WTGSDR30
260600****   MOVE   KC-AUS03 TO  HF-O-DDN                               WTGSDR30
260700       MOVE   KC-AUS04 TO  HF-O-DDN                               WTGSDR30
260800*.MC.E @DEM-919/06.07.2017                                        WTGSDR30
260900     WHEN     OTHER                                               WTGSDR30
261000       MOVE   SPACES   TO  HF-O-DDN                               WTGSDR30
261100     END-EVALUATE                                                 WTGSDR30
261200                                                                  WTGSDR30
261300*.MC.S @ITBC-33441/15.02.2018                                     WTGSDR30
261400     PERFORM    ERMITTELN-OB-PDF                                  WTGSDR30
261500*.MC.E @ITBC-33441/15.02.2018                                     WTGSDR30
261600*.MC.S @DEM-919/06.07.2017                                        WTGSDR30
261700     IF       K01RPID   =  SPACES                                 WTGSDR30
261800     THEN                                                         WTGSDR30
261900       PERFORM  PRUEFEN-ELBE                                      WTGSDR30
262000                                                                  WTGSDR30
262100       PERFORM  PRUEFEN-AVDI-PRIVAT                               WTGSDR30
262200                                                                  WTGSDR30
262300       PERFORM  PRUEFEN-BEUN                                      WTGSDR30
262400*.MC.S @DEM-919/20.09.2018                                        WTGSDR30
262500       IF       UEBERGEORDNETERBEL     =  KC-DUAN                 WTGSDR30
262600       THEN                                                       WTGSDR30
262700         PERFORM  CHECK-NETDATA-ARC                               WTGSDR30
262800                                                                  WTGSDR30
262900         IF       KUERZEL              =  KC-FAEL                 WTGSDR30
263000         THEN                                                     WTGSDR30
263100           PERFORM  CHECK-FAEL-PAY-FUNCTION                       WTGSDR30
263200         END-IF                                                   WTGSDR30
263300*.MC.S @ITBC-40799/18.03.2019                                     WTGSDR30
263400         IF       KUERZEL              =  KC-ERTR                 WTGSDR30
263500         THEN                                                     WTGSDR30
263600           PERFORM  CHECK-ERTR-WPTYP-KEST-NEU                     WTGSDR30
263700         END-IF                                                   WTGSDR30
263800*.MC.E @ITBC-40799/18.03.2019                                     WTGSDR30
263900       END-IF                                                     WTGSDR30
264000*.MC.E @DEM-919/20.09.2018                                        WTGSDR30
264100     END-IF                                                       WTGSDR30
264200                                                                  WTGSDR30
264300     IF         BEUN-J                                            WTGSDR30
264400     THEN                                                         WTGSDR30
264500       PERFORM  PRUEFEN-BEUN-AUSN                                 WTGSDR30
264600     END-IF                                                       WTGSDR30
264700                                                                  WTGSDR30
264800*.MC.S @ITBC-33441/15.02.2018                                     WTGSDR30
264900**** PERFORM    ERMITTELN-OB-PDF                                  WTGSDR30
265000*.MC.E @ITBC-33441/15.02.2018                                     WTGSDR30
265100                                                                  WTGSDR30
265200     EVALUATE   TRUE                                              WTGSDR30
265300*      ITBC-45574: Wenn zum Depot die Zusatzvereinbarung kein     WTGSDR30
265400*      Belegversand eingestellt ist, soll auch keine              WTGSDR30
265500*      Durchführungsanzeige versendet werden.                     WTGSDR30
265600       WHEN     ELBE-J                                            WTGSDR30
265700*      CURRENTLY NO BEUN-VALIDATION FOR NETTODATA                 WTGSDR30
265800****   WHEN     BEUN-J                                            WTGSDR30
265900       WHEN     MAUVE-J                                           WTGSDR30
266000       WHEN     AVDI-PRIVAT-J                                     WTGSDR30
266100         MOVE   KC-AUS03              TO  HF-O-DDN                WTGSDR30
266200                                                                  WTGSDR30
266300*      ITBC-45574                                                 WTGSDR30
266400       WHEN     UEBERGEORDNETERBEL     =  KC-DUAN                 WTGSDR30
266500         IF      SW-NETDATA-PRINT-J                               WTGSDR30
266600         THEN                                                     WTGSDR30
266700           MOVE  KC-AUS02             TO  HF-O-DDN                WTGSDR30
266800         ELSE                                                     WTGSDR30
266900           MOVE  KC-AUS03             TO  HF-O-DDN                WTGSDR30
267000         END-IF                                                   WTGSDR30
267100                                                                  WTGSDR30
267200       WHEN     OTHER                                             WTGSDR30
267300         CONTINUE                                                 WTGSDR30
267400     END-EVALUATE                                                 WTGSDR30
267500                                                                  WTGSDR30
267600                                                                  WTGSDR30
267700* AVISO-Belege dürfen bei MAND_ID <> EASYBANK nur elektronisch    WTGSDR30
267800* versendet werden, wenn eine EMAIL-Adresse vorhanden ist         WTGSDR30
267900* AUSNAHME: Aviso Ertrag/Dividende bei Privatkunden               WTGSDR30
268000     IF             ELBE-J                                        WTGSDR30
268100     AND            HF-INST            NOT = 'EASYBANK'           WTGSDR30
268200     THEN                                                         WTGSDR30
268300       EVALUATE     UEBERGEORDNETERBEL  ALSO  BELEGTYP            WTGSDR30
268400         WHEN      'AVIS'               ALSO 'AVIS'               WTGSDR30
268500         WHEN      'AVIV'               ALSO 'AVIV'               WTGSDR30
268600         WHEN      'AVIA'               ALSO 'AVIA'               WTGSDR30
268700           MOVE     HF-INST             TO    AKDP-MAND-ID        WTGSDR30
268800           MOVE     HF-COLD-DNR         TO    AKDP-DNR            WTGSDR30
268900                                                                  WTGSDR30
269000           PERFORM  SELECT-WGD4AKUN                               WTGSDR30
269100           IF       AKUN-MIFID          =    'K'                  WTGSDR30
269200           AND      KUERZEL             =    'AVDI'               WTGSDR30
269300           THEN                                                   WTGSDR30
269400             SET    AVDI-PRIVAT-J       TO    TRUE                WTGSDR30
269500           ELSE                                                   WTGSDR30
269600             SET    AVDI-PRIVAT-N       TO    TRUE                WTGSDR30
269700           END-IF                                                 WTGSDR30
269800                                                                  WTGSDR30
269900                                                                  WTGSDR30
270000*          ITBC-46461: Bei anonymen Depots, die keine Kundendaten WTGSDR30
270100*          haben, ist auch keine Post-Adresse vorhanden.          WTGSDR30
270200*          --> Beleg nur im Evis                                  WTGSDR30
270300           MOVE     KC-AUS03            TO    HF-O-DDN            WTGSDR30
270400           IF       SQLCODE             =     ZERO                WTGSDR30
270500           AND      AKUN-EMAIL          =     SPACES              WTGSDR30
270600           AND      AVDI-PRIVAT-N                                 WTGSDR30
270700           THEN                                                   WTGSDR30
270800*            Physischer Belegversand da Kundendaten,              WTGSDR30
270900*            aber keine EMail-Adresse, vorhanden ist.             WTGSDR30
271000             MOVE KC-AUS02              TO    HF-O-DDN            WTGSDR30
271100           END-IF                                                 WTGSDR30
271200                                                                  WTGSDR30
271300*           IF       SQLCODE             =    +100                WTGSDR30
271400*           THEN                                                  WTGSDR30
271500*             MOVE   KC-AUS02            TO    HF-O-DDN           WTGSDR30
271600*           END-IF                                                WTGSDR30
271700       END-EVALUATE                                               WTGSDR30
271800     END-IF                                                       WTGSDR30
271900                                                                  WTGSDR30
272000**** SICHERN FÜR AUSGABE:                                         WTGSDR30
272100     MOVE     HF-DDN   TO  HF-SDR-FILE                            WTGSDR30
272200     .                                                            WTGSDR30
272300                                                                  WTGSDR30
272400 ERM-FILE-BAT-END.                                                WTGSDR30
272500     EXIT.                                                        WTGSDR30
272600     EJECT                                                        WTGSDR30
272700*                                                                 WTGSDR30
272800***      AUSGABEFILE ERMITTELN (HF-O-DDN) FÜR ONLINE-VA           WTGSDR30
272900*                                                                 WTGSDR30
273000     SKIP2                                                        WTGSDR30
273100 ERM-FILE-ONL                                                     WTGSDR30
273200     SECTION.                                                     WTGSDR30
273300                                                                  WTGSDR30
273400     MOVE   KC-AUS01   TO  HF-O-DDN                               WTGSDR30
273500     .                                                            WTGSDR30
273600                                                                  WTGSDR30
273700 ERM-FILE-ONL-END.                                                WTGSDR30
273800     EXIT.                                                        WTGSDR30
273900     EJECT                                                        WTGSDR30
274000*                                                                 WTGSDR30
274100***      GGF. VA-GRUPPE KORRIGIEREN                               WTGSDR30
274200*                                                                 WTGSDR30
274300     SKIP2                                                        WTGSDR30
274400 KORRIGIEREN-GRUPPE                                               WTGSDR30
274500     SECTION.                                                     WTGSDR30
274600                                                                  WTGSDR30
274700     EVALUATE TRUE                                                WTGSDR30
274800     WHEN     HF-VERS                     =  KC-X7                WTGSDR30
274900     AND      MAND-ID       OF  WGP4INFO  =  KC-PSK               WTGSDR30
275000     AND      BELEGBERICHT  OF  WGP4INFO  =  KC-BEL               WTGSDR30
275100       MOVE   KC-KGL        TO  HF-GRUPPE-3                       WTGSDR30
275200                                                                  WTGSDR30
275300     WHEN     OTHER                                               WTGSDR30
275400       MOVE   TVGRU(TV-I)   TO  HF-GRUPPE-3                       WTGSDR30
275500     END-EVALUATE                                                 WTGSDR30
275600                                                                  WTGSDR30
275700     .                                                            WTGSDR30
275800                                                                  WTGSDR30
275900 KORRIGIEREN-GRUPPE-END.                                          WTGSDR30
276000     EXIT.                                                        WTGSDR30
276100     EJECT                                                        WTGSDR30
276200*                                                                 WTGSDR30
276300***      GGF. PLZ KORRIGIEREN                                     WTGSDR30
276400*                                                                 WTGSDR30
276500     SKIP2                                                        WTGSDR30
276600 KORRIGIEREN-PLZ                                                  WTGSDR30
276700     SECTION.                                                     WTGSDR30
276800                                                                  WTGSDR30
276900     EVALUATE HF-VERS                                             WTGSDR30
277000     WHEN  KC-43      MOVE   KC-RE               TO  HF-PLZ       WTGSDR30
277100     WHEN  KC-44      MOVE   KC-KP               TO  HF-PLZ       WTGSDR30
277200     WHEN  KC-45      MOVE   KC-MVSS             TO  HF-PLZ       WTGSDR30
277300     WHEN  KC-48      MOVE   KC-TAW              TO  HF-PLZ       WTGSDR30
277400     WHEN  KC-X8      MOVE   SPACES              TO  HF-PLZ       WTGSDR30
277500     END-EVALUATE                                                 WTGSDR30
277600                                                                  WTGSDR30
277700     EVALUATE HF-PLZ  ALSO  MAND-ID OF WGP4INFO                   WTGSDR30
277800     WHEN  KC-1916    ALSO  KC-PSK  MOVE KC-036  TO  HF-PLZ       WTGSDR30
277900     WHEN  KC-1911    ALSO  KC-PSK  MOVE KC-037  TO  HF-PLZ       WTGSDR30
278000     WHEN  KC-1921    ALSO  KC-PSK  MOVE KC-040  TO  HF-PLZ       WTGSDR30
278100     WHEN  KC-1915    ALSO  KC-PSK  MOVE KC-041  TO  HF-PLZ       WTGSDR30
278200     WHEN  KC-1913    ALSO  KC-PSK  MOVE KC-044  TO  HF-PLZ       WTGSDR30
278300     WHEN  KC-1907    ALSO  KC-PSK  MOVE KC-050  TO  HF-PLZ       WTGSDR30
278400     WHEN  KC-1905    ALSO  KC-PSK  MOVE KC-054  TO  HF-PLZ       WTGSDR30
278500     WHEN  KC-1914    ALSO  KC-PSK  MOVE KC-069  TO  HF-PLZ       WTGSDR30
278600     WHEN  KC-1912    ALSO  KC-PSK  MOVE KC-070  TO  HF-PLZ       WTGSDR30
278700     WHEN  KC-1918    ALSO  KC-PSK  MOVE KC-071  TO  HF-PLZ       WTGSDR30
278800     WHEN  KC-1815    ALSO  KC-PSK  MOVE KC-072  TO  HF-PLZ       WTGSDR30
278900     WHEN  KC-1919    ALSO  KC-PSK  MOVE KC-100  TO  HF-PLZ       WTGSDR30
279000     WHEN  KC-1909    ALSO  KC-PSK  MOVE KC-171  TO  HF-PLZ       WTGSDR30
279100     WHEN  KC-1920    ALSO  KC-PSK  MOVE KC-274  TO  HF-PLZ       WTGSDR30
279200     WHEN  KC-1930    ALSO  KC-PSK  MOVE KC-276  TO  HF-PLZ       WTGSDR30
279300     WHEN  KC-1970    ALSO  KC-PSK  MOVE KC-381  TO  HF-PLZ       WTGSDR30
279400     WHEN  KC-1940    ALSO  KC-PSK  MOVE KC-434  TO  HF-PLZ       WTGSDR30
279500     WHEN  KC-1950    ALSO  KC-PSK  MOVE KC-570  TO  HF-PLZ       WTGSDR30
279600     WHEN  KC-1960    ALSO  KC-PSK  MOVE KC-668  TO  HF-PLZ       WTGSDR30
279700     WHEN  KC-1967    ALSO  KC-PSK  MOVE KC-712  TO  HF-PLZ       WTGSDR30
279800     WHEN  KC-1980    ALSO  KC-PSK  MOVE KC-860  TO  HF-PLZ       WTGSDR30
279900     WHEN  KC-1990    ALSO  KC-PSK  MOVE KC-963  TO  HF-PLZ       WTGSDR30
280000                                                                  WTGSDR30
280100     WHEN  SPACES     ALSO  KC-PSK  MOVE KC-TAKP TO  HF-PLZ       WTGSDR30
280200     WHEN  SPACES     ALSO   ANY,                                 WTGSDR30
280300     WHEN  KC-001     ALSO   ANY    MOVE KC-TAW  TO  HF-PLZ       WTGSDR30
280400     END-EVALUATE                                                 WTGSDR30
280500     .                                                            WTGSDR30
280600                                                                  WTGSDR30
280700 KORRIGIEREN-PLZ-END.                                             WTGSDR30
280800     EXIT.                                                        WTGSDR30
280900     EJECT                                                        WTGSDR30
281000**** ************************************************************ WTGSDR30
281100***      ROUTINEN ZU "AUSGEBEN-CURSOR-DATEN"                      WTGSDR30
281200**** ************************************************************ WTGSDR30
281300     SKIP2                                                        WTGSDR30
281400*                                                                 WTGSDR30
281500***      UMSCHLÜSSELN GRUPPE IN 2-STELLIGEN WERT                  WTGSDR30
281600*                                                                 WTGSDR30
281700     SKIP2                                                        WTGSDR30
281800 UMSCHLUESSELN-GRUPPE                                             WTGSDR30
281900     SECTION.                                                     WTGSDR30
282000                                                                  WTGSDR30
282100     EVALUATE  HF-GRUPPE-3                                        WTGSDR30
282200     WHEN   KC-ERR    MOVE  :ERR:   TO  HF-GRUPPE-2               WTGSDR30
282300     WHEN   KC-KST    MOVE  :KST:   TO  HF-GRUPPE-2               WTGSDR30
282400     WHEN   KC-NKV    MOVE  :NKV:   TO  HF-GRUPPE-2               WTGSDR30
282500     WHEN   KC-PST    MOVE  :PST:   TO  HF-GRUPPE-2               WTGSDR30
282600     WHEN   KC-EUR    MOVE  :EUR:   TO  HF-GRUPPE-2               WTGSDR30
282700     WHEN   KC-UPT    MOVE  :UPT:   TO  HF-GRUPPE-2               WTGSDR30
282800     WHEN   KC-SON    MOVE  :SON:   TO  HF-GRUPPE-2               WTGSDR30
282900     WHEN   KC-EXP    MOVE  :EXP:   TO  HF-GRUPPE-2               WTGSDR30
283000     WHEN   KC-KGL    MOVE  :KGL:   TO  HF-GRUPPE-2               WTGSDR30
283100     WHEN   KC-NGK    MOVE  :NGK:   TO  HF-GRUPPE-2               WTGSDR30
283200     WHEN   OTHER     MOVE  SPACES  TO  HF-GRUPPE-2               WTGSDR30
283300     END-EVALUATE                                                 WTGSDR30
283400     .                                                            WTGSDR30
283500                                                                  WTGSDR30
283600 UMSCHLUESSELN-GRUPPE-END.                                        WTGSDR30
283700     EXIT.                                                        WTGSDR30
283800     EJECT                                                        WTGSDR30
283900*                                                                 WTGSDR30
284000***      ERSTELLEN SUROGAT AUS ADRESSE1-ADRESSE6                  WTGSDR30
284100*                                                                 WTGSDR30
284200     SKIP2                                                        WTGSDR30
284300 ERSTELLEN-ADRESSSUROGAT                                          WTGSDR30
284400     SECTION.                                                     WTGSDR30
284500                                                                  WTGSDR30
284600     MOVE      ADRESSE1             TO  HF-ADR1                   WTGSDR30
284700     MOVE      ADRESSE2             TO  HF-ADR2                   WTGSDR30
284800     MOVE      ADRESSE3             TO  HF-ADR3                   WTGSDR30
284900     MOVE      ADRESSE4             TO  HF-ADR4                   WTGSDR30
285000     MOVE      ADRESSE5             TO  HF-ADR5                   WTGSDR30
285100     MOVE      ADRESSE6             TO  HF-ADR6                   WTGSDR30
285200                                                                  WTGSDR30
285300     SET       HF-KEY               TO  ADDRESS OF HF-ADR         WTGSDR30
285400     MOVE      210                  TO  HF-LEN                    WTGSDR30
285500     MOVE      ZERO                 TO  HF-INITVAL                WTGSDR30
285600                                        HF-HASH                   WTGSDR30
285700                                                                  WTGSDR30
285800     PERFORM   AUFRUF-DCHASH64                                    WTGSDR30
285900                                                                  WTGSDR30
286000     MOVE      HF-HASH-CHAR         TO  SDR10-ADRESSE             WTGSDR30
286100     .                                                            WTGSDR30
286200                                                                  WTGSDR30
286300 ERSTELLEN-ADRESSSUROGAT-END.                                     WTGSDR30
286400     EXIT.                                                        WTGSDR30
286500     EJECT                                                        WTGSDR30
286600*                                                                 WTGSDR30
286700***      AUFBEREITEN SPRACHE                                      WTGSDR30
286800*                                                                 WTGSDR30
286900     SKIP2                                                        WTGSDR30
287000 AUFBEREITEN-SPRACHE                                              WTGSDR30
287100     SECTION.                                                     WTGSDR30
287200                                                                  WTGSDR30
287300     MOVE       SPRACHE OF WGP4RADR  TO  HF-SPRACHE               WTGSDR30
287400                                                                  WTGSDR30
287500     IF         NOT SPRACHE-OKAY                                  WTGSDR30
287600     THEN                                                         WTGSDR30
287700       MOVE     KC-D                 TO  HF-SPRACHE               WTGSDR30
287800       PERFORM  ERR-SPRACHE                                       WTGSDR30
287900     END-IF                                                       WTGSDR30
288000     .                                                            WTGSDR30
288100                                                                  WTGSDR30
288200 AUFBEREITEN-SPRACHE-END.                                         WTGSDR30
288300     EXIT.                                                        WTGSDR30
288400     EJECT                                                        WTGSDR30
288500*                                                                 WTGSDR30
288600***      AUSGEBEN STEUERDATEN FÜR ARCHIVIERUNG 'COLD'             WTGSDR30
288700***      WIRD VOR DEM 1. SATZ DES JEW. DRUCKS AUSGEGEBEN.         WTGSDR30
288800***      REIHF., STRUKTNR.:=0; DETAILDAT:=COLD-STEUERDATEN;       WTGSDR30
288900***      RESTLICHE FELDER UNVERÄNDERT                             WTGSDR30
289000*                                                                 WTGSDR30
289100     SKIP2                                                        WTGSDR30
289200*                                                                 WTGSDR30
289300***      Ausgeben Header-Satz                                     WTGSDR30
289400***      AUSGEBEN DATEN FÜR ARCHIVIERUNG 'COLD'                   WTGSDR30
289500*                                                                 WTGSDR30
289600     SKIP2                                                        WTGSDR30
289700 CHK-AUSGEBEN-COLD                                                WTGSDR30
289800     SECTION.                                                     WTGSDR30
289900                                                                  WTGSDR30
290000     IF         COLD-J                                            WTGSDR30
290100     THEN                                                         WTGSDR30
290200       MOVE     HF-COLD-DNR             TO  SDR10-DNR             WTGSDR30
290300       MOVE     ZERO                    TO  SDR10-REIHENFOLGE     WTGSDR30
290400       MOVE     ZERO                    TO  SDR10-STRUKTNR        WTGSDR30
290500                                                                  WTGSDR30
290600       MOVE     HF-COLD-SATZ            TO  SDR10-DETAILDAT-TXT   WTGSDR30
290700       MOVE     LENGTH OF HF-COLD-SATZ  TO  SDR10-DETAILDAT-LNG   WTGSDR30
290800*.MC.S @DEM-919/06.07.2017                                        WTGSDR30
290900* MOVE FOLLOWING FILE-PROCESSING INTO ERM-FILE-BAT                WTGSDR30
291000*                                                                 WTGSDR30
291100***  Bei Batch und Belegunterdrückung:                            WTGSDR30
291200*        Ausgabe nach AUS17 bis AUS20                             WTGSDR30
291300****                                                              WTGSDR30
291400****   SET ELBE-N TO TRUE                                         WTGSDR30
291500****                                                              WTGSDR30
291600****   IF  K01RPID = SPACES                                       WTGSDR30
291700****   THEN                                                       WTGSDR30
291800****     PERFORM    PRUEFEN-BEUN                                  WTGSDR30
291900****                                                              WTGSDR30
292000****     IF         BEUN-J                                        WTGSDR30
292100****     THEN                                                     WTGSDR30
292200****       PERFORM  PRUEFEN-BEUN-AUSN                             WTGSDR30
292300****                                                              WTGSDR30
292400****       IF       BEUN-J                                        WTGSDR30
292500****       THEN                                                   WTGSDR30
292600****         SET    ELBE-J              TO TRUE                   WTGSDR30
292700****       END-IF                                                 WTGSDR30
292800****     END-IF                                                   WTGSDR30
292900****                                                              WTGSDR30
293000****   END-IF                                                     WTGSDR30
293100****                                                              WTGSDR30
293200****   IF  ELBE-J                                                 WTGSDR30
293300****   THEN                                                       WTGSDR30
293400****     MOVE     KC-AUS05              TO HF-O-DDN               WTGSDR30
293500****     MOVE     HF-DDN                TO SDR10-FILE             WTGSDR30
293600****   END-IF                                                     WTGSDR30
293700*                                                                 WTGSDR30
293800*** STRO-Belege Easybank generell auf AUS20 ausgeben              WTGSDR30
293900*                                                                 WTGSDR30
294000****                                                              WTGSDR30
294100****   IF       PDF-J                                             WTGSDR30
294200****   THEN                                                       WTGSDR30
294300****     PERFORM  WRITE-FILE-PDF                                  WTGSDR30
294400****     IF       KUVERT-FAX                                      WTGSDR30
294500****     THEN                                                     WTGSDR30
294600****        PERFORM  BEF-SCHREIBEN-AUSXX                          WTGSDR30
294700****     END-IF                                                   WTGSDR30
294800****   ELSE                                                       WTGSDR30
294900****     PERFORM  BEF-SCHREIBEN-AUSXX                             WTGSDR30
295000****   END-IF                                                     WTGSDR30
295100****                                                              WTGSDR30
295200       PERFORM  BEF-SCHREIBEN-AUSXX                               WTGSDR30
295300*.MC.E @DEM-919/06.07.2017                                        WTGSDR30
295400       SET      COLD-N            TO  TRUE                        WTGSDR30
295500     END-IF                                                       WTGSDR30
295600     .                                                            WTGSDR30
295700                                                                  WTGSDR30
295800 CHK-AUSGEBEN-COLD-END.                                           WTGSDR30
295900     EXIT.                                                        WTGSDR30
296000     EJECT                                                        WTGSDR30
296100*                                                                 WTGSDR30
296200***      BEFÜLLEN STEUERDATEN FÜR ARCHIVIERUNG 'COLD'             WTGSDR30
296300*                                                                 WTGSDR30
296400     SKIP2                                                        WTGSDR30
296500 BEF-COLD-SATZ                                                    WTGSDR30
296600     SECTION.                                                     WTGSDR30
296700                                                                  WTGSDR30
296800     MOVE       REPORT-ID OF WGP4INFO  TO  HF-COLD-RID            WTGSDR30
296900                                                                  WTGSDR30
297000**** ABWEICHENDE BEFÜLLUNG FÜR DEBC/INDUCEMENTS:                  WTGSDR30
297100     EVALUATE   UEBERGEORDNETERBEL                                WTGSDR30
297200     WHEN      'DEBC'                                             WTGSDR30
297300       MOVE    'ZUWE'                  TO  HF-COLD-PBTYP          WTGSDR30
297400       MOVE    'ABRE'                  TO  HF-COLD-BTYP           WTGSDR30
297500       MOVE    'ZUWE'                  TO  HF-COLD-KUERZEL        WTGSDR30
297600                                                                  WTGSDR30
297700     WHEN       OTHER                                             WTGSDR30
297800       MOVE     UEBERGEORDNETERBEL     TO  HF-COLD-PBTYP          WTGSDR30
297900       MOVE     BELEGTYP               TO  HF-COLD-BTYP           WTGSDR30
298000       MOVE     KUERZEL                TO  HF-COLD-KUERZEL        WTGSDR30
298100     END-EVALUATE                                                 WTGSDR30
298200                                                                  WTGSDR30
298300     MOVE       HF-GRUPPE-3            TO  HF-COLD-PORTOGRU       WTGSDR30
298400                                                                  WTGSDR30
298500*    BEI COLD BLEIBT DER BELEGTYP WIE IM GEOS:                    WTGSDR30
298600     IF         HF-COLD-BTYP           =   KC-ASPL                WTGSDR30
298700     THEN                                                         WTGSDR30
298800       MOVE     KC-ASP                 TO  HF-COLD-BTYP           WTGSDR30
298900     END-IF                                                       WTGSDR30
299000                                                                  WTGSDR30
299100     IF         HF-COLD-BTYP           =   KC-FABE                WTGSDR30
299200     THEN                                                         WTGSDR30
299300       MOVE     KC-FAB                 TO  HF-COLD-BTYP           WTGSDR30
299400     END-IF                                                       WTGSDR30
299500                                                                  WTGSDR30
299600     IF         BLWESCHL-DNR-I         =   KC-V                   WTGSDR30
299700     THEN                                                         WTGSDR30
299800       PERFORM  CONV-STR-NUM                                      WTGSDR30
299900       IF  HF-COLD-DNR =  ZEROES                                  WTGSDR30
300000       THEN                                                       WTGSDR30
300100         MOVE     BLWESCHL-DNR         TO  HF-DBL-X               WTGSDR30
300200         COMPUTE  HF-COLD-DNR ROUNDED  =   HF-DBL                 WTGSDR30
300300       END-IF                                                     WTGSDR30
300400     ELSE                                                         WTGSDR30
300500       MOVE     ZERO                   TO  HF-COLD-DNR            WTGSDR30
300600     END-IF                                                       WTGSDR30
300700                                                                  WTGSDR30
300800     EVALUATE   TRUE                                              WTGSDR30
300900     WHEN       NOT (BLWESCHL-ORGC     =   SPACES OR LOW-VALUE)   WTGSDR30
301000       MOVE     BLWESCHL-ORGC          TO  HF-COLD-OE             WTGSDR30
301100                                                                  WTGSDR30
301200     WHEN       OTHER                                             WTGSDR30
301300       MOVE     MAND-ID    OF WGP4INFO TO  MAND-ID OF WG4DEPOT    WTGSDR30
301400       MOVE     HF-COLD-DNR            TO  NUMMER  OF WG4DEPOT    WTGSDR30
301500       PERFORM  SELECT-WG4DEPOT                                   WTGSDR30
301600                                                                  WTGSDR30
301700       IF       NOT SEL-WG4DEPOT-OK                               WTGSDR30
301800       AND      MAND-ID    OF WGP4INFO =  'EASYBANK'              WTGSDR30
301900       THEN                                                       WTGSDR30
302000         MOVE  '036'                   TO  MAND-ID OF WG4DEPOT    WTGSDR30
302100         PERFORM  SELECT-WG4DEPOT                                 WTGSDR30
302200         IF       SEL-WG4DEPOT-OK                                 WTGSDR30
302300         THEN                                                     WTGSDR30
302400           SET    DEPOT-036-J          TO  TRUE                   WTGSDR30
302500         END-IF                                                   WTGSDR30
302600       END-IF                                                     WTGSDR30
302700                                                                  WTGSDR30
302800       IF       SEL-WG4DEPOT-OK                                   WTGSDR30
302900       THEN                                                       WTGSDR30
303000         MOVE   ORGEH-CODE OF WG4DEPOT TO  HF-COLD-OE             WTGSDR30
303100       END-IF                                                     WTGSDR30
303200     END-EVALUATE                                                 WTGSDR30
303300                                                                  WTGSDR30
303400     .                                                            WTGSDR30
303500                                                                  WTGSDR30
303600 BEF-COLD-SATZ-END.                                               WTGSDR30
303700     EXIT.                                                        WTGSDR30
303800     EJECT                                                        WTGSDR30
303900*                                                                 WTGSDR30
304000***      CONVERTS STRING BLWESCHL-DNR TO NUMERIC                  WTGSDR30
304100*                                                                 WTGSDR30
304200 CONV-STR-NUM                                                     WTGSDR30
304300     SECTION.                                                     WTGSDR30
304400                                                                  WTGSDR30
304500     SET  HF-DNR-FND-SW-N                     TO  TRUE            WTGSDR30
304600     MOVE ZEROES                              TO  HF-COLD-DNR     WTGSDR30
304700     MOVE 1                                   TO  HF-DNR-CTR      WTGSDR30
304800                                                                  WTGSDR30
304900     PERFORM UNTIL HF-DNR-FND-SW-Y                                WTGSDR30
305000         EVALUATE TRUE                                            WTGSDR30
305100             WHEN BLWESCHL-DNR(1:1)          NOT  NUMERIC         WTGSDR30
305200*                 * DEPOT NUMBER'S FORMAT IS COMP-2               WTGSDR30
305300                  SET  HF-DNR-FND-SW-Y        TO  TRUE            WTGSDR30
305400                                                                  WTGSDR30
305500             WHEN HF-DNR-CTR > 11                                 WTGSDR30
305600*                 * DEPOT NUMBER IS MOVED TO OUTPUT               WTGSDR30
305700                  COMPUTE HF-DNR-CTR-1 = HF-DNR-CTR - 1           WTGSDR30
305800                                                                  WTGSDR30
305900                  MOVE  BLWESCHL-DNR(1:HF-DNR-CTR-1)              WTGSDR30
306000                    TO  HF-COLD-DNR-X                             WTGSDR30
306100                                                                  WTGSDR30
306200                  SET   HF-DNR-FND-SW-Y       TO  TRUE            WTGSDR30
306300                                                                  WTGSDR30
306400             WHEN BLWESCHL-DNR(HF-DNR-CTR:1) NOT  NUMERIC         WTGSDR30
306500*                 * DEPOT NUMBER IS MOVED TO OUTPUT(LENGHT < 11)  WTGSDR30
306600                  COMPUTE HF-DNR-CTR-1  = HF-DNR-CTR - 1          WTGSDR30
306700                  COMPUTE HF-DNR-CTR-ST = 12 - HF-DNR-CTR-1       WTGSDR30
306800                                                                  WTGSDR30
306900                  MOVE  BLWESCHL-DNR(1:HF-DNR-CTR-1)              WTGSDR30
307000                    TO  HF-COLD-DNR-X(HF-DNR-CTR-ST:HF-DNR-CTR-1) WTGSDR30
307100                                                                  WTGSDR30
307200                  SET   HF-DNR-FND-SW-Y       TO  TRUE            WTGSDR30
307300                                                                  WTGSDR30
307400             WHEN OTHER                                           WTGSDR30
307500*                 * CONTINUE TO THE NEXT CHAR FOR VERIFICATION    WTGSDR30
307600                  CONTINUE                                        WTGSDR30
307700                                                                  WTGSDR30
307800         END-EVALUATE                                             WTGSDR30
307900         ADD  1                               TO HF-DNR-CTR       WTGSDR30
308000     END-PERFORM                                                  WTGSDR30
308100                                                                  WTGSDR30
308200     CONTINUE.                                                    WTGSDR30
308300                                                                  WTGSDR30
308400 CONV-STR-NUM-EXIT.                                               WTGSDR30
308500     EXIT.                                                        WTGSDR30
308600     EJECT                                                        WTGSDR30
308700*                                                                 WTGSDR30
308800***      TABELLE BELEGUNTERDRÜCKUNGEN AUFBAUEN                    WTGSDR30
308900*                                                                 WTGSDR30
309000     SKIP2                                                        WTGSDR30
309100 AUFBAUEN-BEUN-TAB                                                WTGSDR30
309200     SECTION.                                                     WTGSDR30
309300                                                                  WTGSDR30
309400     PERFORM      OPEN-CUR-BEUN                                   WTGSDR30
309500                                                                  WTGSDR30
309600     PERFORM      FETCH-CUR-BEUN                                  WTGSDR30
309700                                                                  WTGSDR30
309800     IF           SQLCODE           =   ZERO                      WTGSDR30
309900     THEN                                                         WTGSDR30
310000       MOVE       STDA-KEY OF WGM4STDA  TO  STDA-KEY-ALT          WTGSDR30
310100     END-IF                                                       WTGSDR30
310200                                                                  WTGSDR30
310300     PERFORM      WITH TEST BEFORE                                WTGSDR30
310400     UNTIL        SQLCODE           =  +100                       WTGSDR30
310500                                                                  WTGSDR30
310600       EVALUATE   STDA-ANAME OF WGM4STDA                          WTGSDR30
310700         WHEN     KC-NAME                                         WTGSDR30
310800           MOVE   STDA-VALUE OF WGM4STDA  TO  ZTBUNAME            WTGSDR30
310900         WHEN     KC-GESCHAEFTSFALL                               WTGSDR30
311000           MOVE   STDA-VALUE OF WGM4STDA  TO  ZTBUGESCHFALL       WTGSDR30
311100         WHEN     KC-GESCHAEFTSART                                WTGSDR30
311200           MOVE   STDA-VALUE OF WGM4STDA  TO  ZTBUGESCHART        WTGSDR30
311300         WHEN     KC-ISIN                                         WTGSDR30
311400           MOVE   STDA-VALUE OF WGM4STDA  TO  ZTBUISIN            WTGSDR30
311500         WHEN     KC-MANDANT                                      WTGSDR30
311600           MOVE   STDA-VALUE OF WGM4STDA  TO  ZTBUMAND            WTGSDR30
311700         WHEN     KC-BETRAG-VON                                   WTGSDR30
311800           IF     STDA-VALUE OF WGM4STDA  =   SPACES              WTGSDR30
311900           THEN                                                   WTGSDR30
312000             MOVE -1,0E+20                TO  ZTBUBETRAGVON       WTGSDR30
312100           ELSE                                                   WTGSDR30
312200             MOVE STDA-VALUE OF WGM4STDA  TO  HF-01               WTGSDR30
312300             PERFORM    AUFRUF-DCNUMFLT                           WTGSDR30
312400             MOVE RF-01                   TO  ZTBUBETRAGVON       WTGSDR30
312500           END-IF                                                 WTGSDR30
312600         WHEN     KC-BETRAG-BIS                                   WTGSDR30
312700           IF     STDA-VALUE OF WGM4STDA  =   SPACES              WTGSDR30
312800           THEN                                                   WTGSDR30
312900             MOVE +1,0E+20                TO  ZTBUBETRAGBIS       WTGSDR30
313000           ELSE                                                   WTGSDR30
313100             MOVE STDA-VALUE OF WGM4STDA  TO  HF-01               WTGSDR30
313200             PERFORM    AUFRUF-DCNUMFLT                           WTGSDR30
313300             MOVE RF-01                   TO  ZTBUBETRAGBIS       WTGSDR30
313400           END-IF                                                 WTGSDR30
313500         WHEN     KC-OE                                           WTGSDR30
313600           MOVE   STDA-VALUE OF WGM4STDA  TO  ZTBUOE              WTGSDR30
313700         WHEN     KC-DEPOTNUMMER                                  WTGSDR30
313800           IF     STDA-VALUE OF WGM4STDA  =   SPACES              WTGSDR30
313900           THEN                                                   WTGSDR30
314000             MOVE ZERO                    TO  ZTBUDEPOTNR         WTGSDR30
314100           ELSE                                                   WTGSDR30
314200             MOVE STDA-VALUE OF WGM4STDA  TO  HF-01               WTGSDR30
314300             PERFORM    AUFRUF-DCNUMFLT                           WTGSDR30
314400             MOVE RF-01                   TO  ZTBUDEPOTNR         WTGSDR30
314500           END-IF                                                 WTGSDR30
314600         WHEN     KC-KONTONUMMER                                  WTGSDR30
314700           IF     STDA-VALUE OF WGM4STDA  =   SPACES              WTGSDR30
314800           THEN                                                   WTGSDR30
314900             MOVE ZERO                    TO  ZTBUKONTONR         WTGSDR30
315000           ELSE                                                   WTGSDR30
315100             MOVE STDA-VALUE OF WGM4STDA  TO  HF-01               WTGSDR30
315200             PERFORM    AUFRUF-DCNUMFLT                           WTGSDR30
315300             MOVE RF-01                   TO  ZTBUKONTONR         WTGSDR30
315400           END-IF                                                 WTGSDR30
315500         WHEN     KC-VERWAHRART                                   WTGSDR30
315600           MOVE   STDA-VALUE OF WGM4STDA  TO  ZTBUVERWAHRART      WTGSDR30
315700         WHEN     KC-KURS                                         WTGSDR30
315800           IF     STDA-VALUE OF WGM4STDA  =   SPACES              WTGSDR30
315900           THEN                                                   WTGSDR30
316000             MOVE -1,0E+20                TO  ZTBUKURS            WTGSDR30
316100           ELSE                                                   WTGSDR30
316200             MOVE STDA-VALUE OF WGM4STDA  TO  HF-01               WTGSDR30
316300             PERFORM    AUFRUF-DCNUMFLT                           WTGSDR30
316400             MOVE RF-01                   TO  ZTBUKURS            WTGSDR30
316500           END-IF                                                 WTGSDR30
316600         WHEN     KC-GILT-VON                                     WTGSDR30
316700           MOVE   STDA-VALUE OF WGM4STDA  TO  ZTBUGILTVON         WTGSDR30
316800         WHEN     KC-GILT-BIS                                     WTGSDR30
316900           MOVE   STDA-VALUE OF WGM4STDA  TO  ZTBUGILTBIS         WTGSDR30
317000         WHEN     OTHER                                           WTGSDR30
317100           CONTINUE                                               WTGSDR30
317200       END-EVALUATE                                               WTGSDR30
317300                                                                  WTGSDR30
317400       PERFORM    FETCH-CUR-BEUN                                  WTGSDR30
317500                                                                  WTGSDR30
317600       IF         STDA-KEY OF WGM4STDA    NOT =  STDA-KEY-ALT     WTGSDR30
317700       OR         SQLCODE                  =    +100              WTGSDR30
317800       THEN                                                       WTGSDR30
317900         IF      (ZTBUGILTVON              <=    DT-TS-DATUM      WTGSDR30
318000         OR       ZTBUGILTVON              =     SPACES)          WTGSDR30
318100         AND     (ZTBUGILTBIS              >=    DT-TS-DATUM      WTGSDR30
318200         OR       ZTBUGILTBIS              =     SPACES)          WTGSDR30
318300         THEN                                                     WTGSDR30
318400           ADD    1                        TO    TBU-ANZ          WTGSDR30
318500           MOVE   TAB-BU-ZWI               TO    TAB-BU(TBU-ANZ)  WTGSDR30
318600         END-IF                                                   WTGSDR30
318700         MOVE     STDA-KEY OF WGM4STDA     TO    STDA-KEY-ALT     WTGSDR30
318800         INITIALIZE  TAB-BU-ZWI                                   WTGSDR30
318900       END-IF                                                     WTGSDR30
319000                                                                  WTGSDR30
319100     END-PERFORM                                                  WTGSDR30
319200                                                                  WTGSDR30
319300     PERFORM      CLOSE-CUR-BEUN                                  WTGSDR30
319400     .                                                            WTGSDR30
319500                                                                  WTGSDR30
319600 AUFBAUEN-BEUN-TAB-END.                                           WTGSDR30
319700     EXIT.                                                        WTGSDR30
319800     EJECT                                                        WTGSDR30
319900*                                                                 WTGSDR30
320000***      TABELLE BELEGUNTERDRÜCKUNGEN AUSNAHMEN AUFBAUEN          WTGSDR30
320100*                                                                 WTGSDR30
320200     SKIP2                                                        WTGSDR30
320300 AUFBAUEN-BEUN-AUSN-TAB                                           WTGSDR30
320400     SECTION.                                                     WTGSDR30
320500                                                                  WTGSDR30
320600     PERFORM      OPEN-CUR-BEUN-AUSN                              WTGSDR30
320700                                                                  WTGSDR30
320800     MOVE         ZERO                TO  TBUA-ANZ                WTGSDR30
320900                                                                  WTGSDR30
321000     PERFORM      FETCH-CUR-BEUN-AUSN                             WTGSDR30
321100                                                                  WTGSDR30
321200     PERFORM      WITH TEST BEFORE                                WTGSDR30
321300     UNTIL        SQLCODE             =  +100                     WTGSDR30
321400                                                                  WTGSDR30
321500       ADD        1                   TO  TBUA-ANZ                WTGSDR30
321600                                                                  WTGSDR30
321700       MOVE       HF-GESCHAEFTSFALL   TO  TBUAGESCHFALL (TBUA-ANZ)WTGSDR30
321800                                                                  WTGSDR30
321900       MOVE       HF-OE               TO  TBUAOE        (TBUA-ANZ)WTGSDR30
322000                                                                  WTGSDR30
322100       MOVE       HF-DEPOTNUMMER      TO  HF-01                   WTGSDR30
322200       PERFORM    AUFRUF-DCNUMFLT                                 WTGSDR30
322300       MOVE       RF-01               TO  TBUADEPOTNR   (TBUA-ANZ)WTGSDR30
322400                                                                  WTGSDR30
322500       PERFORM    FETCH-CUR-BEUN-AUSN                             WTGSDR30
322600                                                                  WTGSDR30
322700     END-PERFORM                                                  WTGSDR30
322800                                                                  WTGSDR30
322900     PERFORM      CLOSE-CUR-BEUN-AUSN                             WTGSDR30
323000     .                                                            WTGSDR30
323100                                                                  WTGSDR30
323200 AUFBAUEN-BEUN-AUSN-TAB-END.                                      WTGSDR30
323300     EXIT.                                                        WTGSDR30
323400     EJECT                                                        WTGSDR30
323500*                                                                 WTGSDR30
323600***  PRÜFEN BELEGUNTERDRÜCKUNG                                    WTGSDR30
323700*                                                                 WTGSDR30
323800 PRUEFEN-BEUN                                                     WTGSDR30
323900     SECTION.                                                     WTGSDR30
324000                                                                  WTGSDR30
324100     MOVE        UEBERGEORDNETERBEL  TO HF-UEBERGEORDNETERBEL     WTGSDR30
324200     INITIALIZE  WGP4BEUN                                         WTGSDR30
324300     IF          WGP4BEUN-J                                       WTGSDR30
324400     THEN                                                         WTGSDR30
324500       PERFORM   SELECT-BEUN                                      WTGSDR30
324600     ELSE                                                         WTGSDR30
324700       MOVE      ZERO                TO SQLCODE                   WTGSDR30
324800     END-IF                                                       WTGSDR30
324900                                                                  WTGSDR30
325000     IF          SQLCODE             =  ZERO                      WTGSDR30
325100     THEN                                                         WTGSDR30
325200       SET       BEUN-N              TO TRUE                      WTGSDR30
325300       MOVE      HF-BEUN             TO HF-BEUN-X                 WTGSDR30
325400                                                                  WTGSDR30
325500       SET       TBU-I               TO 1                         WTGSDR30
325600       PERFORM   WITH TEST BEFORE                                 WTGSDR30
325700       UNTIL     TBU-I               >  TBU-ANZ                   WTGSDR30
325800       OR        BEUN-J                                           WTGSDR30
325900         EVALUATE  UEBERGEORDNETERBEL                             WTGSDR30
326000           WHEN    KC-ABRE                                        WTGSDR30
326100             SET   BEUN-ABRE         TO TRUE                      WTGSDR30
326200           WHEN    KC-ASPL                                        WTGSDR30
326300             SET   BEUN-ASPL         TO TRUE                      WTGSDR30
326400           WHEN    KC-VAAB                                        WTGSDR30
326500             SET   BEUN-VAAB         TO TRUE                      WTGSDR30
326600           WHEN    KC-STRO                                        WTGSDR30
326700             SET   BEUN-STRO         TO TRUE                      WTGSDR30
326800           WHEN    OTHER                                          WTGSDR30
326900*            ES WIRD KEINE PRÜFUNG DURCHGEFÜHRT                   WTGSDR30
327000             SET   BEUN-J            TO TRUE                      WTGSDR30
327100         END-EVALUATE                                             WTGSDR30
327200         MOVE    HF-BEUN             TO HF-BEUN-X                 WTGSDR30
327300         IF      TBUGESCHFALL(TBU-I) =  HF-UEBERGEORDNETERBEL     WTGSDR30
327400         OR      TBUGESCHFALL(TBU-I) =  BELEGTYP OF WGP4INFO      WTGSDR30
327500         THEN                                                     WTGSDR30
327600           SET     BEUN-FALL-J       TO TRUE                      WTGSDR30
327700           PERFORM PRUEFEN-BEUN-KRITERIEN                         WTGSDR30
327800         END-IF                                                   WTGSDR30
327900         SET     TBU-I               UP BY 1                      WTGSDR30
328000       END-PERFORM                                                WTGSDR30
328100     END-IF                                                       WTGSDR30
328200     .                                                            WTGSDR30
328300                                                                  WTGSDR30
328400 PRUEFEN-BEUN-END.                                                WTGSDR30
328500     EXIT.                                                        WTGSDR30
328600     EJECT                                                        WTGSDR30
328700*                                                                 WTGSDR30
328800***  PRÜFEN BELEGUNTERDRÜCKUNG  EINZELNE KRITERIEN                WTGSDR30
328900*                                                                 WTGSDR30
329000 PRUEFEN-BEUN-KRITERIEN                                           WTGSDR30
329100     SECTION.                                                     WTGSDR30
329200                                                                  WTGSDR30
329300     IF    (TBUGESCHART  (TBU-I)  = GESCHAEFTSART OF WGP4BEUN     WTGSDR30
329400     OR     TBUGESCHART  (TBU-I)  = SPACES)                       WTGSDR30
329500     AND    BEUN-ART-N                                            WTGSDR30
329600     THEN                                                         WTGSDR30
329700       SET  BEUN-ART-J                TO TRUE                     WTGSDR30
329800     END-IF                                                       WTGSDR30
329900                                                                  WTGSDR30
330000     IF    (TBUISIN      (TBU-I)  = ISIN          OF WGP4BEUN     WTGSDR30
330100     OR     TBUISIN      (TBU-I)  = SPACES)                       WTGSDR30
330200     AND    BEUN-ISIN-N                                           WTGSDR30
330300     THEN                                                         WTGSDR30
330400       SET  BEUN-ISIN-J               TO TRUE                     WTGSDR30
330500     END-IF                                                       WTGSDR30
330600                                                                  WTGSDR30
330700     IF    (TBUMAND      (TBU-I)  = MAND-ID       OF WGP4INFO     WTGSDR30
330800     OR     TBUMAND      (TBU-I)  = SPACES)                       WTGSDR30
330900     AND    BEUN-MAND-N                                           WTGSDR30
331000     THEN                                                         WTGSDR30
331100       SET  BEUN-MAND-J               TO TRUE                     WTGSDR30
331200     END-IF                                                       WTGSDR30
331300                                                                  WTGSDR30
331400     IF    (BETRAG OF WGP4BEUN  >= TBUBETRAGVON(TBU-I)            WTGSDR30
331500     AND    BETRAG OF WGP4BEUN  <= TBUBETRAGBIS(TBU-I))           WTGSDR30
331600     AND    BEUN-BETRAG-N                                         WTGSDR30
331700     THEN                                                         WTGSDR30
331800       SET  BEUN-BETRAG-J             TO TRUE                     WTGSDR30
331900     END-IF                                                       WTGSDR30
332000                                                                  WTGSDR30
332100     IF    (TBUOE        (TBU-I)  = OE            OF WGP4BEUN     WTGSDR30
332200     OR     TBUOE        (TBU-I)  = SPACES)                       WTGSDR30
332300     AND    BEUN-OE-N                                             WTGSDR30
332400     THEN                                                         WTGSDR30
332500       SET  BEUN-OE-J                 TO TRUE                     WTGSDR30
332600     END-IF                                                       WTGSDR30
332700                                                                  WTGSDR30
332800     IF    (TBUDEPOTNR   (TBU-I)  = DEPOTNR       OF WGP4BEUN     WTGSDR30
332900     OR     TBUDEPOTNR   (TBU-I)  = ZERO)                         WTGSDR30
333000     AND    BEUN-DNR-N                                            WTGSDR30
333100     THEN                                                         WTGSDR30
333200       SET  BEUN-DNR-J                TO TRUE                     WTGSDR30
333300     END-IF                                                       WTGSDR30
333400                                                                  WTGSDR30
333500     IF    (TBUKONTONR   (TBU-I)  = KONTONR       OF WGP4BEUN     WTGSDR30
333600     OR     TBUKONTONR   (TBU-I)  = ZERO)                         WTGSDR30
333700     AND    BEUN-KNR-N                                            WTGSDR30
333800     THEN                                                         WTGSDR30
333900       SET  BEUN-KNR-J                TO TRUE                     WTGSDR30
334000     END-IF                                                       WTGSDR30
334100                                                                  WTGSDR30
334200     IF    (TBUVERWAHRART(TBU-I)  = VERWAHRART    OF WGP4BEUN     WTGSDR30
334300     OR     TBUVERWAHRART(TBU-I)  = SPACES)                       WTGSDR30
334400     AND    BEUN-VERW-N                                           WTGSDR30
334500     THEN                                                         WTGSDR30
334600       SET  BEUN-VERW-J               TO TRUE                     WTGSDR30
334700     END-IF                                                       WTGSDR30
334800                                                                  WTGSDR30
334900     IF    (TBUKURS      (TBU-I)  > KURS          OF WGP4BEUN     WTGSDR30
335000     OR     TBUKURS      (TBU-I)  = -1,0E+20)                     WTGSDR30
335100     AND    BEUN-KURS-N                                           WTGSDR30
335200     THEN                                                         WTGSDR30
335300       SET  BEUN-KURS-J               TO TRUE                     WTGSDR30
335400     END-IF                                                       WTGSDR30
335500                                                                  WTGSDR30
335600     MOVE   HF-BEUN-X                 TO HF-BEUN                  WTGSDR30
335700     .                                                            WTGSDR30
335800                                                                  WTGSDR30
335900 PRUEFEN-BEUN-KRITERIEN-END.                                      WTGSDR30
336000     EXIT.                                                        WTGSDR30
336100     EJECT                                                        WTGSDR30
336200*                                                                 WTGSDR30
336300***      PRÜFEN, OB EINE AUSNAHME ZUR BELEGUNTERDRÜCKUNG VORHANDENWTGSDR30
336400*                                                                 WTGSDR30
336500     SKIP2                                                        WTGSDR30
336600 PRUEFEN-BEUN-AUSN                                                WTGSDR30
336700     SECTION.                                                     WTGSDR30
336800                                                                  WTGSDR30
336900     SET        BEUN-AUSN-N           TO TRUE                     WTGSDR30
337000     MOVE       HF-BEUN-AUSN          TO HF-BEUN-AUSN-X           WTGSDR30
337100                                                                  WTGSDR30
337200     SET        TBUA-I                TO 1                        WTGSDR30
337300     PERFORM    WITH TEST BEFORE                                  WTGSDR30
337400     UNTIL      TBUA-I                >  TBUA-ANZ                 WTGSDR30
337500     OR         BEUN-AUSN-J                                       WTGSDR30
337600                                                                  WTGSDR30
337700       SET      BEUN-AUSN-N           TO TRUE                     WTGSDR30
337800       MOVE     HF-BEUN-AUSN          TO HF-BEUN-AUSN-X           WTGSDR30
337900                                                                  WTGSDR30
338000       IF       TBUAGESCHFALL(TBUA-I) =  UEBERGEORDNETERBEL       WTGSDR30
338100       OR       TBUAGESCHFALL(TBUA-I) =  BELEGTYP                 WTGSDR30
338200       OR       TBUAGESCHFALL(TBUA-I) =  SPACES                   WTGSDR30
338300       THEN                                                       WTGSDR30
338400         SET    BEUN-AUSN-FALL-J      TO TRUE                     WTGSDR30
338500       END-IF                                                     WTGSDR30
338600                                                                  WTGSDR30
338700       IF       TBUAOE       (TBUA-I) =  OE          OF WGP4BEUN  WTGSDR30
338800       OR       TBUAOE       (TBUA-I) =  SPACES                   WTGSDR30
338900       THEN                                                       WTGSDR30
339000         SET    BEUN-AUSN-OE-J        TO TRUE                     WTGSDR30
339100       END-IF                                                     WTGSDR30
339200                                                                  WTGSDR30
339300       IF       TBUADEPOTNR  (TBUA-I) =  DEPOTNR     OF WGP4BEUN  WTGSDR30
339400       OR       TBUADEPOTNR  (TBUA-I) =  ZEROES                   WTGSDR30
339500       THEN                                                       WTGSDR30
339600         SET    BEUN-AUSN-DNR-J       TO TRUE                     WTGSDR30
339700       END-IF                                                     WTGSDR30
339800                                                                  WTGSDR30
339900       MOVE     HF-BEUN-AUSN-X        TO HF-BEUN-AUSN             WTGSDR30
340000                                                                  WTGSDR30
340100       SET      TBUA-I   UP BY 1                                  WTGSDR30
340200                                                                  WTGSDR30
340300     END-PERFORM                                                  WTGSDR30
340400                                                                  WTGSDR30
340500     IF         BEUN-AUSN-J                                       WTGSDR30
340600     THEN                                                         WTGSDR30
340700       SET      BEUN-N                TO TRUE                     WTGSDR30
340800     END-IF                                                       WTGSDR30
340900     .                                                            WTGSDR30
341000                                                                  WTGSDR30
341100 PRUEFEN-BEUN-AUSN-END.                                           WTGSDR30
341200     EXIT.                                                        WTGSDR30
341300     EJECT                                                        WTGSDR30
341400*.MC.S @DEM-919/20.09.2018                                        WTGSDR30
341500*.MC.S @DEM-919/06.07.2017                                        WTGSDR30
341600*                                                                 WTGSDR30
341700***  Prüfen ob Aviso Ertrag / Dividende u. Privatkunde            WTGSDR30
341800*                                                                 WTGSDR30
341900 PRUEFEN-AVDI-PRIVAT                                              WTGSDR30
342000     SECTION.                                                     WTGSDR30
342100                                                                  WTGSDR30
342200                                                                  WTGSDR30
342300     SET   AVDI-PRIVAT-N     TO TRUE                              WTGSDR30
342400                                                                  WTGSDR30
342500*    NUR WENN NICHT ZUSVB 'ELEKTRONISCHER VERSAND'                WTGSDR30
342600     IF        ELBE-N                                             WTGSDR30
342700     AND       KUERZEL           = 'AVDI'                         WTGSDR30
342800     THEN                                                         WTGSDR30
342900       MOVE    HF-INST           TO AKDP-MAND-ID                  WTGSDR30
343000       MOVE    HF-COLD-DNR       TO AKDP-DNR                      WTGSDR30
343100       PERFORM SELECT-WGD4AKUN                                    WTGSDR30
343200                                                                  WTGSDR30
343300       IF      SQLCODE       NOT =  ZERO                          WTGSDR30
343400       AND     HF-INST           = 'EASYBANK'                     WTGSDR30
343500       THEN                                                       WTGSDR30
343600         MOVE '036'              TO AKDP-MAND-ID                  WTGSDR30
343700         PERFORM SELECT-WGD4AKUN                                  WTGSDR30
343800       END-IF                                                     WTGSDR30
343900                                                                  WTGSDR30
344000       IF      AKUN-MIFID        = 'K'                            WTGSDR30
344100       THEN                                                       WTGSDR30
344200         SET   AVDI-PRIVAT-J     TO TRUE                          WTGSDR30
344300       ELSE                                                       WTGSDR30
344400         SET   AVDI-PRIVAT-N     TO TRUE                          WTGSDR30
344500       END-IF                                                     WTGSDR30
344600     END-IF                                                       WTGSDR30
344700                                                                  WTGSDR30
344800     .                                                            WTGSDR30
344900                                                                  WTGSDR30
345000 PRUEFEN-AVDI-PRIVAT-END.                                         WTGSDR30
345100     EXIT.                                                        WTGSDR30
345200*                                                                 WTGSDR30
345300***  CHECK IF DUAN SUBDOCUMENT IS PARAMETERIZED OR NOT            WTGSDR30
345400*                                                                 WTGSDR30
345500 CHECK-NETDATA-ARC                                                WTGSDR30
345600     SECTION.                                                     WTGSDR30
345700                                                                  WTGSDR30
345800     INITIALIZE  CWGSST00                                         WTGSDR30
345900                                                                  WTGSDR30
346000     SET      SW-NETDATA-PRINT-N      TO  TRUE                    WTGSDR30
346100     SET      SST00-AUF-NORM          TO  TRUE                    WTGSDR30
346200     SET      SST00-ZUG-STDA-SE-00    TO  TRUE                    WTGSDR30
346300                                                                  WTGSDR30
346400     MOVE     KC-NETDATA-ARC          TO  SST00-I-TNAME           WTGSDR30
346500     MOVE     KC-FLAG                 TO  SST00-I-ANAME           WTGSDR30
346600     MOVE     KUERZEL                 TO  SST00-I-KEY             WTGSDR30
346700                                                                  WTGSDR30
346800     PERFORM  AUFRUF-WCGSST00                                     WTGSDR30
346900                                                                  WTGSDR30
347000     IF       SST00-RC-OKAY                                       WTGSDR30
347100     THEN                                                         WTGSDR30
347200       MOVE   STDA-VALUE              OF  WGMCSTDA                WTGSDR30
347300                                      TO  SW-NETDATA-PRINT        WTGSDR30
347400     END-IF                                                       WTGSDR30
347500                                                                  WTGSDR30
347600     CONTINUE.                                                    WTGSDR30
347700                                                                  WTGSDR30
347800 CHECK-NETDATA-ARC-END.                                           WTGSDR30
347900     EXIT.                                                        WTGSDR30
348000     EJECT                                                        WTGSDR30
348100*                                                                 WTGSDR30
348200***  CHECK FAEL SUBDOC FOR PAYMENT FUNCTION                       WTGSDR30
348300*                                                                 WTGSDR30
348400 CHECK-FAEL-PAY-FUNCTION                                          WTGSDR30
348500     SECTION.                                                     WTGSDR30
348600                                                                  WTGSDR30
348700     INITIALIZE  HF-DETAILDAT                                     WTGSDR30
348800                 HF-STRUKTURNUMMER                                WTGSDR30
348900                 HF-FAEL-PAY-FUNC                                 WTGSDR30
349000                                                                  WTGSDR30
349100     MOVE     DETAILDAT               OF  WGP4NDAT                WTGSDR30
349200                                      TO  HF-DETAILDAT            WTGSDR30
349300     MOVE     STRUKTURNUMMER          OF  WGP4NDAT                WTGSDR30
349400                                      TO  HF-STRUKTURNUMMER       WTGSDR30
349500     MOVE     REPORT-ID               OF  WGP4INFO                WTGSDR30
349600       TO     REPORT-ID               OF  WGP4NDAT                WTGSDR30
349700     MOVE     110                     TO  STRUKTURNUMMER          WTGSDR30
349800                                      OF  WGP4NDAT                WTGSDR30
349900     MOVE     KC-SE-WGP4NDAT          TO  DB2-ZUGRIFF             WTGSDR30
350000                                                                  WTGSDR30
350100     PERFORM  SELECT-WGP4NDAT                                     WTGSDR30
350200                                                                  WTGSDR30
350300     IF       SW-NDAT-FOUND                                       WTGSDR30
350400     THEN                                                         WTGSDR30
350500       MOVE   DETAILDAT-TEXT          OF  WGP4NDAT(32:9)          WTGSDR30
350600                                      TO  HF-FAEL-PAY-FUNC        WTGSDR30
350700                                                                  WTGSDR30
350800       IF     HF-FAEL-PAY-FUNC         =  KC-GEKUENDIGT           WTGSDR30
350900       THEN                                                       WTGSDR30
351000         SET  SW-NETDATA-PRINT-J      TO  TRUE                    WTGSDR30
351100*      ITBC-44315: Der Wert in der Steuerungstabelle              WTGSDR30
351200*      NETDATA-PRINT-ARC soll nur bei einer                       WTGSDR30
351300*      Positionsbesonderheit mit dem Text "gekündigt"             WTGSDR30
351400*      ignoriert werden.                                          WTGSDR30
351500*      ELSE                                                       WTGSDR30
351600*        SET  SW-NETDATA-PRINT-N      TO  TRUE                    WTGSDR30
351700                                                                  WTGSDR30
351800       END-IF                                                     WTGSDR30
351900     END-IF                                                       WTGSDR30
352000                                                                  WTGSDR30
352100     MOVE     HF-DETAILDAT            TO  DETAILDAT               WTGSDR30
352200                                      OF  WGP4NDAT                WTGSDR30
352300     MOVE     HF-STRUKTURNUMMER       TO  STRUKTURNUMMER          WTGSDR30
352400                                      OF  WGP4NDAT                WTGSDR30
352500                                                                  WTGSDR30
352600     CONTINUE.                                                    WTGSDR30
352700                                                                  WTGSDR30
352800 CHECK-FAEL-PAY-FUNCTION-END.                                     WTGSDR30
352900     EXIT.                                                        WTGSDR30
353000     EJECT                                                        WTGSDR30
353100*                                                                 WTGSDR30
353200***  SELECT FROM WGP4NDAT TABLE                                   WTGSDR30
353300*                                                                 WTGSDR30
353400 SELECT-WGP4NDAT                                                  WTGSDR30
353500     SECTION.                                                     WTGSDR30
353600                                                                  WTGSDR30
353700     SET          SW-NDAT-NOT-FOUND   TO  TRUE                    WTGSDR30
353800                                                                  WTGSDR30
353900     EXEC SQL                                                     WTGSDR30
354000     SELECT       DETAILDAT                                       WTGSDR30
354100       INTO      :WGP4NDAT.DETAILDAT                              WTGSDR30
354200       FROM       WGP4NDAT                                        WTGSDR30
354300       WHERE      REPORT_ID            = :WGP4NDAT.REPORT-ID      WTGSDR30
354400       AND        STRUKTURNUMMER       = :WGP4NDAT.STRUKTURNUMMER WTGSDR30
354500     END-EXEC                                                     WTGSDR30
354600                                                                  WTGSDR30
354700     EVALUATE     SQLCODE                                         WTGSDR30
354800                                                                  WTGSDR30
354900       WHEN       ZERO                                            WTGSDR30
355000         SET      SW-NDAT-FOUND       TO  TRUE                    WTGSDR30
355100                                                                  WTGSDR30
355200       WHEN      +100                                             WTGSDR30
355300         CONTINUE                                                 WTGSDR30
355400                                                                  WTGSDR30
355500       WHEN       OTHER                                           WTGSDR30
355600         PERFORM  MERRDB2                                         WTGSDR30
355700                                                                  WTGSDR30
355800         SET      DUMP-NOPRINT        TO  TRUE                    WTGSDR30
355900                                                                  WTGSDR30
356000         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR30
356100                                                                  WTGSDR30
356200     END-EVALUATE                                                 WTGSDR30
356300                                                                  WTGSDR30
356400     CONTINUE.                                                    WTGSDR30
356500                                                                  WTGSDR30
356600 SELECT-WGP4NDAT-END.                                             WTGSDR30
356700     EXIT.                                                        WTGSDR30
356800     EJECT                                                        WTGSDR30
356900*.MC.E @DEM-919/20.09.2018                                        WTGSDR30
357000*.MC.S @ITBC-40799/18.03.2019                                     WTGSDR30
357100*                                                                 WTGSDR30
357200***  CHECK ERTR SUBDOC FOR WP-TYP (S-080 4TH FIELD) AND           WTGSDR30
357300***  KEST-NEUBESTAND (S-160)                                      WTGSDR30
357400*                                                                 WTGSDR30
357500 CHECK-ERTR-WPTYP-KEST-NEU                                        WTGSDR30
357600     SECTION.                                                     WTGSDR30
357700                                                                  WTGSDR30
357800     INITIALIZE  HF-DETAILDAT                                     WTGSDR30
357900                 HF-STRUKTURNUMMER                                WTGSDR30
358000                 HF-ERTR-WERTPAPIERTYP                            WTGSDR30
358100                                                                  WTGSDR30
358200     MOVE     DETAILDAT               OF  WGP4NDAT                WTGSDR30
358300                                      TO  HF-DETAILDAT            WTGSDR30
358400     MOVE     STRUKTURNUMMER          OF  WGP4NDAT                WTGSDR30
358500                                      TO  HF-STRUKTURNUMMER       WTGSDR30
358600     MOVE     REPORT-ID               OF  WGP4INFO                WTGSDR30
358700       TO     REPORT-ID               OF  WGP4NDAT                WTGSDR30
358800     MOVE     80                      TO  STRUKTURNUMMER          WTGSDR30
358900                                      OF  WGP4NDAT                WTGSDR30
359000     MOVE     KC-SE-WGP4NDAT-80       TO  DB2-ZUGRIFF             WTGSDR30
359100                                                                  WTGSDR30
359200     PERFORM  SELECT-WGP4NDAT                                     WTGSDR30
359300                                                                  WTGSDR30
359400     IF       SW-NDAT-FOUND                                       WTGSDR30
359500     THEN                                                         WTGSDR30
359600       MOVE   DETAILDAT-TEXT          OF  WGP4NDAT(58:4)          WTGSDR30
359700                                      TO  HF-ERTR-WERTPAPIERTYP   WTGSDR30
359800                                                                  WTGSDR30
359900       IF     HF-ERTR-WERTPAPIERTYP    =  KC-FOND                 WTGSDR30
360000       THEN                                                       WTGSDR30
360100         MOVE     160                 TO  STRUKTURNUMMER          WTGSDR30
360200                                      OF  WGP4NDAT                WTGSDR30
360300         MOVE     KC-SE-WGP4NDAT-160  TO  DB2-ZUGRIFF             WTGSDR30
360400                                                                  WTGSDR30
360500         PERFORM  SELECT-WGP4NDAT                                 WTGSDR30
360600                                                                  WTGSDR30
360700         IF       SW-NDAT-FOUND                                   WTGSDR30
360800         THEN                                                     WTGSDR30
360900           SET    SW-NETDATA-PRINT-J  TO  TRUE                    WTGSDR30
361000         ELSE                                                     WTGSDR30
361100           SET    SW-NETDATA-PRINT-N  TO  TRUE                    WTGSDR30
361200         END-IF                                                   WTGSDR30
361300       END-IF                                                     WTGSDR30
361400     END-IF                                                       WTGSDR30
361500                                                                  WTGSDR30
361600     MOVE     HF-DETAILDAT            TO  DETAILDAT               WTGSDR30
361700                                      OF  WGP4NDAT                WTGSDR30
361800     MOVE     HF-STRUKTURNUMMER       TO  STRUKTURNUMMER          WTGSDR30
361900                                      OF  WGP4NDAT                WTGSDR30
362000                                                                  WTGSDR30
362100     CONTINUE.                                                    WTGSDR30
362200                                                                  WTGSDR30
362300 CHECK-ERTR-WPTYP-KEST-NEU-END.                                   WTGSDR30
362400     EXIT.                                                        WTGSDR30
362500     EJECT                                                        WTGSDR30
362600*.MC.E @ITBC-40799/18.03.2019                                     WTGSDR30
362700                                                                  WTGSDR30
362800**** ************************************************************ WTGSDR30
362900****                                                              WTGSDR30
363000***      TECHNISCHE ROUTINEN                                      WTGSDR30
363100****                                                              WTGSDR30
363200**** ************************************************************ WTGSDR30
363300     SKIP2                                                        WTGSDR30
363400**** @ITBC-39751 ANF                                              WTGSDR30
363500*                                                                 WTGSDR30
363600***      KARTE ÖFFNEN                                             WTGSDR30
363700*                                                                 WTGSDR30
363800     SKIP2                                                        WTGSDR30
363900 OPEN-KARTE                                                       WTGSDR30
364000     SECTION.                                                     WTGSDR30
364100                                                                  WTGSDR30
364200     MOVE       1                 TO     FI00FUNK                 WTGSDR30
364300     MOVE       1                 TO     FI00SUBF                 WTGSDR30
364400     MOVE       SPACES            TO     FI00SUBF-OPEN            WTGSDR30
364500     MOVE      'KARTE'            TO     FI00U-DDNAME             WTGSDR30
364600     MOVE       ZERO              TO     FI00U-KEYP               WTGSDR30
364700     MOVE       ZERO              TO     FI00U-KEYL               WTGSDR30
364800                                                                  WTGSDR30
364900     MOVE       KC-DCFILE00       TO     PROGRAMM                 WTGSDR30
365000     CALL       PROGRAMM          USING  CDFILE00                 WTGSDR30
365100                                                                  WTGSDR30
365200     IF         FI00RC-ABEND                                      WTGSDR30
365300     THEN                                                         WTGSDR30
365400       PERFORM  PROGRAMM-ABBRUCH                                  WTGSDR30
365500     END-IF                                                       WTGSDR30
365600                                                                  WTGSDR30
365700     .                                                            WTGSDR30
365800                                                                  WTGSDR30
365900 END-SECTION.                                                     WTGSDR30
366000     EXIT.                                                        WTGSDR30
366100     EJECT                                                        WTGSDR30
366200**** @ITBC-39751 END                                              WTGSDR30
366300*                                                                 WTGSDR30
366400***      CURSOR LESEN: H01-B ODER H01-O, JE NACH VERARB.-ART      WTGSDR30
366500*                                                                 WTGSDR30
366600     SKIP2                                                        WTGSDR30
366700 READNEXT-CURSOR                                                  WTGSDR30
366800     SECTION.                                                     WTGSDR30
366900                                                                  WTGSDR30
367000     IF      CURSOR-FIRST                                         WTGSDR30
367100     THEN                                                         WTGSDR30
367200       IF    SDR10-ONLINE  PERFORM  OPEN-CUR-H01-O                WTGSDR30
367300       ELSE                PERFORM  OPEN-CUR-H01-B   END-IF       WTGSDR30
367400                                                                  WTGSDR30
367500       SET   CURSOR-NEXT   TO       TRUE                          WTGSDR30
367600     END-IF                                                       WTGSDR30
367700                                                                  WTGSDR30
367800     IF      SDR10-ONLINE  PERFORM  FETCH-CUR-H01-O               WTGSDR30
367900     ELSE                  PERFORM  FETCH-CUR-H01-B  END-IF       WTGSDR30
368000                                                                  WTGSDR30
368100     IF      CURSOR-NOK                                           WTGSDR30
368200     THEN                                                         WTGSDR30
368300       IF    SDR10-ONLINE  PERFORM  CLOSE-CUR-H01-O               WTGSDR30
368400       ELSE                PERFORM  CLOSE-CUR-H01-B  END-IF       WTGSDR30
368500     END-IF                                                       WTGSDR30
368600     .                                                            WTGSDR30
368700                                                                  WTGSDR30
368800 READNEXT-CURSOR-END.                                             WTGSDR30
368900     EXIT.                                                        WTGSDR30
369000     EJECT                                                        WTGSDR30
369100*                                                                 WTGSDR30
369200***      VERSANDARTEN-TABELLE AUS STEUERTAB-DATEN AUFBAUEN        WTGSDR30
369300*                                                                 WTGSDR30
369400     SKIP2                                                        WTGSDR30
369500 AUFBAUEN-VERSANDARTEN-TAB                                        WTGSDR30
369600     SECTION.                                                     WTGSDR30
369700                                                                  WTGSDR30
369800     MOVE         ZERO              TO  TV-ANZ                    WTGSDR30
369900     MOVE         KC-TNAME-VERSAND  TO  SST00-I-TNAME             WTGSDR30
370000                                                                  WTGSDR30
370100     SET          STDA-01-FIRST     TO  TRUE                      WTGSDR30
370200     PERFORM      READNEXT-STDA-01                                WTGSDR30
370300                                                                  WTGSDR30
370400     PERFORM      WITH TEST     BEFORE                            WTGSDR30
370500     UNTIL        STDA-01-NOK                                     WTGSDR30
370600     OR           TV-ANZ > R-TV-MAX                               WTGSDR30
370700       MOVE       STDA-KEY OF WGMCSTDA TO  SST00-I-KEY            WTGSDR30
370800                                                                  WTGSDR30
370900       SET        STDA-00-FIRST     TO  TRUE                      WTGSDR30
371000       PERFORM    READNEXT-STDA-00                                WTGSDR30
371100                                                                  WTGSDR30
371200       ADD        1                 TO  TV-ANZ                    WTGSDR30
371300                                                                  WTGSDR30
371400       PERFORM    WITH TEST     BEFORE                            WTGSDR30
371500       UNTIL      STDA-00-NOK                                     WTGSDR30
371600         PERFORM  BEF-VERSANDARTEN-TAB                            WTGSDR30
371700         PERFORM  READNEXT-STDA-00                                WTGSDR30
371800       END-PERFORM                                                WTGSDR30
371900                                                                  WTGSDR30
372000       PERFORM    READNEXT-STDA-01                                WTGSDR30
372100                                                                  WTGSDR30
372200     END-PERFORM                                                  WTGSDR30
372300                                                                  WTGSDR30
372400     IF           TV-ANZ > R-TV-MAX                               WTGSDR30
372500     THEN                                                         WTGSDR30
372600       PERFORM    ERR-TV-ANZ                                      WTGSDR30
372700     END-IF                                                       WTGSDR30
372800     .                                                            WTGSDR30
372900                                                                  WTGSDR30
373000 AUFBAUEN-VERSANDARTEN-TAB-END.                                   WTGSDR30
373100     EXIT.                                                        WTGSDR30
373200     EJECT                                                        WTGSDR30
373300*                                                                 WTGSDR30
373400***      VERSANDARTEN-TABELLE AUS STEUERTAB-DATEN BEFÜLLEN        WTGSDR30
373500*                                                                 WTGSDR30
373600     SKIP2                                                        WTGSDR30
373700 BEF-VERSANDARTEN-TAB                                             WTGSDR30
373800     SECTION.                                                     WTGSDR30
373900                                                                  WTGSDR30
374000     EVALUATE STDA-REIHENFOLGE OF WGMCSTDA                        WTGSDR30
374100     WHEN     1                                                   WTGSDR30
374200       MOVE   FUNCTION UPPER-CASE(STDA-VALUE OF  WGMCSTDA)        WTGSDR30
374300                                               TO  TVRSD (TV-ANZ) WTGSDR30
374400                                                                  WTGSDR30
374500     WHEN     2                                                   WTGSDR30
374600       MOVE   FUNCTION UPPER-CASE(STDA-VALUE OF WGMCSTDA)         WTGSDR30
374700                                               TO  TVSEG (TV-ANZ) WTGSDR30
374800                                                                  WTGSDR30
374900     WHEN     3                                                   WTGSDR30
375000       MOVE   FUNCTION UPPER-CASE(STDA-VALUE OF  WGMCSTDA)        WTGSDR30
375100                                               TO  TVGRU (TV-ANZ) WTGSDR30
375200                                                                  WTGSDR30
375300     WHEN     4                                                   WTGSDR30
375400       MOVE   FUNCTION UPPER-CASE(STDA-VALUE OF WGMCSTDA)         WTGSDR30
375500                                               TO  TVUPO (TV-ANZ) WTGSDR30
375600                                                                  WTGSDR30
375700     WHEN     5                                                   WTGSDR30
375800       MOVE   STDA-VALUE OF WGMCSTDA           TO  HF-TV-SEITE-X  WTGSDR30
375900       MOVE   HF-TV-SEITE                      TO  TVSMIN(TV-ANZ) WTGSDR30
376000                                                                  WTGSDR30
376100     WHEN     6                                                   WTGSDR30
376200       MOVE   STDA-VALUE OF WGMCSTDA           TO  HF-TV-SEITE-X  WTGSDR30
376300       MOVE   HF-TV-SEITE                      TO  TVSMAX(TV-ANZ) WTGSDR30
376400                                                                  WTGSDR30
376500     WHEN     OTHER                                               WTGSDR30
376600       CONTINUE                                                   WTGSDR30
376700     END-EVALUATE                                                 WTGSDR30
376800     .                                                            WTGSDR30
376900                                                                  WTGSDR30
377000 BEF-VERSANDARTEN-TAB-END.                                        WTGSDR30
377100     EXIT.                                                        WTGSDR30
377200     EJECT                                                        WTGSDR30
377300*                                                                 WTGSDR30
377400***      VERSANDARTENTABELLE LESEN: DATEN ZU KEYS                 WTGSDR30
377500*                                                                 WTGSDR30
377600     SKIP2                                                        WTGSDR30
377700 READNEXT-STDA-00                                                 WTGSDR30
377800     SECTION.                                                     WTGSDR30
377900                                                                  WTGSDR30
378000     EVALUATE TRUE                                                WTGSDR30
378100     WHEN     STDA-00-FIRST                                       WTGSDR30
378200       SET    SST00-AUF-NORM        TO  TRUE                      WTGSDR30
378300       SET    STDA-00-NEXT          TO  TRUE                      WTGSDR30
378400                                                                  WTGSDR30
378500     WHEN     STDA-00-NEXT                                        WTGSDR30
378600       SET    SST00-AUF-FOLGE       TO  TRUE                      WTGSDR30
378700                                                                  WTGSDR30
378800     WHEN     STDA-00-END                                         WTGSDR30
378900       SET    SST00-AUF-ENDE        TO  TRUE                      WTGSDR30
379000                                                                  WTGSDR30
379100     WHEN     OTHER                 CONTINUE                      WTGSDR30
379200     END-EVALUATE                                                 WTGSDR30
379300                                                                  WTGSDR30
379400     SET      SST00-ZUG-STDA-FE-00  TO  TRUE                      WTGSDR30
379500     PERFORM  AUFRUF-WCGSST00                                     WTGSDR30
379600                                                                  WTGSDR30
379700     MOVE     SST00-RC              TO  STDA-00-STATUS            WTGSDR30
379800     .                                                            WTGSDR30
379900                                                                  WTGSDR30
380000 READNEXT-STDA-00-END.                                            WTGSDR30
380100     EXIT.                                                        WTGSDR30
380200     EJECT                                                        WTGSDR30
380300*                                                                 WTGSDR30
380400***      VERSANDARTENTABELLE LESEN: NUR KEYS                      WTGSDR30
380500*                                                                 WTGSDR30
380600     SKIP2                                                        WTGSDR30
380700 READNEXT-STDA-01                                                 WTGSDR30
380800     SECTION.                                                     WTGSDR30
380900                                                                  WTGSDR30
381000     EVALUATE TRUE                                                WTGSDR30
381100     WHEN     STDA-01-FIRST                                       WTGSDR30
381200       SET    SST00-AUF-NORM        TO  TRUE                      WTGSDR30
381300       SET    STDA-01-NEXT          TO  TRUE                      WTGSDR30
381400                                                                  WTGSDR30
381500     WHEN     STDA-01-NEXT                                        WTGSDR30
381600       SET    SST00-AUF-FOLGE       TO  TRUE                      WTGSDR30
381700                                                                  WTGSDR30
381800     WHEN     STDA-01-END                                         WTGSDR30
381900       SET    SST00-AUF-ENDE        TO  TRUE                      WTGSDR30
382000                                                                  WTGSDR30
382100     WHEN     OTHER                 CONTINUE                      WTGSDR30
382200     END-EVALUATE                                                 WTGSDR30
382300                                                                  WTGSDR30
382400     SET      SST00-ZUG-STDA-FE-01  TO  TRUE                      WTGSDR30
382500     PERFORM  AUFRUF-WCGSST00                                     WTGSDR30
382600                                                                  WTGSDR30
382700     MOVE     SST00-RC              TO  STDA-01-STATUS            WTGSDR30
382800     .                                                            WTGSDR30
382900                                                                  WTGSDR30
383000 READNEXT-STDA-01-END.                                            WTGSDR30
383100     EXIT.                                                        WTGSDR30
383200     EJECT                                                        WTGSDR30
383300*.MC.S @DEM-919/06.07.2017                                        WTGSDR30
383400*                                                                 WTGSDR30
383500***      AUSGABE ALS PDF:                                         WTGSDR30
383600***      AUSGABEFILE ERMITTELN (HF-O-DDN) UND SCHREIBEN           WTGSDR30
383700***      DA DIE AUSGABE ZUSÄTZLICH ERFOLGT: RESTORE DDN           WTGSDR30
383800*                                                                 WTGSDR30
383900**** SKIP2                                                        WTGSDR30
384000*WRITE-FILE-PDF                                                   WTGSDR30
384100**** SECTION.                                                     WTGSDR30
384200****                                                              WTGSDR30
384300**** SAVE:                                                        WTGSDR30
384400**** MOVE     HF-O-DDN            TO  HF-O-DDN-SAVE               WTGSDR30
384500**** MOVE     SDR10-FILE          TO  HF-SDR10-FILE-SAVE          WTGSDR30
384600****                                                              WTGSDR30
384700**** MOVE     KC-AUS04            TO  HF-O-DDN                    WTGSDR30
384800****                                                              WTGSDR30
384900**** MOVE     HF-DDN              TO  SDR10-FILE                  WTGSDR30
385000****                                                              WTGSDR30
385100**** PERFORM  BEF-SCHREIBEN-AUSXX                                 WTGSDR30
385200****                                                              WTGSDR30
385300**** RESTORE:                                                     WTGSDR30
385400**** MOVE     HF-O-DDN-SAVE       TO  HF-O-DDN                    WTGSDR30
385500**** MOVE     HF-SDR10-FILE-SAVE  TO  SDR10-FILE                  WTGSDR30
385600**** .                                                            WTGSDR30
385700****                                                              WTGSDR30
385800*WRITE-FILE-PDF-END.                                              WTGSDR30
385900**** EXIT.                                                        WTGSDR30
386000**** EJECT                                                        WTGSDR30
386100*.MC.E @DEM-919/06.07.2017                                        WTGSDR30
386200*                                                                 WTGSDR30
386300***      STEUERKARTE VERARBEITEN                                  WTGSDR30
386400*                                                                 WTGSDR30
386500     SKIP2                                                        WTGSDR30
386600 STEUERKARTE-VERARBEITEN                                          WTGSDR30
386700     SECTION.                                                     WTGSDR30
386800                                                                  WTGSDR30
386900     SET            ERROR-OK        TO     TRUE                   WTGSDR30
387000     SET            K01-NOT-EXIST   TO     TRUE                   WTGSDR30
387100     MOVE           K01-STPROT      TO     MERRUEB                WTGSDR30
387200     PERFORM        MERRINFO                                      WTGSDR30
387300                                                                  WTGSDR30
387400     PERFORM        READNEXT-KARTE                                WTGSDR30
387500                                                                  WTGSDR30
387600     PERFORM        WITH TEST       BEFORE                        WTGSDR30
387700     UNTIL          KARTE-NOK                                     WTGSDR30
387800                                                                  WTGSDR30
387900       MOVE         SPACES          TO     MERRUEB                WTGSDR30
388000       STRING       KC-STEUERKARTE                                WTGSDR30
388100                    KC-LT, KBER01, KC-GT                          WTGSDR30
388200                    DELIMITED BY SIZE                             WTGSDR30
388300         INTO       MERRUEB                                       WTGSDR30
388400       PERFORM      MERRINFO                                      WTGSDR30
388500                                                                  WTGSDR30
388600       IF           K01PROG(1:1)    NOT = KC-ASTERISK             WTGSDR30
388700       THEN                                                       WTGSDR30
388800         IF         K01-EXIST                                     WTGSDR30
388900         OR         K01-DUPLICATE                                 WTGSDR30
389000         THEN                                                     WTGSDR30
389100           SET      K01-DUPLICATE   TO     TRUE                   WTGSDR30
389200         ELSE                                                     WTGSDR30
389300           SET      K01-EXIST       TO     TRUE                   WTGSDR30
389400           PERFORM  STEUERKARTE-PRUEFEN                           WTGSDR30
389500           PERFORM  STEUERKARTE-UEBERNEHMEN                       WTGSDR30
389600         END-IF                                                   WTGSDR30
389700       END-IF                                                     WTGSDR30
389800                                                                  WTGSDR30
389900       PERFORM      READNEXT-KARTE                                WTGSDR30
390000                                                                  WTGSDR30
390100     END-PERFORM                                                  WTGSDR30
390200                                                                  WTGSDR30
390300     IF             NOT K01-EXIST                                 WTGSDR30
390400     THEN                                                         WTGSDR30
390500       SET          ERROR-ERR       TO     TRUE                   WTGSDR30
390600       MOVE         K01-TEXT        TO     MERRUEB                WTGSDR30
390700       PERFORM      MERRINFO                                      WTGSDR30
390800     END-IF                                                       WTGSDR30
390900                                                                  WTGSDR30
391000     IF             ERROR-ERR                                     WTGSDR30
391100     THEN                                                         WTGSDR30
391200       SET          DUMP-NOPRINT    TO     TRUE                   WTGSDR30
391300       PERFORM      PROGRAMM-ABBRUCH                              WTGSDR30
391400     END-IF                                                       WTGSDR30
391500     .                                                            WTGSDR30
391600                                                                  WTGSDR30
391700 STEUERKARTE-VERARBEITEN-END.                                     WTGSDR30
391800     EXIT.                                                        WTGSDR30
391900     EJECT                                                        WTGSDR30
392000*                                                                 WTGSDR30
392100***      STEUERKARTE PRÜFEN                                       WTGSDR30
392200*                                                                 WTGSDR30
392300     SKIP2                                                        WTGSDR30
392400 STEUERKARTE-PRUEFEN                                              WTGSDR30
392500     SECTION.                                                     WTGSDR30
392600                                                                  WTGSDR30
392700     SET          K01-PRUE-OKAY       TO     TRUE                 WTGSDR30
392800                                                                  WTGSDR30
392900                                                                  WTGSDR30
393000     IF           K01PROG             NOT =  PROGNAME             WTGSDR30
393100     THEN                                                         WTGSDR30
393200       SET        K01-PRUE-ERR        TO     TRUE                 WTGSDR30
393300       SET        ERROR-ERR           TO     TRUE                 WTGSDR30
393400       MOVE       SPACES              TO     MERRUEB              WTGSDR30
393500       STRING     KC-ABEND-PROG-FEH                               WTGSDR30
393600                  KC-LT, K01PROG, KC-GT                           WTGSDR30
393700                  DELIMITED BY SIZE                               WTGSDR30
393800         INTO     MERRUEB                                         WTGSDR30
393900       PERFORM    MERRINFO                                        WTGSDR30
394000     END-IF                                                       WTGSDR30
394100                                                                  WTGSDR30
394200                                                                  WTGSDR30
394300     IF           K01RPID             NOT =  SPACES               WTGSDR30
394400     THEN                                                         WTGSDR30
394500       MOVE       K01RPID             TO     HF-TIMESTAMP         WTGSDR30
394600                                                                  WTGSDR30
394700       MOVE CORR  HF-TS-DATUM         TO     HF-JHJJMMTT          WTGSDR30
394800       MOVE CORR  HF-TS-ZEIT          TO     HF-HHMMSSHS          WTGSDR30
394900                                                                  WTGSDR30
395000       EVALUATE   TRUE                                            WTGSDR30
395100       WHEN       HF-JHJJMMTT         NOT    NUMERIC              WTGSDR30
395200       WHEN       HF-HHMMSSHS         NOT    NUMERIC              WTGSDR30
395300       WHEN       I7 OF HF-TS-ZEIT    NOT    NUMERIC              WTGSDR30
395400       WHEN       I1 OF HF-TIMESTAMP  NOT =  KC-DASH              WTGSDR30
395500       WHEN       I2 OF HF-TIMESTAMP  NOT =  KC-DASH              WTGSDR30
395600       WHEN       I3 OF HF-TIMESTAMP  NOT =  KC-DASH              WTGSDR30
395700       WHEN       I4 OF HF-TIMESTAMP  NOT =  KC-PERIOD            WTGSDR30
395800       WHEN       I5 OF HF-TIMESTAMP  NOT =  KC-PERIOD            WTGSDR30
395900       WHEN       I6 OF HF-TIMESTAMP  NOT =  KC-PERIOD            WTGSDR30
396000         SET      K01-PRUE-ERR        TO     TRUE                 WTGSDR30
396100         SET      ERROR-ERR           TO     TRUE                 WTGSDR30
396200                                                                  WTGSDR30
396300         MOVE     SPACES              TO     MERRUEB              WTGSDR30
396400         STRING   KC-ABEND-REPORT-ID                              WTGSDR30
396500                  KC-LT, K01RPID, KC-GT                           WTGSDR30
396600                  DELIMITED BY SIZE                               WTGSDR30
396700           INTO   MERRUEB                                         WTGSDR30
396800         PERFORM  MERRINFO                                        WTGSDR30
396900                                                                  WTGSDR30
397000       WHEN       OTHER                                           WTGSDR30
397100         CONTINUE                                                 WTGSDR30
397200       END-EVALUATE                                               WTGSDR30
397300                                                                  WTGSDR30
397400     END-IF                                                       WTGSDR30
397500     .                                                            WTGSDR30
397600                                                                  WTGSDR30
397700 STEUERKARTE-PRUEFEN-END.                                         WTGSDR30
397800     EXIT.                                                        WTGSDR30
397900     EJECT                                                        WTGSDR30
398000*                                                                 WTGSDR30
398100***      STEUERKARTE ÜBERNEHMEN                                   WTGSDR30
398200*                                                                 WTGSDR30
398300     SKIP2                                                        WTGSDR30
398400 STEUERKARTE-UEBERNEHMEN                                          WTGSDR30
398500     SECTION.                                                     WTGSDR30
398600                                                                  WTGSDR30
398700     IF          K01-PRUE-OKAY                                    WTGSDR30
398800     THEN                                                         WTGSDR30
398900                                                                  WTGSDR30
399000       IF        K01BATCH                                         WTGSDR30
399100       THEN                                                       WTGSDR30
399200         SET     SDR10-BATCH    TO  TRUE                          WTGSDR30
399300         MOVE    KC-1           TO  HF-VAKZ-UPDATE                WTGSDR30
399400                                                                  WTGSDR30
399500         IF      K01UGB-LEER                                      WTGSDR30
399600         THEN                                                     WTGSDR30
399700           MOVE  ALL '%'        TO  HF-UGB                        WTGSDR30
399800         ELSE                                                     WTGSDR30
399900           MOVE  K01UGB         TO  HF-UGB                        WTGSDR30
400000         END-IF                                                   WTGSDR30
400100                                                                  WTGSDR30
400200       ELSE                                                       WTGSDR30
400300         SET     SDR10-ONLINE   TO  TRUE                          WTGSDR30
400400         MOVE    KC-9           TO  HF-VAKZ-UPDATE                WTGSDR30
400500       END-IF                                                     WTGSDR30
400600                                                                  WTGSDR30
400700**** @ITBC-39751 ANF                                              WTGSDR30
400800**** AUSGABEFILES: VB ODER FB:                                    WTGSDR30
400900       IF        K01FILEFMT      = 'V'                            WTGSDR30
401000       THEN                                                       WTGSDR30
401100         MOVE    TAB-FILE-D-VB  TO  TAB-FILE-D                    WTGSDR30
401200       END-IF                                                     WTGSDR30
401300**** @ITBC-39751 END                                              WTGSDR30
401400     END-IF                                                       WTGSDR30
401500                                                                  WTGSDR30
401600     .                                                            WTGSDR30
401700                                                                  WTGSDR30
401800 STEUERKARTE-UEBERNEHMEN-END.                                     WTGSDR30
401900     EXIT.                                                        WTGSDR30
402000     EJECT                                                        WTGSDR30
402100*                                                                 WTGSDR30
402200***      DRUCK 1: EINE ZEILE AUSGEBEN                             WTGSDR30
402300*                                                                 WTGSDR30
402400     SKIP2                                                        WTGSDR30
402500 DRUCKEN-DRUCK1                                                   WTGSDR30
402600     SECTION.                                                     WTGSDR30
402700                                                                  WTGSDR30
402800     MOVE      KC-DRUCK1          TO     DATASET                  WTGSDR30
402900     GENERATE  D01Z1                                              WTGSDR30
403000     PERFORM   MERRDRUK                                           WTGSDR30
403100     .                                                            WTGSDR30
403200                                                                  WTGSDR30
403300 DRUCKEN-DRUCK1-END.                                              WTGSDR30
403400     EXIT.                                                        WTGSDR30
403500     EJECT                                                        WTGSDR30
403600**** ************************************************************ WTGSDR30
403700****                                                              WTGSDR30
403800***      FEHLER-ROUTINEN                                          WTGSDR30
403900****                                                              WTGSDR30
404000**** ************************************************************ WTGSDR30
404100     SKIP2                                                        WTGSDR30
404200*                                                                 WTGSDR30
404300***      AUFBAUEN VTAB: ZU VIELE ELEMENTE                         WTGSDR30
404400*                                                                 WTGSDR30
404500     SKIP2                                                        WTGSDR30
404600 ERR-TV-ANZ                                                       WTGSDR30
404700     SECTION.                                                     WTGSDR30
404800                                                                  WTGSDR30
404900     MOVE     KC-ABEND-UBERLAUF      TO  MERRUEB                  WTGSDR30
405000                                                                  WTGSDR30
405100     PERFORM  MERRLOG                                             WTGSDR30
405200                                                                  WTGSDR30
405300     SET      DUMP-NOPRINT           TO  TRUE                     WTGSDR30
405400     PERFORM  PROGRAMM-ABBRUCH                                    WTGSDR30
405500     .                                                            WTGSDR30
405600                                                                  WTGSDR30
405700 ERR-TV-ANZ-END.                                                  WTGSDR30
405800     EXIT.                                                        WTGSDR30
405900     EJECT                                                        WTGSDR30
406000*                                                                 WTGSDR30
406100***      FEHLER BEIM DAZULESEN VTAB: KEINE VERSANDART GEFUNDEN    WTGSDR30
406200*                                                                 WTGSDR30
406300     SKIP2                                                        WTGSDR30
406400 ERR-VTAB                                                         WTGSDR30
406500     SECTION.                                                     WTGSDR30
406600                                                                  WTGSDR30
406700     MOVE     REPORT-ID OF WGP4INFO  TO  DR-RPID                  WTGSDR30
406800     MOVE     BELEGTYP  OF WGP4INFO  TO  DR-BETY                  WTGSDR30
406900     MOVE     HF-VERS                TO  DR-VERS                  WTGSDR30
407000     SET      DR-TEXT-VTAB-NOTF      TO  TRUE                     WTGSDR30
407100                                                                  WTGSDR30
407200     EVALUATE TRUE                                                WTGSDR30
407300     WHEN     VTAB-NOTF                                           WTGSDR30
407400       SET    DR-TEXT-VTAB-NOTF      TO  TRUE                     WTGSDR30
407500                                                                  WTGSDR30
407600     WHEN     VTAB-NOTF-KORR                                      WTGSDR30
407700       SET    DR-TEXT-VTAB-NOTF-K    TO  TRUE                     WTGSDR30
407800                                                                  WTGSDR30
407900     WHEN     VTAB-NOEX-KORR                                      WTGSDR30
408000       SET    DR-TEXT-VTAB-NOEX-K    TO  TRUE                     WTGSDR30
408100                                                                  WTGSDR30
408200     WHEN     OTHER                                               WTGSDR30
408300       SET    DR-TEXT-VTAB-ERR       TO  TRUE                     WTGSDR30
408400     END-EVALUATE                                                 WTGSDR30
408500                                                                  WTGSDR30
408600     PERFORM  DRUCKEN-DRUCK1                                      WTGSDR30
408700     .                                                            WTGSDR30
408800                                                                  WTGSDR30
408900 ERR-VTAB-END.                                                    WTGSDR30
409000     EXIT.                                                        WTGSDR30
409100     EJECT                                                        WTGSDR30
409200*                                                                 WTGSDR30
409300***      FEHLER ONLINE: KEIN SATZ GEFUNDEN                        WTGSDR30
409400*                                                                 WTGSDR30
409500     SKIP2                                                        WTGSDR30
409600 ERR-NODATA                                                       WTGSDR30
409700     SECTION.                                                     WTGSDR30
409800                                                                  WTGSDR30
409900     MOVE        K01RPID           TO  DR-RPID                    WTGSDR30
410000     INITIALIZE  DR-BETY, DR-VERS                                 WTGSDR30
410100     SET         DR-TEXT-NODAT     TO  TRUE                       WTGSDR30
410200                                                                  WTGSDR30
410300     PERFORM     DRUCKEN-DRUCK1                                   WTGSDR30
410400     .                                                            WTGSDR30
410500                                                                  WTGSDR30
410600 ERR-NODATA-END.                                                  WTGSDR30
410700     EXIT.                                                        WTGSDR30
410800     EJECT                                                        WTGSDR30
410900*                                                                 WTGSDR30
411000***      FALSCHE SPRACHE                                          WTGSDR30
411100*                                                                 WTGSDR30
411200     SKIP2                                                        WTGSDR30
411300 ERR-SPRACHE                                                      WTGSDR30
411400     SECTION.                                                     WTGSDR30
411500                                                                  WTGSDR30
411600     MOVE     REPORT-ID OF WGP4INFO  TO  DR-RPID                  WTGSDR30
411700     MOVE     BELEGTYP  OF WGP4INFO  TO  DR-BETY                  WTGSDR30
411800     MOVE     SPACES                 TO  DR-VERS                  WTGSDR30
411900     SET      DR-TEXT-SPRACHE        TO  TRUE                     WTGSDR30
412000                                                                  WTGSDR30
412100     PERFORM  DRUCKEN-DRUCK1                                      WTGSDR30
412200     .                                                            WTGSDR30
412300                                                                  WTGSDR30
412400 ERR-SPRACHE-END.                                                 WTGSDR30
412500     EXIT.                                                        WTGSDR30
412600     EJECT                                                        WTGSDR30
412700*                                                                 WTGSDR30
412800***      S T A N D A R D R O U T I N E N                          WTGSDR30
412900*                                                                 WTGSDR30
413000     SKIP3                                                        WTGSDR30
413100*---------------------------------------------------------------* WTGSDR30
413200*    *** ACHTUNG ***                                            * WTGSDR30
413300*    AB DIESEM ZEITPUNKT SIND NUR MEHR STANDARD-ROUTINEN ZU     * WTGSDR30
413400*    KODIEREN, DIE   K E I N E   APPLIKATIONSSPEZIFISCHE        * WTGSDR30
413500*    LOGIK ENTHALTEN DÜRFEN.                                    * WTGSDR30
413600*---------------------------------------------------------------* WTGSDR30
413700     SKIP3                                                        WTGSDR30
413800*                                                                 WTGSDR30
413900***      FIXDATEN INITIALISIEREN                                  WTGSDR30
414000*                                                                 WTGSDR30
414100     SKIP2                                                        WTGSDR30
414200 FIXDATEN-INITIALISIEREN                                          WTGSDR30
414300     SECTION.                                                     WTGSDR30
414400                                                                  WTGSDR30
414500     COPY      UJTFIXD.                                           WTGSDR30
414600     .                                                            WTGSDR30
414700                                                                  WTGSDR30
414800 FIXDATEN-INITIALISIEREN-END.                                     WTGSDR30
414900     EXIT.                                                        WTGSDR30
415000     EJECT                                                        WTGSDR30
415100*                                                                 WTGSDR30
415200***      STANDARDAUFRUF WCGSST00                                  WTGSDR30
415300*                                                                 WTGSDR30
415400     SKIP2                                                        WTGSDR30
415500 AUFRUF-WCGSST00                                                  WTGSDR30
415600     SECTION.                                                     WTGSDR30
415700                                                                  WTGSDR30
415800     MOVE  KC-WCGSST00        TO  PROGRAMM                        WTGSDR30
415900                                                                  WTGSDR30
416000     CALL  PROGRAMM        USING  KCENV-BATCH, CWGSST00           WTGSDR30
416100                                                                  WTGSDR30
416200     IF    SST00-RC-PARMERR                                       WTGSDR30
416300     OR    SST00-RC-ABEND                                         WTGSDR30
416400     THEN                                                         WTGSDR30
416500       MOVE     SST00-MELD    TO  MERRUEB                         WTGSDR30
416600       PERFORM  MERRLOG                                           WTGSDR30
416700                                                                  WTGSDR30
416800       SET      DUMP-NOPRINT  TO     TRUE                         WTGSDR30
416900       PERFORM  PROGRAMM-ABBRUCH                                  WTGSDR30
417000     END-IF                                                       WTGSDR30
417100     .                                                            WTGSDR30
417200                                                                  WTGSDR30
417300 AUFRUF-WCGSST00-END.                                             WTGSDR30
417400     EXIT.                                                        WTGSDR30
417500     EJECT                                                        WTGSDR30
417600*                                                                 WTGSDR30
417700***      DCNUMFLT - NUMERISCH FILTERN                             WTGSDR30
417800*                                                                 WTGSDR30
417900     SKIP2                                                        WTGSDR30
418000 AUFRUF-DCNUMFLT                                                  WTGSDR30
418100     SECTION.                                                     WTGSDR30
418200                                                                  WTGSDR30
418300     INITIALIZE   DNUMFLT                                         WTGSDR30
418400                                                                  WTGSDR30
418500     MOVE         HF-01             TO    NUM-UEB-FELD            WTGSDR30
418600     MOVE         KC-BLXXX          TO    NUM-UEB-GTZ             WTGSDR30
418700                                                                  WTGSDR30
418800     MOVE         KC-DCNUMFLT       TO    PROGRAMM                WTGSDR30
418900                                                                  WTGSDR30
419000     CALL         PROGRAMM          USING KCENV-BATCH,            WTGSDR30
419100                                          CDNUMFLT                WTGSDR30
419200                                                                  WTGSDR30
419300     COMPUTE      RF-01 = NUM-EMPF-ZAHL-P                         WTGSDR30
419400                           / (10 ** NUM-EMPF-ZAHL-ANZKOM)         WTGSDR30
419500     .                                                            WTGSDR30
419600                                                                  WTGSDR30
419700 AUFRUF-DCNUMFLT-END.                                             WTGSDR30
419800     EXIT.                                                        WTGSDR30
419900     EJECT                                                        WTGSDR30
420000*                                                                 WTGSDR30
420100***      AUFRUF DCHASH64                                          WTGSDR30
420200*                                                                 WTGSDR30
420300     SKIP2                                                        WTGSDR30
420400 AUFRUF-DCHASH64                                                  WTGSDR30
420500     SECTION.                                                     WTGSDR30
420600                                                                  WTGSDR30
420700     MOVE  KC-DCHASH64        TO  PROGRAMM                        WTGSDR30
420800                                                                  WTGSDR30
420900     CALL  PROGRAMM   USING  BY CONTENT    HF-KEY                 WTGSDR30
421000                                           HF-LEN                 WTGSDR30
421100                                           HF-INITVAL             WTGSDR30
421200                             BY REFERENCE  HF-HASH                WTGSDR30
421300                                           HF-HASH-CHAR           WTGSDR30
421400     .                                                            WTGSDR30
421500                                                                  WTGSDR30
421600 AUFRUF-DCHASH64-END.                                             WTGSDR30
421700     EXIT.                                                        WTGSDR30
421800     EJECT                                                        WTGSDR30
421900*                                                                 WTGSDR30
422000***      LESEN STEUERKARTE                                        WTGSDR30
422100*                                                                 WTGSDR30
422200     SKIP2                                                        WTGSDR30
422300 READNEXT-KARTE                                                   WTGSDR30
422400     SECTION.                                                     WTGSDR30
422500                                                                  WTGSDR30
422600     INITIALIZE CDFILE00                                          WTGSDR30
422700     SET        FI00F-READ          TO     TRUE                   WTGSDR30
422800     SET        FI00SF-SEQ          TO     TRUE                   WTGSDR30
422900     MOVE       KC-KARTE            TO     FI00U-DDNAME           WTGSDR30
423000                                                                  WTGSDR30
423100     MOVE       KC-DCFILE00         TO     PROGRAMM               WTGSDR30
423200     CALL       PROGRAMM            USING  CDFILE00,              WTGSDR30
423300                                           KBER01                 WTGSDR30
423400                                                                  WTGSDR30
423500     MOVE       FI00RC              TO     KARTE-STATUS           WTGSDR30
423600                                                                  WTGSDR30
423700     IF         FI00RC-ABEND                                      WTGSDR30
423800     THEN                                                         WTGSDR30
423900       PERFORM  PROGRAMM-ABBRUCH                                  WTGSDR30
424000     END-IF                                                       WTGSDR30
424100     .                                                            WTGSDR30
424200                                                                  WTGSDR30
424300 READNEXT-KARTE-END.                                              WTGSDR30
424400     EXIT.                                                        WTGSDR30
424500     EJECT                                                        WTGSDR30
424600*                                                                 WTGSDR30
424700***      CHECK AUF GRUPPENWECHSEL: NEUER UGB ?                    WTGSDR30
424800*                                                                 WTGSDR30
424900     SKIP2                                                        WTGSDR30
425000 GRUWE-UGB                                                        WTGSDR30
425100     SECTION.                                                     WTGSDR30
425200                                                                  WTGSDR30
425300     IF         SDR10-UGB NOT =  HF-UGB-ALT                       WTGSDR30
425400     THEN                                                         WTGSDR30
425500       PERFORM  AUSGEBEN-TRENNBANNER-L1-BT                        WTGSDR30
425600                                                                  WTGSDR30
425700**** ** GRUWE ZU BEGINN: 'ALT'-FELDER AUF UNMÖGLICHEN WERT:       WTGSDR30
425800*.MC.S @DEM-919/06.07.2017                                        WTGSDR30
425900* TO REMOVE DUPLICATE FORMKEY LINE WHEN THERE IS A UGB CHANGE     WTGSDR30
426000****   MOVE     SPACES       TO  HF-RPID-ALT                      WTGSDR30
426100*.MC.E @DEM-919/06.07.2017                                        WTGSDR30
426200       MOVE     LOW-VALUE    TO  HF-GRUPPE-ALT                    WTGSDR30
426300                                 HF-PLZ-ALT                       WTGSDR30
426400                                                                  WTGSDR30
426500       MOVE     SDR10-UGB    TO  HF-UGB-ALT                       WTGSDR30
426600*.MC.S @ITBC-33441/15.02.2018                                     WTGSDR30
426700     ELSE                                                         WTGSDR30
426800       IF      (HF-O-DDN               =  KC-AUS02                WTGSDR30
426900       AND      HF-AUS02-UGB-SAVE  NOT =  SDR10-UGB)              WTGSDR30
427000       OR      (HF-O-DDN               =  KC-AUS03                WTGSDR30
427100       AND      HF-AUS03-UGB-SAVE  NOT =  SDR10-UGB)              WTGSDR30
427200       OR      (HF-O-DDN               =  KC-AUS04                WTGSDR30
427300       AND      HF-AUS04-UGB-SAVE  NOT =  SDR10-UGB)              WTGSDR30
427400*.MC.S @DEM-919/20.09.2018                                        WTGSDR30
427500       OR      (HF-O-DDN               =  KC-AUS05                WTGSDR30
427600       AND      HF-AUS05-UGB-SAVE  NOT =  SDR10-UGB)              WTGSDR30
427700       OR      (HF-O-DDN               =  KC-AUS06                WTGSDR30
427800       AND      HF-AUS06-UGB-SAVE  NOT =  SDR10-UGB)              WTGSDR30
427900*.MC.E @DEM-919/20.09.2018                                        WTGSDR30
428000       THEN                                                       WTGSDR30
428100         PERFORM  AUSGEBEN-TRENNBANNER-L1-BT                      WTGSDR30
428200       END-IF                                                     WTGSDR30
428300*.MC.E @ITBC-33441/15.02.2018                                     WTGSDR30
428400     END-IF                                                       WTGSDR30
428500     .                                                            WTGSDR30
428600                                                                  WTGSDR30
428700 GRUWE-UGB-END.                                                   WTGSDR30
428800     EXIT.                                                        WTGSDR30
428900     EJECT                                                        WTGSDR30
429000*                                                                 WTGSDR30
429100***      CHECK AUF GRUPPENWECHSEL: AUSGABE TRENNBANNER ?          WTGSDR30
429200*                                                                 WTGSDR30
429300     SKIP2                                                        WTGSDR30
429400 GRUWE-TRENNBANNER                                                WTGSDR30
429500     SECTION.                                                     WTGSDR30
429600                                                                  WTGSDR30
429700**** ** ACHTUNG: WHEN-ZWEIGE NICHT VERTAUSCHEN!                   WTGSDR30
429800     EVALUATE     TRUE                                            WTGSDR30
429900**** NEUE GRUPPE:                                                 WTGSDR30
430000     WHEN        (SDR10-GRUPPE NOT = HF-GRUPPE-ALT)               WTGSDR30
430100       IF        (SDR10-GRUPPE     = :NKV: OR :KGL: OR :NGK:)     WTGSDR30
430200       THEN                                                       WTGSDR30
430300         PERFORM  AUSGEBEN-TRENNBANNER-L1-GS                      WTGSDR30
430400       ELSE                                                       WTGSDR30
430500         PERFORM  AUSGEBEN-TRENNBANNER-L1-PL                      WTGSDR30
430600       END-IF                                                     WTGSDR30
430700                                                                  WTGSDR30
430800**** ** NEUE GESCHÄFTSSTELLE:                                     WTGSDR30
430900     WHEN        (EXX-GSNR     NOT =  HF-GSNR-ALT)                WTGSDR30
431000       IF        (SDR10-GRUPPE     = :NKV: OR :KGL: OR :NGK:)     WTGSDR30
431100       THEN                                                       WTGSDR30
431200         PERFORM  AUSGEBEN-TRENNBANNER-L1-GS                      WTGSDR30
431300       END-IF                                                     WTGSDR30
431400                                                                  WTGSDR30
431500     WHEN         OTHER      CONTINUE                             WTGSDR30
431600     END-EVALUATE                                                 WTGSDR30
431700     .                                                            WTGSDR30
431800                                                                  WTGSDR30
431900 GRUWE-TRENNBANNER-END.                                           WTGSDR30
432000     EXIT.                                                        WTGSDR30
432100     EJECT                                                        WTGSDR30
432200*                                                                 WTGSDR30
432300***      BEFÜLLEN AUSGABEFELDER UND SCHREIBEN                     WTGSDR30
432400*                                                                 WTGSDR30
432500     SKIP2                                                        WTGSDR30
432600 BEF-SCHREIBEN-AUSXX                                              WTGSDR30
432700     SECTION.                                                     WTGSDR30
432800                                                                  WTGSDR30
432900     IF           SDR10-GRUPPE     NOT = HF-GRUPPE-ALT            WTGSDR30
433000     THEN                                                         WTGSDR30
433100       MOVE       SDR10-GRUPPE     TO    HF-GRUPPE-ALT            WTGSDR30
433200     END-IF                                                       WTGSDR30
433300                                                                  WTGSDR30
433400     IF           SDR10-PLZ        NOT = HF-PLZ-ALT               WTGSDR30
433500     THEN                                                         WTGSDR30
433600       MOVE       SDR10-PLZ        TO    HF-PLZ-ALT               WTGSDR30
433700     END-IF                                                       WTGSDR30
433800                                                                  WTGSDR30
433900*.MC.S @DEM-919/20.09.2018                                        WTGSDR30
434000     IF        UEBERGEORDNETERBEL      =  KC-DAKL                 WTGSDR30
434100     THEN                                                         WTGSDR30
434200       EVALUATE  HF-O-DDN                                         WTGSDR30
434300                                                                  WTGSDR30
434400         WHEN    KC-AUS02                                         WTGSDR30
434500           MOVE  KC-AUS05             TO  HF-O-DDN                WTGSDR30
434600                                                                  WTGSDR30
434700         WHEN    KC-AUS03                                         WTGSDR30
434800           MOVE  KC-AUS06             TO  HF-O-DDN                WTGSDR30
434900                                                                  WTGSDR30
435000       END-EVALUATE                                               WTGSDR30
435100     END-IF                                                       WTGSDR30
435200*.MC.E @DEM-919/20.09.2018                                        WTGSDR30
435300     EVALUATE  HF-O-DDN                                           WTGSDR30
435400         WHEN  KC-AUS01   SET  TFH-I  TO    1                     WTGSDR30
435500         WHEN  KC-AUS02   SET  TFH-I  TO    2                     WTGSDR30
435600         WHEN  KC-AUS03   SET  TFH-I  TO    3                     WTGSDR30
435700         WHEN  KC-AUS04   SET  TFH-I  TO    4                     WTGSDR30
435800*.MC.S @DEM-919/06.07.2017                                        WTGSDR30
435900****     WHEN  KC-AUS05   SET  TFH-I  TO    5                     WTGSDR30
436000****     WHEN  OTHER      SET  TFH-I  TO    6                     WTGSDR30
436100****      SET  TFH-I                  TO    6                     WTGSDR30
436200*.MC.S @DEM-919/20.09.2018                                        WTGSDR30
436300****     WHEN  OTHER      SET  TFH-I  TO    5                     WTGSDR30
436400****      SET  TFH-I                  TO    5                     WTGSDR30
436500         WHEN  KC-AUS05   SET  TFH-I  TO    5                     WTGSDR30
436600         WHEN  KC-AUS06   SET  TFH-I  TO    6                     WTGSDR30
436700         WHEN  OTHER      SET  TFH-I  TO    7                     WTGSDR30
436800*.MC.E @DEM-919/20.09.2018                                        WTGSDR30
436900*.MC.E @DEM-919/06.07.2017                                        WTGSDR30
437000          MOVE KC-1                   TO    TAB-FILE-HEAD(TFH-I)  WTGSDR30
437100     END-EVALUATE                                                 WTGSDR30
437200                                                                  WTGSDR30
437300     IF       TAB-FILE-HEAD(TFH-I) =     SPACES                   WTGSDR30
437400     THEN                                                         WTGSDR30
437500       PERFORM AUSGEBEN-ANF-BANNER                                WTGSDR30
437600       MOVE    KC-1                   TO    TAB-FILE-HEAD(TFH-I)  WTGSDR30
437700     END-IF                                                       WTGSDR30
437800                                                                  WTGSDR30
437900*.MC.S @DEM-919/06.07.2017                                        WTGSDR30
438000* WRITE BREAK-LINES WHEN ANOTHER DOC-TYPE IS WRITTEN INTO THE     WTGSDR30
438100* SAME FILE                                                       WTGSDR30
438200     PERFORM  GRUWE-UGB                                           WTGSDR30
438300*.MC.E @DEM-919/06.07.2017                                        WTGSDR30
438400*.MC.S @ITBC-33441/15.02.2018                                     WTGSDR30
438500     MOVE      HF-O-DDN               TO  HF-O-DDN-SAVE           WTGSDR30
438600                                                                  WTGSDR30
438700     EVALUATE  HF-O-DDN                                           WTGSDR30
438800       WHEN    KC-AUS02                                           WTGSDR30
438900         MOVE  SDR10-UGB              TO  HF-AUS02-UGB-SAVE       WTGSDR30
439000                                                                  WTGSDR30
439100       WHEN    KC-AUS03                                           WTGSDR30
439200         MOVE  SDR10-UGB              TO  HF-AUS03-UGB-SAVE       WTGSDR30
439300                                                                  WTGSDR30
439400       WHEN    KC-AUS04                                           WTGSDR30
439500         MOVE  SDR10-UGB              TO  HF-AUS04-UGB-SAVE       WTGSDR30
439600*.MC.S @DEM-919/20.09.2018                                        WTGSDR30
439700       WHEN    KC-AUS05                                           WTGSDR30
439800         MOVE  SDR10-UGB              TO  HF-AUS05-UGB-SAVE       WTGSDR30
439900                                                                  WTGSDR30
440000       WHEN    KC-AUS06                                           WTGSDR30
440100         MOVE  SDR10-UGB              TO  HF-AUS06-UGB-SAVE       WTGSDR30
440200*.MC.E @DEM-919/20.09.2018                                        WTGSDR30
440300     END-EVALUATE                                                 WTGSDR30
440400*.MC.E @ITBC-33441/15.02.2018                                     WTGSDR30
440500     PERFORM  BEF-AUSXX-ALLG                                      WTGSDR30
440600                                                                  WTGSDR30
440700     MOVE     SPACES                  TO  SDR15-DETAILDAT         WTGSDR30
440800                                                                  WTGSDR30
440900     IF       SDR10-DETAILDAT-LNG > ZERO                          WTGSDR30
441000     THEN                                                         WTGSDR30
441100       MOVE   SDR10-DETAILDAT-TXT(1:SDR10-DETAILDAT-LNG)          WTGSDR30
441200       TO     SDR15-DETAILDAT                                     WTGSDR30
441300     END-IF                                                       WTGSDR30
441400                                                                  WTGSDR30
441500     :RECL-DETAIL:     +  SDR10-DETAILDAT-LNG                     WTGSDR30
441600                                                                  WTGSDR30
441700     PERFORM  WRITE-AUSXX                                         WTGSDR30
441800*.MC.S @DEM-919/20.09.2018                                        WTGSDR30
441900     IF         SDR10-STRUKTNR         =  ZERO                    WTGSDR30
442000     THEN                                                         WTGSDR30
442100       PERFORM  CHECK-PARAM-TEXTBLOCK                             WTGSDR30
442200     END-IF                                                       WTGSDR30
442300*.MC.E @DEM-919/20.09.2018                                        WTGSDR30
442400     .                                                            WTGSDR30
442500                                                                  WTGSDR30
442600 BEF-SCHREIBEN-AUSXX-END.                                         WTGSDR30
442700     EXIT.                                                        WTGSDR30
442800     EJECT                                                        WTGSDR30
442900                                                                  WTGSDR30
443000***      BEFÜLLEN AUSGABEFELDER - ALLGEMEINER TEIL                WTGSDR30
443100                                                                  WTGSDR30
443200     SKIP2                                                        WTGSDR30
443300 BEF-AUSXX-ALLG                                                   WTGSDR30
443400     SECTION.                                                     WTGSDR30
443500                                                                  WTGSDR30
443600     MOVE    KC-TRENN        TO  SDR15-T1, SDR15-T2               WTGSDR30
443700                                                                  WTGSDR30
443800     IF      SDR10-STRUKTNR   =  ZERO                             WTGSDR30
443900     THEN                                                         WTGSDR30
444000       MOVE  KC-FORMKEY      TO  SDR15-DATEN(1:7)                 WTGSDR30
444100     ELSE                                                         WTGSDR30
444200       MOVE  SDR10-STRUKTNR  TO  SDR15-STRUKTNR                   WTGSDR30
444300       MOVE  SDR10-SPRACHE   TO  SDR15-SPRACHE                    WTGSDR30
444400     END-IF                                                       WTGSDR30
444500     .                                                            WTGSDR30
444600                                                                  WTGSDR30
444700 BEF-AUSXX-ALLG-END.                                              WTGSDR30
444800     EXIT.                                                        WTGSDR30
444900     EJECT                                                        WTGSDR30
445000*.MC.S @DEM-919/20.09.2018                                        WTGSDR30
445100*                                                                 WTGSDR30
445200***      CHECK IF THE DOCUMENT HAS PARAMETERIZED TEXTBLOCKS.      WTGSDR30
445300***      IF YES, THEN WRITE INTO NEW ISIS STRUCTURE 997.          WTGSDR30
445400*                                                                 WTGSDR30
445500     SKIP2                                                        WTGSDR30
445600 CHECK-PARAM-TEXTBLOCK                                            WTGSDR30
445700     SECTION.                                                     WTGSDR30
445800                                                                  WTGSDR30
445900     IF            SDR10-UGB           =  HF-TEXT-UGB             WTGSDR30
446000     THEN                                                         WTGSDR30
446100       IF          SW-PARAM-FOUND                                 WTGSDR30
446200       THEN                                                       WTGSDR30
446300         PERFORM   GET-SAVED-TEXTBLOCKS                           WTGSDR30
446400       END-IF                                                     WTGSDR30
446500     ELSE                                                         WTGSDR30
446600       INITIALIZE  PARM-ARRAY                                     WTGSDR30
446700                                                                  WTGSDR30
446800       PERFORM     GET-WGP1PARM-TEXTBLOCKS                        WTGSDR30
446900                                                                  WTGSDR30
447000       IF          SW-PARAM-FOUND                                 WTGSDR30
447100       THEN                                                       WTGSDR30
447200         PERFORM   GET-SAVED-TEXTBLOCKS                           WTGSDR30
447300       END-IF                                                     WTGSDR30
447400     END-IF                                                       WTGSDR30
447500                                                                  WTGSDR30
447600     MOVE          SDR10-UGB          TO  HF-TEXT-UGB             WTGSDR30
447700                                                                  WTGSDR30
447800     CONTINUE.                                                    WTGSDR30
447900                                                                  WTGSDR30
448000 CHECK-PARAM-TEXTBLOCK-END.                                       WTGSDR30
448100     EXIT.                                                        WTGSDR30
448200     EJECT                                                        WTGSDR30
448300*                                                                 WTGSDR30
448400***      GET TEXTBLOCKS FROM WGP1PARM TABLE.                      WTGSDR30
448500*                                                                 WTGSDR30
448600     SKIP2                                                        WTGSDR30
448700 GET-WGP1PARM-TEXTBLOCKS                                          WTGSDR30
448800     SECTION.                                                     WTGSDR30
448900                                                                  WTGSDR30
449000     SET        PARM-IDX              TO  1                       WTGSDR30
449100     SET        SW-PARAM-NOT-FOUND    TO  TRUE                    WTGSDR30
449200                                                                  WTGSDR30
449300     PERFORM    OPEN-CUR-PARM                                     WTGSDR30
449400                                                                  WTGSDR30
449500     PERFORM    FETCH-CUR-PARM                                    WTGSDR30
449600                                                                  WTGSDR30
449700     PERFORM    WITH TEST BEFORE                                  WTGSDR30
449800       UNTIL    SW-WGP1PARM-EOC-YES                               WTGSDR30
449900                                                                  WTGSDR30
450000       SET      SW-PARAM-FOUND        TO  TRUE                    WTGSDR30
450100                                                                  WTGSDR30
450200       MOVE     PARM-TEXTBLOCK-ID     TO  PARM-TEXT-ID(PARM-IDX)  WTGSDR30
450300       MOVE     PARM-TEXTBLOCK-LEN    TO  PARM-TEXT-LEN(PARM-IDX) WTGSDR30
450400       MOVE     PARM-TEXTBLOCK-TEXT   TO  PARM-TEXT-DET(PARM-IDX) WTGSDR30
450500                                                                  WTGSDR30
450600       SET      PARM-IDX           UP BY  1                       WTGSDR30
450700                                                                  WTGSDR30
450800       PERFORM  FETCH-CUR-PARM                                    WTGSDR30
450900                                                                  WTGSDR30
451000     END-PERFORM                                                  WTGSDR30
451100                                                                  WTGSDR30
451200     PERFORM    CLOSE-CUR-PARM                                    WTGSDR30
451300                                                                  WTGSDR30
451400     CONTINUE.                                                    WTGSDR30
451500                                                                  WTGSDR30
451600 GET-WGP1PARM-TEXTBLOCKS-END.                                     WTGSDR30
451700     EXIT.                                                        WTGSDR30
451800     EJECT                                                        WTGSDR30
451900*                                                                 WTGSDR30
452000***      OPEN CURSOR FOR PARAMETERIZED TEXTBLOCKS                 WTGSDR30
452100*                                                                 WTGSDR30
452200     SKIP2                                                        WTGSDR30
452300 OPEN-CUR-PARM                                                    WTGSDR30
452400     SECTION.                                                     WTGSDR30
452500                                                                  WTGSDR30
452600     INITIALIZE  DCL1PARM                                         WTGSDR30
452700                                                                  WTGSDR30
452800     SET          SW-WGP1PARM-EOC-NO  TO  TRUE                    WTGSDR30
452900                                                                  WTGSDR30
453000     MOVE         KC-OP-PARM          TO  DB2-ZUGRIFF             WTGSDR30
453100                                                                  WTGSDR30
453200     EVALUATE     TRUE                                            WTGSDR30
453300                                                                  WTGSDR30
453400       WHEN       INST-00                                         WTGSDR30
453500         MOVE     KC-0100             TO  PARM-INSTITUT           WTGSDR30
453600                                                                  WTGSDR30
453700       WHEN       INST-10                                         WTGSDR30
453800         MOVE     KC-0110             TO  PARM-INSTITUT           WTGSDR30
453900                                                                  WTGSDR30
454000       WHEN       INST-01                                         WTGSDR30
454100         MOVE     KC-0101             TO  PARM-INSTITUT           WTGSDR30
454200                                                                  WTGSDR30
454300       WHEN       INST-09                                         WTGSDR30
454400         MOVE     KC-0109             TO  PARM-INSTITUT           WTGSDR30
454500                                                                  WTGSDR30
454600     END-EVALUATE                                                 WTGSDR30
454700                                                                  WTGSDR30
454800     MOVE         SDR10-UGB           TO  PARM-GESHAEFTSFALL      WTGSDR30
454900                                                                  WTGSDR30
455000     EXEC SQL                                                     WTGSDR30
455100       OPEN       CUR-PARM                                        WTGSDR30
455200     END-EXEC                                                     WTGSDR30
455300                                                                  WTGSDR30
455400     EVALUATE     SQLCODE                                         WTGSDR30
455500                                                                  WTGSDR30
455600       WHEN       ZERO                                            WTGSDR30
455700         CONTINUE                                                 WTGSDR30
455800                                                                  WTGSDR30
455900       WHEN       OTHER                                           WTGSDR30
456000         PERFORM  MERRDB2                                         WTGSDR30
456100                                                                  WTGSDR30
456200         SET      DUMP-NOPRINT        TO  TRUE                    WTGSDR30
456300                                                                  WTGSDR30
456400         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR30
456500                                                                  WTGSDR30
456600     END-EVALUATE                                                 WTGSDR30
456700                                                                  WTGSDR30
456800     CONTINUE.                                                    WTGSDR30
456900                                                                  WTGSDR30
457000 OPEN-CUR-PARM-END.                                               WTGSDR30
457100     EXIT.                                                        WTGSDR30
457200     EJECT                                                        WTGSDR30
457300*                                                                 WTGSDR30
457400***      FETCH PARAMETERIZED TEXTBLOCKS FROM CUR-PARM             WTGSDR30
457500*                                                                 WTGSDR30
457600     SKIP2                                                        WTGSDR30
457700 FETCH-CUR-PARM                                                   WTGSDR30
457800     SECTION.                                                     WTGSDR30
457900                                                                  WTGSDR30
458000     MOVE         KC-FE-PARM          TO  DB2-ZUGRIFF             WTGSDR30
458100                                                                  WTGSDR30
458200     EXEC SQL                                                     WTGSDR30
458300       FETCH      CUR-PARM                                        WTGSDR30
458400         INTO    :PARM-TEXTBLOCK-ID                               WTGSDR30
458500                ,:PARM-TEXTBLOCK                                  WTGSDR30
458600     END-EXEC                                                     WTGSDR30
458700                                                                  WTGSDR30
458800     EVALUATE     SQLCODE                                         WTGSDR30
458900       WHEN       ZERO                                            WTGSDR30
459000         CONTINUE                                                 WTGSDR30
459100                                                                  WTGSDR30
459200       WHEN      +100                                             WTGSDR30
459300         SET      SW-WGP1PARM-EOC-YES TO  TRUE                    WTGSDR30
459400                                                                  WTGSDR30
459500       WHEN       OTHER                                           WTGSDR30
459600         PERFORM  MERRDB2                                         WTGSDR30
459700                                                                  WTGSDR30
459800         SET      DUMP-NOPRINT        TO  TRUE                    WTGSDR30
459900                                                                  WTGSDR30
460000         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR30
460100                                                                  WTGSDR30
460200     END-EVALUATE                                                 WTGSDR30
460300                                                                  WTGSDR30
460400     CONTINUE.                                                    WTGSDR30
460500                                                                  WTGSDR30
460600 FETCH-CUR-PARM-END.                                              WTGSDR30
460700     EXIT.                                                        WTGSDR30
460800     EJECT                                                        WTGSDR30
460900*                                                                 WTGSDR30
461000***      CLOSE CURSOR FOR PARAMETERIZED TEXTBLOCKS                WTGSDR30
461100*                                                                 WTGSDR30
461200     SKIP2                                                        WTGSDR30
461300 CLOSE-CUR-PARM                                                   WTGSDR30
461400     SECTION.                                                     WTGSDR30
461500                                                                  WTGSDR30
461600     MOVE         KC-CL-PARM    TO  DB2-ZUGRIFF                   WTGSDR30
461700                                                                  WTGSDR30
461800     EXEC SQL                                                     WTGSDR30
461900       CLOSE      CUR-PARM                                        WTGSDR30
462000     END-EXEC                                                     WTGSDR30
462100                                                                  WTGSDR30
462200     EVALUATE     SQLCODE                                         WTGSDR30
462300                                                                  WTGSDR30
462400       WHEN       ZERO                                            WTGSDR30
462500         CONTINUE                                                 WTGSDR30
462600                                                                  WTGSDR30
462700       WHEN       OTHER                                           WTGSDR30
462800         PERFORM  MERRDB2                                         WTGSDR30
462900                                                                  WTGSDR30
463000         SET      DUMP-NOPRINT  TO  TRUE                          WTGSDR30
463100                                                                  WTGSDR30
463200         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR30
463300                                                                  WTGSDR30
463400     END-EVALUATE                                                 WTGSDR30
463500                                                                  WTGSDR30
463600     CONTINUE.                                                    WTGSDR30
463700                                                                  WTGSDR30
463800 CLOSE-CUR-PARM-END.                                              WTGSDR30
463900     EXIT.                                                        WTGSDR30
464000     EJECT                                                        WTGSDR30
464100*                                                                 WTGSDR30
464200***      GET SAVED TEXTBLOCKS FROM INTERNAL TABLE AND WRITE       WTGSDR30
464300***      THEM INTO NEW ISIS-STRUCTURE 997.                        WTGSDR30
464400*                                                                 WTGSDR30
464500     SKIP2                                                        WTGSDR30
464600 GET-SAVED-TEXTBLOCKS                                             WTGSDR30
464700     SECTION.                                                     WTGSDR30
464800                                                                  WTGSDR30
464900     PERFORM  WITH TEST BEFORE                                    WTGSDR30
465000     VARYING  HF-PARM-IDX                                         WTGSDR30
465100        FROM  1                       BY  1                       WTGSDR30
465200       UNTIL  HF-PARM-IDX             >=  PARM-IDX                WTGSDR30
465300                                                                  WTGSDR30
465400       MOVE   KC-00997                TO  SDR15-STRUKTNR          WTGSDR30
465500       MOVE   KC-TRENN                TO  SDR15-T1                WTGSDR30
465600       MOVE   SDR10-SPRACHE           TO  SDR15-SPRACHE           WTGSDR30
465700       MOVE   SPACES                  TO  SDR15-DETAILDAT         WTGSDR30
465800       MOVE   KC-PARAM-TXTBLOCK       TO  SDR15-DETAILDAT(1:30)   WTGSDR30
465900       MOVE   KC-TRENN                TO  SDR15-DETAILDAT(31:1)   WTGSDR30
466000       MOVE   PARM-TEXT-ID(HF-PARM-IDX)                           WTGSDR30
466100                                      TO  SDR15-DETAILDAT(32:15)  WTGSDR30
466200       MOVE   KC-TRENN                TO  SDR15-DETAILDAT(47:1)   WTGSDR30
466300                                                                  WTGSDR30
466400       MOVE   PARM-TEXT-DET(HF-PARM-IDX)                          WTGSDR30
466500             (1:PARM-TEXT-LEN(HF-PARM-IDX))                       WTGSDR30
466600                                      TO  HF-HASHTXT-TEMP         WTGSDR30
466700                                                                  WTGSDR30
466800       PERFORM  FORMAT-PARAM-TEXTBLOCK                            WTGSDR30
466900                                                                  WTGSDR30
467000     END-PERFORM                                                  WTGSDR30
467100                                                                  WTGSDR30
467200     CONTINUE.                                                    WTGSDR30
467300                                                                  WTGSDR30
467400 GET-SAVED-TEXTBLOCKS-END.                                        WTGSDR30
467500     EXIT.                                                        WTGSDR30
467600     EJECT                                                        WTGSDR30
467700*                                                                 WTGSDR30
467800***      FORMAT THE PARAMETERIZED TEXTBLOCKS.                     WTGSDR30
467900*                                                                 WTGSDR30
468000     SKIP2                                                        WTGSDR30
468100 FORMAT-PARAM-TEXTBLOCK                                           WTGSDR30
468200     SECTION.                                                     WTGSDR30
468300                                                                  WTGSDR30
468400* REMOVE LEADING HASH                                             WTGSDR30
468500     INITIALIZE  HF-LHASH-CTR                                     WTGSDR30
468600                 HF-PARM-TEXT-TEMP                                WTGSDR30
468700                                                                  WTGSDR30
468800     INSPECT   HF-HASHTXT-TEMP  TALLYING  HF-LHASH-CTR            WTGSDR30
468900         FOR   LEADING                    KC-HASH                 WTGSDR30
469000                                                                  WTGSDR30
469100     MOVE      HF-HASHTXT-TEMP(HF-LHASH-CTR+ 1:)                  WTGSDR30
469200                                      TO  HF-PARM-TEXT-TEMP       WTGSDR30
469300                                                                  WTGSDR30
469400* COMPUTE LENGTH OF HF-PARM-TEXT-TEMP                             WTGSDR30
469500     MOVE      ZEROES                 TO  HF-LSPACE-CTR           WTGSDR30
469600                                                                  WTGSDR30
469700     INSPECT   FUNCTION          REVERSE (HF-PARM-TEXT-TEMP)      WTGSDR30
469800     TALLYING  HF-LSPACE-CTR         FOR  LEADING SPACES          WTGSDR30
469900                                                                  WTGSDR30
470000     COMPUTE   HF-PARM-TEXT-LEN        =  LENGTH  OF              WTGSDR30
470100                                          HF-PARM-TEXT-TEMP       WTGSDR30
470200                                       -  HF-LSPACE-CTR           WTGSDR30
470300                                                                  WTGSDR30
470400* CHECK FOR '##' TO REFORMAT THE PARAMETERIZED TEXTBLOCK          WTGSDR30
470500     MOVE           ZEROES            TO  HF-PARM-TXT-CTR         WTGSDR30
470600                                          HF-TEXT-LENGTH          WTGSDR30
470700     MOVE           1                 TO  HF-PARM-TXT-REF         WTGSDR30
470800                                                                  WTGSDR30
470900     SET            SW-DHASH-N        TO  TRUE                    WTGSDR30
471000                                                                  WTGSDR30
471100     PERFORM        WITH TEST BEFORE                              WTGSDR30
471200     VARYING        HF-PARM-TXT-CTR                               WTGSDR30
471300     FROM           1                 BY  1                       WTGSDR30
471400     UNTIL          HF-PARM-TXT-CTR   >=  HF-PARM-TEXT-LEN        WTGSDR30
471500     OR             HF-PARM-TXT-CTR   >=  LENGTH  OF              WTGSDR30
471600                                          HF-PARM-TEXT-TEMP       WTGSDR30
471700                                                                  WTGSDR30
471800       ADD          1                 TO  HF-TEXT-LENGTH          WTGSDR30
471900                                                                  WTGSDR30
472000       IF           HF-PARM-TEXT-TEMP(HF-PARM-TXT-CTR:2)          WTGSDR30
472100                                       =  KC-DHASH                WTGSDR30
472200       THEN                                                       WTGSDR30
472300         IF         SW-DHASH-Y                                    WTGSDR30
472400         THEN                                                     WTGSDR30
472500           MOVE     SPACES            TO  SDR15-DETAILDAT(48:)    WTGSDR30
472600           MOVE     KC-TRENN          TO  SDR15-DETAILDAT(48 +    WTGSDR30
472700                               LENGTH OF  HF-PARM-TEXT-TEMP:1)    WTGSDR30
472800                                                                  WTGSDR30
472900           :RECL-DETAIL:               +  SDR10-DETAILDAT-LNG     WTGSDR30
473000                                                                  WTGSDR30
473100           PERFORM  WRITE-AUSXX                                   WTGSDR30
473200                                                                  WTGSDR30
473300           COMPUTE  HF-PARM-TXT-REF    =  HF-PARM-TXT-CTR + 2     WTGSDR30
473400                                                                  WTGSDR30
473500           MOVE     ZEROES            TO  HF-TEXT-LENGTH          WTGSDR30
473600                                                                  WTGSDR30
473700           ADD      1                 TO  HF-PARM-TXT-CTR         WTGSDR30
473800         ELSE                                                     WTGSDR30
473900           MOVE     SPACES            TO  SDR15-DETAILDAT(48:)    WTGSDR30
474000           MOVE     HF-PARM-TEXT-TEMP(HF-PARM-TXT-REF             WTGSDR30
474100                                     :HF-TEXT-LENGTH - 1)         WTGSDR30
474200                                      TO  SDR15-DETAILDAT(48:)    WTGSDR30
474300           MOVE     KC-TRENN          TO  SDR15-DETAILDAT(48 +    WTGSDR30
474400                               LENGTH OF  HF-PARM-TEXT-TEMP:1)    WTGSDR30
474500                                                                  WTGSDR30
474600           :RECL-DETAIL:               +  SDR10-DETAILDAT-LNG     WTGSDR30
474700                                                                  WTGSDR30
474800           PERFORM  WRITE-AUSXX                                   WTGSDR30
474900                                                                  WTGSDR30
475000           COMPUTE  HF-PARM-TXT-REF    =  HF-PARM-TXT-CTR + 2     WTGSDR30
475100                                                                  WTGSDR30
475200           MOVE     ZEROES            TO  HF-TEXT-LENGTH          WTGSDR30
475300                                                                  WTGSDR30
475400           ADD      1                 TO  HF-PARM-TXT-CTR         WTGSDR30
475500                                                                  WTGSDR30
475600           SET      SW-DHASH-Y        TO  TRUE                    WTGSDR30
475700         END-IF                                                   WTGSDR30
475800       ELSE                                                       WTGSDR30
475900         SET        SW-DHASH-N        TO  TRUE                    WTGSDR30
476000       END-IF                                                     WTGSDR30
476100                                                                  WTGSDR30
476200     END-PERFORM                                                  WTGSDR30
476300                                                                  WTGSDR30
476400     MOVE           SPACES            TO  SDR15-DETAILDAT(48:)    WTGSDR30
476500     MOVE           HF-PARM-TEXT-TEMP(HF-PARM-TXT-REF:)           WTGSDR30
476600                                      TO  SDR15-DETAILDAT(48:)    WTGSDR30
476700     MOVE           KC-TRENN          TO  SDR15-DETAILDAT(48 +    WTGSDR30
476800                               LENGTH OF  HF-PARM-TEXT-TEMP:1)    WTGSDR30
476900                                                                  WTGSDR30
477000     :RECL-DETAIL:                     +  SDR10-DETAILDAT-LNG     WTGSDR30
477100                                                                  WTGSDR30
477200     PERFORM        WRITE-AUSXX                                   WTGSDR30
477300                                                                  WTGSDR30
477400     CONTINUE.                                                    WTGSDR30
477500                                                                  WTGSDR30
477600 FORMAT-PARAM-TEXTBLOCK-END.                                      WTGSDR30
477700     EXIT.                                                        WTGSDR30
477800     EJECT                                                        WTGSDR30
477900*.MC.E @DEM-919/20.09.2018                                        WTGSDR30
478000*                                                                 WTGSDR30
478100***      WRITE FILE (EINES VON AUS01..AUS05)                      WTGSDR30
478200***      HF-O-DDN MUSS VORHER BEFÜLLT WERDEN!                     WTGSDR30
478300*                                                                 WTGSDR30
478400     SKIP2                                                        WTGSDR30
478500 WRITE-AUSXX                                                      WTGSDR30
478600     SECTION.                                                     WTGSDR30
478700                                                                  WTGSDR30
478800     INITIALIZE CDFILE00                                          WTGSDR30
478900     SET        FI00F-WRITE         TO     TRUE                   WTGSDR30
479000     SET        FI00SF-SEQ          TO     TRUE                   WTGSDR30
479100     MOVE       HF-O-DDN            TO     FI00U-DDNAME           WTGSDR30
479200     MOVE       RECLNG              TO     FI00UE-RECL            WTGSDR30
479300                                                                  WTGSDR30
479400     MOVE       KC-DCFILE00         TO     PROGRAMM               WTGSDR30
479500     CALL       PROGRAMM            USING  CDFILE00,              WTGSDR30
479600                                           ABERXX                 WTGSDR30
479700     IF         FI00RC-ABEND                                      WTGSDR30
479800     THEN                                                         WTGSDR30
479900       PERFORM  PROGRAMM-ABBRUCH                                  WTGSDR30
480000     END-IF                                                       WTGSDR30
480100*.MC.S @DEM-919/06.07.2017                                        WTGSDR30
480200     EVALUATE   HF-O-DDN                                          WTGSDR30
480300       WHEN     KC-AUS01                                          WTGSDR30
480400         SET    SW-WRITE-AUS01-Y    TO  TRUE                      WTGSDR30
480500                                                                  WTGSDR30
480600       WHEN     KC-AUS02                                          WTGSDR30
480700         SET    SW-WRITE-AUS02-Y    TO  TRUE                      WTGSDR30
480800                                                                  WTGSDR30
480900       WHEN     KC-AUS03                                          WTGSDR30
481000         SET    SW-WRITE-AUS03-Y    TO  TRUE                      WTGSDR30
481100                                                                  WTGSDR30
481200       WHEN     KC-AUS04                                          WTGSDR30
481300         SET    SW-WRITE-AUS04-Y    TO  TRUE                      WTGSDR30
481400*.MC.S @DEM-919/20.09.2018                                        WTGSDR30
481500       WHEN     KC-AUS05                                          WTGSDR30
481600         SET    SW-WRITE-AUS05-Y    TO  TRUE                      WTGSDR30
481700                                                                  WTGSDR30
481800       WHEN     KC-AUS06                                          WTGSDR30
481900         SET    SW-WRITE-AUS06-Y    TO  TRUE                      WTGSDR30
482000*.MC.E @DEM-919/20.09.2018                                        WTGSDR30
482100     END-EVALUATE                                                 WTGSDR30
482200*.MC.E @DEM-919/06.07.2017                                        WTGSDR30
482300     .                                                            WTGSDR30
482400                                                                  WTGSDR30
482500 WRITE-AUSXX-END.                                                 WTGSDR30
482600     EXIT.                                                        WTGSDR30
482700     EJECT                                                        WTGSDR30
482800*                                                                 WTGSDR30
482900***      ERÖFFNEN DATEIEN                                         WTGSDR30
483000*                                                                 WTGSDR30
483100     SKIP2                                                        WTGSDR30
483200 OPEN-DCFILE00                                                    WTGSDR30
483300     SECTION.                                                     WTGSDR30
483400                                                                  WTGSDR30
483500     CALL         KC-DCPTRTAB     USING    PARM-PTR,              WTGSDR30
483600                                           TAB-FILE-D             WTGSDR30
483700     SET          ADDRESS OF TAB-FILE-S    TO   PARM-PTR          WTGSDR30
483800                                                                  WTGSDR30
483900     COMPUTE      TAB-FILE-MAX      =      LENGTH OF TAB-FILE-D   WTGSDR30
484000                                    /      LENGTH OF TAB-FILE     WTGSDR30
484100                                                                  WTGSDR30
484200                                                                  WTGSDR30
484300     PERFORM      WITH TEST         BEFORE                        WTGSDR30
484400     VARYING      TFI-I             FROM   1  BY  1               WTGSDR30
484500     UNTIL        TFI-I             >      TAB-FILE-MAX           WTGSDR30
484600                                                                  WTGSDR30
484700       MOVE       TFI-FUNK(TFI-I)   TO     FI00FUNK               WTGSDR30
484800       MOVE       TFI-SUBF(TFI-I)   TO     FI00SUBF               WTGSDR30
484900       MOVE       TFI-SUBFO(TFI-I)  TO     FI00SUBF-OPEN          WTGSDR30
485000       MOVE       TFI-DDN(TFI-I)    TO     FI00U-DDNAME           WTGSDR30
485100       MOVE       TFI-KEYP(TFI-I)   TO     FI00U-KEYP             WTGSDR30
485200       MOVE       TFI-KEYL(TFI-I)   TO     FI00U-KEYL             WTGSDR30
485300                                                                  WTGSDR30
485400       MOVE       KC-DCFILE00       TO     PROGRAMM               WTGSDR30
485500       CALL       PROGRAMM          USING  CDFILE00               WTGSDR30
485600                                                                  WTGSDR30
485700       IF         FI00RC-ABEND                                    WTGSDR30
485800       THEN                                                       WTGSDR30
485900         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR30
486000       END-IF                                                     WTGSDR30
486100                                                                  WTGSDR30
486200     END-PERFORM                                                  WTGSDR30
486300     .                                                            WTGSDR30
486400                                                                  WTGSDR30
486500 OPEN-DCFILE00-END.                                               WTGSDR30
486600     EXIT.                                                        WTGSDR30
486700     EJECT                                                        WTGSDR30
486800*                                                                 WTGSDR30
486900***      SCHLIESSEN DATEIEN                                       WTGSDR30
487000*                                                                 WTGSDR30
487100     SKIP2                                                        WTGSDR30
487200 CLOSE-DCFILE00                                                   WTGSDR30
487300     SECTION.                                                     WTGSDR30
487400                                                                  WTGSDR30
487500     INITIALIZE CDFILE00                                          WTGSDR30
487600     SET        FI00F-CLOSE-ALL     TO     TRUE                   WTGSDR30
487700                                                                  WTGSDR30
487800     MOVE       KC-DCFILE00         TO     PROGRAMM               WTGSDR30
487900     CALL       PROGRAMM            USING  CDFILE00               WTGSDR30
488000                                                                  WTGSDR30
488100     IF         FI00RC-ABEND                                      WTGSDR30
488200     THEN                                                         WTGSDR30
488300       PERFORM  PROGRAMM-ABBRUCH                                  WTGSDR30
488400     END-IF                                                       WTGSDR30
488500                                                                  WTGSDR30
488600     .                                                            WTGSDR30
488700                                                                  WTGSDR30
488800 CLOSE-DCFILE00-END.                                              WTGSDR30
488900     EXIT.                                                        WTGSDR30
489000     EJECT                                                        WTGSDR30
489100*                                                                 WTGSDR30
489200***      ERÖFFNEN HAUPT-VA-CURSOR BATCH                           WTGSDR30
489300*                                                                 WTGSDR30
489400     SKIP2                                                        WTGSDR30
489500 OPEN-CUR-H01-B                                                   WTGSDR30
489600     SECTION.                                                     WTGSDR30
489700                                                                  WTGSDR30
489800     MOVE         KC-OP-H01-B   TO  DB2-ZUGRIFF                   WTGSDR30
489900                                                                  WTGSDR30
490000     EXEC SQL                                                     WTGSDR30
490100       OPEN       CUR-H01-B                                       WTGSDR30
490200     END-EXEC                                                     WTGSDR30
490300                                                                  WTGSDR30
490400     EVALUATE     SQLCODE                                         WTGSDR30
490500       WHEN       ZERO                                            WTGSDR30
490600         CONTINUE                                                 WTGSDR30
490700       WHEN       OTHER                                           WTGSDR30
490800         PERFORM  MERRDB2                                         WTGSDR30
490900                                                                  WTGSDR30
491000         SET      DUMP-NOPRINT  TO  TRUE                          WTGSDR30
491100         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR30
491200     END-EVALUATE                                                 WTGSDR30
491300     .                                                            WTGSDR30
491400                                                                  WTGSDR30
491500 OPEN-CUR-H01-B-END.                                              WTGSDR30
491600     EXIT.                                                        WTGSDR30
491700     EJECT                                                        WTGSDR30
491800*                                                                 WTGSDR30
491900***      LESEN HAUPT-VA-CURSOR BATCH                              WTGSDR30
492000*                                                                 WTGSDR30
492100     SKIP2                                                        WTGSDR30
492200 FETCH-CUR-H01-B                                                  WTGSDR30
492300     SECTION.                                                     WTGSDR30
492400                                                                  WTGSDR30
492500     MOVE   KC-FE-H01-B           TO  DB2-ZUGRIFF                 WTGSDR30
492600                                                                  WTGSDR30
492700                                                                  WTGSDR30
492800     EXEC SQL                                                     WTGSDR30
492900       FETCH      CUR-H01-B                                       WTGSDR30
493000         INTO    :WGP4INFO.REPORT-ID                              WTGSDR30
493100               , :BELEGTYP                                        WTGSDR30
493200               , :UEBERGEORDNETERBEL                              WTGSDR30
493300               , :WGP4INFO.MAND-ID                                WTGSDR30
493400               , :BELEGBERICHT                                    WTGSDR30
493500               , :KUERZEL                                         WTGSDR30
493600               , :ADRESSE1                                        WTGSDR30
493700               , :ADRESSE2                                        WTGSDR30
493800               , :ADRESSE3                                        WTGSDR30
493900               , :ADRESSE4                                        WTGSDR30
494000               , :ADRESSE5                                        WTGSDR30
494100               , :ADRESSE6                                        WTGSDR30
494200               , :SPRACHE                                         WTGSDR30
494300               , :REIHENFOLGE                                     WTGSDR30
494400               , :STRUKTURNUMMER                                  WTGSDR30
494500               , :DETAILDAT                                       WTGSDR30
494600               , :BLWESCHL-DNR-I                                  WTGSDR30
494700               , :BLWESCHL-DNR                                    WTGSDR30
494800               , :BLWESCHL-ORGC                                   WTGSDR30
494900     END-EXEC                                                     WTGSDR30
495000                                                                  WTGSDR30
495100     EVALUATE     SQLCODE                                         WTGSDR30
495200       WHEN       ZERO                                            WTGSDR30
495300         SET      CURSOR-OKAY     TO  TRUE                        WTGSDR30
495400         SET      CUR-H01-B-OKAY  TO  TRUE                        WTGSDR30
495500                                                                  WTGSDR30
495600**** UGB 4STELLIG, DAMIT IN WTGSDR-15 KEIN BLANK ZWISCHEN DEM UGB WTGSDR30
495700**** 'HF-ANF-LISTNR-UGB' UND DRUCK-KZ 'ANF-LISTNR-BO' ENTSTEHT.   WTGSDR30
495800**** (ISIS-VORVERARB. BRICHT NACH BLANK AB => IGNORIERT DRUCK-KZ) WTGSDR30
495900         IF       BELEGTYP            =  KC-ASP                   WTGSDR30
496000         THEN                                                     WTGSDR30
496100           MOVE   KC-ASPL         TO  BELEGTYP                    WTGSDR30
496200         END-IF                                                   WTGSDR30
496300                                                                  WTGSDR30
496400         IF       UEBERGEORDNETERBEL  =  KC-ASP                   WTGSDR30
496500         THEN                                                     WTGSDR30
496600           MOVE   KC-ASPL         TO  UEBERGEORDNETERBEL          WTGSDR30
496700         END-IF                                                   WTGSDR30
496800                                                                  WTGSDR30
496900         IF       BELEGTYP            =  KC-FAB                   WTGSDR30
497000         THEN                                                     WTGSDR30
497100           MOVE   KC-FABE         TO  BELEGTYP                    WTGSDR30
497200         END-IF                                                   WTGSDR30
497300                                                                  WTGSDR30
497400         IF       UEBERGEORDNETERBEL  =  KC-FAB                   WTGSDR30
497500         THEN                                                     WTGSDR30
497600           MOVE   KC-FABE         TO  UEBERGEORDNETERBEL          WTGSDR30
497700         END-IF                                                   WTGSDR30
497800                                                                  WTGSDR30
497900       WHEN      +100                                             WTGSDR30
498000         SET      CURSOR-EOF      TO  TRUE                        WTGSDR30
498100         SET      CUR-H01-B-EOF   TO  TRUE                        WTGSDR30
498200                                                                  WTGSDR30
498300       WHEN       OTHER                                           WTGSDR30
498400         PERFORM  MERRDB2                                         WTGSDR30
498500                                                                  WTGSDR30
498600         SET      DUMP-NOPRINT    TO  TRUE                        WTGSDR30
498700         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR30
498800     END-EVALUATE                                                 WTGSDR30
498900                                                                  WTGSDR30
499000     .                                                            WTGSDR30
499100                                                                  WTGSDR30
499200 FETCH-CUR-H01-B-END.                                             WTGSDR30
499300     EXIT.                                                        WTGSDR30
499400     EJECT                                                        WTGSDR30
499500*                                                                 WTGSDR30
499600***      SCHLIESSEN HAUPT-VA-CURSOR BATCH                         WTGSDR30
499700*                                                                 WTGSDR30
499800     SKIP2                                                        WTGSDR30
499900 CLOSE-CUR-H01-B                                                  WTGSDR30
500000     SECTION.                                                     WTGSDR30
500100                                                                  WTGSDR30
500200     MOVE         KC-CL-H01-B   TO  DB2-ZUGRIFF                   WTGSDR30
500300                                                                  WTGSDR30
500400     EXEC SQL                                                     WTGSDR30
500500       CLOSE      CUR-H01-B                                       WTGSDR30
500600     END-EXEC                                                     WTGSDR30
500700                                                                  WTGSDR30
500800                                                                  WTGSDR30
500900     EVALUATE     SQLCODE                                         WTGSDR30
501000       WHEN       ZERO                                            WTGSDR30
501100         CONTINUE                                                 WTGSDR30
501200       WHEN       OTHER                                           WTGSDR30
501300         PERFORM  MERRDB2                                         WTGSDR30
501400                                                                  WTGSDR30
501500         SET      DUMP-NOPRINT  TO  TRUE                          WTGSDR30
501600         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR30
501700     END-EVALUATE                                                 WTGSDR30
501800     .                                                            WTGSDR30
501900                                                                  WTGSDR30
502000 CLOSE-CUR-H01-B-END.                                             WTGSDR30
502100     EXIT.                                                        WTGSDR30
502200     EJECT                                                        WTGSDR30
502300*                                                                 WTGSDR30
502400***      ERÖFFNEN HAUPT-VA-CURSOR ONLINE                          WTGSDR30
502500*                                                                 WTGSDR30
502600     SKIP2                                                        WTGSDR30
502700 OPEN-CUR-H01-O                                                   WTGSDR30
502800     SECTION.                                                     WTGSDR30
502900                                                                  WTGSDR30
503000     MOVE         KC-OP-H01-O   TO  DB2-ZUGRIFF                   WTGSDR30
503100                                                                  WTGSDR30
503200     EXEC SQL                                                     WTGSDR30
503300       OPEN       CUR-H01-O                                       WTGSDR30
503400     END-EXEC                                                     WTGSDR30
503500                                                                  WTGSDR30
503600     EVALUATE     SQLCODE                                         WTGSDR30
503700       WHEN       ZERO                                            WTGSDR30
503800         CONTINUE                                                 WTGSDR30
503900       WHEN       OTHER                                           WTGSDR30
504000         PERFORM  MERRDB2                                         WTGSDR30
504100                                                                  WTGSDR30
504200         SET      DUMP-NOPRINT  TO  TRUE                          WTGSDR30
504300         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR30
504400     END-EVALUATE                                                 WTGSDR30
504500     .                                                            WTGSDR30
504600                                                                  WTGSDR30
504700 OPEN-CUR-H01-O-END.                                              WTGSDR30
504800     EXIT.                                                        WTGSDR30
504900     EJECT                                                        WTGSDR30
505000*                                                                 WTGSDR30
505100***      LESEN HAUPT-VA-CURSOR ONLINE                             WTGSDR30
505200*                                                                 WTGSDR30
505300     SKIP2                                                        WTGSDR30
505400 FETCH-CUR-H01-O                                                  WTGSDR30
505500     SECTION.                                                     WTGSDR30
505600                                                                  WTGSDR30
505700     MOVE   KC-FE-H01-O           TO  DB2-ZUGRIFF                 WTGSDR30
505800                                                                  WTGSDR30
505900     EXEC SQL                                                     WTGSDR30
506000       FETCH      CUR-H01-O                                       WTGSDR30
506100         INTO    :WGP4INFO.REPORT-ID                              WTGSDR30
506200               , :BELEGTYP                                        WTGSDR30
506300               , :UEBERGEORDNETERBEL                              WTGSDR30
506400               , :WGP4INFO.MAND-ID                                WTGSDR30
506500               , :BELEGBERICHT                                    WTGSDR30
506600               , :KUERZEL                                         WTGSDR30
506700               , :ADRESSE1                                        WTGSDR30
506800               , :ADRESSE2                                        WTGSDR30
506900               , :ADRESSE3                                        WTGSDR30
507000               , :ADRESSE4                                        WTGSDR30
507100               , :ADRESSE5                                        WTGSDR30
507200               , :ADRESSE6                                        WTGSDR30
507300               , :SPRACHE                                         WTGSDR30
507400               , :REIHENFOLGE                                     WTGSDR30
507500               , :STRUKTURNUMMER                                  WTGSDR30
507600               , :DETAILDAT                                       WTGSDR30
507700               , :BLWESCHL-DNR-I                                  WTGSDR30
507800               , :BLWESCHL-DNR                                    WTGSDR30
507900               , :BLWESCHL-ORGC                                   WTGSDR30
508000     END-EXEC                                                     WTGSDR30
508100                                                                  WTGSDR30
508200     EVALUATE     SQLCODE                                         WTGSDR30
508300       WHEN       ZERO                                            WTGSDR30
508400         SET      CURSOR-OKAY     TO  TRUE                        WTGSDR30
508500         SET      CUR-H01-O-OKAY  TO  TRUE                        WTGSDR30
508600                                                                  WTGSDR30
508700       WHEN      +100                                             WTGSDR30
508800         SET      CURSOR-EOF      TO  TRUE                        WTGSDR30
508900         SET      CUR-H01-O-EOF   TO  TRUE                        WTGSDR30
509000                                                                  WTGSDR30
509100       WHEN       OTHER                                           WTGSDR30
509200         PERFORM  MERRDB2                                         WTGSDR30
509300                                                                  WTGSDR30
509400         SET      DUMP-NOPRINT    TO  TRUE                        WTGSDR30
509500         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR30
509600     END-EVALUATE                                                 WTGSDR30
509700     .                                                            WTGSDR30
509800                                                                  WTGSDR30
509900 FETCH-CUR-H01-O-END.                                             WTGSDR30
510000     EXIT.                                                        WTGSDR30
510100     EJECT                                                        WTGSDR30
510200*                                                                 WTGSDR30
510300***      SCHLIESSEN HAUPT-VA-CURSOR ONLINE                        WTGSDR30
510400*                                                                 WTGSDR30
510500     SKIP2                                                        WTGSDR30
510600 CLOSE-CUR-H01-O                                                  WTGSDR30
510700     SECTION.                                                     WTGSDR30
510800                                                                  WTGSDR30
510900     MOVE         KC-CL-H01-O   TO  DB2-ZUGRIFF                   WTGSDR30
511000                                                                  WTGSDR30
511100     EXEC SQL                                                     WTGSDR30
511200       CLOSE      CUR-H01-O                                       WTGSDR30
511300     END-EXEC                                                     WTGSDR30
511400                                                                  WTGSDR30
511500     EVALUATE     SQLCODE                                         WTGSDR30
511600       WHEN       ZERO                                            WTGSDR30
511700         CONTINUE                                                 WTGSDR30
511800       WHEN       OTHER                                           WTGSDR30
511900         PERFORM  MERRDB2                                         WTGSDR30
512000                                                                  WTGSDR30
512100         SET      DUMP-NOPRINT  TO  TRUE                          WTGSDR30
512200         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR30
512300     END-EVALUATE                                                 WTGSDR30
512400     .                                                            WTGSDR30
512500                                                                  WTGSDR30
512600 CLOSE-CUR-H01-O-END.                                             WTGSDR30
512700     EXIT.                                                        WTGSDR30
512800     EJECT                                                        WTGSDR30
512900                                                                  WTGSDR30
513000*                                                                 WTGSDR30
513100***      ÖFFNEN CURSOR BELEGUNTERDRÜCKUNGEN                       WTGSDR30
513200*                                                                 WTGSDR30
513300     SKIP2                                                        WTGSDR30
513400 OPEN-CUR-BEUN                                                    WTGSDR30
513500     SECTION.                                                     WTGSDR30
513600                                                                  WTGSDR30
513700     MOVE         KC-OP-BEUN    TO  DB2-ZUGRIFF                   WTGSDR30
513800                                                                  WTGSDR30
513900     EXEC SQL                                                     WTGSDR30
514000       OPEN       CUR-BEUN                                        WTGSDR30
514100     END-EXEC                                                     WTGSDR30
514200                                                                  WTGSDR30
514300     EVALUATE     SQLCODE                                         WTGSDR30
514400       WHEN       ZERO                                            WTGSDR30
514500         CONTINUE                                                 WTGSDR30
514600       WHEN       OTHER                                           WTGSDR30
514700         PERFORM  MERRDB2                                         WTGSDR30
514800                                                                  WTGSDR30
514900         SET      DUMP-NOPRINT  TO  TRUE                          WTGSDR30
515000         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR30
515100     END-EVALUATE                                                 WTGSDR30
515200     .                                                            WTGSDR30
515300                                                                  WTGSDR30
515400 OPEN-CUR-BEUN-END.                                               WTGSDR30
515500     EXIT.                                                        WTGSDR30
515600     EJECT                                                        WTGSDR30
515700*                                                                 WTGSDR30
515800***      LESEN CURSOR BELEGUNTERDRÜCKUNGEN                        WTGSDR30
515900*                                                                 WTGSDR30
516000     SKIP2                                                        WTGSDR30
516100 FETCH-CUR-BEUN                                                   WTGSDR30
516200     SECTION.                                                     WTGSDR30
516300                                                                  WTGSDR30
516400     MOVE   KC-FE-BEUN            TO  DB2-ZUGRIFF                 WTGSDR30
516500                                                                  WTGSDR30
516600     EXEC SQL                                                     WTGSDR30
516700       FETCH      CUR-BEUN                                        WTGSDR30
516800         INTO    :WGM4STDA.STDA-KEY                               WTGSDR30
516900                ,:WGM4STDA.STDA-ANAME                             WTGSDR30
517000                ,:WGM4STDA.STDA-VALUE                             WTGSDR30
517100     END-EXEC                                                     WTGSDR30
517200                                                                  WTGSDR30
517300     EVALUATE     SQLCODE                                         WTGSDR30
517400       WHEN      +100                                             WTGSDR30
517500       WHEN       ZERO                                            WTGSDR30
517600         CONTINUE                                                 WTGSDR30
517700       WHEN       OTHER                                           WTGSDR30
517800         PERFORM  MERRDB2                                         WTGSDR30
517900                                                                  WTGSDR30
518000         SET      DUMP-NOPRINT   TO  TRUE                         WTGSDR30
518100         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR30
518200     END-EVALUATE                                                 WTGSDR30
518300     .                                                            WTGSDR30
518400                                                                  WTGSDR30
518500 FETCH-CUR-BEUN-END.                                              WTGSDR30
518600     EXIT.                                                        WTGSDR30
518700     EJECT                                                        WTGSDR30
518800*                                                                 WTGSDR30
518900***      SCHLIESSEN CURSOR BELEGUNTERDRÜCKUNGEN                   WTGSDR30
519000*                                                                 WTGSDR30
519100     SKIP2                                                        WTGSDR30
519200 CLOSE-CUR-BEUN                                                   WTGSDR30
519300     SECTION.                                                     WTGSDR30
519400                                                                  WTGSDR30
519500     MOVE         KC-CL-BEUN    TO  DB2-ZUGRIFF                   WTGSDR30
519600                                                                  WTGSDR30
519700     EXEC SQL                                                     WTGSDR30
519800       CLOSE      CUR-BEUN                                        WTGSDR30
519900     END-EXEC                                                     WTGSDR30
520000                                                                  WTGSDR30
520100     EVALUATE     SQLCODE                                         WTGSDR30
520200       WHEN       ZERO                                            WTGSDR30
520300         CONTINUE                                                 WTGSDR30
520400       WHEN       OTHER                                           WTGSDR30
520500         PERFORM  MERRDB2                                         WTGSDR30
520600                                                                  WTGSDR30
520700         SET      DUMP-NOPRINT  TO  TRUE                          WTGSDR30
520800         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR30
520900     END-EVALUATE                                                 WTGSDR30
521000     .                                                            WTGSDR30
521100                                                                  WTGSDR30
521200 CLOSE-CUR-BEUN-END.                                              WTGSDR30
521300     EXIT.                                                        WTGSDR30
521400     EJECT                                                        WTGSDR30
521500*                                                                 WTGSDR30
521600***      ÖFFNEN CURSOR BELEGUNTERDRÜCKUNGEN - Ausnahmen           WTGSDR30
521700*                                                                 WTGSDR30
521800     SKIP2                                                        WTGSDR30
521900 OPEN-CUR-BEUN-AUSN                                               WTGSDR30
522000     SECTION.                                                     WTGSDR30
522100                                                                  WTGSDR30
522200     MOVE         KC-OP-BEUN-AUSN    TO  DB2-ZUGRIFF              WTGSDR30
522300                                                                  WTGSDR30
522400     EXEC SQL                                                     WTGSDR30
522500       OPEN       CUR-BEUN-AUSN                                   WTGSDR30
522600     END-EXEC                                                     WTGSDR30
522700                                                                  WTGSDR30
522800     EVALUATE     SQLCODE                                         WTGSDR30
522900       WHEN       ZERO                                            WTGSDR30
523000         CONTINUE                                                 WTGSDR30
523100       WHEN       OTHER                                           WTGSDR30
523200         PERFORM  MERRDB2                                         WTGSDR30
523300                                                                  WTGSDR30
523400         SET      DUMP-NOPRINT  TO  TRUE                          WTGSDR30
523500         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR30
523600     END-EVALUATE                                                 WTGSDR30
523700     .                                                            WTGSDR30
523800                                                                  WTGSDR30
523900 OPEN-CUR-BEUN-AUSN-END.                                          WTGSDR30
524000     EXIT.                                                        WTGSDR30
524100     EJECT                                                        WTGSDR30
524200*                                                                 WTGSDR30
524300***      LESEN CURSOR BELEGUNTERDRÜCKUNGEN - Ausnahmen            WTGSDR30
524400*                                                                 WTGSDR30
524500     SKIP2                                                        WTGSDR30
524600 FETCH-CUR-BEUN-AUSN                                              WTGSDR30
524700     SECTION.                                                     WTGSDR30
524800                                                                  WTGSDR30
524900     MOVE   KC-FE-BEUN-AUSN        TO  DB2-ZUGRIFF                WTGSDR30
525000                                                                  WTGSDR30
525100     EXEC SQL                                                     WTGSDR30
525200       FETCH      CUR-BEUN-AUSN                                   WTGSDR30
525300         INTO    :HF-GESCHAEFTSFALL                               WTGSDR30
525400                ,:HF-OE                                           WTGSDR30
525500                ,:HF-DEPOTNUMMER                                  WTGSDR30
525600                ,:HF-GILT-VON                                     WTGSDR30
525700                ,:HF-GILT-BIS                                     WTGSDR30
525800     END-EXEC                                                     WTGSDR30
525900                                                                  WTGSDR30
526000     EVALUATE     SQLCODE                                         WTGSDR30
526100       WHEN      +100                                             WTGSDR30
526200       WHEN       ZERO                                            WTGSDR30
526300         CONTINUE                                                 WTGSDR30
526400       WHEN       OTHER                                           WTGSDR30
526500         PERFORM  MERRDB2                                         WTGSDR30
526600                                                                  WTGSDR30
526700         SET      DUMP-NOPRINT   TO  TRUE                         WTGSDR30
526800         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR30
526900     END-EVALUATE                                                 WTGSDR30
527000     .                                                            WTGSDR30
527100                                                                  WTGSDR30
527200 FETCH-CUR-BEUN-AUSN-END.                                         WTGSDR30
527300     EXIT.                                                        WTGSDR30
527400     EJECT                                                        WTGSDR30
527500*                                                                 WTGSDR30
527600***      SCHLIESSEN CURSOR BELEGUNTERDRÜCKUNGEN - Ausnahmen       WTGSDR30
527700*                                                                 WTGSDR30
527800     SKIP2                                                        WTGSDR30
527900 CLOSE-CUR-BEUN-AUSN                                              WTGSDR30
528000     SECTION.                                                     WTGSDR30
528100                                                                  WTGSDR30
528200     MOVE         KC-CL-BEUN-AUSN    TO  DB2-ZUGRIFF              WTGSDR30
528300                                                                  WTGSDR30
528400     EXEC SQL                                                     WTGSDR30
528500       CLOSE      CUR-BEUN-AUSN                                   WTGSDR30
528600     END-EXEC                                                     WTGSDR30
528700                                                                  WTGSDR30
528800     EVALUATE     SQLCODE                                         WTGSDR30
528900       WHEN       ZERO                                            WTGSDR30
529000         CONTINUE                                                 WTGSDR30
529100       WHEN       OTHER                                           WTGSDR30
529200         PERFORM  MERRDB2                                         WTGSDR30
529300                                                                  WTGSDR30
529400         SET      DUMP-NOPRINT  TO  TRUE                          WTGSDR30
529500         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR30
529600     END-EVALUATE                                                 WTGSDR30
529700     .                                                            WTGSDR30
529800                                                                  WTGSDR30
529900 CLOSE-CUR-BEUN-AUSN-END.                                         WTGSDR30
530000     EXIT.                                                        WTGSDR30
530100     EJECT                                                        WTGSDR30
530200*.MC.S @DEM-919/06.07.2017                                        WTGSDR30
530300*                                                                 WTGSDR30
530400***  Prüfen auf Zusatzvereinbarung "Elektronischer Belegversand"  WTGSDR30
530500*                                                                 WTGSDR30
530600 PRUEFEN-ELBE                                                     WTGSDR30
530700     SECTION.                                                     WTGSDR30
530800                                                                  WTGSDR30
530900     SET          ELBE-N            TO  TRUE                      WTGSDR30
531000                                                                  WTGSDR30
531100**** DAMIT WIR NICHT UNNÖTIG NOCHMALS LESEN: NUR WENN NOREAD      WTGSDR30
531200     IF           SEL-WG4DEPOT-NOREAD                             WTGSDR30
531300     THEN                                                         WTGSDR30
531400       MOVE       HF-INST           TO  MAND-ID OF WG4DEPOT       WTGSDR30
531500       MOVE       HF-COLD-DNR       TO  NUMMER  OF WG4DEPOT       WTGSDR30
531600       PERFORM    SELECT-WG4DEPOT                                 WTGSDR30
531700                                                                  WTGSDR30
531800       IF         NOT SEL-WG4DEPOT-OK                             WTGSDR30
531900       AND        HF-INST            = 'EASYBANK'                 WTGSDR30
532000       THEN                                                       WTGSDR30
532100         MOVE    '036'               TO MAND-ID OF WG4DEPOT       WTGSDR30
532200         PERFORM  SELECT-WG4DEPOT                                 WTGSDR30
532300         IF       SEL-WG4DEPOT-OK                                 WTGSDR30
532400         THEN                                                     WTGSDR30
532500           SET    DEPOT-036-J        TO TRUE                      WTGSDR30
532600         END-IF                                                   WTGSDR30
532700       END-IF                                                     WTGSDR30
532800     END-IF                                                       WTGSDR30
532900                                                                  WTGSDR30
533000**** DATEN VON DIESEM LESEN ODER AUS BEF-COLD-SATZ:               WTGSDR30
533100     IF           SEL-WG4DEPOT-OK                                 WTGSDR30
533200     THEN                                                         WTGSDR30
533300       EVALUATE   TRUE                                            WTGSDR30
533400       WHEN       DEPOT-036-J                                     WTGSDR30
533500         SET      ELBE-J             TO TRUE                      WTGSDR30
533600                                                                  WTGSDR30
533700       WHEN       OTHER                                           WTGSDR30
533800         MOVE     DEPOT-ID OF WG4DEPOT                            WTGSDR30
533900         TO       DEPOT-ID OF WGCZUSVB                            WTGSDR30
534000         PERFORM  ABFRAGE-ELBE                                    WTGSDR30
534100       END-EVALUATE                                               WTGSDR30
534200     END-IF                                                       WTGSDR30
534300     .                                                            WTGSDR30
534400                                                                  WTGSDR30
534500 PRUEFEN-ELBE-END.                                                WTGSDR30
534600     EXIT.                                                        WTGSDR30
534700     EJECT                                                        WTGSDR30
534800*.MC.E @DEM-919/06.07.2017                                        WTGSDR30
534900*                                                                 WTGSDR30
535000***  Ermitteln Depot-Nr. für Zugriff auf ZUSVB                    WTGSDR30
535100*                                                                 WTGSDR30
535200 SELECT-WG4DEPOT                                                  WTGSDR30
535300     SECTION.                                                     WTGSDR30
535400                                                                  WTGSDR30
535500     MOVE       KC-SE-WG4DEPOT   TO   DB2-ZUGRIFF                 WTGSDR30
535600                                                                  WTGSDR30
535700     EXEC SQL                                                     WTGSDR30
535800       SELECT   DEPOT_ID                                          WTGSDR30
535900               ,DEPOT_SYSSTATUS                                   WTGSDR30
536000               ,ORGEH_CODE                                        WTGSDR30
536100               ,BETREUENDE_STELLE                                 WTGSDR30
536200               ,DEVISENDOMIZIL                                    WTGSDR30
536300               ,STEUERDOMIZIL                                     WTGSDR30
536400               ,STAATSBUERGERSCHFT                                WTGSDR30
536500               ,UST_QUALITAET                                     WTGSDR30
536600               ,BEZEICHNUNG_1                                     WTGSDR30
536700               ,CHAR(EROEFFNUNGS_DATUM,ISO)                       WTGSDR30
536800       INTO    :WG4DEPOT.DEPOT-ID                                 WTGSDR30
536900              ,:WG4DEPOT.DEPOT-SYSSTATUS                          WTGSDR30
537000              ,:WG4DEPOT.ORGEH-CODE                               WTGSDR30
537100              ,:WG4DEPOT.BETREUENDE-STELLE                        WTGSDR30
537200              ,:WG4DEPOT.DEVISENDOMIZIL                           WTGSDR30
537300              ,:WG4DEPOT.STEUERDOMIZIL                            WTGSDR30
537400              ,:WG4DEPOT.STAATSBUERGERSCHFT                       WTGSDR30
537500              ,:WG4DEPOT.UST-QUALITAET                            WTGSDR30
537600              ,:WG4DEPOT.BEZEICHNUNG-1                            WTGSDR30
537700              ,:WG4DEPOT.EROEFFNUNGS-DATUM                        WTGSDR30
537800       FROM     WG4DEPOT                                          WTGSDR30
537900       WHERE    NUMMER            =  :WG4DEPOT.NUMMER             WTGSDR30
538000         AND    MAND_ID           =  :WG4DEPOT.MAND-ID            WTGSDR30
538100         AND    DEPOT_DELKEY      =   0                           WTGSDR30
538200         AND    DEPOT_SYSSTATUS   IN (0, 1)                       WTGSDR30
538300     END-EXEC.                                                    WTGSDR30
538400                                                                  WTGSDR30
538500     EVALUATE   SQLCODE                                           WTGSDR30
538600     WHEN       ZERO                                              WTGSDR30
538700       SET      SEL-WG4DEPOT-OK  TO   TRUE                        WTGSDR30
538800                                                                  WTGSDR30
538900     WHEN      +100                                               WTGSDR30
539000       SET      SEL-WG4DEPOT-NOK TO   TRUE                        WTGSDR30
539100                                                                  WTGSDR30
539200     WHEN       OTHER                                             WTGSDR30
539300       PERFORM  DB2-ERROR-HANDLE                                  WTGSDR30
539400     END-EVALUATE                                                 WTGSDR30
539500     .                                                            WTGSDR30
539600                                                                  WTGSDR30
539700 SELECT-WG4DEPOT-END.                                             WTGSDR30
539800     EXIT.                                                        WTGSDR30
539900     EJECT                                                        WTGSDR30
540000*                                                                 WTGSDR30
540100***      Zugriff auf  ZUSVB                                       WTGSDR30
540200*                                                                 WTGSDR30
540300     SKIP3                                                        WTGSDR30
540400 ABFRAGE-ELBE                                                     WTGSDR30
540500     SECTION.                                                     WTGSDR30
540600                                                                  WTGSDR30
540700     MOVE      KC-ABFRAGE-ZUSVB-ELBE   TO  DB2-ZUGRIFF            WTGSDR30
540800                                                                  WTGSDR30
540900     EXEC SQL                                                     WTGSDR30
541000     SELECT   'X'                                                 WTGSDR30
541100       INTO   :HF-DUMMY                                           WTGSDR30
541200       FROM    WG4ZUSVB                                           WTGSDR30
541300       WHERE   DEPOT_ID            =  :WGCZUSVB.DEPOT-ID          WTGSDR30
541400       AND     MITTEILUNGS_GRUPPE  =  :KC-MAND                    WTGSDR30
541500       AND     MITTEILUNGS_ART     =  :KC-MAZ2                    WTGSDR30
541600       AND     ZUSVB_SYSSTATUS     =   0                          WTGSDR30
541700       AND     ZUSVB_DELKEY        =   0                          WTGSDR30
541800       AND     CURRENT_DATE BETWEEN GILT_VON AND GILT_BIS         WTGSDR30
541900     FETCH     FIRST ROW ONLY                                     WTGSDR30
542000     WITH      UR                                                 WTGSDR30
542100     END-EXEC                                                     WTGSDR30
542200                                                                  WTGSDR30
542300     EVALUATE  SQLCODE                                            WTGSDR30
542400     WHEN      ZERO                                               WTGSDR30
542500       SET     ELBE-J                  TO  TRUE                   WTGSDR30
542600                                                                  WTGSDR30
542700     WHEN     +100                                                WTGSDR30
542800       CONTINUE                                                   WTGSDR30
542900                                                                  WTGSDR30
543000     WHEN      OTHER                                              WTGSDR30
543100       PERFORM DB2-ERROR-HANDLE                                   WTGSDR30
543200     END-EVALUATE                                                 WTGSDR30
543300                                                                  WTGSDR30
543400     .                                                            WTGSDR30
543500                                                                  WTGSDR30
543600 ABFRAGE-ELBE-END.                                                WTGSDR30
543700     EXIT.                                                        WTGSDR30
543800     EJECT                                                        WTGSDR30
543900*                                                                 WTGSDR30
544000***      DAZULESEN WERTE ZUR BELEGUNTERDRÜCKUNG                   WTGSDR30
544100*                                                                 WTGSDR30
544200     SKIP2                                                        WTGSDR30
544300 SELECT-BEUN                                                      WTGSDR30
544400     SECTION.                                                     WTGSDR30
544500                                                                  WTGSDR30
544600     MOVE         KC-SE-BEUN      TO  DB2-ZUGRIFF                 WTGSDR30
544700                                                                  WTGSDR30
544800     EXEC SQL                                                     WTGSDR30
544900       SELECT     GESCHAEFTSFALL                                  WTGSDR30
545000                 ,GESCHAEFTSART                                   WTGSDR30
545100                 ,ISIN                                            WTGSDR30
545200                 ,MAND_ID                                         WTGSDR30
545300                 ,BETRAG                                          WTGSDR30
545400                 ,OE                                              WTGSDR30
545500                 ,DEPOTNR                                         WTGSDR30
545600                 ,KONTONR                                         WTGSDR30
545700                 ,VERWAHRART                                      WTGSDR30
545800                 ,KURS                                            WTGSDR30
545900       INTO      :WGP4BEUN.GESCHAEFTSFALL                         WTGSDR30
546000                ,:WGP4BEUN.GESCHAEFTSART                          WTGSDR30
546100                ,:WGP4BEUN.ISIN                                   WTGSDR30
546200                ,:WGP4BEUN.MAND-ID                                WTGSDR30
546300                ,:WGP4BEUN.BETRAG                                 WTGSDR30
546400                ,:WGP4BEUN.OE                                     WTGSDR30
546500                ,:WGP4BEUN.DEPOTNR                                WTGSDR30
546600                ,:WGP4BEUN.KONTONR                                WTGSDR30
546700                ,:WGP4BEUN.VERWAHRART                             WTGSDR30
546800                ,:WGP4BEUN.KURS                                   WTGSDR30
546900       FROM       WGP4BEUN                                        WTGSDR30
547000       WHERE      REPORT_ID       =  :WGP4INFO.REPORT-ID          WTGSDR30
547100     END-EXEC.                                                    WTGSDR30
547200                                                                  WTGSDR30
547300     EVALUATE     SQLCODE                                         WTGSDR30
547400       WHEN       ZERO                                            WTGSDR30
547500       WHEN      +100                                             WTGSDR30
547600         CONTINUE                                                 WTGSDR30
547700                                                                  WTGSDR30
547800       WHEN       OTHER                                           WTGSDR30
547900         PERFORM  MERRDB2                                         WTGSDR30
548000                                                                  WTGSDR30
548100         SET      DUMP-NOPRINT    TO  TRUE                        WTGSDR30
548200         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR30
548300     END-EVALUATE                                                 WTGSDR30
548400     .                                                            WTGSDR30
548500                                                                  WTGSDR30
548600 SELECT-BEUN-END.                                                 WTGSDR30
548700     EXIT.                                                        WTGSDR30
548800     EJECT                                                        WTGSDR30
548900*                                                                 WTGSDR30
549000***      ERMITTELN DRUCKER ZUM USER (ÜBER INFO.REPORT-ID)         WTGSDR30
549100*                                                                 WTGSDR30
549200     SKIP2                                                        WTGSDR30
549300 SELECT-DRUCKER                                                   WTGSDR30
549400     SECTION.                                                     WTGSDR30
549500                                                                  WTGSDR30
549600     MOVE         KC-SE-DRUCKER   TO  DB2-ZUGRIFF                 WTGSDR30
549700                                                                  WTGSDR30
549800     EXEC SQL                                                     WTGSDR30
549900       SELECT     B.DRUCKER                                       WTGSDR30
550000               ,  A.USERNAME                                      WTGSDR30
550100       INTO      :WGP4DRUS.DRUCKER                                WTGSDR30
550200               , :WGP4INFO.USERNAME                               WTGSDR30
550300       FROM       WGP4INFO A                                      WTGSDR30
550400               ,  WGP4DRUS B                                      WTGSDR30
550500       WHERE      A.REPORT_ID     =  :K01RPID                     WTGSDR30
550600       AND        A.USERNAME      =   B.USERNAME                  WTGSDR30
550700     END-EXEC.                                                    WTGSDR30
550800                                                                  WTGSDR30
550900     EVALUATE     SQLCODE                                         WTGSDR30
551000       WHEN       ZERO                                            WTGSDR30
551100         SET      DRUCKER-OKAY    TO  TRUE                        WTGSDR30
551200         MOVE     USERNAME                                        WTGSDR30
551300           OF     WGP4INFO        TO  ANF-PERSNR                  WTGSDR30
551400                                                                  WTGSDR30
551500       WHEN      +100                                             WTGSDR30
551600         SET      DRUCKER-NOTF    TO  TRUE                        WTGSDR30
551700                                                                  WTGSDR30
551800       WHEN       OTHER                                           WTGSDR30
551900         PERFORM  MERRDB2                                         WTGSDR30
552000                                                                  WTGSDR30
552100         SET      DUMP-NOPRINT    TO  TRUE                        WTGSDR30
552200         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR30
552300     END-EVALUATE                                                 WTGSDR30
552400     .                                                            WTGSDR30
552500                                                                  WTGSDR30
552600 SELECT-DRUCKER-END.                                              WTGSDR30
552700     EXIT.                                                        WTGSDR30
552800     EJECT                                                        WTGSDR30
552900*                                                                 WTGSDR30
553000***      ERMITTELN DEFAULT-DRUCKER (ÜBER DEFAULT-USER)            WTGSDR30
553100***      EINTRAG MUSS VORHANDEN SEIN                              WTGSDR30
553200*                                                                 WTGSDR30
553300     SKIP2                                                        WTGSDR30
553400 SELECT-DRUCKER-DEFAULT                                           WTGSDR30
553500     SECTION.                                                     WTGSDR30
553600                                                                  WTGSDR30
553700     MOVE         KC-SE-DRUCKER-DEF    TO  DB2-ZUGRIFF            WTGSDR30
553800                                                                  WTGSDR30
553900     EXEC SQL                                                     WTGSDR30
554000       SELECT     A.DRUCKER                                       WTGSDR30
554100       INTO      :WGP4DRUS.DRUCKER                                WTGSDR30
554200       FROM       WGP4DRUS A                                      WTGSDR30
554300       WHERE      A.USERNAME = :KC-DRUS-KEY-DEFAULT               WTGSDR30
554400     END-EXEC.                                                    WTGSDR30
554500                                                                  WTGSDR30
554600     EVALUATE     SQLCODE                                         WTGSDR30
554700       WHEN       ZERO                                            WTGSDR30
554800         SET      DRUCKER-OKAY         TO  TRUE                   WTGSDR30
554900                                                                  WTGSDR30
555000       WHEN       OTHER                                           WTGSDR30
555100         PERFORM  MERRDB2                                         WTGSDR30
555200                                                                  WTGSDR30
555300         SET      DUMP-NOPRINT         TO  TRUE                   WTGSDR30
555400         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR30
555500     END-EVALUATE                                                 WTGSDR30
555600     .                                                            WTGSDR30
555700                                                                  WTGSDR30
555800 SELECT-DRUCKER-DEFAULT-END.                                      WTGSDR30
555900     EXIT.                                                        WTGSDR30
556000     EJECT                                                        WTGSDR30
556100*                                                                 WTGSDR30
556200***      KUNDEN-E-MAIL u MIFID-KAT                                WTGSDR30
556300***      ÜBER AKDP.DNR AUS AKUN ERMITTELN                         WTGSDR30
556400*                                                                 WTGSDR30
556500     SKIP2                                                        WTGSDR30
556600 SELECT-WGD4AKUN                                                  WTGSDR30
556700     SECTION.                                                     WTGSDR30
556800                                                                  WTGSDR30
556900     MOVE     'SE-WGD4AKUN'     TO  DB2-ZUGRIFF                   WTGSDR30
557000                                                                  WTGSDR30
557100     EXEC SQL                                                     WTGSDR30
557200       SELECT  AKUN_EMAIL                                         WTGSDR30
557300              ,AKUN_MIFID                                         WTGSDR30
557400       INTO   :AKUN-EMAIL                                         WTGSDR30
557500             ,:AKUN-MIFID                                         WTGSDR30
557600       FROM    WGD4AKDP                                           WTGSDR30
557700              ,WGD4AKUN                                           WTGSDR30
557800       WHERE   AKDP_MAND_ID      = :AKDP-MAND-ID                  WTGSDR30
557900       AND     AKDP_DNR          = :AKDP-DNR                      WTGSDR30
558000       AND     AKDP_BEZ_KZ       = 'H'                            WTGSDR30
558100       AND     AKDP_MAND_ID      =  AKUN_MAND_ID                  WTGSDR30
558200       AND     AKDP_KNR          =  AKUN_KNR                      WTGSDR30
558300       FETCH   FIRST ROW ONLY                                     WTGSDR30
558400       WITH    UR                                                 WTGSDR30
558500     END-EXEC.                                                    WTGSDR30
558600                                                                  WTGSDR30
558700                                                                  WTGSDR30
558800     EVALUATE   SQLCODE                                           WTGSDR30
558900     WHEN       ZERO                                              WTGSDR30
559000       CONTINUE                                                   WTGSDR30
559100                                                                  WTGSDR30
559200     WHEN      +100                                               WTGSDR30
559300       MOVE     SPACES          TO  AKUN-EMAIL                    WTGSDR30
559400       MOVE     SPACES          TO  AKUN-MIFID                    WTGSDR30
559500                                                                  WTGSDR30
559600     WHEN       OTHER                                             WTGSDR30
559700       PERFORM  MERRDB2                                           WTGSDR30
559800       PERFORM  PROGRAMM-ABBRUCH                                  WTGSDR30
559900     END-EVALUATE                                                 WTGSDR30
560000                                                                  WTGSDR30
560100     .                                                            WTGSDR30
560200                                                                  WTGSDR30
560300 SELECT-WGD4AKUN-END.                                             WTGSDR30
560400     EXIT.                                                        WTGSDR30
560500     EJECT                                                        WTGSDR30
560600*                                                                 WTGSDR30
560700***      UPDATE WGP4INFO: VERARBEITUNGSKENNZ. AUF 1 SETZEN        WTGSDR30
560800***      ACHTUNG: ES WIRD DAS GRUWE-FELD-ALT VERWENDET            WTGSDR30
560900***               (KEINE ALLGEMEIN VERWENDBARE QUERY)!            WTGSDR30
561000*                                                                 WTGSDR30
561100     SKIP2                                                        WTGSDR30
561200 UPDATE-INFO-VAKZ                                                 WTGSDR30
561300     SECTION.                                                     WTGSDR30
561400                                                                  WTGSDR30
561500     MOVE         KC-UP-INFO-VAKZ   TO  DB2-ZUGRIFF               WTGSDR30
561600                                                                  WTGSDR30
561700     EXEC SQL                                                     WTGSDR30
561800       UPDATE     WGP4INFO                                        WTGSDR30
561900       SET        VARB_KZ            = :HF-VAKZ-UPDATE            WTGSDR30
562000                 ,VERARBEITUNGSZEIT  =  CURRENT TIMESTAMP         WTGSDR30
562100       WHERE      REPORT_ID          = :HF-RPID-ALT               WTGSDR30
562200     END-EXEC                                                     WTGSDR30
562300                                                                  WTGSDR30
562400                                                                  WTGSDR30
562500     EVALUATE     SQLCODE                                         WTGSDR30
562600       WHEN       ZERO                                            WTGSDR30
562700         CONTINUE                                                 WTGSDR30
562800       WHEN       OTHER                                           WTGSDR30
562900         PERFORM  MERRDB2                                         WTGSDR30
563000                                                                  WTGSDR30
563100         SET      DUMP-NOPRINT      TO  TRUE                      WTGSDR30
563200         PERFORM  PROGRAMM-ABBRUCH                                WTGSDR30
563300     END-EVALUATE                                                 WTGSDR30
563400                                                                  WTGSDR30
563500     .                                                            WTGSDR30
563600                                                                  WTGSDR30
563700 UPDATE-INFO-VAKZ-END.                                            WTGSDR30
563800     EXIT.                                                        WTGSDR30
563900     EJECT                                                        WTGSDR30
564000*                                                                 WTGSDR30
564100***      FEHLERBEHANDLUNG - DB2 (PROGRAMM-ABBRUCH!)               WTGSDR30
564200*                                                                 WTGSDR30
564300     SKIP2                                                        WTGSDR30
564400 DB2-ERROR-HANDLE                                                 WTGSDR30
564500     SECTION.                                                     WTGSDR30
564600                                                                  WTGSDR30
564700     PERFORM MERRDB2                                              WTGSDR30
564800     PERFORM PROGRAMM-ABBRUCH                                     WTGSDR30
564900                                                                  WTGSDR30
565000     .                                                            WTGSDR30
565100 END-SECTION.                                                     WTGSDR30
565200     EXIT.                                                        WTGSDR30
565300     EJECT                                                        WTGSDR30
565400*                                                                 WTGSDR30
565500***      AUFRUFEN STANDARD FEHLERROUTINEN                         WTGSDR30
565600*                                                                 WTGSDR30
565700     SKIP2                                                        WTGSDR30
565800     METEX-ERROR                                                  WTGSDR30
565900       DB2                                                        WTGSDR30
566000       REPORT                                                     WTGSDR30
566100     END-METEX                                                    WTGSDR30
566200     EJECT                                                        WTGSDR30
566300*                                                                 WTGSDR30
566400***      PROGRAMMABBRUCH                                          WTGSDR30
566500*                                                                 WTGSDR30
566600     SKIP2                                                        WTGSDR30
566700 PROGRAMM-ABBRUCH                                                 WTGSDR30
566800     SECTION.                                                     WTGSDR30
566900                                                                  WTGSDR30
567000     DISPLAY   PROGNAME,                                          WTGSDR30
567100               KC-ABEND-FEH-AUF                                   WTGSDR30
567200       UPON    CONSOLE                                            WTGSDR30
567300                                                                  WTGSDR30
567400     EVALUATE  TRUE                                               WTGSDR30
567500                                                                  WTGSDR30
567600       WHEN    DUMP-PRINT                                         WTGSDR30
567700         MOVE  3001                 TO     DUMP-CODE              WTGSDR30
567800         MOVE  1                    TO     I                      WTGSDR30
567900         MOVE 'CEE3ABD'             TO     PROGRAMM               WTGSDR30
568000         CALL  PROGRAMM             USING  DUMP-CODE, I           WTGSDR30
568100                                                                  WTGSDR30
568200       WHEN    OTHER                                              WTGSDR30
568300         MOVE  3001                 TO     RETURN-CODE            WTGSDR30
568400         STOP  RUN                                                WTGSDR30
568500                                                                  WTGSDR30
568600     END-EVALUATE                                                 WTGSDR30
568700     .                                                            WTGSDR30
568800     SKIP3                                                        WTGSDR30
568900     SKIP3                                                        WTGSDR30
569000     SKIP3                                                        WTGSDR30
569100*                                                                 WTGSDR30
569200***      Q U E L L E N P R O G R A M M E N D E                    WTGSDR30
569300*                                                                 WTGSDR30
569400     SKIP3                                                        WTGSDR30
569500 END PROGRAM  WTGSDR30.                                           WTGSDR30
