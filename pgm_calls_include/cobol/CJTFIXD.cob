000100******************************************************************CJTFIXD 
000200* LÄNGE=001035                                                   *CJTFIXD 
000300*                    C O P Y   C J T F I X D                     *CJTFIXD 
000400*                                                                *CJTFIXD 
000500*      ALLGEMEINE FIXDATEN FÜR BATCH- UND ONLINE-PROGRAMME       *CJTFIXD 
000600*                                                                *CJTFIXD 
000700******************************************************************CJTFIXD 
000800* A8 / 18.06.97 / DDPE.UTIL.TEXT(A614015)                        *CJTFIXD 
000900*----------------------------------------------------------------*CJTFIXD 
001000*                                                                *CJTFIXD 
001100*                                                                *CJTFIXD 
001200*                       *  STRUKTURBESCHREIBUNG                  *CJTFIXD 
001300     10  JTFIXD.                                                  **000001
001400*                                                                *CJTFIXD 
001500*                       *  CURRENT PROGRAM                       *CJTFIXD 
001600*                       *    "PROGNAME" - NAME OF CURRENT        *CJTFIXD 
001700*                       *    PROGRAM                             *CJTFIXD 
001800       15  PROGNAME              PIC  X(008).                     **000001
001900         88  PROGNAME-NAME       VALUE  'PROGNAME'.               CJTFIXD 
002000*                                                                *CJTFIXD 
002100*                       *  CURRENT ENVIRONMENT                   *CJTFIXD 
002200*                       *    "B" - ENVIRONMENT BATCH             *CJTFIXD 
002300*                       *    "C" - ENVIRONMENT CICS              *CJTFIXD 
002400       15  ENV-KZ                PIC  X(001).                     **000009
002500         88  ENV-BATCH           VALUE  'B'.                      CJTFIXD 
002600         88  ENV-CICS            VALUE  'C'.                      CJTFIXD 
002700*                                                                *CJTFIXD 
002800*                       *  CICS-APPLICATION-IDENTIFICATION       *CJTFIXD 
002900       15  APPLID                PIC  X(008).                     **000010
003000*                       *  CICS-TRANSACTION-IDENTIFICATION       *CJTFIXD 
003100       15  TRANSID               PIC  X(004).                     **000018
003200*                       *  CICS-TRANSACTION-IDENTIFICATION FOR   *CJTFIXD 
003300*                       *  STARTING ANOTHER TASK (TRANSACTION)   *CJTFIXD 
003400       15  TASK                  PIC  X(004).                     **000022
003500*                       *  NETWORK-NAME                          *CJTFIXD 
003600       15  NETNAME               PIC  X(008).                     **000026
003700*                       *  CICS-TERMINAL-IDENTIFICATION          *CJTFIXD 
003800       15  TERMID                PIC  X(004).                     **000034
003900*                       *  PROGRAM-NAME                          *CJTFIXD 
004000       15  PROGRAMM              PIC  X(008).                     **000038
004100*                       *  CICS-MAPSET-NAME                      *CJTFIXD 
004200       15  MAPSET                PIC  X(008).                     **000046
004300*                       *  CICS-MAP-NAME                         *CJTFIXD 
004400       15  MAP                   PIC  X(008).                     **000054
004500*                       *  REPORT-DESTINATION                    *CJTFIXD 
004600       15  EMPFNAME              PIC  X(016).                     **000062
004700*                       *  CICS-OPERATOR-IDENTIFICATION          *CJTFIXD 
004800       15  OPID                  PIC  X(003).                     **000078
004900*                       *  CICS-USER-IDENTIFICATION              *CJTFIXD 
005000       15  USERID                PIC  X(008).                     **000081
005100*                       *  INITIAL VALUE                         *CJTFIXD 
005200       15  INITIMG               PIC  X(001).                     **000089
005300*                                                                *CJTFIXD 
005400*                                                                *CJTFIXD 
005500*----------------------  SCHLEIFENZÄHLER  -----------------------*CJTFIXD 
005600*                                                                *CJTFIXD 
005700*                                                                *CJTFIXD 
005800*                       *  AUSRICHTEN AUF VOLLWORTGRENZE         *CJTFIXD 
005900       15  FILLER                PIC  X(003).                     **000090
006000*                       *  COUNTER I                             *CJTFIXD 
006100       15  I                     PIC S9(008)      BINARY SYNC.    **000093
006200*                       *  COUNTER J                             *CJTFIXD 
006300       15  J                     PIC S9(008)      BINARY SYNC.    **000097
006400*                       *  COUNTER K                             *CJTFIXD 
006500       15  K                     PIC S9(008)      BINARY SYNC.    **000101
006600*                       *  DISPLAY COUNTER I, J, K, ...          *CJTFIXD 
006700       15  IZ                    PIC  9(005).                     **000105
006800*                                                                *CJTFIXD 
006900*                                                                *CJTFIXD 
007000*---------------------------  LÄNGEN  ---------------------------*CJTFIXD 
007100*                                                                *CJTFIXD 
007200*                                                                *CJTFIXD 
007300*                       *  AUSRICHTEN AUF VOLLWORTGRENZE         *CJTFIXD 
007400       15  FILLER                PIC  X(003).                     **000110
007500*                       *  STORAGE-LENGTH FOR 31-BIT-MODE        *CJTFIXD 
007600       15  FSTOLNG               PIC S9(008)      BINARY SYNC.    **000113
007700*                       *  COMMUNICATION-AREA-LENGTH             *CJTFIXD 
007800       15  COMLNG                PIC S9(004)      BINARY SYNC.    **000117
007900*                       *  MAP-LENGTH                            *CJTFIXD 
008000       15  MAPLNG                PIC S9(004)      BINARY SYNC.    **000119
008100*                       *  MAXIMUM-LENGTH                        *CJTFIXD 
008200       15  MAXLNG                PIC S9(004)      BINARY SYNC.    **000121
008300*                       *  MESSAGE-LENGTH                        *CJTFIXD 
008400       15  MESLNG                PIC S9(004)      BINARY SYNC.    **000123
008500*                       *  STORAGE-LENGTH                        *CJTFIXD 
008600       15  STOLNG                PIC S9(004)      BINARY SYNC.    **000125
008700*                       *  STRING-LENGTH                         *CJTFIXD 
008800       15  STRLNG                PIC S9(004)      BINARY SYNC.    **000127
008900*                                                                *CJTFIXD 
009000*                                                                *CJTFIXD 
009100*--------------------------  ADRESSEN  --------------------------*CJTFIXD 
009200*                                                                *CJTFIXD 
009300*                                                                *CJTFIXD 
009400*                       *  MAINSTORAGE-ADDRESS                   *CJTFIXD 
009500       15  GETMAIN-PTR           POINTER.                         **000129
009600*                       *  I/O-AREA-ADDRESS                      *CJTFIXD 
009700       15  IOAREA-PTR            POINTER.                         **000133
009800*                       *  MODULE/PROGRAM-ADDRESS                *CJTFIXD 
009900       15  LOAD-PTR              POINTER.                         **000137
010000*                       *  PARM-ENTRY-ADDRESS                    *CJTFIXD 
010100       15  PARM-PTR              POINTER.                         **000141
010200*                                                                *CJTFIXD 
010300*                                                                *CJTFIXD 
010400*----------------------  FEHLERBEHANDLUNG  ----------------------*CJTFIXD 
010500*                                                                *CJTFIXD 
010600*                                                                *CJTFIXD 
010700*                       *  SELECT-STATUS                         *CJTFIXD 
010800*                       *    "1" - SELECT ITEM                   *CJTFIXD 
010900*                       *    "0" - DONT SELECT ITEM              *CJTFIXD 
011000       15  AUSWAHL               PIC  9(001).                     **000145
011100         88  AUSWAEHLEN          VALUE  1.                        CJTFIXD 
011200         88  NICHT-AUSWAEHLEN    VALUE  0.                        CJTFIXD 
011300*                                                                *CJTFIXD 
011400*                       *  SEARCH-STATUS                         *CJTFIXD 
011500*                       *    "1" - ITEM FOUND                    *CJTFIXD 
011600*                       *    "0" - ITEM NOT FOUND                *CJTFIXD 
011700       15  SUCHEN                PIC  9(001).                     **000146
011800         88  GEFUNDEN            VALUE  1.                        CJTFIXD 
011900         88  NICHT-GEFUNDEN      VALUE  0.                        CJTFIXD 
012000*                                                                *CJTFIXD 
012100*                       *  CICS-ABEND-CODE                       *CJTFIXD 
012200       15  ABCODE                PIC  X(004).                     **000147
012300*                                                                *CJTFIXD 
012400*                       *  USER-CODE                             *CJTFIXD 
012500*                       *    "3001" - DEFAULT ABEND WITH         *CJTFIXD 
012600*                       *    PRINTING A SYSTEM-DUMP              *CJTFIXD 
012700*                       *    "0" - ABEND WITH PRINTING A SYSTEM- *CJTFIXD 
012800*                       *    DUMP                                *CJTFIXD 
012900*                       *    "1" - ABEND WITHOUT PRINTING A      *CJTFIXD 
013000*                       *    SYSTEM-DUMP                         *CJTFIXD 
013100       15  DUMP-CODE             PIC S9(004)      BINARY SYNC.    **000151
013200         88  DUMP-ABEND          VALUE  3001.                     CJTFIXD 
013300         88  DUMP-PRINT          VALUE  0.                        CJTFIXD 
013400         88  DUMP-NOPRINT        VALUE  1.                        CJTFIXD 
013500*                                                                *CJTFIXD 
013600*                       *  ERROR-MESSAGE                         *CJTFIXD 
013700       15  ERROR-MSG             PIC  X(079).                     **000153
013800*                                                                *CJTFIXD 
013900*                       *  ERROR-STATUS                          *CJTFIXD 
014000*                       *    "0" - OKAY                          *CJTFIXD 
014100*                       *    "9" - ERROR                         *CJTFIXD 
014200       15  ERROR-STATUS          PIC  9(001).                     **000232
014300         88  ERROR-OK            VALUE  0.                        CJTFIXD 
014400         88  ERROR-ERR           VALUE  9.                        CJTFIXD 
014500*                                                                *CJTFIXD 
014600*                       *  CICS-RESPONSE-CODE                    *CJTFIXD 
014700*                       *    "00" - OKAY                         *CJTFIXD 
014800*                       *    "15" - DUPLICATE KEY                *CJTFIXD 
014900*                       *    "14" - DUPLICATE RECORD             *CJTFIXD 
015000*                       *    "29" - END OF DATA                  *CJTFIXD 
015100*                       *    "20" - END OF FILE                  *CJTFIXD 
015200*                       *    "06" - END OF CHAIN                 *CJTFIXD 
015300*                       *    "26" - ITEM ERROR                   *CJTFIXD 
015400*                       *    "22" - LENGTH ERROR                 *CJTFIXD 
015500*                       *    "13" - NOT FOUND                    *CJTFIXD 
015600*                       *    "19" - NOT OPEN                     *CJTFIXD 
015700*                       *    "44" - QUEUE NOT FOUND              *CJTFIXD 
015800*                       *    "81" - TERMINAL ERROR               *CJTFIXD 
015900*                       *    "55" - RESOURCE NOT AVAILABLE       *CJTFIXD 
016000       15  RESP                  PIC S9(008)      BINARY SYNC.    **000233
016100         88  RESP-NORMAL         VALUE  00.                       CJTFIXD 
016200         88  RESP-DUPKEY         VALUE  15.                       CJTFIXD 
016300         88  RESP-DUPREC         VALUE  14.                       CJTFIXD 
016400         88  RESP-ENDDATA        VALUE  29.                       CJTFIXD 
016500         88  RESP-ENDFILE        VALUE  20.                       CJTFIXD 
016600         88  RESP-EOC            VALUE  06.                       CJTFIXD 
016700         88  RESP-ITEMERR        VALUE  26.                       CJTFIXD 
016800         88  RESP-LENGERR        VALUE  22.                       CJTFIXD 
016900         88  RESP-NOTFND         VALUE  13.                       CJTFIXD 
017000         88  RESP-NOOPEN         VALUE  19.                       CJTFIXD 
017100         88  RESP-QIDERR         VALUE  44.                       CJTFIXD 
017200         88  RESP-TERMERR        VALUE  81.                       CJTFIXD 
017300         88  RESP-ENQBUSY        VALUE  55.                       CJTFIXD 
017400*                                                                *CJTFIXD 
017500*                                                                *CJTFIXD 
017600*------------------  QSAM/VSAM/QUEUE-ZUGRIFFE  ------------------*CJTFIXD 
017700*                                                                *CJTFIXD 
017800*                                                                *CJTFIXD 
017900*                       *  FILE-NAME                             *CJTFIXD 
018000       15  DATASET               PIC  X(008).                     **000237
018100*                       *  RELATIVE-BYTE-ADDRESS                 *CJTFIXD 
018200       15  RBA                   PIC S9(008)      BINARY SYNC.    **000245
018300*                       *  RELATIVE-RECORD-NUMBER                *CJTFIXD 
018400       15  RRN                   PIC S9(008)      BINARY SYNC.    **000249
018500*                       *  RECORD-LENGTH                         *CJTFIXD 
018600       15  RECLNG                PIC S9(004)      BINARY SYNC.    **000253
018700*                       *  KEY-LENGTH                            *CJTFIXD 
018800       15  KEYLNG                PIC S9(004)      BINARY SYNC.    **000255
018900*                       *  RECORD-NUMBER                         *CJTFIXD 
019000       15  ITEM                  PIC S9(004)      BINARY SYNC.    **000257
019100*                       *  NUMBER OF RECORDS                     *CJTFIXD 
019200       15  NUM-ITEMS             PIC S9(004)      BINARY SYNC.    **000259
019300*                       *  KEY                                   *CJTFIXD 
019400       15  RIDFLD                PIC  X(255).                     **000261
019500*                       *  FILE-STATUS                           *CJTFIXD 
019600       15  FILE-STATUS-CODE      PIC  9(002).                     **000516
019700*                                                                *CJTFIXD 
019800*                       *  FILE-STATUS                           *CJTFIXD 
019900*                       *    "0" - OKAY                          *CJTFIXD 
020000*                       *    "1" - END OF FILE                   *CJTFIXD 
020100*                       *    "2" - NOT FOUND                     *CJTFIXD 
020200*                       *    "3" - FIRST RECORD                  *CJTFIXD 
020300*                       *    "9" - ERROR                         *CJTFIXD 
020400       15  FILE-STATUS           PIC  9(001).                     **000518
020500         88  FILE-OK             VALUE  0.                        CJTFIXD 
020600         88  FILE-EOF            VALUE  1.                        CJTFIXD 
020700         88  FILE-NOT            VALUE  2.                        CJTFIXD 
020800         88  FILE-FIR            VALUE  3.                        CJTFIXD 
020900         88  FILE-ERR            VALUE  9.                        CJTFIXD 
021000*                                                                *CJTFIXD 
021100*                                                                *CJTFIXD 
021200*------------------------  DB2-ZUGRIFFE  ------------------------*CJTFIXD 
021300*                                                                *CJTFIXD 
021400*                                                                *CJTFIXD 
021500*                       *  DB2-HANDLE-ROUTINE-IDENTIFIER         *CJTFIXD 
021600       15  DB2-ZUGRIFF           PIC  X(018).                     **000519
021700*                                                                *CJTFIXD 
021800*                                                                *CJTFIXD 
021900*------------------------  IMS-ZUGRIFFE  ------------------------*CJTFIXD 
022000*                                                                *CJTFIXD 
022100*                                                                *CJTFIXD 
022200*                       *  DLI-HANDLE-ROUTINE-IDENTIFIER         *CJTFIXD 
022300       15  DLI-ZUGRIFF           PIC  X(018).                     **000537
022400*                       *  PSB-NAME                              *CJTFIXD 
022500       15  PSBNAME               PIC  X(008).                     **000555
022600*                       *  PCB-NUMBER                            *CJTFIXD 
022700       15  PCBNR                 PIC S9(004)      BINARY SYNC.    **000563
022800*                       *  SEGMENT-NAME                          *CJTFIXD 
022900       15  SEGNAME               PIC  X(008).                     **000565
023000*                       *  KEY-FEEDBACK-AREA                     *CJTFIXD 
023100       15  KEYFEEDBACK           PIC  X(064).                     **000573
023200*                                                                *CJTFIXD 
023300*                                                                *CJTFIXD 
023400*------  ADVANCED PROGRAM TO PROGRAM COMMUNICATION (APPC)  ------*CJTFIXD 
023500*                                                                *CJTFIXD 
023600*                                                                *CJTFIXD 
023700*                       *  CONVERSATION-IDENTIFICATION           *CJTFIXD 
023800       15  CONVID                PIC  X(004).                     **000637
023900*                       *  PROCESSNAME SPECIFIED BY THE REMOTE   *CJTFIXD 
024000*                       *  SYSTEM                                *CJTFIXD 
024100       15  PROCNAME              PIC  X(032).                     **000641
024200*                       *  LENGTH OF PIPLIST                     *CJTFIXD 
024300       15  PIPLNG                PIC S9(004)      BINARY SYNC.    **000673
024400*                       *  LENGTH OF PROCESSNAME                 *CJTFIXD 
024500       15  PRCLNG                PIC S9(004)      BINARY SYNC.    **000675
024600*                       *  NAME OF A SET OF SESSION PROCESSING   *CJTFIXD 
024700*                       *  OPTIONS                               *CJTFIXD 
024800       15  PROFILE               PIC  X(008).                     **000677
024900*                                                                *CJTFIXD 
025000*                       *  SYNCHRONIZATION LEVEL                 *CJTFIXD 
025100*                       *    "0" - NONE                          *CJTFIXD 
025200*                       *    "1" - CONFIRM                       *CJTFIXD 
025300*                       *    "2" - SYNCPOINT                     *CJTFIXD 
025400       15  SYNCLEVEL             PIC S9(004)      BINARY SYNC.    **000685
025500         88  SYNCLEVEL-NONE      VALUE  0.                        CJTFIXD 
025600         88  SYNCLEVEL-CONFIRM   VALUE  1.                        CJTFIXD 
025700         88  SYNCLEVEL-SYNCPOINT VALUE  2.                        CJTFIXD 
025800*                                                                *CJTFIXD 
025900*                       *  SYSTEM-IDENTIFICATION                 *CJTFIXD 
026000       15  SYSID                 PIC  X(004).                     **000687
026100*                                                                *CJTFIXD 
026200*                                                                *CJTFIXD 
026300*---------------------  DATUM UND UHRZEIT  ----------------------*CJTFIXD 
026400*                                                                *CJTFIXD 
026500*                                                                *CJTFIXD 
026600*                       *  DATE AND TIME (RETURNED BY FUNCTION   *CJTFIXD 
026700*                       *  WHEN-COMPILED)                        *CJTFIXD 
026800       15  FUNC-WHEN-COMPILED.                                    **000691
026900*                       *    DATE (JHJJMMTT)                     *CJTFIXD 
027000         20  WHEN-COMPILED-DATE  PIC  9(008).                     **000691
027100*                       *    TIME (HHMMSSHS)                     *CJTFIXD 
027200         20  WHEN-COMPILED-TIME  PIC  9(008).                     **000699
027300*                       *    LOCAL TIME BEHIND OR AHEAD          *CJTFIXD 
027400*                       *    GREENWICH MEAN TIME (-HHMM OR       *CJTFIXD 
027500*                       *    +HHMM)                              *CJTFIXD 
027600         20  WHEN-COMPILED-GMT   PIC  X(005).                     **000707
027700*                                                                *CJTFIXD 
027800*                       *  DATE AND TIME IN MILLISECONDS FROM    *CJTFIXD 
027900*                       *  01.01.1900, 00:00 AM                  *CJTFIXD 
028000       15  ABSTIME               PIC  9(015)      PACKED-DECIMAL. **000712
028100*                                                                *CJTFIXD 
028200       15  FILLER                REDEFINES  ABSTIME.              **000712
028300         20  FILLER              PIC  X(006).                     **000712
028400*                       *    MILLISECONDS                        *CJTFIXD 
028500         20  ABSTIME-TS          PIC  9(003)      PACKED-DECIMAL. **000718
028600*                                                                *CJTFIXD 
028700*                       *  DATE AND TIME (RETURNED BY EXEC CICS  *CJTFIXD 
028800*                       *  FORMATTIME)                           *CJTFIXD 
028900       15  FORMATTIME.                                            **000720
029000*                       *    DATE (TT.MM.JJ)                     *CJTFIXD 
029100         20  FORMATTIME-DATE     PIC  X(008).                     **000720
029200*                       *    DELIMITER (/)                       *CJTFIXD 
029300         20  INT1                PIC  X(001).                     **000728
029400*                       *    TIME (HH:MM)                        *CJTFIXD 
029500         20  FORMATTIME-TIME     PIC  X(005).                     **000729
029600*                                                                *CJTFIXD 
029700*                       *  DATE (JHJJMMTT)                       *CJTFIXD 
029800       15  HF-JHJJMMTT.                                           **000734
029900         20  JH                  PIC  9(002).                     **000734
030000         20  JJ                  PIC  9(002).                     **000736
030100         20  MM                  PIC  9(002).                     **000738
030200         20  TT                  PIC  9(002).                     **000740
030300*                                                                *CJTFIXD 
030400*                       *  DATE (JJMMTT)                         *CJTFIXD 
030500       15  HF-JJMMTT.                                             **000742
030600         20  JJ                  PIC  9(002).                     **000742
030700         20  MM                  PIC  9(002).                     **000744
030800         20  TT                  PIC  9(002).                     **000746
030900*                                                                *CJTFIXD 
031000*                       *  DATE (TTMMJHJJ)                       *CJTFIXD 
031100       15  HF-TTMMJHJJ.                                           **000748
031200         20  TT                  PIC  9(002).                     **000748
031300         20  MM                  PIC  9(002).                     **000750
031400         20  JH                  PIC  9(002).                     **000752
031500         20  JJ                  PIC  9(002).                     **000754
031600*                                                                *CJTFIXD 
031700*                       *  DATE (TT.MM.JHJJ)                     *CJTFIXD 
031800       15  HF-TTMMJHJJ-I.                                         **000756
031900         20  TT                  PIC  9(002).                     **000756
032000         20  INT1                PIC  X(001).                     **000758
032100         20  MM                  PIC  9(002).                     **000759
032200         20  INT2                PIC  X(001).                     **000761
032300         20  JH                  PIC  9(002).                     **000762
032400         20  JJ                  PIC  9(002).                     **000764
032500*                                                                *CJTFIXD 
032600*                       *  TIME (HHMMSSHS)                       *CJTFIXD 
032700       15  HF-HHMMSSHS.                                           **000766
032800         20  HH                  PIC  9(002).                     **000766
032900         20  MM                  PIC  9(002).                     **000768
033000         20  SS                  PIC  9(002).                     **000770
033100         20  HS                  PIC  9(002).                     **000772
033200*                                                                *CJTFIXD 
033300*                       *  TIME (HH:MM:SS)                       *CJTFIXD 
033400       15  HF-HHMMSS-I.                                           **000774
033500         20  HH                  PIC  9(002).                     **000774
033600         20  INT1                PIC  X(001).                     **000776
033700         20  MM                  PIC  9(002).                     **000777
033800         20  INT2                PIC  X(001).                     **000779
033900         20  SS                  PIC  9(002).                     **000780
034000*                                                                *CJTFIXD 
034100*                       *  TIMESTEMP (JHJJ-MM-TT-                *CJTFIXD 
034200*                       *  HH.MM.SS.HS0000)                      *CJTFIXD 
034300       15  HF-TIMESTAMP.                                          **000782
034400*                                                                *CJTFIXD 
034500*                       *    DATE (JHJJ-MM-TT)                   *CJTFIXD 
034600         20  HF-TS-DATUM.                                         **000782
034700           25  JH                PIC  9(002).                     **000782
034800           25  JJ                PIC  9(002).                     **000784
034900           25  I1                PIC  X(001).                     **000786
035000           25  MM                PIC  9(002).                     **000787
035100           25  I2                PIC  X(001).                     **000789
035200           25  TT                PIC  9(002).                     **000790
035300*                                                                *CJTFIXD 
035400         20  I3                  PIC  X(001).                     **000792
035500*                                                                *CJTFIXD 
035600*                       *    TIME (HH.MM.SS.HS0000)              *CJTFIXD 
035700         20  HF-TS-ZEIT.                                          **000793
035800           25  HH                PIC  9(002).                     **000793
035900           25  I4                PIC  X(001).                     **000795
036000           25  MM                PIC  9(002).                     **000796
036100           25  I5                PIC  X(001).                     **000798
036200           25  SS                PIC  9(002).                     **000799
036300           25  I6                PIC  X(001).                     **000801
036400           25  HS                PIC  9(002).                     **000802
036500           25  I7                PIC  9(004).                     **000804
036600*                                                                *CJTFIXD 
036700*                                                                *CJTFIXD 
036800*-------------------------  KONSTANTE  --------------------------*CJTFIXD 
036900*                                                                *CJTFIXD 
037000*                                                                *CJTFIXD 
037100*                       *  ENVIRONMENT BATCH                     *CJTFIXD 
037200       15  KCENV-BATCH           PIC  X(009).                     **000808
037300*                       *  HIGH-VALUE                            *CJTFIXD 
037400       15  KXFF                  PIC S9(008)      BINARY SYNC.    **000817
037500*                       *  LOW-VALUE                             *CJTFIXD 
037600       15  KX00                  PIC  X(002).                     **000821
037700*                       *  CONVERSION-TABLE (LOWERCASE LETTERS)  *CJTFIXD 
037800       15  KCTAB-KL              PIC  X(030).                     **000823
037900*                       *  CONVERSION-TABLE (UPPERCASE LETTERS)  *CJTFIXD 
038000       15  KCTAB-GR              PIC  X(030).                     **000853
038100*                       *  NO HELPTEXT AVAILABLE                 *CJTFIXD 
038200       15  KCPF-HILFE            PIC  X(034).                     **000883
038300*                       *  NO FUNCTION AVAILABLE                 *CJTFIXD 
038400       15  KCPFPA                PIC  X(037).                     **000917
038500*                       *  LAST PAGE - SCROLLING UNPOSSIBLE      *CJTFIXD 
038600       15  KCPFPA-V              PIC  X(040).                     **000954
038700*                       *  FIRST PAGE - SCROLLING UNPOSSIBLE     *CJTFIXD 
038800       15  KCPFPA-Z              PIC  X(042).                     **000994
038900*                                                                *CJTFIXD 
039000******************************************************************CJTFIXD 
