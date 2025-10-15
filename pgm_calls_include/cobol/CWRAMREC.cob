000100******************************************************************CWRAMREC
000200* LÄNGE=140                                                      *CWRAMREC
000300*                   C O P Y   C W R A M R E C                    *CWRAMREC
000400*                                                                *CWRAMREC
000500*          GENERELLE PARAMETERLEISTE DER GEOS-ROUTINEN           *CWRAMREC
000600*                                                                *CWRAMREC
000700******************************************************************CWRAMREC
000800* R. GRÜSSL / 06.08.2002 / DWGS: GEOS SCHNITTSTELLEN             *CWRAMREC
000900*----------------------------------------------------------------*CWRAMREC
001000*                                                                *CWRAMREC
001100*                                                                *CWRAMREC
001200*                       *  RAMREC V 1.2                          *CWRAMREC
001300     10  WRAMREC.                                                 **000001
001400*                                                                *CWRAMREC
001500*                       *  PROGRAMM-TYP                          *CWRAMREC
001600*                       *  X'01' - CICS                          *CWRAMREC
001700*                       *  X'02' - BATCH                         *CWRAMREC
001800       15  RAMREC-PRGTYPE        PIC  X(001).                     **000001
001900*                       *  FIX "SRR"                             *CWRAMREC
002000       15  RAMREC-HDR            PIC  X(003).                     **000002
002100*                       *  GRÖSSE VON PTR-DATA-I (INPUT-DATEN AN *CWRAMREC
002200*                       *  SCHNITTSTELLE)                        *CWRAMREC
002300       15  RAMREC-SIZE-I         PIC S9(009)      BINARY.         **000005
002400*                       *  ANZAHL DER RECORDS IN PTR-DATA-I      *CWRAMREC
002500       15  RAMREC-REC-I          PIC S9(009)      BINARY.         **000009
002600*                       *  ZEIGER AUF INPUT-DATEN                *CWRAMREC
002700       15  RAMREC-PTR-DATA-I     POINTER          SYNC.           **000013
002800*                       *  GRÖSSE VON PTR-DATA-O (OUTPUT-DATEN   *CWRAMREC
002900*                       *  DER SCHNITTSTELLE)                    *CWRAMREC
003000       15  RAMREC-SIZE-O         PIC S9(009)      BINARY.         **000017
003100*                       *  ANZAHL DER RECORDS IN PTR-DATA-O      *CWRAMREC
003200       15  RAMREC-REC-O          PIC S9(009)      BINARY.         **000021
003300*                       *  ZEIGER AUF OUTPUT-DATEN (WIRD VOM     *CWRAMREC
003400*                       *  AUFRUFER ALLOKIERT)                   *CWRAMREC
003500       15  RAMREC-PTR-DATA-O     POINTER          SYNC.           **000025
003600*                       *  RETURN-CODE DER TRANSAKTION LT.       *CWRAMREC
003700*                       *  SCHNITTSTELLENKONZEPT                 *CWRAMREC
003800       15  RAMREC-RETCODE        PIC S9(009)      BINARY.         **000029
003900*                       *  ANZAHL DER ALLOKIERTEN BYTES IN PTR-  *CWRAMREC
004000*                       *  DATA-O (VOM AUFRUFER)                 *CWRAMREC
004100       15  RAMREC-ALLOC          PIC S9(009)      BINARY.         **000033
004200*                       *  VERSION DES AUFRUFENDEN PROGRAMMES    *CWRAMREC
004300       15  RAMREC-VERSION        PIC S9(004)      BINARY.         **000037
004400*                       *  OPTIONALER FUNKTIONS-IDENTIFIER FÜR   *CWRAMREC
004500*                       *  DIE SCHNITTSTELLE                     *CWRAMREC
004600       15  RAMREC-FCTID          PIC S9(004)      BINARY.         **000039
004700*                       *  EINGESTELLTER MANDANT                 *CWRAMREC
004800       15  RAMREC-MANDANT        PIC  X(009).                     **000041
004900*                       *  LOGON-MANDANT                         *CWRAMREC
005000       15  RAMREC-LOGONMAND      PIC  X(009).                     **000050
005100*                       *  MUSTER-MANDANT                        *CWRAMREC
005200       15  RAMREC-MUSTERMAND     PIC  X(009).                     **000059
005300*                       *  EINGESTELLTE SPRACHE                  *CWRAMREC
005400       15  RAMREC-SPRACHE        PIC  X(005).                     **000068
005500*                       *  FORMAT DER IN- UND OUT-DATEN          *CWRAMREC
005600*                       *  0 - ALTES FORMAT                      *CWRAMREC
005700*                       *  1 - CHARACTER-FORMAT                  *CWRAMREC
005800       15  RAMREC-FORMAT         PIC S9(004)      BINARY.         **000073
005900*                       *  UNUSED                                *CWRAMREC
006000       15  FILLER                PIC S9(004)      BINARY.         **000075
006100*                       *  ZEIGER AUF SDS-INTERNE DATEN          *CWRAMREC
006200       15  RAMREC-PBR            POINTER          SYNC.           **000077
006300*                       *  ZEIGER AUF DIE CHECK-STRUKTUR DER     *CWRAMREC
006400*                       *  USER-EXITS                            *CWRAMREC
006500       15  RAMREC-PCHECK         POINTER          SYNC.           **000081
006600*                       *  UNUSED                                *CWRAMREC
006700       15  FILLER                PIC S9(009)      BINARY.         **000085
006800*                       *  KLASSE                                *CWRAMREC
006900       15  RAMREC-KLASSE         PIC S9(004)      BINARY.         **000089
007000*                       *  SUB-KLASSE                            *CWRAMREC
007100       15  RAMREC-SUBKLASSE      PIC S9(004)      BINARY.         **000091
007200*                       *  FACH-FUNKT.                           *CWRAMREC
007300       15  RAMREC-FACHFUNK       PIC S9(009)      BINARY.         **000093
007400*                       *  PROGRAMM                              *CWRAMREC
007500       15  RAMREC-PROGRAM        PIC  X(009).                     **000097
007600*                       *  USER                                  *CWRAMREC
007700       15  RAMREC-USER           PIC  X(017).                     **000106
007800*                       *  ORGEH-CODE                            *CWRAMREC
007900       15  RAMREC-ORGEH-CODE     PIC  X(013).                     **000123
008000*                       *  TRACE-MODE                            *CWRAMREC
008100*                       *  X'01' - ERROR                         *CWRAMREC
008200*                       *  X'02' - WARNING                       *CWRAMREC
008300*                       *  X'04' - INFO                          *CWRAMREC
008400       15  RAMREC-TRACEMODE      PIC  X(001).                     **000136
008500*                       *  UNUSED                                *CWRAMREC
008600       15  FILLER                PIC S9(009)      BINARY.         **000137
008700*                                                                *CWRAMREC
008800******************************************************************CWRAMREC
