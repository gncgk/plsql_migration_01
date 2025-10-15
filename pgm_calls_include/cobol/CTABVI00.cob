000100******************************************************************CTABVI00
000200*                                                                *CTABVI00
000300*  PARAMETERLEISTE FUER 'DCTABVI0' - INTERFACE FUER 'DCTABV00'   *CTABVI00
000400*                                                                *CTABVI00
000500*                   C O P Y   C T A B V I 0 0                    *CTABVI00
000600*                                                                *CTABVI00
000700*                   LAENGE     : 226 BYTES                       *CTABVI00
000800*                   STAND      : 02.08.90                        *CTABVI00
000900*                                                                *CTABVI00
001000******************************************************************CTABVI00
001100*                                                                *CTABVI00
001200     10  TABVI00.                                                 CTABVI00
001300*                        * FUNKTIONSCODE                         *CTABVI00
001400*                        *   'EXPA' - EXPANDIEREN TABELLE        *CTABVI00
001500*                        *   'HALF' - HALBIERUNGSMETHODE         *CTABVI00
001600*                        *   'INIT' - INITIALISIEREN             *CTABVI00
001700*                        *   'NORM' - SEQUENTIELLE VA            *CTABVI00
001800*                        *   'SEQU' - SEQUENTIELLES SUCHEN       *CTABVI00
001900*                        *   'SORT' - SORTIEREN                  *CTABVI00
002000       15  CTBIFUNC              PIC   X(004).                    CTABVI00
002100*                                                                *CTABVI00
002200*                        * EMPFANGSFELDER                        *CTABVI00
002300       15  CTBIEMPF.                                              CTABVI00
002400*                        * FEHLERKENNZEICHEN                     *CTABVI00
002500*                        *   80 - FEHLER                         *CTABVI00
002600*                        *   40 - NICHT GEFUNDEN                 *CTABVI00
002700*                        *   00 - O.K.                           *CTABVI00
002800         20  CTBIFEKZ            PIC   X(001).                    CTABVI00
002900           88  CTBIFE80                          VALUE X'80'.     CTABVI00
003000           88  CTBIFE40                          VALUE X'40'.     CTABVI00
003100           88  CTBIFE00                          VALUE X'00'.     CTABVI00
003200*                                                                *CTABVI00
003300         20  FILLER              PIC   X(003).                    CTABVI00
003400*                        * BINÄRFELD FÜR COBOL-INITIALIZE        *CTABVI00
003500         20  CTBIELEM-B          PIC  S9(009)    BINARY.          CTABVI00
003510*                        * ADRESSE GESUCHTES ELEMENT             *CTABVI00
003520         20  CTBIELEM      REDEFINES   CTBIELEM-B                 CTABVI00
003530                                 POINTER.                         CTABVI00
003600*                        * HILFSFELDER FUER DCTABVI0             *CTABVI00
003620         20  CTBIHF01-B          PIC  S9(009)    BINARY.          CTABVI00
003700         20  CTBIHF01      REDEFINES   CTBIHF01-B                 CTABVI00
003710                                 POINTER.                         CTABVI00
003730         20  CTBIHF02-B          PIC  S9(009)    BINARY.          CTABVI00
003740         20  CTBIHF02      REDEFINES   CTBIHF02-B                 CTABVI00
003800                                 POINTER.                         CTABVI00
003900*                                                                *CTABVI00
004000*                        * TABELLENBESCHREIBUNG                  *CTABVI00
004100*                        * ADRESSE TABELLENANFANG                *CTABVI00
004200*                        * BEI ÜBERGABE HIGH-VALUE/-1 -->        *CTABVI00
004300*                        * -> FORCE 31-BIT-TABELLE               *CTABVI00
004301*                        * -> BEI FUNKTION EXPA                  *CTABVI00
004303       15  CTBIADDR-B            PIC  S9(009)    BINARY.          CTABVI00
004304       15  CTBIADDR        REDEFINES   CTBIADDR-B                 CTABVI00
004305                                 POINTER.                         CTABVI00
004306*                        * LAENGE  TABELLEN-ELEMENT              *CTABVI00
004400       15  CTBILTE               PIC  S9(004)    BINARY.          CTABVI00
004500*                        * ANZAHL  TABELLEN-ELEMENTE             *CTABVI00
004600*                        * VORSICHT! MAX. 9.999                  *CTABVI00
004700       15  CTBIATE               PIC  S9(004)    BINARY.          CTABVI00
004701*                        * ANZAHL  TABELLEN-ELEMENTE HEX-FORMAT  *CTABVI00
004702*                        * MAXIMAL-ANZAHL 32.767                 *CTABVI00
004710       15  CTBIATEX        REDEFINES  CTBIATE                     CTABVI00
004720                                 PIC   X(002).                    CTABVI00
004800*                        * ADRESSE TABELLEN-ENDE                 *CTABVI00
004810       15  CTBIEND-B             PIC  S9(009)    BINARY.          CTABVI00
004900       15  CTBIEND         REDEFINES   CTBIEND-B                  CTABVI00
004910                                 POINTER.                         CTABVI00
005000*                        * ANZAHL  SCHLUESSELBEGRIFFE            *CTABVI00
005100       15  CTBICNT               PIC  S9(004)    BINARY.          CTABVI00
005200*                                                                *CTABVI00
005300*                        * FUNKTIONSPARAMETER                    *CTABVI00
005400*                        * SCHLUESSELBEGRIFFE                    *CTABVI00
005500       15  CTBIKEY               OCCURS   16     TIMES.           CTABVI00
005600*                                                                *CTABVI00
005700*                        * POSITION KEYFIELD                     *CTABVI00
005800         20  CTBIPOS             PIC  S9(004)    BINARY.          CTABVI00
005900*                        * LAENGE KEYFIELD                       *CTABVI00
006000         20  CTBILNG             PIC  S9(004)    BINARY.          CTABVI00
006100*                        * ART DES SCHLUESSELS                   *CTABVI00
006200*                        *   C - CHARACTER                       *CTABVI00
006300*                        *   P - GEPACKT                         *CTABVI00
006400*                        *   B - BINAER                          *CTABVI00
006500         20  CTBIART             PIC   X(001).                    CTABVI00
006600*                        * SORTIERREIHENFOLGE                    *CTABVI00
006700*                        *   A - ASCENDING                       *CTABVI00
006800*                        *   D - DESCENDING                      *CTABVI00
006900         20  CTBISF              PIC   X(001).                    CTABVI00
007000*                        * ADRESSE VERGLEICHSFELD                *CTABVI00
007010         20  CTBIVGL-B           PIC  S9(009)    BINARY.          CTABVI00
007100         20  CTBIVGL       REDEFINES   CTBIVGL-B                  CTABVI00
007110                                 POINTER.                         CTABVI00
007120*                        * RESERVE                               *CTABVI00
007200         20  FILLER              PIC   X(002).                    CTABVI00
007300*                                                                *CTABVI00
007400******************************************************************CTABVI00
