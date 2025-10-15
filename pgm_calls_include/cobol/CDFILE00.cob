000100******************************************************************CDFILE00
000200* LÄNGE=104                                                      *CDFILE00
000300*                   C O P Y   C D F I L E 0 0                    *CDFILE00
000400*                                                                *CDFILE00
000500*         VERARBEITEN QSAM- UND VSAM-DATEIEN (1. ENTRY)          *CDFILE00
000600*                                                                *CDFILE00
000700******************************************************************CDFILE00
000800* G. MORITZ / 06.04.2000 / DMUT: UTILITIES                       *CDFILE00
000900*----------------------------------------------------------------*CDFILE00
001000*                                                                *CDFILE00
001100*                                                                *CDFILE00
001200*                       *  SCHNITTSTELLENBESCHREIBUNG            *CDFILE00
001300*                       *  ÜBERGABEBEREICH                       *CDFILE00
001400     10  DFILE00.                                                 **000001
001500*                                                                *CDFILE00
001600*                       *  ÜBERGABEFELDER                        *CDFILE00
001700       15  FI00UEB.                                               **000001
001800*                                                                *CDFILE00
001900*                       *    FUNKTION                            *CDFILE00
002000*                       *      "1" - OPEN INPUT                  *CDFILE00
002100*                       *      "2" - OPEN UPDATE                 *CDFILE00
002200*                       *      "3" - OPEN OUTPUT                 *CDFILE00
002300*                       *      "4" - READ                        *CDFILE00
002400*                       *      "5" - UPDATE                      *CDFILE00
002500*                       *      "6" - WRITE                       *CDFILE00
002600*                       *      "7" - DELETE                      *CDFILE00
002700*                       *      "8" - CLOSE ONE FILE              *CDFILE00
002800*                       *      "9" - CLOSE ALL FILES             *CDFILE00
002900         20  FI00FUNK            PIC  9(003)      PACKED-DECIMAL. **000001
003000           88  FI00F-OPEN-I      VALUE  1.                        CDFILE00
003100           88  FI00F-OPEN-U      VALUE  2.                        CDFILE00
003200           88  FI00F-OPEN-O      VALUE  3.                        CDFILE00
003300           88  FI00F-READ        VALUE  4.                        CDFILE00
003400           88  FI00F-UPDATE      VALUE  5.                        CDFILE00
003500           88  FI00F-WRITE       VALUE  6.                        CDFILE00
003600           88  FI00F-DELETE      VALUE  7.                        CDFILE00
003700           88  FI00F-CLOSE-ONE   VALUE  8.                        CDFILE00
003800           88  FI00F-CLOSE-ALL   VALUE  9.                        CDFILE00
003900*                                                                *CDFILE00
004000*                       *    SUB-FUNKTION                        *CDFILE00
004100*                       *      "1" - SEQUENTIELLER DATEI-ZUGRIFF *CDFILE00
004200*                       *      "2" - SKIP-SEQUENTIELLER DATEI-   *CDFILE00
004300*                       *      ZUGRIFF                           *CDFILE00
004400*                       *      "3" - DIREKTER DATEI-ZUGRIFF      *CDFILE00
004500*                       *      "4" - POINT FULL KEY (NOT EQUAL)  *CDFILE00
004600         20  FI00SUBF            PIC  9(001)      PACKED-DECIMAL. **000003
004700           88  FI00SF-SEQ        VALUE  1.                        CDFILE00
004800           88  FI00SF-SKIP-SEQ   VALUE  2.                        CDFILE00
004900           88  FI00SF-DIR        VALUE  3.                        CDFILE00
005000           88  FI00SF-POINT      VALUE  4.                        CDFILE00
005100*                                                                *CDFILE00
005200*                       *    SUB-FUNKTION BEI OPEN-ZUGRIFF       *CDFILE00
005300*                       *      " " - FIXES DATENSATZFORMAT       *CDFILE00
005400*                       *      "V" - VARIABLES DATENSATZFORMAT   *CDFILE00
005500         20  FI00SUBF-OPEN       PIC  X(001).                     **000004
005600           88  FI00SFO-FIX       VALUE  ' '.                      CDFILE00
005700           88  FI00SFO-VAR       VALUE  'V'.                      CDFILE00
005800*                                                                *CDFILE00
005900*                       *    DD-NAME                             *CDFILE00
006000         20  FI00U-DDNAME        PIC  X(008).                     **000005
006100*                       *    KEYPOSITION BEI QSAM-DATEIEN        *CDFILE00
006200         20  FI00U-KEYP          PIC S9(009)      BINARY SYNC.    **000013
006300*                       *    KEYLÄNGE BEI QSAM-DATEIEN           *CDFILE00
006400*                       *    ÜBERGABE-/EMPFANGSBEREICH           *CDFILE00
006500         20  FI00U-KEYL          PIC S9(009)      BINARY SYNC.    **000017
006600*                                                                *CDFILE00
006700*                       *  ÜBERGABE-/EMPFANGSFELDER              *CDFILE00
006800       15  FI00UEB-EMPF.                                          **000021
006900*                       *    DATENSATZLÄNGE IM I/O-BEREICH BEI   *CDFILE00
007000*                       *    ZUGRIFFEN AUF DATEIEN MIT           *CDFILE00
007100*                       *    VARIABLEM DATENSATZFORMAT           *CDFILE00
007200*                       *    EMPFANGSBEREICH                     *CDFILE00
007300         20  FI00UE-RECL         PIC S9(009)      BINARY SYNC.    **000021
007400*                                                                *CDFILE00
007500*                       *  EMPFANGSFELDER                        *CDFILE00
007600       15  FI00EMPF.                                              **000025
007700*                                                                *CDFILE00
007800*                       *    STATUSFELDER                        *CDFILE00
007900         20  FI00STAT.                                            **000025
008000*                                                                *CDFILE00
008100*                       *      RETURN-CODE                       *CDFILE00
008200*                       *        "0" - OKAY                      *CDFILE00
008300*                       *        "1" - END OF FILE               *CDFILE00
008400*                       *        "2" - RECORD NOT FOUND          *CDFILE00
008500*                       *        "3" - DUPLICATE RECORD          *CDFILE00
008600*                       *        "9" - ABNORMALES ENDE           *CDFILE00
008700           25  FI00RC            PIC  X(001).                     **000025
008800             88  FI00RC-OKAY     VALUE  '0'.                      CDFILE00
008900             88  FI00RC-EOF      VALUE  '1'.                      CDFILE00
009000             88  FI00RC-NOT      VALUE  '2'.                      CDFILE00
009100             88  FI00RC-DUP      VALUE  '3'.                      CDFILE00
009200             88  FI00RC-ABEND    VALUE  '9'.                      CDFILE00
009300*                       *      MELDUNGSTEXT                      *CDFILE00
009400           25  FI00MELD          PIC  X(079).                     **000026
009500*                                                                *CDFILE00
009600******************************************************************CDFILE00
