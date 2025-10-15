000100******************************************************************CWGSKVWS
000200* LÄNGE=65588                                                    *CWGSKVWS
000300*                   C O P Y   C W G S K V W S                    *CWGSKVWS
000400*                                                                *CWGSKVWS
000500*    HANDHABUNG WCGSKV00 - DATEN FÜR WORKING-STORAGE SECTION     *CWGSKVWS
000600*                                                                *CWGSKVWS
000700******************************************************************CWGSKVWS
000800* D. ERNST / 17.10.2002 / DWGS: GEOS SCHNITTSTELLEN              *CWGSKVWS
000900*----------------------------------------------------------------*CWGSKVWS
001000*                                                                *CWGSKVWS
001100*                       *  DATEN FÜR WORKING-STORAGE SECTION     *CWGSKVWS
001200     10  WGSKVWS.                                                 **000001
001300*                                                                *CWGSKVWS
001400*                                                                *CWGSKVWS
001500*                                                                *CWGSKVWS
001600*----------  FELDER, DIE INITIALISIERT WERDEN MÜSSEN  -----------*CWGSKVWS
001700*----------------  DATEN FÜR DEN PROGRAMMIERER  -----------------*CWGSKVWS
001800*                                                                *CWGSKVWS
001900*                                                                *CWGSKVWS
002000*                       *  DATEN-BLOCK FÜR EIN INITIALIZE        *CWGSKVWS
002100       15  KV00-WS.                                               **000001
002200*                                                                *CWGSKVWS
002300*                       *    RETURNCODE BEI AUSFÜHRUNG DES       *CWGSKVWS
002400*                       *    UTILITIES UWGSKVGC                  *CWGSKVWS
002500*                       *      "0" - AUSFÜHRUNG ERFOLGREICH      *CWGSKVWS
002600*                       *      "1" - END OF FILE / DATA          *CWGSKVWS
002700*                       *      "9" - FEHLER BEI DER AUSFÜHRUNG   *CWGSKVWS
002800         20  KV00-GC-RC          PIC  9(001).                     **000001
002900           88  KV00-GC-OKAY      VALUE  0.                        CWGSKVWS
003000           88  KV00-GC-EOF       VALUE  1.                        CWGSKVWS
003100           88  KV00-GC-ERR       VALUE  9.                        CWGSKVWS
003200*                                                                *CWGSKVWS
003300*                       *    RETURNCODE BEI AUSFÜHRUNG DES       *CWGSKVWS
003400*                       *    UTILITIES UWGSKVCG                  *CWGSKVWS
003500*                       *      "0" - AUSFÜHRUNG ERFOLGREICH      *CWGSKVWS
003600*                       *      "9" - FEHLER BEI DER AUSFÜHRUNG   *CWGSKVWS
003700         20  KV00-CG-RC          PIC  9(001).                     **000002
003800           88  KV00-CG-OKAY      VALUE  0.                        CWGSKVWS
003900           88  KV00-CG-ERR       VALUE  9.                        CWGSKVWS
004000*                                                                *CWGSKVWS
004100*                       *    ANZAHL DER COPYBOOKS                *CWGSKVWS
004200         20  KV00-ANZ-STRUKT     PIC S9(009)      BINARY.         **000003
004300*                       *    ANFANGS-ADRESSE EINES COPYBOOKS     *CWGSKVWS
004400         20  KV00-STRUKT-ADR     POINTER          SYNC.           **000009
004500*                       *    STRUKTURNUMMER EINES COPYBOOKS      *CWGSKVWS
004600         20  KV00-STRUKT-NR      PIC  9(005).                     **000013
004700*                       *    LÄNGE EINES COPYBOOKS               *CWGSKVWS
004800         20  KV00-STRUKT-LEN     PIC  9(009)      PACKED-DECIMAL. **000018
004900*                                                                *CWGSKVWS
005000*                                                                *CWGSKVWS
005100*-----------------------  INTERNE FELDER  -----------------------*CWGSKVWS
005200*                                                                *CWGSKVWS
005300*                                                                *CWGSKVWS
005400*                       *    BEGINN DATENTEIL IM COPY-BEREICH    *CWGSKVWS
005500*                       *    SKV-STR                             *CWGSKVWS
005600         20  SKV-POS             PIC S9(009)      BINARY.         **000023
005700*                       *    LÄNGE DATENTEIL IN SKV-STR          *CWGSKVWS
005800         20  SKV-LEN             PIC S9(009)      BINARY.         **000027
005900*                       *    ANZAHL DER POINTER/COPIES IN SKV-   *CWGSKVWS
006000*                       *    STR                                 *CWGSKVWS
006100         20  SKV-PTR-ANZ         PIC S9(009)      BINARY.         **000031
006200*                                                                *CWGSKVWS
006300*                                                                *CWGSKVWS
006400*----------------  FELDER OHNE INITIALISIERUNG  -----------------*CWGSKVWS
006500*                                                                *CWGSKVWS
006600*                                                                *CWGSKVWS
006700*                       *  *                                     *CWGSKVWS
006800       15  SKVWS-NOINI.                                           **000035
006900*                                                                *CWGSKVWS
007000*                                                                *CWGSKVWS
007100*----------------  DATEN FÜR DEN PROGRAMMIERER  -----------------*CWGSKVWS
007200*                                                                *CWGSKVWS
007300*                                                                *CWGSKVWS
007400*                       *    ROH-DATEN AUS DOMÄNE C              *CWGSKVWS
007500         20  KV00-DC             PIC  X(008).                     **000035
007600*                                                                *CWGSKVWS
007700*                       *    REDEFINE DOM. C FÜR TYP SHORT       *CWGSKVWS
007800         20  FILLER              REDEFINES  KV00-DC.              **000035
007900*                       *      DOM. C, TYP=SHORT                 *CWGSKVWS
008000           25  KV00-DC-SHORT     PIC S9(004)      BINARY.         **000035
008100*                       *      *                                 *CWGSKVWS
008200           25  FILLER            PIC  X(006).                     **000037
008300*                                                                *CWGSKVWS
008400*                       *    REDEFINE DOM. C FÜR TYP LONG        *CWGSKVWS
008500         20  FILLER              REDEFINES  KV00-DC.              **000035
008600*                       *      DOM. C, TYP=LONG                  *CWGSKVWS
008700           25  KV00-DC-LONG      PIC S9(009)      BINARY.         **000035
008800*                       *      *                                 *CWGSKVWS
008900           25  FILLER            PIC  X(004).                     **000039
009000*                                                                *CWGSKVWS
009100*                       *    REDEFINE DOM. C FÜR TYP DOUBLE      *CWGSKVWS
009200         20  FILLER              REDEFINES  KV00-DC.              **000035
009300*                       *      DOM. C, TYP=DOUBLE                *CWGSKVWS
009400           25  KV00-DC-DOUBLE    COMP-2.                          **000035
009500*                                                                *CWGSKVWS
009600*                                                                *CWGSKVWS
009700*-----------------------  INTERNE FELDER  -----------------------*CWGSKVWS
009800*                                                                *CWGSKVWS
009900*                                                                *CWGSKVWS
010000*                       *    ZÄHL-FELD                           *CWGSKVWS
010100         20  SKV-I               PIC S9(009)      BINARY.         **000043
010200*                       *    DUMMY-FELD, FÜR ALIGN VON SKV-STR   *CWGSKVWS
010300         20  FILLER              POINTER          SYNC.           **000049
010400*                                                                *CWGSKVWS
010500*                       *    RAUM FÜR DEN GESAMTEN COPY-BEREICH  *CWGSKVWS
010600*                       *    (32 KB)                             *CWGSKVWS
010700         20  SKV-STR.                                             **000053
010800*                       *      (1) 8 KB                          *CWGSKVWS
010900           25  FILLER            PIC  X(8192).                    **000053
011000*                       *      (2) 8 KB                          *CWGSKVWS
011100           25  FILLER            PIC  X(8192).                    **008245
011200*                       *      (3) 8 KB                          *CWGSKVWS
011300           25  FILLER            PIC  X(8192).                    **016437
011400*                       *      (4) 8 KB                          *CWGSKVWS
011500           25  FILLER            PIC  X(8192).                    **024629
011600*                                                                *CWGSKVWS
011700*                       *    COPY-BEREICH, ALS POINTER-TABELLE   *CWGSKVWS
011800*                       *    REDEFINIERT                         *CWGSKVWS
011900         20  SKV-PTR             REDEFINES  SKV-STR               **000053
012000                                 OCCURS  08192                    CWGSKVWS
012100                                 POINTER          SYNC.           CWGSKVWS
012200*                                                                *CWGSKVWS
012300*                       *    HILFSFELD FÜR SKV-STR (32 KB)       *CWGSKVWS
012400         20  SKV-STR1.                                            **032821
012500*                       *      (1) 8 KB                          *CWGSKVWS
012600           25  FILLER            PIC  X(8192).                    **032821
012700*                       *      (2) 8 KB                          *CWGSKVWS
012800           25  FILLER            PIC  X(8192).                    **041013
012900*                       *      (3) 8 KB                          *CWGSKVWS
013000           25  FILLER            PIC  X(8192).                    **049205
013100*                       *      (4) 8 KB                          *CWGSKVWS
013200           25  FILLER            PIC  X(8192).                    **057397
013300*                                                                *CWGSKVWS
013400******************************************************************CWGSKVWS
