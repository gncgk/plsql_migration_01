000100******************************************************************CWGSKV00
000200* LÄNGE=220                                                      *CWGSKV00
000300*                   C O P Y   C W G S K V 0 0                    *CWGSKV00
000400*                                                                *CWGSKV00
000500*                    PARAMETERLEISTE WCGSKV00                    *CWGSKV00
000600*                                                                *CWGSKV00
000700******************************************************************CWGSKV00
000800* HESS MARTIN / 09.09.2009 / DWGE                                *CWGSKV00
000900*----------------------------------------------------------------*CWGSKV00
001000*                                                                *CWGSKV00
001100*                       *  PARAMETERLEISTE                       *CWGSKV00
001200     10  WGSKV00.                                                 **000001
001300*                                                                *CWGSKV00
001400*                                                                *CWGSKV00
001500*                                                                *CWGSKV00
001600*----------------  Ü B E R G A B E F E L D E R  -----------------*CWGSKV00
001700*                                                                *CWGSKV00
001800*                                                                *CWGSKV00
001900*                       *  ÜBERGABEFELDER                        *CWGSKV00
002000       15  KV00-UEB.                                              **000001
002100*                                                                *CWGSKV00
002200*                       *    FUNKTION                            *CWGSKV00
002300*                       *      "G" - KONVERTIEREN GEOS-FORMAT ZU *CWGSKV00
002400*                       *      COPY-STRUKTUR                     *CWGSKV00
002500*                       *      "C" - KONVERTIEREN COPY-STRUKTUR  *CWGSKV00
002600*                       *      ZU GEOS-FORMAT                    *CWGSKV00
002700         20  KV00-FKT            PIC  X(001).                     **000001
002800           88  KV00-KONV-GEOS2COPY                                CWGSKV00
002900                                 VALUE  'G'.                      CWGSKV00
003000           88  KV00-KONV-COPY2GEOS                                CWGSKV00
003100                                 VALUE  'C'.                      CWGSKV00
003200*                                                                *CWGSKV00
003300*                       *    SPEICHER FÜR ERGEBNISDATEN          *CWGSKV00
003400*                       *    ALLOZIEREN?                         *CWGSKV00
003500*                       *      "J" - SPEICHER ANFORDERN BZW.     *CWGSKV00
003600*                       *      ERWEITERN                         *CWGSKV00
003700*                       *      " " - ÜBERGEBENEN SPEICHERBEREICH *CWGSKV00
003800*                       *      NUTZEN, NICHT ERWEITERN           *CWGSKV00
003900         20  KV00-ALLOC          PIC  X(001).                     **000002
004000           88  KV00-ALLOC-J      VALUE  'J'.                      CWGSKV00
004100           88  KV00-ALLOC-N      VALUE  ' '.                      CWGSKV00
004200*                                                                *CWGSKV00
004300*                       *    FALLS ALLOC-N: ANFANGS-ADRESSE      *CWGSKV00
004400*                       *    ÜBERGEBENER BEREICH F.              *CWGSKV00
004500*                       *    ERGEBNISDATEN                       *CWGSKV00
004600         20  KV00-ERG-SPACE-PTR  POINTER          SYNC.           **000005
004700*                       *    FALLS ALLOC-N: LÄNGE ÜBERGEBENER    *CWGSKV00
004800*                       *    BEREICH F. ERGEBNISDATEN            *CWGSKV00
004900         20  KV00-ERG-SPACE-LEN  PIC  9(009)      PACKED-DECIMAL. **000009
005000*                                                                *CWGSKV00
005100*                       *    FALLS ALLOC-J: ERSTER AUFRUF?       *CWGSKV00
005200*                       *      " " - ERSTER AUFRUF, SPEICHER     *CWGSKV00
005300*                       *      ANFORDERN                         *CWGSKV00
005400*                       *      "N" - FOLGE-AUFRUF, KEINEN        *CWGSKV00
005500*                       *      SPEICHER ANFORDERN, ABER GGF.     *CWGSKV00
005600*                       *      ERWEITERN                         *CWGSKV00
005700         20  KV00-ERSTER-AUFRUF  PIC  X(001).                     **000014
005800           88  KV00-ERSTER-AUFRUF-J                               CWGSKV00
005900                                 VALUE  ' '.                      CWGSKV00
006000           88  KV00-ERSTER-AUFRUF-N                               CWGSKV00
006100                                 VALUE  'N'.                      CWGSKV00
006200*                                                                *CWGSKV00
006300*                       *    RESERVE                             *CWGSKV00
006400         20  FILLER              PIC  X(037).                     **000015
006500*                                                                *CWGSKV00
006600*                                                                *CWGSKV00
006700*------------  ÜBERGABE / RÜCKGABE JE NACH FUNKTION  ------------*CWGSKV00
006800*                                                                *CWGSKV00
006900*                                                                *CWGSKV00
007000*                       *  ÜBERGABE BEI GEOS2COPY (RÜCKGABE BEI  *CWGSKV00
007100*                       *  COPY2GEOS, FALLS ALLOC-J)             *CWGSKV00
007200       15  KV00-UEB-GEOS2COPY.                                    **000052
007300*                       *    ANFANGS-ADRESSE DER GEOS-DATEN      *CWGSKV00
007400         20  KV00-GEOS-PTR       POINTER          SYNC.           **000053
007500*                       *    ANFANGS-ADRESSE DER GEOS-DATEN      *CWGSKV00
007600*                       *    (BINARY)                            *CWGSKV00
007700         20  KV00-GEOS-PTR-B     REDEFINES  KV00-GEOS-PTR         **000053
007800                                 PIC S9(009)      BINARY.         CWGSKV00
007900*                       *    LÄNGE GEOS-DATEN                    *CWGSKV00
008000         20  KV00-GEOS-LEN       PIC  9(009)      PACKED-DECIMAL. **000057
008100*                       *    RESERVE                             *CWGSKV00
008200         20  FILLER              PIC  X(007).                     **000062
008300*                                                                *CWGSKV00
008400*                                                                *CWGSKV00
008500*-----------------------------  *  ------------------------------*CWGSKV00
008600*                                                                *CWGSKV00
008700*                                                                *CWGSKV00
008800*                       *  ÜBERGABE BEI COPY2GEOS (RÜCKGABE BEI  *CWGSKV00
008900*                       *  GEOS2COPY, FALLS ALLOC-J)             *CWGSKV00
009000       15  KV00-UEB-COPY2GEOS.                                    **000069
009100*                       *    ANFANGS-ADRESSE DER COPY-DATEN      *CWGSKV00
009200         20  KV00-COPY-PTR       POINTER          SYNC.           **000069
009300*                       *    ANFANGS-ADRESSE DER COPY-DATEN      *CWGSKV00
009400*                       *    (BINARY)                            *CWGSKV00
009500         20  KV00-COPY-PTR-B     REDEFINES  KV00-COPY-PTR         **000069
009600                                 PIC S9(009)      BINARY.         CWGSKV00
009700*                       *    LÄNGE COPY-DATEN                    *CWGSKV00
009800         20  KV00-COPY-LEN       PIC  9(009)      PACKED-DECIMAL. **000073
009900*                                                                *CWGSKV00
010000*                       *    FORMAT GEOS-DATEN (ÜBERGABE-FELD)   *CWGSKV00
010100*                       *      "$" - DOLLAR-FORMAT               *CWGSKV00
010200*                       *      "#", " " - GITTER-FORMAT          *CWGSKV00
010300         20  KV00-FMT            PIC  X(001).                     **000078
010400           88  KV00-FMT-DOLLAR   VALUE  '$'.                      CWGSKV00
010500           88  KV00-FMT-GITTER   VALUE  '#', ' '.                 CWGSKV00
010600*                                                                *CWGSKV00
010700*                       *    RESERVE                             *CWGSKV00
010800         20  FILLER              PIC  X(006).                     **000079
010900*                                                                *CWGSKV00
011000*                                                                *CWGSKV00
011100*----------------  E M P F A N G S F E L D E R  -----------------*CWGSKV00
011200*                                                                *CWGSKV00
011300*                                                                *CWGSKV00
011400*                       *  EMPFANGSFELDER                        *CWGSKV00
011500       15  KV00-EMPF.                                             **000085
011600*                                                                *CWGSKV00
011700*                       *    RETURN-CODE                         *CWGSKV00
011800*                       *      "00" - OKAY, KORREKTE             *CWGSKV00
011900*                       *      VERARBEITUNG                      *CWGSKV00
012000*                       *      "04" - WARNING                    *CWGSKV00
012100*                       *      "08" - ERROR                      *CWGSKV00
012200*                       *      "16" - SEVERE ERROR (UNERWARTETER *CWGSKV00
012300*                       *      FEHLER, PROGRAMMVERARBEITUNG      *CWGSKV00
012400*                       *      NICHT MÖGLICH)                    *CWGSKV00
012500         20  KV00-RC             PIC  9(002).                     **000085
012600           88  KV00-RC-OKAY      VALUE  00.                       CWGSKV00
012700           88  KV00-RC-WARNING   VALUE  04.                       CWGSKV00
012800           88  KV00-RC-ERR       VALUE  08.                       CWGSKV00
012900           88  KV00-RC-SEVERR    VALUE  16.                       CWGSKV00
013000*                                                                *CWGSKV00
013100*                       *    REASON-CODE                         *CWGSKV00
013200         20  KV00-RSC            PIC  9(003).                     **000087
013300*                       *    MELDUNGSTEXT                        *CWGSKV00
013400         20  KV00-MELD           PIC  X(079).                     **000090
013500*                       *    RESERVE                             *CWGSKV00
013600         20  FILLER              PIC  X(032).                     **000169
013700*                                                                *CWGSKV00
013800*                                                                *CWGSKV00
013900*------------------  W O R K - B E R E I C H  -------------------*CWGSKV00
014000*                                                                *CWGSKV00
014100*                                                                *CWGSKV00
014200*                       *  WORK-BEREICH FÜR WCGSKV00             *CWGSKV00
014300       15  KV00-WORK.                                             **000201
014400*                       *    WORKSPACE - BITTE NICHT             *CWGSKV00
014500*                       *    ÜBERSCHREIBEN!                      *CWGSKV00
014600         20  FILLER              PIC  X(020).                     **000201
014700*                                                                *CWGSKV00
014800******************************************************************CWGSKV00
