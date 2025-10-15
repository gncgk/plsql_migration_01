000100******************************************************************CWGSDR00
000200* LÄNGE=300                                                      *CWGSDR00
000300*                   C O P Y   C W G S D R 0 0                    *CWGSDR00
000400*                                                                *CWGSDR00
000500*                  ZWISCHENBESTAND ZEILENDRUCK                   *CWGSDR00
000600*                                                                *CWGSDR00
000700******************************************************************CWGSDR00
000800* PEKSA, ROMAN / 05.09.2019 / DWGE                               *CWGSDR00
000900*----------------------------------------------------------------*CWGSDR00
001000*                                                                *CWGSDR00
001100*                                                                *CWGSDR00
001200*                       *  ZWISCHENBESTAND ZEILENDRUCK           *CWGSDR00
001300     10  WGSDR00.                                                 **000001
001400*                                                                *CWGSDR00
001500*                       *  PORTOGRUPPE                           *CWGSDR00
001600       15  SDR00-GRUPPE          PIC  X(002).                     **000001
001700*                       *  SORTIERKRITERIUM PLZ                  *CWGSDR00
001800       15  SDR00-PLZ             PIC  X(008).                     **000003
001900*                       *  BELEGTYP                              *CWGSDR00
002000       15  SDR00-BELEGTYP        PIC  X(004).                     **000011
002100*                       *  BULL VERSANDART                       *CWGSDR00
002200       15  SDR00-VERSANDART      PIC  X(002).                     **000015
002300*                       *  DEPOT-NUMMER                          *CWGSDR00
002400       15  SDR00-DNR             PIC S9(011)V     PACKED-DECIMAL. **000017
002500*                       *  REPORT-ID (PRIMARY-KEY)               *CWGSDR00
002600       15  SDR00-REPORT-ID       PIC  X(026).                     **000023
002700*                       *  AKTUELLE SEITE                        *CWGSDR00
002800       15  SDR00-SEITE           PIC S9(005)V     PACKED-DECIMAL. **000049
002900*                       *  Y-POSITION                            *CWGSDR00
003000       15  SDR00-YPOS            PIC S9(003)V     PACKED-DECIMAL. **000052
003100*                       *  X-POSITION                            *CWGSDR00
003200       15  SDR00-XPOS            PIC S9(003)V     PACKED-DECIMAL. **000054
003300*                                                                *CWGSDR00
003400*                       *  KENNZ. BATCH- / ONLINE-VERARBEITUNG   *CWGSDR00
003500*                       *    "B" - BATCH-VERARBEITUNG            *CWGSDR00
003600*                       *    "O" - ONLINE-VERARBEITUNG           *CWGSDR00
003700       15  SDR00-BO-KZ           PIC  X(001).                     **000056
003800         88  SDR00-BATCH         VALUE  'B'.                      CWGSDR00
003900         88  SDR00-ONLINE        VALUE  'O'.                      CWGSDR00
004000*                                                                *CWGSDR00
004100*                       *  DRUCKER-NAME (ONLINE)                 *CWGSDR00
004200       15  SDR00-DRUCKER         PIC  X(015).                     **000057
004300*                       *  FILE-KENNZEICHEN (ONLINE)             *CWGSDR00
004400       15  SDR00-FILE            PIC  X(002).                     **000072
004500*                       *  FORMATIERUNG                          *CWGSDR00
004600       15  SDR00-FORMAT          PIC  X(016).                     **000074
004700*                       *  SPRACHE                               *CWGSDR00
004800       15  SDR00-SPRACHE         PIC  X(001).                     **000090
004900*                       *  ÜBERGEODNETER BELEGTYP                *CWGSDR00
005000       15  SDR00-UGB             PIC  X(004).                     **000091
005100*                       *  ZEILENDRUCKTEXT                       *CWGSDR00
005200       15  SDR00-TEXT            PIC  X(180).                     **000095
005300*                                                                *CWGSDR00
005400*                       *  DATEN FÜR BARCODE IM TEXTFELD         *CWGSDR00
005500       15  SDR00-BARC            REDEFINES  SDR00-TEXT.           **000095
005600*                       *    DEPOT-NUMMER                        *CWGSDR00
005700         20  SDR00-BARCDNR       PIC  X(011).                     **000095
005800*                       *    TRENNZEICHEN                        *CWGSDR00
005900         20  FILLER              PIC  X(001).                     **000106
006000*                       *    ABRECHNUNGSDATUM (TT.MM.JHJJ)       *CWGSDR00
006100         20  SDR00-BARCABRDAT    PIC  X(010).                     **000107
006200*                       *    TRENNZEICHEN                        *CWGSDR00
006300         20  FILLER              PIC  X(001).                     **000117
006400*                       *    GESCHÄFTSFALL-NUMMER                *CWGSDR00
006500         20  SDR00-BARCGFALL     PIC  X(003).                     **000118
006600*                       *    TRENNZEICHEN                        *CWGSDR00
006700         20  FILLER              PIC  X(001).                     **000121
006800*                       *    MANDANT                             *CWGSDR00
006900         20  SDR00-BARCMAND      PIC  X(004).                     **000122
007000*                       *    FREI                                *CWGSDR00
007100         20  SDR00-BARCREST      PIC  X(149).                     **000126
007200*                                                                *CWGSDR00
007300*                       *  NAME DES GEOS-BENUTZERS               *CWGSDR00
007400       15  SDR00-USERNAME        PIC  X(016).                     **000275
007500*                       *  FREI                                  *CWGSDR00
007600       15  FILLER                PIC  X(010).                     **000291
007700*                                                                *CWGSDR00
007800******************************************************************CWGSDR00
