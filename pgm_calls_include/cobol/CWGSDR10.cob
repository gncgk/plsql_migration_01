000100******************************************************************CWGSDR10
000200* LÄNGE=4200                                                     *CWGSDR10
000300*                   C O P Y   C W G S D R 1 0                    *CWGSDR10
000400*                                                                *CWGSDR10
000500*                ZWISCHENBESTAND NETTODATEN-DRUCK                *CWGSDR10
000600*                                                                *CWGSDR10
000700******************************************************************CWGSDR10
000800* PEKSA, ROMAN / 09.09.2019 / DWGS                               *CWGSDR10
000900*----------------------------------------------------------------*CWGSDR10
001000*                                                                *CWGSDR10
001100*                                                                *CWGSDR10
001200*                       *  ZWISCHENBESTAND NETTODATEN-DRUCK      *CWGSDR10
001300     10  WGSDR10.                                                 **000001
001400*                                                                *CWGSDR10
001500*                       *  PORTOGRUPPE                           *CWGSDR10
001600       15  SDR10-GRUPPE          PIC  X(002).                     **000001
001700*                       *  SORTIERKRITERIUM PLZ                  *CWGSDR10
001800       15  SDR10-PLZ             PIC  X(004).                     **000003
001900*                       *  BULL VERSANDART                       *CWGSDR10
002000       15  SDR10-VERSANDART      PIC  X(002).                     **000007
002100*                       *  DEPOT-NUMMER                          *CWGSDR10
002200       15  SDR10-DNR             PIC  9(011)      PACKED-DECIMAL. **000009
002300*                       *  SUROGAT AUS ADRESSE1-6                *CWGSDR10
002400       15  SDR10-ADRESSE         PIC  X(016).                     **000015
002500*                       *  ÜBERGEORDNETER BELEGTYP               *CWGSDR10
002600       15  SDR10-UGB             PIC  X(004).                     **000031
002700*                       *  REPORT-ID, PRIMARY-KEY                *CWGSDR10
002800       15  SDR10-REPORT-ID       PIC  X(026).                     **000035
002900*                       *  REIHENFOLGE DER DRUCKDATENSÄTZE       *CWGSDR10
003000       15  SDR10-REIHENFOLGE     PIC  9(015)      PACKED-DECIMAL. **000061
003100*                                                                *CWGSDR10
003200*                       *  KENNZ. BATCH- / ONLINE-VERARBEITUNG   *CWGSDR10
003300*                       *    "B" - BATCH-VERARBEITUNG            *CWGSDR10
003400*                       *    "O" - ONLINE-VERARBEITUNG           *CWGSDR10
003500       15  SDR10-BO-KZ           PIC  X(001).                     **000069
003600         88  SDR10-BATCH         VALUE  'B'.                      CWGSDR10
003700         88  SDR10-ONLINE        VALUE  'O'.                      CWGSDR10
003800*                                                                *CWGSDR10
003900*                       *  DRUCKER-NAME (ONLINE)                 *CWGSDR10
004000       15  SDR10-DRUCKER         PIC  X(015).                     **000070
004100*                       *  FILE-KENNZEICHEN (ONLINE)             *CWGSDR10
004200       15  SDR10-FILE            PIC  X(002).                     **000085
004300*                       *  REPORT-SPRACHE                        *CWGSDR10
004400       15  SDR10-SPRACHE         PIC  X(001).                     **000087
004500*                       *  STRUKTURNUMMER DER DRUCKDATEN         *CWGSDR10
004600       15  SDR10-STRUKTNR        PIC  9(005).                     **000088
004700*                       *  NAME DES GEOS-BENUTZERS               *CWGSDR10
004800       15  SDR10-USERNAME        PIC  X(016).                     **000093
004900*                       *  DRUCKDATEN                            *CWGSDR10
005000       15  SDR10-DETAILDAT.                                       **000109
005100         49  SDR10-DETAILDAT-LNG PIC S9(004)      BINARY.         CWGSDR10
005200         49  SDR10-DETAILDAT-TXT PIC  X(4000).                    CWGSDR10
005300*                       *  FREI                                  *CWGSDR10
005400       15  FILLER                PIC  X(090).                     **004111
005500*                                                                *CWGSDR10
005600******************************************************************CWGSDR10
