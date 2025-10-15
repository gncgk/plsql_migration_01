000100******************************************************************CWGSDR15
000200* LÄNGE=4010                                                     *CWGSDR15
000300*                   C O P Y   C W G S D R 1 5                    *CWGSDR15
000400*                                                                *CWGSDR15
000500*             OUTPUT F. PAPYRUS AUS NETTODATEN-DRUCK             *CWGSDR15
000600*                                                                *CWGSDR15
000700******************************************************************CWGSDR15
000800* D. ERNST / 15.10.2002 / DWGS: GEOS SCHNITTSTELLEN              *CWGSDR15
000900*----------------------------------------------------------------*CWGSDR15
001000*                                                                *CWGSDR15
001100*                                                                *CWGSDR15
001200*                       *  OUTPUT F. PAPYRUS AUS NETTODATEN-     *CWGSDR15
001300*                       *  DRUCK                                 *CWGSDR15
001400     10  WGSDR15.                                                 **000001
001500*                                                                *CWGSDR15
001600*                       *  DUMMYFELD FÜR PAPYRUS-ZEILENVORSCHUB  *CWGSDR15
001700       15  SDR15-VORSCHUB        PIC  X(001).                     **000001
001800*                                                                *CWGSDR15
001900*                       *  NUTZDATEN                             *CWGSDR15
002000       15  SDR15-DATEN.                                           **000002
002100*                       *    STRUKTURNUMMER DER DRUCKDATEN       *CWGSDR15
002200         20  SDR15-STRUKTNR      PIC  X(005).                     **000002
002300*                       *    TRENNZEICHEN                        *CWGSDR15
002400         20  SDR15-T1            PIC  X(001).                     **000007
002500*                       *    REPORT-SPRACHE                      *CWGSDR15
002600         20  SDR15-SPRACHE       PIC  X(001).                     **000008
002700*                       *    TRENNZEICHEN                        *CWGSDR15
002800         20  SDR15-T2            PIC  X(001).                     **000009
002900*                       *    DRUCKDATEN                          *CWGSDR15
003000         20  SDR15-DETAILDAT     PIC  X(4000).                    **000010
003100*                       *    FREI                                *CWGSDR15
003200         20  FILLER              PIC  X(001).                     **004010
003300*                                                                *CWGSDR15
003400******************************************************************CWGSDR15
