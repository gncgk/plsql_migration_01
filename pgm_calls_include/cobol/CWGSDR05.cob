000100******************************************************************CWGSDR05
000200* LÄNGE=188                                                      *CWGSDR05
000300*                   C O P Y   C W G S D R 0 5                    *CWGSDR05
000400*                                                                *CWGSDR05
000500*               OUTPUT F. PAPYRUS AUS ZEILENDRUCK                *CWGSDR05
000600*                                                                *CWGSDR05
000700******************************************************************CWGSDR05
000800* D. ERNST / 26.07.2002 / DWGS: GEOS SCHNITTSTELLEN              *CWGSDR05
000900*----------------------------------------------------------------*CWGSDR05
001000*                                                                *CWGSDR05
001100*                                                                *CWGSDR05
001200*                       *  OUTPUT F. PAPYRUS AUS ZEILENDRUCK     *CWGSDR05
001300     10  WGSDR05.                                                 **000001
001400*                                                                *CWGSDR05
001500*                       *  VORSCHUBZEICHEN                       *CWGSDR05
001600       15  SDR05-KENNZ1          PIC  X(001).                     **000001
001700*                       *  SPRACHE                               *CWGSDR05
001800       15  SDR05-SPRACHE         PIC  X(001).                     **000002
001900*                       *  FETT                                  *CWGSDR05
002000       15  SDR05-KENNZ2          PIC  X(001).                     **000003
002100*                       *  KURSIV                                *CWGSDR05
002200       15  SDR05-KENNZ3          PIC  X(001).                     **000004
002300*                       *  UNTERSTRICHEN                         *CWGSDR05
002400       15  SDR05-KENNZ4          PIC  X(001).                     **000005
002500*                       *  CPI (SCHRIFTGRÖSSE)                   *CWGSDR05
002600       15  SDR05-KENNZ5          PIC  X(001).                     **000006
002700*                       *  FARBE                                 *CWGSDR05
002800       15  SDR05-KENNZ6          PIC  X(001).                     **000007
002900*                       *  SCHRIFTART                            *CWGSDR05
003000       15  SDR05-KENNZ7          PIC  X(001).                     **000008
003100*                       *  ZEILENDRUCKTEXT                       *CWGSDR05
003200       15  SDR05-TEXT            PIC  X(180).                     **000009
003300*                                                                *CWGSDR05
003400******************************************************************CWGSDR05
