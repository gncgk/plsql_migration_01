000100******************************************************************WGDCAKUS
000200* LÄNGE=111                                                      *WGDCAKUS
000300*                   C O P Y   W G D C A K U S                    *WGDCAKUS
000400*                                                                *WGDCAKUS
000500*                             FATCA                              *WGDCAKUS
000600*                                                                *WGDCAKUS
000700******************************************************************WGDCAKUS
000800* ERNST DIETMAR / 27.05.2014 / DWGE                              *WGDCAKUS
000900*----------------------------------------------------------------*WGDCAKUS
001000*                                                                *WGDCAKUS
001100*                       *  MANDANT                               *WGDCAKUS
001200     10  AKUS-MAND-ID            PIC  X(008).                     **000001
001300*                                                                *WGDCAKUS
001400*                       *  KUNDENNUMMER                          *WGDCAKUS
001500     10  AKUS-KNR                PIC  X(012).                     **000009
001600*                       *  W-8BEN FÜR NATÜRLICHE PERSONEN        *WGDCAKUS
001700     10  AKUS-W8BEN              PIC  X(001).                     **000021
001800*                       *  UNTERZEICHNUNGSDATUM W-8BEN           *WGDCAKUS
001900     10  AKUS-W8BEN-DATE         PIC  X(010).                     **000022
002000*                       *  W-8BEN-E FÜR JURISTISCHE PERSONEN     *WGDCAKUS
002100     10  AKUS-W8BEN-E            PIC  X(001).                     **000032
002200*                       *  UNTERZEICHNUNGSDATUM W-8BEN-E         *WGDCAKUS
002300     10  AKUS-W8BEN-E-DATE       PIC  X(010).                     **000033
002400*                       *  DBA-ERKLÄRUNG WERTPAPIER              *WGDCAKUS
002500     10  AKUS-DBA                PIC  X(001).                     **000043
002600*                       *  UNTERZEICHNUNGSDATUM DBA-ERKLÄRUNG    *WGDCAKUS
002700     10  AKUS-DBA-DATE           PIC  X(010).                     **000044
002800*                       *  W9                                    *WGDCAKUS
002900     10  AKUS-W9                 PIC  X(001).                     **000054
003000*                       *  TAXPAYER ID NUM.                      *WGDCAKUS
003100     10  AKUS-TIN                PIC  X(009).                     **000055
003200*                       *  EMPLOYER ID NUM.                      *WGDCAKUS
003300     10  AKUS-EIN                PIC  X(009).                     **000064
003400*                       *  GLOBAL INTERMEDIARY ID NUM.           *WGDCAKUS
003500     10  AKUS-GIIN               PIC  X(019).                     **000073
003600*                       *  NICHT OFFENLEGEND                     *WGDCAKUS
003700     10  AKUS-NIOFFLEG           PIC  X(001).                     **000092
003800*                       *  NICHT OFFENLEGEND AB                  *WGDCAKUS
003900     10  AKUS-NIOFFLEG-DATE      PIC  X(010).                     **000093
004000*                       *  STATUS DES NICHT-US FINANZINSTITUTES  *WGDCAKUS
004100     10  AKUS-NON-US-STATUS      PIC  X(003).                     **000103
004200*                       *  WAIVER                                *WGDCAKUS
004300     10  AKUS-WAIVER             PIC  X(001).                     **000106
004400*                       *  NACHWEIS VERLUST US-                  *WGDCAKUS
004500*                       *  STAATSBÜRGERSCHAFT                    *WGDCAKUS
004600     10  AKUS-VERL-US            PIC  X(001).                     **000107
004700*                       *  US-GESELLSCHAFT                       *WGDCAKUS
004800     10  AKUS-US-GES             PIC  X(001).                     **000108
004900*                       *  ANDERE US-PERSON                      *WGDCAKUS
005000     10  AKUS-AND-US-PERS        PIC  X(003).                     **000109
005100*                                                                *WGDCAKUS
005200******************************************************************WGDCAKUS
