000100******************************************************************CWGSKVLS
000200* LÄNGE=12                                                       *CWGSKVLS
000300*                   C O P Y   C W G S K V L S                    *CWGSKVLS
000400*                                                                *CWGSKVLS
000500*        HANDHABUNG WCGSKV00 - DATEN FÜR LINKAGE SECTION         *CWGSKVLS
000600*                                                                *CWGSKVLS
000700******************************************************************CWGSKVLS
000800* D. ERNST / 17.10.2002 / DWGS: GEOS SCHNITTSTELLEN              *CWGSKVLS
000900*----------------------------------------------------------------*CWGSKVLS
001000*                                                                *CWGSKVLS
001100*                                                                *CWGSKVLS
001200*                                                                *CWGSKVLS
001300*-----------------------  INTERNE FELDER  -----------------------*CWGSKVLS
001400*                                                                *CWGSKVLS
001500*                                                                *CWGSKVLS
001600*                       *  STRUKTURNUMMER (HILFSFELD)            *CWGSKVLS
001700 01  SKV-STRUKT-NR               PIC S9(005)V     PACKED-DECIMAL. **000001
001800*                                                                *CWGSKVLS
001900*                       *  ZWEI AUFEINANDERFOLGENDE POINTER      *CWGSKVLS
002000 01  SKV-PTR-12.                                                  **000004
002100*                       *  POINTER 1                             *CWGSKVLS
002200       05  SKV-PTR-1             POINTER          SYNC.           **000005
002300*                       *  POINTER 1 - BINARY                    *CWGSKVLS
002400       05  SKV-PTR-1-B           REDEFINES  SKV-PTR-1             **000005
002500                                 PIC S9(009)      BINARY.         CWGSKVLS
002600*                       *  POINTER 2                             *CWGSKVLS
002700       05  SKV-PTR-2             POINTER          SYNC.           **000009
002800*                       *  POINTER 2 - BINARY                    *CWGSKVLS
002900       05  SKV-PTR-2-B           REDEFINES  SKV-PTR-2             **000009
003000                                 PIC S9(009)      BINARY.         CWGSKVLS
003100*                                                                *CWGSKVLS
003200******************************************************************CWGSKVLS
