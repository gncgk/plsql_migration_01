000100******************************************************************CWG11042
000200* LÄNGE=69                                                       *CWG11042
000300*                   C O P Y   C W G 1 1 0 4 2                    *CWG11042
000400*                                                                *CWG11042
000500*                    STRAT-STRUKTUR NR. 11042                    *CWG11042
000600*                                                                *CWG11042
000700******************************************************************CWG11042
000800* M. HESS / 21.04.2006 / DWGS: GEOS SCHNITTSTELLEN               *CWG11042
000900*----------------------------------------------------------------*CWG11042
001000*                                                                *CWG11042
001100*                                                                *CWG11042
001200*                       *  COPY CWG11042                         *CWG11042
001300     10  WG11042.                                                 **000001
001400*                                                                *CWG11042
001500*                       *  STRUKTUR-NUMMER ALS DATENFELD         *CWG11042
001600       15  WG11042-NR            PIC S9(005)V     PACKED-DECIMAL. **000001
001700*                                                                *CWG11042
001800*                                                                *CWG11042
001900*----------------------  GESCHÄFTS-DATEN  -----------------------*CWG11042
002000*                                                                *CWG11042
002100*                                                                *CWG11042
002200*                       *  FUNKTIONSCODE                         *CWG11042
002300       15  FUNKTIONSCODE-S.                                       **000004
002400*                       *    FUNKTIONSCODE, INDIKATORFELD (D, M, *CWG11042
002500*                       *    X, N, V)                            *CWG11042
002600         20  FUNKTIONSCODE-I     PIC  X(001).                     **000004
002700*                       *    FUNKTIONSCODE, WERT                 *CWG11042
002800         20  FUNKTIONSCODE       PIC  X(004).                     **000005
002900*                                                                *CWG11042
003000*                       *  MAND-ID                               *CWG11042
003100       15  MAND-ID-S.                                             **000009
003200*                       *    MAND-ID, INDIKATORFELD (D, M, X, N, *CWG11042
003300*                       *    V)                                  *CWG11042
003400         20  MAND-ID-I           PIC  X(001).                     **000009
003500*                       *    MAND-ID, WERT                       *CWG11042
003600         20  MAND-ID             PIC  X(008).                     **000010
003700*                                                                *CWG11042
003800*                       *  DEPOT-ID                              *CWG11042
003900       15  DEPOT-ID-S.                                            **000018
004000*                       *    DEPOT-ID, INDIKATORFELD (D, M, X,   *CWG11042
004100*                       *    N, V)                               *CWG11042
004200         20  DEPOT-ID-I          PIC  X(001).                     **000018
004300*                       *    DEPOT-ID, WERT                      *CWG11042
004400         20  DEPOT-ID            PIC  X(016).                     **000019
004500*                                                                *CWG11042
004600*                       *  DEPOT-NR                              *CWG11042
004700       15  DEPOT-NR-S.                                            **000035
004800*                       *    DEPOT-NR, INDIKATORFELD (D, M, X,   *CWG11042
004900*                       *    N, V)                               *CWG11042
005000         20  DEPOT-NR-I          PIC  X(001).                     **000035
005100*                       *    DEPOT-NR, WERT                      *CWG11042
005200         20  DEPOT-NR            COMP-2.                          **000036
005300*                                                                *CWG11042
005400*                       *  KONTR-ID                              *CWG11042
005500       15  KONTR-ID-S.                                            **000044
005600*                       *    KONTR-ID, INDIKATORFELD (D, M, X,   *CWG11042
005700*                       *    N, V)                               *CWG11042
005800         20  KONTR-ID-I          PIC  X(001).                     **000044
005900*                       *    KONTR-ID, WERT                      *CWG11042
006000         20  KONTR-ID            PIC  X(016).                     **000045
006100*                                                                *CWG11042
006200*                       *  KUERZEL                               *CWG11042
006300       15  KUERZEL-S.                                             **000061
006400*                       *    KUERZEL, INDIKATORFELD (D, M, X, N, *CWG11042
006500*                       *    V)                                  *CWG11042
006600         20  KUERZEL-I           PIC  X(001).                     **000061
006700*                       *    KUERZEL, WERT                       *CWG11042
006800         20  KUERZEL             PIC  X(008).                     **000062
006900*                                                                *CWG11042
007000******************************************************************CWG11042
