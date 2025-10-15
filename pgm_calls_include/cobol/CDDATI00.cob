000100******************************************************************CDDATI00
000200* LÄNGE=000064                                                   *CDDATI00
000300*                   C O P Y   C D D A T I 0 0                    *CDDATI00
000400*                                                                *CDDATI00
000500*          BEREITSTELLEN DURCHFÜHRUNGSDATUM UND UHRZEIT          *CDDATI00
000600*                                                                *CDDATI00
000700******************************************************************CDDATI00
000800* C4 / 25.06.97 / DDPE.UTIL.TEXT(A615010)                        *CDDATI00
000900*----------------------------------------------------------------*CDDATI00
001000*                                                                *CDDATI00
001100*                                                                *CDDATI00
001200*                       *  SCHNITTSTELLENBESCHREIBUNG            *CDDATI00
001300     10  DDATI00.                                                 **000001
001400*                                                                *CDDATI00
001500*                       *  DURCHFÜHRUNGSDATUM                    *CDDATI00
001600       15  DT-JHJJMMTT           PIC  9(008).                     **000001
001700*                                                                *CDDATI00
001800       15  FILLER                REDEFINES  DT-JHJJMMTT.          **000001
001900         20  FILLER              PIC  9(002).                     **000001
002000*                                                                *CDDATI00
002100*                       *    DURCHFÜHRUNGSDATUM                  *CDDATI00
002200         20  DT-JJMMTT.                                           **000003
002300           25  JJ                PIC  9(002).                     **000003
002400           25  MM                PIC  9(002).                     **000005
002500           25  TT                PIC  9(002).                     **000007
002600*                                                                *CDDATI00
002700       15  FILLER                REDEFINES  DT-JHJJMMTT.          **000001
002800*                       *    DURCHFÜHRUNGSJAHR (JHJJ)            *CDDATI00
002900         20  DT-JHJJ             PIC  9(004).                     **000001
003000*                       *    DURCHFÜHRUNGSMONAT (MM)             *CDDATI00
003100         20  DT-MM               PIC  9(002).                     **000005
003200*                       *    DURCHFÜHRUNGSTAG (TT)               *CDDATI00
003300         20  DT-TT               PIC  9(002).                     **000007
003400*                                                                *CDDATI00
003500*                       *  DURCHFÜHRUNGSDATUM (JHJJMMTT)         *CDDATI00
003600       15  DT-DATUM              REDEFINES  DT-JHJJMMTT.          **000001
003700         20  JH                  PIC  9(002).                     **000001
003800         20  JJ                  PIC  9(002).                     **000003
003900         20  MM                  PIC  9(002).                     **000005
004000         20  TT                  PIC  9(002).                     **000007
004100*                                                                *CDDATI00
004200*                       *  DURCHFÜHRUNGSDATUM (TT.MM.JHJJ)       *CDDATI00
004300       15  DT-DATUM-I.                                            **000009
004400         20  TT                  PIC  9(002).                     **000009
004500         20  INT1                PIC  X(001).                     **000011
004600         20  MM                  PIC  9(002).                     **000012
004700         20  INT2                PIC  X(001).                     **000014
004800         20  JH                  PIC  9(002).                     **000015
004900         20  JJ                  PIC  9(002).                     **000017
005000*                                                                *CDDATI00
005100*                       *  DURCHFÜHRUNGSDATUM IN HEXADEZIMALEM   *CDDATI00
005200*                       *  FORMAT (JHJJMMTT)                     *CDDATI00
005300       15  DT-DATUM-X            PIC  X(004).                     **000019
005400*                       *  UHRZEIT                               *CDDATI00
005500       15  DT-HHMMSSHS           PIC  9(008).                     **000023
005600*                                                                *CDDATI00
005700       15  FILLER                REDEFINES  DT-HHMMSSHS.          **000023
005800*                                                                *CDDATI00
005900*                       *    UHRZEIT (HHMMSS)                    *CDDATI00
006000         20  DT-ZEIT.                                             **000023
006100           25  HH                PIC  9(002).                     **000023
006200           25  MM                PIC  9(002).                     **000025
006300           25  SS                PIC  9(002).                     **000027
006400*                                                                *CDDATI00
006500*                       *    UHRZEIT (HS)                        *CDDATI00
006600         20  DT-ZEIT-HS          PIC  9(002).                     **000029
006700*                                                                *CDDATI00
006800*                       *  UHRZEIT (HH:MM:SS)                    *CDDATI00
006900       15  DT-ZEIT-I.                                             **000031
007000         20  HH                  PIC  9(002).                     **000031
007100         20  INT1                PIC  X(001).                     **000033
007200         20  MM                  PIC  9(002).                     **000034
007300         20  INT2                PIC  X(001).                     **000036
007400         20  SS                  PIC  9(002).                     **000037
007500*                                                                *CDDATI00
007600*                       *  ZEITSTEMPEL (JHJJ-MM-TT-              *CDDATI00
007700*                       *  HH.MM.SS.HS0000)                      *CDDATI00
007800       15  DT-TIMESTAMP.                                          **000039
007900*                                                                *CDDATI00
008000*                       *    DURCHFÜHRUNGSDATUM (JHJJ-MM-TT)     *CDDATI00
008100         20  DT-TS-DATUM.                                         **000039
008200           25  JH                PIC  9(002).                     **000039
008300           25  JJ                PIC  9(002).                     **000041
008400           25  I1                PIC  X(001).                     **000043
008500           25  MM                PIC  9(002).                     **000044
008600           25  I2                PIC  X(001).                     **000046
008700           25  TT                PIC  9(002).                     **000047
008800*                                                                *CDDATI00
008900         20  I3                  PIC  X(001).                     **000049
009000*                                                                *CDDATI00
009100*                       *    UHRZEIT (HH.MM.SS.HS0000)           *CDDATI00
009200         20  DT-TS-ZEIT.                                          **000050
009300           25  HH                PIC  9(002).                     **000050
009400           25  I4                PIC  X(001).                     **000052
009500           25  MM                PIC  9(002).                     **000053
009600           25  I5                PIC  X(001).                     **000055
009700           25  SS                PIC  9(002).                     **000056
009800           25  I6                PIC  X(001).                     **000058
009900           25  HS                PIC  9(002).                     **000059
010000           25  I7                PIC  9(004).                     **000061
010100*                                                                *CDDATI00
010200******************************************************************CDDATI00
