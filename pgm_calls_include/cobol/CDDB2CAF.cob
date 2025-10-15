000100******************************************************************CDDB2CAF
000200* LÄNGE=2                                                        *CDDB2CAF
000300*                   C O P Y   C D D B 2 C A F                    *CDDB2CAF
000400*                                                                *CDDB2CAF
000500*     DB2 CALL ATTACHMENT FACILITY - CONNECT UND DISCONNECT      *CDDB2CAF
000600*                                                                *CDDB2CAF
000700******************************************************************CDDB2CAF
000800* D. ERNST / 25.06.2002 / DMUT: UTILITIES                        *CDDB2CAF
000900*----------------------------------------------------------------*CDDB2CAF
001000*                                                                *CDDB2CAF
001100*                       *  CAF - CONNECT UND DISCONNECT          *CDDB2CAF
001200     10  DDB2CAF.                                                 **000001
001300*                                                                *CDDB2CAF
001400*                                                                *CDDB2CAF
001500*                                                                *CDDB2CAF
001600*----------------------  ÜBERGABEBEREICH  -----------------------*CDDB2CAF
001700*                                                                *CDDB2CAF
001800*                                                                *CDDB2CAF
001900*                       *  FUNKTION                              *CDDB2CAF
002000*                       *    "C" - CONNECT UND OPEN              *CDDB2CAF
002100*                       *    "D" - CLOSE UND DISCONNECT          *CDDB2CAF
002200       15  DBCFFUNK              PIC  X(001).                     **000001
002300         88  DBCFF-CON           VALUE  'C'.                      CDDB2CAF
002400         88  DBCFF-DIS           VALUE  'D'.                      CDDB2CAF
002500*                                                                *CDDB2CAF
002600*                                                                *CDDB2CAF
002700*----------------------  EMPFANGSBEREICH  -----------------------*CDDB2CAF
002800*                                                                *CDDB2CAF
002900*                                                                *CDDB2CAF
003000*                       *  RETURNC-CODE                          *CDDB2CAF
003100*                       *    "0" - OKAY                          *CDDB2CAF
003200*                       *    "9" - ABNORMALES ENDE               *CDDB2CAF
003300       15  DBCFRC                PIC  X(001).                     **000002
003400         88  DBCFRC-OKAY         VALUE  '0'.                      CDDB2CAF
003500         88  DBCFRC-ABEND        VALUE  '9'.                      CDDB2CAF
003600*                                                                *CDDB2CAF
003700******************************************************************CDDB2CAF
