000100******************************************************************PEWCSB47
000200* LÄNGE=251                                                      *PEWCSB47
000300*                   C O P Y   P E W C S B 4 7                    *PEWCSB47
000400*                                                                *PEWCSB47
000500*                     PE - GDWH NCI COPYBOOK                     *PEWCSB47
000600*                                                                *PEWCSB47
000700******************************************************************PEWCSB47
000800* KATIGBAK, PATRICK / 12.09.2017 / MAPE                          *PEWCSB47
000900*----------------------------------------------------------------*PEWCSB47
001000*                                                                *PEWCSB47
001100*                                                                *PEWCSB47
001200*                       *  PEVCB47                               *PEWCSB47
001300 01  PEWCSB47.                                                    **000001
001400*                                                                *PEWCSB47
001500*                       *  EXECUTION DATE (JJJJMMTT)             *PEWCSB47
001600       05  WSB47-DAT-EXEC        PIC  X(008).                     **000001
001700*                       *  FILLER                                *PEWCSB47
001800       05  FILLER                PIC  X(001).                     **000009
001900*                       *  CUSTOMER NUMBER                       *PEWCSB47
002000       05  WSB47-NUM-CUS         PIC  X(012).                     **000010
002100*                       *  FILLER                                *PEWCSB47
002200       05  FILLER                PIC  X(001).                     **000022
002300*                       *  CUSTOMER ENTITY                       *PEWCSB47
002400       05  WSB47-COD-ENTITY      PIC  X(004).                     **000023
002500*                       *  FILLER                                *PEWCSB47
002600       05  FILLER                PIC  X(001).                     **000027
002700*                       *  NATIONALITY                           *PEWCSB47
002800       05  WSB47-COD-PENAT       PIC  X(002).                     **000028
002900*                       *  FILLER                                *PEWCSB47
003000       05  FILLER                PIC  X(001).                     **000030
003100*                       *  PRIORITY                              *PEWCSB47
003200       05  WSB47-PRIORITY        PIC  X(001).                     **000031
003300*                       *  FILLER                                *PEWCSB47
003400       05  FILLER                PIC  X(001).                     **000032
003500*                       *  IDENTIFIER TYPE                       *PEWCSB47
003600       05  WSB47-IDENT-TYPE      PIC  X(050).                     **000033
003700*                       *  FILLER                                *PEWCSB47
003800       05  FILLER                PIC  X(001).                     **000083
003900*                       *  NATIONAL CLIENT IDENTIFIER            *PEWCSB47
004000       05  WSB47-NCI             PIC  X(099).                     **000084
004100*                       *  FILLER                                *PEWCSB47
004200       05  FILLER                PIC  X(001).                     **000183
004300*                       *  START DATE                            *PEWCSB47
004400       05  WSB47-START-DATE      PIC  X(008).                     **000184
004500*                       *  FILLER                                *PEWCSB47
004600       05  FILLER                PIC  X(001).                     **000192
004700*                       *  END DATE                              *PEWCSB47
004800       05  WSB47-END-DATE        PIC  X(008).                     **000193
004900*                       *  FILLER                                *PEWCSB47
005000       05  FILLER                PIC  X(001).                     **000201
005100*                       *  RESERVE                               *PEWCSB47
005200       05  WSB47-RES             PIC  X(050).                     **000202
005300*                                                                *PEWCSB47
005400******************************************************************PEWCSB47
