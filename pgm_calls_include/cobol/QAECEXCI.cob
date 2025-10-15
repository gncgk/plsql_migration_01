000100******************************************************************QAECEXCI
000200* LÄNGE=30155                                                    *QAECEXCI
000300*                   C O P Y   Q A E C E X C I                    *QAECEXCI
000400*                                                                *QAECEXCI
000500*       PARAMETERLEISTE QA6CEXCI - EXTERNAL CICS INTERFACE       *QAECEXCI
000600*                                                                *QAECEXCI
000700******************************************************************QAECEXCI
000800* H. RAUS / 12.09.2006 / DMUT: UTILITIES                         *QAECEXCI
000900*----------------------------------------------------------------*QAECEXCI
001000*                                                                *QAECEXCI
001100*                       *  PARAMETERLEISTE QA6CEXCI - EXTERNAL   *QAECEXCI
001200*                       *  CICS INTERFACE                        *QAECEXCI
001300     10  QACEXCI.                                                 **000001
001400*                                                                *QAECEXCI
001500*                                                                *QAECEXCI
001600*                                                                *QAECEXCI
001700*----------------------  ÜBERGABEBEREICH  -----------------------*QAECEXCI
001800*                                                                *QAECEXCI
001900*                                                                *QAECEXCI
002000*                       *  ÜBERGABEFELDER                        *QAECEXCI
002100       15  EXCIUEB.                                               **000001
002200*                       *    PARAMETER-LÄNGE                     *QAECEXCI
002300         20  EXCIPLNG            PIC S9(004)      BINARY.         **000001
002400*                       *    CICS-APPLICATION-ID                 *QAECEXCI
002500         20  EXCIAPPLID          PIC  X(008).                     **000003
002600*                       *    CICS-PROGRAMM-NAME                  *QAECEXCI
002700         20  EXCIPGM             PIC  X(008).                     **000011
002800*                       *    CICS-TRANSAKTIONS-CODE              *QAECEXCI
002900         20  EXCITRAN            PIC  X(004).                     **000019
003000*                       *    MESSAGE FÜR CICS-TRANSAKTION        *QAECEXCI
003100         20  EXCIMESSAGE         PIC  X(30000).                   **000023
003200*                                                                *QAECEXCI
003300*                                                                *QAECEXCI
003400*----------------------  EMPFANGSBEREICH  -----------------------*QAECEXCI
003500*                                                                *QAECEXCI
003600*                                                                *QAECEXCI
003700*                       *  EMPFANGSFELDER                        *QAECEXCI
003800       15  EXCIEMPF.                                              **030023
003900*                                                                *QAECEXCI
004000*                       *    RETURN-CODE                         *QAECEXCI
004100*                       *      "0" - OKAY                        *QAECEXCI
004200*                       *      "1" - FEHLER                      *QAECEXCI
004300         20  EXCIRC              PIC  X(001).                     **030023
004400           88  EXCIRC-OKAY       VALUE  '0'.                      QAECEXCI
004500           88  EXCIRC-ERROR      VALUE  '1'.                      QAECEXCI
004600*                                                                *QAECEXCI
004700*                       *    RESPONSE-CODE                       *QAECEXCI
004800         20  EXCIRESP            PIC S9(009)      BINARY.         **030024
004900*                       *    RESPONSE-CODE 2                     *QAECEXCI
005000         20  EXCIRESP2           PIC S9(009)      BINARY.         **030028
005100*                       *    ABEND-CODE                          *QAECEXCI
005200         20  EXCIABCODE          PIC  X(004).                     **030032
005300*                       *    FEHLERMELDUNG                       *QAECEXCI
005400         20  EXCIMELD            PIC  X(120).                     **030036
005500*                                                                *QAECEXCI
005600******************************************************************QAECEXCI
