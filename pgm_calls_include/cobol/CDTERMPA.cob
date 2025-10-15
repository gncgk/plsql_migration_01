000100******************************************************************CDTERMPA
000200*                                                                *CDTERMPA
000300*                   C O P Y   C D T E R M P A                    *CDTERMPA
000400*                                                                *CDTERMPA
000500*        VERARBEITEN DATI - PARAMETER FUER LINKAGE SECTION       *CDTERMPA
000600*                                                                *CDTERMPA
000700******************************************************************CDTERMPA
000800*                                                                *CDTERMPA
000900*                       *  JAHR                                  *CDTERMPA
001000 01  PAU-JAHR.                                                    CDTERMPA
001010   05  JH                        PIC  9(002).                     CDTERMPA
001011   05  JJ                        PIC  9(002).                     CDTERMPA
001100*                                                                *CDTERMPA
001200*                       *  DATUM (TT.MM.JHJJ) (VON)              *CDTERMPA
001300 01  PAU-DATUM.                                                   CDTERMPA
001400   05  TT                        PIC  9(002).                     CDTERMPA
001410   05  I1                        PIC  X(001).                     CDTERMPA
001411   05  MM                        PIC  9(002).                     CDTERMPA
001412   05  I2                        PIC  X(001).                     CDTERMPA
001413   05  JH                        PIC  9(002).                     CDTERMPA
001414   05  JJ                        PIC  9(002).                     CDTERMPA
001415*                                                                *CDTERMPA
001416*                       *  DATUM (TT.MM.JHJJ) (BIS)              *CDTERMPA
001417 01  PAU-DATUM2.                                                  CDTERMPA
001418   05  TT                        PIC  9(002).                     CDTERMPA
001419   05  I1                        PIC  X(001).                     CDTERMPA
001420   05  MM                        PIC  9(002).                     CDTERMPA
001421   05  I2                        PIC  X(001).                     CDTERMPA
001430   05  JH                        PIC  9(002).                     CDTERMPA
001440   05  JJ                        PIC  9(002).                     CDTERMPA
001450*                                                                *CDTERMPA
001500*                       *  JAHRE +/- FÜR RECHNEN                 *CDTERMPA
001600 01  PAU-RECH-JAHRE              PIC S9(005).                     CDTERMPA
001601*                                                                *CDTERMPA
001610*                       *  MONATE +/- FÜR RECHNEN                *CDTERMPA
001620 01  PAU-RECH-MONATE             PIC S9(005).                     CDTERMPA
001621*                                                                *CDTERMPA
001630*                       *  TAGE +/- FÜR RECHNEN                  *CDTERMPA
001640 01  PAU-RECH-TAGE               PIC S9(005).                     CDTERMPA
001700*                                                                *CDTERMPA
001710*                                                                *CDTERMPA
001720*                       *  EMPFANGSFELDER (RETURN-CODE/MELDUNG)  *CDTERMPA
001730 01  PAE-CDTERM.                                                  CDTERMPA
001740*                                                                *CDTERMPA
001800     COPY CDTERM.                                                 CDTERMPA
001900*                                                                *CDTERMPA
002000*                       *  DATUM (TT.MM.JHJJ)                    *CDTERMPA
002100 01  PAE-DATUM.                                                   CDTERMPA
002220   05  TT                        PIC  9(002).                     CDTERMPA
002221   05  I1                        PIC  X(001).                     CDTERMPA
002222   05  MM                        PIC  9(002).                     CDTERMPA
002223   05  I2                        PIC  X(001).                     CDTERMPA
002224   05  JH                        PIC  9(002).                     CDTERMPA
002225   05  JJ                        PIC  9(002).                     CDTERMPA
002230*                                                                *CDTERMPA
002300*                       *  DIFFERENZJAHRE                        *CDTERMPA
002400 01  PAE-DJAHR                   PIC S9(015).                     CDTERMPA
002300*                       *  DIFFERENZMONATE                       *CDTERMPA
002400 01  PAE-DMONAT                  PIC S9(015).                     CDTERMPA
002300*                       *  DIFFERENZTAGE                         *CDTERMPA
002400 01  PAE-DTAG                    PIC S9(015).                     CDTERMPA
002500*                                                                *CDTERMPA
002600*                       *  WOCHENTAG                             *CDTERMPA
002700 01  PAE-WTAG                    PIC  X(010).                     CDTERMPA
002800*                                                                *CDTERMPA
002900******************************************************************CDTERMPA
