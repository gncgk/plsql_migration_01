000100**** ************************************************************ UWGSKVGC
000200****                                                              UWGSKVGC
000300****                C O P Y   U W G S K V G C                     UWGSKVGC
000400****                                                              UWGSKVGC
000500****                                                              UWGSKVGC
000600****                 FÜR BENUTZUNG WCGSKV00                       UWGSKVGC
000700****                 ----------------------                       UWGSKVGC
000800****                                                              UWGSKVGC
000900****      HEREIN-TEIL:  COPY-NR./-ADR. NACH AUFRUF GEOS2COPY      UWGSKVGC
001000**** ************************************************************ UWGSKVGC
001100                                                                  UWGSKVGC
001200     IF      KV00-GC-OKAY                                         UWGSKVGC
001300     THEN                                                         UWGSKVGC
001400                                                                  UWGSKVGC
001500**** ** ERSTER / NÄCHSTER ADRESS-WERT:                            UWGSKVGC
001600       IF      KV00-ANZ-STRUKT = ZERO                             UWGSKVGC
001700       THEN                                                       UWGSKVGC
001800         SET   ADDRESS OF SKV-PTR-12     TO  KV00-COPY-PTR        UWGSKVGC
001900       ELSE                                                       UWGSKVGC
002000         SET   ADDRESS OF SKV-PTR-12                              UWGSKVGC
002100         TO    ADDRESS OF SKV-PTR-2                               UWGSKVGC
002200       END-IF                                                     UWGSKVGC
002300                                                                  UWGSKVGC
002400**** ** ENDE (PTR-1 = NULL) ?                                     UWGSKVGC
002500       IF      SKV-PTR-1 = NULL                                   UWGSKVGC
002600       THEN                                                       UWGSKVGC
002700         SET   KV00-GC-EOF               TO  TRUE                 UWGSKVGC
002800       ELSE                                                       UWGSKVGC
002900         SET   KV00-STRUKT-ADR           TO  SKV-PTR-1            UWGSKVGC
003000                                                                  UWGSKVGC
003100         SET   ADDRESS OF SKV-STRUKT-NR  TO  SKV-PTR-1            UWGSKVGC
003200         MOVE  SKV-STRUKT-NR             TO  KV00-STRUKT-NR       UWGSKVGC
003300                                                                  UWGSKVGC
003400         ADD   1                         TO  KV00-ANZ-STRUKT      UWGSKVGC
003500                                                                  UWGSKVGC
003600         IF    SKV-PTR-2 NOT = NULL                               UWGSKVGC
003700         THEN                                                     UWGSKVGC
003800           COMPUTE                                                UWGSKVGC
003900               KV00-STRUKT-LEN =                                  UWGSKVGC
004000               SKV-PTR-2-B - SKV-PTR-1-B                          UWGSKVGC
004100         ELSE                                                     UWGSKVGC
004200           COMPUTE                                                UWGSKVGC
004300               KV00-STRUKT-LEN =                                  UWGSKVGC
004400               KV00-COPY-PTR-B + KV00-COPY-LEN - SKV-PTR-1-B      UWGSKVGC
004500         END-IF                                                   UWGSKVGC
004600       END-IF                                                     UWGSKVGC
004700                                                                  UWGSKVGC
004800     END-IF                                                       UWGSKVGC
004900                                                                  UWGSKVGC
005000**** ************************************************************ UWGSKVGC
005100****                == ENDE COPY UWGSKVGC ==                      UWGSKVGC
005200**** ************************************************************ UWGSKVGC
