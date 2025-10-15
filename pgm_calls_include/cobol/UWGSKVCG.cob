000100**** ************************************************************ UWGSKVCG
000200****                                                              UWGSKVCG
000300****                C O P Y   U W G S K V C G                     UWGSKVCG
000400****                                                              UWGSKVCG
000500****                                                              UWGSKVCG
000600****                 FÜR BENUTZUNG WCGSKV00                       UWGSKVCG
000700****                 ----------------------                       UWGSKVCG
000800****                                                              UWGSKVCG
000900****      HINAUS-TEIL: BEFÜLLEN COPY-STRUKTUR FÜR COPY2GEOS       UWGSKVCG
001000**** ************************************************************ UWGSKVCG
001100                                                                  UWGSKVCG
001200**** ** BEGINN DER COPY-DATEN:                                    UWGSKVCG
001300     COMPUTE    SKV-POS = 4  * (SKV-PTR-ANZ + 1) + 1              UWGSKVCG
001400                                                                  UWGSKVCG
001500**** ** CHECK LÄNGE:                                              UWGSKVCG
001600     IF        (SKV-POS + 4) + (SKV-LEN + LENGTH OF :STRUKT:)     UWGSKVCG
001700             >  LENGTH OF SKV-STR                                 UWGSKVCG
001800     THEN                                                         UWGSKVCG
001900       SET      KV00-CG-ERR               TO  TRUE                UWGSKVCG
002000     ELSE                                                         UWGSKVCG
002100       SET      KV00-CG-OKAY              TO  TRUE                UWGSKVCG
002200     END-IF                                                       UWGSKVCG
002300                                                                  UWGSKVCG
002400     IF         KV00-CG-OKAY                                      UWGSKVCG
002500     THEN                                                         UWGSKVCG
002600**** ** PLATZ FÜR NEUE DATEN FREIMACHEN, FALLS SCHON DATEN VORH.  UWGSKVCG
002700       IF       SKV-PTR-ANZ > ZERO                                UWGSKVCG
002800       THEN                                                       UWGSKVCG
002900         MOVE   SKV-STR (SKV-POS     : SKV-LEN)                   UWGSKVCG
003000         TO     SKV-STR1(1           : SKV-LEN)                   UWGSKVCG
003100                                                                  UWGSKVCG
003110         MOVE   SKV-STR1(1           : SKV-LEN)                   UWGSKVCG
003120         TO     SKV-STR (SKV-POS + 4 : SKV-LEN)                   UWGSKVCG
003130                                                                  UWGSKVCG
003131**** ** INHALT DES POINTER-ARRAYS KORRIGIEREN:                    UWGSKVCG
003140         PERFORM  WITH  TEST  BEFORE                              UWGSKVCG
003150         VARYING  SKV-I FROM  1 BY 1                              UWGSKVCG
003160         UNTIL    SKV-I > SKV-PTR-ANZ                             UWGSKVCG
003170           SET    ADDRESS OF SKV-PTR-12   TO  SKV-PTR (SKV-I)     UWGSKVCG
003180           SET    SKV-PTR (SKV-I)         TO  ADDRESS OF          UWGSKVCG
003181                                                      SKV-PTR-2   UWGSKVCG
003182         END-PERFORM                                              UWGSKVCG
003206                                                                  UWGSKVCG
003207**** ** ABSCHLIESSENDEN NULL-POINTER WEITERSCHIEBEN:              UWGSKVCG
003210         SET    SKV-PTR (SKV-PTR-ANZ + 2) TO  NULL                UWGSKVCG
003300       END-IF                                                     UWGSKVCG
003400                                                                  UWGSKVCG
003500**** ** NÄCHSTE DATEN EINFÜGEN:                                   UWGSKVCG
003600       ADD      1                         TO  SKV-PTR-ANZ         UWGSKVCG
003700       ADD      4                         TO  SKV-POS             UWGSKVCG
003800                                                                  UWGSKVCG
003900**** ** DATEN:                                                    UWGSKVCG
004000       MOVE     :STRUKT:                                          UWGSKVCG
004100       TO       SKV-STR(SKV-POS + SKV-LEN : LENGTH OF :STRUKT:)   UWGSKVCG
004200                                                                  UWGSKVCG
004300**** ** POINTER (ANFANGSADRESSE DER DATEN):                       UWGSKVCG
004400       CALL    'DCPTRTAB'                                         UWGSKVCG
004500       USING    SKV-PTR(SKV-PTR-ANZ), SKV-STR(SKV-POS + SKV-LEN:) UWGSKVCG
004600                                                                  UWGSKVCG
004601**** ** TECHNISCHE KORREKTUR +/-  (ADRESSE BLEIBT GLEICH)         UWGSKVCG
004610       SET      ADDRESS OF SKV-PTR-12 TO  SKV-PTR(SKV-PTR-ANZ)    UWGSKVCG
004620       SET      SKV-PTR(SKV-PTR-ANZ)  TO  ADDRESS OF SKV-PTR-1    UWGSKVCG
004630                                                                  UWGSKVCG
004700       ADD      LENGTH OF :STRUKT:        TO  SKV-LEN             UWGSKVCG
004800                                                                  UWGSKVCG
004900**** ** PARAMETERLEISTE WCGSKV00:                                 UWGSKVCG
005000       CALL    'DCPTRTAB'                                         UWGSKVCG
005100       USING    KV00-COPY-PTR, SKV-STR                            UWGSKVCG
005200                                                                  UWGSKVCG
005210**** ** TECHNISCHE KORREKTUR +/-  (ADRESSE BLEIBT GLEICH)         UWGSKVCG
005220       SET      ADDRESS OF SKV-PTR-12 TO  KV00-COPY-PTR           UWGSKVCG
005230       SET      KV00-COPY-PTR         TO  ADDRESS OF SKV-PTR-1    UWGSKVCG
005240                                                                  UWGSKVCG
005300       COMPUTE  KV00-COPY-LEN = (SKV-POS - 1) + SKV-LEN           UWGSKVCG
005400                                                                  UWGSKVCG
005500     END-IF                                                       UWGSKVCG
005600                                                                  UWGSKVCG
005700**** ************************************************************ UWGSKVCG
005800****                == ENDE COPY UWGSKVCG ==                      UWGSKVCG
005900**** ************************************************************ UWGSKVCG
