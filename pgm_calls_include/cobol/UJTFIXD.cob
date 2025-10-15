000100*----------------------------------------------------------------*UJTFIXD 
000200     INITIALIZE  JTFIXD                                           UJTFIXD 
000200                                                                  UJTFIXD 
000300     SET   PROGNAME-NAME           TO  TRUE                       UJTFIXD 
000400     SET   ENV-CICS                TO  TRUE                       UJTFIXD 
000200                                                                  UJTFIXD 
000500     MOVE  FUNCTION WHEN-COMPILED  TO  FUNC-WHEN-COMPILED         UJTFIXD 
000600     MOVE  '/'                     TO  INT1 OF FORMATTIME         UJTFIXD 
000700     MOVE  '.'                     TO  INT1 OF HF-TTMMJHJJ-I      UJTFIXD 
000800     MOVE  '.'                     TO  INT2 OF HF-TTMMJHJJ-I      UJTFIXD 
000900     MOVE  ':'                     TO  INT1 OF HF-HHMMSS-I        UJTFIXD 
001000     MOVE  ':'                     TO  INT2 OF HF-HHMMSS-I        UJTFIXD 
001100     MOVE  '-'                     TO  I1   OF HF-TS-DATUM        UJTFIXD 
001200     MOVE  '-'                     TO  I2   OF HF-TS-DATUM        UJTFIXD 
001300     MOVE  '-'                     TO  I3   OF HF-TIMESTAMP       UJTFIXD 
001400     MOVE  '.'                     TO  I4   OF HF-TS-ZEIT         UJTFIXD 
001500     MOVE  '.'                     TO  I5   OF HF-TS-ZEIT         UJTFIXD 
001600     MOVE  '.'                     TO  I6   OF HF-TS-ZEIT         UJTFIXD 
001700     MOVE  'ENV=BATCH'             TO  KCENV-BATCH                UJTFIXD 
001800     MOVE  LOW-VALUE               TO  KX00                       UJTFIXD 
001900     MOVE  -1                      TO  KXFF                       UJTFIXD 
002200     MOVE  'abcdefghijklmnopqrstuvwxyzäöü'                        UJTFIXD 
002300                                   TO  KCTAB-KL                   UJTFIXD 
002400     MOVE  LOW-VALUE               TO  KCTAB-KL(30:1)             UJTFIXD 
002410     MOVE  'ABCDEFGHIJKLMNOPQRSTUVWXYZÄÖÜ '                       UJTFIXD 
002420                                   TO  KCTAB-GR                   UJTFIXD 
002500     MOVE  'Hilfstexte derzeit nicht verfügbar'                   UJTFIXD 
002600                                   TO  KCPF-HILFE                 UJTFIXD 
002700     MOVE  'Diese Funktionstaste ist nicht belegt'                UJTFIXD 
002800                                   TO  KCPFPA                     UJTFIXD 
002900     MOVE  'Letzte Seite - Vorblättern nicht möglich'             UJTFIXD 
003000                                   TO  KCPFPA-V                   UJTFIXD 
003100     MOVE  'Erste Seite - Zurückblättern nicht möglich'           UJTFIXD 
003200                                   TO  KCPFPA-Z                   UJTFIXD 
003300*----------------------------------------------------------------*UJTFIXD 
