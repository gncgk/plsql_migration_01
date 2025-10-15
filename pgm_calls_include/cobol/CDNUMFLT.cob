000001******************************************************************CDNUMFLT
000002* LÄNGE=157                                                      *CDNUMFLT
000003*                   C O P Y   C D N U M F L T                    *CDNUMFLT
000004*                                                                *CDNUMFLT
000005*                NUMMERISCHES FILTERN VON FELDERN                *CDNUMFLT
000006*                                                                *CDNUMFLT
000007******************************************************************CDNUMFLT
000008* R. ZEMLICZKA / 16.02.2000 / DMUT: UTILITIES                    *CDNUMFLT
000009*----------------------------------------------------------------*CDNUMFLT
000010*                                                                *CDNUMFLT
000011*                       *  PARAMETERLEISTE DCNUMFLT              *CDNUMFLT
000012     10  DNUMFLT.                                                 **000001
000013*                                                                *CDNUMFLT
000014*                                                                *CDNUMFLT
000015*                                                                *CDNUMFLT
000016*----------------------  ÜBERGABEBEREICH  -----------------------*CDNUMFLT
000017*                                                                *CDNUMFLT
000018*                                                                *CDNUMFLT
000019*                       *  ÜBERGABEFELDER                        *CDNUMFLT
000020       15  NUM-UEB.                                               **000001
000021*                       *    FILTERFELD                          *CDNUMFLT
000022         20  NUM-UEB-FELD        PIC  X(035).                     **000001
000023*                                                                *CDNUMFLT
000024*                       *    GÜLTIGE TRENNZEICHEN                *CDNUMFLT
000025         20  NUM-UEB-GTZ.                                         **000036
000026*                                                                *CDNUMFLT
000027*                       *      BLANK                             *CDNUMFLT
000028*                       *        "B" - BLANK                     *CDNUMFLT
000029           25  FILLER            PIC  X(001).                     **000036
000030             88  NUM-UEB-GTZ-BLANK                                CDNUMFLT
000031                                 VALUE  'B'.                      CDNUMFLT
000032*                                                                *CDNUMFLT
000033*                       *      HEX NULL                          *CDNUMFLT
000034*                       *        "L" - LOW-VALUE                 *CDNUMFLT
000035           25  FILLER            PIC  X(001).                     **000037
000036             88  NUM-UEB-GTZ-X00 VALUE  'L'.                      CDNUMFLT
000037*                                                                *CDNUMFLT
000038*                       *      KOMMA                             *CDNUMFLT
000039*                       *        "," - KOMMA                     *CDNUMFLT
000040           25  FILLER            PIC  X(001).                     **000038
000041             88  NUM-UEB-GTZ-KOMMA                                CDNUMFLT
000042                                 VALUE  ','.                      CDNUMFLT
000043*                                                                *CDNUMFLT
000044*                       *      PUNKT                             *CDNUMFLT
000045*                       *        "." - PUNKT                     *CDNUMFLT
000046           25  FILLER            PIC  X(001).                     **000039
000047             88  NUM-UEB-GTZ-PUNKT                                CDNUMFLT
000048                                 VALUE  '.'.                      CDNUMFLT
000049*                                                                *CDNUMFLT
000050*                       *      WEITERE TRENNZEICHEN              *CDNUMFLT
000051           25  NUM-UEB-GTZ-REST  PIC  X(006).                     **000040
000052*                                                                *CDNUMFLT
000053*                                                                *CDNUMFLT
000054*----------------------  EMPFANGSBEREICH  -----------------------*CDNUMFLT
000055*                                                                *CDNUMFLT
000056*                                                                *CDNUMFLT
000057*                       *  EMPFANGSFELDER                        *CDNUMFLT
000058       15  NUM-EMPF.                                              **000046
000059*                                                                *CDNUMFLT
000060*                       *    RETURNCODE                          *CDNUMFLT
000061*                       *      "0" - OKAY                        *CDNUMFLT
000062*                       *      "8" - FEHLER (SIEHE WEITERE       *CDNUMFLT
000063*                       *      RETURNCODES)                      *CDNUMFLT
000064*                       *      "9" - FEHLER                      *CDNUMFLT
000065         20  NUM-EMPF-RC         PIC  X(001).                     **000046
000066           88  NUM-EMPF-RC-OK    VALUE  '0'.                      CDNUMFLT
000067           88  NUM-EMPF-RC-FEHLER                                 CDNUMFLT
000068                                 VALUE  '8'.                      CDNUMFLT
000069           88  NUM-EMPF-RC-ABEND VALUE  '9'.                      CDNUMFLT
000070*                                                                *CDNUMFLT
000071*                       *    RETURNCODE TRENNZEICHEN             *CDNUMFLT
000072*                       *      "0" - OKAY                        *CDNUMFLT
000073*                       *      "9" - FEHLER                      *CDNUMFLT
000074         20  NUM-EMPF-RC-TRZ     PIC  X(001).                     **000047
000075           88  NUM-EMPF-RC-TRZ-OK                                 CDNUMFLT
000076                                 VALUE  '0'.                      CDNUMFLT
000077           88  NUM-EMPF-RC-TRZ-ERR                                CDNUMFLT
000078                                 VALUE  '9'.                      CDNUMFLT
000079*                                                                *CDNUMFLT
000080*                       *    RETURNCODE GEFILTERTE ZAHL          *CDNUMFLT
000081*                       *      "0" - OKAY                        *CDNUMFLT
000082*                       *      "9" - FEHLER                      *CDNUMFLT
000083         20  NUM-EMPF-RC-ZAHL    PIC  X(001).                     **000048
000084           88  NUM-EMPF-RC-ZAHL-OK                                CDNUMFLT
000085                                 VALUE  '0'.                      CDNUMFLT
000086           88  NUM-EMPF-RC-ZAHL-ERR                               CDNUMFLT
000087                                 VALUE  '9'.                      CDNUMFLT
000088*                                                                *CDNUMFLT
000089*                       *    FEHLERTEXT                          *CDNUMFLT
000090         20  NUM-EMPF-FTXT       PIC  X(079).                     **000049
000091*                       *    GEFILTERTE ZAHL GEZONT              *CDNUMFLT
000092         20  NUM-EMPF-ZAHL-N     PIC  9(018).                     **000128
000093*                       *    GEFILTERTE ZAHL GEPACKT             *CDNUMFLT
000094         20  NUM-EMPF-ZAHL-P     PIC S9(018)V     PACKED-DECIMAL. **000146
000095*                       *    ANZAHL NACHKOMMA-STELLEN            *CDNUMFLT
000096         20  NUM-EMPF-ZAHL-ANZKOM                                 **000156
000097                                 PIC S9(003)V     PACKED-DECIMAL. CDNUMFLT
000098*                                                                *CDNUMFLT
000100******************************************************************CDNUMFLT
