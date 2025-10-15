      *                                                                         
      ***      E  R  K  E  N  N  U  N  G  S  T  E  I  L                         
      *                                                                         
      *    SKIP3                                                                
       IDENTIFICATION DIVISION.                                                 
       PROGRAM-ID.                     WJZAP605.                                
           SKIP3                                                                
      *                                                                         
      *    ERSTELLT VON:     HEß                                                
      *    ERSTELLT AM :     12.12.2013                                         
      *                                                                         
      *    BESCHREIBUNG:     ZABIL P6 TEIL 2                                    
      *                                                                         
      ******************************************************************        
      *                     MODIFICATIONS LOG                          *        
      ******************************************************************        
      * CODE        AUTHOR       DATE                                  *        
      * ----------  -----------  ----------  ------------------------- *        
      * xxxxxxxxxx  xxxxxxxx     00.00.0000  BEGIN       Rxx.x         *        
      *   DESCRIPTION:                                                 *        
      * xxxxxxxxxx  xxxxxxx      00.00.0000  END                       *        
      * - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - -*        
      ******************************************************************        
      *                                                                         
      *                                                                         
           SKIP3                                                                
       TITLE 'ZABIL P6 TEIL 2                                         '         
           SKIP3                                                                
      *                                                                         
      ***      M  A  S  C  H  I  N  E  N  T  E  I  L                            
      *                                                                         
           SKIP3                                                                
       ENVIRONMENT DIVISION.                                                    
           SKIP3                                                                
      *                                                                         
      ***      H A R D W A R E  -  B E S C H R E I B U N G                      
      *                                                                         
           SKIP3                                                                
       CONFIGURATION SECTION.                                                   
           SKIP3                                                                
       SOURCE-COMPUTER.                                                         
           IBM-370                                                              
           .                                                                    
       OBJECT-COMPUTER.                                                         
           IBM-370                                                              
           .                                                                    
       SPECIAL-NAMES.                                                           
           CONSOLE           IS   CONSOLE                                       
           DECIMAL-POINT     IS   COMMA                                         
           .                                                                    
           EJECT                                                                
      *                                                                         
      ***      D  A  T  E  N  T  E  I  L                                        
      *                                                                         
           SKIP3                                                                
       DATA DIVISION.                                                           
           SKIP3                                                                
      *                                                                         
      ***      D A T E N  -  B E S C H R E I B U N G                            
      *                                                                         
           SKIP3                                                                
       WORKING-STORAGE SECTION.                                                 
           SKIP3                                                                
      *                                                                         
      ***      ALLGEMEINE FELDER                                                
      *                                                                         
           SKIP2                                                                
       01  CJTFIXD.                                                             
                                                                                
           COPY  CJTFIXD  REPLACING  'PROGNAME' BY 'WJZAP605'.                  
           EJECT                                                                
      *                                                                         
      ***      PARAMETERLEISTE DCDATI00  -  DATUMS-ERMITTLUNG                   
      *                                                                         
           SKIP2                                                                
       01  CDDATI00.                                                            
                                                                                
           COPY  CDDATI00.                                                      
           EJECT                                                                
      *                                                                         
      ***      HILFSFELDER UND KONSTANTE.                                       
      *                                                                         
           SKIP2                                                                
       01  HILF-UND-KONST.                                                      
                                                                                
      *                       *  DD-NAME AUSGABEBESTAND                         
           05  HF-DDN                  PIC  X(005).                             
                                                                                
      *                       *  E01-KEY FÜR GRUPPENWECHSEL                     
           05  E01-KEY-ALT             PIC  X(019).                             
                                                                                
      *                       *  SUMME DEPOTWERTE                               
           05  SUMME-DEPOTWERT         PIC  9(016)V9(2).                        
                                                                                
      *                       *  HILFSFELDER ZUR STRING-BEARBEITUNG             
           05  HF-01                   PIC  X(080).                             
           05  HF-02                   PIC  X(040)      JUST RIGHT.             
                                                                                
      *                       *  RECHENFELDER                                   
           05  RF-01                   PIC S9(015)V9(2) PACKED-DECIMAL.         
           05  RF-02                   PIC  ZZZZZZ.ZZZ.ZZ9,99.                  
                                                                                
           SKIP3                                                                
           SKIP3                                                                
                                                                                
      *                       *  KONSTANTE                                      
           05  KC-UEBERSCHRIFT.                                                 
            10 FILLER                  PIC  X(043)                              
               VALUE 'IDENTNUMMER;FIRMENBUCHNUMMER;DEPONENTENGR.;'.             
            10 FILLER                  PIC  X(035)                              
               VALUE 'KUNDENNUMMERN;DEPOTNUMMERN;KURSWERT'.                     
                                                                                
           SKIP2                                                                
       01  T01-ANZ                    PIC  9(004).                              
       01  TABELLE.                                                             
           05  T01-ZEILE    OCCURS 0 TO 2000 TIMES                              
                            DEPENDING ON T01-ANZ.                               
            10 T01-MAND-ID            PIC  X(008).                              
            10 T01-DEPOT-ID           PIC  X(016).                              
            10 FILLER                 PIC  X(001).                              
            10 T01-DEPOTGRUPPE        PIC  X(004).                              
            10 FILLER                 PIC  X(001).                              
            10 T01-MAND-KEY           PIC  X(001).                              
            10 T01-IDENTIFIKATION     PIC  X(013).                              
            10 T01-DNR                PIC  9(011).                              
            10 FILLER                 PIC  X(001).                              
            10 T01-DEPOTART           PIC  X(004).                              
            10 FILLER                 PIC  X(001).                              
            10 T01-IDENT              PIC  X(009).                              
            10 T01-REG-NR             PIC  X(012).                              
            10 T01-KNR                PIC  X(012).                              
            10 T01-DEPOTWERT          PIC  9(016)V9(2).                         
                                                                                
           EJECT                                                                
      *                                                                         
      ***      D A T E I  -  V E R A R B E I T U N G                            
      *                                                                         
           SKIP3                                                                
      *                                                                         
      ***      PARAMETERLEISTE DCFILE00  -  DATEI-ZUGRIFFE                      
      *                                                                         
           SKIP2                                                                
       01  CDFILE00.                                                            
                                                                                
           COPY  CDFILE00.                                                      
           EJECT                                                                
      *                                                                         
      ***      VERARBEITUNGS-TABELLE DCFILE00  -  DATEI-ZUGRIFFE                
      *                                                                         
           SKIP2                                                                
       01  TAB-FILE-D.                                                          
                                                                                
           05  PIC  X(021)             VALUE  'EIN01   ,11, ,000,000'.          
           05  PIC  X(021)             VALUE  'AUS01   ,31, ,000,000'.          
           05  PIC  X(021)             VALUE  'AUS02   ,31, ,000,000'.          
           05  PIC  X(021)             VALUE  'AUS03   ,31, ,000,000'.          
           05  PIC  X(021)             VALUE  'AUS04   ,31, ,000,000'.          
           SKIP2                                                                
           SKIP2                                                                
       01  TAB-FILE-H.                                                          
                                                                                
           05  TAB-FILE-MAX            PIC  9(008)      BINARY                  
                                                        VALUE  ZERO.            
           EJECT                                                                
      *                                                                         
      ***      STATUS-CODES FÜR PRÜFEN DATEI-ZUGRIFFE                           
      *                                                                         
           SKIP2                                                                
       01  STATUS-CODES.                                                        
           SKIP2                                                                
           05  EIN01-STATUS            PIC  X(001)      VALUE '0'.              
             88  EIN01-OKAY            VALUE  '0'.                              
             88  EIN01-EOF             VALUE  '1'.                              
             88  EIN01-NOT             VALUE  '2'.                              
             88  EIN01-DUP             VALUE  '3'.                              
             88  EIN01-NOK             VALUE  '1' THRU '9'.                     
           SKIP2                                                                
           EJECT                                                                
      *                                                                         
      ***      S T R U K T U R  -  B E S C H R E I B U N G                      
      *                                                                         
           SKIP3                                                                
      *                                                                         
      ***      EIN01  -  ZWISCHENBESTAND AUS WJZAP600                           
      *                                                                         
           SKIP2                                                                
       01  EBER01.                                                              
           05  E01-MAND-ID            PIC  X(008).                              
           05  E01-DEPOT-ID           PIC  X(016).                              
           05  FILLER                 PIC  X(001).                              
           05  E01-KEY.                                                         
            10 E01-DEPOTGRUPPE        PIC  X(004).                              
            10 FILLER                 PIC  X(001).                              
            10 E01-MAND-KEY           PIC  X(001).                              
            10 E01-IDENTIFIKATION     PIC  X(013).                              
           05  E01-DNR                PIC  9(011).                              
           05  FILLER                 PIC  X(001).                              
           05  E01-DEPOTART           PIC  X(004).                              
           05  FILLER                 PIC  X(001).                              
           05  E01-IDENT              PIC  X(009).                              
           05  E01-REG-NR             PIC  X(012).                              
           05  E01-KNR                PIC  X(012).                              
           05  E01-DEPOTWERT          PIC  9(016)V9(2).                         
                                                                                
           EJECT                                                                
      *                                                                         
      ***      AUS01/AUS02 - P1-MELDUNG                                         
      *                                                                         
           SKIP2                                                                
       01  ABER0102.                                                            
           05  FILLER                  PIC  X(005)                              
                                       VALUE 'E P6 '.                           
           05  A01-KENNUNG             PIC  X(007).                             
           05  FILLER                  PIC  X(001)  VALUE SPACE.                
           05  A01-WERT                PIC  X(057).                             
           05  A01-GRUPPE              PIC  X(012).                             
           EJECT                                                                
      *                                                                         
      ***      AUS03/AUS04 - PROTOKOLL                                          
      *                                                                         
           SKIP2                                                                
       01  ABER0304-INIT               PIC  X(079).                             
       01  ABER0304.                                                            
           05  A03-IDENT-NR            PIC  X(012).                             
           05  FILLER                  PIC  X(001).                             
           05  A03-REG-NR              PIC  X(012).                             
           05  FILLER                  PIC  X(001).                             
           05  A03-DEPOTGRUPPE         PIC  X(003).                             
           05  FILLER                  PIC  X(001).                             
           05  A03-KNR                 PIC  X(012).                             
           05  FILLER                  PIC  X(001).                             
           05  A03-DNR                 PIC  9(011).                             
           05  FILLER                  REDEFINES A03-DNR.                       
            10 A03-SUMME               PIC  X(011).                             
           05  FILLER                  PIC  X(001).                             
           05  A03-DEPOTWERT           PIC  Z.ZZZ.ZZZ.ZZZ.ZZZ.ZZ9,99.           
           EJECT                                                                
      *                                                                         
      ***      E X T E R N E   D A T E N                                        
      *                                                                         
           SKIP3                                                                
       LINKAGE SECTION.                                                         
           SKIP3                                                                
           EJECT                                                                
      *                                                                         
      ***      D C F I L E 0 0  -  B E S C H R E I B U N G                      
      *                                                                         
           SKIP2                                                                
       01  TAB-FILE-S.                                                          
                                                                                
           05  TAB-FILE                OCCURS           1 TO 50                 
                                       DEPENDING ON     TAB-FILE-MAX            
                                       INDEXED BY       TFI-I.                  
             10  TFI-DDN               PIC  X(008).                             
             10  FILLER                PIC  X(001).                             
             10  TFI-FUNK              PIC  X(001).                             
             10  TFI-SUBF              PIC  X(001).                             
             10  FILLER                PIC  X(001).                             
             10  TFI-SUBFO             PIC  X(001).                             
             10  FILLER                PIC  X(001).                             
             10  TFI-KEYP              PIC  9(003).                             
             10  FILLER                PIC  X(001).                             
             10  TFI-KEYL              PIC  9(003).                             
           EJECT                                                                
      *                                                                         
      ***      P  R  O  Z  E  D  U  R  T  E  I  L                               
      *                                                                         
           SKIP3                                                                
       PROCEDURE DIVISION                                                       
           .                                                                    
           SKIP3                                                                
           EJECT                                                                
      *                                                                         
      ***      H A U P T P R O G R A M M                                        
      *                                                                         
           SKIP3                                                                
       HAUPTPROGRAMM                                                            
           SECTION.                                                             
                                                                                
           PERFORM  VORLAUF                                                     
                                                                                
                                                                                
           PERFORM      READNEXT-EIN01                                          
           IF           EIN01-OKAY                                              
           THEN                                                                 
             MOVE       E01-KEY           TO     E01-KEY-ALT                    
           END-IF                                                               
                                                                                
           PERFORM      WITH TEST         BEFORE                                
           UNTIL        EIN01-NOK                                               
                                                                                
             IF         E01-KEY           NOT =  E01-KEY-ALT                    
             THEN                                                               
               PERFORM  AUSGEBEN                                                
               PERFORM  GRUWE                                                   
             END-IF                                                             
                                                                                
             PERFORM    BEFUELLEN-TABELLE                                       
                                                                                
             PERFORM    READNEXT-EIN01                                          
                                                                                
           END-PERFORM                                                          
                                                                                
           IF           T01-ANZ           NOT =  ZERO                           
           THEN                                                                 
             PERFORM    AUSGEBEN                                                
           END-IF                                                               
                                                                                
                                                                                
           PERFORM  SCHLUSSROUTINE                                              
           MOVE     ZEROES                TO     RETURN-CODE                    
           STOP     RUN.                                                        
           EJECT                                                                
      *                                                                         
      ***      U N T E R P R O G R A M M E                                      
      *                                                                         
           SKIP3                                                                
      *                                                                         
      ***      V O R L A U F                                                    
      *                                                                         
           SKIP3                                                                
       VORLAUF                                                                  
           SECTION.                                                             
                                                                                
           PERFORM    FIXDATEN-INITIALISIEREN                                   
           SET        ENV-BATCH           TO     TRUE                           
                                                                                
           MOVE      'DCDATI00'           TO     PROGRAMM                       
           CALL       PROGRAMM            USING  CDDATI00                       
                                                                                
           PERFORM    OPEN-DCFILE00                                             
                                                                                
           INITIALIZE EBER01                                                    
                                                                                
           MOVE ALL  ';'                  TO     ABER0304                       
           INITIALIZE ABER0304                                                  
           MOVE       ABER0304            TO     ABER0304-INIT                  
                                                                                
           MOVE       SPACES              TO     E01-KEY-ALT                    
                                                                                
           MOVE       ZERO                TO     T01-ANZ                        
                                                 SUMME-DEPOTWERT                
                                                                                
           MOVE       KC-UEBERSCHRIFT     TO     ABER0304                       
           MOVE      'AUS03'              TO     HF-DDN                         
           PERFORM    WRITE-AUS0304                                             
           MOVE      'AUS04'              TO     HF-DDN                         
           PERFORM    WRITE-AUS0304                                             
           MOVE       ABER0304-INIT       TO     ABER0304                       
                                                                                
           .                                                                    
                                                                                
       VORLAUF-END.                                                             
           EXIT.                                                                
           EJECT                                                                
      *                                                                         
      ***      B E F Ü L L E N   T A B E L L E                                  
      *                                                                         
           SKIP3                                                                
       BEFUELLEN-TABELLE                                                        
           SECTION.                                                             
                                                                                
           ADD            1               TO     T01-ANZ                        
                                                                                
           MOVE           EBER01          TO     T01-ZEILE(T01-ANZ)             
                                                                                
           ADD            E01-DEPOTWERT   TO     SUMME-DEPOTWERT                
                                                                                
           .                                                                    
                                                                                
       BEFUELLEN-TABELLE-END.                                                   
           EXIT.                                                                
           EJECT                                                                
      *                                                                         
      ***      A U S G E B E N                                                  
      *                                                                         
           SKIP3                                                                
       AUSGEBEN                                                                 
           SECTION.                                                             
                                                                                
           PERFORM    AUSGEBEN-KONTROLLE                                        
                                                                                
           PERFORM    AUSGEBEN-P6                                               
                                                                                
           .                                                                    
                                                                                
       AUSGEBEN-END.                                                            
           EXIT.                                                                
           EJECT                                                                
      *                                                                         
      ***      A U S G E B E N   K O N T R O L L F I L E                        
      *                                                                         
           SKIP3                                                                
       AUSGEBEN-KONTROLLE                                                       
           SECTION.                                                             
                                                                                
           IF   SUMME-DEPOTWERT             >      10000000                     
           THEN                                                                 
             PERFORM    WITH TEST BEFORE                                        
             VARYING    I FROM 1 BY 1                                           
             UNTIL      I                   >      T01-ANZ                      
                                                                                
               MOVE     T01-IDENT(I)        TO     A03-IDENT-NR                 
               MOVE     T01-REG-NR(I)       TO     A03-REG-NR                   
               MOVE     T01-DEPOTGRUPPE(I)  TO     A03-DEPOTGRUPPE              
               MOVE     T01-KNR(I)          TO     A03-KNR                      
               MOVE     T01-DNR(I)          TO     A03-DNR                      
               MOVE     T01-DEPOTWERT(I)    TO     A03-DEPOTWERT                
                                                                                
               IF       T01-MAND-KEY(I)     =     '1'                           
               THEN                                                             
                 MOVE  'AUS03'              TO     HF-DDN                       
               ELSE                                                             
                 MOVE  'AUS04'              TO     HF-DDN                       
               END-IF                                                           
                                                                                
               PERFORM  WRITE-AUS0304                                           
                                                                                
             END-PERFORM                                                        
                                                                                
             MOVE       ABER0304-INIT       TO     ABER0304                     
             MOVE      'SUMME:'             TO     A03-SUMME                    
             MOVE       SUMME-DEPOTWERT     TO     A03-DEPOTWERT                
             PERFORM    WRITE-AUS0304                                           
             MOVE       SPACES              TO     ABER0304                     
             PERFORM    WRITE-AUS0304                                           
           END-IF                                                               
                                                                                
           .                                                                    
                                                                                
       AUSGEBEN-KONTROLLE-END.                                                  
           EXIT.                                                                
           EJECT                                                                
      *                                                                         
      ***      A U S G E B E N   P 6 - M E L D U N G                            
      *                                                                         
           SKIP3                                                                
       AUSGEBEN-P6                                                              
           SECTION.                                                             
                                                                                
           IF            SUMME-DEPOTWERT          >      10000000               
           THEN                                                                 
                                                                                
             INITIALIZE  ABER0102                                               
                                                                                
             EVALUATE    TRUE                                                   
               WHEN      T01-IDENT(T01-ANZ)       NOT =  SPACES                 
                 MOVE   'WPP6WP1'                 TO     A01-KENNUNG            
                 MOVE    T01-IDENT(T01-ANZ)       TO     A01-WERT               
                                                         A01-GRUPPE             
                                                                                
               WHEN      T01-REG-NR(T01-ANZ)      NOT =  SPACES                 
                 MOVE   'WPP6WP2'                 TO     A01-KENNUNG            
                 MOVE    T01-REG-NR(T01-ANZ)      TO     A01-WERT               
                                                         A01-GRUPPE             
                                                                                
               WHEN      OTHER                                                  
                 MOVE   'WPP6WP3'                 TO     A01-KENNUNG            
                 MOVE    T01-KNR(T01-ANZ)         TO     A01-WERT               
             END-EVALUATE                                                       
                                                                                
             IF          T01-MAND-KEY(T01-ANZ)    =     '1'                     
             THEN                                                               
               MOVE     'AUS01'                   TO     HF-DDN                 
             ELSE                                                               
               MOVE     'AUS02'                   TO     HF-DDN                 
             END-IF                                                             
                                                                                
             PERFORM     WRITE-AUS0102                                          
                                                                                
             MOVE       'WPP6WP4'                 TO     A01-KENNUNG            
             MOVE        T01-DEPOTGRUPPE(T01-ANZ) TO     A01-WERT               
                                                                                
             PERFORM     WRITE-AUS0102                                          
           END-IF                                                               
                                                                                
           .                                                                    
                                                                                
       AUSGEBEN-P6-END.                                                         
           EXIT.                                                                
           EJECT                                                                
      *                                                                         
      ***      G R U P P E N W E C H S E L                                      
      *                                                                         
           SKIP3                                                                
       GRUWE                                                                    
           SECTION.                                                             
                                                                                
           MOVE           ZERO            TO     T01-ANZ                        
           MOVE           E01-KEY         TO     E01-KEY-ALT                    
           MOVE           ZERO            TO     SUMME-DEPOTWERT                
           MOVE           ABER0304-INIT   TO     ABER0304                       
                                                                                
           .                                                                    
                                                                                
       GRUWE-END.                                                               
           EXIT.                                                                
           EJECT                                                                
      *                                                                         
      ***      S C H L U S S R O U T I N E                                      
      *                                                                         
           SKIP3                                                                
       SCHLUSSROUTINE                                                           
           SECTION.                                                             
                                                                                
           PERFORM     CLOSE-DCFILE00                                           
                                                                                
           .                                                                    
                                                                                
       SCHLUSSROUTINE-END.                                                      
           EXIT.                                                                
           EJECT                                                                
      *                                                                         
      ***      S T A N D A R D R O U T I N E N                                  
      *                                                                         
           SKIP3                                                                
      *---------------------------------------------------------------*         
      *    *** ACHTUNG ***                                            *         
      *    AB DIESEM ZEITPUNKT SIND NUR MEHR STANDARD-ROUTINEN ZU     *         
      *    KODIEREN, DIE   K E I N E   APPLIKATIONSSPEZIFISCHE        *         
      *    LOGIK ENTHALTEN DÜRFEN.                                    *         
      *---------------------------------------------------------------*         
           SKIP3                                                                
      *                                                                         
      ***      FIXDATEN INITIALISIEREN                                          
      *                                                                         
           SKIP2                                                                
       FIXDATEN-INITIALISIEREN                                                  
           SECTION.                                                             
                                                                                
           COPY      UJTFIXD.                                                   
           .                                                                    
                                                                                
       END-SECTION.                                                             
           EXIT.                                                                
           EJECT                                                                
      *                                                                         
      ***      LESEN SCHV-STATISTIK-AUSWERTUNGSDATEI                            
      *                                                                         
           SKIP2                                                                
       READNEXT-EIN01                                                           
           SECTION.                                                             
                                                                                
           INITIALIZE CDFILE00                                                  
           SET        FI00F-READ          TO     TRUE                           
           SET        FI00SF-SEQ          TO     TRUE                           
           MOVE      'EIN01'              TO     FI00U-DDNAME                   
                                                                                
           MOVE      'DCFILE00'           TO     PROGRAMM                       
           CALL       PROGRAMM            USING  CDFILE00,                      
                                                 EBER01                         
                                                                                
           MOVE       FI00RC              TO     EIN01-STATUS                   
                                                                                
           IF         FI00RC-ABEND                                              
           THEN                                                                 
             PERFORM  PROGRAMM-ABBRUCH                                          
           END-IF                                                               
                                                                                
           .                                                                    
                                                                                
       END-SECTION.                                                             
           EXIT.                                                                
           EJECT                                                                
      *                                                                         
      ***      SCHREIBEN AUS01 / AUS02                                          
      *                                                                         
           SKIP2                                                                
       WRITE-AUS0102                                                            
           SECTION.                                                             
                                                                                
           INITIALIZE CDFILE00                                                  
           SET        FI00F-WRITE         TO     TRUE                           
           SET        FI00SF-SEQ          TO     TRUE                           
           MOVE       HF-DDN              TO     FI00U-DDNAME                   
                                                                                
           MOVE      'DCFILE00'           TO     PROGRAMM                       
           CALL       PROGRAMM            USING  CDFILE00,                      
                                                 ABER0102                       
                                                                                
           IF         FI00RC-ABEND                                              
           THEN                                                                 
             PERFORM  PROGRAMM-ABBRUCH                                          
           END-IF                                                               
                                                                                
           .                                                                    
                                                                                
       WRITE-AUS0102-END.                                                       
           EXIT.                                                                
           EJECT                                                                
      *                                                                         
      ***      SCHREIBEN AUS03 / AUS04                                          
      *                                                                         
           SKIP2                                                                
       WRITE-AUS0304                                                            
           SECTION.                                                             
                                                                                
           INITIALIZE CDFILE00                                                  
           SET        FI00F-WRITE         TO     TRUE                           
           SET        FI00SF-SEQ          TO     TRUE                           
           MOVE       HF-DDN              TO     FI00U-DDNAME                   
           MOVE       RECLNG              TO     FI00UE-RECL                    
                                                                                
           MOVE      'DCFILE00'           TO     PROGRAMM                       
           CALL       PROGRAMM            USING  CDFILE00,                      
                                                 ABER0304                       
                                                                                
           IF         FI00RC-ABEND                                              
           THEN                                                                 
             PERFORM  PROGRAMM-ABBRUCH                                          
           END-IF                                                               
                                                                                
           .                                                                    
                                                                                
       WRITE-AUS0304-END.                                                       
           EXIT.                                                                
           EJECT                                                                
      *                                                                         
      ***      ERÖFFNEN DATEIEN                                                 
      *                                                                         
           SKIP2                                                                
       OPEN-DCFILE00                                                            
           SECTION.                                                             
                                                                                
           CALL        'DCPTRTAB'       USING    PARM-PTR,                      
                                                 TAB-FILE-D                     
           SET          ADDRESS OF TAB-FILE-S    TO   PARM-PTR                  
                                                                                
           COMPUTE      TAB-FILE-MAX      =      LENGTH OF TAB-FILE-D           
                                          /      LENGTH OF TAB-FILE             
                                                                                
                                                                                
           PERFORM      WITH TEST         BEFORE                                
           VARYING      TFI-I             FROM   1  BY  1                       
           UNTIL        TFI-I             >      TAB-FILE-MAX                   
                                                                                
             MOVE       TFI-FUNK(TFI-I)   TO     FI00FUNK                       
             MOVE       TFI-SUBF(TFI-I)   TO     FI00SUBF                       
             MOVE       TFI-SUBFO(TFI-I)  TO     FI00SUBF-OPEN                  
             MOVE       TFI-DDN(TFI-I)    TO     FI00U-DDNAME                   
             MOVE       TFI-KEYP(TFI-I)   TO     FI00U-KEYP                     
             MOVE       TFI-KEYL(TFI-I)   TO     FI00U-KEYL                     
                                                                                
             MOVE      'DCFILE00'         TO     PROGRAMM                       
             CALL       PROGRAMM          USING  CDFILE00                       
                                                                                
             IF         FI00RC-ABEND                                            
             THEN                                                               
               PERFORM  PROGRAMM-ABBRUCH                                        
             END-IF                                                             
                                                                                
           END-PERFORM                                                          
                                                                                
           .                                                                    
                                                                                
       END-SECTION.                                                             
           EXIT.                                                                
           EJECT                                                                
      *                                                                         
      ***      SCHLIESSEN DATEIEN                                               
      *                                                                         
           SKIP2                                                                
       CLOSE-DCFILE00                                                           
           SECTION.                                                             
                                                                                
           INITIALIZE CDFILE00                                                  
           SET        FI00F-CLOSE-ALL     TO     TRUE                           
                                                                                
           MOVE      'DCFILE00'           TO     PROGRAMM                       
           CALL       PROGRAMM            USING  CDFILE00                       
                                                                                
           IF         FI00RC-ABEND                                              
           THEN                                                                 
             PERFORM  PROGRAMM-ABBRUCH                                          
           END-IF                                                               
                                                                                
           .                                                                    
                                                                                
       END-SECTION.                                                             
           EXIT.                                                                
           EJECT                                                                
      *                                                                         
      ***      PROGRAMMABBRUCH                                                  
      *                                                                         
           SKIP2                                                                
       PROGRAMM-ABBRUCH                                                         
           SECTION.                                                             
                                                                                
           DISPLAY   PROGNAME,                                                  
                    ' ABEND: FEHLERHINWEIS AUF SYSPRINT BEACHTEN'               
             UPON    CONSOLE                                                    
                                                                                
                                                                                
           EVALUATE  TRUE                                                       
                                                                                
             WHEN    DUMP-PRINT                                                 
               MOVE  3001                 TO     DUMP-CODE                      
               MOVE 'ILBOABN0'            TO     PROGRAMM                       
               CALL  PROGRAMM             USING  DUMP-CODE                      
                                                                                
             WHEN    OTHER                                                      
               MOVE  3001                 TO     RETURN-CODE                    
               STOP  RUN                                                        
                                                                                
           END-EVALUATE                                                         
                                                                                
           .                                                                    
                                                                                
           SKIP3                                                                
           SKIP3                                                                
           SKIP3                                                                
      *                                                                         
      ***      Q U E L L E N P R O G R A M M E N D E                            
      *                                                                         
           SKIP3                                                                
       END PROGRAM  WJZAP605.                                                   
                                                                                
