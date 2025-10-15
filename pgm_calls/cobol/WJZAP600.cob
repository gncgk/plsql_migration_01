      *                                                                         
      ***      E  R  K  E  N  N  U  N  G  S  T  E  I  L                         
      *                                                                         
      *     SKIP3                                                               
       IDENTIFICATION DIVISION.                                                 
       PROGRAM-ID.                     WJZAP600.                                
           SKIP3                                                                
      *                                                                         
      *    ERSTELLT VON:     HEß                                                
      *    ERSTELLT AM :     12.12.2013                                         
      *                                                                         
      *    BESCHREIBUNG:     ZABIL P6 TEIL 1                                    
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
       TITLE 'ZABIL-P6 TEIL 1                                         '         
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
                                                                                
           COPY  CJTFIXD  REPLACING  'PROGNAME' BY 'WJZAP600'.                  
           EJECT                                                                
      *                                                                         
      ***      PARAMETERLEISTE DCNUMFLT  -  NUMERISCH FILTERN                   
      *                                                                         
           SKIP2                                                                
       01  CDNUMFLT.                                                            
                                                                                
           COPY  CDNUMFLT.                                                      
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
                                                                                
      *                       *  HILFSFELDER ZUR STRING-BEARBEITUNG             
           05  HF-01                   PIC  X(080).                             
           05  HF-02                   PIC  X(040)      JUST RIGHT.             
                                                                                
      *                       *  RECHENFELDER                                   
           05  RF-01                   PIC S9(015)V9(2) PACKED-DECIMAL.         
           05  RF-02                   PIC  ZZZZZZ.ZZZ.ZZ9,99.                  
                                                                                
           SKIP3                                                                
           SKIP3                                                                
                                                                                
      *                       *  KONSTANTE                                      
           05  KC-MELD01               PIC  X(080)                              
               VALUE  'ABEND: MELDUNGSTEXT.....................'.               
           05  KP-ZAHL01               PIC  9(003)V9(2) PACKED-DECIMAL          
                                                        VALUE  47,11.           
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
           05  PIC  X(021)             VALUE  'EIN02   ,11, ,000,000'.          
           05  PIC  X(021)             VALUE  'AUS01   ,31, ,000,000'.          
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
           05  EIN02-STATUS            PIC  X(001)      VALUE '0'.              
             88  EIN02-OKAY            VALUE  '0'.                              
             88  EIN02-EOF             VALUE  '1'.                              
             88  EIN02-NOT             VALUE  '2'.                              
             88  EIN02-DUP             VALUE  '3'.                              
             88  EIN02-NOK             VALUE  '1' THRU '9'.                     
           SKIP2                                                                
           EJECT                                                                
      *                                                                         
      ***      S T R U K T U R  -  B E S C H R E I B U N G                      
      *                                                                         
           SKIP3                                                                
      *                                                                         
      ***      EIN01  -  DEPOTS AUS SZABI                                       
      *                                                                         
           SKIP2                                                                
       01  EBER01.                                                              
           05  E01-KEY.                                                         
            10 E01-MAND-ID            PIC  X(008).                              
            10 E01-DEPOT-ID           PIC  X(016).                              
           05  FILLER                 PIC  X(001).                              
           05  E01-DEPOTGRUPPE        PIC  X(004).                              
           05  FILLER                 PIC  X(001).                              
           05  E01-MAND-KEY           PIC  X(001).                              
           05  E01-IDENTIFIKATION     PIC  X(013).                              
           05  E01-DNR                PIC  9(011).                              
           05  FILLER                 PIC  X(001).                              
           05  E01-DEPOTART           PIC  X(004).                              
           05  FILLER                 PIC  X(001).                              
           05  E01-IDENT              PIC  X(009).                              
           05  E01-REG-NR             PIC  X(012).                              
           05  E01-KNR                PIC  X(012).                              
                                                                                
           EJECT                                                                
      *                                                                         
      ***      EIN02  -  POSITIONSWERTE AUS WGU1POSK                            
      *                                                                         
           SKIP2                                                                
       01  EBER02.                                                              
           05  E02-KEY.                                                         
            10 E02-MAND-ID            PIC  X(008).                              
            10 E02-DEPOT-ID           PIC  X(016).                              
           05  E02-DEPOTWERT          PIC  9(016)V9(2).                         
           05  FILLER                 PIC  X(001).                              
                                                                                
           EJECT                                                                
      *                                                                         
      ***      AUS01  -  ZWISCHENBESTAND DEPOTS MIT DEPOTWERT                   
      *                                                                         
           SKIP2                                                                
       01  ABER01.                                                              
           05  A01-E01-DATEN          PIC  X(094).                              
           05  A01-DEPOTWERT          PIC  9(016)V9(2).                         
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
                                                                                
                                                                                
           PERFORM       READNEXT-EIN01                                         
                                                                                
           PERFORM       WITH TEST         BEFORE                               
           UNTIL         EIN01-NOK                                              
                                                                                
             PERFORM     DAZULESEN-EIN02                                        
                                                                                
             IF          E01-KEY           =      E02-KEY                       
             AND         E02-DEPOTWERT     NOT =  ZERO                          
             THEN                                                               
               PERFORM   KORR-EBER01                                            
                                                                                
               MOVE      EBER01            TO     A01-E01-DATEN                 
               MOVE      E02-DEPOTWERT     TO     A01-DEPOTWERT                 
               PERFORM   WRITE-AUS01                                            
             END-IF                                                             
                                                                                
             PERFORM    READNEXT-EIN01                                          
                                                                                
           END-PERFORM                                                          
                                                                                
           PERFORM  SCHLUSSROUTINE                                              
           MOVE     ZEROES                 TO     RETURN-CODE                   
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
                                                                                
           INITIALIZE EBER01, EBER02                                            
                                                                                
           .                                                                    
                                                                                
       VORLAUF-END.                                                             
           EXIT.                                                                
           EJECT                                                                
      *                                                                         
      ***      D A Z U L E S E N   E I N 0 2                                    
      *                                                                         
           SKIP3                                                                
       DAZULESEN-EIN02                                                          
           SECTION.                                                             
                                                                                
           PERFORM        WITH            TEST   BEFORE                         
           UNTIL          EIN02-NOK                                             
           OR             E02-KEY         >=     E01-KEY                        
             PERFORM      READNEXT-EIN02                                        
           END-PERFORM                                                          
                                                                                
           .                                                                    
                                                                                
       DAZULESEN-EIN02-END.                                                     
           EXIT.                                                                
           EJECT                                                                
      *                                                                         
      ***      K O R R I G I E R E N   E B E R 0 1 - W E R T E                  
      *                                                                         
           SKIP3                                                                
       KORR-EBER01                                                              
           SECTION.                                                             
                                                                                
           EVALUATE  E01-MAND-KEY      ALSO   E01-DEPOTART                      
             WHEN   '1'                ALSO  'NOST'                             
               MOVE 'A000053767'       TO     E01-IDENTIFIKATION                
               MOVE '000053767'        TO     E01-IDENT                         
                                                                                
             WHEN   '2'                ALSO  'NOST'                             
               MOVE 'A003454924'       TO     E01-IDENTIFIKATION                
               MOVE '003454924'        TO     E01-IDENT                         
             WHEN    OTHER                                                      
               CONTINUE                                                         
           END-EVALUATE                                                         
                                                                                
           MOVE      E01-REG-NR        TO     HF-01                             
                                                                                
           PERFORM   AUFRUF-DCNUMFLT                                            
                                                                                
           IF        RF-01             =      ZERO                              
           THEN                                                                 
             MOVE    SPACES            TO     E01-REG-NR                        
             IF      E01-IDENTIFIKATION(1:1)  =  'B'                            
             THEN                                                               
               MOVE 'C'                TO     E01-IDENTIFIKATION                
               MOVE  E01-KNR           TO     E01-IDENTIFIKATION(2:)            
             END-IF                                                             
                                                                                
           END-IF                                                               
                                                                                
           .                                                                    
                                                                                
       KORR-EBER01-END.                                                         
           EXIT.                                                                
           EJECT                                                                
      *                                                                         
      ***      DCNUMFLT - NUMERISCH FILTERN                                     
      *                                                                         
           SKIP2                                                                
       AUFRUF-DCNUMFLT                                                          
           SECTION.                                                             
                                                                                
           INITIALIZE   DNUMFLT                                                 
                                                                                
           MOVE         HF-01             TO    NUM-UEB-FELD                    
           MOVE        'BL,.-'            TO    NUM-UEB-GTZ                     
                                                                                
           MOVE        'DCNUMFLT'         TO    PROGRAMM                        
                                                                                
           CALL         PROGRAMM          USING KCENV-BATCH,                    
                                                CDNUMFLT                        
                                                                                
           COMPUTE      RF-01 = NUM-EMPF-ZAHL-P                                 
                                 / (10 ** NUM-EMPF-ZAHL-ANZKOM)                 
                                                                                
           .                                                                    
                                                                                
       AUFRUF-DCNUMFLT-END.                                                     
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
      ***      READNEXT EIN01                                                   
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
                                                                                
       READNEXT-EIN01-END.                                                      
           EXIT.                                                                
           EJECT                                                                
      *                                                                         
      ***      READNEXT EIN02                                                   
      *                                                                         
           SKIP2                                                                
       READNEXT-EIN02                                                           
           SECTION.                                                             
                                                                                
           INITIALIZE CDFILE00                                                  
           SET        FI00F-READ          TO     TRUE                           
           SET        FI00SF-SEQ          TO     TRUE                           
           MOVE      'EIN02'              TO     FI00U-DDNAME                   
                                                                                
           MOVE      'DCFILE00'           TO     PROGRAMM                       
           CALL       PROGRAMM            USING  CDFILE00,                      
                                                 EBER02,                        
                                                                                
           MOVE       FI00RC              TO     EIN02-STATUS                   
                                                                                
           IF         FI00RC-ABEND                                              
           THEN                                                                 
             PERFORM  PROGRAMM-ABBRUCH                                          
           END-IF                                                               
                                                                                
           .                                                                    
                                                                                
       READNEXT-EIN02-END.                                                      
           EXIT.                                                                
           EJECT                                                                
      *                                                                         
      ***      SCHREIBEN AUS01                                                  
      *                                                                         
           SKIP2                                                                
       WRITE-AUS01                                                              
           SECTION.                                                             
                                                                                
           INITIALIZE CDFILE00                                                  
           SET        FI00F-WRITE         TO     TRUE                           
           SET        FI00SF-SEQ          TO     TRUE                           
           MOVE      'AUS01'              TO     FI00U-DDNAME                   
                                                                                
           MOVE      'DCFILE00'           TO     PROGRAMM                       
           CALL       PROGRAMM            USING  CDFILE00,                      
                                                 ABER01                         
                                                                                
           IF         FI00RC-ABEND                                              
           THEN                                                                 
             PERFORM  PROGRAMM-ABBRUCH                                          
           END-IF                                                               
                                                                                
           .                                                                    
                                                                                
       WRITE-AUS01-END.                                                         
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
                                                                                
       OPEN-DCFILE00-END.                                                       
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
                                                                                
       CLOSE-DCFILE00-END.                                                      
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
       END PROGRAM  WJZAP600.                                                   
                                                                                
