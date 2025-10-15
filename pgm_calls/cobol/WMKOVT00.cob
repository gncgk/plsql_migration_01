        CBL NOOPT                                                               
      *                                                                         
      ***      E  R  K  E  N  N  U  N  G  S  T  E  I  L                         
      *                                                                         
           SKIP3                                                                
       IDENTIFICATION DIVISION.                                                 
       PROGRAM-ID.                     WMKOVT00.                                
           SKIP3                                                                
      *                                                                         
      *    ERSTELLT VON:     HEß                                                
      *    ERSTELLT AM :     26.03.2020                                         
      *                                                                         
      *                                                                         
      *    BESCHREIBUNG:     AUSWERTUNG                                         
      *                        EINZELDEPOTS MIT GEVT                            
      *                        GEMEINSCHAFTSDEPOTS OHNE GEVT                    
      *                        EINZELDEPOTS OHNE VT                             
      *                                                                         
      ******************************************************************        
      *                     MODIFICATIONS LOG                          *        
      ******************************************************************        
      * ITBC-348033 HEß          26.03.2020  NEUERSTELLUNG                      
      *----------------------------------------------------------------         
      * ITBC-.....  ...          00.00.00000 XXX                                
      ******************************************************************        
      *                                                                         
           SKIP3                                                                
       TITLE 'KONTROLLE VELUSTTÖPFE                                    '        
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
                                                                                
       FILE SECTION.                                                            
                                                                                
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
                                                                                
           COPY  CJTFIXD  REPLACING  'PROGNAME' BY 'WMKOVT00'.                  
           EJECT                                                                
      *                                                                         
      ***      PARAMETERLEISTE DCDATI00  -  DATUMS-ERMITTLUNG                   
      *                                                                         
           SKIP2                                                                
       01  CDDATI00.                                                            
                                                                                
           COPY  CDDATI00.                                                      
           EJECT                                                                
      *                                                                         
      ***      EIN01 - DEPOTS ANGE/STAN                                         
      ***              OHNE ZUSATZVEREINBARUNG BVOE,WOHN                        
      *                                                                         
           SKIP2                                                                
       01  EBER01.                                                              
                                                                                
           05  E01-KEY.                                                         
            10 E01-MAND-ID             PIC  X(008).                             
            10 E01-DNR                 PIC  9(011).                             
           05  E01-VERTRAUL-STATUS     PIC  X(004).                             
           EJECT                                                                
      *                                                                         
      ***      EIN02 - DEPOTS MIT ZUSATZVEREINBARUNG GEVT                       
      *                                                                         
           SKIP2                                                                
       01  EBER02.                                                              
                                                                                
           05  E02-KEY.                                                         
            10 E02-MAND-ID             PIC  X(008).                             
            10 E02-DNR                 PIC  9(011).                             
           EJECT                                                                
      *                                                                         
      ***      EIN03 - GEMEINSCHAFTSDEPOTS                                      
      *                                                                         
           SKIP2                                                                
       01  EBER03.                                                              
                                                                                
           05  E03-KEY.                                                         
            10 E03-MAND-ID             PIC  X(008).                             
            10 E03-DNR                 PIC  9(011).                             
           05  E03-LEGITIMATION        PIC  X(001).                             
           EJECT                                                                
      *                                                                         
      ***      EIN04 - EINZELDEPOTS OHNE TOPF                                   
      *                                                                         
           SKIP2                                                                
       01  EBER04.                                                              
                                                                                
           05  E04-KEY.                                                         
            10 E04-MAND-ID             PIC  X(008).                             
            10 E04-DNR                 PIC  9(011).                             
           EJECT                                                                
      *                                                                         
      ***      AUS01 - KONTROLLLISTE                                            
      *                                                                         
           SKIP2                                                                
       01  ABER01.                                                              
           05  A01-MAND-ID             PIC  X(008).                             
           05  FILLER                  PIC  X(001).                             
           05  A01-DNR                 PIC  X(011).                             
           05  FILLER                  PIC  X(001).                             
           05  A01-EINZEL-GEMEINSCH    PIC  X(028).                             
            88 A01-EINZEL              VALUE                                    
            'EINZELDEPOT MIT GEVT        '.                                     
            88 A01-GEMEINSCH           VALUE                                    
            'GEMEINSCHATFSDEPOT OHNE GEVT'.                                     
            88 A01-KEIN                VALUE                                    
            'EINZELDEPOT OHNE TOPF'.                                            
           05  FILLER                  PIC  X(001).                             
           05  A01-LEGI-ANON           PIC  X(011).                             
            88 A01-LEGI                VALUE  'LEGITIMIERT'.                    
            88 A01-ANON                VALUE  'ANONYM     '.                    
           EJECT                                                                
      *                                                                         
      ***      HILFSFELDER UND KONSTANTE.                                       
      *                                                                         
           SKIP2                                                                
       01  HILF-UND-KONST.                                                      
                                                                                
           05  HF-01                   PIC  X(80).                              
                                                                                
           05  RF-01                   COMP-2.                                  
                                                                                
      *                       *  SCHALTER                                       
                                                                                
           05  EIN02-VORHANDEN         PIC  X(001).                             
             88  EIN02-JA                             VALUE 'J'.                
             88  EIN02-NEIN                           VALUE 'N'.                
                                                                                
           05  EIN03-VORHANDEN         PIC  X(001).                             
             88  EIN03-JA                             VALUE 'J'.                
             88  EIN03-NEIN                           VALUE 'N'.                
                                                                                
           05  AUSGEBEN                PIC  X(001).                             
             88  AUSGEBEN-JA                          VALUE 'J'.                
             88  AUSGEBEN-NEIN                        VALUE 'N'.                
                                                                                
                                                                                
      *                       *  KONSTANTEN                                     
       01 KONSTANTE.                                                            
                                                                                
           05  KC-DCDATI00             PIC  X(08)     VALUE  'DCDATI00'.        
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
           05  PIC  X(021)             VALUE  'EIN03   ,11, ,000,000'.          
           05  PIC  X(021)             VALUE  'EIN04   ,11, ,000,000'.          
           05  PIC  X(021)             VALUE  'AUS01   ,31, ,000,000'.          
           EJECT                                                                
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
           05  EIN03-STATUS            PIC  X(001)      VALUE '0'.              
             88  EIN03-OKAY            VALUE  '0'.                              
             88  EIN03-EOF             VALUE  '1'.                              
             88  EIN03-NOT             VALUE  '2'.                              
             88  EIN03-DUP             VALUE  '3'.                              
             88  EIN03-NOK             VALUE  '1' THRU '9'.                     
           SKIP2                                                                
           05  EIN04-STATUS            PIC  X(001)      VALUE '0'.              
             88  EIN04-OKAY            VALUE  '0'.                              
             88  EIN04-EOF             VALUE  '1'.                              
             88  EIN04-NOT             VALUE  '2'.                              
             88  EIN04-DUP             VALUE  '3'.                              
             88  EIN04-NOK             VALUE  '1' THRU '9'.                     
           EJECT                                                                
      *                                                                         
      ***      S T R U K T U R  -  B E S C H R E I B U N G                      
      *                                                                         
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
               10  TFI-DDN             PIC  X(008).                             
               10  FILLER              PIC  X(001).                             
               10  TFI-FUNK            PIC  X(001).                             
               10  TFI-SUBF            PIC  X(001).                             
               10  FILLER              PIC  X(001).                             
               10  TFI-SUBFO           PIC  X(001).                             
               10  FILLER              PIC  X(001).                             
               10  TFI-KEYP            PIC  9(003).                             
               10  FILLER              PIC  X(001).                             
               10  TFI-KEYL            PIC  9(003).                             
               EJECT                                                            
      *                                                                         
      ***      P  R  O  Z  E  D  U  R  T  E  I  L                               
      *                                                                         
           SKIP3                                                                
       PROCEDURE DIVISION                                                       
           .                                                                    
           SKIP3                                                                
      *                                                                         
      ***      H A U P T P R O G R A M M                                        
      *                                                                         
           SKIP3                                                                
       HAUPTPROGRAMM                                                            
           SECTION.                                                             
                                                                                
           PERFORM  VORLAUF                                                     
                                                                                
           PERFORM  VERARBEITUNG                                                
                                                                                
           PERFORM  SCHLUSSROUTINE                                              
                                                                                
           MOVE     ZEROES             TO     RETURN-CODE                       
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
                                                                                
           MOVE       KC-DCDATI00         TO     PROGRAMM                       
           CALL       PROGRAMM            USING  CDDATI00                       
                                                                                
           PERFORM    OPEN-DCFILE00                                             
                                                                                
           MOVE       ALL ';'             TO     ABER01                         
           INITIALIZE                            ABER01                         
                                                                                
           .                                                                    
       END-SECTION.                                                             
           EXIT.                                                                
           EJECT                                                                
      *                                                                         
      ***      V E R A R B E I T U N G                                          
      *                                                                         
           SKIP3                                                                
       VERARBEITUNG                                                             
           SECTION.                                                             
                                                                                
           PERFORM      VERARBEITUNG-1                                          
                                                                                
           PERFORM      VERARBEITUNG-2                                          
                                                                                
           .                                                                    
       VERARBEITUNG-END.                                                        
           EXIT.                                                                
           EJECT                                                                
                                                                                
      *                                                                         
      ***      V E R A R B E I T U N G - 1                                      
      ***      GEMEINSCHAFTSDEPOTS OHNE GEVT                                    
      ***      EINZELDEPOTS MIT GEVT                                            
      *                                                                         
           SKIP3                                                                
       VERARBEITUNG-1                                                           
           SECTION.                                                             
                                                                                
           PERFORM      READNEXT-EIN01                                          
                                                                                
           PERFORM      WITH TEST BEFORE                                        
             UNTIL      EIN01-NOK                                               
                                                                                
             PERFORM    DAZULESEN-EIN02                                         
             PERFORM    DAZULESEN-EIN03                                         
                                                                                
             EVALUATE   TRUE                                                    
      *        KEINE ZUSVB GEVT UND KEIN GEMEINSCHATFSDEPOT                     
               WHEN     EIN02-NEIN  AND EIN03-NEIN                              
                 SET    AUSGEBEN-NEIN       TO  TRUE                            
      *        ZUSVB GEVT UND GEMEINSCHATFSDEPOT                                
               WHEN     EIN02-JA    AND EIN03-JA                                
                 SET    AUSGEBEN-NEIN       TO  TRUE                            
      *        ZUSVB GEVT  ABER KEIN GEMEINSCHATFSDEPOT                         
               WHEN     EIN02-JA    AND EIN03-NEIN                              
                 SET    AUSGEBEN-JA         TO  TRUE                            
                 SET    A01-EINZEL          TO  TRUE                            
      *        KEINE ZUSVB GEVT  ABER GEMEINSCHATFSDEPOT                        
               WHEN     EIN02-NEIN  AND EIN03-JA                                
                 SET    AUSGEBEN-JA         TO  TRUE                            
                 SET    A01-GEMEINSCH       TO  TRUE                            
                                                                                
             END-EVALUATE                                                       
                                                                                
             IF       AUSGEBEN-JA                                               
             THEN                                                               
               MOVE   E01-MAND-ID         TO  A01-MAND-ID                       
               MOVE   E01-DNR             TO  A01-DNR                           
               IF     E01-VERTRAUL-STATUS  = 'ANLE'                             
                 SET  A01-ANON            TO  TRUE                              
               ELSE                                                             
                 SET  A01-LEGI            TO  TRUE                              
               END-IF                                                           
               PERFORM  WRITE-AUS01                                             
             END-IF                                                             
                                                                                
             PERFORM    READNEXT-EIN01                                          
           END-PERFORM                                                          
                                                                                
           .                                                                    
       VERARBEITUNG-1-END.                                                      
           EXIT.                                                                
           EJECT                                                                
                                                                                
      *                                                                         
      ***      V E R A R B E I T U N G - 2                                      
      ***      EINZELDEPOTS OHNE TOPF                                           
      *                                                                         
           SKIP3                                                                
       VERARBEITUNG-2                                                           
           SECTION.                                                             
                                                                                
           SET          A01-KEIN    TO  TRUE                                    
           SET          A01-LEGI    TO  TRUE                                    
                                                                                
           PERFORM      READNEXT-EIN04                                          
                                                                                
           PERFORM      WITH TEST BEFORE                                        
             UNTIL      EIN04-NOK                                               
                                                                                
             MOVE       E04-MAND-ID     TO  A01-MAND-ID                         
             MOVE       E04-DNR         TO  A01-DNR                             
             PERFORM    WRITE-AUS01                                             
                                                                                
             PERFORM    READNEXT-EIN04                                          
           END-PERFORM                                                          
                                                                                
           .                                                                    
       VERARBEITUNG-2-END.                                                      
           EXIT.                                                                
           EJECT                                                                
                                                                                
      *                                                                         
      ***      D A Z U L E S E N - E I N 0 2                                    
      *                                                                         
           SKIP3                                                                
       DAZULESEN-EIN02                                                          
           SECTION.                                                             
                                                                                
           PERFORM   WITH TEST BEFORE                                           
           UNTIL     EIN02-NOK                                                  
           OR        E02-KEY                >=  E01-KEY                         
             PERFORM READNEXT-EIN02                                             
           END-PERFORM                                                          
                                                                                
           IF        E02-KEY                 =  E01-KEY                         
           THEN                                                                 
             SET     EIN02-JA               TO  TRUE                            
           ELSE                                                                 
             SET     EIN02-NEIN             TO  TRUE                            
           END-IF                                                               
                                                                                
           .                                                                    
                                                                                
       DAZULESEN-EIN02-END.                                                     
           EXIT.                                                                
           EJECT                                                                
                                                                                
      *                                                                         
      ***      D A Z U L E S E N - E I N 0 3                                    
      *                                                                         
           SKIP3                                                                
       DAZULESEN-EIN03                                                          
           SECTION.                                                             
                                                                                
           PERFORM   WITH TEST BEFORE                                           
           UNTIL     EIN03-NOK                                                  
           OR        E03-KEY                >=  E01-KEY                         
             PERFORM READNEXT-EIN03                                             
           END-PERFORM                                                          
                                                                                
           IF        E03-KEY                 =  E01-KEY                         
           THEN                                                                 
             SET     EIN03-JA               TO  TRUE                            
           ELSE                                                                 
             SET     EIN03-NEIN             TO  TRUE                            
           END-IF                                                               
                                                                                
           .                                                                    
                                                                                
       DAZULESEN-EIN03-END.                                                     
           EXIT.                                                                
           EJECT                                                                
                                                                                
      *                                                                         
      ***      S C H L U S S R O U T I N E                                      
      *                                                                         
           SKIP3                                                                
       SCHLUSSROUTINE                                                           
           SECTION.                                                             
                                                                                
           PERFORM      CLOSE-DCFILE00                                          
                                                                                
           .                                                                    
       END-SECTION.                                                             
           EXIT.                                                                
           EJECT                                                                
      *                                                                         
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
      ***      ERÖFFNEN DATEIEN                                                 
      *                                                                         
           SKIP2                                                                
       OPEN-DCFILE00                                                            
           SECTION.                                                             
                                                                                
           CALL        'DCPTRTAB'        USING  PARM-PTR,                       
                                                TAB-FILE-D                      
           SET          ADDRESS OF TAB-FILE-S                                   
                                            TO  PARM-PTR                        
                                                                                
           COMPUTE      TAB-FILE-MAX         =  LENGTH OF TAB-FILE-D            
                                             /  LENGTH OF TAB-FILE              
                                                                                
                                                                                
           PERFORM      WITH TEST       BEFORE                                  
           VARYING      TFI-I             FROM  1  BY  1                        
           UNTIL        TFI-I                >  TAB-FILE-MAX                    
                                                                                
             MOVE       TFI-FUNK(TFI-I)     TO  FI00FUNK                        
             MOVE       TFI-SUBF(TFI-I)     TO  FI00SUBF                        
             MOVE       TFI-SUBFO(TFI-I)    TO  FI00SUBF-OPEN                   
             MOVE       TFI-DDN(TFI-I)      TO  FI00U-DDNAME                    
             MOVE       TFI-KEYP(TFI-I)     TO  FI00U-KEYP                      
             MOVE       TFI-KEYL(TFI-I)     TO  FI00U-KEYL                      
                                                                                
             MOVE      'DCFILE00'           TO  PROGRAMM                        
             CALL       PROGRAMM         USING  CDFILE00                        
                                                                                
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
           SET        FI00F-CLOSE-ALL       TO  TRUE                            
                                                                                
           MOVE      'DCFILE00'             TO  PROGRAMM                        
           CALL       PROGRAMM           USING  CDFILE00                        
                                                                                
           IF         FI00RC-ABEND                                              
           THEN                                                                 
             PERFORM  PROGRAMM-ABBRUCH                                          
           END-IF                                                               
                                                                                
           .                                                                    
                                                                                
       END-SECTION.                                                             
           EXIT.                                                                
           EJECT                                                                
                                                                                
      *                                                                         
      ***      LESEN NÄCHSTER DATENSATZ AUS INPUT                               
      *                                                                         
           SKIP2                                                                
       READNEXT-EIN01                                                           
           SECTION.                                                             
                                                                                
           INITIALIZE CDFILE00                                                  
           SET        FI00F-READ            TO  TRUE                            
           SET        FI00SF-SEQ            TO  TRUE                            
           MOVE      'EIN01'                TO  FI00U-DDNAME                    
                                                                                
           MOVE      'DCFILE00'             TO  PROGRAMM                        
           CALL       PROGRAMM           USING  CDFILE00,                       
                                                EBER01                          
                                                                                
           MOVE       FI00RC                TO  EIN01-STATUS                    
                                                                                
           IF         FI00RC-ABEND                                              
             THEN                                                               
             PERFORM  PROGRAMM-ABBRUCH                                          
           END-IF                                                               
                                                                                
           .                                                                    
                                                                                
       END-SECTION.                                                             
           EXIT.                                                                
           EJECT                                                                
                                                                                
      *                                                                         
      ***      LESEN NÄCHSTER DATENSATZ AUS INPUT                               
      *                                                                         
           SKIP2                                                                
       READNEXT-EIN02                                                           
           SECTION.                                                             
                                                                                
           INITIALIZE CDFILE00                                                  
           SET        FI00F-READ            TO  TRUE                            
           SET        FI00SF-SEQ            TO  TRUE                            
           MOVE      'EIN02'                TO  FI00U-DDNAME                    
                                                                                
           MOVE      'DCFILE00'             TO  PROGRAMM                        
           CALL       PROGRAMM           USING  CDFILE00,                       
                                                EBER02                          
                                                                                
           MOVE       FI00RC                TO  EIN02-STATUS                    
                                                                                
           IF         FI00RC-ABEND                                              
             THEN                                                               
             PERFORM  PROGRAMM-ABBRUCH                                          
           END-IF                                                               
                                                                                
           .                                                                    
                                                                                
       END-SECTION.                                                             
           EXIT.                                                                
           EJECT                                                                
                                                                                
      *                                                                         
      ***      LESEN NÄCHSTER DATENSATZ AUS INPUT                               
      *                                                                         
           SKIP2                                                                
       READNEXT-EIN03                                                           
           SECTION.                                                             
                                                                                
           INITIALIZE CDFILE00                                                  
           SET        FI00F-READ            TO  TRUE                            
           SET        FI00SF-SEQ            TO  TRUE                            
           MOVE      'EIN03'                TO  FI00U-DDNAME                    
                                                                                
           MOVE      'DCFILE00'             TO  PROGRAMM                        
           CALL       PROGRAMM           USING  CDFILE00,                       
                                                EBER03                          
                                                                                
           MOVE       FI00RC                TO  EIN03-STATUS                    
                                                                                
           IF         FI00RC-ABEND                                              
             THEN                                                               
             PERFORM  PROGRAMM-ABBRUCH                                          
           END-IF                                                               
                                                                                
           .                                                                    
                                                                                
       END-SECTION.                                                             
           EXIT.                                                                
           EJECT                                                                
                                                                                
      *                                                                         
      ***      LESEN NÄCHSTER DATENSATZ AUS INPUT                               
      *                                                                         
           SKIP2                                                                
       READNEXT-EIN04                                                           
           SECTION.                                                             
                                                                                
           INITIALIZE CDFILE00                                                  
           SET        FI00F-READ            TO  TRUE                            
           SET        FI00SF-SEQ            TO  TRUE                            
           MOVE      'EIN04'                TO  FI00U-DDNAME                    
                                                                                
           MOVE      'DCFILE00'             TO  PROGRAMM                        
           CALL       PROGRAMM           USING  CDFILE00,                       
                                                EBER04                          
                                                                                
           MOVE       FI00RC                TO  EIN04-STATUS                    
                                                                                
           IF         FI00RC-ABEND                                              
             THEN                                                               
             PERFORM  PROGRAMM-ABBRUCH                                          
           END-IF                                                               
                                                                                
           .                                                                    
                                                                                
       END-SECTION.                                                             
           EXIT.                                                                
           EJECT                                                                
                                                                                
      *                                                                         
      ***      SCHREIBEN CSV                                                    
      *                                                                         
           SKIP2                                                                
       WRITE-AUS01                                                              
           SECTION.                                                             
                                                                                
           INITIALIZE CDFILE00                                                  
           SET        FI00F-WRITE           TO  TRUE                            
           SET        FI00SF-SEQ            TO  TRUE                            
                                                                                
           MOVE      'AUS01'                TO  FI00U-DDNAME                    
           MOVE      'DCFILE00'             TO  PROGRAMM                        
                                                                                
           CALL       PROGRAMM           USING  CDFILE00,                       
                                                ABER01                          
                                                                                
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
               MOVE  3001                   TO  DUMP-CODE                       
               MOVE 'ILBOABN0'              TO  PROGRAMM                        
               CALL  PROGRAMM            USING  DUMP-CODE                       
                                                                                
             WHEN    OTHER                                                      
               MOVE  3001                   TO  RETURN-CODE                     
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
       END PROGRAM  WMKOVT00.                                                   
