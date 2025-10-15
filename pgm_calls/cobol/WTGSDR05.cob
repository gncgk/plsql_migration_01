      *                                                                         
      ***      E  R  K  E  N  N  U  N  G  S  T  E  I  L                         
      *                                                                         
           SKIP3                                                                
       IDENTIFICATION DIVISION.                                                 
       PROGRAM-ID.                     WTGSDR05.                                
           SKIP3                                                                
      *                                                                         
      *    ERSTELLT VON:     DD/K4/ERNST D.                                     
      *    ERSTELLT AM :     24.07.2002                                         
      *                                                                         
      *    BESCHREIBUNG:     GEOS-ZEILENDRUCK: LESEN ZWISCHENBESTAND            
      *                      UND AUSGABE FÜR ISIS/PAPYRUS (FTP-BESTAND)         
      *                                                                         
      *                                                                         
      ******************************************************************        
      *                     MODIFICATIONS LOG                          *        
      ******************************************************************        
      * CODE        AUTHOR       DATE                                  *        
      * ----------  -----------  ----------  ------------------------- *        
      * T137888     ZB           03.07.2012  GEOS-Derivate:            *        
      *                                      Report-Umstellung auf pdf *        
      * ----------  -----------  ----------  ------------------------- *        
      * ITBC-22315  D. ERNST     11.11.2015  QR-/BARCODE           R161         
      * ITBC-21121  D. ERNST     22.02.2016  BANNER: 'ELBE'       R161W         
      * ITBC-41640  R. PEKSA     23.08.2019  USERNAME FÜR SECURE-PRINT          
      *                                                           R193W         
      * ITBC-45337  D. ERNST     13.12.2019  L'HF-ANF-BANNER       194W         
      ******************************************************************        
      *                                                                         
           SKIP3                                                                
       TITLE 'GEOS-ZEILENDRUCK: AUSGABE PAPYRUS-DRUCKDATEN'                     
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
                                                                                
           COPY  CJTFIXD  REPLACING  'PROGNAME' BY 'WTGSDR05'.                  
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
                                                                                
      **** ** ANZAHL DER EINXX/AUSXX FILE-PAARE (XX=01 BIS ANZFI):              
           REPLACE  ==:ANZFI:==  BY  ==28==                                     
      **** ** PORTOGRUPPEN:                                                     
                    ==:ERR:==    BY  =='01'==                                   
                    ==:KST:==    BY  =='02'==                                   
                    ==:NKV:==    BY  =='03'==                                   
                    ==:HND:==    BY  =='04'==                                   
                    ==:PST:==    BY  =='05'==                                   
                    ==:EUR:==    BY  =='06'==                                   
                    ==:UPT:==    BY  =='07'==                                   
                    ==:SON:==    BY  =='08'==                                   
                    ==:EXP:==    BY  =='09'==                                   
                    ==:KGL:==    BY  =='10'==                                   
                    ==:NGK:==    BY  =='11'==.                                  
                                                                                
      *                       *  INPUT- & OUTPUT-DD-NAMEN                       
           05  HF-I-DDN                PIC  X(008).                             
           05  HF-O-DDN                PIC  X(008).                             
                                                                                
           05  HF-COLD-ZEILE           PIC  X(180).                             
                                                                                
      *                       *  GRUWE-VERGLEICHS-FELDER:                       
      *                       *  +) REPORT-ID                                   
           05  HF-RPID-ALT             PIC  X(026).                             
      *                       *  +) PLZ                                         
           05  HF-PLZ-ALT              PIC  X(008).                             
           05  FILLER            REDEFINES  HF-PLZ-ALT.                         
             10  HF-GSNR-ALT           PIC  X(004).                             
             10  FILLER                PIC  X(004).                             
      *                       *  +) GRUPPE                                      
           05  HF-GRUPPE-ALT           PIC  X(002).                             
      *                       *  +) SEITE                                       
           05  HF-SEITE-ALT            PIC S9(005)V     PACKED-DECIMAL.         
      *                       *  +) ZEILEN-NUMMER (Y-POSITION)                  
           05  HF-YPOS-ALT             PIC S9(005)V     PACKED-DECIMAL.         
      *                       *  +) ANFANGS-POS HORIZONTALE LINIE               
           05  HF-H-ANFPOS             PIC S9(003)V     PACKED-DECIMAL.         
                                                                                
           05  HF-YDIF                 PIC S9(003)V     PACKED-DECIMAL.         
           05  HF-GRUPPE-3             PIC  X(003).                             
                                                                                
           05  HF-GRU-ZAEHLER.                                                  
             10  HF-ZAE-PST            PIC  9(005).                             
             10  HF-ZAE-UPT            PIC  9(005).                             
             10  HF-ZAE-EUR            PIC  9(005).                             
             10  HF-ZAE-SON            PIC  9(005).                             
             10  HF-ZAE-EXP            PIC  9(005).                             
                                                                                
      *                       *  BANNER-STRING (+1 ASA-CHARACTER)               
           05  HF-BANNER-STR.                                                   
      **** ASA-CHARACTER:                                                       
             10  FILLER                PIC  X(001)      VALUE SPACES.           
      **** BANNER-STRING:                                                       
             10  FILLER                PIC  X(005)      VALUE ALL '#'.          
             10  HF-BANNER-ART         PIC  X(003).                             
             10  FILLER                PIC  X(002)      VALUE ALL '#'.          
             10  HF-BANNER-INST        PIC  X(001).                             
             10  FILLER                PIC  X(001)      VALUE ALL '#'.          
             10  FILLER                PIC  X(001)      VALUE     '1'.          
             10  FILLER                PIC  X(005)      VALUE ALL '#'.          
                                                                                
             10  HF-BANNER-LID.                                                 
               15  HF-BANNER-LID-PROG  PIC  X(008).                             
               15  HF-BANNER-LID-FMT   PIC  X(004).                             
                                                                                
             10  HF-BANNER-GSNR        PIC  X(004)      VALUE ALL '#'.          
             10  FILLER          REDEFINES  HF-BANNER-GSNR.                     
               15  FILLER              PIC  X(003).                             
               15  HF-BANNER-GSNR-4    PIC  X(001).                             
                                                                                
             10  FILLER                PIC  X(039)      VALUE ALL '#'.          
             10  HF-BANNER-DRUCKER     PIC  X(015).                             
             10  FILLER                PIC  X(004)      VALUE ALL '#'.          
             10  HF-BANNER-DR-KZ       PIC  X(001).                             
             10  HF-BANNER-ANZ         PIC  X(002)      VALUE '01'.             
             10  FILLER                PIC  X(021)      VALUE ALL '#'.          
             10  FILLER                PIC  X(005)      VALUE '2775Z'.          
             10  HF-BANNER-DOCFMT      PIC  X(001).                             
             10  FILLER                PIC  X(007)      VALUE ALL '#'.          
             10  HF-BANNER-VA          PIC  X(003)      VALUE ALL '#'.          
                                                                                
      *      ITBC-41640                                                         
             10  HF-BANNER-USERNAME    PIC  X(016)      VALUE SPACES.           
                                                                                
           05  FILLER            REDEFINES  HF-BANNER-STR                       
                                       PIC  X(149).                             
                                                                                
           05  HF-ANF-BANNER           PIC  X(149).                             
           SKIP3                                                                
           SKIP3                                                                
      *                       *  KONSTANTE                                      
           05  KC-TRENN                PIC  X(001)      VALUE X'79'.            
           05  KC-LETZTE-ZEILE         PIC  X(003)                              
                                     VALUE  X'797979'.                          
                                                                                
           05  KC-BANNER-ANF           PIC  X(003)      VALUE 'KAA'.            
           05  KC-BANNER-END           PIC  X(003)      VALUE 'KEA'.            
           05  KC-BANNER-TRE           PIC  X(003)      VALUE 'TAA'.            
           EJECT                                                                
      *                                                                         
      ***      ALLGEMEINE PROGRAMMSCHALTER                                      
      *                                                                         
           SKIP2                                                                
       01  PROGRAMM-SCHALTER.                                                   
                                                                                
           05  HF-INST                 PIC  X(002).                             
             88  INST-00             VALUE '0'.                                 
             88  INST-10             VALUE 'P'.                                 
             88  INST-01             VALUE '1'.                                 
             88  INST-09             VALUE '9'.                                 
                                                                                
           05  HF-FILE-ART             PIC  X(001).                             
             88  FILE-AUTOMATISCH    VALUE 'A'.                                 
             88  FILE-MANUELL        VALUE 'M'.                                 
             88  FILE-FAX            VALUE 'F'.                                 
             88  FILE-PDF            VALUE 'P'.                                 
             88  FILE-ELBE           VALUE 'E'.                                 
                                                                                
           05  HF-PAPIER-FMT           PIC  X(001).                             
             88  A4-HOCH             VALUE 'H'.                                 
             88  A4-QUER             VALUE 'Q'.                                 
             88  A4-NEIN             VALUE  SPACES.                             
                                                                                
           05  HF-COLD-JN              PIC  X(001).                             
             88  COLD-J              VALUE 'J'.                                 
             88  COLD-N              VALUE 'N'.                                 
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
      ***                                                                       
      ***      ** ACHTUNG: **                                                   
      ***      --------------                                                   
      ***      BEI ÄNDERUNG IST :ANZFI:, DAS HAUPTPROGRAMM UND                  
      ***                       "LESEN-EINXX" ANZUPASSEN!!                      
      *                                                                         
           SKIP2                                                                
       01  TAB-FILE-D.                                                          
                                                                                
           05  PIC  X(021)             VALUE  'EIN01   ,11, ,000,000'.          
           05  PIC  X(021)             VALUE  'EIN02   ,11, ,000,000'.          
           05  PIC  X(021)             VALUE  'EIN03   ,11, ,000,000'.          
           05  PIC  X(021)             VALUE  'EIN04   ,11, ,000,000'.          
           05  PIC  X(021)             VALUE  'EIN05   ,11, ,000,000'.          
           05  PIC  X(021)             VALUE  'EIN06   ,11, ,000,000'.          
           05  PIC  X(021)             VALUE  'EIN07   ,11, ,000,000'.          
           05  PIC  X(021)             VALUE  'EIN08   ,11, ,000,000'.          
           05  PIC  X(021)             VALUE  'EIN09   ,11, ,000,000'.          
           05  PIC  X(021)             VALUE  'EIN10   ,11, ,000,000'.          
           05  PIC  X(021)             VALUE  'EIN11   ,11, ,000,000'.          
           05  PIC  X(021)             VALUE  'EIN12   ,11, ,000,000'.          
           05  PIC  X(021)             VALUE  'EIN13   ,11, ,000,000'.          
           05  PIC  X(021)             VALUE  'EIN14   ,11, ,000,000'.          
           05  PIC  X(021)             VALUE  'EIN15   ,11, ,000,000'.          
           05  PIC  X(021)             VALUE  'EIN16   ,11, ,000,000'.          
           05  PIC  X(021)             VALUE  'EIN17   ,11, ,000,000'.          
           05  PIC  X(021)             VALUE  'EIN18   ,11, ,000,000'.          
           05  PIC  X(021)             VALUE  'EIN19   ,11, ,000,000'.          
           05  PIC  X(021)             VALUE  'EIN20   ,11, ,000,000'.          
           05  PIC  X(021)             VALUE  'EIN21   ,11, ,000,000'.          
           05  PIC  X(021)             VALUE  'EIN22   ,11, ,000,000'.          
           05  PIC  X(021)             VALUE  'EIN23   ,11, ,000,000'.          
           05  PIC  X(021)             VALUE  'EIN24   ,11, ,000,000'.          
           05  PIC  X(021)             VALUE  'EIN25   ,11, ,000,000'.          
           05  PIC  X(021)             VALUE  'EIN26   ,11, ,000,000'.          
           05  PIC  X(021)             VALUE  'EIN27   ,11, ,000,000'.          
           05  PIC  X(021)             VALUE  'EIN28   ,11, ,000,000'.          
           05  PIC  X(021)             VALUE  'AUS01   ,31,V,000,000'.          
           05  PIC  X(021)             VALUE  'AUS02   ,31,V,000,000'.          
           05  PIC  X(021)             VALUE  'AUS03   ,31,V,000,000'.          
           05  PIC  X(021)             VALUE  'AUS04   ,31,V,000,000'.          
           05  PIC  X(021)             VALUE  'AUS05   ,31,V,000,000'.          
           05  PIC  X(021)             VALUE  'AUS06   ,31,V,000,000'.          
           05  PIC  X(021)             VALUE  'AUS07   ,31,V,000,000'.          
           05  PIC  X(021)             VALUE  'AUS08   ,31,V,000,000'.          
           05  PIC  X(021)             VALUE  'AUS09   ,31,V,000,000'.          
           05  PIC  X(021)             VALUE  'AUS10   ,31,V,000,000'.          
           05  PIC  X(021)             VALUE  'AUS11   ,31,V,000,000'.          
           05  PIC  X(021)             VALUE  'AUS12   ,31,V,000,000'.          
           05  PIC  X(021)             VALUE  'AUS13   ,31,V,000,000'.          
           05  PIC  X(021)             VALUE  'AUS14   ,31,V,000,000'.          
           05  PIC  X(021)             VALUE  'AUS15   ,31,V,000,000'.          
           05  PIC  X(021)             VALUE  'AUS16   ,31,V,000,000'.          
           05  PIC  X(021)             VALUE  'AUS17   ,31,V,000,000'.          
           05  PIC  X(021)             VALUE  'AUS18   ,31,V,000,000'.          
           05  PIC  X(021)             VALUE  'AUS19   ,31,V,000,000'.          
           05  PIC  X(021)             VALUE  'AUS20   ,31,V,000,000'.          
           05  PIC  X(021)             VALUE  'AUS21   ,31,V,000,000'.          
           05  PIC  X(021)             VALUE  'AUS22   ,31,V,000,000'.          
           05  PIC  X(021)             VALUE  'AUS23   ,31,V,000,000'.          
           05  PIC  X(021)             VALUE  'AUS24   ,31,V,000,000'.          
           05  PIC  X(021)             VALUE  'AUS25   ,31,V,000,000'.          
           05  PIC  X(021)             VALUE  'AUS26   ,31,V,000,000'.          
           05  PIC  X(021)             VALUE  'AUS27   ,31,V,000,000'.          
           05  PIC  X(021)             VALUE  'AUS28   ,31,V,000,000'.          
                                                                                
           SKIP2                                                                
           SKIP2                                                                
       01  TAB-FILE-H.                                                          
                                                                                
           05  TAB-FILE-MAX            PIC  9(008)      BINARY                  
                                                        VALUE  ZERO.            
      **** *** HILFS-INDEX:                                                     
           05  TFI-IDX                 PIC  9(008)      BINARY                  
                                                        VALUE  ZERO.            
           EJECT                                                                
      *                                                                         
      ***      STATUS-CODES FÜR PRÜFEN DATEI-ZUGRIFFE                           
      *                                                                         
           SKIP2                                                                
       01  STATUS-CODES.                                                        
           SKIP2                                                                
           05  EINXX-STATUS            PIC  X(001)      VALUE '0'.              
             88  EINXX-OKAY            VALUE  '0'.                              
             88  EINXX-EOF             VALUE  '1'.                              
             88  EINXX-NOT             VALUE  '2'.                              
             88  EINXX-DUP             VALUE  '3'.                              
             88  EINXX-NOK             VALUE  '1' THRU '9'.                     
           EJECT                                                                
      *                                                                         
      ***      S T R U K T U R  -  B E S C H R E I B U N G                      
      *                                                                         
           SKIP3                                                                
      *                                                                         
      ***      EINXX - ALLGEMEINER EINGABEBEREICH FÜR ALLE FILES                
      *                                                                         
           SKIP2                                                                
       01  EBERXX.                                                              
                                                                                
           COPY  CWGSDR00.                                                      
           EJECT                                                                
      *                                                                         
      ***      WORKBEREICH FÜR ALLE EINGABEBESTÄNDE                             
      *                                                                         
           SKIP2                                                                
       01  EBER-W.                                                              
                                                                                
           05  EXX-GRUPPE              PIC  X(002).                             
                                                                                
           05  EXX-PLZ                 PIC  X(008).                             
                                                                                
           05  FILLER            REDEFINES  EXX-PLZ.                            
             10  EXX-GSNR              PIC  X(004).                             
                                                                                
             10  FILLER          REDEFINES  EXX-GSNR.                           
               15  FILLER              PIC  X(003).                             
               15  EXX-GSNR-4          PIC  X(001).                             
                                                                                
             10  FILLER                PIC  X(004).                             
                                                                                
           05  EXX-BELEGTYP            PIC  X(004).                             
           05  EXX-VERSANDART          PIC  X(002).                             
           05  EXX-DNR                 PIC S9(011)V     PACKED-DECIMAL.         
           05  EXX-REPORT-ID           PIC  X(026).                             
           05  EXX-SEITE               PIC S9(005)V     PACKED-DECIMAL.         
           05  EXX-YPOS                PIC S9(003)V     PACKED-DECIMAL.         
           05  EXX-XPOS                PIC S9(003)V     PACKED-DECIMAL.         
                                                                                
           05  EXX-BO-KZ               PIC  X(001).                             
             88  EXX-BATCH           VALUE 'B'.                                 
             88  EXX-ONLINE          VALUE 'O'.                                 
                                                                                
           05  EXX-DRUCKER             PIC  X(015).                             
      *    ITBC-41640                                                           
           05  EXX-USERNAME            PIC  X(016).                             
                                                                                
           05  EXX-FILE                PIC  X(002).                             
                                                                                
           05  EXX-FORMAT              PIC  X(016).                             
           05  FILLER            REDEFINES  EXX-FORMAT.                         
             10  EXX-F-01              PIC  X(001).                             
             10  EXX-F-02              PIC  X(001).                             
             10  EXX-F-03              PIC  X(001).                             
             10  EXX-F-04              PIC  X(001).                             
             10  EXX-F-05              PIC  X(001).                             
             10  EXX-F-06              PIC  X(001).                             
             10  EXX-F-07              PIC  X(001).                             
             10  EXX-F-08              PIC  X(001).                             
             10  EXX-F-09              PIC  X(001).                             
             10  EXX-F-10              PIC  X(001).                             
             10  EXX-F-11              PIC  X(001).                             
             10  EXX-F-12              PIC  X(001).                             
             10  EXX-F-13              PIC  X(001).                             
             10  EXX-F-14              PIC  X(001).                             
             10  EXX-F-15              PIC  X(001).                             
             10  EXX-F-16              PIC  X(001).                             
                                                                                
           05  EXX-SPRACHE             PIC  X(001).                             
                                                                                
           05  EXX-UGB                 PIC  X(004).                             
             88  EXX-UGB-DUPLIKAT    VALUE 'AUFB'.                              
                                                                                
           05  EXX-TEXT                PIC  X(180).                             
           05  FILLER            REDEFINES  EXX-TEXT.                           
             10  EXX-ADR               PIC  X(029).                             
             10  EXX-XFF               PIC  X(002).                             
               88  EXX-XFF-J         VALUE  X'FFFF'.                            
             10  FILLER                PIC  X(149).                             
           EJECT                                                                
      *                                                                         
      ***      AUS01..AUS28 - PAPYRUS-DRUCKDATEN (ALLE FILES)                   
      *                                                                         
           SKIP2                                                                
       01  ABERXX.                                                              
                                                                                
           COPY  CWGSDR05.                                                      
           EJECT                                                                
      *                                                                         
      ***      E X T E R N E   D A T E N                                        
      *                                                                         
           SKIP3                                                                
       LINKAGE SECTION.                                                         
           SKIP3                                                                
      *                                                                         
      ***      D C F I L E 0 0  -  B E S C H R E I B U N G                      
      *                                                                         
           SKIP2                                                                
       01  TAB-FILE-S.                                                          
                                                                                
           05  TAB-FILE                OCCURS           1 TO 70                 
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
      *                                                                         
      ***      H A U P T P R O G R A M M                                        
      *                                                                         
           SKIP3                                                                
       HAUPTPROGRAMM                                                            
           SECTION.                                                             
                                                                                
           PERFORM    VORLAUF                                                   
                                                                                
      **** ** VA. NACHEINANDER FÜR ALLE 28 FILE-PAARE <EINXX / AUSXX>           
      **** ** (AUSXX KOMMT IMMER GENAU 28 POSITIONEN NACH EINXX):               
           PERFORM    WITH TEST    BEFORE                                       
           VARYING    TFI-IDX      FROM 1 BY 1                                  
           UNTIL      TFI-IDX >    :ANZFI:                                      
                                                                                
             MOVE     TFI-DDN(TFI-IDX)            TO  HF-I-DDN                  
             MOVE     TFI-DDN(TFI-IDX + :ANZFI:)  TO  HF-O-DDN                  
                                                                                
             PERFORM  VERARBEITUNG-PRO-FILE                                     
                                                                                
           END-PERFORM                                                          
                                                                                
                                                                                
           PERFORM    SCHLUSSROUTINE                                            
           MOVE       ZEROES                      TO  RETURN-CODE               
           STOP       RUN.                                                      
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
                                                                                
           .                                                                    
                                                                                
       VORLAUF-END.                                                             
           EXIT.                                                                
           EJECT                                                                
      *                                                                         
      ***      HAUPT-VERARBEITUNG PRO FILE-PAAR <EINXX / AUSXX>                 
      *                                                                         
           SKIP2                                                                
       VERARBEITUNG-PRO-FILE                                                    
           SECTION.                                                             
                                                                                
           PERFORM        LESEN-EINXX                                           
                                                                                
           IF             EINXX-OKAY                                            
           THEN                                                                 
             PERFORM      ANFANGS-VA                                            
           END-IF                                                               
                                                                                
                                                                                
           PERFORM        WITH TEST  BEFORE                                     
           UNTIL          EINXX-NOK                                             
                                                                                
             PERFORM      VERARBEITUNG-PRO-DS                                   
                                                                                
             PERFORM      LESEN-EINXX                                           
                                                                                
             IF           EINXX-NOK                                             
             THEN                                                               
               PERFORM    ENDE-VA                                               
             END-IF                                                             
           END-PERFORM                                                          
                                                                                
           .                                                                    
                                                                                
       VERARBEITUNG-PRO-FILE-END.                                               
           EXIT.                                                                
           EJECT                                                                
      *                                                                         
      ***      VERARBEITUNGEN AM ANFANG DES EINGELESENEN FILES,                 
      ***      FALLS DATEN VORHANDEN                                            
      *                                                                         
           SKIP3                                                                
       ANFANGS-VA                                                               
           SECTION.                                                             
                                                                                
           INITIALIZE  HF-GRU-ZAEHLER                                           
                                                                                
      **** ** GRUWE ZU BEGINN: 'ALT'-FELDER AUF UNMÖGLICHEN WERT:               
           MOVE        LOW-VALUE   TO  HF-RPID-ALT                              
                                                                                
      **** ** KEIN GRUWE ZU BEGINN: 'ALT'-FELDER AUF EINGABE-WERT:              
           MOVE        EXX-GRUPPE  TO  HF-GRUPPE-ALT                            
           MOVE        EXX-PLZ     TO  HF-PLZ-ALT                               
                                                                                
           PERFORM     FILENAMEN-DECODIEREN                                     
                                                                                
           IF          EXX-ONLINE                                               
           THEN                                                                 
             MOVE     'AUS01'      TO  HF-O-DDN                                 
           END-IF                                                               
                                                                                
           PERFORM     AUSGEBEN-ANF-BANNER                                      
                                                                                
           .                                                                    
                                                                                
       ANFANGS-VA-END.                                                          
           EXIT.                                                                
           EJECT                                                                
      *                                                                         
      ***      VERARBEITUNG PRO EINGELESENEM DATENSATZ                          
      *                                                                         
           SKIP3                                                                
       VERARBEITUNG-PRO-DS                                                      
           SECTION.                                                             
                                                                                
           PERFORM     GRUWE-REPORT-ID                                          
           PERFORM     GRUWE-SEITE                                              
                                                                                
           INITIALIZE  ABERXX                                                   
                                                                                
      **** ** BEI H-LINIE -> ABWEICHENDE VERARBEITUNG:                          
           EVALUATE    EXX-F-05  ALSO  HF-H-ANFPOS  ALSO  TRUE                  
           WHEN        '1'       ALSO  ZERO         ALSO  ANY                   
             MOVE      EXX-XPOS    TO  HF-H-ANFPOS                              
                                                                                
           WHEN        '1'       ALSO  ANY          ALSO  ANY                   
             PERFORM   BEF-FORMAT                                               
             PERFORM   ZEILENVORSCHUB                                           
             PERFORM   BEF-H-LINIE                                              
             MOVE      ZERO        TO  HF-H-ANFPOS                              
                                                                                
             PERFORM   WRITE-AUSXX                                              
                                                                                
           WHEN        ANY       ALSO  ANY          ALSO                        
                                              EXX-FORMAT = 'BARCODE'            
             PERFORM   BEF-BARC                                                 
             PERFORM   WRITE-AUSXX                                              
                                                                                
           WHEN        ANY       ALSO  ANY          ALSO  COLD-J                
             PERFORM   BEF-COLD                                                 
             PERFORM   WRITE-AUSXX                                              
             MOVE      SDR05-TEXT  TO  HF-COLD-ZEILE                            
                                                                                
           WHEN        OTHER                                                    
             PERFORM   BEF-FORMAT                                               
             PERFORM   ZEILENVORSCHUB                                           
             PERFORM   BEF-TEXT                                                 
                                                                                
             PERFORM   WRITE-AUSXX                                              
           END-EVALUATE                                                         
                                                                                
           .                                                                    
                                                                                
       VERARBEITUNG-PRO-DS-END.                                                 
           EXIT.                                                                
           EJECT                                                                
      *                                                                         
      ***      VERARBEITUNGEN AM ENDE DES EINGELESENEN FILES,                   
      ***      FALLS DATEN VORHANDEN                                            
      *                                                                         
           SKIP3                                                                
       ENDE-VA                                                                  
           SECTION.                                                             
                                                                                
           PERFORM    LETZTE-ZEILE                                              
                                                                                
           IF         EXX-BATCH                                                 
           THEN                                                                 
             PERFORM  AUSGEBEN-GRU-ZAEHLER                                      
           END-IF                                                               
                                                                                
           PERFORM    AUSGEBEN-END-BANNER                                       
                                                                                
           .                                                                    
                                                                                
       ENDE-VA-END.                                                             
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
      **** ************************************************************         
      ****                                                                      
      ***      DETAIL-VERARBEITUNGEN                                            
      ****                                                                      
      **** ************************************************************         
           SKIP2                                                                
      *                                                                         
      ***      CHECK AUF GRUPPENWECHSEL: NEUE REPORT-ID ?                       
      *                                                                         
           SKIP2                                                                
       GRUWE-REPORT-ID                                                          
           SECTION.                                                             
                                                                                
           IF           EXX-REPORT-ID  NOT =  HF-RPID-ALT                       
           THEN                                                                 
             PERFORM    LETZTE-ZEILE                                            
                                                                                
             PERFORM    NEUE-REPORT-ID                                          
                                                                                
             EVALUATE   TRUE                                                    
      **** KEIN STEUERBELEG, TRENNBANNER BEI ONLINE:                            
             WHEN       EXX-ONLINE                                              
               CONTINUE                                                         
                                                                                
             WHEN       FILE-AUTOMATISCH                                        
             WHEN       FILE-FAX                                                
             WHEN       FILE-PDF                                                
             WHEN       FILE-ELBE                                               
               PERFORM  GRUWE-STEUERBELEG                                       
                                                                                
             WHEN       OTHER                                                   
               PERFORM  GRUWE-TRENNBANNER                                       
             END-EVALUATE                                                       
                                                                                
             MOVE       EXX-REPORT-ID  TO     HF-RPID-ALT                       
                                                                                
             IF         EXX-GRUPPE     NOT =  HF-GRUPPE-ALT                     
             THEN                                                               
               MOVE     EXX-GRUPPE     TO     HF-GRUPPE-ALT                     
             END-IF                                                             
                                                                                
             IF         EXX-PLZ        NOT =  HF-PLZ-ALT                        
             THEN                                                               
               MOVE     EXX-PLZ        TO     HF-PLZ-ALT                        
             END-IF                                                             
                                                                                
           END-IF                                                               
                                                                                
           .                                                                    
                                                                                
       GRUWE-REPORT-ID-END.                                                     
           EXIT.                                                                
           EJECT                                                                
      *                                                                         
      ***      CHECK AUF GRUPPENWECHSEL: AUSGABE STEUERBELEG ?                  
      *                                                                         
           SKIP2                                                                
       GRUWE-STEUERBELEG                                                        
           SECTION.                                                             
                                                                                
           EVALUATE   TRUE                                                      
           WHEN       HF-RPID-ALT       =  LOW-VALUE                            
           WHEN      (EXX-GRUPPE    NOT =  HF-GRUPPE-ALT)                       
           AND NOT                                                              
               (     (HF-GRUPPE-ALT     =  :PST: OR :UPT:)                      
                 AND (EXX-GRUPPE        =  :PST: OR :UPT:)                      
               )                                                                
                                                                                
             PERFORM  AUSGEBEN-STEUERBELEG                                      
                                                                                
           END-EVALUATE                                                         
                                                                                
           .                                                                    
                                                                                
       GRUWE-STEUERBELEG-END.                                                   
           EXIT.                                                                
           EJECT                                                                
      *                                                                         
      ***      CHECK AUF GRUPPENWECHSEL: AUSGABE TRENNBANNER ?                  
      *                                                                         
           SKIP2                                                                
       GRUWE-TRENNBANNER                                                        
           SECTION.                                                             
                                                                                
           EVALUATE   TRUE                                                      
           WHEN       HF-RPID-ALT     =  LOW-VALUE                              
           WHEN      (EXX-GRUPPE  NOT =  HF-GRUPPE-ALT),                        
           WHEN      (EXX-GRUPPE      = :ERR: OR :KST: OR                       
                                        :NKV: OR :NGK:)                         
           AND       (EXX-GSNR    NOT =  HF-GSNR-ALT)                           
                                                                                
             PERFORM  AUSGEBEN-TRENNBANNER                                      
                                                                                
           WHEN      OTHER                                                      
             CONTINUE                                                           
           END-EVALUATE                                                         
                                                                                
           .                                                                    
                                                                                
       GRUWE-TRENNBANNER-END.                                                   
           EXIT.                                                                
           EJECT                                                                
      *                                                                         
      ***      AKTIONEN BEI NEUER REPORT-ID                                     
      *                                                                         
           SKIP2                                                                
       NEUE-REPORT-ID                                                           
           SECTION.                                                             
                                                                                
           MOVE      ZERO    TO  HF-H-ANFPOS                                    
      **** ** AUF JEDEN FALL NEUE SEITE: SEITE-ALT AUF UNMÖGLICHEN WERT         
           MOVE      -1      TO  HF-SEITE-ALT                                   
                                                                                
           MOVE      SPACES  TO  HF-COLD-ZEILE                                  
                                                                                
           EVALUATE  EXX-GRUPPE                                                 
           WHEN     :PST:                                                       
             ADD     1       TO  HF-ZAE-PST                                     
                                                                                
           WHEN     :EUR:                                                       
             ADD     1       TO  HF-ZAE-EUR                                     
                                                                                
           WHEN     :UPT:                                                       
             ADD     1       TO  HF-ZAE-UPT                                     
                                                                                
           WHEN     :SON:                                                       
             ADD     1       TO  HF-ZAE-SON                                     
                                                                                
           WHEN     :EXP:                                                       
             ADD     1       TO  HF-ZAE-EXP                                     
                                                                                
           WHEN      OTHER       CONTINUE                                       
           END-EVALUATE                                                         
                                                                                
           .                                                                    
                                                                                
       NEUE-REPORT-ID-END.                                                      
           EXIT.                                                                
           EJECT                                                                
      *                                                                         
      ***      CHECK AUF GRUPPENWECHSEL: NEUE SEITE ?                           
      *                                                                         
           SKIP2                                                                
       GRUWE-SEITE                                                              
           SECTION.                                                             
                                                                                
           IF         EXX-SEITE  NOT =  HF-SEITE-ALT                            
           THEN                                                                 
             PERFORM  NEUE-SEITE                                                
                                                                                
             MOVE     EXX-SEITE   TO    HF-SEITE-ALT                            
                                                                                
             PERFORM  CHK-COLD-NEUE-SEITE                                       
           END-IF                                                               
                                                                                
           .                                                                    
                                                                                
       GRUWE-SEITE-END.                                                         
           EXIT.                                                                
           EJECT                                                                
      *                                                                         
      ***      NACH LETZTER ZEILE DES REPORTS -> EIN KENNZ. LIEFERN             
      *                                                                         
           SKIP2                                                                
       LETZTE-ZEILE                                                             
           SECTION.                                                             
                                                                                
           IF            HF-RPID-ALT   NOT =  LOW-VALUE                         
           THEN                                                                 
             INITIALIZE  ABERXX                                                 
             MOVE        KC-LETZTE-ZEILE  TO  SDR05-TEXT                        
             PERFORM     WRITE-AUSXX                                            
           END-IF                                                               
                                                                                
           .                                                                    
                                                                                
       LETZTE-ZEILE-END.                                                        
           EXIT.                                                                
           EJECT                                                                
      *                                                                         
      ***      COLD-ZEILE BEFÜLLEN                                              
      *                                                                         
           SKIP2                                                                
       BEF-BARC                                                                 
           SECTION.                                                             
                                                                                
      **** ANALOG COLD-ZEILE, NUR 'BARCODE' STATT '???????'                     
           MOVE 'B'        TO  SDR05-SPRACHE                                    
           MOVE 'A'        TO  SDR05-KENNZ2                                     
           MOVE 'R'        TO  SDR05-KENNZ3                                     
           MOVE 'C'        TO  SDR05-KENNZ4                                     
           MOVE 'O'        TO  SDR05-KENNZ5                                     
           MOVE 'D'        TO  SDR05-KENNZ6                                     
           MOVE 'E'        TO  SDR05-KENNZ7                                     
                                                                                
           MOVE  EXX-TEXT  TO  SDR05-TEXT                                       
                                                                                
           .                                                                    
                                                                                
       BEF-BARC-END.                                                            
           EXIT.                                                                
           EJECT                                                                
      *                                                                         
      ***      COLD-ZEILE BEFÜLLEN                                              
      *                                                                         
           SKIP2                                                                
       BEF-COLD                                                                 
           SECTION.                                                             
                                                                                
           MOVE  ALL '?'   TO  SDR05-SPRACHE                                    
                               SDR05-KENNZ2                                     
                               SDR05-KENNZ3                                     
                               SDR05-KENNZ4                                     
                               SDR05-KENNZ5                                     
                               SDR05-KENNZ6                                     
                               SDR05-KENNZ7                                     
                                                                                
           MOVE  EXX-TEXT  TO  SDR05-TEXT                                       
                                                                                
           SET   COLD-N    TO  TRUE                                             
                                                                                
           .                                                                    
                                                                                
       BEF-COLD-END.                                                            
           EXIT.                                                                
           EJECT                                                                
      *                                                                         
      ***      FORMAT-KENNZEICHEN BEFÜLLEN                                      
      *                                                                         
           SKIP2                                                                
       BEF-FORMAT                                                               
           SECTION.                                                             
                                                                                
           MOVE      'D'   TO   SDR05-SPRACHE                                   
           MOVE      'C'   TO   SDR05-KENNZ7                                    
                                                                                
           IF        EXX-F-16  = '1'                                            
           THEN                                                                 
             MOVE    'F'   TO   SDR05-KENNZ2                                    
           ELSE                                                                 
             MOVE    'N'   TO   SDR05-KENNZ2                                    
           END-IF                                                               
                                                                                
           IF        EXX-F-15  = '1'                                            
           THEN                                                                 
             MOVE    'K'   TO   SDR05-KENNZ3                                    
           ELSE                                                                 
             MOVE    'N'   TO   SDR05-KENNZ3                                    
           END-IF                                                               
                                                                                
           IF        EXX-F-14  = '1'                                            
           THEN                                                                 
             MOVE    'U'   TO  SDR05-KENNZ4                                     
           ELSE                                                                 
             MOVE    'N'   TO  SDR05-KENNZ4                                     
           END-IF                                                               
                                                                                
           EVALUATE  EXX-F-13  ALSO  EXX-F-12                                   
           WHEN      '1'       ALSO  '0'                                        
           WHEN      '1'       ALSO  '1'                                        
             MOVE    '0'   TO  SDR05-KENNZ5                                     
           WHEN      '0'       ALSO  '0'                                        
             MOVE    '2'   TO  SDR05-KENNZ5                                     
           WHEN      '0'       ALSO  '1'                                        
             MOVE    '5'   TO  SDR05-KENNZ5                                     
           END-EVALUATE                                                         
                                                                                
           EVALUATE  EXX-F-11  ALSO  EXX-F-10                                   
           WHEN      '0'       ALSO  '0'                                        
             MOVE    'S'   TO  SDR05-KENNZ6                                     
           WHEN      '1'       ALSO  '0'                                        
             MOVE    'R'   TO  SDR05-KENNZ6                                     
           WHEN      '0'       ALSO  '1'                                        
             MOVE    'B'   TO  SDR05-KENNZ6                                     
           WHEN      '1'       ALSO  '1'                                        
             MOVE    'G'   TO  SDR05-KENNZ6                                     
           END-EVALUATE                                                         
                                                                                
           .                                                                    
                                                                                
       BEF-FORMAT-END.                                                          
           EXIT.                                                                
           EJECT                                                                
      *                                                                         
      ***      ZEILENVORSCHÜBE BERECHNEN & GGF. AUSGEBEN                        
      *                                                                         
           SKIP2                                                                
       ZEILENVORSCHUB                                                           
           SECTION.                                                             
                                                                                
           COMPUTE    HF-YDIF    =    EXX-YPOS - HF-YPOS-ALT                    
                                                                                
           PERFORM    WITH TEST       BEFORE                                    
           UNTIL      HF-YDIF   <=    3                                         
             MOVE     '-'       TO    SDR05-KENNZ1                              
             PERFORM  WRITE-AUSXX                                               
                                                                                
             SUBTRACT 3         FROM  HF-YDIF                                   
           END-PERFORM                                                          
                                                                                
           EVALUATE   HF-YDIF                                                   
           WHEN       ZERO                                                      
             MOVE     '+'       TO    SDR05-KENNZ1                              
           WHEN       1                                                         
             MOVE     SPACES    TO    SDR05-KENNZ1                              
           WHEN       2                                                         
             MOVE     '0'       TO    SDR05-KENNZ1                              
           WHEN       3                                                         
             MOVE     '-'       TO    SDR05-KENNZ1                              
           END-EVALUATE                                                         
                                                                                
           MOVE       EXX-YPOS  TO    HF-YPOS-ALT                               
                                                                                
           .                                                                    
                                                                                
       ZEILENVORSCHUB-END.                                                      
           EXIT.                                                                
           EJECT                                                                
      *                                                                         
      ***      HORIZONTALE LINIE: BEFÜLLEN TEXT-FELD                            
      *                                                                         
           SKIP2                                                                
       BEF-H-LINIE                                                              
           SECTION.                                                             
                                                                                
           IF         HF-H-ANFPOS  <=  EXX-XPOS                                 
           THEN                                                                 
             MOVE     SPACES       TO  SDR05-TEXT                               
             MOVE     ALL '_'                                                   
             TO       SDR05-TEXT(HF-H-ANFPOS :                                  
                                 EXX-XPOS - HF-H-ANFPOS + 1)                    
           END-IF                                                               
                                                                                
           .                                                                    
                                                                                
       BEF-H-LINIE-END.                                                         
           EXIT.                                                                
           EJECT                                                                
      *                                                                         
      ***      DRUCK-TEXT AN DER RICHTIGEN STELLE EINFÜGEN                      
      *                                                                         
           SKIP2                                                                
       BEF-TEXT                                                                 
           SECTION.                                                             
                                                                                
           MOVE    SPACES    TO  SDR05-TEXT                                     
                                                                                
           IF      EXX-XFF-J                                                    
           THEN                                                                 
             MOVE  EXX-ADR   TO  SDR05-TEXT(EXX-XPOS:)                          
           ELSE                                                                 
             MOVE  EXX-TEXT  TO  SDR05-TEXT(EXX-XPOS:)                          
           END-IF                                                               
                                                                                
           .                                                                    
                                                                                
       BEF-TEXT-END.                                                            
           EXIT.                                                                
           EJECT                                                                
      **** ************************************************************         
      ****                                                                      
      ***      HILFS- & TECHNISCHE ROUTINEN                                     
      ****                                                                      
      **** ************************************************************         
           SKIP2                                                                
      *                                                                         
      ***      LESEN EINXX UND IN WORKBEREICH STELLEN                           
      *                                                                         
           SKIP2                                                                
       LESEN-EINXX                                                              
           SECTION.                                                             
                                                                                
           PERFORM    READNEXT-EINXX                                            
                                                                                
           IF         EINXX-OKAY                                                
           THEN                                                                 
             PERFORM  BEF-WRK-AUS-EBERXX                                        
           END-IF                                                               
                                                                                
           .                                                                    
                                                                                
       LESEN-EINXX-END.                                                         
           EXIT.                                                                
           EJECT                                                                
      *                                                                         
      ***      EBERXX IN WORKBEREICH STELLEN                                    
      *                                                                         
           SKIP2                                                                
       BEF-WRK-AUS-EBERXX                                                       
           SECTION.                                                             
                                                                                
           MOVE  SDR00-GRUPPE      TO  EXX-GRUPPE                               
           MOVE  SDR00-PLZ         TO  EXX-PLZ                                  
           MOVE  SDR00-BELEGTYP    TO  EXX-BELEGTYP                             
           MOVE  SDR00-VERSANDART  TO  EXX-VERSANDART                           
           MOVE  SDR00-DNR         TO  EXX-DNR                                  
           MOVE  SDR00-REPORT-ID   TO  EXX-REPORT-ID                            
           MOVE  SDR00-SEITE       TO  EXX-SEITE                                
           MOVE  SDR00-YPOS        TO  EXX-YPOS                                 
           MOVE  SDR00-XPOS        TO  EXX-XPOS                                 
           MOVE  SDR00-BO-KZ       TO  EXX-BO-KZ                                
           MOVE  SDR00-DRUCKER     TO  EXX-DRUCKER                              
           MOVE  SDR00-FILE        TO  EXX-FILE                                 
           MOVE  SDR00-FORMAT      TO  EXX-FORMAT                               
           MOVE  SDR00-SPRACHE     TO  EXX-SPRACHE                              
           MOVE  SDR00-UGB         TO  EXX-UGB                                  
           MOVE  SDR00-TEXT        TO  EXX-TEXT                                 
      *    ITBC-41640                                                           
           MOVE  SDR00-USERNAME    TO  EXX-USERNAME                             
                                                                                
           PERFORM                 KORR-EXX-NUM                                 
                                                                                
           .                                                                    
                                                                                
       BEF-WRK-AUS-EBERXX-END.                                                  
           EXIT.                                                                
           EJECT                                                                
      *                                                                         
      ***      NUMERISCHE WERTE EBERXX KORRIGIEREN                              
      *                                                                         
           SKIP2                                                                
       KORR-EXX-NUM                                                             
           SECTION.                                                             
                                                                                
      **** SEITE 0 BEDEUTET COLD-STEUERDATENSATZ:                               
           IF      EXX-SEITE   =  ZERO                                          
           THEN                                                                 
             SET   COLD-J     TO  TRUE                                          
           END-IF                                                               
                                                                                
           IF      EXX-SEITE  <=  ZERO                                          
           THEN                                                                 
             MOVE  1          TO  EXX-SEITE                                     
           END-IF                                                               
                                                                                
           IF      EXX-YPOS   <=  ZERO                                          
           THEN                                                                 
             MOVE  1          TO  EXX-YPOS                                      
           END-IF                                                               
                                                                                
           IF      EXX-XPOS   <=  ZERO                                          
           THEN                                                                 
             MOVE  1          TO  EXX-XPOS                                      
           END-IF                                                               
                                                                                
           .                                                                    
                                                                                
       KORR-EXX-NUM-END.                                                        
           EXIT.                                                                
           EJECT                                                                
      *                                                                         
      ***      FILENAMEN IN VERSCHIEDENE EIGENSCHAFTEN DECODIEREN               
      *                                                                         
           SKIP3                                                                
       FILENAMEN-DECODIEREN                                                     
           SECTION.                                                             
                                                                                
           EVALUATE  EXX-FILE                                                   
           WHEN      '01'                                                       
             SET     FILE-AUTOMATISCH  TO  TRUE                                 
             SET     INST-00           TO  TRUE                                 
             SET     A4-HOCH           TO  TRUE                                 
                                                                                
           WHEN      '02'                                                       
             SET     FILE-AUTOMATISCH  TO  TRUE                                 
             SET     INST-10           TO  TRUE                                 
             SET     A4-HOCH           TO  TRUE                                 
                                                                                
           WHEN      '03'                                                       
             SET     FILE-AUTOMATISCH  TO  TRUE                                 
             SET     INST-01           TO  TRUE                                 
             SET     A4-HOCH           TO  TRUE                                 
                                                                                
           WHEN      '04'                                                       
             SET     FILE-AUTOMATISCH  TO  TRUE                                 
             SET     INST-09           TO  TRUE                                 
             SET     A4-HOCH           TO  TRUE                                 
                                                                                
           WHEN      '05'                                                       
             SET     FILE-AUTOMATISCH  TO  TRUE                                 
             SET     INST-00           TO  TRUE                                 
             SET     A4-QUER           TO  TRUE                                 
                                                                                
           WHEN      '06'                                                       
             SET     FILE-AUTOMATISCH  TO  TRUE                                 
             SET     INST-10           TO  TRUE                                 
             SET     A4-QUER           TO  TRUE                                 
                                                                                
           WHEN      '07'                                                       
             SET     FILE-AUTOMATISCH  TO  TRUE                                 
             SET     INST-01           TO  TRUE                                 
             SET     A4-QUER           TO  TRUE                                 
                                                                                
           WHEN      '08'                                                       
             SET     FILE-AUTOMATISCH  TO  TRUE                                 
             SET     INST-09           TO  TRUE                                 
             SET     A4-QUER           TO  TRUE                                 
                                                                                
           WHEN      '09'                                                       
             SET     FILE-MANUELL      TO  TRUE                                 
             SET     INST-00           TO  TRUE                                 
             SET     A4-HOCH           TO  TRUE                                 
                                                                                
           WHEN      '10'                                                       
             SET     FILE-MANUELL      TO  TRUE                                 
             SET     INST-10           TO  TRUE                                 
             SET     A4-HOCH           TO  TRUE                                 
                                                                                
           WHEN      '11'                                                       
             SET     FILE-MANUELL      TO  TRUE                                 
             SET     INST-01           TO  TRUE                                 
             SET     A4-HOCH           TO  TRUE                                 
                                                                                
           WHEN      '12'                                                       
             SET     FILE-MANUELL      TO  TRUE                                 
             SET     INST-09           TO  TRUE                                 
             SET     A4-HOCH           TO  TRUE                                 
                                                                                
           WHEN      '13'                                                       
             SET     FILE-MANUELL      TO  TRUE                                 
             SET     INST-00           TO  TRUE                                 
             SET     A4-QUER           TO  TRUE                                 
                                                                                
           WHEN      '14'                                                       
             SET     FILE-MANUELL      TO  TRUE                                 
             SET     INST-10           TO  TRUE                                 
             SET     A4-QUER           TO  TRUE                                 
                                                                                
           WHEN      '15'                                                       
             SET     FILE-MANUELL      TO  TRUE                                 
             SET     INST-01           TO  TRUE                                 
             SET     A4-QUER           TO  TRUE                                 
                                                                                
           WHEN      '16'                                                       
             SET     FILE-MANUELL      TO  TRUE                                 
             SET     INST-09           TO  TRUE                                 
             SET     A4-QUER           TO  TRUE                                 
                                                                                
           WHEN      '17'                                                       
             SET     FILE-FAX          TO  TRUE                                 
             SET     INST-00           TO  TRUE                                 
             SET     A4-NEIN           TO  TRUE                                 
                                                                                
           WHEN      '18'                                                       
             SET     FILE-FAX          TO  TRUE                                 
             SET     INST-10           TO  TRUE                                 
             SET     A4-NEIN           TO  TRUE                                 
                                                                                
           WHEN      '19'                                                       
             SET     FILE-FAX          TO  TRUE                                 
             SET     INST-01           TO  TRUE                                 
             SET     A4-NEIN           TO  TRUE                                 
                                                                                
           WHEN      '20'                                                       
             SET     FILE-FAX          TO  TRUE                                 
             SET     INST-09           TO  TRUE                                 
             SET     A4-NEIN           TO  TRUE                                 
                                                                                
           WHEN      '21'                                                       
             SET     FILE-PDF          TO  TRUE                                 
             SET     INST-00           TO  TRUE                                 
             SET     A4-NEIN           TO  TRUE                                 
                                                                                
           WHEN      '22'                                                       
             SET     FILE-PDF          TO  TRUE                                 
             SET     INST-10           TO  TRUE                                 
             SET     A4-NEIN           TO  TRUE                                 
                                                                                
           WHEN      '23'                                                       
             SET     FILE-PDF          TO  TRUE                                 
             SET     INST-01           TO  TRUE                                 
             SET     A4-NEIN           TO  TRUE                                 
                                                                                
           WHEN      '24'                                                       
             SET     FILE-PDF          TO  TRUE                                 
             SET     INST-09           TO  TRUE                                 
             SET     A4-NEIN           TO  TRUE                                 
                                                                                
           WHEN      '25'                                                       
             SET     FILE-ELBE         TO  TRUE                                 
             SET     INST-00           TO  TRUE                                 
             SET     A4-NEIN           TO  TRUE                                 
                                                                                
           WHEN      '26'                                                       
             SET     FILE-ELBE         TO  TRUE                                 
             SET     INST-10           TO  TRUE                                 
             SET     A4-NEIN           TO  TRUE                                 
                                                                                
           WHEN      '27'                                                       
             SET     FILE-ELBE         TO  TRUE                                 
             SET     INST-01           TO  TRUE                                 
             SET     A4-NEIN           TO  TRUE                                 
                                                                                
           WHEN      '28'                                                       
             SET     FILE-ELBE         TO  TRUE                                 
             SET     INST-09           TO  TRUE                                 
             SET     A4-NEIN           TO  TRUE                                 
                                                                                
           WHEN      OTHER                                                      
             PERFORM ERR-FILE-NR                                                
           END-EVALUATE                                                         
                                                                                
           .                                                                    
                                                                                
       FILENAMEN-DECODIEREN-END.                                                
           EXIT.                                                                
           EJECT                                                                
      *                                                                         
      ***      FALSCHER FILENAME                                                
      *                                                                         
           SKIP3                                                                
       ERR-FILE-NR                                                              
           SECTION.                                                             
                                                                                
           MOVE     SPACES     TO  MERRUEB                                      
           STRING  'ZWISCHENDATEN: FALSCHE FILE-NUMMER<' EXX-FILE '>'           
                    DELIMITED  BY  SIZE                                         
           INTO     MERRUEB                                                     
           PERFORM  MERRLOG                                                     
                                                                                
           PERFORM  PROGRAMM-ABBRUCH                                            
                                                                                
           .                                                                    
                                                                                
       ERR-FILE-NR-END.                                                         
           EXIT.                                                                
           EJECT                                                                
      *                                                                         
      ***      AUSGABE DES STEUERBELEGS                                         
      *                                                                         
           SKIP3                                                                
       AUSGEBEN-STEUERBELEG                                                     
           SECTION.                                                             
                                                                                
           PERFORM     UMSCHLUESSELN-GRUPPE                                     
                                                                                
           INITIALIZE  ABERXX                                                   
           MOVE       '1'         TO  SDR05-KENNZ1                              
                                                                                
           IF         (EXX-GRUPPE  = :KGL: OR :NGK:)                            
           THEN                                                                 
             STRING   'STEUERBELEG'                                             
                       KC-TRENN                                                 
                       HF-GRUPPE-3                                              
                       KC-TRENN                                                 
                       EXX-PLZ                                                  
                       KC-TRENN                                                 
                       DELIMITED  BY  SIZE                                      
             INTO      SDR05-TEXT                                               
                                                                                
           ELSE                                                                 
             STRING   'STEUERBELEG'                                             
                       KC-TRENN                                                 
                       HF-GRUPPE-3                                              
                       KC-TRENN                                                 
                       KC-TRENN                                                 
                       DELIMITED  BY  SIZE                                      
             INTO      SDR05-TEXT                                               
           END-IF                                                               
                                                                                
           PERFORM     WRITE-AUSXX                                              
                                                                                
           .                                                                    
                                                                                
       AUSGEBEN-STEUERBELEG-END.                                                
           EXIT.                                                                
           EJECT                                                                
      *                                                                         
      ***      AUSGABE DER GRUPPENZÄHLER                                        
      *                                                                         
           SKIP3                                                                
       AUSGEBEN-GRU-ZAEHLER                                                     
           SECTION.                                                             
                                                                                
           INITIALIZE  ABERXX                                                   
           MOVE       '1'         TO  SDR05-KENNZ1                              
                                                                                
           STRING     'KUVAN'                                                   
                       KC-TRENN                                                 
                       HF-ZAE-PST                                               
                       KC-TRENN                                                 
                       HF-ZAE-UPT                                               
                       KC-TRENN                                                 
                       HF-ZAE-EUR                                               
                       KC-TRENN                                                 
                       HF-ZAE-SON                                               
                       KC-TRENN                                                 
                       HF-ZAE-EXP                                               
                       KC-TRENN                                                 
                       DELIMITED  BY  SIZE                                      
           INTO        SDR05-TEXT                                               
                                                                                
           PERFORM     WRITE-AUSXX                                              
                                                                                
           .                                                                    
                                                                                
       AUSGEBEN-GRU-ZAEHLER-END.                                                
           EXIT.                                                                
           EJECT                                                                
      *                                                                         
      ***      AUSGABE DES ANFANGSBANNERS                                       
      *                                                                         
           SKIP3                                                                
       AUSGEBEN-ANF-BANNER                                                      
           SECTION.                                                             
                                                                                
           PERFORM  NEUE-SEITE                                                  
                                                                                
           MOVE     KC-BANNER-ANF  TO  HF-BANNER-ART                            
                                                                                
           MOVE     HF-INST        TO  HF-BANNER-INST                           
           MOVE     PROGNAME       TO  HF-BANNER-LID-PROG                       
                                                                                
      **** ACHTUNG: WHEN-ZWEIGE NICHT VERTAUSCHEN!                              
           EVALUATE TRUE         ALSO  TRUE                                     
           WHEN     FILE-ELBE    ALSO  EXX-BELEGTYP = 'DAKL'                    
             MOVE   'DAKP'         TO  HF-BANNER-LID-FMT                        
           WHEN     FILE-ELBE    ALSO  ANY                                      
             MOVE   'ELBE'         TO  HF-BANNER-LID-FMT                        
           WHEN     EXX-BATCH    ALSO  EXX-BELEGTYP = 'DAKL'                    
             MOVE   'DAKL'         TO  HF-BANNER-LID-FMT                        
      *T#137888.S                                                               
           WHEN     EXX-BATCH    ALSO  EXX-BELEGTYP = 'MARK'                    
             MOVE   'MARK'         TO  HF-BANNER-LID-FMT                        
           WHEN     EXX-BATCH    ALSO  EXX-BELEGTYP = 'VERF'                    
             MOVE   'VERF'         TO  HF-BANNER-LID-FMT                        
           WHEN     EXX-BATCH    ALSO  EXX-BELEGTYP = 'MAUE'                    
             MOVE   'MAUE'         TO  HF-BANNER-LID-FMT                        
      *T#137888.E                                                               
           WHEN     EXX-BATCH    ALSO  A4-HOCH                                  
             MOVE   '0001'         TO  HF-BANNER-LID-FMT                        
           WHEN     EXX-BATCH    ALSO  A4-QUER                                  
             MOVE   '0002'         TO  HF-BANNER-LID-FMT                        
           WHEN     EXX-ONLINE   ALSO  A4-HOCH                                  
             MOVE   '0011'         TO  HF-BANNER-LID-FMT                        
           WHEN     EXX-ONLINE   ALSO  A4-QUER                                  
             MOVE   '0012'         TO  HF-BANNER-LID-FMT                        
           WHEN     FILE-FAX     ALSO  ANY                                      
             MOVE   'FAX'          TO  HF-BANNER-LID-FMT                        
           WHEN     FILE-PDF     ALSO  ANY                                      
             MOVE   'PDF'          TO  HF-BANNER-LID-FMT                        
           WHEN     OTHER                                                       
             MOVE   SPACES         TO  HF-BANNER-LID-FMT                        
           END-EVALUATE                                                         
                                                                                
           EVALUATE TRUE                                                        
           WHEN     EXX-ONLINE                                                  
           WHEN     FILE-FAX                                                    
           WHEN     FILE-PDF                                                    
           WHEN     FILE-ELBE                                                   
             MOVE   'N'            TO  HF-BANNER-DR-KZ                          
           WHEN     OTHER                                                       
             MOVE   'Y'            TO  HF-BANNER-DR-KZ                          
           END-EVALUATE                                                         
                                                                                
           IF       EXX-ONLINE                                                  
           AND      EXX-UGB-DUPLIKAT                                            
           THEN                                                                 
             MOVE   '02'           TO  HF-BANNER-ANZ                            
           ELSE                                                                 
             MOVE   '01'           TO  HF-BANNER-ANZ                            
           END-IF                                                               
                                                                                
           MOVE     EXX-DRUCKER    TO  HF-BANNER-DRUCKER                        
                                                                                
      *    ITBC-41640                                                           
           MOVE     EXX-USERNAME   TO  HF-BANNER-USERNAME                       
                                                                                
                                                                                
           EVALUATE TRUE               ALSO  TRUE                               
           WHEN     FILE-AUTOMATISCH   ALSO  A4-HOCH                            
             MOVE   '0'            TO  HF-BANNER-DOCFMT                         
           WHEN     FILE-AUTOMATISCH   ALSO  A4-QUER                            
             MOVE   '1'            TO  HF-BANNER-DOCFMT                         
           WHEN     FILE-MANUELL       ALSO  A4-HOCH                            
             MOVE   '2'            TO  HF-BANNER-DOCFMT                         
           WHEN     FILE-MANUELL       ALSO  A4-QUER                            
             MOVE   '3'            TO  HF-BANNER-DOCFMT                         
           WHEN     FILE-FAX           ALSO  ANY                                
             MOVE   '4'            TO  HF-BANNER-DOCFMT                         
           WHEN     FILE-PDF           ALSO  ANY                                
             MOVE   '5'            TO  HF-BANNER-DOCFMT                         
      *### fachlichh klären: Welcher Wert muß bei ELBE gesetzt werden?          
           WHEN     FILE-ELBE          ALSO  ANY                                
             MOVE   '5'            TO  HF-BANNER-DOCFMT                         
      *###############################################################          
           END-EVALUATE                                                         
                                                                                
           MOVE     ALL '#'        TO  HF-BANNER-GSNR, HF-BANNER-VA             
                                                                                
           MOVE     HF-BANNER-STR  TO  ABERXX                                   
                                                                                
           PERFORM  WRITE-AUSXX                                                 
                                                                                
      **** ** MERKEN ANFANGSBANNER FÜR ANDERE BANNER:                           
           MOVE     HF-BANNER-STR  TO  HF-ANF-BANNER                            
                                                                                
           .                                                                    
                                                                                
       AUSGEBEN-ANF-BANNER-END.                                                 
           EXIT.                                                                
           EJECT                                                                
      *                                                                         
      ***      AUSGABE DES ENDE-BANNERS                                         
      *                                                                         
           SKIP3                                                                
       AUSGEBEN-END-BANNER                                                      
           SECTION.                                                             
                                                                                
           PERFORM  NEUE-SEITE                                                  
                                                                                
      **** WIR VERWENDEN DAS ANF-BANNER ALS AUSGANGSMATERIAL:                   
           MOVE     HF-ANF-BANNER  TO  HF-BANNER-STR                            
                                                                                
           MOVE     KC-BANNER-END  TO  HF-BANNER-ART                            
           MOVE     ALL '#'        TO  HF-BANNER-DRUCKER                        
                                                                                
           MOVE     HF-BANNER-STR  TO  ABERXX                                   
           PERFORM  WRITE-AUSXX                                                 
                                                                                
           .                                                                    
                                                                                
       AUSGEBEN-END-BANNER-END.                                                 
           EXIT.                                                                
           EJECT                                                                
      *                                                                         
      ***      AUSGABE DES TRENN-BANNERS                                        
      *                                                                         
           SKIP3                                                                
       AUSGEBEN-TRENNBANNER                                                     
           SECTION.                                                             
                                                                                
           PERFORM   NEUE-SEITE                                                 
                                                                                
      **** WIR VERWENDEN DAS ANF-BANNER ALS AUSGANGSMATERIAL:                   
           MOVE      HF-ANF-BANNER  TO   HF-BANNER-STR                          
                                                                                
           MOVE      KC-BANNER-TRE  TO   HF-BANNER-ART                          
                                                                                
           IF       (EXX-GRUPPE  =      :ERR: OR :KST: OR                       
                                        :NKV: OR :NGK:)                         
           THEN                                                                 
             MOVE    EXX-GSNR       TO   HF-BANNER-GSNR                         
                                                                                
      **** PIPE-SYMBOL (X'BB') AUS VORLAUFKARTEN NICHT INS BANNER:              
             IF      EXX-GSNR-4  =     X'BB'                                    
             THEN                                                               
               MOVE  SPACES         TO   HF-BANNER-GSNR-4                       
             END-IF                                                             
           END-IF                                                               
                                                                                
           MOVE      ALL '#'        TO   HF-BANNER-DRUCKER                      
                                                                                
           PERFORM   UMSCHLUESSELN-GRUPPE                                       
           MOVE      HF-GRUPPE-3    TO   HF-BANNER-VA                           
                                                                                
           MOVE      HF-BANNER-STR  TO   ABERXX                                 
           PERFORM   WRITE-AUSXX                                                
                                                                                
           .                                                                    
                                                                                
       AUSGEBEN-TRENNBANNER-END.                                                
           EXIT.                                                                
           EJECT                                                                
      *                                                                         
      ***      AKTIONEN BEI NEUER SEITE                                         
      *                                                                         
           SKIP2                                                                
       NEUE-SEITE                                                               
           SECTION.                                                             
                                                                                
           INITIALIZE  ABERXX                                                   
           MOVE       '1'    TO  SDR05-KENNZ1                                   
                                                                                
           PERFORM     WRITE-AUSXX                                              
                                                                                
           MOVE        ZERO  TO  HF-YPOS-ALT                                    
                                                                                
           .                                                                    
                                                                                
       NEUE-SEITE-END.                                                          
           EXIT.                                                                
           EJECT                                                                
      *                                                                         
      ***      COLD BRAUCHT BEI JEDER NEUEN SEITE EINE COLD-ZEILE.              
      ***      AM ANFANG (<=>COLD-J) NEHMEN WIR DIE INPUT-DATEN,                
      ***      MERKEN SIE UNS UND VERWENDEN SIE AB SEITE 2 (<=>COLD-N).         
      *                                                                         
           SKIP3                                                                
       CHK-COLD-NEUE-SEITE                                                      
           SECTION.                                                             
                                                                                
           IF         COLD-N                                                    
           AND        HF-COLD-ZEILE  NOT =  SPACES                              
           THEN                                                                 
             MOVE     SPACES         TO  SDR05-KENNZ1                           
             MOVE     ALL '?'        TO  SDR05-SPRACHE                          
                                         SDR05-KENNZ2                           
                                         SDR05-KENNZ3                           
                                         SDR05-KENNZ4                           
                                         SDR05-KENNZ5                           
                                         SDR05-KENNZ6                           
                                                                                
             MOVE    'S'             TO  SDR05-KENNZ7                           
                                                                                
             MOVE     HF-COLD-ZEILE  TO  SDR05-TEXT                             
             PERFORM  WRITE-AUSXX                                               
           END-IF                                                               
                                                                                
           .                                                                    
                                                                                
       CHK-COLD-NEUE-SEITE-END.                                                 
           EXIT.                                                                
           EJECT                                                                
      *                                                                         
      ***      UMSCHÜSSELN GRUPPE AUF NAMENSKÜRZEL                              
      *                                                                         
           SKIP3                                                                
       UMSCHLUESSELN-GRUPPE                                                     
           SECTION.                                                             
                                                                                
           EVALUATE  EXX-GRUPPE                                                 
           WHEN     :ERR:  MOVE  'ERR'  TO  HF-GRUPPE-3                         
           WHEN     :KST:  MOVE  'KST'  TO  HF-GRUPPE-3                         
           WHEN     :NKV:  MOVE  'NKV'  TO  HF-GRUPPE-3                         
           WHEN     :HND:  MOVE  'HND'  TO  HF-GRUPPE-3                         
           WHEN     :PST:  MOVE  'PST'  TO  HF-GRUPPE-3                         
           WHEN     :EUR:  MOVE  'EUR'  TO  HF-GRUPPE-3                         
           WHEN     :UPT:  MOVE  'UPT'  TO  HF-GRUPPE-3                         
           WHEN     :SON:  MOVE  'SON'  TO  HF-GRUPPE-3                         
           WHEN     :EXP:  MOVE  'EXP'  TO  HF-GRUPPE-3                         
           WHEN     :KGL:  MOVE  'KGL'  TO  HF-GRUPPE-3                         
           WHEN     :NGK:  MOVE  'NGK'  TO  HF-GRUPPE-3                         
           WHEN      OTHER CONTINUE                                             
           END-EVALUATE                                                         
                                                                                
           .                                                                    
                                                                                
       UMSCHLUESSELN-GRUPPE-END.                                                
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
                                                                                
       FIXDATEN-INITIALISIEREN-END.                                             
           EXIT.                                                                
           EJECT                                                                
      *                                                                         
      ***      LESEN EIN01..EIN24                                               
      *                                                                         
           SKIP2                                                                
       READNEXT-EINXX                                                           
           SECTION.                                                             
                                                                                
           INITIALIZE CDFILE00                                                  
           SET        FI00F-READ          TO     TRUE                           
           SET        FI00SF-SEQ          TO     TRUE                           
           MOVE       HF-I-DDN            TO     FI00U-DDNAME                   
                                                                                
           MOVE      'DCFILE00'           TO     PROGRAMM                       
           CALL       PROGRAMM            USING  CDFILE00,                      
                                                 EBERXX                         
                                                                                
           MOVE       FI00RC              TO     EINXX-STATUS                   
                                                                                
           IF         FI00RC-ABEND                                              
           THEN                                                                 
             PERFORM  PROGRAMM-ABBRUCH                                          
           END-IF                                                               
                                                                                
           .                                                                    
                                                                                
       READNEXT-EINXX-END.                                                      
           EXIT.                                                                
           EJECT                                                                
      *                                                                         
      ***      SCHREIBEN AUS01..AUS28                                           
      *                                                                         
           SKIP2                                                                
       WRITE-AUSXX                                                              
           SECTION.                                                             
                                                                                
           PERFORM    ERM-AUSXX-RECLNG                                          
                                                                                
           INITIALIZE CDFILE00                                                  
           SET        FI00F-WRITE         TO     TRUE                           
           SET        FI00SF-SEQ          TO     TRUE                           
           MOVE       HF-O-DDN            TO     FI00U-DDNAME                   
           MOVE       RECLNG              TO     FI00UE-RECL                    
                                                                                
           MOVE      'DCFILE00'           TO     PROGRAMM                       
           CALL       PROGRAMM            USING  CDFILE00,                      
                                                 ABERXX                         
                                                                                
           IF         FI00RC-ABEND                                              
           THEN                                                                 
             PERFORM  PROGRAMM-ABBRUCH                                          
           END-IF                                                               
                                                                                
           .                                                                    
                                                                                
       WRITE-AUSXX-END.                                                         
           EXIT.                                                                
           EJECT                                                                
      *                                                                         
      ***      ERMITTELN EFFEKTIVE LÄNGE DES OUTPUT-BEREICHS                    
      *                                                                         
           SKIP2                                                                
       ERM-AUSXX-RECLNG                                                         
           SECTION.                                                             
                                                                                
           PERFORM  WITH TEST  BEFORE                                           
           VARYING  RECLNG     FROM  LENGTH OF ABERXX   BY -1                   
           UNTIL    RECLNG < 1                                                  
           OR (    (ABERXX(RECLNG:1) NOT = SPACES)                              
               AND (ABERXX(RECLNG:1) NOT = LOW-VALUE)                           
              )                                                                 
             CONTINUE                                                           
           END-PERFORM                                                          
                                                                                
           .                                                                    
                                                                                
       ERM-AUSXX-RECLNG-END.                                                    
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
      ***      AUFRUFEN STANDARD FEHLERROUTINEN                                 
      *                                                                         
           SKIP2                                                                
           METEX-ERROR                                                          
           END-METEX                                                            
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
       END PROGRAM  WTGSDR05.                                                   
                                                                                
