      ******************************************************************        
      * DCLGEN TABLE(TGEO09.WGS1STGE)                                  *        
      *        LIBRARY(QQ.TSO.TEXT(WGS4STGE))                          *        
      *        ACTION(REPLACE)                                         *        
      *        LANGUAGE(COBOL)                                         *        
      *        STRUCTURE(WGS4STGE)                                     *        
      *        QUOTE                                                   *        
      * ... IS THE DCLGEN COMMAND THAT MADE THE FOLLOWING STATEMENTS   *        
      ******************************************************************        
           EXEC SQL DECLARE WGS4STGE TABLE                                      
           ( VIEWNAME                       CHAR(18) NOT NULL,                  
             MANDANT                        CHAR(8) NOT NULL,                   
             RUNTYP                         CHAR(1) NOT NULL,                   
             RUNTIME                        TIMESTAMP NOT NULL,                 
             MIN_TIMESTAMP                  TIMESTAMP NOT NULL,                 
             MAX_TIMESTAMP                  TIMESTAMP NOT NULL                  
           ) END-EXEC.                                                          
      ******************************************************************        
      * COBOL DECLARATION FOR TABLE TGEO09.WGS1STGE                    *        
      ******************************************************************        
       01  WGS4STGE.                                                            
           10 VIEWNAME             PIC X(18).                                   
           10 MANDANT              PIC X(8).                                    
           10 RUNTYP               PIC X(1).                                    
           10 RUNTIME              PIC X(26).                                   
           10 MIN-TIMESTAMP        PIC X(26).                                   
           10 MAX-TIMESTAMP        PIC X(26).                                   
      ******************************************************************        
      * THE NUMBER OF COLUMNS DESCRIBED BY THIS DECLARATION IS 6       *        
      ******************************************************************        
