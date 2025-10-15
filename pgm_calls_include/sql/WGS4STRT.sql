 /*********************************************************************/        
 /* DCLGEN TABLE(TGEO04.STRAT)                                        */        
 /*        LIBRARY(IBMGEOS.DP.ENTW.INCLUDE(CWSTRAT))                  */        
 /*        ACTION(REPLACE)                                            */        
 /*        LANGUAGE(PLI)                                              */        
 /*        APOST                                                      */        
 /*        LABEL(YES)                                                 */        
 /*        INDVAR(YES)                                                */        
 /* ... IS THE DCLGEN COMMAND THAT MADE THE FOLLOWING STATEMENTS      */        
 /*********************************************************************/        
 EXEC SQL DECLARE        STRAT TABLE                                            
           ( REIHENFOLGE                    SMALLINT NOT NULL,                  
             STRUKTURNUMMER                 SMALLINT NOT NULL,                  
             STRUKTURATTRIBUT               CHAR(18) NOT NULL,                  
             DOMAENE                        CHAR(1) NOT NULL,                   
             LENGTH_KEY                     SMALLINT NOT NULL,                  
             RELEASE                        SMALLINT NOT NULL                   
           ) ;                                                                  
 /*********************************************************************/        
 /* PLI DECLARATION FOR TABLE TGEO04.STRAT                            */        
 /*********************************************************************/        
 DCL 1    STRAT,                                                                
      5 REIHENFOLGE  BIN FIXED(15),                                             
      5 STRUKTURNUMMER  BIN FIXED(15),                                          
      5 STRUKTURATTRIBUT  CHAR(18),                                             
      5 DOMAENE  CHAR(1),                                                       
      5 LENGTH_KEY  BIN FIXED(15),                                              
      5 RELEASE  BIN FIXED(15);                                                 
 /*********************************************************************/        
 /* INDICATOR VARIABLE ARRAY                                          */        
 /*********************************************************************/        
 DCL ISTRAT(6) BIN FIXED(15);                                                   
 /*********************************************************************/        
 /* THE NUMBER OF COLUMNS DESCRIBED BY THIS DECLARATION IS 6          */        
 /*********************************************************************/        
