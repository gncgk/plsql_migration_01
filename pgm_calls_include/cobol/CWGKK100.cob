      * MODULE FOR MANDANTEN MAPPING         *                          DFE100E3
      ******************************************************************A4837AC3
       01 MAND-CONV.                                                            
           05 CONV-TYPE                PIC X(01).                               
              88 CONV-ALLEGRO-TO-GEOS              VALUE 'G'.                   
              88 CONV-GEOS-TO-ALLEGRO              VALUE 'A'.                   
           05 CONV-RESULT              PIC X(01).                               
              88 CONV-SUCCESSFUL                   VALUE 'T'.                   
              88 CONV-NOT-SUCCESSFUL               VALUE 'F'.                   
           05 GEOS-MAND                PIC X(08).                               
           05 GEOS-NUMMER              PIC X(12).                               
           05 ALLEGRO-INST             PIC X(04).                               
           05 ALLEGRO-INST-2           PIC X(02).                               
       01 MAND-CONST.                                                           
           05 GEOS-BAWAG               PIC X(08)   VALUE 'BAWAG   '.            
           05 GEOS-SERVICE             PIC X(08)   VALUE 'SERVICE '.            
           05 GEOS-EASYBANK            PIC X(08)   VALUE 'EASYBANK'.            
           05 GEOS-SPARDA              PIC X(08)   VALUE 'SPARDA  '.            
           05 GEOS-PSK                 PIC X(08)   VALUE 'PSK     '.            
           05 ALLEGRO-BAWAG            PIC X(04)   VALUE '0100'.                
           05 ALLEGRO-KAP-UND-WERT     PIC X(04)   VALUE '0103'.                
           05 ALLEGRO-EASYBANK         PIC X(04)   VALUE '0109'.                
           05 ALLEGRO-SPARDA           PIC X(04)   VALUE '0101'.                
           05 ALLEGRO-PSK              PIC X(04)   VALUE '0110'.                
           05 ALLEGRO-BAWAG-2          PIC X(02)   VALUE '00'.                  
           05 ALLEGRO-KAP-UND-WERT-2   PIC X(02)   VALUE '00'.                  
           05 ALLEGRO-EASYBANK-2       PIC X(02)   VALUE '09'.                  
           05 ALLEGRO-SPARDA-2         PIC X(02)   VALUE '01'.                  
           05 ALLEGRO-PSK-2            PIC X(02)   VALUE '10'.                  
