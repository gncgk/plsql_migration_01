000100*                                                                 WTGDKT00
000200***      MANDANTEN MAPPING                                        WTGDKT00
000300*                                                                 WTGDKT00
027900 MAP-MANDANT                                                      WTGDKT00
028000     SECTION.                                                     WTGDKT00
028100                                                                  WTGDKT00
           SET CONV-SUCCESSFUL TO TRUE                                          
                                                                                
028200     IF CONV-ALLEGRO-TO-GEOS                                      WTGDKT00
           THEN                                                                 
028300        EVALUATE ALLEGRO-INST                                     WTGDKT00
028400            WHEN ALLEGRO-BAWAG                                    WTGDKT00
028400            WHEN ALLEGRO-KAP-UND-WERT                             WTGDKT00
                       MOVE GEOS-BAWAG    TO GEOS-MAND                          
                  WHEN ALLEGRO-EASYBANK                                         
                       MOVE GEOS-EASYBANK TO GEOS-MAND                          
                  WHEN ALLEGRO-SPARDA                                           
                       MOVE GEOS-SPARDA   TO GEOS-MAND                          
                  WHEN ALLEGRO-PSK                                              
                       MOVE GEOS-PSK      TO GEOS-MAND                          
                  WHEN OTHER                                                    
                       MOVE '        '    TO GEOS-MAND                          
                       SET CONV-NOT-SUCCESSFUL TO TRUE                          
              END-EVALUATE                                                      
           ELSE IF CONV-GEOS-TO-ALLEGRO                                         
           THEN                                                                 
028300        EVALUATE GEOS-MAND                                        WTGDKT00
028400            WHEN GEOS-BAWAG                                       WTGDKT00
                       IF GEOS-NUMMER(1:3) = '151'                              
                       THEN                                                     
                           MOVE ALLEGRO-KAP-UND-WERT TO ALLEGRO-INST            
                           MOVE ALLEGRO-KAP-UND-WERT-2 TO ALLEGRO-INST-2        
                       ELSE                                                     
                           MOVE ALLEGRO-BAWAG        TO ALLEGRO-INST            
                           MOVE ALLEGRO-BAWAG-2      TO ALLEGRO-INST-2          
                       END-IF                                                   
028400            WHEN GEOS-SERVICE                                     WTGDKT00
                       MOVE ALLEGRO-BAWAG      TO ALLEGRO-INST                  
                       MOVE ALLEGRO-BAWAG-2    TO ALLEGRO-INST-2                
028400            WHEN GEOS-EASYBANK                                    WTGDKT00
                       MOVE ALLEGRO-EASYBANK   TO ALLEGRO-INST                  
                       MOVE ALLEGRO-EASYBANK-2 TO ALLEGRO-INST-2                
028400            WHEN GEOS-SPARDA                                      WTGDKT00
                       MOVE ALLEGRO-SPARDA     TO ALLEGRO-INST                  
                       MOVE ALLEGRO-SPARDA-2   TO ALLEGRO-INST-2                
028400            WHEN GEOS-PSK                                         WTGDKT00
                       MOVE ALLEGRO-PSK        TO ALLEGRO-INST                  
                       MOVE ALLEGRO-PSK-2      TO ALLEGRO-INST-2                
                  WHEN OTHER                                                    
                       MOVE '    '             TO ALLEGRO-INST                  
                       MOVE '  '               TO ALLEGRO-INST-2                
                       SET CONV-NOT-SUCCESSFUL TO TRUE                          
           ELSE                                                                 
                       SET CONV-NOT-SUCCESSFUL TO TRUE                          
           END-IF                                                               
029200     .                                                            WTGDKT00
029300                                                                  WTGDKT00
029400 END-SECTION.                                                     WTGDKT00
