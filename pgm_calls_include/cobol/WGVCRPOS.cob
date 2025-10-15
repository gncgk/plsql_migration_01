      ******************************************************************WGVCRISK
      * COBOL DECLARATION FOR POSITIONS                                 WGVCRISK
      ******************************************************************WGVCRISK
      *    *************************************************************WGVCRISK
           10 DEPOT-ID             PIC X(16).                           WGVCRISK
      *    *************************************************************WGVCRISK
           10 MAND-ID              PIC X(8).                            WGVCRISK
      *    *************************************************************WGVCRISK
           10 DEPOTNUMMER          USAGE COMP-2.                        WGVCRISK
      *    *************************************************************WGVCRISK
           10 BERICHTS-WHG         PIC X(4).                            WGVCRISK
      *    *************************************************************WGVCRISK
           10 ISIN                 PIC X(19).                           WGVCRISK
      *    *************************************************************WGVCRISK
           10 ANZAHL               USAGE COMP-2.                        WGVCRISK
      *    *************************************************************WGVCRISK
           10 AKTUELLER-KURS       USAGE COMP-2.                        WGVCRISK
      *    *************************************************************WGVCRISK
           10 AKTUELLER-KURS-NULL  PIC X(1).                            WGVCRISK
      *    *************************************************************WGVCRISK
           10 POSITIONSWERT        USAGE COMP-2.                        WGVCRISK
      *    *************************************************************WGVCRISK
           10 POS-WHG.                                                  WGVCRISK
              49 POS-WHG-LEN       PIC S9(4) USAGE COMP.                WGVCRISK
              49 POS-WHG-TEXT      PIC X(3).                            WGVCRISK
      *    *************************************************************WGVCRISK
           10 MASSEINHEIT          PIC X(4).                            WGVCRISK
      ******************************************************************WGVCRISK
      * THE NUMBER OF COLUMNS DESCRIBED BY THIS DECLARATION IS 7       *WGVCRISK
      ******************************************************************WGVCRISK
