000100******************************************************************CWGKK000
000200* LÄNGE=24                                                       *CWGKK000
000300*                   C O P Y   C W G K K 0 0 0                    *CWGKK000
000400*                                                                *CWGKK000
000500*         GEN. PARMLEISTE FÜR AUFRUF MANDANTENPROGRAMME          *CWGKK000
000600*                                                                *CWGKK000
000700******************************************************************CWGKK000
000800* R. LORENZ / 08.08.2002 / DWGS: GEOS SCHNITTSTELLEN             *CWGKK000
000900*----------------------------------------------------------------*CWGKK000
001000*                                                                *CWGKK000
001100*                                                                *CWGKK000
001200*                       *  GEN. PARAMETERLEISTE FÜR AUFRUF       *CWGKK000
001300*                       *  MANDANTENPROGRAMME                    *CWGKK000
001400     10  WGKK000.                                                 **000001
001500*                                                                *CWGKK000
001600*                       *  ADRESSE DER RAMREC-STRUKTUR           *CWGKK000
001700       15  K000-RAMREC           POINTER.                         **000001
001800*                       *  ADRESSE DER 1. ÜBERGABESTRUKTUR AUS   *CWGKK000
001900*                       *  GEOS                                  *CWGKK000
002000       15  K000-STRUKT1          POINTER.                         **000005
002100*                       *  ADRESSE DER 2. ÜBERGABESTRUKTUR AUS   *CWGKK000
002200*                       *  GEOS                                  *CWGKK000
002300       15  K000-STRUKT2          POINTER.                         **000009
002400*                       *  ADRESSE DER 3. ÜBERGABESTRUKTUR AUS   *CWGKK000
002500*                       *  GEOS                                  *CWGKK000
002600       15  K000-STRUKT3          POINTER.                         **000013
002700*                       *  ADRESSE DER 4. ÜBERGABESTRUKTUR AUS   *CWGKK000
002800*                       *  GEOS                                  *CWGKK000
002900       15  K000-STRUKT4          POINTER.                         **000017
003000*                       *  ADRESSE DER 5. ÜBERGABESTRUKTUR AUS   *CWGKK000
003100*                       *  GEOS                                  *CWGKK000
003200       15  K000-STRUKT5          POINTER.                         **000021
003300*                                                                *CWGKK000
003400******************************************************************CWGKK000
