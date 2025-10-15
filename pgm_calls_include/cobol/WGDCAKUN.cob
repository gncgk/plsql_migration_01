000100******************************************************************WGDCAKUN
000200* LÄNGE=702                                                      *WGDCAKUN
000300*                   C O P Y   W G D C A K U N                    *WGDCAKUN
000400*                                                                *WGDCAKUN
000500*                      ALLEGRO KUNDENDATEN                       *WGDCAKUN
000600*                                                                *WGDCAKUN
000700******************************************************************WGDCAKUN
000800* ERNST, DIETMAR / 27.10.2021 / DWGE                             *WGDCAKUN
000900*----------------------------------------------------------------*WGDCAKUN
001000*                                                                *WGDCAKUN
001100*                       *  MANDANTEN IDENTIFIKATION              *WGDCAKUN
001200     10  AKUN-MAND-ID            PIC  X(008).                     **000001
001300*                                                                *WGDCAKUN
001400*                       *  KUNDENNUMMER                          *WGDCAKUN
001500     10  AKUN-KNR                PIC  X(012).                     **000009
001600*                       *  GEBURTSDATUM                          *WGDCAKUN
001700     10  AKUN-GD                 PIC  X(010).                     **000021
001800*                       *  GESCHLECHT                            *WGDCAKUN
001900     10  AKUN-GESCHLECHT         PIC  X(001).                     **000031
002000*                       *  CODIERUNG FÜR PERSONENTYP             *WGDCAKUN
002100     10  AKUN-RECHTSFORM-CD      PIC  X(002).                     **000032
002200*                       *  RECHTSFORM BEI JUR. PERSONEN          *WGDCAKUN
002300     10  AKUN-RECHTSFORM         PIC  X(035).                     **000034
002400*                       *  JUERISTISCHE PERSON                   *WGDCAKUN
002500     10  AKUN-NCBA               PIC  X(008).                     **000069
002600*                       *  OENACE-SCHLUESSEL, PRIVAT PERSON      *WGDCAKUN
002700     10  AKUN-NCO                PIC  X(008).                     **000077
002800*                       *  DEVISENDOMIZIL                        *WGDCAKUN
002900     10  AKUN-DEVDOM             PIC  X(003).                     **000085
003000*                       *  KORRESPONDENZSPRACHE KUNDE            *WGDCAKUN
003100     10  AKUN-SPRACHE            PIC  X(001).                     **000088
003200*                       *  OENB-IDENTNUMMER DES KUNDEN           *WGDCAKUN
003300     10  AKUN-IDENTNR            PIC  X(009).                     **000089
003400*                       *  SWIFT ID                              *WGDCAKUN
003500     10  AKUN-SWIFTID            PIC  X(011).                     **000098
003600*                       *  SOZIALVERSICHERUNGSNUMMER             *WGDCAKUN
003700     10  AKUN-SVNR               PIC  X(010).                     **000109
003800*                       *  INTERN LEGITIMIERTER KUNDE            *WGDCAKUN
003900     10  AKUN-CONF-STATUS        PIC  X(001).                     **000119
004000*                       *  KONTAKTART                            *WGDCAKUN
004100     10  AKUN-KONTAKTART         PIC  X(001).                     **000120
004200*                       *  VERSANDART                            *WGDCAKUN
004300     10  AKUN-VERSANDART         PIC  X(002).                     **000121
004400*                       *  ANREDE                                *WGDCAKUN
004500     10  AKUN-ANREDE             PIC  X(035).                     **000123
004600*                       *  EMPFAENGER, KUNDENKURZWORTLAUT        *WGDCAKUN
004700     10  AKUN-EMPF               PIC  X(035).                     **000158
004800*                       *  ZUSATZTEXT                            *WGDCAKUN
004900     10  AKUN-ZUSTEXT            PIC  X(035).                     **000193
005000*                       *  HINWEISTEXT, C/O                      *WGDCAKUN
005100     10  AKUN-HINWEIS            PIC  X(035).                     **000228
005200*                       *  STRASSE                               *WGDCAKUN
005300     10  AKUN-STRASSE            PIC  X(035).                     **000263
005400*                       *  POSTLEITZAHL                          *WGDCAKUN
005500     10  AKUN-PLZ                PIC  X(008).                     **000298
005600*                       *  ORT                                   *WGDCAKUN
005700     10  AKUN-ORT                PIC  X(035).                     **000306
005800*                       *  ISO LAENDERCODE                       *WGDCAKUN
005900     10  AKUN-LAND               PIC  X(002).                     **000341
006000*                       *  INTERNE ADRESSE                       *WGDCAKUN
006100     10  AKUN-INT-ADR            PIC  X(012).                     **000343
006200*                       *  BANKSCHLIESSFACH                      *WGDCAKUN
006300     10  AKUN-DEPOSIT-BOX        PIC  X(006).                     **000355
006400*                       *  NATIONALITAET (ISO-CODE)              *WGDCAKUN
006500     10  AKUN-NAT                PIC  X(002).                     **000361
006600*                       *  UMSATZSTEUER-ID                       *WGDCAKUN
006700     10  AKUN-UID                PIC  X(016).                     **000363
006800*                       *  MIFID-KUNDENKATEGORISIERUNG           *WGDCAKUN
006900*                       *  '0' ODER ' '   - KEINE ANGABE         *WGDCAKUN
007000*                       *  K' - KLEINANLEGER                     *WGDCAKUN
007100*                       *  'P' - PROFESSIONELLE ANLEGER          *WGDCAKUN
007200*                       *  'G' - GEEIGNETE GEGENPARTEI           *WGDCAKUN
007300     10  AKUN-MIFID              PIC  X(001).                     **000379
007400*                       *  REGISTERNUMMER (JURISTISCHE PERSONEN) *WGDCAKUN
007500     10  AKUN-REG-NR             PIC  X(012).                     **000380
007600*                       *  STEUERNUMMER                          *WGDCAKUN
007700     10  AKUN-NUM-TAX            PIC  X(026).                     **000392
007800*                       *  ZUSTÄNDIGES FINANZAMT                 *WGDCAKUN
007900     10  AKUN-TXT-FNC-OFFC       PIC  X(020).                     **000418
008000*                       *  CODE LEI                              *WGDCAKUN
008100     10  AKUN-COD-LEI            PIC  X(020).                     **000438
008200*                       *  E-MAIL-ADRESSE                        *WGDCAKUN
008300     10  AKUN-EMAIL              PIC  X(060).                     **000458
008400*                       *  VORNAME (SEPARAT)                     *WGDCAKUN
008500     10  AKUN-VORNAME            PIC  X(030).                     **000518
008600*                       *  ZUNAME (SEPARAT)                      *WGDCAKUN
008700     10  AKUN-ZUNAME             PIC  X(120).                     **000548
008800*                       *  TITEL                                 *WGDCAKUN
008900     10  AKUN-TITEL              PIC  X(030).                     **000668
009000*                       *  ESVG-CODE                             *WGDCAKUN
009100     10  AKUN-ESVG-CODE          PIC  X(005).                     **000698
009200*                                                                *WGDCAKUN
009300******************************************************************WGDCAKUN
