  PROGRAM

!======================================================================
! CITIES25.APP  -  Cities Within 25 Miles of ZIP 64133
! Clarion 9.1 (SoftVelocity)
! Browse + Filter by State/Distance + Print Report
!======================================================================

  INCLUDE('EQUATES.CLW')
  INCLUDE('ABERROR.CLW')
  MAP
    PROC(MainWindow)
    PROC(BrowseCities)
    PROC(FilterWindow)
    PROC(PrintReport)
  END

!----------------------------------------------------------------------
! Global Data
!----------------------------------------------------------------------
  GLO:FilterState   STRING(2)
  GLO:FilterDistLo  REAL
  GLO:FilterDistHi  REAL
  GLO:FilterActive  BYTE

!----------------------------------------------------------------------
! File Definition
!----------------------------------------------------------------------
CTY_File  FILE,DRIVER('TOPSPEED'),NAME('CITIES_25MI'),PRE(CTY),BINDABLE,THREAD
KeyZip      KEY(CTY:ZIP),NOCASE,OPT
KeyDist     KEY(CTY:DISTANCE),OPT
KeyCity     KEY(CTY:STATE,CTY:CITY),NOCASE,OPT
RECORD        RECORD
CTY:ZIP         STRING(5)
CTY:CITY        STRING(30)
CTY:STATE       STRING(2)
CTY:LAT         REAL
CTY:LON         REAL
CTY:DISTANCE    REAL
              .
            .

!----------------------------------------------------------------------
! Main Entry Point
!----------------------------------------------------------------------
  CODE
  GLO:FilterState  = ''
  GLO:FilterDistLo = 0
  GLO:FilterDistHi = 25
  GLO:FilterActive = 0
  OPEN(CTY_File)
  IF ERRORCODE() THEN
    MESSAGE('Cannot open CITIES_25MI.TPS' & |
            '|Make sure the file is in the application folder.', |
            'File Error',ICON:Exclamation,BUTTON:OK)
    RETURN
  END
  MainWindow()
  CLOSE(CTY_File)
  RETURN

!======================================================================
! MAINWINDOW  -  MDI Frame
!======================================================================
MainWindow   PROCEDURE

Window       APPLICATION('Cities Within 25 Miles of 64133'), |
               AT(,,640,480),SYSTEM,MAXIMIZE,RESIZE,ICON('APP.ICO')
             MENUBAR
               MENU('&File')
                 ITEM('E&xit'),USE(?ExitItem)
               END
               MENU('&Cities')
                 ITEM('&Browse Cities'),USE(?BrowseItem)
                 ITEM(''),SEPARATOR
                 ITEM('&Filter...'),USE(?FilterItem)
                 ITEM('&Clear Filter'),USE(?ClearItem)
               END
               MENU('&Reports')
                 ITEM('&Print City List'),USE(?PrintItem)
               END
               MENU('&Help')
                 ITEM('&About'),USE(?AboutItem)
               END
             END

  CODE
  OPEN(Window)
  BrowseCities()          ! open browse immediately on start
  ACCEPT
    CASE EVENT()
    OF EVENT:Accepted
      CASE ACCEPTED()
      OF ?ExitItem
        POST(EVENT:CloseWindow)
      OF ?BrowseItem
        BrowseCities()
      OF ?FilterItem
        FilterWindow()
      OF ?ClearItem
        GLO:FilterState  = ''
        GLO:FilterDistLo = 0
        GLO:FilterDistHi = 25
        GLO:FilterActive = 0
        BrowseCities()
      OF ?PrintItem
        PrintReport()
      OF ?AboutItem
        MESSAGE('Cities Within 25 Miles of ZIP 64133' & |
                '|Kansas City, MO  -  114 ZIP Codes' & |
                '||Built with Clarion 9.1', |
                'About',ICON:Application,BUTTON:OK)
      END
    END
  END
  CLOSE(Window)
  RETURN

!======================================================================
! BROWSECITIES  -  List window with all cities
!======================================================================
BrowseCities  PROCEDURE

BRW:Que  QUEUE,PRE(BQ)
BQ:ZIP       STRING(5)
BQ:CITY      STRING(30)
BQ:STATE     STRING(2)
BQ:LAT       STRING(12)   ! formatted for display
BQ:LON       STRING(12)
BQ:DISTANCE  STRING(8)
           END

Window  WINDOW('City Browse'),AT(0,0,636,440),MDI,RESIZE,MAXIMIZE, |
          SYSTEM,GRAY
          LIST,AT(4,4,628,410),USE(?BrowseList),VSCROLL,HVSCROLL, |
            FROM(BRW:Que),FORMAT('30L(2)|ZIP~' & |
                                 '150L(2)|City~' & |
                                 '30L(2)|ST~' & |
                                 '80R(2)|Latitude~' & |
                                 '80R(2)|Longitude~' & |
                                 '60R(2)|Miles~'), |
            FONT('Courier New',9)
          BUTTON('&Filter...'),AT(4,418,60,18),USE(?FilterBtn)
          BUTTON('&Clear'),AT(68,418,50,18),USE(?ClearBtn)
          BUTTON('&Print'),AT(122,418,50,18),USE(?PrintBtn)
          BUTTON('&Close'),AT(580,418,50,18),USE(?CloseBtn)
          TEXT,AT(4,438,400,12),USE(?StatusText),READONLY,FLAT
        END

RecCount  LONG

  CODE
  OPEN(Window)
  DO LoadQueue
  ACCEPT
    CASE EVENT()
    OF EVENT:Accepted
      CASE ACCEPTED()
      OF ?FilterBtn
        FilterWindow()
        DO LoadQueue
      OF ?ClearBtn
        GLO:FilterState  = ''
        GLO:FilterDistLo = 0
        GLO:FilterDistHi = 25
        GLO:FilterActive = 0
        DO LoadQueue
      OF ?PrintBtn
        PrintReport()
      OF ?CloseBtn
        POST(EVENT:CloseWindow)
      END
    END
  END
  FREE(BRW:Que)
  CLOSE(Window)
  RETURN

LoadQueue   ROUTINE
  FREE(BRW:Que)
  RecCount = 0
  SET(CTY_File,KeyDist)     ! sort by distance
  LOOP
    NEXT(CTY_File)
    IF ERRORCODE() THEN BREAK.
    ! Apply filter
    IF GLO:FilterActive
      IF GLO:FilterState <> '' AND CTY:STATE <> GLO:FilterState THEN CYCLE.
      IF CTY:DISTANCE < GLO:FilterDistLo THEN CYCLE.
      IF CTY:DISTANCE > GLO:FilterDistHi THEN CYCLE.
    END
    BQ:ZIP      = CTY:ZIP
    BQ:CITY     = CTY:CITY
    BQ:STATE    = CTY:STATE
    BQ:LAT      = FORMAT(CTY:LAT,  @N-9.4)
    BQ:LON      = FORMAT(CTY:LON,  @N-10.4)
    BQ:DISTANCE = FORMAT(CTY:DISTANCE, @N5.2)
    ADD(BRW:Que)
    RecCount += 1
  END
  IF GLO:FilterActive
    ?StatusText{PROP:Text} = 'Filter active  |  ' & RecCount & ' records shown'
  ELSE
    ?StatusText{PROP:Text} = 'All records  |  ' & RecCount & ' ZIP codes'
  END
  DISPLAY(?BrowseList)

!======================================================================
! FILTERWINDOW  -  Set filter criteria
!======================================================================
FilterWindow  PROCEDURE

Window  WINDOW('Filter Cities'),AT(,,260,160),CENTER,MODAL,SYSTEM, |
          GRAY,DOUBLE
          GROUP('Filter by State'),AT(8,8,244,50)
            RADIO('All States'),AT(16,22,70,12),USE(?RadioAll),VALUE(''),|
              TIP('Show all states')
            RADIO('Missouri (MO)'),AT(100,22,80,12),USE(?RadioMO),VALUE('MO')
            RADIO('Kansas (KS)'),AT(100,36,80,12),USE(?RadioKS),VALUE('KS')
          END
          GROUP('Filter by Distance (Miles)'),AT(8,64,244,56)
            PROMPT('From:'),AT(16,80,30,10)
            ENTRY(@N2.0),AT(50,78,40,12),USE(GLO:FilterDistLo), |
              TIP('Minimum distance in miles')
            PROMPT('To:'),AT(100,80,20,10)
            ENTRY(@N2.0),AT(124,78,40,12),USE(GLO:FilterDistHi), |
              TIP('Maximum distance in miles')
          END
          BUTTON('&Apply'),AT(60,128,60,20),USE(?ApplyBtn),DEFAULT
          BUTTON('&Cancel'),AT(136,128,60,20),USE(?CancelBtn)
        END

FilterState  STRING(2)

  CODE
  FilterState = GLO:FilterState
  OPEN(Window)
  ! Set radio button to match current state filter
  CASE GLO:FilterState
  OF 'MO';  SELECT(?RadioMO)
  OF 'KS';  SELECT(?RadioKS)
  ELSE;     SELECT(?RadioAll)
  END
  ACCEPT
    CASE EVENT()
    OF EVENT:Accepted
      CASE ACCEPTED()
      OF ?ApplyBtn
        ! Collect state radio value
        IF ?RadioMO{PROP:Selected}
          GLO:FilterState = 'MO'
        ELSIF ?RadioKS{PROP:Selected}
          GLO:FilterState = 'KS'
        ELSE
          GLO:FilterState = ''
        END
        ! Validate distance range
        IF GLO:FilterDistLo > GLO:FilterDistHi
          MESSAGE('From distance must be less than To distance.', |
                  'Validation',ICON:Exclamation,BUTTON:OK)
          CYCLE
        END
        GLO:FilterActive = CHOOSE(GLO:FilterState <> '' OR |
                                  GLO:FilterDistLo > 0   OR |
                                  GLO:FilterDistHi < 25, 1, 0)
        POST(EVENT:CloseWindow)
      OF ?CancelBtn
        GLO:FilterState  = FilterState   ! restore
        POST(EVENT:CloseWindow)
      END
    END
  END
  CLOSE(Window)
  RETURN

!======================================================================
! PRINTREPORT  -  Simple columnar report
!======================================================================
PrintReport  PROCEDURE

Report  REPORT,AT(1000,1000,6500,9000),THOUS,PREVIEW,FONT('Arial',10)
  PageHeader  HEADER
                STRING('Cities Within 25 Miles of ZIP 64133 - Kansas City, MO'), |
                  AT(500,100,5500,200),FONT('Arial',14,FONT:Bold),CENTER
                STRING('ZIP'),    AT(500,340,400,140),FONT('Arial',9,FONT:Bold)
                STRING('City'),   AT(950,340,2200,140),FONT('Arial',9,FONT:Bold)
                STRING('ST'),     AT(3200,340,200,140),FONT('Arial',9,FONT:Bold)
                STRING('Lat'),    AT(3460,340,700,140),FONT('Arial',9,FONT:Bold),RIGHT
                STRING('Lon'),    AT(4220,340,800,140),FONT('Arial',9,FONT:Bold),RIGHT
                STRING('Miles'),  AT(5100,340,700,140),FONT('Arial',9,FONT:Bold),RIGHT
                LINE,AT(500,500,5500,0)
              END
  PageFooter  FOOTER
                LINE,AT(500,0,5500,0)
                STRING('Page ' & PAGENO()),AT(500,60,5500,140), |
                  FONT('Arial',9),RIGHT
              END
  Detail  DETAIL,AT(500,0,5500,160)
            STRING(CTY:ZIP),      AT(500,10,400,130)
            STRING(CTY:CITY),     AT(950,10,2200,130)
            STRING(CTY:STATE),    AT(3200,10,200,130)
            STRING(FORMAT(CTY:LAT,@N-9.4)),   AT(3460,10,700,130),RIGHT
            STRING(FORMAT(CTY:LON,@N-10.4)),  AT(4220,10,800,130),RIGHT
            STRING(FORMAT(CTY:DISTANCE,@N5.2) & ' mi'), AT(5100,10,700,130),RIGHT
          END
        END

RecCount  LONG

  CODE
  OPEN(Report)
  RecCount = 0
  SET(CTY_File,KeyDist)
  LOOP
    NEXT(CTY_File)
    IF ERRORCODE() THEN BREAK.
    IF GLO:FilterActive
      IF GLO:FilterState <> '' AND CTY:STATE <> GLO:FilterState THEN CYCLE.
      IF CTY:DISTANCE < GLO:FilterDistLo THEN CYCLE.
      IF CTY:DISTANCE > GLO:FilterDistHi THEN CYCLE.
    END
    PRINT(Detail)
    RecCount += 1
  END
  CLOSE(Report)
  RETURN
