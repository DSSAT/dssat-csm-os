!=======================================================================
!  Aloha2_GROSUB, Subroutine
!
!  Maize growth routine
!-----------------------------------------------------------------------
!  Revision history
!  02/07/1993 PWW Header revision and minor changes   
!  02/07/1993 PWW Switch block added, etc
!  10/17/2017 CHP Adpated for CSM v4.7
!  09/05/2020 JVJ Stages changes for inclusion in Overview   
!-----------------------------------------------------------------------
!  INPUT  : NOUTDO,ISWNIT
!
!  LOCAL  : NSINK,NPOOL1,NPOOL2,NPOOL,NSDR,I,ICOLD,PCARB,PRFT,PC,
!           GRF,GROEAR,RGFILL,TTMP,GROGRN,SFAC,TFAC,RMNC,XNF,TNLAB,
!           RNLAB,RNOUT,SLFW,SLFN,SLFC,SLFT,PLAS,TI
!
!  OUTPUT :
!-----------------------------------------------------------------------
!  Called : PINE
!
!  Calls  : NFACTO NUPTAK
!-----------------------------------------------------------------------
!                         DEFINITIONS
!
!  GRF    :
!  GROGRN : Daily growth of the grain - g
!  I      : Loop counter
!  ICOLD  :
!  NOUTDO : File handle
!  NPOOL  : Total plant N available for translocation to grain (g/plant)
!  NPOOL1 : Tops N available for translocation to grain (g/plant)
!  NPOOL2 : Root N available for translocation to grain (g/plant)
!  NSDR   : Plant N supply/demand ratio used to modify grain N content
!  NSINK  : Demand for N associated with grain filling (g/plant/day)
!  PAR    : Daily photosynthetically active radiation, calculated as
!           half the solar radiation - MJ/square metre
!  PC     :
!  PCARB  : Daily amount of carbon fixed - g
!  PLAS   : The rate of senescence of leaf area on one plant
!           - sq. cm/day
!  PRFT   : Photosynthetic reduction factor for low and high
!           temperatures
!  RGFILL : Rate of grain fill - mg/day
!  RMNC   : Root minimum nitrogen concentration (g N/g root dry weight)
!  TI     : Fraction of a phyllochron interval which occurred as a
!           fraction of todays daily thermal time
!  TNLAB  :
!  TTMP   :
!=======================================================================

      SUBROUTINE Aloha2_GROSUB (CONTROL, ISWITCH,               ! Input
     &    DTT, ISTAGE, NH4, NO3, SOILPROP, SW, SWFAC,           ! Input
     &    SUMDTT, TBASE, TURFAC, WEATHER, XSTAGE, DAP1, DAP3,   ! Input
     &    DAP5, DAP7, DAP9, DAP13, DAP15, DAP17, DAP19, JTDAP,  ! Input
     &    AGEFAC, BASLFWT, BIOMAS, CRWNWT, EYEWT, FBIOM,        ! Output
     &    MAXLAI, WEATHERFact, TMAXGROF, SRADGROF,              ! Output
     &    FLRWT, FRTWT, FRUITS, GPP, GPSM, GRAINN, JTGRORT,     ! Output
     &    SUMSRADGRO, SUMSRAD, SRADGRO, SUMPARGRO, SUMPAR, LAI, ! Output
     &    BIOMAS1, BIOMAS2, BIOMAS3, BIOMAS4, BIOMAS12, BIOMAS13,
     &    LFWT, LN, LN2, LN3, LN4, NSTRES, RLV, ROOTN, RTWT,    ! Output
     &    SUMDTTGRO, SUMTMAXGRO, SENESCE, SKWT, STMWT, STOVN,   ! Output
     &    STOVWT,  TEMPM, SUMTMAX, TMAXGRO, GDDFR, HIFact,      ! Output
     &    LAI1, LAI2, LAI3, LAI4, LAI13, UNH4, UNO3, WTNUP,     ! Output
     &    WTINITIAL, XGNP, YIELD, JTLAI)                        ! Output

      USE Aloha2_mod
      USE Interface_SenLig_Ceres
      IMPLICIT  NONE
      SAVE

      INTEGER   ICOLD
      REAL      PCARB,PRFT,PC,TI,GRF,RGFILL,
     &          SLFW,SLFN,SLFC,SLFT,PLAS
      REAL      TABEX,PCO2,Y1, XLAT

      CHARACTER ISWNIT*1
      REAL    GROGRN,SFAC,TFAC,RMNC,XNF,TNLAB,RNLAB
      REAL    NSINK,NPOOL1,NPOOL2,NPOOL,NSDR,RNOUT
      INTEGER ICSDUR
      REAL    SEEDNI, ROOTN, STOVN, GRAINN, SEEDN, XANC
      REAL    APTNUP, RANC, GNP, NFAC, RCNP 
      REAL    TANC, VANC, VMNC, TMNC

      CHARACTER*6, PARAMETER :: ERRKEY ='GROSUB'
      CHARACTER*78 MSG(2)
      INTEGER I, ISTAGE, ISTAGE_old, IDURP, TIMDIF, YRDOY
      INTEGER STGDOY(20), YRPLT
      INTEGER DYNAMIC
      REAL    PLA, LAI, BIOMAS, LFWT, BASLFWT, STMWT, STOVWT 
      REAL    WTINITIAL
      REAL    SEEDQLY 
      REAL    BIOMAS1, BIOMAS2, BIOMAS3, BIOMAS4, BIOMAS12, BIOMAS13
      REAL    RSTMWT13, JTLAI, PLA13, LFWT13, BASLFWT13, STMWT13
      REAL    ADJGDDF13, ADJTMAX13, ADJSRAD13  !CASE 13
      REAL    JTRLAE, JTRLDW, JTRSTMWT, JTPLA, JTLFWT, JTBASLFWT
      REAL    JTSTMWT, GRORTI, JTRGRORT, GRORT1, JTTI, ADJGDDF1
      REAL    ADJTMAX, ADJSRAD1  !CASE 1
      REAL    JTRBWTDW, GRORT2 !CASE 2
      REAL    LAI13, LAI1, LAI2, LAI3, GRORT3 !CASE 3
      REAL    LAI4, GRORT4, HIFact, YIELDFact !CASE 4
      REAL    DAP1, DAP3, DAP4, DAP5, DAP6, DAP7, DAP9
      REAL    DAP10, DAP12, DAP13, DAP14, DAP15, DAP16, DAP17
      REAL    DAP18, DAP19, JTDAP
      REAL    PLAG, RTWT, FLRWT, GROSTM, SENLA, SLAN, JTGRORT
      REAL    GDDFR, TMAXGRO
      REAL    PLACASE, PLTadj, WEATHERFact, TMAXGROF, SRADGROF
      REAL    GROBSL, GROLF, CUMPH, LN, CUMDEP, SUMP, PLAMX, GROFLR
      REAL    LN2, LN3, LN4
      REAL    GROCRWN, GROFRT, FRTWT, CRWNWT, SKWT, GROSK, PTF, EYEWT
      REAL    SWMAX, SWMIN, NDEF3, NSTRES, AGEFAC, LIFAC, SRADGRO
      REAL    PAR, CC, TRF2, CARBO, SWFAC, TEMPM
      REAL    DTT, TURFAC, XN, CMF, TOTPLTWT, SUMDTT, GPP 
      REAL    SUMTMAX, SUMDTTGRO, SUMTMAXGRO
      REAL    PDWI, PGRORT, DM, FBIOM, MAXLAI, PHOTOSYNEYE, FRUITS 
      REAL    SUMSRADGRO, SUMSRAD, SUMPARGRO, SUMPAR
      REAL    YIELD, GPSM, XSTAGE, TEMPAd

      REAL    CO2, SRAD, TMIN, TMAX
      REAL    PLTPOP, SDWTPL, PLANTSIZE
      REAL    G2, G3, TC, P1, P2, P3, P4, P8, PHINT, TBASE    
      INTEGER PMTYPE, NDOF, NFORCING
      REAL    GRNWT, SDWTAH, SDWTAM, WTNUP, BWAH
      REAL    WTNLF, WTNST, WTNSH, WTNRT, WTNLO
      REAL    NDEF4, ANFAC, ATANC, TCNP, XGNP, GNUP, TOTNUP
      REAL    CUMDTT, CANNAA, CANWAA
      REAL    PLIGLF, PLIGRT

      REAL, DIMENSION(10) :: CO2X, CO2Y
      REAL, DIMENSION(NL) :: RLV, NO3, NH4, SW, UNH4, UNO3

      TYPE (ControlType) CONTROL
      TYPE (SwitchType)  ISWITCH
      TYPE (WeatherType) WEATHER
      TYPE (SoilType) SOILPROP
      TYPE (ResidueType) SENESCE

      DYNAMIC = CONTROL % DYNAMIC
      CO2  = WEATHER % CO2
      SRAD = WEATHER % SRAD
      TMIN = WEATHER % TMIN
      TMAX = WEATHER % TMAX
      XLAT = WEATHER % XLAT

!=======================================================================
!      SELECT CASE (DYNAMIC)
!=======================================================================
      IF(DYNAMIC.EQ.RUNINIT) THEN
!      CASE (RUNINIT)
!=======================================================================
      ISWNIT     = ISWITCH % ISWNIT
      PLA        = 0.0
      PLACASE  = 0.0
      LAI        = 0.0
      BIOMAS     = 0.0
      LFWT       = 0.0
      BASLFWT    = 0.0
      STMWT      = 0.0
      STOVWT     = 0.0
      SWFAC      = 1.0
      TURFAC     = 1.0
      LN     = 0.0
      SUMDTTGRO = 0.0
      SUMTMAXGRO = 0.0
      SUMTMAX = 0.0
      SUMSRADGRO = 0.0
      SUMSRAD = 0.0
      SUMPARGRO = 0.0
      SUMPAR = 0.0
      FLRWT  = 0.0
      FRTWT  = 0.0
      CRWNWT = 0.0
      SKWT   = 0.0
      GROSK  = 0.0
      YIELD  = 0.0
      SENLA  = 0.0
      SLAN   = 0.0
      CARBO  = 0.0
      GRNWT  = 0.0  !Not ever given a value, but used to compute SDWT
      RTWT   = 0.0
      SDWTAH = 0.0  !Only used for output in OPHarv
      SDWTAM = 0.0
      BWAH   = 0.0
      WTNLF  = 0.0
      WTNST  = 0.0
      WTNSH  = 0.0
      WTNRT  = 0.0
      WTNLO  = 0.0
      GPSM   = 0.0
      GPP    = 0.0
      PTF    = 0.0
      FRUITS = 0.0
      PLTadj = 0.0
      

      DO I = 1, NL
         RLV(I) = 0.0
      END DO

      BIOMAS = 0.0
      LAI    = 0.0
      XN     = 0.0
      SWFAC  = 1.0
      TURFAC = 1.0
      NDEF4  = 1.0
      ANFAC  = 0.0
      ATANC  = 0.0
      VANC   = 0.0
      VMNC   = 0.0
      SEEDNI = 0.0
      GRAINN = 0.0
      GNP    = 0.0
      XGNP   = 0.0
      APTNUP = 0.0
      GNUP   = 0.0
      TOTNUP = 0.0
      CUMDTT = 0.0
      SUMDTT = 0.0
      DTT    = 0.0
      CANNAA = 0.05
      CANWAA = 0.0
      SUMDTTGRO = 0.0
      SUMTMAXGRO = 0.0
      SUMTMAX = 0.0
      SUMSRADGRO = 0.0
      SUMSRAD = 0.0
      SUMPARGRO = 0.0
      SUMPAR = 0.0

      PLAG    = 0.0   ! PLAG (cm^2) is daily green leaf area growth
      GROSTM  = 0.0   ! GROSTM (g/plant/day) is daily stem growth
      JTGRORT   = 0.0   ! JTGRORT (g/plant/day) is daily root growth
      GROBSL  = 0.0   ! GROBSL (g/plant/day) is daily basal leaf growth
      GROLF   = 0.0   ! GROLF (g/plant/day) is daily green leaf growth
      GROFLR  = 0.0
      GROCRWN = 0.0
      GROFRT  = 0.0

      CALL Aloha2_NFACTO (DYNAMIC, 
     &    ISTAGE, TANC, XSTAGE,                           !Input
     &    AGEFAC, NDEF3, NFAC, NSTRES, RCNP, TCNP, TMNC)  !Output

      CALL Aloha2_NUPTAK(CONTROL, ISWITCH, 
     &    ISTAGE, NO3, NH4, PDWI, PGRORT, PLIGRT,         !Input
     &    PLTPOP, PTF, RANC, RCNP, RLV, RTWT, SOILPROP,   !Input
     &    STOVWT, SW, TCNP, XSTAGE,                       !Input
     &    ROOTN, SENESCE, STOVN, TANC, UNH4, UNO3, WTNUP) !Output

!=======================================================================
      ELSEIF (DYNAMIC.EQ.SEASINIT) THEN
!      CASE (SEASINIT)
!=======================================================================
      SDWTPL    = PLANTING % SDWTPL
      PLTPOP    = PLANTING % PLTPOP
      PMTYPE    = PLANTING % PMTYPE
      NFORCING  = PLANTING % NFORCING
      PLANTSIZE = PLANTING % PLANTSIZE
      NDOF      = PLANTING % NDOF

      CO2X = SPECIES % CO2X
      CO2Y = SPECIES % CO2Y
      CC   = SPECIES % CONV      
      CMF  = Species % CMFC
      LIFAC= Species % LIFAC

      G2  = CULTIVAR % G2
      G3  = CULTIVAR % G3
      P8  = CULTIVAR % P8                   
      PHINT = CULTIVAR % PHINT
      TC  = CULTIVAR % TC
      P1  = CULTIVAR % P1
      P2  = CULTIVAR % P2
      P3  = CULTIVAR % P3
      P4  = CULTIVAR % P4

      PLA        = 0.0
      LAI        = 0.0
      BIOMAS     = 0.0
      LFWT       = 0.0
      BASLFWT    = 0.0
      STMWT      = 0.0
      STOVWT     = 0.0
      LN     = 0.0

!     Calculate initial SEED N
      SEEDNI = (ROOTN+STOVN+GRAINN+SEEDN)*PLTPOP

      ISTAGE_OLD = 0

!     Initialize senescence variables
      CALL SenLig_Ceres(PLIGLF=PLIGLF, PLIGRT=PLIGRT)

      CALL Aloha2_NFACTO (DYNAMIC, 
     &    ISTAGE, TANC, XSTAGE,                           !Input
     &    AGEFAC, NDEF3, NFAC, NSTRES, RCNP, TCNP, TMNC)  !Output

      CALL Aloha2_NUPTAK(CONTROL, ISWITCH, 
     &    ISTAGE, NO3, NH4, PDWI, PGRORT, PLIGRT,         !Input
     &    PLTPOP, PTF, RANC, RCNP, RLV, RTWT, SOILPROP,   !Input
     &    STOVWT, SW, TCNP, XSTAGE,                       !Input
     &    ROOTN, SENESCE, STOVN, TANC, UNH4, UNO3, WTNUP) !Output

!=======================================================================
!      CASE (RATE)
      ELSEIF (DYNAMIC.EQ.RATE) THEN
!=======================================================================
      !TEMPM = (WEATHER % TMAX + WEATHER % TMIN) / 2.

      IF (TMIN .GT. TBASE .AND. TMAX .LT. 38.0) THEN
             IF (XLAT .LT. 21.0 .and. XLAT .GT. -21.0) THEN
                TEMPM = 0.6*TMIN+0.4*TMAX
              ELSE
                TEMPM = (TMAX+TMIN)/2
             ENDIF
             ENDIF

      IF (ISWNIT .NE. 'N') THEN
!       Top actual N concentration (g N/g Dry weight)
        XANC   = TANC*100.0               
        APTNUP = STOVN*10.0*PLTPOP

        IF (ISTAGE .LT. 10) THEN                      
          CALL Aloha2_NFACTO (DYNAMIC, 
     &      ISTAGE, TANC, XSTAGE,                           !Input
     &      AGEFAC, NDEF3, NFAC, NSTRES, RCNP, TCNP, TMNC)  !Output
        ENDIF
      ENDIF

      IF (ISTAGE .GT. 10) RETURN                     

!-----------------------------------------------------------------

       IF (TMAX .GE. 33) THEN
       TEMPAd = TMAX
       ELSE
       TEMPAd = (TMAX - 25)
       ENDIF

       Yieldfact =  EXP(-TEMPAd*(TEMPAd/20000))

      !factor fruit
      !HIFact = Yieldfact !0.935 + ((0.082*EXP(0.1*TEMPM))/(20))
      !Factor crown
      YIELD = Yieldfact * 0.0520 !0.065 + ((0.082*EXP(0.1*TEMPM))/(20))
      PAR   = 0.5*SRAD
      Y1    = EXP(-LIFAC*LAI)                       ! Beer's law
      
      PLTadj = -0.0172 * PLTPOP**2 + 0.2162 * PLTPOP + 0.9308
       
      PCARB = CC*PAR/(PLTPOP/PLTadj)*(1.0-Y1) ! on per plant basis
      !
      ! Calculate Photosynthetic Response to CO2
      !
      PCO2  = TABEX (CO2Y,CO2X,CO2,10)
      PCARB = PCARB*PCO2

      !TEMPM = 0.6*TMIN + 0.4*TMAX
      IF (TMIN .GT. TBASE .AND. TMAX .LT. 38.0) THEN
             IF (XLAT .LT. 21.0 .and. XLAT .GT. -21.0) THEN
                TEMPM = 0.6*TMIN+0.4*TMAX
              ELSE
                TEMPM = (TMAX+TMIN)/2
             ENDIF
             ENDIF
      SELECT CASE (ISTAGE)
        CASE (1,2,3,4,11,12,13)                      
          IF (TEMPM .LE. 20.0) THEN
!            PRFT   : Photosynthetic reduction factor for low and high
!                     temperatures
             PRFT = 1.0-0.015*(TEMPM-25.0)**2
           ELSEIF (TEMPM .LE. 25.0) THEN
!            PRFT   : Photosynthetic reduction factor for low and high
!                     temperatures
             PRFT = 1.0-0.001*(TEMPM-25.0)**2
           ELSEIF (TEMPM .LT. 29.0) THEN
             PRFT = 1.0-0.056*(TEMPM-25.0)**2
           ELSE
             PRFT = 0.1                                   
          ENDIF
        CASE (5,6,7,8,9,10)                                   
          IF (TEMPM .LE. 20.0) THEN
!            PRFT   : Photosynthetic reduction factor for low and high
!                     temperatures
             PRFT = 1.0-0.190*(TEMPM-20.0)**2
           ELSEIF (TEMPM .LT. 25.0) THEN
             PRFT = 1.0-0.005*(TEMPM-25.0)**2
           ELSEIF (TEMPM .LT. 29.0) THEN
             PRFT = 1.0-0.0504*(TEMPM-26.)**2
           ELSE
             PRFT = 0.1                                   
          ENDIF
          
          
          
          
          PRFT = AMAX1 (PRFT,0.0)
      END SELECT
!-----------------------------------------------------------------
      !
      ! Temperature factor
      !
      IF (TEMPM .LT. 20.0) THEN                               ! 
         TRF2 = 0.35                                          ! 
       ELSEIF (TEMPM .GE. 20.0 .AND. TEMPM .LT. 26.0) THEN    ! 
         TRF2 = 1.13314845306683*EXP(-0.005*TEMPM)            !
       ELSE
         TRF2 = 0.98                                          ! 
      ENDIF

      IF (ISTAGE .GE. 4 .AND. ISTAGE .LT. 13) THEN                
         CARBO = TRF2*PCARB*AMIN1(PRFT,TRF2*SWFAC,NSTRES)      
       ELSE
         CARBO = TRF2*PCARB*AMIN1(PRFT,SWFAC,NSTRES)
      ENDIF
      DTT = AMAX1 (DTT,0.0)
      
!---------------------------------------------- Leaf Number modification
      IF (ISTAGE .LE. 4 .OR. ISTAGE .EQ. 13) THEN                                   
!                                                                 
!        Calculate leaf emergence                                 
!         
        ! PC Used to compute fraction of phyllochron interval occurring
        ! today
         IF (XN .LE. 13.0) THEN                                               
            PC = 1.0 - (PHINT*0.0001)*CUMPH                   
            
            ELSEIF (XN .GT. 13 .AND. XN .LE. 26.0) THEN   
                PC = 0.9 - (PHINT*0.0001)*CUMPH      !0.4              
          
                ELSEIF (XN .GT. 26.0 .AND. XN .LE. 39.0) THEN                            
                     PC = 0.85 - (PHINT*0.0001)*CUMPH     !0.5         
                     
                     ELSEIF (TMIN .LE. TBASE .OR. TMAX .GE. 38.0) THEN 
                        IF (TMAX .LT. TBASE) THEN     
                          PC = 1.85 - (0.25/20)*CUMPH
               ENDIF
               ENDIF
!         
!        TI is the fraction of leaf emerged for a day.  It is calculated
!        from the following equations
!        
!        Correcting water stress effect and effect due to shading.
!                                                            
         IF (ISTAGE .LE. 4) THEN                                
            IF (TEMPM .GE. TBASE) THEN
               IF ((LN*PLTPOP) .LE. (13*PLTPOP)) THEN        
                    JTTI       = -0.07260309 * 
     &               (LOG(GDDFR/(TMAXGRO/SRADGRO)))**2 + 0.29041612 * 
     &               (LOG(GDDFR/(TMAXGRO/SRADGRO))) - 0.15937426 
                    TI     = JTTI/PC
                 
                   ENDIF

               IF ((LN*PLTPOP) .LE. (26*PLTPOP)) THEN
                    JTTI       = -0.07260309 * 
     &               (LOG(GDDFR/(TMAXGRO/SRADGRO)))**2 + 0.29041612 * 
     &               (LOG(GDDFR/(TMAXGRO/SRADGRO))) - 0.15937426  
                    TI     = JTTI/PC
                   
                   ENDIF

                 IF ((LN*PLTPOP) .LE. (39*PLTPOP)) THEN                   
                    JTTI       = -0.07260309 * 
     &               (LOG(GDDFR/(TMAXGRO/SRADGRO)))**2 + 0.29041612 *
     &               (LOG(GDDFR/(TMAXGRO/SRADGRO))) - 0.15937426
                    TI     = JTTI/PC
               
                
                 ENDIF
                  ENDIF     
                  
          
!         This stage is forcing therefore no more leaves are produced.
          IF (ISTAGE .EQ. 5 .OR. TMIN .LE. TBASE) THEN
           TI = 0.0    
           ENDIF
         ENDIF

!        CUMPH is number of expanded leaves. It is updated daily

         CUMPH = CUMPH + TI
                                           
!        XN is leaf number of the oldest expanding leaf
         XN    = CUMPH +  1 
         LN    = XN         ! LN is leaf number
      ENDIF  ! CIERRA IF (ISTAGE .LE. 4)     

!-----------------------------------------------------------------
!  ISTAGE Definition
!    11 Start simulation to planting
!    12 Planting to Root Initiation
!    13 Root Initiation to First New Leaf
!     1 First new leaf emergence to foliar cycle 1
!     2,3,4 Foliar cycle 1 to foliar cycle 2,3 and forcing 
!     5 Forcing to Open Heart
!     6 Open Heart to Early Anthesis
!     7 Early Anthesis to Last Anthesis
!     8 Last Anthesis to Physiological maturity
!     9 Physiology to Harvest
!    10 Harvest
!-----------------------------------------------------------------
      SELECT CASE (ISTAGE)
!-----------------------------------------------------------------

       CASE (12)  
        !
        !      ! Planting to Root Initiation
        !
          LFWT        = ((JTLFWT/TC)*DTT)     + LFWT                     
          BASLFWT     = ((JTBASLFWT/TC)*DTT)  + BASLFWT               
          STMWT       = ((JTSTMWT/TC)*DTT)    + STMWT  
        

        !
        ! Check the balance of supply and demand
        !
        JTGRORT = CARBO - GROLF - GROBSL - GROSTM
        IF (JTGRORT .LT. 0.15*CARBO) THEN
           IF (GROLF .GT. 0.0 .OR. GROBSL .GT. 0.0 .OR.
     &         GROSTM .GT. 0.0) THEN
              GRF   = CARBO*0.9/(GROLF+GROBSL+GROSTM)
              JTGRORT = CARBO*0.1
            ELSE
              GRF = 1.0
           ENDIF
        ENDIF
   !   ENDIF

                                        
!-----------------------------------------------------------------         

       CASE (13)  
        !
        !      !Root Initiation to First New leaf 
        !
          LFWT        = ((LFWT13/P1)*DTT)     + LFWT                
          BASLFWT     = ((BASLFWT13/P1)*DTT)  + BASLFWT           
          STMWT       = ((STMWT13/P1)*DTT)    + STMWT  
        
        !
        ! Check the balance of supply and demand
        !
        JTGRORT = CARBO - GROLF - GROBSL - GROSTM
        IF (JTGRORT .LT. 0.15*CARBO) THEN
           IF (GROLF .GT. 0.0 .OR. GROBSL .GT. 0.0 .OR.
     &         GROSTM .GT. 0.0) THEN
              GRF   = CARBO*0.9/(GROLF+GROBSL+GROSTM)
              JTGRORT = CARBO*0.1
            ELSE
              GRF = 1.0
           ENDIF
        ENDIF
         
!-----------------------------------------------------------------

      CASE (1) 
        !
        !      !First New leaf  to Foliar Cycle 1
        !
          
        
!      IF ((LN) .LE. (13)) THEN

          LFWT        = ((JTLFWT/P2)*DTT)     + LFWT            
          BASLFWT     = ((JTBASLFWT/P2)*DTT)  + BASLFWT                  
          STMWT       = ((JTSTMWT/P2)*DTT)    + STMWT
          JTGRORT       = ((GRORT1/P2)*DTT)    + JTGRORT              
          MAXLAI      = ((JTLAI/P2)*DTT)    + MAXLAI                  
        
!-----------------------------------------------------------------
      CASE (2)

        !
        !      Leaf cycle 1 to Leaf cycle 2
        !




          LFWT        = ((JTLFWT/P3)*DTT)     + LFWT                      
          BASLFWT     = ((JTBASLFWT/P3)*DTT)  + BASLFWT                   
          STMWT       = ((JTSTMWT/P3)*DTT)    + STMWT
          JTGRORT       = ((GRORT2/P3)*DTT)    + JTGRORT  
          MAXLAI      = ((JTLAI/P3)*DTT)      + MAXLAI  
            
         
        !
        ! Check the balance of supply and demand
        !
        JTGRORT = CARBO - GROLF - GROBSL - GROSTM
        IF (JTGRORT .LT. 0.15*CARBO) THEN
           IF (GROLF .GT. 0.0 .OR. GROBSL .GT. 0.0 .OR.
     &         GROSTM .GT. 0.0) THEN
              GRF   = CARBO*0.9/(GROLF+GROBSL+GROSTM)
              JTGRORT = CARBO*0.1
            ELSE
              GRF = 1.0
           ENDIF
         ENDIF

!-----------------------------------------------------------------
      CASE (3)
        !
        !      ! Leaf cycle 2  to Leaf cycle 3
        !

          LFWT        = ((JTLFWT/P4)*DTT)     + LFWT                      
          BASLFWT     = ((JTBASLFWT/P4)*DTT)  + BASLFWT                   
          STMWT       = ((JTSTMWT/P4)*DTT)    + STMWT
          JTGRORT       = ((GRORT3/P4)*DTT)    + JTGRORT                     
          MAXLAI      = ((JTLAI/P3)*DTT)      + MAXLAI  
                                                                                   
        !
        ! Check the balance of supply and demand
        !
        JTGRORT = CARBO - GROLF - GROBSL - GROSTM
        IF (JTGRORT .LT. 0.15*CARBO) THEN
           IF (GROLF .GT. 0.0 .OR. GROBSL .GT. 0.0 .OR.
     &         GROSTM .GT. 0.0) THEN
              GRF   = CARBO*0.9/(GROLF+GROBSL+GROSTM)
              JTGRORT = CARBO*0.1
            ELSE
              GRF = 1.0
           ENDIF  
        ENDIF

!-----------------------------------------------------------------
C      CASE (4)
        !
        !       Leaf cycle 2  to Leaf cycle 3
        !

!        IF ((LN) .GT. (26) . AND. (LN) .LE. (39)) THEN
        
      CASE (5,6,7)     
        !
        ! Forcing to EarlyAnthesis
        !

C-----------------------------------------------------------------
C Flower and fruit growth factor
c ----------------------------------------------------------------


        JTGRORT  = 0.05 * GROLF
        JTGRORT  = AMAX1 (JTGRORT,0.0)
        GROFLR = (1.26-0.17*PLTPOP+0.0075*PLTPOP**2)*DTT/20.5   
     &           *AMIN1(AGEFAC,TURFAC)
        GROFLR = AMAX1 (GROFLR,0.0)
        GROSTM = CARBO - GROLF - GROBSL - JTGRORT - GROFLR
        IF (GROSTM .LT. 0.16*CARBO) THEN
           IF (GROLF .GT. 0.0 .OR. GROBSL .GT. 0.0 
     &        .OR. JTGRORT .GT. 0.0 .OR. GROFLR .GT. 0.0) THEN
              GRF    = CARBO*0.84/(GROLF+GROBSL+JTGRORT+GROFLR)
              GROSTM = CARBO*0.16
            ELSE
              GRF    = 1.0
           ENDIF

        ENDIF

        !STMWT   = STMWT   + GROSTM
        FLRWT    = FLRWT   + GROFLR
        

        SUMP  = SUMP  + CARBO !Total biomass cumulated during the stage
        IDURP = IDURP + 1     !Duration of the stage        
!-----------------------------------------------------------------
 
      CASE (8)         
        !
        ! Fruit growth -----> Last Anthesis to Physiological maturity
        !

        IF (SWMAX .LE. 0.0) THEN
           IF (XSTAGE .GE. 8.0) THEN
              SWMAX = STMWT
              SWMIN = 0.65*SWMAX
           ENDIF
        ENDIF

        IF (ISTAGE .GT. P8) THEN            
           GROSK = CARBO*0.1
           STMWT = STMWT
           SKWT  = SKWT + GROSK
           GO TO 2400
        ENDIF


        RGFILL       = (-0.23311286 * (LOG(GDDFR/(TMAXGRO/SRADGRO)))**2 
     & + 4.47249682 * (LOG(GDDFR/(TMAXGRO/SRADGRO))) - 7.27511652)*0.40
        !RGFILL  = 1-0.0025*(TEMPM-26.)**2                  
        

           GROFRT = RGFILL*GPP*G3*0.001*(0.7+0.2*SWFAC+1.30)

        GROCRWN = GROFRT * Yieldfact
        JTGRORT   = CARBO  * YIELD

        IF (TOTPLTWT .GT. 600.0) then
           GROSK  = CARBO*0.09
           GROSK  = AMAX1 (GROSK,0.0)
           GROSTM = CARBO - GROFRT - GROCRWN - JTGRORT - GROSK
           IF (GROSTM.LT.0.0) GO TO 1700
           IF (GROSTM .GT. 0.15*CARBO) THEN
              GROSTM = 0.15*CARBO
           ENDIF
            SKWT   = SKWT   + GROSK
           !STMWT  = STMWT  + GROSTM
           CRWNWT = CRWNWT + GROCRWN
           GO TO 1900
        ENDIF

        GROSTM = CARBO - GROFRT - GROCRWN - JTGRORT
        IF (GROSTM.LT.0.0) GO TO 1700
        IF (GROSTM .GT. 0.15*CARBO) THEN
           GROSTM = 0.15*CARBO
        ENDIF

        GO TO 1900

1700    SELECT CASE (PMTYPE)
          CASE (1:13)                         
            IF (SUMDTT .LT. P8) THEN       
               IF (SRAD .LT. 6.0) THEN
                  GROSTM  = CARBO
                ELSEIF (SRAD .LT. 13.0) THEN
                  GROSTM  = CARBO*((13.-SRAD)/7.)
                  GROFRT  = (CARBO - GROSTM)* Yieldfact
                  GROCRWN = (CARBO - GROSTM)* YIELD
                ELSE
                   GROSTM  = 0.0
                   GROFRT  = Yieldfact  * CARBO
                   GROCRWN = YIELD * CARBO
               ENDIF
               STMWT  = STMWT  + GROSTM
               CRWNWT = CRWNWT + GROCRWN
             ELSE
               IF (SRAD .LT. 6.0) THEN
                  GROSTM  = CARBO
                ELSEIF (SRAD .LT. 13.0) THEN
                  GROSTM  = CARBO*((13.0-SRAD)/7.0)
                  GROFRT  = (CARBO - GROSTM)*Yieldfact
                  GROCRWN = (CARBO - GROSTM)*YIELD
                  STMWT   = STMWT  + GROSTM
                  CRWNWT  = CRWNWT + GROCRWN
                ELSE
                  STMWT   = STMWT + CARBO - GROFRT - GROCRWN - JTGRORT
                  IF (STMWT .LT. SWMIN) THEN
                     STMWT   = SWMIN
                     GROFRT  = Yieldfact  * CARBO /0.9
                     GROCRWN = YIELD  * CARBO /0.9
                     CRWNWT  = CRWNWT + GROCRWN
                  ENDIF
               ENDIF
            ENDIF
          CASE (0)
            GROSTM  = 0.0
            GROFRT  = Yieldfact  * CARBO / 0.9
            GROCRWN = YIELD  * CARBO / 0.9
            !STMWT   = STMWT  + GROSTM
            CRWNWT  = CRWNWT + GROCRWN
        END SELECT

 1900   IF (ISWNIT .EQ. 'Y') THEN
           !
           ! Grain N allowed to vary between .01 and .018.
           ! High temp., low soil water, and high N increase grain N
           !
           SFAC  = 1.125 - 0.1250*TURFAC
           TFAC  = 0.690 + 0.0125*TEMPM
           GNP   = (0.004+0.013*NFAC)*AMAX1(SFAC,TFAC)
           NSINK = GROGRN*GNP   
 
           IF (NSINK .GT. 0.0) THEN
              RMNC   = 0.75*RCNP
              RANC   = AMAX1  (RANC,RMNC)
              VANC   = STOVN / STOVWT
              VANC   = AMAX1  (VANC,VMNC)
              NPOOL1 = STOVWT*(VANC-VMNC)
              NPOOL2 = RTWT  *(RANC-RMNC)
              XNF    = 0.15  + 0.25*NFAC
              TNLAB  = XNF   * NPOOL1
              RNLAB  = XNF   * NPOOL2
              NPOOL  = TNLAB + RNLAB
              IF (ICSDUR .EQ. 1) THEN
                 GPP = AMIN1(GPP*NDEF3,(NPOOL/(0.062*.0095)))
              ENDIF
              NSDR = NPOOL/NSINK
              IF (NSDR .LT. 1.0) THEN
                 NSINK = NSINK*NSDR
              ENDIF
              IF (NSINK .GT. TNLAB) THEN
                 STOVN = STOVN - TNLAB
                 RNOUT = NSINK - TNLAB
                 ROOTN = ROOTN - RNOUT
                 RANC  = ROOTN / RTWT
               ELSE
                 STOVN = STOVN - NSINK
                 VANC  = STOVN / STOVWT
              ENDIF
           ENDIF
 
           GRAINN = GRAINN + NSINK
        ENDIF
        !
        ! Update fruit weight
        !
        FRTWT = FRTWT + GROFRT
        CRWNWT = CRWNWT + GROCRWN
        
        IF (SUMDTT .GT. P8) THEN       !IF (SUMDTT .GT. 0.8*P4) THEN   
           !STMWT = AMIN1 (STMWT,SWMAX)
        ENDIF

!-----------------------------------------------------------------
      CASE (9)      
!        
!       Physiological maturity
!

          IF (SWMAX .LE. 0.0) THEN
           IF (XSTAGE .GE. 8.0) THEN
              SWMAX = STMWT
              SWMIN = 0.65*SWMAX
           ENDIF
        ENDIF

        IF (ISTAGE .GE. P8) THEN            
           GROSK = CARBO*0.1
           STMWT = STMWT
           SKWT  = SKWT + GROSK
           GO TO 2400
        ENDIF

        GROCRWN = Yieldfact*GROFRT
        JTGRORT   = CARBO*YIELD

        IF (TOTPLTWT .GT. 600.0) then
           GROSK  = CARBO*0.09
           GROSK  = AMAX1 (GROSK,0.0)
           GROSTM = CARBO - GROFRT - GROCRWN - JTGRORT - GROSK
           IF (GROSTM.LT.0.0) GO TO 1700
           IF (GROSTM .GT. 0.15*CARBO) THEN
              GROSTM = 0.15*CARBO
           ENDIF
            SKWT   = SKWT   + GROSK
           !STMWT  = STMWT  + GROSTM
           CRWNWT = CRWNWT + GROCRWN
           GO TO 1900
        ENDIF

        GROSTM = CARBO - GROFRT - GROCRWN - JTGRORT
        IF (GROSTM.LT.0.0) GO TO 1700
        IF (GROSTM .GT. 0.15*CARBO) THEN
           GROSTM = 0.15*CARBO
        ENDIF
        CRWNWT = CRWNWT + GROCRWN
        STMWT  = STMWT  + GROSTM


        GO TO 1900




!-----------------------------------------------------------------

      END SELECT
!-----------------------------------------------------------------

      IF (CARBO .EQ. 0.0) THEN
         CARBO = 0.001                 ! Make sure that carbo is not 0.
      ENDIF
!     PDWI (g/plant/day) is potential shoot growth
      PDWI   = PCARB*(1.0-JTGRORT/CARBO) 
!     Pgrort is potential root growth
      PGRORT = PCARB*JTGRORT/CARBO       
!    
!     Calculation of zero-to-unity factors for leaf senescence due to
!     drought stress (SLFW), competition for light (SLFC), and low
!     temperature (SLFT).
!    
 2400 SLFW = 1.0
      SLFN = 0.95+0.05*AGEFAC
      SLFC = 1.0
      IF (ISTAGE .GT. 2 .AND. ISTAGE .LT. 10) THEN   
         IF (LAI .GT. 6.0) THEN
            SLFC = 1.0-0.0005*(LAI-6.0)
         ENDIF
      ENDIF
     
      SLFT = 1.0
      IF (TEMPM .LE. 4.0) THEN
         SLFT = 1.0-(4.0-TEMPM)/4.0
      ENDIF

      IF (TMIN .GT. 0.0) THEN
         ICOLD = 0
       ELSE
         SLFT  = 0.0
         ICOLD = ICOLD + 1
      ENDIF
!      
!     Leaf area senescence on a day (PLAS) and LAI is calculated for
!     stage 1 to 5
!      
      SLFT  = AMAX1 (SLFT,0.0)
      PLAS  = (PLA-SENLA)*(1.0-AMIN1(SLFW,SLFC,SLFT))
      SENLA = SENLA + PLAS
      SENLA = AMAX1 (SENLA,SLAN)
      SENLA = AMIN1 (SENLA,PLA)
      LAI   = (PLA-SENLA)*PLTPOP*0.0001     
        
      

      IF (LN .GT. 3 .AND .LAI .LE. 0.0 .AND. ISTAGE .LE. 5) THEN    
         WRITE (MSG(1),   2800)
         CALL WARNING(1, ERRKEY, MSG)

         ISTAGE = 7                                      
       ELSE
         IF (ICOLD .GE. 7) THEN
            WRITE (MSG(1),   2800)
            CALL WARNING(1, ERRKEY, MSG)

           ISTAGE = 8                                     
         ENDIF
      ENDIF
!      
!     Half JTGRORT is used for respiration and 0.5% of root is lost due
!     to senescence
!      
      RTWT = RTWT + 0.45*JTGRORT - 0.0025*RTWT
!      
!     Finally, total biomass per unit area (BIOMAS g/m2), total plant
!     weight, Total plant dry weight per hectare (DM kg/ha) and Plant
!     top fraction (PTF) are calculated
!      
!     When fruit development starts, the fruit population (FRUITS) is
!       less than the plant population (PLTPOP). Need to differentiate
!       for consistency with daily and seasonal outputs.
      SELECT CASE(ISTAGE)
      CASE(8,9,10)                                            
!       In this case FLRWT is fruit + crown
        BIOMAS   = (LFWT + STMWT + BASLFWT + SKWT)*PLTPOP 
     &                + (FRTWT * FRUITS) + (CRWNWT * FRUITS)
      CASE(5,6,7)                                            
!       In this case FLRWT is fruit + crown
        BIOMAS   = (LFWT + STMWT + BASLFWT + SKWT)*PLTPOP 
     &                + (FLRWT * FRUITS)
      CASE DEFAULT
!       It is BIOMAS at forcing.
        BIOMAS   = (LFWT + STMWT + FLRWT + BASLFWT + SKWT)*PLTPOP
      END SELECT 

      TOTPLTWT =  LFWT + STMWT + FLRWT + BASLFWT + SKWT
      DM       = BIOMAS*10.0 
      STOVWT   = LFWT + STMWT
      PTF      = (LFWT+BASLFWT+STMWT+FLRWT+SKWT) /
     &           (LFWT+BASLFWT+STMWT+FLRWT+SKWT+RTWT)
      
      IF (ISWNIT .NE. 'N') THEN
        CALL Aloha2_NUPTAK(CONTROL, ISWITCH, 
     &    ISTAGE, NO3, NH4, PDWI, PGRORT, PLIGRT,         !Input
     &    PLTPOP, PTF, RANC, RCNP, RLV, RTWT, SOILPROP,   !Input
     &    STOVWT, SW, TCNP, XSTAGE,                       !Input
     &    ROOTN, SENESCE, STOVN, TANC, UNH4, UNO3, WTNUP) !Output
      ENDIF

!-----------------------------------------------------------------
      RETURN

C-----------------------------------------------------------------------
C     Format Strings
C-----------------------------------------------------------------------

 2800 FORMAT (2X,'Crop failure growth program terminated ')

!=======================================================================
!     Integration
!-----------------------------------------------------------------------
      ELSEIF (DYNAMIC.EQ.INTEGR) THEN
!=======================================================================
!     This code used to be in PhaseI subroutine. Put here to make timing
!     match with old code.
!     Some of the code was removed to other subroutines.
      IF (ISTAGE /= ISTAGE_old) THEN
        ISTAGE_OLD = ISTAGE

!       New stage initialization
!-----------------------------------------------------------------------
         SELECT CASE (ISTAGE)
!-----------------------------------------------------------------------
         CASE (12)    !Planting initial variables      
          YRDOY   = CONTROL % YRDOY 
          
         
          WTINITIAL = SDWTPL/(PLTPOP*10.0)        ! kg/ha  --> g/plt
          
          IF (WTINITIAL .LE. 61.0) THEN                               ! 
                                                   ! 
!         y = -0.18039357x2 + 2.60612446x + 0.11938255 R² = 0.9802
          PLA        = EXP(-0.18039357 * (LOG(WTINITIAL))**2 +
     &      2.60612446 * (LOG(WTINITIAL)) + 0.11938255)
          JTPLA      = PLA
          LAI        = PLTPOP*PLA*0.0001     !         
!         y = -0.13682972x2 + 2.27562675x - 3.34521207 R² = 0.9844
          LFWT       = EXP(-0.13682972 * (LOG(WTINITIAL))**2 +
     &      2.27562675  * (LOG(WTINITIAL)) - 3.34521207)
          JTLFWT     = LFWT 
!         y = 0.247306x2 - 1.189199x + 3.244101R² R² = 0.6950
          BASLFWT    = EXP(0.247306 * (LOG(WTINITIAL))**2 - 1.189199 
     &      * (LOG(WTINITIAL)) + 3.244101)
          JTBASLFWT  = BASLFWT 
!         y = 0.74674847x2 - 4.79095024x + 8.93546032 R² = 0.9032
          STMWT      = EXP(0.74674847 * (LOG(WTINITIAL))**2 - 
     &     4.79095024 * (LOG(WTINITIAL)) + 8.93546032)
          JTSTMWT    = STMWT
          STOVWT     = WTINITIAL
          
          ELSE
                                                   ! 
!         y = -11.36267709x2 + 96.88737658x - 198.54329897 R² = 0.2313
          PLA        = EXP(-11.36267709 * (LOG(WTINITIAL))**2 +  
     &      96.88737658* (LOG(WTINITIAL)) - 198.54329897)
          JTPLA      = PLA
          LAI        = PLTPOP*PLA*0.0001     !         
!         y = -35.88863437x2 + 305.89682709x - 647.87752188 R² = 0.9516
          LFWT       = EXP(-35.88863437 * (LOG(WTINITIAL))**2 + 
     &      305.89682709 * (LOG(WTINITIAL)) - 647.87752188)
          JTLFWT     = LFWT 
!         y = 106.46751403x2 - 904.07142367x + 1921.62542892
!             R² = 0.9348
          BASLFWT    = EXP(106.46751403 * (LOG(WTINITIAL))**2 - 
     &      904.07142367 * (LOG(WTINITIAL)) + 1921.62542892)
          JTBASLFWT  = BASLFWT 
!         y = 66.59416831x2 - 564.70708020x + 1198.91190261 R² = 0.9816
          STMWT      = EXP(66.59416831 * (LOG(WTINITIAL))**2 - 
     &      564.70708020 * (LOG(WTINITIAL)) + 1198.91190261)
          JTSTMWT    = STMWT
          STOVWT     = WTINITIAL
          
         ENDIF 
          BIOMAS= (LFWT + STMWT + BASLFWT)*PLTPOP
          BIOMAS12 = BIOMAS
          YRPLT   = YRDOY
!-----------------------------------------------------------------------    
         CASE (13)   !Planting to Root initiation

          GRORTI  = 0.01
          RTWT    = 0.10                !Root weight         
          FLRWT   = 0.0
          FLRWT   = 0.0
          GROSTM  = 0.0                 
          SENLA   = 0.0                 
          SLAN    = 0.0                 
          JTGRORT   = 0.0                 
          GROBSL  = 0.0                 
          GROLF   = 0.0                 
          CUMPH   = 0.514               
          LN      = 1                   
          CUMDEP  = 0.0

          YRDOY   = CONTROL % YRDOY    
          NDOF = TIMDIF(YRPLT, YRDOY)  
          DAP1 = NDOF                  
          GDDFR   = (SUMDTTGRO - SUMDTT)/(DAP1)   
          
          TMAXGRO = (SUMTMAXGRO - SUMTMAX)/(DAP1)   
          SRADGRO = (SUMSRADGRO - SUMSRAD)/(DAP1)  
      
          ADJGDDF13 = (SUMDTTGRO - SUMDTT)
          ADJTMAX13 = (SUMTMAXGRO - SUMTMAX)
          ADJSRAD13 = (SUMSRADGRO - SUMSRAD)


!        y = 0.01289488x2 - 0.02086888x + 0.00524122 R² = 0.8379
         JTRLAE    = 0.01289488 * (LOG(GDDFR/(TMAXGRO/SRADGRO)))**2 -  
     &     0.02086888 * (LOG(GDDFR/(TMAXGRO/SRADGRO))) + 0.00524122
         PLA13     = JTPLA*EXP(JTRLAE*(DAP1))                  
         
!        y = 16.64364072x2 - 32.63404677x + 13.62813905 R² = 0.6795
         JTRLDW    = 16.64364072 * (LOG(GDDFR/(TMAXGRO/SRADGRO)))**2 - 
     &     32.63404677 * (LOG(GDDFR/(TMAXGRO/SRADGRO))) + 13.62813905
         LFWT13    = JTLFWT*EXP((JTRLDW/1000)*(DAP1)) 
          
!        y = 81.57054008x2 - 339.67610159x + 350.05047327 R² = 0.5642
         JTRBWTDW  = 81.57054008 * (LOG(GDDFR/(TMAXGRO/SRADGRO)))**2 - 
     &     339.67610159 * (LOG(GDDFR/(TMAXGRO/SRADGRO))) + 350.05047327
         BASLFWT13 = JTBASLFWT
     &    *EXP((JTRBWTDW/1000)*(GDDFR/(TMAXGRO/SRADGRO)))    
!        y = -24.00888219x2 + 80.30332258x - 42.97510499 R² = 0.1005
         RSTMWT13  = -24.00888219 * (LOG(GDDFR/(TMAXGRO/SRADGRO)))**2 + 
     &     80.30332258 * (LOG(GDDFR/(TMAXGRO/SRADGRO))) - 42.97510499
         STMWT13   = JTSTMWT*EXP((RSTMWT13/1000)*(DAP1))
          
         JTLAI    = PLTPOP*PLA13*0.0001

          LAI         = JTLAI                     
          LFWT        = LFWT13                   
          BASLFWT     = BASLFWT13                
          STMWT       = STMWT13                 
          STOVWT= STMWT
          BIOMAS= (LFWT + STMWT + BASLFWT)*PLTPOP
          BIOMAS13 = BIOMAS
          JTLAI = LAI
          LAI13 = LAI
          MAXLAI = LAI

!-----------------------------------------------------------------------                 
         CASE (1)        !Root initiation to First New Leaf
          PLAG    = 0.0

         
          GRORTI  = 0.01
          RTWT    = 0.20                !Root weight         
          FLRWT   = 0.0
          FLRWT   = 0.0
          GROSTM  = 0.0                 
          SENLA   = 0.0                 
          SLAN    = 0.0                 
          JTGRORT   = 0.0                 
          GROBSL  = 0.0                 
          GROLF   = 0.0                 
          CUMPH   = 0.514               
          LN      = 1                   
          CUMDEP  = 0.0
          
         
         
          YRDOY   = CONTROL % YRDOY   ! Root initiation date
          NDOF = TIMDIF(YRPLT, YRDOY)  
          JTDAP = NDOF
          DAP3     = NDOF - DAP1      
          
          ADJGDDF1 = (SUMDTTGRO - SUMDTT)
          ADJTMAX = (SUMTMAXGRO - SUMTMAX)
          ADJSRAD1 = (SUMSRADGRO - SUMSRAD)

          GDDFR   = (ADJGDDF13 + ADJGDDF1)/(DAP3+DAP1)
          TMAXGRO = (ADJTMAX13 + ADJTMAX)/(DAP3+DAP1)
          SRADGRO = (ADJSRAD13 + ADJSRAD1)/(DAP3+DAP1)
          
!         Seed quality adjusts JTLFWT
          SEEDQLY = ((1-(JTBASLFWT/JTLFWT))*1.3)
         
         
!         y = 0.01341697x2 - 0.02224724x + 0.00607536 R² = 0.8349
          JTRLAE    = 0.01341697 * (LOG(GDDFR/(TMAXGRO/SRADGRO)))**2 -
     &      0.02224724 * (LOG(GDDFR/(TMAXGRO/SRADGRO))) + 0.00607536
          JTPLA     = JTPLA*EXP(JTRLAE*(DAP3+DAP1))                                                                                  
         
!         y = 16.64364072x2 - 32.63404677x + 13.62813905 R² = 0.6795
          JTRLDW    = 16.64364072 * (LOG(GDDFR/(TMAXGRO/SRADGRO)))**2 - 
     &     32.63404677 * (LOG(GDDFR/(TMAXGRO/SRADGRO))) + 13.62813905
          JTLFWT    = JTLFWT*EXP((JTRLDW/1000)*(DAP3+DAP1))/SEEDQLY
        
!         y = 81.57054008x2 - 339.67610159x + 350.05047327 R² = 0.5642
          JTRBWTDW  = 81.57054008 * (LOG(GDDFR/(TMAXGRO/SRADGRO)))**2 - 
     &     339.67610159 * (LOG(GDDFR/(TMAXGRO/SRADGRO))) + 350.05047327
          JTBASLFWT = JTBASLFWT
     &    *EXP((JTRBWTDW/1000)*(GDDFR/(TMAXGRO/SRADGRO)))/SEEDQLY
         
!         y = -39.90744022x2 + 129.64536249x - 69.90080305 R² = 0.1494
          JTRSTMWT  = -39.90744022 * (LOG(GDDFR/(TMAXGRO/SRADGRO)))**2 + 
     &     129.64536249 * (LOG(GDDFR/(TMAXGRO/SRADGRO))) - 69.90080305
          JTSTMWT   = JTSTMWT*EXP((JTRSTMWT/1000)*(DAP3+DAP1))/SEEDQLY                                                                 
         
!         y = 110.22488765x2 - 72.34063846x + 94.37884405 R² = 0.8617
          JTRGRORT = 110.22488765 * (LOG(GDDFR/(TMAXGRO/SRADGRO)))**2 - 
     &     72.34063846 * (LOG(GDDFR/(TMAXGRO/SRADGRO))) + 94.37884405
          GRORT1  = GRORTI*EXP((JTRGRORT/1000)*(DAP3+DAP1))
         
          JTLAI    = PLTPOP*JTPLA*0.0001
          
          LAI         = JTLAI                       
          LFWT        = JTLFWT                      
          BASLFWT     = JTBASLFWT                   
          STMWT       = JTSTMWT                 
          STOVWT= STMWT
          BIOMAS= (LFWT + STMWT + BASLFWT)*PLTPOP
          BIOMAS1 = BIOMAS
          JTLAI = LAI
          LAI1 = LAI
          MAXLAI = LAI
          
!-----------------------------------------------------------------------         
        CASE (2)       ! First New Leaf to Leaf Cycle 1
         !GROSTM = 0.0  ! Daily stem growth (g/plant/day)
          YRDOY   = CONTROL % YRDOY
          NDOF = TIMDIF(YRPLT, YRDOY)
          DAP4 = NDOF
          DAP5    = NDOF-JTDAP
          GDDFR   = (SUMDTTGRO - SUMDTT)/(DAP5)  
          TMAXGRO = (SUMTMAXGRO - SUMTMAX)/(DAP5)
          SRADGRO = (SUMSRADGRO - SUMSRAD)/(DAP5)
   
!         y = -0.00042225x2 + 0.00730812x - 0.00551540 R² = 0.8942
          JTRLAE    = -0.00042225*(LOG(GDDFR/(TMAXGRO/SRADGRO)))**2 + 
     &      0.00730812 * (LOG(GDDFR/(TMAXGRO/SRADGRO))) - 0.00551540
          JTPLA     = JTPLA*EXP(JTRLAE*(DAP5))                                                                                                                                                                                                                                      
             
!         y = 0.56659753x2 + 4.55511443x - 2.97791272 R² = 0.8372
          JTRLDW    = 0.56659753*(LOG(GDDFR/(TMAXGRO/SRADGRO)))**2 + 
     &     4.55511443 * (LOG(GDDFR/(TMAXGRO/SRADGRO))) - 2.97791272
          JTLFWT    = JTLFWT*EXP((JTRLDW/1000)*(DAP5))                                                                                   
         
!         y = 265.95155057x2 - 1019.47038606x + 1044.29203812
!             R² = 0.9186 (used without ZIP1)
          JTRBWTDW  = 265.95155057*(LOG(GDDFR/(TMAXGRO/SRADGRO)))**2 -
     &     1019.47038606  * (LOG(GDDFR/(TMAXGRO/SRADGRO)))
     &     + 1044.29203812
          JTBASLFWT = JTBASLFWT*EXP((JTRBWTDW/1000)*
     &     (GDDFR/(TMAXGRO/SRADGRO)))                                                             
         
!         y = 252.16180637x2 - 1189.05973879x + 1451.11634867
!             R² = 0.8903
          JTRSTMWT  = 252.16180637*(LOG(GDDFR/(TMAXGRO/SRADGRO)))**2 -  
     &    1189.05973879 * (LOG(GDDFR/(TMAXGRO/SRADGRO))) + 1451.11634867
          JTSTMWT   = JTSTMWT *
     &     EXP((JTRSTMWT/1000)*(GDDFR/(TMAXGRO/SRADGRO)))                                                                

!         y = 3.41064008x2 + 20.16657317x - 8.25952711 R² = 0.8636
          JTRGRORT = 3.41064008 * (LOG(GDDFR/(TMAXGRO/SRADGRO)))**2 +  
     &     20.16657317 * (LOG(GDDFR/(TMAXGRO/SRADGRO))) - 8.25952711
         
          GRORT2  = GRORT1*EXP((JTRGRORT/1000)*(DAP5))                                                                                             

          JTLAI    = PLTPOP*JTPLA*0.0001
         

          LAI         = JTLAI                         
          LFWT        = JTLFWT                        
          BASLFWT     = JTBASLFWT                     
          STMWT       = JTSTMWT                       
          STOVWT= STMWT
          BIOMAS= (LFWT + STMWT + BASLFWT)*PLTPOP
          BIOMAS2 = BIOMAS         
          JTLAI = LAI
          LAI2 = LAI
          LN2  = LN
          MAXLAI = LAI
            
!-----------------------------------------------------------------------
      
      CASE (3)       !Leaf Cycle 1 to Leaf cycle 2

          YRDOY   = CONTROL % YRDOY
          NDOF = TIMDIF(YRPLT, YRDOY)
          DAP6 = NDOF
          DAP7 = NDOF-DAP4

          GDDFR   = (SUMDTTGRO - SUMDTT)/(DAP7)  
          TMAXGRO = (SUMTMAXGRO - SUMTMAX)/(DAP7)
          SRADGRO = (SUMSRADGRO - SUMSRAD)/(DAP7)
          
          
!         y = 0.42242459x2 - 1.70953080x + 1.80173219 R² = 0.57828588
          JTRLAE    = 0.42242459 * (LOG(GDDFR/(TMAXGRO/SRADGRO)))**2 - 
     &      1.70953080 * (LOG(GDDFR/(TMAXGRO/SRADGRO)))  + 1.80173219
          JTPLA     = JTPLA*EXP(JTRLAE*(GDDFR/(TMAXGRO/SRADGRO)))                                                                                         
             
!         y = 321.20939543x2 - 1369.37265384x + 1536.95773441
!             R² = 0.7055
          JTRLDW    = 321.20939543 * (LOG(GDDFR/(TMAXGRO/SRADGRO)))**2 - 
     &  1369.37265384 * (LOG(GDDFR/(TMAXGRO/SRADGRO))) + 1536.95773441
          JTLFWT    = JTLFWT*EXP((JTRLDW/1000)*
     &      (GDDFR/(TMAXGRO/SRADGRO)))                                                                               
         
!         y = -81.06861974x2 + 184.67892539x + 53.80929308
!             R² = 0.90920630
          JTRBWTDW  = -81.06861974 * (LOG(GDDFR/(TMAXGRO/SRADGRO)))**2 + 
     &  184.67892539 * (LOG(GDDFR/(TMAXGRO/SRADGRO))) + 53.80929308
          JTBASLFWT = JTBASLFWT*EXP((JTRBWTDW/1000)*
     &      (GDDFR/(TMAXGRO/SRADGRO)))                                                             
         
!         y = 1286.19102531x2 - 4995.56061201x + 4932.93231043
!             R² = 0.74936713
          JTRSTMWT  = 1286.19102531 * (LOG(GDDFR/(TMAXGRO/SRADGRO)))**2
     &  - 4995.56061201 * (LOG(GDDFR/(TMAXGRO/SRADGRO))) + 4932.93231043
          JTSTMWT   = JTSTMWT*EXP((JTRSTMWT/1000)*
     &      (GDDFR/(TMAXGRO/SRADGRO)))                                                                

!         y = 1946.55069451x2 - 7623.83657710x + 7519.46534541
!             R² = 0.5264
          JTRGRORT = 1946.55069451 * (LOG(GDDFR/(TMAXGRO/SRADGRO)))**2 -  
     &  7623.83657710 * (LOG(GDDFR/(TMAXGRO/SRADGRO))) + 7519.46534541
          GRORT3  = GRORT2*EXP((JTRGRORT/1000)*
     &      (GDDFR/(TMAXGRO/SRADGRO)))                                                                                            

          LAI3    = PLTPOP*JTPLA*0.0001
              

          LAI         = LAI3                         
          LFWT        = JTLFWT                        
          BASLFWT     = JTBASLFWT                     
          STMWT       = JTSTMWT                       
          STOVWT= STMWT
          BIOMAS= (LFWT + STMWT + BASLFWT)*PLTPOP  
          BIOMAS3 = BIOMAS
          LAI3 = LAI
          LN3  = LN
          MAXLAI = LAI

!-------------------------------------------------------- 
         CASE (4)           !Leaf cycle 2 to Leaf cycle 3

             
          PLANTSIZE = TOTPLTWT
          
          YRDOY   = CONTROL % YRDOY
          NDOF = TIMDIF(YRPLT, YRDOY)
          JTDAP = NDOF
          DAP9 = NDOF-DAP6

          GDDFR   = (SUMDTTGRO - SUMDTT)/(DAP9)  
          TMAXGRO = (SUMTMAXGRO - SUMTMAX)/(DAP9)
          SRADGRO = (SUMSRADGRO - SUMSRAD)/(DAP9)
          
!         y = 0.42157206x2 - 1.70530517x + 1.79648701 R² = 0.4883
          JTRLAE    = 0.02279067 * (LOG(GDDFR/(TMAXGRO/SRADGRO)))**2 -
     &      0.09618739 * (LOG(GDDFR/(TMAXGRO/SRADGRO)))  + 0.15232236
          JTPLA     = JTPLA*EXP(JTRLAE*(GDDFR/(TMAXGRO/SRADGRO)))
          
!         y = 200.57284063x2 - 774.01981366x + 804.12791119 R² = 0.4563
          JTRLDW    = 200.57284063 * (LOG(GDDFR/(TMAXGRO/SRADGRO)))**2 -  
     &      774.01981366 * (LOG(GDDFR/(TMAXGRO/SRADGRO))) + 804.12791119
          JTLFWT = JTLFWT*EXP((JTRLDW/1000)*(GDDFR/(TMAXGRO/SRADGRO)))

!         y = 204.37991743x2 - 788.67484148x + 816.44955507
!             R² = 0.30922162
          JTRBWTDW  = 204.37991743 * (LOG(GDDFR/(TMAXGRO/SRADGRO)))**2 - 
     &      788.67484148 * (LOG(GDDFR/(TMAXGRO/SRADGRO))) + 816.44955507
          JTBASLFWT = JTBASLFWT*EXP((JTRBWTDW/1000)*
     &      (GDDFR/(TMAXGRO/SRADGRO)))                                                             
         
!         y = 443.62453629x2 - 1745.81995161x + 1821.34841003
!             R² = 0.28684196
          JTRSTMWT = 443.62453629*(LOG(GDDFR/(TMAXGRO/SRADGRO)))**2 -
     & 1745.81995161 * (LOG(GDDFR/(TMAXGRO/SRADGRO))) + 1821.34841003
          JTSTMWT   = JTSTMWT*EXP((JTRSTMWT/1000)*
     &    (GDDFR/(TMAXGRO/SRADGRO))) 
               
!         y = -380.88231019x2 + 1533.01000755x - 1424.86934789
!             R² = 0.32845892
          JTRGRORT = -380.88231019*(LOG(GDDFR/(TMAXGRO/SRADGRO)))**2+
     &     1533.01000755  * (LOG(GDDFR/(TMAXGRO/SRADGRO)))
     &      - 1424.86934789
          GRORT4  = GRORT3*EXP((JTRGRORT/1000)*
     &     (GDDFR/(TMAXGRO/SRADGRO)))                                                                                         

             LAI4    = PLTPOP*JTPLA*0.0001
  
             LAI         = LAI4                         
             LFWT        = JTLFWT                        
             BASLFWT     = JTBASLFWT                     
             STMWT       = JTSTMWT                       
             STOVWT= STMWT
             BIOMAS= (LFWT + STMWT + BASLFWT)*PLTPOP  
             LAI4 = LAI
             LN4  = LN
  
!--------------------------------------------------------   

         CASE (5)                           

             PLANTSIZE = TOTPLTWT

          
          YRDOY   = CONTROL % YRDOY
          NDOF = TIMDIF(YRPLT, YRDOY)
          DAP10 = NDOF
          JTDAP = NDOF-JTDAP

          GDDFR   = (SUMDTTGRO - SUMDTT)/(JTDAP)  
          TMAXGRO = (SUMTMAXGRO - SUMTMAX)/(JTDAP)
          SRADGRO = (SUMSRADGRO - SUMSRAD)/(JTDAP)
          
                  
          FBIOM  = BIOMAS               
          SUMP   = 0.0                  
          IDURP  = 0                    
          PLAMX  = PLA                  
          GROFLR = 0.0
          GROCRWN= 0.0
          GROFRT = 0.0
          FLRWT  = 0.0
          FRTWT  = 0.0
          CRWNWT = 0.0
          LAI     = AMAX1(JTLAI, LAI) 
          LAI     = AMAX1(JTLAI, LAI) 
          LAI     = AMAX1(LAI3, LAI) 
          LAI     = AMAX1(LAI4, LAI) 
          BIOMAS= (LFWT + STMWT + BASLFWT + FLRWT)*PLTPOP
          BIOMAS4 = BIOMAS
         
!---------------------------------------------------------NEW END          


       CASE (6)                  
          YRDOY   = CONTROL % YRDOY
          NDOF = TIMDIF(YRPLT, YRDOY)
          DAP12 = NDOF
          DAP13 = NDOF-DAP10

          GDDFR   = SUMDTTGRO/DAP13  
          TMAXGRO = SUMTMAXGRO/DAP13
          SRADGRO = SUMSRADGRO/(DAP13)

C         Average photosysnthesis rate of fruit eye
          PHOTOSYNEYE = SUMP*1000./IDURP  

C         G2 is genetic coefficient for potential eye number
          GPP    = G2*(PHOTOSYNEYE/12000+0.43)*
     &             (0.7+0.3*PLANTSIZE/G2)          
          GPP    = AMIN1 (GPP,G2)                
          GPP    = AMAX1 (GPP,0.0)




!     FLRWT stands for the weight ofwhole inflorescence STMWT is stem
!     weight.  Both are in gram/plant.
!CHP 10/14/2017          FLRWT  =  0.1*STMWT
          SKWT   =  0.0
          GROSK  =  0.0
          PTF    =  1.0                 
          EYEWT  =  0.0                 
          VANC   = TANC                 
          VMNC   = TMNC          

          LAI     = AMAX1(LAI4, LAI)
          JTLAI = LAI
          BIOMAS= (LFWT + STMWT + BASLFWT + FLRWT)*PLTPOP   
!-----------------------------------------------------------------------
   

          CASE (7)       

          YRDOY   = CONTROL % YRDOY
          NDOF = TIMDIF(YRPLT, YRDOY)
          DAP14 = NDOF
          DAP15 = NDOF-DAP12

          GDDFR   = (SUMDTTGRO - SUMDTT)/(DAP15)  
          TMAXGRO = (SUMTMAXGRO - SUMTMAX)/(DAP15)
          SRADGRO = (SUMSRADGRO - SUMSRAD)/(DAP15)

C         Average photosysnthesis rate of fruit eye
          PHOTOSYNEYE = SUMP*1000./IDURP  

C         G2 is genetic coefficient for potential eye number
          GPP    = G2*(PHOTOSYNEYE/12000+0.43)*
     &             (0.7+0.3*PLANTSIZE/G2)          
          GPP    = AMIN1 (GPP,G2)                
          GPP    = AMAX1 (GPP,0.0)



          SKWT   =  0.0
          GROSK  =  0.0
          PTF    =  1.0                 
          EYEWT  =  0.0                 
          VANC   = TANC                 
          VMNC   = TMNC          


             LAI     = AMAX1(JTLAI, LAI) 
             BIOMAS= (LFWT + STMWT + BASLFWT + FLRWT)*PLTPOP
!-----------------------------------------------------------------------              
 
        CASE (8)                
          YRDOY   = CONTROL % YRDOY
          NDOF = TIMDIF(YRPLT, YRDOY)
          DAP16 = NDOF
          DAP17 = NDOF-DAP14

         
          GDDFR   = (SUMDTTGRO - SUMDTT)/(DAP17)  
          TMAXGRO = (SUMTMAXGRO - SUMTMAX)/(DAP17)
          SRADGRO = (SUMSRADGRO - SUMSRAD)/(DAP17)



             LAI     = AMAX1(LAI4, LAI)    
             JTLAI = LAI
 
          FRUITS = PLTPOP*(1.-0.10*PLTPOP/65.0)  

          FRTWT  = FLRWT*1       
          CRWNWT = FLRWT*0.14    

          SWMAX  = 0.0
          SWMIN  = 0.0
          BIOMAS= (LFWT + STMWT + BASLFWT + FLRWT)*PLTPOP
          
        CASE (9)       
          
          YRDOY   = CONTROL % YRDOY
          NDOF = TIMDIF(YRPLT, YRDOY)
          DAP18 = NDOF
          DAP19 = NDOF-DAP16

          GDDFR   = (SUMDTTGRO - SUMDTT)/(DAP19)  
          TMAXGRO = (SUMTMAXGRO - SUMTMAX)/(DAP19)
          SRADGRO = (SUMSRADGRO - SUMSRAD)/(DAP19)
         

 
             LAI     = AMAX1(LAI4, LAI)
             JTLAI = LAI
             !BIOMAS= (LFWT + STMWT + BASLFWT + FLRWT)*PLTPOP  

        
            STGDOY (ISTAGE) = YRDOY

!-----------------------------------------------------------------------

       CASE (10)       
          
          YRDOY   = CONTROL % YRDOY
          NDOF = TIMDIF(YRPLT, YRDOY)
          JTDAP = NDOF-DAP18
          !JTDAP = (DAP13 + DAP15 + DAP17 + DAP19) 

           STGDOY (ISTAGE) = YRDOY

             LAI     = AMAX1(JTLAI, LAI) 

c         Smooth Cayenne yield 'only fruit weight'
c         YIELD = FRTWT*10.0*FRUITS
!         Only fruit but MD-2 yield is fruit + crown
          YIELD = (FRTWT*10.0*FRUITS) + (CRWNWT*10.0*FRUITS)

!-----------------------------------------------------------------------
        CASE (11) 
        YRDOY   = CONTROL % YRDOY

          IF (ISWNIT .NE. 'N') THEN
             IF (FRTWT .GT. 0.0) THEN
                XGNP = (GRAINN/FRTWT)*100.0
                GNUP = GRAINN*FRUITS*10.0
             ENDIF
             TOTNUP = GNUP + APTNUP
          ENDIF

       
!-----------------------------------------------------------------------
        END SELECT
!-----------------------------------------------------------------------        
      ENDIF

      CALL Aloha2_NUPTAK (CONTROL, ISWITCH, 
     &    ISTAGE, NO3, NH4, PDWI, PGRORT, PLIGRT,         !Input
     &    PLTPOP, PTF, RANC, RCNP, RLV, RTWT, SOILPROP,   !Input
     &    STOVWT, SW, TCNP, XSTAGE,                       !Input
     &    ROOTN, SENESCE, STOVN, TANC, UNH4, UNO3, WTNUP) !Output

!=======================================================================
!      END SELECT
      ENDIF

!=======================================================================
      RETURN
      END SUBROUTINE Aloha2_GROSUB

! PLAG (cm^2) is daily green leaf area growth     
! leaf area index (m2 leaf/m2 ground)
! LFWT (g/plant) is green leaf weight which is assumed to be 53% of
!   initial crown weight
! RTWT (g/plant) is root weight
! STMWT is 115% of initial crown weight
! Basal white leaf weight is 66% of green leaf weight
! Inflorescence weight is set to 0.0
! STOVWT (g/plant) is stover weight
! GROSTM (g/plant/day) is daily stem growth
! SENLA (cm2/plant) is area of leaf senesces due to stress on a given
!   day
! SLAN (cm2/plant) is total normal leaf senescence since emergence.
! JTGRORT (g/plant/day) is daily root growth
! GROBSL (g/plant/day) is daily basal leaf growth
! GROLF (g/plant/day) is daily green leaf growth
! CUMPH (leaves/plant) is number of leaves emerged
! LN (leaves/plant) is leaf number
!PEYEWT =  Eye weight (mg/eye)
!GPSM   =  Number of eyes per square meter
!STOVER =  Total plant weight except fruit
!YIELD  =  Dry fruit yield (kg/ha)
!YIELDB =  Fresh fruit yield (lb/acre)
!LAI     = leaf area index (m2 leaf/m2 ground)
 
!LFWT    = LFWT (g/plant) is green leaf weight 
!BASLFWT = Basal white leaf weight is 66% of green leaf weight
!STMWT   = Stem weight
!STOVWT  = STOVWT (g/plant) is stover weight
!FBIOM  =  Record biomass at forcing
!SUMP   =  SUMP is the total weight of biomass cumulated in Istage 4.
!IDURP  =  Duration of stage 3 (days)
!PLAMX  =  PLAMX (cm2/plant) is maximal green leaf area.  PLA is total
!          green leaf area.
! PTF is plant top fraction in gram/plant.
! EYEWT (G/eye) is weight of the eye
!FRUITS =  number of fruits=PLTPOP/m2*FRUITING%
!YIELD = fruit dry weight yield (kg/ha)
! TURFAC      !Soil water stress effect on expansion (0-1), 1 is no
!              stress, 0 is full stress
! PC          !Used to compute fraction of phyllochron interval
!              occurring today
! JTLFWT    = Leaf green tissue (dry weight g/plant)
! JTBASLFWT = Leaf white tissue (dry weight g/plant)
! JTRLDW    = Relative leaf dry weight (mg/g) green tissue
! JTRBWTDW  = Relative leaf dry weight (mg/g) white tissue
! JTRLAE    = Relative leaf area expansion rate (m2/m2)
! JTPLA     = Leaf area (cm2/plant)
 
! JTSTMWT   = Stem weight (dry weight g/plant)
! JTRSTMWT  = Relative stem dry weight (mg/g)
 
! JTGRORT   = Root weight (dry weight g/plant)
! JTRGRORT    = Relative root dry weight (mg/g)


