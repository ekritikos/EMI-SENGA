      SUBROUTINE INDATA

C     *************************************************************************
C
C     INDATA
C     ======
C
C     AUTHOR
C     ------
C     R.S.CANT
C
C     CHANGE RECORD
C     -------------
C     01-AUG-1996:  CREATED
C     12-MAR-2003:  RSC UPDATED FOR SENGA2
C     11-JUL-2009:  RSC ADD A DUMP FORMAT SWITCH
C     29-AUG-2009:  RSC UPDATE NUMBER OF PROCESSORS
C     06-JAN-2013:  RSC MIXTURE-AVERAGED TRANSPORT
C     14-JUL-2013:  RSC RADIATION TREATMENT
C
C     DESCRIPTION
C     -----------
C     DNS CODE SENGA2
C     INITIALISES ALL DATA
C
C     FILES: CHEMICAL DATA FILE  - UNIT NCCHEM - FORMATTED INPUT
C            TRANSPORT DATA FILE - UNIT NCDIFF - FORMATTED INPUT
C            RADIATION DATA FILE - UNIT NCRADN - FORMATTED INPUT
C            REPORT FILE         - UNIT NCREPT - FORMATTED OUTPUT
C            STATISTICS FILE     - UNIT NCSTAT - FORMATTED OUTPUT
C            DUMP OUTPUT FILES   - UNIT NCDMPO - UNFORMATTED
C            DUMP INPUT FILES    - UNIT NCDMPI - UNFORMATTED  (RESTART ONLY)
C
C     *************************************************************************


C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_espect.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------


C     PARAMETERS
C     ==========
C     FILENAME COMPONENTS
      CHARACTER*4 PNCONT,PNCHEM,PNDIFF,PNRADN
      CHARACTER*4 PNREPT,PNSTAT,PNDMPI,PNDMPO
      CHARACTER*4 PNXDAT,PNXRES,PNDETS
      CHARACTER*4 PNSPIN,PNCHAR,PNPOLR,PNCHIM,PNERRM
      CHARACTER*4 PNEMFO
      PARAMETER(PNCONT = 'cont',
     +          PNCHEM = 'chem', PNDIFF = 'diff', PNRADN = 'radn',
     +          PNREPT = 'rept', PNSTAT = 'stat', PNDETS = 'dets',
     +          PNDMPI = 'dmpi', PNDMPO = 'dmpo',
     +          PNXDAT = '.dat', PNXRES = '.res',
     +          PNSPIN = 'spin', PNCHAR = 'chrg',
     +          PNPOLR = 'polr', PNCHIM = 'chim',
     +          PNEMFO = 'gemf', PNERRM = 'errm')

C     REPORT FILE LINE LENGTH
      INTEGER LENLIN
      PARAMETER(LENLIN = 79)

C     THERMO DATA INTERVAL-MATCHING TOLERANCE
      DOUBLE PRECISION TTTOL
      PARAMETER(TTTOL = 1.0D-3)


C     LOCAL DATA
C     ==========
      DOUBLE PRECISION DYRIN(NSPCMX)
      DOUBLE PRECISION CTRANS(NSPCMX,4)
      DOUBLE PRECISION DTRANS(NSPCMX)
      DOUBLE PRECISION RTIN,DURIN,DVRIN,DWRIN,DERIN
      DOUBLE PRECISION TTEMP(5),TTOLD(5)
      DOUBLE PRECISION TMPLOG,FORNOW,TSTEPTEMP
      DOUBLE PRECISION COMBO1,COMBO2,COMBO3
      DOUBLE PRECISION TEST(NXBIGL:NXBIGR,NYBIGL:NYBIGR,NZBIGL:NZBIGR)
      DOUBLE PRECISION T1,T2,T3,T4,T5,T6
      INTEGER IINDEX,IPOWER,ICOEF1,ICOEF2
      INTEGER IC,JC,KC,ISPEC,ISTEP,ITINT,ICP
      INTEGER JSPEC,NCOUNT,ICOEFF
      INTEGER NXDMAX,NYDMAX,NZDMAX,NDSPEC
      INTEGER INDEX
      CHARACTER*132 STROUT
      CHARACTER*79 CLSTAR,CLDASH
      CHARACTER*10 STREAC
      CHARACTER*5 STRSTP
      CHARACTER*4 STRARO
      CHARACTER*1 STRCOF
C     RSC UPDATE NUMBER OF PROCESSORS
      CHARACTER*6 PNPROC
      CHARACTER*1 PNFLAG
      LOGICAL FXDUMP
      LOGICAL FLGREQ


C     BEGIN
C     =====

C     =========================================================================

C     SET UP FILE I/O
C     ===============

C     UNIT NUMBERS
      NCCONT = 1
      NCCHEM = 2
      NCDIFF = 3
      NCRADN = 4
      NCDMPO = 7
      NCREPT = 8
      NCSTAT = 9
      NCCHIM = 10
      NCPOLR = 11
      NCCHAR = 12
      NCSPIN = 13
      NCERRM = 100

C     BUILD THE FILENAMES
      WRITE(PNPROC,'(I6.6)')IPROC
      FNCONT = PNCONT//PNXDAT
      FNCHEM = PNCHEM//PNXDAT
      FNDIFF = PNDIFF//PNXDAT
      FNRADN = PNRADN//PNXDAT
      FNREPT = PNREPT//PNXRES
      FNDETS = PNDETS//PNXRES
      FNSTAT = PNSTAT//PNXRES
      FNSPIN = PNSPIN//PNXDAT
      FNCHAR = PNCHAR//PNXDAT
      FNPOLR = PNPOLR//PNXDAT
      FNCHIM = PNCHIM//PNXDAT
      FNERRM = PNERRM//PNXRES

      IDFLAG = 0
      WRITE(PNFLAG,'(I1)')IDFLAG
      FNDMPO(1) = PNDMPI//PNPROC//PNFLAG//PNXDAT
      IDFLAG = 1
      WRITE(PNFLAG,'(I1)')IDFLAG
      FNDMPO(2) = PNDMPI//PNPROC//PNFLAG//PNXDAT

C     OUTPUT FOR ELECTROMAGNETIC FIELD DATA
      IF (EM_FLAG .EQ. 1) THEN
        IDFLAG = 0
        WRITE(PNFLAG,'(I1)')IDFLAG
        FNDEMO(1) = PNEMFO//PNPROC//PNFLAG//PNXDAT
        IDFLAG = 1
        WRITE(PNFLAG,'(I1)')IDFLAG
        FNDEMO(2) = PNEMFO//PNPROC//PNFLAG//PNXDAT
      ENDIF


C     =========================================================================

C     GET THE RUN CONTROL DATA
C     ========================
      CALL CONTIN

C     =========================================================================

C     WRITE THE INITIAL REPORT
C     ========================

      IF(IPROC.EQ.0)THEN

C       SET UP SEPARATOR LINES
        DO IC = 1,LENLIN
          CLSTAR(IC:IC) = '*'
          CLDASH(IC:IC) = '-'
        ENDDO

        OPEN(UNIT=NCREPT,FILE=FNREPT,STATUS='NEW',FORM='FORMATTED')

C       WRITE A HEADER
        WRITE(NCREPT,9000)CLSTAR
        WRITE(NCREPT,9010)
        WRITE(NCREPT,9020)
        WRITE(NCREPT,9010)
        WRITE(NCREPT,9030)
        WRITE(NCREPT,9010)
        WRITE(NCREPT,9040)
        WRITE(NCREPT,9010)
        WRITE(NCREPT,9000)CLSTAR
        WRITE(NCREPT,*)

        WRITE(NCREPT,*)'==========='
        WRITE(NCREPT,*)'REPORT FILE'
        WRITE(NCREPT,*)'==========='
        WRITE(NCREPT,*)

        WRITE(NCREPT,9000)CLDASH

C       DOMAIN DECOMPOSITION DATA AND CHECKING
        WRITE(NCREPT,*)
        WRITE(NCREPT,*)'Domain decomposition data:'
        WRITE(NCREPT,*)'-------------------------'
        WRITE(NCREPT,*)

C       GLOBAL GRID SIZES
        WRITE(NCREPT,*)'NXGLBL,NYGLBL,NZGLBL'
        WRITE(NCREPT,9200)NXGLBL,NYGLBL,NZGLBL
        WRITE(NCREPT,*)

C       CHECK GLOBAL GRID SIZE
        FLGREQ = (NXGREQ.EQ.NXGLBL)
     +      .AND.(NYGREQ.EQ.NYGLBL)
     +      .AND.(NZGREQ.EQ.NZGLBL)
        IF(.NOT.FLGREQ)THEN
          WRITE(NCREPT,*)'Warning: INDATA: global domain size mismatch'
          WRITE(NCREPT,*)'Required values in control file:'
          WRITE(NCREPT,9200)NXGREQ,NYGREQ,NZGREQ
          WRITE(NCREPT,*)'Global values take precedence'
          WRITE(NCREPT,*)
        ENDIF

C       NUMBERS OF PROCESSORS
        WRITE(NCREPT,*)'NXPROC,NYPROC,NZPROC,NPROC'
        WRITE(NCREPT,9200)NXPROC,NYPROC,NZPROC,NPROC
        WRITE(NCREPT,*)
        IF(NPROC.NE.NXPROC*NYPROC*NZPROC)THEN
          WRITE(NCREPT,*)
     +    'Warning: INDATA: mismatched total no. of processors'
          WRITE(NCREPT,*)
        ENDIF

C       CHECK NUMBER OF PROCESSORS
        FLGREQ = (NXPREQ.EQ.NXPROC)
     +      .AND.(NYPREQ.EQ.NYPROC)
     +      .AND.(NZPREQ.EQ.NZPROC)
        IF(.NOT.FLGREQ)THEN
          WRITE(NCREPT,*)'Warning: INDATA: no. of processors mismatch'
          WRITE(NCREPT,*)'Required values in control file:'
          WRITE(NCREPT,9200)NXPREQ,NYPREQ,NZPREQ
          WRITE(NCREPT,*)'Global values take precedence'
          WRITE(NCREPT,*)
        ENDIF

C       LOCAL ARRAY SIZES
        WRITE(NCREPT,*)'NXSIZE,NYSIZE,NZSIZE'
        WRITE(NCREPT,9200)NXSIZE,NYSIZE,NZSIZE
        WRITE(NCREPT,*)

C       LOCAL GRID SIZES
        WRITE(NCREPT,*)'NPMAPX'
        WRITE(NCREPT,9200)(NPMAPX(IC),IC=0,NXPRM1)
        WRITE(NCREPT,*)'NPMAPY'
        WRITE(NCREPT,9200)(NPMAPY(IC),IC=0,NYPRM1)
        WRITE(NCREPT,*)'NPMAPZ'
        WRITE(NCREPT,9200)(NPMAPZ(IC),IC=0,NZPRM1)

C       DOMAIN DECOMPOSITION CHECKING
C       X-DIRECTION
        IINDEX = 0
        DO IC = 0,NXPRM1
          IINDEX = IINDEX + NPMAPX(IC)
          IF(NPMAPX(IC).GT.NXSIZE)THEN
            WRITE(NCREPT,*)
     +      'Warning: local array bounds exceeded in x direction'
            WRITE(NCREPT,9200)IC,NPMAPX(IC),NXSIZE
          ENDIF
        ENDDO
        IF(IINDEX.NE.NXGLBL)THEN
          WRITE(NCREPT,*)
     +    'Warning: global grid size mismatch in x direction'
          WRITE(NCREPT,9200)IC,IINDEX,NXGLBL
        ENDIF

C       Y-DIRECTION
        IINDEX = 0
        DO IC = 0,NYPRM1
          IINDEX = IINDEX + NPMAPY(IC)
          IF(NPMAPY(IC).GT.NYSIZE)THEN
            WRITE(NCREPT,*)
     +      'Warning: local array bounds exceeded in y direction'
            WRITE(NCREPT,9200)IC,NPMAPY(IC),NYSIZE
          ENDIF
        ENDDO
        IF(IINDEX.NE.NYGLBL)THEN
          WRITE(NCREPT,*)
     +    'Warning: global grid size mismatch in y direction'
          WRITE(NCREPT,9200)IC,IINDEX,NYGLBL
        ENDIF

C       Z-DIRECTION
        IINDEX = 0
        DO IC = 0,NZPRM1
          IINDEX = IINDEX + NPMAPZ(IC)
          IF(NPMAPZ(IC).GT.NZSIZE)THEN
            WRITE(NCREPT,*)
     +      'Warning: local array bounds exceeded in z direction'
            WRITE(NCREPT,9200)IC,NPMAPZ(IC),NZSIZE
          ENDIF
        ENDDO
        IF(IINDEX.NE.NZGLBL)THEN
          WRITE(NCREPT,*)
     +    'Warning: global grid size mismatch in z direction'
          WRITE(NCREPT,9200)IC,IINDEX,NZGLBL
        ENDIF

C       PARALLEL TRANSFER ARRAY SIZE CHECKING
        NCOUNT = NHALOX*NYSIZE*NZSIZE
        IF(NCOUNT.GT.NPARAY)THEN
          WRITE(NCREPT,*)
     + 'Warning: parallel transfer array bounds exceeded in x direction'
          WRITE(NCREPT,9200)NCOUNT,NPARAY
        ENDIF
        NCOUNT = NHALOY*NXNBIG*NZSIZE
        IF(NCOUNT.GT.NPARAY)THEN
          WRITE(NCREPT,*)
     + 'Warning: parallel transfer array bounds exceeded in y direction'
          WRITE(NCREPT,9200)NCOUNT,NPARAY
        ENDIF
        NCOUNT = NHALOZ*NXNBIG*NYNBIG
        IF(NCOUNT.GT.NPARAY)THEN
          WRITE(NCREPT,*)
     + 'Warning: parallel transfer array bounds exceeded in z direction'
          WRITE(NCREPT,9200)NCOUNT,NPARAY
        ENDIF

        WRITE(NCREPT,*)
        WRITE(NCREPT,*)'End of domain decomposition data'
        WRITE(NCREPT,*)'--------------------------------'
        WRITE(NCREPT,*)
        WRITE(NCREPT,9000)CLDASH

C       =======================================================================

C       INITIAL DATA
        WRITE(NCREPT,*)
        WRITE(NCREPT,*)'Initial data:'
        WRITE(NCREPT,*)'------------'
        WRITE(NCREPT,*)

C       GLOBAL DOMAIN SIZE (x,y,z)
        WRITE(NCREPT,*)'XGDLEN,YGDLEN,ZGDLEN'
        WRITE(NCREPT,9400)XGDLEN,YGDLEN,ZGDLEN
        WRITE(NCREPT,*)

C       NUMERICAL CONTROL
        WRITE(NCREPT,*)'TSTEP,NTIME1,NTIME,NSTPSW,NTDUMP,NTREPT,NTSTAT'
        WRITE(NCREPT,9300)TSTEP,NTIME1,NTIME,NSTPSW,NTDUMP,NTREPT,NTSTAT
        WRITE(NCREPT,*)

C       COLD START SWITCH
        WRITE(NCREPT,*)'NCDMPI'
        WRITE(NCREPT,9200)NCDMPI

C       INITIAL TURBULENCE GENERATOR
        WRITE(NCREPT,*)'INTURB, INSEED, SPARAM'
C        WRITE(NCREPT,9270)INTURB,INSEED,(SPARAM(IC),IC=1,NSPARM)
        WRITE(NCREPT,*)INTURB,INSEED,(SPARAM(IC),IC=1,NSPARM)

C       FLAME START OPTION
        WRITE(NCREPT,*)'INFLAM'
        WRITE(NCREPT,9200)INFLAM

C       DEFAULT INITIAL DATA
        WRITE(NCREPT,*)
        WRITE(NCREPT,*)'PRIN,TRIN,URIN,VRIN,WRIN'
        WRITE(NCREPT,9400)PRIN,TRIN,URIN,VRIN,WRIN
C       CHECK NUMBER OF SPECIES
        IF(NSPREQ.NE.NSPCMX)THEN
          WRITE(NCREPT,*)'Warning: INDATA: no. of species mismatch'
          WRITE(NCREPT,*)'Global value:'
          WRITE(NCREPT,9200)NSPCMX
          WRITE(NCREPT,*)'Required value in control file:'
          WRITE(NCREPT,9200)NSPREQ
          WRITE(NCREPT,*)'Global value takes precedence'
          WRITE(NCREPT,*)
        ENDIF
C       INITIAL SPECIES MASS FRACTIONS
        WRITE(NCREPT,*)'ISPEC,YRIN'
        DO ISPEC = 1,NSPEC
C          WRITE(NCREPT,9450)ISPEC,YRIN(ISPEC)
          WRITE(NCREPT,*)ISPEC,YRIN(ISPEC)
        ENDDO
C       CHECK INITIAL SPECIES MASS FRACTIONS
        FORNOW = ZERO
        DO ISPEC = 1,NSPEC
          FORNOW = FORNOW + YRIN(ISPEC)
        ENDDO
        IF(ABS(FORNOW-ONE).GT.YTOLER)THEN
          WRITE(NCREPT,*)
     +   'Warning: INDATA: initial mass fractions do not sum to unity:',
     +   ABS(FORNOW-ONE)
          WRITE(NCREPT,*)
        ENDIF

C       GLOBAL BOUNDARY CONDITION TYPES
        WRITE(NCREPT,*)
        WRITE(NCREPT,*)'NGBCXL,NGBCXR,NGBCYL,NGBCYR,NGBCZL,NGBCZR'
        WRITE(NCREPT,9250)NGBCXL,NGBCXR,NGBCYL,NGBCYR,NGBCZL,NGBCZR

        WRITE(NCREPT,*)
        WRITE(NCREPT,*)'End of initial data'
        WRITE(NCREPT,*)'-------------------'
        WRITE(NCREPT,*)
        WRITE(NCREPT,9000)CLDASH

      ENDIF

C     =========================================================================

C     GET THE CHEMICAL DATA
C     =====================
      CALL CHEMIN

C     =========================================================================

      IF(IPROC.EQ.0)THEN

C       REPORT THE CHEMICAL DATA
C       ========================

        WRITE(NCREPT,*)
        WRITE(NCREPT,*)'Chemical data:'
        WRITE(NCREPT,*)'-------------'
        WRITE(NCREPT,*)

C       SPECIES LIST
        WRITE(NCREPT,*)'Number of species:'
        WRITE(NCREPT,'(I5)')NSPEC
C       CHECK NUMBER OF SPECIES
        IF(NSPEC.NE.NSPCMX)THEN
          WRITE(NCREPT,*)'Warning: INDATA: no. of species mismatch'
          WRITE(NCREPT,*)'Global value:'
          WRITE(NCREPT,9200)NSPCMX
          WRITE(NCREPT,*)'Required value in chemical data file:'
          WRITE(NCREPT,9200)NSPEC
          WRITE(NCREPT,*)'Chemical data file value takes precedence'
          WRITE(NCREPT,*)
        ENDIF
        WRITE(NCREPT,*)'List of species:'
        WRITE(NCREPT,*)'  No.  Symbol         Mol. Mass'
        DO ISPEC = 1,NSPEC
          WRITE(NCREPT,'(I5,3X,A10,3X,1PE12.4)')
     +          ISPEC,SPCSYM(ISPEC),WMOLAR(ISPEC)
        ENDDO
        WRITE(NCREPT,*)

C       THERMODYNAMIC DATA
        WRITE(NCREPT,*)'Species thermodynamic data:'
        WRITE(NCREPT,'("  Reference pressure: ",1PE12.4)')PREFGB
        WRITE(NCREPT,*)' Spec.  No of T intervals   ',
     +                'Interval   T low       T high       No of coeffs'
        DO ISPEC = 1,NSPEC
          IC = 1
          WRITE(NCREPT,'(I5,6X,I5,9X,I5,8X,2(1PE12.4),I8)')
     +          ISPEC,NTINT(ISPEC),
     +          IC,TINTLO(IC,ISPEC),TINTHI(IC,ISPEC),NCOFCP(IC,ISPEC)
          DO IC = 2,NTINT(ISPEC)
            WRITE(NCREPT,'(25X,I5,8X,2(1PE12.4),I8)')
     +          IC,TINTLO(IC,ISPEC),TINTHI(IC,ISPEC),NCOFCP(IC,ISPEC)

          ENDDO
        ENDDO
        WRITE(NCREPT,*)'Cp coeffs by mass'
        WRITE(NCREPT,*)' Spec.  T int.  Coeff no.  Coeff.'
        DO ISPEC = 1,NSPEC
          DO IC = 1,NTINT(ISPEC)
            JC = 1
            WRITE(NCREPT,'(I5,2X,I5,5X,I5,4X,1PE15.7)')
     +            ISPEC,IC,JC,AMASCP(JC,IC,ISPEC)
            DO JC = 2,NCOFCP(IC,ISPEC)
              WRITE(NCREPT,'(17X,I5,4X,1PE15.7)')JC,AMASCP(JC,IC,ISPEC)
            ENDDO
          ENDDO
        ENDDO

        WRITE(NCREPT,*)
        WRITE(NCREPT,*)'Mass-specific Cp, Enthalpy, Entropy;',
     +                 '  Molar Gibbs fn.:'
        WRITE(NCREPT,*)' Spec.  T int.  Temp.       Cp',
     +                 '          Enthalpy    Entropy     Molar Gibbs'
        DO ISPEC = 1,NSPEC
          DO IC = 1,NTINT(ISPEC)
            DO ICP = 1,2

C             TEMPERATURE
              IF(ICP.EQ.1)TTEMP(1) = TINTLO(IC,ISPEC)
              IF(ICP.EQ.2)TTEMP(1) = TINTHI(IC,ISPEC)

C             MASS-SPECIFIC CP
              FORNOW = AMASCP(NCPOLY(IC,ISPEC),IC,ISPEC)
              DO JC = NCPOM1(IC,ISPEC),1,-1
                FORNOW = FORNOW*TTEMP(1) + AMASCP(JC,IC,ISPEC)
              ENDDO
              TTEMP(2) = FORNOW

C             MASS-SPECIFIC ENTHALPY
              FORNOW = AMASCH(NCPOLY(IC,ISPEC),IC,ISPEC)
              DO JC = NCPOM1(IC,ISPEC),1,-1
                FORNOW = FORNOW*TTEMP(1) + AMASCH(JC,IC,ISPEC)
              ENDDO
              FORNOW = AMASCH(NCENTH(IC,ISPEC),IC,ISPEC)
     +               + FORNOW*TTEMP(1)
              TTEMP(3) = FORNOW

C             MASS-SPECIFIC ENTROPY
              FORNOW = AMASCS(NCPOLY(IC,ISPEC),IC,ISPEC)
              DO JC = NCPOM1(IC,ISPEC),2,-1
                FORNOW = FORNOW*TTEMP(1) + AMASCS(JC,IC,ISPEC)
              ENDDO
              FORNOW = AMASCS(NCENPY(IC,ISPEC),IC,ISPEC)
     +               + FORNOW*TTEMP(1)
     +               + AMASCS(1,IC,ISPEC)*LOG(TTEMP(1))
              TTEMP(4) = FORNOW

C             MOLAR GIBBS FUNCTION
C             ACTUALLY GIBBS/(R^0 T) WITH PRESSURE TERM
              FORNOW = AMOLGB(NCPOLY(IC,ISPEC),IC,ISPEC)
              DO JC = NCPOM1(IC,ISPEC),1,-1
                FORNOW = AMOLGB(JC,IC,ISPEC)
     +                 + FORNOW*TTEMP(1)
              ENDDO
              FORNOW = AMOLGB(NCENTH(IC,ISPEC),IC,ISPEC)
     +                /TTEMP(1)
     +               - AMOLGB(NCENPY(IC,ISPEC),IC,ISPEC)
     +                *LOG(TTEMP(1))
     +               - FORNOW
              TTEMP(5) = FORNOW

              IF(ICP.EQ.1)THEN
                IF(IC.EQ.1)THEN
                  WRITE(NCREPT,'(I5,2X,I5,X,"l",X,5(1PE12.4))')
     +                  ISPEC,IC,(TTEMP(JC),JC=1,5)
                ELSE
                  WRITE(NCREPT,'(7X,I5,X,"l",X,5(1PE12.4))')
     +                        IC,(TTEMP(JC),JC=1,5)
                  DO JC = 1,5
      IF(ABS(TTOLD(JC)-TTEMP(JC)).GT.ABS(TTTOL*TTEMP(JC)))THEN
        WRITE(NCREPT,*)'Warning: INDATA: Mismatched thermo data'
        WRITE(NCREPT,'(I7,1PE12.4))')JC,TTEMP(JC)
      ENDIF
                  ENDDO
                ENDIF
              ELSE
                WRITE(NCREPT,'(7X,I5,X,"h",X,5(1PE12.4))')
     +                        IC,(TTEMP(JC),JC=1,5)
              ENDIF

              IF(ICP.EQ.2)THEN
                DO JC = 1,5
                  TTOLD(JC) = TTEMP(JC)
                ENDDO
              ENDIF

            ENDDO
          ENDDO
        ENDDO
        WRITE(NCREPT,*)

C       REACTION MECHANISM
C       STEP LIST
        WRITE(NCREPT,*)'Reaction mechanism:'
        WRITE(NCREPT,*)'  Number of steps:'
        WRITE(NCREPT,'(I5)')NSTEP
        IF(NSTEP.NE.NSTPMX)THEN
          WRITE(NCREPT,*)'Warning: mismatch in number of steps:'
          WRITE(NCREPT,9600)NSTEP,NSTPMX
        ENDIF
        DO ISTEP = 1,NSTEP

          WRITE(STRSTP,'(I5)')ISTEP
          ICOEF1 = 1
          ICOEF2 = LEN(STRSTP) + 3
          STROUT(ICOEF1:ICOEF2) = STRSTP//'   '
          DO ISPEC = 1,NRSLEN(ISTEP)
            STREAC = SPCSYM(NRSPEC(ISPEC,ISTEP))
            ICOEF1 = ICOEF2 + 1
            ICOEF2 = ICOEF1 + LEN(STREAC)
            STROUT(ICOEF1:ICOEF2) = STREAC
            ICOEF1 = ICOEF2 + 1
            ICOEF2 = ICOEF1
            STROUT(ICOEF1:ICOEF2) = '+'
          ENDDO
          IF(MBLIST(ISTEP).GT.0)THEN
            STREAC = BDYSYM(MBLIST(ISTEP))
            ICOEF1 = ICOEF2 + 1
            ICOEF2 = ICOEF1 + LEN(STREAC)
            STROUT(ICOEF1:ICOEF2) = STREAC
          ELSE
            ICOEF2 = ICOEF2 - 1
          ENDIF
          STRARO = ' => '
          IF(MGLIST(ISTEP).GT.0)STRARO = ' == '
          ICOEF1 = ICOEF2 + 1
          ICOEF2 = ICOEF1 + LEN(STRARO)
          STROUT(ICOEF1:ICOEF2) = STRARO
          DO ISPEC = 1,NSSLEN(ISTEP)
            ICP = 0
            DO JSPEC = 1,NRSLEN(ISTEP)
              IF(NRSPEC(JSPEC,ISTEP).EQ.NSSPEC(ISPEC,ISTEP))THEN
                ICP = ICP + 1
              ENDIF
            ENDDO
            ICP = NINT(DIFFMU(ISPEC,ISTEP)) + ICP
            IF(ICP.GT.0)THEN
              IF(ICP.GT.1)THEN
                WRITE(STRCOF,'(I1)')ICP
                ICOEF1 = ICOEF2 + 1
                ICOEF2 = ICOEF1 + LEN(STRCOF)
                STROUT(ICOEF1:ICOEF2) = STRCOF
              ENDIF
              STREAC = SPCSYM(NSSPEC(ISPEC,ISTEP))
              ICOEF1 = ICOEF2 + 1
              ICOEF2 = ICOEF1 + LEN(STREAC)
              STROUT(ICOEF1:ICOEF2) = STREAC
              ICOEF1 = ICOEF2 + 1
              ICOEF2 = ICOEF1
              STROUT(ICOEF1:ICOEF2) = '+'
            ENDIF
          ENDDO
          IF(MBLIST(ISTEP).GT.0)THEN
            STREAC = BDYSYM(MBLIST(ISTEP))
            ICOEF1 = ICOEF2 + 1
            ICOEF2 = ICOEF1 + LEN(STREAC)
            STROUT(ICOEF1:ICOEF2) = STREAC
          ELSE
            ICOEF2 = ICOEF2 - 1
          ENDIF

          WRITE(NCREPT,'(A)')STROUT(1:ICOEF2)

        ENDDO

        WRITE(NCREPT,*)
        WRITE(NCREPT,*)'Reaction parameters A,n,E:'
        DO ISTEP = 1,NSTEP
          WRITE(NCREPT,'(I5,3(2X,1PE12.4))')
     +          ISTEP,(RPARAM(ICP,ISTEP),ICP=1,3)
        ENDDO

        IF(NLIND.GT.0)THEN
          WRITE(NCREPT,*)
          WRITE(NCREPT,*)'Lindemann parameters:'
          DO ISTEP = 1,NSTEP
            IF(MLLIST(ISTEP).NE.0)THEN
              WRITE(NCREPT,'(I5,3(2X,1PE12.4))')
     +              ISTEP,(RCLIND(ICP,MLLIST(ISTEP)),ICP=1,3)
            ENDIF
          ENDDO
        ENDIF

        WRITE(NCREPT,*)
        WRITE(NCREPT,*)'Third body efficiencies:'
        DO JSPEC = 1,NBODY
          WRITE(NCREPT,'(I5,3X,A10)')JSPEC,BDYSYM(JSPEC)
          DO ISPEC = 1,NSPEC
            WRITE(NCREPT,'(I5,3X,A10,1PE12.4)')
     +            ISPEC,SPCSYM(ISPEC),EFFY3B(ISPEC,JSPEC)
          ENDDO
        ENDDO

        WRITE(NCREPT,*)
        WRITE(NCREPT,*)'End of chemical data'
        WRITE(NCREPT,*)'--------------------'
        WRITE(NCREPT,*)
        WRITE(NCREPT,9000)CLDASH

C       =======================================================================

      ENDIF

C     =========================================================================

C     GET THE TRANSPORT DATA
C     ======================
C     RSC 06-JAN-2013 MIXTURE AVERAGED TRANSPORT
      CALL DIFFIN

      IF(FLMAVT)THEN

C       =======================================================================

        IF(IPROC.EQ.0)THEN

C         REPORT THE TRANSPORT DATA
C         =========================

          WRITE(NCREPT,*)
          WRITE(NCREPT,*)'Transport data: mixture averaged transport'
          WRITE(NCREPT,*)'--------------'
          WRITE(NCREPT,*)

          WRITE(NCREPT,'(2(1PE12.4))')PDIFGB,TDIFGB
          WRITE(NCREPT,*)
          WRITE(NCREPT,*)'Viscosity'
          DO ISPEC = 1,NSPEC
            WRITE(NCREPT,'(2I5)')ISPEC,NCOVIS
            WRITE(NCREPT,'(5(1PE15.7))')
     +           (VISCCO(ICOEFF,ISPEC),ICOEFF=1,NCOVIS)
          ENDDO
          WRITE(NCREPT,*)
          WRITE(NCREPT,*)'Thermal conductivity'
          DO ISPEC = 1,NSPEC
            WRITE(NCREPT,'(2I5)')ISPEC,NCOCON
            WRITE(NCREPT,'(5(1PE15.7))')
     +           (CONDCO(ICOEFF,ISPEC),ICOEFF=1,NCOCON)
          ENDDO
          WRITE(NCREPT,*)
          WRITE(NCREPT,*)'Binary diffusion coefficient'
          DO ISPEC = 1,NSPEC
            WRITE(NCREPT,'(2I5)')ISPEC,NCODIF
            DO JSPEC = 1,ISPEC
              WRITE(NCREPT,'(I5,5(1PE15.7))')JSPEC,
     +             (DIFFCO(ICOEFF,JSPEC,ISPEC),ICOEFF=1,NCODIF)
            ENDDO
          ENDDO
          WRITE(NCREPT,*)
          WRITE(NCREPT,*)'Thermal diffusion ratio'
          DO ISPEC = 1,NSPEC
            WRITE(NCREPT,'(2I5)')ISPEC,NCOTDR
            DO JSPEC = 1,ISPEC-1
              WRITE(NCREPT,'(I5,5(1PE15.7))')JSPEC,
     +             (TDRCCO(ICOEFF,JSPEC,ISPEC),ICOEFF=1,NCOTDR)
            ENDDO
          ENDDO

C         EVALUATE TRANSPORT COEFFICIENTS FOR THE DEFAULT INITIAL STATE
          TMPLOG = LOG(TRIN/TDIFGB)

C         INITIAL DENSITY
          RTIN = ZERO
          DO ISPEC = 1,NSPEC
            RTIN = RTIN + RGSPEC(ISPEC)*YRIN(ISPEC)
          ENDDO
          RTIN = RTIN*TRIN
          DRIN = PRIN/RTIN

C         VISCOSITY FOR EACH SPECIES
          IF (FIT_FLAG .EQ. 0) THEN
 
            DO ISPEC = 1, NSPEC
              IF (QS_E(ISPEC) .EQ. 0) THEN
                FORNOW = VISCCO(NCOVIS,ISPEC)
                DO ICP = NCOVM1,1,-1
                  FORNOW = FORNOW*TMPLOG + VISCCO(ICP,ISPEC)
                ENDDO
              ENDIF
              CTRANS(ISPEC,1) = EXP(FORNOW)
            ENDDO

          ELSE IF (FIT_FLAG .EQ. 1) THEN

            DO ISPEC = 1, NSPEC
              IF (QS_E(ISPEC) .EQ. 0) THEN
                FORNOW = VISCCO(NCOVIS,ISPEC)
                DO ICP = NCOVM1,1,-1
                  FORNOW = FORNOW*LOG(TRIN) + VISCCO(ICP,ISPEC)
                ENDDO
              ENDIF
              CTRANS(ISPEC,1) = FORNOW*FORNOW*SQRT(TRIN)
            ENDDO

          ENDIF

C         COMBINATION RULE FOR VISCOSITY
          COMBO1 = ZERO
          DO ISPEC = 1, NSPEC
            IF (QS_E(ISPEC) .EQ. 0) THEN
              COMBO2 = ZERO
              DO JSPEC = 1, NSPEC
                IF (QS_E(JSPEC) .EQ. 0) THEN
                  FORNOW = SQRT(CTRANS(ISPEC,1)/CTRANS(JSPEC,1))
                  FORNOW = ONE + FORNOW*WILKO2(JSPEC,ISPEC)
                  FORNOW = WILKO1(JSPEC,ISPEC)*FORNOW*FORNOW
                  COMBO2 = COMBO2
     +                   + YRIN(JSPEC)*OVWMOL(JSPEC)*FORNOW
                ENDIF
              ENDDO
              FORNOW = CTRANS(ISPEC,1)/COMBO2
              COMBO1 = COMBO1
     +               + YRIN(ISPEC)*OVWMOL(ISPEC)*FORNOW
            ENDIF
          ENDDO
          TTEMP(1) = COMBO1

C         THERMAL CONDUCTIVITY FOR EACH SPECIES
          IF (FIT_FLAG .EQ. 0) THEN
          
            DO ISPEC = 1, NSPEC
              IF (QS_E(ISPEC) .EQ. 0) THEN
                FORNOW = CONDCO(NCOCON,ISPEC)
                DO ICP = NCOCM1,1,-1
                  FORNOW = FORNOW*TMPLOG + CONDCO(ICP,ISPEC)
                ENDDO
              ENDIF
              CTRANS(ISPEC,2) = EXP(FORNOW)
            ENDDO

          ELSE IF (FIT_FLAG .EQ. 1) THEN

            DO ISPEC = 1, NSPEC
              IF (QS_E(ISPEC) .EQ. 0) THEN
                FORNOW = CONDCO(NCOCON,ISPEC)
                DO ICP = NCOCM1,1,-1
                  FORNOW = FORNOW*LOG(TRIN) + CONDCO(ICP,ISPEC)
                ENDDO
              ENDIF
              CTRANS(ISPEC,2) = FORNOW*SQRT(TRIN)
            ENDDO

          ENDIF

C         COMBINATION RULE FOR CONDUCTIVITY
          COMBO1 = ZERO
          COMBO2 = ZERO
          COMBO3 = ZERO
          DO ISPEC = 1, NSPEC
            IF (QS_E(ISPEC) .EQ. 0) THEN
              FORNOW = YRIN(ISPEC)*OVWMOL(ISPEC)
              COMBO1 = COMBO1 + FORNOW*CTRANS(ISPEC,2)
              COMBO2 = COMBO2 + FORNOW/CTRANS(ISPEC,2)
              COMBO3 = COMBO3 + FORNOW
            ENDIF
          ENDDO
          COMBO3 = ONE/COMBO3
          COMBO1 = COMBO1*COMBO3
          COMBO2 = COMBO2*COMBO3
          TTEMP(2) = HALF*(COMBO1 + ONE/COMBO2)

C         MASS-SPECIFIC CP
          COMBO2 = ZERO
          IC = 1
          DO ISPEC = 1, NSPEC
            FORNOW = AMASCP(NCPOLY(IC,ISPEC),IC,ISPEC)
            DO JC = NCPOM1(IC,ISPEC),1,-1
              FORNOW = FORNOW*TRIN + AMASCP(JC,IC,ISPEC)
            ENDDO
            COMBO1 = FORNOW
            COMBO2 = COMBO2 + YRIN(ISPEC)*COMBO1
          ENDDO
          TTEMP(3) = COMBO2

          WRITE(NCREPT,*)
          WRITE(NCREPT,*)'         Viscosity         Conductivity'
          DO ISPEC = 1, NSPEC
            WRITE(NCREPT,'(I5,2(1PE18.7))')ISPEC,CTRANS(ISPEC,1),
     +                                           CTRANS(ISPEC,2)
          ENDDO
          WRITE(NCREPT,*)
          WRITE(NCREPT,*)
     + '         Mix viscosity     Conductivity      Prandtl no'
          WRITE(NCREPT,'(5X,3(1PE18.7))')TTEMP(1),TTEMP(2),
     +                                   TTEMP(1)*COMBO2/TTEMP(2)


C         MASS DIFFUSIVITY FOR EACH SPECIES
          DO ISPEC = 1, NSPEC

            IF (ISPEC .EQ. E_INDEX) THEN

              CTRANS(ISPEC,3) = DRIN*ELECMOB*KB*TRIN/ELECQ

            ELSE

              IF (FIT_FLAG .EQ. 0) THEN
  
                DO JSPEC = 1, NSPEC
                  IF (QS_E(JSPEC) .EQ. 0) THEN
                    FORNOW = DIFFCO(NCOCON,JSPEC,ISPEC)
                    DO ICP = NCODM1,1,-1
                    FORNOW = FORNOW*TMPLOG + DIFFCO(ICP,JSPEC,ISPEC)
                    ENDDO
                    DTRANS(JSPEC) = EXP(FORNOW)*PDIFGB/PRIN
                  ENDIF
                ENDDO
  
              ELSE IF (FIT_FLAG .EQ. 1) THEN
  
                DO JSPEC = 1, NSPEC
                  IF (QS_E(JSPEC) .EQ. 0) THEN
                    FORNOW = DIFFCO(NCOCON,JSPEC,ISPEC)
                    DO ICP = NCODM1,1,-1
                    FORNOW = FORNOW*LOG(TRIN) + DIFFCO(ICP,JSPEC,ISPEC)
                    ENDDO
                    DTRANS(JSPEC) = FORNOW*TRIN*SQRT(TRIN)/PRIN
                  ENDIF
                ENDDO
  
              ENDIF

C             COMBINATION RULE FOR MASS DIFFUSIVITY
              COMBO1 = ZERO
              COMBO2 = ZERO
              COMBO3 = ZERO
              DO JSPEC = 1, NSPEC
                IF (QS_E(JSPEC) .EQ. 0) THEN
                  FORNOW = YRIN(JSPEC) + DFCTOL
                  COMBO1 = COMBO1 + FORNOW
                  COMBO2 = COMBO2 + FORNOW*OVWMOL(JSPEC)/DTRANS(JSPEC)
                  COMBO3 = COMBO3 + YRIN(JSPEC)*OVWMOL(JSPEC)
                ENDIF
              ENDDO
              IF (QS_E(ISPEC) .EQ. 0) THEN
                FORNOW = YRIN(ISPEC) + DFCTOL
                COMBO1 = COMBO1 - FORNOW
                COMBO2 = COMBO2 - FORNOW*OVWMOL(ISPEC)/DTRANS(ISPEC)
              ENDIF
              COMBO2 = COMBO2/COMBO3
              CTRANS(ISPEC,3) = DRIN*COMBO1/COMBO2

            ENDIF

          ENDDO

C         THERMAL DIFFUSION RATIO FOR EACH SPECIES
          IF (ION_FLAG .EQ. 1) THEN

            DO ISPEC = 1, NSPEC
              CTRANS(ISPEC,4) = ZERO
            ENDDO

          ELSE
          
            TMPLOG = TRIN/TDIFGB
            DO ISPEC = 1, NSPEC
  
              DO JSPEC = 1, NSPEC
                FORNOW = TDRCCO(NCOCON,JSPEC,ISPEC)
                DO ICP = NCOTM1,1,-1
                  FORNOW = FORNOW*TMPLOG + TDRCCO(ICP,JSPEC,ISPEC)
                ENDDO
                DTRANS(JSPEC) = FORNOW
              ENDDO
  
C             COMBINATION RULE FOR THERMAL DIFFUSION RATIO
              COMBO1 = ZERO
              COMBO2 = ZERO
              DO JSPEC = 1, NSPEC
                FORNOW = YRIN(JSPEC)*OVWMOL(JSPEC)
                COMBO1 = COMBO1 + FORNOW*DTRANS(JSPEC)
                COMBO2 = COMBO2 + FORNOW
              ENDDO
              CTRANS(ISPEC,4) = COMBO1/COMBO2
  
            ENDDO
          ENDIF

          WRITE(NCREPT,*)
          WRITE(NCREPT,*)'         Diffusivity       Schmidt No',
     +                    '        Lewis No          Thermal diff'
          DO ISPEC = 1, NSPEC
            WRITE(NCREPT,'(I5,4(1PE18.7))')ISPEC,CTRANS(ISPEC,3)/DRIN,
     +                                  TTEMP(1)/CTRANS(ISPEC,3),
     +                       TTEMP(2)/(CTRANS(ISPEC,3)*TTEMP(3)),
     +                                           CTRANS(ISPEC,4)
          ENDDO

          IF (ION_FLAG .EQ. 1) THEN 
            WRITE(NCREPT,*)
            WRITE(NCREPT,*) "Ion transport"
            WRITE(NCREPT,*) "NOTE: no thermal diffusion ratio model ",
     +                      "was implemented for ionic species."
     
            WRITE(NCREPT,*) "NOTE: the binary transport between two ",
     +                      "charged species is neglected."
          ENDIF
          WRITE(NCREPT,*)
          WRITE(NCREPT,*)'End of transport data'
          WRITE(NCREPT,*)'---------------------'
          WRITE(NCREPT,*)
          WRITE(NCREPT,9000)CLDASH

        ENDIF

C       =======================================================================

      ELSE

C       =======================================================================

        IF(IPROC.EQ.0)THEN

          WRITE(NCREPT,*)
          WRITE(NCREPT,*)'Transport data: constant Lewis numbers'
          WRITE(NCREPT,*)'--------------'
          WRITE(NCREPT,*)

          WRITE(NCREPT,*)' constants A,r; ref T; Prandtl no.:'
          WRITE(NCREPT,'(4(1PE12.4))')ALAMDC,RLAMDA,TLAMDA,PRANTL
          WRITE(NCREPT,*)

          WRITE(NCREPT,*)'Spec.No.  Symbol         Lewis no.'
          DO ISPEC = 1,NSPEC
            WRITE(NCREPT,'(I8,3X,A10,3X,1PE12.4)')
     +            ISPEC,SPCSYM(ISPEC),CLEWIS(ISPEC)
          ENDDO

          WRITE(NCREPT,*)
          WRITE(NCREPT,*)'End of transport data'
          WRITE(NCREPT,*)'---------------------'
          WRITE(NCREPT,*)
          WRITE(NCREPT,9000)CLDASH

        ENDIF

C       =======================================================================

      ENDIF
C     MIXTURE AVERAGED TRANSPORT

C     =========================================================================

C     RADIATION TREATMENT
      CALL RADCIN

      IF(FLRADN)THEN

C       =======================================================================

        IF(IPROC.EQ.0)THEN

C         REPORT THE RADIATION DATA
C         =========================
          WRITE(NCREPT,*)
          WRITE(NCREPT,*)'Radiation data'
          WRITE(NCREPT,*)'--------------'
          WRITE(NCREPT,*)
          WRITE(NCREPT,*)'Planck mean absorption coefficient data'
          DO ISPEC = 1, NSPRAD
            WRITE(NCREPT,'(2I6)')NSPRID(ISPEC),NKPRAD(ISPEC)
            WRITE(NCREPT,'(5(1PE15.7))')(AKPRAD(ICP,ISPEC),ICP=1,5)
            WRITE(NCREPT,'(5(1PE15.7))')(AKPRAD(ICP,ISPEC),
     +                                   ICP=6,NKPRAD(ISPEC))
          ENDDO

          WRITE(NCREPT,*)
          WRITE(NCREPT,*)'Reference ambient temperature:'
          WRITE(NCREPT,'(1PE15.7)')TREFRN

          WRITE(NCREPT,*)
          WRITE(NCREPT,*)'Planck mean absorption coefficients:'
          DO ISPEC = 1, NSPRAD
            FORNOW = AKPRAD(NKPRAD(ISPEC),JSPEC)
            DO ICP = NKPRM1(ISPEC),1,-1
              FORNOW = FORNOW*TREFRN + AKPRAD(ICP,ISPEC)
            ENDDO
            JSPEC = NSPRID(ISPEC)
          WRITE(NCREPT,'(I6,5X,A10,1PE15.7)')JSPEC,SPCSYM(JSPEC),FORNOW
          ENDDO

          WRITE(NCREPT,*)
          WRITE(NCREPT,*)'End of radiation data'
          WRITE(NCREPT,*)'---------------------'
          WRITE(NCREPT,*)
          WRITE(NCREPT,9000)CLDASH

        ENDIF

C       =======================================================================

      ENDIF

      IF (EM_FLAG.EQ.1 .AND. EMSL_FLAG.NE.2) THEN
        IF (IPROC.EQ.0)THEN
          WRITE(NCREPT,*)
          WRITE(NCREPT,*) 
     +"WARNING: PAY ATTENTION TO THE PHITOLREL & PHITOLABS PARAMETERS!"
          WRITE(NCREPT,*)
     +"ESPECIALLY IN THE CASE OF MAGNETOSTATICS AND WHEN THE EXTERNAL"
          WRITE(NCREPT,*)
     +"POTENTIAL FIELD IS LOW THE DERIVATIVES OF THE MAGNETIC FIELDS"
          WRITE(NCREPT,*)
     +"WILL BE EXTREMELY HIGH"
          WRITE(NCREPT,*)
        ENDIF
      ENDIF

C     =========================================================================

C     END OF REPORTING OF INITIAL DATA FOR NOW
C     NOTE THAT THE REPORT FILE IS LEFT OPEN
C     FOR FURTHER REPORTING FROM OTHER INITIALISATION ROUTINES
C     AND IS CLOSED BEFORE EXIT FROM THIS SUBROUTINE

C     =========================================================================

C     INITIALISE ONLINE STATISTICS
C     ============================

C     STATISTICS ON ONE PROCESSOR ONLY
      IF(IPROC.EQ.0)THEN

C       INITIALISE THE STATISTICS FILE
        OPEN(UNIT=NCSTAT,FILE=FNSTAT,STATUS='NEW',FORM='FORMATTED')
        ENDFILE(NCSTAT)
        CLOSE(NCSTAT)

      ENDIF

C     ZERO THE STATISTICS STORAGE COUNTER
      ITSTAT = 0

C     =========================================================================

C     CHECK AND INITIALISE DUMP FILES
C     -------------------------------
      INQUIRE(FILE=FNDMPO(1),EXIST=FXDUMP)
      IF(.NOT.FXDUMP)THEN
        IF(NDOFMT.EQ.0)THEN
        OPEN(UNIT=NCDMPO,FILE=FNDMPO(1),STATUS='NEW',FORM='UNFORMATTED')
        ELSE
          OPEN(UNIT=NCDMPO,FILE=FNDMPO(1),STATUS='NEW',FORM='FORMATTED')
        ENDIF
        CLOSE(NCDMPO)
      ENDIF
      INQUIRE(FILE=FNDMPO(2),EXIST=FXDUMP)
      IF(.NOT.FXDUMP)THEN
        IF(NDOFMT.EQ.0)THEN
        OPEN(UNIT=NCDMPO,FILE=FNDMPO(2),STATUS='NEW',FORM='UNFORMATTED')
        ELSE
          OPEN(UNIT=NCDMPO,FILE=FNDMPO(2),STATUS='NEW',FORM='FORMATTED')
        ENDIF
        CLOSE(NCDMPO)
      ENDIF

      IF (EM_FLAG .EQ. 1) THEN
        INQUIRE(FILE=FNDEMO(1),EXIST=FXDUMP)
        IF(.NOT.FXDUMP)THEN
          IF(NDOFMT.EQ.0)THEN
        OPEN(UNIT=NCDMPO,FILE=FNDEMO(1),STATUS='NEW',FORM='UNFORMATTED')
          ELSE
        OPEN(UNIT=NCDMPO,FILE=FNDEMO(1),STATUS='NEW',FORM='FORMATTED')
          ENDIF
          CLOSE(NCDMPO)
        ENDIF
        INQUIRE(FILE=FNDEMO(2),EXIST=FXDUMP)
        IF(.NOT.FXDUMP)THEN
          IF(NDOFMT.EQ.0)THEN
        OPEN(UNIT=NCDMPO,FILE=FNDEMO(2),STATUS='NEW',FORM='UNFORMATTED')
          ELSE
        OPEN(UNIT=NCDMPO,FILE=FNDEMO(2),STATUS='NEW',FORM='FORMATTED')
          ENDIF
          CLOSE(NCDMPO)
        ENDIF
      ENDIF

C     ==========================================================================

C     INITIALISE ADDITIONAL PARAMETERS
C     ================================

C     SET VALUE OF PI
C     ---------------
      PI = FOUR*ATAN(ONE)

C     SET VALUE OF LN(10)
C     -------------------
      CLNTEN = LOG(1.0D1)

C     TIME STEPPING
C     -------------
      ETIME = ZERO
      NTIME2 = NTIME1+NTIME-1
      ITIME = 0

C     =========================================================================

C     INITIALISE BOUNDARIES
C     =====================
      CALL BCINIT

C     =========================================================================

C     INITIALISE THE VELOCITY FIELD
C     =============================
C     NOTE: ALL VARIABLES ARE INITIALISED ON STANDARD SIZE DOMAIN ONLY

C     PRE-INITIALISE THE VELOCITY FIELD TO ZERO
C     ---------------------------------
      DO KC = KSTAL,KSTOL
        DO JC = JSTAL,JSTOL
          DO IC = ISTAL,ISTOL

            URUN(IC,JC,KC) = ZERO
            VRUN(IC,JC,KC) = ZERO
            WRUN(IC,JC,KC) = ZERO

          ENDDO
        ENDDO
      ENDDO

C     -------------------------------------------------------------------------

C     INITIAL TURBULENCE GENERATOR
C     ----------------------------

C     GENERATE FRESH INITIAL TURBULENCE
      IF(INTURB.EQ.1)CALL TURBIN

C     COPY TURBULENT INFLOW VELOCITY FIELD INTO THE DOMAIN
      IF(INTURB.EQ.2)THEN

        DO KC = KSTAL,KSTOL
          DO JC = JSTAL,JSTOL
            DO IC = ISTAL,ISTOL

              URUN(IC,JC,KC) = STORE4(IC,JC,KC)
              VRUN(IC,JC,KC) = STORE5(IC,JC,KC)
              WRUN(IC,JC,KC) = STORE6(IC,JC,KC)

            ENDDO
          ENDDO
        ENDDO

      ENDIF

C     -------------------------------------------------------------------------

C     ADD ON THE DEFAULT MEAN VELOCITY
C     --------------------------------
      DO KC = KSTAL,KSTOL
        DO JC = JSTAL,JSTOL
          DO IC = ISTAL,ISTOL

            URUN(IC,JC,KC) = URIN + URUN(IC,JC,KC)
            VRUN(IC,JC,KC) = VRIN + VRUN(IC,JC,KC)
            WRUN(IC,JC,KC) = WRIN + WRUN(IC,JC,KC)

          ENDDO
        ENDDO
      ENDDO

C     =========================================================================

C     INITIALISE THE SCALAR FIELD
C     ===========================
C     NOTE: ALL VARIABLES ARE INITIALISED ON STANDARD SIZE DOMAIN ONLY

C     PRE-INITIALISE SPECIES MASS FRACTIONS TO DEFAULT VALUES
C     -------------------------------------
      DO ISPEC = 1,NSPEC

        DO KC = KSTAL,KSTOL
          DO JC = JSTAL,JSTOL
            DO IC = ISTAL,ISTOL

              YRUN(IC,JC,KC,ISPEC) = YRIN(ISPEC)

            ENDDO
          ENDDO
        ENDDO

      ENDDO

C     PRE-INITIALISE PRESSURE AND TEMPERATURE TO DEFAULT VALUES
C     ---------------------------------------
C     BIGGER SIZE ARRAYS
      DO KC = KSTAB,KSTOB
        DO JC = JSTAB,JSTOB
          DO IC = ISTAB,ISTOB

            PRUN(IC,JC,KC) = PRIN
            TRUN(IC,JC,KC) = TRIN

          ENDDO
        ENDDO
      ENDDO

C     INITIAL DENSITY
C     ---------------
      RTIN = ZERO
      DO ISPEC = 1,NSPEC
        RTIN = RTIN + RGSPEC(ISPEC)*YRIN(ISPEC)
      ENDDO
      RTIN = RTIN*TRIN
      DRIN = PRIN/RTIN

C     INITIAL INTERNAL ENERGY
C     -----------------------
      ERIN = ZERO
      DO ISPEC = 1,NSPEC

C       TEMPERATURE INTERVAL INDEX
        ITINT = 1
1010    CONTINUE
          IF(TRIN.GT.TINTHI(ITINT,ISPEC))THEN
            IF(ITINT.LT.NTINT(ISPEC))THEN
              ITINT = ITINT + 1
              GOTO 1010
            ENDIF
          ENDIF
C       END OF LOOP 1010

        FORNOW = AMASCH(NCPOLY(ITINT,ISPEC),ITINT,ISPEC)
        DO ICP = NCPOM1(ITINT,ISPEC),1,-1
          FORNOW = FORNOW*TRIN + AMASCH(ICP,ITINT,ISPEC)
        ENDDO
        FORNOW = AMASCH(NCENTH(ITINT,ISPEC),ITINT,ISPEC) + FORNOW*TRIN
        ERIN = ERIN + FORNOW*YRIN(ISPEC)

      ENDDO
      FORNOW = URIN*URIN + VRIN*VRIN + WRIN*WRIN
      ERIN = ERIN - RTIN + HALF*FORNOW

C     -------------------------------------------------------------------------

C     INITIAL FLAME GENERATOR
C     -----------------------
      IF(INFLAM.EQ.1)THEN

C       GENERATE AN INITIAL THERMOCHEMICAL FIELD
C       TEMPERATURE, PRESSURE AND MASS FRACTIONS
C       MODIFY VELOCITIES AS REQUIRED
        CALL FLAMIN

      ENDIF

C     -------------------------------------------------------------------------

C     DENSITY FIELD
C     -------------
C     USE STORE1 AS AN ACCUMULATOR FOR MIXTURE GAS CONSTANT
C     INITIALISE TO ZERO
      DO KC = KSTAL,KSTOL
        DO JC = JSTAL,JSTOL
          DO IC = ISTAL,ISTOL

            STORE1(IC,JC,KC) = ZERO

          ENDDO
        ENDDO
      ENDDO

C     MIXTURE GAS CONSTANT
      DO ISPEC = 1,NSPEC

        DO KC = KSTAL,KSTOL
          DO JC = JSTAL,JSTOL
            DO IC = ISTAL,ISTOL

               STORE1(IC,JC,KC) = STORE1(IC,JC,KC)
     +                          + RGSPEC(ISPEC)*YRUN(IC,JC,KC,ISPEC)

            ENDDO
          ENDDO
        ENDDO

      ENDDO

C     DENSITY
      DO KC = KSTAL,KSTOL
        DO JC = JSTAL,JSTOL
          DO IC = ISTAL,ISTOL

            STORE1(IC,JC,KC) = STORE1(IC,JC,KC)*TRUN(IC,JC,KC)
            DRUN(IC,JC,KC) = PRUN(IC,JC,KC)/STORE1(IC,JC,KC)

          ENDDO
        ENDDO
      ENDDO
C                                                             STORE1 = T*MIX RG
C     -------------------------------------------------------------------------

C     INTERNAL ENERGY FIELD
C     ---------------------
C     INITIALISE TEMPERATURE INTERVAL INDEX
C     FOR ALL SPECIES LOCATE TEMPERATURE IN AN INTERVAL
C     BIGGER SIZE ARRAY
      DO KC = KSTAB,KSTOB
        DO JC = JSTAB,JSTOB
          DO IC = ISTAB,ISTOB

            DO IINDEX = 1,NINTMX
              ITNDEX(IC,JC,KC,IINDEX) = 0
            ENDDO

            DO ISPEC = 1,NSPEC

              ITINT = 1
1000          CONTINUE
                IF(TRUN(IC,JC,KC).GT.TINTHI(ITINT,ISPEC))THEN
                  IF(ITINT.LT.NTINT(ISPEC))THEN
                    ITINT = ITINT + 1
                    GOTO 1000
                  ENDIF
                ENDIF
C             END OF LOOP 1000

C             SET THE TEMPERATURE INDEX
              IINDEX = 1 + (ISPEC-1)/NSPIMX
              IPOWER = ISPEC - (IINDEX-1)*NSPIMX - 1
              ITNDEX(IC,JC,KC,IINDEX) = ITNDEX(IC,JC,KC,IINDEX)
     +                          +(ITINT-1)*NTBASE**IPOWER

            ENDDO

          ENDDO
        ENDDO
      ENDDO

C     PRE-INITIALISE INTERNAL ENERGY TO ZERO
      DO KC = KSTAL,KSTOL
        DO JC = JSTAL,JSTOL
          DO IC = ISTAL,ISTOL

            ERUN(IC,JC,KC) = ZERO

          ENDDO
        ENDDO
      ENDDO

C     INITIALISE INTERNAL ENERGY
      DO ISPEC = 1,NSPEC

C       TEMPERATURE INTERVAL INDEXING
        IINDEX = 1 + (ISPEC-1)/NSPIMX
        IPOWER = ISPEC - (IINDEX-1)*NSPIMX - 1
        ICOEF2 = NTBASE**IPOWER
        ICOEF1 = ICOEF2*NTBASE

C       USE THERMOCHEMICAL DATA
        DO KC = KSTAL,KSTOL
          DO JC = JSTAL,JSTOL
            DO IC = ISTAL,ISTOL

              ITINT = 1 + MOD(ITNDEX(IC,JC,KC,IINDEX),ICOEF1)/ICOEF2
              FORNOW = AMASCH(NCPOLY(ITINT,ISPEC),ITINT,ISPEC)
              DO ICP = NCPOM1(ITINT,ISPEC),1,-1
                FORNOW = FORNOW*TRUN(IC,JC,KC) + AMASCH(ICP,ITINT,ISPEC)
              ENDDO
              FORNOW = AMASCH(NCENTH(ITINT,ISPEC),ITINT,ISPEC)
     +               + FORNOW*TRUN(IC,JC,KC)

              ERUN(IC,JC,KC) = ERUN(IC,JC,KC)
     +                       + FORNOW*YRUN(IC,JC,KC,ISPEC)

            ENDDO
          ENDDO
        ENDDO

      ENDDO

C     FINALISE INTERNAL ENERGY
      DO KC = KSTAL,KSTOL
        DO JC = JSTAL,JSTOL
          DO IC = ISTAL,ISTOL

            FORNOW = URUN(IC,JC,KC)*URUN(IC,JC,KC)
     +             + VRUN(IC,JC,KC)*VRUN(IC,JC,KC)
     +             + WRUN(IC,JC,KC)*WRUN(IC,JC,KC)

            ERUN(IC,JC,KC) = ERUN(IC,JC,KC)
     +                     - STORE1(IC,JC,KC)
     +                     + HALF*FORNOW

          ENDDO
        ENDDO
      ENDDO

C                                                              ALL STORES CLEAR
C     =========================================================================

C     CONVERT VARIABLES TO CONSERVATIVE FORM
C     ======================================
      DO KC = KSTAL,KSTOL
        DO JC = JSTAL,JSTOL
          DO IC = ISTAL,ISTOL

            URUN(IC,JC,KC) = DRUN(IC,JC,KC)*URUN(IC,JC,KC)
            VRUN(IC,JC,KC) = DRUN(IC,JC,KC)*VRUN(IC,JC,KC)
            WRUN(IC,JC,KC) = DRUN(IC,JC,KC)*WRUN(IC,JC,KC)

            ERUN(IC,JC,KC) = DRUN(IC,JC,KC)*ERUN(IC,JC,KC)

          ENDDO
        ENDDO
      ENDDO

      DO ISPEC = 1,NSPEC
        DO KC = KSTAL,KSTOL
          DO JC = JSTAL,JSTOL
            DO IC = ISTAL,ISTOL

              YRUN(IC,JC,KC,ISPEC) = DRUN(IC,JC,KC)*YRUN(IC,JC,KC,ISPEC)

            ENDDO
          ENDDO
        ENDDO
      ENDDO

C     =========================================================================

C     EXECUTE REQUIRED STARTUP
C     ========================

C     COLD START SWITCH
C     -----------------
      IF(NCDMPI.EQ.1)THEN

C       =======================================================================
C       WARM START
C       =======================================================================

C       -----------------------------------------------------------------------
C       THIS BLOCK MAY BE MODIFIED AS REQUIRED
C       TO BLEND INITIAL VELOCITY AND SCALAR FIELDS
C       WITH PREVIOUSLY DUMPED DATA
C       -----------------------------------------------------------------------

C       RESTART FROM FULL DUMP FILES
C       ----------------------------
C       READ THE DATA FROM DUMP INPUT FILE 1
C       NOTE THAT URUN,VRUN,WRUN,ERUN AND YRUN ARE ALL IN CONSERVATIVE FORM
C       RSC 11-JUL-2009 ADD A DUMP FORMAT SWITCH
        IF(NDIFMT.EQ.0)THEN

C         UNFORMATTED DUMP INPUT
          OPEN(UNIT=NCDMPI,FILE=FNDMPO(1),STATUS='OLD',
     +         FORM='UNFORMATTED')
          READ(NCDMPI)NXDMAX,NYDMAX,NZDMAX,NDSPEC,
     +                DRUN,URUN,VRUN,WRUN,ERUN,YRUN,
     +                ETIME,TSTEP,ERROLD,ERRLDR

C         SIZE ERROR CHECK
          IF(NXDMAX.NE.NXNODE)WRITE(6,*)'Dump input size error: x'
          IF(NYDMAX.NE.NYNODE)WRITE(6,*)'Dump input size error: y'
          IF(NZDMAX.NE.NZNODE)WRITE(6,*)'Dump input size error: z'
          IF(NDSPEC.NE.NSPEC)WRITE(6,*)'Dump input size error: species'

          CLOSE(NCDMPI)

        ELSE

C         FORMATTED DUMP INPUT
          OPEN(UNIT=NCDMPI,FILE=FNDMPO(1),STATUS='OLD',FORM='FORMATTED')
          READ(NCDMPI,*)NXDMAX,NYDMAX,NZDMAX,NDSPEC

C         SIZE ERROR CHECK
          IF(NXDMAX.NE.NXNODE)WRITE(6,*)'Dump input size error: x'
          IF(NYDMAX.NE.NYNODE)WRITE(6,*)'Dump input size error: y'
          IF(NZDMAX.NE.NZNODE)WRITE(6,*)'Dump input size error: z'
          IF(NDSPEC.NE.NSPEC)WRITE(6,*)'Dump input size error: species'

          DO KC = 1, NZNODE
            DO JC = 1, NYNODE
              DO IC = 1, NXNODE
                READ(NCDMPI,*)DRUN(IC,JC,KC),
     +                     URUN(IC,JC,KC),VRUN(IC,JC,KC),WRUN(IC,JC,KC),
     +                        ERUN(IC,JC,KC),
     +                       (YRUN(IC,JC,KC,ISPEC),ISPEC=1,NSPEC)
              ENDDO
            ENDDO
          ENDDO

          READ(NCDMPI,*)ETIME,TSTEPTEMP,ERROLD,ERRLDR

          CLOSE(NCDMPI)

          IF (NSTPSW.EQ.1) TSTEP = TSTEPTEMP

        ENDIF

C       =======================================================================
C       WARM START COMPLETE
C       =======================================================================

      ENDIF

C     ==========================================================================

C     INITIALISE TIME-STEPPING RHS TERMS
C     ==================================
C     BIGGER SIZE ARRAYS

C     PRE-INITIALISE TO DEFAULT VALUES
      DURIN = DRIN*URIN
      DVRIN = DRIN*VRIN
      DWRIN = DRIN*WRIN
      DERIN = DRIN*ERIN
      DO ISPEC = 1,NSPEC
        DYRIN(ISPEC) = DRIN*YRIN(ISPEC)
      ENDDO

      DO KC = KSTAB,KSTOB
        DO JC = JSTAB,JSTOB
          DO IC = ISTAB,ISTOB

            DRHS(IC,JC,KC) = DRIN
            URHS(IC,JC,KC) = DURIN
            VRHS(IC,JC,KC) = DVRIN
            WRHS(IC,JC,KC) = DWRIN
            ERHS(IC,JC,KC) = DERIN

          ENDDO
        ENDDO
      ENDDO

      DO ISPEC = 1,NSPEC
        DO KC = KSTAB,KSTOB
          DO JC = JSTAB,JSTOB
            DO IC = ISTAB,ISTOB

              YRHS(IC,JC,KC,ISPEC) = DYRIN(ISPEC)

            ENDDO
          ENDDO
        ENDDO
      ENDDO


C     NOTE THAT THESE ARE BIGGER SIZE ARRAYS
C     BUT THAT NO HALO DATA IS YET AVAILABLE
C     THEREFORE ONLY THE STANDARD DOMAIN SIZE IS INITIALISED
      DO KC = KSTAL,KSTOL
        DO JC = JSTAL,JSTOL
          DO IC = ISTAL,ISTOL

            DRHS(IC,JC,KC) = DRUN(IC,JC,KC)
            URHS(IC,JC,KC) = URUN(IC,JC,KC)
            VRHS(IC,JC,KC) = VRUN(IC,JC,KC)
            WRHS(IC,JC,KC) = WRUN(IC,JC,KC)
            ERHS(IC,JC,KC) = ERUN(IC,JC,KC)

          ENDDO
        ENDDO
      ENDDO

      DO ISPEC = 1,NSPEC
        DO KC = KSTAL,KSTOL
          DO JC = JSTAL,JSTOL
            DO IC = ISTAL,ISTOL

              YRHS(IC,JC,KC,ISPEC) = YRUN(IC,JC,KC,ISPEC)

            ENDDO
          ENDDO
        ENDDO
      ENDDO

C     =========================================================================

C     INITIAL PARALLEL DATA TRANSFER
C     ==============================
C     INITIALISES TIME-STEPPING RHS TERMS TO BIGGER DOMAIN SIZE
      CALL PARFER

C     =========================================================================

C     INITIAL TEMPERATURE AND PRESSURE
C     ================================
      CALL TEMPIN

C     =========================================================================

C     INITIALISE TIME STEPPING
C     ========================
      CALL DTINIT

C     ==========================================================================

C     INITIALISE SPATIAL DIFFERENTIATORS
C     ==================================
      CALL DFINIT

C     ==========================================================================

C     INITIALISE SPATIAL FILTERING
C     ============================
      CALL FLINIT

C     ==========================================================================

C     CLOSE THE REPORT FILE
C     =====================
      IF(IPROC.EQ.0)THEN

        WRITE(NCREPT,9000)CLDASH
        WRITE(NCREPT,*)

        CLOSE(NCREPT)

      ENDIF

C     ==========================================================================

C     MAKE AN ADDITIONAL REPORT FILE THAT CONTAINS COMPUTATIONAL DETAILS
C     ===============================================
      IF(IPROC.EQ.0)THEN
        OPEN(UNIT=NCREPT,FILE=FNDETS,STATUS='NEW',FORM='FORMATTED')
        
        WRITE(NCREPT,*) "SIMULATION DETAILS"
        WRITE(NCREPT,*)
        WRITE(NCREPT,*) "GLOBAL GRID: NX NY NZ"
        WRITE(NCREPT,*) "com_senga.h : ",NXGLBL,NYGLBL,NZGLBL
        WRITE(NCREPT,*) "cont.dat :    ",NXGREQ,NYGREQ,NZGREQ
        WRITE(NCREPT,*)
        IF (NXGREQ .NE. NXGLBL) THEN
          IF(IPROC.EQ.0)THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "UNEQUAL GRID DEFINED IN COM_SENGA.H",
     +                    " AND CONT.DAT"
          CLOSE(NCERRM)
          ENDIF
          CALL FINISH
        ENDIF
        IF (NYGREQ .NE. NYGLBL) THEN
          IF(IPROC.EQ.0)THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "UNEQUAL GRID DEFINED IN COM_SENGA.H",
     +                    " AND CONT.DAT"
          CLOSE(NCERRM)
          ENDIF
          CALL FINISH
        ENDIF
        IF (NZGREQ .NE. NZGLBL) THEN
          IF(IPROC.EQ.0)THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "UNEQUAL GRID DEFINED IN COM_SENGA.H",
     +                    " AND CONT.DAT"
          CLOSE(NCERRM)
          ENDIF
          CALL FINISH
        ENDIF

        WRITE(NCREPT,*) "NUMBER OF PROCESSORS: NPX NPY NPZ"
        WRITE(NCREPT,*) "com_senga.h : ",NXPROC, NYPROC, NZPROC
        WRITE(NCREPT,*) "cont.dat :    ",NXPREQ,NYPREQ,NZPREQ
        WRITE(NCREPT,*)

        IF (NXPREQ .NE. NXPROC) THEN
          IF(IPROC.EQ.0)THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "UNEQUAL NUMBER OF PROCESSORS DEFINED ",
     +                    "IN COM_SENGA.H AND CONT.DAT"
          CLOSE(NCERRM)
          ENDIF
          CALL FINISH
        ENDIF
        IF (NYPREQ .NE. NYPROC) THEN
          IF(IPROC.EQ.0)THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "UNEQUAL NUMBER OF PROCESSORS DEFINED ",
     +                    "IN COM_SENGA.H AND CONT.DAT"
          CLOSE(NCERRM)
          ENDIF
          CALL FINISH
        ENDIF
        IF (NZPREQ .NE. NZPROC) THEN
          IF(IPROC.EQ.0)THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "UNEQUAL NUMBER OF PROCESSORS DEFINED ",
     +                    "IN COM_SENGA.H AND CONT.DAT"
          CLOSE(NCERRM)
          ENDIF
          CALL FINISH
        ENDIF
  
        WRITE(NCREPT,*) "LOCAL GRID: NX NY NZ"
        WRITE(NCREPT,*) "com_senga.h : ",NXSIZE,NYSIZE,NZSIZE
        WRITE(NCREPT,*)
  
        WRITE(NCREPT,*) "HALO CELLS :  ",NHALOX,NHALOY,NHALOZ
        WRITE(NCREPT,*)
  
        IF (EM_FLAG .NE. 1) THEN 
          IF (NXPROC .EQ. 1) THEN
            IF (NHALOX .NE. 0) THEN
              IF(IPROC.EQ.0)THEN
             OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
              WRITE(NCERRM,*) "IF NXPROC IS 1 THEN SET NHALOX TO ZERO"
              CLOSE(NCERRM)
              ENDIF
              CALL FINISH
            ENDIF
          ENDIF
          IF (NYPROC .EQ. 1) THEN
            IF (NHALOY .NE. 0) THEN
              IF(IPROC.EQ.0)THEN
             OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
              WRITE(NCERRM,*) "IF NYPROC IS 1 THEN SET NHALOY TO ZERO"
              CLOSE(NCERRM)
              ENDIF
              CALL FINISH
            ENDIF
          ENDIF
          IF (NZPROC .EQ. 1) THEN
            IF (NHALOZ .NE. 0) THEN
              IF(IPROC.EQ.0)THEN
             OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
              WRITE(NCERRM,*) "IF NZPROC IS 1 THEN SET NHALOZ TO ZERO"
              CLOSE(NCERRM)
              ENDIF
              CALL FINISH
            ENDIF
          ENDIF
        ENDIF
        IF (NXPROC .NE. 1) THEN
          IF (NHALOX .LT. 5) THEN
            IF(IPROC.EQ.0)THEN
            OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
            WRITE(NCERRM,*) "SET NHALOX TO 5"
            CLOSE(NCERRM)
            ENDIF
            CALL FINISH
          ENDIF
        ENDIF
        IF (NYPROC .NE. 1) THEN
          IF (NHALOY .LT. 5) THEN
            IF(IPROC.EQ.0)THEN
            OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
            WRITE(NCERRM,*) "SET NHALOY TO 5"
            CLOSE(NCERRM)
            ENDIF
            CALL FINISH
          ENDIF
        ENDIF
        IF (NZPROC .NE. 1) THEN
          IF (NHALOZ .LT. 5) THEN
            IF(IPROC.EQ.0)THEN
            OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
            WRITE(NCERRM,*) "SET NHALOZ TO 5"
            CLOSE(NCERRM)
            ENDIF
            CALL FINISH
          ENDIF
        ENDIF
        WRITE(NCREPT,*) "NPARRAY FOR COMMUNICATIONS : ", NPARAY
        WRITE(NCREPT,*)
  
        WRITE(NCREPT,*) "CHEMISTRY MECHANISM"
        WRITE(NCREPT,*) "NUMBER OF SPECIES :        ", NSPCMX
        WRITE(NCREPT,*) "NUMBER OF REACTION STEPS : ", NSTPMX
        WRITE(NCREPT,*) "MASS FRACTION TOLERANCE  : ", DFCTOL
        WRITE(NCREPT,*)
        WRITE(NCREPT,*) "MAX NUMBERS OF POLYNOMIAL COEFFICIENTS"
        WRITE(NCREPT,*) "DIFFUSIVITY :  ", NDCFMX
        WRITE(NCREPT,*) "VISCOSITY :    ", NVCFMX
        WRITE(NCREPT,*) "CONDICTIVITY : ", NCCFMX
        WRITE(NCREPT,*)
        WRITE(NCREPT,*) "POLYNOMIAL FITTING FLAG : ", FIT_FLAG
        WRITE(NCREPT,*)
  
        WRITE(NCREPT,*) "ELECTROMAGNETIC FIELD RELATED DETAILS"
        WRITE(NCREPT,*) "IONIC SPECIES FLAG :                ",ION_FLAG
        WRITE(NCREPT,*) "ELECTROMAGNETING FIELD FLAG :       ",EM_FLAG
        WRITE(NCREPT,*) "ELECTROMAGNETIC FIELD SOLVER FLAG : ",EMSL_FLAG
        WRITE(NCREPT,*)
  
        WRITE(NCREPT,*) "CPML REGIONS"
        WRITE(NCREPT,*) "CPMLNCELLSXL :", CPMLNCELLSXL
        WRITE(NCREPT,*) "CPMLNCELLSXR :", CPMLNCELLSXR
        WRITE(NCREPT,*) "CPMLNCELLSYL :", CPMLNCELLSYL
        WRITE(NCREPT,*) "CPMLNCELLSYR :", CPMLNCELLSYR
        WRITE(NCREPT,*) "CPMLNCELLSZL :", CPMLNCELLSZL
        WRITE(NCREPT,*) "CPMLNCELLSZR :", CPMLNCELLSZR
        WRITE(NCREPT,*)
  
        IF (EM_FLAG .EQ. 1) THEN 
          IF (EMSL_FLAG .EQ. 0 .OR. EMSL_FLAG .EQ. 1) THEN
            IF(CPMLNCELLSXL .NE. NHALOX .OR. CPMLNCELLSXR .NE. NHALOX 
     +      .OR. CPMLNCELLSYL .NE. NHALOY .OR. CPMLNCELLSYR .NE. NHALOY 
     +      .OR. CPMLNCELLSZL .NE. NHALOZ .OR. CPMLNCELLSZR .NE. NHALOZ
     +        ) THEN
              IF(IPROC.EQ.0)THEN
            OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
            WRITE(NCERRM,*) "FOR ELECTROSTATICS AND MAGNETOSTATICS THE",
     +        " REGIONS MUST BE THE SAME LENGTH WITH THE HALO CELLS"
              CLOSE(NCERRM)
              ENDIF
              CALL FINISH 
            ENDIF
          ENDIF
        ENDIF

C       THIS PART IN NECESSARY FOR THE EMINAMMRGA1A2X FUNCTION 
C       WHICH RUNS FROM -5 TO 5 FOR 10TH ORDER ACCURACY (AND ANY
C       IFS WOULD SLOW DOWN THE CODE)
        IF (EM_FLAG .EQ. 1) THEN 
          IF (EMSL_FLAG .EQ. 0 .OR. EMSL_FLAG .EQ. 1) THEN
            IF(NHALOX.NE.5 .OR. CPMLNCELLSXL.NE.5 .OR. 
     +         CPMLNCELLSXR .NE. 5) THEN
              IF(IPROC.EQ.0)THEN
            OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
            WRITE(NCERRM,*) "FOR ELECTROSTATICS AND MAGNETOSTATICS THE",
     +        " HALO CELLS IN X DIRECTION SHOULD ALWAYS BE EQUAL TO 5"
              CLOSE(NCERRM)
              ENDIF
              CALL FINISH 
            ENDIF
          ENDIF
        ENDIF

        CLOSE(NCREPT)


C       CHECK IF EM STATIC FIELD ARRAYS ARE COMPILED WITH THE CORRECT
C       SIZE (DETERMINED BY THE EMSTAT_FLAG)
        IF (EM_FLAG .EQ. 1) THEN 
          IF (EMSL_FLAG .EQ. 0 .OR. EMSL_FLAG .EQ. 1) THEN
            IF(EMSTAT_FLAG.NE.1) THEN
              IF(IPROC.EQ.0)THEN
            OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
            WRITE(NCERRM,*) "FOR ELECTROSTATICS AND MAGNETOSTATICS THE",
     +        " EMSTAT_FLAG SHOULD BE EQUAL TO 1"
              CLOSE(NCERRM)
              ENDIF
              CALL FINISH  
            ENDIF
          ENDIF 
        ENDIF
 
      ENDIF

C     ==========================================================================

C     ELECTROMAGNETIC FIELD
C     =====================

C     INITIALISE ELECTROMAGNETIC FIELD ARRAYS
C     =======================================

C     ELECTRIC FIELD
      DO KC = CPMLNZL,CPMLNZR
        DO JC = CPMLNYL,CPMLNYR
          DO IC = CPMLNXL,CPMLNXR

            ECX(IC,JC,KC) = ZERO
            ECY(IC,JC,KC) = ZERO
            ECZ(IC,JC,KC) = ZERO

          ENDDO
        ENDDO
      ENDDO

      DO KC = KSTAL,KSTOL
        DO JC = JSTAL,JSTOL
          DO IC = ISTAL,ISTOL

            EIX(IC,JC,KC) = ZERO
            EIY(IC,JC,KC) = ZERO
            EIZ(IC,JC,KC) = ZERO

          ENDDO
        ENDDO
      ENDDO

C     MAGNETIC FIELD
      DO KC = CPMLNZL,CPMLNZR
        DO JC = CPMLNYL,CPMLNYR
          DO IC = CPMLNXL,CPMLNXR

            HCX(IC,JC,KC) = ZERO
            HCY(IC,JC,KC) = ZERO
            HCZ(IC,JC,KC) = ZERO

            HPX(IC,JC,KC) = ZERO
            HPY(IC,JC,KC) = ZERO
            HPZ(IC,JC,KC) = ZERO

          ENDDO
        ENDDO
      ENDDO

      DO KC = KSTAL,KSTOL
        DO JC = JSTAL,JSTOL
          DO IC = ISTAL,ISTOL

            HIX(IC,JC,KC) = ZERO
            HIY(IC,JC,KC) = ZERO
            HIZ(IC,JC,KC) = ZERO

          ENDDO
        ENDDO
      ENDDO

C     ELECTROMAGNETIC FORCE
      DO KC = KSTAL,KSTOL
        DO JC = JSTAL,JSTOL
          DO IC = ISTAL,ISTOL
            DO ISPEC = 1,NSPEC

              FEMX(IC,JC,KC,ISPEC) = ZERO
              FEMY(IC,JC,KC,ISPEC) = ZERO
              FEMZ(IC,JC,KC,ISPEC) = ZERO

            ENDDO

            SYFEMX(IC,JC,KC) = ZERO
            SYFEMY(IC,JC,KC) = ZERO
            SYFEMZ(IC,JC,KC) = ZERO

          ENDDO
        ENDDO
      ENDDO

C     GRID SCALING PARAMETERS
      DO IC = CPMLNXL,CPMLNXR

        KEDX(IC) = DELTAX
        KHDX(IC) = DELTAX

      ENDDO

      DO JC = CPMLNYL,CPMLNYR

        KEDY(JC) = DELTAY
        KHDY(JC) = DELTAY

      ENDDO

      DO KC = CPMLNZL,CPMLNZR

        KEDZ(KC) = DELTAZ
        KHDZ(KC) = DELTAZ

      ENDDO

C     PERMITTIVITY, PERMEABILITY AND ELECTRICAL CONDUCTIVITY
      DO KC = CPMLNZL,CPMLNZR
        DO JC = CPMLNYL,CPMLNYR
          DO IC = CPMLNXL,CPMLNXR

            CHIE(IC,JC,KC) = ZERO

            EAP(IC,JC,KC) = E0

            EAPI(IC,JC,KC) = E0

            ELC(IC,JC,KC) = ZERO

            ELCI(IC,JC,KC) = ZERO

            CHIM(IC,JC,KC) = ZERO

            MAP(IC,JC,KC) = M0

            MAPI(IC,JC,KC) = M0

            QDENS(IC,JC,KC) = ZERO

            DO ISPEC = 1,NSPEC

              MOBIL(IC,JC,KC,ISPEC) = ZERO

              CHIELS(IC,JC,KC,ISPEC) = ZERO

              CHIMLS(IC,JC,KC,ISPEC) = ZERO

            ENDDO

          ENDDO
        ENDDO
      ENDDO
        
C       CPML ARRAYS
      IF (EMSL_FLAG .EQ. 2) THEN
      
        DO KC = CPMLNZL,CPMLNZR
          DO JC = CPMLNYL,CPMLNYR
            DO IC = CPMLNXL,0
  
              PSIEYXL(IC,JC,KC) = ZERO
              PSIEZXL(IC,JC,KC) = ZERO
  
              PSIHYXL(IC,JC,KC) = ZERO
              PSIHZXL(IC,JC,KC) = ZERO
  
            ENDDO
          ENDDO
        ENDDO
  
        DO KC = CPMLNZL,CPMLNZR
          DO JC = CPMLNYL,CPMLNYR
            DO IC = NXSIZE+1,CPMLNXR
  
              PSIEYXR(IC,JC,KC) = ZERO
              PSIEZXR(IC,JC,KC) = ZERO
  
              PSIHYXR(IC,JC,KC) = ZERO
              PSIHZXR(IC,JC,KC) = ZERO
  
            ENDDO
          ENDDO
        ENDDO
  
        DO KC = CPMLNZL,CPMLNZR
          DO JC = CPMLNYL,0
            DO IC = CPMLNXL,CPMLNXR
  
              PSIEXYL(IC,JC,KC) = ZERO
              PSIEZYL(IC,JC,KC) = ZERO
  
              PSIHXYL(IC,JC,KC) = ZERO
              PSIHZYL(IC,JC,KC) = ZERO
  
            ENDDO
          ENDDO
        ENDDO
  
        DO KC = CPMLNZL,CPMLNZR
          DO JC = NYSIZE+1,CPMLNYR
            DO IC = CPMLNXL,CPMLNXR
  
              PSIEXYR(IC,JC,KC) = ZERO
              PSIEZYR(IC,JC,KC) = ZERO
  
              PSIHXYR(IC,JC,KC) = ZERO
              PSIHZYR(IC,JC,KC) = ZERO
  
            ENDDO
          ENDDO
        ENDDO
  
        DO KC = CPMLNZL,0
          DO JC = CPMLNYL,CPMLNYR
            DO IC = CPMLNXL,CPMLNXR
  
              PSIEXZL(IC,JC,KC) = ZERO
              PSIEYZL(IC,JC,KC) = ZERO
  
              PSIHXZL(IC,JC,KC) = ZERO
              PSIHYZL(IC,JC,KC) = ZERO
  
            ENDDO
          ENDDO
        ENDDO
  
        DO KC = NZSIZE+1,CPMLNZR
          DO JC = CPMLNYL,CPMLNYR
            DO IC = CPMLNXL,CPMLNXR
  
              PSIEXZR(IC,JC,KC) = ZERO
              PSIEYZR(IC,JC,KC) = ZERO
  
              PSIHXZR(IC,JC,KC) = ZERO
              PSIHYZR(IC,JC,KC) = ZERO
  
            ENDDO
          ENDDO
        ENDDO

      ENDIF

      EM_ETIME = ZERO
      EM_COUNTER = 0

C     CHECK BOUNDARY CONDITIONS
C     ======================================

      IF (EMXL .EQ. 1 .OR. EMXR .EQ. 1) THEN
        IF (EMXL .NE. 1) THEN
          IF(IPROC.EQ.0)THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "BOTH LEFT AND RIGHT BOUNDARY CONDITIONS ",
     +               "SHOULD BE PERIODIC"
          CLOSE(NCERRM)
          ENDIF
          CALL FINISH
        ENDIF
        IF (EMXR .NE. 2) THEN
          IF(IPROC.EQ.0)THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "BOTH LEFT AND RIGHT BOUNDARY CONDITIONS ",
     +               "SHOULD BE PERIODIC"
          CLOSE(NCERRM)
          ENDIF
          CALL FINISH
        ENDIF
      ENDIF

      IF (EMYL .EQ. 1 .OR. EMYR .EQ. 1) THEN
        IF (EMYL .NE. 1) THEN
          IF(IPROC.EQ.0)THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "BOTH LEFT AND RIGHT BOUNDARY CONDITIONS ",
     +               "SHOULD BE PERIODIC"
          CLOSE(NCERRM)
          ENDIF
          CALL FINISH
        ENDIF
        IF (EMYR .NE. 1) THEN
          IF(IPROC.EQ.0)THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "BOTH LEFT AND RIGHT BOUNDARY CONDITIONS ",
     +               "SHOULD BE PERIODIC"
          CLOSE(NCERRM)
          ENDIF
          CALL FINISH
        ENDIF
      ENDIF

      IF (EMZL .EQ. 1 .OR. EMZR .EQ. 1) THEN
        IF (EMZL .NE. 1) THEN
          IF(IPROC.EQ.0)THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "BOTH LEFT AND RIGHT BOUNDARY CONDITIONS ",
     +               "SHOULD BE PERIODIC"
          CLOSE(NCERRM)
          ENDIF
          CALL FINISH
        ENDIF
        IF (EMZR .NE. 1) THEN
          IF(IPROC.EQ.0)THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "BOTH LEFT AND RIGHT BOUNDARY CONDITIONS ",
     +               "SHOULD BE PERIODIC"
          CLOSE(NCERRM)
          ENDIF
          CALL FINISH
        ENDIF
      ENDIF
      
      IF (EMSL_FLAG.EQ.2) THEN

C       THE FDTD SOLVER REQUIRES CONSTANT TIMESTEP
        IF (NSTPSW .NE. 0) THEN
          IF(IPROC.EQ.0)THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "THE FDTD SOLVER REQUIRES CONSTANT TIMESTEP"
          CLOSE(NCERRM)
          ENDIF
          CALL FINISH
        ENDIF        

C       CHECK FOR CPML BOUNDARY CONDITIONS
        CPML_FLAG = 0
        IF (EMXL .EQ. 2 .OR. EMXR .EQ. 2 .OR.
     +      EMYL .EQ. 2 .OR. EMYR .EQ. 2 .OR.
     +      EMZL .EQ. 2 .OR. EMZR .EQ. 2) THEN
              CPML_FLAG = 1
        ENDIF
  
        IF (EMXL .NE. 2 .AND. CPMLNCELLSXL .NE. 0) THEN
          IF(IPROC.EQ.0)THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "CPML CELLS SHOULD BE EQUAL TO ZERO WHEN ",
     +                    "B.C. ARE NOT CPML"
          CLOSE(NCERRM)
          ENDIF
          CALL FINISH
        ENDIF
  
        IF (EMXR .NE. 2 .AND. CPMLNCELLSXR .NE. 0) THEN
          IF(IPROC.EQ.0)THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "CPML CELLS SHOULD BE EQUAL TO ZERO WHEN ",
     +                    "B.C. ARE NOT CPML"
          CLOSE(NCERRM)
          ENDIF
          CALL FINISH
        ENDIF
  
        IF (EMYL .NE. 2 .AND. CPMLNCELLSYL .NE. 0) THEN
          IF(IPROC.EQ.0)THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "CPML CELLS SHOULD BE EQUAL TO ZERO WHEN ",
     +                    "B.C. ARE NOT CPML"
          CLOSE(NCERRM)
          ENDIF
          CALL FINISH
        ENDIF
  
        IF (EMYR .NE. 2 .AND. CPMLNCELLSYR .NE. 0) THEN
          IF(IPROC.EQ.0)THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "CPML CELLS SHOULD BE EQUAL TO ZERO WHEN ",
     +                    "B.C. ARE NOT CPML"
          CLOSE(NCERRM)
          ENDIF
          CALL FINISH
        ENDIF
  
        IF (EMZL .NE. 2 .AND. CPMLNCELLSZL .NE. 0) THEN
          IF(IPROC.EQ.0)THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "CPML CELLS SHOULD BE EQUAL TO ZERO WHEN ",
     +                    "B.C. ARE NOT CPML"
          CLOSE(NCERRM)
          ENDIF
          CALL FINISH
        ENDIF
  
        IF (EMZR .NE. 2 .AND. CPMLNCELLSZR .NE. 0) THEN
          IF(IPROC.EQ.0)THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "CPML CELLS SHOULD BE EQUAL TO ZERO WHEN ",
     +                    "B.C. ARE NOT CPML"
          CLOSE(NCERRM)
          ENDIF
          CALL FINISH
        ENDIF
      ENDIF

      
C     CHECK CPML FOR ELECTROSTATICS AND MAGNETOSTATICS
      IF (EMSL_FLAG .NE. 2 .AND. CPMLNCELLSXL .NE. 0) THEN
        IF(NXPROC.EQ.0)THEN
          IF(IPROC.EQ.0)THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "CPML CELLS SHOULD BE EQUAL TO ZERO WHEN ",
     +                    "EMSL_FLAG IS NOT 2 (FOR NXPROC.EQ.0)"
          CLOSE(NCERRM)
          ENDIF
          CALL FINISH
        ENDIF
      ENDIF

      IF (EMSL_FLAG .NE. 2 .AND. CPMLNCELLSXR .NE. 0) THEN
        IF(NXPROC.EQ.0)THEN
          IF(IPROC.EQ.0)THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "CPML CELLS SHOULD BE EQUAL TO ZERO WHEN ",
     +                    "EMSL_FLAG IS NOT 2 (FOR NXPROC.EQ.0)"
          CLOSE(NCERRM)
          ENDIF
          CALL FINISH
        ENDIF
      ENDIF

      IF (EMSL_FLAG .NE. 2 .AND. CPMLNCELLSYL .NE. 0) THEN
        IF(NYPROC.EQ.0)THEN
          IF(IPROC.EQ.0)THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "CPML CELLS SHOULD BE EQUAL TO ZERO WHEN ",
     +                    "EMSL_FLAG IS NOT 2 (FOR NYPROC.EQ.0)"
          CLOSE(NCERRM)
          ENDIF
          CALL FINISH
        ENDIF
      ENDIF

      IF (EMSL_FLAG .NE. 2 .AND. CPMLNCELLSYR .NE. 0) THEN
        IF(NYPROC.EQ.0)THEN
          IF(IPROC.EQ.0)THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "CPML CELLS SHOULD BE EQUAL TO ZERO WHEN ",
     +                    "EMSL_FLAG IS NOT 2 (FOR NYPROC.EQ.0)"
          CLOSE(NCERRM)
          ENDIF
          CALL FINISH
        ENDIF
      ENDIF

      IF (EMSL_FLAG .NE. 2 .AND. CPMLNCELLSZL .NE. 0) THEN
        IF(NZPROC.EQ.0)THEN
          IF(IPROC.EQ.0)THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "CPML CELLS SHOULD BE EQUAL TO ZERO WHEN ",
     +                    "EMSL_FLAG IS NOT 2 (FOR NZPROC.EQ.0)"
          CLOSE(NCERRM)
          ENDIF
          CALL FINISH
        ENDIF
      ENDIF

      IF (EMSL_FLAG .NE. 2 .AND. CPMLNCELLSZR .NE. 0) THEN
        IF(NZPROC.EQ.0)THEN
          IF(IPROC.EQ.0)THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "CPML CELLS SHOULD BE EQUAL TO ZERO WHEN ",
     +                    "EMSL_FLAG IS NOT 2 (FOR NZPROC.EQ.0)"
          CLOSE(NCERRM)
          ENDIF
          CALL FINISH
        ENDIF
      ENDIF
      
       
C     CHECK THAT NHALO CELLS ARE MORE THAN ONE. THIS IS NEEDED FOR THE
C     INTERPOLATION OF THE MEDIUM'S PROPERTIES
      
      IF (EM_FLAG .EQ. 1 .AND. EMSL_FLAG.EQ.2) THEN
        IF (NHALOX.LT.1 .OR. NHALOY.LT.1 .OR. NHALOZ.LT.1) THEN
          IF(IPROC.EQ.0)THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "FOR ELECTROMAGNETIC FIELD COMPUTATIONS THE ",
     +                    "NUMBER OF HALO CELLS SHOULD BE ABOVE ONE"
          CLOSE(NCERRM)     
          ENDIF       
          CALL FINISH
        ENDIF
      ENDIF

C     CHECK IF THE NUMBER OF NODES IS PERFECTLY DIVISIBLE BY PROCESSORS
      IF (EM_FLAG .EQ. 1) THEN
        IF (EMSL_FLAG.EQ.0 .OR. EMSL_FLAG.EQ.1) THEN
          IF (MOD(NXGLBL,NXPROC).NE.ZERO.OR.MOD(NYGLBL,NYPROC).NE.ZERO
     +        .OR.MOD(NZGLBL,NZPROC).NE.ZERO) THEN
            IF(IPROC.EQ.0)THEN
             OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "FOR ELECTROMAGNETIC FIELD COMPUTATIONS THE ",
     +   "NUMBER OF CELLS SHOULD BE PERFECTLY DIVISIBLE BY THE NUMBER ",
     +  "OF PROCESSORS."
              CLOSE(NCERRM)     
            ENDIF       
            CALL FINISH
          ENDIF 
        ENDIF 
      ENDIF      

C     CHECK THAT THE CORRECT DERIVATIVE FUNCTIONS ARE CALLED
      DO KC = KSTAB,KSTOB
        DO JC = JSTAB,JSTOB
          DO IC = ISTAB,ISTOB

            TEST(IC,JC,KC) = REAL(IC)*COS(REAL(JC))*EXP(REAL(KC))

          ENDDO
        ENDDO
      ENDDO      

      CALL DFBYDX(TEST,EMSTORE1)
      CALL DFBYDY(TEST,EMSTORE2)
      CALL DFBYDZ(TEST,EMSTORE3)

      CALL D2FDX2(TEST,EMSTORE4)
      CALL D2FDY2(TEST,EMSTORE5)
      CALL D2FDZ2(TEST,EMSTORE6)

      T1 = ZERO
      T2 = ZERO
      T3 = ZERO
      T4 = ZERO
      T5 = ZERO
      T6 = ZERO

      DO KC = KSTAL,KSTOL
        DO JC = JSTAL,JSTOL
          DO IC = ISTAL,ISTOL

            IF (EMSTORE1(IC,JC,KC) .GT. T1) THEN 
              T1 = EMSTORE1(IC,JC,KC)
            ENDIF

            IF (EMSTORE2(IC,JC,KC) .GT. T2) THEN 
              T2 = EMSTORE2(IC,JC,KC)
            ENDIF

            IF (EMSTORE3(IC,JC,KC) .GT. T3) THEN 
              T3 = EMSTORE3(IC,JC,KC)
            ENDIF

            IF (EMSTORE4(IC,JC,KC) .GT. T4) THEN 
              T4 = EMSTORE4(IC,JC,KC)
            ENDIF

            IF (EMSTORE5(IC,JC,KC) .GT. T5) THEN 
              T5 = EMSTORE5(IC,JC,KC)
            ENDIF

            IF (EMSTORE6(IC,JC,KC) .GT. T6) THEN 
              T6 = EMSTORE6(IC,JC,KC)
            ENDIF

          ENDDO
        ENDDO
      ENDDO      

      IF(NXSIZE .EQ. 1) THEN
        IF (T1.GT.1.0D-5 .OR. T4.GT.1.0D-5) THEN
          IF(IPROC.EQ.0)THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "THE NULL DFBYDX AND D2FDX2 SHOULD BE USED ",
     +                    "FOR 1D IN X DIRECTION."   
          CLOSE(NCERRM)     
          ENDIF       
          CALL FINISH
          ENDIF
      ELSE 
        IF (T1.LT.1.0D-5 .OR. T4.LT.1.0D-5) THEN
          IF(IPROC.EQ.0)THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "THE NORMAL DFBYDX AND D2FDX2 SHOULD BE USED."   
          CLOSE(NCERRM)     
          ENDIF       
          CALL FINISH
          ENDIF
      ENDIF 

      IF(NYSIZE .EQ. 1) THEN
        IF (T2.GT.1.0D-5 .OR. T5.GT.1.0D-5) THEN
          IF(IPROC.EQ.0)THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "THE NULL DFBYDY AND D2FDY2 SHOULD BE USED ",
     +                    "FOR 1D IN Y DIRECTION."   
          CLOSE(NCERRM)     
          ENDIF       
          CALL FINISH
          ENDIF
      ELSE 
        IF (T2.LT.1.0D-5 .OR. T5.LT.1.0D-5) THEN
          IF(IPROC.EQ.0)THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "THE NORMAL DFBYDY AND D2FDY2 SHOULD BE USED."   
          CLOSE(NCERRM)     
          ENDIF       
          CALL FINISH
          ENDIF
      ENDIF 

      IF(NZSIZE .EQ. 1) THEN
        IF (T3.GT.1.0D-5 .OR. T6.GT.1.0D-5) THEN
          IF(IPROC.EQ.0)THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "THE NULL DFBYDZ AND D2FDZ2 SHOULD BE USED ",
     +                    "FOR 1D IN Z DIRECTION."   
          CLOSE(NCERRM)     
          ENDIF       
          CALL FINISH
          ENDIF
      ELSE 
        IF (T3.LT.1.0D-5 .OR. T6.LT.1.0D-5) THEN
          IF(IPROC.EQ.0)THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "THE NORMAL DFBYDZ AND D2FDZ2 SHOULD BE USED."   
          CLOSE(NCERRM)     
          ENDIF       
          CALL FINISH
          ENDIF
      ENDIF 

      CALL D2FDXY(TEST,EMSTORE1)
      CALL D2FDXZ(TEST,EMSTORE2)
      CALL D2FDYZ(TEST,EMSTORE3)

      T1 = ZERO
      T2 = ZERO
      T3 = ZERO

      DO KC = KSTAL,KSTOL
        DO JC = JSTAL,JSTOL
          DO IC = ISTAL,ISTOL

            IF (EMSTORE1(IC,JC,KC) .GT. T1) THEN 
              T1 = EMSTORE1(IC,JC,KC)
            ENDIF

            IF (EMSTORE2(IC,JC,KC) .GT. T2) THEN 
              T2 = EMSTORE2(IC,JC,KC)
            ENDIF

            IF (EMSTORE3(IC,JC,KC) .GT. T3) THEN 
              T3 = EMSTORE3(IC,JC,KC)
            ENDIF

          ENDDO
        ENDDO
      ENDDO      

      IF(NXSIZE .EQ. 1 .OR. NYSIZE .EQ. 1) THEN
        IF (T1.GT.1.0D-5) THEN
          IF(IPROC.EQ.0)THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "THE NULL D2FDXY SHOULD BE USED ",
     +                    "FOR 1D IN X OR Y DIRECTION."   
          CLOSE(NCERRM)     
          ENDIF       
          CALL FINISH
          ENDIF
      ELSE 
        IF (T1.LT.1.0D-5) THEN
          IF(IPROC.EQ.0)THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "THE NORMAL D2FDXY SHOULD BE USED."   
          CLOSE(NCERRM)     
          ENDIF       
          CALL FINISH
          ENDIF
      ENDIF 

      IF(NXSIZE .EQ. 1 .OR. NZSIZE .EQ. 1) THEN
        IF (T2.GT.1.0D-5) THEN
          IF(IPROC.EQ.0)THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "THE NULL D2FDXZ SHOULD BE USED ",
     +                    "FOR 1D IN X OR Y DIRECTION."   
          CLOSE(NCERRM)     
          ENDIF       
          CALL FINISH
          ENDIF
      ELSE 
        IF (T2.LT.1.0D-5) THEN
          IF(IPROC.EQ.0)THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "THE NORMAL D2FDXZ SHOULD BE USED."   
          CLOSE(NCERRM)     
          ENDIF       
          CALL FINISH
          ENDIF
      ENDIF 

      IF(NYSIZE .EQ. 1 .OR. NZSIZE .EQ. 1) THEN
        IF (T3.GT.1.0D-5) THEN
          IF(IPROC.EQ.0)THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "THE NULL D2FDYZ SHOULD BE USED ",
     +                    "FOR 1D IN X OR Y DIRECTION."   
          CLOSE(NCERRM)     
          ENDIF       
          CALL FINISH
          ENDIF
      ELSE 
        IF (T3.LT.1.0D-5) THEN
          IF(IPROC.EQ.0)THEN
          OPEN(UNIT=NCERRM,FILE=FNERRM,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCERRM,*) "THE NORMAL D2FDYZ SHOULD BE USED."   
          CLOSE(NCERRM)     
          ENDIF       
          CALL FINISH
          ENDIF
      ENDIF 

C     ZERO EMSTORE ARRAYS

      DO KC = KSTAL,KSTOL
        DO JC = JSTAL,JSTOL
          DO IC = ISTAL,ISTOL

            EMSTORE1(IC,JC,KC) = ZERO
            EMSTORE2(IC,JC,KC) = ZERO
            EMSTORE3(IC,JC,KC) = ZERO
            EMSTORE4(IC,JC,KC) = ZERO
            EMSTORE5(IC,JC,KC) = ZERO
            EMSTORE6(IC,JC,KC) = ZERO

          ENDDO
        ENDDO
      ENDDO

      DO KC = CPMLNZL,CPMLNZR
        DO JC = CPMLNYL,CPMLNYR
          DO IC = CPMLNXL,CPMLNXR

            EMSTORE7(IC,JC,KC) = ZERO
            EMSTORE8(IC,JC,KC) = ZERO
            EMSTORE9(IC,JC,KC) = ZERO

          ENDDO
        ENDDO
      ENDDO


C     INITIALIZE ELECTROSTATICS AND MAGNETOSTATICS ARRAYS
      IF ((EM_FLAG .EQ. 1 .AND. EMSL_FLAG .EQ. 0).OR.
     +    (EM_FLAG .EQ. 1 .AND. EMSL_FLAG .EQ. 1)) THEN


        EMXSITER = 0 
        PHIERRREL = ZERO 
        PHIERRABS = ZERO 

        DO JC = 1,EMASIZE

          IPIV(JC) = 0

          DO IC = 1,EMASIZE

            EMA1(IC,JC) = ZERO
            EMAT(IC,JC) = ZERO
     
          ENDDO
        ENDDO

        DO KC = KSTALE,KSTOLE
          DO JC = JSTALE,JSTOLE
            DO IC = ISTALE,ISTOLE
  
              EMPHI(IC,JC,KC) = ZERO
  
            ENDDO
          ENDDO
        ENDDO

        DO KC = JSTAB,JSTOB
          DO JC = KSTAB,KSTOB

            PHIBCLIN(JC,KC) = ZERO 
            PHIBCRIN(JC,KC) = ZERO 

            PHIBCL(JC,KC) = ZERO 
            PHIBCR(JC,KC) = ZERO 

          ENDDO
        ENDDO

        CALL EMSTBC
        CALL EMSTBT

C       CREATE AN INITIAL POTENTIAL FIELD PROFILE
        DO KC = KSTAL-CPMLNCELLSZL,KSTOL+CPMLNCELLSZR
          DO JC = JSTAL-CPMLNCELLSYL,JSTOL+CPMLNCELLSYR
            DO IC = ISTAL-CPMLNCELLSXL,ISTOL+CPMLNCELLSXR
  
              INDEX = CPMLNCELLSXL+IC+EMSNY*(CPMLNCELLSYL+JC-1)
     +               +EMSNYXNZ*(CPMLNCELLSZL+KC-1)
   
              IF (IC.LT.ISTAL) THEN

                FORNOW = (PHIBCR(JC,KC)-PHIBCL(JC,KC))/REAL(NXGLBL)*
     +                         REAL(ISTAL-1+IXPROC*NXSIZE)+PHIBCL(JC,KC)

C                FORNOW = (MAXVAL(PHIBCR)-MAXVAL(PHIBCL))/REAL(NXGLBL)*
C     +                        REAL(ISTAL-1+IXPROC*NXSIZE)+MAXVAL(PHIBCL)

              ELSE IF (IC.GT.ISTOL) THEN

                FORNOW = (PHIBCR(JC,KC)-PHIBCL(JC,KC))/REAL(NXGLBL)*
     +                         REAL(ISTOL-1+IXPROC*NXSIZE)+PHIBCL(JC,KC)

C                FORNOW = (MAXVAL(PHIBCR)-MAXVAL(PHIBCL))/REAL(NXGLBL)*
C     +                        REAL(ISTOL-1+IXPROC*NXSIZE)+MAXVAL(PHIBCL)

              ELSE 

                FORNOW = (PHIBCR(JC,KC)-PHIBCL(JC,KC))/REAL(NXGLBL)*
     +                            REAL(IC-1+IXPROC*NXSIZE)+PHIBCL(JC,KC)

C                FORNOW = (MAXVAL(PHIBCR)-MAXVAL(PHIBCL))/REAL(NXGLBL)*
C     +                           REAL(IC-1+IXPROC*NXSIZE)+MAXVAL(PHIBCL)
 
              ENDIF

              EMXSC(INDEX) = FORNOW
!              EMXSP(INDEX) = FORNOW

            ENDDO
          ENDDO
        ENDDO

C     ==============================
C     ==============================

C     INITIALIZE EMINAM FUNCTIONS
C     ----------------------------
      CALL EMINAMAPPLYBC
  
      CALL EMINAMCNSTRA1
 
      CALL EMINAMCNSTRA2

      CALL EMINAMMRGA1A2X

      IF (NYSIZE.NE.1) CALL EMINAMMRGA1A2Y

      IF (NZSIZE.NE.1) CALL EMINAMMRGA1A2Z

      CALL EMINAMPRECNDR

C     ==============================
C     ==============================

      ENDIF

C     =================================================
C     =================================================

C     INITIALIZE ECX ARRAY WITH ELECTROSTATIC SOLUTION
C     -------------------------------------------------
      IF (EM_FLAG .EQ. 1 .AND. EMSL_FLAG .EQ. 2) THEN

        CALL EMINIT

      ENDIF

C     =================================================
C     =================================================

C     ==========================================================================

      RETURN

C     FORMATS FOR OUTPUT OF INITIAL DATA
9000  FORMAT(A79)
9010  FORMAT('**',75X,'**')
9020  FORMAT('**',18X,'DIRECT NUMERICAL SIMULATION CODE SENGA2',
     +            18X,'**')
9030  FORMAT('**',31X,'Stewart Cant',32X,'**')
9040  FORMAT('**',16X,'Cambridge University Engineering Department',
     +            16X,'**')
9200  FORMAT(12I6)
9250  FORMAT(6I7)
9270  FORMAT(2I5,5(1PE12.4))
9300  FORMAT(1PE12.4,6I8)
9400  FORMAT(6(1PE12.4))
9450  FORMAT(I7,1PE15.7)
9600  FORMAT(' Actual (NSPEC) = ',I5,2X,'Max (NSPCMX) = ',I5)

      END
