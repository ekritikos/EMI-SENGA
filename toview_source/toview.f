      PROGRAM TOVIEW

C     *************************************************************************
C
C     TOVIEW
C     ======
C
C     AUTHOR
C     ------
C     R.S.CANT - CAMBRIDGE UNIVERSITY ENGINEERING DEPARTMENT
C
C     CHANGE RECORD
C     -------------
C     25-MAR-2020:  CREATED
C
C     DESCRIPTION
C     -----------
C     DNS CODE SENGA2
C     POSTPROCESSES THE RESULTS
C     FOR INPUT TO PARAVIEW
C
C     FILES: RESULTS INPUT FILES     - UNIT NCRESO - NAMES FNRESO - UNFORMATTED
C            PARAVIEW OUTPUT FILES   - UNIT NCVIEW - NAMES FNVIEW - FORMATTED
C            PARAVIEW PARALLEL FILE  - UNIT NCVIEW - NAMES FNPVUE - FORMATTED
C            CONTROL FILE (OPTIONAL) - UNIT NCCONT - NAME  FNCONT - FORMATTED
C
C     *************************************************************************


C     PARAMETERS
C     ==========
C     NUMERICAL PARAMETERS
      DOUBLE PRECISION ZERO,ONE,TWO,HALF
      PARAMETER(ZERO = 0.0D0, ONE = 1.0D0, TWO = 2.0D0, HALF = 5.0D-1)
      INTEGER IONE
      PARAMETER(IONE = 1)

C     MAX NO OF CELLS,LEVELS,COMPONENTS,SPECIES
      INTEGER NXBIGL,NXBIGR,NYBIGL,NYBIGR,NZBIGL,NZBIGR
      PARAMETER(NXBIGL = 0, NYBIGL = 0, NZBIGL = 0)
      PARAMETER(NXBIGR = 250, NYBIGR = 10, NZBIGR = 10)
      INTEGER NXSIZE,NYSIZE,NZSIZE
      PARAMETER(NXSIZE = 50, NYSIZE = 50, NZSIZE = 1)
      INTEGER NCMPMX,NSPCMX
      PARAMETER(NCMPMX = 3, NSPCMX = 26)

C     FLAG FOR ELECTROMAGNETIC FIELDS
C     0: NO EXTERNAL FIELDS 
C     1: ELECTRO/MAGNETO-STATIC FIELDS
C     2: ELECTROMAGNETIC WAVES
      INTEGER EM_FLAG
      PARAMETER(EM_FLAG = 2)

C     RSC 29-APR-2014 MULTID
      DOUBLE PRECISION CELTOL
      PARAMETER(CELTOL = 1.0D-10)

C     FILTER TOLERANCES
      DOUBLE PRECISION DTOL,UTOL,ETOL,TTOL,PTOL,YTOL
      PARAMETER(DTOL = 1.0D-50, UTOL = 1.0D-50, ETOL = 1.0D-50)
      PARAMETER(TTOL = 1.0D-50, PTOL = 1.0D-50, YTOL = 1.0D-50)

C     FILENAME COMPONENTS
      CHARACTER*8 PNCONT
      CHARACTER*4 PNRESO,PNVIEW
      CHARACTER*4 PNXDAT,PNXRES,PNXVTU
      CHARACTER*5 PNPVUE,PNPVTU
      PARAMETER(PNCONT = 'contview')
      PARAMETER(PNRESO = 'reso', PNVIEW = 'view')
      PARAMETER(PNXDAT = '.dat', PNXRES = '.res')
      PARAMETER(PNXVTU = '.vtr', PNPVUE = 'pview',PNPVTU = '.pvtr')

      INTEGER LPCONT,LPRESO,LPVIEW,LPXDAT,LPXRES,LPXVTU,LPPVUE,LPPVTU
      PARAMETER(LPCONT = 8, LPRESO = 4, LPVIEW = 4)
      PARAMETER(LPXDAT = 4, LPXRES = 4)
      PARAMETER(LPXVTU = 4, LPPVUE = 5, LPPVTU = 5)

C     OUTPUT FILE LINE LENGTH
      INTEGER LENLIN
      PARAMETER(LENLIN = 79)


C     LOCAL DATA
C     ==========
      DOUBLE PRECISION
     +  YRHS(NXBIGL:NXBIGR,NYBIGL:NYBIGR,NZBIGL:NZBIGR,NSPCMX)
      DOUBLE PRECISION URHS(NXBIGL:NXBIGR,NYBIGL:NYBIGR,NZBIGL:NZBIGR)
      DOUBLE PRECISION VRHS(NXBIGL:NXBIGR,NYBIGL:NYBIGR,NZBIGL:NZBIGR)
      DOUBLE PRECISION WRHS(NXBIGL:NXBIGR,NYBIGL:NYBIGR,NZBIGL:NZBIGR)
      DOUBLE PRECISION DRHS(NXBIGL:NXBIGR,NYBIGL:NYBIGR,NZBIGL:NZBIGR)
      DOUBLE PRECISION ERHS(NXBIGL:NXBIGR,NYBIGL:NYBIGR,NZBIGL:NZBIGR)
      DOUBLE PRECISION TRUN(NXBIGL:NXBIGR,NYBIGL:NYBIGR,NZBIGL:NZBIGR)
      DOUBLE PRECISION PRUN(NXBIGL:NXBIGR,NYBIGL:NYBIGR,NZBIGL:NZBIGR)
      DOUBLE PRECISION XCRD(NXBIGL:NXBIGR)
      DOUBLE PRECISION YCRD(NYBIGL:NYBIGR)
      DOUBLE PRECISION ZCRD(NZBIGL:NZBIGR)
      DOUBLE PRECISION ETIME,TSTEP,ERROLD,ERRLDR

C     ARRAYS FOR ELECTROMAGNETIC FIELDS
      DOUBLE PRECISION EMPHI(NXBIGL:NXBIGR,NYBIGL:NYBIGR,NZBIGL:NZBIGR)
      DOUBLE PRECISION EIX(NXBIGL:NXBIGR,NYBIGL:NYBIGR,NZBIGL:NZBIGR)
      DOUBLE PRECISION EIY(NXBIGL:NXBIGR,NYBIGL:NYBIGR,NZBIGL:NZBIGR)
      DOUBLE PRECISION EIZ(NXBIGL:NXBIGR,NYBIGL:NYBIGR,NZBIGL:NZBIGR)
      DOUBLE PRECISION HIX(NXBIGL:NXBIGR,NYBIGL:NYBIGR,NZBIGL:NZBIGR)
      DOUBLE PRECISION HIY(NXBIGL:NXBIGR,NYBIGL:NYBIGR,NZBIGL:NZBIGR)
      DOUBLE PRECISION HIZ(NXBIGL:NXBIGR,NYBIGL:NYBIGR,NZBIGL:NZBIGR)
      DOUBLE PRECISION EAP(NXBIGL:NXBIGR,NYBIGL:NYBIGR,NZBIGL:NZBIGR)
      DOUBLE PRECISION ELC(NXBIGL:NXBIGR,NYBIGL:NYBIGR,NZBIGL:NZBIGR)
      DOUBLE PRECISION CHIE(NXBIGL:NXBIGR,NYBIGL:NYBIGR,NZBIGL:NZBIGR)
      DOUBLE PRECISION MAP(NXBIGL:NXBIGR,NYBIGL:NYBIGR,NZBIGL:NZBIGR)
      DOUBLE PRECISION CHIM(NXBIGL:NXBIGR,NYBIGL:NYBIGR,NZBIGL:NZBIGR)
      DOUBLE PRECISION QDENS(NXBIGL:NXBIGR,NYBIGL:NYBIGR,NZBIGL:NZBIGR)
      DOUBLE PRECISION 
     +            FLX(NXBIGL:NXBIGR,NYBIGL:NYBIGR,NZBIGL:NZBIGR,NSPCMX),
     +            FLY(NXBIGL:NXBIGR,NYBIGL:NYBIGR,NZBIGL:NZBIGR,NSPCMX),
     +            FLZ(NXBIGL:NXBIGR,NYBIGL:NYBIGR,NZBIGL:NZBIGR,NSPCMX)

      INTEGER NXNODE,NYNODE,NZNODE
      INTEGER IRPROC,NRPROC
      INTEGER IXPROC,IYPROC,IZPROC,NXPROC,NYPROC,NZPROC
      INTEGER NXGLBL,NYGLBL,NZGLBL,NSPEC
      INTEGER IXOFST,IYOFST,IZOFST
      INTEGER ISTALP,ISTOLP,JSTALP,JSTOLP,KSTALP,KSTOLP
      INTEGER ISTALG,ISTOLG,JSTALG,JSTOLG,KSTALG,KSTOLG
      INTEGER JSPEC
      INTEGER NCCONT,NCRESO,NCVIEW,NCPVUE
      INTEGER LNCONT,LNRESO,LNVIEW,LNPVUE
      INTEGER IPROC,NRPRM1,NXPRM1,NYPRM1,NZPRM1
      INTEGER NRIFMT,IRFLAG
      INTEGER IC,JC,KC
      CHARACTER*30 SPECNM(NSPCMX),SPECPM(NSPCMX)
      CHARACTER*30 SPECSC(NSPCMX),SPECPC(NSPCMX)
      CHARACTER*30 SPECFLX(NSPCMX),SPECFLY(NSPCMX),SPECFLZ(NSPCMX)
      CHARACTER*80 FNCONT,FNRESO,FNVIEW,FNPVUE
      CHARACTER*6 PNPROC
      CHARACTER*9 PNFLAG
      CHARACTER*2 PNSPEC
      LOGICAL FXCONT

C     =========================================================================

C     SET PARAMETERS AND CONSTANTS
C     ============================
      NCRESO = 1
      NCCONT = 2
      NCPVUE = 7
      NCVIEW = 8

C     -------------------------------------------------------------------------

C     BUILD THE FILENAME FOR THE CONTROL FILE
      FNCONT = PNCONT//PNXDAT
      LNCONT = LPCONT + LPXDAT

C     =========================================================================

C     CONTROL PARAMETERS
C     ==================
      NRIFMT = 1
      IRFLAG = 0

C     -------------------------------------------------------------------------

C     CHECK FOR EXISTENCE OF CONTROL FILE
      INQUIRE(FILE=FNCONT,EXIST=FXCONT)
      IF(FXCONT)THEN

C       CONTROL FILE EXISTS
        OPEN(UNIT=NCCONT,FILE=FNCONT,STATUS='OLD',FORM='FORMATTED')

C       READ AND IGNORE THE HEADER
        READ(NCCONT,*)
        READ(NCCONT,*)
        READ(NCCONT,*)
        READ(NCCONT,*)
        READ(NCCONT,*)

C       CONTROL PARAMETERS
C       --------------
C       INPUT FORMAT
        READ(NCCONT,*)
        READ(NCCONT,*)NRIFMT
        READ(NCCONT,*)

C       RESULTS INPUT FILE ID FLAG
        READ(NCCONT,*)
        READ(NCCONT,*)IRFLAG

        CLOSE(NCCONT)

      ENDIF
C     CHECK FOR EXISTENCE

C     =========================================================================

C     READ THE DUMP FILES
C     ===================

C     FIRST ONE FROM LOWEST RANKED PROCESSOR
      IPROC = 0
      NRPRM1 = IPROC

      IXOFST = 0
      IYOFST = 0
      IZOFST = 0

1000  CONTINUE

C       DUMP INPUT FILENAME
        WRITE(PNPROC,'(I6.6)')IPROC
        WRITE(PNFLAG,'(I9.9)')IRFLAG
        FNRESO = PNRESO//PNPROC//PNFLAG//PNXRES
        LNRESO = LPRESO + 6 + 4 + LPXRES

C       -----------------------------------------------------------------------

C       SELECT DUMP FORMAT
        IF(NRIFMT.EQ.0)THEN

C         ---------------------------------------------------------------------

C         UNFORMATTED DUMP INPUT

C         READ THE DATA FROM DUMP INPUT FILE 1
C         NOTE THAT STRNxx ARRAYS CONTAIN CELL-CENTRE COORDINATES
C         NOTE THAT URUN,ERUN AND YRUN ARE ALL IN CONSERVATIVE FORM
          OPEN(UNIT=NCRESO,FILE=FNRESO,STATUS='OLD',FORM='UNFORMATTED')
          REWIND(NCRESO)

          READ(NCRESO)IRPROC,NRPROC
          READ(NCRESO)IXPROC,IYPROC,IZPROC,NXPROC,NYPROC,NZPROC
          READ(NCRESO)NXGLBL,NYGLBL,NZGLBL,NSPEC
          READ(NCRESO)IXOFST,IYOFST,IZOFST
          READ(NCRESO)ISTALP,ISTOLP,JSTALP,JSTOLP,KSTALP,KSTOLP
          READ(NCRESO)XCRD,YCRD,ZCRD
          READ(NCRESO)DRHS,URHS,VRHS,WRHS,ERHS,TRUN,PRUN,YRHS
          READ(NCRESO)ETIME,TSTEP,ERROLD,ERRLDR

          CLOSE(NCRESO)

C         ---------------------------------------------------------------------

        ELSE

C         ---------------------------------------------------------------------

C         FORMATTED DUMP INPUT

C         READ THE DATA FROM DUMP INPUT FILE 1
C         NOTE THAT URUN,ERUN AND YRUN ARE ALL IN CONSERVATIVE FORM
          OPEN(UNIT=NCRESO,FILE=FNRESO,STATUS='OLD',FORM='FORMATTED')
          REWIND(NCRESO)
          READ(NCRESO,*)IRPROC,NRPROC
          READ(NCRESO,*)IXPROC,IYPROC,IZPROC,NXPROC,NYPROC,NZPROC
          READ(NCRESO,*)NXGLBL,NYGLBL,NZGLBL,NSPEC
          READ(NCRESO,*)IXOFST,IYOFST,IZOFST
          READ(NCRESO,*)ISTALP,ISTOLP,JSTALP,JSTOLP,KSTALP,KSTOLP

          IF (EM_FLAG .EQ. 0) THEN

            DO KC = KSTALP, KSTOLP
              DO JC = JSTALP, JSTOLP
                DO IC = ISTALP, ISTOLP
                  READ(NCRESO,*)
     +              XCRD(IC),YCRD(JC),ZCRD(KC),
     +              DRHS(IC,JC,KC),
     +              URHS(IC,JC,KC),VRHS(IC,JC,KC),WRHS(IC,JC,KC),
     +              ERHS(IC,JC,KC),TRUN(IC,JC,KC),PRUN(IC,JC,KC),
     +             (YRHS(IC,JC,KC,JSPEC),JSPEC=1,NSPEC)
                ENDDO
              ENDDO
            ENDDO

          ELSE IF (EM_FLAG .EQ. 1) THEN

            DO KC = KSTALP, KSTOLP
              DO JC = JSTALP, JSTOLP
                DO IC = ISTALP, ISTOLP
                  READ(NCRESO,*)
     +              XCRD(IC),YCRD(JC),ZCRD(KC),
     +              DRHS(IC,JC,KC),
     +              URHS(IC,JC,KC),VRHS(IC,JC,KC),WRHS(IC,JC,KC),
     +              ERHS(IC,JC,KC),TRUN(IC,JC,KC),PRUN(IC,JC,KC),
     +             (YRHS(IC,JC,KC,JSPEC),JSPEC=1,NSPEC),
     +              EMPHI(IC,JC,KC),
     +              EIX(IC,JC,KC),EIY(IC,JC,KC),EIZ(IC,JC,KC),
     +              HIX(IC,JC,KC),HIY(IC,JC,KC),HIZ(IC,JC,KC),
     +              EAP(IC,JC,KC),ELC(IC,JC,KC),CHIE(IC,JC,KC),
     +              MAP(IC,JC,KC),CHIM(IC,JC,KC),QDENS(IC,JC,KC),
     +                            (FLX(IC,JC,KC,JSPEC),JSPEC=1,NSPEC), 
     +                            (FLY(IC,JC,KC,JSPEC),JSPEC=1,NSPEC),
     +                            (FLZ(IC,JC,KC,JSPEC),JSPEC=1,NSPEC)
                ENDDO
              ENDDO
            ENDDO

          ELSE IF (EM_FLAG .EQ. 2) THEN

            DO KC = KSTALP, KSTOLP
              DO JC = JSTALP, JSTOLP
                DO IC = ISTALP, ISTOLP
                  READ(NCRESO,*)
     +              XCRD(IC),YCRD(JC),ZCRD(KC),
     +              DRHS(IC,JC,KC),
     +              URHS(IC,JC,KC),VRHS(IC,JC,KC),WRHS(IC,JC,KC),
     +              ERHS(IC,JC,KC),TRUN(IC,JC,KC),PRUN(IC,JC,KC),
     +             (YRHS(IC,JC,KC,JSPEC),JSPEC=1,NSPEC),
     +              EIX(IC,JC,KC),EIY(IC,JC,KC),EIZ(IC,JC,KC),
     +              HIX(IC,JC,KC),HIY(IC,JC,KC),HIZ(IC,JC,KC),
     +              EAP(IC,JC,KC),ELC(IC,JC,KC),CHIE(IC,JC,KC),
     +              MAP(IC,JC,KC),CHIM(IC,JC,KC),QDENS(IC,JC,KC),
     +                            (FLX(IC,JC,KC,JSPEC),JSPEC=1,NSPEC), 
     +                            (FLY(IC,JC,KC,JSPEC),JSPEC=1,NSPEC),
     +                            (FLZ(IC,JC,KC,JSPEC),JSPEC=1,NSPEC)
                ENDDO
              ENDDO
            ENDDO

          ENDIF 

          READ(NCRESO,*)ETIME,TSTEP,ERROLD,ERRLDR

          CLOSE(NCRESO)

C         ---------------------------------------------------------------------

        ENDIF

C       =======================================================================

C       NUMBER OF PROCESSORS (MINUS ONE)
        NRPRM1 = NRPROC - 1
        NXPRM1 = NXPROC - 1
        NYPRM1 = NYPROC - 1
        NZPRM1 = NZPROC - 1

C       =======================================================================

C       CHECK FOR FIRST PASS
        IF(IPROC.EQ.0)THEN

C         ---------------------------------------------------------------------

C         ACTIONS ON FIRST PASS
C         ---------------------

C         SPECIES STRINGS
          DO JSPEC = 1, NSPEC
            WRITE(PNSPEC,'(I2.2)')JSPEC
            SPECSC(JSPEC) = '         Scalars="Species'//PNSPEC//'"'
            SPECPC(JSPEC) = '      Scalars="Species'//PNSPEC//'"'
            SPECNM(JSPEC) = '           Name="Species'//PNSPEC//'"'
            SPECPM(JSPEC) = '        Name="Species'//PNSPEC//'"'
            IF (EM_FLAG .EQ. 1 .OR. EM_FLAG .EQ. 2) THEN
              SPECFLX(JSPEC) = '           Name="FLXspec'//PNSPEC//'"'
              SPECFLY(JSPEC) = '           Name="FLYspec'//PNSPEC//'"'
              SPECFLZ(JSPEC) = '           Name="FLZspec'//PNSPEC//'"'
            ENDIF
          ENDDO

C         BUILD THE FILENAME FOR THE PARALLEL FILE
          FNPVUE = PNPVUE//PNFLAG//PNPVTU
          LNPVUE = LPPVUE + 4 + LPPVTU

C         WRITE THE HEADER TO THE PARALLEL FILE
          OPEN(UNIT=NCPVUE,FILE=FNPVUE,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCPVUE,'(A)')'<VTKFile type="PRectilinearGrid">'
          WRITE(NCPVUE,'(A,6I9,A)')
     +    '  <PRectilinearGrid WholeExtent="',
     +        IONE,NXGLBL,IONE,NYGLBL,IONE,NZGLBL,'"'
          WRITE(NCPVUE,'(A,I9,A)')'                   GhostLevel="0">'

C         WRITE THE FILE INFORMATION TO THE PARALLEL FILE
          WRITE(NCPVUE,*)'   <PPointData'
          WRITE(NCPVUE,*)'     Vectors="Velocity"'
          WRITE(NCPVUE,*)'     Scalars="Density"'
          WRITE(NCPVUE,*)'   >'
          WRITE(NCPVUE,*)'     <PDataArray'
          WRITE(NCPVUE,*)'       NumberOfComponents="3"'
          WRITE(NCPVUE,*)'       type="Float32"'
          WRITE(NCPVUE,*)'       Name="Velocity"'
          WRITE(NCPVUE,*)'       format="ascii"'
          WRITE(NCPVUE,*)'     >'
          WRITE(NCPVUE,*)'     </PDataArray>'
          WRITE(NCPVUE,*)'     <PDataArray'
          WRITE(NCPVUE,*)'       type="Float32"'
          WRITE(NCPVUE,*)'       Name="Density"'
          WRITE(NCPVUE,*)'       format="ascii"'
          WRITE(NCPVUE,*)'     >'
          WRITE(NCPVUE,*)'     </PDataArray>'
          WRITE(NCPVUE,*)'     <PDataArray'
          WRITE(NCPVUE,*)'       type="Float32"'
          WRITE(NCPVUE,*)'       Name="Energy"'
          WRITE(NCPVUE,*)'       format="ascii"'
          WRITE(NCPVUE,*)'     >'
          WRITE(NCPVUE,*)'     </PDataArray>'
          WRITE(NCPVUE,*)'     <PDataArray'
          WRITE(NCPVUE,*)'       type="Float32"'
          WRITE(NCPVUE,*)'       Name="Temperature"'
          WRITE(NCPVUE,*)'       format="ascii"'
          WRITE(NCPVUE,*)'     >'
          WRITE(NCPVUE,*)'     </PDataArray>'
          WRITE(NCPVUE,*)'     <PDataArray'
          WRITE(NCPVUE,*)'       type="Float32"'
          WRITE(NCPVUE,*)'       Name="Pressure"'
          WRITE(NCPVUE,*)'       format="ascii"'
          WRITE(NCPVUE,*)'     >'
          WRITE(NCPVUE,*)'     </PDataArray>'
          DO JSPEC = 1, NSPEC
            WRITE(NCPVUE,*)'     <PDataArray'
            WRITE(NCPVUE,*)'       type="Float32"'
            WRITE(NCPVUE,'(A)')SPECPM(JSPEC)
            WRITE(NCPVUE,*)'       format="ascii"'
            WRITE(NCPVUE,*)'     >'
            WRITE(NCPVUE,*)'     </PDataArray>'
          ENDDO
          IF (EM_FLAG.EQ.1 .OR. EM_FLAG.EQ.2) THEN
            IF (EM_FLAG.EQ.1) THEN
              WRITE(NCPVUE,*)'     <PDataArray'
              WRITE(NCPVUE,*)'       type="Float32"'
              WRITE(NCPVUE,*)'       Name="Potential"'
              WRITE(NCPVUE,*)'       format="ascii"'
              WRITE(NCPVUE,*)'     >'
              WRITE(NCPVUE,*)'     </PDataArray>'
            ENDIF
            WRITE(NCPVUE,*)'     <PDataArray'
            WRITE(NCPVUE,*)'       type="Float32"'
            WRITE(NCPVUE,*)'       Name="Ex"'
            WRITE(NCPVUE,*)'       format="ascii"'
            WRITE(NCPVUE,*)'     >'
            WRITE(NCPVUE,*)'     </PDataArray>'
            WRITE(NCPVUE,*)'     <PDataArray'
            WRITE(NCPVUE,*)'       type="Float32"'
            WRITE(NCPVUE,*)'       Name="Ey"'
            WRITE(NCPVUE,*)'       format="ascii"'
            WRITE(NCPVUE,*)'     >'
            WRITE(NCPVUE,*)'     </PDataArray>'
            WRITE(NCPVUE,*)'     <PDataArray'
            WRITE(NCPVUE,*)'       type="Float32"'
            WRITE(NCPVUE,*)'       Name="Ez"'
            WRITE(NCPVUE,*)'       format="ascii"'
            WRITE(NCPVUE,*)'     >'
            WRITE(NCPVUE,*)'     </PDataArray>'
            WRITE(NCPVUE,*)'     <PDataArray'
            WRITE(NCPVUE,*)'       type="Float32"'
            WRITE(NCPVUE,*)'       Name="Hx"'
            WRITE(NCPVUE,*)'       format="ascii"'
            WRITE(NCPVUE,*)'     >'
            WRITE(NCPVUE,*)'     </PDataArray>'
            WRITE(NCPVUE,*)'     <PDataArray'
            WRITE(NCPVUE,*)'       type="Float32"'
            WRITE(NCPVUE,*)'       Name="Hy"'
            WRITE(NCPVUE,*)'       format="ascii"'
            WRITE(NCPVUE,*)'     >'
            WRITE(NCPVUE,*)'     </PDataArray>'
            WRITE(NCPVUE,*)'     <PDataArray'
            WRITE(NCPVUE,*)'       type="Float32"'
            WRITE(NCPVUE,*)'       Name="Hz"'
            WRITE(NCPVUE,*)'       format="ascii"'
            WRITE(NCPVUE,*)'     >'
            WRITE(NCPVUE,*)'     </PDataArray>'
            WRITE(NCPVUE,*)'     <PDataArray'
            WRITE(NCPVUE,*)'       type="Float32"'
            WRITE(NCPVUE,*)'       Name="epsilon"'
            WRITE(NCPVUE,*)'       format="ascii"'
            WRITE(NCPVUE,*)'     >'
            WRITE(NCPVUE,*)'     </PDataArray>'
            WRITE(NCPVUE,*)'     <PDataArray'
            WRITE(NCPVUE,*)'       type="Float32"'
            WRITE(NCPVUE,*)'       Name="sigma"'
            WRITE(NCPVUE,*)'       format="ascii"'
            WRITE(NCPVUE,*)'     >'
            WRITE(NCPVUE,*)'     </PDataArray>'
            WRITE(NCPVUE,*)'     <PDataArray'
            WRITE(NCPVUE,*)'       type="Float32"'
            WRITE(NCPVUE,*)'       Name="chie"'
            WRITE(NCPVUE,*)'       format="ascii"'
            WRITE(NCPVUE,*)'     >'
            WRITE(NCPVUE,*)'     </PDataArray>'
            WRITE(NCPVUE,*)'     <PDataArray'
            WRITE(NCPVUE,*)'       type="Float32"'
            WRITE(NCPVUE,*)'       Name="mu"'
            WRITE(NCPVUE,*)'       format="ascii"'
            WRITE(NCPVUE,*)'     >'
            WRITE(NCPVUE,*)'     </PDataArray>'
            WRITE(NCPVUE,*)'     <PDataArray'
            WRITE(NCPVUE,*)'       type="Float32"'
            WRITE(NCPVUE,*)'       Name="chim"'
            WRITE(NCPVUE,*)'       format="ascii"'
            WRITE(NCPVUE,*)'     >'
            WRITE(NCPVUE,*)'     </PDataArray>'
            WRITE(NCPVUE,*)'     <PDataArray'
            WRITE(NCPVUE,*)'       type="Float32"'
            WRITE(NCPVUE,*)'       Name="charge density"'
            WRITE(NCPVUE,*)'       format="ascii"'
            WRITE(NCPVUE,*)'     >'
            WRITE(NCPVUE,*)'     </PDataArray>'
            DO JSPEC = 1, NSPEC
              WRITE(NCPVUE,*)'     <PDataArray'
              WRITE(NCPVUE,*)'       type="Float32"'
              WRITE(NCPVUE,'(A)')SPECFLX(JSPEC)
              WRITE(NCPVUE,*)'       format="ascii"'
              WRITE(NCPVUE,*)'     >'
              WRITE(NCPVUE,*)'     </PDataArray>'
            ENDDO
            DO JSPEC = 1, NSPEC
              WRITE(NCPVUE,*)'     <PDataArray'
              WRITE(NCPVUE,*)'       type="Float32"'
              WRITE(NCPVUE,'(A)')SPECFLY(JSPEC)
              WRITE(NCPVUE,*)'       format="ascii"'
              WRITE(NCPVUE,*)'     >'
              WRITE(NCPVUE,*)'     </PDataArray>'
            ENDDO
            DO JSPEC = 1, NSPEC
              WRITE(NCPVUE,*)'     <PDataArray'
              WRITE(NCPVUE,*)'       type="Float32"'
              WRITE(NCPVUE,'(A)')SPECFLZ(JSPEC)
              WRITE(NCPVUE,*)'       format="ascii"'
              WRITE(NCPVUE,*)'     >'
              WRITE(NCPVUE,*)'     </PDataArray>'
            ENDDO
          ENDIF 
          WRITE(NCPVUE,*)'   </PPointData>'
          WRITE(NCPVUE,*)'   <PCoordinates>'
          WRITE(NCPVUE,*)'     <PDataArray'
          WRITE(NCPVUE,*)'       type="Float32"'
          WRITE(NCPVUE,*)'       format="ascii"'
          WRITE(NCPVUE,*)'     >'
          WRITE(NCPVUE,*)'     </PDataArray>'
          WRITE(NCPVUE,*)'     <PDataArray'
          WRITE(NCPVUE,*)'       type="Float32"'
          WRITE(NCPVUE,*)'       format="ascii"'
          WRITE(NCPVUE,*)'     >'
          WRITE(NCPVUE,*)'     </PDataArray>'
          WRITE(NCPVUE,*)'     <PDataArray'
          WRITE(NCPVUE,*)'       type="Float32"'
          WRITE(NCPVUE,*)'       format="ascii"'
          WRITE(NCPVUE,*)'     >'
          WRITE(NCPVUE,*)'     </PDataArray>'
          WRITE(NCPVUE,*)'   </PCoordinates>'

C         ---------------------------------------------------------------------

        ENDIF
C       FIRST PASS

C       =======================================================================

C       ACTIONS ON ALL PASSES
C       ---------------------

C       BUILD THE FILENAME FOR THE VIEW FILE
        FNVIEW = PNVIEW//PNPROC//PNFLAG//PNXVTU
        LNVIEW = LPVIEW + 6 + 9 + LPXVTU

C       LOCAL DOMAIN SIZE
        NXNODE = ISTOLP - ISTALP + 1
        NYNODE = JSTOLP - JSTALP + 1
        NZNODE = KSTOLP - KSTALP + 1

C       GLOBAL INDEX LIMITS
        ISTALG = ISTALP + IXOFST
        ISTOLG = ISTOLP + IXOFST
        JSTALG = JSTALP + IYOFST
        JSTOLG = JSTOLP + IYOFST
        KSTALG = KSTALP + IZOFST
        KSTOLG = KSTOLP + IZOFST

C       WRITE THE FILENAME TO THE PARALLEL FILE
        WRITE(NCPVUE,'(A,6I9,A)')
     +  '    <Piece Extent="',
     +        ISTALG,ISTOLG,JSTALG,JSTOLG,KSTALG,KSTOLG,'"'
         WRITE(NCPVUE,'(A)')
     +  '           Source="'//FNVIEW(1:LNVIEW)//'"/>'

C       CONVERT TO PRIMITIVE VARIABLES
        DO KC = KSTALP, KSTOLP
          DO JC = JSTALP, JSTOLP
            DO IC = ISTALP, ISTOLP
              URHS(IC,JC,KC) = URHS(IC,JC,KC)/DRHS(IC,JC,KC)
              VRHS(IC,JC,KC) = VRHS(IC,JC,KC)/DRHS(IC,JC,KC)
              WRHS(IC,JC,KC) = WRHS(IC,JC,KC)/DRHS(IC,JC,KC)
              ERHS(IC,JC,KC) = ERHS(IC,JC,KC)/DRHS(IC,JC,KC)
              DO JSPEC = 1, NSPEC
              YRHS(IC,JC,KC,JSPEC) = YRHS(IC,JC,KC,JSPEC)/DRHS(IC,JC,KC)
              ENDDO
            ENDDO
          ENDDO
        ENDDO

C       FILTER THE QUANTITIES
        DO KC = KSTALP, KSTOLP
          DO JC = JSTALP, JSTOLP
            DO IC = ISTALP, ISTOLP
              IF(ABS(URHS(IC,JC,KC)).LT.UTOL)URHS(IC,JC,KC) = ZERO
              IF(ABS(VRHS(IC,JC,KC)).LT.UTOL)VRHS(IC,JC,KC) = ZERO
              IF(ABS(WRHS(IC,JC,KC)).LT.UTOL)WRHS(IC,JC,KC) = ZERO
              IF(ABS(PRUN(IC,JC,KC)).LT.PTOL)PRUN(IC,JC,KC) = ZERO
              DO JSPEC = 1, NSPEC
        IF(ABS(YRHS(IC,JC,KC,JSPEC)).LT.YTOL)YRHS(IC,JC,KC,JSPEC) = ZERO
              ENDDO
            ENDDO
          ENDDO
        ENDDO

C       WRITE THE VIEW FILE
        OPEN(UNIT=NCVIEW,FILE=FNVIEW,STATUS='NEW',FORM='FORMATTED')
        WRITE(NCVIEW,*)'<VTKFile type="RectilinearGrid">'
        WRITE(NCVIEW,'(A,6I9,A)')
     +  '  <RectilinearGrid WholeExtent="',
     +        ISTALG,ISTOLG,JSTALG,JSTOLG,KSTALG,KSTOLG,
     +  '">'
        WRITE(NCVIEW,'(A,6I9,A)')
     +  '    <Piece Extent="',
     +        ISTALG,ISTOLG,JSTALG,JSTOLG,KSTALG,KSTOLG,
     +  '">'
        WRITE(NCVIEW,*)'      <PointData'
        WRITE(NCVIEW,*)'        Vectors="Velocity"'
        WRITE(NCVIEW,*)'        Scalars="Density"'
        WRITE(NCVIEW,*)'      >'
        WRITE(NCVIEW,*)'        <DataArray'
        WRITE(NCVIEW,*)'          NumberOfComponents="3"'
        WRITE(NCVIEW,*)'          type="Float32"'
        WRITE(NCVIEW,*)'          Name="Velocity"'
        WRITE(NCVIEW,*)'          format="ascii"'
        WRITE(NCVIEW,*)'        >'
        DO KC = KSTALP, KSTOLP
          DO JC = JSTALP, JSTOLP
            DO IC = ISTALP, ISTOLP
              WRITE(NCVIEW,'(3(1PE12.4))')
     +          URHS(IC,JC,KC),VRHS(IC,JC,KC),WRHS(IC,JC,KC)
            ENDDO
          ENDDO
        ENDDO
        WRITE(NCVIEW,*)'        </DataArray>'
        WRITE(NCVIEW,*)'        <DataArray'
        WRITE(NCVIEW,*)'          type="Float32"'
        WRITE(NCVIEW,*)'          Name="Density"'
        WRITE(NCVIEW,*)'          format="ascii"'
        WRITE(NCVIEW,*)'        >'
        DO KC = KSTALP, KSTOLP
          DO JC = JSTALP, JSTOLP
          WRITE(NCVIEW,'(9(1PE12.4))')(DRHS(IC,JC,KC),IC=ISTALP,ISTOLP)
          ENDDO
        ENDDO
        WRITE(NCVIEW,*)'        </DataArray>'
        WRITE(NCVIEW,*)'        <DataArray'
        WRITE(NCVIEW,*)'          type="Float32"'
        WRITE(NCVIEW,*)'          Name="Energy"'
        WRITE(NCVIEW,*)'          format="ascii"'
        WRITE(NCVIEW,*)'        >'
        DO KC = KSTALP, KSTOLP
          DO JC = JSTALP, JSTOLP
          WRITE(NCVIEW,'(9(1PE12.4))')(ERHS(IC,JC,KC),IC=ISTALP,ISTOLP)
          ENDDO
        ENDDO
        WRITE(NCVIEW,*)'        </DataArray>'
        WRITE(NCVIEW,*)'        <DataArray'
        WRITE(NCVIEW,*)'          type="Float32"'
        WRITE(NCVIEW,*)'          Name="Temperature"'
        WRITE(NCVIEW,*)'          format="ascii"'
        WRITE(NCVIEW,*)'        >'
        DO KC = KSTALP, KSTOLP
          DO JC = JSTALP, JSTOLP
          WRITE(NCVIEW,'(9(1PE12.4))')(TRUN(IC,JC,KC),IC=ISTALP,ISTOLP)
          ENDDO
        ENDDO
        WRITE(NCVIEW,*)'        </DataArray>'
        WRITE(NCVIEW,*)'        <DataArray'
        WRITE(NCVIEW,*)'          type="Float32"'
        WRITE(NCVIEW,*)'          Name="Pressure"'
        WRITE(NCVIEW,*)'          format="ascii"'
        WRITE(NCVIEW,*)'        >'
        DO KC = KSTALP, KSTOLP
          DO JC = JSTALP, JSTOLP
          WRITE(NCVIEW,'(9(1PE12.4))')(PRUN(IC,JC,KC),IC=ISTALP,ISTOLP)
          ENDDO
        ENDDO
        WRITE(NCVIEW,*)'        </DataArray>'
        DO JSPEC = 1, NSPEC
          WRITE(NCVIEW,*)'        <DataArray'
          WRITE(NCVIEW,*)'          type="Float32"'
          WRITE(NCVIEW,'(A)')SPECNM(JSPEC)
          WRITE(NCVIEW,*)'          format="ascii"'
          WRITE(NCVIEW,*)'        >'
          DO KC = KSTALP, KSTOLP
            DO JC = JSTALP, JSTOLP
              WRITE(NCVIEW,'(9(1PE12.4))')
     +          (YRHS(IC,JC,KC,JSPEC),IC=ISTALP,ISTOLP)
            ENDDO
          ENDDO
          WRITE(NCVIEW,*)'        </DataArray>'
        ENDDO
        IF (EM_FLAG.EQ.1 .OR. EM_FLAG.EQ.2) THEN
          IF (EM_FLAG.EQ.1) THEN
            WRITE(NCVIEW,*)'        <DataArray'
            WRITE(NCVIEW,*)'          type="Float32"'
            WRITE(NCVIEW,*)'          Name="Potential"'
            WRITE(NCVIEW,*)'          format="ascii"'
            WRITE(NCVIEW,*)'        >'
            DO KC = KSTALP, KSTOLP
              DO JC = JSTALP, JSTOLP
          WRITE(NCVIEW,'(9(1PE12.4))')(EMPHI(IC,JC,KC),IC=ISTALP,ISTOLP)
              ENDDO
            ENDDO
            WRITE(NCVIEW,*)'        </DataArray>'
          ENDIF
          WRITE(NCVIEW,*)'        <DataArray'
          WRITE(NCVIEW,*)'          type="Float32"'
          WRITE(NCVIEW,*)'          Name="Ex"'
          WRITE(NCVIEW,*)'          format="ascii"'
          WRITE(NCVIEW,*)'        >'
          DO KC = KSTALP, KSTOLP
            DO JC = JSTALP, JSTOLP
          WRITE(NCVIEW,'(9(1PE12.4))')(EIX(IC,JC,KC),IC=ISTALP,ISTOLP)
            ENDDO
          ENDDO
          WRITE(NCVIEW,*)'        </DataArray>'
          WRITE(NCVIEW,*)'        <DataArray'
          WRITE(NCVIEW,*)'          type="Float32"'
          WRITE(NCVIEW,*)'          Name="Ey"'
          WRITE(NCVIEW,*)'          format="ascii"'
          WRITE(NCVIEW,*)'        >'
          DO KC = KSTALP, KSTOLP
            DO JC = JSTALP, JSTOLP
          WRITE(NCVIEW,'(9(1PE12.4))')(EIY(IC,JC,KC),IC=ISTALP,ISTOLP)
            ENDDO
          ENDDO          
          WRITE(NCVIEW,*)'        </DataArray>'
          WRITE(NCVIEW,*)'        <DataArray'
          WRITE(NCVIEW,*)'          type="Float32"'
          WRITE(NCVIEW,*)'          Name="Ez"'
          WRITE(NCVIEW,*)'          format="ascii"'
          WRITE(NCVIEW,*)'        >'
          DO KC = KSTALP, KSTOLP
            DO JC = JSTALP, JSTOLP
          WRITE(NCVIEW,'(9(1PE12.4))')(EIZ(IC,JC,KC),IC=ISTALP,ISTOLP)
            ENDDO
          ENDDO
          WRITE(NCVIEW,*)'        </DataArray>'
          WRITE(NCVIEW,*)'        <DataArray'
          WRITE(NCVIEW,*)'          type="Float32"'
          WRITE(NCVIEW,*)'          Name="Hx"'
          WRITE(NCVIEW,*)'          format="ascii"'
          WRITE(NCVIEW,*)'        >'
          DO KC = KSTALP, KSTOLP
            DO JC = JSTALP, JSTOLP
          WRITE(NCVIEW,'(9(1PE12.4))')(HIX(IC,JC,KC),IC=ISTALP,ISTOLP)
            ENDDO
          ENDDO
          WRITE(NCVIEW,*)'        </DataArray>'
          WRITE(NCVIEW,*)'        <DataArray'
          WRITE(NCVIEW,*)'          type="Float32"'
          WRITE(NCVIEW,*)'          Name="Hy"'
          WRITE(NCVIEW,*)'          format="ascii"'
          WRITE(NCVIEW,*)'        >'
          DO KC = KSTALP, KSTOLP
            DO JC = JSTALP, JSTOLP
          WRITE(NCVIEW,'(9(1PE12.4))')(HIY(IC,JC,KC),IC=ISTALP,ISTOLP)
            ENDDO
          ENDDO          
          WRITE(NCVIEW,*)'        </DataArray>'
          WRITE(NCVIEW,*)'        <DataArray'
          WRITE(NCVIEW,*)'          type="Float32"'
          WRITE(NCVIEW,*)'          Name="Hz"'
          WRITE(NCVIEW,*)'          format="ascii"'
          WRITE(NCVIEW,*)'        >'
          DO KC = KSTALP, KSTOLP
            DO JC = JSTALP, JSTOLP
          WRITE(NCVIEW,'(9(1PE12.4))')(HIZ(IC,JC,KC),IC=ISTALP,ISTOLP)
            ENDDO
          ENDDO
          WRITE(NCVIEW,*)'        </DataArray>'
          WRITE(NCVIEW,*)'        <DataArray'
          WRITE(NCVIEW,*)'          type="Float32"'
          WRITE(NCVIEW,*)'          Name="epsilon"'
          WRITE(NCVIEW,*)'          format="ascii"'
          WRITE(NCVIEW,*)'        >'
          DO KC = KSTALP, KSTOLP
            DO JC = JSTALP, JSTOLP
          WRITE(NCVIEW,'(9(1PE12.4))')(EAP(IC,JC,KC),IC=ISTALP,ISTOLP)
            ENDDO
          ENDDO
          WRITE(NCVIEW,*)'        </DataArray>'
          WRITE(NCVIEW,*)'        <DataArray'
          WRITE(NCVIEW,*)'          type="Float32"'
          WRITE(NCVIEW,*)'          Name="sigma"'
          WRITE(NCVIEW,*)'          format="ascii"'
          WRITE(NCVIEW,*)'        >'
          DO KC = KSTALP, KSTOLP
            DO JC = JSTALP, JSTOLP
          WRITE(NCVIEW,'(9(1PE12.4))')(ELC(IC,JC,KC),IC=ISTALP,ISTOLP)
            ENDDO
          ENDDO
           WRITE(NCVIEW,*)'        </DataArray>'
          WRITE(NCVIEW,*)'        <DataArray'
          WRITE(NCVIEW,*)'          type="Float32"'
          WRITE(NCVIEW,*)'          Name="chie"'
          WRITE(NCVIEW,*)'          format="ascii"'
          WRITE(NCVIEW,*)'        >'
          DO KC = KSTALP, KSTOLP
            DO JC = JSTALP, JSTOLP
          WRITE(NCVIEW,'(9(1PE12.4))')(CHIE(IC,JC,KC),IC=ISTALP,ISTOLP)
            ENDDO
          ENDDO
           WRITE(NCVIEW,*)'        </DataArray>'
          WRITE(NCVIEW,*)'        <DataArray'
          WRITE(NCVIEW,*)'          type="Float32"'
          WRITE(NCVIEW,*)'          Name="mu"'
          WRITE(NCVIEW,*)'          format="ascii"'
          WRITE(NCVIEW,*)'        >'
          DO KC = KSTALP, KSTOLP
            DO JC = JSTALP, JSTOLP
          WRITE(NCVIEW,'(9(1PE12.4))')(MAP(IC,JC,KC),IC=ISTALP,ISTOLP)
            ENDDO
          ENDDO
           WRITE(NCVIEW,*)'        </DataArray>'
          WRITE(NCVIEW,*)'        <DataArray'
          WRITE(NCVIEW,*)'          type="Float32"'
          WRITE(NCVIEW,*)'          Name="chim"'
          WRITE(NCVIEW,*)'          format="ascii"'
          WRITE(NCVIEW,*)'        >'
          DO KC = KSTALP, KSTOLP
            DO JC = JSTALP, JSTOLP
          WRITE(NCVIEW,'(9(1PE12.4))')(CHIM(IC,JC,KC),IC=ISTALP,ISTOLP)
            ENDDO
          ENDDO
           WRITE(NCVIEW,*)'        </DataArray>'
          WRITE(NCVIEW,*)'        <DataArray'
          WRITE(NCVIEW,*)'          type="Float32"'
          WRITE(NCVIEW,*)'          Name="charge density"'
          WRITE(NCVIEW,*)'          format="ascii"'
          WRITE(NCVIEW,*)'        >'
          DO KC = KSTALP, KSTOLP
            DO JC = JSTALP, JSTOLP
          WRITE(NCVIEW,'(9(1PE12.4))')(QDENS(IC,JC,KC),IC=ISTALP,ISTOLP)
            ENDDO
          ENDDO
          WRITE(NCVIEW,*)'        </DataArray>'
          DO JSPEC = 1, NSPEC
            WRITE(NCVIEW,*)'        <DataArray'
            WRITE(NCVIEW,*)'          type="Float32"'
            WRITE(NCVIEW,'(A)')SPECFLX(JSPEC)
            WRITE(NCVIEW,*)'          format="ascii"'
            WRITE(NCVIEW,*)'        >'
            DO KC = KSTALP, KSTOLP
              DO JC = JSTALP, JSTOLP
                WRITE(NCVIEW,'(9(1PE12.4))')
     +           (FLX(IC,JC,KC,JSPEC),IC=ISTALP,ISTOLP)
              ENDDO
            ENDDO
            WRITE(NCVIEW,*)'        </DataArray>'
          ENDDO
          DO JSPEC = 1, NSPEC
            WRITE(NCVIEW,*)'        <DataArray'
            WRITE(NCVIEW,*)'          type="Float32"'
            WRITE(NCVIEW,'(A)')SPECFLY(JSPEC)
            WRITE(NCVIEW,*)'          format="ascii"'
            WRITE(NCVIEW,*)'        >'
            DO KC = KSTALP, KSTOLP
              DO JC = JSTALP, JSTOLP
                WRITE(NCVIEW,'(9(1PE12.4))')
     +           (FLY(IC,JC,KC,JSPEC),IC=ISTALP,ISTOLP)
              ENDDO
            ENDDO
            WRITE(NCVIEW,*)'        </DataArray>'
          ENDDO
          DO JSPEC = 1, NSPEC
            WRITE(NCVIEW,*)'        <DataArray'
            WRITE(NCVIEW,*)'          type="Float32"'
            WRITE(NCVIEW,'(A)')SPECFLZ(JSPEC)
            WRITE(NCVIEW,*)'          format="ascii"'
            WRITE(NCVIEW,*)'        >'
            DO KC = KSTALP, KSTOLP
              DO JC = JSTALP, JSTOLP
                WRITE(NCVIEW,'(9(1PE12.4))')
     +           (FLZ(IC,JC,KC,JSPEC),IC=ISTALP,ISTOLP)
              ENDDO
            ENDDO
            WRITE(NCVIEW,*)'        </DataArray>'
          ENDDO
        ENDIF       
        WRITE(NCVIEW,*)'      </PointData>'
        WRITE(NCVIEW,*)'      <Coordinates>'
        WRITE(NCVIEW,*)'        <DataArray'
        WRITE(NCVIEW,*)'          type="Float32"'
        WRITE(NCVIEW,*)'          format="ascii"'
        WRITE(NCVIEW,*)'        >'
        WRITE(NCVIEW,'(9(1PE12.4))')(XCRD(IC),IC=ISTALP,ISTOLP)
        WRITE(NCVIEW,*)'        </DataArray>'
        WRITE(NCVIEW,*)'        <DataArray'
        WRITE(NCVIEW,*)'          type="Float32"'
        WRITE(NCVIEW,*)'          format="ascii"'
        WRITE(NCVIEW,*)'        >'
        WRITE(NCVIEW,'(9(1PE12.4))')(YCRD(JC),JC=JSTALP,JSTOLP)
        WRITE(NCVIEW,*)'        </DataArray>'
        WRITE(NCVIEW,*)'        <DataArray'
        WRITE(NCVIEW,*)'          type="Float32"'
        WRITE(NCVIEW,*)'          format="ascii"'
        WRITE(NCVIEW,*)'        >'
        WRITE(NCVIEW,'(9(1PE12.4))')(ZCRD(KC),KC=KSTALP,KSTOLP)
        WRITE(NCVIEW,*)'        </DataArray>'
        WRITE(NCVIEW,*)'      </Coordinates>'
        WRITE(NCVIEW,*)'    </Piece>'
        WRITE(NCVIEW,*)'  </RectilinearGrid>'
        WRITE(NCVIEW,*)'</VTKFile>'

        CLOSE(NCVIEW)

C       =======================================================================

C       CHECK FOR LAST PASS
        IF(IPROC.LT.NRPRM1)THEN

C         ---------------------------------------------------------------------

          IPROC = IPROC + 1
          IF(IXPROC.LE.NXPRM1)THEN
            IXOFST = IXOFST + NXNODE
          ELSE
            IXOFST = 0
            IF(IYPROC.LE.NYPRM1)THEN
              IYOFST = IYOFST + NYNODE
            ELSE
              IYOFST = 0
              IF(IZPROC.LE.NZPRM1)THEN
                IZOFST = IZOFST + NZNODE
              ELSE
                IZOFST = 0
              ENDIF
            ENDIF
          ENDIF
          GOTO 1000

C         ---------------------------------------------------------------------

        ELSE

C         ---------------------------------------------------------------------

C         ACTIONS ON LAST PASS
C         --------------------

C         WRITE THE FOOTER TO THE PARALLEL FILE
          WRITE(NCPVUE,'(A)')'  </PRectilinearGrid>'
          WRITE(NCPVUE,'(A)')'</VTKFile>'

          CLOSE(NCPVUE)

C         ---------------------------------------------------------------------

        ENDIF
C       LAST PASS

C       =======================================================================

C     END OF LOOP 1000

C     =========================================================================

      STOP
      END
