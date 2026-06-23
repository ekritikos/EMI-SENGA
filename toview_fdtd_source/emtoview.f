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

C     MAX NO OF CELLS,LEVELS,COMPONENTS,SPECIES
      INTEGER NXBIGL,NXBIGR,NYBIGL,NYBIGR,NZBIGL,NZBIGR
      PARAMETER(NXBIGL = -9, NYBIGL = -9, NZBIGL = -9)
      PARAMETER(NXBIGR = 110, NYBIGR = 110, NZBIGR = 110)

C     SHIFT CELLS
      DOUBLE PRECISION XSHFT,YSHFT,ZSHFT
      PARAMETER(XSHFT = 0.0D0, YSHFT = 0.0D0, ZSHFT = 0.0D0)

C     RSC 29-APR-2014 MULTID
      DOUBLE PRECISION CELTOL
      PARAMETER(CELTOL = 1.0D-10)

C     FILTER TOLERANCES
      DOUBLE PRECISION DTOL,UTOL,ETOL,TTOL,PTOL,YTOL
      PARAMETER(DTOL = 1.0D-6, UTOL = 1.0D-6, ETOL = 1.0D-6)
      PARAMETER(TTOL = 1.0D-6, PTOL = 1.0D-6, YTOL = 1.0D-10)

C     FILENAME COMPONENTS
      CHARACTER*8 PNCONT
      CHARACTER*4 PNRESO,PNVIEW
      CHARACTER*4 PNXDAT,PNXRES,PNXVTU
      CHARACTER*5 PNPVUE,PNPVTU
      PARAMETER(PNCONT = 'emcontvw')
      PARAMETER(PNRESO = 'lemf', PNVIEW = 'emvw')
      PARAMETER(PNXDAT = '.dat', PNXRES = '.res')
      PARAMETER(PNXVTU = '.vtr', PNPVUE = 'pemvw',PNPVTU = '.pvtr')

      INTEGER LPCONT,LPRESO,LPVIEW,LPXDAT,LPXRES,LPXVTU,LPPVUE,LPPVTU
      PARAMETER(LPCONT = 8, LPRESO = 4, LPVIEW = 4)
      PARAMETER(LPXDAT = 4, LPXRES = 4)
      PARAMETER(LPXVTU = 4, LPPVUE = 5, LPPVTU = 5)

C     OUTPUT FILE LINE LENGTH
      INTEGER LENLIN
      PARAMETER(LENLIN = 79)


C     LOCAL DATA
C     ==========
      DOUBLE PRECISION ECX(NXBIGL:NXBIGR,NYBIGL:NYBIGR,NZBIGL:NZBIGR)
      DOUBLE PRECISION ECY(NXBIGL:NXBIGR,NYBIGL:NYBIGR,NZBIGL:NZBIGR)
      DOUBLE PRECISION ECZ(NXBIGL:NXBIGR,NYBIGL:NYBIGR,NZBIGL:NZBIGR)
      DOUBLE PRECISION HCX(NXBIGL:NXBIGR,NYBIGL:NYBIGR,NZBIGL:NZBIGR)
      DOUBLE PRECISION HCY(NXBIGL:NXBIGR,NYBIGL:NYBIGR,NZBIGL:NZBIGR)
      DOUBLE PRECISION HCZ(NXBIGL:NXBIGR,NYBIGL:NYBIGR,NZBIGL:NZBIGR)
      DOUBLE PRECISION EAPI(NXBIGL:NXBIGR,NYBIGL:NYBIGR,NZBIGL:NZBIGR)
      DOUBLE PRECISION MAPI(NXBIGL:NXBIGR,NYBIGL:NYBIGR,NZBIGL:NZBIGR)
      DOUBLE PRECISION ELCI(NXBIGL:NXBIGR,NYBIGL:NYBIGR,NZBIGL:NZBIGR)
      DOUBLE PRECISION EMC01(NXBIGL:NXBIGR,NYBIGL:NYBIGR,NZBIGL:NZBIGR)
      DOUBLE PRECISION EMC02(NXBIGL:NXBIGR,NYBIGL:NYBIGR,NZBIGL:NZBIGR)
      DOUBLE PRECISION EMC03(NXBIGL:NXBIGR,NYBIGL:NYBIGR,NZBIGL:NZBIGR)
      DOUBLE PRECISION EMC04(NXBIGL:NXBIGR,NYBIGL:NYBIGR,NZBIGL:NZBIGR)
      DOUBLE PRECISION EMC05(NXBIGL:NXBIGR,NYBIGL:NYBIGR,NZBIGL:NZBIGR)
      DOUBLE PRECISION EMC06(NXBIGL:NXBIGR,NYBIGL:NYBIGR,NZBIGL:NZBIGR)
      DOUBLE PRECISION EMC08(NXBIGL:NXBIGR,NYBIGL:NYBIGR,NZBIGL:NZBIGR)
      DOUBLE PRECISION EMC10(NXBIGL:NXBIGR,NYBIGL:NYBIGR,NZBIGL:NZBIGR)
      DOUBLE PRECISION EMC12(NXBIGL:NXBIGR,NYBIGL:NYBIGR,NZBIGL:NZBIGR)
      DOUBLE PRECISION XCRD(NXBIGL:NXBIGR)
      DOUBLE PRECISION YCRD(NYBIGL:NYBIGR)
      DOUBLE PRECISION ZCRD(NZBIGL:NZBIGR)
      DOUBLE PRECISION ETIME,TSTEP
      
      INTEGER NXNODE,NYNODE,NZNODE
      INTEGER IRPROC,NRPROC
      INTEGER IXPROC,IYPROC,IZPROC,NXPROC,NYPROC,NZPROC
      INTEGER NXGLBL,NYGLBL,NZGLBL
      INTEGER IXOFST,IYOFST,IZOFST
      INTEGER ISTALP,ISTOLP,JSTALP,JSTOLP,KSTALP,KSTOLP
      INTEGER ISTALG,ISTOLG,JSTALG,JSTOLG,KSTALG,KSTOLG
      INTEGER NCCONT,NCRESO,NCVIEW,NCPVUE
      INTEGER LNCONT,LNRESO,LNVIEW,LNPVUE
      INTEGER IPROC,NRPRM1,NXPRM1,NYPRM1,NZPRM1
      INTEGER NRIFMT,IRFLAG
      INTEGER IC,JC,KC
      CHARACTER*80 FNCONT,FNRESO,FNVIEW,FNPVUE
      CHARACTER*6 PNPROC
      CHARACTER*9 PNFLAG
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

C       ---------------------------------------------------------------------

C       FORMATTED DUMP INPUT

C       READ THE DATA FROM DUMP INPUT FILE 1
        OPEN(UNIT=NCRESO,FILE=FNRESO,STATUS='OLD',FORM='FORMATTED')
        REWIND(NCRESO)
        READ(NCRESO,*)IRPROC,NRPROC
        READ(NCRESO,*)IXPROC,IYPROC,IZPROC,NXPROC,NYPROC,NZPROC
        READ(NCRESO,*)NXGLBL,NYGLBL,NZGLBL
        READ(NCRESO,*)IXOFST,IYOFST,IZOFST
        READ(NCRESO,*)ISTALP,ISTOLP,JSTALP,JSTOLP,KSTALP,KSTOLP

          DO KC = KSTALP, KSTOLP
            DO JC = JSTALP, JSTOLP
              DO IC = ISTALP, ISTOLP
                READ(NCRESO,*)
     +            XCRD(IC),YCRD(JC),ZCRD(KC),
     +            ECX(IC,JC,KC),ECY(IC,JC,KC),ECZ(IC,JC,KC),
     +            HCX(IC,JC,KC),HCY(IC,JC,KC),HCZ(IC,JC,KC),
     +            EAPI(IC,JC,KC),MAPI(IC,JC,KC),ELCI(IC,JC,KC),
     +            EMC01(IC,JC,KC),EMC02(IC,JC,KC),EMC03(IC,JC,KC),
     +            EMC04(IC,JC,KC),EMC05(IC,JC,KC),EMC06(IC,JC,KC),
     +            EMC08(IC,JC,KC),EMC10(IC,JC,KC),EMC12(IC,JC,KC)
              ENDDO
            ENDDO
          ENDDO

          READ(NCRESO,*)ETIME,TSTEP

          CLOSE(NCRESO)

C         SHIFT COORDINATES
          DO IC = ISTALP, ISTOLP
              
            XCRD(IC) = XCRD(IC) + XSHFT
                
          ENDDO

          DO JC = JSTALP, JSTOLP
              
            YCRD(JC) = YCRD(JC) + YSHFT
                
          ENDDO

          DO KC = KSTALP, KSTOLP
              
            ZCRD(KC) = ZCRD(KC) + ZSHFT
                
          ENDDO                    
C         ---------------------------------------------------------------------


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

C         BUILD THE FILENAME FOR THE PARALLEL FILE
          FNPVUE = PNPVUE//PNFLAG//PNPVTU
          LNPVUE = LPPVUE + 4 + LPPVTU

C         WRITE THE HEADER TO THE PARALLEL FILE
          OPEN(UNIT=NCPVUE,FILE=FNPVUE,STATUS='NEW',FORM='FORMATTED')
          WRITE(NCPVUE,'(A)')'<VTKFile type="PRectilinearGrid">'
          WRITE(NCPVUE,'(A,6I9,A)')
     +    '  <PRectilinearGrid WholeExtent="',
     +        NXBIGL,NXBIGR,NYBIGL,NYBIGR,NZBIGL,NZBIGR,'"'
          WRITE(NCPVUE,'(A,I9,A)')'                   GhostLevel="0">'

C         WRITE THE FILE INFORMATION TO THE PARALLEL FILE
          WRITE(NCPVUE,*)'   <PPointData'
          WRITE(NCPVUE,*)'     Scalars="ECX"'
          WRITE(NCPVUE,*)'   >'
          WRITE(NCPVUE,*)'     <PDataArray'
          WRITE(NCPVUE,*)'       type="Float32"'
          WRITE(NCPVUE,*)'       Name="ECX"'
          WRITE(NCPVUE,*)'       format="ascii"'
          WRITE(NCPVUE,*)'     >'
          WRITE(NCPVUE,*)'     </PDataArray>'
          WRITE(NCPVUE,*)'     <PDataArray'
          WRITE(NCPVUE,*)'       type="Float32"'
          WRITE(NCPVUE,*)'       Name="ECY"'
          WRITE(NCPVUE,*)'       format="ascii"'
          WRITE(NCPVUE,*)'     >'
          WRITE(NCPVUE,*)'     </PDataArray>'
          WRITE(NCPVUE,*)'     <PDataArray'
          WRITE(NCPVUE,*)'       type="Float32"'
          WRITE(NCPVUE,*)'       Name="ECZ"'
          WRITE(NCPVUE,*)'       format="ascii"'
          WRITE(NCPVUE,*)'     >'
          WRITE(NCPVUE,*)'     </PDataArray>'
          WRITE(NCPVUE,*)'     <PDataArray'
          WRITE(NCPVUE,*)'       type="Float32"'
          WRITE(NCPVUE,*)'       Name="HCX"'
          WRITE(NCPVUE,*)'       format="ascii"'
          WRITE(NCPVUE,*)'     >'
          WRITE(NCPVUE,*)'     </PDataArray>'
          WRITE(NCPVUE,*)'     <PDataArray'
          WRITE(NCPVUE,*)'       type="Float32"'
          WRITE(NCPVUE,*)'       Name="HCY"'
          WRITE(NCPVUE,*)'       format="ascii"'
          WRITE(NCPVUE,*)'     >'
          WRITE(NCPVUE,*)'     </PDataArray>'
          WRITE(NCPVUE,*)'     <PDataArray'
          WRITE(NCPVUE,*)'       type="Float32"'
          WRITE(NCPVUE,*)'       Name="HCZ"'
          WRITE(NCPVUE,*)'       format="ascii"'
          WRITE(NCPVUE,*)'     >'
          WRITE(NCPVUE,*)'     </PDataArray>'
          WRITE(NCPVUE,*)'     <PDataArray'
          WRITE(NCPVUE,*)'       type="Float32"'
          WRITE(NCPVUE,*)'       Name="EAPI"'
          WRITE(NCPVUE,*)'       format="ascii"'
          WRITE(NCPVUE,*)'     >'
          WRITE(NCPVUE,*)'     </PDataArray>'
          WRITE(NCPVUE,*)'     <PDataArray'
          WRITE(NCPVUE,*)'       type="Float32"'
          WRITE(NCPVUE,*)'       Name="MAPI"'
          WRITE(NCPVUE,*)'       format="ascii"'
          WRITE(NCPVUE,*)'     >'          
          WRITE(NCPVUE,*)'     </PDataArray>'
          WRITE(NCPVUE,*)'     <PDataArray'
          WRITE(NCPVUE,*)'       type="Float32"'
          WRITE(NCPVUE,*)'       Name="ELCI"'
          WRITE(NCPVUE,*)'       format="ascii"'
          WRITE(NCPVUE,*)'     >'   
          WRITE(NCPVUE,*)'     </PDataArray>'
          WRITE(NCPVUE,*)'     <PDataArray'
          WRITE(NCPVUE,*)'       type="Float32"'
          WRITE(NCPVUE,*)'       Name="EMC01"'
          WRITE(NCPVUE,*)'       format="ascii"'
          WRITE(NCPVUE,*)'     >'          
          WRITE(NCPVUE,*)'     </PDataArray>'
          WRITE(NCPVUE,*)'     <PDataArray'
          WRITE(NCPVUE,*)'       type="Float32"'
          WRITE(NCPVUE,*)'       Name="EMC02"'
          WRITE(NCPVUE,*)'       format="ascii"'
          WRITE(NCPVUE,*)'     >'
          WRITE(NCPVUE,*)'     </PDataArray>'
          WRITE(NCPVUE,*)'     <PDataArray'
          WRITE(NCPVUE,*)'       type="Float32"'
          WRITE(NCPVUE,*)'       Name="EMC03"'
          WRITE(NCPVUE,*)'       format="ascii"'
          WRITE(NCPVUE,*)'     >'          
          WRITE(NCPVUE,*)'     </PDataArray>'
          WRITE(NCPVUE,*)'     <PDataArray'
          WRITE(NCPVUE,*)'       type="Float32"'
          WRITE(NCPVUE,*)'       Name="EMC04"'
          WRITE(NCPVUE,*)'       format="ascii"'
          WRITE(NCPVUE,*)'     >'          
          WRITE(NCPVUE,*)'     </PDataArray>'
          WRITE(NCPVUE,*)'     <PDataArray'
          WRITE(NCPVUE,*)'       type="Float32"'
          WRITE(NCPVUE,*)'       Name="EMC05"'
          WRITE(NCPVUE,*)'       format="ascii"'
          WRITE(NCPVUE,*)'     >'
          WRITE(NCPVUE,*)'     </PDataArray>'
          WRITE(NCPVUE,*)'     <PDataArray'
          WRITE(NCPVUE,*)'       type="Float32"'
          WRITE(NCPVUE,*)'       Name="EMC06"'
          WRITE(NCPVUE,*)'       format="ascii"'
          WRITE(NCPVUE,*)'     >'          
          WRITE(NCPVUE,*)'     </PDataArray>'
          WRITE(NCPVUE,*)'     <PDataArray'
          WRITE(NCPVUE,*)'       type="Float32"'
          WRITE(NCPVUE,*)'       Name="EMC08"'
          WRITE(NCPVUE,*)'       format="ascii"'
          WRITE(NCPVUE,*)'     >'          
          WRITE(NCPVUE,*)'     </PDataArray>'
          WRITE(NCPVUE,*)'     <PDataArray'
          WRITE(NCPVUE,*)'       type="Float32"'
          WRITE(NCPVUE,*)'       Name="EMC10"'
          WRITE(NCPVUE,*)'       format="ascii"'
          WRITE(NCPVUE,*)'     >'
          WRITE(NCPVUE,*)'     </PDataArray>'
          WRITE(NCPVUE,*)'     <PDataArray'
          WRITE(NCPVUE,*)'       type="Float32"'
          WRITE(NCPVUE,*)'       Name="EMC12"'
          WRITE(NCPVUE,*)'       format="ascii"'
          WRITE(NCPVUE,*)'     >'
          WRITE(NCPVUE,*)'     </PDataArray>'      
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
        WRITE(NCVIEW,*)'        Scalars="ECX"'
        WRITE(NCVIEW,*)'      >'
        WRITE(NCVIEW,*)'        <DataArray'
        WRITE(NCVIEW,*)'          type="Float32"'
        WRITE(NCVIEW,*)'          Name="ECX"'
        WRITE(NCVIEW,*)'          format="ascii"'
        WRITE(NCVIEW,*)'        >'
        DO KC = KSTALP, KSTOLP
          DO JC = JSTALP, JSTOLP
        WRITE(NCVIEW,'(9(1PE12.4))')(ECX(IC,JC,KC),IC=ISTALP,ISTOLP)
          ENDDO
        ENDDO
        WRITE(NCVIEW,*)'        </DataArray>'
        WRITE(NCVIEW,*)'        <DataArray'
        WRITE(NCVIEW,*)'          type="Float32"'
        WRITE(NCVIEW,*)'          Name="ECY"'
        WRITE(NCVIEW,*)'          format="ascii"'
        WRITE(NCVIEW,*)'        >'
        DO KC = KSTALP, KSTOLP
          DO JC = JSTALP, JSTOLP
        WRITE(NCVIEW,'(9(1PE12.4))')(ECY(IC,JC,KC),IC=ISTALP,ISTOLP)
          ENDDO
        ENDDO          
        WRITE(NCVIEW,*)'        </DataArray>'
        WRITE(NCVIEW,*)'        <DataArray'
        WRITE(NCVIEW,*)'          type="Float32"'
        WRITE(NCVIEW,*)'          Name="ECZ"'
        WRITE(NCVIEW,*)'          format="ascii"'
        WRITE(NCVIEW,*)'        >'
        DO KC = KSTALP, KSTOLP
          DO JC = JSTALP, JSTOLP
        WRITE(NCVIEW,'(9(1PE12.4))')(ECZ(IC,JC,KC),IC=ISTALP,ISTOLP)
          ENDDO
        ENDDO
        WRITE(NCVIEW,*)'        </DataArray>'
        WRITE(NCVIEW,*)'        <DataArray'
        WRITE(NCVIEW,*)'          type="Float32"'
        WRITE(NCVIEW,*)'          Name="HCX"'
        WRITE(NCVIEW,*)'          format="ascii"'
        WRITE(NCVIEW,*)'        >'
        DO KC = KSTALP, KSTOLP
          DO JC = JSTALP, JSTOLP
        WRITE(NCVIEW,'(9(1PE12.4))')(HCX(IC,JC,KC),IC=ISTALP,ISTOLP)
          ENDDO
        ENDDO
        WRITE(NCVIEW,*)'        </DataArray>'
        WRITE(NCVIEW,*)'        <DataArray'
        WRITE(NCVIEW,*)'          type="Float32"'
        WRITE(NCVIEW,*)'          Name="HCY"'
        WRITE(NCVIEW,*)'          format="ascii"'
        WRITE(NCVIEW,*)'        >'
        DO KC = KSTALP, KSTOLP
          DO JC = JSTALP, JSTOLP
        WRITE(NCVIEW,'(9(1PE12.4))')(HCY(IC,JC,KC),IC=ISTALP,ISTOLP)
          ENDDO
        ENDDO          
        WRITE(NCVIEW,*)'        </DataArray>'
        WRITE(NCVIEW,*)'        <DataArray'
        WRITE(NCVIEW,*)'          type="Float32"'
        WRITE(NCVIEW,*)'          Name="HCZ"'
        WRITE(NCVIEW,*)'          format="ascii"'
        WRITE(NCVIEW,*)'        >'
        DO KC = KSTALP, KSTOLP
          DO JC = JSTALP, JSTOLP
        WRITE(NCVIEW,'(9(1PE12.4))')(HCZ(IC,JC,KC),IC=ISTALP,ISTOLP)
          ENDDO
        ENDDO
        WRITE(NCVIEW,*)'        </DataArray>'
        WRITE(NCVIEW,*)'        <DataArray'
        WRITE(NCVIEW,*)'          type="Float32"'
        WRITE(NCVIEW,*)'          Name="EAPI"'
        WRITE(NCVIEW,*)'          format="ascii"'
        WRITE(NCVIEW,*)'        >'
        DO KC = KSTALP, KSTOLP
          DO JC = JSTALP, JSTOLP
        WRITE(NCVIEW,'(9(1PE12.4))')(EAPI(IC,JC,KC),IC=ISTALP,ISTOLP)
          ENDDO
        ENDDO
        WRITE(NCVIEW,*)'        </DataArray>'
        WRITE(NCVIEW,*)'        <DataArray'
        WRITE(NCVIEW,*)'          type="Float32"'
        WRITE(NCVIEW,*)'          Name="MAPI"'
        WRITE(NCVIEW,*)'          format="ascii"'
        WRITE(NCVIEW,*)'        >'
        DO KC = KSTALP, KSTOLP
          DO JC = JSTALP, JSTOLP
        WRITE(NCVIEW,'(9(1PE12.4))')(MAPI(IC,JC,KC),IC=ISTALP,ISTOLP)
          ENDDO
        ENDDO
         WRITE(NCVIEW,*)'        </DataArray>'
        WRITE(NCVIEW,*)'        <DataArray'
        WRITE(NCVIEW,*)'          type="Float32"'
        WRITE(NCVIEW,*)'          Name="ELCI"'
        WRITE(NCVIEW,*)'          format="ascii"'
        WRITE(NCVIEW,*)'        >'
        DO KC = KSTALP, KSTOLP
          DO JC = JSTALP, JSTOLP
        WRITE(NCVIEW,'(9(1PE12.4))')(ELCI(IC,JC,KC),IC=ISTALP,ISTOLP)
          ENDDO
        ENDDO
         WRITE(NCVIEW,*)'        </DataArray>'
        WRITE(NCVIEW,*)'        <DataArray'
        WRITE(NCVIEW,*)'          type="Float32"'
        WRITE(NCVIEW,*)'          Name="EMC01"'
        WRITE(NCVIEW,*)'          format="ascii"'
        WRITE(NCVIEW,*)'        >'
        DO KC = KSTALP, KSTOLP
          DO JC = JSTALP, JSTOLP
        WRITE(NCVIEW,'(9(1PE12.4))')(EMC01(IC,JC,KC),IC=ISTALP,ISTOLP)
          ENDDO
        ENDDO
         WRITE(NCVIEW,*)'        </DataArray>'
        WRITE(NCVIEW,*)'        <DataArray'
        WRITE(NCVIEW,*)'          type="Float32"'
        WRITE(NCVIEW,*)'          Name="EMC02"'
        WRITE(NCVIEW,*)'          format="ascii"'
        WRITE(NCVIEW,*)'        >'
        DO KC = KSTALP, KSTOLP
          DO JC = JSTALP, JSTOLP
        WRITE(NCVIEW,'(9(1PE12.4))')(EMC02(IC,JC,KC),IC=ISTALP,ISTOLP)
          ENDDO
        ENDDO
         WRITE(NCVIEW,*)'        </DataArray>'
        WRITE(NCVIEW,*)'        <DataArray'
        WRITE(NCVIEW,*)'          type="Float32"'
        WRITE(NCVIEW,*)'          Name="EMC03"'
        WRITE(NCVIEW,*)'          format="ascii"'
        WRITE(NCVIEW,*)'        >'
        DO KC = KSTALP, KSTOLP
          DO JC = JSTALP, JSTOLP
        WRITE(NCVIEW,'(9(1PE12.4))')(EMC03(IC,JC,KC),IC=ISTALP,ISTOLP)
          ENDDO
        ENDDO
        WRITE(NCVIEW,*)'        </DataArray>'
        WRITE(NCVIEW,*)'        <DataArray'
        WRITE(NCVIEW,*)'          type="Float32"'
        WRITE(NCVIEW,*)'          Name="EMC04"'
        WRITE(NCVIEW,*)'          format="ascii"'
        WRITE(NCVIEW,*)'        >'
        DO KC = KSTALP, KSTOLP
          DO JC = JSTALP, JSTOLP
        WRITE(NCVIEW,'(9(1PE12.4))')(EMC04(IC,JC,KC),IC=ISTALP,ISTOLP)
          ENDDO
        ENDDO         
        WRITE(NCVIEW,*)'        </DataArray>'
        WRITE(NCVIEW,*)'        <DataArray'
        WRITE(NCVIEW,*)'          type="Float32"'
        WRITE(NCVIEW,*)'          Name="EMC05"'
        WRITE(NCVIEW,*)'          format="ascii"'
        WRITE(NCVIEW,*)'        >'
        DO KC = KSTALP, KSTOLP
          DO JC = JSTALP, JSTOLP
        WRITE(NCVIEW,'(9(1PE12.4))')(EMC05(IC,JC,KC),IC=ISTALP,ISTOLP)
          ENDDO
        ENDDO         
        WRITE(NCVIEW,*)'        </DataArray>'
        WRITE(NCVIEW,*)'        <DataArray'
        WRITE(NCVIEW,*)'          type="Float32"'
        WRITE(NCVIEW,*)'          Name="EMC06"'
        WRITE(NCVIEW,*)'          format="ascii"'
        WRITE(NCVIEW,*)'        >'
        DO KC = KSTALP, KSTOLP
          DO JC = JSTALP, JSTOLP
        WRITE(NCVIEW,'(9(1PE12.4))')(EMC06(IC,JC,KC),IC=ISTALP,ISTOLP)
          ENDDO
        ENDDO         
        WRITE(NCVIEW,*)'        </DataArray>'
        WRITE(NCVIEW,*)'        <DataArray'
        WRITE(NCVIEW,*)'          type="Float32"'
        WRITE(NCVIEW,*)'          Name="EMC08"'
        WRITE(NCVIEW,*)'          format="ascii"'
        WRITE(NCVIEW,*)'        >'
        DO KC = KSTALP, KSTOLP
          DO JC = JSTALP, JSTOLP
        WRITE(NCVIEW,'(9(1PE12.4))')(EMC08(IC,JC,KC),IC=ISTALP,ISTOLP)
          ENDDO
        ENDDO         
        WRITE(NCVIEW,*)'        </DataArray>'
        WRITE(NCVIEW,*)'        <DataArray'
        WRITE(NCVIEW,*)'          type="Float32"'
        WRITE(NCVIEW,*)'          Name="EMC10"'
        WRITE(NCVIEW,*)'          format="ascii"'
        WRITE(NCVIEW,*)'        >'
        DO KC = KSTALP, KSTOLP
          DO JC = JSTALP, JSTOLP
        WRITE(NCVIEW,'(9(1PE12.4))')(EMC10(IC,JC,KC),IC=ISTALP,ISTOLP)
          ENDDO
        ENDDO         
        WRITE(NCVIEW,*)'        </DataArray>'
        WRITE(NCVIEW,*)'        <DataArray'
        WRITE(NCVIEW,*)'          type="Float32"'
        WRITE(NCVIEW,*)'          Name="EMC12"'
        WRITE(NCVIEW,*)'          format="ascii"'
        WRITE(NCVIEW,*)'        >'
        DO KC = KSTALP, KSTOLP
          DO JC = JSTALP, JSTOLP
        WRITE(NCVIEW,'(9(1PE12.4))')(EMC12(IC,JC,KC),IC=ISTALP,ISTOLP)
          ENDDO
        ENDDO       
        WRITE(NCVIEW,*)'        </DataArray>'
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
