      SUBROUTINE OUTPUT

C     *************************************************************************
C
C     OUTPUT
C     ======
C
C     AUTHOR
C     ------
C     R.S.CANT - CAMBRIDGE UNIVERSITY ENGINEERING DEPARTMENT
C
C     CHANGE RECORD
C     -------------
C     01-AUG-1996:  CREATED
C     28-DEC-2003:  RSC MODIFIED FOR SENGA2
C     11-JUL-2009:  RSC ADD A DUMP FORMAT SWITCH; REPORT THE DUMP
C     29-AUG-2009:  RSC UPDATE NUMBER OF PROCESSORS
C     26-MAR-2020:  RSC UPDATE NUMBER OF PROCESSORS
C
C     DESCRIPTION
C     -----------
C     DNS CODE SENGA2
C     PROCESSES THE RESULTS
C
C     FILES: REPORT FILE       - UNIT NCREPT - NAME FNREPT  - FORMATTED
C            DUMP OUTPUT FILES - UNIT NCDMPO - NAMES FNDMPO - UNFORMATTED
C            STATISTICS FILE   - UNIT NCSTAT - NAME FNSTAT  - FORMATTED
C            RESULTS FILES     - UNIT NCRESO - NAME FNRESO  - FORMATTED
C
C     *************************************************************************


C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------


C     LOCAL PARAMETERS
C     ================
      DOUBLE PRECISION DELTOL
      PARAMETER(DELTOL = 1.0D-8)

C     DIAGNOSTICS
      CHARACTER*4 PNXRES
      PARAMETER(PNXRES = '.res')
      CHARACTER*2 PNXRYF
      PARAMETER(PNXRYF = 'yf')
      INTEGER NCDIAG
      PARAMETER(NCDIAG = 11)
      INTEGER NCRESO
      PARAMETER(NCRESO = 12)


C     LOCAL DATA
C     ==========
C     DIAGNOSTICS
      DOUBLE PRECISION XCRD(NXBIGL:NXBIGR)
      DOUBLE PRECISION YCRD(NYBIGL:NYBIGR)
      DOUBLE PRECISION ZCRD(NZBIGL:NZBIGR)
      DOUBLE PRECISION DELTAG,FORNOW
      INTEGER ISTALQ,ISTOLQ,JSTALQ,JSTOLQ,KSTALQ,KSTOLQ
      INTEGER ISPEC
      INTEGER IC,JC,KC
      INTEGER IGOFST,IXOFST,IYOFST,IZOFST,IX
      INTEGER IRFLAG
      CHARACTER*14 FNDIAG
      CHARACTER*23 FNRESO
      CHARACTER*9 PNFLAG
C     RSC UPDATE NUMBER OF PROCESSORS
      CHARACTER*6 PNPROC
      CHARACTER*4 STRQTY
      CHARACTER*2 STRSPC
      LOGICAL BCFLAG


C     BEGIN
C     =====

C     =========================================================================

C     REPORT OUTPUT
C     =============
      IF(MOD(ITIME,NTREPT).EQ.0)THEN

C       REPORT ON PROCESSOR NO.1 ONLY
C       ------
        IF(IPROC.EQ.0)THEN

          OPEN(UNIT=NCREPT,FILE=FNREPT,STATUS='OLD',FORM='FORMATTED')

C         GO TO EOF
1000      CONTINUE
            READ(NCREPT,9000,END=1010)
            GOTO 1000
1010      BACKSPACE(NCREPT)

          WRITE(NCREPT,9100)ITIME
          WRITE(NCREPT,9110)ETIME,TSTEP
          IF (EM_FLAG .EQ. 1) THEN
            IF (EMSL_FLAG .EQ. 0 .OR. EMSL_FLAG .EQ. 1) THEN
              WRITE(NCREPT,*) "EM static solver:"
              WRITE(NCREPT,*) "iter:",EMXSITER,"relerr:",PHIERRREL,
     +                        "abserr:",PHIERRABS
            ENDIF
          ENDIF 
          CLOSE(NCREPT)

        ENDIF

C       =======================================================================

C       DIAGNOSTICS
        JC = MAX(NYSIZE/2,1)
        KC = MAX(NZSIZE/2,1)

        WRITE(PNPROC,'(I6.6)')IPROC

C       GLOBAL INDEXING
        DELTAG = XGDLEN/(REAL(NXGLBL))

        IGOFST = 0
        DO IC = 0, IXPROC-1
          IGOFST = IGOFST + NPMAPX(IC)
        ENDDO

        STRQTY = 'pres'
        FNDIAG = STRQTY//PNPROC//PNXRES
        OPEN(UNIT=NCDIAG,FILE=FNDIAG,FORM='FORMATTED')
C       GO TO EOF
8000    CONTINUE
          READ(NCDIAG,9000,END=8001)
          GOTO 8000
8001    BACKSPACE(NCDIAG)
        DO IC = ISTAL,ISTOL
          IX = IGOFST + IC
          WRITE(NCDIAG,9300)REAL(IX-1)*DELTAG,PRUN(IC,JC,KC)
        ENDDO
        WRITE(NCDIAG,*)
        CLOSE(NCDIAG)

        STRQTY = 'uvel'
        FNDIAG = STRQTY//PNPROC//PNXRES
        OPEN(UNIT=NCDIAG,FILE=FNDIAG,FORM='FORMATTED')
C       GO TO EOF
8010    CONTINUE
          READ(NCDIAG,9000,END=8011)
          GOTO 8010
8011    BACKSPACE(NCDIAG)
        DO IC = ISTAL,ISTOL
          IX = IGOFST + IC
          WRITE(NCDIAG,9300)REAL(IX-1)*DELTAG,
     +                      URUN(IC,JC,KC)/DRUN(IC,JC,KC)
        ENDDO
        WRITE(NCDIAG,*)
        CLOSE(NCDIAG)

        STRQTY = 'temp'
        FNDIAG = STRQTY//PNPROC//PNXRES
        OPEN(UNIT=NCDIAG,FILE=FNDIAG,FORM='FORMATTED')
C       GO TO EOF
8020    CONTINUE
          READ(NCDIAG,9000,END=8021)
          GOTO 8020
8021    BACKSPACE(NCDIAG)
        DO IC = ISTAL,ISTOL
          IX = IGOFST + IC
          WRITE(NCDIAG,9300)REAL(IX-1)*DELTAG,TRUN(IC,JC,KC)
        ENDDO
        WRITE(NCDIAG,*)
        CLOSE(NCDIAG)

        STRQTY = 'dens'
        FNDIAG = STRQTY//PNPROC//PNXRES
        OPEN(UNIT=NCDIAG,FILE=FNDIAG,FORM='FORMATTED')
C       GO TO EOF
8030    CONTINUE
          READ(NCDIAG,9000,END=8031)
          GOTO 8030
8031    BACKSPACE(NCDIAG)
        DO IC = ISTAL,ISTOL
          IX = IGOFST + IC
          WRITE(NCDIAG,9300)REAL(IX-1)*DELTAG,DRUN(IC,JC,KC)
        ENDDO
        WRITE(NCDIAG,*)
        CLOSE(NCDIAG)

        STRQTY = 'ener'
        FNDIAG = STRQTY//PNPROC//PNXRES
        OPEN(UNIT=NCDIAG,FILE=FNDIAG,FORM='FORMATTED')
C       GO TO EOF
8040    CONTINUE
          READ(NCDIAG,9000,END=8041)
          GOTO 8040
8041    BACKSPACE(NCDIAG)
        DO IC = ISTAL,ISTOL
          IX = IGOFST + IC
          WRITE(NCDIAG,9300)REAL(IX-1)*DELTAG,
     +                      ERUN(IC,JC,KC)/DRUN(IC,JC,KC)
        ENDDO
        WRITE(NCDIAG,*)
        CLOSE(NCDIAG)

        DO ISPEC = 1, NSPEC

          WRITE(STRSPC,'(I2.2)')ISPEC
          STRQTY = PNXRYF//STRSPC
          FNDIAG = STRQTY//PNPROC//PNXRES
          OPEN(UNIT=NCDIAG,FILE=FNDIAG,FORM='FORMATTED')
C         GO TO EOF
8050      CONTINUE
            READ(NCDIAG,9000,END=8051)
            GOTO 8050
8051      BACKSPACE(NCDIAG)
          DO IC = ISTAL,ISTOL
            IX = IGOFST + IC
              FORNOW = YRUN(IC,JC,KC,ISPEC)/DRUN(IC,JC,KC)
              FORNOW = MAX(FORNOW,1.0D-30)
            WRITE(NCDIAG,9300)REAL(IX-1)*DELTAG,FORNOW
C     +                        YRUN(IC,JC,KC,ISPEC)/DRUN(IC,JC,KC)
          ENDDO
          WRITE(NCDIAG,*)
          CLOSE(NCDIAG)

        ENDDO

C        ISPEC = NSPEC
C        WRITE(STRSPC,'(I2.2)')ISPEC
C        STRQTY = PNXRYF//STRSPC
C        FNDIAG = STRQTY//PNPROC//PNXRES
C        OPEN(UNIT=NCDIAG,FILE=FNDIAG,FORM='FORMATTED')
CC       GO TO EOF
C8050    CONTINUE
C          READ(NCDIAG,9000,END=8051)
C          GOTO 8050
C8051    BACKSPACE(NCDIAG)
C        DO IC = ISTAL,ISTOL
C          IX = IGOFST + IC
C          WRITE(NCDIAG,9300)REAL(IX-1)*DELTAG,
C     +                      YRUN(IC,JC,KC,ISPEC)/DRUN(IC,JC,KC)
C        ENDDO
C        WRITE(NCDIAG,*)
C        CLOSE(NCDIAG)

        IF (EM_FLAG .EQ. 1) THEN
        
          STRQTY = 'elfx'
          FNDIAG = STRQTY//PNPROC//PNXRES
          OPEN(UNIT=NCDIAG,FILE=FNDIAG,FORM='FORMATTED')
C         GO TO EOF
9010      CONTINUE
            READ(NCDIAG,9000,END=9011)
            GOTO 9010
9011      BACKSPACE(NCDIAG)
          DO IC = ISTAL,ISTOL
            IX = IGOFST + IC
            WRITE(NCDIAG,9300)REAL(IX-1)*DELTAG,EIX(IC,JC,KC)
          ENDDO
          WRITE(NCDIAG,*)
          CLOSE(NCDIAG)
      
          STRQTY = 'elfy'
          FNDIAG = STRQTY//PNPROC//PNXRES
          OPEN(UNIT=NCDIAG,FILE=FNDIAG,FORM='FORMATTED')
C         GO TO EOF
9020      CONTINUE
            READ(NCDIAG,9000,END=9021)
            GOTO 9020
9021      BACKSPACE(NCDIAG)
          DO IC = ISTAL,ISTOL
            IX = IGOFST + IC
            WRITE(NCDIAG,9300)REAL(IX-1)*DELTAG,EIY(IC,JC,KC)
          ENDDO
          WRITE(NCDIAG,*)
          CLOSE(NCDIAG)
        
          STRQTY = 'elfz'
          FNDIAG = STRQTY//PNPROC//PNXRES
          OPEN(UNIT=NCDIAG,FILE=FNDIAG,FORM='FORMATTED')
C         GO TO EOF
9030      CONTINUE
            READ(NCDIAG,9000,END=9031)
            GOTO 9030
9031      BACKSPACE(NCDIAG)
          DO IC = ISTAL,ISTOL
            IX = IGOFST + IC
            WRITE(NCDIAG,9300)REAL(IX-1)*DELTAG,EIZ(IC,JC,KC)
          ENDDO
          WRITE(NCDIAG,*)
          CLOSE(NCDIAG)
       
          STRQTY = 'mafx'
          FNDIAG = STRQTY//PNPROC//PNXRES
          OPEN(UNIT=NCDIAG,FILE=FNDIAG,FORM='FORMATTED')
C         GO TO EOF
9040      CONTINUE
            READ(NCDIAG,9000,END=9041)
            GOTO 9040
9041      BACKSPACE(NCDIAG)
          DO IC = ISTAL,ISTOL
            IX = IGOFST + IC
            WRITE(NCDIAG,9300)REAL(IX-1)*DELTAG,HIX(IC,JC,KC)
          ENDDO
          WRITE(NCDIAG,*)
          CLOSE(NCDIAG)

          STRQTY = 'mafy'
          FNDIAG = STRQTY//PNPROC//PNXRES
          OPEN(UNIT=NCDIAG,FILE=FNDIAG,FORM='FORMATTED')
C         GO TO EOF
9050      CONTINUE
            READ(NCDIAG,9000,END=9051)
            GOTO 9050
9051      BACKSPACE(NCDIAG)
          DO IC = ISTAL,ISTOL
            IX = IGOFST + IC
            WRITE(NCDIAG,9300)REAL(IX-1)*DELTAG,HIY(IC,JC,KC)
          ENDDO
          WRITE(NCDIAG,*)
          CLOSE(NCDIAG)

          STRQTY = 'mafz'
          FNDIAG = STRQTY//PNPROC//PNXRES
          OPEN(UNIT=NCDIAG,FILE=FNDIAG,FORM='FORMATTED')
C         GO TO EOF
9060      CONTINUE
            READ(NCDIAG,9000,END=9061)
            GOTO 9060
9061      BACKSPACE(NCDIAG)
          DO IC = ISTAL,ISTOL
            IX = IGOFST + IC
            WRITE(NCDIAG,9300)REAL(IX-1)*DELTAG,HIZ(IC,JC,KC)
          ENDDO
          WRITE(NCDIAG,*)
          CLOSE(NCDIAG)

          STRQTY = 'potf'
          FNDIAG = STRQTY//PNPROC//PNXRES
          OPEN(UNIT=NCDIAG,FILE=FNDIAG,FORM='FORMATTED')
C         GO TO EOF
9070      CONTINUE
            READ(NCDIAG,9000,END=9071)
            GOTO 9070
9071      BACKSPACE(NCDIAG)
          DO IC = ISTAL,ISTOL
            IX = IGOFST + IC
            WRITE(NCDIAG,9300)REAL(IX-1)*DELTAG,EMPHI(IC,JC,KC)
          ENDDO
          WRITE(NCDIAG,*)
          CLOSE(NCDIAG)

          STRQTY = 'eprm'
          FNDIAG = STRQTY//PNPROC//PNXRES
          OPEN(UNIT=NCDIAG,FILE=FNDIAG,FORM='FORMATTED')
C         GO TO EOF
9820      CONTINUE
            READ(NCDIAG,9000,END=9821)
            GOTO 9820
9821      BACKSPACE(NCDIAG)
          DO IC = ISTAL,ISTOL
            IX = IGOFST + IC
            WRITE(NCDIAG,9300)REAL(IX-1)*DELTAG,EAP(IC,JC,KC)
          ENDDO
          WRITE(NCDIAG,*)
          CLOSE(NCDIAG)

          STRQTY = 'chie'
          FNDIAG = STRQTY//PNPROC//PNXRES
          OPEN(UNIT=NCDIAG,FILE=FNDIAG,FORM='FORMATTED')
C         GO TO EOF
9830      CONTINUE
            READ(NCDIAG,9000,END=9831)
            GOTO 9830
9831      BACKSPACE(NCDIAG)
          DO IC = ISTAL,ISTOL
            IX = IGOFST + IC
            WRITE(NCDIAG,9300)REAL(IX-1)*DELTAG,CHIE(IC,JC,KC)
          ENDDO
          WRITE(NCDIAG,*)
          CLOSE(NCDIAG)

          STRQTY = 'cond'
          FNDIAG = STRQTY//PNPROC//PNXRES
          OPEN(UNIT=NCDIAG,FILE=FNDIAG,FORM='FORMATTED')
C         GO TO EOF
9840      CONTINUE
            READ(NCDIAG,9000,END=9841)
            GOTO 9840
9841      BACKSPACE(NCDIAG)
          DO IC = ISTAL,ISTOL
            IX = IGOFST + IC
            WRITE(NCDIAG,9300)REAL(IX-1)*DELTAG,ELC(IC,JC,KC)
          ENDDO
          WRITE(NCDIAG,*)
          CLOSE(NCDIAG)

          STRQTY = 'mprm'
          FNDIAG = STRQTY//PNPROC//PNXRES
          OPEN(UNIT=NCDIAG,FILE=FNDIAG,FORM='FORMATTED')
C         GO TO EOF
9850      CONTINUE
            READ(NCDIAG,9000,END=9851)
            GOTO 9850
9851      BACKSPACE(NCDIAG)
          DO IC = ISTAL,ISTOL
            IX = IGOFST + IC
            WRITE(NCDIAG,9300)REAL(IX-1)*DELTAG,MAP(IC,JC,KC)
          ENDDO
          WRITE(NCDIAG,*)
          CLOSE(NCDIAG)

          STRQTY = 'chim'
          FNDIAG = STRQTY//PNPROC//PNXRES
          OPEN(UNIT=NCDIAG,FILE=FNDIAG,FORM='FORMATTED')
C         GO TO EOF
9860      CONTINUE
            READ(NCDIAG,9000,END=9861)
            GOTO 9860
9861      BACKSPACE(NCDIAG)
          DO IC = ISTAL,ISTOL
            IX = IGOFST + IC
            WRITE(NCDIAG,9300)REAL(IX-1)*DELTAG,CHIM(IC,JC,KC)
          ENDDO
          WRITE(NCDIAG,*)
          CLOSE(NCDIAG)

!           STRQTY = 'delE'
!           FNDIAG = STRQTY//PNPROC//PNXRES
!           OPEN(UNIT=NCDIAG,FILE=FNDIAG,FORM='FORMATTED')
! C         GO TO EOF
! 9870      CONTINUE
!             READ(NCDIAG,9000,END=9871)
!             GOTO 9870
! 9871      BACKSPACE(NCDIAG)
!           DO IC = ISTAL,ISTOL
!             IX = IGOFST + IC
!             WRITE(NCDIAG,*)REAL(IX-1)*DELTAG,
!      +             (EIX(IC+1,JC,KC)-TWO*EIX(IC,JC,KC)
!      +                   +EIX(IC-1,JC,KC))/(DELTAX*DELTAX)
!      +            +(EIY(IC,JC+1,KC)-TWO*EIY(IC,JC,KC)
!      +                   +EIY(IC,JC-1,KC))/(DELTAY*DELTAY)
!      +            +(EIZ(IC,JC,KC+1)-TWO*EIZ(IC,JC,KC)
!      +                   +EIZ(IC,JC,KC-1))/(DELTAZ*DELTAZ),
!      +             QDENS(IC,JC,KC)/E0
!           ENDDO
!           WRITE(NCDIAG,*)
!           CLOSE(NCDIAG)

        ENDIF

        IF (ION_FLAG .EQ. 1) THEN

          STRQTY = 'qden'
          FNDIAG = STRQTY//PNPROC//PNXRES
          OPEN(UNIT=NCDIAG,FILE=FNDIAG,FORM='FORMATTED')
C         GO TO EOF
9080      CONTINUE
            READ(NCDIAG,9000,END=9081)
            GOTO 9080
9081      BACKSPACE(NCDIAG)
          DO IC = ISTAL,ISTOL
            IX = IGOFST + IC
            FORNOW = QDENS(IC,JC,KC)
            IF (ABS(FORNOW) .LT. 1.0D-30 .AND. FORNOW .NE. ZERO) THEN 
              FORNOW = FORNOW/ABS(FORNOW)*1.0D-30
            ENDIF
            WRITE(NCDIAG,9300)REAL(IX-1)*DELTAG,FORNOW
          ENDDO
          WRITE(NCDIAG,*)
          CLOSE(NCDIAG)
       
        ENDIF

      ENDIF
       
C     =========================================================================

C     FULL DUMP OUTPUT
C     ================
      IF(MOD(ITIME,NTDUMP).EQ.0)THEN

C       CARRY OUT A FULL DUMP
C       ---------------------
C       USE THE DUMP FILE INDICATED BY IDFLAG
C       RSC 11-JUL-2009 ADD A DUMP FORMAT SWITCH
        IF(NDOFMT.EQ.0)THEN

C         UNFORMATTED DUMP OUTPUT
          OPEN(UNIT=NCDMPO,FILE=FNDMPO(IDFLAG+1),STATUS='OLD',
     +         FORM='UNFORMATTED')
          REWIND(NCDMPO)
          WRITE(NCDMPO)NXNODE,NYNODE,NZNODE,NSPEC,
     +                 DRUN,URUN,VRUN,WRUN,ERUN,YRUN,
     +                 ETIME,TSTEP,ERROLD,ERRLDR
          CLOSE(NCDMPO)

        ELSE

C         FORMATTED DUMP OUTPUT
          OPEN(UNIT=NCDMPO,FILE=FNDMPO(IDFLAG+1),STATUS='OLD',
     +         FORM='FORMATTED')
          REWIND(NCDMPO)
          WRITE(NCDMPO,*)NXNODE,NYNODE,NZNODE,NSPEC
          DO KC = 1,NZNODE
            DO JC = 1,NYNODE
              DO IC = 1,NXNODE
                WRITE(NCDMPO,*)DRUN(IC,JC,KC),
     +                     URUN(IC,JC,KC),VRUN(IC,JC,KC),WRUN(IC,JC,KC),
     +                         ERUN(IC,JC,KC),
     +                        (YRUN(IC,JC,KC,ISPEC),ISPEC=1,NSPEC)
              ENDDO
            ENDDO
          ENDDO
          WRITE(NCDMPO,*)ETIME,TSTEP,ERROLD,ERRLDR
          CLOSE(NCDMPO)

        ENDIF

C       REPORT THE DUMP
C       RSC 11-JUL-2009
        IF(IPROC.EQ.0)THEN

          OPEN(UNIT=NCREPT,FILE=FNREPT,STATUS='OLD',FORM='FORMATTED')
3000      CONTINUE
            READ(NCREPT,9000,END=3010)
            GOTO 3000
3010      BACKSPACE(NCREPT)
          WRITE(NCREPT,9120)FNDMPO(IDFLAG+1)
          CLOSE(NCREPT)

        ENDIF

C       RESET THE DUMP FLAG
        IDFLAG = MOD(IDFLAG+1,2)

      ENDIF
        
C     =========================================================================

C     DUMP BC INFORMATION AS REQUIRED
C     ===============================
      IF(MOD(ITIME,NTDUMP).EQ.0)THEN

        BCFLAG = (NSBCXL.EQ.NSBCI2).OR.(NSBCXL.EQ.NSBCI3)
        BCFLAG = BCFLAG.AND.(NXLPRM(1).EQ.3)

        IF(BCFLAG)THEN

C         DUMP THE INLET TURBULENT VELOCITY FIELD
          OPEN(UNIT=NCTIXL,FILE=FNTIXL,STATUS='OLD',
     +         FORM='UNFORMATTED')
          REWIND(NCTIXL)
          WRITE(NCTIXL)UFXL,VFXL,WFXL,SLOCXL,SVELXL,BVELXL
          CLOSE(NCTIXL)

        ENDIF

      ENDIF

C     =========================================================================

CC     TIME STEP HISTORY
C      IF(IPROC.EQ.0)THEN
C        WRITE(3,'(I7,1PE12.4,I5)')ITIME,TSTEP,INDERR
C      ENDIF

C     =========================================================================

C     STATISTICS ON THE FEMY
C     =====================
         
C     STATISTICS MASTER SWITCH
C     ------------------------
      IF(NTSTAT.GE.0)THEN

C     =========================================================================

C       OUTPUT STATISTICS
C       =================

C       STATISTICS ON ONE PROCESSOR ONLY
C       ----------
        IF(IPROC.EQ.0)THEN

          IF(MOD(ITIME,NTSTAT).EQ.0)THEN

            OPEN(UNIT=NCSTAT,FILE=FNSTAT,STATUS='OLD',FORM='FORMATTED')

C           GO TO EOF
2000        CONTINUE
              READ(NCSTAT,9200,END=2010)
              GOTO 2000
2010        BACKSPACE(NCSTAT)

C            WRITE(NCSTAT,9100)ITIME
            WRITE(NCSTAT,'(I7,1PE12.4,I5)')ITIME,TSTEP,INDERR

            CLOSE(NCSTAT)

          ENDIF

        ENDIF

C       RESET STORAGE INDEX
        ITSTAT = 0

C     =========================================================================

C     STATISTICS MASTER SWITCH
      ENDIF

C     =========================================================================
      
C     RESULTS FOR VISUALIZATION
C     =========================
      IF(MOD(ITIME,NTRESO).EQ.0)THEN
        
C       PARALLEL TRANSFER 
        CALL PARFER
        
C       TEMPERATURE AND PRESSURE FOR OUTPUT
        CALL TEMPER
        
        IRFLAG = ITIME
C       RESULTS FILE NAME
        WRITE(PNPROC,'(I6.6)')IPROC
C       PRINT TIMESTEP (MAX IS < 1 BIL)
        WRITE(PNFLAG,'(I9.9)')IRFLAG  
        FNRESO = 'reso'//PNPROC//PNFLAG//PNXRES
         
C       ADJUSTED INDEX LIMITS
        ISTALQ = ISTAL - 1
        IF(IXPROC.EQ.0)ISTALQ = ISTAL
        ISTOLQ = ISTOL + 1
        IF(IXPROC.EQ.NXPROC-1)ISTOLQ = ISTOL
        JSTALQ = JSTAL - 1
        IF(IYPROC.EQ.0)JSTALQ = JSTAL
        JSTOLQ = JSTOL + 1
        IF(IYPROC.EQ.NYPROC-1)JSTOLQ = JSTOL
        KSTALQ = KSTAL - 1
        IF(IZPROC.EQ.0)KSTALQ = KSTAL
        KSTOLQ = KSTOL + 1
        IF(IZPROC.EQ.NZPROC-1)KSTOLQ = KSTOL

C       GLOBAL COORDINATES
        IXOFST = 0
        DO IC = 0, IXPROC-1
          IXOFST = IXOFST + NPMAPX(IC)
        ENDDO
        DELTAG = REAL(NXGLBL)
        IF(DELTAG.GT.DELTOL)DELTAG = XGDLEN/DELTAG
        DO IC = ISTALQ,ISTOLQ
          IX = IC + IXOFST
          XCRD(IC) = REAL(IX-1)*DELTAG
        ENDDO
        IYOFST = 0
        DO JC = 0, IYPROC-1
          IYOFST = IYOFST + NPMAPY(JC)
        ENDDO
        DELTAG = REAL(NYGLBL)
        IF(DELTAG.GT.DELTOL)DELTAG = YGDLEN/DELTAG
        DO JC = JSTALQ,JSTOLQ
          IX = JC + IYOFST
          YCRD(JC) = REAL(IX-1)*DELTAG
        ENDDO
        IZOFST = 0
        DO KC = 0, IZPROC-1
          IZOFST = IZOFST + NPMAPZ(KC)
        ENDDO
        DELTAG = REAL(NZGLBL)
        IF(DELTAG.GT.DELTOL)DELTAG = ZGDLEN/DELTAG
        DO KC = KSTALQ,KSTOLQ
          IX = KC + IZOFST
          ZCRD(KC) = REAL(IX-1)*DELTAG
        ENDDO
       
C       USE THE DUMP FORMAT SWITCH
        IF(NDOFMT.EQ.0)THEN

          IF (EM_FLAG .EQ. 1) THEN

C           UNFORMATTED DUMP OUTPUT
            OPEN(UNIT=NCRESO,FILE=FNRESO,FORM='UNFORMATTED')
            REWIND(NCRESO)
            WRITE(NCRESO)IPROC,NPROC
            WRITE(NCRESO)IXPROC,IYPROC,IZPROC,NXPROC,NYPROC,NZPROC
            WRITE(NCRESO)NXGLBL,NYGLBL,NZGLBL,NSPEC
            WRITE(NCRESO)IXOFST,IYOFST,IZOFST
            WRITE(NCRESO)ISTALQ,ISTOLQ,JSTALQ,JSTOLQ,KSTALQ,KSTOLQ
            WRITE(NCRESO)XCRD,YCRD,ZCRD
            WRITE(NCRESO)DRHS,URHS,VRHS,WRHS,ERHS,TRUN,PRUN,YRHS,
     +                   ECX,ECY,ECZ,HIX,HIY,HIZ
            WRITE(NCRESO)ETIME,TSTEP,ERROLD,ERRLDR
            CLOSE(NCRESO)

          ELSE

C           UNFORMATTED DUMP OUTPUT
            OPEN(UNIT=NCRESO,FILE=FNRESO,FORM='UNFORMATTED')
            REWIND(NCRESO)
            WRITE(NCRESO)IPROC,NPROC
            WRITE(NCRESO)IXPROC,IYPROC,IZPROC,NXPROC,NYPROC,NZPROC
            WRITE(NCRESO)NXGLBL,NYGLBL,NZGLBL,NSPEC
            WRITE(NCRESO)IXOFST,IYOFST,IZOFST
            WRITE(NCRESO)ISTALQ,ISTOLQ,JSTALQ,JSTOLQ,KSTALQ,KSTOLQ
            WRITE(NCRESO)XCRD,YCRD,ZCRD
            WRITE(NCRESO)DRHS,URHS,VRHS,WRHS,ERHS,TRUN,PRUN,YRHS
            WRITE(NCRESO)ETIME,TSTEP,ERROLD,ERRLDR
            CLOSE(NCRESO)

          END IF

        ELSE

          IF (EM_FLAG .EQ. 1) THEN

            IF (EMSL_FLAG .EQ. 0 .OR. EMSL_FLAG .EQ. 1) THEN

C             FORMATTED DUMP OUTPUT
              OPEN(UNIT=NCRESO,FILE=FNRESO,FORM='FORMATTED')
              REWIND(NCRESO)
              WRITE(NCRESO,*)IPROC,NPROC
              WRITE(NCRESO,*)IXPROC,IYPROC,IZPROC,NXPROC,NYPROC,NZPROC
              WRITE(NCRESO,*)NXGLBL,NYGLBL,NZGLBL,NSPEC
              WRITE(NCRESO,*)IXOFST,IYOFST,IZOFST
              WRITE(NCRESO,*)ISTALQ,ISTOLQ,JSTALQ,JSTOLQ,KSTALQ,KSTOLQ
              DO KC = KSTALQ,KSTOLQ
                DO JC = JSTALQ,JSTOLQ
                  DO IC = ISTALQ,ISTOLQ
                    WRITE(NCRESO,*)XCRD(IC),YCRD(JC),ZCRD(KC),
     +                             DRHS(IC,JC,KC),
     +              URHS(IC,JC,KC),VRHS(IC,JC,KC),WRHS(IC,JC,KC),
     +                             ERHS(IC,JC,KC),
     +                             TRUN(IC,JC,KC),
     +                             PRUN(IC,JC,KC),
     +                            (YRHS(IC,JC,KC,ISPEC),ISPEC=1,NSPEC),
     +                             EMPHI(IC,JC,KC),
     +              EIX(IC,JC,KC),EIY(IC,JC,KC),EIZ(IC,JC,KC),
     +              HIX(IC,JC,KC),HIY(IC,JC,KC),HIZ(IC,JC,KC),
     +              EAP(IC,JC,KC),ELC(IC,JC,KC),CHIE(IC,JC,KC),
     +              MAP(IC,JC,KC),CHIM(IC,JC,KC),QDENS(IC,JC,KC),
     +                            (FEMX(IC,JC,KC,ISPEC),ISPEC=1,NSPEC),    
     +                            (FEMY(IC,JC,KC,ISPEC),ISPEC=1,NSPEC),   
     +                            (FEMZ(IC,JC,KC,ISPEC),ISPEC=1,NSPEC)    
                  ENDDO
                ENDDO
              ENDDO
              WRITE(NCRESO,*)ETIME,TSTEP,ERROLD,ERRLDR
              CLOSE(NCRESO)             

            ELSE IF (EMSL_FLAG .EQ. 2) THEN

C             FORMATTED DUMP OUTPUT
              OPEN(UNIT=NCRESO,FILE=FNRESO,FORM='FORMATTED')
              REWIND(NCRESO)
              WRITE(NCRESO,*)IPROC,NPROC
              WRITE(NCRESO,*)IXPROC,IYPROC,IZPROC,NXPROC,NYPROC,NZPROC
              WRITE(NCRESO,*)NXGLBL,NYGLBL,NZGLBL,NSPEC
              WRITE(NCRESO,*)IXOFST,IYOFST,IZOFST
              WRITE(NCRESO,*)ISTALQ,ISTOLQ,JSTALQ,JSTOLQ,KSTALQ,KSTOLQ
              DO KC = KSTALQ,KSTOLQ
                DO JC = JSTALQ,JSTOLQ
                  DO IC = ISTALQ,ISTOLQ
                    WRITE(NCRESO,*)XCRD(IC),YCRD(JC),ZCRD(KC),
     +                             DRHS(IC,JC,KC),
     +              URHS(IC,JC,KC),VRHS(IC,JC,KC),WRHS(IC,JC,KC),
     +                             ERHS(IC,JC,KC),
     +                             TRUN(IC,JC,KC),
     +                             PRUN(IC,JC,KC),
     +                            (YRHS(IC,JC,KC,ISPEC),ISPEC=1,NSPEC),
     +              EIX(IC,JC,KC),EIY(IC,JC,KC),EIZ(IC,JC,KC),
     +              HIX(IC,JC,KC),HIY(IC,JC,KC),HIZ(IC,JC,KC),
     +              EAP(IC,JC,KC),ELC(IC,JC,KC),CHIE(IC,JC,KC),
     +              MAP(IC,JC,KC),CHIM(IC,JC,KC),QDENS(IC,JC,KC),
     +                            (FEMX(IC,JC,KC,ISPEC),ISPEC=1,NSPEC),    
     +                            (FEMY(IC,JC,KC,ISPEC),ISPEC=1,NSPEC),   
     +                            (FEMZ(IC,JC,KC,ISPEC),ISPEC=1,NSPEC)    

                  ENDDO
                ENDDO
              ENDDO
              WRITE(NCRESO,*)ETIME,TSTEP,ERROLD,ERRLDR
              CLOSE(NCRESO)

            ENDIF

          ELSE

C           FORMATTED DUMP OUTPUT
            OPEN(UNIT=NCRESO,FILE=FNRESO,FORM='FORMATTED')
            REWIND(NCRESO)
            WRITE(NCRESO,*)IPROC,NPROC
            WRITE(NCRESO,*)IXPROC,IYPROC,IZPROC,NXPROC,NYPROC,NZPROC
            WRITE(NCRESO,*)NXGLBL,NYGLBL,NZGLBL,NSPEC
            WRITE(NCRESO,*)IXOFST,IYOFST,IZOFST
            WRITE(NCRESO,*)ISTALQ,ISTOLQ,JSTALQ,JSTOLQ,KSTALQ,KSTOLQ
            DO KC = KSTALQ,KSTOLQ
              DO JC = JSTALQ,JSTOLQ
                DO IC = ISTALQ,ISTOLQ
                  WRITE(NCRESO,*)XCRD(IC),YCRD(JC),ZCRD(KC),
     +                           DRHS(IC,JC,KC),
     +            URHS(IC,JC,KC),VRHS(IC,JC,KC),WRHS(IC,JC,KC),
     +                           ERHS(IC,JC,KC),
     +                           TRUN(IC,JC,KC),
     +                           PRUN(IC,JC,KC),
     +                          (YRHS(IC,JC,KC,ISPEC),ISPEC=1,NSPEC)
                ENDDO
              ENDDO
            ENDDO
            WRITE(NCRESO,*)ETIME,TSTEP,ERROLD,ERRLDR
            CLOSE(NCRESO)


          END IF

        ENDIF
      
      ENDIF

C     =========================================================================


      RETURN

9000  FORMAT(A)
9100  FORMAT('Time step number: ',I7)
9110  FORMAT('Elapsed time: ',1PE12.4,';',2X,'next time step:',1PE12.4)
9120  FORMAT('Dump completed: ',A)
9200  FORMAT(I5,/
     +       5X,6(1PE12.4)/
     +       5X,6(1PE12.4)/
     +       5X,6(1PE12.4)/
     +       5X,4(1PE12.4)/
     +       5X,3(1PE12.4)/
     +       5X,3(1PE12.4)/
     +       5X,3(1PE12.4)/
     +       5X,3(1PE12.4)/
     +       5X,3(1PE12.4)/
     +       5X,2(1PE12.4))
9300  FORMAT(2(1PE15.7))

      END
