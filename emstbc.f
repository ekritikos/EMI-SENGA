      SUBROUTINE EMSTBC
C     *************************************************************************
C
C     BCELEC
C     ======
C
C     AUTHOR
C     ------
C     E.M.KRITIKOS  --  IMPERIAL COLLEGE LONDON MECHANICAL ENGINEERING DEPARTMENT
C
C     CHANGE RECORD
C     -------------
C     20-MAY-2021:  CREATED
C
C     DESCRIPTION
C     -----------
C     ASSIGNS XL & XR BOUNDARY CONDITIONS FOR THE POTENTIAL OF 
C     ELECTROSTATICS OR MAGNETOSTATIC FIELDS
C
C     NOTE: THE ARRAYS ARE SET TO ZERO IN INDATA.F FILE. NO NEED TO 
C           INITIALIZE THEM AGAIN
C
C     *************************************************************************
C
C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========

      INTEGER POINTS,JC,KC,LSIZEHALF
      DOUBLE PRECISION IN1,IN2

C     PARAMETERS
C     ==========
      ! CHARACTER*32 INPUTFILE
      ! PARAMETER(INPUTFILE = 'input_mag_pot.dat')
      ! INTEGER NCINPT
      ! PARAMETER(NCINPT = 1996)


      DO KC = KSTAL,KSTOL
        DO JC = JSTAL,JSTOL

          PHIBCLIN(JC,KC) = ZERO !500.0D0 !ZERO
          PHIBCRIN(JC,KC) = ZERO

        ENDDO
      ENDDO

!       IF (IXPROC .EQ. 0) THEN
!         OPEN(UNIT=NCINPT,FILE=INPUTFILE,STATUS='OLD',FORM='FORMATTED')

! C       IGNORE HEADER
!         READ(NCINPT,*) 

! C       READ DATA
!         JC = 1
!         DO POINTS = 1,NYGLBL
!           READ(NCINPT,*) IN1,IN2

!           IF (IN1.GE.IYPROC*YGDLEN/NYPROC.AND.JC.LE.NYSIZE) THEN
            
!             DO KC = KSTAL,KSTOL

!               PHIBCLIN(JC,KC) = IN2

!             ENDDO

!             JC = JC+1
!           ENDIF
!         ENDDO
        
!         CLOSE(NCINPT)

!       !   IF(IYPROC.EQ.0) THEN
!       !   DO JC = JSTAL,JSTOL
!       !       WRITE(*,*) JC*DELTAY, PHIBCLIN(JC,1)
!       !   ENDDO
!       !   ELSE
!       !   DO JC = JSTAL,JSTOL
!       !       WRITE(*,*) (JC+25)*DELTAY, PHIBCLIN(JC,1)
!       !   ENDDO
!       !   ENDIF

!       ENDIF

    !   DO KC = KSTAL,KSTOL
    !     DO JC = JSTAL,JSTOL

    !       PHIBCLIN(JC,KC) = 100.0D0
    !       PHIBCRIN(JC,KC) = ZERO 

    !     ENDDO
    !   ENDDO

    !   DO KC = KSTAL,KSTOL
    !     DO JC = JSTAL,JSTOL

    !       PHIBCLIN(JC,KC) = ZERO
    !       PHIBCRIN(JC,KC) = ZERO 

    !     ENDDO
    !   ENDDO

    !   LSIZEHALF = 5

    !   IF (IXPROC .EQ. 0) THEN 

    !     IF (IYPROC .EQ. 0) THEN

    !         DO KC = KSTAB,KSTOB
    !             DO JC = JSTOL-LSIZEHALF,JSTOB

    !             PHIBCLIN(JC,KC) = 100.0D0

    !             ENDDO
    !         ENDDO

    !     ELSE IF (IYPROC .EQ. 1) THEN

    !         DO KC = KSTAB,KSTOB
    !             DO JC = JSTAB,JSTAL+LSIZEHALF

    !             PHIBCLIN(JC,KC) = 100.0D0

    !             ENDDO
    !         ENDDO

    !     ELSE 

    !         WRITE(*,*) "ERROR IN EMSTBC.F"
    !         CALL FINISH 
    !         CALL FINISH 
    !         CALL FINISH 
        
    !     ENDIF 
      
    !   ENDIF

      END SUBROUTINE
