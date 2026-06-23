      SUBROUTINE EMINBM

C     *************************************************************************
C
C     EMINBM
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
C     CONSTRUCT B MATRIX NEEDED TO SOLVE THE ELECTROSTATICS AND
C     MAGNETOSTATICS EQUATIONS (SEE NOTES)
C
C     *************************************************************************

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------

C     LOCAL DATA
C     ==========

      IF (EMXSITER.EQ.1) CALL EMINBMCNSTRBM

      CALL EMINBMAPPLYBC

      END SUBROUTINE

C     =========================================================================
C     =========================================================================

C     APPLY BOUNDARY CONDITIONS FOR BOUNDARY POINTS
C     ----------------------------------------------
      SUBROUTINE EMINBMAPPLYBC

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========

      CALL EMSTBT

      IF (NXPROC.EQ.1) THEN

        CALL EMINBMEDGEXLBC(EMSISTALO,EMSISTALI,
     +                          EMSJSTALO,EMSJSTORO,EMSKSTALO,EMSKSTORO)
        CALL EMINBMEDGEXRBC(EMSISTORI,EMSISTORO,
     +                          EMSJSTALO,EMSJSTORO,EMSKSTALO,EMSKSTORO)
        IF (NYSIZE.NE.1) THEN 
          CALL EMINBMMIDDLBC(ISTAL+1,ISTOL-1,
     +                                  EMSJSTALO,EMSJSTOLO,KSTAL,KSTOL)
          CALL EMINBMMIDDLBC(ISTAL+1,ISTOL-1,
     +                                  EMSJSTARO,EMSJSTORO,KSTAL,KSTOL)
        ENDIF 
        IF (NZSIZE.NE.1) THEN 
          CALL EMINBMMIDDLBC(ISTAL+1,ISTOL-1,
     +                                  JSTAL,JSTOL,EMSKSTALO,EMSKSTOLO)
          CALL EMINBMMIDDLBC(ISTAL+1,ISTOL-1,
     +                                  JSTAL,JSTOL,EMSKSTARO,EMSKSTORO)
        ENDIF

      ELSE IF (IXPROC.EQ.0) THEN
      
        CALL EMINBMEDGEXLBC(EMSISTALO,EMSISTALI,
     +                          EMSJSTALO,EMSJSTORO,EMSKSTALO,EMSKSTORO)
        CALL EMINBMMIDDLBC(EMSISTARO,EMSISTORO,JSTAL,JSTOL,KSTAL,KSTOL)
        IF (NYSIZE.NE.1) THEN 
          CALL EMINBMMIDDLBC(ISTAL+1,ISTOL,
     +                                  EMSJSTALO,EMSJSTOLO,KSTAL,KSTOL)
          CALL EMINBMMIDDLBC(ISTAL+1,ISTOL,
     +                                  EMSJSTARO,EMSJSTORO,KSTAL,KSTOL)
        ENDIF 
        IF (NZSIZE.NE.1) THEN 
          CALL EMINBMMIDDLBC(ISTAL+1,ISTOL,
     +                                  JSTAL,JSTOL,EMSKSTALO,EMSKSTOLO)
          CALL EMINBMMIDDLBC(ISTAL+1,ISTOL,
     +                                  JSTAL,JSTOL,EMSKSTARO,EMSKSTORO)
        ENDIF

      ELSE IF (IXPROC.EQ.NXPRM1) THEN
        
        CALL EMINBMMIDDLBC(EMSISTALO,EMSISTOLO,JSTAL,JSTOL,KSTAL,KSTOL)
        CALL EMINBMEDGEXRBC(EMSISTORI,EMSISTORO,
     +                          EMSJSTALO,EMSJSTORO,EMSKSTALO,EMSKSTORO)
        IF (NYSIZE.NE.1) THEN 
          CALL EMINBMMIDDLBC(ISTAL,ISTOL-1,
     +                                  EMSJSTALO,EMSJSTOLO,KSTAL,KSTOL)
          CALL EMINBMMIDDLBC(ISTAL,ISTOL-1,
     +                                  EMSJSTARO,EMSJSTORO,KSTAL,KSTOL)
        ENDIF 
        IF (NZSIZE.NE.1) THEN 
          CALL EMINBMMIDDLBC(ISTAL,ISTOL-1,
     +                                  JSTAL,JSTOL,EMSKSTALO,EMSKSTOLO)
          CALL EMINBMMIDDLBC(ISTAL,ISTOL-1,
     +                                  JSTAL,JSTOL,EMSKSTARO,EMSKSTORO)
        ENDIF

      ELSE 

        CALL EMINBMMIDDLBC(EMSISTALO,EMSISTOLO,JSTAL,JSTOL,KSTAL,KSTOL)
        CALL EMINBMMIDDLBC(EMSISTARO,EMSISTORO,JSTAL,JSTOL,KSTAL,KSTOL)
        IF (NYSIZE.NE.1) THEN 
         CALL EMINBMMIDDLBC(ISTAL,ISTOL,EMSJSTALO,EMSJSTOLO,KSTAL,KSTOL)
         CALL EMINBMMIDDLBC(ISTAL,ISTOL,EMSJSTARO,EMSJSTORO,KSTAL,KSTOL)
        ENDIF 
        IF (NZSIZE.NE.1) THEN 
         CALL EMINBMMIDDLBC(ISTAL,ISTOL,JSTAL,JSTOL,EMSKSTALO,EMSKSTOLO)
         CALL EMINBMMIDDLBC(ISTAL,ISTOL,JSTAL,JSTOL,EMSKSTARO,EMSKSTORO)
        ENDIF

      ENDIF

      END SUBROUTINE

C     =========================================================================
C     =========================================================================

C     CONSTRUCT MATRIX B
C     -------------------
      SUBROUTINE EMINBMCNSTRBM

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      INTEGER IC,JC,KC,INDEX

      DO KC = KSTAL,KSTOL
        DO JC = JSTAL,JSTOL
          DO IC = ISTAL,ISTOL

            INDEX = CPMLNCELLSXL+IC+EMSNY*(CPMLNCELLSYL+JC-1)
     +             +EMSNYXNZ*(CPMLNCELLSZL+KC-1)

            EMBT(INDEX) = EMSTORE5(IC,JC,KC)

          ENDDO
        ENDDO
      ENDDO

      END SUBROUTINE

C     =========================================================================
C     =========================================================================

C     BOUNDARY POINTS OF INTERNAL PROCESSORS
C     ---------------------------------------
      SUBROUTINE EMINBMMIDDLBC(IXL,IXR,JYL,JYR,KZL,KZR)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      INTEGER IC,JC,KC,IXL,IXR,JYL,JYR,KZL,KZR,INDEX

      DO KC = KZL,KZR
        DO JC = JYL,JYR
          DO IC = IXL,IXR

            INDEX = CPMLNCELLSXL+IC+EMSNY*(CPMLNCELLSYL+JC-1)
     +             +EMSNYXNZ*(CPMLNCELLSZL+KC-1)

            EMBT(INDEX) = EMXSP(INDEX)

          ENDDO
        ENDDO
      ENDDO

      END SUBROUTINE

C     =========================================================================
C     =========================================================================

C     BOUNDARY POINTS OF XL
C     ---------------------------------------
      SUBROUTINE EMINBMEDGEXLBC(IXL,IXR,JYL,JYR,KZL,KZR)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      INTEGER IC,JC,KC,IXL,IXR,JYL,JYR,KZL,KZR,INDEX

      DO KC = KZL,KZR
        DO JC = JYL,JYR
          DO IC = IXL,IXR

            INDEX = CPMLNCELLSXL+IC+EMSNY*(CPMLNCELLSYL+JC-1)
     +             +EMSNYXNZ*(CPMLNCELLSZL+KC-1)

            EMBT(INDEX) = PHIBCL(JC,KC)

          ENDDO
        ENDDO
      ENDDO

      END SUBROUTINE

C     =========================================================================
C     =========================================================================

C     BOUNDARY POINTS OF XR
C     ---------------------------------------
      SUBROUTINE EMINBMEDGEXRBC(IXL,IXR,JYL,JYR,KZL,KZR)

C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------
C     LOCAL DATA
C     ==========
      INTEGER IC,JC,KC,IXL,IXR,JYL,JYR,KZL,KZR,INDEX
    
      DO KC = KZL,KZR
        DO JC = JYL,JYR
          DO IC = IXL,IXR

            INDEX = CPMLNCELLSXL+IC+EMSNY*(CPMLNCELLSYL+JC-1)
     +             +EMSNYXNZ*(CPMLNCELLSZL+KC-1)

            EMBT(INDEX) = PHIBCR(JC,KC)

          ENDDO
        ENDDO
      ENDDO

      END SUBROUTINE

C     =========================================================================
C     =========================================================================