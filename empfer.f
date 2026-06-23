      SUBROUTINE EMPFER()

C     *************************************************************************
C
C     EMPFER
C     ======
C
C     AUTHOR
C     ------
C     R.S.CANT  --  CAMBRIDGE UNIVERSITY ENGINEERING DEPARTMENT
C     E.KRITIKOS  --  IMPERIAL COLLEGE LONDON MECHANICAL ENGINEERING DEPARTMENT
C
C     DESCRIPTION
C     -----------
C     CARRIES OUT TRANSFER OF PARALLEL DATA FOR FDTD ARRAYS
C
C     @TODO: IMPLEMENT PARALLELIZATION FOR PERIODIC BOUNDARIES
C     *************************************************************************


C     GLOBAL DATA
C     ===========
C     -------------------------------------------------------------------------
      INCLUDE 'com_senga2.h'
      INCLUDE 'com_em.h'
C     -------------------------------------------------------------------------


C     LOCAL DATA
C     ==========
      INTEGER NCOUNT


C     BEGIN
C     =====

C     =========================================================================

C     X-WISE PARALLEL TRANSFER
C     ------------------------
      IF(PRODDX)THEN

C       ODD-NUMBERED PROCESSOR - RL SR RR SL
C       -----------------------------------------------------------------------

        IF(PRGOXL)THEN

C         RECEIVE FROM THE LEFT

          IF (EMPROCXL) THEN

            CALL P_RECV(PARRAY,NPARAY,IXPROM,ITGXRL)
            CALL EMIHLO(ECX,PARRAY,EMISTALO,EMISTOLO,
     +                              EMJSTAL,EMJSTOL,EMKSTAL,EMKSTOL)

            CALL P_RECV(PARRAY,NPARAY,IXPROM,ITGXRL)
            CALL EMIHLO(ECY,PARRAY,EMISTALO,EMISTOLO,
     +                              EMJSTAL,EMJSTOL,EMKSTAL,EMKSTOL)

            CALL P_RECV(PARRAY,NPARAY,IXPROM,ITGXRL)
            CALL EMIHLO(ECZ,PARRAY,EMISTALO,EMISTOLO,
     +                              EMJSTAL,EMJSTOL,EMKSTAL,EMKSTOL)

            CALL P_RECV(PARRAY,NPARAY,IXPROM,ITGXRL)
            CALL EMIHLO(HCX,PARRAY,EMISTALO,EMISTOLO,
     +                              EMJSTAL,EMJSTOL,EMKSTAL,EMKSTOL)

            CALL P_RECV(PARRAY,NPARAY,IXPROM,ITGXRL)
            CALL EMIHLO(HCY,PARRAY,EMISTALO,EMISTOLO,
     +                              EMJSTAL,EMJSTOL,EMKSTAL,EMKSTOL)

            CALL P_RECV(PARRAY,NPARAY,IXPROM,ITGXRL)
            CALL EMIHLO(HCZ,PARRAY,EMISTALO,EMISTOLO,
     +                              EMJSTAL,EMJSTOL,EMKSTAL,EMKSTOL)

          ENDIF

        ENDIF

C       -----------------------------------------------------------------------

        IF(PRGOXR)THEN

C         SEND TO THE RIGHT

          NCOUNT = EMNHALO*EMNYNODE*EMNZNODE

          IF (EMPROCXR) THEN 

            CALL EMEHLO(ECX,PARRAY,EMISTARI,EMISTORI,
     +                              EMJSTAL,EMJSTOL,EMKSTAL,EMKSTOL)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IXPROP,ITGXSR)

            CALL EMEHLO(ECY,PARRAY,EMISTARI,EMISTORI,
     +                              EMJSTAL,EMJSTOL,EMKSTAL,EMKSTOL)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IXPROP,ITGXSR)

            CALL EMEHLO(ECZ,PARRAY,EMISTARI,EMISTORI,
     +                              EMJSTAL,EMJSTOL,EMKSTAL,EMKSTOL)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IXPROP,ITGXSR)

            CALL EMEHLO(HCX,PARRAY,EMISTARI,EMISTORI,
     +                              EMJSTAL,EMJSTOL,EMKSTAL,EMKSTOL)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IXPROP,ITGXSR)

            CALL EMEHLO(HCY,PARRAY,EMISTARI,EMISTORI,
     +                              EMJSTAL,EMJSTOL,EMKSTAL,EMKSTOL)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IXPROP,ITGXSR)

            CALL EMEHLO(HCZ,PARRAY,EMISTARI,EMISTORI,
     +                              EMJSTAL,EMJSTOL,EMKSTAL,EMKSTOL)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IXPROP,ITGXSR)

          ENDIF

C         ---------------------------------------------------------------------

C         RECEIVE FROM THE RIGHT

          IF (EMPROCXR) THEN

            CALL P_RECV(PARRAY,NPARAY,IXPROP,ITGXRR)
            CALL EMIHLO(ECX,PARRAY,EMISTARO,EMISTORO,
     +                              EMJSTAL,EMJSTOL,EMKSTAL,EMKSTOL)

            CALL P_RECV(PARRAY,NPARAY,IXPROP,ITGXRR)
            CALL EMIHLO(ECY,PARRAY,EMISTARO,EMISTORO,
     +                              EMJSTAL,EMJSTOL,EMKSTAL,EMKSTOL)

            CALL P_RECV(PARRAY,NPARAY,IXPROP,ITGXRR)
            CALL EMIHLO(ECZ,PARRAY,EMISTARO,EMISTORO,
     +                              EMJSTAL,EMJSTOL,EMKSTAL,EMKSTOL)

            CALL P_RECV(PARRAY,NPARAY,IXPROP,ITGXRR)
            CALL EMIHLO(HCX,PARRAY,EMISTARO,EMISTORO,
     +                              EMJSTAL,EMJSTOL,EMKSTAL,EMKSTOL)

            CALL P_RECV(PARRAY,NPARAY,IXPROP,ITGXRR)
            CALL EMIHLO(HCY,PARRAY,EMISTARO,EMISTORO,
     +                              EMJSTAL,EMJSTOL,EMKSTAL,EMKSTOL)

            CALL P_RECV(PARRAY,NPARAY,IXPROP,ITGXRR)
            CALL EMIHLO(HCZ,PARRAY,EMISTARO,EMISTORO,
     +                              EMJSTAL,EMJSTOL,EMKSTAL,EMKSTOL)

          ENDIF

        ENDIF

C       -----------------------------------------------------------------------

        IF(PRGOXL)THEN

C         SEND TO THE LEFT

          NCOUNT = EMNHALO*EMNYNODE*EMNZNODE

          IF(EMPROCXL) THEN 

            CALL EMEHLO(ECX,PARRAY,EMISTALI,EMISTOLI,
     +                              EMJSTAL,EMJSTOL,EMKSTAL,EMKSTOL)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IXPROM,ITGXSL)

            CALL EMEHLO(ECY,PARRAY,EMISTALI,EMISTOLI,
     +                              EMJSTAL,EMJSTOL,EMKSTAL,EMKSTOL)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IXPROM,ITGXSL)

            CALL EMEHLO(ECZ,PARRAY,EMISTALI,EMISTOLI,
     +                              EMJSTAL,EMJSTOL,EMKSTAL,EMKSTOL)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IXPROM,ITGXSL)

            CALL EMEHLO(HCX,PARRAY,EMISTALI,EMISTOLI,
     +                              EMJSTAL,EMJSTOL,EMKSTAL,EMKSTOL)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IXPROM,ITGXSL)

            CALL EMEHLO(HCY,PARRAY,EMISTALI,EMISTOLI,
     +                              EMJSTAL,EMJSTOL,EMKSTAL,EMKSTOL)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IXPROM,ITGXSL)

            CALL EMEHLO(HCZ,PARRAY,EMISTALI,EMISTOLI,
     +                              EMJSTAL,EMJSTOL,EMKSTAL,EMKSTOL)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IXPROM,ITGXSL)

          END IF

        ENDIF

C       -----------------------------------------------------------------------

      ELSE

C       EVEN-NUMBERED PROCESSOR - SR RL SL RR
C       -----------------------------------------------------------------------

        IF(PRGOXR)THEN

C         SEND TO THE RIGHT

          NCOUNT = EMNHALO*EMNYNODE*EMNZNODE

          IF(EMPROCXR) THEN 

            CALL EMEHLO(ECX,PARRAY,EMISTARI,EMISTORI,
     +                              EMJSTAL,EMJSTOL,EMKSTAL,EMKSTOL)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IXPROP,ITGXSR)

            CALL EMEHLO(ECY,PARRAY,EMISTARI,EMISTORI,
     +                              EMJSTAL,EMJSTOL,EMKSTAL,EMKSTOL)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IXPROP,ITGXSR)

            CALL EMEHLO(ECZ,PARRAY,EMISTARI,EMISTORI,
     +                              EMJSTAL,EMJSTOL,EMKSTAL,EMKSTOL)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IXPROP,ITGXSR)

            CALL EMEHLO(HCX,PARRAY,EMISTARI,EMISTORI,
     +                              EMJSTAL,EMJSTOL,EMKSTAL,EMKSTOL)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IXPROP,ITGXSR)

            CALL EMEHLO(HCY,PARRAY,EMISTARI,EMISTORI,
     +                              EMJSTAL,EMJSTOL,EMKSTAL,EMKSTOL)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IXPROP,ITGXSR)

            CALL EMEHLO(HCZ,PARRAY,EMISTARI,EMISTORI,
     +                              EMJSTAL,EMJSTOL,EMKSTAL,EMKSTOL)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IXPROP,ITGXSR)

          ENDIF

        ENDIF

C       -----------------------------------------------------------------------

        IF(PRGOXL)THEN

C         RECEIVE FROM THE LEFT

          IF(EMPROCXL) THEN 

            CALL P_RECV(PARRAY,NPARAY,IXPROM,ITGXRL)
            CALL EMIHLO(ECX,PARRAY,EMISTALO,EMISTOLO,
     +                              EMJSTAL,EMJSTOL,EMKSTAL,EMKSTOL)

            CALL P_RECV(PARRAY,NPARAY,IXPROM,ITGXRL)
            CALL EMIHLO(ECY,PARRAY,EMISTALO,EMISTOLO,
     +                              EMJSTAL,EMJSTOL,EMKSTAL,EMKSTOL)

            CALL P_RECV(PARRAY,NPARAY,IXPROM,ITGXRL)
            CALL EMIHLO(ECZ,PARRAY,EMISTALO,EMISTOLO,
     +                              EMJSTAL,EMJSTOL,EMKSTAL,EMKSTOL)

            CALL P_RECV(PARRAY,NPARAY,IXPROM,ITGXRL)
            CALL EMIHLO(HCX,PARRAY,EMISTALO,EMISTOLO,
     +                              EMJSTAL,EMJSTOL,EMKSTAL,EMKSTOL)

            CALL P_RECV(PARRAY,NPARAY,IXPROM,ITGXRL)
            CALL EMIHLO(HCY,PARRAY,EMISTALO,EMISTOLO,
     +                              EMJSTAL,EMJSTOL,EMKSTAL,EMKSTOL)

            CALL P_RECV(PARRAY,NPARAY,IXPROM,ITGXRL)
            CALL EMIHLO(HCZ,PARRAY,EMISTALO,EMISTOLO,
     +                              EMJSTAL,EMJSTOL,EMKSTAL,EMKSTOL)

          ENDIF

C         ---------------------------------------------------------------------

C         SEND TO THE LEFT

          NCOUNT = EMNHALO*EMNYNODE*EMNZNODE

          IF(EMPROCXL) THEN

            CALL EMEHLO(ECX,PARRAY,EMISTALI,EMISTOLI,
     +                              EMJSTAL,EMJSTOL,EMKSTAL,EMKSTOL)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IXPROM,ITGXSL)

            CALL EMEHLO(ECY,PARRAY,EMISTALI,EMISTOLI,
     +                              EMJSTAL,EMJSTOL,EMKSTAL,EMKSTOL)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IXPROM,ITGXSL)

            CALL EMEHLO(ECZ,PARRAY,EMISTALI,EMISTOLI,
     +                              EMJSTAL,EMJSTOL,EMKSTAL,EMKSTOL)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IXPROM,ITGXSL)

            CALL EMEHLO(HCX,PARRAY,EMISTALI,EMISTOLI,
     +                              EMJSTAL,EMJSTOL,EMKSTAL,EMKSTOL)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IXPROM,ITGXSL)

            CALL EMEHLO(HCY,PARRAY,EMISTALI,EMISTOLI,
     +                              EMJSTAL,EMJSTOL,EMKSTAL,EMKSTOL)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IXPROM,ITGXSL)

            CALL EMEHLO(HCZ,PARRAY,EMISTALI,EMISTOLI,
     +                              EMJSTAL,EMJSTOL,EMKSTAL,EMKSTOL)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IXPROM,ITGXSL)

          ENDIF

        ENDIF

C       -----------------------------------------------------------------------

        IF(PRGOXR)THEN

C         RECEIVE FROM THE RIGHT

          IF(EMPROCXR) THEN

            CALL P_RECV(PARRAY,NPARAY,IXPROP,ITGXRR)
            CALL EMIHLO(ECX,PARRAY,EMISTARO,EMISTORO,
     +                              EMJSTAL,EMJSTOL,EMKSTAL,EMKSTOL)

            CALL P_RECV(PARRAY,NPARAY,IXPROP,ITGXRR)
            CALL EMIHLO(ECY,PARRAY,EMISTARO,EMISTORO,
     +                              EMJSTAL,EMJSTOL,EMKSTAL,EMKSTOL)

            CALL P_RECV(PARRAY,NPARAY,IXPROP,ITGXRR)
            CALL EMIHLO(ECZ,PARRAY,EMISTARO,EMISTORO,
     +                              EMJSTAL,EMJSTOL,EMKSTAL,EMKSTOL)

            CALL P_RECV(PARRAY,NPARAY,IXPROP,ITGXRR)
            CALL EMIHLO(HCX,PARRAY,EMISTARO,EMISTORO,
     +                              EMJSTAL,EMJSTOL,EMKSTAL,EMKSTOL)

            CALL P_RECV(PARRAY,NPARAY,IXPROP,ITGXRR)
            CALL EMIHLO(HCY,PARRAY,EMISTARO,EMISTORO,
     +                              EMJSTAL,EMJSTOL,EMKSTAL,EMKSTOL)

            CALL P_RECV(PARRAY,NPARAY,IXPROP,ITGXRR)
            CALL EMIHLO(HCZ,PARRAY,EMISTARO,EMISTORO,
     +                              EMJSTAL,EMJSTOL,EMKSTAL,EMKSTOL)
          
          ENDIF

        ENDIF

      ENDIF

C     =========================================================================

C     Y-WISE PARALLEL TRANSFER
C     ------------------------
C     NOTE EXTENDED X-LIMITS FOR Y TRANSFERS ARE NOT USED HERE

      IF(PRODDY)THEN

C       ODD-NUMBERED PROCESSOR - RL SR RR SL
C       -----------------------------------------------------------------------

        IF(PRGOYL)THEN

C         RECEIVE FROM THE LEFT

          IF(EMPROCYL) THEN

            CALL P_RECV(PARRAY,NPARAY,IYPROM,ITGYRL)
            CALL EMIHLO(ECX,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTALO,EMJSTOLO,EMKSTAL,EMKSTOL)

            CALL P_RECV(PARRAY,NPARAY,IYPROM,ITGYRL)
            CALL EMIHLO(ECY,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTALO,EMJSTOLO,EMKSTAL,EMKSTOL)

            CALL P_RECV(PARRAY,NPARAY,IYPROM,ITGYRL)
            CALL EMIHLO(ECZ,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTALO,EMJSTOLO,EMKSTAL,EMKSTOL)

            CALL P_RECV(PARRAY,NPARAY,IYPROM,ITGYRL)
            CALL EMIHLO(HCX,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTALO,EMJSTOLO,EMKSTAL,EMKSTOL)

            CALL P_RECV(PARRAY,NPARAY,IYPROM,ITGYRL)
            CALL EMIHLO(HCY,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTALO,EMJSTOLO,EMKSTAL,EMKSTOL)

            CALL P_RECV(PARRAY,NPARAY,IYPROM,ITGYRL)
            CALL EMIHLO(HCZ,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTALO,EMJSTOLO,EMKSTAL,EMKSTOL)

          ENDIF

        ENDIF

C       -----------------------------------------------------------------------

        IF(PRGOYR)THEN

C         SEND TO THE RIGHT

          NCOUNT = EMNHALO*EMNXNODE*EMNZNODE

          IF(EMPROCYR) THEN

            CALL EMEHLO(ECX,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTARI,EMJSTORI,EMKSTAL,EMKSTOL)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IYPROP,ITGYSR)

            CALL EMEHLO(ECY,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTARI,EMJSTORI,EMKSTAL,EMKSTOL)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IYPROP,ITGYSR)

            CALL EMEHLO(ECZ,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTARI,EMJSTORI,EMKSTAL,EMKSTOL)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IYPROP,ITGYSR)

            CALL EMEHLO(HCX,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTARI,EMJSTORI,EMKSTAL,EMKSTOL)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IYPROP,ITGYSR)

            CALL EMEHLO(HCY,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTARI,EMJSTORI,EMKSTAL,EMKSTOL)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IYPROP,ITGYSR)

            CALL EMEHLO(HCZ,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTARI,EMJSTORI,EMKSTAL,EMKSTOL)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IYPROP,ITGYSR)

          ENDIF

C         ---------------------------------------------------------------------

C         RECEIVE FROM THE RIGHT

          IF(EMPROCYR) THEN

            CALL P_RECV(PARRAY,NPARAY,IYPROP,ITGYRR)
            CALL EMIHLO(ECX,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTARO,EMJSTORO,EMKSTAL,EMKSTOL)

            CALL P_RECV(PARRAY,NPARAY,IYPROP,ITGYRR)
            CALL EMIHLO(ECY,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTARO,EMJSTORO,EMKSTAL,EMKSTOL)

            CALL P_RECV(PARRAY,NPARAY,IYPROP,ITGYRR)
            CALL EMIHLO(ECZ,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTARO,EMJSTORO,EMKSTAL,EMKSTOL)

            CALL P_RECV(PARRAY,NPARAY,IYPROP,ITGYRR)
            CALL EMIHLO(HCX,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTARO,EMJSTORO,EMKSTAL,EMKSTOL)

            CALL P_RECV(PARRAY,NPARAY,IYPROP,ITGYRR)
            CALL EMIHLO(HCY,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTARO,EMJSTORO,EMKSTAL,EMKSTOL)

            CALL P_RECV(PARRAY,NPARAY,IYPROP,ITGYRR)
            CALL EMIHLO(HCZ,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTARO,EMJSTORO,EMKSTAL,EMKSTOL)

          ENDIF

        ENDIF

C       -----------------------------------------------------------------------

        IF(PRGOYL)THEN

C         SEND TO THE LEFT

          NCOUNT = EMNHALO*EMNXNODE*EMNZNODE

          IF(EMPROCYL) THEN

            CALL EMEHLO(ECX,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTALI,EMJSTOLI,EMKSTAL,EMKSTOL)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IYPROM,ITGYSL)

            CALL EMEHLO(ECY,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTALI,EMJSTOLI,EMKSTAL,EMKSTOL)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IYPROM,ITGYSL)

            CALL EMEHLO(ECZ,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTALI,EMJSTOLI,EMKSTAL,EMKSTOL)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IYPROM,ITGYSL)

            CALL EMEHLO(HCX,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTALI,EMJSTOLI,EMKSTAL,EMKSTOL)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IYPROM,ITGYSL)

            CALL EMEHLO(HCY,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTALI,EMJSTOLI,EMKSTAL,EMKSTOL)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IYPROM,ITGYSL)

            CALL EMEHLO(HCZ,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTALI,EMJSTOLI,EMKSTAL,EMKSTOL)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IYPROM,ITGYSL)

          ENDIF

        ENDIF

C       -----------------------------------------------------------------------

      ELSE

C       EVEN-NUMBERED PROCESSOR - SR RL SL RR
C       -----------------------------------------------------------------------

        IF(PRGOYR)THEN

C         SEND TO THE RIGHT

          NCOUNT = EMNHALO*EMNXNODE*EMNZNODE

          IF(EMPROCYR) THEN

            CALL EMEHLO(ECX,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTARI,EMJSTORI,EMKSTAL,EMKSTOL)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IYPROP,ITGYSR)

            CALL EMEHLO(ECY,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTARI,EMJSTORI,EMKSTAL,EMKSTOL)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IYPROP,ITGYSR)

            CALL EMEHLO(ECZ,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTARI,EMJSTORI,EMKSTAL,EMKSTOL)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IYPROP,ITGYSR)

            CALL EMEHLO(HCX,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTARI,EMJSTORI,EMKSTAL,EMKSTOL)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IYPROP,ITGYSR)

            CALL EMEHLO(HCY,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTARI,EMJSTORI,EMKSTAL,EMKSTOL)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IYPROP,ITGYSR)

            CALL EMEHLO(HCZ,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTARI,EMJSTORI,EMKSTAL,EMKSTOL)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IYPROP,ITGYSR)

          ENDIF

        ENDIF

C       -----------------------------------------------------------------------

        IF(PRGOYL)THEN

C         RECEIVE FROM THE LEFT

          IF(EMPROCYL) THEN

            CALL P_RECV(PARRAY,NPARAY,IYPROM,ITGYRL)
            CALL EMIHLO(ECX,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTALO,EMJSTOLO,EMKSTAL,EMKSTOL)

            CALL P_RECV(PARRAY,NPARAY,IYPROM,ITGYRL)
            CALL EMIHLO(ECY,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTALO,EMJSTOLO,EMKSTAL,EMKSTOL)

            CALL P_RECV(PARRAY,NPARAY,IYPROM,ITGYRL)
            CALL EMIHLO(ECZ,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTALO,EMJSTOLO,EMKSTAL,EMKSTOL)

            CALL P_RECV(PARRAY,NPARAY,IYPROM,ITGYRL)
            CALL EMIHLO(HCX,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTALO,EMJSTOLO,EMKSTAL,EMKSTOL)

            CALL P_RECV(PARRAY,NPARAY,IYPROM,ITGYRL)
            CALL EMIHLO(HCY,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTALO,EMJSTOLO,EMKSTAL,EMKSTOL)

            CALL P_RECV(PARRAY,NPARAY,IYPROM,ITGYRL)
            CALL EMIHLO(HCZ,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTALO,EMJSTOLO,EMKSTAL,EMKSTOL)

          ENDIF 

C         ---------------------------------------------------------------------

C         SEND TO THE LEFT

          NCOUNT = EMNHALO*EMNXNODE*EMNZNODE

          IF(EMPROCYL) THEN

            CALL EMEHLO(ECX,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTALI,EMJSTOLI,EMKSTAL,EMKSTOL)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IYPROM,ITGYSL)

            CALL EMEHLO(ECY,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTALI,EMJSTOLI,EMKSTAL,EMKSTOL)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IYPROM,ITGYSL)

            CALL EMEHLO(ECZ,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTALI,EMJSTOLI,EMKSTAL,EMKSTOL)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IYPROM,ITGYSL)

            CALL EMEHLO(HCX,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTALI,EMJSTOLI,EMKSTAL,EMKSTOL)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IYPROM,ITGYSL)

            CALL EMEHLO(HCY,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTALI,EMJSTOLI,EMKSTAL,EMKSTOL)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IYPROM,ITGYSL)

             CALL EMEHLO(HCZ,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTALI,EMJSTOLI,EMKSTAL,EMKSTOL)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IYPROM,ITGYSL)

          ENDIF

        ENDIF

C       -----------------------------------------------------------------------

        IF(PRGOYR)THEN

C         RECEIVE FROM THE RIGHT

          IF(EMPROCYR) THEN

            CALL P_RECV(PARRAY,NPARAY,IYPROP,ITGYRR)
            CALL EMIHLO(ECX,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTARO,EMJSTORO,EMKSTAL,EMKSTOL)

            CALL P_RECV(PARRAY,NPARAY,IYPROP,ITGYRR)
            CALL EMIHLO(ECY,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTARO,EMJSTORO,EMKSTAL,EMKSTOL)

            CALL P_RECV(PARRAY,NPARAY,IYPROP,ITGYRR)
            CALL EMIHLO(ECZ,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTARO,EMJSTORO,EMKSTAL,EMKSTOL)

            CALL P_RECV(PARRAY,NPARAY,IYPROP,ITGYRR)
            CALL EMIHLO(HCX,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTARO,EMJSTORO,EMKSTAL,EMKSTOL)

            CALL P_RECV(PARRAY,NPARAY,IYPROP,ITGYRR)
            CALL EMIHLO(HCY,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTARO,EMJSTORO,EMKSTAL,EMKSTOL)

            CALL P_RECV(PARRAY,NPARAY,IYPROP,ITGYRR)
            CALL EMIHLO(HCZ,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTARO,EMJSTORO,EMKSTAL,EMKSTOL)

          ENDIF

        ENDIF

      ENDIF

C     =========================================================================

C     Z-WISE PARALLEL TRANSFER
C     ------------------------
C     NOTE EXTENDED X- AND Y-LIMITS FOR Y AND Z TRANSFERS ARE NOT USED HERE

      IF(PRODDZ)THEN

C       ODD-NUMBERED PROCESSOR - RL SR RR SL
C       -----------------------------------------------------------------------

        IF(PRGOZL)THEN

C         RECEIVE FROM THE LEFT

          IF(EMPROCZL) THEN

            CALL P_RECV(PARRAY,NPARAY,IZPROM,ITGZRL)
            CALL EMIHLO(ECX,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTAL,EMJSTOL,EMKSTALO,EMKSTOLO)

            CALL P_RECV(PARRAY,NPARAY,IZPROM,ITGZRL)
            CALL EMIHLO(ECY,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTAL,EMJSTOL,EMKSTALO,EMKSTOLO)

            CALL P_RECV(PARRAY,NPARAY,IZPROM,ITGZRL)
            CALL EMIHLO(ECZ,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTAL,EMJSTOL,EMKSTALO,EMKSTOLO)

            CALL P_RECV(PARRAY,NPARAY,IZPROM,ITGZRL)
            CALL EMIHLO(HCX,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTAL,EMJSTOL,EMKSTALO,EMKSTOLO)

            CALL P_RECV(PARRAY,NPARAY,IZPROM,ITGZRL)
            CALL EMIHLO(HCY,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTAL,EMJSTOL,EMKSTALO,EMKSTOLO)

            CALL P_RECV(PARRAY,NPARAY,IZPROM,ITGZRL)
            CALL EMIHLO(HCZ,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTAL,EMJSTOL,EMKSTALO,EMKSTOLO)

          ENDIF

        ENDIF

C       -----------------------------------------------------------------------

        IF(PRGOZR)THEN

C         SEND TO THE RIGHT

          NCOUNT = EMNHALO*EMNXNODE*EMNYNODE

          IF(EMPROCZR) THEN

            CALL EMEHLO(ECX,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTAL,EMJSTOL,EMKSTARI,EMKSTORI)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IZPROP,ITGZSR)

            CALL EMEHLO(ECY,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTAL,EMJSTOL,EMKSTARI,EMKSTORI)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IZPROP,ITGZSR)

            CALL EMEHLO(ECZ,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTAL,EMJSTOL,EMKSTARI,EMKSTORI)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IZPROP,ITGZSR)

            CALL EMEHLO(HCX,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTAL,EMJSTOL,EMKSTARI,EMKSTORI)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IZPROP,ITGZSR)

            CALL EMEHLO(HCY,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTAL,EMJSTOL,EMKSTARI,EMKSTORI)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IZPROP,ITGZSR)

            CALL EMEHLO(HCZ,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTAL,EMJSTOL,EMKSTARI,EMKSTORI)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IZPROP,ITGZSR)

          ENDIF

C         ---------------------------------------------------------------------

C         RECEIVE FROM THE RIGHT

          IF(EMPROCZR) THEN

            CALL P_RECV(PARRAY,NPARAY,IZPROP,ITGZRR)
            CALL EMIHLO(ECX,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTAL,EMJSTOL,EMKSTARO,EMKSTORO)

            CALL P_RECV(PARRAY,NPARAY,IZPROP,ITGZRR)
            CALL EMIHLO(ECY,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTAL,EMJSTOL,EMKSTARO,EMKSTORO)

            CALL P_RECV(PARRAY,NPARAY,IZPROP,ITGZRR)
            CALL EMIHLO(ECZ,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTAL,EMJSTOL,EMKSTARO,EMKSTORO)

            CALL P_RECV(PARRAY,NPARAY,IZPROP,ITGZRR)
            CALL EMIHLO(HCX,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTAL,EMJSTOL,EMKSTARO,EMKSTORO)

            CALL P_RECV(PARRAY,NPARAY,IZPROP,ITGZRR)
            CALL EMIHLO(HCY,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTAL,EMJSTOL,EMKSTARO,EMKSTORO)

            CALL P_RECV(PARRAY,NPARAY,IZPROP,ITGZRR)
            CALL EMIHLO(HCZ,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTAL,EMJSTOL,EMKSTARO,EMKSTORO)

          ENDIF

        ENDIF

C       -----------------------------------------------------------------------

        IF(PRGOZL)THEN

C         SEND TO THE LEFT

          NCOUNT = EMNHALO*EMNXNODE*EMNYNODE

          IF(EMPROCZL) THEN

            CALL EMEHLO(ECX,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTAL,EMJSTOL,EMKSTALI,EMKSTOLI)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IZPROM,ITGZSL)

            CALL EMEHLO(ECY,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTAL,EMJSTOL,EMKSTALI,EMKSTOLI)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IZPROM,ITGZSL)

            CALL EMEHLO(ECZ,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTAL,EMJSTOL,EMKSTALI,EMKSTOLI)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IZPROM,ITGZSL)

            CALL EMEHLO(HCX,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTAL,EMJSTOL,EMKSTALI,EMKSTOLI)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IZPROM,ITGZSL)

            CALL EMEHLO(HCY,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTAL,EMJSTOL,EMKSTALI,EMKSTOLI)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IZPROM,ITGZSL)

            CALL EMEHLO(HCZ,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTAL,EMJSTOL,EMKSTALI,EMKSTOLI)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IZPROM,ITGZSL)

          ENDIF

        ENDIF

C       -----------------------------------------------------------------------

      ELSE

C       EVEN-NUMBERED PROCESSOR - SR RL SL RR
C       -----------------------------------------------------------------------

        IF(PRGOZR)THEN

C         SEND TO THE RIGHT

          NCOUNT = EMNHALO*EMNXNODE*EMNYNODE

          IF(EMPROCZR) THEN

            CALL EMEHLO(ECX,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTAL,EMJSTOL,EMKSTARI,EMKSTORI)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IZPROP,ITGZSR)

            CALL EMEHLO(ECY,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTAL,EMJSTOL,EMKSTARI,EMKSTORI)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IZPROP,ITGZSR)

            CALL EMEHLO(ECZ,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTAL,EMJSTOL,EMKSTARI,EMKSTORI)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IZPROP,ITGZSR)

            CALL EMEHLO(HCX,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTAL,EMJSTOL,EMKSTARI,EMKSTORI)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IZPROP,ITGZSR)

            CALL EMEHLO(HCY,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTAL,EMJSTOL,EMKSTARI,EMKSTORI)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IZPROP,ITGZSR)

            CALL EMEHLO(HCZ,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTAL,EMJSTOL,EMKSTARI,EMKSTORI)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IZPROP,ITGZSR)

          ENDIF

        ENDIF

C       -----------------------------------------------------------------------

        IF(PRGOZL)THEN

C         RECEIVE FROM THE LEFT

          IF(EMPROCZL) THEN

            CALL P_RECV(PARRAY,NPARAY,IZPROM,ITGZRL)
            CALL EMIHLO(ECX,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTAL,EMJSTOL,EMKSTALO,EMKSTOLO)

            CALL P_RECV(PARRAY,NPARAY,IZPROM,ITGZRL)
            CALL EMIHLO(ECY,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTAL,EMJSTOL,EMKSTALO,EMKSTOLO)

            CALL P_RECV(PARRAY,NPARAY,IZPROM,ITGZRL)
            CALL EMIHLO(ECZ,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTAL,EMJSTOL,EMKSTALO,EMKSTOLO)

            CALL P_RECV(PARRAY,NPARAY,IZPROM,ITGZRL)
            CALL EMIHLO(HCX,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTAL,EMJSTOL,EMKSTALO,EMKSTOLO)

            CALL P_RECV(PARRAY,NPARAY,IZPROM,ITGZRL)
            CALL EMIHLO(HCY,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTAL,EMJSTOL,EMKSTALO,EMKSTOLO)

            CALL P_RECV(PARRAY,NPARAY,IZPROM,ITGZRL)
            CALL EMIHLO(HCZ,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTAL,EMJSTOL,EMKSTALO,EMKSTOLO)

          ENDIF

C         ---------------------------------------------------------------------

C         SEND TO THE LEFT

          NCOUNT = EMNHALO*EMNXNODE*EMNYNODE

          IF(EMPROCZL) THEN

            CALL EMEHLO(ECX,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTAL,EMJSTOL,EMKSTALI,EMKSTOLI)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IZPROM,ITGZSL)

            CALL EMEHLO(ECY,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTAL,EMJSTOL,EMKSTALI,EMKSTOLI)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IZPROM,ITGZSL)

            CALL EMEHLO(ECZ,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTAL,EMJSTOL,EMKSTALI,EMKSTOLI)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IZPROM,ITGZSL)

            CALL EMEHLO(HCX,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTAL,EMJSTOL,EMKSTALI,EMKSTOLI)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IZPROM,ITGZSL)

            CALL EMEHLO(HCY,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTAL,EMJSTOL,EMKSTALI,EMKSTOLI)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IZPROM,ITGZSL)

            CALL EMEHLO(HCZ,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTAL,EMJSTOL,EMKSTALI,EMKSTOLI)
            CALL P_SEND(PARRAY,NPARAY,NCOUNT,IZPROM,ITGZSL)

          ENDIF

        ENDIF

C       -----------------------------------------------------------------------

        IF(PRGOZR)THEN

C         RECEIVE FROM THE RIGHT

          IF(EMPROCZR) THEN

            CALL P_RECV(PARRAY,NPARAY,IZPROP,ITGZRR)
            CALL EMIHLO(ECX,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTAL,EMJSTOL,EMKSTARO,EMKSTORO)

            CALL P_RECV(PARRAY,NPARAY,IZPROP,ITGZRR)
            CALL EMIHLO(ECY,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTAL,EMJSTOL,EMKSTARO,EMKSTORO)

            CALL P_RECV(PARRAY,NPARAY,IZPROP,ITGZRR)
            CALL EMIHLO(ECZ,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTAL,EMJSTOL,EMKSTARO,EMKSTORO)

            CALL P_RECV(PARRAY,NPARAY,IZPROP,ITGZRR)
            CALL EMIHLO(HCX,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTAL,EMJSTOL,EMKSTARO,EMKSTORO)

            CALL P_RECV(PARRAY,NPARAY,IZPROP,ITGZRR)
            CALL EMIHLO(HCY,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTAL,EMJSTOL,EMKSTARO,EMKSTORO)

            CALL P_RECV(PARRAY,NPARAY,IZPROP,ITGZRR)
            CALL EMIHLO(HCZ,PARRAY,EMISTAL,EMISTOL,
     +                              EMJSTAL,EMJSTOL,EMKSTARO,EMKSTORO)

          ENDIF

        ENDIF

      ENDIF

C     =========================================================================

C     NOTE: NOT IMPLEMENTED YET
CC     SPECIAL CASE OF PERIODIC TRANSFER ON SINGLE PROCESSOR
CC     -----------------------------------------------------
C
CC     X-DIRECTION
CC     ONLY NEED TO CHECK ONE END
C      IF(NENDXL.EQ.NPERI)THEN
C
C        CALL CXHALO(ECX,EMJSTAL,EMJSTOL,EMKSTAL,EMKSTOL)
C
C      ENDIF
C
CC     Y-DIRECTION
CC     ONLY NEED TO CHECK ONE END
CC     NOTE EXTENDED X-LIMITS FOR Y TRANSFERS
C      IF(NENDYL.EQ.NPERI)THEN
C
C        CALL CYHALO(ECX,EMISTAL,EMISTOL,EMKSTAL,EMKSTOL)
C
C      ENDIF
C
CC     Z-DIRECTION
CC     ONLY NEED TO CHECK ONE END
CC     NOTE EXTENDED X- AND Y-LIMITS FOR Z TRANSFERS
C      IF(NENDZL.EQ.NPERI)THEN
C
C        CALL CZHALO(ECX,EMISTAL,EMISTOL,EMJSTAL,EMJSTOL)
C
C      ENDIF

C     =========================================================================


      RETURN
      END
