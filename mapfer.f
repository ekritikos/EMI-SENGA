      SUBROUTINE MAPFER

C     *************************************************************************
C
C     MAPFER
C     ======
C
C     AUTHOR
C     ------
C     R.S.CANT  --  CAMBRIDGE UNIVERSITY ENGINEERING DEPARTMENT
C     E.M.KRITIKOS  --  IMPERIAL COLLEGE LONDON MECHANICAL ENGINEERING DEPARTMENT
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

        IF(EMPROCXL)THEN

C         RECEIVE FROM THE LEFT

          CALL P_RECV(PARRAY,NPARAY,IXPROM,ITGXRL)
          CALL EMIHLO(HCX,PARRAY,EMISTALO,EMISTOLO,
     +                            EMJSTAB,EMJSTOB,EMKSTAB,EMKSTOB)

          CALL P_RECV(PARRAY,NPARAY,IXPROM,ITGXRL)
          CALL EMIHLO(HCY,PARRAY,EMISTALO,EMISTOLO,
     +                            EMJSTAB,EMJSTOB,EMKSTAB,EMKSTOB)

          CALL P_RECV(PARRAY,NPARAY,IXPROM,ITGXRL)
          CALL EMIHLO(HCZ,PARRAY,EMISTALO,EMISTOLO,
     +                            EMJSTAB,EMJSTOB,EMKSTAB,EMKSTOB)

        ENDIF

C       -----------------------------------------------------------------------

        IF(EMPROCXR)THEN

C         SEND TO THE RIGHT

          NCOUNT = EMNHALO*EMNYNODE*EMNZNODE

          CALL EMEHLO(HCX,PARRAY,EMISTARI,EMISTORI,
     +                            EMJSTAB,EMJSTOB,EMKSTAB,EMKSTOB)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IXPROP,ITGXSR)

          CALL EMEHLO(HCY,PARRAY,EMISTARI,EMISTORI,
     +                            EMJSTAB,EMJSTOB,EMKSTAB,EMKSTOB)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IXPROP,ITGXSR)

          CALL EMEHLO(HCZ,PARRAY,EMISTARI,EMISTORI,
     +                            EMJSTAB,EMJSTOB,EMKSTAB,EMKSTOB)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IXPROP,ITGXSR)

C         ---------------------------------------------------------------------

C         RECEIVE FROM THE RIGHT

          CALL P_RECV(PARRAY,NPARAY,IXPROP,ITGXRR)
          CALL EMIHLO(HCX,PARRAY,EMISTARO,EMISTORO,
     +                            EMJSTAB,EMJSTOB,EMKSTAB,EMKSTOB)

          CALL P_RECV(PARRAY,NPARAY,IXPROP,ITGXRR)
          CALL EMIHLO(HCY,PARRAY,EMISTARO,EMISTORO,
     +                            EMJSTAB,EMJSTOB,EMKSTAB,EMKSTOB)

          CALL P_RECV(PARRAY,NPARAY,IXPROP,ITGXRR)
          CALL EMIHLO(HCZ,PARRAY,EMISTARO,EMISTORO,
     +                            EMJSTAB,EMJSTOB,EMKSTAB,EMKSTOB)

        ENDIF

C       -----------------------------------------------------------------------

        IF(EMPROCXL)THEN

C         SEND TO THE LEFT

          NCOUNT = EMNHALO*EMNYNODE*EMNZNODE

          CALL EMEHLO(HCX,PARRAY,EMISTALI,EMISTOLI,
     +                            EMJSTAB,EMJSTOB,EMKSTAB,EMKSTOB)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IXPROM,ITGXSL)

          CALL EMEHLO(HCY,PARRAY,EMISTALI,EMISTOLI,
     +                            EMJSTAB,EMJSTOB,EMKSTAB,EMKSTOB)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IXPROM,ITGXSL)

          CALL EMEHLO(HCZ,PARRAY,EMISTALI,EMISTOLI,
     +                            EMJSTAB,EMJSTOB,EMKSTAB,EMKSTOB)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IXPROM,ITGXSL)

        ENDIF

C       -----------------------------------------------------------------------

      ELSE

C       EVEN-NUMBERED PROCESSOR - SR RL SL RR
C       -----------------------------------------------------------------------

        IF(EMPROCXR)THEN

C         SEND TO THE RIGHT

          NCOUNT = EMNHALO*EMNYNODE*EMNZNODE

          CALL EMEHLO(HCX,PARRAY,EMISTARI,EMISTORI,
     +                            EMJSTAB,EMJSTOB,EMKSTAB,EMKSTOB)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IXPROP,ITGXSR)

          CALL EMEHLO(HCY,PARRAY,EMISTARI,EMISTORI,
     +                            EMJSTAB,EMJSTOB,EMKSTAB,EMKSTOB)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IXPROP,ITGXSR)

          CALL EMEHLO(HCZ,PARRAY,EMISTARI,EMISTORI,
     +                            EMJSTAB,EMJSTOB,EMKSTAB,EMKSTOB)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IXPROP,ITGXSR)

        ENDIF

C       -----------------------------------------------------------------------

        IF(EMPROCXL)THEN

C         RECEIVE FROM THE LEFT

          CALL P_RECV(PARRAY,NPARAY,IXPROM,ITGXRL)
          CALL EMIHLO(HCX,PARRAY,EMISTALO,EMISTOLO,
     +                            EMJSTAB,EMJSTOB,EMKSTAB,EMKSTOB)

          CALL P_RECV(PARRAY,NPARAY,IXPROM,ITGXRL)
          CALL EMIHLO(HCY,PARRAY,EMISTALO,EMISTOLO,
     +                            EMJSTAB,EMJSTOB,EMKSTAB,EMKSTOB)

          CALL P_RECV(PARRAY,NPARAY,IXPROM,ITGXRL)
          CALL EMIHLO(HCZ,PARRAY,EMISTALO,EMISTOLO,
     +                            EMJSTAB,EMJSTOB,EMKSTAB,EMKSTOB)

C         ---------------------------------------------------------------------

C         SEND TO THE LEFT

          NCOUNT = EMNHALO*EMNYNODE*EMNZNODE

          CALL EMEHLO(HCX,PARRAY,EMISTALI,EMISTOLI,
     +                            EMJSTAB,EMJSTOB,EMKSTAB,EMKSTOB)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IXPROM,ITGXSL)

          CALL EMEHLO(HCY,PARRAY,EMISTALI,EMISTOLI,
     +                            EMJSTAB,EMJSTOB,EMKSTAB,EMKSTOB)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IXPROM,ITGXSL)

          CALL EMEHLO(HCZ,PARRAY,EMISTALI,EMISTOLI,
     +                            EMJSTAB,EMJSTOB,EMKSTAB,EMKSTOB)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IXPROM,ITGXSL)

        ENDIF

C       -----------------------------------------------------------------------

        IF(EMPROCXR)THEN

C         RECEIVE FROM THE RIGHT

          CALL P_RECV(PARRAY,NPARAY,IXPROP,ITGXRR)
          CALL EMIHLO(HCX,PARRAY,EMISTARO,EMISTORO,
     +                            EMJSTAB,EMJSTOB,EMKSTAB,EMKSTOB)

          CALL P_RECV(PARRAY,NPARAY,IXPROP,ITGXRR)
          CALL EMIHLO(HCY,PARRAY,EMISTARO,EMISTORO,
     +                            EMJSTAB,EMJSTOB,EMKSTAB,EMKSTOB)

          CALL P_RECV(PARRAY,NPARAY,IXPROP,ITGXRR)
          CALL EMIHLO(HCZ,PARRAY,EMISTARO,EMISTORO,
     +                            EMJSTAB,EMJSTOB,EMKSTAB,EMKSTOB)

          ENDIF 

      ENDIF

C     =========================================================================

C     Y-WISE PARALLEL TRANSFER
C     ------------------------

      IF(PRODDY)THEN

C       ODD-NUMBERED PROCESSOR - RL SR RR SL
C       -----------------------------------------------------------------------

        IF(EMPROCYL)THEN

C         RECEIVE FROM THE LEFT

          CALL P_RECV(PARRAY,NPARAY,IYPROM,ITGYRL)
          CALL EMIHLO(HCX,PARRAY,EMISTAB,EMISTOB,
     +                            EMJSTALO,EMJSTOLO,EMKSTAB,EMKSTOB)

          CALL P_RECV(PARRAY,NPARAY,IYPROM,ITGYRL)
          CALL EMIHLO(HCY,PARRAY,EMISTAB,EMISTOB,
     +                            EMJSTALO,EMJSTOLO,EMKSTAB,EMKSTOB)

          CALL P_RECV(PARRAY,NPARAY,IYPROM,ITGYRL)
          CALL EMIHLO(HCZ,PARRAY,EMISTAB,EMISTOB,
     +                            EMJSTALO,EMJSTOLO,EMKSTAB,EMKSTOB)

        ENDIF

C       -----------------------------------------------------------------------

        IF(EMPROCYR)THEN

C         SEND TO THE RIGHT

          NCOUNT = EMNHALO*EMNXNODE*EMNZNODE

          CALL EMEHLO(HCX,PARRAY,EMISTAB,EMISTOB,
     +                            EMJSTARI,EMJSTORI,EMKSTAB,EMKSTOB)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IYPROP,ITGYSR)

          CALL EMEHLO(HCY,PARRAY,EMISTAB,EMISTOB,
     +                            EMJSTARI,EMJSTORI,EMKSTAB,EMKSTOB)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IYPROP,ITGYSR)

          CALL EMEHLO(HCZ,PARRAY,EMISTAB,EMISTOB,
     +                            EMJSTARI,EMJSTORI,EMKSTAB,EMKSTOB)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IYPROP,ITGYSR)

C         ---------------------------------------------------------------------

C         RECEIVE FROM THE RIGHT

          CALL P_RECV(PARRAY,NPARAY,IYPROP,ITGYRR)
          CALL EMIHLO(HCX,PARRAY,EMISTAB,EMISTOB,
     +                            EMJSTARO,EMJSTORO,EMKSTAB,EMKSTOB)

          CALL P_RECV(PARRAY,NPARAY,IYPROP,ITGYRR)
          CALL EMIHLO(HCY,PARRAY,EMISTAB,EMISTOB,
     +                            EMJSTARO,EMJSTORO,EMKSTAB,EMKSTOB)

          CALL P_RECV(PARRAY,NPARAY,IYPROP,ITGYRR)
          CALL EMIHLO(HCZ,PARRAY,EMISTAB,EMISTOB,
     +                            EMJSTARO,EMJSTORO,EMKSTAB,EMKSTOB)

        ENDIF

C       -----------------------------------------------------------------------

        IF(EMPROCYL)THEN

C         SEND TO THE LEFT

          NCOUNT = EMNHALO*EMNXNODE*EMNZNODE

          CALL EMEHLO(HCX,PARRAY,EMISTAB,EMISTOB,
     +                            EMJSTALI,EMJSTOLI,EMKSTAB,EMKSTOB)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IYPROM,ITGYSL)

          CALL EMEHLO(HCY,PARRAY,EMISTAB,EMISTOB,
     +                            EMJSTALI,EMJSTOLI,EMKSTAB,EMKSTOB)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IYPROM,ITGYSL)

          CALL EMEHLO(HCZ,PARRAY,EMISTAB,EMISTOB,
     +                            EMJSTALI,EMJSTOLI,EMKSTAB,EMKSTOB)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IYPROM,ITGYSL)

        ENDIF

C       -----------------------------------------------------------------------

      ELSE

C       EVEN-NUMBERED PROCESSOR - SR RL SL RR
C       -----------------------------------------------------------------------

        IF(EMPROCYR)THEN

C         SEND TO THE RIGHT

          NCOUNT = EMNHALO*EMNXNODE*EMNZNODE

          CALL EMEHLO(HCX,PARRAY,EMISTAB,EMISTOB,
     +                            EMJSTARI,EMJSTORI,EMKSTAB,EMKSTOB)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IYPROP,ITGYSR)

          CALL EMEHLO(HCY,PARRAY,EMISTAB,EMISTOB,
     +                            EMJSTARI,EMJSTORI,EMKSTAB,EMKSTOB)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IYPROP,ITGYSR)

          CALL EMEHLO(HCZ,PARRAY,EMISTAB,EMISTOB,
     +                            EMJSTARI,EMJSTORI,EMKSTAB,EMKSTOB)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IYPROP,ITGYSR)

        ENDIF

C       -----------------------------------------------------------------------

        IF(EMPROCYL)THEN

C         RECEIVE FROM THE LEFT

          CALL P_RECV(PARRAY,NPARAY,IYPROM,ITGYRL)
          CALL EMIHLO(HCX,PARRAY,EMISTAB,EMISTOB,
     +                            EMJSTALO,EMJSTOLO,EMKSTAB,EMKSTOB)

          CALL P_RECV(PARRAY,NPARAY,IYPROM,ITGYRL)
          CALL EMIHLO(HCY,PARRAY,EMISTAB,EMISTOB,
     +                            EMJSTALO,EMJSTOLO,EMKSTAB,EMKSTOB)

          CALL P_RECV(PARRAY,NPARAY,IYPROM,ITGYRL)
          CALL EMIHLO(HCZ,PARRAY,EMISTAB,EMISTOB,
     +                            EMJSTALO,EMJSTOLO,EMKSTAB,EMKSTOB)

C         ---------------------------------------------------------------------

C         SEND TO THE LEFT

          NCOUNT = EMNHALO*EMNXNODE*EMNZNODE

          CALL EMEHLO(HCX,PARRAY,EMISTAB,EMISTOB,
     +                            EMJSTALI,EMJSTOLI,EMKSTAB,EMKSTOB)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IYPROM,ITGYSL)

          CALL EMEHLO(HCY,PARRAY,EMISTAB,EMISTOB,
     +                            EMJSTALI,EMJSTOLI,EMKSTAB,EMKSTOB)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IYPROM,ITGYSL)

          CALL EMEHLO(HCZ,PARRAY,EMISTAB,EMISTOB,
     +                            EMJSTALI,EMJSTOLI,EMKSTAB,EMKSTOB)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IYPROM,ITGYSL)

        ENDIF

C       -----------------------------------------------------------------------

        IF(EMPROCYR)THEN

C         RECEIVE FROM THE RIGHT

          CALL P_RECV(PARRAY,NPARAY,IYPROP,ITGYRR)
          CALL EMIHLO(HCX,PARRAY,EMISTAB,EMISTOB,
     +                            EMJSTARO,EMJSTORO,EMKSTAB,EMKSTOB)

          CALL P_RECV(PARRAY,NPARAY,IYPROP,ITGYRR)
          CALL EMIHLO(HCY,PARRAY,EMISTAB,EMISTOB,
     +                            EMJSTARO,EMJSTORO,EMKSTAB,EMKSTOB)

          CALL P_RECV(PARRAY,NPARAY,IYPROP,ITGYRR)
          CALL EMIHLO(HCZ,PARRAY,EMISTAB,EMISTOB,
     +                            EMJSTARO,EMJSTORO,EMKSTAB,EMKSTOB)

        ENDIF

      ENDIF

C     =========================================================================

C     Z-WISE PARALLEL TRANSFER
C     ------------------------

      IF(PRODDZ)THEN

C       ODD-NUMBERED PROCESSOR - RL SR RR SL
C       -----------------------------------------------------------------------

        IF(EMPROCZL)THEN

C         RECEIVE FROM THE LEFT

          CALL P_RECV(PARRAY,NPARAY,IZPROM,ITGZRL)
          CALL EMIHLO(HCX,PARRAY,EMISTAB,EMISTOB,
     +                            EMJSTAB,EMJSTOB,EMKSTALO,EMKSTOLO)

          CALL P_RECV(PARRAY,NPARAY,IZPROM,ITGZRL)
          CALL EMIHLO(HCY,PARRAY,EMISTAB,EMISTOB,
     +                            EMJSTAB,EMJSTOB,EMKSTALO,EMKSTOLO)

          CALL P_RECV(PARRAY,NPARAY,IZPROM,ITGZRL)
          CALL EMIHLO(HCZ,PARRAY,EMISTAB,EMISTOB,
     +                            EMJSTAB,EMJSTOB,EMKSTALO,EMKSTOLO)

        ENDIF

C       -----------------------------------------------------------------------

        IF(EMPROCZR)THEN

C         SEND TO THE RIGHT

          NCOUNT = EMNHALO*EMNXNODE*EMNYNODE

          CALL EMEHLO(HCX,PARRAY,EMISTAB,EMISTOB,
     +                            EMJSTAB,EMJSTOB,EMKSTARI,EMKSTORI)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IZPROP,ITGZSR)

          CALL EMEHLO(HCY,PARRAY,EMISTAB,EMISTOB,
     +                            EMJSTAB,EMJSTOB,EMKSTARI,EMKSTORI)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IZPROP,ITGZSR)

          CALL EMEHLO(HCZ,PARRAY,EMISTAB,EMISTOB,
     +                            EMJSTAB,EMJSTOB,EMKSTARI,EMKSTORI)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IZPROP,ITGZSR)

C         ---------------------------------------------------------------------

C         RECEIVE FROM THE RIGHT

          CALL P_RECV(PARRAY,NPARAY,IZPROP,ITGZRR)
          CALL EMIHLO(HCX,PARRAY,EMISTAB,EMISTOB,
     +                            EMJSTAB,EMJSTOB,EMKSTARO,EMKSTORO)

          CALL P_RECV(PARRAY,NPARAY,IZPROP,ITGZRR)
          CALL EMIHLO(HCY,PARRAY,EMISTAB,EMISTOB,
     +                            EMJSTAB,EMJSTOB,EMKSTARO,EMKSTORO)

          CALL P_RECV(PARRAY,NPARAY,IZPROP,ITGZRR)
          CALL EMIHLO(HCZ,PARRAY,EMISTAB,EMISTOB,
     +                            EMJSTAB,EMJSTOB,EMKSTARO,EMKSTORO)

        ENDIF

C       -----------------------------------------------------------------------

        IF(EMPROCZL)THEN

C         SEND TO THE LEFT

          NCOUNT = EMNHALO*EMNXNODE*EMNYNODE

          CALL EMEHLO(HCX,PARRAY,EMISTAB,EMISTOB,
     +                            EMJSTAB,EMJSTOB,EMKSTALI,EMKSTOLI)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IZPROM,ITGZSL)

          CALL EMEHLO(HCY,PARRAY,EMISTAB,EMISTOB,
     +                            EMJSTAB,EMJSTOB,EMKSTALI,EMKSTOLI)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IZPROM,ITGZSL)

          CALL EMEHLO(HCZ,PARRAY,EMISTAB,EMISTOB,
     +                            EMJSTAB,EMJSTOB,EMKSTALI,EMKSTOLI)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IZPROM,ITGZSL)

        ENDIF

C       -----------------------------------------------------------------------

      ELSE

C       EVEN-NUMBERED PROCESSOR - SR RL SL RR
C       -----------------------------------------------------------------------

        IF(EMPROCZR)THEN

C         SEND TO THE RIGHT

          NCOUNT = EMNHALO*EMNXNODE*EMNYNODE

          CALL EMEHLO(HCX,PARRAY,EMISTAB,EMISTOB,
     +                            EMJSTAB,EMJSTOB,EMKSTARI,EMKSTORI)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IZPROP,ITGZSR)

          CALL EMEHLO(HCY,PARRAY,EMISTAB,EMISTOB,
     +                            EMJSTAB,EMJSTOB,EMKSTARI,EMKSTORI)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IZPROP,ITGZSR)

          CALL EMEHLO(HCZ,PARRAY,EMISTAB,EMISTOB,
     +                            EMJSTAB,EMJSTOB,EMKSTARI,EMKSTORI)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IZPROP,ITGZSR)

        ENDIF

C       -----------------------------------------------------------------------

        IF(EMPROCZL)THEN

C         RECEIVE FROM THE LEFT

          CALL P_RECV(PARRAY,NPARAY,IZPROM,ITGZRL)
          CALL EMIHLO(HCX,PARRAY,EMISTAB,EMISTOB,
     +                            EMJSTAB,EMJSTOB,EMKSTALO,EMKSTOLO)

          CALL P_RECV(PARRAY,NPARAY,IZPROM,ITGZRL)
          CALL EMIHLO(HCY,PARRAY,EMISTAB,EMISTOB,
     +                            EMJSTAB,EMJSTOB,EMKSTALO,EMKSTOLO)

          CALL P_RECV(PARRAY,NPARAY,IZPROM,ITGZRL)
          CALL EMIHLO(HCZ,PARRAY,EMISTAB,EMISTOB,
     +                            EMJSTAB,EMJSTOB,EMKSTALO,EMKSTOLO)

C         ---------------------------------------------------------------------

C         SEND TO THE LEFT

          NCOUNT = EMNHALO*EMNXNODE*EMNYNODE

          CALL EMEHLO(HCX,PARRAY,EMISTAB,EMISTOB,
     +                            EMJSTAB,EMJSTOB,EMKSTALI,EMKSTOLI)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IZPROM,ITGZSL)

          CALL EMEHLO(HCY,PARRAY,EMISTAB,EMISTOB,
     +                            EMJSTAB,EMJSTOB,EMKSTALI,EMKSTOLI)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IZPROM,ITGZSL)

          CALL EMEHLO(HCZ,PARRAY,EMISTAB,EMISTOB,
     +                            EMJSTAB,EMJSTOB,EMKSTALI,EMKSTOLI)
          CALL P_SEND(PARRAY,NPARAY,NCOUNT,IZPROM,ITGZSL)

        ENDIF

C       -----------------------------------------------------------------------

        IF(EMPROCZR)THEN

C         RECEIVE FROM THE RIGHT

          CALL P_RECV(PARRAY,NPARAY,IZPROP,ITGZRR)
          CALL EMIHLO(HCX,PARRAY,EMISTAB,EMISTOB,
     +                            EMJSTAB,EMJSTOB,EMKSTARO,EMKSTORO)

          CALL P_RECV(PARRAY,NPARAY,IZPROP,ITGZRR)
          CALL EMIHLO(HCY,PARRAY,EMISTAB,EMISTOB,
     +                            EMJSTAB,EMJSTOB,EMKSTARO,EMKSTORO)

          CALL P_RECV(PARRAY,NPARAY,IZPROP,ITGZRR)
          CALL EMIHLO(HCZ,PARRAY,EMISTAB,EMISTOB,
     +                            EMJSTAB,EMJSTOB,EMKSTARO,EMKSTORO)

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
C        CALL CXHALO(ECX,EMJSTAB,EMJSTOB,EMKSTAB,EMKSTOB)
C
C      ENDIF
C
CC     Y-DIRECTION
CC     ONLY NEED TO CHECK ONE END
CC     NOTE EXTENDED X-LIMITS FOR Y TRANSFERS
C      IF(NENDYL.EQ.NPERI)THEN
C
C        CALL CYHALO(ECX,EMISTAB,EMISTOB,EMKSTAB,EMKSTOB)
C
C      ENDIF
C
CC     Z-DIRECTION
CC     ONLY NEED TO CHECK ONE END
CC     NOTE EXTENDED X- AND Y-LIMITS FOR Z TRANSFERS
C      IF(NENDZL.EQ.NPERI)THEN
C
C        CALL CZHALO(ECX,EMISTAB,EMISTOB,EMJSTAB,EMJSTOB)
C
C      ENDIF

C     =========================================================================


      RETURN
      END
