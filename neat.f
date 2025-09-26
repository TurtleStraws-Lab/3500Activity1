C ********************************************************************
C ORGN: CSUB - CMPS 3500
C FILE: spaghetti.f
C NAME: Moises Gonzalez
C DATE: 09/10/2021
C ********************************************************************
      PROGRAM QUADSPAG
C     QUADRATIC SOLVER
          DOUBLE PRECISION A,B,C,D,RT,RE,IM,DISC


C     ASK FOR INPUT FROM USER
          WRITE(*,*) 'ENTER A, B, C:'
          READ(*,*) A,B,C


C     HANDLE SPECIAL CASE WHERE A = 0
          IF (A .EQ. 0.0D0) THEN
              IF (B .NE. 0.0D0) THEN
                  RT = -C / B
                  WRITE(*,*) 'LINEAR CASE (A=0): X = ', RT
              ELSE
                  IF (C .NE. 0.0D0) THEN
                      WRITE(*,*) 'NO SOLUTION (A=B=0, C<>0).'
                  ELSE
                      WRITE(*,*) 'INFINITELY MANY SOLUTIONS (A=B=C=0).'
                  ENDIF
              ENDIF
              STOP
          ENDIF


C     STANDARD QUADRATIC CASE
          DISC = B*B - 4.0D0*A*C

          IF (DISC .GT. 0.0D0) THEN
              D = DSQRT(DISC)
              RE = (-B + D) / (2.0D0*A)
              IM = (-B - D) / (2.0D0*A)
              WRITE(*,*) 'REAL ROOTS: X1 = ', RE, ' , X2 = ', IM
          ELSE IF (DISC .EQ. 0.0D0) THEN
              RT = -B / (2.0D0*A)
              WRITE(*,*) 'REPEATED REAL ROOT: X = ', RT
          ELSE
              D = -DISC
              RE = -B / (2.0D0*A)
              IM = DSQRT(D) / (2.0D0*A)
              WRITE(*,*) 'COMPLEX ROOTS: X = ', RE, ' +/- I*', IM
          ENDIF

          STOP
C       END OF PROGRAM          
        END

