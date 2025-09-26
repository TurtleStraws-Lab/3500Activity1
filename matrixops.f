C********************************************************************
C ORGN: CSUB - CMPS 3500
C FILE: matrixops.f
C DATE: 9/24/2025
C NAME: Moises Gonzalez
C ASGT: Activity 2
C********************************************************************
C This program implements matrix operations:
C    - Addition and subtraction
C    - Multiplication, dotproduct
C    - scalar times x
C ********************************************************************
C     Define variables as arrays of 2 and 1 dimensions
      REAL matrix1(6,5), matrix2(5,6), matrix3(5,5) 
      REAL mat_prod1(6,6), prod2(5,5), mat_prod3(5,5), mat_prod4(6,5)  
      REAL vector1(5),mat_prod2(6), mat_prod5(5,6)
C     New Variables 
      REAL transp1(6,5), transp2(6,6), transp3(6,6), pwm12(5,5)
      REAL pwm13(5,5), pwm14(5,5), pwm15(5,5), pwm110(5,5), pwm210(5,5)
      INTEGER SIZE1, SIZE2, SIZE3, I, SIZE4
      REAL, ALLOCATABLE :: mtemp1(:), mtemp2(:), mtemp3(:), mtemp4(:)

C     ****************************************
C     Reading matrix1.in
C     ****************************************
      OPEN(1,FILE='matrix1.in',ERR=2002)
      SIZE1=0 
C     Getting size of matrix in file
  10  READ(1,*,END=20) 
      SIZE1 = SIZE1 + 1
      GO TO 10

C     if empty exit file
  20  CONTINUE
      IF(SIZE1.EQ.0) GO TO 2002

C     Reposition array to beginning
      REWIND(1)

C     Allocating size of new matrix
      ALLOCATE (mtemp1(1:SIZE1))

C   Set values of A and B
      DO 30 I=1,SIZE1
      READ(1,*) mtemp1(I)
  30  CONTINUE

C     Reshape function from a 1D to 2D array         
      matrix1 = RESHAPE(mtemp1,(/6, 5/))

C     ****************************************
C     Reading matrix2.in
C     ****************************************
      OPEN(2,FILE='matrix2.in',ERR=2002)
      SIZE2=0 

C     Getting size of matrix in file
  40  READ(2,*,END=50) 
      SIZE2 = SIZE2 + 1
      GO TO 40

C     if empty exit file
  50  CONTINUE
      IF(SIZE2.EQ.0) GO TO 2002

C     Reposition array to beginning
      REWIND(2)

C     Allocating size of new matrix
      ALLOCATE (mtemp2(1:SIZE2))

C   Set values of A and B
      DO 60 I=1,SIZE2
      READ(2,*) mtemp2(I)
  60  CONTINUE

C     Reshape function from a 1D to 2D array         
      matrix2 = RESHAPE(mtemp2,(/5, 6/))

C     ****************************************
C     Reading matrix3.in
C     ****************************************
      OPEN(4,FILE='matrix3.in',ERR=2002)
      SIZE4=0 

C     Getting size of matrix in file
  100  READ(4,*,END=110) 
      SIZE4 = SIZE4 + 1
      GO TO 100

C     if empty exit file
  110  CONTINUE
      IF(SIZE4.EQ.0) GO TO 2002

C     Reposition array to beginning
      REWIND(4)

C     Allocating size of new matrix
      ALLOCATE (mtemp4(1:SIZE4))

C   Set values of A and B
      DO 120 I=1,SIZE4
      READ(4,*) mtemp4(I)
  120  CONTINUE
      
      matrix3 = RESHAPE(mtemp4,(/5, 5/))

C     ****************************************
C     Reading vector1.in
C     ****************************************
      OPEN(3,FILE='vector1.in',ERR=2002)
      SIZE3=0 

C     Getting size of matrix in file
  70  READ(3,*,END=80) 
      SIZE3 = SIZE3 + 1
      GO TO 70

C     if empty exit file
  80  CONTINUE
      IF(SIZE3.EQ.0) GO TO 2002

C     Reposition array to beginning
      REWIND(3)

C     Allocating size of new matrix
      ALLOCATE (mtemp3(1:SIZE3))

C   Set values of A and B
      DO 90 I=1,SIZE3
      READ(3,*) mtemp3(I)
  90  CONTINUE

      vector1 = mtemp3

C     ****************************************
C     Performing Operations
C     Added More Matrices Multiplications
C     ****************************************

      mat_prod1 = matmul(matrix1, matrix2)
      mat_prod2 = matmul(matrix1, vector1)
      prod2 = matmul(matrix2, matrix1)
      mat_prod3 = matmul(matrix3, prod2)
      mat_prod4 = matmul(matrix1, matrix3) + matrix1
C     ***************************************
C     Tranpose and Power Operations
C     ***************************************
      transp1 = transpose(transpose(matrix1))
      transp2 = transpose(matmul(matrix1, matrix2))
      transp3 = matmul(transpose(matrix2), transpose(matrix1))

C     Powers
      pwm12 = matmul(matrix3, matrix3)
      pwm13 = matmul(pwm12, matrix3)
      pwm14 = matmul(pwm13, matrix3)
      pwm15 = matmul(pwm14, matrix3)

      pwm15 = matrix3
      pwm210 = matrix3
      
C     Powers using loops
      do i = 2, 10
        pwm15 = matmul(pwm15, matrix3)
      end do
      
      do i = 2, 20
        pwm210 = matmul(pwm210, matrix3)
      end do      
C     *****************************************
C     Writing Outputs
C     Added Print statements for all operations
C     *****************************************

C     Printing outputs
      print *
      write(*,*) 'Program to show some matrix and vector operations'
      write(*,*) '*************************************************'
      print *

      write(*,*) ' matrix1 = '
      write( *, 2000) ((matrix1(i,j),j=1,4),i=1,4)
      print *

      write(*,*) ' matrix2 = '
      write( *, 2000)  ((matrix2(i,j),j=1,4),i=1,4)
      print *
      
      write(*,*) ' matrix3 = '
      write(*,2000) ((matrix3(i,j), j=1,5), i=1,5)
      print *

      write(*,*) ' vector1 = '
      write( *, 2001) vector1
      print *

      write(*,*) ' mat_prod2 = matrix1 * vector1 '
      write(*,2001) mat_prod2
      print *

      write(*,*) ' mat_prod1 = matrix1 * matrix2 '
      write(*,2000) ((mat_prod1(i,j), j=1,6), i=1,6)
      print *

      write(*,*) ' prod2 = matrix2 * matrix1 '
      write(*,2000) ((prod2(i,j), j=1,5), i=1,5)
      print *

      write(*,*) ' mat_prod3 = matrix3 * prod2 '
      write(*,2000) ((mat_prod3(i,j), j=1,5), i=1,5)
      print *

      write(*,*) ' mat_prod4 = matrix1 * matrix3 + matrix1 '
      write(*,2000) ((mat_prod4(i,j), j=1,5), i=1,6)
      print *

      write(*,*) ' mat_prod5 = matrix3 * matrix2 + matrix2 is an error'
      print *

      write(*,*) ' transp1 = transpose(transpose(m1)) '
      write(*,2000) ((transp1(i,j), j=1,5), i=1,6)
      print *

      write(*,*) ' transp2 = transpose(m1 * m2) '
      write(*,2000) ((transp2(i,j), j=1,6), i=1,6)
      print *

      write(*,*) ' transp3 = transpose(m2) * transpose(m1) '
      write(*,2000) ((transp3(i,j), j=1,5), i=1,6)
      print *

      write(*,*) ' pwm12 = power(m3,2) '
      write(*,2003) ((pwm12(i,j), j=1,5), i=1,5)
      print *

      write(*,*) ' pwm13 = power(m3,3) '
      write(*,2003) ((pwm13(i,j), j=1,5), i=1,5)
      print *

      write(*,*) ' pwm14 = power(m3,4) '
      write(*,2003) ((pwm14(i,j), j=1,5), i=1,5)
      print *

      write(*,*) ' pwm15 = power(m3,5) '
      write(*,2003) ((pwm15(i,j), j=1,5), i=1,5)
      print *

      write(*,*) ' pwm15 = power(m3,10) '
      write(*,2003) ((pwm15(i,j), j=1,5), i=1,5)
      print *

      write(*,*) ' pwm110 = power(m3,15) '
      write(*,2003) ((pwm110(i,j), j=1,5), i=1,5)
      print *

      write(*,*) ' pwm210 = power(m3,20) '
      write(*,2003) ((pwm210(i,j), j=1,5), i=1,5)
      print *

C     Format output arrays
C     Format output for 4x4 array
 2000 format(4x,6F10.1)

C     Format for Scientific Notation
 2003 format(4x,6ES10.1)

C    Format output for 4x1 array
 2001 format ((5x,f8.1))
      stop

C     Erroring out of the file cannot be open or empty
 2002 PRINT *,' Empty or missing input file: array3a.in'
      STOP

      
      END
