c     Matrix Multiplication by Hunter Dennison
      DIMENSION IA(1000,1000)
      DIMENSION IB(1000,1000)
      DIMENSION IC(1000,1000)
      INTEGER ICOLA
      INTEGER IROWA
      INTEGER ICOLB
      INTEGER IROWB

c     Enter Info for matrix A
1     WRITE(*,10)
10    FORMAT('Number of columns for A: ', I4)
      READ(*,20) ICOLA
20    FORMAT(I4)
 
      WRITE(*,30)
30    FORMAT('Number of rows for A: ', I4)
      READ(*,40) IROWA
40    FORMAT(I4)

      WRITE(*,70)
70    FORMAT('Enter Numbers for A: ', I4)

      DO 200 II=1,IROWA
      DO 100 JI=1,ICOLA
      READ(*, 50) IA(II,JI)
50    FORMAT(I4)
100   CONTINUE
200   CONTINUE


c     Enter Info for matrix B
      WRITE(*,11)
11    FORMAT('Number of columns for B: ', I4)
      READ(*,21) ICOLB
21    FORMAT(I4)
 
      WRITE(*,31)
31    FORMAT('Number of rows for B: ', I4)
      READ(*,41) IROWB
41    FORMAT(I4)

      WRITE(*,71)
71    FORMAT('Enter Numbers for B: ', I4)

      DO 201 IK=1,IROWB
      DO 101 IL=1,ICOLB
      READ(*, 51) IB(IK,IL)
51    FORMAT(I4)
101   CONTINUE
201   CONTINUE

      IF(ICOLA.NE.IROWB) GOTO 1

      DO 1000 I = 1,IROWA
      DO 1100 J = 1,ICOLB
      DO 1200 IK = 1,IROWB
      IC(I,J) = (IC(I,J)+IA(I,IK)*IB(IK,J))
1200  CONTINUE
1100  CONTINUE
1000  CONTINUE

      DO 206 IK=1,IROWA
      DO 106 IL=1,ICOLB
      WRITE(*, 56) IC(IK,IL)
56    FORMAT(I4)
106   CONTINUE
206   CONTINUE


      READ(*, 90) IC(1,1)
90    FORMAT(I4)
      END