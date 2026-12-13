CLS
DIM handone(5, 2)
DIM handtwo(5, 2)
q = 0
p = 0
DIM finalone AS INTEGER
DIM finaltwo AS INTEGER
finalone = 0
finaltwo = 0
DIM hone(5) AS INTEGER
DIM htwo(5) AS INTEGER
DIM firstcards(5) AS STRING
DIM secondcards(5) AS STRING

FOR W = 1 TO 5
 PRINT "Card #";
 PRINT W;
 PRINT "of hand #1";
 INPUT firstcards(W)
 IF firstcards(W) = "" THEN
 EXIT FOR
 ELSEIF firstcards(W) <> "" THEN
 p = p + 1
 END IF
 handone(W, 1) = VAL(LEFT$(firstcards(W), 2))
 IF LEFT$(firstcards(W), 1) = "J" THEN                 'ranks:
 handone(W, 1) = 11                                'if paint card
 ELSEIF LEFT$(firstcards(W), 1) = "Q" THEN             'converts them to #
 handone(W, 1) = 12
 ELSEIF LEFT$(firstcards(W), 1) = "K" THEN
 handone(W, 1) = 13
 ELSEIF LEFT$(firstcards(W), 1) = "A" THEN
 handone(W, 1) = 14
 END IF

 IF MID$(firstcards(W), 3, 2) = "c" THEN               'suits:
 handone(W, 2) = 1                                'converts them
 ELSEIF MID$(firstcards(W), 3, 2) = "d" THEN           'to
 handone(W, 2) = 2                                'numbers
 ELSEIF MID$(firstcards(W), 3, 2) = "h" THEN           'between
 handone(W, 2) = 3                                'one
 ELSEIF MID$(firstcards(W), 3, 2) = "s" THEN           'and four
 handone(W, 2) = 4                                '
 END IF
NEXT W
PRINT
FOR X = 1 TO 5
 PRINT "Card #";
 PRINT X;
 PRINT "of hand #2";
 INPUT secondcards(X)
 IF secondcards(X) = "" THEN
 EXIT FOR
 ELSEIF secondcards(X) <> "" THEN
 q = q + 1
 END IF
 handtwo(X, 1) = VAL(LEFT$(secondcards(X), 2))
 IF LEFT$(secondcards(X), 1) = "J" THEN                 'ranks for hand one:
 handtwo(X, 1) = 11                                     'if paint card
 ELSEIF LEFT$(secondcards(X), 1) = "Q" THEN             'converts them to #
 handtwo(X, 1) = 12
 ELSEIF LEFT$(secondcards(X), 1) = "K" THEN
 handtwo(X, 1) = 13
 ELSEIF LEFT$(secondcards(X), 1) = "A" THEN
 handtwo(X, 1) = 14
 END IF

 IF MID$(secondcards(X), 3, 2) = "c" THEN               'suits for hand one:
 handtwo(X, 2) = 1                                      'converts them
 ELSEIF MID$(secondcards(X), 3, 2) = "d" THEN           'to
 handtwo(X, 2) = 2                                      'numbers
 ELSEIF MID$(secondcards(X), 3, 2) = "h" THEN           'between
 handtwo(X, 2) = 3                                      'one
 ELSEIF MID$(secondcards(X), 3, 2) = "s" THEN           'and four
 handtwo(X, 2) = 4
 END IF
NEXT X
PRINT

DIM dc(20) AS STRING                                    'dead card variables
DIM deadcard(20, 2) AS INTEGER
DIM d AS INTEGER
DIM F AS INTEGER
F = 1

DO                                                      'dead card entry
 PRINT "Dead card #"; F;
 INPUT dc(F)
 IF dc(F) = "" THEN
 EXIT DO
 ELSEIF dc(F) <> "" THEN
 d = d + 1
 END IF
 deadcard(F, 1) = VAL(LEFT$(dc(F), 2))
 IF LEFT$(dc(F), 1) = "J" THEN
 deadcard(F, 1) = 11
 ELSEIF LEFT$(dc(F), 1) = "Q" THEN
 deadcard(F, 1) = 12
 ELSEIF LEFT$(dc(F), 1) = "K" THEN
 deadcard(F, 1) = 13
 ELSEIF LEFT$(dc(F), 1) = "A" THEN
 deadcard(F, 1) = 14
 END IF
                                                    
 IF MID$(dc(F), 3, 2) = "c" THEN
 deadcard(F, 2) = 1
 ELSEIF MID$(dc(F), 3, 2) = "d" THEN
 deadcard(F, 2) = 2
 ELSEIF MID$(dc(F), 3, 2) = "h" THEN
 deadcard(F, 2) = 3
 ELSEIF MID$(dc(F), 3, 2) = "s" THEN
 deadcard(F, 2) = 4
 END IF
 F = F + 1
LOOP WHILE d < 21



DIM handoneperm(5, 2)                    'sets permanent hands for A loop
DIM handtwoperm(5, 2)
FOR B = 1 TO p
 handoneperm(B, 1) = handone(B, 1)
 handoneperm(B, 2) = handone(B, 2)
NEXT B
FOR C = 1 TO q
 handtwoperm(C, 1) = handtwo(C, 1)
 handtwoperm(C, 2) = handtwo(C, 2)
NEXT C
DIM Temp AS INTEGER                      'sets permanent values for p and q
DIM Temp2 AS INTEGER
Temp = p
Temp2 = q

FOR A = 1 TO 1000

DO
255
  IF p > 4 GOTO 260
  RANDOMIZE TIMER
  handone(p + 1, 1) = INT(RND * 13) + 2
  handone(p + 1, 2) = INT(RND * 4) + 1

  FOR E = p TO 1 STEP -1
  IF handone(p + 1, 1) = handone(E, 1) AND handone(p + 1, 2) = handone(E, 2) THEN
  GOTO 255
  END IF
  NEXT E

  FOR G = q TO 1 STEP -1
  IF handone(p + 1, 1) = handtwo(G, 1) AND handone(p + 1, 2) = handtwo(G, 2) THEN
  GOTO 255
  END IF
  NEXT G

  FOR H = 1 TO d STEP 1
  IF handone(p + 1, 1) = deadcard(H, 1) AND handone(p + 1, 2) = deadcard(H, 2) THEN
  GOTO 255
  END IF
  NEXT H

p = p + 1

260     'Second hand deal
  IF q > 4 GOTO 270
  RANDOMIZE TIMER
  handtwo(q + 1, 1) = INT(RND * 13) + 2
  handtwo(q + 1, 2) = INT(RND * 4) + 1
  
  FOR I = q TO 1 STEP -1
  IF handtwo(q + 1, 1) = handtwo(I, 1) AND handtwo(q + 1, 2) = handtwo(I, 2) THEN
  GOTO 260
  END IF
  NEXT I

  FOR J = p TO 1 STEP -1
  IF handtwo(q + 1, 1) = handone(J, 1) AND handtwo(q + 1, 2) = handone(J, 2) THEN
  GOTO 260
  END IF
  NEXT J

  FOR K = 1 TO d
  IF handtwo(q + 1, 1) = deadcard(K, 1) AND handtwo(q + 1, 2) = deadcard(K, 2) THEN
  GOTO 260
  END IF
  NEXT K

270
IF q > 4 AND p < 5 THEN GOTO 255
q = q + 1
LOOP UNTIL q > 4 AND p > 4

'Sorting algorithm for hand one
FOR arrayplace = 2 TO 5
  tempvalue = handone(arrayplace, 1)
  tempvalue2 = handone(arrayplace, 2)
  stopnow = 0
  count = 1
  DO
     IF tempvalue < handone(count, 1) THEN
     FOR L = arrayplace TO count STEP -1
       handone(L, 1) = handone(L - 1, 1)
       handone(L, 2) = handone(L - 1, 2)
     NEXT L
     handone(count, 1) = tempvalue
     handone(count, 2) = tempvalue2
     stopnow = 1
     END IF
     count = count + 1
  LOOP UNTIL (stopnow = 1 OR count = arrayplace)
NEXT arrayplace


'Sorting algorithm for hand two
FOR arrayplace = 2 TO 5
  tempvalue = handtwo(arrayplace, 1)
  tempvalue2 = handtwo(arrayplace, 2)
  stopnow = 0
  count = 1
  DO
     IF tempvalue < handtwo(count, 1) THEN
     FOR M = arrayplace TO count STEP -1
       handtwo(M, 1) = handtwo(M - 1, 1)
       handtwo(M, 2) = handtwo(M - 1, 2)
     NEXT M
     handtwo(count, 1) = tempvalue
     handtwo(count, 2) = tempvalue2
     stopnow = 1
     END IF
     count = count + 1
  LOOP UNTIL (stopnow = 1 OR count = arrayplace)
NEXT arrayplace


'Ranking Hands
'Pair Finder
ERASE hone
ERASE htwo

t = 0
flush = 0
straight = 0
IF handone(1, 1) = handone(2, 1) THEN t = t + 1
IF handone(1, 1) = handone(3, 1) THEN t = t + 1
IF handone(1, 1) = handone(4, 1) THEN t = t + 1
IF handone(1, 1) = handone(5, 1) THEN t = t + 1
IF handone(2, 1) = handone(3, 1) THEN t = t + 1
IF handone(2, 1) = handone(4, 1) THEN t = t + 1
IF handone(2, 1) = handone(5, 1) THEN t = t + 1
IF handone(3, 1) = handone(4, 1) THEN t = t + 1
IF handone(3, 1) = handone(5, 1) THEN t = t + 1
IF handone(4, 1) = handone(5, 1) THEN t = t + 1
IF t = 0 THEN GOTO 290
IF t = 1 THEN GOTO 300  'pair
IF t = 2 THEN GOTO 310  'twopair
IF t = 3 THEN GOTO 320  'three
IF t = 4 THEN GOTO 330  'fullhouse
IF t = 6 THEN GOTO 340  'fourofkind

290
IF handone(1, 2) = handone(2, 2) AND handone(2, 2) = handone(3, 2) AND handone(3, 2) = handone(4, 2) AND handone(4, 2) = handone(5, 2) THEN
hone(1) = 5
flush = 1
END IF
IF handone(5, 1) = handone(1, 1) + 4 THEN
straight = 1
hone(1) = 4
hone(5) = handone(5, 1)
ELSEIF handone(5, 1) = 14 AND handone(1, 1) = 2 AND handone(4, 1) = 5 THEN
straight = 1
hone(1) = 4
hone(5) = handone(4, 1)
END IF
IF flush = 1 AND straight = 1 THEN hone(1) = 8
GOTO 500


300
IF handone(1, 1) = handone(2, 1) THEN
hone(2) = handone(1, 1)
hone(5) = handone(5, 1)
hone(4) = handone(4, 1)
hone(3) = handone(3, 1)
ELSEIF handone(2, 1) = handone(3, 1) THEN
hone(2) = handone(2, 1)
hone(5) = handone(5, 1)
hone(4) = handone(4, 1)
hone(3) = handone(1, 1)
ELSEIF handone(3, 1) = handone(4, 1) THEN
hone(2) = handone(3, 1)
hone(5) = handone(5, 1)
hone(4) = handone(2, 1)
hone(3) = handone(1, 1)
ELSEIF handone(4, 1) = handone(5, 1) THEN
hone(2) = handone(4, 1)
hone(5) = handone(3, 1)
hone(4) = handone(2, 1)
hone(3) = handone(1, 1)
END IF
hone(1) = 1
GOTO 500

310
hone(1) = 2
hone(2) = handone(4, 1)
hone(3) = handone(2, 1)
GOTO 500

320
hone(1) = 3
IF handone(1, 1) = handone(2, 1) THEN
hone(2) = handone(1, 1)
ELSEIF handone(2, 1) = handone(4, 1) THEN
hone(2) = handone(2, 1)
ELSEIF handone(4, 1) = handone(5, 1) THEN
hone(2) = handone(3, 1)
END IF
GOTO 500

330
hone(1) = 6
IF handone(1, 1) <> handone(3, 1) THEN
hone(2) = handone(3, 1)
hone(3) = handone(1, 1)
ELSE
hone(2) = handone(1, 1)
hone(3) = handone(4, 1)
END IF
GOTO 500

340
hone(1) = 7
hone(2) = handone(3, 1)
GOTO 500

500

s = 0
flush2 = 0
straight2 = 0
IF handtwo(1, 1) = handtwo(2, 1) THEN s = s + 1
IF handtwo(1, 1) = handtwo(3, 1) THEN s = s + 1
IF handtwo(1, 1) = handtwo(4, 1) THEN s = s + 1
IF handtwo(1, 1) = handtwo(5, 1) THEN s = s + 1
IF handtwo(2, 1) = handtwo(3, 1) THEN s = s + 1
IF handtwo(2, 1) = handtwo(4, 1) THEN s = s + 1
IF handtwo(2, 1) = handtwo(5, 1) THEN s = s + 1
IF handtwo(3, 1) = handtwo(4, 1) THEN s = s + 1
IF handtwo(3, 1) = handtwo(5, 1) THEN s = s + 1
IF handtwo(4, 1) = handtwo(5, 1) THEN s = s + 1
IF s = 0 THEN GOTO 503
IF s = 1 THEN GOTO 505  'pair
IF s = 2 THEN GOTO 510  'twopair
IF s = 3 THEN GOTO 520  'three
IF s = 4 THEN GOTO 530  'fullhouse
IF s = 6 THEN GOTO 540  'fourofkind
503
IF handtwo(1, 2) = handtwo(2, 2) AND handtwo(2, 2) = handtwo(3, 2) AND handtwo(3, 2) = handtwo(4, 2) AND handtwo(4, 2) = handtwo(5, 2) THEN
flush2 = 1
htwo(1) = 5
END IF
IF handtwo(5, 1) = handtwo(1, 1) + 4 THEN
straight2 = 1
htwo(1) = 4
htwo(5) = handtwo(5, 1)
ELSEIF handtwo(5, 1) = 14 AND handtwo(1, 1) = 2 AND handtwo(4, 1) = 5 THEN
straight2 = 1
htwo(1) = 4
htwo(5) = handtwo(4, 1)
END IF
IF flush2 = 1 AND straight2 = 1 THEN htwo(1) = 8
GOTO 600


505
IF handtwo(1, 1) = handtwo(2, 1) THEN
htwo(2) = handtwo(1, 1)
htwo(5) = handtwo(5, 1)
htwo(4) = handtwo(4, 1)
htwo(3) = handtwo(3, 1)
ELSEIF handtwo(2, 1) = handtwo(3, 1) THEN
htwo(2) = handtwo(2, 1)
htwo(5) = handtwo(5, 1)
htwo(4) = handtwo(4, 1)
htwo(3) = handtwo(1, 1)
ELSEIF handtwo(3, 1) = handtwo(4, 1) THEN
htwo(2) = handtwo(3, 1)
htwo(5) = handtwo(5, 1)
htwo(4) = handtwo(2, 1)
htwo(3) = handtwo(1, 1)
ELSEIF handtwo(4, 1) = handtwo(5, 1) THEN
htwo(2) = handtwo(4, 1)
htwo(5) = handtwo(3, 1)
htwo(4) = handtwo(2, 1)
htwo(3) = handtwo(1, 1)
END IF
htwo(1) = 1
GOTO 600

510
htwo(1) = 2
htwo(2) = handtwo(4, 1)
htwo(3) = handtwo(2, 1)
GOTO 600

520
htwo(1) = 3
IF handtwo(1, 1) = handtwo(2, 1) THEN
htwo(2) = handtwo(1, 1)
ELSEIF handtwo(2, 1) = handtwo(4, 1) THEN
htwo(2) = handtwo(2, 1)
ELSEIF handtwo(4, 1) = handtwo(5, 1) THEN
htwo(2) = handtwo(3, 1)
END IF
GOTO 600

530
htwo(1) = 6
IF handtwo(1, 1) <> handtwo(3, 1) THEN
htwo(2) = handtwo(3, 1)
htwo(3) = handtwo(1, 1)
ELSE
htwo(2) = handtwo(1, 1)
htwo(3) = handtwo(4, 1)
END IF
GOTO 600

540
htwo(1) = 7
htwo(2) = handtwo(3, 1)
GOTO 600


600  'Judging hands

IF hone(1) > htwo(1) THEN
finalone = finalone + 1
GOTO 650
END IF
IF htwo(1) > hone(1) THEN
finaltwo = finaltwo + 1
GOTO 650
END IF


IF hone(1) > 0 THEN GOTO 630
IF hone(1) = 0 THEN
 FOR O = 1 TO 5
 hone(O) = handone(O, 1)
 htwo(O) = handtwo(O, 1)
 NEXT O
V = 5
DO
 IF hone(V) > htwo(V) THEN finalone = finalone + 1
 IF htwo(V) > hone(V) THEN finaltwo = finaltwo + 1
V = V - 1
LOOP WHILE hone(V + 1) = htwo(V + 1)
END IF
GOTO 650

630
IF hone(1) = 1 AND hone(2) > htwo(2) THEN
finalone = finalone + 1
ELSEIF hone(1) = 1 AND htwo(2) > hone(2) THEN
finaltwo = finaltwo + 1
END IF
U = 5
IF hone(1) = 1 AND hone(2) = htwo(2) THEN
 DO
 IF hone(U) > htwo(U) THEN finalone = finalone + 1
 IF htwo(U) > hone(U) THEN finaltwo = finaltwo + 1
 U = U - 1
LOOP WHILE (U + 1) > 2 AND hone(U + 1) = htwo(U + 1)
END IF

IF hone(1) = 2 AND hone(2) > htwo(2) THEN
finalone = finalone + 1
ELSEIF hone(1) = 2 AND htwo(2) > hone(2) THEN
finaltwo = finaltwo + 1
ELSEIF hone(1) = 2 AND hone(2) = htwo(2) AND hone(3) > htwo(3) THEN
finalone = finalone + 1
ELSEIF hone(1) = 2 AND hone(2) = htwo(2) AND htwo(3) > hone(3) THEN
finaltwo = finaltwo + 1
END IF

IF hone(1) = 3 AND hone(2) > htwo(2) THEN
finalone = finalone + 1
ELSEIF hone(1) = 3 AND htwo(2) > hone(2) THEN
finaltwo = finaltwo + 1
END IF

IF hone(1) = 4 AND hone(5) > htwo(5) THEN
finalone = finalone + 1
ELSEIF hone(1) = 4 AND htwo(5) > hone(5) THEN
finaltwo = finaltwo + 1
END IF

R = 5
IF hone(1) = 5 THEN
 DO
 IF handone(R, 1) > handtwo(R, 1) THEN finalone = finalone + 1
 IF handtwo(R, 1) > handone(R, 1) THEN finaltwo = finaltwo + 1
 R = R - 1
LOOP WHILE (R + 1) > 0 AND handone(R + 1, 1) = handtwo(R + 1, 1)
END IF

IF hone(1) = 6 AND hone(2) > htwo(2) THEN
finalone = finalone + 1
ELSEIF hone(1) = 6 AND htwo(2) > hone(2) THEN
finaltwo = finaltwo + 1
END IF

IF hone(1) = 7 AND hone(2) > htwo(2) THEN
finalone = finalone + 1
ELSEIF hone(1) = 7 AND htwo(2) > hone(2) THEN
finaltwo = finaltwo + 1
END IF

IF hone(1) = 8 AND hone(5) > htwo(5) THEN
finalone = finalone + 1
ELSEIF hone(1) = 8 AND htwo(5) > hone(5) THEN
finaltwo = finaltwo + 1
END IF

650

p = Temp
q = Temp2

FOR Y = 1 TO p
handone(Y, 1) = handoneperm(Y, 1)
handone(Y, 2) = handoneperm(Y, 2)
NEXT Y
FOR Z = 1 TO q
handtwo(Z, 1) = handtwoperm(Z, 1)
handtwo(Z, 2) = handtwoperm(Z, 2)
NEXT Z

NEXT A
IF finalone = 0 THEN finalone = 1
IF finaltwo = 0 THEN finaltwo = 1
PRINT "Hand #1 wins"; (finalone / (A - 1)) * 100; "% of the time"
PRINT "Hand #2 wins"; (finaltwo / (A - 1)) * 100; "% of the time"
END



700

'Interpreter to real cards
DIM handoneb(5, 2) AS STRING

FOR I% = 1 TO 5
IF handone(I%, 1) < 11 THEN
handoneb(I%, 1) = STR$(handone(I%, 1))
ELSEIF handone(I%, 1) = 11 THEN
handoneb(I%, 1) = "J"
ELSEIF handone(I%, 1) = 12 THEN
handoneb(I%, 1) = "Q"
ELSEIF handone(I%, 1) = 13 THEN
handoneb(I%, 1) = "K"
ELSEIF handone(I%, 1) = 14 THEN
handoneb(I%, 1) = "A"
END IF
NEXT I%

FOR I% = 1 TO 5
IF handone(I%, 2) = 1 THEN
handoneb(I%, 2) = CHR$(5)
ELSEIF handone(I%, 2) = 2 THEN
handoneb(I%, 2) = CHR$(4)
ELSEIF handone(I%, 2) = 3 THEN
handoneb(I%, 2) = CHR$(3)
ELSEIF handone(I%, 2) = 4 THEN
handoneb(I%, 2) = CHR$(6)
END IF
NEXT I%


DIM handtwob(5, 2) AS STRING
FOR I% = 1 TO 5
IF handtwo(I%, 1) < 11 THEN
handtwob(I%, 1) = STR$(handtwo(I%, 1))
ELSEIF handtwo(I%, 1) = 11 THEN
handtwob(I%, 1) = "J"
ELSEIF handtwo(I%, 1) = 12 THEN
handtwob(I%, 1) = "Q"
ELSEIF handtwo(I%, 1) = 13 THEN
handtwob(I%, 1) = "K"
ELSEIF handtwo(I%, 1) = 14 THEN
handtwob(I%, 1) = "A"
END IF
NEXT I%

FOR I% = 1 TO 5
IF handtwo(I%, 2) = 1 THEN
handtwob(I%, 2) = CHR$(5)
ELSEIF handtwo(I%, 2) = 2 THEN
handtwob(I%, 2) = CHR$(4)
ELSEIF handtwo(I%, 2) = 3 THEN
handtwob(I%, 2) = CHR$(3)
ELSEIF handtwo(I%, 2) = 4 THEN
handtwob(I%, 2) = CHR$(6)
END IF
NEXT I%

FOR I% = 1 TO 5
PRINT LTRIM$(handoneb(I%, 1)); LTRIM$(handoneb(I%, 2))
NEXT I%
PRINT
FOR I% = 1 TO 5
PRINT LTRIM$(handtwob(I%, 1)); LTRIM$(handtwob(I%, 2))
NEXT I%

p = Temp
q = Temp2

FOR I = 1 TO p
handone(I, 1) = handoneperm(I, 1)
handone(I, 2) = handoneperm(I, 2)
NEXT I
FOR J = 1 TO q
handtwo(J, 1) = handtwoperm(J, 1)
handtwo(J, 2) = handtwoperm(J, 2)
NEXT J

INPUT "Enter 'y' to run series again.", var$
IF var$ = "y" OR var$ = "Y" THEN
CLS
END IF
IF var$ = "y" OR var$ = "Y" THEN
GOTO 255
END IF


END
