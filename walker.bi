' Steel Walker: procedural four-legged prototype, six gait poses.
SUB DrawWalker (heading AS SINGLE, aim AS SINGLE, phase AS SINGLE, walking AS INTEGER)
    DIM f(1 TO 120, 0 TO 9) AS SINGLE
    DIM n AS LONG, i AS LONG, j AS LONG, k AS LONG, q AS LONG
    DIM sideX AS SINGLE, sideY AS SINGLE, swing AS SINGLE, lift AS SINGLE, gait AS SINGLE
    DIM pose AS LONG, c AS SINGLE, s AS SINGLE, a AS SINGLE
    c = COS(heading): s = SIN(heading)
    pose = INT(phase * 6 / (2 * PI)) MOD 6
    FOR i = 0 TO 3
        sideX = -1: IF i MOD 2 THEN sideX = 1
        sideY = -1: IF i >= 2 THEN sideY = 1
        gait = pose * 2 * PI / 6
        IF sideX * sideY < 0 THEN gait = gait + PI
        swing = 0: lift = 0
        IF walking THEN
            swing = 9 * COS(gait)
            IF SIN(gait) > 0 THEN lift = 8 * SIN(gait)
        END IF
        WalkerBeam f(), n, 22 * sideX, 20 * sideY, 34!, 38 * sideX, 30 * sideY + swing / 2, 24 + lift / 2, 13!, 12!, heading, 145
        WalkerBeam f(), n, 38 * sideX, 30 * sideY + swing / 2, 24 + lift / 2, 45 * sideX, 37 * sideY + swing, 6 + lift, 10!, 10!, heading, 115
        WalkerBeam f(), n, 45 * sideX, 37 * sideY + swing + 9, 4 + lift, 45 * sideX, 37 * sideY + swing - 9, 4 + lift, 16!, 7!, heading, 110
    NEXT
    ' Low armoured hull, upper deck and independently aimed turret.
    WalkerBeam f(), n, 0!, 27!, 35!, 0!, -27!, 35!, 57!, 17!, heading, 145
    WalkerBeam f(), n, 0!, 23!, 46!, 0!, -22!, 46!, 46!, 8!, heading, 160
    WalkerBeam f(), n, 0!, 13!, 55!, 0!, -14!, 55!, 32!, 13!, aim, 150
    WalkerBeam f(), n, 0!, -10!, 55!, 0!, -39!, 55!, 9!, 9!, aim, 125
    WalkerBeam f(), n, 0!, -35!, 55!, 0!, -41!, 55!, 13!, 12!, aim, 105
    ' Sort all visible and hidden faces together, far to near.
    FOR i = 2 TO n
        j = i
        DO WHILE j > 1
            IF f(j, 8) >= f(j - 1, 8) THEN EXIT DO
            FOR k = 0 TO 9: SWAP f(j, k), f(j - 1, k): NEXT
            j = j - 1
        LOOP
    NEXT
    FOR i = 1 TO n
        q = f(i, 9) + 256
        _MAPTRIANGLE (0, 0)-(1, 0)-(1, 1), faceImg(q) TO (f(i, 0), f(i, 1))-(f(i, 2), f(i, 3))-(f(i, 4), f(i, 5)), _DEST
        _MAPTRIANGLE (0, 0)-(1, 1)-(0, 1), faceImg(q) TO (f(i, 0), f(i, 1))-(f(i, 4), f(i, 5))-(f(i, 6), f(i, 7)), _DEST
    NEXT
END SUB

SUB WalkerBeam (f() AS SINGLE, n AS LONG, ax AS SINGLE, ay AS SINGLE, az AS SINGLE, bx AS SINGLE, by AS SINGLE, bz AS SINGLE, wid AS SINGLE, thick AS SINGLE, heading AS SINGLE, shade AS LONG)
    DIM xx(0 TO 7) AS SINGLE, yy(0 TO 7) AS SINGLE, zz(0 TO 7) AS SINGLE
    DIM sx(0 TO 7) AS SINGLE, sy(0 TO 7) AS SINGLE, dep(0 TO 7) AS SINGLE
    DIM ids(0 TO 23) AS LONG, colors(0 TO 5) AS LONG
    DIM dx AS SINGLE, dy AS SINGLE, ln AS SINGLE, ux AS SINGLE, uy AS SINGLE, wx AS SINGLE, wy AS SINGLE
    DIM i AS LONG, j AS LONG, k AS LONG, v AS LONG, c AS SINGLE, s AS SINGLE, side AS SINGLE
    dx = bx - ax: dy = by - ay: ln = SQR(dx * dx + dy * dy)
    IF ln < .001 THEN ln = .001
    ux = -dy / ln * wid / 2: uy = dx / ln * wid / 2
    c = COS(heading): s = SIN(heading)
    FOR i = 0 TO 7
        side = -1: IF i MOD 2 THEN side = 1
        IF (i MOD 4) < 2 THEN
            xx(i) = ax + side * ux: yy(i) = ay + side * uy: zz(i) = az
        ELSE
            xx(i) = bx + side * ux: yy(i) = by + side * uy: zz(i) = bz
        END IF
        IF i < 4 THEN zz(i) = zz(i) - thick / 2 ELSE zz(i) = zz(i) + thick / 2
        wx = xx(i) * c - yy(i) * s: wy = xx(i) * s + yy(i) * c
        ProjectPoint wx, wy, zz(i), sx(i), sy(i)
        dep(i) = (-wx * rotS + wy * rotC) * camCos + zz(i) * camSin
    NEXT
    ids(0)=0: ids(1)=2: ids(2)=3: ids(3)=1
    ids(4)=4: ids(5)=5: ids(6)=7: ids(7)=6
    ids(8)=0: ids(9)=1: ids(10)=5: ids(11)=4
    ids(12)=2: ids(13)=6: ids(14)=7: ids(15)=3
    ids(16)=0: ids(17)=4: ids(18)=6: ids(19)=2
    ids(20)=1: ids(21)=3: ids(22)=7: ids(23)=5
    colors(0)=shade-35: colors(1)=shade+30: colors(2)=shade-10
    colors(3)=shade+5: colors(4)=shade-20: colors(5)=shade+10
    FOR i = 0 TO 5
        n = n + 1
        FOR j = 0 TO 3
            v = ids(i * 4 + j)
            f(n, j * 2) = sx(v): f(n, j * 2 + 1) = sy(v)
            f(n, 8) = f(n, 8) + dep(v) / 4
        NEXT
        k = colors(i): IF k < 90 THEN k = 90
        IF k > 200 THEN k = 200
        f(n, 9) = k
    NEXT
END SUB
