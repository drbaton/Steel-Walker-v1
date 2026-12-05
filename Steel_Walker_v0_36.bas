$VersionInfo:CompanyName=Ten Mega Production
$VersionInfo:FileDescription=Steel Walker
$VersionInfo:ProductName=Steel Walker
$VersionInfo:LegalCopyright=Copyright 2026 Ten Mega Production
$VersionInfo:FileVersion=0.36.0.0
$VersionInfo:ProductVersion=0.36.0.0
$VersionInfo:FILEVERSION#=0,36,0,0
$VersionInfo:PRODUCTVERSION#=0,36,0,0
'$Include:'audio.bi'
Option _Explicit
Dim Shared audioH(0 To 6) As Long
Dim Shared audioLevel As Single, audioMuted As Integer
Dim Shared audioMusic As Integer, audioSfx As Integer, audioOffset As Integer, audioBase As Integer
Dim Shared audioHeld(1 To 3) As Integer
Dim Shared audioVoice(1 To 32) As Long

Const WAVE_LIMIT = 120
Dim Shared waveElapsed As Double, waveTimedOut As Integer
Const MAX_HP = 200
Const MAX_FUEL = 200
Dim Shared airLeft As Integer, airCount As Integer, airIndex As Integer
Dim Shared airClock As Double, smokeClock As Double
Dim Shared airX(1 To 16) As Single, airY(1 To 16) As Single
Dim Shared airMarked(1 To 512) As Integer
Dim Shared deathClock As Double, deathStage As Integer
Dim damageSpeed As Single
Const SW = 1280
Const SH = 720
Const STATUS_H = 32
Const VIEW_CY = SH * .85
Const MINI = 160
Const MAX_SHOTS = 256
Const BLAST_RADIUS = 128
Const MAX_BLASTS = 64
Type BlastData
    wx As Single
    wy As Single
    life As Integer
    scaleFactor As Single
End Type
ReDim Shared blasts(1 To MAX_BLASTS) As BlastData
Const TILE = 128
Const MAP_SIZE = 64
Const CAM_D = 2400
Const DRAGON_RATE = .10
Const DRAGON_HALF = TILE * .4
Const MECH_RADIUS = 32
Const PI = 3.14159265
Const SUPPLY_COUNT = 8
Type SupplyData
    active As Integer
    kind As Integer
    wx As Single
    wy As Single
End Type
ReDim Shared supplies(1 To SUPPLY_COUNT) As SupplyData
Dim Shared supplyIcon(1 To 4) As Long, crateImg As Long
Dim Shared supplyPhase As Single
Dim Shared camSin As Single, camCos As Single
Dim Shared rotC As Single, rotS As Single, viewRot As Single
Dim turnOmega As Double, targetOmega As Double
Dim turnInput As Integer, lastTurnInput As Integer, turning As Integer
Dim Shared compassAngle As Single, compassAmp As Single, compassPhase As Single
Dim compassLast As Double, frameDT As Double, clockNow As Double
Dim tmpX As Single, tmpY As Single, baseAmp As Single, reach As Single
Const MAX_CRATERS = 2048
Type CraterData
    wx As Single
    wy As Single
    rad As Single
End Type
ReDim Shared craters(1 To MAX_CRATERS) As CraterData
Dim Shared craterHead As Long, craterCount As Long
Dim Shared craterImg As Long, bigCraterImg As Long

ReDim Shared toothH(0 To MAP_SIZE - 1, 0 To MAP_SIZE - 1) As Single
ReDim Shared toothShade(0 To MAP_SIZE - 1, 0 To MAP_SIZE - 1) As Integer
Dim Shared faceImg(0 To 511) As Long
Dim Shared terrain(0 To 25) As Long
Dim Shared planetType As Integer, soilR As Long, soilG As Long, soilB As Long
Dim Shared rockZ(1 To 16, 0 To 24) As Single
Dim Shared rockA(0 To 31) As Long, rockB(0 To 31) As Long, rockC(0 To 31) As Long
Dim Shared rockTone(1 To 16, 0 To 31) As Long
Dim Shared rockImg(0 To 60) As Long
Dim Shared originX As Single, originY As Single
Dim rewardHover As Integer, rewardIdx As Integer
Dim Shared world(0 To MAP_SIZE - 1, 0 To MAP_SIZE - 1) As Integer
Dim Shared sprBody As Long, sprLeg As Long, sprGun As Long, sprShadow As Long
Dim Shared miniImg As Long, shotImg(1 To 2) As Long
Dim Shared ammo(1 To 2) As Long, fuel As Single, hp As Single
Type ShotData
    active As Integer
    kind As Integer
    wx As Single
    wy As Single
    vx As Single
    vy As Single
    life As Integer
End Type
ReDim Shared shots(1 To MAX_SHOTS) As ShotData
Const MAX_ENEMIES = 512
Type EnemyData
    active As Integer
    kind As Integer
    wx As Single
    wy As Single
    health As Single
    delay As Integer
    phase As Single
    flash As Integer
    attackTick As Integer
    targetX As Single
    targetY As Single
End Type
ReDim Shared foes(1 To MAX_ENEMIES) As EnemyData
Dim Shared foeImg(1 To 2, 0 To 4) As Long
Dim Shared hardMode As Integer
Dim Shared waveNum As Long, score As Long, aliveCount As Long
ReDim Shared pending(1 To 2) As Long
Dim Shared spawnDelay As Long
Dim Shared waveComplete As Integer, waveKills As Long, waveStartScore As Long
Dim Shared acceptReady As Integer, pauseMenu As Integer
Dim resumeGuard As Integer
Dim acceptHover As Integer, cancelHover As Integer
ReDim cooldown(1 To 2) As Integer
Dim k As Long, n As Long, oldDest As Long
Dim aimOK As Integer, fireNow As Integer
Dim px As Single, py As Single, dx As Single, dy As Single
Dim speed As Single, bodyAngle As Single, legAngle As Single
Dim cameraAngle As Single, projection As Single
Dim walkPhase As Single, stride As Single, mx As Single, my As Single
Dim x As Long, y As Long, sx As Single, sy As Single
Dim screenHandle As Long, keyCode As Long
Dim menuImg As Long
Dim Shared crtImg As Long
Dim playSeconds As Double, elapsedFrame As Double
Dim Shared gameId As String
Dim Shared gameSerial As Long
Dim wasPlaying As Integer
Type RankEntry
    player As String * 64
    dayText As String * 10
    clockText As String * 8
    points As Long
    wave As Long
    seconds As Long
End Type
Dim Shared ranking(1 To 5) As RankEntry
Dim Shared rankCount As Integer
Dim fps As Long, frames As Long, fpsTimer As Double
Dim moving As Integer
Dim nearY As Single, farY As Single, halfX As Single
Dim aimScale As Single, screenDY As Single

screenHandle = _NewImage(SW, SH, 32)
Screen screenHandle
_Title "Steel Walker v0.36 - Ten Mega Production"
Randomize Timer
AudioInit
GenerateSprites
miniImg = _NewImage(MAP_SIZE, MAP_SIZE, 32)
oldDest = _Dest
_Dest miniImg
_DontBlend
For y = 0 To MAP_SIZE - 1
    For x = 0 To MAP_SIZE - 1
        PSet (x, y), _RGBA32(0, 0, 0, 179)
    Next
Next
_Blend
_Dest oldDest
MakeEnemies
MakeSupplies
menuImg = MakeMenuImage&
crtImg = MakeCRT&
Do While MainMenu%(menuImg)
    AudioScene 15
    GeneratePlanet
    ReDim toothH(0 To MAP_SIZE - 1, 0 To MAP_SIZE - 1) As Single
    ReDim toothShade(0 To MAP_SIZE - 1, 0 To MAP_SIZE - 1) As Integer
    ReDim shots(1 To MAX_SHOTS) As ShotData
    ReDim foes(1 To MAX_ENEMIES) As EnemyData
    ReDim blasts(1 To MAX_BLASTS) As BlastData
    ReDim craters(1 To MAX_CRATERS) As CraterData
    ReDim supplies(1 To SUPPLY_COUNT) As SupplyData
    ReDim cooldown(1 To 2) As Integer
    ReDim pending(1 To 2) As Long
    waveNum = 0: score = 0: aliveCount = 0: waveComplete = 0: waveTimedOut = 0
    craterHead = 0: craterCount = 0: pauseMenu = 0: acceptReady = 0
    resumeGuard = -1: acceptHover = 0: cancelHover = 0
    viewRot = 0: turnOmega = 0: targetOmega = 0: lastTurnInput = 0: turning = 0: compassPhase = 0: compassAngle = 0: supplyPhase = 0
    bodyAngle = 0: legAngle = 0: walkPhase = 0: stride = 0
    frames = 0: fps = 0: moving = 0: aimOK = 0
    For y = 0 To MAP_SIZE - 1
        For x = 0 To MAP_SIZE - 1
            Select Case Rnd
                Case Is < .3: world(x, y) = Int(Rnd * 2)
                Case Is < .75: world(x, y) = 2 + Int(Rnd * 12)
                Case Is < .9: world(x, y) = 14 + Int(Rnd * 4)
                Case Else: world(x, y) = 18 + Int(Rnd * 8)
            End Select
            If Rnd < DRAGON_RATE Then
                If Abs((x + .5) * TILE - 4000) > 250 Or Abs((y + .5) * TILE - 8000) > 250 Then
                    toothH(x, y) = 1
                    toothShade(x, y) = 1 + Int(Rnd * 16)
                End If
            End If
        Next
    Next
    airLeft = 3: airCount = 0: airIndex = 0: airClock = 0: smokeClock = 0: deathClock = 0: deathStage = 0
    RestoreWalkerPalette
    For n = 1 To MAX_ENEMIES: airMarked(n) = 0: Next
    hp = MAX_HP: fuel = MAX_FUEL: ammo(1) = 15: ammo(2) = 250
    px = 4000: py = 8000: speed = 4: cameraAngle = 45
    fpsTimer = Timer
    rotC = 1: rotS = 0: compassAmp = 3.6: compassLast = Timer
    NextWave
    playSeconds = 0
    gameSerial = gameSerial + 1
    gameId = Date$ + "_" + Time$ + "_" + LTrim$(Str$(CLng(Timer * 1000))) + "_" + LTrim$(Str$(gameSerial)) + "_" + LTrim$(Str$(CLng(Rnd * 1000000000)))

    Do
        _Limit 60
        wasPlaying = (Not waveComplete And Not pauseMenu And hp > 0)
        clockNow = Timer
        elapsedFrame = clockNow - compassLast
        If elapsedFrame < 0 Then elapsedFrame = elapsedFrame + 86400
        If wasPlaying Then
            playSeconds = playSeconds + elapsedFrame
            waveElapsed = waveElapsed + elapsedFrame
            If waveElapsed > WAVE_LIMIT Then waveElapsed = WAVE_LIMIT
        End If
        keyCode = _KeyHit
        AudioKeys
        If keyCode = 27 And Not (hp <= 0 And deathClock < 3) Then
            If waveComplete Or hp <= 0 Then Exit Do
            If pauseMenu Then
                pauseMenu = 0: resumeGuard = -1
            Else
                pauseMenu = -1: acceptReady = 0
            End If
        End If
        clockNow = Timer
        frameDT = clockNow - compassLast
        If frameDT < 0 Then frameDT = frameDT + 86400
        If frameDT > .1 Then frameDT = .1
        compassLast = clockNow
        damageSpeed = 1 - .1 * DamageTier%
        turning = 0
        If Not waveComplete And Not pauseMenu And hp > 0 Then
            turnInput = 0
            If _KeyDown(97) Or _KeyDown(65) Then turnInput = turnInput - 1
            If _KeyDown(100) Or _KeyDown(68) Then turnInput = turnInput + 1
            If turnInput <> 0 And turnInput <> lastTurnInput Then
                compassAmp = 36: compassPhase = PI / 2
            End If
            lastTurnInput = turnInput
            targetOmega = turnInput * 50 * damageSpeed
            turnOmega = turnOmega + (targetOmega - turnOmega) * (1 - Exp(-frameDT / .12))
            If turnInput = 0 And Abs(turnOmega) < .1 Then turnOmega = 0
            If turnOmega <> 0 Then
                turning = -1
                viewRot = viewRot + turnOmega * frameDT
                If viewRot >= 360 Then viewRot = viewRot - 360
                If viewRot < 0 Then viewRot = viewRot + 360
                rotC = Cos(viewRot * PI / 180): rotS = Sin(viewRot * PI / 180)
            End If
        Else
            lastTurnInput = 0: turnOmega = 0: targetOmega = 0
        End If
        legAngle = viewRot * PI / 180
        projection = Sin(cameraAngle * PI / 180)
        camSin = projection: camCos = Cos(cameraAngle * PI / 180)
        farY = GroundY(-VIEW_CY)
        nearY = GroundY(SH - STATUS_H - VIEW_CY)
        halfX = SW / 2 * (1 - farY * camCos / CAM_D)

        If hp <= 0 And deathClock < 3 Then
            aimOK = 0: moving = 0: turning = 0
            acceptReady = 0
            Do While _MouseInput
            Loop
            UpdateDestruction px, py, frameDT
        ElseIf waveComplete Or hp <= 0 Or pauseMenu Then
            Do While _MouseInput
            Loop
            acceptHover = 0: cancelHover = 0: rewardHover = 0
            If _MouseY >= 377 And _MouseY <= 407 Then
                If hp <= 0 Then
                    acceptHover = (_MouseX >= 540 And _MouseX <= 740)
                ElseIf waveComplete Then
                    For rewardIdx = 1 To 4
                        If _MouseX >= 306 + (rewardIdx - 1) * 170 And _MouseX <= 464 + (rewardIdx - 1) * 170 Then
                            If RewardAvailable%(rewardIdx) Then rewardHover = rewardIdx
                        End If
                    Next
                Else
                    acceptHover = (_MouseX >= 470 And _MouseX <= 630)
                    cancelHover = (_MouseX >= 650 And _MouseX <= 810)
                End If
            End If
            If Not _MouseButton(1) Then acceptReady = -1
            If acceptReady And _MouseButton(1) Then
                If pauseMenu Then
                    If acceptHover Then Exit Do
                    If cancelHover Then pauseMenu = 0: resumeGuard = -1: acceptReady = 0
                Else
                    If cancelHover Or (hp <= 0 And acceptHover) Then Exit Do
                    If rewardHover > 0 And waveComplete Then
                        ApplyReward rewardHover
                        NextWave
                        resumeGuard = -1
                        cooldown(2) = 6
                        acceptReady = 0
                    End If
                End If
            End If
            aimOK = 0
        ElseIf hp > 0 Then
            ' Movement
            speed = 4 * damageSpeed
            smokeClock = smokeClock + frameDT
            If smokeClock >= 1 Then smokeClock = smokeClock - 1
            If keyCode = 98 Or keyCode = 66 Then StartAirStrike px, py
            dx = 0: dy = 0
            If _KeyDown(119) Or _KeyDown(87) Then dy = -1
            If _KeyDown(115) Or _KeyDown(83) Then dy = 1
            moving = 0
            If (dx <> 0 Or dy <> 0) And fuel > 0 Then
                tmpX = dx * rotC - dy * rotS: tmpY = dx * rotS + dy * rotC
                dx = tmpX: dy = tmpY
                If Not Blocked(px + dx * speed, py, MECH_RADIUS) Then px = px + dx * speed
                If Not Blocked(px, py + dy * speed, MECH_RADIUS) Then py = py + dy * speed
                fuel = fuel - .015
                If fuel < 0 Then fuel = 0
                walkPhase = walkPhase + .18 * damageSpeed
                moving = -1
            End If
            If px < MECH_RADIUS Then px = MECH_RADIUS
            If py < MECH_RADIUS Then py = MECH_RADIUS
            If px > MAP_SIZE * TILE - MECH_RADIUS Then px = MAP_SIZE * TILE - MECH_RADIUS
            If py > MAP_SIZE * TILE - MECH_RADIUS Then py = MAP_SIZE * TILE - MECH_RADIUS
            stride = 0
            If moving Then stride = Sin(walkPhase) * 9

            ' Mouse aiming
            Do While _MouseInput
            Loop
            aimOK = -1
            If resumeGuard Then
                If Not _MouseButton(1) And Not _MouseButton(2) Then resumeGuard = 0
            End If
            If _MouseY >= SH - STATUS_H Then aimOK = 0
            If _MouseX < 270 And _MouseY >= SH - STATUS_H - 174 Then aimOK = 0
            If _MouseX >= SW - MINI - 20 And _MouseY >= SH - STATUS_H - MINI - 20 Then aimOK = 0
            If _MouseX >= SW - MINI - 104 And _MouseX < SW - MINI - 12 And Abs(_MouseY - (SH - STATUS_H - MINI / 2 - 12)) <= MINI / 4 Then aimOK = 0
            If aimOK Then
                screenDY = _MouseY - VIEW_CY
                my = (screenDY * (1 - 55 * camSin / CAM_D) + 55 * camCos) / (camSin + screenDY * camCos / CAM_D)
                aimScale = 1 - (my * camCos + 55 * camSin) / CAM_D
                mx = (_MouseX - SW / 2) * aimScale
                tmpX = mx * rotC - my * rotS: tmpY = mx * rotS + my * rotC
                mx = tmpX: my = tmpY
                If mx <> 0 Or my <> 0 Then bodyAngle = _Atan2(my, mx) + PI / 2
            End If

            ' Fire and update projectiles in world coordinates
            For k = 1 To 2
                If cooldown(k) > 0 Then cooldown(k) = cooldown(k) - 1
                fireNow = 0
                If k = 1 Then fireNow = _MouseButton(2)
                If k = 2 Then fireNow = _MouseButton(1)
                If aimOK And Not resumeGuard And fireNow And cooldown(k) = 0 And ammo(k) > 0 Then
                    For n = 1 To MAX_SHOTS
                        If shots(n).active = 0 Then
                            shots(n).active = -1: shots(n).kind = k
                            shots(n).wx = px + 41 * Sin(bodyAngle)
                            shots(n).wy = py - 41 * Cos(bodyAngle)
                            shots(n).vx = Sin(bodyAngle) * (12 + k * 5)
                            shots(n).vy = -Cos(bodyAngle) * (12 + k * 5)
                            shots(n).life = 90
                            If k = 1 Then
                                sx = mx - (shots(n).wx - px): sy = my - (shots(n).wy - py)
                                screenDY = Sqr(sx * sx + sy * sy)
                                If screenDY > 0 Then
                                    shots(n).life = Int(screenDY / 17) + 1
                                    shots(n).vx = sx / shots(n).life
                                    shots(n).vy = sy / shots(n).life
                                Else
                                    shots(n).life = 1
                                    shots(n).vx = 0: shots(n).vy = 0
                                End If
                            End If
                            If shots(n).life < 1 Then shots(n).life = 1
                            ammo(k) = ammo(k) - 1
                            If k = 2 Then AudioEffect 1&
                            If k = 1 Then cooldown(k) = 30 Else cooldown(k) = 6
                            Exit For
                        End If
                    Next
                End If
            Next
            For n = 1 To MAX_SHOTS
                If shots(n).active Then
                    shots(n).wx = shots(n).wx + shots(n).vx
                    shots(n).wy = shots(n).wy + shots(n).vy
                    shots(n).life = shots(n).life - 1
                    If Blocked(shots(n).wx, shots(n).wy, 0) Then shots(n).life = 0
                    If shots(n).life <= 0 Or shots(n).wx < 0 Or shots(n).wy < 0 Or shots(n).wx >= MAP_SIZE * TILE Or shots(n).wy >= MAP_SIZE * TILE Then
                        If shots(n).kind = 1 Then Explode shots(n).wx, shots(n).wy
                        shots(n).active = 0
                    End If
                End If
            Next

            For n = 1 To MAX_BLASTS
                If blasts(n).life > 0 Then blasts(n).life = blasts(n).life - 1
            Next
            CollectSupplies px, py
            supplyPhase = supplyPhase + frameDT
            If supplyPhase >= 1 Then supplyPhase = supplyPhase - 1
            UpdateAirStrike frameDT
            UpdateEnemies px, py
            If Not waveComplete And hp > 0 And waveElapsed >= WAVE_LIMIT Then
                waveTimedOut = -1
                waveComplete = -1
                acceptReady = 0
                airCount = 0: airIndex = 0
            End If
            If waveComplete Then SaveScore playSeconds
        End If

        If Not pauseMenu And Not waveComplete And hp > 0 Then
            baseAmp = 3.6
            If moving And Not waveComplete And hp > 0 Then baseAmp = 10.8
            If turning Then baseAmp = 36
            compassAmp = baseAmp + (compassAmp - baseAmp) * Exp(-frameDT / .45)
            compassPhase = compassPhase + frameDT * 6 * PI
            If compassPhase > 2 * PI Then compassPhase = compassPhase - 2 * PI
            compassAngle = -viewRot * PI / 180 + compassAmp * PI / 180 * Sin(compassPhase)
        End If
        reach = Sqr(halfX * halfX + farY * farY) + TILE
        If Sqr(halfX * halfX + nearY * nearY) + TILE > reach Then reach = Sqr(halfX * halfX + nearY * nearY) + TILE
        ' Terrain
        Cls , SoilColor~&(0.45)
        originX = px: originY = py
        DrawElevatedTerrain px, py, reach, farY, nearY, halfX

        DrawCraters px, py, farY, nearY, halfX
        DrawSupplies px, py, farY, nearY, halfX, 0
        DrawEnemies px, py, farY, nearY, halfX, 0
        DrawTeeth px, py, farY, nearY, halfX, 0
        DrawSprite sprShadow, 0, 0, legAngle, 0
        DrawWalker legAngle, bodyAngle, walkPhase, moving

        For n = 1 To MAX_SHOTS
            If shots(n).active Then
                If InView(shots(n).wx - px, shots(n).wy - py, farY, nearY, halfX, 128) Then
                    DrawSprite shotImg(shots(n).kind), shots(n).wx - px, shots(n).wy - py, _Atan2(shots(n).vy, shots(n).vx) + PI / 2, 55
                End If
            End If
        Next
        DrawSupplies px, py, farY, nearY, halfX, -1
        DrawEnemies px, py, farY, nearY, halfX, -1
        DrawTeeth px, py, farY, nearY, halfX, -1
        DrawFallingBombs px, py
        DrawFireEffects px, py
        DrawDamageSmoke
        DrawCombatHUD px, py, projection
        ' Crosshair
        If aimOK Then
            Line (_MouseX - 10, _MouseY)-(_MouseX - 3, _MouseY), _RGB32(160, 255, 150)
            Line (_MouseX + 3, _MouseY)-(_MouseX + 10, _MouseY), _RGB32(160, 255, 150)
            Line (_MouseX, _MouseY - 10)-(_MouseX, _MouseY - 3), _RGB32(160, 255, 150)
            Line (_MouseX, _MouseY + 3)-(_MouseX, _MouseY + 10), _RGB32(160, 255, 150)
        End If

        ' FPS counter
        frames = frames + 1
        If Timer < fpsTimer Then
            fpsTimer = Timer: frames = 0
        End If
        If Timer - fpsTimer >= 1 Then
            fps = frames: frames = 0: fpsTimer = Timer
        End If
        If waveComplete Or pauseMenu Or hp <= 0 Then
            AudioMotion 0, 0
        Else
            AudioMotion moving, (Abs(turnOmega) > .1)
        End If
        DrawStatus cameraAngle, px, py, fps
        Color _RGB32(160, 255, 150)
        _PrintMode _KeepBackground
        Line (12, 12)-(24 + _PrintWidth("WAVE:" + Str$(waveNum) + "  ENEMIES:" + Str$(aliveCount + pending(1) + pending(2)) + "  SCORE:" + Str$(score)), 36), _RGBA32(0, 0, 0, 179), BF
        Line (12, 12)-(24 + _PrintWidth("WAVE:" + Str$(waveNum) + "  ENEMIES:" + Str$(aliveCount + pending(1) + pending(2)) + "  SCORE:" + Str$(score)), 36), _RGB32(160, 255, 150), B
        _PrintString (16, 16), "WAVE:" + Str$(waveNum) + "  ENEMIES:" + Str$(aliveCount + pending(1) + pending(2)) + "  SCORE:" + Str$(score)
        DrawWaveTimer
        If waveComplete Or (hp <= 0 And deathClock >= 3) Or pauseMenu Then DrawWaveSummary acceptHover, cancelHover, rewardHover
        _Display
    Loop
    AudioMotion 0, 0
Loop
AudioClose
If menuImg < -1 Then _FreeImage menuImg
If crtImg < -1 Then _FreeImage crtImg

For x = 0 To 25
    If terrain(x) < -1 Then _FreeImage terrain(x)
Next
For x = 0 To 60
    If rockImg(x) < -1 Then _FreeImage rockImg(x)
Next
_FreeImage sprBody
_FreeImage sprLeg
_FreeImage sprGun
_FreeImage sprShadow
For x = 0 To 511
    If faceImg(x) < -1 Then _FreeImage faceImg(x)
Next
For k = 1 To 4
    _FreeImage supplyIcon(k)
Next
If craterImg < -1 Then _FreeImage craterImg
If bigCraterImg < -1 Then _FreeImage bigCraterImg
_FreeImage crateImg
_FreeImage miniImg
_FreeImage shotImg(1)
_FreeImage shotImg(2)
For k = 1 To 2
    For n = 0 To 4
        _FreeImage foeImg(k, n)
    Next
Next
System

'$Include:'menu.bi'
'$Include:'walker.bi'

Sub DrawStatus (cam As Single, px As Single, py As Single, fps As Long)
    Line (0, SH - STATUS_H)-(SW - 1, SH - 1), _RGBA32(0, 0, 0, 179), BF
    Line (0, SH - STATUS_H)-(SW - 1, SH - STATUS_H), _RGB32(160, 255, 150)
    _PrintMode _KeepBackground
    Color _RGB32(160, 255, 150)
    _PrintString (12, SH - 24), "STEEL WALKER v0.36"
    _PrintString (245, SH - 24), "W/S MOVE | A/D TURN | LMB MG | RMB GL | B | ESC"
    _PrintString (675, SH - 24), "M MUTE | [ ] VOL"
    _PrintString (850, SH - 24), AudioLabel$ + " | CAM:" + Str$(Int(viewRot + .5) Mod 360)
    Line (230, SH - 25)-(230, SH - 7), _RGB32(160, 255, 150)
    Line (665, SH - 25)-(665, SH - 7), _RGB32(160, 255, 150)
    Line (835, SH - 25)-(835, SH - 7), _RGB32(160, 255, 150)
    Line (1155, SH - 25)-(1155, SH - 7), _RGB32(160, 255, 150)
    Color _RGB32(160, 255, 150)
    _PrintString (1170, SH - 24), "FPS:" + Str$(fps)
End Sub

Sub GenerateSprites
    Dim oldDest As Long, i As Long, j As Long
    Dim x As Long, y As Long, shade As Long, baseShade As Long
    Dim xx As Long, yy As Long
    oldDest = _Dest
    For i = 90 To 200
        faceImg(i) = _NewImage(2, 2, 32)
        _Dest faceImg(i)
        Cls , _RGB32(i, i, i)
        faceImg(i + 256) = _NewImage(2, 2, 32)
        _Dest faceImg(i + 256)
        Cls , _RGB32(Int(i * .22), Int(i * .38), Int(i * .68))
    Next
    sprBody = _NewImage(64, 72, 32)
    _Dest sprBody
    Cls , _RGBA32(0, 0, 0, 0)
    Line (5, 12)-(58, 65), _RGB32(45, 50, 44), BF
    Line (8, 8)-(55, 59), _RGB32(92, 104, 86), BF
    Line (12, 10)-(51, 22), _RGB32(140, 150, 128), BF
    Line (17, 15)-(46, 31), _RGB32(35, 57, 65), BF
    Line (20, 17)-(43, 21), _RGB32(105, 155, 168), BF
    Line (15, 38)-(48, 54), _RGB32(65, 75, 61), BF
    For i = 0 To 3
        Line (19, 40 + i * 4)-(44, 40 + i * 4), _RGB32(35, 42, 34)
    Next

    sprLeg = _NewImage(30, 52, 32)
    _Dest sprLeg
    Cls , _RGBA32(0, 0, 0, 0)
    Line (5, 4)-(24, 46), _RGB32(43, 49, 42), BF
    Line (7, 5)-(22, 32), _RGB32(100, 110, 92), BF
    Line (3, 25)-(26, 49), _RGB32(65, 75, 61), BF
    Line (6, 27)-(23, 36), _RGB32(125, 135, 115), BF

    sprGun = _NewImage(24, 72, 32)
    _Dest sprGun
    Cls , _RGBA32(0, 0, 0, 0)
    Line (8, 2)-(15, 40), _RGB32(42, 47, 43), BF
    Line (9, 3)-(11, 40), _RGB32(110, 118, 105), BF
    Line (3, 31)-(20, 67), _RGB32(55, 65, 52), BF
    Line (5, 33)-(18, 53), _RGB32(115, 125, 105), BF
    Line (2, 57)-(21, 65), _RGB32(40, 47, 39), BF

    sprShadow = _NewImage(110, 90, 32)
    _Dest sprShadow
    Cls , _RGBA32(0, 0, 0, 0)
    _DontBlend
    For yy = 0 To 89
        For xx = 0 To 109
            If ((xx - 55) / 53) ^ 2 + ((yy - 45) / 43) ^ 2 <= 1 Then
                PSet (xx, yy), _RGBA32(0, 0, 0, 75)
            End If
        Next
    Next
    _Blend
    For i = 1 To 2
        shotImg(i) = _NewImage(9, 19, 32)
        _Dest shotImg(i)
        Cls , _RGBA32(0, 0, 0, 0)
        If i = 1 Then
            Line (2, 1)-(6, 16), _RGB32(245, 145, 55), BF
            Line (3, 2)-(5, 10), _RGB32(255, 220, 130), BF
        Else
            Line (3, 2)-(5, 13), _RGB32(255, 240, 150), BF
        End If
    Next
    _Dest oldDest
End Sub

Function GroundY! (screenY As Single)
    GroundY! = screenY / (camSin + screenY * camCos / CAM_D)
End Function

Sub ProjectPoint (wx As Single, wy As Single, wz As Single, outX As Single, outY As Single)
    Dim factor As Single, rx As Single, ry As Single, denom As Single
    rx = wx * rotC + wy * rotS: ry = -wx * rotS + wy * rotC
    denom = CAM_D - ry * camCos - wz * camSin
    If denom < 1 Then denom = 1
    factor = CAM_D / denom
    outX = SW / 2 + factor * rx
    outY = VIEW_CY + factor * (ry * camSin - wz * camCos)
End Sub

Function GroundOffset! (wx As Single, wy As Single)
    GroundOffset! = 0
End Function

Sub DrawElevatedTerrain (px As Single, py As Single, reach As Single, fy As Single, ny As Single, hx As Single)
    Dim ix As Long, iy As Long, ax As Long, bx As Long, ay As Long, by As Long, stepX As Long, stepY As Long
    Dim wx As Single, wy As Single, zz As Single, lev As Long
    ax = Int((px - reach) / TILE): bx = Int((px + reach) / TILE)
    ay = Int((py - reach) / TILE): by = Int((py + reach) / TILE)
    If ax < 0 Then ax = 0
    If ay < 0 Then ay = 0
    If bx >= MAP_SIZE Then bx = MAP_SIZE - 1
    If by >= MAP_SIZE Then by = MAP_SIZE - 1
    stepX = 1: stepY = 1
    If rotS > 0 Then Swap ax, bx: stepX = -1
    If rotC < 0 Then Swap ay, by: stepY = -1
    For iy = ay To by Step stepY
        For ix = ax To bx Step stepX
            wx = ix * TILE - px: wy = iy * TILE - py
            If InView(wx + TILE / 2, wy + TILE / 2, fy, ny, hx, TILE) Then
                DrawTile terrain(world(ix, iy)), wx, wy, 0!
            End If
        Next
    Next
End Sub



Sub DrawTile (img As Long, wx As Single, wy As Single, zz As Single)
    Dim tx(0 To 3) As Single, ty(0 To 3) As Single
    Dim edge As Single
    edge = TILE - 1
    ProjectPoint wx, wy, zz, tx(0), ty(0)
    ProjectPoint wx + TILE, wy, zz, tx(1), ty(1)
    ProjectPoint wx + TILE, wy + TILE, zz, tx(2), ty(2)
    ProjectPoint wx, wy + TILE, zz, tx(3), ty(3)
    _MapTriangle (0, 0)-(edge, 0)-(edge, edge), img To(tx(0), ty(0))-(tx(1), ty(1))-(tx(2), ty(2)), _Dest
    _MapTriangle (0, 0)-(edge, edge)-(0, edge), img To(tx(0), ty(0))-(tx(2), ty(2))-(tx(3), ty(3)), _Dest
End Sub

Sub DrawPart (img As Long, ox As Single, oy As Single, z As Single, ang As Single, cam As Single)
    Dim rx As Single, ry As Single
    rx = ox * Cos(ang) - oy * Sin(ang)
    ry = ox * Sin(ang) + oy * Cos(ang)
    DrawSprite img, rx, ry, ang, z
End Sub

Sub DrawSprite (img As Long, cx As Single, cy As Single, ang As Single, z As Single)
    Dim iw As Single, ih As Single
    Dim vx(0 To 3) As Single, vy(0 To 3) As Single
    Dim tx(0 To 3) As Single, ty(0 To 3) As Single
    Dim i As Long, c As Single, s As Single
    iw = _Width(img) - 1: ih = _Height(img) - 1
    vx(0) = -iw / 2: vy(0) = -ih / 2
    vx(1) = iw / 2: vy(1) = -ih / 2
    vx(2) = iw / 2: vy(2) = ih / 2
    vx(3) = -iw / 2: vy(3) = ih / 2
    c = Cos(ang): s = Sin(ang)
    For i = 0 To 3
        ProjectPoint cx + vx(i) * c - vy(i) * s, cy + vx(i) * s + vy(i) * c, z, tx(i), ty(i)
    Next
    _MapTriangle (0, 0)-(iw, 0)-(iw, ih), img To(tx(0), ty(0))-(tx(1), ty(1))-(tx(2), ty(2)), _Dest
    _MapTriangle (0, 0)-(iw, ih)-(0, ih), img To(tx(0), ty(0))-(tx(2), ty(2))-(tx(3), ty(3)), _Dest
End Sub

Sub DrawCombatHUD (wx As Single, wy As Single, proj As Single)
    Dim bx As Long, hudY As Long, mmx As Long, mmy As Long
    Dim scaleMap As Single, dotX As Single, dotY As Single
    Dim fy As Single, ny As Single, fw As Single, nw As Single
    Dim gridN As Long, tx As Long, ty As Long
    bx = 12: hudY = SH - STATUS_H - 140
    Line (bx, hudY)-(bx + 250, hudY + 128), _RGBA32(0, 0, 0, 179), BF
    Line (bx, hudY)-(bx + 250, hudY + 128), _RGB32(160, 255, 150), B
    _PutImage (bx + 5, hudY + 10)-(bx + 20, hudY + 25), supplyIcon(1)
    DrawMeter bx + 25, hudY + 10, "HP", hp, MAX_HP, _RGB32(255, 80, 80)
    _PutImage (bx + 5, hudY + 39)-(bx + 20, hudY + 54), supplyIcon(2)
    DrawMeter bx + 25, hudY + 39, "FUEL", fuel, MAX_FUEL, _RGB32(255, 255, 255)
    _PutImage (bx + 5, hudY + 68)-(bx + 20, hudY + 83), supplyIcon(3)
    DrawMeter bx + 25, hudY + 68, "AMMO 1", CSng(ammo(1)), 100, _RGB32(160, 255, 150)
    _PutImage (bx + 5, hudY + 97)-(bx + 20, hudY + 112), supplyIcon(4)
    DrawMeter bx + 25, hudY + 97, "AMMO 2", CSng(ammo(2)), 500, _RGB32(160, 255, 150)
    Line (bx, hudY - 32)-(bx + 250, hudY - 5), _RGBA32(0, 0, 0, 179), BF
    Line (bx, hudY - 32)-(bx + 250, hudY - 5), _RGB32(160, 255, 150), B
    Color _RGB32(160, 255, 150)
    _PrintString (bx + 8, hudY - 26), "AIR SUPPORT [B]:" + Str$(airLeft) + "/3"
    If airCount > 0 And Int(airClock * 4) Mod 2 = 0 Then _PrintString (SW / 2 - 88, 48), "AIR STRIKE IN PROGRESS"
    mmx = SW - MINI - 12: mmy = SH - STATUS_H - MINI - 12
    _PutImage (mmx, mmy)-(mmx + MINI - 1, mmy + MINI - 1), miniImg
    Line (mmx - 1, mmy - 1)-(mmx + MINI, mmy + MINI), _RGB32(160, 255, 150), B
    For gridN = 1 To 7
        Line (mmx + gridN * MINI / 8, mmy)-(mmx + gridN * MINI / 8, mmy + MINI - 1), _RGBA32(160, 255, 150, 45)
        Line (mmx, mmy + gridN * MINI / 8)-(mmx + MINI - 1, mmy + gridN * MINI / 8), _RGBA32(160, 255, 150, 45)
    Next
    For ty = 0 To MAP_SIZE - 1
        For tx = 0 To MAP_SIZE - 1
            If toothH(tx, ty) > 0 Then PSet (mmx + (tx + .5) * MINI / MAP_SIZE, mmy + (ty + .5) * MINI / MAP_SIZE), _RGB32(255, 255, 255)
        Next
    Next
    scaleMap = MINI / (MAP_SIZE * TILE)
    dotX = mmx + wx * scaleMap: dotY = mmy + wy * scaleMap
    fy = GroundY(-VIEW_CY): ny = GroundY(SH - STATUS_H - VIEW_CY)
    fw = SW / 2 * (1 - fy * camCos / CAM_D) * scaleMap
    nw = SW / 2 * (1 - ny * camCos / CAM_D) * scaleMap
    MiniEdge dotX, dotY, -fw, fy * scaleMap, fw, fy * scaleMap
    MiniEdge dotX, dotY, -nw, ny * scaleMap, nw, ny * scaleMap
    MiniEdge dotX, dotY, -fw, fy * scaleMap, -nw, ny * scaleMap
    MiniEdge dotX, dotY, fw, fy * scaleMap, nw, ny * scaleMap
    DrawCompass CSng(mmx - MINI / 4 - 10), CSng(mmy + MINI / 2)
    For tx = 1 To MAX_ENEMIES
        If foes(tx).active Then
            ty = mmx + Int(foes(tx).wx * scaleMap)
            gridN = mmy + Int(foes(tx).wy * scaleMap)
            If ty > mmx + MINI - 4 Then ty = mmx + MINI - 4
            If gridN > mmy + MINI - 4 Then gridN = mmy + MINI - 4
            If ty < mmx Then ty = mmx
            If gridN < mmy Then gridN = mmy
            Line (ty, gridN)-(ty + 3, gridN + 3), _RGB32(0, 80, 255), BF
        End If
    Next
    For tx = 1 To SUPPLY_COUNT
        If supplies(tx).active Then
            ty = mmx + Int(supplies(tx).wx * scaleMap)
            gridN = mmy + Int(supplies(tx).wy * scaleMap)
            If ty < mmx + 8 Then ty = mmx + 8
            If ty > mmx + MINI - 10 Then ty = mmx + MINI - 10
            If gridN < mmy + 8 Then gridN = mmy + 8
            If gridN > mmy + MINI - 10 Then gridN = mmy + MINI - 10
            _PutImage (ty - 8, gridN - 8)-(ty + 9, gridN + 9), supplyIcon(supplies(tx).kind)
        End If
    Next
    Line (dotX - 2, dotY - 2)-(dotX + 2, dotY + 2), _RGB32(160, 255, 150), BF
    ' Cardinal directions centered on the minimap frame.
    _PrintMode _KeepBackground
    Line (mmx + MINI / 2 - 6, mmy - 8)-(mmx + MINI / 2 + 5, mmy + 7), _RGB32(0, 0, 0), BF
    Line (mmx + MINI / 2 - 6, mmy + MINI - 8)-(mmx + MINI / 2 + 5, mmy + MINI + 7), _RGB32(0, 0, 0), BF
    Line (mmx - 6, mmy + MINI / 2 - 8)-(mmx + 5, mmy + MINI / 2 + 7), _RGB32(0, 0, 0), BF
    Line (mmx + MINI - 6, mmy + MINI / 2 - 8)-(mmx + MINI + 5, mmy + MINI / 2 + 7), _RGB32(0, 0, 0), BF
    Color _RGB32(255, 255, 255)
    _PrintString (mmx + MINI / 2 - _PrintWidth("N") / 2, mmy - 8), "N"
    Color _RGB32(255, 69, 69)
    _PrintString (mmx + MINI / 2 - _PrintWidth("S") / 2, mmy + MINI - 8), "S"
    Color _RGB32(160, 255, 150)
    _PrintString (mmx - _PrintWidth("W") / 2, mmy + MINI / 2 - 8), "W"
    _PrintString (mmx + MINI - _PrintWidth("E") / 2, mmy + MINI / 2 - 8), "E"
End Sub

Sub DrawMeter (bx As Long, hudY As Long, txt As String, amount As Single, capacity As Single, tint As _Unsigned Long)
    Dim fillW As Long
    _PrintMode _KeepBackground
    Color tint
    _PrintString (bx, hudY), txt
    Line (bx + 58, hudY + 3)-(bx + 164, hudY + 13), tint, B
    fillW = Int(103 * amount / capacity)
    If fillW > 103 Then fillW = 103
    If fillW > 0 Then Line (bx + 60, hudY + 5)-(bx + 59 + fillW, hudY + 11), tint, BF
    _PrintString (bx + 171, hudY), LTrim$(Str$(Int(amount)))
End Sub


Function Blocked% (wx As Single, wy As Single, rad As Single)
    Dim ix As Long, iy As Long, ax As Single, ay As Single
    Blocked% = 0
    For iy = Int((wy - rad) / TILE) To Int((wy + rad) / TILE)
        For ix = Int((wx - rad) / TILE) To Int((wx + rad) / TILE)
            If ix >= 0 And ix < MAP_SIZE And iy >= 0 And iy < MAP_SIZE Then
                If toothH(ix, iy) > 0 Then
                    ax = Abs(wx - (ix + .5) * TILE) - DRAGON_HALF
                    ay = Abs(wy - (iy + .5) * TILE) - DRAGON_HALF
                    If ax < 0 Then ax = 0
                    If ay < 0 Then ay = 0
                    If ax * ax + ay * ay <= rad * rad Then
                        Blocked% = -1
                        Exit Function
                    End If
                End If
            End If
        Next
    Next
End Function

Sub DrawTeeth (px As Single, py As Single, farY As Single, nearY As Single, halfX As Single, foreground As Integer)
    Dim ix As Long, iy As Long, wx As Single, wy As Single, span As Single
    span = Sqr(halfX * halfX + farY * farY)
    If Sqr(halfX * halfX + nearY * nearY) > span Then span = Sqr(halfX * halfX + nearY * nearY)
    For iy = Int((py - span - TILE) / TILE) To Int((py + span + TILE) / TILE)
        For ix = Int((px - span - TILE) / TILE) To Int((px + span + TILE) / TILE)
            If ix >= 0 And ix < MAP_SIZE And iy >= 0 And iy < MAP_SIZE Then
                If toothH(ix, iy) > 0 Then
                    wx = (ix + .5) * TILE - px
                    wy = (iy + .5) * TILE - py
                    If InView(wx, wy, farY, nearY, halfX, TILE) And ((-wx * rotS + wy * rotC > 0) = foreground) Then DrawTooth wx, wy, toothH(ix, iy), toothShade(ix, iy)
                End If
            End If
        Next
    Next
End Sub

Sub DrawTooth (wx As Single, wy As Single, ht As Single, shade As Integer)
    Dim tx(0 To 24) As Single, ty(0 To 24) As Single, dep(0 To 24) As Single
    Dim ord(0 To 31) As Long, depths(0 To 31) As Single
    Dim i As Long, j As Long, f As Long, aa As Long, bb As Long, cc As Long, tmp As Long
    Dim xx As Single, yy As Single, zz As Single, gz As Single, dd As Single
    gz = GroundOffset!(wx, wy)
    For i = 0 To 24
        xx = wx + (i Mod 5 - 2) * DRAGON_HALF / 2
        yy = wy + (i \ 5 - 2) * DRAGON_HALF / 2
        zz = rockZ(shade, i) + gz
        ProjectPoint xx, yy, zz, tx(i), ty(i)
        dep(i) = (-xx * rotS + yy * rotC) * camCos + zz * camSin
    Next
    For f = 0 To 31
        ord(f) = f
        depths(f) = dep(rockA(f)) + dep(rockB(f)) + dep(rockC(f))
    Next
    For i = 1 To 31
        tmp = ord(i): dd = depths(tmp): j = i - 1
        Do While j >= 0
            If depths(ord(j)) <= dd Then Exit Do
            ord(j + 1) = ord(j): j = j - 1
        Loop
        ord(j + 1) = tmp
    Next
    For i = 0 To 31
        f = ord(i): aa = rockA(f): bb = rockB(f): cc = rockC(f)
        If (tx(bb) - tx(aa)) * (ty(cc) - ty(aa)) - (ty(bb) - ty(aa)) * (tx(cc) - tx(aa)) > 0 Then
            _MapTriangle (0, 0)-(1, 0)-(0, 1), rockImg(rockTone(shade, f)) To(tx(aa), ty(aa))-(tx(bb), ty(bb))-(tx(cc), ty(cc)), _Dest
        End If
    Next
End Sub

Function SoilColor~& (gain As Single)
    Dim rr As Long, gg As Long, bb As Long
    rr = soilR * gain: gg = soilG * gain: bb = soilB * gain
    If rr > 255 Then rr = 255
    If gg > 255 Then gg = 255
    If bb > 255 Then bb = 255
    SoilColor~& = _RGB32(rr, gg, bb)
End Function

Sub DrawGroundPebble (cx As Long, cy As Long, rr As Long)
    Dim rowY As Long, spanX As Long, shiftX As Long
    ' Small faceted stones baked into the ground texture, no collision.
    For rowY = -rr To rr
        spanX = Int(rr * .65 + (rr - Abs(rowY)) * .35)
        Line (cx - spanX + 2, cy + rowY + 2)-(cx + spanX + 2, cy + rowY + 2), SoilColor~&(.68)
    Next
    For rowY = -rr To rr
        spanX = Int(rr * .65 + (rr - Abs(rowY)) * .35)
        shiftX = Int(rowY * .25)
        Line (cx - spanX, cy + rowY)-(cx + shiftX, cy + rowY), SoilColor~&(1.22)
        Line (cx + shiftX + 1, cy + rowY)-(cx + spanX, cy + rowY), SoilColor~&(.82)
        If rowY < -rr / 2 Then Line (cx - spanX, cy + rowY)-(cx + spanX, cy + rowY), SoilColor~&(1.35)
    Next
End Sub

Sub GeneratePlanet
    Dim oldDest As Long, i As Long, j As Long, x As Long, y As Long, shade As Long, baseShade As Long
    Dim m As Long, f As Long, aa As Long, bb As Long, cc As Long, peak As Single
    Dim ux As Single, uy As Single, uz As Single, vx As Single, vy As Single, vz As Single
    Dim nx As Single, ny As Single, nz As Single, normLen As Single, gain As Single
    oldDest = _Dest
    planetType = 1 + Int(Rnd * 3)
    Select Case planetType
        Case 1: soilR = 75: soilG = 75: soilB = 75
        Case 2: soilR = 205: soilG = 215: soilB = 225
        Case 3: soilR = 150: soilG = 80: soilB = 40
    End Select
    Dim pebbleCount As Long, pebbleSize As Long, pebbleX As Long, pebbleY As Long
    For i = 0 To 25
        If terrain(i) < -1 Then _FreeImage terrain(i)
        terrain(i) = _NewImage(TILE, TILE, 32)
        _Dest terrain(i)
        Cls , SoilColor~&(1!)
        For j = 1 To 600
            x = Int(Rnd * TILE): y = Int(Rnd * TILE)
            Line (x, y)-(x + 2, y + 1), SoilColor~&(.95 + Rnd * .1), BF
        Next
        Select Case i
            Case 0 To 1: pebbleCount = 0
            Case 2 To 13: pebbleCount = 12
            Case 14 To 17: pebbleCount = 2
            Case 18 To 25: pebbleCount = 5
        End Select
        For j = 1 To pebbleCount
            Select Case i
                Case 2 To 13: pebbleSize = 2 + Int(Rnd * 3)
                Case 14 To 17: pebbleSize = 6 + Int(Rnd * 4)
                Case 18 To 25: pebbleSize = 4 + Int(Rnd * 5)
            End Select
            pebbleX = 15 + Int(Rnd * (TILE - 30))
            pebbleY = 15 + Int(Rnd * (TILE - 30))
            If i >= 14 And i <= 17 Then pebbleX = 25 + (j - 1) * (TILE - 50) + Int(Rnd * 12)
            If i >= 18 Then pebbleX = TILE / 2 - 22 + Int(Rnd * 45): pebbleY = TILE / 2 - 22 + Int(Rnd * 45)
            DrawGroundPebble pebbleX, pebbleY, pebbleSize
        Next
    Next

    For i = 0 To 60
        If rockImg(i) < -1 Then _FreeImage rockImg(i)
        rockImg(i) = _NewImage(2, 2, 32)
        _Dest rockImg(i)
        Cls , SoilColor~&(.7 + i * .01)
    Next
    f = 0
    For y = 0 To 3
        For x = 0 To 3
            aa = y * 5 + x
            If (x + y) Mod 2 = 0 Then
                rockA(f) = aa: rockB(f) = aa + 1: rockC(f) = aa + 6
                rockA(f + 1) = aa: rockB(f + 1) = aa + 6: rockC(f + 1) = aa + 5
            Else
                rockA(f) = aa: rockB(f) = aa + 1: rockC(f) = aa + 5
                rockA(f + 1) = aa + 1: rockB(f + 1) = aa + 6: rockC(f + 1) = aa + 5
            End If
            f = f + 2
        Next
    Next
    For m = 1 To 16
        peak = 40 + Rnd * 50
        For y = 0 To 4
            For x = 0 To 4
                i = y * 5 + x
                rockZ(m, i) = 0
                If x > 0 And x < 4 And y > 0 And y < 4 Then rockZ(m, i) = peak * (.25 + .65 * Rnd)
            Next
        Next
        rockZ(m, 6 + Int(Rnd * 3) + 5 * Int(Rnd * 3)) = peak
        For f = 0 To 31
            aa = rockA(f): bb = rockB(f): cc = rockC(f)
            ux = (bb Mod 5 - aa Mod 5) * DRAGON_HALF / 2
            uy = (bb \ 5 - aa \ 5) * DRAGON_HALF / 2
            uz = rockZ(m, bb) - rockZ(m, aa)
            vx = (cc Mod 5 - aa Mod 5) * DRAGON_HALF / 2
            vy = (cc \ 5 - aa \ 5) * DRAGON_HALF / 2
            vz = rockZ(m, cc) - rockZ(m, aa)
            nx = uy * vz - uz * vy: ny = uz * vx - ux * vz: nz = ux * vy - uy * vx
            normLen = Sqr(nx * nx + ny * ny + nz * nz)
            gain = .7 + .6 * ((-nx * .5 - ny * .5 + nz * .7071) / normLen + 1) / 2
            rockTone(m, f) = Int((gain - .7) * 100 + .5)
            If rockTone(m, f) < 0 Then rockTone(m, f) = 0
            If rockTone(m, f) > 60 Then rockTone(m, f) = 60
        Next
    Next
    _Dest oldDest
    If craterImg < -1 Then _FreeImage craterImg
    If bigCraterImg < -1 Then _FreeImage bigCraterImg
    MakeCrater
    _Dest miniImg
    _DontBlend
    Cls , _RGBA32(0, 0, 0, 179)
    _Blend
    _Dest oldDest
End Sub

Sub NextWave
    Dim wi As Long
    If waveTimedOut Then
        For wi = 1 To MAX_ENEMIES
            foes(wi).active = 0: airMarked(wi) = 0
        Next
        For wi = 1 To MAX_SHOTS: shots(wi).active = 0: Next
        For wi = 1 To MAX_BLASTS: blasts(wi).life = 0: Next
        aliveCount = 0
    End If
    waveElapsed = 0: waveTimedOut = 0
    waveComplete = 0
    waveKills = 0
    waveStartScore = score
    waveNum = waveNum + 1
    pending(1) = 17 + 8 * (waveNum - 1)
    pending(2) = 3 + 2 * (waveNum - 1)
    If hardMode Then
        pending(1) = pending(1) + 17
        pending(2) = pending(2) + 3
    End If
    spawnDelay = 60
    PlaceSupplies
End Sub

Sub MakeEnemies
    Dim prevDest As Long, typ As Long, fr As Long, offY As Long, legA As Long, legB As Long
    Dim tint As _Unsigned Long, shade As _Unsigned Long, hi As _Unsigned Long, dark As _Unsigned Long
    prevDest = _Dest: dark = _RGB32(30, 42, 52)
    For typ = 1 To 2
        tint = _RGB32(130, 197, 237): shade = _RGB32(70, 123, 158): hi = _RGB32(182, 226, 255)
        If typ = 2 Then tint = _RGB32(200, 163, 66): shade = _RGB32(146, 112, 43): hi = _RGB32(243, 215, 124)
        For fr = 0 To 4
            foeImg(typ, fr) = _NewImage(36, 44, 32)
            _Dest foeImg(typ, fr)
            Cls , _RGBA32(0, 0, 0, 0)
            offY = 0: legA = 0: legB = 0
            If fr = 0 Then legA = 4: legB = -3
            If fr = 1 Then legA = -3: legB = 4
            If fr = 2 Then offY = 3
            If fr = 3 Then offY = 7: legA = -2: legB = 2
            Line (10, 29 + offY)-(15, 39 + legA), shade, BF
            Line (20, 29 + offY)-(25, 39 + legB), tint, BF
            Line (8, 37 + legA)-(15, 40 + legA), dark, BF
            Line (20, 37 + legB)-(28, 40 + legB), dark, BF
            Line (6, 20 + offY)-(11, 32 + offY), shade, BF
            Line (10, 20 + offY)-(26, 33 + offY), tint, BF
            Line (11, 21 + offY)-(24, 23 + offY), hi, BF
            FillDisc 18, CSng(12 + offY), 11, shade
            FillDisc 18, CSng(11 + offY), 10, tint
            Line (10, 8 + offY)-(26, 15 + offY), dark, BF
            Line (12, 9 + offY)-(23, 9 + offY), hi
            Line (24, 24 + offY)-(29, 29 + offY), shade, BF
            If fr = 3 Then
                Line (13, 25 + offY)-(34, 28 + offY), dark, BF
            Else
                Line (14, 30 + offY)-(33, 22 + offY), dark
                Line (14, 31 + offY)-(33, 23 + offY), dark
                Line (14, 32 + offY)-(33, 24 + offY), dark
            End If
        Next
    Next
    _Dest prevDest
End Sub

Sub UpdateEnemies (px As Single, py As Single)
    Dim i As Long, j As Long, typ As Long, tries As Long
    Dim ax As Single, ay As Single, dd As Single, stepLen As Single
    Dim xx As Single, yy As Single, reach As Single, hurt As Single
    If spawnDelay > 0 Then spawnDelay = spawnDelay - 1
    If spawnDelay = 0 And pending(1) + pending(2) > 0 Then
        For i = 1 To MAX_ENEMIES
            If foes(i).active = 0 Then
                typ = 1
                If Rnd * (pending(1) + pending(2)) >= pending(1) Then typ = 2
                For tries = 1 To 20
                    xx = 40 + Rnd * (MAP_SIZE * TILE - 80)
                    yy = 40 + Rnd * 80
                    If Not Blocked(xx, yy, 12) Then
                        airMarked(i) = 0
                        foes(i).active = -1: foes(i).kind = typ
                        foes(i).wx = xx: foes(i).wy = yy
                        foes(i).health = typ * 10
                        foes(i).delay = 60 + Int(Rnd * 60)
                        foes(i).phase = Rnd * 6.28
                        foes(i).flash = 0: foes(i).attackTick = 0
                        pending(typ) = pending(typ) - 1
                        Exit For
                    End If
                Next
                spawnDelay = 12
                Exit For
            End If
        Next
    End If
    aliveCount = 0
    For i = 1 To MAX_ENEMIES
        If foes(i).active Then
            If foes(i).flash > 0 Then foes(i).flash = foes(i).flash - 1
            ax = px - foes(i).wx: ay = py - foes(i).wy
            dd = Sqr(ax * ax + ay * ay)
            typ = foes(i).kind
            stepLen = 1.8: reach = 825: hurt = 1
            If typ = 2 Then stepLen = 1.2: reach = 1200: hurt = 10
            If foes(i).attackTick > 0 Then
                foes(i).attackTick = foes(i).attackTick + 1
                If foes(i).attackTick = 16 Then
                    If dd <= reach Then
                        foes(i).flash = 8
                        foes(i).targetX = px: foes(i).targetY = py
                        hp = hp - hurt
                        AudioEffect 5&
                        If hp <= 0 Then hp = 0: acceptReady = 0
                    End If
                    foes(i).delay = 90
                    If typ = 2 Then foes(i).delay = 240
                End If
                If foes(i).delay > 0 And foes(i).attackTick > 16 Then foes(i).delay = foes(i).delay - 1
                If foes(i).attackTick >= 25 Then foes(i).attackTick = 0
            ElseIf dd > reach Then
                xx = foes(i).wx + ax / dd * stepLen
                yy = foes(i).wy + ay / dd * stepLen
                If Not Blocked(xx, foes(i).wy, 12) Then foes(i).wx = xx
                If Not Blocked(foes(i).wx, yy, 12) Then foes(i).wy = yy
                ' Side step if the direct route is blocked.
                If Blocked(xx, yy, 12) Then
                    xx = foes(i).wx + stepLen
                    If xx < MAP_SIZE * TILE - 12 And Not Blocked(xx, foes(i).wy, 12) Then foes(i).wx = xx
                End If
                foes(i).phase = foes(i).phase + PI / 9
            Else
                If foes(i).delay > 0 Then foes(i).delay = foes(i).delay - 1
                If foes(i).delay = 0 Then foes(i).attackTick = 1
            End If
            For j = 1 To MAX_SHOTS
                If shots(j).active Then
                    ax = shots(j).wx - foes(i).wx: ay = shots(j).wy - foes(i).wy
                    If ax * ax + ay * ay < 22 * 22 Then
                        shots(j).active = 0
                        If shots(j).kind = 1 Then
                            Explode shots(j).wx, shots(j).wy
                        Else
                            DamageEnemy i, 10
                        End If
                        If foes(i).active = 0 Then Exit For
                    End If
                End If
            Next
            If foes(i).active Then aliveCount = aliveCount + 1
        End If
    Next
    aliveCount = 0
    For i = 1 To MAX_ENEMIES
        If foes(i).active Then aliveCount = aliveCount + 1
    Next
    If aliveCount = 0 And pending(1) + pending(2) = 0 And hp > 0 And airCount = 0 Then
        waveComplete = -1
        acceptReady = 0
    End If
End Sub

Sub DrawEnemies (px As Single, py As Single, farY As Single, nearY As Single, halfX As Single, frontFlag As Integer)
    Dim i As Long, xx As Single, yy As Single, ang As Single, fr As Long
    For i = 1 To MAX_ENEMIES
        If foes(i).active Then
            xx = foes(i).wx - px: yy = foes(i).wy - py
            If InView(xx, yy, farY, nearY, halfX, 64) Then
                If (-xx * rotS + yy * rotC > 0) = frontFlag Then
                    ang = viewRot * PI / 180
                    fr = 0
                    If Sin(foes(i).phase) > 0 Then fr = 1
                    Select Case foes(i).attackTick
                        Case 1 To 9: fr = 2
                        Case 10 To 15: fr = 3
                        Case 16 To 24: fr = 4
                    End Select
                    DrawInfantry foeImg(foes(i).kind, fr), xx, yy
                End If
            End If
        End If
    Next
End Sub

Sub DrawInfantry (img As Long, xx As Single, yy As Single)
    Dim ax As Single, ay As Single, bx As Single, by As Single, cx As Single, cy As Single, dx As Single, dy As Single
    ProjectPoint xx - 18 * rotC, yy - 18 * rotS, 44!, ax, ay
    ProjectPoint xx + 18 * rotC, yy + 18 * rotS, 44!, bx, by
    ProjectPoint xx + 18 * rotC, yy + 18 * rotS, 0!, cx, cy
    ProjectPoint xx - 18 * rotC, yy - 18 * rotS, 0!, dx, dy
    _MapTriangle (0, 0)-(35, 0)-(35, 43), img To(ax, ay)-(bx, by)-(cx, cy), _Dest
    _MapTriangle (0, 0)-(35, 43)-(0, 43), img To(ax, ay)-(cx, cy)-(dx, dy), _Dest
End Sub

Sub DamageEnemy (idx As Long, dmg As Single)
    If foes(idx).active = 0 Then Exit Sub
    foes(idx).health = foes(idx).health - dmg
    If foes(idx).health <= 0 Then
        AddCrater foes(idx).wx, foes(idx).wy, CSng(16 + Rnd * 6)
        foes(idx).active = 0
        airMarked(idx) = 0
        waveKills = waveKills + 1
        score = score + 10
        If foes(idx).kind = 2 Then score = score + 20
    End If
End Sub

Sub RestoreWalkerPalette
    Dim j As Long, oldDest As Long
    oldDest = _Dest
    For j = 90 To 200
        _Dest faceImg(j + 256)
        Cls , _RGB32(Int(j * .22), Int(j * .38), Int(j * .68))
    Next
    _Dest oldDest
End Sub

Sub BlastVisual (wx As Single, wy As Single)
    SpawnBlast wx, wy, 1!, -1
End Sub

Sub SpawnBlast (wx As Single, wy As Single, blastScale As Single, playSound As Integer)
    Dim i As Long
    If playSound Then AudioEffect 2&
    AddCrater wx, wy, 48 * blastScale
    For i = 1 To MAX_BLASTS
        If blasts(i).life = 0 Then
            blasts(i).wx = wx: blasts(i).wy = wy: blasts(i).life = 96: blasts(i).scaleFactor = blastScale
            Exit For
        End If
    Next
End Sub

Sub Explode (wx As Single, wy As Single)
    Dim i As Long, ax As Single, ay As Single
    BlastVisual wx, wy
    For i = 1 To MAX_ENEMIES
        If foes(i).active Then
            ax = Int(foes(i).wx / TILE) - Int(wx / TILE): ay = Int(foes(i).wy / TILE) - Int(wy / TILE)
            If Abs(ax) <= 1 And Abs(ay) <= 1 Then DamageEnemy i, 40
        End If
    Next
End Sub

Function DamageTier%
    Dim tier As Integer
    tier = Int((MAX_HP - hp) / (MAX_HP / 5))
    If tier < 0 Then tier = 0
    If tier > 4 Then tier = 4
    DamageTier% = tier
End Function

Sub DrawDamageSmoke
    Dim tier As Integer, j As Integer, fr As Integer
    Dim progress As Single, xx As Single, yy As Single, sx As Single, sy As Single
    Dim shade As Long, opacity As Long
    tier = DamageTier%
    If tier = 0 Then Exit Sub
    fr = Int(smokeClock * 10)
    For j = 5 To 0 Step -1
        progress = ((fr + j * 2) Mod 10) / 10
        xx = -rotS * (22 + progress * 28) + rotC * Sin(j * 2.4) * 9
        yy = rotC * (22 + progress * 28) + rotS * Sin(j * 2.4) * 9
        ProjectPoint xx, yy, CSng(42 + progress * 75), sx, sy
        shade = 128 + (j Mod 2) * 52
        opacity = Int(51 * tier * (1 - progress))
        If deathStage = 3 Then opacity = Int(255 * (1 - progress))
        FillDisc sx, sy, CSng(5 + progress * 15), _RGBA32(shade, shade, shade, opacity)
    Next
End Sub

Sub StartAirStrike (px As Single, py As Single)
    Dim tx As Long, ty As Long, i As Long, pick As Long, count As Long
    Dim xx As Single, yy As Single, fy As Single, ny As Single
    Dim candidates(1 To 4096) As Long
    If airLeft = 0 Or airCount > 0 Then Exit Sub
    fy = GroundY(-VIEW_CY): ny = GroundY(SH - STATUS_H - VIEW_CY)
    For ty = 0 To MAP_SIZE - 1
        For tx = 0 To MAP_SIZE - 1
            xx = (tx + .5) * TILE: yy = (ty + .5) * TILE
            If InView(xx - px, yy - py, fy, ny, 0, 0) Then
                count = count + 1: candidates(count) = ty * MAP_SIZE + tx
            End If
        Next
    Next
    If count = 0 Then Exit Sub
    airCount = 16
    If count < airCount Then airCount = count
    For i = 1 To airCount
        pick = 1 + Int(Rnd * count)
        airX(i) = (candidates(pick) Mod MAP_SIZE + .5) * TILE
        airY(i) = (candidates(pick) \ MAP_SIZE + .5) * TILE
        candidates(pick) = candidates(count): count = count - 1
    Next
    For i = 1 To MAX_ENEMIES
        airMarked(i) = 0
        If foes(i).active Then
            If InView(foes(i).wx - px, foes(i).wy - py, fy, ny, 0, 0) Then airMarked(i) = -1
        End If
    Next
    airLeft = airLeft - 1: airIndex = 1: airClock = 0
End Sub

Sub UpdateAirStrike (dt As Double)
    Dim i As Long, j As Long, lastBomb As Long
    If airCount = 0 Then Exit Sub
    airClock = airClock + dt
    Do While airClock >= .5 And airIndex <= airCount
        airClock = airClock - .5
        lastBomb = airIndex + 1
        If lastBomb > airCount Then lastBomb = airCount
        For j = airIndex To lastBomb
            SpawnBlast airX(j), airY(j), 1!, (j = airIndex)
        Next
        For i = 1 To MAX_ENEMIES
            If airMarked(i) And foes(i).active Then
                If lastBomb = airCount Or (i Mod 8) = (airIndex - 1) \ 2 Then DamageEnemy i, 1000
            End If
        Next
        airIndex = lastBomb + 1
    Loop
    If airIndex > airCount Then airCount = 0
End Sub

Sub DrawFallingBombs (px As Single, py As Single)
    Dim j As Long, lastBomb As Long
    Dim xx As Single, yy As Single, zz As Single, sx As Single, sy As Single
    Dim gx As Single, gy As Single, tx As Single, ty As Single, w As Single, h As Single
    If airCount = 0 Then Exit Sub
    lastBomb = airIndex + 1
    If lastBomb > airCount Then lastBomb = airCount
    zz = 600 * (1 - (airClock / .5) ^ 2)
    If zz < 0 Then zz = 0
    For j = airIndex To lastBomb
        xx = airX(j) - px: yy = airY(j) - py
        If InView(xx, yy, GroundY(-VIEW_CY), GroundY(SH - STATUS_H - VIEW_CY), SW, 128) Then
            ProjectPoint xx, yy, 0!, gx, gy
            ProjectPoint xx, yy, zz, sx, sy
            ProjectPoint xx, yy, zz + 30, tx, ty
            h = Abs(sy - ty): If h < 8 Then h = 8
            w = h * .22: If w < 3 Then w = 3
            If gx >= -30 And gx <= SW + 30 And gy >= -30 And gy <= SH Then
                Line (gx - 12, gy - 3)-(gx + 12, gy + 3), _RGBA32(0, 0, 0, 90), BF
            End If
            If sx >= -60 And sx <= SW + 60 And sy >= -60 And sy <= SH + 60 Then
                Line (sx, sy - h)-(sx, sy - h * 2), _RGBA32(180, 180, 180, 90)
                Line (sx - w, sy - h)-(sx + w, sy - h * .72), _RGB32(55, 60, 58), BF
                Line (sx - w * .6, sy - h * .8)-(sx + w * .6, sy - w), _RGB32(135, 140, 138), BF
                FillDisc sx, sy - w, w * .6, _RGB32(135, 140, 138)
                Line (sx - w * .3, sy - h * .65)-(sx - w * .3, sy - w), _RGB32(195, 195, 190)
            End If
        End If
    Next
End Sub

Sub UpdateDestruction (px As Single, py As Single, dt As Double)
    Dim j As Long, oldDest As Long
    airCount = 0
    deathClock = deathClock + dt
    If deathClock > 3 Then deathClock = 3
    smokeClock = smokeClock + dt
    If smokeClock >= 1 Then smokeClock = smokeClock - 1
    For j = 1 To MAX_BLASTS
        If blasts(j).life > 0 Then blasts(j).life = blasts(j).life - 1
    Next
    If deathStage = 0 And deathClock >= .5 Then
        BlastVisual px - rotS * 25, py + rotC * 25
        deathStage = 1
    End If
    If deathStage = 1 And deathClock >= 1 Then
        SpawnBlast px, py, 2!, -1
        deathStage = 2
    End If
    If deathStage = 2 And deathClock >= 1.5 Then
        SpawnBlast px, py, 3!, -1
        deathStage = 3
        oldDest = _Dest
        For j = 90 To 200
            _Dest faceImg(j + 256)
            Cls , _RGB32(Int(j * .12), Int(j * .12), Int(j * .12))
        Next
        _Dest oldDest
    End If
End Sub

Sub DrawFireEffects (px As Single, py As Single)
    Dim i As Long, j As Long, xx As Single, yy As Single
    Dim sx As Single, sy As Single, ex As Single, ey As Single
    Dim ax As Single, ay As Single, rr As Single, aa As Single, progress As Single
    Dim tint As _Unsigned Long
    For i = 1 To MAX_ENEMIES
        If foes(i).active And foes(i).flash > 0 Then
            xx = foes(i).wx - px: yy = foes(i).wy - py
            If InView(xx, yy, GroundY(-VIEW_CY), GroundY(SH - STATUS_H - VIEW_CY), SW, 256) Then
                ProjectPoint xx, yy, CSng(12 + GroundOffset!(xx, yy)), sx, sy
                ProjectPoint foes(i).targetX - px, foes(i).targetY - py, CSng(35 + GroundOffset!(foes(i).targetX - px, foes(i).targetY - py)), ex, ey
                tint = _RGB32(142, 220, 255)
                If foes(i).kind = 2 Then tint = _RGB32(255, 207, 50)
                Line (sx, sy)-(ex, ey), tint
                If foes(i).kind = 2 Then
                    If Abs(ex - sx) > Abs(ey - sy) Then Line (sx, sy + 1)-(ex, ey + 1), tint Else Line (sx + 1, sy)-(ex + 1, ey), tint
                End If
            End If
        End If
    Next
    For i = 1 To MAX_BLASTS
        If blasts(i).life > 0 Then
            xx = blasts(i).wx - px: yy = blasts(i).wy - py
            If InView(xx, yy, GroundY(-VIEW_CY), GroundY(SH - STATUS_H - VIEW_CY), SW, 300) Then
                If blasts(i).life > 72 Then
                    progress = (96 - blasts(i).life) / 24
                    rr = BLAST_RADIUS * (.08 + .92 * progress) * blasts(i).scaleFactor
                    tint = _RGBA32(255, 160, 50, Int(255 * (1 - progress)))
                    ProjectPoint xx + rr, yy, CSng(0 + GroundOffset!(xx, yy)), sx, sy
                    For j = 1 To 32
                        aa = j * 2 * PI / 32
                        ProjectPoint xx + rr * Cos(aa), yy + rr * Sin(aa), CSng(0 + GroundOffset!(xx, yy)), ex, ey
                        Line (sx, sy)-(ex, ey), tint
                        sx = ex: sy = ey
                    Next
                    ProjectPoint xx, yy, CSng(10 + GroundOffset!(xx, yy)), ax, ay
                    If blasts(i).life > 84 Then
                        FillDisc ax, ay, (10 + progress * 35) * blasts(i).scaleFactor, _RGB32(255, 155, 40)
                        FillDisc ax, ay, (5 + progress * 20) * blasts(i).scaleFactor, _RGB32(255, 240, 160)
                    End If
                End If
                If blasts(i).life <= 84 Then
                    progress = (84 - blasts(i).life) / 84
                    For j = 0 To 5
                        aa = j * 2 * PI / 6
                        rr = (8 + progress * 22) * blasts(i).scaleFactor
                        ProjectPoint xx + Cos(aa) * rr, yy + Sin(aa) * rr, CSng(12 + progress * 55 + GroundOffset!(xx, yy)), ax, ay
                        tint = _RGBA32(128 + (j Mod 2) * 52, 128 + (j Mod 2) * 52, 128 + (j Mod 2) * 52, Int(100 * (1 - progress)))
                        FillDisc ax, ay, (5 + progress * 12) * blasts(i).scaleFactor, tint
                    Next
                End If
            End If
        End If
    Next
End Sub

Sub FillDisc (cx As Single, cy As Single, rad As Single, tint As _Unsigned Long)
    Dim rowY As Long, halfWidth As Single
    For rowY = -Int(rad) To Int(rad)
        halfWidth = Sqr(rad * rad - rowY * rowY)
        Line (cx - halfWidth, cy + rowY)-(cx + halfWidth, cy + rowY), tint
    Next
End Sub


Sub MakeSupplies
    Dim prevDest As Long, idx As Long, q As Long
    Dim tint As _Unsigned Long
    prevDest = _Dest
    For idx = 1 To 4
        Select Case idx
            Case 1: tint = _RGB32(255, 80, 80)
            Case 2: tint = _RGB32(255, 255, 255)
            Case Else: tint = _RGB32(160, 255, 150)
        End Select
        supplyIcon(idx) = _NewImage(24, 24, 32)
        _Dest supplyIcon(idx)
        Cls , _RGBA32(0, 0, 0, 0)
        Select Case idx
            Case 1
                Line (9, 3)-(14, 20), tint, BF
                Line (3, 9)-(20, 14), tint, BF
            Case 2
                For q = 3 To 13
                    Line (12 - (q - 3) * .65, q)-(12 + (q - 3) * .65, q), tint
                Next
                FillDisc 12, 14, 7, tint
            Case 3
                Line (6, 8)-(17, 20), tint, BF
                Line (9, 4)-(14, 8), tint, BF
                Line (14, 4)-(20, 4), tint
                Line (20, 4)-(20, 11), tint
            Case 4
                For q = 5 To 19 Step 7
                    Line (q - 2, 8)-(q + 2, 20), tint, BF
                    Line (q, 3)-(q - 2, 8), tint
                    Line (q, 3)-(q + 2, 8), tint
                Next
        End Select
    Next
    crateImg = _NewImage(45, 45, 32)
    _Dest crateImg
    Cls , _RGB32(80, 91, 73)
    _Dest prevDest
End Sub

Sub PlaceSupplies
    Dim idx As Long, j As Long, attempt As Long, tx As Long, ty As Long
    Dim xx As Single, yy As Single, validSpot As Integer
    For idx = 1 To SUPPLY_COUNT
        supplies(idx).active = 0
    Next
    For idx = 1 To SUPPLY_COUNT
        Select Case idx
            Case 1 To 3: supplies(idx).kind = 1
            Case 4: supplies(idx).kind = 2
            Case 5 To 7: supplies(idx).kind = 3
            Case 8: supplies(idx).kind = 4
        End Select
        For attempt = 1 To 4096
            tx = 8 + Int(Rnd * (MAP_SIZE - 16))
            ty = 12 + Int(Rnd * (MAP_SIZE - 14))
            xx = (tx + .5) * TILE: yy = (ty + .5) * TILE
            validSpot = -1
            If Blocked(xx, yy, 32) Then validSpot = 0
            For j = 1 To idx - 1
                If supplies(j).active And supplies(j).wx = xx And supplies(j).wy = yy Then validSpot = 0
            Next
            If validSpot Then
                supplies(idx).wx = xx: supplies(idx).wy = yy
                supplies(idx).active = -1
                Exit For
            End If
        Next
    Next
End Sub

Sub CollectSupplies (wx As Single, wy As Single)
    Dim idx As Long, ax As Single, ay As Single
    For idx = 1 To SUPPLY_COUNT
        If supplies(idx).active Then
            ax = supplies(idx).wx - wx: ay = supplies(idx).wy - wy
            If ax * ax + ay * ay <= 55 * 55 Then
                Select Case supplies(idx).kind
                    Case 1
                        If hp < MAX_HP Then
                            hp = hp + 25: If hp > MAX_HP Then hp = MAX_HP
                            supplies(idx).active = 0
                        End If
                    Case 2
                        If fuel < MAX_FUEL Then
                            fuel = fuel + 50: If fuel > MAX_FUEL Then fuel = MAX_FUEL
                            supplies(idx).active = 0
                        End If
                    Case 3
                        If ammo(1) < 100 Then
                            ammo(1) = ammo(1) + 10: If ammo(1) > 100 Then ammo(1) = 100
                            supplies(idx).active = 0
                        End If
                    Case 4
                        If ammo(2) < 500 Then
                            ammo(2) = ammo(2) + 125: If ammo(2) > 500 Then ammo(2) = 500
                            supplies(idx).active = 0
                        End If
                End Select
                If Not supplies(idx).active Then AudioEffect 6&
            End If
        End If
    Next
End Sub

Sub DrawSupplies (wx As Single, wy As Single, farY As Single, nearY As Single, halfX As Single, frontFlag As Integer)
    Dim idx As Long, j As Long, xx As Single, yy As Single
    Dim sx As Single, sy As Single, ex As Single, ey As Single
    Dim tx(0 To 3) As Single, ty(0 To 3) As Single
    Dim bx(0 To 3) As Single, by(0 To 3) As Single
    Dim tint As _Unsigned Long, q As Long, shade As Long, img As Long
    Dim pulse As Single, ax As Single, ay As Single, cx As Single, cy As Single, dx As Single, dy As Single, ex2 As Single, ey2 As Single
    pulse = 1 + .5 * Sin(2 * PI * supplyPhase)
    tint = _RGB32(Int(73 * pulse), Int(170 * pulse), Int(64 * pulse))
    For idx = 1 To SUPPLY_COUNT
        If supplies(idx).active Then
            xx = supplies(idx).wx - wx: yy = supplies(idx).wy - wy
            If InView(xx, yy, farY, nearY, halfX, 64) And ((-xx * rotS + yy * rotC > 0) = frontFlag) Then
                ProjectPoint xx - 22, yy - 22, CSng(0 + GroundOffset!(xx, yy)), bx(0), by(0)
                ProjectPoint xx + 22, yy - 22, CSng(0 + GroundOffset!(xx, yy)), bx(1), by(1)
                ProjectPoint xx + 22, yy + 22, CSng(0 + GroundOffset!(xx, yy)), bx(2), by(2)
                ProjectPoint xx - 22, yy + 22, CSng(0 + GroundOffset!(xx, yy)), bx(3), by(3)
                ProjectPoint xx - 22, yy - 22, CSng(25 + GroundOffset!(xx, yy)), tx(0), ty(0)
                ProjectPoint xx + 22, yy - 22, CSng(25 + GroundOffset!(xx, yy)), tx(1), ty(1)
                ProjectPoint xx + 22, yy + 22, CSng(25 + GroundOffset!(xx, yy)), tx(2), ty(2)
                ProjectPoint xx - 22, yy + 22, CSng(25 + GroundOffset!(xx, yy)), tx(3), ty(3)
                For j = 0 To 3
                    q = (j + 1) Mod 4
                    If (bx(q) - bx(j)) * (ty(j) - by(j)) - (by(q) - by(j)) * (tx(j) - bx(j)) > 0 Then
                        shade = 90 + (j Mod 2) * 35
                        _MapTriangle (0, 0)-(1, 0)-(0, 1), faceImg(shade) To(bx(j), by(j))-(bx(q), by(q))-(tx(j), ty(j)), _Dest
                        _MapTriangle (0, 0)-(1, 0)-(0, 1), faceImg(shade) To(tx(j), ty(j))-(bx(q), by(q))-(tx(q), ty(q)), _Dest
                    End If
                Next
                DrawSprite crateImg, xx, yy, 0, CSng(25 + GroundOffset!(xx, yy))
                For j = 0 To 3
                    q = (j + 1) Mod 4
                    OutlineEdge tx(j), ty(j), tx(q), ty(q), tint
                    If (bx(q) - bx(j)) * (ty(j) - by(j)) - (by(q) - by(j)) * (tx(j) - bx(j)) > 0 Then
                        OutlineEdge bx(j), by(j), bx(q), by(q), tint
                        OutlineEdge bx(j), by(j), tx(j), ty(j), tint
                        OutlineEdge bx(q), by(q), tx(q), ty(q), tint
                        ax = tx(j) * .75 + tx(q) * .25: ay = ty(j) * .75 + ty(q) * .25
                        cx = tx(j) * .25 + tx(q) * .75: cy = ty(j) * .25 + ty(q) * .75
                        dx = bx(j) * .75 + bx(q) * .25: dy = by(j) * .75 + by(q) * .25
                        ex2 = bx(j) * .25 + bx(q) * .75: ey2 = by(j) * .25 + by(q) * .75
                        img = supplyIcon(supplies(idx).kind)
                        _MapTriangle (0, 0)-(23, 0)-(23, 23), img To(ax, ay)-(cx, cy)-(ex2, ey2), _Dest
                        _MapTriangle (0, 0)-(23, 23)-(0, 23), img To(ax, ay)-(ex2, ey2)-(dx, dy), _Dest
                    End If
                Next
            End If
        End If
    Next
End Sub


Sub OutlineEdge (ax As Single, ay As Single, bx As Single, by As Single, tint As _Unsigned Long)
    Line (ax, ay)-(bx, by), tint
    If Abs(bx - ax) > Abs(by - ay) Then Line (ax, ay + 1)-(bx, by + 1), tint Else Line (ax + 1, ay)-(bx + 1, by), tint
End Sub

Sub DrawWaveSummary (hovered As Integer, cancelHovered As Integer, rewardChoice As Integer)
    Dim tint As _Unsigned Long, msg As String, ri As Integer, lx As Integer, rx As Integer
    tint = _RGB32(160, 255, 150)
    _PrintMode _KeepBackground
    Line (290, 299)-(990, 421), _RGBA32(0, 0, 0, 179), BF
    Line (290, 299)-(990, 421), tint, B
    Color tint
    If pauseMenu Then
        msg = "Back to menu?"
    ElseIf hp <= 0 Then
        msg = "You lost..."
    ElseIf waveTimedOut Then
        msg = "You survived!"
    Else
        msg = "You live!"
    End If
    _PrintString ((SW - _PrintWidth(msg)) / 2, 309), msg
    msg = "WAVE:" + Str$(waveNum) + "  KILLS:" + Str$(waveKills) + "  SCORE:" + Str$(score) + " (+" + LTrim$(Str$(score - waveStartScore)) + ")"
    _PrintString ((SW - _PrintWidth(msg)) / 2, 329), msg
    If pauseMenu Then
        msg = ""
    ElseIf hp <= 0 Then
        msg = "Try again soldier!"
    ElseIf waveTimedOut Then
        msg = "Time limit reached. Choose your 50% reward."
    Else
        msg = "Choose your reward. Next wave is waiting."
    End If
    If Len(msg) > 0 Then _PrintString ((SW - _PrintWidth(msg)) / 2, 349), msg
    If hp <= 0 Then
        DrawSummaryButton 540, 740, "Back to menu", hovered
    ElseIf waveComplete Then
        For ri = 1 To 4
            lx = 306 + (ri - 1) * 170: rx = lx + 158
            Select Case ri
                Case 1: msg = "+" + LTrim$(Str$(RewardAmount&(1))) + " HP"
                Case 2: msg = "+" + LTrim$(Str$(RewardAmount&(2))) + " Fuel"
                Case 3: msg = "+" + LTrim$(Str$(RewardAmount&(3))) + " Grenade"
                Case 4: msg = "+" + LTrim$(Str$(RewardAmount&(4))) + " Ammo"
            End Select
            If RewardAvailable%(ri) Then
                DrawSummaryButton lx, rx, msg, (rewardChoice = ri)
            Else
                Color _RGB32(75, 110, 70)
                Line (lx, 377)-(rx, 407), _RGB32(75, 110, 70), B
                _PrintString ((lx + rx - _PrintWidth(msg)) / 2, 384), msg
            End If
        Next
    Else
        DrawSummaryButton 470, 630, "Accept", hovered
        DrawSummaryButton 650, 810, "Cancel", cancelHovered
    End If
    Color tint
End Sub

Function RewardAvailable% (kind As Integer)
    If hp >= MAX_HP And fuel >= MAX_FUEL And ammo(1) >= 100 And ammo(2) >= 500 Then RewardAvailable% = -1: Exit Function
    Select Case kind
        Case 1: RewardAvailable% = (hp < MAX_HP)
        Case 2: RewardAvailable% = (fuel < MAX_FUEL)
        Case 3: RewardAvailable% = (ammo(1) < 100)
        Case 4: RewardAvailable% = (ammo(2) < 500)
    End Select
End Function

Function RewardAmount& (kind As Integer)
    Dim amount As Long
    Select Case kind
        Case 1: amount = 25
        Case 2: amount = 50
        Case 3: amount = 10
        Case 4: amount = 100
    End Select
    If waveTimedOut Then amount = amount \ 2
    RewardAmount& = amount
End Function

Sub ApplyReward (kind As Integer)
    Select Case kind
        Case 1: hp = hp + RewardAmount&(1): If hp > MAX_HP Then hp = MAX_HP
        Case 2: fuel = fuel + RewardAmount&(2): If fuel > MAX_FUEL Then fuel = MAX_FUEL
        Case 3: ammo(1) = ammo(1) + RewardAmount&(3): If ammo(1) > 100 Then ammo(1) = 100
        Case 4: ammo(2) = ammo(2) + RewardAmount&(4): If ammo(2) > 500 Then ammo(2) = 500
    End Select
End Sub

Sub DrawSummaryButton (leftX As Integer, rightX As Integer, msg As String, hovered As Integer)
    Dim tint As _Unsigned Long
    tint = _RGB32(160, 255, 150)
    If hovered Then
        Line (leftX, 377)-(rightX, 407), tint, BF
        Color _RGB32(0, 0, 0)
    Else
        Line (leftX, 377)-(rightX, 407), tint, B
        Color tint
    End If
    _PrintString ((leftX + rightX - _PrintWidth(msg)) / 2, 384), msg
End Sub


Function InView% (wx As Single, wy As Single, fy As Single, ny As Single, hx As Single, margin As Single)
    Dim rx As Single, ry As Single
    rx = wx * rotC + wy * rotS: ry = -wx * rotS + wy * rotC
    Dim localHalf As Single
    localHalf = SW / 2 * (1 - ry * camCos / CAM_D)
    InView% = (Abs(rx) <= localHalf + margin * 2 And ry >= fy - margin And ry <= ny + margin)
End Function

Sub MiniEdge (cx As Single, cy As Single, ax As Single, ay As Single, bx As Single, by As Single)
    Line (cx + ax * rotC - ay * rotS, cy + ax * rotS + ay * rotC)-(cx + bx * rotC - by * rotS, cy + bx * rotS + by * rotC), _RGB32(160, 255, 150)
End Sub

Sub DrawCompass (cx As Single, cy As Single)
    Dim rr As Single, lng As Single, ux As Single, uy As Single, vx As Single, vy As Single
    Dim tipX As Single, tipY As Single, baseX As Single, baseY As Single, tailX As Single, tailY As Single
    Dim j As Long, frac As Single
    rr = MINI / 4: lng = rr * 2 * .76
    FillDisc cx, cy, rr, _RGBA32(0, 0, 0, 179)
    Circle (cx, cy), rr, _RGB32(160, 255, 150)
    ux = Sin(compassAngle): uy = -Cos(compassAngle): vx = -uy: vy = ux
    tipX = cx + ux * lng / 2: tipY = cy + uy * lng / 2
    baseX = cx + ux * lng * .2: baseY = cy + uy * lng * .2
    tailX = cx - ux * lng / 2: tailY = cy - uy * lng / 2
    Line (cx, cy)-(baseX, baseY), _RGB32(255, 255, 255)
    Line (cx, cy)-(tailX, tailY), _RGB32(255, 69, 69)
    Line (tailX - vx * lng * .03, tailY - vy * lng * .03)-(tailX + vx * lng * .03, tailY + vy * lng * .03), _RGB32(255, 69, 69)
    For j = 0 To Int(lng * .3) + 1
        frac = j / (Int(lng * .3) + 1)
        Line (tipX + (baseX - tipX) * frac - vx * lng * .05 * frac, tipY + (baseY - tipY) * frac - vy * lng * .05 * frac)-(tipX + (baseX - tipX) * frac + vx * lng * .05 * frac, tipY + (baseY - tipY) * frac + vy * lng * .05 * frac), _RGB32(255, 255, 255)
    Next
End Sub

Sub MakeCrater
    Dim oldD As Long
    oldD = _Dest: craterImg = _NewImage(96, 96, 32)
    _Dest craterImg
    _DontBlend
    Cls , _RGBA32(0, 0, 0, 0)
    FillDisc 48, 55, 17, SoilColor~&(.32)
    FillCraterRing 48, 52, 25, 55, 17, SoilColor~&(.54)
    FillCraterRing 48, 49, 33, 52, 25, SoilColor~&(.73)
    FillCraterRing 48, 47, 40, 49, 33, SoilColor~&(.87)
    FillCraterRing 48, 47, 47, 47, 40, SoilColor~&(1)
    bigCraterImg = _NewImage(96, 96, 32)
    _Dest bigCraterImg
    _DontBlend
    Cls , _RGBA32(0, 0, 0, 0)
    ' Bottom of funnel first; each larger ring preserves the inner opening.
    FillDisc 48, 55, 17, SoilColor~&(.32)
    FillCraterRing 48, 52, 25, 55, 17, SoilColor~&(.54)
    FillCraterRing 48, 49, 33, 52, 25, SoilColor~&(.73)
    FillCraterRing 48, 47, 40, 49, 33, SoilColor~&(.87)
    FillCraterRing 48, 47, 47, 47, 40, SoilColor~&(1)
    _Dest craterImg
    _Blend
    _Dest bigCraterImg
    _Blend
    _Dest oldD
End Sub

Sub FillCraterRing (cx As Single, cy As Single, rad As Single, innerY As Single, innerR As Single, tint As _Unsigned Long)
    Dim yy As Long, xx As Long
    For yy = Int(cy - rad) To Int(cy + rad)
        For xx = Int(cx - rad) To Int(cx + rad)
            If (xx - cx) ^ 2 + (yy - cy) ^ 2 <= rad ^ 2 Then
                If (xx - cx) ^ 2 + (yy - innerY) ^ 2 > innerR ^ 2 Then PSet (xx, yy), tint
            End If
        Next
    Next
End Sub

Sub AddCrater (wx As Single, wy As Single, rad As Single)
    craterHead = craterHead Mod MAX_CRATERS + 1
    craters(craterHead).wx = wx: craters(craterHead).wy = wy: craters(craterHead).rad = rad
    If craterCount < MAX_CRATERS Then craterCount = craterCount + 1
End Sub

Sub DrawCraters (px As Single, py As Single, fy As Single, ny As Single, hx As Single)
    Dim layer As Long, img As Long, i As Long, idx As Long, xx As Single, yy As Single, rr As Single
    Dim tx(0 To 3) As Single, ty(0 To 3) As Single
    For layer = 0 To 1
        For i = 1 To craterCount
            idx = (craterHead - craterCount + i - 1 + MAX_CRATERS) Mod MAX_CRATERS + 1
            xx = craters(idx).wx - px: yy = craters(idx).wy - py: rr = craters(idx).rad
            If rr >= 48 Then img = bigCraterImg Else img = craterImg
            If ((layer = 0 And rr < 48) Or (layer = 1 And rr >= 48)) Then
                If InView(xx, yy, fy, ny, hx, rr) Then
                    ' Orient the crater texture to the camera so the bottom stays below the rim.
                    ProjectPoint xx - rr * rotC + rr * rotS, yy - rr * rotS - rr * rotC, CSng(0 + GroundOffset!(xx, yy)), tx(0), ty(0)
                    ProjectPoint xx + rr * rotC + rr * rotS, yy + rr * rotS - rr * rotC, CSng(0 + GroundOffset!(xx, yy)), tx(1), ty(1)
                    ProjectPoint xx + rr * rotC - rr * rotS, yy + rr * rotS + rr * rotC, CSng(0 + GroundOffset!(xx, yy)), tx(2), ty(2)
                    ProjectPoint xx - rr * rotC - rr * rotS, yy - rr * rotS + rr * rotC, CSng(0 + GroundOffset!(xx, yy)), tx(3), ty(3)
                    _MapTriangle (0, 0)-(95, 0)-(95, 95), img To(tx(0), ty(0))-(tx(1), ty(1))-(tx(2), ty(2)), _Dest
                    _MapTriangle (0, 0)-(95, 95)-(0, 95), img To(tx(0), ty(0))-(tx(2), ty(2))-(tx(3), ty(3)), _Dest
                End If
            End If
        Next
    Next
End Sub

Function MainMenu% (bg As Long)
    Dim ready As Integer, helpPage As Integer, hover As Integer, i As Integer
    Dim ky As Long, yy As Long, msg As String, tint As _Unsigned Long
    AudioScene 30
    tint = _RGB32(178, 254, 77)
    LoadRanking
    Do
        _Limit 60
        ky = _KeyHit
        AudioKeys
        Do While _MouseInput
        Loop
        If Not _MouseButton(1) Then ready = -1
        If ky = 27 Then
            If helpPage Then helpPage = 0 Else Exit Function
        End If
        Cls , _RGB32(52, 62, 50)
        If bg < -1 Then _PutImage (0, 0)-(SW - 1, SH - 1), bg
        _PrintMode _KeepBackground
        Color tint
        hover = 0
        For i = 1 To 4
            yy = SH - 171 + (i - 1) * 36
            If Not helpPage Then
                If _MouseX >= 40 And _MouseX <= 390 And _MouseY >= yy And _MouseY <= yy + 28 Then hover = i
            End If
            Select Case i
                Case 1: msg = "New Game - Easy"
                Case 2: msg = "New Game - Hard"
                Case 3: msg = "Help"
                Case 4: msg = "Exit"
            End Select
            MenuButton 40&, yy, 350&, 28&, msg, (hover = i)
        Next
        DrawRanking
        Color tint
        Color tint
        _PrintString (50, 160), "TEN MEGA Productions | Poznan | dec2026 | v0.36"
        If helpPage Then
            hover = 0
            Line (192, 108)-(1087, 611), _RGBA32(0, 0, 0, 217), BF
            Line (192, 108)-(1087, 611), tint, B
            Color tint
            _PrintString (224, 138), "MISSION BRIEFING"
            Line (224, 163)-(1055, 163), tint
            _PrintString (224, 185), "You have been deployed to a distant planet to restore order."
            _PrintString (224, 210), "Local forces disagree."
            _PrintString (224, 250), "Survive enemy waves. Collect supplies. Keep your Steel Walker operational."
            _PrintString (224, 270), "120 seconds per wave. Survive the time limit for half reward."
            _PrintString (224, 290), "CONTROLS"
            _PrintString (224, 320), "W / S         Forward / Reverse"
            _PrintString (224, 345), "A / D         Turn left / right"
            _PrintString (224, 370), "MOUSE         Aim"
            _PrintString (224, 395), "LMB           Rifle"
            _PrintString (224, 420), "RMB           Grenade launcher (3 x 3 tiles)"
            _PrintString (224, 445), "ESC           Pause / Return to menu"
            _PrintString (224, 470), "M             Mute / unmute audio"
            _PrintString (224, 495), "[ / ]         Volume - / + 5%"
            _PrintString (224, 520), "B             Air bombing (3 strikes, 16 bombs each)"
            If _MouseX >= 500 And _MouseX <= 780 And _MouseY >= 550 And _MouseY <= 583 Then hover = 5
            MenuButton 500&, 550&, 280&, 33&, "Accept", (hover = 5)
        End If
        _PutImage (0, 0), crtImg
        _Display
        If ready And _MouseButton(1) Then
            ready = 0
            Select Case hover
                Case 1: hardMode = 0: MainMenu% = -1: Exit Function
                Case 2: hardMode = -1: MainMenu% = -1: Exit Function
                Case 3: helpPage = -1
                Case 4: Exit Function
                Case 5: helpPage = 0
            End Select
        End If
    Loop
End Function

Sub MenuButton (bx As Long, by As Long, bw As Long, bh As Long, msg As String, hovered As Integer)
    Dim tint As _Unsigned Long
    tint = _RGB32(178, 254, 77)
    Line (bx, by)-(bx + bw, by + bh), _RGBA32(0, 0, 0, 204), BF
    If hovered Then
        Line (bx, by)-(bx + bw, by + bh), tint, BF
        Color _RGB32(0, 0, 0)
    Else
        Color tint
    End If
    Line (bx, by)-(bx + bw, by + bh), tint, B
    _PrintString (bx + (bw - _PrintWidth(msg)) / 2, by + (bh - 16) / 2 + 1), msg
End Sub


Sub SaveScore (duration As Double)
    Dim f As Integer, outFile As Integer, userText As String, d As String, stamp As String
    Dim header As String, recordText As String, prefix As String, oldId As String
    Dim legacy As Integer, replaced As Integer, rowNum As Long
    userText = Environ$("USERNAME")
    If Len(userText) = 0 Then userText = "Player"
    d = Date$
    d = Right$(d, 4) + "-" + Left$(d, 2) + "-" + Mid$(d, 4, 2)
    stamp = Time$
    prefix = Chr$(34) + gameId + Chr$(34) + ","
    outFile = FreeFile
    Open "scores.tmp" For Output As #outFile
    Print #outFile, "game_id,username,date,time,score,wave,playtime_sec"
    If _FileExists("scores.csv") Then
        f = FreeFile
        Open "scores.csv" For Input As #f
        If Not EOF(f) Then Line Input #f, header
        legacy = (Left$(header, 8) <> "game_id,")
        Do While Not EOF(f)
            Line Input #f, recordText
            If Len(LTrim$(RTrim$(recordText))) > 0 Then
                rowNum = rowNum + 1
                If legacy Then
                    oldId = "legacy_" + LTrim$(Str$(rowNum))
                    Print #outFile, Chr$(34) + oldId + Chr$(34) + "," + recordText
                ElseIf Left$(recordText, Len(prefix)) = prefix Then
                    If Not replaced Then Write #outFile, gameId, userText, d, stamp, score, waveNum, CLng(Int(duration))
                    replaced = -1
                Else
                    Print #outFile, recordText
                End If
            End If
        Loop
        Close #f
    End If
    If Not replaced Then Write #outFile, gameId, userText, d, stamp, score, waveNum, CLng(Int(duration))
    Close #outFile
    If _FileExists("scores.bak") Then Kill "scores.bak"
    If _FileExists("scores.csv") Then Name "scores.csv" As "scores.bak"
    Name "scores.tmp" As "scores.csv"
End Sub

Sub LoadRanking
    Dim f As Integer, header As String, u As String, d As String, t As String, rowId As String
    Dim hasId As Integer
    Dim a As Long, b As Long, c As Long, i As Integer, j As Integer, rankPos As Integer
    rankCount = 0
    If Not _FileExists("scores.csv") Then Exit Sub
    f = FreeFile
    Open "scores.csv" For Input As #f
    If Not EOF(f) Then Line Input #f, header
    hasId = (Left$(header, 8) = "game_id,")
    Do While Not EOF(f)
        If hasId Then
            Input #f, rowId, u, d, t, a, b, c
        Else
            Input #f, u, d, t, a, b, c
        End If
        rankPos = rankCount + 1
        For i = 1 To rankCount
            If a > ranking(i).points Or (a = ranking(i).points And b > ranking(i).wave) Then rankPos = i: Exit For
        Next
        If rankPos <= 5 Then
            If rankCount < 5 Then rankCount = rankCount + 1
            For j = rankCount To rankPos + 1 Step -1
                ranking(j) = ranking(j - 1)
            Next
            ranking(rankPos).player = u
            ranking(rankPos).dayText = d
            ranking(rankPos).clockText = t
            ranking(rankPos).points = a
            ranking(rankPos).wave = b
            ranking(rankPos).seconds = c
        End If
    Loop
    Close #f
End Sub

Sub DrawRanking
    Dim i As Integer, yy As Long, tint As _Unsigned Long, msg As String, dt As String
    tint = _RGB32(178, 254, 77)
    Line (610, 475)-(1240, 685), _RGBA32(0, 0, 0, 204), BF
    Line (610, 475)-(1240, 685), tint, B
    Color tint
    _PrintString (625, 486), "TOP SCORES"
    _PrintString (625, 515), "#"
    _PrintString (657, 515), "PLAYER"
    _PrintString (785, 515), "DATE & TIME"
    _PrintString (937, 515), "SCORE"
    _PrintString (1041, 515), "WAVE"
    _PrintString (1113, 515), "TIME"
    Line (625, 536)-(1225, 536), tint
    For i = 1 To 5
        yy = 545 + (i - 1) * 26
        _PrintString (625, yy), LTrim$(Str$(i))
        If i <= rankCount Then
            _PrintString (657, yy), Left$(RTrim$(ranking(i).player), 15)
            dt = ranking(i).dayText
            dt = Right$(dt, 2) + "." + Mid$(dt, 6, 2) + "." + Left$(dt, 4) + " " + Left$(ranking(i).clockText, 5)
            _PrintString (785, yy), dt
            _PrintString (937, yy), LTrim$(Str$(ranking(i).points))
            _PrintString (1041, yy), LTrim$(Str$(ranking(i).wave))
            msg = LTrim$(Str$(ranking(i).seconds \ 60)) + ":" + Right$("0" + LTrim$(Str$(ranking(i).seconds Mod 60)), 2)
            _PrintString (1113, yy), msg
        Else
            _PrintString (657, yy), "---"
            _PrintString (785, yy), "---"
            _PrintString (937, yy), "---"
            _PrintString (1041, yy), "---"
            _PrintString (1113, yy), "---"
        End If
    Next
End Sub

Function MakeCRT&
    Dim img As Long, prevDest As Long, yy As Long
    img = _NewImage(SW, SH, 32)
    prevDest = _Dest
    _Dest img
    _DontBlend
    Cls , _RGBA32(0, 0, 0, 0)
    For yy = 0 To SH - 1 Step 4
        Line (0, yy)-(SW - 1, yy), _RGBA32(0, 0, 0, 20)
    Next
    _Blend
    _Dest prevDest
    MakeCRT& = img
End Function

Function MakeMenuImage&
    Dim img As Long, prevDest As Long, idx As Long, rr As Long, gg As Long, bb As Long
    Dim runLen As Long, pix As Long, xx As Long, yy As Long, chunk As Long
    Dim paletteColor(0 To 63) As _Unsigned Long
    Restore MenuPaletteData
    For idx = 0 To 63
        Read rr, gg, bb
        paletteColor(idx) = _RGB32(rr, gg, bb)
    Next
    img = _NewImage(640, 360, 32)
    prevDest = _Dest
    _Dest img
    Restore MenuRunData
    Do While pix < 640 * 360
        Read runLen, idx
        Do While runLen > 0
            xx = pix Mod 640: yy = pix \ 640
            chunk = 640 - xx
            If chunk > runLen Then chunk = runLen
            Line (xx, yy)-(xx + chunk - 1, yy), paletteColor(idx)
            pix = pix + chunk: runLen = runLen - chunk
        Loop
    Loop
    _Dest prevDest
    MakeMenuImage& = img
End Function



Sub AudioInit
    audioBase = 30
    audioOffset = 0
    audioH(0) = _SndOpen(_Embedded$("music"), "memory")
    audioH(1) = _SndOpen(_Embedded$("rifle"), "memory")
    audioH(2) = _SndOpen(_Embedded$("explosion"), "memory")
    audioH(3) = _SndOpen(_Embedded$("engine"), "memory")
    audioH(4) = _SndOpen(_Embedded$("gearbox"), "memory")
    audioH(5) = _SndOpen(_Embedded$("laserhit"), "memory")
    audioH(6) = _SndOpen(_Embedded$("pickup"), "memory")
    AudioVolume
    If audioH(0) > 0 Then _SndLoop audioH(0)
End Sub

Sub AudioScene (basePct As Integer)
    audioBase = basePct
    If audioOffset < -audioBase - 5 Then audioOffset = -audioBase - 5
    If audioOffset > 95 - audioBase Then audioOffset = 95 - audioBase
    AudioVolume
End Sub

Sub AudioVolume
    Dim j As Long, v As Single, musicVol As Single
    audioMusic = audioBase + audioOffset
    If audioMusic < 0 Then audioMusic = 0
    If audioMusic > 95 Then audioMusic = 95
    audioSfx = audioBase + 10 + audioOffset
    If audioSfx < 5 Then audioSfx = 5
    If audioSfx > 100 Then audioSfx = 100
    audioLevel = audioSfx / 100
    v = audioLevel: musicVol = audioMusic / 100
    If audioMuted Then v = 0: musicVol = 0
    For j = 0 To 6
        If audioH(j) > 0 Then
            If j = 0 Then _SndVol audioH(j), musicVol Else _SndVol audioH(j), v
        End If
    Next
    For j = 1 To 32
        If audioVoice(j) > 0 Then _SndVol audioVoice(j), v
    Next
End Sub

Sub AudioKeys
    Dim j As Integer, downNow As Integer
    For j = 1 To 3
        Select Case j
            Case 1: downNow = (_KeyDown(109) Or _KeyDown(77))
            Case 2: downNow = _KeyDown(91)
            Case 3: downNow = _KeyDown(93)
        End Select
        If downNow And Not audioHeld(j) Then
            Select Case j
                Case 1: audioMuted = Not audioMuted
                Case 2
                    If audioMusic > 0 Or audioSfx > 5 Then
                        If audioOffset < -audioBase - 5 Then audioOffset = -audioBase - 5
                        audioOffset = audioOffset - 5
                    End If
                Case 3
                    If audioMusic < 95 Or audioSfx < 100 Then
                        If audioOffset > 95 - audioBase Then audioOffset = 95 - audioBase
                        audioOffset = audioOffset + 5
                    End If
            End Select
            AudioVolume
        End If
        audioHeld(j) = downNow
    Next
End Sub

Sub AudioEffect (effectId As Long)
    Dim j As Long
    If audioMuted Or audioLevel <= 0 Then Exit Sub
    If audioH(effectId) <= 0 Then Exit Sub
    If effectId = 5 Then
        If _SndPlaying(audioH(effectId)) Then Exit Sub
        _SndPlay audioH(effectId)
    Else
        For j = 1 To 32
            If audioVoice(j) > 0 Then
                If Not _SndPlaying(audioVoice(j)) Then
                    _SndClose audioVoice(j)
                    audioVoice(j) = 0
                End If
            End If
            If audioVoice(j) = 0 Then
                audioVoice(j) = _SndCopy(audioH(effectId))
                If audioVoice(j) > 0 Then
                    _SndVol audioVoice(j), audioLevel
                    _SndPlay audioVoice(j)
                End If
                Exit For
            End If
        Next
    End If
End Sub

Sub AudioMotion (driveOn As Integer, turnOn As Integer)
    Dim j As Long, wanted As Integer
    For j = 3 To 4
        If j = 3 Then wanted = driveOn Else wanted = turnOn
        If audioH(j) > 0 Then
            If wanted Then
                If Not _SndPlaying(audioH(j)) Then _SndLoop audioH(j)
            Else
                If _SndPlaying(audioH(j)) Then _SndStop audioH(j)
            End If
        End If
    Next
End Sub

Function AudioLabel$
    If audioMuted Then
        AudioLabel$ = "AUDIO: MUTED"
    Else
        AudioLabel$ = "M:" + LTrim$(Str$(audioMusic)) + "% SFX:" + LTrim$(Str$(audioSfx)) + "%"
    End If
End Function

Sub AudioClose
    Dim j As Long
    For j = 1 To 32
        If audioVoice(j) > 0 Then _SndClose audioVoice(j)
    Next
    For j = 0 To 6
        If audioH(j) > 0 Then _SndClose audioH(j)
    Next
End Sub

Sub DrawWaveTimer
    Dim remain As Long, labelText As String, timerTint As _Unsigned Long
    remain = -Int(-(WAVE_LIMIT - waveElapsed))
    If remain < 0 Then remain = 0
    labelText = "TIME LEFT: " + Right$("0" + LTrim$(Str$(remain \ 60)), 2) + ":" + Right$("0" + LTrim$(Str$(remain Mod 60)), 2)
    timerTint = _RGB32(160, 255, 150)
    If remain <= 15 Then timerTint = _RGB32(255, 80, 80)
    Line (12, 42)-(24 + _PrintWidth(labelText), 66), _RGBA32(0, 0, 0, 179), BF
    Line (12, 42)-(24 + _PrintWidth(labelText), 66), timerTint, B
    Color timerTint
    _PrintString (16, 46), labelText
End Sub
