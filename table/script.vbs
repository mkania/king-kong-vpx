' Kong Pro PT1 | VPX 10.9 | pre-bake playtest
'  _  _____ _   _  ____   _  _____  _   _  ____
' | |/ /_ _| \ | |/ ___| | |/ / _ \| \ | |/ ___|
' | ' / | ||  \| | |  _  | ' / | | |  \| | |  _
' | . \ | || |\  | |_| | | . \ |_| | |\  | |_| |
' |_|\_\___|_| \_|\____| |_|\_\___/|_| \_|\____|
'
'  __  ____   _______ _   _    ___  _____   _____ _____ ____  ____   ___  ____    ___ ____  _        _    _   _ ____
' |  \/  \ \ / /_   _| | | |  / _ \|  ___| |_   _| ____|  _ \|  _ \ / _ \|  _ \  |_ _/ ___|| |      / \  | \ | |  _ \
' | |\/| |\ V /  | | | |_| | | | | | |_      | | |  _| | |_) | |_) | | | | |_) |  | |\___ \| |     / _ \ |  \| | | | |
' | |  | | | |   | | |  _  | | |_| |  _|     | | | |___|  _ <|  _ <| |_| |  _ <   | | ___) | |___ / ___ \| |\  | |_| |
' |_|  |_| |_|   |_| |_| |_|  \___/|_|       |_| |_____|_| \_\_| \_\\___/|_| \_\ |___|____/|_____/_/   \_\_| \_|____/
'
'
'
'*********************************************************************************************************************************
' === TABLE OF CONTENTS  ===
'
' You can quickly jump to a section by searching the four letter tag (ZXXX)
'
'	ZOPT: User Options
'	ZCON: Constants and Global Variables
'	ZDMD: FlexDMD
'	ZTIM: Timers
'	ZINI: Table Initialization and Exiting
' 	ZMAT: General Math Functions
'	ZANI: MISC ANIMATIONS
'	ZDRN: Drain, Trough, and Ball Release
'	ZSCR: Scoring
'	ZKEY: Key Press Handling
'	ZFLP: Flippers
'	ZBMP: Bumpers
'	ZGII: GI
'	ZSLG: Slingshots
'	ZKIC: Kickers, Saucers
' 	ZTRI: Triggers
'	ZTAR: Targets
'	ZSOL: Other Solenoids
'	ZLIS: ROM SoundCommand Listener
'	ZSHA: AMBIENT BALL SHADOWS
'	ZPHY: GNEREAL ADVICE ON PHYSICS
'	ZNFF: FLIPPER CORRECTIONS
' 	ZDMP: RUBBER DAMPENERS
' 	ZBOU: VPW TargetBouncer for targets and posts
'	ZSSC: SLINGSHOT CORRECTION
' 	ZRDT: DROP TARGETS
'	ZRST: STAND-UP TARGETS
' 	ZBRL: BALL ROLLING AND DROP SOUNDS
' 	ZRRL: RAMP ROLLING SFX
' 	ZFLE: FLEEP MECHANICAL SOUNDS
' 	Z3DI: 3D INSERTS
' 	ZFLD: FLUPPER DOMES
' 	ZFLB: FLUPPER BUMPERS
' 	ZTST: Debug Shot Tester
' 	ZQUE: VPIN WORKSHOP ADVANCED QUEUING SYSTEM
'  	ZLOG: ERROR LOGS
' 	ZCRD: Instruction Card Zoom
' 	ZVRR: VR Room / VR Cabinet
'
'*********************************************************************************************************************************

' CONTENT CONTRIBUTION CREDITS
'
' Authors: TheSupremacyCabinet
'
' Thanks to the VPinWorkshop team for creating the basic table as an example from which we started.
'
' Dynamic Ball Shadows: iaakki, apophis, Wylte
' Rubberizer: iaakki
' Target Bouncer: iaakki, wrd1972, apophis
' Flipper and physics corrections: nFozzy, Rothbauerw
' Sound effects package: Fleep
' Ramp rolling sounds: nFozzy
' Lampz: nFozzy
' Bumpers: Flupper
' Flasher domes: Flupper
' 3D inserts: Flupper, Benji
' Drop targets: Rothbauerw
' VR Cabinet & Room: Sixtoe, Flupper, 3rdaxis
' FlexDMD: oqqsan
' Queuing System & Coding Standard: Arelyel
' Error logs: baldgeek
'
'
' NOTES. PLEASE READ
'
' Very early versione of Stern's 2025 of King Kong: Myth of Terror Island
'
'
' CHANGE LOG
'0.1  - First draft of the table
'0.12 - Fixed some issues with the center ramp, the left ramp, and the diverter. The ball should now more easily slide under the center ramp, via the flipper in the top right.
'0.13 - I have rearranged many objects and groups. Small Fix.
'0.14 - Added 3 primitive items: King Kong, Airplane and Spider. Fixed issue with reported number of balls.
'
'

Option Explicit
Const UseVPMModSol = 2
Const UseSolenoids = 1, UseLamps = 0, UseGI = 0, UsePdbLeds = 0   ' PAD: for core.vbs (vpxshadow.py)
Randomize

'*******************************************
'  ZOPT: User Options
'*******************************************


'----- DMD Options -----
Const UseFlexDMD = 0				'0 = no FlexDMD, 1 = enable FlexDMD
Const FlexONPlayfield = False	   'False = off, True=DMD on playfield ( vrroom overrides this )

'----- VR Room -----
Const VRRoomChoice = 0			  ' 1 - Minimal Room, 2 - Ultra Minimal Room

Dim LightLevel : LightLevel = 0.25				' Level of room lighting (0 to 1), where 0 is dark and 100 is brightest
Dim ColorLUT : ColorLUT = 1						' Color desaturation LUTs: 1 to 11, where 1 is normal and 11 is black'n'white
Dim VolumeDial : VolumeDial = 0.8           	' Overall Mechanical sound effect volume. Recommended values should be no greater than 1.
Dim BallRollVolume : BallRollVolume = 0.5   	' Level of ball rolling volume. Value between 0 and 1
Dim RampRollVolume : RampRollVolume = 0.5 		' Level of ramp rolling volume. Value between 0 and 1
Dim StagedFlippers : StagedFlippers = 0         ' Staged Flippers. 0 = Disabled, 1 = Enabled


' Called when options are tweaked by the player.
' - 0: game has started, good time to load options and adjust accordingly
' - 1: an option has changed
' - 2: options have been reseted
' - 3: player closed the tweak UI, good time to update staticly prerendered parts
' Table1.Option arguments are:
' - option name, minimum value, maximum value, step between valid values, default value, unit (0=None, 1=Percent), an optional arry of literal strings
' King Kong Pro 1.01.0. These are VPMU Switch Reference numbers.
Dim ktReady, ktSlots, ktMask, ktQuiet, ktOptos, ktDown(78), ktOff(78), ktHigh(78)
Dim ktTurns(78), ktNext(78), ktStageL, ktStageR, ktL, ktR, ktUL, ktUR
Sub KTStart
    ktSlots = Array(swTrough1,swTrough2,swTrough3,swTrough4,swTrough5,swTrough6)
    ktOptos = Array(37,54,55,56,57,58,59,60,62)
    ktMask = -1 : ktReady = True
    ktStageL = -1 : ktStageR = -1
    On Error Resume Next
    If keyStagedFlipperL & "" <> "" Then ktStageL = StagedLeftFlipperKey
    If keyStagedFlipperR & "" <> "" Then ktStageR = StagedRightFlipperKey
    On Error GoTo 0
    Controller.Switch(21) = False
    PadTroughSync
    UpdateTrough
End Sub
Function KTFlipper(ByVal key, ByVal down)
    KTFlipper = True
    If key=LeftFlipperKey Then
        ktL=down : Controller.Switch(9)=down
    ElseIf key=RightFlipperKey Then
        ktR=down : Controller.Switch(10)=down
    ElseIf key=ktStageL Then
        ktUL=down
    ElseIf key=ktStageR Then
        ktUR=down
    Else
        KTFlipper=False : Exit Function
    End If
    KTLeaves
End Function
Sub KTLeaves
    If Not ktReady Then Exit Sub
    Controller.Switch(13)=CBool(ktUL Or (ktL And (StagedFlippers=0 Or ktStageL=LeftFlipperKey)))
    Controller.Switch(14)=CBool(ktUR Or (ktR And (StagedFlippers=0 Or ktStageR=RightFlipperKey)))
End Sub
' Keep short traversals readable, hold a blocked opto until the last ball clears.
Sub KTEnter(ByVal n, ByVal cue)
    ktDown(n)=ktDown(n)+1
    If ktDown(n)>1 Then Exit Sub
    ktOff(n)=GameTime+24
    If Not ktHigh(n) Then Controller.Switch(n)=True : ktHigh(n)=True
    If cue<>"" Then CKContact cue,n
End Sub
Sub KTExit(ByVal n)
    If ktDown(n)>0 Then ktDown(n)=ktDown(n)-1
    If ktDown(n)>0 Or Not ktHigh(n) Then Exit Sub
    If GameTime>=ktOff(n) Then
        Controller.Switch(n)=False : ktHigh(n)=False
    Else
        KTInputs.Enabled=True
    End If
End Sub
' One close and open per native rotation. Leave a low interval between adjacent turns.
Sub KTTurn(ByVal n, ByVal part)
    If ktTurns(n)=0 And Not ktHigh(n) Then CKContact "spin",n
    ktTurns(n)=ktTurns(n)+1
    KTSpinStep n,GameTime
    KTInputs.Enabled=True
    SoundSpinner part
End Sub
Sub KTSpinStep(ByVal n, ByVal stamp)
    If stamp<ktNext(n) Then Exit Sub
    If ktHigh(n) Then
        Controller.Switch(n)=False : ktHigh(n)=False : ktNext(n)=stamp+16
    ElseIf ktTurns(n)>0 Then
        ktTurns(n)=ktTurns(n)-1
        Controller.Switch(n)=True : ktHigh(n)=True : ktNext(n)=stamp+16
    End If
End Sub
Sub KTInputs_Timer
    Dim n, pending, stamp
    stamp=GameTime : pending=False
    For Each n In ktOptos
        If ktHigh(n) And ktDown(n)=0 Then
            If stamp>=ktOff(n) Then
                Controller.Switch(n)=False : ktHigh(n)=False
            Else
                pending=True
            End If
        End If
    Next
    For Each n In Array(63,71)
        KTSpinStep n,stamp
        If ktTurns(n)>0 Or ktHigh(n) Then pending=True
    Next
    If Not pending Then KTInputs.Enabled=False
End Sub
Sub sw63_Spin : KTTurn 63,sw63 : End Sub
Sub sw71_Spin : KTTurn 71,sw71 : End Sub
Sub sw46_Hit : vpmTimer.PulseSw 46 : End Sub
Sub swTrough6_Hit : UpdateTrough : End Sub
Sub swTrough6_UnHit : UpdateTrough : End Sub
Sub Drain_Hit
    CKContact "drain",0
    RandomSoundDrain Drain
    vpmTimer.AddTimer 500, "Drain.kick 57, 20'"
End Sub
Sub PadTroughSync
    Dim k, mask, bit
    If Not ktReady Then Exit Sub
    mask=0
    For k=0 To 5
        If ktSlots(k).BallCntOver>0 Then mask=mask Or (2^k)
    Next
    If ktMask=mask Then Exit Sub
    For k=0 To 5
        bit=2^k
        If ktMask=-1 Or ((ktMask Xor mask) And bit)<>0 Then Controller.Switch(20-k)=((mask And bit)<>0)
    Next
    ktMask=mask
End Sub
Sub PadTroughAgain
    ktMask=-1 : PadTroughSync
End Sub
Sub PadTroughSyncLater(a) : PadTroughSync : End Sub
Sub UpdateTrough
    If Not ktReady Then Exit Sub
    UpdateTroughTimer.Interval=300 : UpdateTroughTimer.Enabled=True
    PadTroughSync
End Sub
Sub UpdateTroughTimer_Timer
    Dim k
    UpdateTroughTimer.Enabled=False
    For k=0 To 4
        If ktSlots(k).BallCntOver=0 And ktSlots(k+1).BallCntOver>0 Then ktSlots(k+1).Kick 57,10
    Next
    vpmTimer.AddTimer 100,"PadTroughSyncLater"
End Sub
Sub PadTroughOut(e)
    CKCoil 1,e
    If e And swTrough1.BallCntOver>0 Then
        swTrough1.Kick 90,10
        RandomSoundBallRelease swTrough1
        UpdateTrough
    End If
End Sub
Sub KTCapture(ByVal hole,ByVal n)
    Controller.Switch(n)=True
    WireRampOff
    PlaySoundAt "fx_kicker_enter",hole
    SoundSaucerLock
End Sub
Sub KTEject(ByVal hole,ByVal power)
    If hole.BallCntOver<1 Then Exit Sub
    SoundSaucerKick 1,hole
    hole.Kick 0,power,1.5
End Sub
Sub Kicker1_Hit : KTCapture Kicker1,70 : End Sub
Sub Kicker1_UnHit : Controller.Switch(70)=False : End Sub
Sub Kicker2_Hit : KTCapture Kicker2,38 : End Sub
Sub Kicker2_UnHit : Controller.Switch(38)=False : End Sub

Sub PadCaveMade_Hit : KTEnter 37,"cave" : End Sub
Sub PadCaveMade_UnHit : KTExit 37 : End Sub

Sub sw54_Hit : KTEnter 54,"ramp" : End Sub
Sub sw54_UnHit : KTExit 54 : End Sub

Sub PadLeftOrbit_Hit : KTEnter 55,"orbit" : End Sub
Sub PadLeftOrbit_UnHit : KTExit 55 : End Sub

Sub sw56_Hit : KTEnter 56,"ramp" : End Sub
Sub sw56_UnHit : KTExit 56 : End Sub

Sub sw57_Hit : KTEnter 57,"ramp" : End Sub
Sub sw57_UnHit : KTExit 57 : End Sub

Sub sw58_Hit : KTEnter 58,"" : End Sub
Sub sw58_UnHit : KTExit 58 : End Sub

Sub PadUTurn_Hit : KTEnter 62,"uturn" : End Sub
Sub PadUTurn_UnHit : KTExit 62 : End Sub

' Temple / Bronze share one gate, solver and VPMU identity.
Dim ktTemple, ktStudio, ktDisc, ktFrame, ktOcc, ktCurve, ktTex(1), ktLast, ktStill
ktTemple=True : ktStudio=True : ktLast=-100
ktCurve=Array(-8,0,10,20,30,35,40,50,62,75)
Sub KTLoadArt
    ktOcc=Array(KTShadow0,KTShadow1)
    ktTex(0)=-1 : ktTex(1)=-1
    If Version>=10900 Then
        KTArchShadow.AddBlendMode=2
        KTShadow0.AddBlendMode=2 : KTShadow1.AddBlendMode=2
    End If
    KTStyle ktTemple,ktStudio
End Sub
Sub KTSwapLighting
    Dim prefix
    prefix=""
    If Not ktTemple Then prefix="Bronze"
    If BakeGI155.ImageA=prefix & "Bake_GI155" Then Exit Sub
    BakeGI151.ImageA=prefix & "Bake_GI151"
    BakeGI152.ImageA=prefix & "Bake_GI152"
    BakeGI155.ImageA=prefix & "Bake_GI155"
    BakeUpper155.ImageA=prefix & "Bake_Upper155"
    BakeCore151.ImageA=prefix & "Bake_Core151"
    BakeCore152.ImageA=prefix & "Bake_Core152"
    BakeCore155.ImageA=prefix & "Bake_Core155"
    BakeFlash166.ImageA=prefix & "Bake_Flash166Temple"
    BakeFlash167.ImageA=prefix & "Bake_Flash167Pit"
    BakeFlash169.ImageA=prefix & "Bake_Flash169LSpin"
    BakeFlash170.ImageA=prefix & "Bake_Flash170RSpin"
    BakeFlash171.ImageA=prefix & "Bake_Flash171Gong"
    BakeFlash172.ImageA=prefix & "Bake_Flash172Cave"
    BakeFlash176.ImageA=prefix & "Bake_Flash176Train"
    BakeFlash179.ImageA=prefix & "Bake_Flash179River"
    BkHwDirty
End Sub
Sub KTFinish(ByVal part,ByVal baseMap,ByVal toy)
    If ktStudio Then
        part.Material="Studio" & toy
        part.NormalMap="Studio" & toy & "N"
        If bkOn Then part.Image="Studio" & toy Else part.Image=baseMap
    Else
        part.Material="KKToy" : part.NormalMap="" : part.Image=baseMap
    End If
End Sub
Sub KTStyle(ByVal temple, ByVal studio)
    ktTemple=CBool(temple) : ktStudio=CBool(studio)
    If ktTemple Then GbGravity=314.536 Else GbGravity=324.4
    If Not IsArray(ktOcc) Then Exit Sub
    Dim reopen
    reopen=Not DisableStaticPreRendering
    If reopen Then DisableStaticPreRendering=True
    GongDisc.Visible=Not ktTemple : GongFrame.Visible=Not ktTemple
    TempleDisc.Visible=ktTemple : TempleFrame.Visible=ktTemple : TempleYoke.Visible=ktTemple
    If ktTemple Then
        Set ktDisc=TempleDisc : Set ktFrame=TempleFrame
    Else
        Set ktDisc=GongDisc : Set ktFrame=GongFrame
    End If
    KTSwapLighting
    MtLook
    If bkOn Then TempleFrame.Image="StudioTempleStone" Else TempleFrame.Image="TempleAtlas"
    KTFinish Primitive024,"KingKong","Kong"
    KTFinish KongArmL,"KingKong","Kong"
    KTFinish KongArmR,"KingKong","Kong"
    KTFinish Primitive046,"Plane","Plane"
    KTFinish SpiderMesh,"Spider","Spider"
    ktFrame.EnableStaticRendering=Not wxActive
    ktLast=-100
    KTArchShadow.Visible=(ktTemple And bkOn<>0)
    KTShadow0.Visible=KTArchShadow.Visible : KTShadow1.Visible=KTArchShadow.Visible
    If reopen Then DisableStaticPreRendering=False
End Sub
Function KTIndex(ByRef knots,ByVal x)
    Dim k
    k=0
    Do While k<UBound(knots)-1
        If x<=knots(k+1) Then Exit Do
        k=k+1
    Loop
    KTIndex=k
End Function
Sub KTProject
    If Not ktTemple Or bkOn=0 Then Exit Sub
    Dim k,f,j,slot,w,g
    g=.10+.065*bkLvl(2)+.055*bkLvl(11)
    If wxActive Then g=g*.69
    If Abs(g-ktLast)<.001 And Abs(GongAng)<.001 And ktTex(0)=0 And ktTex(1)=1 And ktStill Then Exit Sub
    ktStill=(Abs(GongAng)<.001) : ktLast=g : KTArchShadow.IntensityScale=.55*g
    k=KTIndex(ktCurve,GongAng)
    f=(GongAng-ktCurve(k))/(ktCurve(k+1)-ktCurve(k))
    For j=0 To 1
        slot=(k+j) Mod 2
        If ktTex(slot)<>k+j Then
            ktOcc(slot).ImageA="TempleOcc" & (k+j)
            ktTex(slot)=k+j
        End If
        If j=0 Then w=1-f Else w=f
        ktOcc(slot).IntensityScale=1-(1-g*.87)^w
    Next
End Sub
' Matching receiver surfaces use the same pivot and orientation as the solid dish.
Dim mtFace, mtAngles, mtTex(3), mtOp(3), mtTone, mtAt, mtBump, mtLastT
Sub MtLook
    Dim p,i
    mtFace=Array(MtFace0,MtFace1,MtFace2,MtFace3)
    mtAngles=Array(-8,-4,0,5,10,15,20,25,30,35,40,46,52,59,67,75)
    For Each p In Array(GongFillL,GongFillR,GongGlint0,GongGlint1,GongGlint2,GongGlint3,GongGlint4,GongGlow,WxLip,WxAura)
        p.Visible=Not ktTemple
    Next
    If ktTemple Then WxCleft.ImageA="MtPortal" Else WxCleft.ImageA="WxCleftTex"
    wxFacePos=999 : mtAt=999 : mtTone=-1 : mtBump=0 : mtLastT=GameTime
    For i=0 To 3
        mtFace(i).Visible=ktTemple
        mtFace(i).Opacity=0
        mtTex(i)=-1 : mtOp(i)=0
    Next
    For i=0 To 5 : usTex(i)=-1 : Next
    usIx=0
End Sub

Sub MtFaceLight(ByVal flash,ByVal strike,ByVal breath,ByVal heat)
    Dim idx,i,j,slot,wt,f,rx,ry,rz,ink,level,art,amt,elapsed,k
    If Not IsArray(mtFace) Then Exit Sub
    elapsed=GameTime-mtLastT : mtLastT=GameTime
    If elapsed<0 Or elapsed>350 Then mtBump=0 Else mtBump=mtBump*Exp(-elapsed/65)
    If mtStopLoad>mtBump Then mtBump=mtStopLoad
    idx=KTIndex(mtAngles,GongAng)
    f=(GongAng-mtAngles(idx))/(mtAngles(idx+1)-mtAngles(idx))
    If kgLook=1 Then ink=kgGFillCG(heat) Else ink=RGB(255,213,149)
    If GongAng<>mtAt Then
        rx=TempleDisc.RotX : ry=TempleDisc.RotY : rz=TempleDisc.RotZ
        For i=0 To 3
            mtFace(i).RotX=rx : mtFace(i).RotY=ry : mtFace(i).RotZ=rz
        Next
        mtAt=GongAng
    End If
    art=0
    If wxActive Then art=.19*strike+.095*mtSpeed*mtStrike+.11*mtBump+.055*mtReturn
    For i=0 To 1
        level=kgGOpt*skLimit*(.22*kgGLv(i)*(1+.4*breath)+.17*flash+.075*strike+art)
        If prStage>0 Then level=level*(.52+.48*prDirect)
        If level>.28 Then level=.28
        For j=0 To 1
            k=idx+j : slot=i*2+(k Mod 2)
            If j=0 Then wt=1-f Else wt=f
            amt=Round(level*wt*100,2)
            If mtTone<>ink Then mtFace(slot).Color=ink
            If amt>0 And mtTex(slot)<>k Then
                mtFace(slot).Image="MtGold" & i & "_" & k
                mtTex(slot)=k
            End If
            If amt<>mtOp(slot) Then mtFace(slot).Opacity=amt : mtOp(slot)=amt
        Next
    Next
    mtTone=ink
End Sub
Function MtAperture(ByVal a)
    ' Normalized light reaching the lower playfield through the moving aperture.
    Dim t
    t=(a+8)*.5
    If t<0 Then t=0
    If t>41 Then t=41+(a-74)
    If t>=42 Then MtAperture=1 : Exit Function
    Dim k : k=Int(t)
    MtAperture=mtOpen(k)+(mtOpen(k+1)-mtOpen(k))*(t-k)
End Function
Dim mtOpen : mtOpen=Array(0.29785,0.23875,0.18390,0.13619,0.09598,0.06393,0.03925,0.02132,0.00909,0.00191,0.00000,0.00353,0.01227,0.02600,0.04587,0.07424,0.11434,0.17119,0.25227,0.35755,0.48257,0.62071,0.75011,0.86368,0.94448,0.99414,1.00000,1.00000,1.00000,1.00000,1.00000,1.00000,1.00000,1.00000,1.00000,1.00000,1.00000,1.00000,1.00000,1.00000,1.00000,1.00000,1.00000)


Dim dspTriggered : dspTriggered = False
Sub Table1_OptionEvent(ByVal eventId)
	If eventId = 1 And Not dspTriggered Then dspTriggered = True : DisableStaticPreRendering = True : End If

	' Color Saturation
    ColorLUT = Table1.Option("Color Saturation", 1, 11, 1, 1, 0, _
		Array("Normal", "Desaturated 10%", "Desaturated 20%", "Desaturated 30%", "Desaturated 40%", "Desaturated 50%", _
        "Desaturated 60%", "Desaturated 70%", "Desaturated 80%", "Desaturated 90%", "Black 'n White"))
	if ColorLUT = 1 Then Table1.ColorGradeImage = ""
	if ColorLUT = 2 Then Table1.ColorGradeImage = "colorgradelut256x16-10"
	if ColorLUT = 3 Then Table1.ColorGradeImage = "colorgradelut256x16-20"
	if ColorLUT = 4 Then Table1.ColorGradeImage = "colorgradelut256x16-30"
	if ColorLUT = 5 Then Table1.ColorGradeImage = "colorgradelut256x16-40"
	if ColorLUT = 6 Then Table1.ColorGradeImage = "colorgradelut256x16-50"
	if ColorLUT = 7 Then Table1.ColorGradeImage = "colorgradelut256x16-60"
	if ColorLUT = 8 Then Table1.ColorGradeImage = "colorgradelut256x16-70"
	if ColorLUT = 9 Then Table1.ColorGradeImage = "colorgradelut256x16-80"
	if ColorLUT = 10 Then Table1.ColorGradeImage = "colorgradelut256x16-90"
	if ColorLUT = 11 Then Table1.ColorGradeImage = "colorgradelut256x16-100"

    ' Sound volumes
    SilkOptions
    VolumeDial = Table1.Option("Mech Volume", 0, 1, 0.01, 0.8, 1)
    BallRollVolume = Table1.Option("Ball Roll Volume", 0, 1, 0.01, 0.5, 1)
	RampRollVolume = Table1.Option("Ramp Roll Volume", 0, 1, 0.01, 0.5, 1)

	' Room brightness
'	LightLevel = Table1.Option("Table Brightness (Ambient Light Level)", 0, 1, 0.01, .5, 1)
	LightLevel = NightDay/100
'	SetRoomBrightness LightLevel   'Uncomment this line for lightmapped tables.

    ' Staged Flippers
    StagedFlippers = Table1.Option("Staged Flippers", 0, 1, 1, 0, 0, Array("Disabled", "Enabled"))
    Spike2StagedFlippers = (StagedFlippers = 1)
    KTLeaves

	' KK ramps: refraction option (as the optimized Fish Tales VPW)
	RampRefractionOpt = Table1.Option("Refraction Probe Setting", 0, 3, 1, 3, 0, Array("No Refraction (best performance)", "Roughness 0 (improved performance)", "Ramp Only Full (balanced)", "Full Refraction (best visuals)"))
	SetRampRefraction RampRefractionOpt

	' KK GI colour option (coloured GI, as Wizard School), the lighting look, expression lights (Stranger Things)
	KGIColour Table1.Option("GI Colour", 0, 2, 1, 0, 0, Array("Stern white LED", "Warm bulbs", "Island (themed)"))
	CKOption Table1.Option("Lighting", 0, 3, 1, 1, 0, Array("King Kong", "King Kong CinemaGI", "VPW Congo", "VPW Congo CinemaGI"))
	SilkGrade ckChosen
	KGIGongOpt Table1.Option("Gong Light", 0, 2, 1, 1, 0, Array("Off", "Subtle", "Full"))
	BkOption Table1.Option("Bake Lighting", 0, 1, 1, 1, 0, Array("Off", "On"))
	CabOption Table1.Option("Cabinet Light", 0, 2, 1, 1, 0, Array("Off", "Dark wood", "Brushed steel"))
    KTStyle Table1.Option("Gong", 0, 1, 1, 0, 0, Array("Bronze", "Temple")), _
        Table1.Option("Figure Finish", 0, 1, 1, 1, 0, Array("Full C", "Studio"))
    KKPlaneOption Table1.Option("Plane Wobble", 0, 1, 1, 1, 0, Array("Off", "On"))
	CabRailOption Table1.Option("Side Rails", 0, 1, 1, 1, 0, Array("Metal", "Red powder coat"))
	PhysOption Table1.Option("Physics", 0, 1, 1, 1, 0, Array("Kong (as built)", "VPW Modern Stern"))
	KXOption Table1.Option("Expression Lights", 0, 1, 1, 0, 0, Array("Off", "On")), _
		Table1.Option("Expression Light Brightness", 0.3, 1.5, 0.1, 1, 1)

	If eventId = 3 And dspTriggered Then dspTriggered = False : DisableStaticPreRendering = False : End If
End Sub

Dim RampRefractionOpt : RampRefractionOpt = 2
Sub SetRampRefraction(Opt)   ' KK ramps: refraction option
	On Error Resume Next
	ClearRamp.Material = "ClearRampFT" : ClearRampEdges.Material = "ClearRampEdgesFT"
	Select Case Opt
		Case 0: ClearRamp.RefractionProbe = "" : ClearRampEdges.RefractionProbe = ""
			ClearRamp.Material = "ClearRampFT_HO" : ClearRampEdges.Material = "ClearRampEdgesFT_HO"
		Case 1: ClearRamp.RefractionProbe = "Plastic0" : ClearRampEdges.RefractionProbe = "PlasticEdges0"
		Case 2: ClearRamp.RefractionProbe = "Plastic" : ClearRampEdges.RefractionProbe = "PlasticEdges0"
		Case 3: ClearRamp.RefractionProbe = "Plastic" : ClearRampEdges.RefractionProbe = "PlasticEdges"
	End Select
	On Error Goto 0
End Sub


'*******************************************
'  ZCON: Constants and Global Variables
'*******************************************

Const UsingROM = False					'The UsingROM flag is to indicate code that requires ROM usage. Mostly for instructional purposes only.

Const BallSize = 50						'Ball diameter in VPX units; must be 50
Const BallMass = 1						'Ball mass must be 1
Const tnob = 6							'Total number of balls the table can hold
Const lob = 0							'Locked balls
' The game code (ROM set). With KongRom = "" the table uses 1.03 when VPMU knows it and its zip is there,
' otherwise 1.01. To always use one set, name it here, e.g. KongRom = "kkong_101h".
Const KongRom = ""
Dim cGameName
cGameName = "kkong_101h"
Const B2ScGameName = "kingkong_moti"   ' the backglass and DOF name
Const Spike2UseVPMU = True

'Detect if VPX is rendering in VR and then make sure the VR Room Chioce is used
Dim VRRoom
If RenderingMode = 2 Then
	VRRoom = VRRoomChoice
Else
	VRRoom = 0
End If

Dim tablewidth
tablewidth = Table1.width
Dim tableheight
tableheight = Table1.height
Dim BIP							 'Balls in play
BIP = 0
Dim BIPL							'Ball in plunger lane
BIPL = False

Dim PlayersScore(4)
Dim CurrentPlayer
Dim IsRiverDiverterUp: IsRiverDiverterUp = False
Dim RiverDiverterIsMoved: RiverDiverterIsMoved = False
Dim RiverDiverterStep: RiverDiverterStep = 0

Dim nBallLockKKMultiball: nBallLockKKMultiball = 0 											'Numero di palle bloccate per il multiball King Kong
Dim isKKMultiball: isKKMultiball = False 													'Se l'evento multiball di King Kong ÃƒÆ’Ã‚Â¨ avviato
Dim LightLockBalls: LightLockBalls = Array(LightLockBall1, LightLockBall2, LightLockBall3) 	'Luci accese per il blocco palla
Dim MaxBallsForKKMBInGame: MaxBallsForKKMBInGame = 3										'Numero massimo di palle in gioco durante il multuball King Kong
Dim BallInPlunger: BallInPlunger = False													'Se la palla tocca il plunger
Dim BallSave: BallSave = False
Dim StartJackpot: StartJackpot = False

Dim queue						   'Main queue system via vpwQueueManager
Set queue = New vpwQueueManager

Dim FlexScenes(100)				 'Array of FlexDMD scenes

'*******************************************
'  ZDMD: FlexDMD
'*******************************************
'
' DMDTimer @17ms
' StartFlex with the intro @ Table1_Init
' Startgame ( KeyDown : PlungerKey ) calls the Game DMD to start if intro is on
' Make a copy of VPWExampleTableDMD folder, rename and paste into Visual Pinball\Tables\"InsertTableNameDMD"
' Update .ProjectFolder = ".\VPWExampleTableDMD\" to DMD folder name from previous step
' Update DMDTimer_Timer Sub to allow DMD to update remaining balls and credit: find ("Ball") and ("Credit")

' Commands :
'	 DMDBigText "LAUNCH",77,1  : display text instead of score : "text",frames(x17ms),effect  0=solid 1=blink
'	DMDBGFlash=15 : will light up background with new image for xx frames
'	DMDFire=Flexframe+50  : will animate the font for 50 frames
'
' For another demo, see the following from the FlexDMD developer:
'   https://github.com/vbousquet/flexdmd/tree/master/FlexDemo


Dim FlexDMD	 'This is the FlexDMD object
Dim FlexMode	'This is use for specifying the state of the DMD
Dim FlexFrame   'This is the current Frame count. It increments every time DMDTimer_Timer is run

Const FlexDMD_RenderMode_DMD_GRAY = 0, _
FlexDMD_RenderMode_DMD_GRAY_4 = 1, _
FlexDMD_RenderMode_DMD_RGB = 2, _
FlexDMD_RenderMode_SEG_2x16Alpha = 3, _
FlexDMD_RenderMode_SEG_2x20Alpha = 4, _
FlexDMD_RenderMode_SEG_2x7Alpha_2x7Num = 5, _
FlexDMD_RenderMode_SEG_2x7Alpha_2x7Num_4x1Num = 6, _
FlexDMD_RenderMode_SEG_2x7Num_2x7Num_4x1Num = 7, _
FlexDMD_RenderMode_SEG_2x7Num_2x7Num_10x1Num = 8, _
FlexDMD_RenderMode_SEG_2x7Num_2x7Num_4x1Num_gen7 = 9, _
FlexDMD_RenderMode_SEG_2x7Num10_2x7Num10_4x1Num = 10, _
FlexDMD_RenderMode_SEG_2x6Num_2x6Num_4x1Num = 11, _
FlexDMD_RenderMode_SEG_2x6Num10_2x6Num10_4x1Num = 12, _
FlexDMD_RenderMode_SEG_4x7Num10 = 13, _
FlexDMD_RenderMode_SEG_6x4Num_4x1Num = 14, _
FlexDMD_RenderMode_SEG_2x7Num_4x1Num_1x16Alpha = 15, _
FlexDMD_RenderMode_SEG_1x16Alpha_1x16Num_1x7Num = 16

Const FlexDMD_Align_TopLeft = 0, _
FlexDMD_Align_Top = 1, _
FlexDMD_Align_TopRight = 2, _
FlexDMD_Align_Left = 3, _
FlexDMD_Align_Center = 4, _
FlexDMD_Align_Right = 5, _
FlexDMD_Align_BottomLeft = 6, _
FlexDMD_Align_Bottom = 7, _
FlexDMD_Align_BottomRight = 8


Dim FontScoreInactive
Dim FontScoreActive
Dim FontBig1
Dim FontBig2
Dim FontBig3

Sub Flex_Init
	If UseFlexDMD = 0 Then Exit Sub
	Set FlexDMD = New PadNoFlex   ' PAD: FlexDMD stands in (vpxshadow.py)
	If FlexDMD Is Nothing Then
		MsgBox "No FlexDMD found. This table will Not run without it."
		Exit Sub
	End If
	SetLocale(1033)
	With FlexDMD
		.GameName = cGameName
		.TableFile = Table1.Filename & ".vpx"
		.Color = RGB(255, 88, 32)
		.RenderMode = FlexDMD_RenderMode_DMD_RGB
		.Width = 128
		.Height = 32
		.ProjectFolder = "./VPWExampleTableDMD/"
		.Clear = True
		.Run = True
	End With

	'----- Build flex scenes -----

	' Stern Score Scene
	Dim i
	Set FontScoreActive = FlexDMD.NewFont("TeenyTinyPixls5.fnt", vbWhite, vbWhite, 0)
	Set FontScoreInactive = FlexDMD.NewFont("TeenyTinyPixls5.fnt", RGB(100, 100, 100), vbWhite, 0)
	Set FontBig1 = FlexDMD.NewFont("sys80.fnt", vbWhite, vbBlack, 0)
	Set FontBig2 = FlexDMD.NewFont("sys80_1.fnt", vbWhite, vbBlack, 0)
	Set FontBig3 = FlexDMD.NewFont("sys80.fnt", RGB ( 10,10,10) ,vbBlack, 0)
	Set FlexScenes(0) = FlexDMD.NewGroup("Score")
	With FlexScenes(0)
		.AddActor FlexDMD.NewImage("bg","bgdarker.png")
		.Getimage("bg").visible = True ' False
		.AddActor FlexDMD.NewImage("bg2","bg.png")
		.Getimage("bg2").visible = False
		For i = 1 To 4
			.AddActor FlexDMD.NewLabel("Score_" & i, FontScoreInactive, "0")
		Next
		.AddActor FlexDMD.NewFrame("VSeparator")
		.GetFrame("VSeparator").Thickness = 1
		.GetFrame("VSeparator").SetBounds 45, 0, 1, 32
		.AddActor FlexDMD.NewGroup("Content")
		.GetGroup("Content").Clip = True
		.GetGroup("Content").SetBounds 47, 0, 81, 32
	End With
	Dim title
	Set title = FlexDMD.NewLabel("TitleScroller", FontScoreActive, ">>> Flex DMD <<<")
	Dim af
	Set af = title.ActionFactory
	Dim list
	Set list = af.Sequence()
	list.Add af.MoveTo(128, 2, 0)
	list.Add af.Wait(0.5)
	list.Add af.MoveTo( - 128, 2, 5.0)
	list.Add af.Wait(3.0)
	title.AddAction af.Repeat(list, - 1)
	FlexScenes(0).GetGroup("Content").AddActor title
	Set title = FlexDMD.NewLabel("Title2", FontBig3, " ")
	title.SetAlignedPosition 42, 16, FlexDMD_Align_Center
	FlexScenes(0).GetGroup("Content").AddActor title
	Set title = FlexDMD.NewLabel("Title", FontBig1, " ")
	title.SetAlignedPosition 42, 16, FlexDMD_Align_Center
	FlexScenes(0).GetGroup("Content").AddActor title
	FlexScenes(0).GetGroup("Content").AddActor FlexDMD.NewLabel("Ball", FontScoreActive, "Ball 1")
	FlexScenes(0).GetGroup("Content").AddActor FlexDMD.NewLabel("Credit", FontScoreActive, "Credit 5")

	' Welcome animation
	Set FlexScenes(1) = FlexDMD.NewGroup("Welcome")
	With FlexScenes(1)
		.AddActor FlexDMD.Newvideo ("test","spinner.gif")
		.Getvideo("test").visible = True
		.AddActor FlexDMD.NewImage("logo","VPWLogo32.png")
		.Getimage("logo").visible = False
	End With

	' Bonus X animation
	Set FlexScenes(2) = FlexDMD.NewGroup("BonusX")
	FlexScenes(2).AddActor FlexDMD.Newvideo ("bonusX","bonusx.gif")

	' Multiball
	Set FlexScenes(3) = FlexDMD.NewGroup("multiball")
	FlexScenes(3).AddActor FlexDMD.Newvideo ("multiball","multiball.gif")

	' Jackpot
	Set FlexScenes(4) = FlexDMD.NewGroup("jackpot")
	FlexScenes(4).AddActor FlexDMD.Newvideo ("jackpot","jackpot.gif")

	' Drop target bonus
	Set FlexScenes(5) = FlexDMD.NewGroup("nobonus")
	FlexScenes(5).AddActor FlexDMD.Newvideo ("nobonus","nobonus.gif")
	Set FlexScenes(6) = FlexDMD.NewGroup("bonus1")
	FlexScenes(6).AddActor FlexDMD.Newvideo ("bonus1","bonus1.gif")
	Set FlexScenes(7) = FlexDMD.NewGroup("bonus2")
	FlexScenes(7).AddActor FlexDMD.Newvideo ("bonus2","bonus2.gif")
	Set FlexScenes(8) = FlexDMD.NewGroup("bonus3")
	FlexScenes(8).AddActor FlexDMD.Newvideo ("bonus3","bonus3.gif")
End Sub

'--------------------------------------------
' Easy wrapper to play a FlexDMD scene
'
' flexScene: FlexDMD.Group to play
' render: The render mode to use
' mode: The mode number used in the DMDTimer
'--------------------------------------------
Sub ShowScene(flexScene, render, mode) 'Easy wrapper to play a FlexDMD scene
	If UseFlexDMD = 0 Then Exit Sub

	FlexDMD.LockRenderThread
	FlexDMD.RenderMode = render
	FlexDMD.Stage.RemoveAll
	FlexDMD.Stage.AddActor flexScene
	If VRroom > 0 Or FlexONPlayfield Then FlexDMD.Show = False Else FlexDMD.Show = True
	FlexDMD.UnlockRenderThread

	FlexMode = mode
End Sub

Dim DMDTextOnScore
Dim DMDTextDisplayTime
Dim DMDTextEffect
Sub DMDBigText_orig(text,Time,effect)
	If UseFlexDMD = 0 Then Exit Sub
	DMDTextOnScore = text
	DMDTextDisplayTime = FLEXframe + Time

	DMDTextEffect = effect
End Sub

Sub FlexFlasher 'Flex on vrroom and playfield runs this one
	Dim DMDp
	DMDp = FlexDMD.DMDColoredPixels
	If Not IsEmpty(DMDp) Then
		DMDWidth = FlexDMD.Width
		DMDHeight = FlexDMD.Height
		DMDColoredPixels = DMDp
	End If
End Sub

Dim DMDFire
Dim DMDBGFlash
Sub DMDTimer_Timer 'Main FlexDMD Timer
	If UseFlexDMD = 0 Then Exit Sub
	If VRroom > 0 Or FlexONPlayfield Then FlexFlasher

	Dim i, n, x, y, label
	FlexFrame = FlexFrame + 1
	FlexDMD.LockRenderThread

	Select Case FlexMode
		Case 1 'scoreboard
			'If (FlexFrame Mod 64) = 0 Then CurrentPlayer = 1 + (CurrentPlayer Mod 4)
			If (FlexFrame Mod 16) = 0 Then
				For i = 1 To 4
					Set label = FlexDMD.Stage.GetLabel("Score_" & i)
					If i = CurrentPlayer Then
						label.Font = FontScoreActive
					Else
						label.Font = FontScoreInactive
					End If
					label.Text = FormatNumber(PlayersScore(i), 0)
					label.SetAlignedPosition 45, 1 + (i - 1) * 6, FlexDMD_Align_TopRight
				Next
			End If

			If DMDBGFlash > 0 Then
				DMDBGFlash = DMDBGFlash - 1
				FlexDMD.Stage.GetImage("bg2").visible = True
			Else
				FlexDMD.Stage.GetImage("bg2").visible = False
			End If

			If DMDfire > FLEXframe And (FlexFrame Mod 8) > 3 Then
				FlexDMD.Stage.GetLabel("Title").font = FontBig2
			Else
				FlexDMD.Stage.GetLabel("Title").font = FontBig1
			End If

			If DMDTextDisplayTime > FLEXframe Then
				If DMDTextEffect = 1 And (FLEXframe Mod 20) > 10 Then
					FlexDMD.Stage.GetLabel("Title").Text = " "
					FlexDMD.Stage.GetLabel("Title2").Text = " "
				Else
					FlexDMD.Stage.GetLabel("Title").Text = DMDTextOnScore
					FlexDMD.Stage.GetLabel("Title2").Text = DMDTextOnScore
				End If
			Else
				FlexDMD.Stage.GetLabel("Title").Text = FormatNumber(PlayersScore(CurrentPlayer), 0)
				FlexDMD.Stage.GetLabel("Title2").Text = FormatNumber(PlayersScore(CurrentPlayer), 0)
			End If

			FlexDMD.Stage.GetLabel("Title").SetAlignedPosition 42, 16, FlexDMD_Align_Center
			FlexDMD.Stage.GetLabel("Title2").SetAlignedPosition 43, 17, FlexDMD_Align_Center
			FlexDMD.Stage.GetLabel("Ball").SetAlignedPosition 0, 33, FlexDMD_Align_BottomLeft
			FlexDMD.Stage.GetLabel("Credit").SetAlignedPosition 81, 33, FlexDMD_Align_BottomRight
			'Update with your own code for BallsRemaining
			'   FlexDMD.Stage.GetLabel("Ball").Text = "Ball " & 4 - BallsRemaining(CurrentPlayer)
			'Update with your own code for Credits
			'   FlexDMD.Stage.GetLabel("Credit").Text = "Credit " & (Credits(CurrentPlayer)) - 1

		Case 2 'dmdintro
			If FlexFrame = 88 Then FlexDMD.Stage.Getimage("logo").visible = True

			If FlexFrame > 110 Then
				If (FlexFrame Mod 32) = 10 Then FlexDMD.Stage.Getimage("logo").visible = True
				If (FlexFrame Mod 32) = 1 Then FlexDMD.Stage.Getimage("logo").visible = False
			End If
	End Select
	FlexDMD.UnlockRenderThread
End Sub

'*******************************************
'	ZTIM: Timers
'*******************************************

'The FrameTimer interval should be -1, so executes at the display frame rate
'The frame timer should be used to update anything visual, like some animations, shadows, etc.
'However, a lot of animations will be handled in their respective _animate subroutines.

Dim FrameTime, InitFrameTime
InitFrameTime = 0

FrameTimer.Interval = -1
Sub FrameTimer_Timer() 'The frame timer interval should be -1, so executes at the display frame rate
	KKPlaneFrame
	AnimateCabRails      ' expression lights (gi_apply.py)
	FrameTime = GameTime - InitFrameTime
	InitFrameTime = GameTime	'Count frametime
	'Add animation stuff here
	RollingUpdate   		'update rolling sounds
	queue.Tick	      		'handle the queue system
	BSUpdate
	checkIfMultiballKKisActive

	CKTick
	GongUpdate
	WxTick
	SilkTick
	BkTick
	CabTick
	KTProject
    RsTick
    PMFrame
End Sub

'The CorTimer interval should be 10. It's sole purpose is to update the Cor calculations
CorTimer.Interval = 10
Sub CorTimer_Timer(): Cor.Update: End Sub

'*******************************************
'	ZINI: Table Initialization and Exiting
'*******************************************
' Load the core.vbs for supporting Subs and functions
LoadCoreFiles
KongLoadControllers
Dim kongGlass
Sub KongLoadControllers()
    ' controller.vbs uses B2ScGameName and ActiveTable.FileName, honours ForceDisableB2S
    ' and creates/runs B2S.Server once. spike2.vbs selects VPMU for Controller.
    ' VPMU 1.2.16 and newer hold spike2.vbs: making VPMU's controller and naming the game adds it
    ' (and core.vbs) to this script. Older VPMU, or none, adds nothing: then load spike2.vbs here.
    Dim kongVPMU, kongCore
    On Error Resume Next
    Set kongVPMU = CreateObject("VPMU.Controller")
    If Err.Number = 0 Then Set Controller = kongVPMU : KongPickRom kongVPMU : Controller.GameName = cGameName
    Err.Clear
    kongCore = IsObject(Eval("vpmTimer"))
    Err.Clear : On Error Goto 0
    If Not kongCore Then
        LoadVPMALT "", "spike2.vbs", 3.61
        ' a stock spike2.vbs asks for VPX's own PinMAME, which has no SPIKE 2 sets: keep VPMU
        If IsObject(kongVPMU) Then If Not kongVPMU Is Nothing Then Set Controller = kongVPMU
    End If
    Debug.Print "Kong start: " & cGameName & " | " & kongStartText(kongCore) & " | VPMU=" & IsObject(kongVPMU)
    kongGlass=False
    If B2SOnALT Then
        If IsObject(B2SController) Then
            If Not (B2SController Is Nothing) Then kongGlass=True
        End If
    End If
    Debug.Print "Kong PT1 | B2S controller=" & kongGlass & " | " & B2ScGameName
End Sub

' Sets cGameName: the set named in KongRom, or else the newest one that is available.
Sub KongPickRom(ByVal vpmu)
    Dim rom, found
    If KongRom <> "" Then cGameName = KongRom : Exit Sub
    On Error Resume Next
    For Each rom In Array("kkong_103h", "kkong_101h")
        found = False
        found = vpmu.Games(rom).Roms.Available
        If Err.Number <> 0 Then found = False : Err.Clear
        If found Then cGameName = rom : Exit Sub
    Next
End Sub

Function kongStartText(c)
    If c Then kongStartText = "VPMU added spike2.vbs" Else kongStartText = "spike2.vbs loaded by the table"
End Function
Sub LoadCoreFiles
    On Error Resume Next
' core.vbs comes with spike2.vbs

    ExecuteGlobal GetTextFile("controller.vbs")
    If Err Then MsgBox "Can't open controller.vbs"
    On Error Goto 0
End Sub

Dim ETBall1, ETBall2, ETBall3, ETBall4, ETBall5, ETBall6, gBOT, SpiderMagnet
Dim BallsInMagnet
Set BallsInMagnet = CreateObject("Scripting.Dictionary")

' Variabili per salvare la posizione e rotazione iniziale del ragno
Dim SpiderBaseRotX, SpiderBaseRotY, SpiderBaseRotZ, SpiderBaseZ

Sub Table1_Init_orig
	On Error Resume Next   ' PAD: the shadow game's rules never stop the table
	Dim i, lightLB

	'Ball initializations need for physical trough
	Set ETBall1 = swTrough1.CreateSizedballWithMass(Ballsize / 2,Ballmass)
	Set ETBall2 = swTrough2.CreateSizedballWithMass(Ballsize / 2,Ballmass)
	Set ETBall3 = swTrough3.CreateSizedballWithMass(Ballsize / 2,Ballmass)
	Set ETBall4 = swTrough4.CreateSizedballWithMass(Ballsize / 2,Ballmass)
	Set ETBall5 = swTrough5.CreateSizedballWithMass(Ballsize / 2,Ballmass)
	Set ETBall6 = swTrough6.CreateSizedballWithMass(Ballsize / 2,Ballmass)

	'*** Use gBOT in the script wherever BOT is normally used. Then there is no need for GetBalls calls ***
	gBOT = Array(ETBall1, ETBall2, ETBall3, ETBall4, ETBall5, ETBall6)

	' Gameplay variable inits
	For i = 1 To 4
		CurrentPlayer = i
		PlayersScore(i) = 0
		AddScore(0)
	Next
	CurrentPlayer = 1

	' FlexDMD
	Flex_Init
	ShowScene flexScenes(1), FlexDMD_RenderMode_DMD_RGB, 2

	' Set the queueEmpty callback
	queue.QueueEmpty = "QueueEmptyRoutine"   ' physical VUKs are coil driven

	showRiverDiverter True

	For Each lightLB In LightLockBalls
		lightLB.state = 2
	Next

	' Init Kickback
	AutoPlunger.Pullback

	Set SpiderMagnet = New cvpmMagnet
    With SpiderMagnet
        .InitMagnet Magnet1, 25
        .GrabCenter = False
		.strength = 25
        '.CreateEvents "SpiderMagnet"
    End With

	SpiderBaseRotX = SpiderMesh.RotX
	SpiderBaseRotY = SpiderMesh.RotY
	SpiderBaseRotZ = SpiderMesh.RotZ
	SpiderBaseZ    = SpiderMesh.Z
End Sub


Sub QueueEmptyRoutine : End Sub
Sub Table1_Exit_orig
	On Error Resume Next   ' PAD: the shadow game's rules never stop the table
	'Close flexDMD
	If UseFlexDMD = 0 Then Exit Sub
	If Not FlexDMD Is Nothing Or VRRoom = 0 Then
		FlexDMD.Show = False
		FlexDMD.Run = False
		FlexDMD = Null
	End If
End Sub


'**********************************
'   START CODE TABLE
'**********************************

Sub showRiverDiverter(show)
	If RiverDiverterIsMoved = False Then
		RiverDiverter.TimerEnabled = 1
		RiverDiverter.TimerInterval = 30

		If show = True Then
			RiverDiverter001.Visible = 0
			RiverDiverter001.SideVisible = 0
			RiverDiverter002.Visible = 0
			RiverDiverter002.SideVisible = 0
			RiverDiverter003.Visible = 1
			RiverDiverter003.SideVisible = 1
			RiverDiverter.Collidable = 1

			RiverDiverterStep = 2
			IsRiverDiverterUp = True
		ElseIf show = False Then
			debug.print "showRiverDiverter = false"
			RiverDiverter001.Visible = 1
			RiverDiverter001.SideVisible = 1
			RiverDiverter002.Visible = 0
			RiverDiverter002.SideVisible = 0
			RiverDiverter003.Visible = 0
			RiverDiverter003.SideVisible = 0
			RiverDiverter.Collidable = 0

			RiverDiverterStep = 0
			IsRiverDiverterUp = False
		End If
	End If
End Sub

Sub RiverDiverter_Timer
	RiverDiverterIsMoved = True

	If IsRiverDiverterUp = False Then
		Select Case RiverDiverterStep
			Case 0
				RiverDiverter001.Visible = 0
				RiverDiverter001.SideVisible = 0
				RiverDiverter002.Visible = 1
				RiverDiverter002.SideVisible = 1
				RiverDiverter003.Visible = 0
				RiverDiverter003.SideVisible = 0
			Case 1
				RiverDiverter001.Visible = 0
				RiverDiverter001.SideVisible = 0
				RiverDiverter002.Visible = 0
				RiverDiverter002.SideVisible = 0
				RiverDiverter003.Visible = 1
				RiverDiverter003.SideVisible = 1

				RiverDiverter.TimerEnabled = 0
				IsRiverDiverterUp = False
				RiverDiverterIsMoved = False
		End Select
		RiverDiverterStep = RiverDiverterStep + 1
	ElseIf IsRiverDiverterUp = True Then
		Select Case RiverDiverterStep
			Case 2
				RiverDiverter001.Visible = 0
				RiverDiverter001.SideVisible = 0
				RiverDiverter002.Visible = 1
				RiverDiverter002.SideVisible = 1
				RiverDiverter003.Visible = 0
				RiverDiverter003.SideVisible = 0
			Case 1
				RiverDiverter001.Visible = 1
				RiverDiverter001.SideVisible = 1
				RiverDiverter002.Visible = 0
				RiverDiverter002.SideVisible = 0
				RiverDiverter003.Visible = 0
				RiverDiverter003.SideVisible = 0

				RiverDiverter.TimerEnabled = 0
				IsRiverDiverterUp = True
				RiverDiverterIsMoved = False
		End Select
		RiverDiverterStep = RiverDiverterStep - 1
	End If
End Sub

'*******************************************
'  Ramp Triggers
'*******************************************
Sub ramptrigger01_hit()
	WireRampOn True	 'Play Plastic Ramp Sound
End Sub

Sub ramptrigger04_hit()
	WireRampOn True	 'Play Plastic Ramp Sound
End Sub

Sub ramptrigger07_hit()
	WireRampOn True	 'Play Plastic Ramp Sound
End Sub

Sub ramptrigger02_hit()
	WireRampOff	 'Turn off the Plastic Ramp Sound
End Sub

Sub ramptrigger02_unhit()
	WireRampOn False	'On Wire Ramp, Play Wire Ramp Sound
End Sub

Sub ramptrigger05_Hit_orig()
	On Error Resume Next   ' PAD: the shadow game's rules never stop the table
	WireRampOff	 'Turn off the Plastic Ramp Sound
End Sub

Sub ramptrigger05_unhit()
	WireRampOn False	'On Wire Ramp, Play Wire Ramp Sound
End Sub

Sub ramptrigger08_Hit_orig()
	On Error Resume Next   ' PAD: the shadow game's rules never stop the table
	WireRampOff	 'Turn off the Plastic Ramp Sound
End Sub

Sub ramptrigger08_unhit()
	WireRampOn False	'On Wire Ramp, Play Wire Ramp Sound
End Sub

Sub ramptrigger03_hit()
	WireRampOff	 'Exiting Wire Ramp Stop Playing Sound
End Sub

Sub ramptrigger03_unhit()
	RandomSoundRampStop ramptrigger03
End Sub

Sub ramptrigger09_hit()
	WireRampOff	 'Exiting Wire Ramp Stop Playing Sound
End Sub

Sub ramptrigger09_unhit()
	RandomSoundRampStop ramptrigger09
End Sub

Sub ramptrigger06_hit()
	WireRampOff	 'Exiting Wire Ramp Stop Playing Sound
End Sub

Sub ramptrigger06_unhit()
	RandomSoundRampStop ramptrigger06
End Sub

Sub ramptrigger001_unhit()
	WireRampOn False	'On Wire Ramp, Play Wire Ramp Sound
End Sub

Sub ramptrigger002_hit()
	WireRampOff	 'Exiting Wire Ramp Stop Playing Sound
End Sub

Sub ramptrigger002_unhit()
	RandomSoundRampStop ramptrigger002
End Sub

Sub ShowDMDBallLocked(aUnit)
    DMDEvent "Ball "& nBallLockKKMultiball &" Locked!"
End Sub

Sub DMDEvent_orig(text)
    ' 1. Mostra il testo passato come argomento sul display
    ScoreText.text = text

    ' 2. Avvia il timer di 4 secondi per ripristinare il punteggio
    vpmTimer.AddTimer 4000, "ClearDMD"
End Sub

' Scatta dopo 4 secondi: ripristina la visualizzazione del punteggio


Sub KickTarget_Hit_orig()
	On Error Resume Next   ' PAD: the shadow game's rules never stop the table
	Dim lightLB

	'Inizio King Kong Multiball
	If isKKMultiball = False AND nBallLockKKMultiball = 3 Then
		LightMultiball.state = 1
		PlaySoundAtVol "King_Kong_Multiball", PrimitiveSound, 1
		vpmTimer.AddTimer 500, "DMDEvent ""KING KONG! Multiball!"" '"

		isKKMultiball = True

		vpmTimer.AddTimer 3000, "EventMultiball"

		'Accende la luce per il ball save
		LightBallSave.state = 2
		BallSave = True

		vpmTimer.AddTimer 33000, "StopBallSaveMBKK"
	End If
End Sub

Sub EventMultiball_orig(aUnit)
	Dim lightLB

	If isKKMultiball = True AND BallSave = True Then
		StartJackpot = True

		'Aggiunte una palla, solo se il numero totale di palle ÃƒÆ’Ã‚Â¨ inferiore a 3
		If BIP < MaxBallsForKKMBInGame Then
			AutoPlunger.Pullback

			'Aggiungo una palla per il multiball
			SolRelease True
		End If

		'riesegue l'evento per aggiungere ulteriori palle
		vpmTimer.AddTimer 3000, "EventMultiball"
	End If
End Sub

Sub StopBallSaveMBKK(aUnit)
	LightBallSave.state = 0
	BallSave = False

	'vpmTimer.AddTimer 2000, "EventMultiball"
End Sub

Sub checkIfMultiballKKisActive
	Dim lightLB

	If isKKMultiball = True AND BIP = 1 AND BallSave = False Then
		Debug.Print "Fine multiball KK!"

		isKKMultiball = False
		nBallLockKKMultiball = 0
		StartJackpot = False

		AutoPlunger.Pullback

		For Each lightLB In LightLockBalls
			lightLB.state = 2
		Next
	End If
End Sub

Sub EventAutoPlunger_orig(aUnit)
	AutoPlunger.Fire
	'Not sure if its the right sound?
	RandomSoundBallRelease AutoPlunger

	If BallInPlunger then
		SoundPlungerReleaseBall()			'Plunger release sound when there is a ball in shooter lane
	Else
		SoundPlungerReleaseNoBall()			'Plunger release sound when there is no ball in shooter lane
	End If
End Sub

Sub swAutoPlunger_Hit_orig()
	'Debug.Print "La palla sta colpendo l'autoplunger!"
	If isKKMultiball = True Then
		BallInPlunger = True
        vpmTimer.AddTimer 400, "EventAutoPlunger"
    End If
End Sub

Sub swAutoPlunger_UnHit()
	'Debug.Print "La palla ha lasciato l'autoplunger!"
	BallInPlunger = False
End Sub

' Quando il timer di 4 secondi scade, ripristina il punteggio
' del giocatore che sta giocando in quel momento
Sub ClearDMD(aUnit)
    ScoreText.text = PlayersScore(CurrentPlayer)
End Sub

Sub AddScore(points)
    ' Aggiunge i punti al giocatore corrente
    PlayersScore(CurrentPlayer) = PlayersScore(CurrentPlayer) + points

    ' Aggiorna subito lo schermo
    ScoreText.text = PlayersScore(CurrentPlayer)
End Sub

Sub Jackpot_Hit(idx)
	If isKKMultiball = True AND StartJackpot = True Then
		PlaySoundAtVol "Jackpot", PrimitiveSound, 1
	End If
End Sub



Sub MagTimer_Timer_orig
    ' Disattiviamo temporaneamente il timer per elaborare la coda
    MagTimer.Enabled = False

    ' Se ci sono palline intrappolate nella collezione, le espelliamo tutte in un colpo solo
    If BallsInMagnet.Count > 0 Then
        'Debug.print "---> SCADUTO IL TEMPO: ESPULSIONE DI " & BallsInMagnet.Count & " PALLINE! <---"

        Dim ballID, b
        For Each ballID In BallsInMagnet.Keys
            Set b = BallsInMagnet(ballID)

            If Not b Is Nothing Then
                ' Applichiamo l'effetto fionda/repulsione su questa specifica pallina
                b.VelX = b.VelX * -1.8
                b.VelY = b.VelY * -1.8
                b.VelY = b.VelY + 7

                ' La rimuoviamo da VPinMAME
                SpiderMagnet.RemoveBall b
            End If
        Next

        ' Svuotiamo completamente la collezione dopo averle liberate tutte
        BallsInMagnet.RemoveAll
    End If

    ' Spegniamo il magnete fisico perchÃƒÆ’Ã‚Â© l'area ÃƒÆ’Ã‚Â¨ ora vuota
    SpiderMagnet.MagnetOn = False

	' L'area ora ÃƒÆ’Ã‚Â¨ sicuramente vuota: spegne il movimento e forza il reset totale
    SpiderAnimTimer.Enabled = False
    ResetSpiderPosition()
End Sub

Sub SpiderAnimTimer_Timer
    If skLive Then Exit Sub
	'Debug.print "---> Ragno in movimento <---"
    ' Applica le vibrazioni casuali partendo SEMPRE dai valori base memorizzati
    ' per evitare che gli scatti si accumulino deformando la posizione nel tempo
    SpiderMesh.RotZ = SpiderBaseRotZ + (Rnd * 20) - 4
    SpiderMesh.RotX = SpiderBaseRotX + (Rnd * 20) - 4
	SpiderMesh.RotY = SpiderBaseRotY + (Rnd * 20) - 4
    SpiderMesh.Z    = SpiderBaseZ    + (Rnd * 2) - 1
End Sub

Sub ResetSpiderPosition
    ' Forza il ripristino matematico dello stato iniziale al millimetro
    SpiderMesh.RotX = SpiderBaseRotX
    SpiderMesh.RotY = SpiderBaseRotY
    SpiderMesh.RotZ = SpiderBaseRotZ
    SpiderMesh.Z    = SpiderBaseZ
    'Debug.print "---> Ragno resettato alla posizione originale <---"
End Sub

'**********************************
'   END CODE TABLE
'**********************************

'**********************************
' 	ZMAT: General Math Functions
'**********************************
' These get used throughout the script.

Dim PI
PI = 4 * Atn(1)

Function dSin(degrees)
	dsin = Sin(degrees * Pi / 180)
End Function

Function dCos(degrees)
	dcos = Cos(degrees * Pi / 180)
End Function

Function Atn2(dy, dx)
	If dx > 0 Then
		Atn2 = Atn(dy / dx)
	ElseIf dx < 0 Then
		If dy = 0 Then
			Atn2 = pi
		Else
			Atn2 = Sgn(dy) * (pi - Atn(Abs(dy / dx)))
		End If
	ElseIf dx = 0 Then
		If dy = 0 Then
			Atn2 = 0
		Else
			Atn2 = Sgn(dy) * pi / 2
		End If
	End If
End Function

Function ArcCos(x)
	If x = 1 Then
		ArcCos = 0/180*PI
	ElseIf x = -1 Then
		ArcCos = 180/180*PI
	Else
		ArcCos = Atn(-x/Sqr(-x * x + 1)) + 2 * Atn(1)
	End If
End Function

Function max(a,b)
	If a > b Then
		max = a
	Else
		max = b
	End If
End Function

Function min(a,b)
	If a > b Then
		min = b
	Else
		min = a
	End If
End Function

' Used for drop targets
Function InRect(px,py,ax,ay,bx,by,cx,cy,dx,dy) 'Determines if a Points (px,py) is inside a 4 point polygon A-D in Clockwise/CCW order
	Dim AB, BC, CD, DA
	AB = (bx * py) - (by * px) - (ax * py) + (ay * px) + (ax * by) - (ay * bx)
	BC = (cx * py) - (cy * px) - (bx * py) + (by * px) + (bx * cy) - (by * cx)
	CD = (dx * py) - (dy * px) - (cx * py) + (cy * px) + (cx * dy) - (cy * dx)
	DA = (ax * py) - (ay * px) - (dx * py) + (dy * px) + (dx * ay) - (dy * ax)

	If (AB <= 0 And BC <= 0 And CD <= 0 And DA <= 0) Or (AB >= 0 And BC >= 0 And CD >= 0 And DA >= 0) Then
		InRect = True
	Else
		InRect = False
	End If
End Function

Function InRotRect(ballx,bally,px,py,angle,ax,ay,bx,by,cx,cy,dx,dy)
	Dim rax,ray,rbx,rby,rcx,rcy,rdx,rdy
	Dim rotxy
	rotxy = RotPoint(ax,ay,angle)
	rax = rotxy(0) + px
	ray = rotxy(1) + py
	rotxy = RotPoint(bx,by,angle)
	rbx = rotxy(0) + px
	rby = rotxy(1) + py
	rotxy = RotPoint(cx,cy,angle)
	rcx = rotxy(0) + px
	rcy = rotxy(1) + py
	rotxy = RotPoint(dx,dy,angle)
	rdx = rotxy(0) + px
	rdy = rotxy(1) + py

	InRotRect = InRect(ballx,bally,rax,ray,rbx,rby,rcx,rcy,rdx,rdy)
End Function

Function RotPoint(x,y,angle)
	Dim rx, ry
	rx = x * dCos(angle) - y * dSin(angle)
	ry = x * dSin(angle) + y * dCos(angle)
	RotPoint = Array(rx,ry)
End Function

'******************************************************
'  ZANI: Misc Animations
'******************************************************

Sub LeftFlipper_Animate
	dim a: a = LeftFlipper.CurrentAngle
	FlipperLSh.RotZ = a
	LFLogo.RotZ = a
	'Add any left flipper related animations here
End Sub

Sub RightFlipper_Animate
	dim a: a = RightFlipper.CurrentAngle
	FlipperRSh.RotZ = a
	RFlogo.RotZ = a
	'Add any right flipper related animations here
End Sub

Sub LeftFlipper1_Animate
	dim a: a = LeftFlipper1.CurrentAngle
	FlipperL2P.ObjRotZ = a
	batleft2shadow.ObjRotZ = a
End Sub

Sub RightFlipper1_Animate
	dim a: a = RightFlipper1.CurrentAngle
	FlipperR2P.ObjRotZ = a
	batright2shadow.ObjRotZ = a
End Sub


'*******************************************
'	ZDRN: Drain, Trough, and Ball Release
'*******************************************
' It is best practice to never destroy balls. This leads to more stable and accurate pinball game simulations.
' The following code supports a "physical trough" where balls are not destroyed.
' To use this,
'   - The trough geometry needs to be modeled with walls, and a set of kickers needs to be added to
'	 the trough. The number of kickers depends on the number of physical balls on the table.
'   - A timer called "UpdateTroughTimer" needs to be added to the table. It should have an interval of 300 and be initially disabled.
'   - The balls need to be created within the Table1_Init sub. A global ball array (gBOT) can be created and used throughout the script


'TROUGH
Sub swTrough1_Hit
	UpdateTrough
End Sub
Sub swTrough1_UnHit
	UpdateTrough
End Sub
Sub swTrough2_Hit
	UpdateTrough
End Sub
Sub swTrough2_UnHit
	UpdateTrough
End Sub
Sub swTrough3_Hit
	UpdateTrough
End Sub
Sub swTrough3_UnHit
	UpdateTrough
End Sub
Sub swTrough4_Hit
	UpdateTrough
End Sub
Sub swTrough4_UnHit
	UpdateTrough
End Sub
Sub swTrough5_Hit
	UpdateTrough
End Sub
Sub swTrough5_UnHit
	UpdateTrough
End Sub



' DRAIN & RELEASE

Sub SolRelease(enabled)
	If enabled Then
		BIP = BIP + 1
		swTrough1.kick 90, 10
		RandomSoundBallRelease swTrough1
		BallInPlayText.text = "Ball in Play: " & BIP
	End If
End Sub

'*******************************************
'	ZSCR: Scoring
'*******************************************


'*******************************************
'	ZKEY: Key Press Handling
'*******************************************

Sub Table1_KeyDown_orig(ByVal keycode)
	On Error Resume Next   ' PAD: the shadow game's rules never stop the table
	If keycode = LeftFlipperKey Then
		SolLFlipper True	'This would be called by the solenoid callbacks if using a ROM
		If StagedFlippers <> 1 Then SolULFlipper True
	End If

	If keycode = RightFlipperKey Then
		SolRFlipper True	'This would be called by the solenoid callbacks if using a ROM
		If StagedFlippers <> 1 Then SolURFlipper True
	End If

	If StagedFlippers = 1 Then
		If keycode = KeyUpperLeft Then SolULFlipper True
		If keycode = KeyUpperRight Then SolURFlipper True
	End If

	If keycode = PlungerKey Then
		Plunger.Pullback
		SoundPlungerPull
		DMDBigText "LAUNCH",77,1
		If FlexMode = 2 Then ShowScene flexScenes(0), FlexDMD_RenderMode_DMD_RGB, 1
	End If

	If keycode = LeftTiltKey Then
		Nudge 90, 1
		SoundNudgeLeft
	End If
	If keycode = RightTiltKey Then
		Nudge 270, 1
		SoundNudgeRight
	End If
	If keycode = CenterTiltKey Then
		Nudge 0, 1
		SoundNudgeCenter
	End If
	If keycode = MechanicalTilt Then
		SoundNudgeCenter() 'Send the Tilting command to the ROM (usually by pulsing a Switch), or run the tilting code for an orginal table
	End If

	If keycode = StartGameKey Then
		If BIP = 0 Then
			SoundStartButton
			SolRelease True
		End If
	End If

	If keycode = LockBarKey Then
		If IsRiverDiverterUp = False Then
			showRiverDiverter True
		ElseIf IsRiverDiverterUp = True Then
			showRiverDiverter False
		End If
	End If

	'   If keycode = keyInsertCoin1 or keycode = keyInsertCoin2 or keycode = keyInsertCoin3 or keycode = keyInsertCoin4 Then 'Use this for ROM based games
	If keycode = AddCreditKey Or keycode = AddCreditKey2 Then
		Select Case Int(Rnd * 3)
			Case 0
				PlaySound ("Coin_In_1"), 0, CoinSoundLevel, 0, 0.25
			Case 1
				PlaySound ("Coin_In_2"), 0, CoinSoundLevel, 0, 0.25
			Case 2
				PlaySound ("Coin_In_3"), 0, CoinSoundLevel, 0, 0.25
		End Select
	End If

End Sub

Sub Table1_KeyUp_orig(ByVal keycode)
	On Error Resume Next   ' PAD: the shadow game's rules never stop the table
	If KeyCode = PlungerKey Then
		Plunger.Fire
		If BIPL = 1 Then
			SoundPlungerReleaseBall()   'Plunger release sound when there is a ball in shooter lane
		Else
			SoundPlungerReleaseNoBall() 'Plunger release sound when there is no ball in shooter lane
		End If
	End If

	If keycode = LeftFlipperKey Then
		SolLFlipper False   'This would be called by the solenoid callbacks if using a ROM
		If StagedFlippers <> 1 Then SolULFlipper False
	End If

	If keycode = RightFlipperKey Then
		SolRFlipper False   'This would be called by the solenoid callbacks if using a ROM
		If StagedFlippers <> 1 Then SolURFlipper False
	End If

	If StagedFlippers = 1 Then
		If keycode = KeyUpperLeft Then SolULFlipper False
		If keycode = KeyUpperRight Then SolURFlipper False
	End If
End Sub

'*******************************************
'	ZFLP: Flippers
'*******************************************

Const ReflipAngle = 20

' Flipper Solenoid Callbacks (these subs mimics how you would handle flippers in ROM based tables)
Sub SolLFlipper(Enabled)

	If Enabled Then
		FlipperActivate LeftFlipper, LFPress
		LF.Fire  'leftflipper.rotatetoend

		If leftflipper.currentangle < leftflipper.endangle + ReflipAngle Then
			RandomSoundReflipUpLeft LeftFlipper
		Else
			SoundFlipperUpAttackLeft LeftFlipper
			RandomSoundFlipperUpLeft LeftFlipper
		End If
	Else
		FlipperDeActivate LeftFlipper, LFPress
		LeftFlipper.RotateToStart
		If LeftFlipper.currentangle < LeftFlipper.startAngle - 5 Then
			RandomSoundFlipperDownLeft LeftFlipper
		End If
		FlipperLeftHitParm = FlipperUpSoundLevel
	End If
End Sub

Sub SolULFlipper(Enabled)

	If Enabled Then
		FlipperActivate LeftFlipper1, LFPress1
		LeftFlipper1.RotateToEnd
		If leftflipper1.currentangle < leftflipper1.endangle + ReflipAngle Then
			RandomSoundReflipUpLeft LeftFlipper1
		Else
			SoundFlipperUpAttackLeft LeftFlipper1
			RandomSoundFlipperUpLeft LeftFlipper1
		End If
	Else
		FlipperDeActivate LeftFlipper1, LFPress1
		LeftFlipper1.RotateToStart
		If LeftFlipper1.currentangle < LeftFlipper1.startAngle - 5 Then
			RandomSoundFlipperDownLeft LeftFlipper1
		End If
		FlipperLeftHitParm = FlipperUpSoundLevel
	End If
End Sub

Sub SolRFlipper(Enabled)

	If Enabled Then
		FlipperActivate RightFlipper, RFPress
		RF.Fire 'rightflipper.rotatetoend

		If rightflipper.currentangle > rightflipper.endangle - ReflipAngle Then
			RandomSoundReflipUpRight RightFlipper
		Else
			SoundFlipperUpAttackRight RightFlipper
			RandomSoundFlipperUpRight RightFlipper
		End If
	Else
		FlipperDeActivate RightFlipper, RFPress
		RightFlipper.RotateToStart
		If RightFlipper.currentangle > RightFlipper.startAngle + 5 Then
			RandomSoundFlipperDownRight RightFlipper
		End If
		FlipperRightHitParm = FlipperUpSoundLevel
	End If
End Sub

Sub SolURFlipper(Enabled)

	If Enabled Then
		FlipperActivate RightFlipper1, RFPress1
		RightFlipper1.RotateToEnd
		If RightFlipper1.currentangle > RightFlipper1.endangle - ReflipAngle Then
			RandomSoundReflipUpRight RightFlipper1
		Else
			SoundFlipperUpAttackRight RightFlipper1
			RandomSoundFlipperUpRight RightFlipper1
		End If
	Else
		FlipperDeActivate RightFlipper1, RFPress1
		RightFlipper1.RotateToStart
		If RightFlipper1.currentangle > RightFlipper1.startAngle + 5 Then
			RandomSoundFlipperDownRight RightFlipper1
		End If
		FlipperRightHitParm = FlipperUpSoundLevel
	End If
End Sub

' Flipper collide subs
Sub LeftFlipper_Collide(parm)
	CheckLiveCatch ActiveBall, LeftFlipper, LFCount, parm
	LF.ReProcessBalls ActiveBall
	LeftFlipperCollide parm
End Sub

Sub RightFlipper_Collide(parm)
	CheckLiveCatch ActiveBall, RightFlipper, RFCount, parm
	RF.ReProcessBalls ActiveBall
	RightFlipperCollide parm
End Sub

'*******************************************
'	ZBMP: Bumpers
'*******************************************

Sub Bumper1_Hit
	Addscore 250
	'ToggleGI 0
	RandomSoundBumperTop Bumper1
	FlBumperFadeTarget(1) = 1   'Flupper bumper demo
	Bumper1.timerenabled = True
End Sub

Sub Bumper1_Timer
	FlBumperFadeTarget(1) = 0
End Sub

Sub Bumper2_Hit
	Addscore 250
	RandomSoundBumperMiddle Bumper2
	FlBumperFadeTarget(2) = 1   'Flupper bumper demo
	Bumper2.timerenabled = True
End Sub

Sub Bumper2_Timer
	FlBumperFadeTarget(2) = 0
End Sub

Sub Bumper3_Hit
	Addscore 250
	RandomSoundBumperBottom Bumper3
	FlBumperFadeTarget(3) = 1   'Flupper bumper demo
	Bumper3.timerenabled = True
End Sub

Sub Bumper3_Timer
	FlBumperFadeTarget(3) = 0
End Sub

Sub Bumper4_Hit
	Addscore 250
	RandomSoundBumperTop Bumper4
	FlBumperFadeTarget(4) = 1   'Flupper bumper demo
	Bumper4.timerenabled = True
End Sub

Sub Bumper4_Timer
	FlBumperFadeTarget(4) = 0
End Sub

Sub Bumper5_Hit
	Addscore 250
	RandomSoundBumperMiddle Bumper5
	FlBumperFadeTarget(5) = 1   'Flupper bumper demo
	Bumper5.timerenabled = True
End Sub

Sub Bumper5_Timer
	FlBumperFadeTarget(5) = 0
End Sub

'****************************************************************
'	ZGII: GI
'****************************************************************

Dim gilvl   'General Illumination light state tracked for Ball Shadows
gilvl = 1

Sub ToggleGI(Enabled)
	Dim xx
	If enabled Then
		For Each xx In GI
			xx.state = 1
		Next
		PFShadowsGION.visible = 1
		gilvl = 1
	Else
		For Each xx In GI
			xx.state = 0
		Next
		PFShadowsGION.visible = 0
		GITimer.enabled = True
		gilvl = 0
	End If
	Sound_GI_Relay enabled, bumper1
End Sub

Sub GITimer_Timer()
	Me.enabled = False
	ToggleGI 1
End Sub

'****************************************************************
'	ZSLG: Slingshots
'****************************************************************

' RStep and LStep are the variables that increment the animation
Dim RStep, LStep

Sub RightSlingShot_Slingshot_orig
	On Error Resume Next   ' PAD: the shadow game's rules never stop the table
	RS.VelocityCorrect(ActiveBall)
	Addscore 10
	RSling1.Visible = 1
	Sling1.TransY =  - 20   'Sling Metal Bracket
	RStep = 0
	RightSlingShot.TimerEnabled = 1
	RightSlingShot.TimerInterval = 10
	'   vpmTimer.PulseSw 52 'Slingshot Rom Switch
	RandomSoundSlingshotRight Sling1
End Sub

Sub RightSlingShot_Timer
	Select Case RStep
		Case 3
			RSLing1.Visible = 0
			RSLing2.Visible = 1
			Sling1.TransY =  - 10
		Case 4
			RSLing2.Visible = 0
			Sling1.TransY = 0
			RightSlingShot.TimerEnabled = 0
	End Select
	RStep = RStep + 1
End Sub

Sub LeftSlingShot_Slingshot_orig
	On Error Resume Next   ' PAD: the shadow game's rules never stop the table
	LS.VelocityCorrect(ActiveBall)
	Addscore 10
	LSling1.Visible = 1
	Sling2.TransY =  - 20   'Sling Metal Bracket
	LStep = 0
	LeftSlingShot.TimerEnabled = 1
	LeftSlingShot.TimerInterval = 10
	'   vpmTimer.PulseSw 51 'Slingshot Rom Switch
	RandomSoundSlingshotLeft Sling2
End Sub

Sub LeftSlingShot_Timer
	Select Case LStep
		Case 3
			LSLing1.Visible = 0
			LSLing2.Visible = 1
			Sling2.TransY =  - 10
		Case 4
			LSLing2.Visible = 0
			Sling2.TransY = 0
			LeftSlingShot.TimerEnabled = 0
	End Select
	LStep = LStep + 1
End Sub

Sub TestSlingShot_Slingshot
	TS.VelocityCorrect(ActiveBall)
End Sub

'*******************************************
'	ZKIC: Kickers, Saucers
'*******************************************

'To include some randomness in the Kicker's kick, use the following parmeters
Const KickerAngleTol = 2	'Number of degrees the kicker angle varies around its intended direction
Const KickerStrengthTol = 1 'Number of strength units the kicker varies around its intended strength
Dim ballInKicker1, ballInKicker2
ballInKicker1 = False
ballInKicker2 = False





'*******************************************
'	ZTRI: Triggers
'*******************************************

Sub Trigger1_Hit_orig
	On Error Resume Next   ' PAD: the shadow game's rules never stop the table
	'Debug.Print "La palla sta colpendo l'autoplunger!"
	BIPL = True

	If isKKMultiball = True Then
		BallInPlunger = True
        vpmTimer.AddTimer 400, "EventAutoPlunger"
    End If
End Sub

Sub Trigger1_UnHit_orig
	On Error Resume Next   ' PAD: the shadow game's rules never stop the table
	BIPL = False
	'Debug.Print "La palla ha lasciato l'autoplunger!"
	BallInPlunger = False
End Sub

Sub Spinner_Spin
	Addscore 110
	SoundSpinner Spinner
	'vpmTimer.AddTimer 150,"Flash4 False'"   'Disable the flash after short time, just like a ROM would do
End Sub

Sub LeftInlane_Hit_orig : On Error Resume Next: leftInlaneSpeedLimit: End Sub
Sub RightInlane_Hit_orig : On Error Resume Next: rightInlaneSpeedLimit: End Sub

' Inlane switch speedlimit code

Sub leftInlaneSpeedLimit
	'Wylte's implementation
    'debug.print "Spin in: "& activeball.AngMomZ
    'debug.print "Speed in: "& activeball.vely
	if activeball.vely < 0 then exit sub 							'don't affect upwards movement
    activeball.AngMomZ = -abs(activeball.AngMomZ) * RndNum(3,6)
    If abs(activeball.AngMomZ) > 60 Then activeball.AngMomZ = 0.8 * activeball.AngMomZ
    If abs(activeball.AngMomZ) > 80 Then activeball.AngMomZ = 0.8 * activeball.AngMomZ
    If activeball.AngMomZ > 100 Then activeball.AngMomZ = RndNum(80,100)
    If activeball.AngMomZ < -100 Then activeball.AngMomZ = RndNum(-80,-100)

    if abs(activeball.vely) > 5 then activeball.vely = 0.8 * activeball.vely
    if abs(activeball.vely) > 10 then activeball.vely = 0.8 * activeball.vely
    if abs(activeball.vely) > 15 then activeball.vely = 0.8 * activeball.vely
    if activeball.vely > 16 then activeball.vely = RndNum(14,16)
    if activeball.vely < -16 then activeball.vely = RndNum(-14,-16)
    'debug.print "Spin out: "& activeball.AngMomZ
    'debug.print "Speed out: "& activeball.vely
End Sub


Sub rightInlaneSpeedLimit
	'Wylte's implementation
    'debug.print "Spin in: "& activeball.AngMomZ
	'debug.print "Speed in: "& activeball.vely
	if activeball.vely < 0 then exit sub 							'don't affect upwards movement
    activeball.AngMomZ = abs(activeball.AngMomZ) * RndNum(2,4)
    If abs(activeball.AngMomZ) > 60 Then activeball.AngMomZ = 0.8 * activeball.AngMomZ
    If abs(activeball.AngMomZ) > 80 Then activeball.AngMomZ = 0.8 * activeball.AngMomZ
    If activeball.AngMomZ > 100 Then activeball.AngMomZ = RndNum(80,100)
    If activeball.AngMomZ < -100 Then activeball.AngMomZ = RndNum(-80,-100)

	if abs(activeball.vely) > 5 then activeball.vely = 0.8 * activeball.vely
    if abs(activeball.vely) > 10 then activeball.vely = 0.8 * activeball.vely
    if abs(activeball.vely) > 15 then activeball.vely = 0.8 * activeball.vely
    if activeball.vely > 16 then activeball.vely = RndNum(14,16)
    if activeball.vely < -16 then activeball.vely = RndNum(-14,-16)
    'debug.print "Spin out: "& activeball.AngMomZ
    'debug.print "Speed out: "& activeball.vely
End Sub

'*******************************************
'	ZSOL: Other Solenoids
'*******************************************

' Knocker (this sub mimics how you would handle kicker in ROM based tables)
' For this to work, you must create a primitive on the table named KnockerPosition
' SolCallback(XX) = "SolKnocker"  'In ROM based tables, change the solenoid number XX to the correct number for your table.
Sub SolKnocker(Enabled) 'Knocker solenoid
	If enabled Then
		KnockerSolenoid 'Add knocker position object
	End If
End Sub

'***************************************************************
'	ZSHA: Ambient ball shadows
'***************************************************************

' For dynamic ball shadows, Check the "Raytraced ball shadows" box for the specific light.
' Also make sure the light's z position is around 25 (mid ball)

'Ambient (Room light source)
Const AmbientBSFactor = 0.9    '0 To 1, higher is darker
Const AmbientMovement = 1	   '1+ higher means more movement as the ball moves left and right
Const offsetX = 0			   'Offset x position under ball (These are if you want to change where the "room" light is for calculating the shadow position,)
Const offsetY = 0			   'Offset y position under ball (^^for example 5,5 if the light is in the back left corner)

' *** Trim or extend these to match the number of balls/primitives/flashers on the table!  (will throw errors if there aren't enough objects)
Dim objBallShadow(7)

'Initialization
BSInit

Sub BSInit()
	Dim iii
	'Prepare the shadow objects before play begins
	For iii = 0 To tnob - 1
		Set objBallShadow(iii) = Eval("BallShadow" & iii)
		objBallShadow(iii).material = "BallShadow" & iii
		UpdateMaterial objBallShadow(iii).material,1,0,0,0,0,0,AmbientBSFactor,RGB(0,0,0),0,0,False,True,0,0,0,0
		objBallShadow(iii).Z = 3 + iii / 1000
		objBallShadow(iii).visible = 0
	Next
End Sub


Sub BSUpdate
	Dim s: For s = lob To UBound(gBOT)
		' *** Normal "ambient light" ball shadow

		'Primitive shadow on playfield, flasher shadow in ramps
		'** If on main and upper pf
		If gBOT(s).Z > 20 And gBOT(s).Z < 30 Then
			objBallShadow(s).visible = 1
			objBallShadow(s).X = gBOT(s).X + (gBOT(s).X - (tablewidth / 2)) / (Ballsize / AmbientMovement) + offsetX
			objBallShadow(s).Y = gBOT(s).Y + offsetY
			'objBallShadow(s).Z = gBOT(s).Z + s/1000 + 1.04 - 25

		'** No shadow if ball is off the main playfield (this may need to be adjusted per table)
		Else
			objBallShadow(s).visible = 0
		End If
	Next
End Sub


'******************************************************
'	ZPHY:  GNEREAL ADVICE ON PHYSICS
'******************************************************
'
' It's advised that flipper corrections, dampeners, and general physics settings should all be updated per these
' examples as all of these improvements work together to provide a realistic physics simulation.
'
' Tutorial videos provided by Bord
' Adding nFozzy roth physics : pt1 rubber dampeners 				https://youtu.be/AXX3aen06FM?si=Xqd-rcaqTlgEd_wx
' Adding nFozzy roth physics : pt2 flipper physics 					https://youtu.be/VSBFuK2RCPE?si=i8ne8Ao2co8rt7fy
' Adding nFozzy roth physics : pt3 other elements 					https://youtu.be/JN8HEJapCvs?si=hvgMOk-ej1BEYjJv
'
' Note: BallMass must be set to 1. BallSize should be set to 50 (in other words the ball radius is 25)
'
' Recommended Table Physics Settings
' | Gravity Constant             | 0.97      |
' | Playfield Friction           | 0.15-0.25 |
' | Playfield Elasticity         | 0.25      |
' | Playfield Elasticity Falloff | 0         |
' | Playfield Scatter            | 0         |
' | Default Element Scatter      | 2         |
'
' Bumpers
' | Force         | 12-15    |
' | Hit Threshold | 1.6-2    |
' | Scatter Angle | 2        |
'
' Slingshots
' | Hit Threshold      | 2    |
' | Slingshot Force    | 3-5  |
' | Slingshot Theshold | 2-3  |
' | Elasticity         | 0.85 |
' | Friction           | 0.8  |
' | Scatter Angle      | 1    |

'******************************************************
'	ZNFF:  FLIPPER CORRECTIONS by nFozzy
'******************************************************
'
' There are several steps for taking advantage of nFozzy's flipper solution.  At a high level we'll need the following:
'	1. flippers with specific physics settings
'	2. custom triggers for each flipper (TriggerLF, TriggerRF)
'	3. and, special scripting
'
' TriggerLF and RF should now be 27 vp units from the flippers. In addition, 3 degrees should be added to the end angle
' when creating these triggers.
'
' RF.ReProcessBalls Activeball and LF.ReProcessBalls Activeball must be added the flipper_collide subs.
'
' A common mistake is incorrect flipper length.  A 3-inch flipper with rubbers will be about 3.125 inches long.
' This translates to about 147 vp units.  Therefore, the flipper start radius + the flipper length + the flipper end
' radius should  equal approximately 147 vp units. Another common mistake is is that sometimes the right flipper
' angle was set with a large postive value (like 238 or something). It should be using negative value (like -122).
'
' The following settings are a solid starting point for various eras of pinballs.
' |                    | EM's           | late 70's to mid 80's | mid 80's to early 90's | mid 90's and later |
' | ------------------ | -------------- | --------------------- | ---------------------- | ------------------ |
' | Mass               | 1              | 1                     | 1                      | 1                  |
' | Strength           | 500-1000 (750) | 1400-1600 (1500)      | 2000-2600              | 3200-3300 (3250)   |
' | Elasticity         | 0.88           | 0.88                  | 0.88                   | 0.88               |
' | Elasticity Falloff | 0.15           | 0.15                  | 0.15                   | 0.15               |
' | Fricition          | 0.8-0.9        | 0.9                   | 0.9                    | 0.9                |
' | Return Strength    | 0.11           | 0.09                  | 0.07                   | 0.055              |
' | Coil Ramp Up       | 2.5            | 2.5                   | 2.5                    | 2.5                |
' | Scatter Angle      | 0              | 0                     | 0                      | 0                  |
' | EOS Torque         | 0.4            | 0.4                   | 0.375                  | 0.375              |
' | EOS Torque Angle   | 4              | 4                     | 6                      | 6                  |
'

'******************************************************
' Flippers Polarity (Select appropriate sub based on era)
'******************************************************

Dim LF : Set LF = New FlipperPolarity
Dim RF : Set RF = New FlipperPolarity

InitPolarity

'
''*******************************************
'' Late 70's to early 80's
'
'Sub InitPolarity()
'   dim x, a : a = Array(LF, RF)
'	for each x in a
'		x.AddPt "Ycoef", 0, RightFlipper.Y-65, 1 'disabled
'		x.AddPt "Ycoef", 1, RightFlipper.Y-11, 1
'		x.enabled = True
'		x.TimeDelay = 80
'		x.DebugOn=False ' prints some info in debugger
'
'
'        x.AddPt "Polarity", 0, 0, 0
'        x.AddPt "Polarity", 1, 0.05, - 2.7
'        x.AddPt "Polarity", 2, 0.16, - 2.7
'        x.AddPt "Polarity", 3, 0.22, - 0
'        x.AddPt "Polarity", 4, 0.25, - 0
'        x.AddPt "Polarity", 5, 0.3, - 1
'        x.AddPt "Polarity", 6, 0.4, - 2
'        x.AddPt "Polarity", 7, 0.5, - 2.7
'        x.AddPt "Polarity", 8, 0.65, - 1.8
'        x.AddPt "Polarity", 9, 0.75, - 0.5
'        x.AddPt "Polarity", 10, 0.81, - 0.5
'        x.AddPt "Polarity", 11, 0.88, 0
'        x.AddPt "Polarity", 12, 1.3, 0
'
'		x.AddPt "Velocity", 0, 0, 0.85
'		x.AddPt "Velocity", 1, 0.15, 0.85
'		x.AddPt "Velocity", 2, 0.2, 0.9
'		x.AddPt "Velocity", 3, 0.23, 0.95
'		x.AddPt "Velocity", 4, 0.41, 0.95
'		x.AddPt "Velocity", 5, 0.53, 0.95 '0.982
'		x.AddPt "Velocity", 6, 0.62, 1.0
'		x.AddPt "Velocity", 7, 0.702, 0.968
'		x.AddPt "Velocity", 8, 0.95,  0.968
'		x.AddPt "Velocity", 9, 1.03,  0.945
'		x.AddPt "Velocity", 10, 1.5,  0.945
'
'	Next
'
'	' SetObjects arguments: 1: name of object 2: flipper object: 3: Trigger object around flipper
'    LF.SetObjects "LF", LeftFlipper, TriggerLF
'    RF.SetObjects "RF", RightFlipper, TriggerRF
'End Sub
'
'
'
''*******************************************
'' Mid 80's
'
'Sub InitPolarity()
'   dim x, a : a = Array(LF, RF)
'	for each x in a
'		x.AddPt "Ycoef", 0, RightFlipper.Y-65, 1 'disabled
'		x.AddPt "Ycoef", 1, RightFlipper.Y-11, 1
'		x.enabled = True
'		x.TimeDelay = 80
'		x.DebugOn=False ' prints some info in debugger
'
'		x.AddPt "Polarity", 0, 0, 0
'		x.AddPt "Polarity", 1, 0.05, - 3.7
'		x.AddPt "Polarity", 2, 0.16, - 3.7
'		x.AddPt "Polarity", 3, 0.22, - 0
'		x.AddPt "Polarity", 4, 0.25, - 0
'		x.AddPt "Polarity", 5, 0.3, - 2
'		x.AddPt "Polarity", 6, 0.4, - 3
'		x.AddPt "Polarity", 7, 0.5, - 3.7
'		x.AddPt "Polarity", 8, 0.65, - 2.3
'		x.AddPt "Polarity", 9, 0.75, - 1.5
'		x.AddPt "Polarity", 10, 0.81, - 1
'		x.AddPt "Polarity", 11, 0.88, 0
'		x.AddPt "Polarity", 12, 1.3, 0
'
'		x.AddPt "Velocity", 0, 0, 0.85
'		x.AddPt "Velocity", 1, 0.15, 0.85
'		x.AddPt "Velocity", 2, 0.2, 0.9
'		x.AddPt "Velocity", 3, 0.23, 0.95
'		x.AddPt "Velocity", 4, 0.41, 0.95
'		x.AddPt "Velocity", 5, 0.53, 0.95 '0.982
'		x.AddPt "Velocity", 6, 0.62, 1.0
'		x.AddPt "Velocity", 7, 0.702, 0.968
'		x.AddPt "Velocity", 8, 0.95,  0.968
'		x.AddPt "Velocity", 9, 1.03,  0.945
'		x.AddPt "Velocity", 10, 1.5,  0.945
'
'	Next
'
'	' SetObjects arguments: 1: name of object 2: flipper object: 3: Trigger object around flipper
'    LF.SetObjects "LF", LeftFlipper, TriggerLF
'    RF.SetObjects "RF", RightFlipper, TriggerRF
'End Sub
'
''*******************************************
''  Late 80's early 90's
'
'Sub InitPolarity()
'	dim x, a : a = Array(LF, RF)
'	for each x in a
'		x.AddPt "Ycoef", 0, RightFlipper.Y-65, 1 'disabled
'		x.AddPt "Ycoef", 1, RightFlipper.Y-11, 1
'		x.enabled = True
'		x.TimeDelay = 60
'		x.DebugOn=False ' prints some info in debugger
'
'		x.AddPt "Polarity", 0, 0, 0
'		x.AddPt "Polarity", 1, 0.05, - 5
'		x.AddPt "Polarity", 2, 0.16, - 5
'		x.AddPt "Polarity", 3, 0.22, - 0
'		x.AddPt "Polarity", 4, 0.25, - 0
'		x.AddPt "Polarity", 5, 0.3, - 2
'		x.AddPt "Polarity", 6, 0.4, - 3
'		x.AddPt "Polarity", 7, 0.5, - 4.0
'		x.AddPt "Polarity", 8, 0.7, - 3.5
'		x.AddPt "Polarity", 9, 0.75, - 3.0
'		x.AddPt "Polarity", 10, 0.8, - 2.5
'		x.AddPt "Polarity", 11, 0.85, - 2.0
'		x.AddPt "Polarity", 12, 0.9, - 1.5
'		x.AddPt "Polarity", 13, 0.95, - 1.0
'		x.AddPt "Polarity", 14, 1, - 0.5
'		x.AddPt "Polarity", 15, 1.1, 0
'		x.AddPt "Polarity", 16, 1.3, 0
'
'		x.AddPt "Velocity", 0, 0, 0.85
'		x.AddPt "Velocity", 1, 0.15, 0.85
'		x.AddPt "Velocity", 2, 0.2, 0.9
'		x.AddPt "Velocity", 3, 0.23, 0.95
'		x.AddPt "Velocity", 4, 0.41, 0.95
'		x.AddPt "Velocity", 5, 0.53, 0.95 '0.982
'		x.AddPt "Velocity", 6, 0.62, 1.0
'		x.AddPt "Velocity", 7, 0.702, 0.968
'		x.AddPt "Velocity", 8, 0.95,  0.968
'		x.AddPt "Velocity", 9, 1.03,  0.945
'		x.AddPt "Velocity", 10, 1.5,  0.945

'	Next
'
'	' SetObjects arguments: 1: name of object 2: flipper object: 3: Trigger object around flipper
'	LF.SetObjects "LF", LeftFlipper, TriggerLF
'	RF.SetObjects "RF", RightFlipper, TriggerRF
'End Sub

'*******************************************
' Early 90's and after

Sub InitPolarity()
	Dim x, a
	a = Array(LF, RF)
	For Each x In a
		x.AddPt "Ycoef", 0, RightFlipper.Y-65, 1 'disabled
		x.AddPt "Ycoef", 1, RightFlipper.Y-11, 1
		x.enabled = True
		x.TimeDelay = 60
		x.DebugOn=False ' prints some info in debugger

		x.AddPt "Polarity", 0, 0, 0
		x.AddPt "Polarity", 1, 0.05, - 5.5
		x.AddPt "Polarity", 2, 0.16, - 5.5
		x.AddPt "Polarity", 3, 0.20, - 0.75
		x.AddPt "Polarity", 4, 0.25, - 1.25
		x.AddPt "Polarity", 5, 0.3, - 1.75
		x.AddPt "Polarity", 6, 0.4, - 3.5
		x.AddPt "Polarity", 7, 0.5, - 5.25
		x.AddPt "Polarity", 8, 0.7, - 4.0
		x.AddPt "Polarity", 9, 0.75, - 3.5
		x.AddPt "Polarity", 10, 0.8, - 3.0
		x.AddPt "Polarity", 11, 0.85, - 2.5
		x.AddPt "Polarity", 12, 0.9, - 2.0
		x.AddPt "Polarity", 13, 0.95, - 1.5
		x.AddPt "Polarity", 14, 1, - 1.0
		x.AddPt "Polarity", 15, 1.05, -0.5
		x.AddPt "Polarity", 16, 1.1, 0
		x.AddPt "Polarity", 17, 1.3, 0

		x.AddPt "Velocity", 0, 0, 0.85
		x.AddPt "Velocity", 1, 0.23, 0.85
		x.AddPt "Velocity", 2, 0.27, 1
		x.AddPt "Velocity", 3, 0.3, 1
		x.AddPt "Velocity", 4, 0.35, 1
		x.AddPt "Velocity", 5, 0.6, 1 '0.982
		x.AddPt "Velocity", 6, 0.62, 1.0
		x.AddPt "Velocity", 7, 0.702, 0.968
		x.AddPt "Velocity", 8, 0.95,  0.968
		x.AddPt "Velocity", 9, 1.03,  0.945
		x.AddPt "Velocity", 10, 1.5,  0.945

	Next

	' SetObjects arguments: 1: name of object 2: flipper object: 3: Trigger object around flipper
	LF.SetObjects "LF", LeftFlipper, TriggerLF
	RF.SetObjects "RF", RightFlipper, TriggerRF
End Sub

'******************************************************
'  FLIPPER CORRECTION FUNCTIONS
'******************************************************

' modified 2023 by nFozzy
' Removed need for 'endpoint' objects
' Added 'createvents' type thing for TriggerLF / TriggerRF triggers.
' Removed AddPt function which complicated setup imo
' made DebugOn do something (prints some stuff in debugger)
'   Otherwise it should function exactly the same as before\
' modified 2024 by rothbauerw
' Added Reprocessballs for flipper collisions (LF.Reprocessballs Activeball and RF.Reprocessballs Activeball must be added to the flipper collide subs
' Improved handling to remove correction for backhand shots when the flipper is raised

Class FlipperPolarity
	Public DebugOn, Enabled
	Private FlipAt		'Timer variable (IE 'flip at 723,530ms...)
	Public TimeDelay		'delay before trigger turns off and polarity is disabled
	Private Flipper, FlipperStart, FlipperEnd, FlipperEndY, LR, PartialFlipCoef, FlipStartAngle
	Private Balls(20), balldata(20)
	Private Name

	Dim PolarityIn, PolarityOut
	Dim VelocityIn, VelocityOut
	Dim YcoefIn, YcoefOut
	Public Sub Class_Initialize
		ReDim PolarityIn(0)
		ReDim PolarityOut(0)
		ReDim VelocityIn(0)
		ReDim VelocityOut(0)
		ReDim YcoefIn(0)
		ReDim YcoefOut(0)
		Enabled = True
		TimeDelay = 50
		LR = 1
		Dim x
		For x = 0 To UBound(balls)
			balls(x) = Empty
			Set Balldata(x) = new SpoofBall
		Next
	End Sub

	Public Sub SetObjects(aName, aFlipper, aTrigger)

		If TypeName(aName) <> "String" Then MsgBox "FlipperPolarity: .SetObjects error: first argument must be a String (And name of Object). Found:" & TypeName(aName) End If
		If TypeName(aFlipper) <> "Flipper" Then MsgBox "FlipperPolarity: .SetObjects error: Second argument must be a flipper. Found:" & TypeName(aFlipper) End If
		If TypeName(aTrigger) <> "Trigger" Then MsgBox "FlipperPolarity: .SetObjects error: third argument must be a trigger. Found:" & TypeName(aTrigger) End If
		If aFlipper.EndAngle > aFlipper.StartAngle Then LR = -1 Else LR = 1 End If
		Name = aName
		Set Flipper = aFlipper
		FlipperStart = aFlipper.x
		FlipperEnd = Flipper.Length * Sin((Flipper.StartAngle / 57.295779513082320876798154814105)) + Flipper.X ' big floats for degree to rad conversion
		FlipperEndY = Flipper.Length * Cos(Flipper.StartAngle / 57.295779513082320876798154814105)*-1 + Flipper.Y

		Dim str
		str = "Sub " & aTrigger.name & "_Hit() : " & aName & ".AddBall ActiveBall : End Sub'"
		ExecuteGlobal(str)
		str = "Sub " & aTrigger.name & "_UnHit() : " & aName & ".PolarityCorrect ActiveBall : End Sub'"
		ExecuteGlobal(str)

	End Sub

	' Legacy: just no op
	Public Property Let EndPoint(aInput)

	End Property

	Public Sub AddPt(aChooseArray, aIDX, aX, aY) 'Index #, X position, (in) y Position (out)
		Select Case aChooseArray
			Case "Polarity"
				ShuffleArrays PolarityIn, PolarityOut, 1
				PolarityIn(aIDX) = aX
				PolarityOut(aIDX) = aY
				ShuffleArrays PolarityIn, PolarityOut, 0
			Case "Velocity"
				ShuffleArrays VelocityIn, VelocityOut, 1
				VelocityIn(aIDX) = aX
				VelocityOut(aIDX) = aY
				ShuffleArrays VelocityIn, VelocityOut, 0
			Case "Ycoef"
				ShuffleArrays YcoefIn, YcoefOut, 1
				YcoefIn(aIDX) = aX
				YcoefOut(aIDX) = aY
				ShuffleArrays YcoefIn, YcoefOut, 0
		End Select
	End Sub

	Public Sub AddBall(aBall)
		Dim x
		For x = 0 To UBound(balls)
			If IsEmpty(balls(x)) Then
				Set balls(x) = aBall
				Exit Sub
			End If
		Next
	End Sub

	Private Sub RemoveBall(aBall)
		Dim x
		For x = 0 To UBound(balls)
			If TypeName(balls(x) ) = "IBall" Then
				If aBall.ID = Balls(x).ID Then
					balls(x) = Empty
					Balldata(x).Reset
				End If
			End If
		Next
	End Sub

	Public Sub Fire()
		Flipper.RotateToEnd
		processballs
	End Sub

	Public Property Get Pos 'returns % position a ball. For debug stuff.
		Dim x
		For x = 0 To UBound(balls)
			If Not IsEmpty(balls(x)) Then
				pos = pSlope(Balls(x).x, FlipperStart, 0, FlipperEnd, 1)
			End If
		Next
	End Property

	Public Sub ProcessBalls() 'save data of balls in flipper range
		FlipAt = GameTime
		Dim x
		For x = 0 To UBound(balls)
			If Not IsEmpty(balls(x)) Then
				balldata(x).Data = balls(x)
			End If
		Next
		FlipStartAngle = Flipper.currentangle
		PartialFlipCoef = ((Flipper.StartAngle - Flipper.CurrentAngle) / (Flipper.StartAngle - Flipper.EndAngle))
		PartialFlipCoef = abs(PartialFlipCoef-1)
	End Sub

	Public Sub ReProcessBalls(aBall) 'save data of balls in flipper range
		If FlipperOn() Then
			Dim x
			For x = 0 To UBound(balls)
				If Not IsEmpty(balls(x)) Then
					if balls(x).ID = aBall.ID Then
						If isempty(balldata(x).ID) Then
							balldata(x).Data = balls(x)
						End If
					End If
				End If
			Next
		End If
	End Sub

	'Timer shutoff for polaritycorrect
	Private Function FlipperOn()
		If GameTime < FlipAt+TimeDelay Then
			FlipperOn = True
		End If
	End Function

	Public Sub PolarityCorrect(aBall)
		If FlipperOn() Then
			Dim tmp, BallPos, x, IDX, Ycoef, BalltoFlip, BalltoBase, NoCorrection, checkHit
			Ycoef = 1

			'y safety Exit
			If aBall.VelY > -8 Then 'ball going down
				RemoveBall aBall
				Exit Sub
			End If

			'Find balldata. BallPos = % on Flipper
			For x = 0 To UBound(Balls)
				If aBall.id = BallData(x).id And Not IsEmpty(BallData(x).id) Then
					idx = x
					BallPos = PSlope(BallData(x).x, FlipperStart, 0, FlipperEnd, 1)
					BalltoFlip = DistanceFromFlipperAngle(BallData(x).x, BallData(x).y, Flipper, FlipStartAngle)
					If ballpos > 0.65 Then  Ycoef = LinearEnvelope(BallData(x).Y, YcoefIn, YcoefOut)								'find safety coefficient 'ycoef' data
				End If
			Next

			If BallPos = 0 Then 'no ball data meaning the ball is entering and exiting pretty close to the same position, use current values.
				BallPos = PSlope(aBall.x, FlipperStart, 0, FlipperEnd, 1)
				If ballpos > 0.65 Then  Ycoef = LinearEnvelope(aBall.Y, YcoefIn, YcoefOut)												'find safety coefficient 'ycoef' data
				NoCorrection = 1
			Else
				checkHit = 50 + (20 * BallPos)

				If BalltoFlip > checkHit or (PartialFlipCoef < 0.5 and BallPos > 0.22) Then
					NoCorrection = 1
				Else
					NoCorrection = 0
				End If
			End If

			'Velocity correction
			If Not IsEmpty(VelocityIn(0) ) Then
				Dim VelCoef
				VelCoef = LinearEnvelope(BallPos, VelocityIn, VelocityOut)

				'If partialflipcoef < 1 Then VelCoef = PSlope(partialflipcoef, 0, 1, 1, VelCoef)

				If Enabled Then aBall.Velx = aBall.Velx*VelCoef
				If Enabled Then aBall.Vely = aBall.Vely*VelCoef
			End If

			'Polarity Correction (optional now)
			If Not IsEmpty(PolarityIn(0) ) Then
				Dim AddX
				AddX = LinearEnvelope(BallPos, PolarityIn, PolarityOut) * LR

				If Enabled and NoCorrection = 0 Then aBall.VelX = aBall.VelX + 1 * (AddX*ycoef*PartialFlipcoef*VelCoef)
			End If
			If DebugOn Then debug.print "PolarityCorrect" & " " & Name & " @ " & GameTime & " " & Round(BallPos*100) & "%" & " AddX:" & Round(AddX,2) & " Vel%:" & Round(VelCoef*100)
		End If
		RemoveBall aBall
	End Sub
End Class

'******************************************************
'  FLIPPER POLARITY AND RUBBER DAMPENER SUPPORTING FUNCTIONS
'******************************************************

' Used for flipper correction and rubber dampeners
Sub ShuffleArray(ByRef aArray, byVal offset) 'shuffle 1d array
	Dim x, aCount
	aCount = 0
	ReDim a(UBound(aArray) )
	For x = 0 To UBound(aArray)		'Shuffle objects in a temp array
		If Not IsEmpty(aArray(x) ) Then
			If IsObject(aArray(x)) Then
				Set a(aCount) = aArray(x)
			Else
				a(aCount) = aArray(x)
			End If
			aCount = aCount + 1
		End If
	Next
	If offset < 0 Then offset = 0
	ReDim aArray(aCount-1+offset)		'Resize original array
	For x = 0 To aCount-1				'set objects back into original array
		If IsObject(a(x)) Then
			Set aArray(x) = a(x)
		Else
			aArray(x) = a(x)
		End If
	Next
End Sub

' Used for flipper correction and rubber dampeners
Sub ShuffleArrays(aArray1, aArray2, offset)
	ShuffleArray aArray1, offset
	ShuffleArray aArray2, offset
End Sub

' Used for flipper correction, rubber dampeners, and drop targets
Function BallSpeed(ball) 'Calculates the ball speed
	BallSpeed = Sqr(ball.VelX^2 + ball.VelY^2 + ball.VelZ^2)
End Function

' Used for flipper correction and rubber dampeners
Function PSlope(Input, X1, Y1, X2, Y2)		'Set up line via two points, no clamping. Input X, output Y
	Dim x, y, b, m
	x = input
	m = (Y2 - Y1) / (X2 - X1)
	b = Y2 - m*X2
	Y = M*x+b
	PSlope = Y
End Function

' Used for flipper correction
Class spoofball
	Public X, Y, Z, VelX, VelY, VelZ, ID, Mass, Radius
	Public Property Let Data(aBall)
		With aBall
			x = .x
			y = .y
			z = .z
			velx = .velx
			vely = .vely
			velz = .velz
			id = .ID
			mass = .mass
			radius = .radius
		End With
	End Property
	Public Sub Reset()
		x = Empty
		y = Empty
		z = Empty
		velx = Empty
		vely = Empty
		velz = Empty
		id = Empty
		mass = Empty
		radius = Empty
	End Sub
End Class

' Used for flipper correction and rubber dampeners
Function LinearEnvelope(xInput, xKeyFrame, yLvl)
	Dim y 'Y output
	Dim L 'Line
	'find active line
	Dim ii
	For ii = 1 To UBound(xKeyFrame)
		If xInput <= xKeyFrame(ii) Then
			L = ii
			Exit For
		End If
	Next
	If xInput > xKeyFrame(UBound(xKeyFrame) ) Then L = UBound(xKeyFrame)		'catch line overrun
	Y = pSlope(xInput, xKeyFrame(L-1), yLvl(L-1), xKeyFrame(L), yLvl(L) )

	If xInput <= xKeyFrame(LBound(xKeyFrame) ) Then Y = yLvl(LBound(xKeyFrame) )		 'Clamp lower
	If xInput >= xKeyFrame(UBound(xKeyFrame) ) Then Y = yLvl(UBound(xKeyFrame) )		'Clamp upper

	LinearEnvelope = Y
End Function

'******************************************************
'  FLIPPER TRICKS
'******************************************************
' To add the flipper tricks you must
'	 - Include a call to FlipperCradleCollision from within OnBallBallCollision subroutine
'	 - Include a call the CheckLiveCatch from the LeftFlipper_Collide and RightFlipper_Collide subroutines
'	 - Include FlipperActivate and FlipperDeactivate in the Flipper solenoid subs

RightFlipper.timerinterval = 1
Rightflipper.timerenabled = True

Sub RightFlipper_timer()
	FlipperTricks LeftFlipper, LFPress, LFCount, LFEndAngle, LFState
	FlipperTricks RightFlipper, RFPress, RFCount, RFEndAngle, RFState
	FlipperNudge RightFlipper, RFEndAngle, RFEOSNudge, LeftFlipper, LFEndAngle
	FlipperNudge LeftFlipper, LFEndAngle, LFEOSNudge,  RightFlipper, RFEndAngle
End Sub

Dim LFEOSNudge, RFEOSNudge

Sub FlipperNudge(Flipper1, Endangle1, EOSNudge1, Flipper2, EndAngle2)
	Dim b
	'   Dim BOT
	'   BOT = GetBalls

	If Flipper1.currentangle = Endangle1 And EOSNudge1 <> 1 Then
		EOSNudge1 = 1
		'   debug.print Flipper1.currentangle &" = "& Endangle1 &"--"& Flipper2.currentangle &" = "& EndAngle2
		If Flipper2.currentangle = EndAngle2 Then
			For b = 0 To UBound(gBOT)
				If FlipperTrigger(gBOT(b).x, gBOT(b).y, Flipper1) Then
					'Debug.Print "ball in flip1. exit"
					Exit Sub
				End If
			Next
			For b = 0 To UBound(gBOT)
				If FlipperTrigger(gBOT(b).x, gBOT(b).y, Flipper2) Then
					gBOT(b).velx = gBOT(b).velx / 1.3
					gBOT(b).vely = gBOT(b).vely - 0.5
				End If
			Next
		End If
	Else
		If Abs(Flipper1.currentangle) > Abs(EndAngle1) + 30 Then EOSNudge1 = 0
	End If
End Sub


Dim FCCDamping: FCCDamping = 0.4

Sub FlipperCradleCollision(ball1, ball2, velocity)
	if velocity < 0.7 then exit sub		'filter out gentle collisions
    Dim DoDamping, coef
    DoDamping = false
    'Check left flipper
    If LeftFlipper.currentangle = LFEndAngle Then
		If FlipperTrigger(ball1.x, ball1.y, LeftFlipper) OR FlipperTrigger(ball2.x, ball2.y, LeftFlipper) Then DoDamping = true
    End If
    'Check right flipper
    If RightFlipper.currentangle = RFEndAngle Then
		If FlipperTrigger(ball1.x, ball1.y, RightFlipper) OR FlipperTrigger(ball2.x, ball2.y, RightFlipper) Then DoDamping = true
    End If
    If DoDamping Then
		coef = FCCDamping
        ball1.velx = ball1.velx * coef: ball1.vely = ball1.vely * coef: ball1.velz = ball1.velz * coef
        ball2.velx = ball2.velx * coef: ball2.vely = ball2.vely * coef: ball2.velz = ball2.velz * coef
    End If
End Sub

'*************************************************
'  Check ball distance from Flipper for Rem
'*************************************************

Function Distance(ax,ay,bx,by)
	Distance = Sqr((ax - bx) ^ 2 + (ay - by) ^ 2)
End Function

Function DistancePL(px,py,ax,ay,bx,by) 'Distance between a point and a line where point Is px,py
	DistancePL = Abs((by - ay) * px - (bx - ax) * py + bx * ay - by * ax) / Distance(ax,ay,bx,by)
End Function

Function Radians(Degrees)
	Radians = Degrees * PI / 180
End Function

Function AnglePP(ax,ay,bx,by)
	AnglePP = Atn2((by - ay),(bx - ax)) * 180 / PI
End Function

Function DistanceFromFlipper(ballx, bally, Flipper)
	DistanceFromFlipper = DistancePL(ballx, bally, Flipper.x, Flipper.y, Cos(Radians(Flipper.currentangle + 90)) + Flipper.x, Sin(Radians(Flipper.currentangle + 90)) + Flipper.y)
End Function

Function DistanceFromFlipperAngle(ballx, bally, Flipper, Angle)
	DistanceFromFlipperAngle = DistancePL(ballx, bally, Flipper.x, Flipper.y, Cos(Radians(Angle + 90)) + Flipper.x, Sin(Radians(angle + 90)) + Flipper.y)
End Function

Function FlipperTrigger(ballx, bally, Flipper)
	Dim DiffAngle
	DiffAngle = Abs(Flipper.currentangle - AnglePP(Flipper.x, Flipper.y, ballx, bally) - 90)
	If DiffAngle > 180 Then DiffAngle = DiffAngle - 360

	If DistanceFromFlipper(ballx,bally,Flipper) < 48 And DiffAngle <= 90 And Distance(ballx,bally,Flipper.x,Flipper.y) < Flipper.Length Then
		FlipperTrigger = True
	Else
		FlipperTrigger = False
	End If
End Function

'*************************************************
'  End - Check ball distance from Flipper for Rem
'*************************************************

Dim LFPress, LFPress1, RFPress, RFPress1, LFCount, RFCount
Dim LFState, RFState
Dim EOST, EOSA,Frampup, FElasticity,FReturn
Dim RFEndAngle, LFEndAngle

Const FlipperCoilRampupMode = 0 '0 = fast, 1 = medium, 2 = slow (tap passes should work)

LFState = 1
RFState = 1
EOST = leftflipper.eostorque
EOSA = leftflipper.eostorqueangle
Frampup = LeftFlipper.rampup
FElasticity = LeftFlipper.elasticity
FReturn = LeftFlipper.return
'Const EOSTnew = 1.5 'EM's to late 80's - new recommendation by rothbauerw (previously 1)
Const EOSTnew = 1.2 '90's and later - new recommendation by rothbauerw (previously 0.8)
Const EOSAnew = 1
Const EOSRampup = 0
Dim SOSRampup
Select Case FlipperCoilRampupMode
	Case 0
		SOSRampup = 2.5
	Case 1
		SOSRampup = 6
	Case 2
		SOSRampup = 8.5
End Select

Const LiveCatch = 16
Const LiveElasticity = 0.45
Const SOSEM = 0.815
'Const EOSReturn = 0.055  'EM's
'Const EOSReturn = 0.045  'late 70's to mid 80's
'Const EOSReturn = 0.035  'mid 80's to early 90's
Const EOSReturn = 0.025  'mid 90's and later

LFEndAngle = Leftflipper.endangle
RFEndAngle = RightFlipper.endangle

Sub FlipperActivate(Flipper, FlipperPress)
	FlipperPress = 1
	Flipper.Elasticity = FElasticity

	Flipper.eostorque = EOST
	Flipper.eostorqueangle = EOSA
End Sub

Sub FlipperDeactivate(Flipper, FlipperPress)
	FlipperPress = 0
	Flipper.eostorqueangle = EOSA
	Flipper.eostorque = EOST * EOSReturn / FReturn

	If Abs(Flipper.currentangle) <= Abs(Flipper.endangle) + 0.1 Then
		Dim b', BOT
		'		BOT = GetBalls

		For b = 0 To UBound(gBOT)
			If Distance(gBOT(b).x, gBOT(b).y, Flipper.x, Flipper.y) < 55 Then 'check for cradle
				If gBOT(b).vely >= - 0.4 Then gBOT(b).vely =  - 0.4
			End If
		Next
	End If
End Sub

Sub FlipperTricks (Flipper, FlipperPress, FCount, FEndAngle, FState)
	Dim Dir
	Dir = Flipper.startangle / Abs(Flipper.startangle) '-1 for Right Flipper

	If Abs(Flipper.currentangle) > Abs(Flipper.startangle) - 0.05 Then
		If FState <> 1 Then
			Flipper.rampup = SOSRampup
			Flipper.endangle = FEndAngle - 3 * Dir
			Flipper.Elasticity = FElasticity * SOSEM
			FCount = 0
			FState = 1
		End If
	ElseIf Abs(Flipper.currentangle) <= Abs(Flipper.endangle) And FlipperPress = 1 Then
		If FCount = 0 Then FCount = GameTime

		If FState <> 2 Then
			Flipper.eostorqueangle = EOSAnew
			Flipper.eostorque = EOSTnew
			Flipper.rampup = EOSRampup
			Flipper.endangle = FEndAngle
			FState = 2
		End If
	ElseIf Abs(Flipper.currentangle) > Abs(Flipper.endangle) + 0.01 And FlipperPress = 1 Then
		If FState <> 3 Then
			Flipper.eostorque = EOST
			Flipper.eostorqueangle = EOSA
			Flipper.rampup = Frampup
			Flipper.Elasticity = FElasticity
			FState = 3
		End If
	End If
End Sub

Const LiveDistanceMin = 5  'minimum distance In vp units from flipper base live catch dampening will occur
Const LiveDistanceMax = 114 'maximum distance in vp units from flipper base live catch dampening will occur (tip protection)
Const BaseDampen = 0.55

Sub CheckLiveCatch(ball, Flipper, FCount, parm) 'Experimental new live catch
    Dim Dir, LiveDist
    Dir = Flipper.startangle / Abs(Flipper.startangle)    '-1 for Right Flipper
    Dim LiveCatchBounce   'If live catch is not perfect, it won't freeze ball totally
    Dim CatchTime
    CatchTime = GameTime - FCount
    LiveDist = Abs(Flipper.x - ball.x)

    If CatchTime <= LiveCatch And parm > 3 And LiveDist > LiveDistanceMin And LiveDist < LiveDistanceMax Then
        If CatchTime <= LiveCatch * 0.5 Then   'Perfect catch only when catch time happens in the beginning of the window
            LiveCatchBounce = 0
        Else
            LiveCatchBounce = Abs((LiveCatch / 2) - CatchTime)  'Partial catch when catch happens a bit late
        End If

        If LiveCatchBounce = 0 And ball.velx * Dir > 0 And LiveDist > 30 Then ball.velx = 0

        If ball.velx * Dir > 0 And LiveDist < 30 Then
            ball.velx = BaseDampen * ball.velx
            ball.vely = BaseDampen * ball.vely
            ball.angmomx = BaseDampen * ball.angmomx
            ball.angmomy = BaseDampen * ball.angmomy
            ball.angmomz = BaseDampen * ball.angmomz
        Elseif LiveDist > 30 Then
            ball.vely = LiveCatchBounce * (32 / LiveCatch) ' Multiplier for inaccuracy bounce
            ball.angmomx = 0
            ball.angmomy = 0
            ball.angmomz = 0
        End If
    Else
        If Abs(Flipper.currentangle) <= Abs(Flipper.endangle) + 1 Then FlippersD.Dampenf ActiveBall, parm
    End If
End Sub

'******************************************************
'****  END FLIPPER CORRECTIONS
'******************************************************

'******************************************************
' 	ZDMP:  RUBBER  DAMPENERS
'******************************************************
' These are data mined bounce curves,
' dialed in with the in-game elasticity as much as possible to prevent angle / spin issues.
' Requires tracking ballspeed to calculate COR

Sub dPosts_Hit(idx)
	RubbersD.dampen ActiveBall
	TargetBouncer ActiveBall, 1
End Sub

Sub dSleeves_Hit(idx)
	SleevesD.Dampen ActiveBall
	TargetBouncer ActiveBall, 0.7
End Sub

Dim RubbersD				'frubber
Set RubbersD = New Dampener
RubbersD.name = "Rubbers"
RubbersD.debugOn = False	'shows info in textbox "TBPout"
RubbersD.Print = False	  'debug, reports In debugger (In vel, out cor); cor bounce curve (linear)

'for best results, try to match in-game velocity as closely as possible to the desired curve
'   RubbersD.addpoint 0, 0, 0.935   'point# (keep sequential), ballspeed, CoR (elasticity)
RubbersD.addpoint 0, 0, 1.1		 'point# (keep sequential), ballspeed, CoR (elasticity)
RubbersD.addpoint 1, 3.77, 0.97
RubbersD.addpoint 2, 5.76, 0.967	'dont take this as gospel. if you can data mine rubber elasticitiy, please help!
RubbersD.addpoint 3, 15.84, 0.874
RubbersD.addpoint 4, 56, 0.64	   'there's clamping so interpolate up to 56 at least

Dim SleevesD	'this is just rubber but cut down to 85%...
Set SleevesD = New Dampener
SleevesD.name = "Sleeves"
SleevesD.debugOn = False	'shows info in textbox "TBPout"
SleevesD.Print = False	  'debug, reports In debugger (In vel, out cor)
SleevesD.CopyCoef RubbersD, 0.85

'######################### Add new FlippersD Profile
'######################### Adjust these values to increase or lessen the elasticity

Dim FlippersD
Set FlippersD = New Dampener
FlippersD.name = "Flippers"
FlippersD.debugOn = False
FlippersD.Print = False
FlippersD.addpoint 0, 0, 1.1
FlippersD.addpoint 1, 3.77, 0.99
FlippersD.addpoint 2, 6, 0.99

Class Dampener
	Public Print, debugOn   'tbpOut.text
	Public name, Threshold  'Minimum threshold. Useful for Flippers, which don't have a hit threshold.
	Public ModIn, ModOut
	Private Sub Class_Initialize
		ReDim ModIn(0)
		ReDim Modout(0)
	End Sub

	Public Sub AddPoint(aIdx, aX, aY)
		ShuffleArrays ModIn, ModOut, 1
		ModIn(aIDX) = aX
		ModOut(aIDX) = aY
		ShuffleArrays ModIn, ModOut, 0
		If GameTime > 100 Then Report
	End Sub

	Public Sub Dampen(aBall)
		If threshold Then
			If BallSpeed(aBall) < threshold Then Exit Sub
		End If
		Dim RealCOR, DesiredCOR, str, coef
		DesiredCor = LinearEnvelope(cor.ballvel(aBall.id), ModIn, ModOut )
		RealCOR = BallSpeed(aBall) / (cor.ballvel(aBall.id) + 0.0001)
		coef = desiredcor / realcor
		If debugOn Then str = name & " In vel:" & Round(cor.ballvel(aBall.id),2 ) & vbNewLine & "desired cor: " & Round(desiredcor,4) & vbNewLine & _
		"actual cor: " & Round(realCOR,4) & vbNewLine & "ballspeed coef: " & Round(coef, 3) & vbNewLine
		If Print Then Debug.print Round(cor.ballvel(aBall.id),2) & ", " & Round(desiredcor,3)

		aBall.velx = aBall.velx * coef
		aBall.vely = aBall.vely * coef
		aBall.velz = aBall.velz * coef
		If debugOn Then TBPout.text = str
	End Sub

	Public Sub Dampenf(aBall, parm) 'Rubberizer is handle here
		Dim RealCOR, DesiredCOR, str, coef
		DesiredCor = LinearEnvelope(cor.ballvel(aBall.id), ModIn, ModOut )
		RealCOR = BallSpeed(aBall) / (cor.ballvel(aBall.id) + 0.0001)
		coef = desiredcor / realcor
		If Abs(aball.velx) < 2 And aball.vely < 0 And aball.vely >  - 3.75 Then
			aBall.velx = aBall.velx * coef
			aBall.vely = aBall.vely * coef
		End If
	End Sub

	Public Sub CopyCoef(aObj, aCoef) 'alternative addpoints, copy with coef
		Dim x
		For x = 0 To UBound(aObj.ModIn)
			addpoint x, aObj.ModIn(x), aObj.ModOut(x) * aCoef
		Next
	End Sub

	Public Sub Report() 'debug, reports all coords in tbPL.text
		If Not debugOn Then Exit Sub
		Dim a1, a2
		a1 = ModIn
		a2 = ModOut
		Dim str, x
		For x = 0 To UBound(a1)
			str = str & x & ": " & Round(a1(x),4) & ", " & Round(a2(x),4) & vbNewLine
		Next
		TBPout.text = str
	End Sub
End Class

'******************************************************
'  TRACK ALL BALL VELOCITIES
'  FOR RUBBER DAMPENER AND DROP TARGETS
'******************************************************

Dim cor
Set cor = New CoRTracker

Class CoRTracker
	Public ballvel, ballvelx, ballvely

	Private Sub Class_Initialize
		ReDim ballvel(0)
		ReDim ballvelx(0)
		ReDim ballvely(0)
	End Sub

	Public Sub Update()	'tracks in-ball-velocity
		Dim str, b, AllBalls, highestID
		allBalls = GetBalls

		For Each b In allballs
			If b.id >= HighestID Then highestID = b.id
		Next

		If UBound(ballvel) < highestID Then ReDim ballvel(highestID)	'set bounds
		If UBound(ballvelx) < highestID Then ReDim ballvelx(highestID)	'set bounds
		If UBound(ballvely) < highestID Then ReDim ballvely(highestID)	'set bounds

		For Each b In allballs
			ballvel(b.id) = BallSpeed(b)
			ballvelx(b.id) = b.velx
			ballvely(b.id) = b.vely
		Next
	End Sub
End Class

' Note, cor.update must be called in a 10 ms timer. The example table uses the GameTimer for this purpose, but sometimes a dedicated timer call RDampen is used.
'
'Sub RDampen_Timer
'	Cor.Update
'End Sub

'******************************************************
'****  END PHYSICS DAMPENERS
'******************************************************

'******************************************************
' 	ZBOU: VPW TargetBouncer for targets and posts by Iaakki, Wrd1972, Apophis
'******************************************************

Const TargetBouncerEnabled = 1	  '0 = normal standup targets, 1 = bouncy targets
Const TargetBouncerFactor = 0.9	 'Level of bounces. Recommmended value of 0.7-1

Sub TargetBouncer(aBall,defvalue)
	Dim zMultiplier, vel, vratio
	If TargetBouncerEnabled = 1 And aball.z < 30 Then
		'   debug.print "velx: " & aball.velx & " vely: " & aball.vely & " velz: " & aball.velz
		vel = BallSpeed(aBall)
		If aBall.velx = 0 Then vratio = 1 Else vratio = aBall.vely / aBall.velx
		Select Case Int(Rnd * 6) + 1
			Case 1
				zMultiplier = 0.2 * defvalue
			Case 2
				zMultiplier = 0.25 * defvalue
			Case 3
				zMultiplier = 0.3 * defvalue
			Case 4
				zMultiplier = 0.4 * defvalue
			Case 5
				zMultiplier = 0.45 * defvalue
			Case 6
				zMultiplier = 0.5 * defvalue
		End Select
		aBall.velz = Abs(vel * zMultiplier * TargetBouncerFactor)
		aBall.velx = Sgn(aBall.velx) * Sqr(Abs((vel ^ 2 - aBall.velz ^ 2) / (1 + vratio ^ 2)))
		aBall.vely = aBall.velx * vratio
		'   debug.print "---> velx: " & aball.velx & " vely: " & aball.vely & " velz: " & aball.velz
		'   debug.print "conservation check: " & BallSpeed(aBall)/vel
	End If
End Sub

'Add targets or posts to the TargetBounce collection if you want to activate the targetbouncer code from them
Sub TargetBounce_Hit(idx)
	TargetBouncer ActiveBall, 1
End Sub

'******************************************************
'	ZSSC: SLINGSHOT CORRECTION FUNCTIONS by apophis
'******************************************************
' To add these slingshot corrections:
'	 - On the table, add the endpoint primitives that define the two ends of the Slingshot
'	 - Initialize the SlingshotCorrection objects in InitSlingCorrection
'	 - Call the .VelocityCorrect methods from the respective _Slingshot event sub

Dim LS
Set LS = New SlingshotCorrection
Dim RS
Set RS = New SlingshotCorrection

InitSlingCorrection

Sub InitSlingCorrection
	LS.Object = LeftSlingshot
	LS.EndPoint1 = EndPoint1LS
	LS.EndPoint2 = EndPoint2LS

	RS.Object = RightSlingshot
	RS.EndPoint1 = EndPoint1RS
	RS.EndPoint2 = EndPoint2RS

	'Slingshot angle corrections (pt, BallPos in %, Angle in deg)
	' These values are best guesses. Retune them if needed based on specific table research.
	AddSlingsPt 0, 0.00, - 3
	AddSlingsPt 1, 0.30, - 5
	AddSlingsPt 2, 0.40,	-30
	AddSlingsPt 3, 0.60,	30
	AddSlingsPt 4, 0.70,	5
	AddSlingsPt 5, 1.00,	3
End Sub

Sub AddSlingsPt(idx, aX, aY)		'debugger wrapper for adjusting flipper script In-game
	Dim a
	a = Array(LS, RS)
	Dim x
	For Each x In a
		x.addpoint idx, aX, aY
	Next
End Sub

'' The following sub are needed, however they may exist somewhere else in the script. Uncomment below if needed
'Dim PI: PI = 4*Atn(1)
'Function dSin(degrees)
'	dsin = sin(degrees * Pi/180)
'End Function
'Function dCos(degrees)
'	dcos = cos(degrees * Pi/180)
'End Function
'
'Function RotPoint(x,y,angle)
'	dim rx, ry
'	rx = x*dCos(angle) - y*dSin(angle)
'	ry = x*dSin(angle) + y*dCos(angle)
'	RotPoint = Array(rx,ry)
'End Function

Class SlingshotCorrection
	Public DebugOn, Enabled
	Private Slingshot, SlingX1, SlingX2, SlingY1, SlingY2

	Public ModIn, ModOut

	Private Sub Class_Initialize
		ReDim ModIn(0)
		ReDim Modout(0)
		Enabled = True
	End Sub

	Public Property Let Object(aInput)
		Set Slingshot = aInput
	End Property

	Public Property Let EndPoint1(aInput)
		SlingX1 = aInput.x
		SlingY1 = aInput.y
	End Property

	Public Property Let EndPoint2(aInput)
		SlingX2 = aInput.x
		SlingY2 = aInput.y
	End Property

	Public Sub AddPoint(aIdx, aX, aY)
		ShuffleArrays ModIn, ModOut, 1
		ModIn(aIDX) = aX
		ModOut(aIDX) = aY
		ShuffleArrays ModIn, ModOut, 0
		If GameTime > 100 Then Report
	End Sub

	Public Sub Report() 'debug, reports all coords in tbPL.text
		If Not debugOn Then Exit Sub
		Dim a1, a2
		a1 = ModIn
		a2 = ModOut
		Dim str, x
		For x = 0 To UBound(a1)
			str = str & x & ": " & Round(a1(x),4) & ", " & Round(a2(x),4) & vbNewLine
		Next
		TBPout.text = str
	End Sub


	Public Sub VelocityCorrect(aBall)
		Dim BallPos, XL, XR, YL, YR

		'Assign right and left end points
		If SlingX1 < SlingX2 Then
			XL = SlingX1
			YL = SlingY1
			XR = SlingX2
			YR = SlingY2
		Else
			XL = SlingX2
			YL = SlingY2
			XR = SlingX1
			YR = SlingY1
		End If

		'Find BallPos = % on Slingshot
		If Not IsEmpty(aBall.id) Then
			If Abs(XR - XL) > Abs(YR - YL) Then
				BallPos = PSlope(aBall.x, XL, 0, XR, 1)
			Else
				BallPos = PSlope(aBall.y, YL, 0, YR, 1)
			End If
			If BallPos < 0 Then BallPos = 0
			If BallPos > 1 Then BallPos = 1
		End If

		'Velocity angle correction
		If Not IsEmpty(ModIn(0) ) Then
			Dim Angle, RotVxVy
			Angle = LinearEnvelope(BallPos, ModIn, ModOut)
			'   debug.print " BallPos=" & BallPos &" Angle=" & Angle
			'   debug.print " BEFORE: aBall.Velx=" & aBall.Velx &" aBall.Vely" & aBall.Vely
			RotVxVy = RotPoint(aBall.Velx,aBall.Vely,Angle)
			If Enabled Then aBall.Velx = RotVxVy(0)
			If Enabled Then aBall.Vely = RotVxVy(1)
			'   debug.print " AFTER: aBall.Velx=" & aBall.Velx &" aBall.Vely" & aBall.Vely
			'   debug.print " "
		End If
	End Sub
End Class

'******************************************************
'	ZBRL:  BALL ROLLING AND DROP SOUNDS
'******************************************************

' Be sure to call RollingUpdate in a timer with a 10ms interval see the GameTimer_Timer() sub

ReDim rolling(tnob)
InitRolling

Dim DropCount
ReDim DropCount(tnob)

Sub InitRolling
	Dim i
	For i = 0 To tnob
		rolling(i) = False
	Next
End Sub

Sub RollingUpdate()
	Dim b
	'   Dim BOT
	'   BOT = GetBalls

	' stop the sound of deleted balls
	For b = UBound(gBOT) + 1 To tnob - 1
		rolling(b) = False
		StopSound("BallRoll_" & b)
	Next

	' exit the sub if no balls on the table
	If UBound(gBOT) =  - 1 Then Exit Sub

	' play the rolling sound for each ball
	For b = 0 To UBound(gBOT)
		If BallVel(gBOT(b)) > 1 And gBOT(b).z < 30 Then
			rolling(b) = True
			PlaySound ("BallRoll_" & b), - 1, VolPlayfieldRoll(gBOT(b)) * BallRollVolume * VolumeDial, AudioPan(gBOT(b)), 0, PitchPlayfieldRoll(gBOT(b)), 1, 0, AudioFade(gBOT(b))
		Else
			If rolling(b) = True Then
				StopSound("BallRoll_" & b)
				rolling(b) = False
			End If
		End If

		' Ball Drop Sounds
		If gBOT(b).VelZ <  - 1 And gBOT(b).z < 55 And gBOT(b).z > 27 Then 'height adjust for ball drop sounds
			If DropCount(b) >= 5 Then
				DropCount(b) = 0
				If gBOT(b).velz >  - 7 Then
					RandomSoundBallBouncePlayfieldSoft gBOT(b)
				Else
					RandomSoundBallBouncePlayfieldHard gBOT(b)
				End If
			End If
		End If

		If DropCount(b) < 5 Then
			DropCount(b) = DropCount(b) + 1
		End If
	Next
End Sub

'******************************************************
'****  END BALL ROLLING AND DROP SOUNDS
'******************************************************

'******************************************************
' 	ZRRL: RAMP ROLLING SFX
'******************************************************

'Ball tracking ramp SFX 1.0
'   Reqirements:
'		  * Import A Sound File for each ball on the table for plastic ramps.  Call It RampLoop<Ball_Number> ex: RampLoop1, RampLoop2, ...
'		  * Import a Sound File for each ball on the table for wire ramps. Call it WireLoop<Ball_Number> ex: WireLoop1, WireLoop2, ...
'		  * Create a Timer called RampRoll, that is enabled, with a interval of 100
'		  * Set RampBAlls and RampType variable to Total Number of Balls
'	Usage:
'		  * Setup hit events and call WireRampOn True or WireRampOn False (True = Plastic ramp, False = Wire Ramp)
'		  * To stop tracking ball
'				 * call WireRampOff
'				 * Otherwise, the ball will auto remove if it's below 30 vp units
'

Dim RampMinLoops
RampMinLoops = 4

' RampBalls
' Setup:  Set the array length of x in RampBalls(x,2) Total Number of Balls on table + 1:  if tnob = 5, then RampBalls(6,2)
Dim RampBalls(6,2)
'x,0 = ball x,1 = ID, 2 = Protection against ending early (minimum amount of updates)

'0,0 is boolean on/off, 0,1 unused for now
RampBalls(0,0) = False

' RampType
' Setup: Set this array to the number Total number of balls that can be tracked at one time + 1.  5 ball multiball then set value to 6
' Description: Array type indexed on BallId and a values used to deterimine what type of ramp the ball is on: False = Wire Ramp, True = Plastic Ramp
Dim RampType(6)

Sub WireRampOn(input)
	Waddball ActiveBall, input
	RampRollUpdate
End Sub

Sub WireRampOff()
	WRemoveBall ActiveBall.ID
End Sub

' WaddBall (Active Ball, Boolean)
Sub Waddball(input, RampInput) 'This subroutine is called from WireRampOn to Add Balls to the RampBalls Array
	' This will loop through the RampBalls array checking each element of the array x, position 1
	' To see if the the ball was already added to the array.
	' If the ball is found then exit the subroutine
	Dim x
	For x = 1 To UBound(RampBalls)	'Check, don't add balls twice
		If RampBalls(x, 1) = input.id Then
			If Not IsEmpty(RampBalls(x,1) ) Then Exit Sub	'Frustating issue with BallId 0. Empty variable = 0
		End If
	Next

	' This will itterate through the RampBalls Array.
	' The first time it comes to a element in the array where the Ball Id (Slot 1) is empty.  It will add the current ball to the array
	' The RampBalls assigns the ActiveBall to element x,0 and ball id of ActiveBall to 0,1
	' The RampType(BallId) is set to RampInput
	' RampBalls in 0,0 is set to True, this will enable the timer and the timer is also turned on
	For x = 1 To UBound(RampBalls)
		If IsEmpty(RampBalls(x, 1)) Then
			Set RampBalls(x, 0) = input
			RampBalls(x, 1) = input.ID
			RampType(x) = RampInput
			RampBalls(x, 2) = 0
			'exit For
			RampBalls(0,0) = True
			RampRoll.Enabled = 1	 'Turn on timer
			'RampRoll.Interval = RampRoll.Interval 'reset timer
			Exit Sub
		End If
		If x = UBound(RampBalls) Then	 'debug
			Debug.print "WireRampOn error, ball queue Is full: " & vbNewLine & _
			RampBalls(0, 0) & vbNewLine & _
			TypeName(RampBalls(1, 0)) & " ID:" & RampBalls(1, 1) & "type:" & RampType(1) & vbNewLine & _
			TypeName(RampBalls(2, 0)) & " ID:" & RampBalls(2, 1) & "type:" & RampType(2) & vbNewLine & _
			TypeName(RampBalls(3, 0)) & " ID:" & RampBalls(3, 1) & "type:" & RampType(3) & vbNewLine & _
			TypeName(RampBalls(4, 0)) & " ID:" & RampBalls(4, 1) & "type:" & RampType(4) & vbNewLine & _
			TypeName(RampBalls(5, 0)) & " ID:" & RampBalls(5, 1) & "type:" & RampType(5) & vbNewLine & _
			" "
		End If
	Next
End Sub

' WRemoveBall (BallId)
Sub WRemoveBall(ID) 'This subroutine is called from the RampRollUpdate subroutine and is used to remove and stop the ball rolling sounds
	'   Debug.Print "In WRemoveBall() + Remove ball from loop array"
	Dim ballcount
	ballcount = 0
	Dim x
	For x = 1 To UBound(RampBalls)
		If ID = RampBalls(x, 1) Then 'remove ball
			Set RampBalls(x, 0) = Nothing
			RampBalls(x, 1) = Empty
			RampType(x) = Empty
			StopSound("RampLoop" & x)
			StopSound("wireloop" & x)
		End If
		'if RampBalls(x,1) = Not IsEmpty(Rampballs(x,1) then ballcount = ballcount + 1
		If Not IsEmpty(Rampballs(x,1)) Then ballcount = ballcount + 1
	Next
	If BallCount = 0 Then RampBalls(0,0) = False	'if no balls in queue, disable timer update
End Sub

Sub RampRoll_Timer()
	RampRollUpdate
End Sub

Sub RampRollUpdate()	'Timer update
	Dim x
	For x = 1 To UBound(RampBalls)
		If Not IsEmpty(RampBalls(x,1) ) Then
			If BallVel(RampBalls(x,0) ) > 1 Then ' if ball is moving, play rolling sound
				If RampType(x) Then
					PlaySound("RampLoop" & x), - 1, VolPlayfieldRoll(RampBalls(x,0)) * RampRollVolume * VolumeDial, AudioPan(RampBalls(x,0)), 0, BallPitchV(RampBalls(x,0)), 1, 0, AudioFade(RampBalls(x,0))
					StopSound("wireloop" & x)
				Else
					StopSound("RampLoop" & x)
					PlaySound("wireloop" & x), - 1, VolPlayfieldRoll(RampBalls(x,0)) * RampRollVolume * VolumeDial, AudioPan(RampBalls(x,0)), 0, BallPitch(RampBalls(x,0)), 1, 0, AudioFade(RampBalls(x,0))
				End If
				RampBalls(x, 2) = RampBalls(x, 2) + 1
			Else
				StopSound("RampLoop" & x)
				StopSound("wireloop" & x)
			End If
			If RampBalls(x,0).Z < 30 And RampBalls(x, 2) > RampMinLoops Then	'if ball is on the PF, remove  it
				StopSound("RampLoop" & x)
				StopSound("wireloop" & x)
				Wremoveball RampBalls(x,1)
			End If
		Else
			StopSound("RampLoop" & x)
			StopSound("wireloop" & x)
		End If
	Next
	If Not RampBalls(0,0) Then RampRoll.enabled = 0
End Sub

' This can be used to debug the Ramp Roll time.  You need to enable the tbWR timer on the TextBox
Sub tbWR_Timer()	'debug textbox
	Me.text = "on? " & RampBalls(0, 0) & " timer: " & RampRoll.Enabled & vbNewLine & _
	"1 " & TypeName(RampBalls(1, 0)) & " ID:" & RampBalls(1, 1) & " type:" & RampType(1) & " Loops:" & RampBalls(1, 2) & vbNewLine & _
	"2 " & TypeName(RampBalls(2, 0)) & " ID:" & RampBalls(2, 1) & " type:" & RampType(2) & " Loops:" & RampBalls(2, 2) & vbNewLine & _
	"3 " & TypeName(RampBalls(3, 0)) & " ID:" & RampBalls(3, 1) & " type:" & RampType(3) & " Loops:" & RampBalls(3, 2) & vbNewLine & _
	"4 " & TypeName(RampBalls(4, 0)) & " ID:" & RampBalls(4, 1) & " type:" & RampType(4) & " Loops:" & RampBalls(4, 2) & vbNewLine & _
	"5 " & TypeName(RampBalls(5, 0)) & " ID:" & RampBalls(5, 1) & " type:" & RampType(5) & " Loops:" & RampBalls(5, 2) & vbNewLine & _
	"6 " & TypeName(RampBalls(6, 0)) & " ID:" & RampBalls(6, 1) & " type:" & RampType(6) & " Loops:" & RampBalls(6, 2) & vbNewLine & _
	" "
End Sub

Function BallPitch(ball) ' Calculates the pitch of the sound based on the ball speed
	BallPitch = pSlope(BallVel(ball), 1, - 1000, 60, 10000)
End Function

Function BallPitchV(ball) ' Calculates the pitch of the sound based on the ball speed Variation
	BallPitchV = pSlope(BallVel(ball), 1, - 4000, 60, 7000)
End Function

Sub RandomSoundRampStop(obj)
	Select Case Int(rnd*3)
		Case 0: PlaySoundAtVol "wireramp_stop1", obj, 0.2*VolumeDial:PlaySoundAtLevelActiveBall ("Rubber_Strong_1"), Vol(ActiveBall) * RubberStrongSoundFactor * 0.6
		Case 1: PlaySoundAtVol "wireramp_stop2", obj, 0.2*VolumeDial:PlaySoundAtLevelActiveBall ("Rubber_Strong_2"), Vol(ActiveBall) * RubberStrongSoundFactor * 0.6
		Case 2: PlaySoundAtVol "wireramp_stop3", obj, 0.2*VolumeDial:PlaySoundAtLevelActiveBall ("Rubber_1_Hard"), Vol(ActiveBall) * RubberStrongSoundFactor * 0.6
	End Select
End Sub

'******************************************************
'**** END RAMP ROLLING SFX
'******************************************************

'******************************************************
' 	ZFLE:  FLEEP MECHANICAL SOUNDS
'******************************************************

' This part in the script is an entire block that is dedicated to the physics sound system.
' Various scripts and sounds that may be pretty generic and could suit other WPC systems, but the most are tailored specifically for the TOM table

' Many of the sounds in this package can be added by creating collections and adding the appropriate objects to those collections.
' Create the following new collections:
'	 Metals (all metal objects, metal walls, metal posts, metal wire guides)
'	 Apron (the apron walls and plunger wall)
'	 Walls (all wood or plastic walls)
'	 Rollovers (wire rollover triggers, star triggers, or button triggers)
'	 Targets (standup or drop targets, these are hit sounds only ... you will want to add separate dropping sounds for drop targets)
'	 Gates (plate gates)
'	 GatesWire (wire gates)
'	 Rubbers (all rubbers including posts, sleeves, pegs, and bands)
' When creating the collections, make sure "Fire events for this collection" is checked.
' You'll also need to make sure "Has Hit Event" is checked for each object placed in these collections (not necessary for gates and triggers).
' Once the collections and objects are added, the save, close, and restart VPX.
'
' Many places in the script need to be modified to include the correct sound effect subroutine calls. The tutorial videos linked below demonstrate
' how to make these updates. But in summary the following needs to be updated:
'	- Nudging, plunger, coin-in, start button sounds will be added to the keydown and keyup subs.
'	- Flipper sounds in the flipper solenoid subs. Flipper collision sounds in the flipper collide subs.
'	- Bumpers, slingshots, drain, ball release, knocker, spinner, and saucers in their respective subs
'	- Ball rolling sounds sub
'
' Tutorial videos by Apophis
' Audio : Adding Fleep Part 1					https://youtu.be/rG35JVHxtx4?si=zdN9W4cZWEyXbOz_
' Audio : Adding Fleep Part 2					https://youtu.be/dk110pWMxGo?si=2iGMImXXZ0SFKVCh
' Audio : Adding Fleep Part 3					https://youtu.be/ESXWGJZY_EI?si=6D20E2nUM-xAw7xy


'///////////////////////////////  SOUNDS PARAMETERS  //////////////////////////////
Dim GlobalSoundLevel, CoinSoundLevel, PlungerReleaseSoundLevel, PlungerPullSoundLevel, NudgeLeftSoundLevel
Dim NudgeRightSoundLevel, NudgeCenterSoundLevel, StartButtonSoundLevel, RollingSoundFactor

CoinSoundLevel = 1					  'volume level; range [0, 1]
NudgeLeftSoundLevel = 1				 'volume level; range [0, 1]
NudgeRightSoundLevel = 1				'volume level; range [0, 1]
NudgeCenterSoundLevel = 1			   'volume level; range [0, 1]
StartButtonSoundLevel = 0.1			 'volume level; range [0, 1]
PlungerReleaseSoundLevel = 0.8 '1 wjr   'volume level; range [0, 1]
PlungerPullSoundLevel = 1			   'volume level; range [0, 1]
RollingSoundFactor = 1.1 / 5

'///////////////////////-----Solenoids, Kickers and Flash Relays-----///////////////////////
Dim FlipperUpAttackMinimumSoundLevel, FlipperUpAttackMaximumSoundLevel, FlipperUpAttackLeftSoundLevel, FlipperUpAttackRightSoundLevel
Dim FlipperUpSoundLevel, FlipperDownSoundLevel, FlipperLeftHitParm, FlipperRightHitParm
Dim SlingshotSoundLevel, BumperSoundFactor, KnockerSoundLevel

FlipperUpAttackMinimumSoundLevel = 0.010		'volume level; range [0, 1]
FlipperUpAttackMaximumSoundLevel = 0.635		'volume level; range [0, 1]
FlipperUpSoundLevel = 1.0					   'volume level; range [0, 1]
FlipperDownSoundLevel = 0.45					'volume level; range [0, 1]
FlipperLeftHitParm = FlipperUpSoundLevel		'sound helper; not configurable
FlipperRightHitParm = FlipperUpSoundLevel	   'sound helper; not configurable
SlingshotSoundLevel = 0.95					  'volume level; range [0, 1]
BumperSoundFactor = 4.25						'volume multiplier; must not be zero
KnockerSoundLevel = 1						   'volume level; range [0, 1]

'///////////////////////-----Ball Drops, Bumps and Collisions-----///////////////////////
Dim RubberStrongSoundFactor, RubberWeakSoundFactor, RubberFlipperSoundFactor,BallWithBallCollisionSoundFactor
Dim BallBouncePlayfieldSoftFactor, BallBouncePlayfieldHardFactor, PlasticRampDropToPlayfieldSoundLevel, WireRampDropToPlayfieldSoundLevel, DelayedBallDropOnPlayfieldSoundLevel
Dim WallImpactSoundFactor, MetalImpactSoundFactor, SubwaySoundLevel, SubwayEntrySoundLevel, ScoopEntrySoundLevel
Dim SaucerLockSoundLevel, SaucerKickSoundLevel

BallWithBallCollisionSoundFactor = 3.2		  'volume multiplier; must not be zero
RubberStrongSoundFactor = 0.055 / 5			 'volume multiplier; must not be zero
RubberWeakSoundFactor = 0.075 / 5			   'volume multiplier; must not be zero
RubberFlipperSoundFactor = 0.075 / 5			'volume multiplier; must not be zero
BallBouncePlayfieldSoftFactor = 0.025		   'volume multiplier; must not be zero
BallBouncePlayfieldHardFactor = 0.025		   'volume multiplier; must not be zero
DelayedBallDropOnPlayfieldSoundLevel = 0.8	  'volume level; range [0, 1]
WallImpactSoundFactor = 0.075				   'volume multiplier; must not be zero
MetalImpactSoundFactor = 0.075 / 3
SaucerLockSoundLevel = 0.8
SaucerKickSoundLevel = 0.8

'///////////////////////-----Gates, Spinners, Rollovers and Targets-----///////////////////////

Dim GateSoundLevel, TargetSoundFactor, SpinnerSoundLevel, RolloverSoundLevel, DTSoundLevel

GateSoundLevel = 0.5 / 5			'volume level; range [0, 1]
TargetSoundFactor = 0.0025 * 10	 'volume multiplier; must not be zero
DTSoundLevel = 0.25				 'volume multiplier; must not be zero
RolloverSoundLevel = 0.25		   'volume level; range [0, 1]
SpinnerSoundLevel = 0.5			 'volume level; range [0, 1]

'///////////////////////-----Ball Release, Guides and Drain-----///////////////////////
Dim DrainSoundLevel, BallReleaseSoundLevel, BottomArchBallGuideSoundFactor, FlipperBallGuideSoundFactor

DrainSoundLevel = 0.8				   'volume level; range [0, 1]
BallReleaseSoundLevel = 1			   'volume level; range [0, 1]
BottomArchBallGuideSoundFactor = 0.2	'volume multiplier; must not be zero
FlipperBallGuideSoundFactor = 0.015	 'volume multiplier; must not be zero

'///////////////////////-----Loops and Lanes-----///////////////////////
Dim ArchSoundFactor
ArchSoundFactor = 0.025 / 5			 'volume multiplier; must not be zero

'/////////////////////////////  SOUND PLAYBACK FUNCTIONS  ////////////////////////////
'/////////////////////////////  POSITIONAL SOUND PLAYBACK METHODS  ////////////////////////////
' Positional sound playback methods will play a sound, depending on the X,Y position of the table element or depending on ActiveBall object position
' These are similar subroutines that are less complicated to use (e.g. simply use standard parameters for the PlaySound call)
' For surround setup - positional sound playback functions will fade between front and rear surround channels and pan between left and right channels
' For stereo setup - positional sound playback functions will only pan between left and right channels
' For mono setup - positional sound playback functions will not pan between left and right channels and will not fade between front and rear channels

' PlaySound full syntax - PlaySound(string, int loopcount, float volume, float pan, float randompitch, int pitch, bool useexisting, bool restart, float front_rear_fade)
' Note - These functions will not work (currently) for walls/slingshots as these do not feature a simple, single X,Y position
Sub PlaySoundAtLevelStatic(playsoundparams, aVol, tableobj)
	PlaySound playsoundparams, 0, min(aVol,1) * VolumeDial, AudioPan(tableobj), 0, 0, 0, 0, AudioFade(tableobj)
End Sub

Sub PlaySoundAtLevelExistingStatic(playsoundparams, aVol, tableobj)
	PlaySound playsoundparams, 0, min(aVol,1) * VolumeDial, AudioPan(tableobj), 0, 0, 1, 0, AudioFade(tableobj)
End Sub

Sub PlaySoundAtLevelStaticLoop(playsoundparams, aVol, tableobj)
	PlaySound playsoundparams, - 1, min(aVol,1) * VolumeDial, AudioPan(tableobj), 0, 0, 0, 0, AudioFade(tableobj)
End Sub

Sub PlaySoundAtLevelStaticRandomPitch(playsoundparams, aVol, randomPitch, tableobj)
	PlaySound playsoundparams, 0, min(aVol,1) * VolumeDial, AudioPan(tableobj), randomPitch, 0, 0, 0, AudioFade(tableobj)
End Sub

Sub PlaySoundAtLevelActiveBall(playsoundparams, aVol)
	PlaySound playsoundparams, 0, min(aVol,1) * VolumeDial, AudioPan(ActiveBall), 0, 0, 0, 0, AudioFade(ActiveBall)
End Sub

Sub PlaySoundAtLevelExistingActiveBall(playsoundparams, aVol)
	PlaySound playsoundparams, 0, min(aVol,1) * VolumeDial, AudioPan(ActiveBall), 0, 0, 1, 0, AudioFade(ActiveBall)
End Sub

Sub PlaySoundAtLeveTimerActiveBall(playsoundparams, aVol, ballvariable)
	PlaySound playsoundparams, 0, min(aVol,1) * VolumeDial, AudioPan(ballvariable), 0, 0, 0, 0, AudioFade(ballvariable)
End Sub

Sub PlaySoundAtLevelTimerExistingActiveBall(playsoundparams, aVol, ballvariable)
	PlaySound playsoundparams, 0, min(aVol,1) * VolumeDial, AudioPan(ballvariable), 0, 0, 1, 0, AudioFade(ballvariable)
End Sub

Sub PlaySoundAtLevelRoll(playsoundparams, aVol, pitch)
	PlaySound playsoundparams, - 1, min(aVol,1) * VolumeDial, AudioPan(tableobj), randomPitch, 0, 0, 0, AudioFade(tableobj)
End Sub

' Previous Positional Sound Subs

Sub PlaySoundAt(soundname, tableobj)
	PlaySound soundname, 1, 1 * VolumeDial, AudioPan(tableobj), 0,0,0, 1, AudioFade(tableobj)
End Sub

Sub PlaySoundAtVol(soundname, tableobj, aVol)
	PlaySound soundname, 1, min(aVol,1) * VolumeDial, AudioPan(tableobj), 0,0,0, 1, AudioFade(tableobj)
End Sub

Sub PlaySoundAtBall(soundname)
	PlaySoundAt soundname, ActiveBall
End Sub

Sub PlaySoundAtBallVol (Soundname, aVol)
	PlaySound soundname, 1,min(aVol,1) * VolumeDial, AudioPan(ActiveBall), 0,0,0, 1, AudioFade(ActiveBall)
End Sub

Sub PlaySoundAtBallVolM (Soundname, aVol)
	PlaySound soundname, 1,min(aVol,1) * VolumeDial, AudioPan(ActiveBall), 0,0,0, 0, AudioFade(ActiveBall)
End Sub

Sub PlaySoundAtVolLoops(sound, tableobj, Vol, Loops)
	PlaySound sound, Loops, Vol * VolumeDial, AudioPan(tableobj), 0,0,0, 1, AudioFade(tableobj)
End Sub

'******************************************************
'  Fleep  Supporting Ball & Sound Functions
'******************************************************

Function AudioFade(tableobj) ' Fades between front and back of the table (for surround systems or 2x2 speakers, etc), depending on the Y position on the table. "table1" is the name of the table
	Dim tmp
	tmp = tableobj.y * 2 / tableheight - 1

	If tmp > 7000 Then
		tmp = 7000
	ElseIf tmp <  - 7000 Then
		tmp =  - 7000
	End If

	If tmp > 0 Then
		AudioFade = CSng(tmp ^ 10)
	Else
		AudioFade = CSng( - (( - tmp) ^ 10) )
	End If
End Function

Function AudioPan(tableobj) ' Calculates the pan for a tableobj based on the X position on the table. "table1" is the name of the table
	Dim tmp
	tmp = tableobj.x * 2 / tablewidth - 1

	If tmp > 7000 Then
		tmp = 7000
	ElseIf tmp <  - 7000 Then
		tmp =  - 7000
	End If

	If tmp > 0 Then
		AudioPan = CSng(tmp ^ 10)
	Else
		AudioPan = CSng( - (( - tmp) ^ 10) )
	End If
End Function

Function Vol(ball) ' Calculates the volume of the sound based on the ball speed
	Vol = CSng(BallVel(ball) ^ 2)
End Function

Function Volz(ball) ' Calculates the volume of the sound based on the ball speed
	Volz = CSng((ball.velz) ^ 2)
End Function

Function Pitch(ball) ' Calculates the pitch of the sound based on the ball speed
	Pitch = BallVel(ball) * 20
End Function

Function BallVel(ball) 'Calculates the ball speed
	BallVel = Int(Sqr((ball.VelX ^ 2) + (ball.VelY ^ 2) ) )
End Function

Function VolPlayfieldRoll(ball) ' Calculates the roll volume of the sound based on the ball speed
	VolPlayfieldRoll = RollingSoundFactor * 0.0005 * CSng(BallVel(ball) ^ 3)
End Function

Function PitchPlayfieldRoll(ball) ' Calculates the roll pitch of the sound based on the ball speed
	PitchPlayfieldRoll = BallVel(ball) ^ 2 * 15
End Function

Function RndInt(min, max) ' Sets a random number integer between min and max
	RndInt = Int(Rnd() * (max - min + 1) + min)
End Function

Function RndNum(min, max) ' Sets a random number between min and max
	RndNum = Rnd() * (max - min) + min
End Function

'/////////////////////////////  GENERAL SOUND SUBROUTINES  ////////////////////////////

Sub SoundStartButton()
	PlaySound ("Start_Button"), 0, StartButtonSoundLevel, 0, 0.25
End Sub

Sub SoundNudgeLeft()
	PlaySound ("Nudge_" & Int(Rnd * 2) + 1), 0, NudgeLeftSoundLevel * VolumeDial, - 0.1, 0.25
End Sub

Sub SoundNudgeRight()
	PlaySound ("Nudge_" & Int(Rnd * 2) + 1), 0, NudgeRightSoundLevel * VolumeDial, 0.1, 0.25
End Sub

Sub SoundNudgeCenter()
	PlaySound ("Nudge_" & Int(Rnd * 2) + 1), 0, NudgeCenterSoundLevel * VolumeDial, 0, 0.25
End Sub

Sub SoundPlungerPull()
	PlaySoundAtLevelStatic ("Plunger_Pull_1"), PlungerPullSoundLevel, Plunger
End Sub

Sub SoundPlungerReleaseBall()
	PlaySoundAtLevelStatic ("Plunger_Release_Ball"), PlungerReleaseSoundLevel, Plunger
End Sub

Sub SoundPlungerReleaseNoBall()
	PlaySoundAtLevelStatic ("Plunger_Release_No_Ball"), PlungerReleaseSoundLevel, Plunger
End Sub

'/////////////////////////////  KNOCKER SOLENOID  ////////////////////////////

Sub KnockerSolenoid()
	PlaySoundAtLevelStatic SoundFX("Knocker_1",DOFKnocker), KnockerSoundLevel, KnockerPosition
End Sub

'/////////////////////////////  DRAIN SOUNDS  ////////////////////////////

Sub RandomSoundDrain(drainswitch)
	PlaySoundAtLevelStatic ("Drain_" & Int(Rnd * 11) + 1), DrainSoundLevel, drainswitch
End Sub

'/////////////////////////////  TROUGH BALL RELEASE SOLENOID SOUNDS  ////////////////////////////

Sub RandomSoundBallRelease(drainswitch)
	PlaySoundAtLevelStatic SoundFX("BallRelease" & Int(Rnd * 7) + 1,DOFContactors), BallReleaseSoundLevel, drainswitch
End Sub

'/////////////////////////////  SLINGSHOT SOLENOID SOUNDS  ////////////////////////////

Sub RandomSoundSlingshotLeft(sling)
	PlaySoundAtLevelStatic SoundFX("Sling_L" & Int(Rnd * 10) + 1,DOFContactors), SlingshotSoundLevel, Sling
End Sub

Sub RandomSoundSlingshotRight(sling)
	PlaySoundAtLevelStatic SoundFX("Sling_R" & Int(Rnd * 8) + 1,DOFContactors), SlingshotSoundLevel, Sling
End Sub

'/////////////////////////////  BUMPER SOLENOID SOUNDS  ////////////////////////////

Sub RandomSoundBumperTop(Bump)
	PlaySoundAtLevelStatic SoundFX("Bumpers_Top_" & Int(Rnd * 5) + 1,DOFContactors), Vol(ActiveBall) * BumperSoundFactor, Bump
End Sub

Sub RandomSoundBumperMiddle(Bump)
	PlaySoundAtLevelStatic SoundFX("Bumpers_Middle_" & Int(Rnd * 5) + 1,DOFContactors), Vol(ActiveBall) * BumperSoundFactor, Bump
End Sub

Sub RandomSoundBumperBottom(Bump)
	PlaySoundAtLevelStatic SoundFX("Bumpers_Bottom_" & Int(Rnd * 5) + 1,DOFContactors), Vol(ActiveBall) * BumperSoundFactor, Bump
End Sub

'/////////////////////////////  SPINNER SOUNDS  ////////////////////////////

Sub SoundSpinner(spinnerswitch)
	PlaySoundAtLevelStatic ("Spinner"), SpinnerSoundLevel, spinnerswitch
End Sub

'/////////////////////////////  FLIPPER BATS SOUND SUBROUTINES  ////////////////////////////
'/////////////////////////////  FLIPPER BATS SOLENOID ATTACK SOUND  ////////////////////////////

Sub SoundFlipperUpAttackLeft(flipper)
	FlipperUpAttackLeftSoundLevel = RndNum(FlipperUpAttackMinimumSoundLevel, FlipperUpAttackMaximumSoundLevel)
	PlaySoundAtLevelStatic SoundFX("Flipper_Attack-L01",DOFFlippers), FlipperUpAttackLeftSoundLevel, flipper
End Sub

Sub SoundFlipperUpAttackRight(flipper)
	FlipperUpAttackRightSoundLevel = RndNum(FlipperUpAttackMinimumSoundLevel, FlipperUpAttackMaximumSoundLevel)
	PlaySoundAtLevelStatic SoundFX("Flipper_Attack-R01",DOFFlippers), FlipperUpAttackLeftSoundLevel, flipper
End Sub

'/////////////////////////////  FLIPPER BATS SOLENOID CORE SOUND  ////////////////////////////

Sub RandomSoundFlipperUpLeft(flipper)
	PlaySoundAtLevelStatic SoundFX("Flipper_L0" & Int(Rnd * 9) + 1,DOFFlippers), FlipperLeftHitParm, Flipper
End Sub

Sub RandomSoundFlipperUpRight(flipper)
	PlaySoundAtLevelStatic SoundFX("Flipper_R0" & Int(Rnd * 9) + 1,DOFFlippers), FlipperRightHitParm, Flipper
End Sub

Sub RandomSoundReflipUpLeft(flipper)
	PlaySoundAtLevelStatic SoundFX("Flipper_ReFlip_L0" & Int(Rnd * 3) + 1,DOFFlippers), (RndNum(0.8, 1)) * FlipperUpSoundLevel, Flipper
End Sub

Sub RandomSoundReflipUpRight(flipper)
	PlaySoundAtLevelStatic SoundFX("Flipper_ReFlip_R0" & Int(Rnd * 3) + 1,DOFFlippers), (RndNum(0.8, 1)) * FlipperUpSoundLevel, Flipper
End Sub

Sub RandomSoundFlipperDownLeft(flipper)
	PlaySoundAtLevelStatic SoundFX("Flipper_Left_Down_" & Int(Rnd * 7) + 1,DOFFlippers), FlipperDownSoundLevel, Flipper
End Sub

Sub RandomSoundFlipperDownRight(flipper)
	PlaySoundAtLevelStatic SoundFX("Flipper_Right_Down_" & Int(Rnd * 8) + 1,DOFFlippers), FlipperDownSoundLevel, Flipper
End Sub

'/////////////////////////////  FLIPPER BATS BALL COLLIDE SOUND  ////////////////////////////

Sub LeftFlipperCollide(parm)
	FlipperLeftHitParm = parm / 10
	If FlipperLeftHitParm > 1 Then
		FlipperLeftHitParm = 1
	End If
	FlipperLeftHitParm = FlipperUpSoundLevel * FlipperLeftHitParm
	RandomSoundRubberFlipper(parm)
End Sub

Sub RightFlipperCollide(parm)
	FlipperRightHitParm = parm / 10
	If FlipperRightHitParm > 1 Then
		FlipperRightHitParm = 1
	End If
	FlipperRightHitParm = FlipperUpSoundLevel * FlipperRightHitParm
	RandomSoundRubberFlipper(parm)
End Sub

Sub RandomSoundRubberFlipper(parm)
	PlaySoundAtLevelActiveBall ("Flipper_Rubber_" & Int(Rnd * 7) + 1), parm * RubberFlipperSoundFactor
End Sub

'/////////////////////////////  ROLLOVER SOUNDS  ////////////////////////////

Sub RandomSoundRollover()
	PlaySoundAtLevelActiveBall ("Rollover_" & Int(Rnd * 4) + 1), RolloverSoundLevel
End Sub

Sub Rollovers_Hit(idx)
	RandomSoundRollover
End Sub

'/////////////////////////////  VARIOUS PLAYFIELD SOUND SUBROUTINES  ////////////////////////////
'/////////////////////////////  RUBBERS AND POSTS  ////////////////////////////
'/////////////////////////////  RUBBERS - EVENTS  ////////////////////////////

Sub Rubbers_Hit(idx)
	Dim finalspeed
	finalspeed = Sqr(ActiveBall.velx * ActiveBall.velx + ActiveBall.vely * ActiveBall.vely)
	If finalspeed > 5 Then
		RandomSoundRubberStrong 1
	End If
	If finalspeed <= 5 Then
		RandomSoundRubberWeak()
	End If
End Sub

'/////////////////////////////  RUBBERS AND POSTS - STRONG IMPACTS  ////////////////////////////

Sub RandomSoundRubberStrong(voladj)
	Select Case Int(Rnd * 10) + 1
		Case 1
			PlaySoundAtLevelActiveBall ("Rubber_Strong_1"), Vol(ActiveBall) * RubberStrongSoundFactor * voladj
		Case 2
			PlaySoundAtLevelActiveBall ("Rubber_Strong_2"), Vol(ActiveBall) * RubberStrongSoundFactor * voladj
		Case 3
			PlaySoundAtLevelActiveBall ("Rubber_Strong_3"), Vol(ActiveBall) * RubberStrongSoundFactor * voladj
		Case 4
			PlaySoundAtLevelActiveBall ("Rubber_Strong_4"), Vol(ActiveBall) * RubberStrongSoundFactor * voladj
		Case 5
			PlaySoundAtLevelActiveBall ("Rubber_Strong_5"), Vol(ActiveBall) * RubberStrongSoundFactor * voladj
		Case 6
			PlaySoundAtLevelActiveBall ("Rubber_Strong_6"), Vol(ActiveBall) * RubberStrongSoundFactor * voladj
		Case 7
			PlaySoundAtLevelActiveBall ("Rubber_Strong_7"), Vol(ActiveBall) * RubberStrongSoundFactor * voladj
		Case 8
			PlaySoundAtLevelActiveBall ("Rubber_Strong_8"), Vol(ActiveBall) * RubberStrongSoundFactor * voladj
		Case 9
			PlaySoundAtLevelActiveBall ("Rubber_Strong_9"), Vol(ActiveBall) * RubberStrongSoundFactor * voladj
		Case 10
			PlaySoundAtLevelActiveBall ("Rubber_1_Hard"), Vol(ActiveBall) * RubberStrongSoundFactor * 0.6 * voladj
	End Select
End Sub

'/////////////////////////////  RUBBERS AND POSTS - WEAK IMPACTS  ////////////////////////////

Sub RandomSoundRubberWeak()
	PlaySoundAtLevelActiveBall ("Rubber_" & Int(Rnd * 9) + 1), Vol(ActiveBall) * RubberWeakSoundFactor
End Sub

'/////////////////////////////  WALL IMPACTS  ////////////////////////////

Sub Walls_Hit(idx)
	RandomSoundWall()
End Sub

Sub RandomSoundWall()
	Dim finalspeed
	finalspeed = Sqr(ActiveBall.velx * ActiveBall.velx + ActiveBall.vely * ActiveBall.vely)
	If finalspeed > 16 Then
		Select Case Int(Rnd * 5) + 1
			Case 1
				PlaySoundAtLevelExistingActiveBall ("Wall_Hit_1"), Vol(ActiveBall) * WallImpactSoundFactor
			Case 2
				PlaySoundAtLevelExistingActiveBall ("Wall_Hit_2"), Vol(ActiveBall) * WallImpactSoundFactor
			Case 3
				PlaySoundAtLevelExistingActiveBall ("Wall_Hit_5"), Vol(ActiveBall) * WallImpactSoundFactor
			Case 4
				PlaySoundAtLevelExistingActiveBall ("Wall_Hit_7"), Vol(ActiveBall) * WallImpactSoundFactor
			Case 5
				PlaySoundAtLevelExistingActiveBall ("Wall_Hit_9"), Vol(ActiveBall) * WallImpactSoundFactor
		End Select
	End If
	If finalspeed >= 6 And finalspeed <= 16 Then
		Select Case Int(Rnd * 4) + 1
			Case 1
				PlaySoundAtLevelExistingActiveBall ("Wall_Hit_3"), Vol(ActiveBall) * WallImpactSoundFactor
			Case 2
				PlaySoundAtLevelExistingActiveBall ("Wall_Hit_4"), Vol(ActiveBall) * WallImpactSoundFactor
			Case 3
				PlaySoundAtLevelExistingActiveBall ("Wall_Hit_6"), Vol(ActiveBall) * WallImpactSoundFactor
			Case 4
				PlaySoundAtLevelExistingActiveBall ("Wall_Hit_8"), Vol(ActiveBall) * WallImpactSoundFactor
		End Select
	End If
	If finalspeed < 6 Then
		Select Case Int(Rnd * 3) + 1
			Case 1
				PlaySoundAtLevelExistingActiveBall ("Wall_Hit_4"), Vol(ActiveBall) * WallImpactSoundFactor
			Case 2
				PlaySoundAtLevelExistingActiveBall ("Wall_Hit_6"), Vol(ActiveBall) * WallImpactSoundFactor
			Case 3
				PlaySoundAtLevelExistingActiveBall ("Wall_Hit_8"), Vol(ActiveBall) * WallImpactSoundFactor
		End Select
	End If
End Sub

'/////////////////////////////  METAL TOUCH SOUNDS  ////////////////////////////

Sub RandomSoundMetal()
	PlaySoundAtLevelActiveBall ("Metal_Touch_" & Int(Rnd * 13) + 1), Vol(ActiveBall) * MetalImpactSoundFactor
End Sub

'/////////////////////////////  METAL - EVENTS  ////////////////////////////

Sub Metals_Hit (idx)
	RandomSoundMetal
End Sub

Sub ShooterDiverter_collide(idx)
	RandomSoundMetal
End Sub

'/////////////////////////////  BOTTOM ARCH BALL GUIDE  ////////////////////////////
'/////////////////////////////  BOTTOM ARCH BALL GUIDE - SOFT BOUNCES  ////////////////////////////

Sub RandomSoundBottomArchBallGuide()
	Dim finalspeed
	finalspeed = Sqr(ActiveBall.velx * ActiveBall.velx + ActiveBall.vely * ActiveBall.vely)
	If finalspeed > 16 Then
		PlaySoundAtLevelActiveBall ("Apron_Bounce_" & Int(Rnd * 2) + 1), Vol(ActiveBall) * BottomArchBallGuideSoundFactor
	End If
	If finalspeed >= 6 And finalspeed <= 16 Then
		Select Case Int(Rnd * 2) + 1
			Case 1
				PlaySoundAtLevelActiveBall ("Apron_Bounce_1"), Vol(ActiveBall) * BottomArchBallGuideSoundFactor
			Case 2
				PlaySoundAtLevelActiveBall ("Apron_Bounce_Soft_1"), Vol(ActiveBall) * BottomArchBallGuideSoundFactor
		End Select
	End If
	If finalspeed < 6 Then
		Select Case Int(Rnd * 2) + 1
			Case 1
				PlaySoundAtLevelActiveBall ("Apron_Bounce_Soft_1"), Vol(ActiveBall) * BottomArchBallGuideSoundFactor
			Case 2
				PlaySoundAtLevelActiveBall ("Apron_Medium_3"), Vol(ActiveBall) * BottomArchBallGuideSoundFactor
		End Select
	End If
End Sub

'/////////////////////////////  BOTTOM ARCH BALL GUIDE - HARD HITS  ////////////////////////////

Sub RandomSoundBottomArchBallGuideHardHit()
	PlaySoundAtLevelActiveBall ("Apron_Hard_Hit_" & Int(Rnd * 3) + 1), BottomArchBallGuideSoundFactor * 0.25
End Sub

Sub Apron_Hit (idx)
	If Abs(cor.ballvelx(ActiveBall.id) < 4) And cor.ballvely(ActiveBall.id) > 7 Then
		RandomSoundBottomArchBallGuideHardHit()
	Else
		RandomSoundBottomArchBallGuide
	End If
End Sub

'/////////////////////////////  FLIPPER BALL GUIDE  ////////////////////////////

Sub RandomSoundFlipperBallGuide()
	Dim finalspeed
	finalspeed = Sqr(ActiveBall.velx * ActiveBall.velx + ActiveBall.vely * ActiveBall.vely)
	If finalspeed > 16 Then
		Select Case Int(Rnd * 2) + 1
			Case 1
				PlaySoundAtLevelActiveBall ("Apron_Hard_1"),  Vol(ActiveBall) * FlipperBallGuideSoundFactor
			Case 2
				PlaySoundAtLevelActiveBall ("Apron_Hard_2"),  Vol(ActiveBall) * 0.8 * FlipperBallGuideSoundFactor
		End Select
	End If
	If finalspeed >= 6 And finalspeed <= 16 Then
		PlaySoundAtLevelActiveBall ("Apron_Medium_" & Int(Rnd * 3) + 1),  Vol(ActiveBall) * FlipperBallGuideSoundFactor
	End If
	If finalspeed < 6 Then
		PlaySoundAtLevelActiveBall ("Apron_Soft_" & Int(Rnd * 7) + 1),  Vol(ActiveBall) * FlipperBallGuideSoundFactor
	End If
End Sub

'/////////////////////////////  TARGET HIT SOUNDS  ////////////////////////////

Sub RandomSoundTargetHitStrong()
	PlaySoundAtLevelActiveBall SoundFX("Target_Hit_" & Int(Rnd * 4) + 5,DOFTargets), Vol(ActiveBall) * 0.45 * TargetSoundFactor
End Sub

Sub RandomSoundTargetHitWeak()
	PlaySoundAtLevelActiveBall SoundFX("Target_Hit_" & Int(Rnd * 4) + 1,DOFTargets), Vol(ActiveBall) * TargetSoundFactor
End Sub

Sub PlayTargetSound()
	Dim finalspeed
	finalspeed = Sqr(ActiveBall.velx * ActiveBall.velx + ActiveBall.vely * ActiveBall.vely)
	If finalspeed > 10 Then
		RandomSoundTargetHitStrong()
		RandomSoundBallBouncePlayfieldSoft ActiveBall
	Else
		RandomSoundTargetHitWeak()
	End If
End Sub

Sub Targets_Hit (idx)
	PlayTargetSound
End Sub

'/////////////////////////////  BALL BOUNCE SOUNDS  ////////////////////////////

Sub RandomSoundBallBouncePlayfieldSoft(aBall)
	Select Case Int(Rnd * 9) + 1
		Case 1
			PlaySoundAtLevelStatic ("Ball_Bounce_Playfield_Soft_1"), volz(aBall) * BallBouncePlayfieldSoftFactor, aBall
		Case 2
			PlaySoundAtLevelStatic ("Ball_Bounce_Playfield_Soft_2"), volz(aBall) * BallBouncePlayfieldSoftFactor * 0.5, aBall
		Case 3
			PlaySoundAtLevelStatic ("Ball_Bounce_Playfield_Soft_3"), volz(aBall) * BallBouncePlayfieldSoftFactor * 0.8, aBall
		Case 4
			PlaySoundAtLevelStatic ("Ball_Bounce_Playfield_Soft_4"), volz(aBall) * BallBouncePlayfieldSoftFactor * 0.5, aBall
		Case 5
			PlaySoundAtLevelStatic ("Ball_Bounce_Playfield_Soft_5"), volz(aBall) * BallBouncePlayfieldSoftFactor, aBall
		Case 6
			PlaySoundAtLevelStatic ("Ball_Bounce_Playfield_Hard_1"), volz(aBall) * BallBouncePlayfieldSoftFactor * 0.2, aBall
		Case 7
			PlaySoundAtLevelStatic ("Ball_Bounce_Playfield_Hard_2"), volz(aBall) * BallBouncePlayfieldSoftFactor * 0.2, aBall
		Case 8
			PlaySoundAtLevelStatic ("Ball_Bounce_Playfield_Hard_5"), volz(aBall) * BallBouncePlayfieldSoftFactor * 0.2, aBall
		Case 9
			PlaySoundAtLevelStatic ("Ball_Bounce_Playfield_Hard_7"), volz(aBall) * BallBouncePlayfieldSoftFactor * 0.3, aBall
	End Select
End Sub

Sub RandomSoundBallBouncePlayfieldHard(aBall)
	PlaySoundAtLevelStatic ("Ball_Bounce_Playfield_Hard_" & Int(Rnd * 7) + 1), volz(aBall) * BallBouncePlayfieldHardFactor, aBall
End Sub

'/////////////////////////////  DELAYED DROP - TO PLAYFIELD - SOUND  ////////////////////////////

Sub RandomSoundDelayedBallDropOnPlayfield(aBall)
	Select Case Int(Rnd * 5) + 1
		Case 1
			PlaySoundAtLevelStatic ("Ball_Drop_Playfield_1_Delayed"), DelayedBallDropOnPlayfieldSoundLevel, aBall
		Case 2
			PlaySoundAtLevelStatic ("Ball_Drop_Playfield_2_Delayed"), DelayedBallDropOnPlayfieldSoundLevel, aBall
		Case 3
			PlaySoundAtLevelStatic ("Ball_Drop_Playfield_3_Delayed"), DelayedBallDropOnPlayfieldSoundLevel, aBall
		Case 4
			PlaySoundAtLevelStatic ("Ball_Drop_Playfield_4_Delayed"), DelayedBallDropOnPlayfieldSoundLevel, aBall
		Case 5
			PlaySoundAtLevelStatic ("Ball_Drop_Playfield_5_Delayed"), DelayedBallDropOnPlayfieldSoundLevel, aBall
	End Select
End Sub

'/////////////////////////////  BALL GATES AND BRACKET GATES SOUNDS  ////////////////////////////

Sub SoundPlayfieldGate()
	PlaySoundAtLevelStatic ("Gate_FastTrigger_" & Int(Rnd * 2) + 1), GateSoundLevel, ActiveBall
End Sub

Sub SoundHeavyGate()
	PlaySoundAtLevelStatic ("Gate_2"), GateSoundLevel, ActiveBall
End Sub

Sub Gates_hit(idx)
	SoundHeavyGate
End Sub

Sub GatesWire_hit(idx)
	SoundPlayfieldGate
End Sub

'/////////////////////////////  LEFT LANE ENTRANCE - SOUNDS  ////////////////////////////

Sub RandomSoundLeftArch()
	PlaySoundAtLevelActiveBall ("Arch_L" & Int(Rnd * 4) + 1), Vol(ActiveBall) * ArchSoundFactor
End Sub

Sub RandomSoundRightArch()
	PlaySoundAtLevelActiveBall ("Arch_R" & Int(Rnd * 4) + 1), Vol(ActiveBall) * ArchSoundFactor
End Sub

Sub Arch1_hit()
	If ActiveBall.velx > 1 Then SoundPlayfieldGate
	StopSound "Arch_L1"
	StopSound "Arch_L2"
	StopSound "Arch_L3"
	StopSound "Arch_L4"
End Sub

Sub Arch1_unhit()
	If ActiveBall.velx <  - 8 Then
		RandomSoundRightArch
	End If
End Sub

Sub Arch2_hit()
	If ActiveBall.velx < 1 Then SoundPlayfieldGate
	StopSound "Arch_R1"
	StopSound "Arch_R2"
	StopSound "Arch_R3"
	StopSound "Arch_R4"
End Sub

Sub Arch2_unhit()
	If ActiveBall.velx > 10 Then
		RandomSoundLeftArch
	End If
End Sub

'/////////////////////////////  SAUCERS (KICKER HOLES)  ////////////////////////////

Sub SoundSaucerLock()
	PlaySoundAtLevelStatic ("Saucer_Enter_" & Int(Rnd * 2) + 1), SaucerLockSoundLevel, ActiveBall
End Sub

Sub SoundSaucerKick(scenario, saucer)
	Select Case scenario
		Case 0
			PlaySoundAtLevelStatic SoundFX("Saucer_Empty", DOFContactors), SaucerKickSoundLevel, saucer
		Case 1
			PlaySoundAtLevelStatic SoundFX("Saucer_Kick", DOFContactors), SaucerKickSoundLevel, saucer
	End Select
End Sub

'/////////////////////////////  BALL COLLISION SOUND  ////////////////////////////

Sub OnBallBallCollision(ball1, ball2, velocity)

	FlipperCradleCollision ball1, ball2, velocity

	Dim snd
	Select Case Int(Rnd * 7) + 1
		Case 1
			snd = "Ball_Collide_1"
		Case 2
			snd = "Ball_Collide_2"
		Case 3
			snd = "Ball_Collide_3"
		Case 4
			snd = "Ball_Collide_4"
		Case 5
			snd = "Ball_Collide_5"
		Case 6
			snd = "Ball_Collide_6"
		Case 7
			snd = "Ball_Collide_7"
	End Select

	PlaySound (snd), 0, CSng(velocity) ^ 2 / 200 * BallWithBallCollisionSoundFactor * VolumeDial, AudioPan(ball1), 0, Pitch(ball1), 0, 0, AudioFade(ball1)
End Sub


'///////////////////////////  DROP TARGET HIT SOUNDS  ///////////////////////////

Sub RandomSoundDropTargetReset(obj)
	PlaySoundAtLevelStatic SoundFX("Drop_Target_Reset_" & Int(Rnd * 6) + 1,DOFContactors), 1, obj
End Sub

Sub SoundDropTargetDrop(obj)
	PlaySoundAtLevelStatic ("Drop_Target_Down_" & Int(Rnd * 6) + 1), 200, obj
End Sub

'/////////////////////////////  GI AND FLASHER RELAYS  ////////////////////////////

Const RelayFlashSoundLevel = 0.315  'volume level; range [0, 1];
Const RelayGISoundLevel = 1.05	  'volume level; range [0, 1];

Sub Sound_GI_Relay(toggle, obj)
	Select Case toggle
		Case 1
			PlaySoundAtLevelStatic ("Relay_GI_On"), 0.025 * RelayGISoundLevel, obj
		Case 0
			PlaySoundAtLevelStatic ("Relay_GI_Off"), 0.025 * RelayGISoundLevel, obj
	End Select
End Sub

Sub Sound_Flash_Relay(toggle, obj)
	Select Case toggle
		Case 1
			PlaySoundAtLevelStatic ("Relay_Flash_On"), 0.025 * RelayFlashSoundLevel, obj
		Case 0
			PlaySoundAtLevelStatic ("Relay_Flash_Off"), 0.025 * RelayFlashSoundLevel, obj
	End Select
End Sub

'/////////////////////////////////////////////////////////////////
'					End Mechanical Sounds
'/////////////////////////////////////////////////////////////////

'******************************************************
'****  FLEEP MECHANICAL SOUNDS
'******************************************************

'***************************************************************
' 	ZQUE: VPIN WORKSHOP ADVANCED QUEUING SYSTEM - 1.1.1
'***************************************************************
' WHAT IS IT?
' The VPin Workshop Advanced Queuing System allows table authors
' to put sub routine calls in a queue without creating a bunch
' of timers. There are many use cases for this: queuing sequences
' for light shows and DMD scenes, delaying solenoids until the
' DMD is finished playing all its sequences (such as holding a
' ball in a scoop), managing what actions take priority over
' others (e.g. an extra ball sequence is probably more important
' than a small jackpot), and many more.
'
' This system uses Scripting.Dictionary, a single timer, and the
' GameTime global to keep track of everything in the queue.
' This allows for better stability and a virtually unlimited
' number of items in the queue. It also allows for greater
' versatility, like pre-delays, queue delays, priorities, and
' even modifying items in the queue.
'
' The VPin Workshop Queuing System can replace vpmTimer as a
' proper queue system (each item depends on the previous)
' whereas vpmTimer is a collection of virtual timers that run
' in parallel. It also adds on other advanced functionality.
' However, this queue system does not have ROM support out of
' the box like vpmTimer does.
'
' I recommend reading all the comments before you implement the
' queuing system into your table.
'
' WHAT YOU NEED to use the queuing system:
' 1) Put this VBS file in your scripts folder.
' 2) Include this file via Scripting.FileSystemObject, and
'	ExecuteGlobal it.
' 3) Make one or more queues by constructing the vpwQueueManager:
'	Dim queue : Set queue = New vpwQueueManager
' 4) Create (or use) a timer that is always enabled and
'	preferably has an interval of 1 millisecond. Use a
'	higher number for less time precision but less resource
'	use. You only need one timer even if you
'	have multiple queues.
' 5) For each queue you created, call its Tick routine in
'	the timer's *_timer() routine:
'	queue.Tick
' 6) You're done! Refer to the routines in vpwQueueManager to
'	learn how to use the queuing system.
'***************************************************************

'===========================================
' vpwQueueManager
' This class manages a queue of
' vpwQueueItems and executes them.
'===========================================
Class vpwQueueManager
	Public qItems	   ' A dictionary of vpwQueueItems in the queue (do NOT use native Scripting.Dictionary.Add/Remove; use the vpwQueueManager's Add/Remove methods instead!)
	Public preQItems	' A dictionary of vpwQueueItems pending to be added to qItems
	Public debugOn	  ' Null = no debug. String = activate debug by using this unique label for the queue. REQUIRES baldgeek's error logs.

	'----------------------------------------------------------
	' vpwQueueManager.qCurrentItem
	' This contains a string of the key currently active / at
	' the top of the queue. An empty string means no items are
	' active right now.
	' This is an important property; it should be monitored
	' in another timer or routine whenever you Add a queue item
	' with a -1 (indefinite) preDelay or postDelay. Then, for
	' preDelay, ExecuteCurrentItem should be called to run the
	' queue item. And for postDelay, DoNextItem should be
	' called to move to the next item in the queue.
	'
	' For example, let's say you add a queue item with the
	' key "kickTheBall" and an indefinite preDelay. You want
	' to wait until another timer fires before this queue item
	' executes and kicks the ball out of a scoop. In the other
	' timer, you will monitor qCurrentItem. Once it equals
	' "kickTheBall", call ExecuteCurrentItem, which will run
	' the queue item and presumably kick out the ball.
	'
	' WARNING!: If you do not properly execute one of these
	' callback routines on an indefinite delayed item, then
	' the queue will effectively freeze / stop until you do.
	'---------------------------------------------------------
	Public qCurrentItem

	Public preDelayTime	 ' The GameTime the preDelay for the qCurrentItem was started
	Public postDelayTime	' The GameTime the postDelay for the qCurrentItem was started

	Private onQueueEmpty	' A string or object to be called every time the queue empties (use the QueueEmpty property to get/set this)
	Private queueWasEmpty   ' Boolean to determine if the queue was already empty when firing DoNextItem

	Private Sub Class_Initialize
		Set qItems = CreateObject("Scripting.Dictionary")
		Set preQItems = CreateObject("Scripting.Dictionary")
		qCurrentItem = ""
		onQueueEmpty = ""
		queueWasEmpty = True
		debugOn = Null
	End Sub

	'----------------------------------------------------------
	' vpwQueueManager.Tick
	' This is where all the magic happens! Call this method in
	' your timer's _timer routine to check the queue and
	' execute the necessary methods. We do not iterate over
	' every item in the queue here, which allows for superior
	' performance even if you have hundreds of items in the
	' queue.
	'----------------------------------------------------------
	Public Sub Tick()
		Dim item
		If qItems.Count > 0 Then ' Don't waste precious resources if we have nothing in the queue
			' If no items are active, or the currently active item no longer exists, move to the next item in the queue.
			' (This is also a failsafe to ensure the queue continues to work even if an item gets manually deleted from the dictionary).
			If qCurrentItem = "" Or Not qItems.Exists(qCurrentItem) Then
				DoNextItem
			Else ' We are good; do stuff as normal
				Set item = qItems.item(qCurrentItem)

				If item.Executed Then
					' If the current item was executed and the post delay passed, go to the next item in the queue
					If item.postDelay >= 0 And GameTime >= (postDelayTime + item.postDelay) Then
						DebugLog qCurrentItem & " - postDelay of " & item.postDelay & " passed."
						DoNextItem
					End If
				Else
					' If the current item expires before it can be executed, go to the next item in the queue
					If item.timeToLive > 0 And GameTime >= (item.queuedOn + item.timeToLive) Then
						DebugLog qCurrentItem & " - expired (Time To live). Moving To the Next queue item."
						DoNextItem
					End If

					' If the current item was not executed yet and the pre delay passed, then execute it
					If item.preDelay >= 0 And GameTime >= (preDelayTime + item.preDelay) Then
						DebugLog qCurrentItem & " - preDelay of " & item.preDelay & " passed. Executing callback."
						item.Execute
						preDelayTime = 0
						postDelayTime = GameTime
					End If
				End If
			End If
		End If

		' Loop through each item in the pre-queue to find any that is ready to be added
		If preQItems.Count > 0 Then
			Dim k, key
			k = preQItems.Keys
			For Each key In k
				Set item = preQItems.Item(key)

				' If a queue item was pre-queued and is ready to be considered as actually in the queue, add it
				If GameTime >= (item.queuedOn + item.preQueueDelay) Then
					DebugLog key & " (preQueue) - preQueueDelay of " & item.preQueueDelay & " passed. Item added To the main queue."
					preQItems.Remove key
					item.preQueueDelay = 0
					item.queuedOn = GameTime
					qItems.Add key, item
					queueWasEmpty = False
				End If
			Next
		End If
	End Sub

	'----------------------------------------------------------
	' vpwQueueManager.DoNextItem
	' Goes to the next item in the queue and deletes the
	' currently active one.
	'----------------------------------------------------------
	Public Sub DoNextItem()
		If Not qCurrentItem = "" Then
			If qItems.Exists(qCurrentItem) Then qItems.Remove qCurrentItem ' Remove the current item from the queue if it still exists
			qCurrentItem = ""
		End If

		If qItems.Count > 0 Then
			Dim k, key
			Dim nextItem
			Dim nextItemPriority
			Dim nextItemTimeToLive
			Dim nextItemQueuedOn
			Dim item
			nextItemPriority = 0
			nextItem = ""

			' Find which item needs to run next based on priority first, queue order second (ignore items with an active preQueueDelay)
			k = qItems.Keys
			For Each key In k
				Set item = qItems.Item(key)

				If item.preQueueDelay <= 0 And item.priority > nextItemPriority Then
					nextItem = key
					nextItemPriority = item.priority
					nextItemTimeToLive = item.timeToLive
					nextItemQueuedOn = item.queuedOn
				End If
			Next

			If qItems.Exists(nextItem) Then
				DebugLog "DoNextItem - checking " & nextItem & " (priority " & nextItemPriority & ")"

				' Make sure the item is not expired. If it is, remove it and re-call doNextItem
				If nextItemTimeToLive > 0 And GameTime >= (nextItemQueuedOn + nextItemTimeToLive) Then
					DebugLog "DoNextItem - " & nextItem & " expired (Time To live). Removing And going To the Next item."
					qItems.Remove nextItem
					DoNextItem
					Exit Sub
				End If

				' Set item as current / active, and execute if it has no pre-delay (otherwise Tick will take care of pre-delay)
				qCurrentItem = nextItem
				Set item = qItems.Item(nextItem)
				If item.preDelay = 0 Then
					DebugLog "DoNextItem - " & nextItem & " Now active. It has no preDelay, so executing callback immediately."
					item.Execute
					preDelayTime = 0
					postDelayTime = GameTime
				Else
					DebugLog "DoNextItem - " & nextItem & " Now active. Waiting For a preDelay of " & item.preDelay & " before executing."
					preDelayTime = GameTime
					postDelayTime = 0
				End If
			End If
		ElseIf queueWasEmpty = False Then
			DebugLog "DoNextItem - Queue Is Now Empty; executing queueEmpty callback."
			CallQueueEmpty() ' Call QueueEmpty if this was the last item in the queue
		End If
	End Sub

	'----------------------------------------------------------
	' vpwQueueManager.ExecuteCurrentItem
	' Helper routine that can be used when the current item is
	' on an indefinite preDelay. Call this when you are ready
	' for that item to execute.
	'----------------------------------------------------------
	Public Sub ExecuteCurrentItem()
		If Not qCurrentItem = "" And qItems.Exists(qCurrentItem) Then
			DebugLog "ExecuteCurrentItem - Executing the callback For " & qCurrentItem & "."
			Dim item
			Set item = qItems.Item(qCurrentItem)
			item.Execute
			preDelayTime = 0
			postDelayTime = GameTime
		End If
	End Sub

	'----------------------------------------------------------
	' vpwQueueManager.Add
	' REQUIRES Class vpwQueueItem
	'
	' Add an item to the queue.
	'
	' PARAMETERS:
	'
	' key (string) - Unique name for this queue item
	' (warning: Specifying a key that already exists will
	'  overwrite the item in the queue)
	'
	' qCallback (object|string) - An object to be called,
	' or string to be executed globally, when this queue item
	' runs. I highly recommend making sub routines for groups
	' of things that should be executed by the queue so that
	' your qCallback string does not get long, and you can
	' easily organize your callbacks. Also, use double
	' double-quotes when the call itself has quotes in it
	' (VBScript escaping).
	' Example: "playsound ""Plunger"""
	'
	' priority (number) - Items in the queue will be executed
	' in order from highest priority to lowest. Items with the
	' same priority will be executed in order according to
	' when they were added to the queue. Use any number
	' greater than 0. My recommendation is to make a plan for
	' your table on how you will prioritize various types of
	' queue items and what priority number each type should
	' have. Also, you should reserve priority 1 (lowest) to
	' items which should wait until everything else in the
	' queue is done (such as ejecting a ball from a scoop).
	'
	' preQueueDelay (number) - The number of
	' milliseconds before the queue actually considers this
	' item as "in the queue" (pretend you started a timer to
	' add this item into the queue after this delay; this
	' logically works in a similar way; the only difference is
	' timeToLive is still considered even when an item is
	' pre-queued.) Set to 0 to add to the queue immediately.
	' NOTE: this should be less than timeToLive.
	'
	' preDelay (number) - The number of milliseconds before
	' the qCallback executes once this item is active (top)
	' in the queue. Set this to 0 to immediately execute the
	' qCallback when this item becomes active.
	' Set this to -1 to have an indefinite delay until
	' vpwQueueManager.ExecuteCurrentItem is called (see the
	' comment for qCurrentItem for more information).
	' NOTE: this should be less than timeToLive. And, if
	' timeToLive runs out before preDelay runs out, the item
	' will be removed and will not execute.
	'
	' postDelay (number) - After the qCallback executes, the
	' number of milliseconds before moving on to the next item
	' in the queue. Set this to -1 to have an indefinite delay
	' until vpwQueueManager.DoNextItem is called (see the
	' comment for qCurrentItem for more information).
	'
	' timeToLive (number) - After this item is added to the
	' queue, the number of milliseconds before this queue item
	' expires / is removed if the qCallback is not executed by
	' then. Set to 0 to never expire. NOTE: If not 0, this should
	' be greater than preDelay + preQueueDelay or the item will
	' expire before the qCallback is executed.
	' Example use case: Maybe a player scored a jackpot, but
	' it would be awkward / irrelevant to play that jackpot
	' sequence if it hasn't played after a few seconds (e.g.
	' other items in the queue took priority).
	'
	' executeNow (boolean) - Specify true if this item
	' should interrupt the queue and run immediately. This
	' will only happen, however, if the currently active item
	' has a priority less than or equal to the item you are
	' adding. Note this does not bypass preQueueDelay nor
	' preDelay if set.
	' Example: If a player scores an extra ball, you might
	' want that to interrupt everything else going on as it
	' is an important milestone.
	'----------------------------------------------------------
	Public Sub Add(key, qCallback, priority, preQueueDelay, preDelay, postDelay, timeToLive, executeNow)
		DebugLog "Added " & key

		' Remove duplicate if it exists
		If preQueueDelay <= 0 And qItems.Exists(key) Then
			DebugLog key & " (Add) - Already exists In the queue. Replacing With the new one."
			qItems.Remove key
			If qCurrentItem = key Then qCurrentItem = "" ' Prevent infinite loops if this queue item has no preDelay and re-adds itself via the callback
		End If
		If preQueueDelay > 0 And preQItems.Exists(key) Then
			preQItems.Remove key
		End If

		' Construct the item class
		Dim newClass
		Set newClass = New vpwQueueItem
		With newClass
			.Callback = qCallback
			.priority = priority
			.preQueueDelay = preQueueDelay
			.preDelay = preDelay
			.postDelay = postDelay
			.timeToLive = timeToLive
		End With

		' Determine execution stuff if this item does not have a pre-queue delay
		If preQueueDelay <= 0 Then
			If executeNow = True Then
				' Make sure this item does not immediately execute if the current item has a higher priority
				If Not qCurrentItem = "" And qItems.Exists(qCurrentItem) Then
					Dim item
					Set item = qItems.Item(qCurrentItem)
					If item.priority <= priority Then
						DebugLog key & " (Add) - Execute Now was Set To True And this item's priority (" & priority & ") Is >= the active item's priority (" & item.priority & " from " & qCurrentItem & "). Making it the current active queue item."
						qItems.Remove qCurrentItem ' TODO: Do we really want to remove an item if it has not executed yet (preDelay)?
						qCurrentItem = key
						If preDelay = 0 Then
							DebugLog key & " (Add) - No pre-delay. Executing the callback immediately."
							newClass.Execute
							preDelayTime = 0
							postDelayTime = GameTime
						Else
							DebugLog key & " (Add) - Waiting For a pre-delay of " & preDelay & " before executing the callback."
							preDelayTime = GameTime
							postDelayTime = 0
						End If
					Else
						DebugLog key & " (Add) - Execute Now was Set To True, but this item's priority (" & priority & ") Is Not >= the active item's priority (" & item.priority & " from " & qCurrentItem & "). This item will Not be executed Now And will be added To the queue normally."
					End If
				Else
					DebugLog key & " (Add) - Execute Now was Set To True And no item was active In the queue. Making it the current active queue item."
					qCurrentItem = key
					If preDelay = 0 Then
						DebugLog key & " (Add) - No pre-delay. Executing the callback immediately."
						newClass.Execute
						preDelayTime = 0
						postDelayTime = GameTime
					Else
						DebugLog key & " (Add) - Waiting For a pre-delay of " & preDelay & " before executing the callback."
						preDelayTime = GameTime
						postDelayTime = 0
					End If
				End If
			ElseIf qCurrentItem = key Then
				DebugLog key & " (Add) - An item With the same key Is currently the active queue item. Making this item the active one Now."
				If preDelay = 0 Then
					DebugLog key & " (Add) - No pre-delay. Executing the callback immediately."
					newClass.Execute
					preDelayTime = 0
					postDelayTime = GameTime
				Else
					DebugLog key & " (Add) - Waiting For a pre-delay of " & preDelay & " before executing the callback."
					preDelayTime = GameTime
					postDelayTime = 0
				End If
			Else
				DebugLog key & " (Add) - Execute Now was False. This item was added To the queue."
			End If
			qItems.Add key, newClass
			queueWasEmpty = False
		Else
			DebugLog key & " (Add) - Not actually added To the queue yet. It has a pre-queue delay of " & preQueueDelay
			preQItems.Add key, newClass
		End If
	End Sub

	'----------------------------------------------------------
	' vpwQueueManager.Remove
	'
	' Removes an item from the queue. It is better to use this
	' than to remove the item from qItems directly as this sub
	' will also call DoNextItem to advance the queue if
	' the item removed was the active item.
	' NOTE: This only removes items from qItems; to remove
	' an item from preQItems, use the standard
	' Scripting.Dictionary Remove method.
	'
	' PARAMETERS:
	'
	' key (string) - Unique name of the queue item to remove.
	'----------------------------------------------------------
	Public Sub Remove(key)
		If qItems.Exists(key) Then
			DebugLog key & " (Remove)"
			qItems.Remove key
			If qCurrentItem = key Or qCurrentItem = "" Then DoNextItem ' Ensure the queue does not get stuck
		End If
	End Sub

	'----------------------------------------------------------
	' vpwQueueManager.RemoveAll
	'
	' Removes all items from the queue / clears the queue.
	' It is better to call this sub than to remove all items
	' from qItems directly because this sub cleans up the queue
	' to ensure it continues to work properly.
	'
	' PARAMETERS:
	'
	' preQueue (boolean) - Also clear the pre-queue.
	'----------------------------------------------------------
	Public Sub RemoveAll(preQueue)
		DebugLog "Queue was emptied via RemoveAll."

		' Loop through each item in the queue and remove it
		Dim k, key
		k = qItems.Keys
		For Each key In k
			qItems.Remove key
		Next
		qCurrentItem = ""

		If queueWasEmpty = False Then CallQueueEmpty() ' Queue is now empty, so call our callback if applicable

		If preQueue Then
			k = preQItems.Keys
			For Each key In k
				preQItems.Remove key
			Next
		End If
	End Sub

	'----------------------------------------------------------
	' Get vpwQueueManager.QueueEmpty
	' Get the current callback for when the queue is empty.
	'----------------------------------------------------------
	Public Property Get QueueEmpty()
		If IsObject(onQueueEmpty) Then
			Set QueueEmpty = onQueueEmpty
		Else
			QueueEmpty = onQueueEmpty
		End If
	End Property

	'----------------------------------------------------------
	' Let vpwQueueManager.QueueEmpty
	' Set the callback to call every time the queue empties.
	' This could be useful for setting a sub routine to be
	' called each time the queue empties for doing things such
	' as ejecting balls from scoops. Unlike using the Add
	' method, this callback is immune from getting removed by
	' higher priority items in the queue and will be called
	' every time the queue is emptied, not just once.
	'
	' PARAMETERS:
	'
	' callback (object|string) - The callback to call every
	' time the queue empties.
	'----------------------------------------------------------
	Public Property Let QueueEmpty(callback)
		If IsObject(callback) Then
			Set onQueueEmpty = callback
		ElseIf VarType(callback) = vbString Then
			onQueueEmpty = callback
		End If
	End Property

	'----------------------------------------------------------
	' Get vpwQueueManager.CallQueueEmpty
	' Private method that actually calls the QueueEmpty
	' callback.
	'----------------------------------------------------------
	Private Sub CallQueueEmpty()
		If queueWasEmpty = True Then Exit Sub

		If IsObject(onQueueEmpty) Then
			Call onQueueEmpty(0)
		ElseIf VarType(onQueueEmpty) = vbString Then
			If onQueueEmpty > "" Then ExecuteGlobal onQueueEmpty
		End If

		queueWasEmpty = True
	End Sub

	'----------------------------------------------------------
	' DebugLog
	' Log something if debugOn is not null.
	' REQUIRES / uses the WriteToLog sub from Baldgeek's
	' error log library.
	'----------------------------------------------------------
	Private Sub DebugLog(message)
		If Not IsNull(debugOn) Then
			WriteToLog "VPW Queue " & debugOn, message
		End If
	End Sub
End Class

'===========================================
' vpwQueueItem
' Represents a single item for the queue
' system. Do NOT use this class directly.
' Instead, use the vpwQueueManager.Add
' routine.

' You can, however, access an individual
' item in the queue via
' vpwQueueManager.qItems and then modify
' its properties while it is still in the
' queue.
'===========================================
Class vpwQueueItem
	Public priority		 ' The item's set priority
	Public timeToLive	   ' The item's set timeToLive milliseconds requested
	Public preQueueDelay	' The item's pre-queue milliseconds requested
	Public preDelay		 ' The item's pre delay milliseconds requested
	Public postDelay		' The item's post delay milliseconds requested
	Private qCallback	   ' The item's callback object or string (use the Callback property on the class to get/set it)

	Public executed		 ' Whether or not this item's qCallback was executed yet
	Public queuedOn		 ' The game time this item was added to the queue
	Public executedOn	   ' The game time this item was executed

	Private Sub Class_Initialize
		' Defaults
		priority = 0
		timeToLive = 0
		preQueueDelay = 0
		preDelay = 0
		postDelay = 0
		qCallback = ""
		queuedOn = GameTime
		executedOn = 0
	End Sub

	'----------------------------------------------------------
	' vpwQueueItem.Execute
	' Executes the qCallback on this item if it was not yet
	' already executed.
	'----------------------------------------------------------
	Public Sub Execute()
		If executed Then Exit Sub ' Do not allow an item's qCallback to ever Execute more than one time

		' Execute qCallback
		If IsObject(qCallback) Then
			Call qCallback(0)
		ElseIf VarType(qCallback) = vbString Then
			If qCallback > "" Then ExecuteGlobal qCallback
		End If

		executedOn = GameTime
		executed = True
	End Sub

	Public Property Get Callback()
		If IsObject(qCallback) Then
			Set Callback = qCallback
		Else
			Callback = qCallback
		End If
	End Property

	Public Property Let Callback(cb)
		If IsObject(cb) Then
			Set qCallback = cb
		ElseIf VarType(cb) = vbString Then
			qCallback = cb
		End If
	End Property
End Class


'*******************************************
' Routine called each time the queue is
' emptied.
'*******************************************

'***************************************************************
'***  END VPIN WORKSHOP ADVANCED QUEUING SYSTEM
'***************************************************************

'*****************************************************************************************************************************************
'  	ZLOG: ERROR LOGS by baldgeek
'*****************************************************************************************************************************************

' Log File Usage:
'   WriteToLog "Label 1", "Message 1 "
'   WriteToLog "Label 2", "Message 2 "

Class DebugLogFile
	Private Filename
	Private TxtFileStream

	Private Function LZ(ByVal Number, ByVal Places)
		Dim Zeros
		Zeros = String(CInt(Places), "0")
		LZ = Right(Zeros & CStr(Number), Places)
	End Function

	Private Function GetTimeStamp
		Dim CurrTime, Elapsed, MilliSecs
		CurrTime = Now()
		Elapsed = Timer()
		MilliSecs = Int((Elapsed - Int(Elapsed)) * 1000)
		GetTimeStamp = _
		LZ(Year(CurrTime),   4) & "-" _
		& LZ(Month(CurrTime),  2) & "-" _
		& LZ(Day(CurrTime),	2) & " " _
		& LZ(Hour(CurrTime),   2) & ":" _
		& LZ(Minute(CurrTime), 2) & ":" _
		& LZ(Second(CurrTime), 2) & ":" _
		& LZ(MilliSecs, 4)
	End Function

	' *** Debug.Print the time with milliseconds, and a message of your choice
	Public Sub WriteToLog(label, message, code)
		Dim FormattedMsg, Timestamp
		'   Filename = UserDirectory + "\" + cGameName + "_debug_log.txt"
		Filename = cGameName + "_debug_log.txt"

		Set TxtFileStream = CreateObject("Scripting.FileSystemObject").OpenTextFile(Filename, code, True)
		Timestamp = GetTimeStamp
		FormattedMsg = GetTimeStamp + " : " + label + " : " + message
		TxtFileStream.WriteLine FormattedMsg
		TxtFileStream.Close
		Debug.print label & " : " & message
	End Sub
End Class

Sub WriteToLog(label, message)
	If KeepLogs Then
		Dim LogFileObj
		Set LogFileObj = New DebugLogFile
		LogFileObj.WriteToLog label, message, 8
	End If
End Sub

Sub NewLog()
	If KeepLogs Then
		Dim LogFileObj
		Set LogFileObj = New DebugLogFile
		LogFileObj.WriteToLog "NEW Log", " ", 2
	End If
End Sub

'*****************************************************************************************************************************************
'***  END ERROR LOGS by baldgeek
'*****************************************************************************************************************************************


'*******************************************
' 	ZVRR: VR Room / VR Cabinet
'*******************************************

Dim VRThings
If VRRoom <> 0 Then
	'	DMDPlayfield.dmd=False
	DMDPlayfield.visible = False
	'	DMDbackbox.DMD=True
	DMDbackbox.visible = True  ' flasher dmd
	If VRRoom = 1 Then
		For Each VRThings In VR_Cab
			VRThings.visible = 1
		Next
	End If
	If VRRoom = 2 Then
		For Each VRThings In VR_Cab
			VRThings.visible = 0
		Next
		PinCab_Backglass.visible = 1
	End If
Else
	If FlexONPlayfield Then
		'   DMDPlayfield.dmd=True
		DMDPlayfield.visible = True
	End If
	For Each VRThings In VR_Cab
		VRThings.visible = 0
	Next
End If

'======================================================================
'==== PAD: the Spike 2 emulator drives this table (vpxshadow.py) ====
'======================================================================
' PAD: the table's own playfield sounds play beside the machine's switches and coils

' Cabinet events use controller.vbs DOFALT with the separate B2S controller.

Sub PadDOF(e, s, toy)   ' a DOF call of the table's, from a sub the bridge stands in for
	On Error Resume Next   ' a table without controller.vbs has no DOF
	If Not IsEmpty(toy) Then
		If DOFeffects(toy) <> 1 And DOFeffects(toy) <> 2 Then Exit Sub   ' as SoundFXDOF
	End If
    If kongGlass Then DOFALT e, s
End Sub

Sub Table1_Init
    ' Brushed lock lane and bend. Follow the width of the ramp with metal3.
    ' Use the shooter rail's opaque finish and keep the vertical lips free of stretched pixels.
    Dim lockSurface
    For Each lockSurface In Array(Ramp019, Ramp020)
        lockSurface.ImageAlignment = 1
        lockSurface.Material = "Plastic with opaque image"
        lockSurface.HasWallImage = False
    Next
	PMStart
    Table1_Init_orig            ' the table's own physics, sounds, attract
	vpmInit Me
	KGIInit
	ScoreText.Visible = False : BallInPlayText.Visible = False   ' the LCD is in Score View, not on the playfield
	On Error Resume Next
	With Controller
		.GameName = cGameName
		.SolMask(2) = 2           ' lamps and coils as levels
		Err.Clear
		.Run GetPlayerHWnd
		If Err Then MsgBox "Can't start " & cGameName & ": " & Err.Description
        .SolMask(2)=2
	End With
	On Error Goto 0
	PinMAMETimer.Interval = PinMAMEInterval
	PinMAMETimer.Enabled = True

	KTStart
	RiverDiverterIsMoved = False
	showRiverDiverter False
	vpmNudge.TiltSwitch = swTilt
	vpmNudge.Sensitivity = 1
	vpmNudge.TiltObj = Array(LeftSlingShot, RightSlingShot)
	vpmNudge.SolGameOn False
	vpmTimer.AddTimer 2000, "PadTroughAgain '"
	PadLampsInit
    IlInit
	SilkStart
	KTLoadArt
	CKInit
	BkInit
	Set LampCallback = GetRef("PadUpdateLamps")
End Sub

Sub Table1_Exit
	On Error Resume Next
	Controller.Stop
	Table1_Exit_orig
    If kongGlass Then
        kongGlass=False
        B2SController.Stop
        Set B2SController=Nothing
    End If
End Sub
Sub Table1_Paused : Controller.Pause = 1 : End Sub
Sub Table1_UnPaused : Controller.Pause = 0 : End Sub

' PAD: the arrow keys on the coin door's buttons (vpxshadow.py, PAD-1482):
' Up Minus, Down Plus, Left Back, Right Select. An arrow Visual Pinball
' has for one of its own keys stays its own.
Function PadArrow(ByVal k)
	PadArrow = 0
	Select Case k
		Case 200 PadArrow = swDown   ' Up: Service Minus
		Case 208 PadArrow = swUp   ' Down: Service Plus
		Case 203 PadArrow = swCancel   ' Left: Service Back
		Case 205 PadArrow = swEnter   ' Right: Service Select
		Case Else Exit Function
	End Select
	Dim n, v
	On Error Resume Next
	For Each n In Array("LeftFlipperKey", "RightFlipperKey", "StagedLeftFlipperKey", "StagedRightFlipperKey", "LeftMagnaSave", "RightMagnaSave", "PlungerKey", "StartGameKey", "AddCreditKey", "AddCreditKey2", "LockbarKey", "LeftTiltKey", "RightTiltKey", "CenterTiltKey", "MechanicalTilt")
		v = Empty : v = Eval(n)
		If v = k Then PadArrow = 0
	Next
	On Error Goto 0
End Function
Sub Table1_KeyDown(ByVal KeyCode)
    If KTFlipper(KeyCode,True) Then Exit Sub

	If KeyCode = keyCoinDoor Then
		If toggleKeyCoinDoor Then Controller.Switch(swCoinDoor) = Not Controller.Switch(swCoinDoor) Else Controller.Switch(swCoinDoor) = inverseKeyCoinDoor
	End If
	If KeyCode = 8 Then Controller.Switch(swCancel) = True   ' 7: Service Back
	If KeyCode = 9 Then Controller.Switch(swDown) = True   ' 8: Service Minus
	If KeyCode = 10 Then Controller.Switch(swUp) = True   ' 9: Service Plus
	If KeyCode = 11 Then Controller.Switch(swEnter) = True   ' 0: Service Select
	If PadArrow(KeyCode) Then Controller.Switch(PadArrow(KeyCode)) = True   ' arrows: Up Minus, Down Plus, Left Back, Right Select
	If KeyCode = StartGameKey Then Controller.Switch(93) = True
	If KeyCode = LockBarKey Then Controller.Switch(90) = True
	If KeyCode = AddCreditKey Then vpmTimer.PulseSw 96
	Select Case KeyCode
		Case StartGameKey, AddCreditKey, AddCreditKey2, LockBarKey, LeftFlipperKey, RightFlipperKey
			' the machine's keys: never the shadow game's
		Case Else
			If (KeyCode < 8 Or KeyCode > 11) And PadArrow(KeyCode) = 0 Then Table1_KeyDown_orig KeyCode
	End Select
End Sub
Sub Table1_KeyUp(ByVal KeyCode)
    If KTFlipper(KeyCode,False) Then Exit Sub
	If KeyCode = keyCoinDoor Then
		If toggleKeyCoinDoor = False Then Controller.Switch(swCoinDoor) = Not inverseKeyCoinDoor
	End If
	If KeyCode = 8 Then Controller.Switch(swCancel) = False   ' 7: Service Back
	If KeyCode = 9 Then Controller.Switch(swDown) = False   ' 8: Service Minus
	If KeyCode = 10 Then Controller.Switch(swUp) = False   ' 9: Service Plus
	If KeyCode = 11 Then Controller.Switch(swEnter) = False   ' 0: Service Select
	If PadArrow(KeyCode) Then Controller.Switch(PadArrow(KeyCode)) = False   ' arrows: Up Minus, Down Plus, Left Back, Right Select
	If KeyCode = StartGameKey Then Controller.Switch(93) = False
	If KeyCode = LockBarKey Then Controller.Switch(90) = False
	Select Case KeyCode
		Case StartGameKey, AddCreditKey, AddCreditKey2, LockBarKey, LeftFlipperKey, RightFlipperKey
		Case Else
			If (KeyCode < 8 Or KeyCode > 11) And PadArrow(KeyCode) = 0 Then Table1_KeyUp_orig KeyCode
	End Select
End Sub


Sub Trigger1_Hit : Controller.Switch(22) = True : End Sub
Sub Trigger1_UnHit : Controller.Switch(22) = False : End Sub
Sub Right001_Hit : vpmTimer.PulseSw 25 : End Sub
Sub LeftSlingShot_Slingshot : vpmTimer.PulseSw 7 : LeftSlingShot_Slingshot_orig : End Sub
Sub RightSlingShot_Slingshot : vpmTimer.PulseSw 8 : RightSlingShot_Slingshot_orig : End Sub
Sub LeftOutlane003_Hit : Controller.Switch(4) = True : End Sub
Sub LeftOutlane003_UnHit : Controller.Switch(4) = False : End Sub
Sub LeftOutlane004_Hit : Controller.Switch(3) = True : End Sub
Sub LeftOutlane004_UnHit : Controller.Switch(3) = False : End Sub
Sub LeftInlane_Hit : Controller.Switch(2) = True : LeftInlane_Hit_orig : End Sub
Sub LeftInlane_UnHit : Controller.Switch(2) = False : End Sub
Sub LeftOutlane005_Hit : Controller.Switch(1) = True : End Sub
Sub LeftOutlane005_UnHit : Controller.Switch(1) = False : End Sub
Sub RightInlane_Hit : Controller.Switch(5) = True : RightInlane_Hit_orig : End Sub
Sub RightInlane_UnHit : Controller.Switch(5) = False : End Sub
Sub PadRightOutlane_Hit : Controller.Switch(6) = True : End Sub
Sub PadRightOutlane_UnHit : Controller.Switch(6) = False : End Sub
Sub LeftOutlane001_Hit : vpmTimer.PulseSw 41 : End Sub
Sub LeftOutlane002_Hit : vpmTimer.PulseSw 30 : End Sub
Sub LeftOutlane006_Hit : vpmTimer.PulseSw 72 : End Sub
Sub RollKingKong_Hit : CKContact "kong", 74 : vpmTimer.PulseSw 74 : End Sub
Sub KickTarget_Hit : vpmTimer.PulseSw 73 : End Sub
Sub Target007_Hit : vpmTimer.PulseSw 49 : End Sub
Sub Target006_Hit : vpmTimer.PulseSw 50 : End Sub
Sub Target004_Hit : vpmTimer.PulseSw 51 : End Sub
Sub Target005_Hit : vpmTimer.PulseSw 52 : End Sub
Sub Target008_Hit : vpmTimer.PulseSw 64 : End Sub
Sub Target012_Hit : Controller.Switch(42) = True : PadDrop Target012 : End Sub
Sub Target011_Hit : Controller.Switch(43) = True : PadDrop Target011 : End Sub
Sub Target010_Hit : Controller.Switch(44) = True : PadDrop Target010 : End Sub
Sub Target009_Hit : Controller.Switch(45) = True : PadDrop Target009 : End Sub
Sub Target001_Hit : vpmTimer.PulseSw 31 : End Sub
Sub Target002_Hit : vpmTimer.PulseSw 32 : End Sub
Sub Target003_Hit : vpmTimer.PulseSw 33 : End Sub
Sub Gate003_Hit : GongGateHit : End Sub   ' the gong (see the Pro gong below)
Sub ramptrigger08_Hit : ramptrigger08_Hit_orig : End Sub
Sub ramptrigger05_Hit : ramptrigger05_Hit_orig : End Sub
Sub EventMultiball(aUnit) : End Sub   ' PAD: quiet; the machine runs this now
Sub EventAutoPlunger(aUnit) : End Sub   ' PAD: quiet; the machine runs this now
Sub swAutoPlunger_Hit() : End Sub   ' PAD: quiet; the machine runs this now
Sub MagTimer_Timer() : End Sub   ' PAD: quiet; the machine runs this now
Sub DMDEvent(text) : End Sub   ' PAD: quiet; the machine runs this now
Sub DMDBigText(text,Time,effect) : End Sub   ' PAD: quiet; the machine runs this now

'---- the machine's coils (godzilla-style numbering: the map's small numbers)
SolCallback(1) = "PadTroughOut"          ' TROUGH
SolCallback(2) = "PadAutoPlunge"          ' AUTO PLUNGER
SolOnAboveZero(2) = True          ' a short kick can report under half power (UseVPMModSol = 2)
Sub PadSol12(e)
	CKCoil 12,e
	If e Then KTEject Kicker2,150
End Sub
SolCallback(12) = "PadSol12"          ' KONG CAVE VUK
Sub PadSol18(e)
	CKCoil 18,e
	If e Then KTEject Kicker1,100
End Sub
SolCallback(18) = "PadSol18"          ' KONG GONG VUK
SolCallback(15) = "PadResetDrops"          ' 4 BANK DROP TARGET
SolCallback(11) = "PadSpiderMagnet"          ' SPIDER PIT MAGNET
SolCallback(14) = "PadRiverDiverter"          ' RIVER DIVERTER
SolOnAboveZero(14) = True          ' stay raised through the low-power hold (UseVPMModSol = 2)
SolCallback(8) = "SolULFlipper"          ' UP L FLIP
SolCallback(9) = "SolURFlipper"          ' UP R FLIP
SolOnAboveZero(8) = True          ' upper flippers stay up through the low-power hold (UseVPMModSol = 2)
SolOnAboveZero(9) = True
SolCallback(19) = "PadKickTarget"          ' KICK TARGET
SolCallback(sLLFlipper) = "SolLFlipper"          ' the machine's flipper coil
SolCallback(sLRFlipper) = "SolRFlipper"          ' the machine's flipper coil
'SolCallback(sULFlipper) = "SolULFlipper"          ' Spike 2 drives upper flippers by coil number (8/9) only
'SolCallback(sURFlipper) = "SolURFlipper"

' ---- king_kong_pro on the MoTi pre-alpha: what the machine's coils and the physical trough need ----
' AUTO PLUNGER: the table's own AutoPlunger, fired and pulled back again
Sub PadAutoPlunge(e)
	CKCoil 2, e
	If e Then
		AutoPlunger.Fire
		RandomSoundBallRelease AutoPlunger
		vpmTimer.AddTimer 400, "AutoPlunger.Pullback '"
	End If
End Sub
' 4 BANK DROP TARGET: a hit drops the target and holds its switch; the coil stands all four up
Sub PadDrop(t) : t.IsDropped = True : End Sub
Sub PadResetDrops(e)
	CKCoil 15, e
	If e Then
		Dim t
		For Each t In Array(Target012, Target011, Target010, Target009) : t.IsDropped = False : Next
		Controller.Switch(42) = False : Controller.Switch(43) = False
		Controller.Switch(44) = False : Controller.Switch(45) = False
		On Error Resume Next
		RandomSoundDropTargetReset Target010
	End If
End Sub
' SPIDER PIT MAGNET: the table's own SpiderMagnet, on while the coil is (the table turned it on
' for every ball that came near and threw the ball out after 0.8 s)
Sub Magnet1_Hit : SpiderMagnet.AddBall ActiveBall : End Sub
Sub Magnet1_UnHit : SpiderMagnet.RemoveBall ActiveBall : End Sub
Sub PadSpiderMagnet(e)
	CKCoil 11, e
	SpiderMagnet.MagnetOn = CBool(e)
	SilkMagnet e
End Sub
' RIVER DIVERTER: up while the coil is on (GUESS at the polarity)
Sub PadRiverDiverter(e)
	CKCoil 14, e
	RiverDiverterIsMoved = False
	If e Then showRiverDiverter True Else showRiverDiverter False
End Sub
' KICK TARGET: the machine's punchback kicks a ball that is at the target back off it
Sub PadKickTarget(e)
	CKCoil 19, e
	If Not e Then Exit Sub
	Dim b, dx, dy, d
	On Error Resume Next
	For Each b In GetBalls
		dx = b.X - KickTarget.X : dy = b.Y - KickTarget.Y
		d = Sqr(dx * dx + dy * dy)
		If d < 90 Then
			' Send it back the way it came: down-left along the channel behind the train, clear of the
			' gong VUK opening, so it runs the loop in reverse and leaves by the right orbit.
			b.VelX = 60 * -0.862 : b.VelY = 60 * 0.507 : b.AngMomZ = 0
		End If
	Next
	PlaySoundAt SoundFX("Popper", DOFContactors), KickTarget
End Sub


'---- PAD: FlexDMD's shape, a null object (the machine's own display is the game's)
Class PadNoFlex
	Public Function ActionFactory() : Set ActionFactory = New PadNoFlex : End Function
	Public Function Add(a0) : Set Add = New PadNoFlex : End Function
	Public Function AddAction(a0) : Set AddAction = New PadNoFlex : End Function
	Public Function AddActor(a0) : Set AddActor = New PadNoFlex : End Function
	Public Property Get Clear : Clear = Empty : End Property
	Public Property Let Clear(v) : End Property
	Public Property Get Color : Color = Empty : End Property
	Public Property Let Color(v) : End Property
	Public Function DMDColoredPixels() : DMDColoredPixels = Empty : End Function
	Public Function FlexDMD() : Set FlexDMD = New PadNoFlex : End Function
	Public Property Get Font : Font = Empty : End Property
	Public Property Let Font(v) : End Property
	Public Property Get GameName : GameName = Empty : End Property
	Public Property Let GameName(v) : End Property
	Public Function GetImage(a0) : Set GetImage = New PadNoFlex : End Function
	Public Function GetLabel(a0) : Set GetLabel = New PadNoFlex : End Function
	Public Property Get Height : Height = Empty : End Property
	Public Property Let Height(v) : End Property
	Public Function LockRenderThread() : Set LockRenderThread = New PadNoFlex : End Function
	Public Function MoveTo(a0, a1, a2) : MoveTo = Empty : End Function
	Public Function NewFont(a0, a1, a2, a3) : Set NewFont = New PadNoFlex : End Function
	Public Function NewFrame(a0) : NewFrame = Empty : End Function
	Public Function NewGroup(a0) : Set NewGroup = New PadNoFlex : End Function
	Public Function NewImage(a0, a1) : NewImage = Empty : End Function
	Public Function NewLabel(a0, a1, a2) : Set NewLabel = New PadNoFlex : End Function
	Public Function Newvideo(a0, a1) : Newvideo = Empty : End Function
	Public Property Get ProjectFolder : ProjectFolder = Empty : End Property
	Public Property Let ProjectFolder(v) : End Property
	Public Function RemoveAll() : Set RemoveAll = New PadNoFlex : End Function
	Public Property Get RenderMode : RenderMode = Empty : End Property
	Public Property Let RenderMode(v) : End Property
	Public Function Repeat(a0, a1) : Repeat = Empty : End Function
	Public Property Get Run : Run = Empty : End Property
	Public Property Let Run(v) : End Property
	Public Function Sequence() : Set Sequence = New PadNoFlex : End Function
	Public Function SetAlignedPosition(a0, a1, a2) : Set SetAlignedPosition = New PadNoFlex : End Function
	Public Property Get Show : Show = Empty : End Property
	Public Property Let Show(v) : End Property
	Public Function Stage() : Set Stage = New PadNoFlex : End Function
	Public Property Get TableFile : TableFile = Empty : End Property
	Public Property Let TableFile(v) : End Property
	Public Property Get Text : Text = Empty : End Property
	Public Property Let Text(v) : End Property
	Public Function UnlockRenderThread() : Set UnlockRenderThread = New PadNoFlex : End Function
	Public Property Get visible : visible = Empty : End Property
	Public Property Let visible(v) : End Property
	Public Function Wait(a0) : Wait = Empty : End Function
	Public Property Get Width : Width = Empty : End Property
	Public Property Let Width(v) : End Property
End Class

' the balls' switches again, once the machine runs
SolCallback(GameOnSolenoid) = "vpmNudge.SolGameOn"

'---- the machine's lamps: Light Reference numbers, levels 0..255
Dim PadGroups(), PadByLamp, PadLevel(), PadDark, PadNext
Sub PadLampsInit
	ReDim PadGroups(105) : ReDim PadLevel(1023)
	Set PadByLamp = CreateObject("Scripting.Dictionary")
	PadGroups(0) = Array(Array(18), Array(LightBallSave), False)
	PadGroups(1) = Array(Array(141), Array(LightLockBall3), False)
	PadGroups(2) = Array(Array(142), Array(LightLockBall2), False)
	PadGroups(3) = Array(Array(143), Array(LightLockBall1), False)
	PadGroups(4) = Array(Array(12), Array(PadL_LEFT_RETURN_2), False)
	PadGroups(5) = Array(Array(13), Array(PadL_LEFT_RETURN_2X), False)
	PadGroups(6) = Array(Array(14), Array(PadL_LEFT_RETURN_1), False)
	PadGroups(7) = Array(Array(15), Array(PadL_RIGHT_RETURN_1), False)
	PadGroups(8) = Array(Array(16), Array(PadL_RIGHT_RETURN_2X), False)
	PadGroups(9) = Array(Array(17), Array(PadL_RIGHT_RETURN_2), False)
	PadGroups(10) = Array(Array(19), Array(PadL_EIGHTH_WONDER), False)
	PadGroups(11) = Array(Array(22), Array(PadL_KONG_MULTIBALL), False)
	PadGroups(12) = Array(Array(23), Array(PadL_TREX_DEFEATED), False)
	PadGroups(13) = Array(Array(24), Array(PadL_BIPLANES_DESTROYED), False)
	PadGroups(14) = Array(Array(25), Array(PadL_CLIMB_COMPLETE), False)
	PadGroups(15) = Array(Array(26), Array(PadL_ISLAND_SCENES), False)
	PadGroups(16) = Array(Array(27), Array(PadL_SPIDER_PIT_CLEARED), False)
	PadGroups(17) = Array(Array(164), Array(PadL_LOWER_LEFT_SPOT), False)
	PadGroups(18) = Array(Array(165), Array(PadL_LOWER_RIGHT_SPOT), False)
	PadGroups(19) = Array(Array(11), Array(PadL_CLIFFHANGER), False)
	PadGroups(20) = Array(Array(45, 46, 47), Array(PadL_KONG_CAVE), True)
	PadGroups(21) = Array(Array(48), Array(PadL_KONG_CAVE_MYSTERY), False)
	PadGroups(22) = Array(Array(49), Array(PadL_EXTRA_BALL), False)
	PadGroups(23) = Array(Array(37), Array(PadL_KING_KON_G), False)
	PadGroups(24) = Array(Array(36), Array(PadL_KING_KO_N_G), False)
	PadGroups(25) = Array(Array(35), Array(PadL_KING_K_O_NG), False)
	PadGroups(26) = Array(Array(34), Array(PadL_KING_K_ONG), False)
	PadGroups(27) = Array(Array(38), Array(PadL_BASH_GONG_W_LIT), False)
	PadGroups(28) = Array(Array(33), Array(PadL_KIN_G_KONG), False)
	PadGroups(29) = Array(Array(32), Array(PadL_KI_N_G_KONG), False)
	PadGroups(30) = Array(Array(31), Array(PadL_K_I_NG_KONG), False)
	PadGroups(31) = Array(Array(30), Array(PadL_K_ING_KONG), False)
	PadGroups(32) = Array(Array(74), Array(PadL_POWERUP), False)
	PadGroups(33) = Array(Array(71), Array(PadL_ATTACK), False)
	PadGroups(34) = Array(Array(65), Array(PadL_BUILDING_ROOF), False)
	PadGroups(35) = Array(Array(73), Array(PadL_SWEEP_BONUS), False)
	PadGroups(36) = Array(Array(70), Array(PadL_BIPLANE_4), False)
	PadGroups(37) = Array(Array(64), Array(PadL_1200FT), False)
	PadGroups(38) = Array(Array(63), Array(PadL_1100FT), False)
	PadGroups(39) = Array(Array(76), Array(PadL_LIGHT_LOCK), False)
	PadGroups(40) = Array(Array(77), Array(PadL_LIGHT_COMBOS), False)
	PadGroups(41) = Array(Array(78), Array(PadL_LIGHT_JACKPOT), False)
	PadGroups(42) = Array(Array(82), Array(PadL_4_BANK_DROP_4_BOT), False)
	PadGroups(43) = Array(Array(81), Array(PadL_4_BANK_DROP_3), False)
	PadGroups(44) = Array(Array(80), Array(PadL_4_BANK_DROP_2), False)
	PadGroups(45) = Array(Array(79), Array(PadL_4_BANK_DROP_1_TOP), False)
	PadGroups(46) = Array(Array(69), Array(PadL_BIPLANE_3), False)
	PadGroups(47) = Array(Array(62), Array(PadL_1000FT), False)
	PadGroups(48) = Array(Array(61), Array(PadL_900FT), False)
	PadGroups(49) = Array(Array(68), Array(PadL_BIPLANE_2), False)
	PadGroups(50) = Array(Array(60), Array(PadL_800FT), False)
	PadGroups(51) = Array(Array(59), Array(PadL_700FT), False)
	PadGroups(52) = Array(Array(43), Array(PadL_THE_PIT), False)
	PadGroups(53) = Array(Array(67), Array(PadL_BIPLANE_1), False)
	PadGroups(54) = Array(Array(58), Array(PadL_600FT), False)
	PadGroups(55) = Array(Array(57), Array(PadL_500FT), False)
	PadGroups(56) = Array(Array(56), Array(PadL_400FT), False)
	PadGroups(57) = Array(Array(42), Array(PadL_2_LEGGED_LIZARD), False)
	PadGroups(58) = Array(Array(55), Array(PadL_300FT), False)
	PadGroups(59) = Array(Array(54), Array(PadL_200FT), False)
	PadGroups(60) = Array(Array(53), Array(PadL_100FT), False)
	PadGroups(61) = Array(Array(41), Array(PadL_OCTOPUS_INSECT), False)
	PadGroups(62) = Array(Array(40), Array(PadL_GIANT_SPIDER), False)
	PadGroups(63) = Array(Array(144), Array(PadL_GONG_LEFT), False)
	PadGroups(64) = Array(Array(145), Array(PadL_GONG_RIGHT), False)
	PadGroups(65) = Array(Array(178), Array(PadL_RIVER_FLASH_TOP), False)
	PadGroups(66) = Array(Array(179), Array(PadL_RIVER_FLASH_MID), False)
	PadGroups(67) = Array(Array(180), Array(PadL_RIVER_FLASH_BOT), False)
	PadGroups(68) = Array(Array(88, 89, 90), Array(PadL_LEFT_ORBIT), True)
	PadGroups(69) = Array(Array(91), Array(PadL_LEFT_ORBIT_CLIMB), False)
	PadGroups(70) = Array(Array(84), Array(PadL_LOG_BRIDGE), False)
	PadGroups(71) = Array(Array(85), Array(PadL_ISLAND_TREASURE), False)
	PadGroups(72) = Array(Array(96), Array(PadL_LEFT_RAMP_CLIMB), False)
	PadGroups(73) = Array(Array(93, 94, 95), Array(PadL_LEFT_RAMP), True)
	PadGroups(74) = Array(Array(92), Array(PadL_X1), False)
	PadGroups(75) = Array(Array(139), Array(PadL_BIPLANE_BB_ADVANCE_BIPLANE), False)
	PadGroups(76) = Array(Array(138), Array(PadL_BIPLANE_BB_SUPER_JACKPOT), False)
	PadGroups(77) = Array(Array(136), Array(PadL_LEFT_RAMP_BB), False)
	PadGroups(78) = Array(Array(169), Array(PadL_LEFT_SPINNER_FLASH), False)
	PadGroups(79) = Array(Array(66), Array(PadL_1250FT), False)
	PadGroups(80) = Array(Array(102), Array(PadL_BIPLANE_CLIMB), False)
	PadGroups(81) = Array(Array(99, 100, 101), Array(PadL_BIPLANE), True)
	PadGroups(82) = Array(Array(106), Array(PadL_U_TURN_CLIMB), False)
	PadGroups(83) = Array(Array(103, 104, 105), Array(PadL_U_TURN), True)
	PadGroups(84) = Array(Array(172), Array(PadL_KONG_CAVE_FLASHER), False)
	PadGroups(85) = Array(Array(166), Array(PadL_TEMPLE_FLASH), False)
	PadGroups(86) = Array(Array(167), Array(PadL_PIT_FLASH), False)
	PadGroups(87) = Array(Array(98), Array(PadL_2_42_MILLION_BANANAS), False)
	PadGroups(88) = Array(Array(119), Array(PadL_LOST_TEMPLE), False)
	PadGroups(89) = Array(Array(118), Array(PadL_CENTER_LANE_CLIMB), False)
	PadGroups(90) = Array(Array(115, 116, 117), Array(PadL_CENTER_LANE), True)
	PadGroups(91) = Array(Array(170), Array(PadL_RIGHT_SPINNER_FLASH), False)
	PadGroups(92) = Array(Array(114), Array(PadL_X2), False)
	PadGroups(93) = Array(Array(109, 110, 111), Array(PadL_CENTER_RAMP), True)
	PadGroups(94) = Array(Array(112), Array(PadL_CENTER_RAMP_CLIMB), False)
	PadGroups(95) = Array(Array(171), Array(PadL_GONG_FLASH), False)
	PadGroups(96) = Array(Array(122), Array(PadL_ISLAND_SCENE), False)
	PadGroups(97) = Array(Array(123), Array(PadL_BANG_GONG), False)
	PadGroups(98) = Array(Array(121), Array(PadL_X3), False)
	PadGroups(99) = Array(Array(124, 125, 126), Array(PadL_KONG_GONG), True)
	PadGroups(100) = Array(Array(127), Array(PadL_X4), False)
	PadGroups(101) = Array(Array(134), Array(PadL_RIGHT_ORBIT_CLIMB), False)
	PadGroups(102) = Array(Array(176), Array(PadL_TRAIN_FLASH), False)
	PadGroups(103) = Array(Array(131, 132, 133), Array(PadL_RIGHT_ORBIT), True)
	PadGroups(104) = Array(Array(130), Array(PadL_ISLAND_LOCK), False)
	PadGroups(105) = Array(Array(129), Array(PadL_NYC_EVENT), False)
	Dim i, n
	For i = 0 To UBound(PadGroups)
		For Each n In PadGroups(i)(0)
			If Not PadByLamp.Exists(n) Then PadByLamp.Add n, CreateObject("Scripting.Dictionary")
			PadByLamp(n)(i) = True
		Next
	Next
	PadDark = Array(LightMultiball)
	PadNext = 0
End Sub
Sub PadUpdateLamps
	On Error Resume Next
	Dim o, i, n, chg, dirty
	chg = Controller.ChangedLamps
	Set dirty = CreateObject("Scripting.Dictionary")
	If IsArray(chg) Then
		For i = 0 To UBound(chg)
			n = CLng(chg(i, 0))
            PadLevel(n)=chg(i,1)
            Select Case n
            Case 156 : BPInput 0,PadLevel(n)
            Case 174 : BPInput 1,PadLevel(n)
            Case 175 : BPInput 2,PadLevel(n)
            Case 177 : BPInput 3,PadLevel(n)
            Case 139 : BSInput 0,PadLevel(n)
            Case 138 : BSInput 1,PadLevel(n)
            Case 136 : BSInput 2,PadLevel(n)
            End Select

			' ROM owns this level
			If PadByLamp.Exists(n) Then
				For Each o In PadByLamp(n).Keys : dirty(o) = True : Next
			End If
		Next
	End If

    If GameTime >= PadNext Then   ' the machine's last word again, over the table's own
		PadNext = GameTime + 500
		For i = 0 To UBound(PadGroups) : dirty(i) = True : Next
		For Each o In PadDark : o.State = 0 : Next
	End If
	For Each i In dirty.Keys : PadShow i : Next
	KGIUpdate
    FgCatch
    SrCatch
End Sub

' ==== KK GI pools: Wizard School's GI engine (OriginalTable-Source tools\flip.vbs, GI pools), driven by the ROM ====
' Eleven bulb pools on VPX's linear fader. The ROM's three white GI strings (151 Bottom, 152 Arch, 155 Top) set the
' level; a change sets a fractional State and a fade speed and VPX ramps it, so the idle cost is a comparison a frame.
' F12 "Lighting" picks the look: 0 King Kong (this table's room, Wizard School pools), 1 Congo VPW (Congo VPW measured
' and rebuilt: tools\gi_apply.py and tools\congo\recipe.json have every number and where it comes from).

Const KGN = 20          ' pools 0-10, Congo bulb cores 11-20 (shown in the Congo look only)
Const KFN = 7           ' Congo flash spill bulbs 0-7
Dim kgLamps, kgFull(20), kgLevel(20), kgStr, kgRom(2), kgCh, kgColour : kgColour = 0
Dim kgLook : kgLook = 0
Dim kgBase(20, 5), kgRoom(6)
Dim kfLamps, kfCh, kfLevel(7), kfBaseR(7)
Dim kmSheet(16), kmToy(16)
Sub KGIInit()
	Dim i
	kgLamps = Array(GIRailL0, GIRailL1, GIRailL2, GIRailL3, GIRailR0, GIRailR1, GIRailR2, GIRailR3, GISlingL, GISlingR, GIUpper, GICoreRailL0, GICoreRailL1, GICoreRailL2, GICoreRailL3, GICoreRailR0, GICoreRailR1, GICoreRailR2, GICoreRailR3, GICoreSlingL, GICoreSlingR)
	kgStr = Array(1, 2, 2, 0, 1, 2, 2, 0, 0, 0, 2, 1, 2, 2, 0, 1, 2, 2, 0, 0, 0)
	kgCh = Array(151, 152, 155)
	kfLamps = Array(GISpillGong, GISpillCave, GISpillLSpin, GISpillRSpin, GISpillPit, GISpillTemple, GISpillTrain, GISpillRiver)
	kfCh = Array(171, 172, 169, 170, 167, 166, 176, 179)
	For i = 0 To KGN
		kgLamps(i).Fader = 1
		kgBase(i, 0) = kgLamps(i).Intensity : kgBase(i, 1) = kgLamps(i).Falloff : kgBase(i, 2) = kgLamps(i).FalloffPower
		kgBase(i, 3) = kgLamps(i).BulbModulateVsAdd : kgBase(i, 4) = kgLamps(i).TransmissionScale
		kgBase(i, 5) = kgLamps(i).BulbHaloHeight
		kgFull(i) = kgLamps(i).Intensity * kgLamps(i).IntensityScale
		kgLevel(i) = 0 : kgLamps(i).State = 0
	Next
	For i = 0 To KFN
		kfLamps(i).Fader = 1 : kfLamps(i).State = 0 : kfLevel(i) = 0 : kfBaseR(i) = kfLamps(i).Falloff
		kfLamps(i).FadeSpeedUp = kfLamps(i).Intensity / 232 : kfLamps(i).FadeSpeedDown = kfLamps(i).Intensity / 283
	Next
	For i = 0 To 2 : kgRom(i) = -1 : Next
	kgRoom(0) = Table1.LightEmissionScale : kgRoom(1) = Table1.EnvironmentEmissionScale : kgRoom(2) = Table1.BloomStrength
	kgRoom(3) = Table1.PlayfieldReflectionStrength : kgRoom(4) = Table1.DefaultBulbIntensityScale
	kgRoom(5) = Table1.BallPlayfieldReflectionScale
	KGIGetMat "KKPlasticSheet", kmSheet : KGIGetMat "KKToy", kmToy
	KGILook kgLook
End Sub
' A material's 17 values (as built: the King Kong look), and a material set from them with a few changed
Sub KGIGetMat(ByVal name, m)
	Dim a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15
	On Error Resume Next
	GetMaterial name, a0, a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12, a13, a14, a15
	m(0) = a0 : m(1) = a1 : m(2) = a2 : m(3) = a3 : m(4) = a4 : m(5) = a5 : m(6) = a6 : m(7) = a7
	m(8) = a8 : m(9) = a9 : m(10) = a10 : m(11) = a11 : m(12) = a12 : m(13) = a13 : m(14) = a14 : m(15) = a15
End Sub
Sub KGISetMat(ByVal name, m, ByVal wrap, ByVal lerp, ByVal base, ByVal glossy)
	If IsEmpty(m(0)) Then Exit Sub
	UpdateMaterial name, wrap, m(1), lerp, m(3), m(4), m(5), m(6), base, glossy, m(9), m(10), m(11), m(12), m(13), m(14), m(15)
End Sub
' Ramp one pool to level (0-1) over ms (Wizard School's GIPool).
Sub KGIPool(ByVal i, ByVal level, ByVal ms)
	Dim gap
	gap = level - kgLevel(i)
	If gap = 0 Then Exit Sub
	If ms < 1 Then ms = 1
	BkTrack i, level, ms   ' the bake follows the pool's own linear fade
	If kgFull(i) > 0 Then
		If gap < 0 Then kgLamps(i).FadeSpeedDown = -kgFull(i) * gap / ms Else kgLamps(i).FadeSpeedUp = kgFull(i) * gap / ms
	End If
	kgLevel(i) = level
	kgLamps(i).State = level
End Sub
' A pool's level for a ROM string level: Congo's upper GI never goes fully dark (its GI28-30: 1/4 + 3/4 level).
Function KGIDepth(ByVal i, ByVal lv)
	KGIDepth = lv
	If kgLook = 1 And i = 10 Then KGIDepth = 0.25 + 0.75 * lv
End Function
' Follow the ROM's GI strings (called with the lamp update).
Sub KGIUpdate()
	Dim s, i, lv, ms
	If Not IsArray(kgLamps) Then Exit Sub
	For s = 0 To 2
		lv = CLng(PadLevel(kgCh(s))) / 255
		If lv <> kgRom(s) Then
			If kgLook = 1 Then
				If lv > kgRom(s) Then ms = 100 Else ms = 167   ' Congo's GI fader: 0.01/ms up, 0.006/ms down
			Else
				ms = 40
			End If
			kgRom(s) = lv

			For i = 0 To KGN
				If kgStr(i) = s And (ckName = "" Or i > 10 Or s = 0) Then KGIPool i, KGIDepth(i, lv), ms
			Next
		End If
	Next
	If kgLook = 1 Then   ' Congo's flasher spill: level/255, 232 ms up, 283 ms down, falloff 0.75-1.0 with the level
		For i = 0 To KFN
			lv = CLng(PadLevel(kfCh(i))) / 255
			If lv <> kfLevel(i) Then
				kfLevel(i) = lv : kfLamps(i).State = lv : kfLamps(i).Falloff = kfBaseR(i) * (0.75 + 0.25 * lv)
			End If
		Next
	End If
	gilvl = kgRom(0)   ' the table's ball shadows follow the flipper string
	If gilvl < 0 Then gilvl = 0
	KXUpdate
End Sub

' ==== KK Cycles bake ====
' Kong Cycles lighting bake, 07-Bake test build (tools\build.py fills in the tables from the bake data).
' One shared Cycles basis for both looks, bound to the existing look selection (CKSelect -> KGILook, kgLook):
'   King Kong looks (kgLook 0): GI-151, GI-152, GI-155, Upper-155.
'   Congo looks (kgLook 1): the same plus Core-151/152/155 (their own core pools, so they scale with the parent
'   string) and the eight flash spill channels 166-179 (each spill lamp's faded runtime envelope).
' Each channel is one additive flasher on the playfield plane showing playfield art x its UV light / Lref
' (8-bit sRGB), IntensityScale = bkK(look) x Lref, Opacity from the effective faded level. Every pool writer
' (KGIUpdate after KGIDepth, CKTick cues, KGILook) goes through KGIPool and BkTrack mirrors the pool's linear VPX
' fade there, so CinemaGI ownership and damping are kept. The layer takes its pool's colour, so GI Colour and the
' Congo bulb colours (Upper-155 amber, separate from the rails) apply. With Bake On the old pool / spill lamp of a
' carried channel is hidden: the same light never comes from both. The room stays VPX's own (one place).
' Hardware: tintable primitives get Color = 255 x (base + sum level x coefficient), sliced <= 48 writes a frame.
' F12 "Bake Lighting" Off / On is the comparison switch.
Const BKN = 14
Const BKSLICE = 48
Dim bkOn : bkOn = 1
Dim bkReady : bkReady = False
Dim bkLog : bkLog = False
Dim bkLayers, bkPrev(14), bkLvl(14), bkLook, bkNextLog
Dim bkFrom(20), bkTo(20), bkT0(20), bkDur(20)
Dim bkKind : bkKind = Array(0, 0, 0, 0, 0, 0, 0, 1, 1, 1, 1, 1, 1, 1, 1)        ' 0 kgLamps pools, 1 kfLamps spill lamp
Dim bkSrc : bkSrc = Array(Array(3, 7, 8, 9), Array(0, 4), Array(1, 2, 5, 6), Array(10), Array(14, 18, 19, 20), Array(11, 15), Array(12, 13, 16, 17), Array(5), Array(4), Array(2), Array(3), Array(0), Array(1), Array(6), Array(7))
Dim bkMask : bkMask = Array(3, 3, 3, 3, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2, 2)        ' 1 King Kong looks, 2 Congo looks
Dim bkCarry : bkCarry = Array(True, True, True, True, True, True, True, True, True, True, True, True, True, True, True)     ' channels this build carries
Dim bkLref : bkLref = Array(0.85824, 1.0013, 1.0361, 1.1576, 0.49345, 0.55859, 0.57731, 0.74756, 0.41675, 0.95329, 1.0225, 0.755, 0.98226, 0.84066, 0.57764)
Dim bkK : bkK = Array(3.1, 4.5)   ' exposure per kgLook: Cycles irradiance -> VPX additive light
' King Kong room shade: the King Kong look's playfield carries the room and GI in its own art and material, so
' VPX's room scales barely move it. A black, alpha-blended flasher over the playfield (drawn before the bake layers,
' Opacity = 100 x (1 - shade), so the playfield keeps shade x its colour) darkens it to room x (floor + (1 - floor) x GI), GI = the mean faded level of strings 151/152/155 and room =
' NightDay / the table's own 33. At the table's room and GI full it is invisible: the look is unchanged.
Const BKSHADEFLOOR = 0.3
Const BKROOMREF = 33
Dim bkShadeQ : bkShadeQ = -1
Dim bkShade : bkShade = 1
Dim ckStartDone : ckStartDone = False   ' CKOption: the saved look applies once at startup
bkLook = -1
Sub BkTrack(ByVal i, ByVal level, ByVal ms)
	bkFrom(i) = BkPool(i) : bkTo(i) = level : bkT0(i) = GameTime : bkDur(i) = ms
End Sub
Function BkPool(ByVal i)       ' the pool's faded level now (VPX linear fader: State over ms)
	Dim t : t = GameTime - bkT0(i)
	If bkDur(i) <= 0 Or t >= bkDur(i) Then
		BkPool = bkTo(i)
	Else
		BkPool = bkFrom(i) + (bkTo(i) - bkFrom(i)) * t / bkDur(i)
	End If
	If IsEmpty(BkPool) Then BkPool = 0
End Function
Function BkActive(ByVal k)     ' carried by the bake in the current look
	BkActive = (bkOn = 1 And bkCarry(k) And (bkMask(k) And (kgLook + 1)) <> 0)
End Function
Sub BkInit()
	Dim k
	bkLayers = Array(BakeGI151, BakeGI152, BakeGI155, BakeUpper155, BakeCore151, BakeCore152, BakeCore155, BakeFlash166, BakeFlash167, BakeFlash169, BakeFlash170, BakeFlash171, BakeFlash172, BakeFlash176, BakeFlash179)
	For k = 0 To BKN
		bkLayers(k).Opacity = 0 : bkLayers(k).Visible = False : bkLayers(k).ModulateVsAdd = 0 : bkPrev(k) = -1
	Next
	BakeShade.Opacity = 0 : BakeShade.Color = RGB(255, 255, 255) : BakeShade.Visible = False   ' black image, white tint: a black Color makes the flasher transparent
	BkHwInit
	bkReady = True
	BkApply
End Sub
Sub BkOption(ByVal v)
	bkOn = v
	If bkReady Then BkApply
End Sub
Sub BkApply()
	Dim reopen
	If Not bkReady Then Exit Sub
	reopen = Not DisableStaticPreRendering
	If reopen Then DisableStaticPreRendering = True
	BkColour
	BkHwApply
	If reopen Then DisableStaticPreRendering = False
End Sub
' Called at the end of KGIColour, i.e. after every KGILook / look change: colours, and which light source shows.
Sub BkColour()
	Dim k, j, act
	If Not bkReady Then Exit Sub
	For k = 0 To BKN
		act = BkActive(k)
		If bkKind(k) = 0 Then
			For Each j In bkSrc(k)
				kgLamps(j).Visible = (j <= 10 Or kgLook = 1) And Not act
			Next
			bkLayers(k).Color = kgLamps(bkSrc(k)(0)).Color
		Else
			j = bkSrc(k)(0)
			kfLamps(j).Visible = (kgLook = 1) And Not act
			bkLayers(k).Color = kfLamps(j).Color
		End If
		If Not act Then bkLayers(k).Visible = False : bkLayers(k).Opacity = 0
		bkPrev(k) = -1
	Next
	bkLook = -1
	BkHwDirty
End Sub
Sub BkTick()
	Dim k, j, lv, n, op, full
	If Not bkReady Then Exit Sub
	If bkLook <> kgLook Then
		bkLook = kgLook
		For k = 0 To BKN : bkLayers(k).IntensityScale = bkK(bkLook) * bkLref(k) : Next
	End If
	For k = 0 To BKN
		If bkKind(k) = 0 Then
			lv = 0 : n = 0
			For Each j In bkSrc(k) : lv = lv + BkPool(j) : n = n + 1 : Next
			lv = lv / n
		Else
			j = bkSrc(k)(0) : full = kfLamps(j).Intensity * kfLamps(j).IntensityScale
			lv = 0
			If full > 0 Then lv = kfLamps(j).GetInPlayIntensity / full
		End If
		If lv > 1 Then lv = 1
		If lv < 0 Then lv = 0
		bkLvl(k) = lv
		If BkActive(k) Then
			' additive flashers premultiply by alpha and blend SRC_ALPHA, ONE: light goes with opacity squared
			op = Int(Sqr(lv) * 1000 + 0.5) * 0.1
			If op <> bkPrev(k) Then
				bkLayers(k).Opacity = op
				If op > 0 And bkPrev(k) <= 0 Then bkLayers(k).Visible = True
				If op <= 0 Then bkLayers(k).Visible = False
				bkPrev(k) = op
			End If
		End If
	Next
	BkShadeTick
	BkHwTick
	If bkLog And GameTime >= bkNextLog Then
		bkNextLog = GameTime + 250
		For k = 0 To BKN
			lv = -1
			If bkKind(k) = 0 Then
				j = bkSrc(k)(0)
				If kgFull(j) > 0 Then lv = kgLamps(j).GetInPlayIntensity / kgFull(j)
			End If
			Debug.Print "BK|" & GameTime & "|" & k & "|" & FormatNumber(bkLvl(k), 4) & "|" & FormatNumber(lv, 4) & "|" & bkPrev(k) & "|" & kgLook & "|" & ckName
		Next
	End If
End Sub
Sub BkShadeTick()
	Dim g, rf, q
	If kgLook = 0 Then
		g = (bkLvl(0) + bkLvl(1) + bkLvl(2)) / 3
		rf = Table1.NightDay / BKROOMREF
		If rf > 1 Then rf = 1
		If rf < 0.05 Then rf = 0.05
		bkShade = rf * (BKSHADEFLOOR + (1 - BKSHADEFLOOR) * g)
	Else
		bkShade = 1
	End If
	q = Int(bkShade * 255 + 0.5)
	If q <> bkShadeQ Then
		If q >= 255 Then
			BakeShade.Visible = False
		Else
			BakeShade.Opacity = 100 * (1 - q / 255)
			If bkShadeQ >= 255 Or bkShadeQ < 0 Then BakeShade.Visible = True
		End If
		bkShadeQ = q
	End If
End Sub
' ---- hardware tint
Dim bkHwPos, bkHwSnap(14), bkHwLast(), bkHwRun, bkHwWrites, bkHwMode
bkHwPos = 0 : bkHwRun = False : bkHwMode = 2   ' 2 = not yet applied (True is -1 in VBScript)
' generated by tools\hardware.py: tintable primitives, per look the base and sparse (channel, r, g, b) terms
Dim bkHw : bkHw = Array(Primitive013, Primitive014, Primitive015, Primitive029, Primitive045, Primitive59, Primitive9, Primitive044, Primitive042, Primitive043, Primitive019, Primitive025, Primitive026, Primitive027, Primitive028, Primitive038, ShooterRail, Primitive020, Primitive021, Primitive022, Primitive023, Primitive040, Primitive4, Primitive016, Primitive017, Primitive018, Primitive25, Primitive26, Primitive009, Primitive010, Primitive001, Primitive002, Primitive003, Primitive004, Primitive005, Primitive006, Primitive039, Primitive1, Primitive200, Primitive205, Primitive031, Primitive032, Primitive035, Primitive037, IslandJackpot)
Dim bkHwB(3), bkHwT(3)
bkHwB(0) = Array(0.7522, 0.7324, 0.7445, 0.9129, 0.9080, 0.9044, 0.9182, 0.9184, 0.9181, 0.9855, 0.9812, 0.9816, 0.9429, 0.9359, 0.9307, 0.7095, 0.7174, 0.7005, 0.4647, 0.4309, 0.4249, 0.9959, 0.9966, 0.9966, 0.9964, 0.9958, 0.9952, 0.9945, 0.9937, 0.9931, 0.9989, 0.9989, 0.9989, 0.9918, 0.9917, 0.9915, 0.9264, 0.9265, 0.9261, 0.9969, 0.9969, 0.9969, 0.9954, 0.9954, 0.9954, 0.9958, 0.9956, 0.9956, 0.9998, 0.9996, 0.9996, 0.8880, 0.8865, 0.8614, 0.9471, 0.9464, 0.9444, 0.9713, 0.9672, 0.9651, 0.9700, 0.9679, 0.9568, 0.9563, 0.9543, 0.9514, 1.0000, 1.0000, 1.0000, 0.9954, 0.9969, 0.9950, 0.9986, 0.9992, 0.9985, 0.9963, 0.9977, 0.9960, 0.9990, 0.9993, 0.9988, 0.9988, 0.9992, 0.9987, 0.9749, 0.9746, 0.9718, 0.7842, 0.8165, 0.7629, 0.9965, 0.9963, 0.9962, 0.9924, 0.9921, 0.9918, 0.9926, 0.9923, 0.9918, 0.9982, 0.9981, 0.9980, 0.9965, 0.9963, 0.9962, 0.9958, 0.9957, 0.9955, 0.9986, 0.9985, 0.9983, 0.9956, 0.9951, 0.9947, 0.9916, 0.9910, 0.9905, 0.9972, 0.9970, 0.9967, 0.9937, 0.9934, 0.9930, 0.9945, 0.9942, 0.9938, 0.9148, 0.9016, 0.8846, 0.8867, 0.8681, 0.8443, 0.9110, 0.9227, 0.9201)
bkHwT(0) = Array(Array(0, 0.2465, 0.2663, 0.2541), _
	Array(0, 0.0845, 0.0892, 0.0927), _
	Array(0, 0.079, 0.0787, 0.079), _
	Array(0, 0.009, 0.0114, 0.0112), _
	Array(1, 0.053, 0.0602, 0.0648), _
	Array(0, 0.272, 0.2621, 0.2783, 2, 0.017, 0.0189, 0.0195), _
	Array(0, 0.5324, 0.5657, 0.5715), _
	Array(), _
	Array(), _
	Array(), _
	Array(), _
	Array(), _
	Array(3, 0.0724, 0.0723, 0.0727), _
	Array(), _
	Array(), _
	Array(), _
	Array(), _
	Array(0, 0.1081, 0.1096, 0.135), _
	Array(0, 0.0416, 0.0399, 0.041, 2, 0.0103, 0.0126, 0.0133), _
	Array(2, 0.0223, 0.0262, 0.0279), _
	Array(2, 0.0152, 0.0164, 0.0203, 3, 0.0066, 0.0072, 0.0108), _
	Array(0, 0.0293, 0.0283, 0.0305, 2, 0.0139, 0.0168, 0.0175), _
	Array(), _
	Array(), _
	Array(), _
	Array(), _
	Array(), _
	Array(), _
	Array(0, 0.0231, 0.0236, 0.0257), _
	Array(0, 0.2133, 0.1816, 0.2343), _
	Array(), _
	Array(), _
	Array(), _
	Array(), _
	Array(), _
	Array(), _
	Array(), _
	Array(), _
	Array(), _
	Array(), _
	Array(), _
	Array(), _
	Array(0, 0.0837, 0.0967, 0.1136), _
	Array(0, 0.1128, 0.1313, 0.1552), _
	Array(1, 0.0086, 0.03, 0.0502, 2, 0.0535, 0.0293, 0.0188, 3, 0.0192, 0.0136, 0.0082))
bkHwB(1) = Array(0.7401, 0.7198, 0.7333, 0.9045, 0.8993, 0.8953, 0.9047, 0.9048, 0.9045, 0.9841, 0.9796, 0.9799, 0.9418, 0.9346, 0.9294, 0.6557, 0.6647, 0.6456, 0.4094, 0.3767, 0.3710, 0.9957, 0.9964, 0.9964, 0.9962, 0.9956, 0.9949, 0.9943, 0.9935, 0.9928, 0.9989, 0.9989, 0.9989, 0.9917, 0.9916, 0.9914, 0.9263, 0.9263, 0.9259, 0.9968, 0.9969, 0.9968, 0.9953, 0.9953, 0.9953, 0.9956, 0.9955, 0.9955, 0.9998, 0.9996, 0.9996, 0.8736, 0.8718, 0.8441, 0.9407, 0.9401, 0.9383, 0.9711, 0.9670, 0.9649, 0.9671, 0.9648, 0.9527, 0.9545, 0.9525, 0.9495, 1.0000, 1.0000, 1.0000, 0.9952, 0.9967, 0.9948, 0.9986, 0.9991, 0.9984, 0.9961, 0.9975, 0.9957, 0.9989, 0.9992, 0.9987, 0.9987, 0.9991, 0.9985, 0.9683, 0.9690, 0.9633, 0.7632, 0.7999, 0.7398, 0.9961, 0.9959, 0.9957, 0.9915, 0.9912, 0.9908, 0.9918, 0.9914, 0.9909, 0.9980, 0.9979, 0.9978, 0.9963, 0.9961, 0.9960, 0.9956, 0.9955, 0.9952, 0.9985, 0.9984, 0.9981, 0.9950, 0.9944, 0.9940, 0.9911, 0.9905, 0.9899, 0.9971, 0.9968, 0.9965, 0.9935, 0.9933, 0.9928, 0.9944, 0.9940, 0.9935, 0.9041, 0.8895, 0.8708, 0.8690, 0.8482, 0.8222, 0.8999, 0.9127, 0.9088)
bkHwT(1) = Array(Array(0, 0.2425, 0.2617, 0.2503, 4, 0.0161, 0.0171, 0.015), _
	Array(0, 0.0837, 0.0883, 0.0918, 8, 0.0157, 0.0169, 0.017, 12, 0.0566, 0.0611, 0.0639, 14, 0.0156, 0.0175, 0.0168), _
	Array(0, 0.0779, 0.0776, 0.0778, 4, 0.0147, 0.0148, 0.0148, 12, 0.0149, 0.0156, 0.0159), _
	Array(0, 0.009, 0.0114, 0.0112, 7, 0.0104, 0.0132, 0.0127, 8, 0.0226, 0.0285, 0.0274), _
	Array(1, 0.0529, 0.0601, 0.0647, 10, 0.4801, 0.5094, 0.5729, 11, 0.0737, 0.073, 0.0759, 13, 0.0915, 0.0901, 0.0949), _
	Array(0, 0.2514, 0.2429, 0.2565, 2, 0.0157, 0.0175, 0.018, 4, 0.0755, 0.0731, 0.0781, 8, 0.0325, 0.0348, 0.0356, 13, 0.0157, 0.0159, 0.0158, 14, 0.0648, 0.0696, 0.0714), _
	Array(0, 0.469, 0.4946, 0.4992, 4, 0.119, 0.1257, 0.1266, 12, 0.0113, 0.0126, 0.0127, 13, 0.0148, 0.0166, 0.0169), _
	Array(7, 0.0123, 0.0093, 0.0062, 8, 0.0288, 0.0295, 0.024), _
	Array(7, 0.0603, 0.069, 0.0844, 8, 0.023, 0.026, 0.0311, 14, 0.0081, 0.0093, 0.012), _
	Array(7, 0.0278, 0.0315, 0.0367, 8, 0.0668, 0.0811, 0.0992, 13, 0.0099, 0.0117, 0.0117, 14, 0.0261, 0.0328, 0.0406), _
	Array(7, 0.0185, 0.0185, 0.0185, 8, 0.537, 0.535, 0.5355, 14, 0.0461, 0.0461, 0.0459), _
	Array(13, 0.0327, 0.0325, 0.0325), _
	Array(3, 0.0724, 0.0723, 0.0727, 10, 0.1389, 0.1394, 0.1399, 11, 0.014, 0.0141, 0.0141, 13, 0.0279, 0.0279, 0.028), _
	Array(7, 0.0138, 0.0138, 0.0138, 8, 0.0294, 0.0294, 0.0293, 11, 0.0126, 0.0127, 0.0127, 13, 0.0298, 0.0298, 0.0298), _
	Array(7, 0.0339, 0.0337, 0.033, 8, 0.065, 0.0655, 0.0648, 11, 0.0115, 0.0117, 0.0118, 13, 0.0247, 0.0248, 0.0249, 14, 0.0112, 0.0113, 0.0111), _
	Array(7, 0.0415, 0.041, 0.0408, 8, 0.0145, 0.0143, 0.0143, 9, 0.0128, 0.0127, 0.0127, 10, 0.01, 0.0105, 0.0107, 13, 0.0108, 0.011, 0.0111), _
	Array(), _
	Array(0, 0.1064, 0.1078, 0.1323, 4, 0.0161, 0.0165, 0.02, 8, 0.021, 0.0211, 0.0201, 13, 0.0174, 0.0163, 0.0169, 14, 0.014, 0.0177, 0.0137), _
	Array(0, 0.0414, 0.0396, 0.0408, 2, 0.0102, 0.0125, 0.0132, 8, 0.0427, 0.047, 0.0487, 14, 0.0713, 0.0781, 0.0801), _
	Array(2, 0.0223, 0.0262, 0.0278, 7, 0.0427, 0.0467, 0.0481, 8, 1.2064, 1.2478, 1.2533, 14, 0.1241, 0.1325, 0.1354), _
	Array(2, 0.0151, 0.0163, 0.0203, 3, 0.0066, 0.0072, 0.0107, 7, 0.2614, 0.2702, 0.3014, 8, 0.671, 0.6696, 0.7493, 9, 0.0293, 0.0303, 0.0437, 10, 0.0115, 0.0123, 0.018, 11, 0.0146, 0.0152, 0.0203, 12, 0.0142, 0.0151, 0.0194, 13, 0.0327, 0.0334, 0.0438, 14, 0.0865, 0.0977, 0.0884), _
	Array(0, 0.0292, 0.0283, 0.0304, 2, 0.0139, 0.0167, 0.0175, 7, 0.0147, 0.0164, 0.0171, 8, 0.0994, 0.1073, 0.1101, 14, 0.0739, 0.0798, 0.081), _
	Array(), _
	Array(7, 0.2371, 0.1234, 0.2563, 8, 0.0191, 0.0101, 0.0206, 9, 0.0101, 0.0063, 0.0106), _
	Array(7, 1.7568, 1.1621, 1.8424, 8, 0.0731, 0.0407, 0.0785, 14, 0.0217, 0.0122, 0.0232), _
	Array(7, 2.583, 2.1035, 2.652, 8, 0.0483, 0.026, 0.052, 14, 0.0202, 0.0112, 0.0216), _
	Array(12, 0.0403, 0.0219, 0.0436), _
	Array(12, 0.0348, 0.018, 0.0377), _
	Array(0, 0.0229, 0.0234, 0.0255, 7, 0.0123, 0.0138, 0.0137, 8, 0.0247, 0.0285, 0.027, 12, 0.0173, 0.0185, 0.0202, 14, 0.0151, 0.0181, 0.0166), _
	Array(0, 0.2076, 0.1779, 0.2272, 4, 0.0265, 0.0202, 0.03, 8, 0.0275, 0.021, 0.0297, 14, 0.0183, 0.0203, 0.0187), _
	Array(), _
	Array(), _
	Array(), _
	Array(), _
	Array(), _
	Array(), _
	Array(), _
	Array(), _
	Array(), _
	Array(), _
	Array(), _
	Array(), _
	Array(0, 0.0827, 0.0954, 0.1118, 4, 0.0116, 0.0133, 0.0155), _
	Array(0, 0.1106, 0.1283, 0.1511, 4, 0.02, 0.023, 0.0262), _
	Array(1, 0.0085, 0.0296, 0.0496, 2, 0.0529, 0.0289, 0.0186, 3, 0.019, 0.0134, 0.0081, 7, 0.183, 0.1384, 0.1085, 8, 0.1207, 0.1396, 0.1396, 9, 0.0526, 0.1789, 0.2998, 10, 0.0208, 0.0122, 0.0079, 11, 0.0103, 0.0067, 0.0035, 12, 0.0126, 0.0082, 0.0048, 13, 0.0307, 0.0204, 0.0111, 14, 0.0467, 0.0288, 0.0189))
bkHwB(2) = Array(0.7521, 0.7323, 0.7445, 0.9127, 0.9077, 0.9040, 0.9182, 0.9184, 0.9181, 0.9855, 0.9811, 0.9816, 0.9427, 0.9356, 0.9306, 0.7094, 0.7172, 0.7004, 0.4646, 0.4311, 0.4245, 0.9959, 0.9966, 0.9965, 0.9964, 0.9958, 0.9952, 0.9945, 0.9937, 0.9930, 0.9990, 0.9989, 0.9989, 0.9918, 0.9917, 0.9916, 0.9279, 0.9279, 0.9275, 0.9969, 0.9969, 0.9969, 0.9955, 0.9954, 0.9954, 0.9958, 0.9956, 0.9956, 0.9998, 0.9996, 0.9996, 0.8878, 0.8862, 0.8611, 0.9472, 0.9464, 0.9444, 0.9712, 0.9672, 0.9651, 0.9699, 0.9678, 0.9567, 0.9563, 0.9543, 0.9514, 1.0000, 1.0000, 1.0000, 0.9954, 0.9969, 0.9950, 0.9987, 0.9992, 0.9985, 0.9964, 0.9977, 0.9960, 0.9990, 0.9993, 0.9988, 0.9988, 0.9992, 0.9987, 0.9749, 0.9746, 0.9719, 0.7842, 0.8166, 0.7630, 0.9965, 0.9963, 0.9962, 0.9924, 0.9921, 0.9918, 0.9926, 0.9923, 0.9918, 0.9982, 0.9981, 0.9980, 0.9966, 0.9964, 0.9963, 0.9958, 0.9957, 0.9955, 0.9986, 0.9985, 0.9983, 0.9956, 0.9951, 0.9948, 0.9916, 0.9910, 0.9904, 0.9972, 0.9970, 0.9967, 0.9936, 0.9934, 0.9930, 0.9946, 0.9942, 0.9938, 0.9148, 0.9014, 0.8849, 0.8867, 0.8680, 0.8438, 0.9110, 0.9229, 0.9202)
bkHwT(2) = Array(Array(0, 0.2466, 0.2664, 0.2541), _
	Array(0, 0.0847, 0.0894, 0.093), _
	Array(0, 0.0791, 0.0788, 0.079), _
	Array(0, 0.009, 0.0114, 0.0112), _
	Array(1, 0.0532, 0.0604, 0.0649), _
	Array(0, 0.2721, 0.2624, 0.2784, 2, 0.0169, 0.0188, 0.0195), _
	Array(0, 0.5324, 0.5655, 0.5719), _
	Array(), _
	Array(), _
	Array(), _
	Array(), _
	Array(), _
	Array(3, 0.0708, 0.0709, 0.0713), _
	Array(), _
	Array(), _
	Array(), _
	Array(), _
	Array(0, 0.1083, 0.1097, 0.1353), _
	Array(0, 0.0416, 0.0399, 0.041, 2, 0.0102, 0.0125, 0.0133), _
	Array(2, 0.0223, 0.0262, 0.0278), _
	Array(2, 0.0152, 0.0165, 0.0204, 3, 0.0067, 0.0072, 0.0108), _
	Array(0, 0.0293, 0.0283, 0.0304, 2, 0.0138, 0.0167, 0.0175), _
	Array(), _
	Array(), _
	Array(), _
	Array(), _
	Array(), _
	Array(), _
	Array(0, 0.0231, 0.0236, 0.0257), _
	Array(0, 0.2132, 0.1815, 0.2342), _
	Array(), _
	Array(), _
	Array(), _
	Array(), _
	Array(), _
	Array(), _
	Array(), _
	Array(), _
	Array(), _
	Array(), _
	Array(), _
	Array(), _
	Array(0, 0.0837, 0.0969, 0.1133), _
	Array(0, 0.1129, 0.1316, 0.1557), _
	Array(1, 0.0086, 0.03, 0.0502, 2, 0.0536, 0.0292, 0.0188, 3, 0.0192, 0.0135, 0.0082))
bkHwB(3) = Array(0.7400, 0.7198, 0.7333, 0.9042, 0.8991, 0.8949, 0.9047, 0.9048, 0.9045, 0.9841, 0.9796, 0.9799, 0.9416, 0.9344, 0.9293, 0.6556, 0.6645, 0.6454, 0.4095, 0.3769, 0.3708, 0.9957, 0.9963, 0.9963, 0.9962, 0.9956, 0.9949, 0.9943, 0.9935, 0.9928, 0.9989, 0.9989, 0.9989, 0.9917, 0.9916, 0.9915, 0.9278, 0.9278, 0.9273, 0.9968, 0.9969, 0.9968, 0.9953, 0.9953, 0.9953, 0.9957, 0.9955, 0.9955, 0.9998, 0.9996, 0.9996, 0.8734, 0.8715, 0.8438, 0.9408, 0.9402, 0.9383, 0.9710, 0.9670, 0.9649, 0.9670, 0.9648, 0.9525, 0.9545, 0.9525, 0.9496, 1.0000, 1.0000, 1.0000, 0.9952, 0.9968, 0.9948, 0.9986, 0.9991, 0.9984, 0.9961, 0.9975, 0.9957, 0.9989, 0.9992, 0.9987, 0.9987, 0.9991, 0.9985, 0.9684, 0.9691, 0.9634, 0.7632, 0.7999, 0.7398, 0.9961, 0.9959, 0.9957, 0.9915, 0.9912, 0.9908, 0.9918, 0.9914, 0.9909, 0.9980, 0.9979, 0.9978, 0.9963, 0.9962, 0.9960, 0.9956, 0.9955, 0.9952, 0.9985, 0.9984, 0.9981, 0.9949, 0.9944, 0.9940, 0.9911, 0.9905, 0.9899, 0.9971, 0.9969, 0.9966, 0.9935, 0.9933, 0.9928, 0.9944, 0.9940, 0.9935, 0.9041, 0.8893, 0.8710, 0.8690, 0.8480, 0.8217, 0.9000, 0.9129, 0.9088)
bkHwT(3) = Array(Array(0, 0.2427, 0.2618, 0.2503, 4, 0.0161, 0.0171, 0.015), _
	Array(0, 0.0839, 0.0885, 0.0921, 8, 0.0157, 0.0168, 0.017, 12, 0.0566, 0.0611, 0.0639, 14, 0.0156, 0.0175, 0.0168), _
	Array(0, 0.0779, 0.0776, 0.0778, 4, 0.0147, 0.0148, 0.0149, 12, 0.0149, 0.0156, 0.016), _
	Array(0, 0.009, 0.0114, 0.0112, 7, 0.0104, 0.0132, 0.0127, 8, 0.0225, 0.0285, 0.0274), _
	Array(1, 0.0531, 0.0603, 0.0648, 10, 0.4788, 0.5087, 0.5721, 11, 0.0753, 0.0749, 0.0772, 13, 0.0491, 0.0473, 0.048), _
	Array(0, 0.2515, 0.2431, 0.2566, 2, 0.0157, 0.0175, 0.018, 4, 0.0755, 0.0731, 0.0781, 8, 0.0325, 0.0348, 0.0356, 13, 0.0156, 0.0158, 0.0157, 14, 0.0649, 0.0696, 0.0713), _
	Array(0, 0.4692, 0.4944, 0.4996, 4, 0.1187, 0.1258, 0.1263, 12, 0.0113, 0.0126, 0.0127, 13, 0.0151, 0.0169, 0.017), _
	Array(7, 0.0123, 0.0093, 0.0062, 8, 0.0288, 0.0295, 0.024), _
	Array(7, 0.0602, 0.069, 0.0845, 8, 0.023, 0.0261, 0.0311, 14, 0.0081, 0.0093, 0.0119), _
	Array(7, 0.0277, 0.0315, 0.0366, 8, 0.0666, 0.0809, 0.0992, 13, 0.0099, 0.0117, 0.0117, 14, 0.026, 0.0328, 0.0406), _
	Array(7, 0.0185, 0.0185, 0.0185, 8, 0.5371, 0.5351, 0.5356, 14, 0.0461, 0.0461, 0.0459), _
	Array(13, 0.0325, 0.0324, 0.0322), _
	Array(3, 0.0708, 0.0709, 0.0713, 10, 0.1356, 0.1361, 0.1365, 11, 0.0337, 0.0337, 0.0337, 13, 0.0297, 0.0297, 0.0299), _
	Array(7, 0.0138, 0.0138, 0.0137, 8, 0.0293, 0.0293, 0.0293, 13, 0.0297, 0.0296, 0.0297), _
	Array(7, 0.0339, 0.0337, 0.033, 8, 0.0651, 0.0655, 0.0648, 13, 0.0246, 0.0247, 0.0248, 14, 0.0112, 0.0113, 0.0112), _
	Array(7, 0.0415, 0.041, 0.0408, 8, 0.0145, 0.0143, 0.0143, 9, 0.0128, 0.0127, 0.0127, 10, 0.0101, 0.0106, 0.0107, 13, 0.0108, 0.011, 0.0111), _
	Array(), _
	Array(0, 0.1065, 0.1079, 0.1326, 4, 0.0161, 0.0165, 0.02, 8, 0.021, 0.0211, 0.0201, 13, 0.0173, 0.0162, 0.0168, 14, 0.014, 0.0177, 0.0137), _
	Array(0, 0.0413, 0.0396, 0.0408, 2, 0.0102, 0.0124, 0.0132, 8, 0.0427, 0.0471, 0.0486, 14, 0.0713, 0.078, 0.08), _
	Array(2, 0.0223, 0.0262, 0.0278, 7, 0.0427, 0.0466, 0.048, 8, 1.204, 1.2456, 1.2513, 14, 0.124, 0.1323, 0.1354), _
	Array(2, 0.0152, 0.0164, 0.0203, 3, 0.0066, 0.0072, 0.0108, 7, 0.2612, 0.2702, 0.3015, 8, 0.6704, 0.6693, 0.7489, 9, 0.0293, 0.0303, 0.0437, 10, 0.0116, 0.0124, 0.0181, 12, 0.0143, 0.0151, 0.0194, 13, 0.0327, 0.0333, 0.0436, 14, 0.0864, 0.0975, 0.0883), _
	Array(0, 0.0292, 0.0283, 0.0304, 2, 0.0138, 0.0167, 0.0175, 7, 0.0147, 0.0164, 0.0171, 8, 0.0994, 0.1073, 0.1101, 14, 0.0739, 0.0798, 0.0809), _
	Array(), _
	Array(7, 0.2371, 0.1235, 0.2563, 8, 0.0191, 0.0101, 0.0206, 9, 0.0101, 0.0063, 0.0106), _
	Array(7, 1.7558, 1.1619, 1.8412, 8, 0.0732, 0.0407, 0.0784, 14, 0.0217, 0.0122, 0.0232), _
	Array(7, 2.5818, 2.1029, 2.6516, 8, 0.0483, 0.026, 0.052, 14, 0.0202, 0.0112, 0.0216), _
	Array(12, 0.0403, 0.0219, 0.0436), _
	Array(12, 0.0348, 0.018, 0.0377), _
	Array(0, 0.0229, 0.0234, 0.0255, 7, 0.0123, 0.0138, 0.0137, 8, 0.0247, 0.0285, 0.027, 12, 0.0174, 0.0185, 0.0202, 14, 0.0151, 0.0181, 0.0166), _
	Array(0, 0.2075, 0.1778, 0.2271, 4, 0.0265, 0.0202, 0.03, 8, 0.0275, 0.021, 0.0297, 14, 0.0183, 0.0203, 0.0186), _
	Array(), _
	Array(), _
	Array(), _
	Array(), _
	Array(), _
	Array(), _
	Array(), _
	Array(), _
	Array(), _
	Array(), _
	Array(), _
	Array(), _
	Array(0, 0.0827, 0.0956, 0.1116, 4, 0.0116, 0.0133, 0.0156), _
	Array(0, 0.1106, 0.1285, 0.1517, 4, 0.02, 0.023, 0.0262), _
	Array(1, 0.0085, 0.0296, 0.0496, 2, 0.0529, 0.0288, 0.0186, 3, 0.0189, 0.0133, 0.0081, 7, 0.183, 0.1384, 0.1085, 8, 0.1207, 0.1397, 0.1396, 9, 0.0526, 0.179, 0.2998, 10, 0.0207, 0.0121, 0.0078, 11, 0.0191, 0.0128, 0.0067, 12, 0.0126, 0.0082, 0.0048, 13, 0.0314, 0.0209, 0.0114, 14, 0.0468, 0.0288, 0.0189))

Sub BkHwInit()
	Dim i
	If Not IsArray(bkHw) Then Exit Sub
	ReDim bkHwLast(UBound(bkHw))
	For i = 0 To UBound(bkHw) : bkHwLast(i) = -1 : Next
End Sub
Sub BkHwDirty() : bkHwRun = False : bkHwSnap(0) = -1 : End Sub
Sub BkHwApply()    ' tinted parts render dynamically while the bake is on (Color is not in the static prerender)
	Dim i, m
	If Not IsArray(bkHw) Then Exit Sub
	m = (bkOn = 1)
	If m = bkHwMode Then Exit Sub
	bkHwMode = m
	For i = 0 To UBound(bkHw)
		bkHw(i).EnableStaticRendering = Not m
		If Not m Then bkHw(i).Color = RGB(255, 255, 255)
		bkHwLast(i) = -1
	Next
	BkHwDirty
End Sub
Sub BkHwTick()
	Dim k, i, j, t, r, g, b, c, L, base, last
	If Not IsArray(bkHw) Or bkOn <> 1 Then Exit Sub
	If Not bkHwRun Then
		For k = 0 To BKN
			If Abs(bkLvl(k) - bkHwSnap(k)) > 0.004 Then bkHwRun = True : Exit For
		Next
		If Not bkHwRun Then Exit Sub
		For k = 0 To BKN : bkHwSnap(k) = bkLvl(k) : Next
		bkHwPos = 0
	End If
	L = kgLook
	If Not ktTemple Then L = L + 2
	base = bkHwB(L)
	last = bkHwPos + BKSLICE - 1
	If last > UBound(bkHw) Then last = UBound(bkHw)
	For i = bkHwPos To last
		r = base(3 * i) : g = base(3 * i + 1) : b = base(3 * i + 2)
		t = bkHwT(L)(i)
		For j = 0 To UBound(t) Step 4
			k = t(j)
			r = r + bkHwSnap(k) * t(j + 1) : g = g + bkHwSnap(k) * t(j + 2) : b = b + bkHwSnap(k) * t(j + 3)
		Next
		If r > 1 Then r = 1
		If g > 1 Then g = 1
		If b > 1 Then b = 1
		c = RGB(Int(255 * r + 0.5), Int(255 * g + 0.5), Int(255 * b + 0.5))
		If c <> bkHwLast(i) Then bkHw(i).Color = c : bkHwLast(i) = c : bkHwWrites = bkHwWrites + 1
	Next
	bkHwPos = last + 1
	If bkHwPos > UBound(bkHw) Then bkHwRun = False
End Sub

'  Room. VPX lights a surface with env x env scale x g + light0 x emission scale x g / (height^2 + r^2), g = day/night.
'  Congo forces g 0.22, env 0.9, light0 #303030 x 8e6 at height 5500: env term 0.197 + direct 0.022 (same env HDR as
'  ours). Light0's colour and height and the day/night override cannot be set from script, so the two scales absorb
'  them, divided by the player's g (NightDay/100): env 0.198/g, emission 2.75e5/g.
'  Colour grade: Congo's default LUT is a warm, lifted, desaturating grade (grey 136 -> 160/142/113): LUT_CongoVPW,
'  used when Color Saturation is normal. Bloom 0.3, playfield reflection 25, playfield material #b5b5b5, bulbs on the
'  ball 0.2, playfield in the ball x4.
'  GI: Congo's 51 bulbs multiply (modulate 1): they lift the art without a white haze. Pools: intensity 50, radius 240,
'  power 2, #fedd98 / #ffeeca, transmission 0.3, halo 28 (fit to Congo's playfield brightness spread, and to its light
'  through the plastics: 172.5 against Congo's 174); the upper pool amber #ffa540 / #ffde9b, transmission 0.45, never
'  below 1/4. Ten bulb cores (Congo's socket bulbs: 50, radius 65, power 3) give the hot spots; eight flash spill bulbs
'  (40, radius 300) beside the flashers.
Sub KGILook(ByVal opt)
	Dim i, g, b, dsp
	kgLook = opt
	If Not IsArray(kgLamps) Then Exit Sub
	dsp = Not DisableStaticPreRendering   ' static parts change: open the prerender window unless the options did
	If dsp Then DisableStaticPreRendering = True
	If opt = 1 Then
		g = Table1.NightDay / 100
		If g < 0.115 Then g = 0.115
		If g > 0.925 Then g = 0.925
		Table1.EnvironmentEmissionScale = 0.198 / g
		Table1.LightEmissionScale = 275000 / g
		Table1.BloomStrength = 0.3
		Table1.PlayfieldReflectionStrength = 25
		Table1.DefaultBulbIntensityScale = 0.2
		Table1.BallPlayfieldReflectionScale = 4
		MaterialColor "Playfield", RGB(181, 181, 181)
		If ColorLUT = 1 Then Table1.ColorGradeImage = "LUT_CongoVPW"
		KGISetMat "KKPlasticSheet", kmSheet, 0.25, 1, RGB(240, 240, 240), RGB(100, 100, 100)   ' Congo's plastics
		KGISetMat "KKToy", kmToy, 0, kmToy(2), kmToy(7), RGB(48, 48, 48)                       ' Congo's toys: glossy #303030
	Else
		Table1.LightEmissionScale = kgRoom(0) : Table1.EnvironmentEmissionScale = kgRoom(1) : Table1.BloomStrength = kgRoom(2)
		Table1.PlayfieldReflectionStrength = kgRoom(3) : Table1.DefaultBulbIntensityScale = kgRoom(4)
		Table1.BallPlayfieldReflectionScale = kgRoom(5)
		MaterialColor "Playfield", RGB(255, 255, 255)
		KGISetMat "KKPlasticSheet", kmSheet, kmSheet(0), kmSheet(2), kmSheet(7), kmSheet(8)
		KGISetMat "KKToy", kmToy, kmToy(0), kmToy(2), kmToy(7), kmToy(8)
	End If
	On Error Resume Next
	For Each b In GetBalls : b.BulbIntensityScale = Table1.DefaultBulbIntensityScale : Next
	On Error GoTo 0
	For i = 0 To KGN
		If i > 10 Then
			kgLamps(i).Visible = (opt = 1)
		ElseIf opt = 1 Then
			kgLamps(i).Intensity = 50 : kgLamps(i).Falloff = 240 : kgLamps(i).FalloffPower = 2
			kgLamps(i).BulbModulateVsAdd = 1 : kgLamps(i).BulbHaloHeight = 28
			If i = 10 Then kgLamps(i).TransmissionScale = 0.45 Else kgLamps(i).TransmissionScale = 0.3
		Else
			kgLamps(i).Intensity = kgBase(i, 0) : kgLamps(i).Falloff = kgBase(i, 1) : kgLamps(i).FalloffPower = kgBase(i, 2)
			kgLamps(i).BulbModulateVsAdd = kgBase(i, 3) : kgLamps(i).TransmissionScale = kgBase(i, 4)
			kgLamps(i).BulbHaloHeight = kgBase(i, 5)
		End If
		kgFull(i) = kgLamps(i).Intensity * kgLamps(i).IntensityScale
	Next
	For i = 0 To KFN
		kfLamps(i).Visible = (opt = 1)
		If opt <> 1 Then kfLamps(i).State = 0 : kfLevel(i) = 0
	Next
	For i = 0 To 2 : kgRom(i) = -1 : Next   ' re-level every pool on the next lamp update
	KGIColour kgColour
	If dsp Then DisableStaticPreRendering = False
End Sub
'' Colour (Wizard School's coloured GI): 0 Stern white LED, 1 warm bulbs, 2 island (amber torches low, dusk violet top).
' Under the Congo look the pools take Congo's bulb colours instead.
Sub KGIColour(ByVal opt)
	Dim i, ink, inner
	kgColour = opt
	If Not IsArray(kgLamps) Then Exit Sub
	For i = 0 To 10
		If kgLook = 1 Then
			If i = 10 Then
				ink = RGB(255, 165, 64) : inner = RGB(255, 222, 155)
			Else
				ink = RGB(254, 221, 152) : inner = RGB(255, 238, 202)
			End If
		Else
			Select Case opt
				Case 1: ink = RGB(255, 188, 124)
				Case 2
					If kgStr(i) = 0 Then
						ink = RGB(255, 150, 70)
					ElseIf kgStr(i) = 1 Then
						ink = RGB(255, 196, 140)
					Else
						ink = RGB(200, 160, 255)
					End If
				Case Else: ink = RGB(255, 246, 232)
			End Select
			inner = ink
		End If
		kgLamps(i).Color = ink : kgLamps(i).ColorFull = inner
	Next
	BkColour
End Sub
' ==== KK expression lights: Stranger Things 1 VPW's cabinet rail LEDs (D:\StrangerThings-VPW\tools\cabinet_rails.vbs),
' themselves the TWD Remastered mod's expression lighting. 24 strips a side under the cabinet rails' inner lip run a
' chase in the colour of a ROM RGB shot arrow: left rail the Left Orbit (88/89/90), right rail the Center Lane
' (115/116/117), the rightmost arrow. F12 "Expression Lights" Off/On and "Expression Light Brightness".
Const cabRailN = 24
Const cabRailTail = 5
Dim cabRailParts, cabRailActive(1), cabRailStart(1), cabRailInk(1), cabRailNext, cabRailOff(1)
Dim cabRailLastAlpha(127), cabRailLastInk(127)
Dim kxOn : kxOn = 0
Dim kxBright : kxBright = 1
Sub SetCabRail(side, ink)
	If side > 1 Then Exit Sub
	If Not IsArray(cabRailParts) Then cabRailParts = Array(CabRailL00,CabRailL01,CabRailL02,CabRailL03,CabRailL04,CabRailL05,CabRailL06,CabRailL07, _
		CabRailL08,CabRailL09,CabRailL10,CabRailL11,CabRailL12,CabRailL13,CabRailL14,CabRailL15, _
		CabRailL16,CabRailL17,CabRailL18,CabRailL19,CabRailL20,CabRailL21,CabRailL22,CabRailL23, _
		CabRailR00,CabRailR01,CabRailR02,CabRailR03,CabRailR04,CabRailR05,CabRailR06,CabRailR07, _
		CabRailR08,CabRailR09,CabRailR10,CabRailR11,CabRailR12,CabRailR13,CabRailR14,CabRailR15, _
		CabRailR16,CabRailR17,CabRailR18,CabRailR19,CabRailR20,CabRailR21,CabRailR22,CabRailR23)
	If ink = 0 Then
		If Not cabRailActive(side) Then Exit Sub
		cabRailActive(side) = False
		Dim i
		For i = cabRailN*side To cabRailN*side+cabRailN-1
			If cabRailLastAlpha(i)>0 Then CabLedBase i
			cabRailLastAlpha(i)=0
		Next
	Else
		If Not cabRailActive(side) Then cabRailStart(side)=GameTime
		cabRailActive(side)=True
		If ink>1 Then cabRailInk(side)=ink
		If cabRailInk(side)=0 Then cabRailInk(side)=RGB(255,220,175)
	End If
End Sub
Sub AnimateCabRails()
	If Not (cabRailActive(0) Or cabRailActive(1)) Then Exit Sub
	If GameTime<cabRailNext Then Exit Sub
	cabRailNext=GameTime+16
	Dim side, period, head, j, idx, lag, strength, alpha
	For side=0 To 1
		If cabRailActive(side) Then
			If side=0 Then period=875 Else period=625
			head=cabRailN*((GameTime-cabRailStart(side)) Mod period)/period
			For j=0 To cabRailN-1
				lag=head-j
				If lag < -1 Then lag=lag+cabRailN
				If lag > cabRailN-1 Then lag=lag-cabRailN
				strength=0
				If lag>=-1 And lag<0 Then strength=1+lag
				If lag>=0 And lag<cabRailTail Then strength=(1-lag/cabRailTail)^2
				alpha=CInt(100*strength*kxBright)
				idx=side*cabRailN+j
				If alpha>0 Then
					If cabRailLastInk(idx)<>cabRailInk(side) Then cabRailParts(idx).Color=cabRailInk(side): cabRailLastInk(idx)=cabRailInk(side)
					If alpha<>cabRailLastAlpha(idx) Then cabRailParts(idx).Opacity=alpha
					If cabRailLastAlpha(idx)=0 Then cabRailParts(idx).Visible=True
				ElseIf cabRailLastAlpha(idx)>0 Then
					CabLedBase idx
				End If
				cabRailLastAlpha(idx)=alpha
			Next
		End If
	Next
End Sub
' The arrow's colour from its three lamps, scaled so its brightest channel is full (Stranger Things' PadChaseLamp);
' a rail stays lit 0.7 s after its arrow goes dark, as there.
Sub KXUpdate()
	Dim side, n, l0, l1, l2, top
	If kxOn = 0 Then Exit Sub
	For side = 0 To 1
		If side = 0 Then n = 88 Else n = 115
		l0 = CLng(PadLevel(n)) : l1 = CLng(PadLevel(n + 1)) : l2 = CLng(PadLevel(n + 2))
		top = l0 : If l1 > top Then top = l1
		If l2 > top Then top = l2
		If top > 0 Then
			SetCabRail side, RGB(l0 * 255 \ top, l1 * 255 \ top, l2 * 255 \ top) : cabRailOff(side) = GameTime + 700
		ElseIf GameTime > cabRailOff(side) Then
			SetCabRail side, 0
		End If
	Next
End Sub
Sub KXOption(ByVal onoff, ByVal bright)
	kxOn = onoff : kxBright = bright
	If kxOn = 0 Then SetCabRail 0, 0 : SetCabRail 1, 0
	CabLedAll
End Sub

' ==== KK gong light: cinematic, on the GI script (tools\gong_cine.py has the science and the numbers) ====
' Two fill layers follow the gong LEDs (144 / 145) from their side; five glint layers carry a bronze highlight
' across the face with the swing. Colours are blackbody light x bronze reflectance (+ Fresnel), per look.
Const KGGN = 5
Dim kgGlints, kgFills, kgGLv(1), kgGStrikeT, kgGStrikeE, kgGOpt, kgGLast(14), kgGTime
kgGOpt = 0.55 : kgGStrikeT = -100000 : kgGStrikeE = 0
Dim kgGFillKK : kgGFillKK = 10867711
Dim kgGFillCG : kgGFillCG = Array(34047, 2987519, 3775487, 4301055, 4695039, 5089023, 5351935, 5680127, 5877247, 6139903, 6337023)
Dim kgGGlintKK : kgGGlintKK = Array(7583231, 7583231, 7583231, 7583231, 7583231)
Dim kgGGlintCG : kgGGlintCG = Array(29183, 29183, 29183, 29183, 29183, 1933311, 1933311, 1933311, 1933311, 1933311, _
	2459135, 2459135, 2459135, 2459135, 2459135, 2853119, 2853119, 2853119, 2853119, 2853119, _
	3116287, 3116287, 3116287, 3116287, 3116287, 3378943, 3378943, 3378943, 3378943, 3378943, _
	3641599, 3641599, 3641599, 3641599, 3641599, 3838719, 3838719, 3838719, 3838719, 3838719, _
	3970303, 3970303, 3970303, 3970303, 3970303, 4167423, 4167423, 4167423, 4167423, 4167423, _
	4298751, 4298751, 4298751, 4298751, 4298751)
' CIE lightness (0-1) to relative light: envelopes are shaped for the eye
Function KGGLin(ByVal l)
	If l <= 0 Then KGGLin = 0 : Exit Function
	KGGLin = ((l * 100 + 16) / 116) ^ 3
End Function
Sub KGIGongStrike(ByVal e)
	If e > 1 Then e = 1
	kgGStrikeT = GameTime : kgGStrikeE = e
	CKContact "gong", 67 : CKCue "gong", e
End Sub
Sub KGIGongOpt(ByVal opt)
	Select Case opt
		Case 0: kgGOpt = 0
		Case 2: kgGOpt = 1
		Case Else: kgGOpt = 0.55
	End Select
End Sub
Sub KGGSet(ByVal i, o, ByVal op, ByVal ink)
	op = Int(op + 0.5)
	If prStage>0 Then op=Int(op*(.27+.73*prDirect)+.5)
    If op <> kgGLast(i) Then o.Opacity = op : kgGLast(i) = op
	If ink <> kgGLast(i + KGGN + 2) Then o.Color = ink : kgGLast(i + KGGN + 2) = ink
End Sub
' Every frame, from GongUpdate (fl = the gong flash 0-1).
Sub KGIGong(ByVal fl)
	Dim dt, k, s, t, tau, face, strike, breath, lvl, li, fi, p, w, m, glint, heat, a
	If Not IsArray(kgGlints) Then
		kgFills = Array(GongFillL, GongFillR)
		kgGlints = Array(GongGlint0, GongGlint1, GongGlint2, GongGlint3, GongGlint4)
		For k = 0 To UBound(kgGLast) : kgGLast(k) = -1 : Next
		kgGTime = GameTime
	End If
	dt = GameTime - kgGTime : kgGTime = GameTime
	If dt < 0 Or dt > 100 Then dt = 16
	' the LEDs: an LED answers at once; a bulb (Congo look) heats in 70 ms and cools in 120 ms
	For s = 0 To 1
		t = CLng(PadLevel(144 + s)) / 255
		If kgLook = 1 Then
			If t > kgGLv(s) Then tau = 70 Else tau = 120
		Else
			tau = 15
		End If
		kgGLv(s) = kgGLv(s) + (t - kgGLv(s)) * (1 - Exp(-dt / tau))
	Next
	' the face turned away from the lights as it swings: light falls off, gone by 25 degrees
	a = Abs(GongAng)
	face = 1 - (a / 25) ^ 2 : If face < 0 Then face = 0
	' strike: 60 ms smoothstep swell, then a ring (tau 450 ms) at the gong's swing rate, shaped in L*
	t = GameTime - kgGStrikeT : strike = 0
	If t >= 0 And t < 2500 Then
		If t < 60 Then
			w = t / 60 : strike = kgGStrikeE * w * w * (3 - 2 * w)
		Else
			strike = kgGStrikeE * Exp(-(t - 60) / 450) * (0.7 + 0.3 * Cos(6.2832 * 1.6 * (t - 60) / 1000))
		End If
		strike = KGGLin(strike)
	End If
	' anticipation: BANG GONG lit -> a slow eased breath
	breath = 0
	If CLng(PadLevel(123)) > 64 Then
		w = (GameTime Mod 1400) / 1400 : w = 0.5 - 0.5 * Cos(6.2832 * w)
		breath = KGGLin(0.35 * w * w * (3 - 2 * w))
	End If
	lvl = (kgGLv(0) + kgGLv(1)) / 2
	li = Int(lvl * 10 + 0.5) : If li > 10 Then li = 10
	fi = Int(a / 6 + 0.5) : If fi > 4 Then fi = 4
	heat = Int((lvl + 0.35 * strike) * 10 + 0.5) : If heat > 10 Then heat = 10
    If ktTemple Then
        MtFaceLight fl,strike,breath,heat
        Exit Sub
    End If
	For s = 0 To 1
		w = kgGOpt * face * (kgGLv(s) * (1 + 0.6 * breath) + 0.35 * strike)
		If kgLook = 1 Then
			KGGSet s, kgFills(s), 40 * w, kgGFillCG(heat)
		Else
			KGGSet s, kgFills(s), 55 * w, kgGFillKK
		End If
	Next
	' the glint: where the highlight sits follows the swing; how bright, the light, the motion, a strike, the flash
	p = GongAng / 12 : If p > 1 Then p = 1
	If p < -1 Then p = -1
	p = (p + 1) / 2 * (KGGN - 1)
	m = Abs(GongVel) / 80 : If m > 1 Then m = 1
	glint = kgGOpt * face * (lvl * (0.12 + 0.88 * m) + 0.6 * strike + 0.4 * fl)
	For k = 0 To KGGN - 1
		w = (k - p) / 0.55 : w = Exp(-w * w)   ' (not Exp(-x ^ 2): VBScript negates before the power)
		If kgLook = 1 Then
			KGGSet k + 2, kgGlints(k), 50 * glint * w, kgGGlintCG(heat * 5 + fi)
		Else
			KGGSet k + 2, kgGlints(k), 70 * glint * w, kgGGlintKK(fi)
		End If
	Next
End Sub

Sub PadShow(i)
	On Error Resume Next
	Dim o, c, n, r, g, b, top
	c = PadGroups(i)(0)
	top = 0
	For Each n In c
		If CLng(PadLevel(n)) > top Then top = CLng(PadLevel(n))
	Next
	For Each o In PadGroups(i)(1)
		If PadGroups(i)(2) And top > 0 Then
			r = CLng(PadLevel(c(0))) : g = CLng(PadLevel(c(1))) : b = CLng(PadLevel(c(2)))
			o.ColorFull = RGB(r * 255 \ top, g * 255 \ top, b * 255 \ top)
            If ilReady Then ilMasks(i).Color=o.ColorFull
			o.Color = RGB(r * 18 \ top, g * 18 \ top, b * 18 \ top)
		End If
		o.State = top / 255
	Next
End Sub

' Kong Bronze / Pro 1.01.0. Gate003 senses contact. The hinged bronze disc owns its motion.
' VPMU drives the main and release coils independently of the VUK.
Const GongYaw = 13.4930
Const GongOpenMax = 75
Dim GongLatched : GongLatched=False
Const GbRad = 0.0174532925199433
Const GbLip = 85.42
' Torque / inertia for a disc pivoted 45.71 above its centre, radius 39.71.
' 17629.85 VP units/s^2 * 45.71 / (45.71^2 + 39.71^2/4) ~= 324.4 /s^2.
Dim GbGravity : GbGravity = 314.536
Const GbDrag = 5.1
Dim GongAng, GongVel, gbTime, gbLastId, gbLastHit
GongAng = 0 : GongVel = 0 : gbTime = -1 : gbLastId = -1 : gbLastHit = -1000
GongBlock.IsDropped = True

' Temple. Mass is calibrated in VPX ball masses. Inertia per mass and the contact
' samples come from the fitted dish mesh, local to the actual hinge.
Const MtMass = 2.10
Const MtInertia = 2614.031414
Const MtStop = 66
Dim mtRim, mtPeak, mtStopLoad, mtStrike, mtSpeed, mtReturn
mtStrike=0 : mtStopLoad=0 : mtSpeed=0 : mtReturn=0
mtRim=Array(-17.745,-10.38,-80.545,-17.318,-10.359,-80.828,-16.997,-10.493,-80.812,-16.95,-10.384,-80.998,-17.113,-10.461,-80.831,-17.331,-10.463,-80.672,-16.475,-10.429,-81.169,-16.011,-10.551,-81.19,-16.495,-10.503,-81.07,-14.388,-10.631,-81.801,-14.224,-10.566,-81.963,-14.05,-10.675,-81.869,-13.277,-10.687,-82.21,-12.904,-10.742,-82.26,-12.892,-10.66,-82.4,-19.169,-3.752,-80.497,-18.668,-3.307,-80.516,-18.799,-3.28,-80.421,-18.072,-3.36,-80.826,-18.331,-3.229,-80.492,-17.931,-3.323,-80.824,-15.005,-6.541,-82.174,-13.877,-7.625,-82.479,-12.417,-8.535,-82.884,-16.34,-5.475,-81.718,-15.437,-3.52,-81.908,-15.007,-3.536,-82.048,-17.511,-4.214,-81.269,-16.932,-3.446,-81.35,-16.784,-3.407,-81.34, _
    -17.283,-3.342,-81.065,-17.562,-3.356,-81.002,-16.412,-3.435,-81.501,-15.989,-3.514,-81.742,-16.058,-3.415,-81.548,-13.937,-3.565,-82.374,-13.964,-3.623,-82.476,-14.241,-3.502,-82.141,-13.335,-3.638,-82.662,-12.428,-3.588,-82.703,-12.878,-3.709,-82.877,-23.682,-9.643,-77.178,-24.458,-9.56,-76.637,-24.804,-9.478,-76.43,-25.001,-9.48,-76.252,-25.75,-9.373,-75.696,-25.545,-9.375,-75.881,-26.086,-9.198,-75.519,-26.384,-9.19,-75.243,-27.382,-8.832,-74.464,-23.717,-7.945,-77.482,-25.122,-4.691,-76.821,-27.578,-8.148,-74.461,-22.893,-9.733,-77.682,-22.556,-9.826,-77.811,-22.821,-9.46,-77.845,-21.694,-9.916,-78.312,-21.308,-9.659,-78.729,-21.995,-9.834,-78.206,-19.859,-10.103,-79.423, _
    -19.52,-10.199,-79.531,-18.693,-10.288,-80.037,-18.385,-10.232,-80.295,-19.56,-9.952,-79.719,-23.299,-9.732,-77.377,-21.747,-3.157,-79.022,-20.768,-3.546,-79.646,-21.244,-3.14,-79.215,-21.467,-3.145,-79.136,-21.403,-3.064,-79.045,-21.109,-3.192,-79.329,-22.643,-3.09,-78.479,-22.477,-3.031,-78.512,-21.969,-3.156,-78.907,-22.158,-3.052,-78.704,-21.837,-3.044,-78.844,-19.279,-3.204,-80.079,-19.332,-3.291,-80.206,-19.105,-3.33,-80.362,-23.695,-2.886,-77.67,-26.421,-2.709,-75.87,-26.846,-2.627,-75.521,-26.405,-2.622,-75.828,-27.731,-2.526,-74.795,-27.276,-2.548,-75.154,-27.174,-2.656,-75.283,-28.019,-2.712,-74.604,-25.96,-2.748,-76.205,-25.527,-2.659,-76.387, _
    -24.474,-2.93,-77.253,-24.312,-2.831,-77.262,-24.629,-2.818,-77.07,-26.069,-2.633,-76.054,13.228,-3.923,-83.357,13.459,-4.062,-83.472,-28.267,-2.52,-74.363,-23.324,-2.979,-77.987,-23.139,-2.929,-78.025,20.476,-10.457,-80.277,-5.475,-3.671,-83.521,16.954,-3.706,-82.024,23.447,-3.264,-79.048,-4.522,-4.129,-84.735,18.742,-3.604,-81.351,9.423,-11.01,-83.99,20.785,-10.249,-80.294,10.747,-4.11,-84.067,18.078,-10.607,-81.314,1.456,-10.948,-85.1,-2.25,-3.946,-84.386,1.559,-3.74,-83.934,-3.141,-4.585,-85.112,-1.393,-10.81,-84.937,5.019,-4.247,-85.016,5.557,-11.009,-84.705,11.35,-3.604,-82.801,-7.534,-3.85,-83.987,2.487,-11.246,-84.866, _
    2.865,-11.249,-84.764,28.791,-2.76,-75.298,28.923,-2.871,-75.238,29.318,-9.158,-74.57,1.68,-4.138,-85.004,1.954,-4.22,-85.153,-3.597,-4.106,-84.751,9.464,-3.695,-83.226,6.373,-4.239,-84.884,19.782,-3.514,-80.854,27.38,-2.845,-76.36,12.858,-3.723,-82.93,-6.081,-11.036,-84.066,3.548,-11.166,-84.855,26.404,-2.967,-77.095,7.13,-3.73,-83.529,19.252,-10.508,-80.851,-0.084,-10.918,-85.02,-6.195,-10.945,-84.157,15.766,-3.837,-82.579,15.571,-3.758,-82.488,15.697,-3.67,-82.244,0.249,-4.144,-84.968,23.207,-3.205,-79.082,9.453,-10.605,-84.24,23.852,-3.237,-78.807,7.98,-10.62,-84.502,2.496,-11.172,-84.98,7.581,-10.966,-84.431, _
    20.306,-10.345,-80.491,-1.438,-11.215,-84.614,-1.523,-11.145,-84.767,-9.834,-9.925,-83.524,-10.79,-9.14,-83.342,-9.392,-10.933,-83.264,-8.945,-10.844,-83.54,-8.884,-10.941,-83.447,-8.079,-10.074,-83.932,-7.739,-11.029,-83.618,-7.202,-11.03,-83.798,-7.286,-10.956,-83.896,-11.014,-10.837,-82.843,-11.564,-10.691,-82.839,-11.507,-10.793,-82.735,-10.39,-10.844,-83.081,-10.155,-10.817,-83.2,28.083,-2.783,-75.823,-6.586,-11.058,-83.85,-6.516,-10.501,-84.232,-5.473,-10.553,-84.425,-4.406,-11.05,-84.422,-4.317,-10.684,-84.599,-4.087,-11.126,-84.36,5.351,-4.598,-85.166,-2.967,-10.806,-84.766,-3.198,-11.06,-84.624,-3.811,-11.131,-84.421,-2.895,-11.174,-84.464, _
    -2.451,-11.178,-84.552,-11.68,-3.831,-83.291,-11.601,-3.733,-83.187,-10.462,-3.992,-83.676,-10.249,-3.876,-83.654,-9.736,-3.842,-83.724,-10.516,-3.717,-83.328,-10.116,-3.748,-83.472,-8.962,-4.055,-84.057,-8.866,-3.871,-83.908,-9.243,-3.916,-83.916,-9.409,-3.65,-83.307,-9.004,-3.761,-83.663,-7.786,-3.687,-83.524,-7.384,-4.018,-84.315,-7.398,-4.222,-84.425,-6.912,-3.979,-84.32,-6.753,-4.015,-84.395,-11.976,-3.648,-82.936,-11.204,-3.615,-82.968,2.145,-4.568,-85.38,-6.063,-4.337,-84.695,-4.943,-4.428,-84.865,-5.165,-4.041,-84.546,-5.466,-3.881,-84.143,-4.362,-3.928,-84.31,-4.044,-3.671,-83.532,-2.044,-4.523,-85.197,-3.914,-4.024,-84.565, _
    -2.913,-4.214,-84.953,-1.956,-4.167,-84.922,-1.723,-4.219,-85.018,-1.84,-3.713,-83.676,-0.924,-11.216,-84.689,-0.635,-11.14,-84.86,0.861,-11.24,-84.851,0.878,-11.259,-84.768,1.436,-11.201,-84.959,1.815,-11.167,-85.006,1.997,-11.244,-84.902,1.736,-11.264,-84.839,1.795,-10.973,-85.102,2.539,-10.873,-85.103,3.43,-10.902,-85.019,3.983,-11.164,-84.766,4.232,-11.165,-84.691,5.214,-10.788,-84.851,5.904,-11.08,-84.532,6.681,-10.683,-84.69,7.301,-11.058,-84.29,8.27,-11.028,-84.231,8.586,-10.948,-84.274,8.681,-11.053,-84.035,10.029,-10.935,-83.973,9.981,-11.006,-83.826,-0.698,-4.591,-85.306,0.625,-4.672,-85.381,0.344,-4.222,-85.122, _
    0.448,-3.931,-84.464,1.7,-3.921,-84.474,0.842,-3.736,-83.884,2.819,-4.661,-85.382,3.609,-4.622,-85.333,3.397,-4.233,-85.117,3.56,-3.978,-84.505,3.548,-3.71,-83.692,6.795,-4.509,-84.979,5.269,-4.181,-84.892,5.599,-3.934,-84.261,6.828,-4.115,-84.635,5.711,-3.765,-83.735,7.126,-4.009,-84.35,8.123,-4.478,-84.765,7.717,-4.238,-84.713,8.341,-4.161,-84.517,9.353,-4.38,-84.504,9.07,-3.997,-84.072,9.395,-4.169,-84.351,10.652,-10.938,-83.785,10.767,-10.863,-83.84,10.271,-10.533,-84.077,11.385,-10.175,-83.844,11.54,-10.931,-83.467,12.409,-10.824,-83.386,12.396,-10.874,-83.316,12.657,-10.134,-83.496,13.446,-10.854,-82.941, _
    13.639,-10.773,-83.016,13.78,-10.806,-82.922,14.489,-10.827,-82.55,14.571,-10.701,-82.736,15.123,-10.774,-82.412,14.256,-9.297,-83.055,16.08,-10.623,-82.208,15.999,-10.723,-82.126,16.44,-10.695,-81.957,17.74,-10.637,-81.423,17.679,-10.493,-81.624,18.741,-10.436,-81.179,18.976,-10.565,-80.893,15.81,-8.174,-82.6,10.3,-4.038,-84.028,10.941,-4.284,-84.158,10.976,-3.871,-83.567,12.734,-4.185,-83.721,12.51,-4.107,-83.727,12.289,-3.943,-83.556,12.553,-3.914,-83.456,13.694,-3.879,-83.175,14.2,-3.843,-82.99,14.81,-3.885,-82.918,14.509,-3.631,-82.382,15.283,-3.812,-82.67,16.931,-7.202,-82.253,18.385,-5.877,-81.746,17.475,-3.688,-81.862, _
    17.666,-3.706,-81.833,17.97,-3.592,-81.538,18.342,-3.605,-81.471,19.694,-4.509,-81.208,19.104,-3.628,-81.265,19.251,-3.593,-81.168,19.309,-3.518,-81.016,20.87,-3.967,-80.626,20.239,-3.558,-80.748,20.514,-3.374,-80.335,20.653,-3.465,-80.467,25.054,-9.868,-77.652,20.702,-10.449,-80.146,21.078,-10.379,-80.017,21.977,-10.281,-79.513,22.076,-10.117,-79.611,22.321,-10.204,-79.384,22.949,-10.109,-79.047,23.04,-9.894,-79.104,23.043,-10.127,-78.947,24.067,-10.005,-78.299,24.128,-9.619,-78.472,24.226,-9.945,-78.257,25.489,-9.768,-77.411,26.276,-9.598,-76.902,26.246,-9.692,-76.842,25.707,-8.884,-77.478,27.252,-9.531,-76.126,27.579,-9.406,-75.948, _
    28.189,-9.33,-75.463,28.686,-9.106,-75.149,29.787,-8.817,-74.303,29.976,-9.002,-74.078,21.46,-3.439,-80.126,21.585,-3.358,-79.959,21.972,-3.351,-79.802,22.011,-3.274,-79.651,22.599,-3.609,-79.668,22.689,-3.364,-79.517,22.609,-3.257,-79.412,23.643,-3.178,-78.845,27.048,-5.232,-76.713,29.61,-3.325,-74.693,24.391,-3.186,-78.457,23.903,-3.174,-78.712,24.729,-3.108,-78.197,25.474,-3.083,-77.755,25.236,-3.013,-77.815,25.507,-3.008,-77.67,26.16,-2.923,-77.197,26.41,-2.917,-77.051,26.653,-2.901,-76.888,27.066,-2.908,-76.623,27.138,-2.855,-76.53,28.254,-2.85,-75.745,28.893,-2.707,-75.19,29.404,-2.674,-74.778,29.715,-2.765,-74.552)
Function MtImpact(ByVal ball, ByVal normal)
    Dim u,vt,dir,c,s,z0,j,x,y,z,r2,dy,dist,best,nx,ny,nz,arm,rel,omega,dw,energy
    MtImpact=0
    If normal=0 Then Exit Function
    dir=Sgn(normal)
    u=.972398*(ball.X-721.46045)+.23333*(ball.Y-666.4403)
    vt=.972398*ball.VelX+.23333*ball.VelY
    z0=ball.Z-117.98
    c=Cos(GongAng*GbRad) : s=Sin(GongAng*GbRad)
    best=-1000
    ' First touch of a 25-unit sphere along the signed approach to the lip.
    For j=0 To UBound(mtRim) Step 3
        x=mtRim(j)-u
        If Abs(x)<25 Then
            z=mtRim(j+2)*c-mtRim(j+1)*s
            r2=625-x*x-(z-z0)*(z-z0)
            If r2>0 Then
                dy=Sqr(r2) : y=mtRim(j+1)*c+mtRim(j+2)*s
                dist=dir*y+dy
                If dist>best Then
                    best=dist : nx=x/25 : ny=dir*dy/25 : nz=(z-z0)/25
                    arm=-z*ny-y*nz
                End If
            End If
        End If
    Next
    If best=-1000 Then Exit Function
    omega=GongVel*GbRad
    rel=(vt*nx+normal*ny+ball.VelZ*nz)*100-arm*omega
    If rel<=0 Then Exit Function
    ' VPX handles ball response at Gate003. Only solve the visual hinge here.
    dw=1.20*rel*arm/(MtMass*MtInertia/ball.Mass+arm*arm)
    GongVel=GongVel+dw/GbRad
    energy=(dw/33)^2
    MtImpact=energy/(.50+energy)
End Function
Sub MtAdvance(ByVal elapsed)
    Dim j,x,load,acc
    mtStopLoad=0
    For j=1 To elapsed
        acc=-GbGravity*Sin(GongAng*GbRad)/GbRad-GbDrag*GongVel
        If GongAng>MtStop Then
            x=(GongAng-MtStop)/(GongOpenMax-MtStop)
            ' Progressive non-tensile bumper. No suction on unloading.
            load=(GongAng-MtStop)*12700*(1+1.65*x*x)+178*x*GongVel
            If load>0 Then acc=acc-load
            If x>mtStopLoad Then mtStopLoad=x
        End If
        GongVel=GongVel+.001*acc
        GongAng=GongAng+.001*GongVel
        If GongAng>GongOpenMax Then
            GongAng=GongOpenMax : GongVel=-.17*Abs(GongVel)
        ElseIf GongAng< -8 Then
            GongAng=-8 : GongVel=.31*Abs(GongVel)
        End If
        ' MT_SAMPLE
    Next
    If Abs(GongAng)<.065 And Abs(GongVel)<1.3 Then GongAng=0 : GongVel=0 : mtStopLoad=0
End Sub
Sub MtClear(ByVal hi)
    Dim v2
    ' The geometric lift has already used some of the pendulum's kinetic energy.
    v2=(GongVel*GbRad)^2 + 2*GbGravity*(Cos(hi*GbRad)-Cos(GongAng*GbRad))
    If v2<=0 Or GongVel<=0 Then
        GongVel=0
    Else
        GongVel=Sqr(v2)/GbRad
    End If
End Sub
Sub GbAdvance(ByVal nowMs)
    Dim elapsed, steps, h, i
    elapsed = nowMs - gbTime
    If gbTime < 0 Or elapsed < 0 Then gbTime = nowMs : Exit Sub
    If elapsed = 0 Then Exit Sub
    gbTime = nowMs
    If GongAng = 0 And GongVel = 0 Then Exit Sub
    If elapsed > 300 Then elapsed = 300
    If ktTemple Then MtAdvance elapsed : Exit Sub
    steps = (elapsed + 3) \ 4
    h = elapsed / (1000 * steps)
    For i = 1 To steps
        GongVel = GongVel - h * (GbGravity * Sin(GongAng * GbRad) / GbRad + GbDrag * GongVel)
        GongAng = GongAng + GongVel * h
        If GongAng > GongOpenMax Then
            GongAng = GongOpenMax : GongVel = -0.17 * Abs(GongVel)
        ElseIf GongAng < -8 Then
            GongAng = -8 : GongVel = 0.31 * Abs(GongVel)
        End If
    Next
    If Abs(GongAng) < 0.065 And Abs(GongVel) < 1.3 Then GongAng = 0 : GongVel = 0
End Sub

Dim gbApproachSign
gbApproachSign=0
Sub GongGateHit
    If GongLatched Then Exit Sub
    Dim t, normal, offset, coupling, relative, hitStrength
    t = GameTime
    ' A single traverse can hit the second side of Gate003 later than the time debounce.
    Dim side
    normal = 0.23333 * ActiveBall.VelX - 0.97240 * ActiveBall.VelY
    side = -0.23333*(ActiveBall.X-719.28406) + 0.97240*(ActiveBall.Y-674.6497)
    If ActiveBall.ID = gbLastId Then
        If t-gbLastHit < 100 Then Exit Sub
        If t-gbLastHit < 550 And gbApproachSign*normal > 0 And normal*side < 0 Then Exit Sub
    End If
    gbApproachSign = Sgn(normal) : gbLastId = ActiveBall.ID : gbLastHit = t
    GbAdvance t
    If ktTemple Then
        offset=Abs(.972398*(ActiveBall.X-721.46045)+.23333*(ActiveBall.Y-666.4403))
        hitStrength=MtImpact(ActiveBall,normal)
        mtStrike=hitStrength
    Else
    offset = Abs(0.97240 * (ActiveBall.X - 721.46) + 0.23333 * (ActiveBall.Y - 666.44))
    If offset > 48 Then offset = 48
    coupling = 0.91 - 0.26 * (offset / 48) ^ 2
    relative = normal * 100 / GbLip / GbRad - GongVel
    If normal > 0 And relative > 0 Then GongVel = GongVel + coupling * relative
    If normal < 0 And relative < 0 Then GongVel = GongVel + 0.28 * coupling * relative
    If GongVel > 1570 Then GongVel = 1570
    If GongVel < -470 Then GongVel = -470
    hitStrength = Abs(relative) * coupling / 1390
    If hitStrength > 1 Then hitStrength = 1
    End If
    vpmTimer.PulseSw 67
    KGIGongStrike hitStrength
    PlaySoundAt "Metal_Touch_" & (Int(Rnd * 13) + 1), Gate003

End Sub

Function GongAtan2(y, x)
	If x > 0 Then
		GongAtan2 = Atn(y / x)
	ElseIf x < 0 Then
		If y >= 0 Then
			GongAtan2 = Atn(y / x) + 3.14159265358979
		Else
			GongAtan2 = Atn(y / x) - 3.14159265358979
		End If
	ElseIf y > 0 Then
		GongAtan2 = 1.5707963267949
	ElseIf y < 0 Then
		GongAtan2 = -1.5707963267949
	Else
		GongAtan2 = 0
	End If
End Function
Function GbOverlap(u,v,z,a)
    Dim sn,cs,er,en
    sn=Sin(a*GbRad) : cs=Cos(a*GbRad)
    If ktTemple Then
        sn=Sin(a*GbRad+.174533) : cs=Cos(a*GbRad+.174533)
        er=Sqr(u*u+(47.2+v*sn+(z-117.98)*cs)^2)-40.9
        en=Abs(v*cs+(117.98-z)*sn-7.59)-4.9
    Else
        er=Sqr(u*u+(45.7085+v*sn+(z-117.98)*cs)^2)-39.7085
        en=Abs(v*cs+(117.98-z)*sn)-1.2
    End If
    If er<0 Then er=0
    If en<0 Then en=0
    GbOverlap=(er*er+en*en < 25.15*25.15)
End Function

Sub GbClearRim()
    Dim b,dx,dy,v,u,z,lo,hi,mid,k
    If GameTime-gbLastHit>550 Then Exit Sub
    For Each b In gBOT
        dx=b.X-721.46045 : dy=b.Y-666.4403
        If Abs(dx)<90 And dy > -125 And dy<48 And b.Z<52 Then
            v=-.23333*dx+.972398*dy : u=.972398*dx+.23333*dy : z=b.Z
            If Abs(u)<65 And v<34 And v> -110 Then
                lo=GongAng
                If ktTemple And v < -38 And v > -74 And GongVel<=0 Then
                    ' Keep the rim on the upper side of the sphere through a rollback.
                    ' The captured ball is beyond this interval at local Y=-79.7.
                    If v < -60 Then v=-60
                    If lo<30 Then
                        If GbOverlap(u,v,z,30) Then lo=30
                    End If
                End If
                If GbOverlap(u,v,z,lo) Then
                    hi=GongOpenMax
                    For k=1 To 10
                        mid=(lo+hi)*.5
                        If GbOverlap(u,v,z,mid) Then lo=mid Else hi=mid
                    Next
                    If ktTemple Then MtClear hi
                    GongAng=hi
                    If GongVel<0 Then GongVel=0
                End If
            End If
        End If
    Next
End Sub

Sub GongUpdate         ' FrameTimer: swing the gong, light it
	On Error Resume Next
    Dim s, ps, d
    GbAdvance GameTime
    If GongLatched Then
        If GongAng>3 Then GongAng=3 : GongVel=-.22*Abs(GongVel)
        If GongAng< -2 Then GongAng=-2 : GongVel=.22*Abs(GongVel)
    Else
        GbClearRim
    End If
    If ktTemple Then
        mtSpeed=Abs(GongVel)/(Abs(GongVel)+780)
        mtReturn=0
        If GongVel<0 Then mtReturn=mtSpeed
    End If

	' swing about the hinge (the frame's line), then turn to the frame: Rz(yaw) Rx(-swing) as VPX's RotX/RotY/RotZ
	s = -GongAng * 0.0174532925199433
	ps = GongYaw * 0.0174532925199433
	d = Sin(ps) * Sin(s)
	ktDisc.RotX = GongAtan2(Cos(ps) * Sin(s), Cos(s)) * 57.2957795130823
	ktDisc.RotY = Atn(d / Sqr(1 - d * d)) * 57.2957795130823
	ktDisc.RotZ = GongAtan2(Sin(ps) * Cos(s), Cos(ps)) * 57.2957795130823
	Dim gongFl : gongFl = CLng(PadLevel(171)) / 255   ' GONG FLASH
	ktDisc.BlendDisableLighting = 0.04 : ktFrame.BlendDisableLighting = 0.03   ' a floor; the light is KGIGong
	GongGlow.IntensityScale = gongFl*(.15+.85*prHalo)                   ' GONG FLASH: the glow behind the gong
	KGIGong gongFl
    If Err.Number <> 0 Then Debug.Print "KK|gongError|" & GameTime & "|" & Err.Description : Err.Clear
    If ckMode Mod 2 = 1 And kgGOpt > 0 Then
        If ckName = "gong" Or ckName = "study" Or ckName = "return" Then
            ktDisc.BlendDisableLighting = 0.04 + kgGOpt * (0.52 * ckHot * ckHot + 0.13 * ckHalo)
        End If
    End If
    If ktTemple Then ktDisc.BlendDisableLighting=.04
End Sub
'---- end of the Pro gong ----

' Studio session only. Wizard School's track evaluator. Times in game milliseconds.
Dim cinTk, cinTCur(4), cinTOff(4), cinSmooth, cinRampLut
Dim ckMode, ckChosen, ckStart, ckName, ckPower, ckLast, ckReady
Dim ckHot, ckFace, ckSweep, ckDip, ckHalo, ckLastLog, ckLog, ckLastCue, ckBase(10)
ckMode = 3 : ckChosen = 3 : ckLastCue = -5000
ckStart = -5000 : ckName = "" : ckLog = ""

Function CinInts(ByVal s)
    Dim parts, i, a()
    If s = "" Then CinInts = Array(): Exit Function
    parts = Split(s, ",")
    ReDim a(UBound(parts))
    For i = 0 To UBound(parts): a(i) = CLng(parts(i)): Next
    CinInts = a
End Function
Function CinTrack(ByVal k, ByVal t)
    Dim o, n, c, b, t0, t1, v0, f, u
    o = cinTOff(k): n = cinTk(o + 2): c = cinTCur(k)
    Do While c < n - 1
        If t < cinTk(o + 6 + c * 3) Then Exit Do
        c = c + 1
    Loop
    cinTCur(k) = c
    b = o + 3 + c * 3
    t0 = cinTk(b): v0 = cinTk(b + 1)
    If c = n - 1 Or cinTk(b + 2) = 0 Or t < t0 Then CinTrack = v0: Exit Function
    t1 = cinTk(b + 3)
    u = ((t - t0) * 256) \ (t1 - t0)
    Select Case cinTk(b + 2)
        Case 1: f = u
        Case 2: f = cinSmooth(u)
        Case Else: f = cinRampLut(u)
    End Select
    CinTrack = v0 + ((cinTk(b + 4) - v0) * f) \ 256
End Function
    cinSmooth = CinInts("0,0,0,0,0,0,0,1,1,1,1,1,2,2,2,3,3,3,4,4,4,5,5,6,6,7,7,8,9,9,10,10,11,12,12,13,14,14,15,16,17,18,18,19,20,21,22,23,24,25,25,26,27,28,29,30,31,32,33,35,36,37,38,39,40,41,42,43,45,46,47,48,49,51,52,53,54,56,57,58,59,61,62,63,65,66,67,69,70,71,73,74,75,77,78,80,81,82,84,85,87,88,90,91,92,94,95,97,98,100,101,103,104,106,107,109,110,112,113,115,116,118,119,121,122,124,125,127,128,129,131,132,134,135,137,138,140,141,143,144,146,147,149,150,152,153,155,156,158,159,161,162,164,165,166,168,169,171,172,174,175,176,178,179,181,182,183,185,186,187,189,190,191,193,194,195,197,198,199,200,202,203,204,205,207,208,209,210,211,213,214,215,216,217,218,219,220,221,223,224,225,226,227,228,229,230,231,231,232,233,234,235,236,237,238,238,239,240,241,242,242,243,244,244,245,246,246,247,247,248,249,249,250,250,251,251,252,252,252,253,253,253,254,254,254,255,255,255,255,255,256,256,256,256,256,256")
    cinRampLut = CinInts("0,0,0,0,0,0,0,0,0,0,0,0,1,1,1,1,1,1,1,1,2,2,2,2,2,2,3,3,3,3,4,4,4,4,5,5,5,5,6,6,6,7,7,7,8,8,8,9,9,9,10,10,11,11,11,12,12,13,13,14,14,15,15,16,16,17,17,18,18,19,19,20,20,21,21,22,23,23,24,24,25,26,26,27,28,28,29,30,30,31,32,32,33,34,35,35,36,37,38,38,39,40,41,41,42,43,44,45,46,46,47,48,49,50,51,52,53,53,54,55,56,57,58,59,60,61,62,63,64,65,66,67,68,69,70,71,72,73,74,75,77,78,79,80,81,82,83,84,86,87,88,89,90,91,93,94,95,96,98,99,100,101,103,104,105,106,108,109,110,112,113,114,116,117,118,120,121,122,124,125,127,128,129,131,132,134,135,137,138,140,141,143,144,146,147,149,150,152,153,155,156,158,159,161,163,164,166,167,169,171,172,174,176,177,179,181,182,184,186,187,189,191,193,194,196,198,200,201,203,205,207,208,210,212,214,216,218,219,221,223,225,227,229,231,233,234,236,238,240,242,244,246,248,250,252,254")
cinTOff(0) = 0
cinTOff(1) = 15
cinTOff(2) = 30
cinTOff(3) = 48
cinTOff(4) = 63
cinTk = CinInts("0,0,4,0,0,2,60,256,2,130,106,3,260,0,0,0,0,4,0,0,2,180,256,2,270,229,3,740,0,0,0,0,5,0,0,0,105,0,2,250,256,2,370,122,3,720,0,0,0,0,4,0,0,0,195,0,2,420,256,3,830,0,0,0,0,6,0,0,0,380,0,2,634,146,2,825,30,2,960,59,3,1260,0,0")
Sub CKInit()
    Dim j
    For j = 0 To 10 : ckBase(j) = kgLamps(j).IntensityScale : Next
    CKSelect ckChosen
    ckReady = True
End Sub
Sub CKOption(ByVal look)
    ckChosen = look
    ' 07-Bake: the saved look (INI / F12) applies once at table start, after KGIInit, CKInit and BkInit
    If ckReady And (GameTime > 250 Or Not ckStartDone) Then
        ckStartDone = True
        CKSelect look
    End If
End Sub
Sub CKSelect(ByVal look)
    Dim j, reopen
    reopen = Not DisableStaticPreRendering
    If reopen Then DisableStaticPreRendering = True
    ckMode = look : ckName = "" : ckPower = 0 : ckHot = 0 : ckFace = 0 : ckSweep = 0 : ckDip = 0 : ckHalo = 0
    Primitive024.BlendDisableLighting = 0 : KongArmL.BlendDisableLighting=Primitive024.BlendDisableLighting : KongArmR.BlendDisableLighting=Primitive024.BlendDisableLighting
    Primitive024.EnableStaticRendering = False
    ClearRampEdges.BlendDisableLighting = 0
    If ColorLUT = 1 Then Table1.ColorGradeImage = ""
    If prStage=3 Then PrOptics 0
    prStage=0
    KGILook (look \ 2)
    For j = 0 To 10
        If look < 2 Then
            kgLamps(j).BulbModulateVsAdd = 0.95
            kgLamps(j).Intensity = 0.82 * kgBase(j,0)
            kgLamps(j).Falloff = 0.91 * kgBase(j,1)
        End If
        kgFull(j) = kgLamps(j).Intensity * ckBase(j)
    Next
    If look < 2 Then Table1.BloomStrength = 0.48
    WxSetup look
    SilkLook look
    KlStart look
    GustOc0.Visible=False : GustOc1.Visible=False : GustSun0.Visible=False : GustSun1.Visible=False
    klStorm=0 : wxStorm=0 : wxCloud=0
    If look=3 Then
        prStage=3 : PrOptics 3
        ' Use the just-selected room as the base on every F12 change.
        Table1.EnvironmentEmissionScale=Table1.EnvironmentEmissionScale*1.075
        MaterialColor "Playfield", RGB(185,185,185)
        KGISetMat "KKPlasticSheet",kmSheet,.25,1,RGB(242,242,242),RGB(100,100,100)


    End If
    If look Mod 2=1 Then
        Table1.EnvironmentEmissionScale=Table1.EnvironmentEmissionScale*.5616
        Table1.LightEmissionScale=Table1.LightEmissionScale*.697632
        If look=1 Then
            MaterialColor "Playfield",RGB(201,203,205)
        Else
            MaterialColor "Playfield",RGB(164,165,166)
        End If
    End If
    IlApply
    If reopen Then DisableStaticPreRendering = False
End Sub
Sub CKCue(ByVal label, ByVal strength)
    Dim j
    If Not ckReady Or (ckMode Mod 2) = 0 Then Exit Sub
    If label <> "gong" And GameTime - ckLastCue < 1050 Then Exit Sub
    If label = "gong" And ckName = "gong" And GameTime - ckStart < 110 Then Exit Sub
    If label="gong" Or label="study" Then wxHitT=GameTime
    ckLastCue = GameTime : ckName = label : ckStart = GameTime : ckPower = strength
    For j = 0 To 4 : cinTCur(j) = 0 : Next
End Sub
Sub CKContact(ByVal label, ByVal ch)

    If label = "orbit" Or label = "ramp" Then CKCue label, 0.44
    If label = "cave" Then CKCue label, 0.7
End Sub
Sub CKCoil(ByVal ch, ByVal e)

    If ch = 18 And e Then CKCue "return", 0.5
End Sub

Sub CKTick()
    Dim t, n, j, w, gain, base, edge, x, lane
    If Not ckReady Then Exit Sub

    If ckName = "" Then Exit Sub
    t = GameTime - ckStart
    ckHot = CinTrack(0,t) / 256 * ckPower
    ckDip = CinTrack(1,t) / 256 * ckPower
    ckFace = CinTrack(2,t) / 256 * ckPower
    ckSweep = CinTrack(3,t) / 256 * ckPower
    ckHalo = CinTrack(4,t) / 256 * ckPower
    ' Keep the lower light sources and all gameplay inserts independent.
    For Each j In Array(0,1,2,4,5,6,10)
        lane = kgStr(j)
        If kgRom(lane) >= 0 Then
            base = KGIDepth(j,kgRom(lane))
            gain = 1 - 0.18 * ckDip
            If j = 10 Then gain = 1 - 0.4 * ckDip + 0.11 * ckHalo
            If j = 5 Then gain = 1 - 0.22 * ckDip + 0.42 * ckHot
            If j = 4 Then gain = 1 - 0.2 * ckDip + 0.54 * ckFace
            If j = 0 Then gain = 1 - 0.14 * ckDip + 0.37 * ckSweep
            If j = 1 Then gain = 1 - 0.12 * ckDip + 0.18 * ckHalo
            If ckName = "orbit" Then
                If j = 1 Then gain = 1 + 0.62 * ckHot
                If j = 0 Then gain = 1 + 0.52 * ckFace
            End If
            x = base * gain
            If x > 1 Then x = 1
            If Abs(x - kgLevel(j)) >= 0.004 Or t >= 1270 Then KGIPool j, x, 24
        End If
    Next
    ClearRampEdges.BlendDisableLighting = 0.055 * ckSweep
    If t >= 1280 Then ckName = ""
End Sub

' Umbra. The Wizard School absorb pass and a complementary projection share the hinge angle.
Dim usD,usL,usKnots,usIx,usTex(5),usStrength,usSoft,usMist,usH,usDist,usCold,usEnabled,usReady,usHold,usTempo
Sub UsDefault()
    usStrength=1 : usSoft=0.32 : usMist=0.035 : usCold=1
    usH=59 : usDist=92 : usEnabled=True : usIx=0 : usHold=-1 : usTempo=1
    wdDoor=0.55
End Sub
Sub UsPreset()
    Dim k
    k=((usH-54)\5)*3+((usDist-78)\14)
    Select Case k
        Case 0: usKnots=CinInts("-8000,-4000,0,4000,8000,12000,16000,20000,24000,27000,30000,31875,33125,34125,34875,35500,36125,36625,37000,37375,37750,38000,38250,38500,38750")
        Case 1: usKnots=CinInts("-8000,-4000,0,4000,8000,12000,16000,20000,24000,26875,28750,30125,31250,32125,32875,33500,34125,34625,35125,35500,35875,36250,36500")
        Case 2: usKnots=CinInts("-8000,-4000,0,4000,8000,12000,16000,20000,24000,26000,27500,28750,29750,30625,31375,32000,32625,33125,33625,34000")
        Case 3: usKnots=CinInts("-8000,-4000,0,4000,8000,12000,16000,20000,24000,27000,30000,33000,36000,37875,39125,40125,40875,41500,42000,42500,42875,43250,43500,43750,44000,44250,44375,44500")
        Case 4: usKnots=CinInts("-8000,-4000,0,4000,8000,12000,16000,20000,24000,27000,30000,32750,34625,36000,37125,38000,38750,39375,39875,40375,40750,41125,41500,41750,42000,42250")
        Case 5: usKnots=CinInts("-8000,-4000,0,4000,8000,12000,16000,20000,24000,27000,29750,31625,33125,34375,35375,36250,37000,37625,38125,38625,39125,39500,39875,40250")
        Case 6: usKnots=CinInts("-8000,-4000,0,4000,8000,12000,16000,20000,24000,27000,30000,33000,36000,39000,42000,43875,45125,46000,46625,47125,47625,48000,48375,48625,48875,49125,49250,49375,49500,49625,49750")
        Case 7: usKnots=CinInts("-8000,-4000,0,4000,8000,12000,16000,20000,24000,27000,30000,33000,36000,38500,40125,41375,42375,43250,44000,44625,45125,45625,46000,46375,46625,46875,47125,47375,47625")
        Case 8: usKnots=CinInts("-8000,-4000,0,4000,8000,12000,16000,20000,24000,27000,30000,33000,35375,37125,38500,39625,40500,41250,42000,42625,43125,43625,44125,44500,44875,45250,45500")
    End Select
    usIx=0
End Sub
Sub UsInit()
    Dim j
    If Not usReady Then
        usD=Array(UsAD0,UsAD1,UsAD2,UsAD3,UsCD0,UsCD1)
        usL=Array(UsAL0,UsAL1,UsAL2,UsAL3,UsCL0,UsCL1)
        UsPreset
        usReady=True
    End If
    For j=0 To 5
        usTex(j)=-1
        usL(j).ModulateVsAdd=0.969
        usD(j).IntensityScale=0 : usL(j).IntensityScale=0
        usD(j).Opacity=100 : usL(j).Opacity=100
        If Version>=10900 Then usD(j).AddBlendMode=2
    Next
End Sub
Sub UsPair(ByVal slot,ByVal key,ByVal wt,ByVal density,ByVal radiance)
    Dim tag,num
    If wt<=0.00001 Or (density=0 And radiance=0) Then
        usD(slot).IntensityScale=0 : usL(slot).IntensityScale=0
        Exit Sub
    End If
    If key<>usTex(slot) Then
        If ktTemple Then
            If slot<4 Then tag="MtA" Else tag="MtC"
        Else
            If slot<4 Then tag="UsA" Else tag="UsC"
        End If
        num=Mid(CStr(1000+CLng(key)),2)
        usD(slot).ImageA=tag & "D" & num
        usL(slot).ImageA=tag & "L" & num
        usTex(slot)=key
    End If
    ' Combine through transmittance so overlap cannot brighten the umbra between samples.
    usD(slot).IntensityScale=1-(1-density)^wt
    usL(slot).IntensityScale=prDirect*wt*radiance
End Sub
Sub UsDraw()
    Dim theta,hi,lo,f,j,k,w,a,b,r,idx,shade,glow,bank,level
    If Not usEnabled Then Exit Sub
    theta=GongAng*1000
    If theta< -8000 Then theta=-8000
    If ktTemple Then
        a=(theta+8000)/2000
        If a>=41 Then a=41+(theta-74000)/1000
        If a>41.9999 Then a=41.9999
        usIx=Int(a) : f=a-usIx : bank=0
    Else
    hi=UBound(usKnots)
    If theta>usKnots(hi) Then theta=usKnots(hi)
    Do While usIx<hi-1
        If theta<usKnots(usIx+1) Then Exit Do
        usIx=usIx+1
    Loop
    Do While usIx>0
        If theta>=usKnots(usIx) Then Exit Do
        usIx=usIx-1
    Loop
    f=(theta-usKnots(usIx))/(usKnots(usIx+1)-usKnots(usIx))
    bank=104*(((usH-54)\5)*3+((usDist-78)\14))
    End If
    level=wxGlow/(wxGlow+0.28)
    shade=prCast*usStrength*level*(0.46+0.25*wxPower)
    If shade>0.83 Then shade=0.83
    If ktTemple And bkOn<>0 Then shade=shade*.76
    glow=wxGlow*(1.05+0.45*wxPower)
    For j=0 To 1
        k=usIx+j : idx=k Mod 2
        If j=0 Then w=1-f Else w=f
        UsPair idx,bank+k,w*(1-usSoft),shade,glow
        UsPair 2+idx,bank+52+k,w*usSoft,shade,glow
    Next
    a=(GongAng+8)/4
    If a<0 Then a=0
    If ktTemple And a>20 Then a=20+(GongAng-72)/3
    If a>20.999 Then a=20.999
    k=Int(a) : f=a-k : idx=k Mod 2
    r=usCold*wxStorm
    If r>1.4 Then r=1.4
    b=prCast*r*usStrength*.49
    If b>.75 Then b=.75
    UsPair 4+idx,k,1-f,b,r*0.82
    UsPair 5-idx,k+1,f,b,r*0.82
End Sub

' Projection calibration.
Dim wdPhase,wdSpeed,wdShade,wdBreak,wdFlash,wdDoor,wdOffset

Sub WdReset()
    wdSpeed=1 : wdShade=1 : wdBreak=1 : wdFlash=1 : wdOffset=0
    UsDefault
    If usReady Then UsInit
End Sub
WdReset
wdPhase=0

' Tempest / light transport for King Kong Pro. No switch writes, coil overrides or gameplay timers.
Const WXPeriod = 28000
Const WXPi = 3.14159265358979
Dim wxBanks, wxMotes, wxOrbs, wxGaps, wxPrev, wxCache(40), wxPower, wxActive
Dim wxHitT, wxLatchT, wxSun, wxCloud, wxGlow, wxStorm, wxIdle, wxSeed, wxNext, wxFirst, wxOld, wxCycle, wxJust
Dim wxReady, wxFacePos
wxHitT=-10000 : wxLatchT=-10000 : wxOld=-1 : wxActive=False : wxReady=False
wxSeed=0
Function WxEase(ByVal q)
    If q<=0 Then
        WxEase=0
    ElseIf q>=1 Then
        WxEase=1
    Else
        WxEase=q*q*(3-2*q)
    End If
End Function
Function WxPulse(ByVal t, ByVal at, ByVal up, ByVal dn)
    If t<at Or t>at+up+dn Then
        WxPulse=0
    ElseIf t < at+up Then
        WxPulse=WxEase((t-at)/up)
    Else
        WxPulse=WxEase(1-(t-at-up)/dn)
    End If
End Function
Sub WxAlpha(ByVal n, ByVal light, ByVal val)
    Dim j
    j=Int(val+0.5)
    If j<0 Then j=0
    If j=wxCache(n) Then Exit Sub
    light.Opacity=j
    wxCache(n)=j
End Sub
Sub WxSetup(ByVal look)
    Dim i,o
    If Not wxReady Then
        wxBanks=Array(WxLo0,WxLo1,WxHi0,WxHi1,WxSky0,WxSky1,WxCleft,WxAura,WxFloor,WxRay0,WxRay1,WxRay2,WxLip)
        wxMotes=Array(WxMote00,WxMote01,WxMote02,WxMote03,WxMote04,WxMote05,WxMote06,WxMote07,WxMote08,WxMote09,WxMote10,WxMote11,WxMote12,WxMote13,WxMote14,WxMote15,WxMote16,WxMote17,WxMote18,WxMote19)
        wxOrbs=Array(WxL,WxR,WxM)
        wxGaps=CinInts("0,255,255,45,255,177,75,255,21,133,255,0,234,255,0,255,255,0,255,255,0,255,255,0,247,255,0,255,255,0,178,255,0,52,255,0,9,255,1,0,255,0,0,255,0,0,255,6,0,255,106,0,255,226,0,215,145,0,88,106,0,134,52,0,76,10,36,0,5,64,1,10,53,66,10,123,101,31,239,43,38,255,3,73,255,0,56,255,34,147,255,108,167,255,164,216,255,219,255,255,175,250,255,158,254,255,143,247,223,164,255,36,144,255,0,245,255,0,255,255")
        wxReady=True
    End If
    UsInit
    wxActive=((look Mod 2)=1)
    wxFacePos=999 : wxPrev=-1 : wxGlow=0 : wxStorm=0 : wxSun=0 : wxOld=-1 : wxNext=0
    wxPower=0.53
    If look=3 Then wxPower=1
    For i=0 To UBound(wxCache):wxCache(i)=-1:Next
    For i=0 To UBound(wxBanks):WxAlpha i,wxBanks(i),0:Next
    For i=0 To UBound(wxMotes):WxAlpha 13+i,wxMotes(i),0:Next
    WxPool.State=0 : WxPool.Visible=wxActive
    For Each o In wxOrbs:o.Opacity=100:o.IntensityScale=0:Next
    For i=0 To 5
        wxBanks(i).Opacity=100 : wxBanks(i).IntensityScale=0
        If i<4 And Version>=10900 Then wxBanks(i).AddBlendMode=2
    Next
    ktFrame.EnableStaticRendering=Not wxActive
    Primitive046.EnableStaticRendering=False
    Primitive046.BlendDisableLighting=0
    ktFrame.BlendDisableLighting=0.03
    If look>=2 Then
        ' Preserve tight cores. Reduce the excessive overlap around the edges of the transparent ramps.
        For i=0 To 20
            If i>10 Then
                kgLamps(i).Intensity=19
                kgLamps(i).Falloff=55
            ElseIf i=10 Then
                kgLamps(i).Intensity=17 : kgLamps(i).Falloff=219
            ElseIf i>=8 Then
                kgLamps(i).Intensity=14 : kgLamps(i).Falloff=170
            Else
                kgLamps(i).Intensity=13 : kgLamps(i).Falloff=178
            End If
            kgFull(i)=kgLamps(i).Intensity*kgLamps(i).IntensityScale
        Next
    End If
    If look=3 Then
        WxCleft.Color=RGB(255,189,86) : WxAura.Color=RGB(255,135,45)
        WxFloor.Color=RGB(255,181,69) : WxLip.Color=RGB(255,203,108)
        WxSky0.Color=RGB(109,175,255) : WxSky1.Color=WxSky0.Color
    Else
        WxCleft.Color=RGB(255,221,151) : WxAura.Color=RGB(255,183,96)
        WxFloor.Color=RGB(255,204,144) : WxLip.Color=RGB(255,218,167)
        WxSky0.Color=RGB(162,204,255) : WxSky1.Color=WxSky0.Color
    End If
End Sub
Sub WxAlignGong()
    Dim angle,dy,a,r,b,i,o
    If Not IsArray(kgFills) Then Exit Sub
    If ktTemple Then Exit Sub
    If Abs(GongAng-wxFacePos)<0.004 Then Exit Sub
    wxFacePos=GongAng : angle=GongAng*WXPi/180
    ' The lip moves with the hinge rather than hovering over the opening.
    dy=5.15*Cos(angle)-45.71*Sin(angle)
    WxLip.X=721.46-0.23333*dy : WxLip.Y=666.44+0.97240*dy
    WxLip.Height=117.98-45.71*Cos(angle)-5.15*Sin(angle)
    a=-90-GongAng
    r=a*WXPi/180
    b=.23333*Sin(r)
    WxLip.RotY=Atn(b/Sqr(1-b*b))*180/WXPi
    WxLip.RotZ=GongAtan2(.23333*Cos(r),.97240)*180/WXPi
    WxLip.RotX=GongAtan2(.97240*Sin(r),Cos(r))*180/WXPi
    For i=0 To 6
        If i<2 Then
            Set o=kgFills(i)
        Else
            Set o=kgGlints(i-2)
        End If
        o.RotX=WxLip.RotX : o.RotY=WxLip.RotY : o.RotZ=WxLip.RotZ
        o.X=WxLip.X : o.Y=WxLip.Y : o.Height=WxLip.Height
    Next
End Sub
Sub WxDoor(ByVal t)
    Dim angle,inv,aperture,trap,phase,charge,echo,peak,lit,age,mist,w,a,b,p,u,r,h,o,i,v,py,dx,dy,m,gl,rise,dt,fo
    angle=GongAng*WXPi/180
    ' The slit opens with the bottom lip's projected displacement. Positive swing is into the subway.
    If ktTemple Then
        aperture=MtAperture(GongAng)
    Else
        aperture=WxEase((Sin(angle)-0.015)/0.74)
    End If
    trap=0
    If Not GongLatched Then trap=1

    phase=t Mod 17300
    age=GameTime-wxHitT
    lit=0
    If PadLevel(123)>64 Then lit=1
    charge=WxPulse(phase,1120,1540,2810)+0.64*WxPulse(phase,8810,1200,3040)
    echo=WxPulse(age,80,245,1310)+0.39*WxPulse(age,766,173,1180)
    peak=WxPulse(age,0,70,340)
    wxIdle=0.50-0.50*Cos(t*0.00217)
    gl=kgGOpt*1.45*wdDoor : If gl>1.8 Then gl=1.8
    wxGlow=gl*wxPower*(0.16+0.10*wxIdle+0.18*lit+0.43*charge+0.23*trap+0.72*echo+0.80*aperture+0.3*WxPulse(GameTime-wxLatchT,0,335,1070))
    If ktTemple Then
        wxGlow=wxGlow*(1-.17*mtBump-.13*mtReturn)*(0.92+.08*mtStrike)
    End If
    If wxGlow>1.38 Then wxGlow=1.38
    mist=wxGlow*(0.46+0.41*aperture+0.23*echo)
    If usEnabled Then
        WxAlpha 6,WxCleft,prDirect*310*wxGlow*(0.24+0.76*aperture)
    Else
        WxAlpha 6,WxCleft,310*wxGlow
    End If
    WxAlpha 7,WxAura,prHalo*129*wxGlow*(1-WxEase((Abs(GongAng)-5)/10))
    If usEnabled Then
        WxAlpha 8,WxFloor,0
        mist=mist*usMist : If prStage>0 Then mist=0
    Else
        WxAlpha 8,WxFloor,183*mist
    End If
    For i=0 To 2
        w=0.5+0.5*Sin(t*(0.0019+i*0.00037)+i*2.0944)
        WxAlpha 9+i,wxBanks(9+i),177*mist*(0.30+0.7*w)
    Next
    If ktTemple Then
        WxPool.State=WxEase(wxGlow*.14*prHalo*aperture)
    ElseIf usEnabled Then
        WxPool.State=WxEase(wxGlow*.25*prHalo)
    Else
        WxPool.State=WxEase(wxGlow*.64)
    End If
    ktFrame.BlendDisableLighting=0.03+0.073*wxGlow+0.075*wxStorm
    WxAlpha 12,WxLip,prDirect*(90*wxGlow+100*peak*gl)*(1-WxEase((Abs(GongAng)-12)/35))
    ' Airborne dust. Deterministic paths use no gameplay randomness.
    For i=0 To 19
        v=1850+((i*593) Mod 1813)
        p=((t+i*1013) Mod v)/v
        a=(i*2.39996)
        u=(0.5-Abs(p-0.5))*2
        h=6+(38+28*Cos(a*1.7)+17*aperture)*p
        dx=33*Sin(a)+12*Sin(3.3*p+a)*p
        dy=6+43*p+27*Sin(a*0.72)+8*echo
        w=wxGlow*WxEase(u*2.1)*(0.45+0.55*Sin(8*p+a)^2)
        If usEnabled Then w=w*(0.09+0.58*aperture)*(1-WxEase((Abs(dx)-21)/14))
        Set o=wxMotes(i)
        If w>0.03 Then
            o.X=721.46+dx*0.97240-dy*0.23333
            o.Y=666.44+dx*0.23333+dy*0.97240
            o.Height=h
        End If
        WxAlpha 13+i,o,prDirect*247*w
    Next
End Sub
Sub WxTick()
    If Not wxReady Then Exit Sub

    WxAlignGong
    If Not wxActive Then Exit Sub
    Dim t
    t=GameTime

    Primitive024.BlendDisableLighting=(1-.86*WxEase(klGain/.5))*prSilver*.26*ckFace*ckFace : KongArmL.BlendDisableLighting=Primitive024.BlendDisableLighting : KongArmR.BlendDisableLighting=Primitive024.BlendDisableLighting
    WxDoor t
    KlDraw
    UsDraw
End Sub

' F12. The cap selects a composed color grading LUT after the standard look is set.


Dim skPocket,skFlash,skFiltered,skCrimson,skSpill,skG,skR,skLitBefore
Dim skLimit,skBloom,skReady,skPowered,skStamp,skLoad,skVelocity,skWake,skAimX,skAimY,skBaseY,skBaseInk,skBaseLift
Dim skShade,skLight,skMask(1),skOriginX,skOriginY,skHitTime,skLive,skPulse,skIris
skPocket=.75 : skFiltered=0 : skSpill=.60 : skG=0 : skR=0 : skLitBefore=False
skReady=False : skPowered=False : skLimit=.80 : skBloom=.25
If RenderingMode=2 Then skLimit=.65 : skBloom=0
Sub SilkOptions()
    Dim defLimit,defBloom
    defLimit=.80 : defBloom=.25
    If RenderingMode=2 Then defLimit=.65 : defBloom=0
    skLimit=Table1.Option("Max Brightness",0.25,1,0.05,defLimit,1)
    skBloom=Table1.Option("Bloom Amount",0,1,0.05,defBloom,1)

    klGain=Table1.Option("Kong Uplight",0,1,.05,.70,1)
    skSpill=Table1.Option("Spider Floor Light",0,1,0.05,.60,1)
    skPocket=Table1.Option("Spider Shade",0,1,.05,.75,1)
    ilStyle=Table1.Option("Insert Fit",0,1,1,1,0,Array("Original","Fitted"))
    ilGain=Table1.Option("Insert Light",0,1,0.05,.70,1)
End Sub
Sub SilkGrade(ByVal look)
    Dim n,i,base
    n=5*CLng(skLimit*20)
    i=0 : base=""
    If look>=2 Then i=1 : base="LUT_CongoVPW"
    If ColorLUT>1 Then i=CLng(ColorLUT) : base="colorgradelut256x16-" & (i-1)*10
    If n<100 Then base="SilkMax" & n & "C" & i
    Table1.ColorGradeImage=base
    If look<2 Then Table1.BloomStrength=.48*skBloom Else Table1.BloomStrength=.30*skBloom
End Sub
Sub SilkStart()
    skShade=Array(SilkDark0,SilkDark1)
    skLight=Array(SilkLit0,SilkLit1)
    skCrimson=Array(PitRed0,PitRed1)
    skOriginX=Magnet1.X : skOriginY=Magnet1.Y
    skBaseY=SpiderMesh.Y : skBaseInk=SpiderMesh.Color : skBaseLift=SpiderMesh.BlendDisableLighting
    skStamp=GameTime : skHitTime=-10000 : skReady=True
End Sub
Sub SilkLook(ByVal look)
    Dim i
    SilkGrade look
    If Not skReady Then Exit Sub
    skLive=((look Mod 2)=1)
    skIris=0 : SilkEyes.Opacity=0
    skG=0 : skR=0 : skLitBefore=False
    For i=0 To 1
        skMask(i)=-1
        skShade(i).IntensityScale=0 : skLight(i).IntensityScale=0
        skShade(i).Opacity=100 : skLight(i).Opacity=100
        skCrimson(i).IntensityScale=0 : skCrimson(i).Opacity=100
        If Version>=10900 Then skShade(i).AddBlendMode=2
    Next
    SilkReturn.IntensityScale=0 : SilkReturn.Opacity=100
    skFiltered=0 : skFlash=0
    PitCanopy.Opacity=100 : PitCanopy.IntensityScale=0
    If Version>=10900 Then PitCanopy.AddBlendMode=2
    ' The original lamp remains the source. Keep its ROM fader and ball reflection.
    PadL_PIT_FLASH.Visible=Not skLive
    GISpillPit.Visible=((look=2) And Not skLive)
    For i=0 To 1
        skLight(i).Color=RGB(61,189,119)
        skLight(i).ModulateVsAdd=.68
    Next
    SpiderAnimTimer.Enabled=False
    ResetSpiderPosition
    SpiderMesh.Y=skBaseY : SpiderMesh.Color=skBaseInk : SpiderMesh.BlendDisableLighting=skBaseLift
    skStamp=GameTime : skLoad=0 : skVelocity=0 : skWake=0 : skPulse=0 : skHitTime=-10000
    If skLive Then
        SpiderMesh.Color=RGB(156,219,205)
        PitCanopy.IntensityScale=skPocket*(.35+.22*wxPower)
    Else
        SpiderAnimTimer.Enabled=skPowered
    End If
End Sub
Sub SilkMagnet(ByVal state)
    Dim nowOn
    nowOn=CBool(state)
    If nowOn And Not skPowered Then
        skHitTime=GameTime
        skPulse=1
    End If
    skPowered=nowOn
    If Not skLive Then
        SpiderAnimTimer.Enabled=nowOn
        If Not nowOn Then ResetSpiderPosition
    End If
End Sub
Sub SilkTick()
    If Not skReady Or Not skLive Then Exit Sub
    Dim dt,h,goal,response,b,xx,yy,r2,nearest,dx,dy,v,proximity,weight,u,slot,i,k,frac,reach,load,travel,light
    dt=(GameTime-skStamp)*.001 : skStamp=GameTime
    If dt<=0 Then Exit Sub
    If dt>.055 Then dt=.055
    nearest=156*156 : v=0
    For Each b In gBOT
        xx=b.X-skOriginX
        If Abs(xx)<156 Then
            yy=b.Y-skOriginY
            r2=xx*xx+yy*yy
            If r2<nearest And b.Z<55 And b.Z>0 Then
                nearest=r2 : dx=xx : dy=yy
                v=Sqr(b.VelX*b.VelX+b.VelY*b.VelY)
            End If
        End If
    Next
    proximity=WxEase(1-Sqr(nearest)/156)
    If proximity>0 Then
        skAimX=dx : skAimY=dy
    End If
    ' The ball can leave the field between the rising and falling edges of a pulse.
    ' Only coil 11 drives the mass. A glancing pass changes the reflected light alone.
    goal=0
    If skPowered Then goal=.69+.14*proximity

    If GameTime-skHitTime<26 And skPulse>0 Then goal=.86
    response=proximity*(.36+.64*WxEase(v/22))
    If response>skWake Then
        skWake=skWake+(response-skWake)*(1-Exp(-dt/.016))
    Else
        skWake=skWake*Exp(-dt/.081)
    End If
    skPulse=skPulse*Exp(-dt/.083)
    ' Substeps keep the spring stable over slow frames and pauses.
    h=dt
    Do While h>.000001
        travel=h : If travel>.004 Then travel=.004
        skVelocity=skVelocity+travel*(1470*(goal-skLoad)-48*skVelocity)
        skLoad=skLoad+travel*skVelocity
        h=h-travel
    Loop
    If skLoad<0 Then skLoad=0 : skVelocity=0
    If skLoad>1 Then skLoad=1 : skVelocity=0
    If goal=0 And skLoad<.0002 And Abs(skVelocity)<.01 Then skLoad=0 : skVelocity=0
    load=skLoad
    SpiderMesh.RotX=SpiderBaseRotX-5*load
    SpiderMesh.Y=skBaseY+3*load : SpiderMesh.Z=SpiderBaseZ-3.4*load
    ' No whole-body flash. Light reaches the receiver between the feet.
    SpiderMesh.BlendDisableLighting=skBaseLift
    skFlash=0
    If PadL_PIT_FLASH.Intensity*PadL_PIT_FLASH.IntensityScale>0 Then
        skFlash=PadL_PIT_FLASH.GetInPlayIntensity/(PadL_PIT_FLASH.Intensity*PadL_PIT_FLASH.IntensityScale)
        If skFlash>1 Then skFlash=1
        If skFlash<0 Then skFlash=0
    End If
    If skFlash>skFiltered Then
        skFiltered=skFiltered+(skFlash-skFiltered)*(1-Exp(-dt/.038))
    Else
        skFiltered=skFiltered+(skFlash-skFiltered)*(1-Exp(-dt/.133))
    End If
    ' Eye emission follows sustained tension. No response to a passing ball or flash lamp.
    If load>skIris Then
        skIris=skIris+(load-skIris)*(1-Exp(-dt/.073))
    Else
        skIris=skIris+(load-skIris)*(1-Exp(-dt/.119))
    End If
    If skIris>.002 Then
        SilkEyes.RotX=SpiderMesh.RotX : SilkEyes.Y=SpiderMesh.Y : SilkEyes.Z=SpiderMesh.Z
        SilkEyes.Opacity=(9+4*wxPower)*skIris
    Else
        SilkEyes.Opacity=0
    End If
    u=load*8 : k=Int(u)
    If k>=8 Then k=7
    frac=u-k
    ' Low green bounce at rest. Coil pressure moves the occluder.
    ' The separate red return follows the eye envelope only during an attack.
    skG=0 : skR=0
    If skSpill>0 Then
        light=wxPower*skSpill
        skG=light*(.27+.43*load+.155*skIris+.145*skFiltered+.04*skWake)
        skR=light*.44*skIris
    End If

    For i=0 To 1
        slot=(k+i) Mod 2
        If i=0 Then weight=1-frac Else weight=frac
        If skMask(slot)<>k+i Then
            skShade(slot).ImageA="SilkLegs" & (k+i)
            skLight(slot).ImageA="SilkKey" & (k+i)
            skCrimson(slot).ImageA="PitRuby" & (k+i)
            skMask(slot)=k+i
        End If
        skShade(slot).IntensityScale=1-(1-skPocket*(.40+.19*wxPower+.14*load+.06*skFiltered))^weight
        If skG>0 Or skLitBefore Then
            skLight(slot).IntensityScale=weight*skG
            skCrimson(slot).IntensityScale=weight*skR
        End If
    Next
    skLitBefore=(skG>0)
    If skWake>.003 Then
        reach=1/Sqr(1+(skAimX*skAimX+skAimY*skAimY)/2500)
        SilkReturn.X=skOriginX+skAimX*reach : SilkReturn.Y=skOriginY+skAimY*reach
        SilkReturn.IntensityScale=skWake*wxPower*skSpill*(.065+.035*load)
    Else
        SilkReturn.IntensityScale=0
    End If
End Sub


' Optical gains for the Congo CinemaGI look.
Dim prStage,prDirect,prHalo,prCast,prSilver,prCloud
prStage=0


prDirect=1 : prHalo=1 : prCast=1 : prSilver=1 : prCloud=1
Sub PrOptics(ByVal stage)
    Dim j,bulb,ink,v,spill,core,rail
    prDirect=1 : prHalo=1 : prCast=1 : prSilver=1 : prCloud=1
    If stage>0 Then
        prDirect=0 : prHalo=0 : prSilver=0 : prCloud=0 : prCast=0
        If stage=2 Then prCast=1.44 : prCloud=1.26
        If stage=3 Then prCast=1.44 : prCloud=1.26 : prDirect=.23 : prHalo=.114 : prSilver=.047
        If stage=4 Then prCast=1.95 : prCloud=1.64 : prDirect=.35 : prHalo=.165 : prSilver=.074
    End If
    If stage=0 Then ink=RGB(255,255,255) Else ink=RGB(1,1,1)
    For j=0 To 3 : wxBanks(j).Color=ink : Next
    For j=0 To 5 : usD(j).Color=ink : Next
    For j=0 To 1 : skShade(j).Color=ink : Next
    For j=0 To 20
        Set bulb=kgLamps(j)
        If j>10 Then
            v=19
            If stage>0 Then v=1.55
        ElseIf j=10 Then
            v=17
            If stage>0 Then v=3.2
        ElseIf j>=8 Then
            v=14
            If stage>0 Then v=5
        Else
            v=13
            If stage>0 Then v=3.75
        End If
        bulb.Intensity=v
        If j<=10 Then
            If stage=0 Then
                bulb.FalloffPower=2
                If j=10 Then bulb.TransmissionScale=.45 Else bulb.TransmissionScale=.3
            Else
                bulb.FalloffPower=1.65
                bulb.TransmissionScale=.18
            End If
        End If
        kgFull(j)=v*bulb.IntensityScale
    Next
    spill=40 : If stage>0 Then spill=2.8
    For j=0 To 7
        Set bulb=kfLamps(j)
        bulb.Intensity=spill : bulb.FadeSpeedUp=spill/232 : bulb.FadeSpeedDown=spill/283
    Next
    For j=0 To UBound(PadGroups)
        For Each bulb In PadGroups(j)(1)
            v=1
            If stage>0 And Left(bulb.Name,5)="PadL_" Then
                v=.48
                If InStr(UCase(bulb.Name),"FLASH")>0 Then v=.24
            End If
            bulb.IntensityScale=v
        Next
    Next
    For j=0 To 2 : kgRom(j)=-1 : Next
End Sub

' Native VPX Lightmap links sample the actual fader on every render.
' Only options and RGB colour changes require script writes.
Dim ilMasks(105),ilBaseX(105),ilBaseY(105),ilStyle,ilReady,ilGain
ilStyle=1 : ilReady=False : ilGain=.70
Sub IlInit()
    Set ilMasks(0)=Inlay000
    Set ilMasks(4)=Inlay004
    Set ilMasks(5)=Inlay005
    Set ilMasks(6)=Inlay006
    Set ilMasks(7)=Inlay007
    Set ilMasks(8)=Inlay008
    Set ilMasks(9)=Inlay009
    Set ilMasks(10)=Inlay010
    Set ilMasks(11)=Inlay011
    Set ilMasks(12)=Inlay012
    Set ilMasks(13)=Inlay013
    Set ilMasks(14)=Inlay014
    Set ilMasks(15)=Inlay015
    Set ilMasks(16)=Inlay016
    Set ilMasks(19)=Inlay019
    Set ilMasks(20)=Inlay020
    Set ilMasks(21)=Inlay021
    Set ilMasks(22)=Inlay022
    Set ilMasks(23)=Inlay023
    Set ilMasks(24)=Inlay024
    Set ilMasks(25)=Inlay025
    Set ilMasks(26)=Inlay026
    Set ilMasks(27)=Inlay027
    Set ilMasks(28)=Inlay028
    Set ilMasks(29)=Inlay029
    Set ilMasks(30)=Inlay030
    Set ilMasks(31)=Inlay031
    Set ilMasks(32)=Inlay032
    Set ilMasks(33)=Inlay033
    Set ilMasks(34)=Inlay034
    Set ilMasks(35)=Inlay035
    Set ilMasks(36)=Inlay036
    Set ilMasks(37)=Inlay037
    Set ilMasks(38)=Inlay038
    Set ilMasks(39)=Inlay039
    Set ilMasks(40)=Inlay040
    Set ilMasks(41)=Inlay041
    Set ilMasks(42)=Inlay042
    Set ilMasks(43)=Inlay043
    Set ilMasks(44)=Inlay044
    Set ilMasks(45)=Inlay045
    Set ilMasks(46)=Inlay046
    Set ilMasks(47)=Inlay047
    Set ilMasks(48)=Inlay048
    Set ilMasks(49)=Inlay049
    Set ilMasks(50)=Inlay050
    Set ilMasks(51)=Inlay051
    Set ilMasks(52)=Inlay052
    Set ilMasks(53)=Inlay053
    Set ilMasks(54)=Inlay054
    Set ilMasks(55)=Inlay055
    Set ilMasks(56)=Inlay056
    Set ilMasks(57)=Inlay057
    Set ilMasks(58)=Inlay058
    Set ilMasks(59)=Inlay059
    Set ilMasks(60)=Inlay060
    Set ilMasks(61)=Inlay061
    Set ilMasks(62)=Inlay062
    Set ilMasks(68)=Inlay068
    Set ilMasks(69)=Inlay069
    Set ilMasks(70)=Inlay070
    Set ilMasks(71)=Inlay071
    Set ilMasks(72)=Inlay072
    Set ilMasks(73)=Inlay073
    Set ilMasks(74)=Inlay074
    Set ilMasks(79)=Inlay079
    Set ilMasks(80)=Inlay080
    Set ilMasks(81)=Inlay081
    Set ilMasks(82)=Inlay082
    Set ilMasks(83)=Inlay083
    Set ilMasks(84)=Inlay084
    Set ilMasks(87)=Inlay087
    Set ilMasks(88)=Inlay088
    Set ilMasks(89)=Inlay089
    Set ilMasks(90)=Inlay090
    Set ilMasks(92)=Inlay092
    Set ilMasks(93)=Inlay093
    Set ilMasks(94)=Inlay094
    Set ilMasks(96)=Inlay096
    Set ilMasks(97)=Inlay097
    Set ilMasks(98)=Inlay098
    Set ilMasks(99)=Inlay099
    Set ilMasks(100)=Inlay100
    Set ilMasks(101)=Inlay101
    Set ilMasks(103)=Inlay103
    Set ilMasks(104)=Inlay104
    Set ilMasks(105)=Inlay105

    Dim i,src
    For i=0 To 105
        If IsObject(ilMasks(i)) Then
            Set src=PadGroups(i)(1)(0)
            ilBaseX(i)=src.X : ilBaseY(i)=src.Y
        End If
    Next
    ilReady=True
    InlayBase.Opacity=100
    If Version>=10900 Then InlayBase.AddBlendMode=2
End Sub
Dim shPigment,shFlux
shPigment=Array(16770782,16777215,16777215,16777215,4432895,4959487,4432895,4432895,4959487,4432895,2248191,3835903,9436961,16760746,6218751,16767378,14863892,16777215,16777215,13430521,16777215,4580845,3696127,8633087,8633087,8633087,8633087,16758899,8633087,8633087,8633087,8633087,11073746,16772332,5879295,16741292,16767678,7140594,7140594,7929624,5172479,2523391,12051967,12051967,12051967,12051967,16767678,7140594,7140594,16767678,7140594,7140594,2057215,16767678,7140594,7140594,7140594,15723270,7140594,7140594,7140594,15723270,15723270,16777215,16777215,16777215,16777215,16777215,16777215,4383999,14917238,1786367,4383999,16777215,3316479,16777215,16777215,16777215,16777215,16486117,4383999,16777215,4383999,16777215,14216191,16777215,16777215,3450367,16371902,4383999,16777215,16777215,3316479,16777215,4383999,16777215,16762237,4383999,3316479,16777215,3316479,4383999,16777215,16777215,7929625,16770526)
shFlux=Array(1.31,1.14,1.14,1.14,0.82,1.16,0.82,0.82,1.16,0.82,1.14,1,1.34,1.14,1.1,1.18,1.42,1.14,1.14,1.03,1.14,1.05,1.1,0.95,0.95,0.95,0.95,1.08,0.95,0.95,0.95,0.95,1,1,1,1.23,1.05,1.03,1.03,1.23,1.08,1.12,0.89,0.89,0.89,0.89,1.05,1.03,1.03,1.05,1.03,1.03,1.26,1.05,1.03,1.03,1.03,1.32,1.03,1.03,1.03,1.32,1.32,1.14,1.14,1.14,1.14,1.14,1.14,1.16,1.15,1.24,1.16,1.14,1.11,1.14,1.14,1.14,1.14,1.17,1.16,1.14,1.16,1.14,0.88,1.14,1.14,1.1,1,1.16,1.14,1.14,1.11,1.14,1.16,1.14,1.1,1.16,1.11,1.14,1.11,1.16,1.14,1.14,1.21,1.03)
Sub IlApply()
    If Not ilReady Then Exit Sub
    Dim i,src,enabled,power
    enabled=(ilStyle=1)
    power=ilGain*2.60
    If ckMode<>3 Then power=ilGain*3.2
    For i=0 To 105
        If IsObject(ilMasks(i)) Then
            Set src=PadGroups(i)(1)(0)
            src.Visible=Not enabled
            If enabled Then
                src.X=ilMasks(i).X : src.Y=ilMasks(i).Y
                If ckMode Mod 2=1 Then
                    If Not PadGroups(i)(2) Then ilMasks(i).Color=shPigment(i)
                    ilMasks(i).ImageA="LensGel" & Right("00" & i,3)
                    ilMasks(i).ModulateVsAdd=.848
                    If PadGroups(i)(2) Then ilMasks(i).ModulateVsAdd=.785
                    If i>=23 And i<=31 Then ilMasks(i).ModulateVsAdd=.918
                    ilMasks(i).IntensityScale=power*4.12*shFlux(i)
                Else
                    If Not PadGroups(i)(2) Then ilMasks(i).Color=RGB(255,237,194)
                    ilMasks(i).ImageA="Inlay" & Right("00" & i,3) & "Field"
                    ilMasks(i).ModulateVsAdd=.92
                    ilMasks(i).IntensityScale=power
                End If
            Else
                src.X=ilBaseX(i) : src.Y=ilBaseY(i)
                ilMasks(i).IntensityScale=0
            End If
        End If
    Next
    If enabled Then InlayBase.IntensityScale=1 Else InlayBase.IntensityScale=0
    ShoreLook


End Sub

' Kong | area-light irradiance maps, in the original figure's UV coordinates.
Dim klGain,klPrevL,klPrevR,klPrevB,klStorm
klGain=.70
Sub KlStart(ByVal look)
    KongLowL.Opacity=0 : KongLowLArmL.Opacity=KongLowL.Opacity : KongLowLArmR.Opacity=KongLowL.Opacity : KongLowR.Opacity=0 : KongLowRArmL.Opacity=KongLowR.Opacity : KongLowRArmR.Opacity=KongLowR.Opacity : KongRim.Opacity=0 : KongRimArmL.Opacity=KongRim.Opacity : KongRimArmR.Opacity=KongRim.Opacity
    klPrevL=0 : klPrevR=0 : klPrevB=0 : klStorm=0
    If look=3 Then
        KongLowL.Color=RGB(255,168,81) : KongLowLArmL.Color=KongLowL.Color : KongLowLArmR.Color=KongLowL.Color : KongLowR.Color=RGB(255,199,117) : KongLowRArmL.Color=KongLowR.Color : KongLowRArmR.Color=KongLowR.Color
        KongRim.Color=RGB(89,174,246) : KongRimArmL.Color=KongRim.Color : KongRimArmR.Color=KongRim.Color
    Else
        KongLowL.Color=RGB(255,202,144) : KongLowLArmL.Color=KongLowL.Color : KongLowLArmR.Color=KongLowL.Color : KongLowR.Color=RGB(255,222,178) : KongLowRArmL.Color=KongLowR.Color : KongLowRArmR.Color=KongLowR.Color
        If ckMode=3 Then KongRim.Color=RGB(89,174,246) : KongRimArmL.Color=KongRim.Color : KongRimArmR.Color=KongRim.Color Else KongRim.Color=RGB(152,202,240) : KongRimArmL.Color=KongRim.Color : KongRimArmR.Color=KongRim.Color
    End If
End Sub
Sub KlDraw()
    Dim power,opening,crossing,level,l,r,b,gi
    power=klGain
    If ckMode=1 Then power=power*.65
    If power>0 Then
        ' The moving aperture redistributes the warm bounce. Wind and storm own the cool rim.
        opening=WxEase(Abs(GongAng)/62)
        crossing=.22+.43*opening+.06*ckSweep
        ' GIUpper is already faded by VPX. Sample the emitted level of string 155.
        gi=0
        If kgFull(10)>0 Then gi=GIUpper.GetInPlayIntensity / kgFull(10)
        If gi>1 Then gi=1
        If gi<0 Then gi=0
        level=power*(.235*gi+.23*wxGlow+.085*ckFace)*(1-.20*wxCloud*wdShade)
        l=level*(1-crossing) : r=level*crossing
        b=power*(.032*gi+.17*klStorm)*wdBreak
        If l>.39 Then l=.39
        If r>.34 Then r=.34
        If b>.235 Then b=.235
        ' The additive shader premultiplies tint and then blends with SRC_ALPHA, ONE.
        ' Convert linear energy back to opacity. Only write when the tenth-percent changes.
        l=Int(Sqr(l)*1000+.5)*.1 : r=Int(Sqr(r)*1000+.5)*.1 : b=Int(Sqr(b)*1000+.5)*.1
    Else
        l=0 : r=0 : b=0
    End If
    If l<>klPrevL Then KongLowL.Opacity=l : KongLowLArmL.Opacity=KongLowL.Opacity : KongLowLArmR.Opacity=KongLowL.Opacity : klPrevL=l
    If r<>klPrevR Then KongLowR.Opacity=r : KongLowRArmL.Opacity=KongLowR.Opacity : KongLowRArmR.Opacity=KongLowR.Opacity : klPrevR=r
    If b<>klPrevB Then KongRim.Opacity=b : KongRimArmL.Opacity=KongRim.Opacity : KongRimArmR.Opacity=KongRim.Opacity : klPrevB=b
End Sub

' ---- KK physics option (tools/physics_vpw.py)
' VPW Modern Stern = Example Table VPW 1.7 "mid 90's and later" flipper row; upper flippers as VPW GoT (2200).
' Kong (as built) = the values read from the table at the first call.
Dim phF, phW, phFB(3, 5), phWB(4, 2), phDone
Sub PhysOption(ByVal v)
	Dim i, o
	If Not phDone Then
		phF = Array(LeftFlipper, RightFlipper, LeftFlipper1, RightFlipper1)
		phW = Array(Wall020, Wall026, Wall032, Primitive015, Ramp032)
		For i = 0 To 3
			Set o = phF(i)
			phFB(i, 0) = o.Strength : phFB(i, 1) = o.Elasticity : phFB(i, 2) = o.ElasticityFalloff
			phFB(i, 3) = o.Friction : phFB(i, 4) = o.Return : phFB(i, 5) = o.EOSTorque
		Next
		For i = 0 To 4
			Set o = phW(i)
			phWB(i, 0) = o.Elasticity : phWB(i, 1) = o.Friction
			If i < 4 Then phWB(i, 2) = o.ElasticityFalloff
		Next
		phDone = True
	End If
	For i = 0 To 3
		Set o = phF(i)
		If v = 1 Then
			If i < 2 Then o.Strength = 3250 Else o.Strength = 2200
			o.Elasticity = 0.88 : o.ElasticityFalloff = 0.15 : o.Friction = 0.9 : o.Return = 0.055 : o.EOSTorque = 0.375
		Else
			o.Strength = phFB(i, 0) : o.Elasticity = phFB(i, 1) : o.ElasticityFalloff = phFB(i, 2)
			o.Friction = phFB(i, 3) : o.Return = phFB(i, 4) : o.EOSTorque = phFB(i, 5)
		End If
	Next
	FReturn = LeftFlipper.Return : FElasticity = LeftFlipper.Elasticity : EOST = LeftFlipper.EOSTorque   ' nFozzy restores these after each flip
	For i = 0 To 4
		Set o = phW(i)
		If v = 1 Then
			If i < 4 Then
				o.Elasticity = 0.4 : o.ElasticityFalloff = 0 : o.Friction = 0.2     ' zCol_Metal
			Else
				o.Elasticity = 0.5 : o.Friction = 0.15                             ' zCol_Ramp
			End If
		Else
			o.Elasticity = phWB(i, 0) : o.Friction = phWB(i, 1)
			If i < 4 Then o.ElasticityFalloff = phWB(i, 2)
		End If
	Next
End Sub

Dim rsNext,rsCmd,rsPrev,rsAt,rsNow(12),rsBase(12),rsTo,rsGI,rsLastTick,rsLastLog,rsObj,rsFS
rsNext=0 : rsGI=8 : rsPrev="" : rsAt=0 : rsLastLog=0
rsTo=Array(78,63,13,0,4,19,0,510,630,390,660,7,100)
Sub RsTick()
    Dim k,u,lv,lvA,lvB,lvT
    If Not IsArray(rsObj) Then
        rsObj=Array(StudyShade,StudyCanopy,StudySpill,StudyFeet,StudyReturn)
        StudyShade.AddBlendMode=2 : StudyCanopy.AddBlendMode=2
        StudyShade.Opacity=100 : StudyCanopy.Opacity=100
        StudyShade.IntensityScale=0 : StudyCanopy.IntensityScale=0
        StudyShade.Color=RGB(1,1,1) : StudyCanopy.Color=RGB(1,1,1)
    End If

    u=1
    For k=0 To 12
        rsNow(k)=rsTo(k)
        If ckMode Mod 2=0 Then rsNow(k)=0
    Next
    StageLook
    fgAmt=rsNow(12)*.01
    If ckMode Mod 2=0 Then fgAmt=0
    lvA=bkLvl(0) : lvB=bkLvl(1) : lvT=bkLvl(2)
    If lvA<0 Then lvA=0
    If lvB<0 Then lvB=0
    If lvT<0 Then lvT=0
    For k=0 To 4
        lv=rsNow(k)
        If k<2 Then lv=lv*(.34+.66*(.52*lvA+.21*lvB+.27*lvT))
        If k=2 Or k=4 Then lv=lv*Sqr(.40*lvB+.60*lvT)
        If k=3 Then lv=lv*Sqr(lvA)
        lv=Round(lv,1)
        If k<2 Then
            If Abs(rsObj(k).IntensityScale-lv*.01)>.0005 Then rsObj(k).IntensityScale=lv*.01
        Else
            If Abs(rsObj(k).Opacity-lv)>.05 Then rsObj(k).Opacity=lv
        End If
    Next
    RsLower lvA
    ShoreDraw lvA,lvB
    If Not fgInit Then FgStart
    SrStep lvT
    FgDraw lvA,lvB,lvT
    If rsNow(5)>.01 Then
        KongRim.Color=srGel(srIndex) : KongRimArmL.Color=KongRim.Color : KongRimArmR.Color=KongRim.Color
        KongRim.Opacity=klPrevB+rsNow(5)*klGain*Sqr(lvT)*(1+.45*(stagePurple-1))*srEnergy : KongRimArmL.Opacity=KongRim.Opacity : KongRimArmR.Opacity=KongRim.Opacity
        KongLowL.Opacity=klPrevL+rsNow(5)*klGain*.34*Sqr(lvT)*(1-.34*srPulse) : KongLowLArmL.Opacity=KongLowL.Opacity : KongLowLArmR.Opacity=KongLowL.Opacity
    Else
        If ckMode=3 Then KongRim.Color=RGB(89,174,246) : KongRimArmL.Color=KongRim.Color : KongRimArmR.Color=KongRim.Color Else KongRim.Color=RGB(152,202,240) : KongRimArmL.Color=KongRim.Color : KongRimArmR.Color=KongRim.Color
        KongRim.Opacity=klPrevB : KongRimArmL.Opacity=KongRim.Opacity : KongRimArmR.Opacity=KongRim.Opacity
        KongLowL.Opacity=klPrevL : KongLowLArmL.Opacity=KongLowL.Opacity : KongLowLArmR.Opacity=KongLowL.Opacity
    End If
    If ckMode Mod 2=1 Then ClearRampEdges.BlendDisableLighting=.055*ckSweep+.01*rsNow(6)*lvB
    StageBrick lvB,lvT
    StageBack lvT
    CMDraw lvA,lvB,lvT
End Sub
Dim rsBulbs,rsOptics,rsThrows,rsList,rsLast(15),rsSource,rsMoved,rsSteps
Sub RsLower(ByVal ground)
    Dim j,light,s1,s2,aa,bb,spot,p,a
    If Not IsArray(rsBulbs) Then
        rsBulbs=Array(Beacon0,Beacon1,Beacon2,Beacon3,UpLamp0,UpLamp1)
        UpField0.Height=.08 : UpField1.Height=.08
        ' Same correction for every other light map that carries playfield print. Elevated optics keep their height.
        ForestArc.Height=.08 : ForestBow.Height=.08 : ForestCave.Height=.08 : ForestCenter.Height=.08 : ForestDoor.Height=.08 : ForestGrotto.Height=.08 : ForestLeaf.Height=.08
        ForestPit.Height=.08 : ForestPort.Height=.08 : ForestRight.Height=.08 : ForestRiver.Height=.08 : ForestSky.Height=.08 : ForestStar.Height=.08 : ForestWeave.Height=.08
        ReturnField.Height=.08 : ShoreReturn0.Height=.08 : ShoreReturn1.Height=.08 : ShoreSave.Height=.08 : ShoreWater.Height=.08
        PilotBrick.Height=.08 : StudySpill.Height=.08 : StudyFeet.Height=.08
        rsList=Array(ReturnGlass,ReturnField,UpOptic0,UpField0,UpOptic1,UpField1)
        For j=0 To 5
            rsBulbs(j).Visible=True
            rsBulbs(j).IntensityScale=0
            rsBulbs(j).State=1

            rsList(j).Visible=True
            rsList(j).Opacity=100
            rsList(j).IntensityScale=0
        Next
        For j=0 To 15 : rsLast(j)=-10 : Next
    End If
    s1=CDbl(PadLevel(164))/255 : s2=CDbl(PadLevel(165))/255

    For j=0 To 5
        If j<4 Then
            light=ground*rsNow(11)*.01
        ElseIf j=4 Then
            light=s1*rsNow(11)*.01
        Else
            light=s2*rsNow(11)*.01
        End If
        If j=0 Then p=ground*rsNow(7)*.01
        If j=1 Then p=ground*rsNow(8)*.01
        If j=2 Then p=s1*rsNow(9)*.01
        If j=3 Then p=s1*rsNow(10)*.01
        If j=4 Then p=s2*rsNow(9)*.01
        If j=5 Then p=s2*rsNow(10)*.01
        If Abs(rsLast(j)-light)>.001 Then
            rsBulbs(j).IntensityScale=light : rsLast(j)=light
        End If
        If Abs(rsLast(j+6)-p)>.001 Then
            rsList(j).IntensityScale=p : rsLast(j+6)=p
        End If
    Next
End Sub

' CinemaGI | KONG full-table lighting study. VPMU is the source of all lamp levels.
Dim fgArmL,fgArmR,fgMeshes,fgFields,fgRaw,fgFilt(14),fgTop(14),fgLast(35),fgTime,fgStep,fgOut,fgNext,fgInit,fgAmt,fgCh,fgWarm
fgInit=False : fgAmt=1 : fgNext=0
Sub FgStart()
    Dim i,o
    fgCh=Array(166,167,169,170,171,172,176,178,179,180,144,145,124,125,126)
    fgArmL=Array(ForestKeyArmL,ForestFillArmL,ForestToeArmL)
    fgArmR=Array(ForestKeyArmR,ForestFillArmR,ForestToeArmR)
    fgMeshes=Array(ForestKey,ForestFill,ForestToe,ForestWing,ForestWire,ForestFoot,ForestEdge)
    fgFields=Array(ForestAmber,ForestPlastic,ForestLeaf,ForestArc,PearlArc,ForestPit,PearlPit,ForestRiver,ForestWeave,ForestRight,PearlRight,ForestCave,PearlCave,ForestCenter,ForestSky,ForestDoor,ForestPort,PearlPort,ForestStar,PearlStar,ForestGrotto,ForestBow,PearlBow,ForestLine)
    ForestKey.Color=RGB(94,55,255) : ForestKeyArmL.Color=ForestKey.Color : ForestKeyArmR.Color=ForestKey.Color
    ForestFill.Color=RGB(177,207,228) : ForestFillArmL.Color=ForestFill.Color : ForestFillArmR.Color=ForestFill.Color
    ForestToe.Color=RGB(255,185,83) : ForestToeArmL.Color=ForestToe.Color : ForestToeArmR.Color=ForestToe.Color
    ForestWing.Color=RGB(214,219,255)
    ForestWire.Color=RGB(255,248,232)
    ForestFoot.Color=RGB(236,244,255)
    ForestEdge.Color=RGB(214,212,255)
    For Each o In fgFields
        o.IntensityScale=0 : o.Opacity=100 : o.Visible=True
    Next
    For i=0 To 35 : fgLast(i)=-20 : Next
    fgTime=GameTime : fgInit=True
End Sub
Sub FgCatch()
    Dim i,q
    If Not fgInit Then Exit Sub
    For i=0 To UBound(fgCh)
        q=CDbl(PadLevel(fgCh(i)))/255
        If q>fgTop(i) Then fgTop(i)=q
    Next
End Sub
Sub FgLevel(ByVal ix,ByVal f)
    If f<0 Then f=0
    f=f*fgAmt
    If ix<7 Then
        If f>1 Then f=1
        f=Int(Sqr(f)*1000+.5)*.1
        If Abs(fgLast(ix)-f)>.05 Then
            fgMeshes(ix).Opacity=f : fgLast(ix)=f
            If ix<3 Then fgArmL(ix).Opacity=f : fgArmR(ix).Opacity=f
        End If
    Else
        If f>7 Then f=7
        If Abs(fgLast(ix)-f)>.002 Or (f=0 And fgLast(ix)<>0) Then fgFields(ix-7).IntensityScale=f : fgLast(ix)=f
    End If
End Sub
Sub FgDraw(ByVal low,ByVal arch,ByVal top)
    Dim i,m,dt,tail,orb,hit,ring,pit,train,onL,onR,door,cave,river,wake,shade,glint,archway
    dt=GameTime-fgTime : fgTime=GameTime
    If dt<1 Then dt=1
    tail=Exp(-dt/69)
    For i=0 To UBound(fgCh)
        m=fgTop(i) : fgTop(i)=0
        If m>fgFilt(i) Then
            fgFilt(i)=m
        Else
            fgFilt(i)=m+(fgFilt(i)-m)*tail
            If fgFilt(i)<.002 Then fgFilt(i)=0
        End If
    Next
    hit=fgFilt(4) : pit=fgFilt(1) : train=fgFilt(6) : cave=fgFilt(5)
    onL=fgFilt(2) : onR=fgFilt(3)
    river=(fgFilt(7)+fgFilt(8)+fgFilt(9))/3
    ring=(fgFilt(10)+fgFilt(11))*.5
    orb=(fgFilt(12)+fgFilt(13)+fgFilt(14))/3
    wake=0 : If skPowered Then wake=1
    door=kgGOpt*(.62*hit+.23*ring+.15*orb+.32*mtStrike+.15*mtReturn)
    If door>1 Then door=1
    glint=.26*top+.22*arch+.32*onR+.12*onL+.32*hit+.23*train+.23*cave+.16*pit
    archway=.74*top+.26*arch
    FgLevel 0,klGain*(1.07*top*stagePurple*(1-.50*srFocus)+.33*train+.20*hit)*srEnergy
    FgLevel 1,klGain*(.065*top+.035*arch+.06*onR+.087*door)
    FgLevel 2,klGain*(.13*top+.28*door+.095*ring)
    FgLevel 3,.105*arch+.18*onL+.18*fgFilt(0)
    FgLevel 4,.14+1.19*glint
    FgLevel 5,.12+.64*low+.11*cave
    FgLevel 6,.042+.15*arch+.16*top+.18*onL+.19*fgFilt(0)
    FgLevel 7,2.30*archway+1.31*door+.36*train
    FgLevel 8,1.89*arch+.36*top+1.5*fgFilt(0)+.46*onL
    FgLevel 9,.87*top+.83*onR+.67*door
    FgLevel 10,.53*arch+.61*onL
    FgLevel 11,1.18*arch+.98*onL
    FgLevel 12,.59*top+1.28*pit+.36*fgFilt(0)
    FgLevel 13,1.76*top+2.1*pit
    FgLevel 14,.10*top+1.4*river
    FgLevel 15,.13*top+.26*pit+.08*wake
    FgLevel 16,.60*top+.83*train+.52*cave
    FgLevel 17,1.32*top+.70*train
    FgLevel 18,.54*low+.74*cave
    FgLevel 19,.95*low+.90*cave
    FgLevel 20,.09*top+.21*train+.15*orb
    FgLevel 21,.61*arch+.65*fgFilt(0)+.28*onL
    FgLevel 22,.12*top+.99*door
    FgLevel 23,.34*arch+.71*onL
    FgLevel 24,.50*arch+2.6*onL
    FgLevel 25,.21*top+.80*onR*(1+.10*stageCinema)
    FgLevel 26,.32*top+2.44*onR*(1-.22*stageCinema)
    FgLevel 27,.12*top+1.1*cave
    FgLevel 28,1.32*low
    FgLevel 29,1.59*low
    FgLevel 30,1.84*low
End Sub

' CinemaGI. Local light at the returns, save lens and apron.
Dim shRig,shOld(9),shNext,shReady,shPower,shBats
Sub ShoreLook()
    Dim o,j,tex
    If Not shReady Then
        shRig=Array(ShoreWell,ShoreApron,ShoreWater,ShoreEdge,ShoreSave,ShoreCatch,ShoreReturn0,ShoreReturn1,ShoreLens)
        shBats=Array(LFLogo,RFLogo,FlipperL2P,FlipperR2P)
        For j=0 To 8
            Set o=shRig(j)
            o.IntensityScale=0 : o.Opacity=100 : o.Visible=True
            If j=0 Or j=1 Or j=8 Then o.AddBlendMode=2 : o.Color=RGB(1,1,1)
            shOld(j)=-1
        Next
        shReady=True
    End If
    tex="williamsbatnoWblack"
    If ckMode Mod 2=1 Then tex="ShoreBat"
    For Each o In shBats
        o.Image=tex : o.BlendDisableLighting=0
    Next
    shOld(9)=-1
End Sub
Sub ShoreLevel(ByVal j,ByVal lv)
    lv=lv*shPower
    If Abs(lv-shOld(j))>.002 Or (lv=0 And shOld(j)<>0) Then
        shRig(j).IntensityScale=lv : shOld(j)=lv
    End If
End Sub
Sub ShoreDraw(ByVal low, ByVal arch)
    Dim saveLamp,leftLamp,rightLamp,l,j
    If Not shReady Then Exit Sub
    shPower=fgAmt
    saveLamp=ilGain*CDbl(PadLevel(18))/255
    leftLamp=(PadLevel(12)+PadLevel(14)+.4*PadLevel(13))/612
    rightLamp=(PadLevel(15)+PadLevel(17)+.4*PadLevel(16))/612
    ShoreLevel 0,.88
    ShoreLevel 1,.97-.16*low
    ShoreLevel 2,1.14*low*(1+.23*stageCinema)
    ShoreLevel 3,.65*low
    ShoreLevel 4,3.25*saveLamp*(1-.06*stageCinema)
    ShoreLevel 5,.67*saveLamp*(1-.72*stageCinema)
    ShoreLevel 6,1.03*leftLamp*ilGain
    ShoreLevel 7,1.03*rightLamp*ilGain
    ShoreLevel 8,1.23*ilStyle
    l=Round((.033+.093*low+.07*saveLamp*(1-.77*stageCinema))*shPower,3)
    If Abs(l-shOld(9))>.001 Then
        LFLogo.BlendDisableLighting=l : RFLogo.BlendDisableLighting=l
        FlipperL2P.BlendDisableLighting=l*.76 : FlipperR2P.BlendDisableLighting=l*.76
        shOld(9)=l
    End If
    ' SHORE_REPORT
End Sub

' Biplane on its post: a lightly damped spring on each axis.
' It keeps one steady rhythm while the swing shrinks, so it eases to rest.
' A full hit swings about 5 degrees. Object axes follow table axes after the model's 90/-45 import transform.
Const apW=27.2       ' rhythm, rad/s (about 4.3 swings a second)
Const apDamp=1.5     ' settling, 1/s. Higher comes to rest sooner.
Const apPeak=5       ' degrees at full strength
Dim apPos(1),apVel(1),apClock,apBusy,apLastAnalog
Dim apEnabled : apEnabled=True
apBusy=False : apLastAnalog=-100 : apClock=0
Sub KKPlaneOption(ByVal setting)
    Dim axis,ax,ay
    If apEnabled=(setting<>0) Then Exit Sub
    apEnabled=(setting<>0)
    For axis=0 To 1
        apPos(axis)=0 : apVel(axis)=0
    Next
    apBusy=False : apLastAnalog=-100
    Primitive046.ObjRotX=0 : Primitive046.ObjRotY=0
    ' Drain any cabinet reading retained while disabled before the next live frame.
    If apEnabled Then NudgeSensorStatus ax,ay
End Sub
Sub KKPlaneHit(ByVal side,ByVal fore)
    If Not apEnabled Then Exit Sub
    Dim axis,u,lim,amp,room
    For axis=0 To 1
        If axis=0 Then u=fore Else u=side
        If Abs(u)>1 Then u=Sgn(u)
        If Abs(u)>=.085 Then
            If Not apBusy Then apClock=GameTime : apBusy=True
            ' A hit may raise the swing to its own strength, never stack beyond it.
            lim=apPeak*u*u
            amp=Sqr(apPos(axis)*apPos(axis)+apVel(axis)*apVel(axis)/(apW*apW))
            If amp>lim Then lim=amp
            apVel(axis)=apVel(axis)+apPeak*apW*u*Abs(u)
            room=lim*lim-apPos(axis)*apPos(axis)
            If room<0 Then room=0
            room=apW*Sqr(room)
            If Abs(apVel(axis))>room Then apVel(axis)=Sgn(apVel(axis))*room
        End If
    Next
End Sub
Sub KKPlaneMove(ByVal tm)   ' exact for any frame length, so frame rate does not change the motion
    Dim axis,dt,e,c,s,p,v
    dt=(tm-apClock)*.001 : apClock=tm
    If dt<=0 Then Exit Sub
    If dt>5 Then dt=5
    e=Exp(-apDamp*dt) : c=Cos(apW*dt) : s=Sin(apW*dt)
    For axis=0 To 1
        p=apPos(axis) : v=apVel(axis)
        apPos(axis)=e*(p*c+(v+apDamp*p)/apW*s)
        apVel(axis)=e*(v*c-(apDamp*v+(apW*apW+apDamp*apDamp)*p)/apW*s)
    Next
End Sub
Sub KKPlaneFrame()
    Dim ax,ay,tm,axis
    tm=GameTime
    NudgeSensorStatus ax,ay
    KKSway tm,ax,ay
    If Not apEnabled Then Exit Sub
    If apBusy Then KKPlaneMove tm
    If tm-apLastAnalog>=55 Then
        If Abs(ax)>.05 Or Abs(ay)>.05 Then
            If Abs(ax)<=.05 Then ax=0
            If Abs(ay)<=.05 Then ay=0
            KKPlaneHit ax*8,ay*8
            apLastAnalog=tm
        End If
    End If
    If Not apBusy Then Exit Sub
    If Abs(apPos(0))+Abs(apPos(1))+(Abs(apVel(0))+Abs(apVel(1)))/apW<.01 Then
        apPos(0)=0 : apPos(1)=0 : apVel(0)=0 : apVel(1)=0 : apBusy=False
    End If
    Primitive046.ObjRotX=apPos(0) : Primitive046.ObjRotY=apPos(1)
End Sub

' The bronze gong and the train feel the same cabinet shake as the ball (sensor in m/s^2).
' Loose parts lag behind the cabinet, so each is driven opposite to its acceleration.
Const swGong=2900      ' deg/s^2 per m/s^2. True pendulum scale is 1837, raised so it reads from the flippers
Const swGongHeld=.3    ' share left when the latch holds it: a small shake, clear of the latch stops
Const swGongSide=.6    ' share of a sideways nudge that reaches the front-to-back hinge
Const swRollW=12       ' train: rocking on its long side, rad/s (1.9 a second)
Const swRollDamp=2
Const swRollGain=1000
Const swStick=1.25     ' m/s^2 the heavy car shrugs off. The shove breaks it loose, the aftershake does not
Const swSlideW=14      ' train: shuffling along its length
Const swSlideDamp=3
Const swSlideGain=900
Const swTrainX=826.4026
Dim swClock,swRoll,swRollV,swSlide,swSlideV,swBusy
swClock=-1 : swRoll=0 : swRollV=0 : swSlide=0 : swSlideV=0 : swBusy=False
Function KKLoose(ByVal a)
    KKLoose=0
    If Abs(a)>swStick Then KKLoose=a-swStick*Sgn(a)
End Function
Sub KKSway(ByVal tm,ByVal ax,ByVal ay)
    Dim dt,h,i,n,shake,g
    If swClock<0 Then swClock=tm
    dt=tm-swClock : swClock=tm
    If dt<=0 Then Exit Sub
    If dt>48 Then dt=48
    shake=(Abs(ax)>.05 Or Abs(ay)>.05)
    If Not shake Then ax=0 : ay=0
    ' Positive swing carries the lip away from the player. GbAdvance does the pendulum itself.
    g=swGong : If GongLatched Then g=g*swGongHeld
    If shake And Not ktTemple Then GongVel=GongVel+g*(.9724*ay-swGongSide*ax)*dt*.001
    ' The latch also soaks up the shake, so repeated nudges cannot make it chatter.
    If shake And GongLatched And Not ktTemple Then GongVel=GongVel*Exp(-.008*dt)
    ax=KKLoose(ax) : ay=KKLoose(ay) : shake=(ax<>0 Or ay<>0)
    If Not (shake Or swBusy) Then Exit Sub
    swBusy=True
    n=(dt+3)\4 : h=dt*.001/n
    For i=1 To n
        swRollV=swRollV+h*(swRollGain*(ay-.55*ax)-swRollW*swRollW*swRoll-2*swRollDamp*swRollV)
        swRoll=swRoll+h*swRollV
        swSlideV=swSlideV+h*(-swSlideGain*ax-swSlideW*swSlideW*swSlide-2*swSlideDamp*swSlideV)
        swSlide=swSlide+h*swSlideV
    Next
    If Not shake And Abs(swRoll)+Abs(swRollV)/swRollW<.02 And Abs(swSlide)+Abs(swSlideV)/swSlideW<.02 Then
        swRoll=0 : swRollV=0 : swSlide=0 : swSlideV=0 : swBusy=False
    End If
    ' Separate from RotX, which belongs to the dump.
    ' Eases toward about 5 degrees / 4 units instead of hitting a hard limit.
    PremiumTrain.ObjRotX=swRoll/Sqr(1+swRoll*swRoll/25) : PremiumTrain.X=swTrainX+swSlide/Sqr(1+swSlide*swSlide/16)
End Sub


' Stage cues. F12 Lighting gates these additions. SilkGrade applies the global limit.
Dim stageCinema,stagePurple,stagePrevious,stageLight,stageShade
stagePrevious=-1 : stageLight=-1 : stageShade=-1
Sub StageLook()
    stageCinema=ckMode Mod 2
    If stagePrevious=stageCinema Then Exit Sub
    If stagePrevious=-1 Then
        SrInit
        PilotBrick.IntensityScale=0 : PilotBrick.Opacity=100 : PilotBrick.Visible=True
        PilotOccl.IntensityScale=0 : PilotOccl.Opacity=100 : PilotOccl.Visible=True
        PilotOccl.AddBlendMode=2 : PilotOccl.Color=RGB(1,1,1)
    End If
    If stageCinema=1 Then
        ShoreSave.ImageA="PilotSaveTex" : ForestStar.ImageA="PilotStarTex"
    Else
        ShoreSave.ImageA="ShoreSaveTex" : ForestStar.ImageA="ForestStarTex"
    End If
    stagePurple=1+1.05*stageCinema
    stagePrevious=stageCinema
End Sub
Sub StageBrick(ByVal arch,ByVal top)
    Dim br,lv,shade
    br=.76*arch+.24*top
    If br>1 Then br=1
    br=br*br*(3-2*br)
    lv=stageCinema*br*.84
    shade=stageCinema*(1-br)
    If Abs(lv-stageLight)>.002 Or (lv=0 And stageLight<>0) Then PilotBrick.IntensityScale=lv : stageLight=lv
    If Abs(shade-stageShade)>.002 Or (shade=0 And stageShade<>0) Then PilotOccl.IntensityScale=shade : stageShade=shade
End Sub

Dim blReady,blLast,blClock,blLevel,blCrown
blReady=False : blClock=0 : blLast=-1 : blCrown=-1 : blLevel=0
Sub StageBack(ByVal top)
    Dim k,goal,e,drive,rise,tau,dt,accent,jack,advance
    If Not blReady Then
        BackPractical.IntensityScale=0 : BackPractical.State=1
        BackGold.Color=RGB(255,153,61) : BackGoldArmL.Color=BackGold.Color : BackGoldArmR.Color=BackGold.Color : BackGold.Opacity=0 : BackGoldArmL.Opacity=BackGold.Opacity : BackGoldArmR.Opacity=BackGold.Opacity
        CrownKey.Opacity=0 : CrownKeyArmL.Opacity=CrownKey.Opacity : CrownKeyArmR.Opacity=CrownKey.Opacity
        blClock=GameTime : blReady=True
    End If
    dt=GameTime-blClock : blClock=GameTime
    If dt<0 Then dt=0
    If dt>70 Then dt=70
    jack=CDbl(PadLevel(138))/255
    advance=CDbl(PadLevel(139))/255
    drive=.58*advance+.94*jack
    If drive>1 Then drive=1
    goal=.135*top+drive*(1-.135*top)
    If goal>blLevel Then tau=46 Else tau=235
    blLevel=goal+(blLevel-goal)*Exp(-dt/tau)
    If blLevel<.0004 Then blLevel=0
    e=blLevel*klGain*stageCinema*1.4
    If e>1.7 Then e=1.7
    If Abs(e-blLast)>.002 Or (e=0 And blLast<>0) Then
        BackPractical.IntensityScale=Round(e,3)
        k=e*.89
        If k>1 Then k=1
        BackGold.Opacity=Round(Sqr(k)*100,1) : BackGoldArmL.Opacity=BackGold.Opacity : BackGoldArmR.Opacity=BackGold.Opacity
        blLast=e
    End If
    e=top*klGain*stageCinema*.68*stagePurple*(1+.25*srFocus)*srEnergy
    If e>1 Then e=1
    If Abs(e-blCrown)>.002 Or (e=0 And blCrown<>0) Then
        CrownKey.Opacity=Round(Sqr(e)*100,1) : CrownKeyArmL.Opacity=CrownKey.Opacity : CrownKeyArmR.Opacity=CrownKey.Opacity
        blCrown=e
    End If
End Sub


Dim cmReady, cmValues(5), cmLastTime, cmChips
cmReady=False
Sub CMDraw(ByVal low,ByVal arch,ByVal top)
    Dim k,amt,raw,lightOn,fall,values,v,gleam
    If Not cmReady Then
        cmChips=Array(HighChrome,BendChrome,GoldChrome,FlightLip,FlightBay,FlightEntry)
        HighChrome.Color=RGB(255,251,243)
        BendChrome.Color=RGB(243,247,255)
        GoldChrome.Color=RGB(255,206,134)
        FlightLip.Color=RGB(212,205,255)
        FlightBay.Opacity=100 : FlightEntry.Opacity=100
        For k=0 To 5 : cmValues(k)=-1 : Next
        cmReady=True
    End If
    raw=CDbl(PadLevel(152))/255
    lightOn=.77*raw+.23*arch
    gleam=stageCinema*fgAmt
    values=Array(.83*lightOn+.23*fgFilt(3)+.15*fgFilt(4),.6*arch+.18*low+.32*fgFilt(2),.17*arch+.64*blLevel+.19*fgFilt(3),.28*arch+.13*top+.44*blLevel,1.07*lightOn+.88*blLevel,.91*arch+.35*fgFilt(2))
    For k=0 To 5
        v=values(k)*gleam
        If k<4 Then
            If v>1 Then v=1
            v=Round(100*Sqr(v),1)
            If v<>cmValues(k) Then cmChips(k).Opacity=v : cmValues(k)=v
        Else
            v=Round(v,3)
            If v<>cmValues(k) Then cmChips(k).IntensityScale=v : cmValues(k)=v
        End If
    Next
End Sub


' Stage rim | additional color is driven only by ROM levels in CinemaGI.
' Store rising edges on lamp updates so even a brief VPMU pulse survives a slow display frame.
Dim srAt,srPinkAt,srHot,srGong,srIndex,srGel(60),srFocus,srWall,srPulse,srEnergy
srAt=-10000 : srPinkAt=-10000 : srIndex=-1 : srWall=-1
srHot=False : srGong=False : srFocus=0 : srPulse=0 : srEnergy=1
Sub SrCatch()
    Dim j,g
    j=CDbl(PadLevel(138))/255
    g=CDbl(PadLevel(171))/255
    If stageCinema=1 Then
        If j>.28 And Not srHot Then
            If GameTime-srAt>1700 Then srAt=GameTime
        End If
        If g>.22 And Not srGong Then
            If GameTime-srPinkAt>430 Then srPinkAt=GameTime
        End If
    End If
    If j>.28 Then srHot=True
    If j<.1 Then srHot=False
    If g>.22 Then srGong=True
    If g<.09 Then srGong=False

End Sub
Function SrChannel(ByVal x,ByVal y,ByVal t)
    SrChannel=Int(.5+255*((1-t)*(x/255)^2.2+t*(y/255)^2.2)^(1/2.2))
End Function
Sub SrRamp(ByVal lo,ByVal hi,ByVal r0,ByVal g0,ByVal b0,ByVal r1,ByVal g1,ByVal b1)
    Dim k,u
    For k=lo To hi
        u=(k-lo)/(hi-lo)
        srGel(k)=RGB(SrChannel(r0,r1,u),SrChannel(g0,g1,u),SrChannel(b0,b1,u))
    Next
End Sub
Sub SrInit()
    SrRamp 0,4,102,56,255,172,62,255
    SrRamp 4,12,172,62,255,189,57,253
    SrRamp 12,30,189,57,253,255,49,225
    SrRamp 30,43,255,49,225,255,43,113
    SrRamp 43,60,255,43,113,255,87,17
    CrownSpill.Color=RGB(70,39,255) : CrownSpill.Opacity=0
End Sub
Sub SrStep(ByVal top)
    Dim tm,t,h,j,k,p,e
    tm=GameTime : t=tm-srAt : h=tm-srPinkAt
    If stageCinema=0 Then
        srAt=-10000 : srPinkAt=-10000
        srIndex=-1 : srPulse=0 : srFocus=0 : srEnergy=1
        If srWall<>0 Then CrownSpill.Opacity=0 : srWall=0
        Exit Sub
    End If
    j=0 : p=0
    If t>=0 And t<1700 Then
        If t<600 Then
            j=t*.1
        ElseIf t<1120 Then
            j=60
        Else
            j=60*(1-WxEase((t-1120)/580))
        End If
    End If
    If h>=0 And h<400 Then p=WxEase(h/34)*WxEase((400-h)/72)
    If j<9*p Then j=9*p
    k=Int(j+.5)
    srFocus=WxEase(k/9)*(1-WxEase((k-12)/40))
    srPulse=WxEase((k-6)/54)
    srEnergy=1-.15*srFocus-.11*srPulse
    If k<>srIndex Then
        ForestKey.Color=srGel(k) : ForestKeyArmL.Color=ForestKey.Color : ForestKeyArmR.Color=ForestKey.Color : CrownKey.Color=srGel(k) : CrownKeyArmL.Color=CrownKey.Color : CrownKeyArmR.Color=CrownKey.Color
        srIndex=k
    End If
    e=klGain*top*.64*(1-.50*srFocus-.96*srPulse)
    If e<0 Then e=0
    If Abs(e-srWall)>.002 Or (e=0 And srWall<>0) Then
        CrownSpill.Opacity=Round(Sqr(e)*100,1) : srWall=e
    End If
End Sub

' ==== Cabinet light ====
' Partial Cycles bake of the two inner side walls: one additive copy of both walls per lamp group (work\cabinet-light).
' GI walls follow bkLvl (the ROM strings after the table's own fades). Flash walls follow their ROM lamps.
' CinemaGI looks only. F12 "Cabinet Light" Off restores every colour and hides every layer.
Const CABN = 11
Dim cabRailInkLast,cabOn,cabGains,cabTex,cabRoom,cabReady,cabLive,cabWalls,cabSrc,cabGain,cabLv(11),cabOp(11),cabInk(11),cabAt,cabRail,cabBlade
cabRailInkLast=-1 : cabOn=2 : cabReady=False : cabLive=-1 : cabRail=-1 : cabBlade=-1
Sub CabOption(ByVal v) : cabOn=v : End Sub
' Side rails and lockdown bar: the red powder coat of The Walking Dead Remastered (PEandS1Ws MOD v2.0).
Dim cabCoat : cabCoat=0
Sub CabRailOption(ByVal v)
    cabCoat=v : cabRail=-1
    If v=1 Then PinCab_Rails.Material="Red_Powdercoat_TWD" Else PinCab_Rails.Material="MetalShiny"
    If cabLive<1 Then PinCab_Rails.Color=RGB(255,255,255)
End Sub
' Rail LEDs (same mod): a low steady glow whenever no chase is passing.
Sub CabLedBase(ByVal i)
    If kxOn=0 Then cabRailParts(i).Visible=False : Exit Sub
    cabRailParts(i).Color=RGB(255,240,220) : cabRailLastInk(i)=-1
    cabRailParts(i).Opacity=CInt(27*kxBright) : cabRailParts(i).Visible=True
End Sub
Sub CabLedAll()
    Dim i
    If Not IsArray(cabRailParts) Then cabRailActive(0)=True : SetCabRail 0,0
    For i=0 To 2*cabRailN-1
        If cabRailLastAlpha(i)=0 Then CabLedBase i
    Next
End Sub
Sub CabInit()
    Dim k
    cabWalls=Array(CabWallGI151, CabWallGI152, CabWallGI155, CabWallUpper155, CabWallF166, CabWallF167, CabWallF169, CabWallF170, CabWallF171, CabWallF172, CabWallF176, CabWallF179)
    cabSrc=Array(0,1,2,3,5,4,2,3,0,1,6,7)      ' GI: bkLvl index. Flash: kfLamps / kfCh index
    cabTex=Array("GI151", "GI152", "GI155", "Upper155", "F166", "F167", "F169", "F170", "F171", "F172", "F176", "F179")
    cabGains=Array(0,Array(0.303, 0.3598, 0.5303, 0.0068, 0.4584, 0.1668, 0.3776, 0.0495, 0.0858, 0.635, 0.0957, 0.8015),Array(0.0962, 0.1469, 0.1359, 0.0333, 0.2135, 0.1555, 0.2186, 0.0492, 0.1085, 0.2246, 0.1317, 0.2369))      ' peak light of each texture: wood, steel
    For k=0 To CABN : cabLv(k)=0 : cabOp(k)=0 : cabInk(k)=-1 : cabWalls(k).Opacity=0 : cabWalls(k).Visible=False : Next
    cabAt=GameTime : cabReady=True
End Sub
Sub CabTick()
    Dim k,j,goal,lv,dt,op,ink,live,g,q
    If Not bkReady Or Not IsArray(kfLamps) Then Exit Sub
    If Not cabReady Then CabInit
    live=0 : If (ckMode Mod 2)=1 Then live=cabOn
    dt=GameTime-cabAt : cabAt=GameTime
    If dt<0 Then dt=0
    If dt>80 Then dt=80
    If live<>cabLive Then
        cabLive=live : cabRail=-1 : cabRailInkLast=-1 : cabBlade=-1
        CabSteel.Visible=(live=2) : cabRoom=-1
        If live>0 Then
            cabGain=cabGains(live)
            For k=0 To CABN
                If live=2 Then cabWalls(k).Image="stl_" & cabTex(k) Else cabWalls(k).Image="cab_" & cabTex(k)
            Next
        Else
            For k=0 To CABN : cabWalls(k).Visible=False : cabWalls(k).Opacity=0 : cabOp(k)=0 : cabLv(k)=0 : Next
            PinCab_Rails.Color=RGB(255,255,255) : PinCab_Blades.Color=RGB(255,255,255)
        End If
    End If
    If live=0 Then Exit Sub
    For k=0 To CABN
        j=cabSrc(k)
        If k<4 Then
            lv=bkLvl(j) : ink=CLng(bkLayers(j).Color)
        Else
            goal=CDbl(PadLevel(kfCh(j)))/255 : ink=CLng(kfLamps(j).Color)
            If goal>cabLv(k) Then lv=goal+(cabLv(k)-goal)*Exp(-dt/18) Else lv=goal+(cabLv(k)-goal)*Exp(-dt/110)
            If lv<.003 Then lv=0
        End If
        cabLv(k)=lv
        ' additive alpha is squared, as in BkTick. The textures are normalised, so the peak goes in here.
        op=Int(Sqr(lv*cabGain(k))*1000+.5)*.1
        If op<>cabOp(k) Then
            cabWalls(k).Opacity=op
            If op>0 And cabOp(k)<=0 Then cabWalls(k).Visible=True
            If op<=0 Then cabWalls(k).Visible=False
            cabOp(k)=op
        End If
        If ink<>cabInk(k) Then cabWalls(k).Color=ink : cabInk(k)=ink
    Next
    ' Steel blades: the baked room reflection follows the day/night slider (the table's own 33 = full).
    If live=2 Then
        g=Table1.NightDay/33
        If g>1.4 Then g=1.4
        q=Int(38.0*(.15+.85*g)^(1/2.2)+.5)
        If q>255 Then q=255
        If q<>cabRoom Then cabRoom=q : CabSteel.Color=RGB(q,q,q)
    End If
    ' Rails: the dark tint of the D&D cabinet, lifted a little by the GI. Walls and back panel: less room light, upper GI brings the panel back.
    g=(bkLvl(0)+bkLvl(1)+bkLvl(2))/3
    q=Int(20*g+.5)
    If q<>cabRail Then cabRail=q
    If cabRail=q And cabRailInkLast<>q+100*cabCoat Then
        cabRailInkLast=q+100*cabCoat
        If cabCoat=1 Then PinCab_Rails.Color=RGB(126+3*q,126+3*q,126+3*q) Else PinCab_Rails.Color=RGB(46+q,45+q,55+Int(1.1*q))
    End If
    q=Int(95*bkLvl(3)+.5)
    If q<>cabBlade Then cabBlade=q : PinCab_Blades.Color=RGB(150+q,150+q,158+Int(.92*q))
End Sub

' Kong Island Premium. VPMU owns all seven added outputs.
' 24/25/26 are level callbacks from core.vbs, normalized through UseVPMModSol.
Dim pmBody,pmLeft,pmRight,pmAll,pmWant(2),pmNow(2),pmMoving,pmStamp,pmReady
Dim pmDivert,pmDump,pmFork,pmWaiting,pmTrainAt,pmBlade,pmBladeGoal,pmReleased,pmLamp,pmTrace
SolCallback(13)="PMGongLatch"
SolCallback(17)="PMGongMain"
SolCallback(16)="PMBranch"
SolOnAboveZero(16) = True          ' lock diverter stays open through the low-power hold (UseVPMModSol = 2)
SolCallback(20)="PMTip"
SolOnAboveZero(20) = True          ' train stays tipped through the low-power hold (UseVPMModSol = 2)
SolModCallback(24)="PMTorso"
SolModCallback(25)="PMShoulderL"
SolModCallback(26)="PMShoulderR"

' Premium backpanel. ChangedLamps feeds four independent PWM levels.
Dim bpFloor,bpRear,bpBulbs,bpWanted(3),bpHigh(3),bpValue(3),bpDirty,bpStyle,bpBake
Sub BPInit
    Dim bulb
    bpFloor=Array(BPField156,BPField174,BPField175,BPField177)
    bpRear=Array(BPWall156,BPWall174,BPWall175,BPWall177)
    bpBulbs=Array(BP156Lamp0,BP174Lamp0,BP175Lamp0,BP177Lamp0,BP156Lamp1)
    For Each bulb In bpBulbs
        bulb.IntensityScale=0 : bulb.State=1
    Next
    bpDirty=True : bpBake=-1
End Sub
Sub BPInput(ByVal ix,ByVal level)
    bpWanted(ix)=level/255
    ' Hold pulses shorter than a video frame until the next render.
    If bpWanted(ix)>bpHigh(ix) Then bpHigh(ix)=bpWanted(ix)
    bpDirty=True
End Sub
Sub BPDraw(ByVal ms)
    Dim ix,v,changed,spill,prefix,decay,force
    force=(bpStyle<>ktTemple Or bpBake<>bkOn)
    If force Then
        bpStyle=ktTemple : bpBake=bkOn
        If ktTemple Then prefix="Temple" Else prefix="Bronze"
        BPField156.ImageA=prefix & "BP156"
        BPField174.ImageA=prefix & "BP174"
        BPField175.ImageA=prefix & "BP175"
        BPField177.ImageA=prefix & "BP177"
    End If
    bpDirty=False
    For ix=0 To 3
        v=bpWanted(ix)
        If bpHigh(ix)>v Then v=bpHigh(ix)
        bpHigh(ix)=0
        If bpValue(ix)>v Then
            If ix=0 Then decay=ms/80 Else decay=ms/42
            If bpValue(ix)-decay>v Then v=bpValue(ix)-decay
        End If
        If v<>bpWanted(ix) Then bpDirty=True
        If force Or v<>bpValue(ix) Then
            bpValue(ix)=v
            bpBulbs(ix).IntensityScale=v
            If ix=0 Then BP156Lamp1.IntensityScale=v
            spill=0
            If bkOn=1 Then spill=v
            bpFloor(ix).Opacity=CInt(100*spill)
            bpRear(ix).Opacity=74*spill
            Select Case ix
            Case 1
                BPSpot174.Opacity=72*v
                BPSpot174ArmL.Opacity=72*v
                BPSpot174ArmR.Opacity=72*v
            Case 2
                BPSpot175.Opacity=66*v
                BPSpot175ArmL.Opacity=66*v
                BPSpot175ArmR.Opacity=66*v
            End Select
        End If
    Next
End Sub
' Biplane sign (sheet part -84) on top of the biplane ramp. Lamp 139 = BIPLANE star, lamp 138 = SUPER JACKPOT.
' ISLAND JACKPOT sign (part -81) over the left ramp. Lamp 136 = its arrow.
Dim bsWant(2),bsHigh(2),bsNow(2),bsDirty : bsDirty=True
Sub BSInput(ByVal ix,ByVal level)
    bsWant(ix)=level/255
    ' Hold pulses shorter than a video frame until the next render.
    If bsWant(ix)>bsHigh(ix) Then bsHigh(ix)=bsWant(ix)
    bsDirty=True
End Sub
Sub BSDraw(ByVal ms)
    Dim ix,v
    bsDirty=False
    For ix=0 To 2
        v=bsWant(ix)
        If bsHigh(ix)>v Then v=bsHigh(ix)
        bsHigh(ix)=0
        If bsNow(ix)-ms/60>v Then v=bsNow(ix)-ms/60
        If v<>bsWant(ix) Then bsDirty=True
        bsNow(ix)=v
    Next
    BiplaneSignLit139.Opacity=100*bsNow(0)
    BiplaneSignLit138.Opacity=100*bsNow(1)
    IslandJackpotLit136.Opacity=100*bsNow(2)
End Sub
' End Premium backpanel

Sub PMStart
    BPInit
    pmTrace=False
    pmBody=Array(Primitive024,KongLowL,KongLowR,KongRim,ForestKey,ForestFill,ForestToe,BackGold,CrownKey,BPSpot174,BPSpot175)
    pmLeft=Array(KongArmL,KongLowLArmL,KongLowRArmL,KongRimArmL,ForestKeyArmL,ForestFillArmL,ForestToeArmL,BackGoldArmL,CrownKeyArmL,BPSpot174ArmL,BPSpot175ArmL)
    pmRight=Array(KongArmR,KongLowLArmR,KongLowRArmR,KongRimArmR,ForestKeyArmR,ForestFillArmR,ForestToeArmR,BackGoldArmR,CrownKeyArmR,BPSpot174ArmR,BPSpot175ArmR)
    pmAll=Array(Primitive024,KongArmL,KongArmR,KongLowL,KongLowR,KongRim,KongLowLArmL,KongLowRArmL,KongRimArmL,KongLowLArmR,KongLowRArmR,KongRimArmR,ForestKey,ForestFill,ForestToe,BackGold,CrownKey,ForestKeyArmL,ForestFillArmL,ForestToeArmL,BackGoldArmL,CrownKeyArmL,ForestKeyArmR,ForestFillArmR,ForestToeArmR,BackGoldArmR,CrownKeyArmR,BPSpot174,BPSpot175,BPSpot174ArmL,BPSpot175ArmL,BPSpot174ArmR,BPSpot175ArmR)
    pmWant(0)=5 : pmNow(0)=5
    pmWant(1)=90 : pmNow(1)=90
    pmWant(2)=90 : pmNow(2)=90
    pmStamp=GameTime : pmMoving=False : pmDivert=False : pmDump=False
    pmTrainAt=-1 : pmFork=False : pmWaiting=False : pmReleased=False
    FreeFork.Collidable=False : FreeLeft.Collidable=True : FreeCar.Collidable=True
    pmBlade=-34 : pmBladeGoal=-34 : pmLamp=-1
    pmReady=True
End Sub
Function PMClamp(ByVal x)
    If x<0 Then x=0
    If x>1 Then x=1
    PMClamp=x
End Function
Function PMEase(ByVal x)
    x=PMClamp(x) : PMEase=x*x*(3-2*x)
End Function
Function PMStep(ByVal x,ByVal dest,ByVal stepSize)
    If Abs(x-dest)<=stepSize Then PMStep=dest Else PMStep=x+Sgn(dest-x)*stepSize
End Function
Sub PMServo(ByVal n,ByVal level)
    Dim raw
    If Not pmReady Or level<=0 Then Exit Sub
    raw=level*255
    If pmTrace Then Debug.Print "KONG servo " & (24+n) & " " & Round(raw,2)
    ' Stern's calibration screen shows opposite directions for the two shoulder horns.
    ' The raw stops below are the examples in the manual. Travel in degrees is provisional.
    Select Case n
        Case 0 : kaRest(0)=2+34*PMClamp((232-raw)/99)
        Case 1 : kaRest(1)=43+74*PMClamp((248-raw)/120)
        Case 2 : kaRest(2)=71+77*PMClamp((raw-135)/101)
    End Select
    ' The first level is the rest position. Any other level means the game is moving Kong itself.
    If kaFirst(n)<0 Then
        kaFirst(n)=raw
    ElseIf Abs(raw-kaFirst(n))>2 Then
        kaLive=True
    End If
    If kaLive Or (kaPunchAt<0 And Not kaShaking) Then pmWant(n)=kaRest(n) : pmMoving=True
End Sub

' Kong's scripted moves. VPMU 1.3.0 and older pass only the rest position at start-up, so the two moves
' below stand in for the game's own. They switch off for good once real motor levels arrive (VPMU 1.4.0).
' Punch: when the train dumps two or more balls, he winds up and strikes, and the car tips as the arm lands.
' Shake: on the "select island scene" screen he turns and shakes his left arm in bursts.
Const KongMoves = True               ' False = Kong stays still and the train tips at once
Const KATipDelay = 600               ' ms from the dump coil to the car starting to lift
Dim kaRest(2),kaFirst(2),kaLive,kaPunchAt,kaTipDue,kaCoil,kaShaking,kaShakeAt,kaHeld,kaSame,kaOdd,kaLast,kaPulsed
kaRest(0)=5 : kaRest(1)=90 : kaRest(2)=90
kaFirst(0)=-1 : kaFirst(1)=-1 : kaFirst(2)=-1
kaLive=False : kaPunchAt=-1 : kaTipDue=-1 : kaCoil=False : kaShaking=False : kaHeld=-1 : kaSame=-1 : kaOdd=-1 : kaLast=-1 : kaPulsed=False
Sub KAPose(ByVal torso,ByVal arm)
    If pmWant(0)<>torso Or pmWant(1)<>arm Then pmWant(0)=torso : pmWant(1)=arm : pmMoving=True
End Sub
Function KAInCar
    Dim b
    KAInCar=0
    For Each b In gBOT
        If b.X>600 And b.X<835 And b.Y>390 And b.Y<500 And b.Z>90 And b.Z<160 Then KAInCar=KAInCar+1
    Next
End Function
' The dump coil comes here first. True = the punch has it, and tips the car when the arm lands.
Function KATakesTip(ByVal state)
    KATakesTip=False
    If kaTipDue>=0 Then
        kaCoil=CBool(state) : KATakesTip=True
    ElseIf CBool(state) And KongMoves And Not kaLive And pmTrainAt<0 Then
        If KAInCar>=2 Then
            kaPunchAt=GameTime : kaTipDue=GameTime+KATipDelay : kaCoil=True : kaShaking=False
            KATakesTip=True
        End If
    End If
End Function
' The scene select screen: a ball held in the gong VUK while the inserts all pulse at one level.
Function KASelecting(ByVal nowMs)
    Dim n,v,same
    KASelecting=False
    If Kicker1.BallCntOver=0 Then kaHeld=-1 : kaSame=-1 : kaOdd=-1 : Exit Function
    If kaHeld<0 Then kaHeld=nowMs
    v=CLng(PadLevel(59)) : same=True
    For Each n In Array(64,73,84,91,99,105,116)
        If CLng(PadLevel(n))<>v Then same=False : Exit For
    Next
    If same Then
        If kaSame<0 Then kaSame=nowMs : kaPulsed=False : kaLast=v
        If v<>kaLast Then kaPulsed=True : kaLast=v
        kaOdd=-1
    Else
        If kaOdd<0 Then kaOdd=nowMs
        If nowMs-kaOdd>250 Or Not kaShaking Then kaSame=-1
    End If
    KASelecting=(kaSame>=0 And kaPulsed And nowMs-kaSame>500 And nowMs-kaHeld>2000)
End Function
Sub KAFrame(ByVal nowMs)
    Dim age,k
    If kaTipDue>=0 And nowMs>=kaTipDue Then
        kaTipDue=-1
        PMTipNow True
        If Not kaCoil Then PMTipNow False
    End If
    If Not KongMoves Then Exit Sub
    If kaLive Then kaPunchAt=-1 : kaShaking=False : Exit Sub
    If kaPunchAt>=0 Then
        age=nowMs-kaPunchAt
        If age<170 Then
            KAPose 22,72                 ' arm drops back
        ElseIf age<410 Then
            KAPose 2,117                 ' winds up, facing out
        ElseIf age<1700 Then
            KAPose 36,43                 ' strikes across the car and holds
        Else
            kaPunchAt=-1 : KAPose kaRest(0),kaRest(1)
        End If
        Exit Sub
    End If
    If KASelecting(nowMs) Then
        If Not kaShaking Then kaShaking=True : kaShakeAt=nowMs
        age=(nowMs-kaShakeAt) Mod 3000
        If age>=300 And age<1300 Then
            k=Int((age-300)/100)
            If k Mod 2=0 Then KAPose 36,96 Else KAPose 36,72
        Else
            KAPose 36,76
        End If
    ElseIf kaShaking Then
        kaShaking=False : KAPose kaRest(0),kaRest(1)
    End If
End Sub
Sub PMTorso(ByVal level) : PMServo 0,level : End Sub
Sub PMShoulderL(ByVal level) : PMServo 1,level : End Sub
Sub PMShoulderR(ByVal level) : PMServo 2,level : End Sub
Sub PMMove(ByVal dt)
    Dim n,stepSize,nextPos,p
    pmMoving=False
    For n=0 To 2
        If pmNow(n)<>pmWant(n) Then
            stepSize=dt*.26
            If n=0 Then stepSize=dt*.14
            nextPos=PMStep(pmNow(n),pmWant(n),stepSize)
            ' The source shoulder bearings are coaxial on local X. VPX applies
            ' local RotX before ObjRotZ, so all three pieces inherit body yaw.
            Select Case n
                Case 0
                    For Each p In pmAll : p.ObjRotZ=nextPos : Next
                Case 1
                    For Each p In pmLeft : p.RotX=nextPos : Next
                Case 2
                    For Each p In pmRight : p.RotX=nextPos : Next
            End Select
            pmNow(n)=nextPos
            If nextPos<>pmWant(n) Then pmMoving=True
        End If
    Next
End Sub
' The two outputs overlap. The main coil withdraws the stop. If the
' latch releases first it catches the retracted stop. If the main drops
' first while the latch is still released the stop springs back up.
Dim pmLatchDrive,pmGongDrive
Sub PMGongLatch(ByVal state)
    pmLatchDrive=CBool(state)
    PMGongState
End Sub
Sub PMGongMain(ByVal state)
    pmGongDrive=CBool(state)
    PMGongState
End Sub
Sub PMGongState
    If pmGongDrive Then
        If Not GongLatched Then Exit Sub
        GongLatched=False : GongBlock.IsDropped=True
        PlaySoundAt "DropTarget_Down",GongDisc
    ElseIf pmLatchDrive Then
        If GongLatched Then Exit Sub
        GongLatched=True : GongBlock.IsDropped=False
        If GongAng>3 Then GongVel=-120
        PlaySoundAt "DropTarget_Up",GongDisc
    End If
End Sub
Sub GongBlock_Hit
    Dim strength
    If Not GongLatched Then Exit Sub
    If gbLastId=ActiveBall.ID And GameTime-gbLastHit<95 Then Exit Sub
    gbLastHit=GameTime : gbLastId=ActiveBall.ID
    strength=PMClamp(.2+Sqr(ActiveBall.VelX^2+ActiveBall.VelY^2)/55)
    GongVel=60+160*strength : mtStrike=strength
    KGIGongStrike strength : vpmTimer.PulseSw 67
    PlaySoundAt "Metal_Touch_4",GongDisc
End Sub

' Only the fork contacts change. Wait while the ball is over the moving
' blade. The two permanent branches stay live for balls beyond the fork.
Sub PMArm
    Dim b,wanted
    wanted=(pmDivert And pmTrainAt<0)
    pmWaiting=False
    If wanted=pmFork Then Exit Sub
    For Each b In gBOT
        If b.Z>=102 And b.Z<150 And b.Y<170 And b.X>355 And b.X<590 Then
            pmWaiting=True : PMClock.Enabled=True
            Exit Sub
        End If
    Next
    pmFork=wanted
    FreeLeft.Collidable=Not pmFork
    FreeFork.Collidable=pmFork
    If pmFork Then pmBladeGoal=35 Else pmBladeGoal=-34
    PlaySoundAt "Gate_1",PremiumBlade
End Sub
Sub PMBranch(ByVal state)
    If Not pmReady Then Exit Sub
    pmDivert=CBool(state) : PMArm
End Sub
Sub FreeEntry_Hit
    KTEnter 59,"ramp"
    If pmTrace Then Debug.Print "TRAIN enter " & GameTime & " " & ActiveBall.ID
End Sub
Sub FreeEntry_UnHit : KTExit 59 : End Sub
Sub FreeLock_Hit
    KTEnter 60,""
    If pmTrace Then Debug.Print "TRAIN lock " & GameTime & " " & ActiveBall.ID
    PlaySoundAt "Saucer_Enter_1",PremiumTrain
End Sub
Sub FreeLock_UnHit
    KTExit 60
    If pmTrace Then Debug.Print "TRAIN clear " & GameTime & " " & ActiveBall.ID
End Sub
Sub PMTip(ByVal state)
    If Not pmReady Then Exit Sub
    If KATakesTip(state) Then Exit Sub
    PMTipNow state
End Sub
Sub PMTipNow(ByVal state)
    If pmDump And Not state And pmTrainAt>=0 Then
        If GameTime-pmTrainAt>510 Then pmTrainAt=GameTime-510
    End If
    pmDump=CBool(state)
    If pmDump And pmTrainAt<0 Then
        pmTrainAt=GameTime : PMArm
        PlaySoundAt "DropTarget_Down",PremiumTrain
        CKCue "return",.8
    End If
    PMClock.Enabled=True
End Sub
' Train dump: the car lifts on its right-end hinge (the primitive's origin), left end up,
' turning about its own front-to-back axis (RotY). It used to roll on its long axis (RotX),
' tipping toward the player. PMTipDeg is the lift in degrees; its sign sets the direction.
Const PMTipDeg = 60
' The train is a live, sloped VPX trough with a fixed end stop. VPX cannot tilt a
' ramp in play, so when the dump starts the balls in the car are carried by script:
' they rise with the car about its hinge, slide down its floor toward the open right
' end as the slope grows, and are let go at the lip with the speed they reached, to
' fall out under normal physics. The floor and end stop are off while the car is up.
' Wait for the opening to clear before restoring them.
Const PMSlideG = .011                ' VPU/ms^2 along the floor when upright (gravity, rolling ball)
Const PMHx = 826.4026, PMHy = 465.2208, PMHz = 78   ' the hinge: the car's origin
Const PMUx = -.9903, PMUy = -.1392   ' level direction from the hinge to the car's left end
Const PMLip = -12                    ' a ball is let go once its centre passes this far beyond the hinge
Dim pmRideBall(5),pmA(5),pmB(5),pmC(5),pmV(5),pmRideN,pmRideAt
pmRideN=0
Sub PMRideStart
    Dim i,j,b,dx,dy,k
    pmRideN=0 : pmRideAt=GameTime
    For i=0 To UBound(gBOT)
        Set b=gBOT(i)
        If b.X>600 And b.X<835 And b.Y>390 And b.Y<500 And b.Z>90 And b.Z<160 Then
            dx=b.X-PMHx : dy=b.Y-PMHy
            ' Keep them ordered from the hinge outward, so each waits behind the one ahead.
            j=pmRideN
            Do While j>0
                If pmA(j-1)<=dx*PMUx+dy*PMUy Then Exit Do
                pmRideBall(j)=pmRideBall(j-1) : pmA(j)=pmA(j-1) : pmB(j)=pmB(j-1) : pmC(j)=pmC(j-1)
                j=j-1
            Loop
            pmRideBall(j)=i : pmA(j)=dx*PMUx+dy*PMUy : pmB(j)=b.Z-PMHz : pmC(j)=-dx*PMUy+dy*PMUx
            pmRideN=pmRideN+1
        End If
    Next
    For k=0 To pmRideN-1 : pmV(k)=0 : Next
    FreeCar.Collidable=False : FreeStop.Collidable=False
    If pmTrace Then Debug.Print "TRAIN ride " & pmRideN & " " & GameTime
End Sub
Sub PMRide(ByVal deg)
    Dim n,b,dt,t,co,si,lim,along,v
    If pmRideN=0 Then Exit Sub
    dt=GameTime-pmRideAt : pmRideAt=GameTime
    If dt>40 Then dt=40
    t=deg*.01745329 : co=Cos(t) : si=Sin(t)
    lim=-1E9
    For n=0 To pmRideN-1
        If pmRideBall(n)>=0 Then
            Set b=gBOT(pmRideBall(n))
            pmV(n)=pmV(n)+PMSlideG*si*dt
            pmA(n)=pmA(n)-pmV(n)*dt
            If pmA(n)<lim+50 Then
                pmA(n)=lim+50
                If pmV(n)>pmV(n-1) Then pmV(n)=pmV(n-1)
            End If
            along=pmA(n)*co-pmB(n)*si
            b.X=PMHx+along*PMUx-pmC(n)*PMUy
            b.Y=PMHy+along*PMUy+pmC(n)*PMUx
            b.Z=PMHz+pmA(n)*si+pmB(n)*co
            If pmA(n)<PMLip Then
                ' Out of the end, down the slope: velocity in VPU per 10 ms.
                v=pmV(n)*10
                b.VelX=-PMUx*co*v : b.VelY=-PMUy*co*v : b.VelZ=-si*v
                pmRideBall(n)=-1 : lim=-1E9
                If pmTrace Then Debug.Print "TRAIN out " & n & " " & GameTime
            Else
                b.VelX=0 : b.VelY=0 : b.VelZ=0
                lim=pmA(n)
            End If
        End If
    Next
End Sub
Function PMOpenArea
    Dim b
    PMOpenArea=True
    For Each b In gBOT
        If b.X>610 And b.X<850 And b.Y>365 And b.Y<520 And b.Z>55 And b.Z<175 Then
            PMOpenArea=False : Exit Function
        End If
    Next
End Function
Sub PMClock_Timer
    Dim age
    If pmWaiting Then PMArm
    If pmTrainAt>=0 Then
        age=GameTime-pmTrainAt
        If Not pmReleased Then
            PMRideStart : pmReleased=True
        End If
        If age<310 Then
            PremiumTrain.RotY=PMTipDeg*PMEase(age/310)
        ElseIf age<510 Or pmDump Then
            PremiumTrain.RotY=PMTipDeg
            If age>510 Then pmTrainAt=GameTime-510
        ElseIf age>=920 And PMOpenArea() Then
            FreeCar.Collidable=True : FreeStop.Collidable=True : pmReleased=False : pmRideN=0
            PremiumTrain.RotY=0 : pmTrainAt=-1 : PMArm
            If pmTrace Then Debug.Print "TRAIN closed " & GameTime
            PlaySoundAt "Gate_2",PremiumTrain
        Else
            PremiumTrain.RotY=PMTipDeg*(1-PMEase((age-510)/410))
        End If
        PMRide PremiumTrain.RotY
    End If
    PMClock.Enabled=(pmWaiting Or (pmTrainAt>=0 And Not (pmDump And pmReleased And GameTime-pmTrainAt>=510 And PMOpenArea())))
End Sub
Sub PMFrame
    Dim nowMs,dt,flash
    If Not pmReady Then Exit Sub
    nowMs=GameTime : dt=nowMs-pmStamp : pmStamp=nowMs
    If dt<1 Then Exit Sub
    If dt>45 Then dt=45
    If bpDirty Or bpStyle<>ktTemple Or bpBake<>bkOn Then BPDraw dt
    If bsDirty Then BSDraw dt
    KAFrame nowMs
    If pmMoving Then PMMove dt
    If pmBlade<>pmBladeGoal Then
        pmBlade=PMStep(pmBlade,pmBladeGoal,dt*1.15)
        PremiumBlade.RotZ=pmBlade
    End If
    flash=CLng(PadLevel(176))
    If pmLamp<>flash Then
        PremiumTrain.BlendDisableLighting=.07+.68*flash/255
        pmLamp=flash
    End If
End Sub

