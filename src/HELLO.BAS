$Debug
$Color:32

Const GAME_VERSION$ = "7.37"
Const MAX_FILES = 10240
Const MAX_CAREER_YEARS = 15
Const MAX_CONFERENCES = 40
Const MAX_SCHED_STATS = 120
Const MAX_SCHEDULE_GAMES = 5000
Const MAX_TOURNAMENT_GAMES = 200
Const MAX_TEAMS = 1000
'optimium = 1048576 (but slows code)
Const TEAMS_PER_DIV_COL = 15
Const DIVS_PER_CONFERENCE = 2
Const TEAMS_PER_CONFERENCE = 30

Const TEAMS_PER_DIV_PRO = 10
Const DIVS_PER_LEAGUE = 4
Const TEAMS_PER_LEAGUE = 40

Const SCHEDULE_SIZE_BYTES = 56
Const LAST_COL = 80
Const LAST_ROW = 30
Const SCHED_ENTRIES_PER_SCREEN = 25
Const MAX_PBP_LINES = 4

'Constants for Halftime Stat Output
Const DASH_L = 20 ' column: left team -
Const DASH_R = 55 ' column: right team -
Const LBL_MID = 40 ' column: center (labels)
Const FDASH_L = 18 ' column: left team - (file)
Const FDASH_R = 52 ' column: right team - (file)
Const FLBL_MID = 34 ' column: center (labels) (file)

'Average yards per play  = 5.3 to 5.8 depending on team
'Const AVG_YDS_PER_PLAY = 5.5
'What fraction of a yard is close enough to be "across the line"
Const YDS_TOLERANCE! = 0.05

'Adjust these to change the frequency
'of penalties being called on special teams
Const AVG_KICK_DIST = 60
Const BLOCK_THRESHOLD_NFL = 55
Const BLOCK_THRESHOLD_COLLEGE = 48
Const PK_PENALTY_THRESHOLD = 3
Const PR_PENALTY_THRESHOLD = 950
Const KO_PENALTY_THRESHOLD = 775

DefInt A-Z

' General purpose
'$Include: 'KeyInput.bi'
'$Include: 'QPProEqu.bi'
'$Include: 'StringManip.bi'
'$Include: 'QBWRITE.bi'

' For Utils
'$Include: 'BoxRoutines.bi'
'$Include: 'FileTeamSelection.bi'
'$Include: 'Variables.bi'
Dim Shared runOOB


Dim Shared qbTally(1, 2)


'$Include: 'MainRoutines.bi'
'$Include: 'TITLE.bi'

' For Game
'$Include: 'GameRoutines.bi'

On Error GoTo Errhandler

'----------------------------------------
'          READ IN ALL DATA
'----------------------------------------
'Defaults for Event Settings
Data 5,9,3,99,3,99,3,299,4,3,0,0,0
For X = 1 To 13:
    Read eventSettings(X)
Next

Data RUSHING ATTEMPTS,RUSHING YARDS,RUSHING TOUCHDOWNS,RUSHING AVERAGE,LONGEST RUN
Data RECEPTIONS,RECEIVING YARDS,RECEIVING TOUCHDOWNS,RECEIVING AVERAGE,LONGEST CATCH
Data PASS ATTEMPTS,PASS COMPLETIONS,PASSING TOUCHDOWNS,HAD INTERCEPTED,PASSING YARDS
Data COMPLETION PCT.,PASSER RATING,LONGEST PASS,TOTAL YARDS,SCORING (NON-KICKER)
Data SCORING (KICKERS),TOTAL SCORING,KICKOFF RETURNS,KICKOFF YARDS,KICKOFF TOUCHDOWNS
Data KICKOFF RETURN AVERAGE,LONGEST KO RETURN,PUNT RETURNS,PUNT RETURN YARDS
Data PUNT RETURN TOUCHDOWNS,PUNT RETURN AVERAGE,LONGEST PUNT RETURN,PUNTS
Data PUNTING YARDS,PUNTING AVERAGE,FIELD GOALS MADE,FIELD GOALS ATTEMPTED
Data FIELD GOAL %,LONGEST FIELD GOAL,POINT AFTER MADE,POINT AFTER ATTEMPTS,PAT%
Data INTERCEPTIONS,INTERCEPTION YARDS,INTERCEPTION TD'S,LONGEST INTERCEPTION
For I = 0 To 45:
    Read indRecCategory$(I)
Next

Data YARDS/GAME,TOTAL YARDS,GAIN/PLAY,RUSHING YARDS/GAME,TOTAL RUSHING
Data GAIN/RUSH,PASSING YARDS/GAME,PASSING YARDS,YARDS/ATTEMPT
Data YARDS/COMPLETION,COMPLETION PCT.,INTERCEPTION PCT.,POINTS SCORED
Data POINTS/GAME,MARGIN OF VICTORY,PUNTING AVERAGE,PUNT RETURN AVG
Data KICKOFF RETURN AVG,FIRST DOWNS,FIRST DOWNS/GAME,MOST FUMBLES
Data MOST FUMBLES LOST,FEWEST FUMBLES LOST,PENALTIES/GAME,PENALTY YARDS/GAME
Data YARDS/GAME,YARDS ALLOWED,YARDS/PLAY,MOST YARDS/GAME
Data RUSHING YARDS/GAME,RUSHING YARDS,GAIN/RUSH,PASSING YARDS/GAME
Data PASSING YARDS,YARDS/ATTEMPT,YARDS/COMPLETION,COMPLETION PCT.
Data INTERCEPTION PCT.,POINTS ALLOWED,POINTS/GAME,MOST POINTS ALLOWED
Data MOST PTS ALLOWED/GAME,PUNT RET AVERAGE,KICKOFF RET AVERAGE
For I = 0 To 43:
    Read teamRecCategory$(I)
Next


Data RUSHING ATTEMPTS,RUSHING YARDS,RUSHING AVERAGE,RUSING TOUCHDOWNS,LONGEST RUN
Data RECEPTIONS,RECEIVING YARDS,RECEIVING AVERAGE,RECEIVING TOUCHDOWNS,LONGEST RECEPTION
Data PASS ATTEMPTS,PASS COMPLETIONS,INTERCEPTIONS,PASSING YARDS,TOUCHDOWN PASSES,COMPLETION PERCENTAGE,AVERAGE YDS/COMP.,QUARTERBACK RATING,LONGEST PASS
Data KICKOFF RETURNS,KICKOFF RETURN YARDS,AVERAGE GAIN/KO RETURN,KICKOFF RETURN TD'S,LONGEST KICKOFF RETURN
Data PUNT RETURNS,PUNT RETURN YARDS,AVERAGE GAIN/PUNT RETURN,PUNT RETURN TD'S,LONGEST PUNT RETURN
Data PUNTS,PUNTING YARDS,AVERAGE PER PUNT
Data F.G.'s MADE,F.G. ATTEMPTS,F.G. PERCENTAGE,E.P.'s MADE,E.P. ATTEMPTS,E.P. PERCENTAGE,LONGEST FIELD GOAL
Data INTERCEPTIONS,SACKS
Data NON-KICKERS,KICKERS,ALL PLAYERS
Data FIRST DOWNS,RUSH ATTEMPTS,RUSHING YARDS,RUSHING AVERAGE,PASSING YARDS,TOTAL YARDS,PASS COMPLETION PCT.,FUMBLES,FUMBLES LOST,INTERCEPTIONS THROWN,TURNOVER RATIO,PENALTIES,PENALTY YARDAGE,sS ALLOWED,SACK YARDAGE
Data OPP. FIRST DOWNS,OPP. RUSH ATTEMPTS,OPP. RUSHING YARDS,OPP. RUSHING AVERAGE,OPP. PASSING YARDS,OPP. TOTAL YARDS,OPP. PASS COMPLETION PCT.,OPP. FUMBLES,OPP. FUMBLES RECOVERED,INTERCEPTIONS,OPP. PENALTIES,OPP. PENALTY YARDAGE,SACKS
Data SACK YARDAGE LOST,ALL-PURPOSE YARDS
For I = 0 To 73:
    Read expCategories$(I)
Next


'----------------------------------------
'          READ IN ALL DATA
'----------------------------------------
'Indicators for ticker periods
'L = Later; H = Half; F = Final
Data L,1,1,1,2,2,2,H,H,3,3,3,4,4,F

For I = 0 To 14:
    Read tickerPeriod$(I)
Next

Data 4-3 READ,5-2 READ,4-3 PINCH,5-2 PINCH
Data 4-3 PASS RUSH,5-2 PASS RUSH
Data 4-3 INSIDE STUNT,5-2 INSIDE STUNT,4-3 OUTSIDE STUNT,5-2 OUTSIDE STUNT

Data STANDARD ZONE,STANDARD M-M,SHORT ZONE,MAN UNDER,NICKEL,PREVENT
Data BLITZ (1-ILB),BLITZ (1-OLB),BLITZ (2-ILB),BLITZ (2-OLB),BLITZ ENGAGE

For I = 1 To 10:
    Read defFormation$(I)
Next I

For I = 1 To 11:
    Read passCov$(I)
Next I

'Below values are for defYdAdj
'This impacts rushing yards (modern eras)
Data 0,3,-6,0,0,0,-3,0,0,3,3,6: 'Blast
Data 0,3,-3,0,0,0,-6,0,0,6,3,6: 'Dive
Data -3,0,0,3,0,0,3,0,0,-3,0,3: 'Off Tackle
Data 0,-3,3,0,0,0,3,3,-3,-3,0,3: 'Stretch Sweep
Data 0,-3,6,0,0,0,6,3,-3,-6,0,3: 'Option
Data -3,-3,-3,-3,6,6,-3,-3,-3,-3,6,6: 'Draw
Data 3,3,-3,-3,3,3,-6,-6,-6,-6,3,6: 'Long Trap

For I = 1 To 7:
    For J = 1 To 12:
        'Rush Yd Adjustments (Based on DEF)
        Read defYdAdj(I, J)
    Next J
Next I

'FIELD GOAL %'s / INTERVALS
Data 74,88,48,78,26,68,14,62,9,52:

'Values for passing adjustments
Data 0,3,-4,3,0,3,0,0,0,0,3: ' Int % Hitch
Data 0,0,-4,0,0,3,0,0,0,0,3: ' Int % Short Pass
Data -4,0,3,-4,-4,-6,3,3,4,4,4: ' Int % Med Pass
Data -4,0,4,-4,-4,-6,3,3,4,4,4: ' Int % Long Pass
Data 2,2,2,2,2,2,2,2,0,0,0: ' Int % Screen
Data -4,0,3,-4,-4,-4,3,3,4,4,4: ' Int % Med Play Act
Data -4,0,4,-4,-4,-6,4,4,4,4,4: ' Int % Long Play Act
Data 0,-4,3,-4,-4,-6,3,3,4,4,4: ' Int % Sideline
Data 3,0,3,0,3,3,0,0,0,0,3: ' Int % Rollout
Data 3,0,3,0,3,3,0,0,0,0,3: ' Int % Bootleg

Data 31,21,21,11,40,50,8,8,-5,-5,-13: ' Comp% Hitch
Data 21,11,11,1,30,40,-10,-10,-20,-20,-23: ' Comp% Short Pass
Data 1,-9,6,-4,-5,-10,-19,-19,-17,-17,-13: ' Comp% Med Pass
Data -19,-29,-9,-19,-30,-40,-25,-25,-25,-25,-17: ' Comp% Long Pass
Data 21,21,21,21,21,21,18,18,16,16,16: ' Comp% Screen
Data 6,-19,-9,-19,-10,-10,-17,-17,-13,-13,-6: ' Comp% Med Play Act
Data -14,-29,-19,-29,-30,-40,-25,-25,-17,-17,-6: ' Comp% Long Play Act
Data 6,-14,1,-4,10,10,-13,-13,-19,-19,-17: ' Comp% Sideline
Data -5,5,-10,10,0,0,-19,-17,-19,-13,-13: ' Comp% RolloutOUT
Data -5,5,-10,10,0,0,-19,-17,-19,-13,-13: ' Comp% Bootleg

Data 0,1,-1,0,1,2,1,1,2,2,3: ' Y/C Hitch
Data 0,1,-1,0,1,2,3,3,21,21,25: ' Y/C Short Pass
Data 0,1,0,0,1,2,21,21,25,25,28: ' Y/C MED
Data 0,1,1,2,-1,-1,33,33,42,42,42: ' Y/C Long Pass
Data 0,1,-1,0,1,2,1,1,3,3,3: ' Y/C Screen
Data 1,1,-1,-2,-1,-1,25,25,28,28,31: ' Y/C Med Play Act
Data 1,1,1,2,-1,-1,42,42,42,42,42: ' Y/C Long Play Act
Data 0,-1,1,2,1,2,18,18,28,28,33: ' Y/C Sideline
Data 0,1,-1,0,1,2,21,25,21,28,28: ' Y/C Rollout
Data 0,1,-1,0,1,2,21,25,21,28,28: ' Y/C Bootleg

Data -8,-8,-4,-4,-8,-8,-6,-8,-4,-8,-4: ' Sack Hitch
Data -4,-4,0,0,-8,-8,-2,-2,0,0,2: ' Sack Short Pass
Data 0,0,-2,-2,2,-6,3,3,13,13,23: ' Sack Med Pass
Data 4,4,0,0,8,-4,13,13,23,23,33: ' Sack Long Pass
Data -8,-8,-8,-4,-8,-8,-4,-4,0,0,3: ' Sack Screen Pass
Data 0,0,-2,-2,2,-4,13,13,23,23,33: ' Sack Med Play Act
Data 4,4,0,0,8,-2,23,23,33,33,43: ' Sack Long Play Act
Data -4,-4,-2,-2,2,-6,0,0,3,3,13: ' Sack Sideline
Data -6,-6,-4,-4,-8,-8,3,13,3,23,23: ' Sack Rollout
Data -6,-6,-4,-4,-8,-8,3,13,3,23,23: ' Sack Bootleg

'stdRunYds (weighted bell curve for yardage gains)
Data 0,0,1,4,11,21,31,49,62,74,81,85,88,90,92
Data 3,5,8,10,15,23,32,47,58,68,75,80,85,88,92

'rushModifier (yardage boost based on rusher performance)
Data 69,80,77,61,62,77,64,45,36,69,49,11,2,15,48,45,31,21,29,78,55,48,65,70,58,61,78,70,68,65,70,63,65,70,76,81,87,79
Data -4,-3,-3,-3,-3,-2,-2,-2,-2,-1,-1,-1,1,1,1,2,2,2,2,2,3,3,3,3,4,4,4,4,5,5,5,6,6,6,6,6,6,7

'Breakaway Yards (tiered probability curve)
Data 11,-5,11,0
Data 11,-5,11,0
Data 11,0,21,0
Data 11,0,21,0
Data 11,0,11,10
Data 11,0,11,10
Data 11,0,21,10
Data 11,0,21,10
Data 11,0,21,10
Data 11,10,21,10
Data 11,10,31,10
Data 11,10,31,10
Data 21,10,31,10
Data 21,10,51,10
Data 21,10,51,10
Data 21,10,41,20
Data 21,10,51,20
Data 21,10,81,20
Data 21,10,71,30
Data 21,10,61,40
Data 21,10,31,70
Data 31,10,51,50
Data 31,10,31,70
Data 41,10,31,70
Data 51,10,31,70
Data 41,20,11,90
Data 41,20,11,90
Data 21,40,11,90
Data 21,40,11,90
Data 71,30,11,90
Data 61,40,11,90
Data 51,50,11,90
Data 11,90,11,90
Data 11,90,11,90
Data 11,90,11,90
Data 11,90,11,90
Data 11,90,11,90
Data 11,90,11,90

'GOAL LINE
Data 72,-5,83,-4,75,-4,68,-4,80,-3,70,-3,60,-3,75,-2,60,-2,45,-2,60,-1
Data 30,-1,100,0,30,1,60,1,45,2,60,2,75,2,60,3,70,3,80,3,68,4,75,4,83,4
Data 72,5,78,5,84,5,90,5,96,5,96,5

'Blitz Coverage Adj
Data 28,89,99,100,0,0,0,0,0,0,0,0,0,0: 'Hitch 1
Data 10,53,96,97,98,99,100,0,0,0,0,0,0,0: 'Hitch 2
Data 2,37,83,96,97,98,99,100,0,0,0,0,0,0: ' Hitch 3
Data 2,32,71,92,94,96,97,98,99,100,0,0,0,0: ' Hitch 4
Data 2,22,59,92,93,94,100,0,0,0,0,0,0,0: ' Hitch 5
Data 2,12,63,88,90,92,93,94,95,96,97,98,99,100: ' Hitch 6
Data 2,6,38,86,88,90,92,94,95,96,97,98,99,100: ' Hitch 7
Data 2,6,25,74,82,90,92,94,95,96,97,98,99,100: ' Hitch 8
Data 2,6,25,69,77,85,87,90,92,95,97,98,99,100: ' Hitch 9
Data 2,6,25,66,74,82,84,87,89,92,94,96,98,100: ' Hitch 10
Data 34,72,98,99,100,0,0,0,0,0,0,0,0,0: ' Screen 1
Data 14,54,97,98,99,100,0,0,0,0,0,0,0,0: ' Screen 2
Data 10,55,80,95,96,97,98,99,100,0,0,0,0,0: ' Screen 3
Data 10,51,75,91,93,95,96,97,98,99,100,0,0,0: ' Screen 4
Data 10,30,70,90,92,94,95,96,97,98,99,100,0,0: ' Screen 5
Data 10,35,71,86,88,90,92,94,95,96,97,98,99,100: ' Screen 6
Data 10,32,68,83,85,87,89,91,93,95,96,98,99,100: ' Screen 7
Data 10,29,65,80,82,85,87,89,91,93,95,97,99,100: ' Screen 8
Data 10,21,57,72,77,82,86,89,91,93,95,97,99,100: ' Screen 9
Data 10,13,49,64,72,79,85,89,91,93,95,97,99,100: ' Screen 10
Data 0,97,99,100,0,0,0,0,0,0,0,0,0,0: ' Short Pass 1
Data 0,45,96,98,99,100,0,0,0,0,0,0,0,0: ' Short Pass 2
Data 0,10,82,97,98,99,100,0,0,0,0,0,0,0: ' Short Pass 3
Data 0,0,63,94,95,96,97,98,99,100,0,0,0,0: ' Short Pass 4
Data 0,0,45,91,93,95,96,97,98,99,100,0,0,0: ' Short Pass 5
Data 0,0,45,80,86,92,94,95,96,97,98,99,100,0: ' Short Pass 6
Data 0,0,40,70,80,90,93,94,95,96,97,98,99,100: ' Short Pass 7
Data 0,0,40,65,75,85,88,90,93,94,96,98,99,100: ' Short Pass 8
Data 0,0,30,51,66,81,88,90,92,94,96,98,99,100: ' Short Pass 9
Data 0,0,20,37,57,77,88,90,92,94,96,98,99,100: ' Short Pass 10
Data 17,77,94,99,100,0,0,0,0,0,0,0,0,0: ' Med Pass 1
Data 6,35,76,96,97,98,99,100,0,0,0,0,0,0: ' Med Pass 2
Data 0,0,52,92,96,98,100,0,0,0,0,0,0,0: ' Med Pass 3
Data 0,0,40,80,87,93,95,97,99,100,0,0,0,0: ' Med Pass 4
Data 0,0,4,69,81,89,94,96,98,100,0,0,0,0: ' Med Pass 5
Data 0,0,5,58,70,78,83,87,91,95,98,100,0,0: ' Med Pass 6
Data 0,0,0,41,57,70,78,83,88,92,95,98,100,0: ' Med Pass 7
Data 0,0,0,19,36,51,66,78,88,92,94,96,98,100: ' Med Pass 8
Data 0,0,0,13,26,43,61,76,86,90,93,96,98,100: ' Med Pass 9
Data 0,0,0,11,22,33,51,66,76,82,87,92,96,100: ' Med Pass 10
Data 1,56,98,100,0,0,0,0,0,0,0,0,0,0: ' Long Pass 1
Data 0,0,53,95,96,100,0,0,0,0,0,0,0,0: ' Long Pass 2
Data 0,0,0,67,87,97,98,99,100,0,0,0,0,0: ' Long Pass 3
Data 0,0,0,13,65,97,98,99,100,0,0,0,0,0: ' Long Pass 4
Data 0,0,0,0,32,64,96,97,98,99,100,0,0,0: ' Long Pass 5
Data 0,0,0,0,12,40,82,86,90,93,96,98,100,0: ' Long Pass 6
Data 0,0,0,0,0,26,69,75,81,86,91,94,97,100: ' Long Pass 7
Data 0,0,0,0,0,0,17,40,64,72,80,88,94,100: ' Long Pass 8
Data 0,0,0,0,0,0,6,29,54,64,74,84,92,100: ' Long Pass 9
Data 0,0,0,0,0,0,3,23,44,56,68,80,90,100: ' Long Pass 10

'playActAdj
Data 0,10,20,30,40,50,60,70,80,90,50,55,60,65,70,75,80,85,90,95,100
Data 0,1,1,1,1,1,1,1,1,1,2,2,2,2,2,2,2,2,2,2,2

'QB Arm Rating ADJs
Data 0,10,20,30,40,50,60,70,40,45,50,55,60,65,70,50,53,57,60,63,67
Data 0,1,1,1,1,1,1,1,2,2,2,2,2,2,2,3,3,3,3,3,3

For I = 0 To 4:
    'Field Goal adjustments
    Read adjFGPct(I)
    Read adjFGLine(I)
Next I

For I = 0 To 3:
    '0 = INT%
    '1 = COMP%
    '2 = Y/C
    '3 = Sack
    For I1 = 1 To 10:
        '1 = Hitch
        '2 = Short Pass
        '3 = Medium Pass
        '4 = Long Pass
        '5 = Screen
        '6 = Med Play Action
        '7 = Long Play Action
        '8 = Sideline
        '9 = Rollout
        '10 = Bootleg
        For J = 1 To 11:
            'Pass Adjustments per coverage
            Read passCovAdj(I, I1, J)
        Next J
    Next I1
Next I

'Standard run gains
For I = 0 To 1:
    For J = 0 To 14:
        Read stdRunYds(I, J)
    Next
Next

'Rush yard modifier
For I = 0 To 1:
    For J = 1 To 38:
        Read rushModifier(I, J)
    Next
Next

'Breakaway run yardage
For I = 1 To 38:
    For J = 1 To 4:
        Read brkawayYds(I, J)
    Next
Next

For I = 1 To 30:
    For J = 1 To 2:
        'Goalline yard adjustments
        Read goalLnYdAdj(I, J)
    Next
Next

For I = 1 To 5:
    '1 = Hitch
    '2 = Screen
    '3 = Short PASS
    '4 = Medium Pass
    '5 = Long Pass
    For I1 = 1 To 10:
        For J = 1 To 14:
            'What type of passing adjustment is this?
            'It doesn't cover all types of pass plays
            Read blitzCovAdj(I, I1, J)
        Next
    Next
Next

For I = 1 To 2:
    For J = 1 To 21:
        'Play Action pass adjustment???
        Read playActAdj(I, J)
    Next
Next

For I = 1 To 2:
    For J = 0 To 20:
        'Arm Rating Adjustments
        Read ydsPerCompPctAdj(J, I)
    Next
Next


Data BLAST,DIVE,OFF TACKLE,STRETCH SWEEP,OPTION RUN,DRAW PLAY,LONG TRAP
Data QB SNEAK,GAP SWEEP,QUICK PITCH,QUICK TRAP,ISOLATION,SPRINT DRAW
Data OVER THE TOP,COUNTER
Data 3 STEP DROP,SHORT PASS,MEDIUM PASS,LONG PASS,SCREEN PASS
Data MED PLAY ACT PASS,LONG PLAY ACT PASS,SIDELINE PASS,ROLLOUT PASS
Data BOOTLEG PASS,CROSS,CURL PASS,DEEP POST,DEEP CORNER

For I = 1 To 29:
    Read playDesc$(I)
Next

Data 7-2 BASE,7-2 INSIDE STUNT,7-2 OUTSIDE STUNT
Data 6-2 BASE,6-2 INSIDE STUNT,6-2 OUTSIDE STUNT
Data 5-3 BASE,5-3 PINCH,5-3 INSIDE STUNT,5-3 OUTSIDE STUNT

For I = 1 To 10:
    Read defFormEraA$(I)
Next I

'Below values are for rush yard adjustments
'These apply to eras before 1945
'Data -3,-3,0,-3,0,3,0,-6,-3,3,0,0: 'Blast
'Data -3,-3,0,-3,0,3,0,-3,-3,3,0,0: 'Dive
Data -3,-6,0,-3,-3,3,0,-6,-3,3,0,0: 'Blast
Data -3,-6,0,-3,-3,3,0,-3,-3,3,0,0: 'Dive
Data -3,0,-3,-3,3,-3,0,3,3,-3,0,0: 'Off Tackle
Data 3,3,-3,0,3,-3,0,3,3,-3,0,0: 'Stretch Sweep
Data 0,3,-3,0,3,-3,-3,3,3,-6,0,0: 'Option
Data -3,-3,0,-3,-3,0,-3,-3,-3,0,0,0: 'Draw
Data 0,-6,-3,3,-6,-3,3,-3,-6,-3,0,0: 'Long Trap

For I = 1 To 7:
    For J = 1 To 12:
        'Rush Yd Adjustments (Based on DEF)
        Read defYdAdjEraA(I, J)
    Next J
Next I

Data 6-2 BASE,6-2 INSIDE STUNT,6-2 OUTSIDE STUNT
Data 5-3 BASE,5-3 INSIDE STUNT,5-3 OUTSIDE STUNT
Data 5-2 READ,5-2 PINCH,5-2 INSIDE STUNT,5-2 OUTSIDE STUNT

For I = 1 To 10:
    Read defFormEraB$(I)
Next I

'Below values are for rush yard adjustments
'These apply to 1945 - 1956
'Data -3,0,3,0,-3,3,0,-3,0,3,0,0: 'Blast
'Data -3,0,3,0,-3,3,0,0,0,3,0,0: 'Dive
Data -3,-3,3,0,-3,3,0,-3,0,3,0,0: 'Blast
Data -3,-3,3,0,-3,3,0,0,0,3,0,0: 'Dive
Data -3,3,-3,0,3,-3,0,3,0,-3,0,0: 'Off Tackle
Data 0,3,-3,0,3,-3,-3,0,3,-3,0,0: 'Stretch Sweep
Data 0,3,-3,0,3,-3,-3,0,3,-6,0,0: 'Option
Data -3,-3,0,-3,-3,0,-3,-3,-3,0,0,0: 'Draw
Data 3,-6,-3,3,-6,-3,3,-3,-6,-6,0,0: 'Long Trap

For I = 1 To 7:
    For J = 1 To 12:
        'Rush Yd Adjustments (Based on DEF)
        Read defYdAdjEraB(I, J)
    Next J
Next I


' Game options
'location$(0) = "@ VISITING TEAM"
location$(1) = "HOME FIELD  "
location$(2) = "NEUTRAL SITE"

overtime$(0) = "NO OVERTIME                  "
overtime$(1) = "15 MINUTE QUARTER            "
overtime$(2) = "SUDDEN DEATH (1974-2011)     "
overtime$(3) = "NCAA TIEBREAKER (1981-2018)  "
overtime$(4) = "NCAA TIEBREAKER (2019-2020)  "
overtime$(5) = "NCAA TIEBREAKER (2021+)      "
overtime$(6) = "MOD. SD - REGULAR (2012-2016)"
overtime$(7) = "MOD. SD - REGULAR (2017+)    "
overtime$(8) = "MOD. SD - POSTSEASON (2010+) "

modeAbbrev$(0) = "HH"
modeAbbrev$(1) = "CV"
modeAbbrev$(2) = "CH"
modeAbbrev$(3) = "CC"

playMode$(0) = "HUMAN OPPONENT           "
playMode$(1) = "COMPUTER IS VISITING TEAM"
playMode$(2) = "COMPUTER IS HOME TEAM    "
playMode$(3) = "COMPUTER VS COMPUTER     "

rulesType$(0) = "PLAY USING COLLEGE RULES   "
rulesType$(1) = "PLAY USING NFL RULES       "
rulesType$(2) = "PLAY USING USFL (80s) RULES"
rulesType$(3) = "PLAY USING AFL RULES       "
rulesType$(4) = "PLAY USING WFL RULES       "
rulesType$(5) = "PLAY USING WLAF RULES      "
'rulesType$(6) = "PLAY USING XFL RULES       "

ruleYrPro$(0) = "PRE-1962"
ruleYrPro$(1) = "1962-1973"
ruleYrPro$(2) = "1974-1977"
ruleYrPro$(3) = "1978-1993"
ruleYrPro$(4) = "1994-2007"
ruleYrPro$(5) = "2008-2010"
ruleYrPro$(6) = "2011-2015"
ruleYrPro$(7) = "2016-2017"
ruleYrPro$(8) = "2018-2022"
ruleYrPro$(9) = "2023"
ruleYrPro$(10) = "2024"
ruleYrPro$(11) = "2025+"

ruleYrColl$(0) = "PRE-1968 "
ruleYrColl$(1) = "1968-1980"
ruleYrColl$(2) = "1981-1983"
ruleYrColl$(3) = "1984"
ruleYrColl$(4) = "1985"
ruleYrColl$(5) = "1986-1990"
ruleYrColl$(6) = "1991"
ruleYrColl$(7) = "1992-2006"
ruleYrColl$(8) = "2007"
ruleYrColl$(9) = "2008-2011"
ruleYrColl$(10) = "2012-2017"
ruleYrColl$(11) = "2018-PRESENT"

weather$(0) = "GOOD                          "
weather$(1) = "BAD (RAIN/SNOW)               "
weather$(2) = "TERRIBLE (BLIZZARD/HEAVY RAIN)"
weather$(3) = "COMPUTER SELECT               "

windSetting$(0) = "NONE             "
windSetting$(1) = "LIGHT TO MODERATE"
windSetting$(2) = "STRONG AND GUSTY "
windSetting$(3) = "COMPUTER SELECT  "

yesNoText$(0) = "NO "
yesNoText$(1) = "YES"

yesNo$(0) = "N"
yesNo$(1) = "Y"

'----------------------------------------
'               MAIN CODE
'----------------------------------------
_Title "3-in-1 Football - Menu"
$ExeIcon:'./lhg_3in1fb.ico'
_Icon
_AllowFullScreen

If _FileExists(cfgPath$ + "errlog") Then
    Kill cfgPath$ + "errlog"
End If

opSysType$ = Left$(_OS$, InStr(2, _OS$, "[") - 1)

Select Case opSysType$
    Case "[WINDOWS]":
        dirSeparator$ = "\"
    Case "[MAC]", "[MACOSX]", "[LINUX]":
        dirSeparator$ = "/"
End Select

'Default new folders to current path
For I = 0 To 3
    diskPaths$(I) = _CWD$ + dirSeparator$
Next

' Test if we can write locally
CanWriteLocally = 0 ' Assume FALSE
On Error GoTo WriteTestFailed
Open "WRITETEST.TMP" For Output As #1
Close #1
Kill "WRITETEST.TMP"
CanWriteLocally = 1 ' SUCCESS - TRUE
WriteTestFailed:
On Error GoTo Errhandler

' Determine base path for config files
If (CanWriteLocally = 1) Or dirSeparator$ = "/" Then
    ' Can write locally - use local folders (portable/Mac/Linux scenario)
    cfgPath$ = _CWD$
Else
    ' Can't write locally - use AppData (Windows restricted scenario)
    cfgPath$ = Environ$("LOCALAPPDATA") + "\LH Games\3-in-1 Football\"
End If

'Read-in existing DEV.BAS
If _FileExists(cfgPath$ + "DEV.BAS") Then

    Open cfgPath$ + "DEV.BAS" For Input As #1

    'DEV.BAS will not have the "Schedule" folder configured
    For I = 0 To 3
        Input #1, diskPaths$(I)
    Next

    Close #1

    Kill cfgPath$ + "DEV.BAS"

End If

If Not _FileExists(cfgPath$ + "FOLDERS.CFG") Then

    ' Create FOLDERS.CFG file
    Open cfgPath$ + "FOLDERS.CFG" For Output As #2

    For I = 0 To 3
        Print #2, Left$(diskPaths$(I), Len(diskPaths$(I)) - 1)
    Next

    Close #2

End If

'Read in path values
Open cfgPath$ + "FOLDERS.CFG" For Input As #3

For I = 0 To 3
    Input #3, diskPaths$(I)
Next

Close #3

'If _FileExists(cfgPath$ + "errlog") Then
'    Kill cfgPath$ + "errlog"
'End If

'Run main menu
SELECTION% = 1

menu& = _NewImage(640, 480, 256)
Screen menu&

Do

    Call Main_Menu(SELECTION%)

Loop Until SELECTION% = 7

System


'----------------------------------------

Errhandler:

Open cfgPath$ + "errlog" For Append As #10
Print #10, "An error occurred. Please contact support with the following information:"
Print #10, "Error #"; Err; "on program file line"; _ErrorLine

If _InclErrorLine Then
    Print #10, "    in module "; _InclErrorFile$; " line "; _InclErrorLine
End If

If _FileExists(cfgPath$ + "GAME82") Then
    Print #10, "Schedule game # "; Using "####"; schedGame(0) + schedGame(2)
    Print #10, gameTeams$(0) + " vs. " + gameTeams$(1)
End If

Print #10,
Close #10
Resume Next ' moves program to code following the error.


'----------------------------------------
'       Main_Menu Subroutine
'----------------------------------------
Sub Main_Menu (menuSelection)

    Do

        _Title "3-in-1 Football - Menu"

        Cls

        Call TITLE

        ReDim menuChoices$(1 To 7)

        menuChoices$(1) = "PLAY SINGLE GAME       "
        menuChoices$(2) = "TEAM MANAGEMENT        "
        menuChoices$(3) = "REPLAY ASSESSMENT      "
        menuChoices$(4) = "LEADERS AND RECORDS    "
        menuChoices$(5) = "SCHEDULES AND BOXSCORES"
        'menuChoices$(6) = "HARD DRIVE INSTALLATION  "
        menuChoices$(6) = "CONFIGURE GAME FOLDERS "
        menuChoices$(7) = "EXIT PROGRAM           "

        Count% = 7
        Start% = 1
        ExitCode% = 7
        FileFGColor = 15: FileBGColor = 1
        HiLiteFGColor% = 0: HiLiteBGColor% = 7
        Spacing% = 1
        Row% = 8
        menuWidth% = Len(menuChoices$(1))
        Column% = (80 - menuWidth% - 2) / 2

        Call box0(Row% - 1, Column% - 1, Row% + Count%, Column% + menuWidth%, 2, FileFGColor, FileBGColor)

        _MouseShow "DEFAULT"
        MMenuVert menuChoices$(), menuSelection, Start%, ExitCode%, FileFGColor, FileBGColor, HiLiteFGColor%, HiLiteBGColor%, Count%, Row%, Column%
        _MouseHide

        Color , 0

        If ExitCode% <> 27 Then

            Select Case menuSelection

                Case 1:
                    If schedGame(0) + schedGame(2) <= schedGame(1) Then
                        activeSchedule = 1
                    Else
                        activeSchedule = 0
                    End If

                    Do
                        Call FOOTBALL
                    Loop Until activeSchedule = 0 Or earlyExit = 1

                Case 2:
                    Call TeamMgt_Menu

                Case 3:
                    Call Replay_Menu

                Case 4:
                    Call Leaders_Menu

                Case 5:
                    Call SCHEDULE

                Case 6:
                    Call ConfigureDrives

            End Select

        End If

    Loop Until menuSelection = 7 Or ExitCode% = 27

    If ExitCode% = 27 Then menuSelection = 7

End Sub


'----------------------------------------
'        TeamMgmt_Menu Subroutine
'----------------------------------------
'This subroutine provodes the user with
'several options for managing a team and
'it's roster.
Sub TeamMgt_Menu ()

    menuSelection = 1

    Do

        Cls

        Call TITLE

        ReDim menuChoices$(1 To 7)

        menuChoices$(1) = "INPUT A NEW TEAM          "
        menuChoices$(2) = "EDIT AN EXISTING TEAM     "
        menuChoices$(3) = "PRINT TEAM ROSTER         "
        menuChoices$(4) = "VIEW TEAM ROSTER          "
        menuChoices$(5) = "DRAFT PLAYERS             "
        menuChoices$(6) = "TRADE PLAYERS             "
        menuChoices$(7) = "RETURN TO MAIN MENU       "

        Count% = 7
        Start% = 1
        ExitCode% = 7
        FileFGColor = 15: FileBGColor = 1
        HiLiteFGColor% = 0: HiLiteBGColor% = 7
        Spacing% = 1
        Row% = 8
        menuWidth% = Len(menuChoices$(1))
        Column% = (80 - menuWidth% - 2) / 2

        Call box0(Row% - 1, Column% - 1, Row% + Count%, Column% + menuWidth%, 2, FileFGColor, FileBGColor)

        _MouseShow "DEFAULT"
        MMenuVert menuChoices$(), menuSelection, Start%, ExitCode%, FileFGColor, FileBGColor, HiLiteFGColor%, HiLiteBGColor%, Count%, Row%, Column%
        _MouseHide

        Color , 0

        If ExitCode% <> 27 Then

            Select Case menuSelection

                Case 1:
                    Call InputTeam

                Case 2:
                    Call CNGTM(1)

                Case 3:
                    Call CNGTM(2)

                Case 4:
                    Call CNGTM(3)

                Case 5:
                    Call DRAFT

                Case 6:
                    Call TRADE

            End Select

        End If

    Loop Until menuSelection = 7 Or ExitCode% = 27

End Sub


'----------------------------------------
'         Replay_Menu Subroutine
'----------------------------------------
'This subroutine provodes the user with
'several options for managing replay
'data, from statistics to reports and
'team careers
Sub Replay_Menu ()

    menuSelection = 1

    Do

        Cls

        Call TITLE

        ReDim menuChoices$(1 To 5)

        menuChoices$(1) = "REVIEW COMPILED STATS           "
        'menuChoices$(2) = "COMPARE REPLAY STATS TO ACTUAL  "
        menuChoices$(2) = "MODIFY REPLAY STATS             "
        menuChoices$(3) = "MERGE SEPARATE STATISTICAL FILES"
        menuChoices$(4) = "TEAM CAREER OPTIONS             "
        menuChoices$(5) = "RETURN TO MAIN MENU             "

        Count% = 5
        Start% = 1
        ExitCode% = 5
        FileFGColor = 15: FileBGColor = 1
        HiLiteFGColor% = 0: HiLiteBGColor% = 7
        Spacing% = 1
        Row% = 8
        menuWidth% = Len(menuChoices$(1))
        Column% = (80 - menuWidth% - 2) / 2

        Call box0(Row% - 1, Column% - 1, Row% + Count%, Column% + menuWidth%, 2, FileFGColor, FileBGColor)

        _MouseShow "DEFAULT"
        MMenuVert menuChoices$(), menuSelection, Start%, ExitCode%, FileFGColor, FileBGColor, HiLiteFGColor%, HiLiteBGColor%, Count%, Row%, Column%
        _MouseHide

        Color , 0

        If ExitCode% <> 27 Then

            Select Case menuSelection

                Case 1:
                    Call LOOKY

                Case 2:
                    Call EditStats

                Case 3
                    Call MERGE

                Case 4:
                    Call CAREER

                Case 5:
                    '

            End Select

        End If

    Loop Until menuSelection = 5 Or ExitCode% = 27

End Sub


'----------------------------------------
'        Leaders_Menu Subroutine
'----------------------------------------
'This subroutine provodes the user with
'several options for managing team
'leaders, stats and standings
Sub Leaders_Menu ()

    menuSelection = 1

    Do

        Call TITLE

        ReDim menuChoices$(1 To 21)

        menuChoices$(1) = "MANAGE LEAGUES         "
        menuChoices$(2) = "UPDATE STATS/ STANDINGS"
        menuChoices$(3) = "ACCESS LEAGUE REPORTS  "
        menuChoices$(4) = "HEAD-TO-HEAD RESULTS   "
        menuChoices$(5) = "LEAGUE RECORDS         "
        menuChoices$(6) = "EXPANDED LEAGUE LEADERS"
        menuChoices$(7) = "DELETE LEAGUE STATS    "

        menuChoices$(8) = "MANAGE CONFERENCES     "
        menuChoices$(9) = "UPDATE STATS/ STANDINGS"
        menuChoices$(10) = "ACCESS CONF. REPORTS   "
        menuChoices$(11) = "HEAD-TO-HEAD STATS     "
        menuChoices$(12) = "CONFERENCE RECORDS     "
        menuChoices$(13) = "EXPANDED CONF. LEADERS "
        menuChoices$(14) = "DELETE CONFERENCE STATS"

        menuChoices$(15) = "MANAGE ORGANIZATIONS   "
        menuChoices$(16) = "UPDATE POLL / STATS    "
        menuChoices$(17) = "ACCESS NAT'L. REPORTS  "
        menuChoices$(18) = "NATIONAL RECORDS       "
        menuChoices$(19) = "DELETE NATIONAL STATS  "
        menuChoices$(20) = "RETURN TO MAIN MENU    "
        menuChoices$(21) = "EXIT PROGRAM           "

        Count% = 21
        Start% = 1
        FileFGColor = 15: FileBGColor = 1
        HiLiteFGColor% = 0: HiLiteBGColor% = 7
        Rows% = 7
        Columns% = 3
        Spacing% = 3
        Row% = 9
        Column% = 2

        Call box0(7, 1, 16, 25, 2, 15, 1)
        Call box0(7, 27, 16, 51, 2, 15, 1)
        Call box0(7, 53, 16, 77, 2, 15, 1)

        Color 15, 0
        Locate 8, 4: Print "PROFESSIONAL LEAGUE"
        Locate 8, 30: Print "COLLEGE CONFERENCE"
        Locate 8, 55: Print "NATIONAL ORGANIZATION"

        Locate 18
        Print "PROFESSIONAL LEAGUE IS USED TO DEFINE A GROUP OF PRO TEAMS AND DIVISIONS"
        Print
        Print "COLLEGE CONFERENCE IS USED TO DEFINE THE TEAMS IN A SINGLE CONFERENCE"
        Print
        Print "NATIONAL ORGANIZATION ALLOWS YOU TO SELECT MULTIPLE COLLEGE CONFERENCES TO"
        Print "TRACK AND UPDATE TO GENERATE A NATIONAL POLL AND LEADERS."

        _MouseShow "DEFAULT"
        MAMenu menuChoices$(), menuSelection, Start%, Count%, ExitCode%, FileFGColor, FileBGColor, HiLiteFGColor%, HiLiteBGColor%, Rows%, Columns%, Spacing%, Row%, Column%
        _MouseHide

        If ExitCode% = 27 Then Exit Sub

        Color , 0

        If ExitCode% <> 27 Then

            Select Case menuSelection

                Case 1: Call CREATLEAG
                Case 2: Call CompileLeague
                Case 3: Call SEELEAG
                Case 4: Call HD2HDLEAG
                Case 5: Call Records_Menu(1)
                Case 6: Call NEWLDR(1)
                Case 7: Call BLANKPRO
                Case 8: Call CREATCON
                Case 9: Call CompileCollege
                Case 10: Call SEECON
                Case 11: Call HD2HDCON
                Case 12: Call Records_Menu(2)
                Case 13: Call NEWLDR(0)
                Case 14: Call BLANKCON
                Case 15: Call CREATENATL
                Case 16: Call CompileNatlOrg
                Case 17: Call SEENATL
                Case 18: Call Records_Menu(3)
                Case 19: Call BLANKORG

            End Select

        End If

    Loop Until menuSelection >= 20 Or ExitCode% = 27

    If menuSelection = 21 Then
        System
    End If

End Sub


' General purpose
'$Include: 'KeyInput.bm'
'$Include: 'QPProEqu.bm'
'$Include: 'StringManip.bm'
'$Include: 'StatRows.bm'
'$Include: 'QBWRITE.bm'

' For Utils
'$Include: 'BoxRoutines.bm'
'$Include: 'ConfigureDrives.bm'
'$Include: 'FileTeamSelection.bm'
'$Include: 'TITLE.bm'
'$Include: 'ALIGN.BAS'
'$Include: 'BLANKCON.BAS'
'$Include: 'BLANKORG.BAS'
'$Include: 'BLANKPRO.BAS'
'$Include: 'CAREDIT.BAS'
'$Include: 'CAREER.BAS'
'$Include: 'CARLDR.BAS'
'$Include: 'CARVIEW.BAS'
'$Include: 'CNGTM.BAS'
'$Include: 'COMPCON.BAS'
'$Include: 'COMPLEAG.BAS'
'$Include: 'COMPNATL.BAS'
'$Include: 'CONVERT.BAS'
'$Include: 'CREATCON.BAS'
'$Include: 'CREATNATL.BAS'
'$Include: 'CREATLEAG.BAS'
'$Include: 'DRAFT.BAS'
'$Include: 'HD2HDCON.BAS'
'$Include: 'HD2HDLEAG.BAS'
'$Include: 'LOOKY.BAS'
'$Include: 'MERGE.BAS'
'$Include: 'NEWLDR.BAS'
'$Include: 'NEWLDRST.BAS'
'$Include: 'REC.BAS'
'$Include: 'SCHEDULE.BAS'
'$Include: 'SEECON.BAS'
'$Include: 'SEELEAG.BAS'
'$Include: 'SEENATL.BAS'
'$Include: 'SINPUT.BAS'
'$Include: 'TINPUT.BAS'
'$Include: 'TRADE.BAS'
'$Include: 'QBFunctions.bm'

' For Game
'INCLUDE: 'FOOTBALL.BAS'


'----------------------------------------
'           FOOTBALL Subroutine
'----------------------------------------
'This subroutine serves as the main "source"
'for the action in the game. It steps the
'user through choosing game parameters and
'teams, as well as determining weather and
'other game time settings.
Sub FOOTBALL ()

    Shared actualAttendance&, avgAttendance&

    _Title "3-in-1 Football v" + GAME_VERSION$ + " - GAME TIME!"

    Dim afterConv, applyOnKO
    Dim fgGood
    Dim isFCPuntInt, isIllBlock, isOffHold
    Dim perFoulCall, playResolved
    Dim rbStatus, skipRunoff
    Dim ydsAttempted, ydsForConv
    Dim warningTime

    Dim qbRushAvg!

    Shared pendingPenString$, scheduleFile$

    Shared autoAccept
    Shared deadBall, defPenThisPlay
    Shared evalDown, flagOnPlay
    Shared freePlayYdsGained, koPenalty
    Shared pendingFlag, prPenalty
    Shared spotFoul, spotFromGain
    Shared tbLine, tickerStart, winTeam

    Shared downYds!, evalYdsToFirst!, pendingPenYds!

    Shared hasRunRev(), hasRunRBPass()

    Shared location$(), overtime$()
    Shared playMode$()
    Shared rulesType$(), ruleYrPro$(), ruleYrColl$()
    Shared yesNoText$()

    Color 7, 0
    Cls

    Randomize Timer

    '----------------------------------------
    '        INITIALIZE ALL VARIABLES
    '----------------------------------------
    Call InitVar
    convState = -2

    '----------------------------------------
    '         DETERMINE GAME OPTIONS
    '----------------------------------------
    If Not _FileExists(cfgPath$ + "DEFAULT") Then

        Open cfgPath$ + "DEFAULT" For Output As #3

        'Player option
        Print #3, 3

        'Rules Type
        Print #3, 1

        'Home Field
        Print #3, 1

        'PBP Delay
        Print #3, 1.2

        'Stop clock on 1st down?
        Print #3, 0

        'Pro Rules Options
        Print #3, 9

        'College Rules Options
        Print #3, 11

        'Overtime setting
        Print #3, 0

        'Sound option
        Print #3, 1

        Close #3

    End If

    Open cfgPath$ + "DEFAULT" For Input As #4
    Input #4, playerOpt
    Input #4, ruleOptType
    Input #4, gameLoc ' Home Field Advantage
    Input #4, pbpDelay!
    Input #4, firstDownClockOpt
    Input #4, ruleOptPro
    Input #4, ruleOptColl
    Input #4, overtimeOpt 'Overtime setting
    If Not EOF(4) Then
        Input #4, sndOpt
    End If
    Close #4

    If _FileExists(cfgPath$ + "TICKER") Then

        Open cfgPath$ + "TICKER" For Input As #5

        For I = 1 To 32:
            For I1 = 0 To 1:
                For I2 = 1 To 14
                    Input #5, SX%(I, I1, I2)
                Next
            Next
        Next

        For I = 1 To 32
            For I1 = 0 To 1
                Input #5, SX$(I, I1)
            Next
        Next

        For I = 1 To 32
            Input #5, ST%(I)
        Next

        Close #5

        useTicker = 1

    Else

        useTicker = 0

    End If

    'Load game in-progress, if there is one
    If _FileExists(cfgPath$ + "GAME82") Then

        Open cfgPath$ + "GAME82" For Input As #6

        Input #6, scheduleFile$

        For I = 0 To 2:
            Input #6, schedGame(I)
        Next

        Close #6

        currGame = schedGame(0) + schedGame(2)

        'Open cfgPath$ + "pbplog" + Str$(currGame) For Append As #11
        Open cfgPath$ + "pbplog" For Append As #11

        If Not _FileExists(scheduleFile$) Then

            'Notify user that game won't execute
            MsgText$ = "CAN'T FIND OR LOAD TARGET SCHEDULE.  PRESS ANY KEY TO RETURN TO MENU"
            BoxWidth = 18
            BoxHeight = (Len(MsgText$) / BoxWidth) + 3 'top and box lines + 1 extra
            Locate ((LAST_ROW - BoxHeight) / 2), (80 - ((BoxWidth + 2) / 2))
            Call CSMsgBox(MsgText$, BoxWidth, PASS)
            I$ = GetKeyPress$
            Call CSMsgBox("", 0, PASS)

            earlyExit = 1

        Else

            'Read in schedule options
            Open scheduleFile$ For Random As #7 Len = SCHEDULE_SIZE_BYTES

            For X = 0 To 20
                Field #7, X * 2 As X$, 2 As Q$(X + 1), SCHEDULE_SIZE_BYTES - 2 - 2 * X As X$
            Next

            Field #7, 42 As X$, 5 As Q$(22), 5 As Q$(23), 2 As Q$(24), 2 As Q$(25)

            Get #7, schedGame(0) + schedGame(2)

            For X = 0 To 20:
                schedOptions(X) = CVI(Q$(X + 1))
            Next

            For X = 0 To 1:
                diskIDs$(X) = Q$(22 + X)
            Next

            Close #7

            autoPlay = 1

        End If

    Else

        Open cfgPath$ + "pbplog" For Append As #11

    End If

    If autoPlay = 1 Then

        Call AUTOSETUP(goodTeam)

        If goodTeam = 0 Then

            'Notify user that game won't execute
            MsgText$ = "ATTEMPTED TO LOAD AN INVALID TEAM. PRESS ANY KEY TO RETURN TO MENU"
            BoxWidth = 18
            BoxHeight = (Len(MsgText$) / BoxWidth) + 3 'top and box lines + 1 extra
            Locate ((LAST_ROW - BoxHeight) / 2), (80 - ((BoxWidth + 2) / 2))
            Call CSMsgBox(MsgText$, BoxWidth, PASS)
            I$ = GetKeyPress$
            Call CSMsgBox("", 0, PASS)

            earlyExit = 1

        End If

    Else

        goalPostAdj = 0

        Do

            Color 15, 0
            Cls

            Color 2
            Print Tab(29); "SELECT OPENING OPTIONS"

            Locate 3, 2: Color 14
            Print "(1) ";
            Color 15: Print playMode$(playerOpt)
            Locate 4, 2: Color 14
            Print "(2) ";
            Color 15: Print "VISITING TEAM: ";
            Color teamRat_GAME(0, 2), teamRat_GAME(0, 1): Print gameTeams$(0)
            Locate 5, 2: Color 14, 0
            Print "(3) ";
            Color 15: Print "HOME TEAM: ";
            Color teamRat_GAME(1, 2), teamRat_GAME(1, 1): Print gameTeams$(1)
            Locate 6, 2: Color 14, 0
            Print "(4) ";
            Color 15: Print "GAME LOCATION: "; location$(gameLoc)
            Locate 7, 2: Color 14
            Print "(5) ";
            Color 15: Print "TYPE OF GAME: "; rulesType$(ruleOptType)
            Locate 8, 2: Color 14
            Print "(6) ";
            Color 15: Print "PRO RULES: "; ruleYrPro$(ruleOptPro)
            Locate 9, 2: Color 14
            Print "(7) ";
            Color 15: Print "COLLEGE RULES: "; ruleYrColl$(ruleOptColl)
            Locate 10, 2: Color 14
            Print "(8) ";
            Color 15: Print "SUDDEN DEATH: "; overtime$(overtimeOpt)
            Locate 11, 2: Color 14
            Print "(9) ";
            Color 15: Print "START GAME"
            Locate 12, 2: Color 14
            Print "(0) ";
            Color 15: Print "SAVE SETTINGS"
            Locate 13, 2: Color 14
            Print "(A) ";
            Color 15: Print Using "PLAY-BY-PLAY DELAY (SECS): ##.#"; pbpDelay!
            Locate 14, 2: Color 14
            Print "(B) ";
            Color 15: Print "SOUND ENABLED: "; yesNoText$(sndOpt)

            Locate 16, 2: Color 14
            Print "NOTE:: "
            Color 15

            Locate , 2: Print "*NCAA*  1968+, CLOCK STOPPED AFTER A 1ST DOWN"
            Locate , 3: Print "        PRE-1984, PASS INTERFERENCE SPOTTED AT INFRACTION"
            Locate , 3: Print "        1992+, ADVANCING FUMBLE ALLOWED"
            Locate , 3: Print "        HOLDING: PRE-1981, 15 YDS; 1981+ 10 YDS @ PT OF INFRACTION"
            Locate , 2: Print "*PRO*   PRE-1974, GOAL POSTS ON GOAL, BALL ON 20 AFTER MISS FG"
            Locate , 3: Print "        1994+, 2-PT CONVERSION, MISSED FG @ POINT OF KICK"
            Locate , 3: Print "        2017+, 10 MINUTE OT, 2 TOs, EACH TEAM POSSESS + FIRST SCORE WINS"
            Locate , 3: Print "        HOLDING: PRE-1974, 15 YDS; 1974-77, 10 YDS RUN / 15 YDS PASS;"
            Locate , 3: Print "                  1978+, 10 YDS ON ALL";
            Locate , 3: Print "        KO: PRE-1974 @ 40 YL; 1974-1993 @ 35 YL";
            Locate , 3: Print "            1994-2010 @ 30 YL; 2011+ @ 35 YL"

            Do

                Color 7

                I$ = GetKeyPress$

                Call LetterToNumber(I$, setting)

            Loop Until setting >= 0 And setting <= 11 Or I$ = Chr$(27) Or UCase$(I$) = Chr$(17) Or UCase$(I$) = "Q"

            If I$ <> Chr$(27) And UCase$(I$) <> "Q" And UCase$(I$) <> Chr$(17) Then

                Select Case setting

                    Case 0:
                        Open cfgPath$ + "DEFAULT" For Output As #8
                        Print #8, playerOpt
                        Print #8, ruleOptType
                        Print #8, gameLoc ' Home Field advantage
                        Print #8, pbpDelay!
                        Print #8, firstDownClockOpt
                        Print #8, ruleOptPro
                        Print #8, ruleOptColl
                        Print #8, overtimeOpt
                        Print #8, sndOpt
                        Close #8

                    Case 1
                        playerOpt = playerOpt + 1
                        If playerOpt > 3 Then playerOpt = 0

                    Case 2:
                        Call ChooseGameTeam(diskIDs$(0), NTMS, teamNbr, gameTeams$(0), 0)
                        teamIdx_GAME(0) = teamNbr

                    Case 3:
                        Call ChooseGameTeam(diskIDs$(1), NTMS, teamNbr, gameTeams$(1), 1)
                        teamIdx_GAME(1) = teamNbr

                    Case 4:
                        gameLoc = gameLoc + 1
                        If gameLoc = 3 Then gameLoc = 1

                    Case 5:
                        ruleOptType = ruleOptType + 1
                        If ruleOptType = 5 Then ruleOptType = 0

                    Case 6:
                        ruleOptPro = ruleOptPro + 1
                        If ruleOptPro > 11 Then ruleOptPro = 0

                    Case 7
                        ruleOptColl = ruleOptColl + 1
                        If ruleOptColl > 11 Then ruleOptColl = 0

                    Case 8:
                        overtimeOpt = overtimeOpt + 1
                        If overtimeOpt > 8 Then overtimeOpt = 0

                    Case 9:
                        '

                    Case 10
                        Do
                            Locate 13, 32
                            Input pbpDelay!
                        Loop Until pbpDelay! >= 0

                    Case 11
                        sndOpt = 1 - sndOpt

                End Select

                If setting >= 4 Then

                    goalPostAdj = 0
                    firstDownClockOpt = 0

                    If ruleOptType > 0 And ruleOptPro <= 1 Then
                        'Pro, Pre-1974
                        goalPostAdj = -10
                    End If

                    If ruleOptType = 4 Then
                        'WFL
                        goalPostAdj = 0
                    End If

                    If ruleOptType = 0 And ruleOptColl = 0 Then
                        'College, Pre-1868
                        firstDownClockOpt = 1
                    End If

                End If

            End If

        Loop Until (setting = 9 And gameTeams$(0) <> "" And gameTeams$(1) <> "") Or I$ = Chr$(27) Or I$ = Chr$(17) Or UCase$(I$) = "Q"

        If I$ <> Chr$(27) And UCase$(I$) <> Chr$(17) And UCase$(I$) <> "Q" Then

            'TICKER PROMPT
            Cls
            Color 3

            Call TEAMBOX(7, 1)

            Locate 7, 11

            Print "IF YOU ARE USING THE 10 MINUTE TICKER OPTION FOR THIS GAME,"
            Locate , 11: Print "ENTER STARTING TIME FOR GAME IN THIS FORMAT"
            Locate , 11: Print "(EXAMPLES: 1:00P, 11:30A). OTHERWISE, JUST HIT ENTER"
            Print
            Locate , 11: Input "START TIME: "; startTime$

            L = Len(startTime$)

            If L < 4 Then
                startTime$ = "1:00P"
            Else
                If L = 5 Then HR = Val(Left$(startTime$, 1)): MIN = Val(Mid$(startTime$, 3, 2))
                If L = 6 Then HR = Val(Left$(startTime$, 2)): MIN = Val(Mid$(startTime$, 4, 2))
            End If

            tickerMeridian$ = Right$(startTime$, 1)

            If UCase$(tickerMeridian$) = "P" And Left$(startTime$, 2) <> "12" Then HR = HR + 12

            TM = HR * 60 + MIN
            tickerStart = Int(TM / 30) - 18

        Else

            earlyExit = 1

        End If

    End If

    'If we've run into issues so far...
    If earlyExit = 1 Then
        Close #11
        Exit Sub
    End If


    '----------------------------------------
    '    AUTO-DETERMINE OTHER OPTIONS
    '----------------------------------------

    ' Determine computer team
    Select Case playerOpt

        Case 1:
            playerMode = 1
            compTeam = 0

        Case 2:
            playerMode = 1
            compTeam = 1

        Case 3:
            playerMode = 2

    End Select

    'playerMode represents the following values:
    '   0 = Human
    '   1 = Computer Team
    '   2 = PC vs. PC

    For I = 0 To 1:
        'If disk ID has alpha-char, or is only 3 characters,
        'then assume the year is the first 2 chars
        If CheckString%(diskIDs$(I)) = 1 Or Len(diskIDs$(I)) <= 3 Then
            teamYears(I) = GetTeamYear%(Left$(gameTeams$(I), 2))
        Else
            'If we have 4 or more characters,
            'then Val will return the first 4 digits
            teamYears(I) = Val(RTrim$(diskIDs$(I)))
        End If

    Next I

    'If (leagRat_GAME(P1, 7)/100 > 65)
    If teamYears(impactTeam) <= 1956 Then
        If teamYears(impactTeam) <= 1944 Then
            'Before 1944
            rushEra = 1
        Else
            '1945 - 1956
            rushEra = 2
        End If

    Else
        '1956+
        rushEra = 0
    End If

    If rushEra > 0 Then
        Call GetDefensiveEra(defenseEra)
    End If

    'Populate menu choices for defense formation
    'This is based on eras before and after
    'passing was more common
    Select Case rushEra

        Case 0
            'Modern era defense
            If ruleOptType > 0 Then

                'Pro game: change from 5-2 to 3-4
                For I = 1 To 10

                    'Update def. formations
                    If Left$(defFormation$(I), 3) = "5-2" Then
                        defFormation$(I) = "3-4" + Right$(defFormation$(I), Len(defFormation$(I)) - 3)
                    End If

                Next

            End If

            For J1 = 1 To 10:
                defPlay$(J1) = defFormation$(J1)
            Next

        Case 1
            'Heavy rushing defense
            For J1 = 1 To 10:
                defPlay$(J1) = defFormEraA$(J1)
            Next

        Case 2
            'Heavy rushing defense
            If defenseEra = 3 And ruleOptType > 0 Then

                'Pro teams would likely still run a 7-2
                'Efficiency is close to 6-2 so here we
                'are just changing the name
                For I = 1 To 10

                    'Update def. formations
                    If Left$(defFormEraB$(I), 3) = "6-2" Then
                        defFormEraB$(I) = "7-2" + Right$(defFormEraB$(I), Len(defFormEraB$(I)) - 3)
                    End If

                Next

            End If

            For J1 = 1 To 10:
                defPlay$(J1) = defFormEraB$(J1)
            Next

    End Select

    'Determine attendance
    ' ** In the future, we could break this up
    ' ** by averages over each decade, based on
    ' ** available data (specifics not often recorded)
    If gameLoc = 2 Then

        'Neutral stadium and attendance
        gameStadium$ = "NEUTRAL FIELD"

        'These averages should be pretty accurate for
        'at least years 1980 +
        If ruleOptType = 0 Then
            'Random # 5,000 - 35,000 for College
            actualAttendance& = Int(Rnd(1) * 30000) + 5000
        Else
            'Random # 50,000 - 80,000 for Pro
            actualAttendance& = Int(Rnd(1) * 30000) + 50000
        End If

    Else

        If Not _FileExists(diskPaths$(0) + DATA_FILE_NAME$ + "." + diskIDs$(gameLoc)) Then

            'Generic stadium and attendance
            gameStadium$ = "MEMORIAL STADIUM"

            If ruleOptType = 0 Then
                'College: assume medium-sized stadium
                estimatedCapacity& = 50000
                'Random attendance: 60% to 95% of capacity
                fillRate = 0.60 + (Rnd(1) * 0.35)
            Else
                'Pro: assume larger stadium
                estimatedCapacity& = 65000
                'Random attendance: 75% to 98% of capacity
                fillRate = 0.75 + (Rnd(1) * 0.23)
            End If
            
            actualAttendance& = Int(estimatedCapacity& * fillRate)

        Else

            Open diskPaths$(0) + DATA_FILE_NAME$ + "." + diskIDs$(gameLoc) For Random As #9 Len = DATA_SIZE_BYTES

            Field #9, 15 As X$, 30 As Q$(1), 4 As Q$(3), 1 As Q$(4)

            Get #9, teamIdx_GAME(gameLoc)

            gameStadium$ = RTrim$(Q$(1))
            avgAttendance& = CVL(Q$(3))
            Z$ = Q$(4)

            Close #9

            'Determine attendance randomly
            If Z$ <> "x" Or avgAttendance& = 0 Then

                If Z$ <> "x" Then
                    'Generic stadium and attendance
                    gameStadium$ = "MEMORIAL STADIUM"
                End If

                If ruleOptType = 0 Then
                    'College: assume medium-sized stadium
                    estimatedCapacity& = 50000
                    'Random attendance: 60% to 95% of capacity
                    fillRate = 0.60 + (Rnd(1) * 0.35)
                Else
                    'Pro: assume larger stadium
                    estimatedCapacity& = 65000
                    'Random attendance: 75% to 98% of capacity
                    fillRate = 0.75 + (Rnd(1) * 0.23)
                End If
                
                actualAttendance& = Int(estimatedCapacity& * fillRate)

            Else
                'Average attendance +/ 5%
                If ruleOptType = 0 Then
                    'College attendance ranges 75% to 100% of max capacity
                    margin = avgAttendance& * .12
                Else
                    'Pro attendance ranges 90% to 100% of max capacity
                    margin = avgAttendance& * .05
                End If
                actualAttendance& = avgAttendance& + Int(Rnd(1) * margin * 2) - margin
            End If

        End If

    End If

    goalPostAdj = 0
    firstDownClockOpt = 0

    If teamRat_GAME(0, 2) = teamRat_GAME(1, 2) And teamRat_GAME(0, 1) = teamRat_GAME(1, 1) Then
        Call ColorChange
    End If

    If ruleOptType > 0 And ruleOptPro <= 1 Then
        'Pro, Pre-1974
        goalPostAdj = -10
    End If

    If ruleOptType = 4 Then
        'WFL
        goalPostAdj = 0
    End If

    If ruleOptType = 0 And ruleOptColl = 0 Then
        'College, Pre-1868
        firstDownClockOpt = 1
    End If

    Color 15, 0

    'Adjust Run/Pass distribution
    For team = 0 To 1

        'Run more often in inclement weather
        If climate(4) = -1 Then
            '5%-10%
            leagRat_GAME(team, 7) = leagRat_GAME(team, 7) + 5
        End If

        If climate(4) = -2 Then
            '10%-20%
            leagRat_GAME(team, 7) = leagRat_GAME(team, 7) + 10
        End If

        'What's the average threat each play poses for this team?
        'Formula = [Team Rush Avg * (% of Rush Plays)] + [Team Pass Avg * (% of Pass Plays) * (% Pass Comp) ]
        avgTmYdsPerPlay!(team) = (teamAverages(teamIdx, 0) * leagRat_GAME(P1, 7)) + _
                       (teamAverages(teamIdx, 1) * teamAverages(teamIdx, 3) * (100 - leagRat_GAME(P1, 7)))

    Next team

    Call NAMEEDIT

    For currTeam = 0 To 1

        If autoPlay = 1 Then
            'Automatic determine QB
            Erase activeKicker

            qbNumber(0) = schedOptions(5)

            If qbNumber(0) = 4 Then
                useRandomQB(0) = 1
                qbNumber(0) = 0
            Else
                qbMobility(0) = schedOptions(6)
            End If

            qbNumber(1) = schedOptions(8)

            If qbNumber(1) = 4 Then
                useRandomQB(1) = 1
                qbNumber(1) = 0
            Else
                qbMobility(1) = schedOptions(9)
            End If

            For I = 0 To 3
                qbRushIdx(currTeam, I) = -1
            Next I

            If useRandomQB(currTeam) = 0 Then

                Call BuildQBRushIdx(currTeam)

            Else

                'Assign a mobility rating based on the
                'QB contribution. Use the starter.
                qbContrib = GetQBRushPctGame%(qbacks$(currTeam, qbNumber(currTeam)), currTeam)
                qbMobility(currTeam) = GetQBMobility%(qbContrib)

            End If

        Else

            'Manual prompt for QB
            '  we could update the routine so that
            '  it can also handle autoPlay = 1
            Call CHOOSEQB(currTeam)

        End If

    Next currTeam

    'Set weather for non-dome stadium
    If teamRat_GAME(gameLoc, 3) <> 1 Then
        Call SETWEATHER
    End If

    Call SCOUT

    quarter = 1
    gameClock! = 900
    warningTime = 0
    playTimeCharged! = 0

    Call HALFSTART

    Call SETSCREEN

    If autoPlay <> 1 And playerMode <> 2 Then
        whistle& = _SndOpen("whistle.mp3")
    End If

    '----------------------------------------
    '           START OF GAME
    '----------------------------------------
    Call CoinToss

    ' ** Kickoff Choices **
    330 '
    If (ruleOptType > 0 And ruleOptPro < 8) Or (ruleOptType = 0 And ruleOptColl < 3 And teamYears(impactTeam) <> 1983) Then
        'NFL - Before 2008 | NCAA - Before 1983
        'There was no option to defer
        Call KickoffChoices(0)
    Else
        If quarter = 1 Then
            Call KickoffChoices(1)
        Else
            Call KickoffChoices(0)
        End If
    End If

    ' ** Ready for Kickoff **
    340 '

    'Make sure last play call doesn't factor into decisions
    'until a play is chosen by the offense
    playCall = -1

    'Reset tracking of play status
    playYdLine! = 0
    afterConv = 0

    Call SetChainMarker

    'Update scoreboard with kicking team
    Call StatusBoard

    'Set the down for purposes of handling penalties / possession
    currDown = 1

    'New possession
    kickoffDue = 0

    scoreX0 = 0

    Call CheckGameClock
    If gameClock! = 0 Then GoTo 3360

    Call Kickoff(kickChoice)

    Call ResetPlayState

    notReturned = 0

    Select Case teamYears(P1)

        Case teamYears >= 1939 And teamYears <= 1973
            'straight-on era, rare touchbacks
            avgKickDistEra = 53

        Case teamYears >= 1974 And teamYears <= 1993
            'soccer-style transition
            avgKickDistEra = 58

        Case teamYears >= 1994 And teamYears <= 2010
            'soccer-style universal
            avgKickDistEra = 62

        Case teamYears >= 2011 And teamYears <= 2023
            'peak leg strength, majority touchbacks post-2016
            avgKickDistEra = 66

        Case teamYears >= 2024
            'dynamic kickoff; kickers intentionally target landing zone
            avgKickDistEra = 50

    End Select

    Select Case kickChoice

        Case 0
            'Regular Kickoff
            oobRoll = Int(Rnd(1) * 10000) + 1

            If oobRoll >= 998 And oobRoll <= 1000 Then

                'Kickoff out-of-bounds
                If ruleOptType > 0 And ruleOptPro >= 10 Then
                    pbpString$ = "THE KICK ENDS UP JUST OUTSIDE THE LANDING ZONE!"
                Else
                    pbpString$ = "OH NO! THE KICK SAILS OUT-OF-BOUNDS!"
                End If

                Call PBP

                If teamYears(impactTeam) >= 1937 Then

                    pbpString$ = "THEY'LL WISH THEY COULD TAKE THAT BACK"
                    Call PBP

                    'Charge team with a penalty
                    gameStatsTeam(P1, 11) = gameStatsTeam(teamIdx, P1) + 1

                    'Swap defense and offense
                    Call CHANGEPOSS

                    'Research is required to confirm the speifics
                    'for NCAA; only pro years here are mapped

                    Select Case teamYears(P1)

                        Case 1920 To 1925
                            'Out-of-bounds is a live ball

                        Case 1926 To 1936
                            '-- TO DO: make a 5 yard penalty / re-kick
                            '-- FOR NOW, JUST ASSIGN A FIXED LINE
                            ydLine = 35

                        Case 1937
                            ydLine = 35

                        Case 1938
                            ydLine = 45

                        Case 1939 To 1943
                            'Ball placed at spot
                            'Assign a random yard line based on where the kick went out
                            'This is based on a distribution from average kick distances
                            '-- Rules for 1942-1943 may be different; not yet confirmed
                            Call KickoffLine(0, 0)
                            ydLine = ydLine + (avgKickDistEra * KOTouchedOOBFraction#)

                        Case 1944 To 1986
                            'No change

                        Case 1987 To 2010
                            ydLine = ydLine + 30

                        Case 2011 To 2023
                            ydLine = ydLine + 25

                        Case Is >= 2024
                            ydLine = 40

                    End Select

                    ydsToScore = 100 - ydLine

                End If

            Else

                Call KickoffReturn(fairCatchZone, notReturned, penOnPlay)

                'Determine return yards based on returner's average
                If notReturned = 1 Then

                    If penOnPlay = 1 And fairCatchZone = 0 Then

                        totalSTPenalties = totalSTPenalties + 1

                        'Fair Catch Interference
                        pbpString$ = "*** PENALTY - " + gameTeams$(D) + " - FAIR CATCH INTERFERENCE ***"

                        If kickYL! <= 0 Then
                            'End Zone - penalty takes to the Touchback line
                            'This has already been done
                            'by the KickoffReturn routine
                            penaltyYds! = 0
                        Else
                            penaltyYds! = 15
                        End If

                        GoTo HANDLEPENALTY

                    End If

                Else

                    'Normal kick return
                    krResult = Int(Rnd(1) * 1000) + 1

                    Select Case krYdsPerRet(P1, kickRetIdx)

                        Case Is <= 8

                            Select Case krResult

                                Case 1 To 5
                                    'Kick return for TD - 0.5% chance
                                    ydsGained = 110

                                Case 6 To 20 '1.5% chance
                                    '45 to 65 yds + (-21 to to 3 yds); based on KR's avg - 7
                                    ydsGained = Int((Rnd(1) * 21) + 45) + (krYdsPerRet(P1, kickRetIdx) - 7) * 3

                                Case 21 To 70 '5% chance
                                    '25 to 45 ys + (-21 to to 3 yds); based on KR's avg - 7
                                    ydsGained = Int((Rnd(1) * 21) + 25) + (krYdsPerRet(P1, kickRetIdx) - 7) * 3

                                Case Is >= 71 '93% chance
                                    '15 to 25 yds  + (-21 to to 3 yds); based on KR's avg - 7
                                    ydsGained = Int((Rnd(1) * 10) + 15) + (krYdsPerRet(P1, kickRetIdx) - 7) * 3

                            End Select

                        Case 9
                            If krResult <= 12 Then
                                'Kick return for TD - 1.2% chance
                                ydsGained = 110
                            Else
                                '15 to 33 yds
                                ydsGained = Int((Rnd(1) * 19) + 15)
                            End If

                        Case Is >= 10
                            If krResult <= 20 Then
                                'Kick return for TD - 2% chance
                                ydsGained = 110
                            Else
                                '15 to 33 yds + (3 yds / int value of return average > 10)
                                'So a returner with 12 yard average would be 21 to 39 yards
                                ydsGained = Int((Rnd(1) * 19) + 15) + (krYdsPerRet(P1, kickRetIdx) - 10) * 3
                            End If

                    End Select

                    ydLine = kickYL!

                    'Normal return yardage
                    playContext = 3

                    ydsToScore = 100 - ydLine
                    Call StatusBoard

                    startYds = 100 - ydLine
                    endYds = startYds - ydsGained
                    Call MOVEBALL

                    'Yards gained is fixed at this point
                    '-- ADD IN "YARDS GAINED" PBP HERE

                    'Increase return attempts
                    gameStatsPlayer(P1, kickRetIdx, 14) = gameStatsPlayer(P1, kickRetIdx, 14) + 1

                    returnYL! = ydsGained + kickYL!

                    If returnYL! <= (0 - YDS_TOLERANCE!) Then

                        'Returner didn't make it out of the endzone
                        Call Touchback(tbLine, 1)

                    Else

                        'Set ball marker to where the return ended
                        ydLine = returnYL!

                        If IsTouchdown(returnYL!) Then
                            'For stats, gain only counts to goal line
                            ydsGained = 100 - kickYL!
                        End If

                        kickPrevLongYds = gameLongKRYds(P1, kickRetIdx)
                        kickPrevLongTD$ = gameLongKRTD$(P1, kickRetIdx)

                        'Check for longest return
                        If ydsGained > gameLongKRYds(P1, kickRetIdx) Then

                            gameLongKRTD$(P1, kickRetIdx) = ""
                            gameLongKRYds(P1, kickRetIdx) = ydsGained

                            If IsTouchdown(returnYL!) Then
                                'Count it a TD
                                gameLongKRTD$(P1, kickRetIdx) = "t"
                            End If

                        End If

                        'Track return yards
                        gameStatsPlayer(P1, kickRetIdx, 15) = gameStatsPlayer(P1, kickRetIdx, 15) + ydsGained
                        kickRetYdsCredited! = ydsGained
                        kickRetCredited = 1

                        'Roll for a return penalty
                        koPenaltyChance = Int(Rnd(1) * 1000) + 1

                        If koPenaltyChance >= KO_PENALTY_THRESHOLD - teamRat_GAME(P1, 0) Then
                            flagOnPlay = 1
                        End If

                        If fumbPlayType > -1 And Not IsTouchdown(returnYL!) Then

                            'Check for fumble - kick return (normal)
                            fumbPlayType = 3
                            Call CheckFumble(fumbPlayType, ballFumbled)

                            If ballFumbled = 1 Then

                                If flagOnPlay = 1 Then
                                    foulLine = kickReturnFoulSpot%(kickYL!, ydsGained)
                                    isOffsides = 0
                                    Call PenaltyOnKickoff(kickYL!, returnYL!, foulLine, autoFirst, isOffsides)
                                    Call KickStateSave(1)
                                End If

                                Call FumblePBP
                                GoTo 650
                            End If

                        End If

                        '4 - 7 secs for returned kick
                        Call AddPossessionTime(P1, 4, 7)

                        If IsTouchdown(returnYL!) Then

                            'Increase return touchdowns
                            gameStatsPlayer(P1, kickRetIdx, 16) = gameStatsPlayer(P1, kickRetIdx, 16) + 1

                            pbpStr = Int(Rnd(1) * 4) + 1

                            Select Case pbpStr

                                Case 1
                                    pbpString$ = kickRet$(P1, kickRetIdx) + " MAKES A MAN MISS - THIS COULD BE HUGE!"

                                Case 2
                                    pbpString$ = "HE'S PICKING UP SPEED AND LEAVING COVERAGE BEHIND!"

                                Case 3
                                    pbpString$ = kickRet$(P1, kickRetIdx) + " HAS SOME DAYLIGHT AHEAD OF HIM!"

                                Case 4
                                    pbpString$ = "HE SEEMS TO BE SLIPPING PAST THE COVERAGE WITH EASE!"

                            End Select

                            Call PBP

                            If flagOnPlay = 1 Then
                                scorePenaltyType = 3
                            End If

                            GoTo 3200

                        End If

                        If flagOnPlay = 1 Then
                            foulLine = kickReturnFoulSpot%(kickYL!, ydsGained)
                            isOffsides = 0
                            Call PenaltyOnKickoff(kickYL!, returnYL!, foulLine, autoFirst, isOffsides)
                            koPenalty = 1
                            GoTo HANDLEPENALTY
                        End If

                        Call CheckGameClock
                        If gameClock! = 0 Then GoTo 3360

                    End If 'Done checking ball position

                End If 'Done processing kick return

            End If 'Done processing kick result

        Case 1
            'Squib Kick
            kickingTeam = P1
            receivingTeam = D
            kickRetCredited = 0

            Call SQUIB

            returnYL! = ydLine

            '3% chance of penalty on squib kick
            'Rolled before the fumble check so a fumble doesn't skip it
            If d100% >= 97 Then
                flagOnPlay = 1
            End If

            If fumbPlayType > -1 And Not IsTouchdown(ydLine) Then

                'Check for fumble - kick return (squib)
                fumbPlayType = 3

                Call CheckFumble(fumbPlayType, ballFumbled)

                If ballFumbled = 1 Then

                    If flagOnPlay = 1 Then
                        foulLine = kickReturnFoulSpot%(kickYL!, ydsGained)
                        isOffsides = 0
                        Call PenaltyOnKickoff(kickYL!, returnYL!, foulLine, autoFirst, isOffsides)
                        Call KickStateSave(1)
                    End If

                    Call FumblePBP
                    GoTo 650
                End If

            End If

            Call AddPossessionTime(P1, 4, 7)

            If flagOnPlay = 1 Then
                foulLine = kickReturnFoulSpot%(kickYL!, ydsGained)
                isOffsides = 0
                Call PenaltyOnKickoff(kickYL!, returnYL!, foulLine, autoFirst, isOffsides)
                koPenalty = 1
                GoTo HANDLEPENALTY
            End If

            Call CheckGameClock
            If gameClock! = 0 Then GoTo 3360

        Case 2
            'Onside Kick
            Call ONSIDE
            kickingTeam = P1
            receivingTeam = D
            kickRetCredited = 0

            currDown = 1
            ydsToFirst = 10

            Call CheckGameClock
            If gameClock! = 0 Then GoTo 3360

    End Select

    GoTo 700

    '----------------------------------------
    '           END OF GAME!!!
    '----------------------------------------

    '================================================================================
    ' Below are all the different GoTo branches for the gameplay
    ' These have not been worked out into a different flow
    ' yet for the game's logic.
    '================================================================================

    '----- NOODLE -----

    650 '
    'Team Fumbles
    gameStatsTeam(P1, 9) = gameStatsTeam(P1, 9) + 1

    fumbTeam = P1
    pendingScore = 0

    Select Case playContext

        Case 9
            'QB pitch / run
            offRecovChance = 65

            If ydsGained < 0 Then
                'behind the line: offense is closest to it
                offRecovChance = 65
            Else
                offRecovChance = Int(Rnd(1) * 11) + 50
            End If

        Case 13
            'Field goal bad snap; holder is 7 yards back with rush coming
            offRecovChance = 65

        Case 14
            'Fumbled snap: the QB is right on top of it
            offRecovChance = Int(Rnd(1) * 3) + 97

        Case Else
            '50-60% chance of offense recovering
            offRecovChance = Int(Rnd(1) * 11) + 50

    End Select

    If d100% <= offRecovChance Then

        'The team that had the ball, keeps it
        If playContext = 14 Then
            pbpString$ = YardageResultStr$("HE", "JUST A LITTLE FROM FALLING ON IT", "FALLS ON IT NEAR")
        Else
            pbpString$ = gameTeams$(P1) + " RECOVERS!!"
        End If

        Call PBP

        fumbRetYdLine! = ydLine

        I = 50
        playSegment = 1

        ' *** PENDING FOUL CHECK (fumble path) ***
        'Pre-snap foul allowed to play out
        If pendingFlag = 1 Then

            pbpString$ = pendingPenString$
            If pendingFoulTeam = P1 Then
                penaltyYds! = -Abs(pendingPenYds!)
            Else
                penaltyYds! = Abs(pendingPenYds!)
            End If

            'Fumble plays arrive with the play already resolved
            'Inform the decline path not to apply the gain or advance the down again
            playResolved = 1
            scorePenaltyType = 0

            playResultTD = 0
            playResultSafety = 0

            GoTo HANDLEPENALTY
        End If

        'Foul on punt/kick return
        If pendingFlag = 2 Then

            Call KickStateRestore

            'Kicking team recovered fumble
            'enforce from where play ended
            isRetBase = 1
            scorePenaltyType = 0
            playResultTD = 0
            playResultSafety = 0

            'Kicking-team foul: enforce from where the play ended.
            'A return-team foul restores the spot (foul / end of the return)
            'kickEnforceYdLine! = ydLine
            If penaltyYds! > 0 Then
                kickEnforceYdLine! = ydLine
            End If

            If kickPendingType = 2 Then
                prPenalty = 1
                'Punt penalty decision reads the sign relative to the offense
                penaltyYds! = penaltyYds!
            Else
                koPenalty = 1
            End If

            'Fumble would have scored; decline needs to allow it
            If pendingScore = 1 Then
                playResultTD = 1
            End If
            If pendingScore = 2 Then
                playResultSafety = 1
            End If

            GoTo HANDLEPENALTY
        End If

        GoTo 3303

    Else

        'The team that had the ball, loses it (turnover)
        pbpString$ = ""

        If defSacks(D) <> 0 Then
            pbpString$ = defSackNames$(D, GetSackPlayer%) + " OF "
        End If

        pbpString$ = pbpString$ + gameTeams$(D) + " RECOVERS!!"
        Call PBP

        'Team Fumbles Lost
        gameStatsTeam(P1, 10) = gameStatsTeam(P1, 10) + 1

        If isOT = 1 And overtimeOpt >= 6 Then
            'Track OT possessions
            otPossBeforeSwap = nbrPossOT(D)
            nbrPossOT(D) = 1
        End If

        currDown = 1
        ydsToFirst = 10

        ydLine = 100 - ydLine
        fumbRetYdLine! = ydLine

        Call CHANGEPOSS
        ballFumbled = 2

        Call SetChainMarker

        If ruleOptType > 0 Or (ruleOptType = 0 And ruleOptColl >= 7) Then
            'Fumble Return
            'Only allowed in Pro Rules or College after 1991
            RN1 = Int(Rnd(1) * 3) + 1

            If RN1 > 2 Then
                '33% chance of a return with the fumble
                playContext = 10

                '5% chance of return for TD
                'This is a bit higher than the 4.75% actual
                If d100% > 95 Then
                    fumbRetYards! = 100
                Else
                    fumbRetYards! = Int(Rnd(1) * 18)
                End If

                fumbRetYards! = fumbRetYards! + (Int(Rnd(1) * 11) - 5) / 10
                fumbRetYdLine! = ydLine + fumbRetYards!

                If IsTouchdown(fumbRetYdLine!) Then
                    'For stats, gain only counts to goal line
                    fumbRetYards! = 100 - ydLine
                End If
                
                startYds = 100 - ydLine
                endYds = 100 - fumbRetYdLine!
                Call MOVEBALL

                pbpString$ = "RETURNED FOR "

                penaltyRoll = Int(Rnd(1) * 33333) + 1

                If penaltyRoll = 33333 Then
                    '  Illegal Batting  (10 yd penalty) 1 / year
                    '  Illegal Kicking  (10 yd penalty) 1 / year
                    '  Holding
                End If

                If IsTouchdown(fumbRetYdLine!) Then

                    gainShown = ShownYards%(ydLine, 100 - ydLine)
                    If gainShown < 1 Then gainShown = 1
                    
                    yardText$ = YardsGainedStr$(gainShown)
                    pbpString$ = pbpString$ + yardText$ + YardUnit$(yardText$)
                    Call PBP

                    GoTo 3200

                Else

                    gainShown = ShownYards%(ydLine, fumbRetYards!)

                    If gainShown <= 0 Then
                        pbpString$ = "THEY'LL HAVE TO SORT THIS ONE OUT FROM THE PILE."
                    Else
                        yardText$ = YardsGainedStr$(gainShown)
                        pbpString$ = pbpString$ + yardText$ + YardUnit$(yardText$)
                    End If

                    Call PBP

                    If IsSafety(fumbRetYdLine!) Then

                        'Foul on the play is decided first
                        If pendingFlag > 0 Then
                            pendingScore = 2
                            GoTo FumbleFoulCheck
                        End If

                        GoTo 3250
                    End If

                    ydLine = fumbRetYdLine!

                End If

            End If

        Else

            'Need to mark where fumble happened
            'even without a return
            fumbRetYdLine! = ydLine

        End If

        If ydLine >= (90 - YDS_TOLERANCE!) Then
            ydsToFirst = 100 - ydLine
        End If

        FumbleFoulCheck:
        ' *** PENDING FOUL CHECK (fumble path) ***
        'Pre-snap foul allowed to play out
        If pendingFlag = 1 Then

            pbpString$ = pendingPenString$
            If pendingFoulTeam = P1 Then
                penaltyYds! = -Abs(pendingPenYds!)
            Else
                penaltyYds! = Abs(pendingPenYds!)
            End If

            'Fumble plays arrive with the play already resolved
            'Inform the decline path not to apply the gain or advance the down again
            playResolved = 1
            scorePenaltyType = 0

            playResultTD = 0
            playResultSafety = 0

            'Fumble would have scored; decline needs to allow it
            'Fumble would have scored; decline needs to allow it
            If pendingScore = 1 Then
                playResultTD = 1
            End If
            If pendingScore = 2 Then
                playResultSafety = 1
            End If

            GoTo HANDLEPENALTY

        End If

        'Foul on punt/kick return
        If pendingFlag = 2 Then

            Call KickStateRestore

            isRetBase = 1
            scorePenaltyType = 0

            kickEnforceYdLine! = ydLine

            playResultTD = 0
            playResultSafety = 0

            If kickPendingType = 2 Then
                'Punts are scrimmage plays, so penalty yds
                'are relative to the offense, but possession just swapped
                penaltyYds! = -penaltyYds!
                prPenalty = 1
            Else
                koPenalty = 1
            End If

            'Fumble would have scored; decline needs to allow it
            If pendingScore = 1 Then
                playResultTD = 1
            End If
            If pendingScore = 2 Then
                playResultSafety = 1
            End If

            GoTo HANDLEPENALTY

        End If

    End If

    playSegment = 5

    GoSub 3900

    CheckPoss_OT:
    'Change of possession
    'College - setup next possession
    'Pro - evaluate score if other team has had the ball
    If isOT = 1 And ((overtimeOpt >= 3 And overtimeOpt <= 5) Or (overtimeOpt >= 6 And nbrPossOT(D) = 1) Or (overtimeOpt = 8 And otTDs(D) = 1)) Then
        GoTo 3364
    End If

    700 '
    'Pre-snap condition resets
    Call ResetPlayState

    afterConv = 0
    deadBall = 0
    flagOnPlay = 0
    playResolved = 0
    ydsAttempted = 0
    ydsGained = 0

    Call SetChainMarker

    Call DISPWEATHER

    If kickoffDue = 1 Then
        'Quarter End / Pending poss. or Kickoff
        kickoffDue = 0
        Call CHANGEPOSS
        If playContext = 7 Then
            'Free kick after a safety
            Call KickoffLine(applyOnKO, 1)
        Else
            Call KickoffLine(applyOnKO, 0)
        End If
        GoTo 340
    End If

    Call CheckGameClock
    If gameClock! = 0 Then GoTo 3360

    'Track the type of play for the previous call.
    'This helps us with decision making later,
    'and happens of course before we choose our next play
    Call UpdatePlayHistory(playCall, ydsGained)

    Do

        Call StatusBoard

        Call DEFMENU(defenseEra)

        'Offense Play Selection
        'Default to user-select
        autoPlaySelect = 0

        Do

            validPlay = 1

            If IsOffensePC Then

                userSelectBC = 0
                autoPlaySelect = 1

                'This chooses the call but not the intended player
                Call ComputerOffense

                chosenPlay = playCall

                'If a run play was not chosen, shift chosenPlay because
                'It should be a unique value over 14
                If playCall > 8 Then
                    chosenPlay = playCall + 6
                End If

            Else

                userSelectBC = 1
                autoPlaySelect = 0

                Do
                    3118 '
                    'Determine play call

                    Call FRAMEOPTION(10, P1)
                    Print "SELECT OFFENSE "; gameTeams$(P1)

                    For playCall = 0 To 4:
                        Locate 11 + playCall, 14
                        Print playCall; "- "; playSelect$(playCall); Tab(41); playCall + 5; "- "; playSelect$(playCall + 5)
                    Next playCall

                    Locate , 15
                    Print "G - GADGET PLAY"; Tab(42); "T - CALL TIMEOUT"

                    Do

                        I$ = GetKeyPress$

                        If I$ = "8" Then
                            'Ten minute ticker
                            I$ = "K"
                        End If

                        If UCase$(I$) = Chr$(17) Then
                            'System
                            Exit Sub
                        End If

                        ' *** Select Gadget Play ***
                        If UCase$(I$) = "G" Then

                            Call FRAMEOPTION(8, P1)
                            Print "SELECT GADGET PLAY "; gameTeams$(P1)

                            For G2 = 1 To 3:
                                Locate 11 + G2, 14
                                Print G2; "- "; gadget$(G2)
                            Next G2

                            Do
                                I$ = GetKeyPress$

                                If I$ <> Chr$(27) Then
                                    G2 = Val(I$)
                                End If

                            Loop Until G2 >= 1 And G2 <= 3 Or I$ = Chr$(27)

                            Screen , , 0, 0

                            If I$ = Chr$(27) Then
                                GoTo 3118
                            End If

                            Select Case G2

                                Case 1
                                    ' *** FLEA FLICKER ***
                                    Call FLEA(ffSuccess)

                                    If ffSuccess <= ffPctSuccess Then
                                        'Not able to get the pass off
                                        playType = 1
                                        isSack = 1
                                        ydsGained = (Int(Rnd(1) * 6) + 10)

                                        'Sacked
                                        GoTo 3541

                                    Else

                                        playType = 2

                                        ydsGained = catchYds
                                        ydsAttempted = ydsGained

                                        If d100% <= intChance Then

                                            fleaFlicker = 2
                                            'Intercepted!
                                            GoTo 3552

                                        Else
                                            'Determine target WR for flea flicker
                                            targetWRName$ = wdRec$(P1, I3)
                                            I3 = I3 + 10

                                            If d100% <= catchPctSuccess Then
                                                fleaFlicker = 2
                                                GoTo 3586
                                            Else
                                                ydsGained = 0
                                                GoTo 3535
                                            End If

                                        End If

                                    End If

                                Case 2
                                    ' *** REVERSE, REVERSE! ***
                                    isReverse = 1

                                    GoSub 3128

                                    Call QBLINE

                                    playType = 1

                                    If userSelectBC = 1 Then

                                        userSelectBC = 0

                                        'PBP for reverse, along with
                                        'the corresponding gains
                                        Call REVGAIN
                                        GoTo 3416

                                    Else

                                        3181 '
                                        Call GetValidRunner(P1, I1, 0, rbStatus)
                                        GoTo ResolveRunner

                                    End If

                                Case 3
                                    ' *** HB PASS ***
                                    halfbackPass = 1
                                    playType = 2

                                    Call FRAMEOPTION(11, P1)
                                    Print "SELECT PASSER":
                                    For KK = 0 To 4
                                        Locate 12 + KK, 14
                                        Print KK; "-"; rbacks$(P1, KK); Tab(41); KK + 5; "-"; rbacks$(P1, KK + 5)
                                    Next KK

                                    Do
                                        I$ = GetKeyPress$
                                        I1 = Val(I$)
                                    Loop Until I1 >= 0 And I1 <= 9

                                    Screen , , 0, 0

                                    catchPctSuccess = 5

                                    If (coverage = 1 Or coverage = 3) And hasRunRBPass(P9) = 0 Then
                                        'Increase success if they haven't tried
                                        'the play before
                                        catchPctSuccess = 30
                                    End If

                                    '5-10% chance of interception
                                    intChance = Int(Rnd(1) * 6) + 5
                                    ydsGained = Int(Rnd(1) * 71) + 30
                                    catchYds = Int(Rnd(1) * 11) + 30

                                    hasRunRBPass(P9) = 1

                                    pbpString$ = qbacks$(P1, qbNumber(P1)) + " TAKES THE SNAP AND HANDS OFF TO " + rbacks$(P1, I1)
                                    Call PBP

                                    pbpString$ = rbacks$(P1, I1) + " HAS THE BALL AND WANTS TO THROW!!!"
                                    Call PBP

                                    I3 = Int(Rnd(1) * 3)
                                    pbpString$ = "HE HAS " + wdRec$(P1, I3) + " OPEN DOWNFIELD"
                                    Call PBP

                                    If coverage = 10 Or coverage = 11 Or coverage = 8 And d100% <= 35 Then
                                        ydsGained = (Int(Rnd(1) * 4) + 4)
                                        'Sacked
                                        GoTo 3541
                                    Else

                                        ydsGained = catchYds
                                        ydsAttempted = ydsGained

                                        If d100% <= intChance Then
                                            'Interception
                                            fleaFlicker = 1
                                            halfbackPass = 0
                                            'Intercepted!
                                            GoTo 3552
                                        Else
                                            'Determine target WR for HB pass
                                            targetWRName$ = wdRec$(P1, I3)
                                            I3 = I3 + 10

                                            If d100% <= catchPctSuccess Then
                                                fleaFlicker = 1
                                                GoTo 3586
                                            Else
                                                ydsGained = 0
                                                GoTo 3535
                                            End If
                                        End If
                                    End If

                            End Select

                        End If

                        If UCase$(I$) = "K" Then
                            GoTo 850
                        End If

                        If UCase$(I$) = "T" Then
                            Call TimeoutCalled(P1, periodOver, 0)
                            Call CheckGameClock
                            If gameClock! = 0 Then GoTo 3360
                            I$ = "10"
                            'If periodOver = 1 Then GoTo 3360
                        End If

                        offPlayChoice = Val(I$)

                    Loop Until offPlayChoice >= 0 And offPlayChoice <= 9

                    Screen , , 0, 0

                    ' *** Play Type Selection
                    Select Case offPlayChoice

                        Case 0

                            Call RUNMENU

                            Do
                                Locate 20, 27
                                Print "SELECT PLAY ";
                                Input playCall
                            Loop Until playCall >= 0 And playCall <= 15

                            If playCall = 0 Then
                                Screen , , 0, 0
                                GoTo 3118
                            End If

                            chosenPlay = playCall

                            'For some run types, map to a different
                            'playCall value so they have equivalent
                            'outcomes and adjustments applied

                            'Gap Sweep / Quick Pitch = Stretch Sweep
                            If playCall = 9 Or playCall = 10 Then playCall = 4

                            'Quick Trap = Long Trap
                            If playCall = 11 Then playCall = 7

                            'Isolation = Blast
                            If playCall = 12 Then playCall = 1

                            'Sprint Draw = Draw
                            If playCall = 13 Then playCall = 6

                            'Over the Top = Long Trap
                            If playCall = 14 Then playCall = 7

                            'Counter = Dive
                            If playCall = 15 Then playCall = 2

                        Case 1

                            Call PASSMENU

                            Do
                                Locate 19, 27
                                Print "SELECT PLAY ";
                                Input playCall
                            Loop Until playCall >= 0 And playCall <= 14

                            Screen , , 0, 0

                            If playCall = 0 Then GoTo 3118

                            'We have 15 run plays, so chosenPlay needs
                            'a unique value up to 29
                            chosenPlay = playCall + 15

                            'Here we are categorizing plays that are
                            'simply alternate names for the same thing

                            'Cross / Curl = Medium Pass
                            If playCall = 11 Or playCall = 12 Then playCall = 3

                            'Deep Post / Deep Corner = Long Pass
                            If playCall = 13 Or playCall = 14 Then playCall = 4

                            'playCall needs a unique value as well
                            'that represents a chosen play,
                            'not just a number on the menu
                            'So here we account for the
                            'presence of 8 run play types
                            playCall = playCall + 8

                        Case Is >= 2
                            'playCall needs a unique value; values of offPlayChoice from 3+
                            'will translate to 20+
                            playCall = offPlayChoice + 17

                    End Select

                Loop Until playCall <> 19 Or ydLine < 70

                If playCall = 26 Then playCall = 24

                'QB Sneak (playCall = 25)
                If offPlayChoice = 8 Then

                    pbpString$ = gameTeams$(P1) + " IS LETTING THE PLAY CLOCK WIND DOWN"
                    Call PBP

                    pbpString$ = "*** PENALTY - " + gameTeams$(P1) + " - DELAY OF GAME"
                    Call AppendPenaltyYards(0)
                    Call PBP

                    playSegment = 8
                    penaltyYds! = 5
                    loseDown = 0

                    'Reset ball carrier
                    rushBase = 0

                    GoTo 3326

                End If

                If offPlayChoice = 7 Then
                    playCall = 9
                    playType = 1
                    GoTo 3403
                End If

                If (quarter = 3 Or quarter = 1 Or gameClock! > 120) And playCall = 16 Then
                    pbpString$ = "CAN ONLY USE LAST 2 MIN. OF EACH HALF"
                    Call PBP
                    validPlay = 0
                End If

            End If

        Loop Until validPlay = 1

        'Determine intended ball carrier
        If autoPlaySelect = 0 Then

            If playCall = 8 Then
                Screen , , 0, 0
            End If

            If playCall >= 1 And playCall < 8 Then

                3128 '

                Call FRAMEOPTION(11, P1)

                Print "SELECT BALL CARRIER":

                For KK = 0 To 4

                    Locate 11 + KK, 14
                    Print KK; "- "; rbacks$(P1, KK);

                    If runnerOverused%(KK) Then
                        Print " ###"
                    Else
                        Print
                    End If

                    If rbRushContrib(P1, KK) = 100 Then GoTo CSELECT

                Next

                For KK = 0 To 4

                    Locate 11 + KK, 41
                    Print KK + 5; "- "; rbacks$(P1, KK + 5);

                    If runnerOverused%(KK + 5) Then
                        Print " ###"
                    Else
                        Print
                    End If

                    If rbRushContrib(P1, KK + 5) = 100 Then GoTo CSELECT

                Next KK

                CSELECT:
                Locate 17, 28: Print "C-COMPUTER SELECT"

                Do
                    I$ = GetKeyPress$

                    If UCase$(I$) = "C" Then
                        userSelectBC = 0
                    Else
                        userSelectBC = 1
                        I1 = Val(I$)
                    End If

                Loop Until I1 >= 0 And I1 <= 9 Or userSelectBC = 0

                Screen , , 0, 0

            End If

        End If

        ResolvePlay:
        If (IsOffensePC And (playCall = 12 Or playCall = 15) And ydLine >= 85) Then
            'Long Pass Inside Opp 15 --> Change to Medium Pass
            playCall = 11
        End If

        confusion = 0

        'If there are timeouts and we're in the red zone, 4% chance of confusion
        If toBeforeSnap = 0 And ydLine > 80 And d100% <= 4 And_
            playSegment <= 4 And timeouts(P1) > 0 Then

            pbpString$ = "THERE'S SOME CONFUSION AT THE LINE OF SCRIMMAGE"
            Call PBP

            pbpString$ = qbacks$(P1, qbNumber(P1)) + " HAS TO CALL TIME OUT TO AVOID DELAY OF GAME"
            Call PBP

            timeouts(P1) = timeouts(P1) - 1

            confusion = 1
            toBeforeSnap = 1

            Color 15 * (1 - BW), 1 + BW * 6

            'Print updated timeout counts
            For X = 0 To 1
                Locate X + 4, 41
                Print Using "#"; timeouts(X)
            Next X

            Color 0

        End If

    Loop While confusion = 1

    toBeforeSnap = 0

    Call StatusBoard
    Call SetChainMarker

    If playerMode = 1 And compTeam = D Then
        Call COMPCHEAT(defenseEra)
    End If

    'If d100% < 25 Then
    If d100% < 101 Then
        Call DownDescription
        Call BallPosition
    End If


    'Process results for a victory formation before
    'the pre-snap eval. (to avoid penalties and such.)
    If kneelCalled = 1 Then
        GoTo 3403
    End If

    ' *** PRE-SNAP EVALUATION ***

    'Store team poss., down #, and yds to first before a play starts
    'This lets us reference later when evaluating penalties and possession
    evalDown = currDown
    evalYdsToFirst! = ydsToFirst
    evalYdLine! = ydLine
    playYdLine! = 0
    prevPlayPenaltyAcc = 0
    snapYdsToFirst! = ydsToFirst
    snapP1 = P1
    snapD = 1 - snapP1

    If playCall <> 19 And playCall <> 20 Then

        Call PreSnapCheck
        If flagOnPlay = 1 And pendingFlag = 0 Then
            GoTo HANDLEPENALTY
        End If

    End If

    'At this point the ball carrier has been chosen
    'Now we have to resolve the play outcome and yardage
    Select Case playCall

        Case 1 To 8
            ' ****  RUNNING PLAYS  ****
            Call WINDEX
            Call CLEARPBP

            playType = 1
            Call QBLINE

            'If user picked the ball carrier, work out yardage / fumbles
            If userSelectBC = 1 Then

                userSelectBC = 0

            Else

                3401 '
                If playCall = 5 Then
                    'Option play - QB can be runner
                    checkForPass = 0
                Else
                    checkForPass = 1
                End If

                Do
                    'Get random runner based on contribution
                    Call GetValidRunner(P1, I1, checkForPass, rbStatus)

                    If rbStatus = 2 Then
                        If isReverse = 1 Then
                            checkForPass = 0
                        Else
                            checkForPass = 1
                        End If
                    End If

                Loop Until rbStatus <> 2

                ResolveRunner:
                Select Case rbStatus

                    Case 0
                        'Normal rusher selected
                        'Eligible for reverse play
                        If isReverse = 1 Then
                            'Skip regular running PBP and go to result
                            Call REVGAIN
                            GoTo 3416
                        End If

                    Case 1
                        'Starter QB chosen as rusher
                        'Pass play selected instead (chance to scramble)
                        GoTo ResolvePlay

                    Case 2
                        'No valid runner found
                        'We shouldn't reach here

                    Case 3
                        'Benched QB with receptions
                        'Valid runner, but not a reverse play
                        'This will get different PBP from Case 4,
                        'which is why it needs to be distinct

                    Case 4
                        'Active QB selected for reverse -
                        'Proceed with regular gain; reverse abandoned

                End Select

            End If

            ' ** Normal run play **
            3403 '
            'Adjust yardage based on DEF league ratings and weather
            rushBase = rbRushAvg(P1, I1) + leagRat_GAME(D, 0) + climate(4)

            RN0 = Int(Rnd(1) * 200) + 1

            'Fumble on snap - 0.5 % chance
            If RN0 = 97 And ydLine <= 98.899 And ydLine >= 1.101 Then

                pbpString$ = qbacks$(P1, qbNumber(P1)) + " FUMBLES THE SNAP!"
                Call PBP

                'impacts play by +/- 0.9 yds
                ydsGained = Int((Rnd(1) * 20) - 10) / 10

                '-- No fatigue yards for fumbled snap

                scoreX0 = 4
                playContext = 14
                I1 = qbNumber(P1)

                If IsTouchdown(ydLine + ydsGained) Then
                    'For stats, gain only counts to goal line
                    'Play resolution handles TD
                    ydsGained = 100 - ydLine
                End If

                'Play results - fumbled snap
                If endZone = 1 Then

                    'Skip straight to play results;
                    'don't tally any stats
                    Call TryForTwoResult(ydsForConv)
                    GoTo CheckPoss_2PtConv

                Else

                    ballFumbled = 1

                    Call COMPILER

                    ydLine = ydLine + ydsGained

                    ydsToFirst = ydsToFirst - ydsGained
                    currDown = currDown + 1

                    If currDown = 3 Then
                        thirdDownAtt(P1) = thirdDownAtt(P1) + 1
                    End If

                    GoTo 650

                End If

            End If

            If playCall = 8 Then

                'QB Sneak
                Call QBSNEAK

                playYdLine! = ydsGained + ydLine

                'Play results - QB sneak
                If endZone = 1 Then

                    'Skip straight to play results;
                    'don't tally any stats
                    Call TryForTwoResult(ydsForConv)
                    GoTo CheckPoss_2PtConv

                Else

                    If IsSafety(playYdLine!) Then
                        GoTo 3250
                    End If

                    If IsTouchdown(playYdLine!) Then
                        'For stats, gain only counts to goal line
                        'Play resolution handles TD
                        ydsGained = 100 - ydLine
                    End If

                End If

                'Resolve play - QB sneak
                GoTo 3309

            End If

            'Take Knee
            If playCall = 9 Then

                'Don't carry over any flags that may have been rolled
                pendingFlag = 0
                flagOnPlay = 0
                playResolved = 0
                playSegment = 0

                'The current play is a kneel
                kneelPlay = 1

                'The next play won't be a kneel
                kneelCalled = 0

                ydsGained = -1.0
                playYdLine! = ydsGained + ydLine

                pbpString$ = qbacks$(P1, qbNumber(P1)) + " TAKES THE SNAP AND "
                
                If currDown = 4 Then
                    pbpString$ = pbpString$ + "RUNS OUT THE CLOCK"
                Else
                    pbpString$ = pbpString$ + "KNEELS DOWN"
                End If

                startYds = 100 - ydLine
                endYds = 100 - playYdLine!

                'Impossible to fumble on a kneel
                fumbPlayType = -1

                GoTo 3546

            End If

            'Option play = 2-3% cance of fumble on pitch
            'Overall, option plays have fumbles 3-5% of the time
            'If not fumbled here, it will be checked later on the run
            RN0 = Int(Rnd(1) * 1000) + 1

            If playCall = 5 And (RN0 >= 50 And RN0 <= 75) Then

                pbpString$ = qbacks$(P1, qbNumber(P1)) + " MAKES A BAD PITCH ON THE OPTION!!"
                Call PBP

                'Loss of 6 - 12 yds
                ydsGained = Int((Rnd(1) * 7) + 6) * -1

                '-- No fatigue yards for bad pitch
                scoreX0 = 4
                playContext = 9
                I1 = qbNumber(P1)

                fumbRetYdLine! = ydsGained + ydLine

                If IsSafety(fumbRetYdLine!) Then

                    pbpString$ = "HE LOSES " + YardsGainedStr$(-ydsGained) + " YARDS"
                    Call PBP

                    ballFumbled = 0

                    'Safety!
                    GoTo 3250

                Else

                    'Play results - fumbled pitch
                    If endZone = 1 Then

                        'Skip straight to play results;
                        'don't tally any stats
                        Call TryForTwoResult(ydsForConv)
                        GoTo CheckPoss_2PtConv

                    Else

                        ballFumbled = 1

                        Call COMPILER

                        ydLine = fumbRetYdLine!

                        currDown = currDown + 1
                        ydsToFirst = ydsToFirst - ydsGained
                        If currDown = 3 Then
                            thirdDownAtt(P1) = thirdDownAtt(P1) + 1
                        End If

                        GoTo 650

                    End If

                End If

            End If

            Call HANDOFF(rbStatus)

            If dLine = 13 And ydLine >= 94.999 Then

                Call GOALLINE

            Else

                If runnerOverused%(I1) Then
                    rushBase = Int(rushBase * .4)
                End If

                ydsGained = GetRushYardage%

                'QB designed and option runs gain about 0.3 yd more.
                'About 1/2 of that closes when the keep chance adds carries.
                'A random +1 yard 30% of the time averages +0.3
                If ruleOptType = 0 And RunnerIsQB%(P1, I1) = 1 Then
                    If Rnd(1) < .3 Then
                        ydsGained = ydsGained + 1
                    End If
                End If


            End If 'Done checking / adjusting for position

            3416 '
            'Run play outcome
            playContext = 1
            scoreX0 = 1

            'Determine play yardage
            Call YARDAGE

            '-- FATIGUE NOT IMPLEMENTED
            'Fatigue yards - run play (increase)
            If endZone = 1 Then
                'ydsGained = ydsGained * fatigueLevel%
            End If

            'Call PBP based on special scenarios
            '"Stuffed", Long Play or Run for TD
            If ydsGained <= 0 Then
                Call STUFFED
            End If

            If ydsGained > 10 And Not IsTouchdown(ydLine + ydsGained) Then
                'Long yardage but not TD
                Call LongGainPBP
            End If

            If IsTouchdown(ydLine + ydsGained) Then
                'For stats, gain only counts to goal line
                'Play resolution handles TD
                ydsGained = 100 - ydLine
                Call RunForTD_PBP
            End If

            playYdLine! = ydLine + ydsGained

            startYds = 100 - ydLine
            endYds = startYds - ydsGained

            Call MOVEBALL

            pbpString$ = ""

            If IsTouchdown(playYdLine!) Then
                gainShown = ShownYards%(ydLine, 100 - ydLine)
                If gainShown < 1 Then gainShown = 1
            Else
                gainShown = ShownYards%(ydLine, ydsGained)
            End If

            If gainShown = 0 Then
                pbpString$ = "HE WON'T REALLY GAIN MUCH THERE"
            Else
                'Print / call PBP for actual yardage
                yardText$ = YardsGainedStr$(Abs(gainShown))

                If gainShown < 0 Then
                    pbpString$ = rbacks$(P1, I1) + " LOST " + yardText$
                Else
                    Call RUNPBP
                    pbpString$ = pbpString$ + " " + yardText$
                End If

                pbpString$ = pbpString$ + YardUnit$(yardText$)

            End If

            Call PBP

            'Play results - run play
            If isReverse = 1 Then
                isReverse = 0
            End If

            If endZone = 1 Then

                ballFumbled = 0

                'Skip straight to play results;
                'don't tally any stats
                Call TryForTwoResult(ydsForConv)
                GoTo CheckPoss_2PtConv

            Else

                playYdLine! = ydsGained + ydLine

                If IsSafety(playYdLine!) Then
                    ballFumbled = 0
                    'Safety!
                    GoTo 3250
                End If

                If IsTouchdown(playYdLine!) Then
                    playResultTD = 1
                    ballFumbled = 0
                End If

            End If

            'Resolve play - standard run
            GoTo 3309

        Case 9 To 18

            Call WINDEX
            Call CLEARPBP

            playType = 2
            Call QBLINE

            Call PASSBALL(playDir)

            Call Rolld100(sackRoll)
           
            sackChance = passCovAdj(3, playCall - 8, coverage) + leagRat_GAME(P1, 5) + leagRat_GAME(D, 6) + GetSackEraAdj%(ruleOptType, teamYears(P1))

            screenSackRoll = Int(Rnd(1) * 1000) + 1

            'SACKED
            'Sack chance (based on coverage) + sack ratings
            'Screen pass: flat 0.1% (NFL 2022-23: 0.13%); ratings don't matter
            If (playCall <> 13 And sackRoll < sackChance) Or (playCall = 13 And screenSackRoll = 1) Then

                ' *** SACKED ***
                'Treated as a run play for penalties
                playType = 1
                isSack = 1

                Select Case playCall
                
                    Case 12, 15
                        '4-12 yards
                        ydsGained = (Int(Rnd(1) * 9) + 4)

                    Case 9, 10, 13
                        '3-7 yards
                        ydsGained = (Int(Rnd(1) * 5) + 3)

                    Case 11, 14, 16, 17, 18
                        '4-9 yards
                        ydsGained = (Int(Rnd(1) * 6) + 4)

                End Select

                'Era adjustment: 
                'Older sacks lost more yards (pro only)
                ydsGained = ydsGained + GetSackYardsAdd%(ruleOptType, teamYears(P1))
                
                3541 '
                Call YARDAGE
                Call SACK

                scoreX0 = 4
                playType = 1

                'Play results - sack
                If endZone = 1 Then

                    'Skip straight to play results;
                    'don't tally any stats
                    Call TryForTwoResult(ydsForConv)
                    GoTo CheckPoss_2PtConv

                Else

                    If IsSafety(ydsGained + ydLine) Then
                        'Safety!
                        GoTo 3250
                    End If

                End If

                'Resolve play - sack
                fumbPlayType = 1
                GoTo 3309

            End If

            'FORCED TO SCRAMBLE / RUN
            Call Rolld100(scrambleRoll)

            'Determine chance of QB scramble / run
            If playCall <> 13 And scrambleRoll <= scrambleChance(GetQBRushPct%(qbacks$(P1, qbNumber(P1)))) Then

                'QB RUN
                qbRushAvg! = 0

                currBack = 0
                qbRowFound = 0
                Do
                    If rbacks$(P1, currBack) = qbacks$(P1, qbNumber(P1)) Then
                        'Def Rush Adj doesn't apply
                        qbRushAvg! = rbRushAvg(P1, currBack)
                        qbRowFound = 1
                    Else
                        currBack = currBack + 1
                    End If
                Loop Until qbRowFound = 1 Or currBack > 9

                If CInt(qbRushAvg!) = 0 And qbMobility(P1) < 2 Then

                    'QB is not a rusher, or mobility is low
                    'Essentially, we're treating these as the expected behavior.
                    '(Low mobility QB's will often have low or negative averages)
                    '(This will translate to larger negatives below)
                    If specialGain < 10 Then
                        'average gains are 5-7 yds
                        qbRushMin = 2
                        qbRushMax = 7
                    Else
                        'longer gain
                        qbRushMin = 3
                        qbRushMax = 16
                    End If

                Else

                    'QB is a rusher
                    scrambleIntvl = GetQBScrambleYdsBucket%(qbRushAvg!)

                    Select Case scrambleIntvl

                        Case 1
                            '1 - 2 yards
                            qbRushMin = 1
                            qbRushMax = 2
                        Case 2
                            '3 - 9 yards
                            qbRushMin = 3
                            qbRushMax = 7
                        Case 3
                            '11 - 17 yards
                            qbRushMin = 11
                            qbRushMax = 7
                        Case 4
                            '21 - 34 yards
                            qbRushMin = 21
                            qbRushMax = 14

                    End Select

                End If

                ydsGained = Int(Rnd(1) * qbRushMax) + qbRushMin

                '-- FATIGUE NOT IMPLEMENTED
                'Fatigue yards - QB scramble (increase)
                If endZone = 1 Then
                    'ydsGained = ydsGained * fatigueLevel%
                End If

                Call YARDAGE

                startYds = 100 - ydLine
                endYds = startYds - ydsGained

                RN0 = Int(Rnd(1) * 2) + 1

                If playCall = 17 Or playCall = 18 Then

                    If RN0 = 1 Then
                        pbpString$ = qbacks$(P1, I1) + " ROLLS OUT TO HIS RIGHT"
                    Else
                        pbpString$ = qbacks$(P1, I1) + " ROLLS OUT TO HIS LEFT"
                    End If
                    Call PBP

                    If playCall = 17 Then
                        pbpString$ = qbacks$(P1, I1) + " TUCKS IT IN AND TAKES OFF!"
                        Call PBP
                        If ydsGained > 0 Then
                            pbpString$ = "HE PICKS UP ABOUT"
                        Else
                            pbpString$ = "HE LOSES ABOUT"
                        End If
                    Else
                        pbpString$ = qbacks$(P1, I1) + " KEEPS THE BALL AND AND RUNS FOR"
                    End If

                Else

                    If RN0 = 1 Then
                        pbpString$ = qbacks$(P1, I1) + " IS CHASED FROM THE POCKET"
                    Else
                        pbpString$ = qbacks$(P1, I1) + " CAN'T FIND AN OPEN TARGET"
                    End If

                    Call PBP
                    pbpString$ = "HE SCRAMBLES FOR"

                End If

                3546 '
                'QB scramble / run / kneel
                playYdLine! = ydsGained + ydLine

                scoreX0 = 4
                playContext = 9
                playType = 1

                If IsTouchdown(playYdLine!) Then
                    displayGain = ShownYards%(ydLine, 100 - ydLine)
                Else
                    displayGain = ShownYards%(ydLine, ydsGained)
                End If

                If IsTouchdown(playYdLine!) And displayGain = 0 Then
                    pbpString$ = "HE BARELY GETS IN!"
                ElseIf displayGain > 0 Then
                    yardText$ = YardsGainedStr$(displayGain)
                    pbpString$ = pbpString$ + " " + yardText$ + YardUnit$(yardText$)
                ElseIf displayGain = 0 Then
                    pbpString$ = "HE JUST MAKES IT BACK TO SCRIMMAGE"
                Else
                    yardText$ = YardsGainedStr$(-displayGain)
                    If playCall <> 17 Then
                        pbpString$ = pbpString$ + " A LOSS OF " + yardText$ + YardUnit$(yardText$)
                    Else
                        pbpString$ = pbpString$ + " " + yardText$ + YardUnit$(yardText$)
                    End If
                End If

                Call PBP

                Call MOVEBALL

                If kneelPlay = 0 Then

                    'A pass that never got off: sack or scramble for statistics
                    If ruleOptType = 0 Then
                        'College: no sack without a loss of yardage
                        'A loss that rounds to 0 is a 0-yard scramble
                        If displayGain < 0 Then isSack = 1
                    Else
                        'Pro: tackled at or behind the line is a sack
                        If displayGain <= 0 Then isSack = 1
                    End If

                End If

                'Play results - QB sneak / scramble
                If endZone = 1 Then

                    'Skip straight to play results;
                    'don't tally any stats
                    Call TryForTwoResult(ydsForConv)
                    GoTo CheckPoss_2PtConv

                Else

                    If IsSafety(playYdLine!) Then
                        GoTo 3250
                    End If

                    If IsTouchdown(playYdLine!) Then
                        'For stats, gain only counts to goal line
                        'Play resolution handles TD
                        ydsGained = 100 - ydLine
                    End If

                End If

                If fumbPlayType > -1 Then
                    'Check for fumble - QB sneak / scramble
                    fumbPlayType = 2
                End If

                'Resolve play - QB sneak / scramble
                GoTo 3309

            Else

                'Pass play outcome
                Call Rolld100(passChance)

                'Compare value to expected interception %
                '               QB's Int % - Pass type adjustment + league DEF Int %
                intChance = qbPctInt(P1, I1) - passCovAdj(0, playCall - 8, coverage) + leagRat_GAME(D, 2)

                'Home Field Advantage: Interceptions
                '12% difference in takeaways
                'translates to ~0.2% chance per play
                'we will process this is as 1/5 chance of adjusting by 1
                If P1 = gameLoc Then
                    'Home: more INTs
                    If d100% <= 20 Then intChance = intChance - 1
                Else
                    'Away: fewer INTs
                    If d100% <= 20 Then intChance = intChance + 1
                End If

                If passChance > (100 - intChance) Then

                    'Intercepted!
                    fleaFlicker = 0
                    GoTo 3552

                Else

                    'Determine % chance of completion
                    Call AdjustCompPct

                    '-- FATIGUE NOT IMPLEMENTED
                    'Fatigue: 0-10% bonus
                    fatigueBonus = 0 'CInt((1.0 - fatigueLevel%) * 20

                    playCompPct! = expCompPct + passTypeCmpAdj + windCmpAdj + fatigueBonus
                    playCompPct! = playCompPct! * BallPosCmpFactor!

                    If passChance <= playCompPct! Then
                        'Pass completed - play outcome

                        'Determine yards based on player's average
                        If I3 > 9 Then
                            I4 = wrYdsPerC(P1, I3 - 10)
                            avgRecYds = I4
                        Else
                            I4 = rbYdsPerC(P1, I3)
                            avgRecYds = I4
                        End If

                        'Adjust yards for weather
                        If climate(4) = -1 Then
                            I4 = I4 - 0.5
                        End If
                        If climate(4) = -2 Then
                            I4 = I4 - 1
                        End If

                        'Receivers at 11+ Y/C use BlitzYardagePass's long-gain ranges too, wherever
                        'the pass type has one (row 2 values of 18+ are those settings)
                        If I4 < 11 Or passCovAdj(2, playCall - 8, coverage) >= 18 Then

                            'Determine impact of blitz
                            Call BlitzYardagePass

                        Else

                            I4 = I4 + passCovAdj(2, playCall - 8, coverage)

                            If ydsPerComp(D) / 100 > 0.5 Then
                                I4 = I4 - (1 - ydsPerComp(D) / 100) * 10
                            End If
                            If ydsPerComp(D) / 100 < 0.5 Then
                                I4 = I4 + ydsPerComp(D) / 100 * 10
                            End If

                            'Check if the play is overused
                            Call OffPlayOveruse

                            'Short Pass
                            If playCall = 9 Or playCall = 10 Or playCall = 13 Then
                                I4 = I4 * ((expCompPct + overuseAdj) / (expCompPct + overuseAdj + 18))
                            End If

                            'Long Pass
                            If playCall = 12 Or playCall = 15 Then
                                I4 = I4 * ((expCompPct + overuseAdj) / (expCompPct + overuseAdj - 18))
                            End If

                            '-- FATIGUE NOT IMPLEMENTED
                            bigGainBonus = 0 'CInt((1.0 - fatigueLevel) * 2)
                            bigGainThreshold = 25 - bigGainBonus

                            bigGainRoll = Int(Rnd(1) * 25) + 1

                            'Big gain check:
                            '   4% for short/medium, better odds for deep passes
                            If (playCall <> 12 And playCall <> 15 And bigGainRoll = bigGainThreshold) Or _
                                ((playCall = 12 Or playCall = 15) And ((bigGainRoll = bigGainThreshold And ruleOptType = 0) Or (ruleOptType > 0 And bigGainRoll >= bigGainThreshold - 1))) Then
                                'Longer gains - ~3% chance of TD when winning big already
                                If bigGainRoll = 25 And Int(Rnd(1) * 32) = 11 And score(P1, 0) > 13 And XD(D) > .6 Then
                                    ydsGained = 102
                                Else
                                    ydsGained = Int(Rnd(1) * I4 * 12) + 1 + (I4 * 6)
                                End If
                            Else

                                If bigGainRoll <= 19 Then
                                    'Standard gain: 76% chance
                                    ydsGained = Int(Rnd(1) * 13) + 1 + ((I4 * 2.3) - 7.2)
                                Else
                                    'Medium gain: 20% chance
                                    ydsGained = (Int(Rnd(1) * (5 + (I4 * 2))) + 1) + (3 * (I4 - 1))
                                End If
                            End If

                        End If

                        If (playCall <> 13) And endZone = 1 And ydsGained <= ydsForConv Then
                            'Some pass plays could yield < 2 yds
                            '(dep. on conditions and player averages)
                            'On a 2-pt conversion, only teams trying
                            'to run in a screen pass would throw
                            'short of the end zone; all other plays
                            'would be be aiming for the end zone
                            ydsGained = ydsForConv
                        End If

                        3586 '
                        'Pro = adjust yds by 1 every 3 plays
                        If ruleOptType > 0 And Int(Rnd(1) * 3) + 1 = 1 Then
                            ydsGained = ydsGained - 1
                        End If

                        '-- FATIGUE NOT IMPLEMENTED
                        'Fatigue yards - pass play (increase)
                        If endZone = 1 Then
                            'ydsGained = ydsGained * fatigueLevel%
                        End If

                        ydsAttempted = ydsGained

                        Call YARDAGE

                        playContext = 2
                        scoreX0 = 3

                        playYdLine! = ydLine + ydsGained

                        If IsTouchdown(playYdLine!) Then
                            'For stats, gain only counts to goal line
                            'Play resolution handles TD
                            ydsGained = 100 - ydLine
                        End If

                        'Play-by-Play for Completion %
                        Call PassCompletePBP(playDir)

                        If fleaFlicker = 1 Then
                            fleaFlicker = 0
                        End If

                        pbpString$ = ""

                        'Whole-yard gain as the spots show it
                        gainShown = ShownYards%(ydLine, ydsGained)

                        If IsTouchdown(playYdLine!) Then

                            If gainShown < 1 Then

                                'Scores from inside the 1
                                If d100% < 50 Then
                                    pbpString$ = "HE"
                                Else
                                    Call WHICHRECEIVER
                                End If

                                Call Rolld100(zeroPBP)

                                Select Case zeroPBP

                                    Case 1 To 25
                                        pbpString$ = pbpString$ + " WAS WIDE OPEN!"

                                    Case 26 To 50
                                        pbpString$ = pbpString$ + " WALKS THAT ONE IN"

                                    Case 51 To 75
                                        pbpString$ = pbpString$ + " HAD AN EASY CATCH"

                                    Case 76 To 100
                                        pbpString$ = pbpString$ + " HAS JUST ENOUGH FOR THE SCORE!"

                                End Select

                                Call PBP

                            Else

                                Call PassYardagePBP(YardsGainedStr$(gainShown))

                            End If

                        Else

                            If gainShown = 0 Then

                                Call Rolld100(zeroPBP)

                                If zeroPBP > 80 Then

                                    'Short catch that ends at the line
                                    pbpString$ = "THAT CATCH BY "
                                    Call WHICHRECEIVER

                                    If ydsGained > 0 Then
                                        pbpString$ = pbpString$ + " BARELY GETS HIM OVER THE LINE"
                                    Else
                                        pbpString$ = pbpString$ + " JUST GETS HIM BACK TO SCRIMMAGE"
                                    End If

                                Else

                                    If d100% < 50 Then
                                        pbpString$ = "HE"
                                    Else
                                        Call WHICHRECEIVER
                                    End If

                                    Select Case zeroPBP

                                        Case 1 To 20
                                            pbpString$ = pbpString$ + " WON'T GET PAST THE LINE OF SCRIMMAGE"

                                        Case 21 To 40
                                            pbpString$ = pbpString$ + " DOESN'T GAIN MUCH"

                                        Case 41 To 60
                                            pbpString$ = pbpString$ + " COULDN'T ADVANCE THE BALL"

                                        Case 61 To 80
                                            pbpString$ = pbpString$ + " DOESN'T GET VERY FAR"

                                    End Select

                                End If

                                Call PBP

                            Else

                                If gainShown < 0 Then
                                    'Loss on the play
                                    Call ReceiverLossPBP(YardsGainedStr$(-gainShown))
                                Else
                                    'Gain on the play
                                    Call PassYardagePBP(YardsGainedStr$(gainShown))
                                End If

                            End If

                        End If

                        'Longest catch?
                        If ydsGained > gameLongRec(P1, I3) Then
                            If IsTouchdown(playYdLine!) Then
                                gameLongRecTD$(P1, I3) = "t"
                            Else
                                gameLongRecTD$(P1, I3) = ""
                            End If
                            gameLongRec(P1, I3) = ydsGained
                        End If

                        'Longest pass?
                        If ydsGained > gameLongPassYds(P1, qbNumber(P1)) Then
                            If IsTouchdown(playYdLine!) Then
                                gameLongPassTD$(P1, qbNumber(P1)) = "t"
                            Else
                                gameLongPassTD$(P1, qbNumber(P1)) = ""
                            End If
                            gameLongPassYds(P1, qbNumber(P1)) = ydsGained
                        End If

                        'Play results - pass
                        If endZone = 1 Then

                            ballFumbled = 0

                            'Skip straight to play results;
                            'don't tally any stats
                            Call TryForTwoResult(ydsForConv)
                            GoTo CheckPoss_2PtConv

                        Else

                            playYdLine! = ydsGained + ydLine

                            If IsSafety(playYdLine!) Then
                                ballFumbled = 0
                                'Safety!
                                GoTo 3250
                            End If

                            If IsTouchdown(playYdLine!) Then
                                ballFumbled = 0
                            End If

                        End If

                        If playCall = 16 And Not IsTouchdown(playYdLine!) Then

                            obChance = Int(Rnd(1) * 10) + 1

                            If obChance <= 7 Then

                                playSegment = 5

                                RN0 = Int(Rnd(1) * 5) + 1
                                Select Case RN0
                                    Case 1: pbpString$ = "AND HE GETS OUT-OF-BOUNDS"
                                    Case 2: pbpString$ = "AND HE'S KNOCKED OUT-OF-BOUNDS"
                                    Case 3: pbpString$ = "AND HE STEPS OUT-OF-BOUNDS"
                                    Case 4: pbpString$ = "AND HE'S PUSHED OUT-OF-BOUNDS"
                                    Case 5: pbpString$ = "AND HE'S SHOVED OUT-OF-BOUNDS"
                                End Select

                                Call PBP
                                ballFumbled = 0

                            End If

                        End If

                        'Resolve play - complete pass
                        GoTo 3309

                    Else

                        'Incomplete pass
                        ydsGained = 0
                        GoTo 3535

                    End If 'Done checking for pass complete

                End If

            End If 'Done checking if rollout

        Case 19

            Call Rolld100(prChance)

            For J = 2 To 0 Step -1
                If prChance <= prNumRet(D, J) Then
                    puntRetIdx = J
                End If
            Next J

            Call WINDEX
            Call CLEARPBP

            If d100% <= 50 Then
                pbpString$ = gameTeams$(P1) + " WILL PUNT"
            Else
                pbpString$ = "THE " + gameMascots$(P1) + " SEND OUT THE PUNT TEAM"
            End If
            Call PBP

            pbpString$ = pret$(D, puntRetIdx) + " (" + LTrim$(Str$(RoundHalfUp%(prYdsPerRet(D, puntRetIdx) * 3))) + " AVG) IS DEEP TO RECEIVE"
            Call PBP

            If IsOffensePC Then

                'Punt away from return man if:
                'Wind is not AGAINST us AND
                '  Average >= 10   --OR--
                '  Team is close to midfield
                If climate(0) <> D And ((prYdsPerRet(D, puntRetIdx) * 3) >= 12 Or ydLine >= 50) Then
                    puntChoice = 1
                Else
                    puntChoice = 0
                End If

            Else

                Call FRAMEOPTION(9, P1)
                Print "PUNTING OPTIONS "; gameTeams$(P1)
                Locate 11, 14
                Locate , 14: Print "0 - PUNT NORMAL"
                Locate , 14: Print "1 - PUNT AWAY FROM THE RETURN MAN"
                Locate , 14: Print "2 - FAKE PUNT (RUN)"
                Locate , 14: Print "3 - FAKE PUNT (PASS)"
                Locate , 14: Print "4 - TAKE INTENTIONAL SAFETY (INSIDE OWN 20)"
                Locate , 14: Print "5 - QUICK KICK (1ST-3RD DOWN)"

                Do
                    I$ = GetKeyPress$

                    If I$ = Chr$(27) Then
                        Screen , , 0, 0
                        GoTo 3118
                    Else
                        puntChoice = Val(I$)
                    End If

                Loop Until puntChoice >= 0 And puntChoice <= 5 And _
                    Not (puntChoice = 4 And ydLine > 20) And _
                    Not (puntChoice = 5 And currDown = 4)

                Screen , , 0, 0

                If puntChoice = 5 Then

                    If d100% <= 50 Then
                        pbpString$ = gameTeams$(P1) + " IS QUICK KICKING!!"
                    Else
                        pbpString$ = gameMascots$(P1) + " ARE QUICK KICKING!!"
                    End If

                    Call PBP

                    Call Rolld100(kickChance)

                    scoreX0 = 0

                    ydsGained = PuntDistance%(puntChoice)

                    If (coverage > 6 And kickChance >= 60 And kickChance <= 72) Or (coverage <= 6 And kickChance >= 50 And kickChance <= 56) Then
                        'Blocked punt
                        GoTo 3840
                    End If

                    pbpString$ = "THE KICK IS UP AND ON ITS WAY"
                    Call PBP

                    ydsGained = ydsGained + 2

                    Call YARDAGE

                    pbpString$ = "KICK BY " + gameTeams$(P1) + " TRAVELS" + Str$(RoundHalfUp%(ydsGained)) + " YARDS"
                    Call PBP

                    catchYL! = ydsGained + ydLine

                    'Punt Att
                    gameStatsTeam(P1, 7) = gameStatsTeam(P1, 7) + 1

                    isFCPuntInt = 0

                    If IsTouchdown(catchYL!) Then

                        'Punt travels to end zone

                        'Track punt yards
                        gameStatsTeam(P1, 8) = gameStatsTeam(P1, 8) + (100 - ydLine)

                        'Track touchback for punter
                        gameStatsTeam(P1, 27) = gameStatsTeam(P1, 27) + 1

                        If 100 - ydLine > gameStatsTeam(P1, 26) Then
                            'Longest punt?
                            gameStatsTeam(P1, 26) = 100 - ydLine
                        End If

                        'Hangtime of 4 - 5 seconds
                        '-- Average is 4.2-4.4 seconds
                        '-- Range is 3.7 - 4.7 seconds
                        Call AddPossessionTime(P1, 4, 5)
                        Call CHANGEPOSS
                        Call Touchback(tbLine, 0)

                    Else

                        'Track punt yards (quick kick)
                        gameStatsTeam(P1, 8) = gameStatsTeam(P1, 8) + ydsGained

                        If catchYL! > (80 - YDS_TOLERANCE!) Then
                            'Kicks inside the 20
                            gameStatsTeam(P1, 29) = gameStatsTeam(P1, 29) + 1
                        End If

                        If ydsGained > gameStatsTeam(P1, 26) Then
                            'Longest punt?
                            gameStatsTeam(P1, 26) = ydsGained
                        End If

                        penOnPlay = 0
                        Call PuntNotReturned(fairCatchZone, puntChoice, penOnPlay)

                        If penOnPlay = 1 And fairCatchZone = 1 Then

                            totalSTPenalties = totalSTPenalties + 1

                            'Fair Catch Interference
                            pbpString$ = "*** PENALTY - " + gameTeams$(D) + " - FAIR CATCH INTERFERENCE"
                            penaltyYds! = 15
                            isFCPuntInt = 1

                            Call AppendPenaltyYards(0)
                            GoTo HANDLEPENALTY

                        Else

                            Call CheckGameClock
                            If gameClock! = 0 Then GoTo 3360

                            Call DELAY

                        End If

                    End If

                    GoTo CheckPoss_OT

                End If

            End If

            scoreX0 = 0

            'Punt yardage - normal punt
            ydsGained = PuntDistance%(puntChoice)

            Call YARDAGE

            If IsDefensePC Then

                'Computer will not call Punt Safe
                If d100% <= 10 Then
                    puntDefChoice = 1
                Else
                    puntDefChoice = 0
                End If

            Else

                Call FRAMEOPTION(9, D)
                Print "THE PUNTING TEAM FOR "; gameTeams$(P1); " IS ON THE FIELD"
                Locate 11, 14
                Locate , 14: Print "0 - SET UP PUNT RETURN"
                Locate , 14: Print "1 - GO FOR THE BLOCK"
                Locate , 14: Print "2 - CALL PUNT-SAFE"
                Print
                Locate , 14: Print "SELECT OPTION "; gameTeams$(D)

                Do
                    I$ = GetKeyPress$
                    puntDefChoice = Val(I$)
                Loop Until puntDefChoice >= 0 And puntDefChoice <= 2

                Screen , , 0, 0

            End If

            'PUNTSNAP
            Select Case puntChoice

                Case 2, 3

                    ' *** FAKE PUNT - RUN/PASS ***
                    If puntDefChoice = 2 And IsOffenseHuman Then

                        'Defense is set for a fake
                        'Give the offense a chance to change its mind
                        pbpString$ = gameTeams$(D) + " IS IN PUNT SAFE SET...FAKE PUNT? (Y/N)"
                        Call PBP

                        Do
                            I$ = GetKeyPress$
                        Loop Until UCase$(I$) = "Y" Or UCase$(I$) = "N"

                    End If

                    Call PreSnapCheck
                    If flagOnPlay = 1 And pendingFlag = 0 Then
                        GoTo HANDLEPENALTY
                    End If

                    If UCase$(I$) = "Y" Or puntDefChoice <> 2 Then

                        passIncomplete = 0

                        If puntChoice = 3 Then

                            ' *** FAKE W/PASS ***
                            playType = 2
                            ydsGained = 0

                            pbpString$ = "IT'S A FAKE!!! " + punter$(P1, 0) + " IS LOOKING TO PASS"
                            Call PBP

                            'Completion chance by defense and distance
                            '(NFL 2018-23 fake punt passes: 79% complete at 1-5 to go, 67% at 6-15)
                            Select Case puntDefChoice

                                Case 0
                                    'Set up return
                                    If ydsToFirst < 6 Then
                                        fakePassRate = 53
                                    ElseIf ydsToFirst <= 15 Then
                                        fakePassRate = 45
                                    Else
                                        fakePassRate = 20
                                    End If

                                Case 1
                                    'Go for the block
                                    If ydsToFirst < 6 Then
                                        fakePassRate = 28
                                    ElseIf ydsToFirst <= 15 Then
                                        fakePassRate = 24
                                    Else
                                        fakePassRate = 11
                                    End If

                                Case Else
                                    'Punt safe
                                    If ydsToFirst < 6 Then
                                        fakePassRate = 11
                                    ElseIf ydsToFirst <= 15 Then
                                        fakePassRate = 9
                                    Else
                                        fakePassRate = 4
                                    End If

                            End Select

                            Call Rolld100(RN0)

                            Select Case puntDefChoice

                                Case 0
                                    'Set up return
                                    Select Case RN0
                                        Case 1 To fakePassRate
                                            ydsGained = Int(Rnd(1) * 27)
                                        Case fakePassRate + 1 To 90
                                            pbpString$ = "THE PASS FALLS INCOMPLETE"
                                            Call PBP
                                            playSegment = 4
                                            passIncomplete = 1
                                        Case 91 To 100
                                            pbpString$ = "THE PASS IS INTERCEPTED!"
                                            Call PBP
                                            GoTo 3876
                                    End Select

                                Case 1
                                    'Go for the block
                                    Select Case RN0
                                        Case 1 To fakePassRate
                                            ydsGained = Int(Rnd(1) * 20)
                                        Case fakePassRate + 1 To 80
                                            pbpString$ = "THE PASS FALLS INCOMPLETE"
                                            Call PBP
                                            playSegment = 4
                                            passIncomplete = 1
                                        Case 81 To 90
                                            pbpString$ = "THE PASS IS INTERCEPTED!"
                                            Call PBP
                                            GoTo 3876
                                        Case 91 To 100
                                            ydsGained = 100 - ydLine
                                    End Select

                                Case Else
                                    'Punt safe
                                    Select Case RN0
                                        Case 1 To fakePassRate
                                            ydsGained = Int(Rnd(1) * 7) + 6
                                        Case fakePassRate + 1 To 80
                                            pbpString$ = "THE PASS FALLS INCOMPLETE"
                                            Call PBP
                                            playSegment = 4
                                            passIncomplete = 1
                                        Case 81 To 100
                                            pbpString$ = "THE PASS IS INTERCEPTED!"
                                            Call PBP
                                            GoTo 3876
                                    End Select

                            End Select

                            If passIncomplete = 0 Then

                                pbpString$ = "PASS IS COMPLETE FOR "

                                'Whole-yard gain as the spots show it
                                If IsTouchdown(ydLine + ydsGained) Then
                                    '(a score from inside the 1 counts as 1 yard)
                                    gainShown = ShownYards%(ydLine, 100 - ydLine)
                                    If gainShown < 1 Then gainShown = 1
                                Else
                                    gainShown = ShownYards%(ydLine, ydsGained)
                                End If

                                Select Case gainShown
                                    Case Is > 0
                                        yardText$ = YardsGainedStr$(gainShown)
                                        pbpString$ = pbpString$ + yardText$ + YardUnit$(yardText$)
                                    Case 0
                                        pbpString$ = pbpString$ + "NO GAIN"
                                    Case Else
                                        yardText$ = YardsGainedStr$(-gainShown)
                                        pbpString$ = pbpString$ + "A LOSS OF " + yardText$ + YardUnit$(yardText$)
                                End Select

                                Call PBP

                            End If

                        Else

                            ' *** FAKE W/RUN ***
                            playType = 1
                            Call PuntFakeRunPlay(puntDefChoice)

                        End If

                        playYdLine! = ydsGained + ydLine

                        'Play results - fake punt (an incomplete pass goes straight to resolution)
                        If passIncomplete = 0 Then

                            If IsSafety(playYdLine!) Then
                                GoTo 3250
                            End If

                            If IsTouchdown(playYdLine!) Then
                                'For stats, gain only counts to goal line
                                'Play resolution handles TD
                                ydsGained = 100 - ydLine
                            End If

                            fumbPlayType = 2

                        End If

                        'Resolve play - fake punt
                        GoTo 3309

                    End If 'Done processing fake punt

                Case 4
                    Call TAKESAFETY
                    'Offensive Safety
                    GoTo 3251

            End Select

            PSNAP:
            '-----------------------------
            ' ** Normal punt successful **
            '-----------------------------
            Call PreSnapCheck
            If flagOnPlay = 1 And pendingFlag = 0 Then
                GoTo HANDLEPENALTY
            End If

            If pendingFlag = 1 Then
                Call PuntStatsSave
                flagOnPlay = 0
            End If

            pbpString$ = punter$(P1, 0) + " WAITS FOR THE SNAP"

            RN5 = Int(Rnd(1) * 200) + 1

            If RN5 >= 12 And RN5 <= 14 Then

                '1.5% chance of bad snap - punt
                pbpString$ = "THERE'S A BAD SNAP FROM CENTER!!"
                Call PBP

                If ruleOptType = 0 Then
                    '10-25 yd loss
                    ydsGained = (Int(Rnd(1) * 16) + 10) * -1
                Else
                    '5-15 yd loss
                    ydsGained = (Int(Rnd(1) * 11) + 5) * -1
                End If

                Call AddPossessionTime(P1, 4, 7)

                'Team Fumble
                gameStatsTeam(P1, 9) = gameStatsTeam(P1, 9) + 1
                'Team Fumbles lost
                gameStatsTeam(P1, 10) = gameStatsTeam(P1, 10) + 1

                playYdLine! = ydsGained + ydLine

                If playYdLine! < (-10 + YDS_TOLERANCE!) Then

                    'Offensive Safety
                    score(D, quarter) = score(D, quarter) + 2
                    score(D, 0) = score(D, 0) + 2
                    GoTo 3251

                End If

                If playYdLine! <= YDS_TOLERANCE! And playYdLine! >= (-10 + YDS_TOLERANCE!) Then

                    pbpString$ = "IT'S BLOCKED IN THE END ZONE!"
                    Call PBP

                    If d100% <= 50 Then

                        'Offensive Safety
                        score(D, quarter) = score(D, quarter) + 2
                        score(D, 0) = score(D, 0) + 2
                        pbpString$ = "THE OFFENSE RESCUES IT!"
                        Call PBP
                        GoTo 3251

                    Else

                        playContext = 10
                        pbpString$ = "THE DEFENSE SCOOPS IT UP!"
                        Call PBP

                        Call CHANGEPOSS

                        'Touchdown!
                        GoTo 3200

                    End If

                End If

                'Update possession for DEF (blocked punt)
                If isOT = 1 And overtimeOpt >= 6 Then
                    nbrPossOT(D) = 1
                End If

                Call CHANGEPOSS

                currDown = 1
                ydsToFirst = 10

                ydLine = 100 - playYdLine!

                If ydLine >= (90 - YDS_TOLERANCE!) Then
                    ydsToFirst = 100 - ydLine
                End If

                If d100% <= 50 Then
                    pbpString$ = gameMascots$(P1) + " FALL ON IT"
                    Call PBP
                    pbpString$ = gameTeams$(P1) + " TAKES OVER ON THE"
                Else
                    pbpString$ = gameTeams$(P1) + " SCOOPS IT UP"
                    Call PBP
                    pbpString$ = gameMascots$(P1) + " TAKE OVER ON THE"
                End If

                pbpString$ = pbpString$ + YardLineStr$(ydLine) + " YARD LINE"
                Call PBP

                playSegment = 5

                GoSub 3900

            Else

                'Snap gets off fine
                Call Rolld100(RN6)

                If puntDefChoice = 1 Then

                    'Check for block
                    pbpString$ = "THERE'S A HEAVY RUSH!!!"
                    Call PBP

                    Select Case RN6

                        Case 1 To 8
                            'Blocked punt
                            GoTo 3840

                        Case 9 To 11
                            Call PenaltyOnPuntKick(autoFirst)
                            GoTo HANDLEPENALTY

                    End Select

                End If

                pbpString$ = punter$(P1, 0) + " TAKES THE SNAP"

                If puntChoice = 1 Then
                    'Punt away from the return man
                    If d100% <= 10 Then
                        ydsGained = ydsGained - (Int(Rnd(1) * 11) + 25)
                        pbpString$ = "HE SHANKS IT!"
                    Else
                        ydsGained = ydsGained - (Int(Rnd(1) * 9) + 4)
                        pbpString$ = "HE KICKS IT TOWARDS THE CORNER"
                    End If

                End If

                If ydsGained < 40 Then
                    pbpString$ = "HE GETS THE PUNT AWAY"
                    Call PBP
                Else
                    Call PUNTPBP
                End If

                pbpString$ = "PUNT BY " + punter$(P1, 0) + " TRAVELS" + Str$(RoundHalfUp%(ydsGained)) + " YARDS"
                Call PBP

                ' ** Regular Punt attempt + return **
                puntPenaltyChance = Int(Rnd(1) * 1000) + 1

                '1.3% chance
                If puntPenaltyChance <= 13 Then

                    flagOnPlay = 1
                    Call PenaltyOnPuntKick(autoFirst)
                    GoTo HANDLEPENALTY

                Else

                    prPenalty = 0

                    'Increase punt attempt
                    gameStatsTeam(P1, 7) = gameStatsTeam(P1, 7) + 1

                    isFCPuntInt = 0

                    If IsTouchdown(ydsGained + ydLine) Then

                        'Track punt yards
                        gameStatsTeam(P1, 8) = gameStatsTeam(P1, 8) + (100 - ydLine)

                        'Track touchback
                        gameStatsTeam(P1, 27) = gameStatsTeam(P1, 27) + 1

                        'Hangtime of 4 - 5 seconds
                        '-- Average is 4.2-4.4 seconds
                        '-- Range is 3.7 - 4.7 seconds
                        Call AddPossessionTime(P1, 4, 5)
                        Call CHANGEPOSS
                        Call Touchback(tbLine, 0)

                    Else

                        'Track punt yards
                        gameStatsTeam(P1, 8) = gameStatsTeam(P1, 8) + ydsGained

                        resultLine! = ydsGained + ydLine

                        If resultLine! > (80 - YDS_TOLERANCE!) Then
                            'Kicks inside the 20
                            gameStatsTeam(P1, 29) = gameStatsTeam(P1, 29) + 1
                        End If

                        If ydsGained > gameStatsTeam(P1, 26) Then
                            'Longest punt?
                            gameStatsTeam(P1, 26) = ydsGained
                        End If

                        'Update possession for DEF (receiving team) - punt
                        If isOT = 1 And overtimeOpt >= 6 Then
                            nbrPossOT(D) = 1
                        End If

                        'See if punt can be returned
                        ' ** DO NOT RETURN:
                        ' - 80% of punts away from the return man (original game)
                        ' - Punt Safe formation
                        ' - Otherwise the real chance by landing spot and era (PuntNoReturnPct%)
                        If (puntChoice = 1 And d100% <= 80) Or _
                            puntDefChoice = 2 Or _
                            d100% <= PuntNoReturnPct%(100 - resultLine!) Then

                            penOnPlay = 0
                            Call PuntNotReturned(fairCatchZone, puntChoice, penOnPlay)

                            If penOnPlay = 1 And fairCatchZone = 1 Then

                                totalSTPenalties = totalSTPenalties + 1

                                'Fair Catch Interference
                                pbpString$ = "*** PENALTY - " + gameTeams$(D) + " - FAIR CATCH INTERFERENCE"
                                penaltyYds! = 15
                                isFCPuntInt = 1
                                Call AppendPenaltyYards(0)
                                GoTo HANDLEPENALTY

                            Else

                                Call CheckGameClock
                                If gameClock! = 0 Then GoTo 3360

                                Call DELAY

                            End If

                        Else

                            'Normal PR yardage
                            kickingTeam = P1
                            receivingTeam = D
                            playContext = 4

                            Call PuntReturnYards(resultLine!)

                            'Track Punt Return
                            gameStatsPlayer(P1, puntRetIdx + 3, 14) = gameStatsPlayer(P1, puntRetIdx + 3, 14) + 1

                            'Return yard line
                            ydLine = resultLine! + ydsGained

                            If IsTouchdown(ydLine) Then
                                'Return yardage (touchdown)
                                ydsGained = 100 - resultLine!
                                ydLine = 100
                            End If

                            kickPrevLongYds = gameLongPRYds(P1, puntRetIdx)

                            'Check for longest return
                            If ydsGained > kickPrevLongYds Then
                                gameLongPRTD$(P1, puntRetIdx) = ""
                                gameLongPRYds(P1, puntRetIdx) = ydsGained
                                If IsTouchdown(ydLine) Then
                                    gameLongPRTD$(P1, puntRetIdx) = "t"
                                End If
                            End If

                            'Track Return Yards
                            gameStatsPlayer(P1, puntRetIdx + 3, 15) = gameStatsPlayer(P1, puntRetIdx + 3, 15) + ydsGained

                            I1 = puntRetIdx

                            If IsSafety(ydLine) Then
                                'Safety!
                                GoTo 3250
                            End If

                            currDown = 1
                            ydsToFirst = 10

                            If ydLine >= (90 - YDS_TOLERANCE!) Then
                                ydsToFirst = 100 - ydLine
                            End If

                            prPenaltyChance = Int(Rnd(1) * 1000) + 1

                            If prPenaltyChance >= PR_PENALTY_THRESHOLD - teamRat_GAME(P1, 0) Then
                                flagOnPlay = 1
                            End If

                            If fumbPlayType > -1 Then

                                'Check for fumble - punt return
                                fumbPlayType = 4
                                Call CheckFumble(fumbPlayType, ballFumbled)

                                If ballFumbled = 1 Then

                                    'If fumbled, build the penalty here, as we won't return to the
                                    'normal penalty block below
                                    If flagOnPlay = 1 Then
                                        'Build the penalty now, while the state is still the return's
                                        catchYL! = resultLine!
                                        foulLine = kickReturnFoulSpot%(catchYL!, ydsGained)
                                        Call PenaltyOnPuntReturn(catchYL!, foulLine, autoFirst)
                                        Call KickStateSave(2)
                                    End If

                                    Call FumblePBP
                                    GoTo 650
                                End If

                            End If

                            'Hangtime of 4 - 5 seconds
                            '-- Average is 4.2-4.4 seconds
                            '-- Range is 3.7 - 4.7 seconds
                            Call AddPossessionTime(P1, 4, 5)

                            If ydsGained <= 10 Then
                                'Shorter returns are 4-8 seconds
                                Call AddPossessionTime(P1, 4, 8)
                            Else
                                'Longer returns are 10-12 seconds
                                Call AddPossessionTime(P1, 10, 12)
                            End If

                            Call DELAY

                            If IsTouchdown(ydLine) Then

                                gameStatsPlayer(P1, puntRetIdx + 3, 16) = gameStatsPlayer(P1, puntRetIdx + 3, 16) + 1

                                pbpStr = Int(Rnd(1) * 4) + 1

                                Select Case pbpStr

                                    Case 1
                                        pbpString$ = pret$(P1, puntRetIdx) + " MAKES A MAN MISS - THIS COULD BE HUGE!"

                                    Case 2
                                        pbpString$ = "HE'S PICKING UP SPEED AND LEAVING COVERAGE BEHIND!"

                                    Case 3
                                        pbpString$ = kickRet$(P1, I1) + " HAS SOME DAYLIGHT AHEAD OF HIM!"

                                    Case 4
                                        pbpString$ = "HE SEEMS TO BE SLIPPING PAST THE COVERAGE WITH EASE!"

                                End Select

                                Call PBP

                                If flagOnPlay = 1 Then
                                    scorePenaltyType = 4
                                End If

                                If pendingFlag = 1 Then
                                    Call SetKickFoul(flagOnPlay)
                                    GoTo HANDLEPENALTY
                                End If

                                GoTo 3200

                            End If

                            If flagOnPlay = 1 Then
                                catchYL! = resultLine!
                                foulLine = kickReturnFoulSpot%(catchYL!, ydsGained)
                                prPenalty = 1
                                Call PenaltyOnPuntReturn(catchYL!, foulLine, autoFirst)
                                GoTo HANDLEPENALTY
                            End If

                            Call CheckGameClock
                            If gameClock! = 0 Then GoTo 3360

                        End If 'Done checking for return

                    End If 'Done determining outcome

                End If 'Done checking penalty

            End If

            'A pre-snap free-play foul is decided once the punt is over
            If pendingFlag = 1 Then
                kickPending = 1
                pbpString$ = pendingPenString$
                'Adjust penalty yards to account for swapped possession
                penaltyYds! = -pendingPenYds!
                GoTo HANDLEPENALTY
            End If

            If pendingFlag = 1 Then
                Call SetKickFoul(flagOnPlay)
                GoTo HANDLEPENALTY
            End If

            GoTo CheckPoss_OT

        Case 20

            Call Rolld100(fgChance)

            For J = 1 To 0 Step -1
                If fgChance <= kickerFGContrib(P1, J) Then
                    I1 = J
                End If
            Next J

            activeKicker(P1) = I1

            'FG range is considered up to 65 yards
            '-- 48 yard line = 55 | 65 yard attempt
            If ydLine < 48 + goalPostAdj Then

                pbpString$ = "NOT IN FIELD GOAL RANGE"
                Call PBP
                GoTo 700

            Else

                ' *** FIELD GOAL DECISION ***
                If IsOffensePC Then

                    fgTypeChoice = 0

                Else

                    Call FRAMEOPTION(6, P1)
                    Print "FIELD GOAL OPTIONS "; gameTeams$(P1)
                    Locate 11, 14
                    Locate , 14: Print "0 - ATTEMPT FIELD GOAL"
                    Locate , 14: Print "1 - FAKE FIELD GOAL (RUN)"
                    Locate , 14: Print "2 - FAKE FIELD GOAL (PASS)"

                    Do
                        I$ = GetKeyPress$
                        fgTypeChoice = Val(I$)
                    Loop Until fgTypeChoice >= 0 And fgTypeChoice <= 2 Or I$ = Chr$(27)

                    Screen , , 0, 0

                End If

                If I$ = Chr$(27) Then
                    'Validated
                    Screen , , 0, 0
                    GoTo 3118
                End If

                Call Rolld100(RN0)

                If IsDefensePC Then

                    Call DecideFGBlock(fgDefChoice)

                Else

                    Call FRAMEOPTION(9, D)

                    Print "THE FIELD GOAL UNIT FOR "; gameTeams$(P1); " IS ON THE FIELD"
                    Locate 12, 14
                    Locate , 14: Print "1 - GO FOR THE BLOCK"
                    Locate , 14: Print "2 - CALL FIELD GOAL-SAFE"
                    Print
                    Locate , 14: Print "SELECT OPTION "; gameTeams$(D)

                    Do
                        I$ = GetKeyPress$
                        fgDefChoice = Val(I$)
                    Loop Until fgDefChoice = 1 Or fgDefChoice = 2

                End If

                Screen , , 0, 0

                Call WINDEX
                Call CLEARPBP

                'Fake Field Goal Was Chosen
                If fgTypeChoice > 0 Then

                    'Pass completion chance by distance
                    '(the run sets its own in FGFakeRunPlay)
                    Select Case ydsToFirst

                        Case Is < 6
                            'Short Yardage
                            passFakeSuccess(1) = 55
                            passFakeSuccess(2) = 30

                        Case Is <= 15
                            'Medium Yardage
                            passFakeSuccess(1) = 40
                            passFakeSuccess(2) = 20

                        Case Else
                            'Long Yardage
                            passFakeSuccess(1) = 15
                            passFakeSuccess(2) = 5

                    End Select

                    ' *** FAKE FIELD GOAL ***
                    If fgDefChoice = 2 And IsOffenseHuman Then

                        'Defense is set for a fake
                        'Give the offense a chance to change its mind
                        pbpString$ = gameTeams$(D) + " IS IN FIELD GOAL SAFE SET...FAKE FIELD GOAL? (Y/N)"
                        Call PBP

                        Do
                            I$ = GetKeyPress$
                        Loop Until UCase$(I$) = "Y" Or UCase$(I$) = "N"

                        If UCase$(I$) = "N" Then GoTo 3602

                    End If

                    Call PreSnapCheck
                    If flagOnPlay = 1 And pendingFlag = 0 Then
                        GoTo HANDLEPENALTY
                    End If

                    passIncomplete = 0

                    If fgTypeChoice = 1 Then

                        ' *** FAKE W/RUN ***
                        playType = 1
                        Call FGFakeRunPlay(fgDefChoice)

                    Else

                        ' *** FAKE W/PASS ***
                        playType = 2
                        ydsGained = 0

                        pbpString$ = "IT'S A FAKE!!! THE HOLDER IS LOOKING TO PASS"
                        Call PBP

                        Call Rolld100(RN0)

                        Select Case fgDefChoice

                            Case 1
                                'FG Block
                                Select Case RN0

                                    Case 1 To passFakeSuccess(1)
                                        ydsGained = Int(Rnd(1) * 20)

                                    Case passFakeSuccess(1) + 1 To 85
                                        pbpString$ = "THE PASS FALLS INCOMPLETE"
                                        Call PBP
                                        playSegment = 4
                                        passIncomplete = 1

                                    Case 86 To 91
                                        pbpString$ = "THE PASS IS INTERCEPTED"
                                        Call PBP
                                        GoTo 3876

                                    Case 92 To 100
                                        ydsGained = 100 - ydLine

                                End Select

                            Case 2
                                'FG Safe
                                Select Case RN0

                                    Case 1 To passFakeSuccess(2)
                                        ydsGained = Int(Rnd(1) * 7) + 6

                                    Case passFakeSuccess(2) + 1 To 95
                                        pbpString$ = "THE PASS FALLS INCOMPLETE"
                                        Call PBP
                                        playSegment = 4
                                        passIncomplete = 1

                                    Case 96 To 98
                                        pbpString$ = "THE PASS IS INTERCEPTED"
                                        Call PBP
                                        GoTo 3876

                                    Case 99 To 100
                                        ydsGained = 100 - ydLine

                                End Select

                        End Select

                        If passIncomplete = 0 Then

                            pbpString$ = "PASS IS COMPLETE FOR "

                            'Whole-yard gain as the spots show it
                            If IsTouchdown(ydLine + ydsGained) Then
                                'Touchdown is only worth yards left on the field
                                '(a score from inside the 1 counts as 1 yard)
                                gainShown = ShownYards%(ydLine, 100 - ydLine)
                                If gainShown < 1 Then gainShown = 1
                            Else
                                gainShown = ShownYards%(ydLine, ydsGained)
                            End If

                            Select Case gainShown
                                Case Is > 0
                                    yardText$ = YardsGainedStr$(gainShown)
                                    pbpString$ = pbpString$ + yardText$ + YardUnit$(yardText$)
                                Case 0
                                    pbpString$ = pbpString$ + "NO GAIN"
                                Case Else
                                    yardText$ = YardsGainedStr$(-gainShown)
                                    pbpString$ = pbpString$ + "A LOSS OF " + yardText$ + YardUnit$(yardText$)
                            End Select

                            Call PBP

                        End If

                    End If

                    playYdLine! = ydsGained + ydLine

                    'Play results - FG fake (an incomplete pass goes straight to resolution)
                    If passIncomplete = 0 Then

                        If endZone = 1 Then
                            'Skip straight to play results;
                            'don't tally any stats
                            Call TryForTwoResult(ydsForConv)
                            GoTo CheckPoss_2PtConv
                        End If

                        If IsSafety(playYdLine!) Then
                            GoTo 3250
                        End If

                        If IsTouchdown(playYdLine!) Then
                            'For stats, gain only counts to goal line
                            'Play resolution handles TD
                            ydsGained = 100 - ydLine
                        End If

                        fumbPlayType = 2

                    End If

                    'Resolve play - FG fake
                    GoTo 3309

                Else

                    3602 'FIELD GOAL
                    If ydLine >= 97 + goalPostAdj Then
                        'FG Chance = PAT Chance
                        fgSuccessChance = kickerPATPct(P1, activeKicker(P1))
                    Else
                        fgSuccessChance = FieldGoalChance%
                    End If

                    If d100% < 50 Then
                        pbpString$ = kicker$(P1, activeKicker(P1)) + " TROTS ON TO TRY A FIELD GOAL"
                        Call PBP

                        pbpString$ = "THIS WILL BE A" + Str$(FieldGoalDistance%) + " YARD ATTEMPT"
                        Call PBP

                        pbpString$ = "HE WAITS FOR THE SNAP"

                    Else
                        pbpString$ = "THE FIELD GOAL UNIT FOR " + gameTeams$(P1) + " COMES ON THE FIELD"
                        Call PBP

                        pbpString$ = "THIS WILL BE A" + Str$(FieldGoalDistance%) + " YARD ATTEMPT"
                        Call PBP

                        pbpString$ = kicker$(P1, activeKicker(P1)) + " WAITS FOR THE SNAP"
                        Call PBP

                    End If

                    Call PreSnapCheck
                    If flagOnPlay = 1 And pendingFlag = 0 Then
                        GoTo HANDLEPENALTY
                    End If

                    RN0 = Int(Rnd(1) * 200) + 1

                    'Check for bad snap
                    If RN0 = 12 Or RN0 = 13 Then

                        '0.5% chance of bad snap - field goal
                        pbpString$ = "THERE'S A BAD SNAP FROM CENTER!!"
                        Call PBP

                        Call AddPossessionTime(P1, 4, 7)

                        ydsGained = (Int(Rnd(1) * 9) + 6) * -1
                        playYdLine! = ydsGained + ydLine

                        'Out the back of the end zone: safety
                        If playYdLine! < (-10 + YDS_TOLERANCE!) Then
                            score(D, quarter) = score(D, quarter) + 2
                            score(D, 0) = score(D, 0) + 2
                            GoTo 3251
                        End If

                        'Loose in the kicking team's own end zone
                        If playYdLine! <= YDS_TOLERANCE! Then

                            If d100% <= 50 Then

                                pbpString$ = "OFFENSE RECOVERS IN THE END ZONE!!"
                                Call PBP

                                'Team Fumbles
                                gameStatsTeam(P1, 9) = gameStatsTeam(P1, 9) + 1

                                score(D, quarter) = score(D, quarter) + 2
                                score(D, 0) = score(D, 0) + 2

                                'Safety!
                                GoTo 3251

                            Else

                                pbpString$ = "DEFENSE RECOVERS IN THE END ZONE!!"
                                Call PBP

                                'Team Fumbles
                                gameStatsTeam(P1, 9) = gameStatsTeam(P1, 9) + 1

                                'Team Fumbles Lost
                                gameStatsTeam(P1, 10) = gameStatsTeam(P1, 10) + 1

                                playContext = 10
                                ydsToScore = ydLine

                                Call CHANGEPOSS
                                Call ShowChainMarker

                                startYds = 100 - ydLine
                                endYds = playYdLine!
                                Call MOVEBALL

                                'Touchdown!
                                GoTo 3200

                            End If

                        End If

                        'In the field of play: who falls on it?
                        pbpString$ = "THEY WON'T GET THIS KICK OFF!"
                        Call PBP

                        'Set the state the way a resolved scrimmage play leaves it
                        ydLine = playYdLine!
                        ydsToFirst = ydsToFirst - ydsGained
                        currDown = currDown + 1
                        playContext = 13

                        GoTo 650

                    Else

                        'Increase FGA
                        gameStatsPlayer(P1, 4 + activeKicker(P1) * 4, 17) = gameStatsPlayer(P1, 4 + activeKicker(P1) * 4, 17) + 1

                        'No bad snap - check for outcome
                        Select Case FieldGoalDistance%

                            Case Is <= 30
                                blockChance = 1

                            Case 30 To 45
                                blockChance = 2

                            Case 46 To 60
                                blockChance = 3

                            Case Is > 60
                                blockChance = 9

                        End Select

                        If fgDefChoice = 1 Then
                            blockChance = blockChance + 2
                        End If

                        ' ** Penalty consideration **
                        'No check for penalty here, giving teams a clean return.
                        'If we would check for penalties, we would call PenaltyOnPlaceKick ()

                        Call Rolld100(resultRoll)

                        Select Case resultRoll

                            Case 1 To blockChance
                                'FG Blocked
                                fgGood = 0
                                otPossBeforeSwap = nbrPossOT(D)

                                pbpString$ = "KICK IS BLOCKED!!!"
                                Call PBP

                                Call AddPossessionTime(P1, 4, 7)

                                ydsGained = Int(Rnd(1) * 22) * -1

                                Call YARDAGE
                                ydLine = 100 - ydLine - ydsGained

                                If ydLine >= (110 - YDS_TOLERANCE!) Then
                                    'Safety!
                                    GoTo 3250
                                End If

                                If IsTouchdown(ydLine) Then

                                    'Update possession for DEF (blocked FG)
                                    If isOT = 1 And overtimeOpt >= 6 Then
                                        nbrPossOT(D) = 1
                                    End If

                                    ydsToScore = 100 - ydLine
                                    Call CHANGEPOSS
                                    Call ShowChainMarker

                                    If d100% <= 50 Then
                                        pbpString$ = gameTeams$(P1) + " RECOVERS IT IN THE END ZONE!!"
                                    Else
                                        pbpString$ = gameMascots$(P1) + " RECOVER IT IN THE END ZONE!!"
                                    End If

                                    Call PBP

                                    playContext = 6

                                Else

                                    If d100% < 6 Then

                                        'Update possession for DEF (fumble recovery)
                                        If isOT = 1 And overtimeOpt >= 6 Then
                                            nbrPossOT(D) = 1
                                        End If

                                        ydsGained = 100 - ydLine
                                        ydsToScore = ydsGained

                                        Call CHANGEPOSS
                                        Call ShowChainMarker

                                        startYds = 100 - ydLine
                                        endYds = startYds - ydsGained
                                        Call MOVEBALL

                                        If d100% <= 50 Then
                                            pbpString$ = gameTeams$(P1) + " TAKES IT INTO THE END ZONE!!"
                                        Else
                                            pbpString$ = gameMascots$(P1) + " TAKE IT INTO THE END ZONE!!"
                                        End If

                                        Call PBP

                                        playContext = 6

                                    Else

                                        '6% chance of being recovered for a touchdown

                                        'Update possession for DEF (fumble recovery)
                                        If isOT = 1 And overtimeOpt >= 6 Then
                                            nbrPossOT(D) = 1
                                        End If

                                        Call CHANGEPOSS

                                        currDown = 1
                                        ydsToFirst = 10

                                        If ydLine >= (90 - YDS_TOLERANCE!) Then
                                            ydsToFirst = 100 - ydLine
                                        End If

                                        Call DELAY

                                        Call CheckGameClock
                                        If gameClock! = 0 Then GoTo 3360

                                        If pendingFlag = 1 Then
                                            Call SetKickFoul(flagOnPlay)
                                            GoTo HANDLEPENALTY
                                        End If

                                        GoTo CheckPoss_OT

                                    End If

                                End If

                                If pendingFlag = 1 Then
                                    Call SetKickFoul(flagOnPlay)
                                    GoTo HANDLEPENALTY
                                End If

                                'Touchdown!
                                GoTo 3200

                            Case blockChance + 1 To 100
                                'Field Goal Attempt
                                pbpString$ = "THE KICK IS UP AND..."
                                Call PBP

                                If resultRoll <= blockChance + 3 Then
                                    'Penalty (3% chance)
                                    Call PenaltyOnPlaceKick(autoFirst, pendingPenYds!, pendingPenString$)
                                    pendingFlag = 1
                                    If pendingPenYds! > 0 Then
                                        pendingFoulTeam = D
                                    Else
                                        pendingFoulTeam = P1
                                    End If
                                End If

                                Call FGATT

                                If fgChance <= fgSuccessChance Then
                                    fgGood = 1
                                Else
                                    fgGood = 0
                                End If

                                If (fgGood = 1) Then

                                    'Increase FGM
                                    gameStatsPlayer(P1, 3 + activeKicker(P1) * 4, 17) = gameStatsPlayer(P1, 3 + activeKicker(P1) * 4, 17) + 1
                                    playContext = 8
                                    I1 = activeKicker(P1)

                                    Call SCOREUPD

                                    currDown = 1
                                    ydsToFirst = 10

                                    score(P1, 0) = score(P1, 0) + 3
                                    score(P1, quarter) = score(P1, quarter) + 3

                                    Call FGMADE
                                    fgGood = 1

                                    'For any potential penalty to be declined.
                                    'it is easiest to treat the FG as a score
                                    '(yardage-wise)
                                    ydsGained = ydsToScore

                                    Call AddPossessionTime(P1, 4, 7)
                                    Call ITSGOOD
                                    Call SETSCREEN

                                    ' ** Handle pending penalty flag
                                    If pendingFlag = 1 Then
                                        pbpString$ = "THERE'S A FLAG ON THE PLAY!!"
                                        Call PBP

                                        pbpString$ = pendingPenString$
                                        penaltyYds! = pendingPenYds!
                                        GoTo HANDLEPENALTY
                                    End If

                                    ResolveMadeFG:
                                    'Overtime Situations
                                    'College - New Possession
                                    'Reg SD - Game Over (first score)
                                    If isOT = 1 And (overtimeOpt >= 1 And overtimeOpt <= 5) And score(P1, 0) <> score(D, 0) Then
                                        GoTo 3364
                                    End If

                                    'College
                                    'Mod SD Reg
                                    If isOT = 1 And overtimeOpt >= 3 And overtimeOpt <= 7 Then

                                        If nbrPossOT(D) = 1 Then
                                            'Opp has had ball
                                            'Check score
                                            GoTo 3364
                                        Else
                                            'Opp has NOT possessed the ball;
                                            'They're about to get it for a kickoff
                                            nbrPossOT(D) = 1
                                        End If

                                    End If

                                    'Mod Sudden Death Postseason
                                    'If opp has had the ball or has TD,
                                    'then we need to evaluate score
                                    If isOT = 1 And overtimeOpt = 8 Then
                                        If nbrPossOT(D) = 1 Or otTDs(D) = 1 Then
                                            GoTo 3364
                                        Else
                                            nbrPossOT(D) = 1
                                        End If
                                    End If

                                    'Change possession to place the *
                                    'next to the team on Def when we
                                    'update the screen / status board
                                    Call CHANGEPOSS

                                    Call KickoffLine(applyOnKO, 0)

                                    Call CheckGameClock
                                    If gameClock! = 0 Then
                                        'End of quarter
                                        kickoffDue = 1
                                        GoTo 3360
                                    End If

                                    'Change possession back to where it should be
                                    'Off always kicks off to Def
                                    Call CHANGEPOSS

                                    'Wait for keypress to start the kickoff
                                    If Not (playerMode = 2) Then
                                        pbpString$ = "PRESS ANY KEY FOR KICKOFF"
                                        Call PBP
                                        I$ = GetKeyPress$
                                    End If

                                    GoTo 340

                                Else

                                    Call MISSEDFG

                                    ' ** Handle pending penalty flag
                                    If pendingFlag = 1 Then
                                        pbpString$ = "THERE'S A FLAG ON THE PLAY!!"
                                        Call PBP

                                        pbpString$ = pendingPenString$
                                        penaltyYds! = pendingPenYds!
                                        GoTo HANDLEPENALTY
                                    End If

                                    ResolveMissedFG:
                                    currDown = 1
                                    ydsToFirst = 10

                                    'Reg SD - Game Over (first score)
                                    If isOT = 1 And (overtimeOpt = 1 Or overtimeOpt = 2) And score(P1, 0) <> score(D, 0) Then
                                        GoTo 3364
                                    End If

                                    'College
                                    'Mod SD Reg
                                    If isOT = 1 And overtimeOpt >= 3 And overtimeOpt <= 7 Then

                                        If nbrPossOT(D) = 1 Then
                                            'Opp has had ball
                                            'Check score
                                            GoTo 3364
                                        Else
                                            'Opp has NOT possessed the ball;
                                            'Pro - they're about to get a kickoff
                                            If overtimeOpt >= 6 Then
                                                nbrPossOT(D) = 1
                                            End If
                                        End If

                                    End If

                                    'Mod Sudden Death Postseason
                                    If isOT = 1 And overtimeOpt = 8 Then
                                        If nbrPossOT(D) = 0 Then
                                            nbrPossOT(D) = 1
                                        End If
                                    End If

                                    'Change possession back to where it should be
                                    'Off always kicks off to Def
                                    Call CHANGEPOSS

                                    'Pro 1994+ - spot of the kick (7 yards behind the line)
                                    If ruleOptType >= 1 And ruleOptPro >= 4 Then
                                        ydLine = ydLine - 7
                                    End If

                                    'Pro 1974+ | NCAA 1978 +
                                    'Scrimmage outside the 20
                                    If ydLine <= (80 - YDS_TOLERANCE!) And ( _
                                        (ruleOptType >= 1 And ruleOptPro >= 2) Or _
                                        (ruleOptType = 0 And ruleOptColl >= 1 And teamYears(impactTeam) >= 1978) _
                                        ) Then
                                        'Pro 1974 - 1993 | NCAA
                                        'Line of scrimmage swapped for possession change
                                        ydLine = 100 - ydLine
                                    Else
                                        'Scrimmage inside the 20
                                        If (ruleOptType >= 1 And ruleOptPro <= 1) Or _
                                           (ruleOptType = 0 And ruleOptColl = 0) Or _
                                           (ruleOptType = 0 And ruleOptColl = 1 And teamYears(impactTeam) < 1978) Then
                                            'Treated like a punt - live ball, return possible
                                            'Pro before 1974 | College before 1978
                                            'No hard data at this time to go by for return frequency
                                            'Initial estimate is ~10% of misses may have been returned
                                            '--> Treat as placement at 20 for now
                                            'TO DO: implement as a return
                                            ' 1) Calculate distance and landing spot
                                            ' 2) Skip ahead to punt return logic
                                            ' 3) Make sure punter's yardage isn't used
                                            ' 4) Make sure return logic is simplified (no "punt safe")
                                            ydLine = 20
                                        Else
                                            'Scrimmage line / kick-spot inside opponent's 20
                                            'College 1978+ / Pro 1974+
                                            ydLine = 20
                                        End If
                                    End If

                                    Call AddPossessionTime(P1, 4, 7)
                                    Call CheckGameClock
                                    If gameClock! = 0 Then GoTo 3360

                                    GoTo CheckPoss_OT

                                End If

                        End Select 'Done determining FG outcome

                    End If ' Done checking for bad snap

                    GoTo 700

                End If

            End If

        Case 21
            Call SCOUTREPT
            GoTo 700

        Case 22
            Call CHOOSEQB(P1)
            GoTo 700

        Case 23
            Call BOXOPTIONS(0)
            GoTo 850

        Case 24
            Call CHOOSEKICKER(P1)
            GoTo 700

    End Select

    '----------

    3535 ' PASS NOT COMPLETE
    'Incomplete / Interference Penalty
    scoreX0 = 2

    loseDown = 0
    playSegment = 4

    flagOnPlay = 0

    If endZone = 0 Then
        incPassPenaltyRate = 75
    Else
        'Penalties less frequent on 2-pt conversions
        incPassPenaltyRate = 52
    End If

    incPassPenaltyRoll = Int(Rnd(1) * 1000) + 1

    If incPassPenaltyRoll <= incPassPenaltyRate + teamRat_GAME(D, 0) Then

        flagOnPlay = 1

        Call Rolld100(passPenalty)

        includePBP = 0
        spotFoul = 0

        ' *** PASSING PENALTIES ***
        Select Case passPenalty

            Case 1 To 48

                If teamYears(impactTeam) >= 1938 Then

                    penaltyText$ = "*** PENALTY - DEF - PASS INTERFERENCE"

                    'Determine "spot" (penalty yards) based on pass type
                    Select Case playCall

                        Case 9, 10, 13
                            penaltyYds! = Int(Rnd(1) * 10) + 1

                        Case 12, 15
                            penaltyYds! = Int(Rnd(1) * 20) + 21

                        Case 11, 14, 16, 17, 18
                            penaltyYds! = Int(Rnd(1) * 10) + 11

                        Case Else
                            penaltyYds! = Int(Rnd(1) * 10) + 1

                    End Select

                    'In NCAA after 1984, pass interference was a spot foul
                    'only when spot was less than 15 yds
                    If ruleOptType = 0 And ruleOptColl >= 3 And penaltyYds! > 15 Then
                        spotFoul = 0
                        penaltyYds! = 15
                    Else
                        spotFoul = 1
                    End If

                    Call YARDAGE

                    If IsTouchdown(penaltyYds! + ydLine) Then

                        penaltyText$ = penaltyText$ + " IN THE END ZONE ***"

                        If ruleOptType = 0 Then
                            tgtYdLine = 98
                        Else
                            tgtYdLine = 99
                        End If

                        penaltyYds! = tgtYdLine - ydLine
                        ydsToFirst = 100 - tgtYdLine

                    Else

                        penaltyText$ = penaltyText$ + " AT THE" + YardLineStr$(penaltyYds! + ydLine) + " YD LINE ***"

                    End If

                    autoFirst = 1
                    includePBP = 1

                Else

                    'This was much more common in early days
                    penaltyText$ = "*** PENALTY - OFF - ILLEGAL FORWARD PASS - 5 YDS ***"
                    penaltyYds! = -5
                    loseDown = 1
                    includePBP = 1

                End If

            Case 49 To 50
                penaltyText$ = "*** PENALTY - OFF - ILLEGAL FORWARD PASS - 5 YDS ***"
                penaltyYds! = -5
                loseDown = 1
                includePBP = 1

            Case 51
                '-- TO DO --
                ' * Update enforcement of this to be handled properly
                '   when the penalty occurs in the end zone
                If teamYears(impactTeam) >= 1982 Then
                    penaltyText$ = "*** PENALTY - OFF - ILLEGAL TOUCH PASS - 5 YDS ***"
                    penaltyYds! = -5
                    If ruleOptType > 0 Then
                        loseDown = 1
                    End If
                Else
                    penaltyText$ = "*** PENALTY - OFF - INELIGIBLE MAN DOWNFIELD - 5 YDS ***"
                    penaltyYds! = -5

                    'NCAA changed rule in 2022 to cause loss of down as well
                    If ruleOptType = 0 And ruleOptColl = 11 And teamYears(impactTeam) >= 2022 Then
                        loseDown = 1
                    End If
                End If
                includePBP = 1

            Case 52 To 56
                penaltyText$ = "*** PENALTY - OFF - INELIGIBLE MAN DOWNFIELD - 5 YDS ***"
                penaltyYds! = -5

                'NCAA changed rule in 2022 to cause loss of down as well
                If ruleOptType = 0 And ruleOptColl = 11 And teamYears(impactTeam) >= 2022 Then
                    loseDown = 1
                End If
                includePBP = 1

            Case 57 To 64
                If ruleOptType = 0 Then

                    'College Rules
                    Select Case ruleOptColl

                        Case 0

                            Select Case teamYears(impactTeam)

                                Case 1914 To 1923
                                    penaltyYds! = -10

                                Case 1924 To 1948
                                    penaltyYds! = -15

                                Case Is >= 1949
                                    penaltyYds! = -5

                            End Select
                                                        
                        Case 1 To 6
                            penaltyYds! = -5

                        Case 7
                            If teamYears(impactTeam) < 1999 Then
                                penaltyYds! = -5
                            Else
                                '1999 - NCAA stopped penalizing yards
                                penaltyYds! = 0
                            End If

                        Case Else
                            penaltyYds! = -10

                    End Select

                Else

                    'NFL Rules
                    Select Case ruleOptPro

                        Case 0

                            Select Case teamYears(impactTeam)

                                Case 1914 To 1923
                                    penaltyYds! = -10

                                Case 1924 To 1948
                                    penaltyYds! = -15

                                Case Is >= 1949
                                    penaltyYds! = -5

                            End Select

                        Case 1 To 2
                            '1950 - 1991
                            penaltyYds! = -5

                        Case 3
                            If teamYears(impactTeam) < 1993 Then
                                '1992
                                penaltyYds! = -5
                            Else
                                '1993+
                                penaltyYds! = -10
                            End If

                        Case Else
                            penaltyYds! = -10

                    End Select

                End If

                If penaltyYds! = 0 Then
                    penaltyText$ = "*** PENALTY - OFF - INTENTIONAL GROUNDING ***"
                Else
                    penaltyText$ = "*** PENALTY - OFF - INTENTIONAL GROUNDING -" + Str$(Abs(penaltyYds!)) + " YDS ***"
                End If
                loseDown = 1

            Case 65 To 80

                If teamYears(impactTeam) >= 1938 Then

                    'NCAA before 2026 was a 15 yard penalty
                    If ruleOptType = 0 And ruleOptColl <= 11 And teamYears(impactTeam) >= 2026 Then
                        penaltyText$ = penaltyText$ + "15 YDS ***"
                        penaltyYds! = -15
                    Else
                        penaltyText$ = penaltyText$ + "10 YDS ***"
                        penaltyYds! = -10
                    End If

                    penaltyText$ = "*** PENALTY - OFF - PASS INTERFERENCE -" + Str$(Abs(penaltyYds!)) + " YDS ***"

                Else

                    'This was much more common in early days
                    penaltyText$ = "*** PENALTY - OFF - ILLEGAL FORWARD PASS - 5 YDS ***"
                    penaltyYds! = -5
                    loseDown = 1

                End If

                includePBP = 1

            Case 81 To 100

                pbpStr = Int(Rnd(1) * 4) + 1

                Select Case pbpStr

                    Case 1
                        pbpString$ = "LOOKS LIKE THERE'S A LATE SHOT ON THE QUARTERBACK!"

                    Case 2
                        pbpString$ = "DEFENSE CAME IN HOT ON THAT ONE! A FLAG IS OUT!"

                    Case 3
                        pbpString$ = "HE GETS POPPED ON THAT ONE AND WON'T COMPLETE IT!"

                End Select

                Call PBP

                penaltyText$ = "*** PENALTY - DEF - ROUGHING THE PASSER - 15 YDS / 1ST DOWN! ***"
                penaltyYds! = 15
                autoFirst = 1
                includePBP = 1

        End Select

        If includePBP = 1 Then
            includePBP = 0
            Call INCOMPLETE
        Else
            Call QBTHROW
        End If

        pbpString$ = penaltyText$

        GoTo HANDLEPENALTY

    Else

        Call INCOMPLETE

        'Play results - incomplete pass

        'NFL - before 1975, incomplete in the end zone
        'on 4th down results in touchback.
        '(prior to 1938, several variations of this
        'rule existed for multiple downs)
        'College - this was phased out in 1941
        If IsTouchdown(ydLine + ydsAttempted) And currDown >= 4 And _ 
            ruleOptType > 0 And (ruleOptPro = 1 Or (ruleOptPro = 2 And teamYears(impactTeam) <= 1975 And teamYears(impactTeam) >= 1938)) Then

            ydLine = 20
            ydsToScore = 100 - ydLine

            currDown = 1
            ydsToFirst = 10

            Call CHANGEPOSS

            Call WINDEX
            Call CLEARPBP

            Call ShowChainMarker
            Call YARDLINE

            Call StatusBoard

        End If

        'Play results - incomplete pass
        If endZone = 1 Then

            'Skip straight to play results;
            'don't tally any stats
            Call TryForTwoResult(ydsForConv)
            GoTo CheckPoss_2PtConv

        End If

    End If

    'Resolve play - incomplete pass
    GoTo 3309


    '----- NOODLE -----

    3200 '
    Randomize Timer

    If flagOnPlay = 1 Then
        penaltyString$ = pbpString$
    End If

    If pendingScore = 1 Then
        'Already announced before penalty was decided
        pendingScore = 0
    Else
        Call TouchdownPBP
    End If


    'This is for tracking regular plays
    'It gets checked later even during
    'returns and other calls
    playYdLine! = 0

    If flagOnPlay = 1 Then

        Select Case scorePenaltyType

            Case 1, 2
                'Run / Pass Play

            Case 3
                'Kick Return
                foulLine = kickReturnFoulSpot%(kickYL!, ydsGained)
                isOffsides = 0
                Call PenaltyOnKickoff(kickYL!, returnYL!, foulLine, autoFirst, isOffsides)
                koPenalty = 1

            Case 4
                'Punt Return
                foulLine = kickReturnFoulSpot%(resultLine!, ydsGained)
                Call PenaltyOnPuntReturn(resultLine!, foulLine, autoFirst)

        End Select

        If scorePenaltyType >= 3 Then

            'Kick return / return team
            penaltyString$ = pbpString$

            If penaltyYds! < 0 Then
                Call ScoreUndonePBP
            End If

        End If

        'Now that the team has been prompted and resolved things,
        'there is no more flag to consider
        flagOnPlay = 0

        GoTo HANDLEPENALTY

    End If

    playResultTD = 1
    convPenTotal! = 0

    If pendingFlag = 1 Then
        'Resolve flag before recording TD
        pbpString$ = pendingPenString$
        penaltyYds! = pendingPenYds!
        GoTo HANDLEPENALTY
    End If

    'Charge time for the scoring play; the clock stops on the score
    '(a TD wiped out by a penalty is charged later)
    '(kick returns and blocked kicks charge time before arriving)
    'If playContext <> 3 And playContext <> 4 And playContext <> 6 Then
    'Call AddPossessionTime(P1, 4, 7)
    'Call CheckGameClock
    'End If

    'Update box score
    Call SCOREUPD

    'Record run / pass stats
    If deferCompile = 1 Then
        Call CompileFumbleStats
        deferCompile = 0
    Else
        Call COMPILER
    End If

    If ruleOptType <> 4 Then
        'Not WFL; Touchdowns worth 6
        score(P1, quarter) = score(P1, quarter) + 6
        score(P1, 0) = score(P1, 0) + 6
    Else
        'WFL; Touchdowns worth 7
        score(P1, quarter) = score(P1, quarter) + 7
        score(P1, 0) = score(P1, 0) + 7
    End If

    'Credit first downs for a TD from scrimmage plays
    'NFL: always | NCAA: only when the series wasn't goal to go
    '(NCAA Football Statisticians' Manual, Section 1, Articles 1 and 3)
    If playContext = 1 Or playContext = 2 Or playContext = 9 Then
        If ruleOptType > 0 Or snapYdsToFirst! < (100 - ydLine) - YDS_TOLERANCE! Then
            gameStatsTeam(P1, 0) = gameStatsTeam(P1, 0) + 1
        End If
    End If

    'Award a first down
    If (playType = 1 Or playType = 2) And _
        ruleOptType > 0 Or (ruleOptType = 0 And (100 - ydLine > 10)) Then
        'First down on touchdown only awarded for NFL, or College outside the 10
        gameStatsTeam(D, 0) = gameStatsTeam(D, 0) + 1
    End If

    Call SETSCREEN

    Call KickoffLine(0, 0)
    currDown = 1
    ydsToFirst = 10

    Call StatusBoard

    playResultTD = 0

    'Overtime - Single Q / Sudden Death
    If isOT = 1 And (overtimeOpt = 1 Or overtimeOpt = 2) Then
        GoTo 3364
    End If

    'Overtime - College / Mod. Sudden Death
    If isOT = 1 And (overtimeOpt >= 3) Then

        otTDs(P1) = 1

        'Mod SD Reg
        If (overtimeOpt = 6 Or overtimeOpt = 7) Then
            'Assign other team possession so that
            'code evaluates score correctly
            nbrPossOT(D) = 1
            'First TD wins
            'Game over
            GoTo 3364

        Else

            'College | Mod SD Post
            'If Opp has had ball and hasn't scored,
            'then the game should beover
            If nbrPossOT(D) = 1 And otTDs(D) = 0 Then
                GoTo 3364
            End If

        End If

    End If

    PointsAfterTD:
    Call ResetPlayState
    ydsGained = 0

    If reuseConvChoice = 1 Then
        'Previously accepted a penalty
        'keep the choice we already made
        reuseConvChoice = 0
        convChoice = lastConvChoice
    Else
        Call GetPATChoice(convChoice)
        lastConvChoice = convChoice
    End If

    'convState:
    ' -2 means there is no conversion in progress
    ' -1 means there is a conversion in progress
    convState = -1
    ydsForConv = 0

    If convChoice = 2 Then

        patGood = 0
        ydsGained = 0
        endZone = 1
        convChoice = 0

        'NFL 1994+, AFL / USFL
        'Also Pro rules but College OT chosen (alternating 2-pt conversion)
        If ((ruleOptType = 1 And ruleOptPro > 4) Or ruleOptType = 2 Or ruleOptType = 3) Or _
           (ruleOptType > 0 And (quarter >= 7 And overtimeOpt = 4) Or (quarter >= 6 And overtimeOpt = 5)) Then

            ydLine = 98

        End If

        If ruleOptType = 0 Then
            'College rules
            '2 point conversion from the 3
            ydLine = 97
        End If

        If prevPlayPenaltyAcc = 1 Then

            prevPlayPenaltyAcc = 0
            applyOnConv = 1

            If penaltyYds! < 0 Then
                'Penalty on OFF
                reuseConvChoice = 1
                GoTo PointsAfterTD
            Else
                origPenaltyYds! = penaltyYds!

                'Penalty on DEF is being applied to 2-pt conversion
                If (ydLine + penaltyYds! >= 100) Then
                    '(that is, 1/2 the distance to the goal)
                    patPenaltyYds! = CInt(100 - ydLine) / 2
                Else
                    patPenaltyYds! = penaltyYds!
                End If

                penaltyYds! = patPenaltyYds!
                convState = -1

                'Offense chooses if they want to retry or enforce on kickoff
                Call PenaltyOnScore(applyOnKO)

                If applyOnKO = 0 Then
                    'Try PAT again
                    'Penalty to apply on conversion
                    'ydLine = ydLine + penaltyYds!
                    reuseConvChoice = 1
                    GoTo PointsAfterTD
                Else
                    'No longer trying conversion
                    applyOnConv = 0
                    penaltyYds! = origPenaltyYds!
                End If

            End If

        End If

        'Penalty to apply ON conversion
        If applyOnConv = 1 Then
            'We don't want to keep applying penalty yardage in future plays!
            applyOnConv = 0
            convBase! = ydLine
            'Track yardline for earlier penalties on this conversion
            ydLine = ydLine + CappedPenYds!(convPenTotal!, ydLine, 0)
            'Track yardline for latest conversison
            ydLine = ydLine + CappedPenYds(convPenYds!, ydLine, convPenGoalCap)
            If ydLine > 99 Then ydLine = 99

            convPenTotal! = ydLine - convBase!
            convPenYds! = 0
            convPenGoalCap = 0
        End If

        ydsForConv = 100 - ydLine
        ydsToFirst = ydsForConv

        'Choose a play for 2-point conversion
        GoTo 700

    Else

        ' ******************************
        ' **** POINT AFTER ATTEMPT *****
        ' ******************************
        endZone = 2

        'We need to track this for penalty purposes
        If ruleOptType > 0 Then
            'Pro rules
            If ruleOptPro >= 7 Or (ruleOptPro = 6 And teamYears(impactTeam) = 2015) Then
                'PAT line moved to the 15 in 2015
                patLine = 85
            Else
                'Before 2015 the pros snapped all tries from the 2
                patLine = 98
            End If
        Else
            'College: the 3
            patLine = 97
        End If

        ydLine = patLine

        'Make sure the PAT is starting with fresh
        'play state variables with downstream impact
        Call ResetPlayState

        'Penalty accepted on scoring play
        If prevPlayPenaltyAcc = 1 Then

            prevPlayPenaltyAcc = 0

            'Apply penalty to PAT
            applyOnConv = 1

            If penaltyYds! < 0 Then
                'Penalty on OFF
                'Team may want to re-choose
                reuseConvChoice = 1
                GoTo PointsAfterTD
            Else
                'Penalty on DEF
                'Replay or enforce on kickoff
                convState = -1

                If patGood = 1 Then
                    'Successful try: replay it, or keep the point and enforce on the kickoff
                    Call PenaltyOnScore(applyOnKO)
                Else
                    'Unsuccessful try: the try is replayed
                    applyOnKO = 0
                End If

                If applyOnKO = 0 Then
                    'Try again (rebuild below applies convPenYds!)
                    reuseConvChoice = 1
                    GoTo PointsAfterTD
                Else
                    'Penalty on kickoff - proceed without penalty
                    applyOnConv = 0
                End If

            End If

        End If

        'Penalty to apply ON conversion
        If applyOnConv = 1 Then
            'We don't want to keep applying penalty yardage in future plays!
            applyOnConv = 0
            convBase! = ydLine
            'Track yardline for earlier penalties on this conversion
            ydLine = ydLine + CappedPenYds!(convPenTotal!, ydLine, 0)
            'Track yardline for latest conversison
            ydLine = ydLine + CappedPenYds(convPenYds!, ydLine, convPenGoalCap)
            If ydLine > 99 Then ydLine = 99

            convPenTotal! = ydLine - convBase!
            convPenYds! = 0
            convPenGoalCap = 0
        End If

        '10 = PAT
        scoringPlays(nbrScores, 4) = 10

        'Determine kicker
        For J = 1 To 0 Step -1:
            'Auto-determine target kicker, I1
            If d100% <= kickerPATContrib(P1, J) Then
                activeKicker(P1) = J
            End If
        Next J

        'Increase point after attempts
        gameStatsPlayer(P1, 6 + activeKicker(P1) * 4, 17) = gameStatsPlayer(P1, 6 + activeKicker(P1) * 4, 17) + 1

        pbpString$ = kicker$(P1, activeKicker(P1)) + " IS ON TO TRY THE EXTRA POINT"
        Call PBP

        patGood = 0
        convState = 0

        Call PreSnapCheck
        If flagOnPlay = 1 And pendingFlag = 0 Then
            GoTo HANDLEPENALTY
        End If

        'Determine success
        If ydLine < 85 Then
            patChance = kickerPATPct(P1, activeKicker(P1))
        Else
            'Longer PAT attempts (penalties, etc.)
            'should be treated as field goals
            patChance = FieldGoalChance%
        End If

        patResult = Int(Rnd(1) * 1000) + 1

        Select Case patResult

            Case 1 To 15
                '1.5% chance - block
                pbpString$ = "KICK IS BLOCKED!!"
                Call PBP

                endZone = 0
                convState = 0

                If isOT = 1 And overtimeOpt >= 6 Then
                    nbrPossOT(D) = 1
                End If

                If (ruleOptType = 1 And (ruleOptPro >= 7 Or (ruleOptPro >= 6 And teamYears(impactTeam) >= 2015))) Or _
                    (ruleOptType = 0 And (ruleOptColl >= 6 Or (ruleOptColl = 5 And teamYears(impactTeam) >= 1988))) Then
                    convState = -2
                    Call Turnover_PAT
                    kickoffDue = 1
                    GoTo CheckPoss_OT
                End If

            Case Else
                ' 16-45 = penalty (3%), 46-1000 = attempt (95.5%)
                penaltyOnKick = (patResult <= 45)

                If pendingFlag = 0 Then
                    endZone = 0
                End If

                If d100% <= patChance Then
                    patGood = 1
                Else
                    patGood = 0
                End If

                If patGood = 1 Then

                    pbpString$ = "THE KICK IS UP..."
                    Call PBP
                    Call MADEPAT

                    convState = 1

                    'Increase point after makes
                    gameStatsPlayer(P1, 5 + activeKicker(P1) * 4, 17) = gameStatsPlayer(P1, 5 + activeKicker(P1) * 4, 17) + 1

                    'Increase score
                    score(P1, quarter) = score(P1, quarter) + 1
                    score(P1, 0) = score(P1, 0) + 1

                    'Track the attempt for the kicker
                    scoringPlays(nbrScores, 6) = activeKicker(P1)

                    '+1 = conversion Good
                    scoringPlays(nbrScores, 4) = scoringPlays(nbrScores, 4) + 1
                    Call SETSCREEN

                Else

                    Call MISSPAT
                    convState = 0

                End If

                If penaltyOnKick Then
                    Call PenaltyOnPlaceKick(autoFirst, pendingPenYds!, pendingPenString$)
                    GoTo HANDLEPENALTY
                End If

        End Select

    End If

    ' ** Handle pending penalty flag
    If pendingFlag = 1 Then
        pbpString$ = pendingPenString$
        penaltyYds! = pendingPenYds!
        GoTo HANDLEPENALTY
    End If

    PostConversion:
    afterConv = 1
    convState = -2

    'Overtime - After TD + PAT
    If isOT = 1 And ((overtimeOpt >= 3 And overtimeOpt <= 5) Or overtimeOpt = 8) Then
        GoTo 3364
    End If

    'Change possession to place the *
    'next to the team on Def when we
    'update the screen / status board
    Call CHANGEPOSS
    Call StatusBoard

    kickoffDue = 1
    ydsToFirst = 10

    playSegment = 5

    GoSub 3900

    kickoffDue = 0

    'Lineup the kickoff
    Call KickoffLine(applyOnKO, 0)

    'Change possession back to where it should be
    'Off always kicks off to Def
    Call CHANGEPOSS

    'Wait for keypress to start the kickoff
    If Not (playerMode = 2) Then
        pbpString$ = "PRESS ANY KEY FOR KICKOFF"
        Call PBP
        I$ = GetKeyPress$
    End If

    GoTo 340


    '----- NOODLE -----

    3250 '
    ' *** SAFETY ***
    playResultSafety = 1

    If pendingFlag = 1 Then
        'Resolve flag before recording safety
        pbpString$ = pendingPenString$
        penaltyYds! = pendingPenYds!
        GoTo HANDLEPENALTY
    End If

    score(D, quarter) = score(D, quarter) + 2
    score(D, 0) = score(D, 0) + 2

    gameStatsTeam(D, 19) = gameStatsTeam(D, 19) + 1

    'Record run / pass stats
    If deferCompile = 1 Then
        Call CompileFumbleStats
        deferCompile = 0
    Else
        Call COMPILER
    End If

    3251 '
    currDown = 1
    ydsToFirst = 10

    playSegment = 5
    playContext = 7

    Call SCOREUPD

    'Update possession for DEF (safety)
    If isOT = 1 And overtimeOpt >= 6 Then
        nbrPossOT(D) = 1
    End If

    'Change possession to place the *
    'next to the team on Def when we
    'update the screen / status board
    Call CHANGEPOSS

    pbpString$ = "S A F E T Y  !!!"
    Call PBP

    kickoffDue = 1
    GoSub 3900
    kickoffDue = 0

    Call SETSCREEN

    playResultSafety = 0

    'Overtime - Evaluate Score / Change Poss
    If isOT = 1 And ((overtimeOpt >= 1 And overtimeOpt <= 5) Or (overtimeOpt >= 6 And nbrPossOT(D) = 1)) Then
        GoTo 3364
    Else

        Call KickoffLine(applyOnKO, 1)

        'Change possession back to where it should be
        'Off always kicks off to Def
        Call CHANGEPOSS

        'Wait for keypress to start the kickoff
        If Not (playerMode = 2) Then
            pbpString$ = "PRESS ANY KEY FOR KICKOFF"
            Call PBP
            I$ = GetKeyPress$
        End If

        GoTo 340

    End If


    '----- NOODLE -----

    3303 ' ** DEAD BALL TIME **
    If ydsToFirst < YDS_TOLERANCE! Then
        Call FirstDownAfterPlay
    End If

    If currDown = 3 Then
        thirdDownAtt(P1) = thirdDownAtt(P1) + 1
    End If

    If currDown = 4 Then
        thirdDownFail(P1) = thirdDownFail(P1) + 1
    End If

    If currDown > 4 Then

        'Update possession for DEF
        If isOT = 1 And overtimeOpt >= 6 Then
            nbrPossOT(D) = 1
        End If

        Call TurnoverOnDowns
        GoSub 3900
        GoTo CheckPoss_OT

    End If

    autoFirst = 0
    spotFromGain = 0

    perFoulRoll = Int(Rnd(1) * 1000) + 1

    Select Case teamYears(impactTeam)

        Case Is <= 1975
            perFoulChance = 13

        Case 1976 To 1993
            perFoulChance = 18

        Case 1994 To 2010
            perFoulChance = 20

    End Select

    flagOnPlay = 0

    ' *** PERSONAL FOULS ***
    perFoulCall = 0

    If perFoulRoll <= perFoulChance + teamRat_GAME(D, 0) And kneelPlay = 0 Then

        perFoulCall = 1
        flagOnPlay = 1

        pbpString$ = "*** PENALTY - "

        Call Rolld100(penaltyRoll)

        If (ruleOptType > 0 And ruleOptPro = 0) Or (ruleOptType = 0 And ruleOptColl = 0 And teamYears(impactTeam) <= 1957) Then
            'No facemask penalties before 1962! (1957 for NCAA)
            'It was simply illegal from 1955-1961 but not penalized
            'Unsportsmanlike conduct was more common
            If penaltyRoll >= 80 Then penaltyRoll = 75
        End If

        If (ruleOptType > 0 And ruleOptPro >= 5) Or (ruleOptType = 0 And ruleOptColl >= 9) Then
            'Starting 2008, all facemasks are flagrant
            If (penaltyRoll >= 80 And penaltyRoll <= 84) Then penaltyRoll = 85
        End If

        'If fumble recovery was behind scrimmage,
        'spot the ball at scrimmage for penalty enforcement
        'If ballFumbled = 1 Then
        '    ydLine = ydLine - ydsGained
        'End If

        'MOST of the penalties below are being assumed to have occurred
        'near scrimmage, as that is the most common result
        Select Case penaltyRoll

            Case 1 To 4
                pbpString$ = pbpString$ + "OFF - ILLEGAL USE OF HANDS"
                'Before 1974 this was a 15 yard penalty
                If (ruleOptType > 0 And ruleOptPro < 2) Or ruleOptType = 0 Then
                    penaltyYds! = -15
                Else
                    penaltyYds! = -10
                End If

            Case 5
                pbpString$ = pbpString$ + "OFF - FACEMASK"
                penaltyYds! = -15

            Case 6
                pbpString$ = pbpString$ + "OFF - PERSONAL FOUL"
                penaltyYds! = -15

            Case 7 To 8
                'This is being assumed to have occurred after the play
                'Therefore it will be a spot foul
                pbpString$ = pbpString$ + "OFF - TAUNTING"
                penaltyYds! = -15
                spotFromGain = 1

            Case 9
                pbpString$ = pbpString$ + "OFF - TRIPPING"
                penaltyYds! = -15

            Case 10 To 16
                If d100% <= 50 Then
                    'After the play (dead-ball foul): enforced from where the play ended,
                    'and the play and the down count (NFL 14-4-9; NCAA the same)
                    postPlayFoul = 1
                    spotFromGain = 1
                    pbpString$ = pbpString$ + "OFF - UNNECESSARY ROUGHNESS AFTER THE PLAY"
                Else
                    'During the play (live-ball foul), the down is replayed:
                    '  NFL: pass play from the dead-ball spot (14-4-5 Exc. e); run from the end of the run
                    '       if it ends beyond the line (14-3-6), otherwise the previous spot
                    '  NCAA: run that ends beyond the line from the end of the run; pass play or
                    '       run behind the line from the previous spot
                    If ydsGained > 0 And (ruleOptType > 0 Or (playType = 1 And isSack = 0)) Then
                        spotFromGain = 1
                    End If
                    pbpString$ = pbpString$ + "OFF - UNNECESSARY ROUGHNESS"
                End If

                penaltyYds! = -15

            Case 17 To 20
                'This is being assumed to have occurred after the play
                'Therefore it will be from end of play.
                '-- TO DO: NCAA should be from an actual spot of foul
                pbpString$ = pbpString$ + "OFF - UNSPORTSMANLIKE CONDUCT"
                penaltyYds! = -15
                spotFromGain = 1

            Case 21 To 22
                pbpString$ = pbpString$ + "OFF - CHOP BLOCK"
                penaltyYds! = -15

            Case 23 To 24
                If (ruleOptType = 0 And teamYears(impactTeam) >= 1993) Or (ruleOptType = 1 And teamYears(impactTeam) >= 2005) Then
                    'Horse Collar tackle penalty introduced
                    'NCAA - 1993; NFL - 2005
                    pbpString$ = pbpString$ + "DEF - HORSE COLLAR"
                Else
                    pbpString$ = pbpString$ + "DEF - PERSONAL FOUL"
                End If

                penaltyYds! = 15

            Case 25 To 36
                pbpString$ = pbpString$ + "DEF - ILLEGAL USE HANDS"
                'Before 1974 this was a 15 yard penalty
                If (ruleOptType > 0 And ruleOptPro < 2) Or ruleOptType = 0 Then
                    penaltyYds! = -15
                Else
                    penaltyYds! = -10
                End If

            Case 37 To 42
                pbpString$ = pbpString$ + "DEF - PERSONAL FOUL"
                penaltyYds! = 15

            Case 43 To 44
                'This is being assumed to have occurred after the play
                'Therefore it will be a spot foul
                pbpString$ = pbpString$ + "DEF - TAUNTING"
                penaltyYds! = 15
                spotFromGain = 1

            Case 45 To 46
                pbpString$ = pbpString$ + "DEF - TRIPPING"
                'NFL: before 1974, 2023+
                If (ruleOptType > 0 And (ruleOptPro < 2 Or ruleOptPro >= 9)) Or ruleOptType = 0 Then
                    penaltyYds! = 15
                    'Automatic 1st for NCAA
                    If ruleOptType = 0 Then autoFirst = 1
                Else
                    penaltyYds! = 10
                End If
                spotFromGain = 1

            Case 47 To 74
                'Unnecessary Roughness is here being explicitly treated
                'as previous spot foul.
                pbpString$ = pbpString$ + "DEF - UNNECESSARY ROUGHNESS"
                penaltyYds! = 15

                'If the offense made it past scrimmage
                If ydsGained > 0 Then
                    'tack yards on to the gain
                    spotFromGain = 1
                End If

            Case 75 To 79
                'This is being assumed to have occurred after the play
                'Therefore it will be from end of play.
                '-- TO DO: NCAA should be from an actual spot of foul
                pbpString$ = pbpString$ + "DEF - UNSPORTSMANLIKE CONDUCT"
                penaltyYds! = 15
                spotFromGain = 1

            Case 80 To 84
                'Incidental facemaks in place until 2008
                If ruleOptType = 1 And ruleOptPro <= 4 Then
                    pbpString$ = pbpString$ + "DEF - INCIDENTAL FACEMASK"
                    penaltyYds! = 5
                Else
                    pbpString$ = pbpString$ + "DEF - FACEMASK"
                    penaltyYds! = 15
                End If
                spotFromGain = 1

            Case 85 To 100
                pbpString$ = pbpString$ + "DEF - FACEMASK"
                penaltyYds! = 15
                spotFromGain = 1

        End Select

        If penaltyRoll >= 23 Then

            'Most defensive penalties result in 1st down
            'except Incidental Facemask
            If (penaltyRoll >= 80 And penaltyRoll <= 84) Then
                autoFirst = 0
            Else
                autoFirst = 1
            End If

        End If

        Call AppendPenaltyYards(autoFirst)

        'A touchdown keeps the play's own segment, so HANDLEPENALTY can
        'still tell a completed pass (below 4) from an incomplete one
        If Not IsTouchdown(playYdLine!) Then
            playSegment = 6
        End If

        GoTo HANDLEPENALTY

    Else

        'NO PERSONAL FOUL
        If IsTouchdown(playYdLine!) Then

            'Scoring play with no penalties to this point
            GoTo 3200

        Else

            'If we're within a foot of the first down
            measureYds! = ydsGained - downYds!

            If Abs(measureYds!) <= .33 And ydsGained <> 0 Then
                Call MEASUREMENT(measureYds!)
                If measureYds! >= 0 And autoFirst = 0 Then
                    Call FirstDownAfterPlay
                End If
            End If

        End If

        GoSub 3900

        GoTo 700

    End If


    '----- NOODLE -----

    3309 '
    'This checks for the chance of penalties during a play
    'If there is no penalty on the play, then it resolves the
    'outcome of the play.
    'In short, all plays come here that aren't either
    'blocked / intercepted / penalized / etc.

    ' *** PENALTIES ALLOWING FREE PLAY ***
    ' ** Handle pending penalty flag
    If pendingFlag = 1 Then
        pbpString$ = pendingPenString$
        penaltyYds! = pendingPenYds!
        GoTo HANDLEPENALTY
    End If

    ' *** PENALTIES DURING PLAY ***
    If flagOnPlay = 0 And kneelPlay = 0 Then
        'No penalty so far?
        'Check for one
        penaltyRoll = Int(Rnd(1) * 1000) + 1
    Else
        'Flag previously called on play,
        'or no chance of a flag
        'Go straight to resolving outcome
        penaltyRoll = 1000
    End If

    isOffHold = 0
    isIllBlock = 0

    Select Case playType

        Case 1
            'Run Play

            Select Case penaltyRoll

                Case 1 + teamRat_GAME(P1, 0)
                    pbpString$ = "*** PENALTY - OFF - ILLEGAL MOTION"
                    penaltyYds! = -5
                    Call AppendPenaltyYards(0)
                    flagOnPlay = 1

                Case 2 + teamRat_GAME(P1, 0) To 14 + teamRat_GAME(P1, 0)
                    pbpString$ = "*** PENALTY - OFF - HOLDING"
                    penaltyYds! = GetOffHoldingPenYds%
                    Call AppendPenaltyYards(0)
                    flagOnPlay = 1
                    isOffHold = 1

                Case 15 + teamRat_GAME(P1, 0) To 16 + teamRat_GAME(P1, 0)
                    pbpString$ = "*** PENALTY - OFF - TOO MANY MEN ON FIELD"
                    penaltyYds! = -5
                    Call AppendPenaltyYards(0)
                    flagOnPlay = 1

                Case 17 + teamRat_GAME(P1, 0) To 25 + teamRat_GAME(P1, 0)
                    If teamYears(impactTeam) >= 1940 Then
                        pbpString$ = "*** PENALTY - OFF - ILLEGAL BLOCK"
                        penaltyYds! = GetIllBlockPenYds%
                        isIllBlock = 1
                    Else
                        pbpString$ = "*** PENALTY - OFF - ILLEGAL MOTION"
                        penaltyYds! = -5
                    End If
                    Call AppendPenaltyYards(0)
                    flagOnPlay = 1

                Case 26 + teamRat_GAME(P1, 0) To 27 + teamRat_GAME(P1, 0)
                    'No special spot; using line of scrimmage instead
                    pbpString$ = "*** PENALTY - DEF - TOO MANY MEN ON FIELD"
                    penaltyYds! = 5
                    Call AppendPenaltyYards(0)
                    flagOnPlay = 1

                Case 28 + teamRat_GAME(P1, 0) + teamRat_GAME(D, 0) To 30 + teamRat_GAME(P1, 0) + teamRat_GAME(D, 0)
                    pbpString$ = "*** PENALTY - DEF - HOLDING"
                    If ruleOptType = 0 Then
                        penaltyYds! = 10
                    Else
                        autoFirst = 1
                        penaltyYds! = 5
                    End If

                    Call AppendPenaltyYards(autoFirst)
                    flagOnPlay = 1

                Case Else
                    Call ResolvePlayOutcome(playYdLine!, flagOnPlay, pendingFlag)
                    playResolved = 1

                    If ballFumbled = 1 Then
                        Call FumblePBP
                        GoTo 650
                    Else
                        'Evaluate outcome of play
                        'Resolve deadball / personal fouls
                        GoTo 3303
                    End If

            End Select

        Case 2
            'Pass Play

            Select Case penaltyRoll

                Case 1 To 16 + teamRat_GAME(P1, 0)
                    pbpString$ = "*** PENALTY - OFF - HOLDING"
                    penaltyYds! = GetOffHoldingPenYds%
                    Call AppendPenaltyYards(0)
                    flagOnPlay = 1
                    isOffHold = 1

                Case 17 + teamRat_GAME(P1, 0)
                    pbpString$ = "*** PENALTY - OFF - ILLEGAL MOTION"
                    penaltyYds! = -5
                    Call AppendPenaltyYards(0)
                    flagOnPlay = 1

                Case 18 + teamRat_GAME(P1, 0) To 21 + teamRat_GAME(P1, 0)
                    If teamYears(impactTeam) >= 1940 Then
                        pbpString$ = "*** PENALTY - OFF - ILLEGAL BLOCK"
                        penaltyYds! = GetIllBlockPenYds%
                        isIllBlock = 1
                    Else
                        pbpString$ = "*** PENALTY - OFF - ILLEGAL MOTION"
                        penaltyYds! = -5
                    End If
                    Call AppendPenaltyYards(0)
                    flagOnPlay = 1

                Case 22 + teamRat_GAME(P1, 0)
                    pbpString$ = "*** PENALTY - OFF - TOO MANY MEN ON FIELD"
                    penaltyYds! = -5
                    Call AppendPenaltyYards(0)
                    flagOnPlay = 1

                Case (23 + teamRat_GAME(P1, 0) + teamRat_GAME(D, 0)) To (26 + teamRat_GAME(P1, 0) + teamRat_GAME(D, 0))
                    If ruleOptType > 0 And teamYears(impactTeam) >= 1978 Then
                        pbpString$ = "*** PENALTY - DEF - ILLEGAL CONTACT"
                        autoFirst = 1
                        penaltyYds! = 5
                    Else
                        pbpString$ = "*** PENALTY - OFF - ILLEGAL MOTION"
                        penaltyYds! = -5
                    End If
                    Call AppendPenaltyYards(autoFirst)
                    flagOnPlay = 1

                Case 27 + teamRat_GAME(P1, 0) + teamRat_GAME(D, 0)
                    pbpString$ = "*** PENALTY - DEF - TOO MANY MEN ON FIELD"
                    penaltyYds! = 5
                    Call AppendPenaltyYards(0)
                    flagOnPlay = 1

                Case 28 + teamRat_GAME(P1, 0) + teamRat_GAME(D, 0) To 30 + teamRat_GAME(P1, 0) + teamRat_GAME(D, 0)
                    pbpString$ = "*** PENALTY - DEF - HOLDING"
                    If ruleOptType = 0 Then
                        penaltyYds! = 10
                    Else
                        autoFirst = 1
                        penaltyYds! = 5
                    End If

                    Call AppendPenaltyYards(autoFirst)
                    flagOnPlay = 1

                Case Else

                    Call ResolvePlayOutcome(playYdLine!, flagOnPlay, pendingFlag)
                    playResolved = 1

                    If ballFumbled = 1 Then
                        Call FumblePBP
                        GoTo 650
                    Else
                        'Evaluate outcome of play
                        'Resolve deadball / personal fouls
                        GoTo 3303
                    End If

            End Select

    End Select


    ' *** HOLDING PENALTY ***

    'Illegal block / offensive holding: is it enforced from the spot of the foul?
    If isOffHold = 1 Or isIllBlock = 1 Then

        If EnforceFromFoulSpot%(isOffHold, isIllBlock, (playType = 2 Or isSack = 1)) = 1 Then

            penaltyString$ = pbpString$

            'Spot penalty - randomly determine the "infraction point" for enforcing the penalty
            pbpString$ = "A FLAG WAS THROWN "

            If playType = 1 And isSack = 0 Then
                'Run Play - past scrimmage

                infracOffset! = Int(Rnd(1) * 5) + 1

                'Enforce no farther downfield than the basic spot:
                'the end of the run, or the line of scrimmage if the run gained nothing
                If ydsGained <= 0 Then
                    infracOffset! = 0
                Else
                    If infracOffset! > ydsGained Then
                        infracOffset! = ydsGained
                    End If
                End If

                ydLine = ydLine + infracOffset!

                If infracOffset! < 1 Then
                    pbpString$ = pbpString$ + "NEAR SCRIMMAGE."
                Else
                    pbpString$ = pbpString$ + "IN THE SECONDARY."
                End If

                Call PBP
            End If

            If playType = 2 Or isSack = 1 Then
                'Pass Play - behind scrimmage
                infracPoint = Int(Rnd(1) * 8) + 1
                ydLine = ydLine - infracPoint
                pbpString$ = pbpString$ + "IN THE BACKFIELD."
                infracOffset! = -infracPoint
                Call PBP
            End If

            pbpString$ = "LOOKS LIKE THE REFS ARE SPOTTING IT AT THE" + YardLineStr$(ydLine)
            Call PBP

            'Restore original penalty description
            pbpString$ = penaltyString$

        End If


    End If

    'Reset for next penalty
    isOffHold = 0
    isIllBlock = 0

    'Penalty during scrimmage play; ball can still be fumbled
    If flagOnPlay = 1 And pendingFlag = 0 And koPenalty = 0 And prPenalty = 0 And _
       (playType = 1 Or scoreX0 = 3) And playSegment < 4 And fumbPlayType >= 0 Then

        'Check for fumble - scrimmage play
        savedYdLine! = ydLine
        ydLine = evalYdLine!
        Call CheckFumble(fumbPlayType, ballFumbled)

        If ballFumbled = 1 Then
            'Save the foul information
            pendingPenYds! = penaltyYds!
            pendingPenString$ = pbpString$
            If pendingPenYds! > 0 Then
                pendingFoulTeam = D
            Else
                pendingFoulTeam = P1
            End If

            'Resolve the play but don't compile stats yet
            deferCompile = 1
            Call ResolvePlayOutcome(playYdLine!, flagOnPlay, pendingFlag)
            playResolved = 1

            pendingFlag = 1
            ballFumbled = 1

            Call FumblePBP
            GoTo 650
        End If

        'No fumble? Put the ball back where it was
        ydLine = savedYdLine!

    End If

    HANDLEPENALTY:
    prevPlayPenaltyAcc = 0
    penAccepted = 0

    If autoPlay <> 1 Or playerMode <> 2 And whistle& And sndOpt = 1 Then
        _SndPlay whistle&
    End If

    'Choice for Penalty
    If flagOnPlay = 1 Or scorePenaltyType > 0 Then
        If penaltyString$ = "" Then
            penaltyString$ = pbpString$
        End If
        pbpString$ = penaltyString$
    End If

    penaltyString$ = ""

    'Check penalty on scoring play
    'Run play or completed pass (clock not stopped = incomplete)
    If flagOnPlay = 1 And IsTouchdown(playYdLine!) And (playType = 1 Or (playType = 2 And playSegment < 4)) Then
        tdPenalty = 1
        scorePenaltyType = playType
        'Let user know it's a TD first
        GoTo 3200
    End If

    If koPenalty = 1 Then

        Call KOPenaltyChoice(penAccepted, isOffsides)

        If penAccepted = 2 Then

            'Make sure to trigger that the play result is wiped out
            pendingScore = 0

            playResultTD = 0
            playResultSafety = 0

            'Rekick: the return never counted, so undo what it recorded
            If kickRetCredited = 1 Then
                gameStatsPlayer(receivingTeam, kickRetIdx, 14) = gameStatsPlayer(receivingTeam, kickRetIdx, 14) - 1
                gameStatsPlayer(receivingTeam, kickRetIdx, 15) = gameStatsPlayer(receivingTeam, kickRetIdx, 15) - kickRetYdsCredited!
                gameLongKRYds(receivingTeam, kickRetIdx) = kickPrevLongYds
                gameLongKRTD$(receivingTeam, kickRetIdx) = kickPrevLongTD$
            End If

            If ballFumbled >= 1 Then
                gameStatsTeam(receivingTeam, 9) = gameStatsTeam(receivingTeam, 9) - 1
            End If

            If ballFumbled = 2 Then
                gameStatsTeam(receivingTeam, 10) = gameStatsTeam(receivingTeam, 10) - 1
            End If

            'Restore possession to kicking team
            'Re-kick - bypass enforcement on return
            pbpString$ = "PENALTY ACCEPTED"
            Call PBP

            pbpString$ = gameTeams$(kickingTeam) + " WILL RE-KICK"
            Call PBP

            'Since kicking team is D, yardage
            'needs enforced the opposite direction
            penaltyYds! = 0 - penaltyYds!

            If ballFumbled = 2 Then
                'Kicking team has ball from the fumble recovery
                If isOT = 1 And overtimeOpt >= 6 Then
                    nbrPossOT(P1) = otPossBeforeSwap
                End If
                ballFumbled = 0
            Else
                Call CHANGEPOSS
            End If

            If isOffsides = 1 Then
                isOffsides = 0
            End If

            Call KickoffLine(1, 0)

            Call SETSCREEN

            flagOnPlay = 0
            koPenalty = 0

            GoTo 340

        End If

    Else

        'Rushing / Passing TD
        If tdPenalty = 1 And penaltyYds! >= 15 And (ruleOptType > 0 Or (ruleOptType = 0 And perFoulCall = 1)) And scorePenaltyType <= 2 Then

            Call PBP

            tdPenalty = 0
            perFoulCall = 0
            scorePenaltyType = 0

            'Prompt when to apply penalty
            Call PenaltyOnScore(applyOnKO)

            If applyOnKO = 0 Then
                'Apply penalty on PAT
                applyOnConv = 1
                convPenYds! = penaltyYds!
                convPenGoalCap = 0
            End If

            'Choice has been made; no need to worry
            'about any other penalties
            pendingFlag = 0

            'Resolve PAT
            pendingScore = 1
            GoTo 3200

        Else
            'All other penalties - usual choices
            Call PenaltyChoice(penAccepted, autoFirst, scorePenaltyType)

            If IsTouchdown(playYdLine!) And penAccepted = 0 Then
                'Penalty declined: the touchdown stands
                'It was already announced before the penalty decision
                pendingScore = 1
                GoTo 3200
            End If

        End If

    End If

    If penAccepted = 1 Or autoAccept = 1 Then

        convIntPending = 0
        deferCompile = 0
        pendingScore = 0
        penAccepted = 0
        prevPlayPenaltyAcc = 1

        playResultTD = 0
        playResultSafety = 0

        'Accept the Penalty
        If ruleOptType = 0 And ruleOptColl = 0 Then
            'College Pre-1968
            playSegment = 1
        Else
            If playSegment <> 4 And deadBall = 0 Then
                playSegment = 5
            End If
        End If

        If autoAccept = 1 Then
            autoAccept = 0
        Else
            pbpString$ = "PENALTY ACCEPTED"
            Call PBP
        End If

        'Conv attempt - keep penalty yards
        'to help build new ball position
        If convState <> -2 Then
            convPenYds! = penaltyYds!
            convPenGoalCap = spotFoul
        End If

        'Field Goal
        If playCall = 20 Then

            'Wipe out the field goal attempt
            gameStatsPlayer(P1, 4 + activeKicker(P1) * 4, 17) = gameStatsPlayer(P1, 4 + activeKicker(P1) * 4, 17) - 1

            If fgGood = 1 Then
                'Remove successful field goal attempt
                gameStatsPlayer(P1, 3 + activeKicker(P1) * 4, 17) = gameStatsPlayer(P1, 3 + activeKicker(P1) * 4, 17) - 1
                score(P1, 0) = score(P1, 0) - 3
                score(P1, quarter) = score(P1, quarter) - 3
            End If

            'Restore the snap's down and distance (a made kick sets 1st and 10)
            currDown = evalDown
            ydsToFirst = snapYdsToFirst!

        End If

        'Penalty on score
        If scorePenaltyType > 0 Then

            'Rollback any stats from the play
            Select Case scorePenaltyType

                Case 1, 2
                    'Stats have not been "compiled" yet
                    'So there is no need to remove anything
                    'from the record

                Case 3
                    ' ** Kick Return **
                    'Remove TD
                    gameStatsPlayer(P1, kickRetIdx, 16) = gameStatsPlayer(P1, kickRetIdx, 16) - 1
                    If gameLongKRTD$(P1, kickRetIdx) = "t" Then
                        gameLongKRTD$(P1, kickRetIdx) = ""
                    End If

                    'Remove all yards gained
                    returnYds = gameStatsPlayer(P1, kickRetIdx, 15)
                    gameStatsPlayer(P1, kickRetIdx, 15) = gameStatsPlayer(P1, kickRetIdx, 15) - ydsGained
                    returnYds = gameStatsPlayer(P1, kickRetIdx, 15)

                    'Penalty on return team
                    If penaltyYds! < 0 Then
                        'Drive starts at spot of foul
                        ydLine = foulLine
                        kickEnforceYdLine! = foulLine
                    End If

                    'Adjust ydsGained
                    ydsGained = foulLine - (100 - ydsGained)

                    'Record gain from spot of foul
                    gameStatsPlayer(P1, kickRetIdx, 15) = gameStatsPlayer(P1, kickRetIdx, 15) + ydsGained
                    returnYds = gameStatsPlayer(P1, kickRetIdx, 15)

                Case 4
                    ' ** Punt Return **
                    'Remove TD
                    gameStatsPlayer(P1, I1 + 3, 16) = gameStatsPlayer(P1, I1 + 3, 16) - 1
                    If gameLongPRTD$(P1, I1) = "t" Then
                        gameLongPRTD$(P1, I1) = ""
                    End If

                    'Remove all yards gained
                    returnYds = gameStatsPlayer(P1, I1 + 3, 15)
                    gameStatsPlayer(P1, I1 + 3, 15) = gameStatsPlayer(P1, I1 + 3, 15) - ydsGained
                    returnYds = gameStatsPlayer(P1, I1 + 3, 15)

                    'Drive starts at spot of foul
                    ydLine = foulLine

                    'Adjust ydsGained
                    ydsGained = foulLine - (100 - ydsGained)

                    'Record gain from spot of foul
                    gameStatsPlayer(P1, I1 + 3, 15) = gameStatsPlayer(P1, I1 + 3, 15) + ydsGained
                    returnYds = gameStatsPlayer(P1, I1 + 3, 15)

            End Select

            scorePenaltyType = 0
            'playSegment = 0

        End If

        'This is only set for returns to let us assess foul from spot
        If foulLine > 0 Then
            '-- This line would spot the ball where the flag was
            'ydLine = foulLine
            foulLine = 0
        End If

        If playResolved = 1 Then

            'Play hasn't been checked for TD yet

            'Penalty accepted on fumble play;
            'results are wiped out, so fumble doesn't count
            If ballFumbled > 0 Then
                gameStatsTeam(fumbTeam, 9) = gameStatsTeam(fumbTeam, 9) - 1
            End If

            'Penalty accepted after a defensive fumble recovery
            'Cancel the turnover and restore the pre-snap state
            If ballFumbled = 2 Then

                'Restore possession
                Call CHANGEPOSS

                'Possession count for overtime
                If isOT = 1 And overtimeOpt >= 6 Then
                    nbrPossOT(D) = otPossBeforeSwap
                End If

                'Strike fumble from the record
                gameStatsTeam(P1, 10) = gameStatsTeam(P1, 10) - 1

                'Fix penalty sign
                penaltyYds! = -penaltyYds!

                'Restore state
                ydLine = evalYdLine! + ydsGained
                ydsToFirst = snapYdsToFirst! - ydsGained
                currDown = evalDown + 1
                ballFumbled = 0

            End If

            'Penalty accepted on an interception play (before the return)
            'Cancel the turnover and restore the pre-snap state
            If intFoulPending = 1 And intRetPenalty = 0 Then

                'Restore possession
                Call CHANGEPOSS

                'Possession count for overtime
                If isOT = 1 And overtimeOpt >= 6 Then
                    nbrPossOT(D) = otPossBeforeInt
                End If

                'Undo stats for interception
                'Defensive INT's / return yards
                gameInts(D, intDefPlayer, 0) = gameInts(D, intDefPlayer, 0) - 1
                gameInts(D, intDefPlayer, 1) = gameInts(D, intDefPlayer, 1) - intRetYdsCredited!

                If intRetTDCredited = 1 Then
                    gameInts(D, intDefPlayer, 2) = gameInts(D, intDefPlayer, 2) - 1
                End If

                gameLongInt(D, intDefPlayer) = intPrevLongYds
                gameLongIntTD$(D, intDefPlayer) = intPrevLongTD$

                'Team Pass Att's / INT's
                gameStatsTeam(P1, 3) = gameStatsTeam(P1, 3) - 1
                gameStatsTeam(P1, 5) = gameStatsTeam(P1, 5) - 1

                'QB Pass Att's / INT's
                'not credited on a flea flicker
                If intQBCredited = 1 Then
                    gameStatsPlayer(P1, I1, 9) = gameStatsPlayer(P1, I1, 9) - 1
                    gameStatsPlayer(P1, I1, 11) = gameStatsPlayer(P1, I1, 11) - 1
                End If

                'Fix penalty sign
                penaltyYds! = -penaltyYds!

                'Restore state
                ydsGained = 0
                ydLine = evalYdLine!
                ydsToFirst = snapYdsToFirst!
                currDown = evalDown + 1
                intFoulPending = 0
                intOnPlay = 0

            End If

            'Rewind ydLine / ydsToFirst for evaluation
            If postPlayFoul = 1 Then
                'Foul after the play: the play and the down count, and the ball stays where the play ended
            Else
                'Rewind ydLine / ydsToFirst for evaluation
                If spotFromGain = 0 And spotFoul = 0 Then
                    ydLine = ydLine - ydsGained
                    ydsToFirst = snapYdsToFirst!
                ElseIf spotFromGain = 1 And penaltyYds! < 0 Then
                    'Offensive foul enforced from the end of the play: the down is replayed,
                    'and the line to gain is still the original one
                    ydsToFirst = snapYdsToFirst! - ydsGained
                End If

                currDown = evalDown
            End If

            playResolved = 0

        End If

        'Holding / illegal block at the foul spot:
        'moving the ball also changes the distance to the line to gain
        If infracOffset! <> 0 Then
            'Fumble play rewind to the snap spot, so move to the foul spot
            If ballFumbled > 0 Then ydLine = ydLine + infracOffset!
            ydsToFirst = ydsToFirst - infracOffset!
        End If

        'Punt: kicking team fouled during the return, then recovered the fumble.
        'The receiving team accepted, so it keeps the ball (the foul came before
        'the kicking team gained possession).
        If prPenalty = 1 And ballFumbled = 2 And penaltyYds! < 0 Then

            'Restore receiving team
            Call CHANGEPOSS

            'Remove fumble
            gameStatsTeam(P1, 10) = gameStatsTeam(P1, 10) - 1

            If isOT = 1 And overtimeOpt >= 6 Then
                nbrPossOT(D) = otPossBeforeSwap
            End If

            'Back to the return as it ended, in the receiving team's frame
            ydLine = kickPendingRetEndYL!
            isRetBase = kickPendingIsRetBase
            kickEnforceYdLine! = kickPendingEnforceYdLine!
            penaltyYds! = -penaltyYds! 'foul on the kicking team, now D
            currDown = 1
            ballFumbled = 0
        End If

        'Kicking team recovered fumble
        'swap frame of reference for penalty yards
        If koPenalty = 1 And ballFumbled = 2 Then
            penaltyYds! = -penaltyYds!
        End If

        'Punt or blocked kick with a pre-snap free-play foul
        'If accepted, the kick never happened
        If kickPending = 1 Then
            kickPending = 0
            pendingFlag = 0

            If playCall = 19 Then
                Call PuntStatsRestore
            Else
                If isOT = 1 And overtimeOpt >= 6 Then
                    'Blocked field goal attempt was undone earlier
                    nbrPossOT(1 - snapP1) = otPossBeforeSwap
                End If
            End If

            'The kicking team has the ball again, back at the snap
            Call CHANGEPOSS
            ydLine = evalYdLine!
            ydsToFirst = snapYdsToFirst!
            currDown = evalDown
            ydsGained = 0

            'Back to the punting team's frame for enforcement
            penaltyYds! = -penaltyYds!
        End If

        'Return-team foul enforced behind the end of the return:
        'the returner is only credited up to the enforcement spot
        If (koPenalty = 1 Or prPenalty = 1) And isRetBase = 1 And penaltyYds! < 0 And P1 = receivingTeam Then

            'Spot the ball where the return ended (with a fumble, this holds the spot befor)
            retEnd! = ydLine

            If ballFumbled > 0 Then
                retEnd! = kickPendingRetEndYL!
            End If

            trimYds! = retEnd! - kickEnforceYdLine!

            If trimYds! > 0 Then
                If koPenalty = 1 Then
                    gameStatsPlayer(receivingTeam, kickRetIdx, 15) = gameStatsPlayer(receivingTeam, kickRetIdx, 15) - trimYds!
                    If gameLongKRYds(receivingTeam, kickRetIdx) > kickPrevLongYds Then
                        'This return set the longest: restore it
                        gameLongKRYds(receivingTeam, kickRetIdx) = gameLongKRYds(receivingTeam, kickRetIdx) - trimYds!
                        If gameLongKRYds(receivingTeam, kickRetIdx) < kickPrevLongYds Then
                            gameLongKRYds(receivingTeam, kickRetIdx) = kickPrevLongYds
                        End If
                    End If
                Else
                    gameStatsPlayer(receivingTeam, puntRetIdx + 3, 15) = gameStatsPlayer(receivingTeam, puntRetIdx + 3, 15) - trimYds!
                    If gameLongPRYds(receivingTeam, puntRetIdx) > kickPrevLongYds Then
                        gameLongPRYds(receivingTeam, puntRetIdx) = gameLongPRYds(receivingTeam, puntRetIdx) - trimYds!
                        If gameLongPRYds(receivingTeam, puntRetIdx) < kickPrevLongYds Then
                            gameLongPRYds(receivingTeam, puntRetIdx) = kickPrevLongYds
                        End If
                    End If
                End If
            End If

        End If

        ' *** RESOLVE PENALTY DECISION **
        If penaltyYds! > 0 Then

            defPenThisPlay = 1

            'Penalty on Defense
            Call PenaltyCharge(D, penaltyYds!)

            'Goal to go after a kickoff penalty (possible after a fumble return)
            If koPenalty = 1 And ydLine >= (90 - YDS_TOLERANCE!) Then
                ydsToFirst = 100 - ydLine
            End If

            koPenalty = 0
            prPenalty = 0

            'Half / OT can't end on defensive penalty
            If (quarter = 2 Or quarter >= 4) And gameClock! <= 0 Then
                timePoss(P1) = timePoss(P1) - (1 - gameClock!)
                gameClock! = 1
            End If

            'Penalty prior to PAT or conversion
            If endZone >= 1 Or convState = -1 Then

                'Undo the score if the conversion was made before the penalty
                '(this means we're attempting again)
                '(has the attempt been removed?)
                If convState = 1 Then

                    If endZone = 1 Then
                        score(P1, quarter) = score(P1, quarter) - 2
                        score(P1, 0) = score(P1, 0) - 2
                    End If

                    If endZone = 2 Then
                        score(P1, quarter) = score(P1, quarter) - 1
                        score(P1, 0) = score(P1, 0) - 1
                    End If

                End If

                Call SETSCREEN

                'No longer evaluating PAT play / penalty
                endZone = 0

                'Team gets new conversion choice
                GoTo PointsAfterTD

            End If

            'Penalty during PAT
            If convState >= 0 And playSegment = 4 Then

                If patGood = 1 Then

                    applyOnKO = 0
                    penaltyYds! = convPenYds!

                    'Made try - enforce on conversion or kickoff
                    Call PenaltyOnScore(applyOnKO)

                    If applyOnKO = 1 Then
                        'Keep the point, enforce on kickoff (unchanged)
                        convState = -2
                        GoTo PostConversion
                    Else
                        'Retry - made point comes off and we start again
                        gameStatsPlayer(P1, 5 + activeKicker(P1) * 4, 17) = gameStatsPlayer(P1, 5 + activeKicker(P1) * 4, 17) - 1 'make
                        gameStatsPlayer(P1, 6 + activeKicker(P1) * 4, 17) = gameStatsPlayer(P1, 6 + activeKicker(P1) * 4, 17) - 1 'attempt
                        score(P1, quarter) = score(P1, quarter) - 1
                        score(P1, 0) = score(P1, 0) - 1

                        Call SETSCREEN

                        'Don't ask for chocie again
                        prevPlayPenaltyAcc = 0

                        applyOnConv = 1
                        GoTo PointsAfterTD
                    End If

                    'Enforce on kickoff
                    applyOnKO = 1
                    convState = -2
                    GoTo PostConversion
                Else
                    'Retry / enforce yardage
                    GoTo PointsAfterTD
                End If

            End If

        Else
            3326 '
            'Penalty on Offense
            Call PenaltyCharge(P1, penaltyYds!)

            'NFL: a dead-ball foul by the offense after a first down,
            'results in 1st and 10 after enforcement (14-4-9 Item 1)
            If postPlayFoul = 1 And ruleOptType > 0 And currDown = 1 Then
                ydsToFirst = 10
            End If

            'Goal to go after a kickoff penalty (possible after a fumble return)
            If koPenalty = 1 And ydLine >= (90 - YDS_TOLERANCE!) Then
                ydsToFirst = 100 - ydLine
            End If

            koPenalty = 0
            prPenalty = 0

            'Penalty accepted on PAT, or conversion hasn't happened
            If endZone >= 1 Or convState = -1 Then

                'No longer evaluating PAT play / penalty
                If endZone = 2 Then
                    'Wipe out the PAT
                    gameStatsPlayer(P1, 5 + activeKicker(P1) * 4, 17) = gameStatsPlayer(P1, 5 + activeKicker(P1) * 4, 17) - 1
                End If

                'Undo the score if the conversion was made before the penalty
                '(this means we're attempting again)
                If convState = 1 Then

                    If endZone = 1 Then
                        score(P1, quarter) = score(P1, quarter) - 2
                        score(P1, 0) = score(P1, 0) - 2
                    End If

                    If endZone = 2 Then
                        score(P1, quarter) = score(P1, quarter) - 1
                        score(P1, 0) = score(P1, 0) - 1
                    End If

                    'remove conversion from score matrix
                    scoringPlays(nbrScores, 4) = scoringPlays(nbrScores, 4) - 1

                End If

                Call SETSCREEN

                'No longer evaluating PAT play / penalty
                endZone = 0

                GoTo PointsAfterTD

            End If

        End If

        If ydsToFirst < YDS_TOLERANCE! Or autoFirst = 1 Then
            Call FirstDownAfterPlay
            autoFirst = 0
        End If

        If loseDown = 1 Then

            loseDown = 0
            currDown = currDown + 1

            If currDown > 4 Then
                'Loss of down on 4th = turnover
                If isOT = 1 And overtimeOpt >= 6 Then
                    nbrPossOT(D) = 1
                End If
                Call TurnoverOnDowns
                GoSub 3900
                GoTo CheckPoss_OT

            End If

        End If

    Else

        pbpString$ = "PENALTY DECLINED"
        Call PBP

        If kickPending = 1 Then
            kickPending = 0
            pendingFlag = 0
            If IsTouchdown(ydLine) Or playContext = 6 Then
                GoTo 3200
            End If
            GoTo CheckPoss_OT
        End If

        'Store kick / punt / penalty status before clearing it
        If koPenalty = 1 Or prPenalty = 1 Then
            kickRetDecline = 1
        Else
            kickRetDecline = 0
        End If

        koPenalty = 0
        isRetBase = 0
        penaltyYds! = 0

        If infracOffset! <> 0 And ballFumbled = 0 Then
            ydLine = ydLine - infracOffset!
        End If

        'Penalty on score
        If scorePenaltyType > 0 Then

            scorePenaltyType = 0
            pendingFlag = 0

            'Touchdown stands; it was already announced before the penalty decision
            pendingScore = 1

            pbpString$ = "THE TOUCHDOWN WILL STAND!"
            Call PBP

            'Touchdown stands
            GoTo 3200

        End If

        'Live ball penalty declined;
        'play stands - resume flow
        If pendingFlag = 1 Then

            'Field Goal
            If playCall = 20 Then

                'Don't compile stats / resolve here
                'Go back to resolving result
                If fgGood = 1 Then
                    GoTo ResolveMadeFG
                Else
                    GoTo ResolveMissedFG
                End If
            End If

            'Extra point: the kick's result stands
            If endZone = 2 Then
                pendingFlag = 0
                GoTo PostConversion
            End If

            If playResultTD = 1 Then
                pendingFlag = 0

                'Touchdown was already announced before the flag was decided
                pendingScore = 1

                pbpString$ = "THE TOUCHDOWN WILL STAND!"
                Call PBP

                GoTo 3200
            End If

            If playResultSafety = 1 Then
                pendingFlag = 0
                GoTo 3250
            End If

        End If

        'Kick or punt return foul declined on a fumble return that scored
        If kickRetDecline = 1 Then

            If playResultTD = 1 Then
                flagOnPlay = 0
                GoTo 3200
            End If
            If playResultSafety = 1 Then
                flagOnPlay = 0
                GoTo 3250
            End If
        End If

        '2-point try intercepted: foul declined, so finish the interception result
        If convIntPending = 1 Then
            convIntPending = 0
            pendingFlag = 0
            GoTo Conv2PtIntResume
        End If

        'Record stats for play (rush/pass) since result will now count
        If deferCompile = 0 Then
            Call COMPILER
        Else
            Call CompileFumbleStats
            deferCompile = 0
        End If

        'Penalty declined during conversion window
        If convState > -2 Then
            endZone = 0
            convState = -2
            GoTo PostConversion
        End If

        autoFirst = 0

        'Proceed with recording yards, etc.
        If kickRetDecline = 1 Then
            'Kick/punt return penalty declined; return stands as it ended
            'team with ball has a new set of downs
            currDown = 1
            ydsToFirst = 10
            If ydLine >= (90 - YDS_TOLERANCE!) Then
                ydsToFirst = 100 - ydLine
            End If
            playResolved = 0

        Else

            If playResolved = 0 Then
                'In the case of a kick return (context = 3),
                'the ball has already been advanced.
                If playContext <> 3 Then
                    ydLine = ydLine + ydsGained
                End If
                ydsToFirst = ydsToFirst - ydsGained
                currDown = currDown + 1
            Else
                playResolved = 0
            End If
        End If

        If currDown = 3 Then
            thirdDownAtt(P1) = thirdDownAtt(P1) + 1
        End If

        'If clock not stopped and play is live, go back to huddle
        If playSegment < 4 Or (playSegment > 5 And playSegment < 8) And deadBall = 0 Then
            playSegment = 1
        End If

        'Since possession hasn't changed for the punt return yet,
        'the kicking team will end up having the ball when declined.
        'Here, we change it back
        If isFCPuntInt = 1 Then
            Call CHANGEPOSS
            'A turnover on downs will swap
            'yardline for us, but isn't aware
            'of the possession change
            If currDown > 4 Then
                ydLine = 100 - ydLine
            End If
        End If

        If ydsToFirst < YDS_TOLERANCE! Then

            Call FirstDownAfterPlay

        Else

            If currDown > 4 Then

                'Update possession for DEF
                If isOT = 1 And overtimeOpt >= 6 Then
                    nbrPossOT(D) = 1
                End If
                pbpString$ = "THEY FAIL TO CONVERT THE PLAY. " + gameTeams$(D) + " WILL TAKE OVER."
                Call PBP
                Call TurnoverOnDowns
                GoSub 3900
                GoTo CheckPoss_OT

            End If

        End If

    End If

    If playSegment = 4 Then
        'End of Pass Play / Down
        'Assess for personal fouls
        GoTo 3303
    Else
        'Move on to next play
        GoSub 3900
        GoTo 700
    End If


    '--------------------
    ' End Of Quarter
    '--------------------

    3360 '
    gameClock! = 0
    Call StatusBoard

    quarter = quarter + 1

    If quarter = 3 Or quarter >= 5 Then
        'End of half = new possession
        kickoffDue = 0
    End If

    'Crosswind 10-30% chance
    xwindChance = Int(Rnd(1) * 21) + 10

    If d100% <= xwindChance Then
        climate(0) = 2
    Else
        climate(0) = WindFavoredTeam(windScreenDir, quarter)
    End If

    gameOver = 0

    'quarter - 1 = previous quarter
    'We've already incremented it
    Select Case quarter - 1

        Case 1, 3
            'quarter = 2 / 4
            'End of 1st / 3rd Quarter
            gameClock! = 900

            Call StatusBoard
            pbpString$ = "END OF QUARTER"
            Call PBP

            GoTo 700

        Case 2
            'quarter = 2 / 4
            'Half Time
            gameClock! = 900

            Call StatusBoard
            pbpString$ = "HALF TIME"
            Call PBP
            warningTime = 0
            playTimeCharged! = 0

            Call HALFSTART
            Call GetKeyWhenNoDelay
            halfTime = 1

            Do
                Color 15, 0
                Call BOXOPTIONS(0)

                'Reset option for next call
                If X <> 0 Then X = 0

                Color 15, 0
                Cls

                If Not (autoPlay = 1 And playerMode = 2) Then

                    Do
                        'Using Home Team's color for the box
                        Call TEAMBOX(1, 1)
                        pbpString$ = "DISPLAY STATS AGAIN? (Y/N)"
                        Locate 7, (80 - Len(pbpString$)) / 2
                        Print pbpString$
                        I$ = GetKeyPress$
                        Color 15, 0
                    Loop Until UCase$(I$) = "Y" Or UCase$(I$) = "N"

                End If

            Loop Until UCase$(I$) = "N" Or (autoPlay = 1 And playerMode = 2)

            GoTo 850

        Case Else
            'End of 4th Quarter / Overtime

            3364 '
            afterConv = 0

            'Check overtime score
            gameOver = 0

            'If isOT = 0 And quarter = 5 And (score(0, 0) <> score(1, 0) Or overtimeOpt = 0) Then
            If isOT = 0 And quarter = 5 And _
                ((overtimeOpt > 0 And score(0, 0) <> score(1, 0)) Or (overtimeOpt = 0)) Then

                'Regular Game, Not Tied | Tied Game with no overtime
                gameOver = 1

            Else

                'Single quarter overtime | Sudden Death - quarter finished
                If (overtimeOpt = 1 Or overtimeOpt = 2) And (quarter = 6 And gameClock! = 0) Then
                    gameOver = 1
                End If

                'Sudden Death, Score Not Tied
                If overtimeOpt = 2 And score(0, 0) <> score(1, 0) Then
                    gameOver = 1
                End If

                'NCAA | Modified Sudden Death (Reg)
                'Both Teams Have Possession, Not Tied
                If ((overtimeOpt >= 3 And overtimeOpt <= 7) And score(0, 0) <> score(1, 0) And (nbrPossOT(0) = 1 And nbrPossOT(1) = 1 Or nbrPossOT(0) = 0 And nbrPossOT(1) = 0)) Then
                    gameOver = 1
                End If

                'Modified Sudden Death (Postseason):
                'Both Teams Have Possession And At Least 1 Has TD Or Score
                If overtimeOpt = 8 And score(0, 0) <> score(1, 0) And ((otTDs(P1) And nbrPossOT(0) = 1 And nbrPossOT(1) = 1) Or (otTDs(P1) = 0 And nbrPossOT(0) = 1 And nbrPossOT(1) = 1)) Then
                    gameOver = 1
                End If

            End If

            If gameOver = 1 Then

                'Game ends after quarter;
                If isOT = 0 Then 'Or overtimeOpt = 1 Then
                    'restore actual quarter #
                    quarter = quarter - 1
                End If

            Else

                Select Case overtimeOpt

                    Case 1
                        'Sudden Death 1 Quarter
                        'Overtime with quarters
                        isOT = 1
                        I$ = "Y"
                        gameClock! = 900

                    Case 2
                        'Sudden Death to Win
                        'Overtime with quarters
                        isOT = 1
                        I$ = "Y"

                        'We have to keep the game clock going
                        'It isn't perfect, but it works
                        'I've seen the clock down to 2 or 3 mins
                        'before getting reset
                        If gameClock! = 0 Then
                            gameClock! = 900
                        End If

                    Case 3 To 5
                        'College Rules
                        'Overtime with quarters
                        isOT = 1
                        I$ = "N"

                        'We won't print this but if it's a 0 value,
                        'we'll end up right back here.
                        gameClock! = 900

                        'In early years of adoption, the tiebreaker started each
                        'possession on the opponent's 15 (per a Christian Science
                        'Monitor report), and was moved to the 25 in 1985 (per
                        'NCAA News 9/30/1996);
                        'Before 1996, it was used only in championships and adopted
                        'by some I-AA/II/III conferences.
                        If overtimeOpt = 3 And ((ruleOptType = 0 And ruleOptColl <= 3) Or _
                            (ruleOptType <> 0 And teamYears(impactTeam) < 1985)) Then
                            '1st and 10 from the 15
                            ydLine = 85
                        Else
                            '1st and 10 from the 25
                            ydLine = 75
                        End If

                        ydsToScore = 100 - ydLine

                        '1st and 10 from the 25
                        ydLine = 75
                        ydsToScore = 25

                        currDown = 1
                        ydsToFirst = 10

                        'A new overtime period starts when neither team has had the ball
                        '(start of overtime) or both have (end of the previous period)
                        If nbrPossOT(0) = nbrPossOT(1) Then

                            If nbrPossOT(0) = 1 Then
                                'Next overtime period
                                quarter = quarter + 1
                            Else
                                'Start of overtime: the only coin toss
                                Call CoinToss
                            End If

                            'One timeout per team each overtime period
                            timeouts(0) = 1
                            timeouts(1) = 1
                            Call StatusBoard

                            'Choices for this period: who attacks first and which end
                            Call OTPeriodChoices

                            Erase nbrPossOT
                            nbrPossOT(P1) = 1

                        ElseIf nbrPossOT(0) = 1 Then

                            'Second possession of the period
                            nbrPossOT(1) = 1
                            P1 = 1
                            D = 0
                            If score(P1, 0) > score(D, 0) Then 3364

                        Else

                            'Second possession of the period
                            nbrPossOT(0) = 1
                            P1 = 0
                            D = 1
                            If score(P1, 0) > score(D, 0) Then 3364

                        End If

                        'Both possessions in a period attack the same end, so the wind
                        'favors whichever team is on offense (downwind end) or defense
                        '(upwind end); a crosswind stays a crosswind
                        If climate(0) <> 2 Then
                            If otEndDir = windScreenDir Then
                                climate(0) = P1
                            Else
                                climate(0) = D
                            End If
                        End If

                        Call SETSCREEN

                        'College Overtime, 2019+
                        If (quarter >= 9 And overtimeOpt = 4) Or (quarter >= 7 And overtimeOpt = 5) Then
                            'No more drives from the 25
                            'Alternating 2-point conversion
                            GoTo PointsAfterTD
                        Else
                            GoTo 700
                        End If

                    Case 6, 7
                        'Sudden Death Modified - Regular Season

                        'Overtime with quarters
                        isOT = 1
                        I$ = "Y"

                        'If this is the start of overtime
                        If nbrPossOT(0) = 0 And nbrPossOT(1) = 0 Then
                            gameClock! = 900
                        End If

                        'If other team has had possession,
                        'but we (P1/Off) are ahead
                        If nbrPossOT(D) = 1 And score(P1, 0) > score(D, 0) Then
                            GoTo 3364
                        End If

                        If gameClock! = 0 Then
                            'End after 1 period
                            I$ = "N"
                        Else
                            'Keep on playing!
                            If nbrPossOT(0) = 1 Or nbrPossOT(1) = 1 Then
                                GoTo 700
                            End If
                        End If

                    Case 8
                        'Sudden Death Modified - Post Season

                        'Overtime with quarters
                        isOT = 1
                        I$ = "Y"

                        If gameClock! = 0 Then

                            'More periods!
                            gameClock! = 900

                        Else

                            'If opponent has had the ball and are ahead
                            'Then the game is over
                            If nbrPossOT(D) = 1 And (score(D, 0) > score(P, 0)) Then
                                GoTo 3364
                            End If

                            'If we have a TD
                            If otTDs(P1) = 1 Then

                                'If opp hasn't had the ball, but we
                                'just scored, they get a kickoff
                                If nbrPossOT(D) = 0 And score(P1, 0) <> score(D, 0) Then

                                    'They're likely going to get the ball
                                    nbrPossOT(D) = 1

                                    currDown = 1
                                    ydsToFirst = 10

                                    Call KickoffLine(applyOnKO, 0)

                                    'Wait for keypress to start the kickoff
                                    If Not (playerMode = 2) Then
                                        pbpString$ = "PRESS ANY KEY FOR KICKOFF"
                                        Call PBP
                                        I$ = GetKeyPress$
                                    End If

                                    GoTo 340

                                End If

                            Else

                                'Turnover on Downs

                                'We have had the ball, but haven't scored a TD
                                'If opponent hasn't had the ball,
                                'they are about to get it
                                If nbrPossOT(P1) = 1 Then 'And nbrPossOT(D) = 0 Then
                                    nbrPossOT(D) = 1
                                    GoTo 700
                                End If

                            End If

                        End If

                End Select

                'Overtime with Quarters
                If UCase$(I$) = "Y" Then

                    If quarter = 5 Then

                        isOT = 1

                        Call HALFSTART

                        If overtimeOpt = 7 Then

                            '2 timeout for each team
                            timeouts(0) = 2
                            timeouts(1) = 2

                            'Set clock to 10 minutes, not 15
                            gameClock! = 600
                        Else
                            gameClock! = 900
                        End If

                        Call StatusBoard

                        Call CoinToss

                        P1 = winTeam
                        D = 1 - winTeam

                        Call KickoffChoices(0)

                        'Assign possession for receiving team
                        If overtimeOpt >= 1 Then
                            nbrPossOT(D) = 1
                        End If

                        Call KickoffLine(applyOnKO, 0)
                        GoTo 340

                    Else

                        'Multiple Quarters
                        isOT = 1

                        'Sudden Death Postseason
                        'EVERY Quarter
                        If overtimeOpt = 2 Then
                            'Just switch sides of the field
                            winTeam = 1 - winTeam

                            GoTo 700

                        End If

                        'Mod SD Postseason - "3rd Quarter" OT
                        If overtimeOpt = 8 And (quarter Mod 4 = 3) Then

                            'Modified Sudden Death
                            Call HALFSTART
                            Call SETSCREEN
                            GoTo 340

                        End If

                        'NCAA - Alternating Possessions
                        'Each such alternate is an "OT" quarter
                        If overtimeOpt >= 3 And overtimeOpt <= 5 Then

                            timeouts(0) = 1
                            timeouts(1) = 1

                            GoTo 700

                        End If

                    End If

                Else

                    'Since this increases at end of quarter,
                    'we need to decrease
                    quarter = quarter - 1
                    gameOver = 1

                End If

            End If

    End Select

    'Check if game is over
    If gameOver = 1 Then

        gameClock! = 0
        Call StatusBoard

        pbpString$ = "END OF GAME"
        Call PBP

        Call GetKeyWhenNoDelay

    Else

        Call StatusBoard
        Call SetChainMarker

    End If

    850 '
    Call TICKERUPDATE
    Call TICKER

    If halfTime = 1 Then

        halfTime = 0

        If autoPlay <> 1 Then
            For I3 = 0 To 1:
                Call CHOOSEQB(I3)
            Next I3
        End If

        Randomize Timer

        Call StatusBoard

        GoTo 340

    Else

        If gameOver = 1 Then
            Call EndOfGame
            Exit Sub
        Else
            GoTo 700
        End If

    End If


    '----- NOODLE -----

    3552 '
    intOnPlay = 1

    If defInts(D) > 0 Then
        Call QBTHROW
        Call FINDINT(defPlayer)
        pbpString$ = "PASS IS INTERCEPTED BY " + defTeam$
    Else
        pbpString$ = "PASS IS INTERCEPTED"
    End If

    intDefPlayer = defPlayer

    scoreX0 = 0

    'Play results - pass interception
    If endZone = 1 Then

        'Conversions happen outside of regular clock time

        'Intercepted - Endzone / 2 Pt Conv
        Call PBP

        'A pre-snap foul is decided before the failed try (and any return) stands
        If pendingFlag = 1 Then
            pbpString$ = pendingPenString$
            If pendingFoulTeam = P1 Then
                penaltyYds! = -Abs(pendingPenYds!)
            Else
                penaltyYds! = Abs(pendingPenYds!)
            End If
            convIntPending = 1
            GoTo HANDLEPENALTY
        End If

        Conv2PtIntResume:
        'Blocked PAT's are deadball for older seasons / years
        'Return only allowed for NCAA 1988+ and NFL 2015+
        If (ruleOptType = 1 And (ruleOptPro >= 7 Or (ruleOptPro >= 6 And teamYears(impactTeam) >= 2015)) ) Or _
            (ruleOptType = 0 And (ruleOptColl >= 6 Or (ruleOptColl = 5 And teamYears(impactTeam) >= 1988)) ) Then
            Call Turnover_PAT
        End If

        ydsGained = -1
        Call TryForTwoResult(0)

        'Restore possession so that correct team
        'can kickoff
        Call CHANGEPOSS

        'Go to a kickoff - don't record stats
        GoTo CheckPoss_2PtConv

    End If

    Call AddPossessionTime(P1, 5, 8)

    'Record INT's for Defense
    gameInts(D, defPlayer, 0) = gameInts(D, defPlayer, 0) + 1
    'Team Pass Att
    gameStatsTeam(P1, 3) = gameStatsTeam(P1, 3) + 1
    'Team Pass INT
    gameStatsTeam(P1, 5) = gameStatsTeam(P1, 5) + 1

    intQBCredited = 0
    If fleaFlicker <> 1 Then
        'QB Pass Att
        gameStatsPlayer(P1, I1, 9) = gameStatsPlayer(P1, I1, 9) + 1
        'QB Pass INT
        gameStatsPlayer(P1, I1, 11) = gameStatsPlayer(P1, I1, 11) + 1
        intQBCredited = 1
    End If

    'Update possession for DEF (interception)
    If isOT = 1 And overtimeOpt >= 6 Then
        otPossBeforeInt = nbrPossOT(D)
        nbrPossOT(D) = 1
    End If

    If fleaFlicker = 1 Then
        fleaFlicker = 0
    Else

        If playCall = 12 Or playCall = 15 Then
            '21-40 yards
            ydsGained = Int(Rnd(1) * 20) + 21
        Else
            '1-10 yards
            ydsGained = Int(Rnd(1) * 10) + 1

            'Screen pass
            If playCall = 13 Then
                ydsGained = ydsGained - 5
            End If

            'Medium / Sideline / Rollout / Fake
            If playCall = 11 Or playCall = 14 Or playCall = 17 Or playCall = 16 Or playCall = 18 Then
                ydsGained = ydsGained + 10
            End If

        End If

    End If

    GoTo InterceptionReturn


    '----- NOODLE -----

    3900 '
    'Adjust possession time, check for special scenarios                                                                                                                             0
    '(ie, hurry up, 2-minute warning, etc.)
    playTimeCharged! = 0
    skipRunoff = 0

    If playSegment <> 8 Then

        'Pro Rules or College, 2024+
        If ruleOptType <> 0 Or (ruleOptType = 0 And teamYears(impactTeam) >= 2024) Then

            'If play would take us to the 2-minute warning...
            If gameClock! > 120.01 And (quarter = 2 Or quarter >= 4) And _
                Not (gameClock! > 159.99 And playSegment = 0) And _
                Not (gameClock! > 147 And playSegment = 1) And _
                Not (gameClock! > 142 And playSegment = 2) And _
                Not (gameClock! > 137 And playSegment = 3) And _
                Not (gameClock! > 126 And playSegment = 4) And _
                Not (gameClock! > 128 And playSegment = 5) And _
                Not (gameClock! > 130 And playSegment = 6) And _
                Not (gameClock! > 132 And playSegment = 7) Then

                pbpString$ = "* * * T W O   M I N U T E   W A R N I N G * * *"
                Call PBP

                If gameClock! <= 126.01 And gameClock! >= 120.99 Then
                    gameClock! = gameClock! - 6
                    timePoss(P1) = timePoss(P1) + 6
                End If

                If gameClock! > 125.99 Then
                    timePoss(P1) = timePoss(P1) + (gameClock! - 120)
                    gameClock! = 120
                End If

                playSegment = 4
                warningTime = 1

            End If

            'Call DisplayClockDown

        End If

        'Inside the 2-minute warning
        If gameClock! <= TwoMinuteStart! And (quarter = 2 Or quarter >= 4) Then

            If playSegment <= 4 Then

                If warningTime = 0 Then
                    If playSegment = 4 Then
                        'Stopped-clock play
                        Call ApplyClockRunoff
                        skipRunoff = 1
                    Else
                        If playSegment <= 3 Then
                            'Play time: running-clock plays, and plays
                            'where the clock stops briefly (a college first down)
                            'or the offense hurries afterward
                            playTimeCharged! = Int(Rnd(1) * 4) + 4
                            gameClock! = gameClock! - playTimeCharged!
                            timePoss(P1) = timePoss(P1) + playTimeCharged!
                        End If
                    End If
                End If

                Call CheckGameClock
                If gameClock! = 0 Then GoTo 3360

                'Update the game clock display
                Call DisplayClockDown

                If afterConv = 0 Then
                    choice = 1
                    Call TwoMinDecision(choice)
                Else
                    choice = 0
                End If
                afterConv = 0

                Select Case choice

                    Case 1:
                        pbpString$ = "HUDDLE"
                        Call PBP
                        If warningTime = 1 Then
                            skipRunoff = 1
                            warningTime = 0
                        End If

                    Case 2:
                        If timeouts(P1) = 0 Then
                            'If no timeouts
                            pbpString$ = "HUDDLE"
                            Call PBP
                            If warningTime = 1 Then
                                skipRunoff = 1
                                warningTime = 0
                            End If
                        Else
                            Call TimeoutCalled(P1, periodOver, (playSegment = 4))
                            skipRunoff = 1
                            warningTime = 0
                        End If

                    Case 3
                        pbpString$ = "HURRY UP"
                        Call PBP
                        If playSegment = 0 Or playSegment = 1 Then
                            playSegment = playSegment + 2
                        Else
                            If warningTime = 1 Then
                                playSegment = 2
                                skipRunoff = 1
                                warningTime = 0
                            End If
                        End If

                    Case 4
                        pbpString$ = qbacks$(P1, qbNumber(P1)) + " IS TRYING TO GET THE TEAM LINED UP"
                        Call PBP

                        playSegment = 3

                        If SpikeSupported% = 1 Then
                            pbpString$ = "HE LINES UP QUICKLY AND SPIKES THE BALL"
                        Else
                            'Throwaway pass
                            pbpString$ = "HE STEPS BACK AND THROWS IT OUT-OF-BOUNDS"
                        End If
                        Call PBP

                        'Increase pass attempts (team + player)
                        gameStatsTeam(P1, 3) = gameStatsTeam(P1, 3) + 1
                        gameStatsPlayer(P1, qbNumber(P1), 9) = gameStatsPlayer(P1, qbNumber(P1), 9) + 1

                        currDown = currDown + 1

                        If currDown = 3 Then
                            thirdDownAtt(P1) = thirdDownAtt(P1) + 1
                        End If

                        If warningTime = 1 Then
                            warningTime = 0
                        Else
                            If SpikeSupported% = 1 Then
                                Call AddPossessionTime(P1, 6, 8)
                            Else
                                Call AddPossessionTime(P1, 7, 9)
                            End If
                        End If

                        skipRunoff = 1

                    Case 5
                        If timeouts(D) = 0 Then
                            'If no timeouts
                            pbpString$ = "HUDDLE"
                            Call PBP
                            If warningTime = 1 Then
                                skipRunoff = 1
                                warningTime = 0
                            End If
                        Else
                            Call TimeoutCalled(D, periodOver, (playSegment = 4))
                            skipRunoff = 1
                            warningTime = 0
                        End If

                End Select

            End If

        End If

        If skipRunoff = 0 Then

            Call ApplyClockRunoff

            'A half can't end on a DEF penalty
            If defPenThisPlay = 1 And (quarter = 2 Or quarter >= 4) And gameClock! < 1 Then

                'Refund the extra time of possession
                timePoss(P1) = timePoss(P1) - (1 - gameClock!)
                'Leave time on the clock for last play
                gameClock! = 1
            End If

        End If

        playTimeCharged! = 0

        Call CheckGameClock
        If gameClock! = 0 Then GoTo 3360

    End If

    Call DisplayClockDown

    Return


    '----- NOODLE -----

    3840 '
    'Blocked Punt
    gameStatsTeam(P1, 28) = gameStatsTeam(P1, 28) + 1
    pbpString$ = "KICK IS BLOCKED!!!"

    Call PBP

    Call AddPossessionTime(P1, 4, 7)

    ydsGained = Int(Rnd(1) * 30) * -1

    Call YARDAGE
    ydLine = 100 - ydLine - ydsGained

    If d100% <= 50 Then
        pbpString$ = gameTeams$(D) + " PICKS IT UP"
    Else
        pbpString$ = gameMascots$(D) + " RECOVER IT"
    End If

    pbpString$ = pbpString$ + " " + SpotPhraseStr$(ydLineTeam, 1)
    Call PBP

    ' ** Penalty consideration **
    'No check for penalty here, giving teams a clean return.
    'If we would check for penalties, we would call PenaltyOnPuntKick ()
    If ydLine >= (110 - YDS_TOLERANCE!) Then

        pbpString$ = "THE BALL ROLLS OUT OF THE END ZONE!!"
        Call PBP

        'Safety!
        GoTo 3250

    End If

    If IsTouchdown(ydLine) Then
        'Defense assumed to recover
        'Technically, the offense could recover
        'but that would also result in a safety
        playContext = 6

        pbpString$ = gameTeams$(D) + " RECOVERS IT IN THE END ZONE!!"
        Call PBP

        Call CHANGEPOSS

        If pendingFlag = 1 Then
            Call SetKickFoul(flagOnPlay)
            GoTo HANDLEPENALTY
        End If

        GoTo 3200

    End If

    If d100% <= 27 Then

        '27% chance of it being a touchdown regardless
        'of the original gain that was calculated
        playContext = 6

        Call CHANGEPOSS

        ydsGained = 100 - ydLine
        ydsToScore = ydsGained
        Call ShowChainMarker
        Call StatusBoard

        startYds = 100 - ydLine
        endYds = startYds - ydsGained
        Call MOVEBALL

        pbpString$ = gameTeams$(P1) + " TAKES THE BALL INTO THE END ZONE!!"
        Call PBP

        If pendingFlag = 1 Then
            Call SetKickFoul(flagOnPlay)
            GoTo HANDLEPENALTY
        End If

        'Touchdown!
        GoTo 3200

    Else

        'Update possession for DEF (blocked punt)
        If isOT = 1 And overtimeOpt >= 6 Then
            nbrPossOT(D) = 1
        End If

        Call CHANGEPOSS

        currDown = 1
        ydsToFirst = 10

        If ydLine >= (90 - YDS_TOLERANCE!) Then
            ydsToFirst = 100 - ydLine
        End If

        Call DELAY

        If gameClock! = 0 Then GoTo 3360

    End If

    If pendingFlag = 1 Then
        Call SetKickFoul(flagOnPlay)
        GoTo HANDLEPENALTY
    End If

    GoTo CheckPoss_OT


    '----- NOODLE -----

    3876 '
    'Fake punt / fake field goal - pass intercepted
    scoreX0 = 0

    'Team Pass Att
    gameStatsTeam(P1, 3) = gameStatsTeam(P1, 3) + 1
    'Team Pass INT
    gameStatsTeam(P1, 5) = gameStatsTeam(P1, 5) + 1

    'QB Pass Att
    gameStatsPlayer(P1, I1, 9) = gameStatsPlayer(P1, I1, 9) + 1
    'QB Pass INT
    gameStatsPlayer(P1, I1, 11) = gameStatsPlayer(P1, I1, 11) + 1
    intQBCredited = 1

    'Defender who made the interception
    If defInts(D) > 0 Then
        Call FINDINT(defPlayer)
    End If

    'Record INT's for Defense
    gameInts(D, defPlayer, 0) = gameInts(D, defPlayer, 0) + 1

    'Update possession for DEF (interception)
    If isOT = 1 And overtimeOpt >= 6 Then
        otPossBeforeInt = nbrPossOT(D)
        nbrPossOT(D) = 1
    End If

    Call AddPossessionTime(P1, 5, 8)

    GoTo InterceptionReturn

    '----- NOODLE -----

    CheckPoss_2PtConv:
    'A free-play foul is decided before the try's result is final
    If pendingFlag = 1 Then
        conv2PtPending = 1
        pbpString$ = pendingPenString$
        penaltyYds! = pendingPenYds!
        GoTo HANDLEPENALTY
    End If

    convState = -2
    endZone = 0

    ydsToFirst = 10

    'NCAA Alternating "2-pt" Conversion | SD Mod PostSeason
    '2-pt conversion ends possession
    'In college, if other team has had the ball then we check the score
    'If (isOT = 1 And (quarter < 7 And overtimeOpt = 4) Or (quarter < 6 And overtimeOpt >= 3 And overtimeOpt <= 5)) Or (quarter >= 7 And overtimeOpt = 4) Or (quarter >= 6 And overtimeOpt = 5) Or (isOT = 1 And overtimeOpt = 8) Then
    If (isOT = 1 And nbrPossOT(D) = 1 And overtimeOpt >= 3 And overtimeOpt <= 5) Or (quarter >= 7 And overtimeOpt = 4) Or (quarter >= 6 And overtimeOpt = 5) Or (isOT = 1 And overtimeOpt = 8) Then
        GoTo 3364
    Else

        'Same finish as a kicked try
        'subtract the score's play time
        'and then move to the kickoff
        GoTo PostConversion

    End If

    '----- NOODLE -----

    InterceptionReturn:
    'Determine yardage from an interception,
    'output the corresponding PBP and finally
    'track all associated stats
    ydsGained = Int(Rnd(1) * 10) + 1
    intYL! = ydsGained + ydLine

    Call YARDAGE

    'Spot of the interception
    If IsTouchdown(intYL!) Then

        'Interception in the end zone
        pbpString$ = pbpString$ + " IN THE END ZONE"
        Call PBP
        Call CHANGEPOSS
        Call Touchback(tbLine, 0)

        'A pre-snap foul is decided before the touchback stands
        If pendingFlag = 1 Then
            ydsGained = 0
            intRetYdsCredited! = 0
            intRetTDCredited = 0
            intPrevLongYds = gameLongInt(P1, defPlayer)
            intPrevLongTD$ = gameLongIntTD$(P1, defPlayer)
            GoTo IntFoulCheck
        End If

    Else

        pbpString$ = pbpString$ + " AT THE" + YardLineStr$(intYL!) + " YARD LINE"
        Call PBP

        Call CHANGEPOSS

        ydLine = 100 - intYL!

        ydsToScore = 100 - ydLine
        Call ShowChainMarker
        Call StatusBoard
        Call YARDLINE

        'Chance of longer RETURN
        If ruleOptType = 0 Then
            gainAdj = 5
            tdChance = 13
        Else
            gainAdj = 0
            tdChance = 11
        End If

        ydsToEndZone = 100 - ydLine

        Call Rolld100(RN1)

        Select Case RN1

            Case 1 To 35 - gainAdj
                'No Return
                ydsGained = 0

            Case 36 - gainAdj To 50 - gainAdj
                '1 - 9 yards
                ydsGained = Int(Rnd(1) * 9) + 1

            Case 51 - gainAdj To 75
                '10 - 19 yards
                ydsGained = Int(Rnd(1) * 9) + 10

            Case 76 To 76 + tdChance
                'Touchdown
                ydsGained = ydsToEndZone

            Case 77 + tdChance To 100
                '20+ yards
                'Given this is 12% of INT returns, and
                'the same % of returns get inside the 10,
                'this will not result in enough making it there.
                inside10 = ydsToEndZone - 10 - (Int(Rnd(1) * 6) + 5)
                ydsGained = Int(Rnd(1) * inside10) + 20

        End Select

        Call YARDAGE

        playContext = 5

        startYds = 100 - ydLine
        endYds = startYds - ydsGained
        Call MOVEBALL

        playYdLine! = ydsGained + ydLine

        ' ** Penalty consideration **
        'No check for penalty here, giving teams a clean return.
        'If we check for penalties, we would cover the following:
        ' Illegal Block (DEF), Taunting (DEF), Unsportsmanlike Conduct (DEF)
        '  Result of the penalty: ACCEPT - DEF loses yardage
        If IsTouchdown(playYdLine!) Then

            displayGain = 100 - ydLine

            If displayGain = 1 Then

                Call Rolld100(pickSixPBP)

                Select Case pickSixPBP

                    Case 1 To 25
                        pbpString$ = "HE WALKS THAT PICK IN THE END ZONE"

                    Case 26 To 50
                        pbpString$ = "HE BARELY HAS TO MOVE FOR THE TOUCHDOWN"

                    Case 51 To 75
                        pbpString$ = "THAT ONE WAS ON THE DOORSTEP AND HE STROLLED IN"

                    Case 76 To 100
                        pbpString$ = "THAT'S AN EASY SIX"

                End Select

            Else
                pbpString$ = "RETURNED FOR " + YardsGainedStr$(ydsGained) + " YARDS"
            End If

            Call PBP

            'Record INT Yds, TDs
            gameInts(P1, defPlayer, 1) = gameInts(P1, defPlayer, 1) + (100 - ydLine)
            gameInts(P1, defPlayer, 2) = gameInts(P1, defPlayer, 2) + 1

            intRetYdsCredited! = 100 - ydLine
            intRetTDCredited = 1

            intPrevLongYds = gameLongInt(P1, defPlayer)
            intPrevLongTD$ = gameLongIntTD$(P1, defPlayer)

            If 100 - ydLine > gameLongInt(P1, defPlayer) Then
                gameLongIntTD$(P1, defPlayer) = "t"
                gameLongInt(P1, defPlayer) = 100 - ydLine
            End If

            If pendingFlag = 1 Then
                pendingScore = 1
                Call TouchdownPBP
                If pendingFoulTeam = P1 Then
                    Call ScoreUndonePBP
                End If
                GoTo IntFoulCheck
            End If

            GoTo 3200

        Else

            If Int(Abs(ydsGained)) = 0 Then
                pbpString$ = "NO GAIN ON THE RETURN"
            Else
                displayGain = ydsGained
                pbpString$ = "RETURNED FOR " + YardsGainedStr$(ydsGained)
                If displayGain = 1 Then
                    pbpString$ = pbpString$ + " YARD"
                Else
                    pbpString$ = pbpString$ + " YARDS"
                End If
            End If

            Call PBP

            playSegment = 5

            ydLine = playYdLine!

            currDown = 1
            ydsToFirst = 10

            If ydLine >= (90 - YDS_TOLERANCE!) Then
                ydsToFirst = 100 - ydLine
            End If

            'Record INT Yds
            gameInts(P1, defPlayer, 1) = gameInts(P1, defPlayer, 1) + ydsGained

            intRetYdsCredited! = ydsGained
            intRetTDCredited = 0

            intPrevLongYds = gameLongInt(P1, defPlayer)
            intPrevLongTD$ = gameLongIntTD$(P1, defPlayer)

            If ydsGained > gameLongInt(P1, defPlayer) Then
                gameLongIntTD$(P1, defPlayer) = ""
                gameLongInt(P1, defPlayer) = ydsGained
            End If

            'Check for fumble - interception
            fumbPlayType = 5

            Call CheckFumble(fumbPlayType, ballFumbled)

            If ballFumbled = 1 Then
                Call FumblePBP
                GoTo 650
            End If

            IntFoulCheck:
            ' *** PENDING FOUL CHECK (interception) ***
            If pendingFlag = 1 Then

                pbpString$ = pendingPenString$
                If pendingFoulTeam = P1 Then
                    penaltyYds! = -Abs(pendingPenYds!)
                Else
                    penaltyYds! = Abs(pendingPenYds!)
                End If

                'The interception and its return are already applied to ydLine, ydsToFirst and currDown
                intFoulPending = 1
                playResolved = 1
                scorePenaltyType = 0

                playResultTD = 0
                playResultSafety = 0

                'Pick-six: decline will retain score
                If pendingScore = 1 Then
                    playResultTD = 1
                End If

                GoTo HANDLEPENALTY
            End If

            intPenaltyRoll = Int(Rnd(1) * 1000) + 1

            'Interception return
            If intPenaltyRoll > 950 - teamRat_GAME(P1, 0) Then

                pbpString$ = "*** PENALTY - " + gameTeams$(P1) + " - ILLEGAL BLOCK"
                'In this case the OFF is the team returning the interception
                'The penalty should push them back, not benefit them
                penaltyYds! = GetIllBlockPenYds
                Call AppendPenaltyYards(0)
                intRetPenalty = 1
                autoFirst = 1
                GoTo HANDLEPENALTY

            End If

            Call DELAY

        End If

    End If 'Done checking for endzone

    GoSub 3900
    GoTo CheckPoss_OT

End Sub

'INCLUDE: 'GameRoutines.bm'

'----------------------------------------
'            INFO Subroutine
'----------------------------------------
'This subroutine displays a simple header
'and footer for the game options menu.
Sub INFO ()

    Cls

    Color , 1
    Locate 1, 1
    Print Tab(80); " ";

    Locate , 33
    Color 14
    Print "GAME OPTIONS MENU"

    Locate LAST_ROW, 1
    Print Tab(80); " ";
    Locate , 1
    Print "    LANCE HAFFNER / JASON LEONARD  1986-2025"; Tab(70); Left$(Time$, 5);
    Locate 3, 1
    Color , 0

End Sub


'----------------------------------------
'           InitVar Subroutine
'----------------------------------------
' Initializes variables for the game
' Does not process any that will be read
' in from file or assigned elsewhere
Sub InitVar ()

    Shared koPenalty, prPenalty
    Shared tickerStart, winTeam

    Shared scheduleFile$
    Shared actualAttendance&, avgAttendance&

    Shared recLongFGTxt$(), recLongIntTxt$(), recLongKRTxt$()
    Shared recLongPassTxt$(), recLongPRTxt$()
    Shared recLongRecTxt$(), recLongRushTxt$()

    Shared oppName$(), locIndicator$(), gameSite$()
    Shared teamIndicator$()
    'Shared eventSettings()
    Shared hasRunFF(), hasRunRev(), hasRunRBPass()
    Shared oppScore(), teamScore(), powerRating()

    Shared gameAttendance&()

    teamIndicator$(0) = "VISITING TEAM"
    teamIndicator$(1) = "HOME TEAM"

    direction$(0) = "RIGHT"
    direction$(1) = "LEFT"

    gadget$(1) = "FLEA FLICKER"
    gadget$(2) = "REVERSE"
    gadget$(3) = "HB PASS"

    playSelect$(0) = "RUN"
    playSelect$(1) = "PASS"
    playSelect$(3) = "FIELD GOAL ATTEMPT"
    playSelect$(2) = "PUNT"
    playSelect$(4) = "SCOUTING REPORT"
    playSelect$(5) = "CHANGE/SELECT QB"
    playSelect$(6) = "SHOW GAME STATS"
    playSelect$(7) = "QB KNEEL DOWN"
    playSelect$(8) = "TEN MINUTE TICKER "
    playSelect$(9) = "CHANGE/SELECT KICKER"

    downDesc$(0) = "FIRST"
    downDesc$(1) = downDesc$(0)
    downDesc$(2) = "SECOND"
    downDesc$(3) = "THIRD"
    downDesc$(4) = "FOURTH"

    totalSTPenalties = 0

    '-- For future releases, let's not initialize
    '-- anything that WILL get assigned by the interface
    autoFirst = 0
    autoPlay = 0
    ballFumbled = 0
    catchPctSuccess = 0
    catchYds = 0
    checkFumbRev = 0
    chosenPlay = 0
    compTeam = 0
    coverage = 0
    currDown = 0
    dLine = 1
    endAllGames = 0
    endYds = 0
    endZone = 0
    expCompPct = 0
    ffPctSuccess = 0
    firstDownClockOpt = 0
    fleaFlicker = 0
    fumbPlayType = 0
    gameClock! = 0
    gameLoc = 0
    gameOver = 0
    gameOver = 0
    goalPostAdj = 0
    halfTime = 0
    halfbackPass = 0
    indRushPct = 0
    intChance = 0
    intRetPenalty = 0
    isRetBase = 0
    isOT = 0
    kickYL! = 0
    koPenalty = 0
    last2PlayType = 2
    last3PlayType = 2
    lastPlayType = 2 ' Special teams (kickoff)
    lastPlayYards = 0
    nbrLines = 1
    nbrScores = 0
    overtimeOpt = 0
    overuseAdj = 0
    pbpDelay! = 0
    periodNbr = 0
    playCall = 0
    playSegment = 0
    playType = 0
    playerMode = 0
    playerOpt = 0
    prPenalty = 0
    puntRetIdx = 0
    kneelCalled = 0
    qback = 0
    quarter = 0
    ruleOptColl = 0
    ruleOptPro = 0
    ruleOptType = 0
    rushYds = 0
    scoreX0 = 0
    playContext = 0
    playResultSafety = 0
    playResultTD = 0
    scorePenaltyType = 0
    sndOpt = 1
    startYds = 0
    useTicker = 0
    tickerStart = 0
    timeElapsed! = 0
    winTeam = 0
    ydLine = 0
    ydLineTeam = 0
    ydsGained = 0
    ydsToFirst = 0
    ydsToScore = 0

    'Set this to 1 for a black/white experience
    BW = 0

    D = 0
    P1 = 0
    isSack = 0
    XD = 0
    XE = 0
    lineToGainOffset = 0

    actualAttendance& = 0
    avgAttendance& = 0

    defTeam$ = ""
    gameStadium$ = ""
    markers$ = ""
    pbpString$ = ""
    targetWRName$ = ""
    YN$ = ""

    'These below are for reading in game data
    'Erase defInts$, defSacks$, gameMascots$
    'Erase kicker$, kickRet$
    'Erase pret$, punter$, qbacks$, rbacks$
    'Erase wdRec$
    Erase activeKicker, climate
    Erase hasRunFF, hasRunRBPass, hasRunRev, indRushPct
    Erase kickerFGPct, kickerFGContrib, kickerPATPct, kickerPATContrib
    Erase krNumRet, krYdsPerRet, leagRat_GAME
    Erase otTDs
    Erase playerInts, playerSacks, prNumRet, prYdsPerRet
    Erase qbArmRat, qbCompPct, qbNumAtt, qbPctInt
    Erase rbNumRec, rbRushContrib, rbRushAvg, rbYdsPerC
    Erase teamInts, teamSacks ', teamRat_GAME
    Erase wrNumRec, wrYdsPerC, ydsPerComp, ydsPerPunt

    Erase defInts, defSacks
    'Erase eventSettings
    Erase playerFGA, playerFGM
    Erase sackStatsOpp, gameStatsTeam, gameStatsPlayer
    Erase scoringPlays, teamAverages
    Erase gameFGA!, gameFGM!
    Erase gameInts, playerInts
    Erase gameLongFGAtt, gameLongInt, gameLongKRYds
    Erase gameLongPassYds, gameLongPRYds
    Erase gameLongRec, gameLongRunYds
    Erase gameTeamStat!, gameOppStat!, gamePlayerStat!

    Erase nbrPossOT
    Erase oppScore, powerRating, teamScore
    Erase qbNumber, qbMobility

    Erase ST%, SX%
    Erase qbRushIdx
    Erase recLongRec!, recLongFG!, recLongInt!, recLongKR!, recLongPass!, recLongRush!
    Erase recLongPR!

    Erase sackStatsTeam, score, scoreQuarters, scoreTimes
    Erase schedGame, schedOptions
    Erase teamIdx_GAME, timeouts, timePoss
    Erase teamYears, thirdDownAtt, thirdDownFail
    Erase totalInts, totalSacks
    Erase useRandomQB, XD

    Erase diskIDs$, gameTeams$
    Erase gameSite$
    Erase gameLongIntTD$, gameLongKRTD$
    Erase gameLongPRTD$, gameLongPassTD$
    Erase gameLongRecTD$, gameLongRunTD$
    Erase locIndicator$, oppName$
    Erase SX$

    Erase recLongFGTxt$, recLongIntTxt$, recLongKRTxt$
    Erase recLongRecTxt$, recLongRushTxt$
    Erase recLongPassTxt$, recLongPRTxt$

End Sub


'----------------------------------------
'          AUTOSETUP Subroutine
'----------------------------------------
'This subroutine auto-assigns game param-
'eters from a schedule file's data.
Sub AUTOSETUP (validTeam)

    validTeam = 0

    For tgtTeam = 0 To 1

        tgtId = schedOptions(tgtTeam)
        tgtYear$ = RTrim$(diskIDs$(tgtTeam))

        Call ReadGameTeam(tgtYear$, gameTeams$(tgtTeam), tgtId, tgtTeam, validTeam)

        teamIdx_GAME(tgtTeam) = schedOptions(tgtTeam)

        If tgtId = 0 Then
            validTeam = 0
        End If

    Next tgtTeam

    If validTeam = 1 Then

        'Assign settings from schedule / etc.
        gameLoc = schedOptions(2)
        ruleOptType = schedOptions(3)
        pbpDelay! = schedOptions(4) / 10
        ruleOptColl = schedOptions(7)
        playerOpt = schedOptions(10)
        ruleOptPro = schedOptions(11)
        tickerStart = schedOptions(12)
        overtimeOpt = schedOptions(14)

        'Pro Rules, pre-1974
        If ruleOptType > 0 And ruleOptPro < 1 Then
            'adjust kicks based on goal posts
            'placed at front of endzone
            goalPostAdj = -10
        End If

        'WFL rules
        If ruleOptType = 4 Then
            goalPostAdj = 0
        End If

    End If

End Sub

'----------------------------------------
'       LetterToNumber Subroutine
'----------------------------------------
'This subroutine converts an alphabetic
'character to a numeric equivalent,
'where A = 10, B = 11, etc.
'This is useful for long menus that have
'more than 10 options (0 - 9) and a single
'key is desired for a choice.
Sub LetterToNumber (promptVal$, J)

    char$ = UCase$(promptVal$)
    code% = Asc(char$)

    ' Digits 0-9
    If code% >= 48 And code% <= 57 Then
        J = code% - 48
        ' Letters A-Z
    ElseIf code% >= 65 And code% <= 90 Then
        ' A=10, B=11, ..., M=22
        J = code% - 55
    Else
        ' default / invalid input
        J = 0
    End If

End Sub


'----------------------------------------
'           TEAMBOX Subroutine
'----------------------------------------
'This subroutine draws an ASCII box using
'team colors. The box starts at row 6 and
'is approx. 60 char's wide. When done, the
'cursor is set at the first printable row
'and column inside the box.
Sub TEAMBOX (boxHeight, teamIdx)

    Locate 6, 8
    Color teamRat_GAME(teamIdx, 2), teamRat_GAME(teamIdx, 1)

    'Print box top
    Print " " + Chr$(214); String$(61, 196); Chr$(183) + " ";

    'Print box sides
    For II = 1 To boxHeight
        Locate 6 + II, 8
        Print " " + Chr$(186); String$(61, 32); Chr$(186) + " ";
    Next

    'Print box bottom
    Locate 7 + boxHeight, 8
    Print " " + Chr$(211); String$(61, 196); Chr$(189) + " ";

    Locate 7, 11

End Sub


'----------------------------------------
'         FRAMEOPTION Subroutine
'----------------------------------------
'This subroutine draws an ASCII box using
'team colors. The box starts at row 8 and
'is approx. 60 char's wide. When done, the
'cursor is set at the first printable row
'and column inside the box.
Sub FRAMEOPTION (boxHeight, teamIdx)

    PCopy 0, 1
    Screen , , 1, 1

    Locate 8, 8
    Color teamRat_GAME(teamIdx, 2), teamRat_GAME(teamIdx, 1)

    'Print box top
    Print " " + Chr$(214); String$(61, 196); Chr$(183) + " ";

    'Print box sides
    For II = 1 To boxHeight
        Locate 8 + II, 8
        Print " " + Chr$(186); String$(61, 32); Chr$(186) + " ";
    Next

    'Print box bottom
    Locate 9 + boxHeight, 8
    Print " " + Chr$(211); String$(61, 196); Chr$(189) + " ";

    Locate 9, 12

End Sub


'----------------------------------------
'            CoinToss Subroutine
'----------------------------------------
' Literally handles only 1 thing
' winTeam = 0 | 1 (Visitor or Home)
Sub CoinToss

    Shared winTeam

    winTeam = Int(Rnd(1) * 2)

    If d100% <= 50 Then
        pbpString$ = gameTeams$(winTeam) + " WON THE COIN TOSS"
    Else
        pbpString$ = gameMascots$(winTeam) + " WON THE COIN TOSS"
    End If

    Call PBP

End Sub


'----------------------------------------
'           Rolld100 Subroutine
'----------------------------------------
'This subroutine assigns a random number
'between 1 and 100 to the variable that
'it is called with
Sub Rolld100 (randNumVar)

    randNumVar = Int(Rnd(1) * 100) + 1

End Sub


'----------------------------------------
'            d100 Subroutine
'----------------------------------------
'This subroutine assigns a random number
'between 1 and 100 to the variable that
'it is called with
Function d100% ()

    d100% = Int(Rnd(1) * 100) + 1

End Function


'----------------------------------------
'            DELAY Subroutine
'----------------------------------------
'This subroutine simply serves as a place-
'holder for the command to initiate the
'pbp delay.
Sub DELAY ()

    _Delay pbpDelay!

End Sub


'----------------------------------------
'      AppendPenaltyYards Subroutine
'----------------------------------------
'This routine tacks the penalty yardage
'on to the end of a penalty call. It is
'primarily used to sense when 1/2 the
'distance would be the enforcement cost
Sub AppendPenaltyYards (chargeFirst)

    Dim pbpPenYds

    If penaltyYds! < 0 Then
        'Penalty on Offense
        pbpPenYds = 0 - penaltyYds!
    Else
        pbpPenYds = penaltyYds!
    End If

    If (ydLine + penaltyYds! > 100 And penaltyYds! > 0) Or _
        (ydLine + penaltyYds! < 0 And penaltyYds! < 0) Then
        'Penalty yardage too close to goal
        'Penalty enforcement will be 1/2 distance
        pbpString$ = pbpString$ + " - 1/2 DISTANCE"
    Else
        pbpString$ = pbpString$ + " -" + Str$(pbpPenYds) + " YDS"
    End If

    'Make sure to indicate an automatic first down
    '(unless we're doing a conversion / kick)
    If chargeFirst = 1 And convState = -2 And koPenalty = 0 And prPenalty = 0 Then
        pbpString$ = pbpString$ + " / 1ST DOWN!"
    End If

    pbpString$ = pbpString$ + " ***"

End Sub


'----------------------------------------
'         BallPosition Subroutine
'----------------------------------------
'This routine prints the current position
'of the ball for the possession to the
'play-by-play window
Sub BallPosition

    Dim roundedYd

    pbpString$ = "THE BALL IS ON "
    roundedYd = RoundHalfUp%(ydLine)

    If roundedYd = 50 Then
        pbpString$ = pbpString$ + "THE 50"
    Else
        If roundedYd < 50 Then
            If roundedYd < 1 Then roundedYd = 1
            pbpString$ = pbpString$ + "OWN" + Str$(roundedYd)
        Else
            If (100 - roundedYd) < 1 Then roundedYd = 99
            pbpString$ = pbpString$ + "OPP" + Str$(100 - roundedYd)
        End If
    End If

    pbpString$ = pbpString$ + " YARD LINE"
    Call PBP

End Sub


'----------------------------------------
'       DownDescription Subroutine
'----------------------------------------
' This subroutine gives a brief bit of
' text regarding the context of the play
' that is up for the Offense
Sub DownDescription

    pbpString$ = "IT'S " + downDesc$(currDown) + " DOWN AND "

    If ydLine + ydsToFirst >= 100 - YDS_TOLERANCE! Then
        'Line to gain is the goal line
        pbpString$ = pbpString$ + "GOAL"
    Else
        'Distance as the spots show it
        distShown = ShownYards%(ydLine, ydsToFirst)
        If distShown < 1 Then
            pbpString$ = pbpString$ + "INCHES"
        Else
            pbpString$ = pbpString$ + LTrim$(Str$(distShown))
        End If
    End If

    pbpString$ = pbpString$ + " FOR " + gameTeams$(P1)
    Call PBP

End Sub



'----------------------------------------
'             PBP Subroutine
'----------------------------------------
'This is the classic Haffner Play-by-play
'subroutine. Given the target text, it will
'place it in the correct spot in the pbp
'text window. No text is placed if the
'delay is 0.
Sub PBP ()

    M$ = InKey$

    Select Case UCase$(M$)

        Case "B"
            Call BOXOPTIONS(0)
            Call Scoreboard

        Case "O"
            Call OPTIONS

        Case "T"
            Call TICKER
            Call Scoreboard

        Case Chr$(17)
            Cls
            End

    End Select

    'Print #11, pbpString$

    If pbpDelay! > 0 Then

        If nbrLines <= MAX_PBP_LINES Then
            pbpText$(nbrLines) = pbpString$
        Else
            For I = 1 To MAX_PBP_LINES - 1
                pbpText$(I) = pbpText$(I + 1)
            Next
            pbpText$(MAX_PBP_LINES) = pbpString$
        End If

        nbrLines = nbrLines + 1

        Call PLACEPBP
        Call DELAY

    End If

End Sub


'----------------------------------------
'           WINDEX Subroutine
'----------------------------------------
'This subroutine cleans the "window" used
'for the play-by-play text.
Sub WINDEX ()

    pbpRow = 25

    Color 14 - 7 * BW, 1 - BW

    For I = pbpRow To (pbpRow + MAX_PBP_LINES - 1)
        Locate I, 3
        Call BLANKLINE
    Next I

    Locate pbpRow, 3

End Sub


'----------------------------------------
'       BLANKLINE Subroutine
'----------------------------------------
'This subroutine literally prints blank
'spaces to clear a line of the PBP box.
Sub BLANKLINE ()

    Print String$(76, 46);

End Sub


'----------------------------------------
'          CLEARPBP Subroutine
'----------------------------------------
'This subroutine clears all the strings
'used for each line of PBP display
Sub CLEARPBP ()

    If pbpDelay! > 0 And pbpOpt <> 1 Then
        nbrLines = 1
        Erase pbpText$
    End If

End Sub


'----------------------------------------
'           TICKER Subroutine
'----------------------------------------
'This subroutine displays the score of all
'current games being tracked by the ticker.
'For each game it will find the score that
'matches the current game time / period.
Sub TICKER ()

    If Not (autoPlay = 1 And playerMode = 2) Then

        Color 14, 0
        Cls

        Call Rolld100(RN0)

        If halfTime = 1 Then

            Select Case RN0

                Case 1 To 12:
                    'ESPN
                    halftimeString$ = "ALLSTATE HALFTIME REPORT"

                Case 13 To 25:
                    'NBC
                    halftimeString$ = "PROGRESSIVE HALFTIME REPORT"

                Case 26 To 37:
                    'Amazon
                    halftimeString$ = "TOYOTA HALFTIME REPORT"

                Case 38 To 50:
                    'ABC
                    halftimeString$ = "USAA HALFTIME REPORT"

                Case 51 To 62:
                    'CBS
                    halftimeString$ = "STATE FARM HALFTIME REPORT"

                Case 63 To 75
                    'Fox
                    halftimeString$ = "VERIZON HALFTIME REPORT"

                Case 76 To 87
                    'CBS / College
                    halftimeString$ = "GEICO HALFTIME REPORT"

                Case 88 To 100
                    'ESPN / College
                    halftimeString$ = "MERCEDES BENZ HALFTIME REPORT"

            End Select

        Else

            If gameOver = 1 Then

                Select Case RN0

                    Case 1 To 25
                        'ABC
                        halftimeString$ = "CHEVROLET FINAL SCOREBOARD"

                    Case 26 To 50:
                        'Fox / CBS
                        halftimeString$ = "STATE FARM FINAL SCOREBOARD"

                    Case 51 To 75:
                        'NBC
                        halftimeString$ = "FEDERAL EXPRESS FINAL SCOREBOARD"

                    Case 76 To 100:
                        'ESPN
                        halftimeString$ = "ESPN SPORTSCENTER FINAL SCOREBOARD"

                End Select

            Else

                If halfTime = 0 Then
                    halftimeString$ = "LANCE HAFFNER GAMES SCOREBOARD"
                End If

            End If

        End If

        Locate , ((80 - Len(halftimeString$)) / 2)
        Print halftimeString$

        Color 15

        If useTicker = 0 Then

            Locate 10, 28: Print "NO OTHER GAMES SCHEDULED"

        Else

            If quarter = 1 Then

                Select Case gameClock!

                    Case 600 To 899
                        timeInterval = 1

                    Case 300 To 599
                        timeInterval = 2

                    Case Is < 300
                        timeInterval = 3

                End Select

            End If

            If quarter = 2 Then

                Select Case gameClock!

                    Case 600 To 899
                        timeInterval = 4

                    Case 300 To 599
                        timeInterval = 5

                    Case Is < 300
                        timeInterval = 6

                End Select

            End If

            If quarter = 3 Then

                Select Case gameClock!

                    Case 600 To 899
                        timeInterval = 9

                    Case 300 To 599
                        timeInterval = 10

                    Case Is < 300
                        timeInterval = 11

                End Select

            End If

            If quarter = 4 Then

                Select Case gameClock!

                    Case 600 To 899
                        timeInterval = 12

                    Case 300 To 599
                        timeInterval = 13

                    Case Is < 300
                        timeInterval = 14

                End Select

            End If

            If quarter = 5 Then

                Select Case gameClock!

                    Case 600 To 899
                        timeInterval = 15

                    Case 300 To 599
                        timeInterval = 16

                    Case Is < 300
                        timeInterval = 17

                End Select

            End If

            If halfTime = 1 Then
                timeInterval = 8
            End If

            For idx = 1 To 32
                Call PrintTickerLine(idx, timeInterval)
            Next idx

        End If

        I$ = GetKeyPress$

    End If

    Screen , , 0, 0
    Cls

End Sub


'----------------------------------------
'       PrintTickerLine Subroutine
'----------------------------------------
'This subroutine displays the score for
'the game at the specified index.
'Score presented is based on the interval
'specified by parameter.
Sub PrintTickerLine (gameIdx, timeInterval)

    Dim col, posInCol
    Dim row, labelX, valueX
    Dim tickInterval

    If Left$(SX$(gameIdx, 0), 3) <> "XXX" Then

        col = (gameIdx - 1) \ 8
        posInCol = (gameIdx - 1) Mod 8
        row = 3 + posInCol * 3
        labelX = col * 20 + 1
        valueX = labelX + 14

        Locate row, labelX
        tickInterval = TickerTime%(timeInterval, gameIdx)

        Print Left$(SX$(gameIdx, 0), 13);
        Locate , valueX: Print Using "### "; SX%(gameIdx, 0, tickInterval);
        Print tickerPeriod$(tickInterval)

        If labelX <> 1 Then Locate , labelX

        Print Left$(SX$(gameIdx, 1), 13);
        Locate , valueX
        If posInCol = 7 Then
            Print Using "### #"; SX%(gameIdx, 1, tickInterval);
        Else
            Print Using "### #"; SX%(gameIdx, 1, tickInterval)
        End If

    End If

End Sub


'----------------------------------------
'        TICKERUPDATE Subroutine
'----------------------------------------
'This subroutine calculates the updated
'scores for the ticker games.
Sub TICKERUPDATE ()

    If autoPlay = 1 And schedGame(2) <= 31 Then

        tickIdx = schedGame(2) + 1

        If quarter = 1 Then
            If gameClock! <= 600 And SX%(schedGame(2) + 1, 0, 1) = -1 Then
                SX%(tickIdx, 0, 1) = score(0, 0)
                SX%(tickIdx, 1, 1) = score(1, 0)
            Else
                If gameClock! <= 300 And SX%(tickIdx, 0, 2) = -1 Then
                    SX%(tickIdx, 0, 2) = score(0, 0)
                    SX%(tickIdx, 1, 2) = score(1, 0)
                End If
            End If
        End If

        If quarter > 1 Then
            If SX%(1 + schedGame(2), 0, 3) = -1 Then
                SX%(1 + schedGame(2), 0, 3) = score(0, 1)
                SX%(1 + schedGame(2), 1, 3) = score(1, 1)
            End If
        End If

        If quarter = 2 Then
            If gameClock! <= 600 And SX%(tickIdx, 0, 4) = -1 Then
                SX%(tickIdx, 0, 4) = score(0, 0)
                SX%(tickIdx, 1, 4) = score(1, 0)
            Else
                If gameClock! <= 300 And SX%(tickIdx, 0, 5) = -1 Then
                    SX%(tickIdx, 0, 5) = score(0, 0)
                    SX%(tickIdx, 1, 5) = score(1, 0)
                End If
            End If
        End If

        If quarter > 2 Then
            If SX%(tickIdx, 0, 3) = -1 Then
                SX%(tickIdx, 0, 3) = score(0, 1)
                SX%(tickIdx, 1, 3) = score(1, 1)
            Else
                If SX%(tickIdx, 0, 6) = -1 Then
                    For I2 = 6 To 8:
                        SX%(tickIdx, 0, I2) = score(0, 1) + score(0, 2)
                        SX%(tickIdx, 1, I2) = score(1, 1) + score(1, 2)
                    Next
                End If
            End If
        End If

        If quarter = 3 Then
            If gameClock! <= 600 And SX%(tickIdx, 0, 9) = -1 Then
                SX%(tickIdx, 0, 9) = score(0, 0)
                SX%(tickIdx, 1, 9) = score(1, 0)
            Else
                If gameClock! <= 300 And SX%(tickIdx, 0, 10) = -1 Then
                    SX%(tickIdx, 0, 10) = score(0, 0)
                    SX%(tickIdx, 1, 10) = score(1, 0)
                End If
            End If
        End If

        If quarter > 3 Then
            If SX%(tickIdx, 0, 11) = -1 Then
                SX%(tickIdx, 0, 11) = score(0, 1) + score(0, 2) + score(0, 3)
                SX%(tickIdx, 1, 11) = score(1, 1) + score(1, 2) + score(1, 3)
            End If
        End If

        If quarter = 4 Then
            If gameClock! <= 600 And SX%(tickIdx, 0, 12) = -1 Then
                SX%(tickIdx, 0, 12) = score(0, 0)
                SX%(tickIdx, 1, 12) = score(1, 0)
            Else
                If gameClock! <= 300 And SX%(tickIdx, 0, 13) = -1 Then
                    SX%(tickIdx, 0, 13) = score(0, 0)
                    SX%(tickIdx, 1, 13) = score(1, 0)
                End If
            End If
        End If

        'Total score
        SX%(tickIdx, 0, 14) = score(0, 0)
        SX%(tickIdx, 1, 14) = score(1, 0)

    End If

End Sub


'----------------------------------------
'       UpdateSchedule Subroutine
'----------------------------------------
'This subroutine updates the schedule
'file for a completed game. It will first
'update any relevant ticker scores, then
'update the scores for the current game in
'the corresponding schedule file.
Sub UpdateSchedule ()

    Shared scheduleFile$

    If schedGame(2) <= 32 Then

        For X = 0 To 1:
            SX$(schedGame(2) + 1, X) = gameTeams$(X)
        Next

        Open cfgPath$ + "TICKER" For Output As #1

        For I = 1 To 32:
            For I1 = 0 To 1:
                For I2 = 1 To 14
                    Print #1, SX%(I, I1, I2)
                Next
            Next
        Next

        For I = 1 To 32:
            For I1 = 0 To 1:
                Print #1, SX$(I, I1)
            Next
        Next

        For I = 1 To 32:
            Print #1, ST%(I)
        Next

        Close #1

    End If

    Open scheduleFile$ For Random As #1 Len = SCHEDULE_SIZE_BYTES

    For X = 0 To 20
        Field #1, X * 2 As X$, 2 As Q$(X + 1), SCHEDULE_SIZE_BYTES - 2 - 2 * X As X$
    Next

    Field #1, 42 As X$, 5 As Q$(22), 5 As Q$(23), 2 As Q$(24), 2 As Q$(25)

    schedOptions(13) = 1

    For X = 0 To 20:
        LSet Q$(X + 1) = MKI$(schedOptions(X))
    Next

    For X = 0 To 1:
        LSet Q$(22 + X) = diskIDs$(X)
    Next

    LSet Q$(24) = MKI$(score(0, 0))
    LSet Q$(25) = MKI$(score(1, 0))

    Put #1, schedGame(0) + schedGame(2)

    Close #1

    schedGame(2) = schedGame(2) + 1

    autoPlay = 1

End Sub


'----------------------------------------
'            SCOUT Subroutine
'----------------------------------------
'This subroutine makes some sort of adj-
'ustments to each team, but it's still not
'clear why it's called "SCOUT"
Sub SCOUT ()

    For scoutTeam = 0 To 1

        I2 = 0
        I3 = 0
        I4 = 0
        I5 = 0
        I6 = 0

        For I1 = 0 To 9
            If rbNumRec(scoutTeam, I1) <> 0 Then
                I2 = rbNumRec(scoutTeam, I1)
                I3 = 0
            End If
        Next I1

        For I1 = 0 To 9
            If I1 = 0 Then
                teamAverages(scoutTeam, 3) = teamAverages(scoutTeam, 3) + rbNumRec(scoutTeam, I1) * rbYdsPerC(scoutTeam, I1)
                teamAverages(scoutTeam, 3) = teamAverages(scoutTeam, 3) + wrYdsPerC(scoutTeam, I1) * (wrNumRec(scoutTeam, I1) - I2)
            End If

            If I1 > 0 And I1 < 10 And rbNumRec(scoutTeam, I1) <> 0 Then
                teamAverages(scoutTeam, 3) = teamAverages(scoutTeam, 3) + rbYdsPerC(scoutTeam, I1) * (rbNumRec(scoutTeam, I1) - I3)
            End If

            If I1 > 0 And I1 < 6 And wrNumRec(scoutTeam, I1) <> 0 Then
                teamAverages(scoutTeam, 3) = teamAverages(scoutTeam, 3) + wrYdsPerC(scoutTeam, I1) * (wrNumRec(scoutTeam, I1) - I6)
            End If

            If rbNumRec(scoutTeam, I1) <> 0 Then
                I3 = rbNumRec(scoutTeam, I1)
            End If

            If wrNumRec(scoutTeam, I1) <> 0 Then
                I6 = wrNumRec(scoutTeam, I1)
            End If

        Next I1

        teamAverages(scoutTeam, 3) = Int((teamAverages(scoutTeam, 3) * 3) / 100)

        I2 = 0
        I3 = 0
        I6 = 0

        For I1 = 0 To 9
            If rbRushContrib(scoutTeam, I1) <> 0 Then
                I4 = rbRushContrib(scoutTeam, I1)
                I5 = 0
            End If
        Next I1

        For I1 = 0 To 9
            If I1 = 0 Then
                teamAverages(scoutTeam, 0) = teamAverages(scoutTeam, 0) + rbRushContrib(scoutTeam, I1) * rbRushAvg(scoutTeam, I1)
                I2 = I2 + qbNumAtt(scoutTeam, I1) * qbCompPct(scoutTeam, I1)
                I3 = I3 + qbNumAtt(scoutTeam, I1) * qbPctInt(scoutTeam, I1)
            End If

            If I1 > 0 And rbRushContrib(scoutTeam, I1) <> 0 Then
                teamAverages(scoutTeam, 0) = teamAverages(scoutTeam, 0) + rbRushAvg(scoutTeam, I1) * (rbRushContrib(scoutTeam, I1) - I5)
            End If

            If I1 > 0 And I1 < 4 And qbNumAtt(scoutTeam, I1) <> 0 Then
                I2 = I2 + qbCompPct(scoutTeam, I1) * (qbNumAtt(scoutTeam, I1) - I6)
                I3 = I3 + qbPctInt(scoutTeam, I1) * (qbNumAtt(scoutTeam, I1) - I6)
            End If

            If rbRushContrib(scoutTeam, I1) <> 0 Then
                I5 = rbRushContrib(scoutTeam, I1)
            End If

            If qbNumAtt(scoutTeam, I1) <> 0 Then
                I6 = qbNumAtt(scoutTeam, I1)
            End If

        Next I1

        I1 = 1 - scoutTeam

        'Defensive Ratings
        teamAverages(scoutTeam, 0) = ((teamAverages(scoutTeam, 0) * 3) / 100) + ((leagRat_GAME(I1, 0)) * 3)
        teamAverages(scoutTeam, 0) = CInt(teamAverages(scoutTeam, 0)) / 10

        teamAverages(scoutTeam, 1) = CInt((I2 / 100) + leagRat_GAME(I1, 1))
        teamAverages(scoutTeam, 2) = CInt((I3 / 100) - leagRat_GAME(I1, 2))
        teamAverages(scoutTeam, 4) = (ydsPerPunt(scoutTeam, 0) * 2) + 28
        teamAverages(scoutTeam, 5) = (kickerFGPct(scoutTeam, activeKicker(scoutTeam)) * 5) + 25
        teamAverages(scoutTeam, 6) = kickerPATPct(scoutTeam, activeKicker(scoutTeam))

        XE = ydsPerComp(I1) / 100

        If XE < 0.5 Then
            XD(I1) = Int(XE * 30)
        End If
        If XE > 0.5 Then
            XD(I1) = Int(((1 - XE) * 30) * -1)
        End If

        If scoutTeam = gameLoc Then
            'Home field
            teamAverages(scoutTeam, 0) = teamAverages(scoutTeam, 0) + .3
            teamAverages(scoutTeam, 1) = teamAverages(scoutTeam, 1) + 3

        Else
            'Away (not neutral)
            If gameLoc <> 2 Then
                teamAverages(scoutTeam, 0) = teamAverages(scoutTeam, 0) - .3
                teamAverages(scoutTeam, 1) = teamAverages(scoutTeam, 1) - 3
            End If

        End If

    Next scoutTeam

End Sub


'----------------------------------------
'          HALFSTART Subroutine
'----------------------------------------
'This subroutine resets the game parameters
'for a new half: yard line, possession,
'new set of downs, timeouts, etc.
Sub HALFSTART ()

    Shared openKickTeam, winTeam

    'Team to Kick/Receive

    If quarter = 3 Then
        'Start of 2nd half: team that received now kicks
        P1 = 1 - openKickTeam
        D = openKickTeam
    Else
        'Other periods - based on coin toss winner
        P1 = winTeam
        D = 1 - winTeam
    End If

    'Timeouts
    timeouts(0) = 3
    timeouts(1) = 3

    '1st and 10
    currDown = 1
    ydsToFirst = 10

    lineToGainOffset = -ydsToFirst

    'This is a new half, new kickoff
    'Don't assess penalty for kickoff distance
    Call KickoffLine(0, 0)

End Sub


'----------------------------------------
'         CHOOSEKICKER Subroutine
'----------------------------------------
'This subroutine gives the user a choice
'of kicker for a kicking attempt.
Sub CHOOSEKICKER (currTeam)

    Color , 1
    Cls

    Call OPTIONBOX(10)

    Locate , 31: Print "SELECT KICKER": Print
    Locate , 18
    Print " # NAME            FG%  %ATT  EP%  %ATT"

    For I = 0 To 1

        If kicker$(currTeam, I) <> "XXX" And kicker$(currTeam, I) <> "END" And kicker$(currTeam, I) <> "" Then
            Locate , 18
            Print I; "-"; kicker$(currTeam, I);
            Locate , 36
            Print Using " ###   ###  ###   ###"; kickerFGPct(currTeam, I) * 5 + 25, kickerFGContrib(currTeam, I), kickerPATPct(currTeam, I), kickerPATContrib(currTeam, I)
        End If

        Locate , 1

    Next I

    Print

    Locate , 19: Print "SELECT (0-1) ";

    Do
        I$ = GetKeyPress$
        choice = Val(I$)
    Loop Until choice = 0 Or choice = 1

    Screen , , 0, 0

    activeKicker(currTeam) = choice

End Sub


'----------------------------------------
'           PLACEPBP Subroutine
'----------------------------------------
'This subroutine is used to position the
'Play-by-Play text in the screen, taking
'care to center the text as well.
Sub PLACEPBP ()

    Color 14 - 7 * BW, 1 - BW

    pbpRow = 25

    For I = 1 To MAX_PBP_LINES

        stringOutput$ = _Trim$(Left$(pbpText$(I), 74))

        Locate pbpRow + I - 1, 3
        Print String$(74, 46);

        Locate pbpRow + I - 1, 3
        Print " "; stringOutput$; " "

    Next

End Sub


'----------------------------------------
'         DISPWEATHER Subroutine
'----------------------------------------
'This subroutine displays the current
'weather and wind conditions
Sub DISPWEATHER ()

    Color 15 * 1 - BW, 2 + 5 * BW

    Locate 7, 20

    Print "WIND: ";

    If climate(1) = 0 Then
        Print "NONE ";
    End If
    If climate(1) < 0 And climate(1) >= -3 Then
        Print "LIGHT ";
    End If
    If climate(1) <= -4 Then
        Print "STRONG ";
    End If

    If climate(1) <> 0 Then

        Select Case climate(0)

            Case P1 'Tailwind
                Print "+";

            Case D 'Headwind
                Print "-";

            Case 2 'Crosswind
                Print "X";

        End Select

    End If

    Locate , 40
    Print "WEATHER: ";

    If climate(4) = 0 Then
        Print "GOOD"
    End If
    If climate(4) = -1 Then
        Print "RAIN/SNOW"
    End If
    If climate(4) = -2 Then
        Print "DOWNPOUR/BLIZZARD"
    End If

End Sub


'----------------------------------------
'         CHANGEPOSS Subroutine
'----------------------------------------
'This subroutine literally just swaps the
'indicators as to which team in the arrays
'is defense and which is on offense.
Sub CHANGEPOSS ()

    Swap P1, D

End Sub


'----------------------------------------
'         SetKickFoul Subroutine
'----------------------------------------
'This subroutine handles a pre-snap foul
'that leads to a free play for a punt or
'blocked kick. This is so we can make
'sure the decision is handled after the
'play is over
Sub SetKickFoul (penalty)

    Shared pendingPenString$, pendingPenYds!

    penalty = 0
    kickPending = 1
    pbpString$ = pendingPenString$
    'Flip penalty yards because possession changes
    penaltyYds! = -pendingPenYds!

End Sub


'----------------------------------------
'          SETSCREEN Subroutine
'----------------------------------------
'This subroutine essentially draws the
'football field and scoreboard on a fresh
'graphic screen. It has been gutted to
'create the DisplayField routine as one
'that is separate.
Sub SETSCREEN ()

    Screen , , 0, 0

    Color 0, 0

    Cls

    Call DisplayField

End Sub


'----------------------------------------
'          Scoreboard Subroutine
'----------------------------------------
' Draws the latest score on the screen
Sub Scoreboard

    Screen , , 0, 0

    Locate 2, 1

    Color 15, 1 + BW * 6

    'Outline box for score / TO's
    Print Chr$(219); String$(40, 223)
    Print Chr$(219)
    Print Chr$(219)
    Print Chr$(219)

    Locate 2, 42
    Color 1 + BW * 6, 0
    Print Chr$(220)

    Locate 3, 2, 0
    Color 15 * (1 - BW), 1 + BW * 6

    'Quarter Headings
    Print String$(19, 32);

    If quarter <= 4 Then

        Print "1  2  3  4      ";

    Else

        If quarter = 5 Then
            Print "1  2  3  4  OT  ";
        Else

            Locate 3, 2
            Print String$(39, 32);
            Locate , 19

            Select Case quarter

                Case 5 To 8
                    minQtr = 5

                Case 9 To 12
                    minQtr = 9

            End Select

            For J = minQtr To quarter
                Print Using "OT# "; J - 4;
            Next J
        End If

    End If

    Locate , 37: Print "T  TO ";

    'Score
    For I = 0 To 1

        Locate I + 4, 2
        Print "  ";

        Color teamRat_GAME(I, 2), teamRat_GAME(I, 1)
        Print gameTeams$(I);

        Color 15 * (1 - BW), 1 + BW * 6
        Print Tab(36);

        Locate I + 4, 20

        If quarter <= 5 Then

            For J = 1 To quarter
                Print Using "## "; score(I, J);
            Next J

        Else

            Select Case quarter

                Case 5 To 8
                    minQtr = 5

                Case 9 To 12
                    minQtr = 9

            End Select

            For J = minQtr To quarter
                If I > 1 Or K > 20 Then
                    Print #10, "I = "; I; "; J = "; J
                End If
                Print Using "##  "; score(I, J);
            Next J

        End If

        Locate , 35
        Print Using "###   # "; score(I, 0); timeouts(I)

    Next I

    Locate 4 + P1, 3
    Print "*";

    Locate 5 - P1, 3
    Print " ";

    Locate 6, 1
    Color 0, 1 + BW * 6
    Print Chr$(219); String$(41, 220);

    'Outline box for down / distance
    Locate 2, 45
    Color 15, 4 + BW * 3
    Print Chr$(219); String$(34, 223);

    Locate 3, 45
    Print Chr$(219);

    Locate 4, 45
    Print Chr$(219);

    Locate 5, 45
    Print Chr$(219);

    Locate 2, 80
    Color 0: Print Chr$(223);

End Sub


'----------------------------------------
'        DisplayField Subroutine
'----------------------------------------
'This subroutine draws the football field
'and scoreboard.
Sub DisplayField ()

    Color 15, 1 + BW * 6

    Print

    Call Scoreboard

    'Display Status (Clock/Down/Yardage)
    Call YARDLINE
    Call DisplayClockDown

    Color 15 * (1 - BW), 2 + 5 * BW

    'Display field background
    fieldHeight = 16 '12

    For I = 7 To (7 + fieldHeight):
        Locate I, 1
        Print String$(80, 32);
    Next I

    Call DISPWEATHER

    'Replaced special characters with Chr$ references
    'This keeps modern text editors from messing things up

    'Print top row yard markers
    Locate 8, 4
    Color 15 * (1 - BW), 2 + 5 * BW
    Print Chr$(218) + String$(3, 196);

    For II = 1 To 21
        Print String$(2, 196) + Chr$(194);
    Next

    Print String$(5, 196) + Chr$(191);

    'Print end zones and major yard markers
    markers$ = Chr$(179) + String$(5, 176)

    For II = 1 To 20
        markers$ = markers$ + Chr$(179) + "  "
    Next

    markers$ = markers$ + Chr$(179) + String$(5, 176) + Chr$(179)

    '9 to 17
    For II = 9 To (5 + fieldHeight)
        Locate II, 4
        Print markers$
    Next

    'Print bottom row yard markers
    'Locate 18, 4
    Locate 22, 4
    Print Chr$(192) + String$(5, 196);

    For II = 1 To 21
        Print Chr$(193) + String$(2, 196);
    Next

    Print String$(3, 196) + Chr$(217);

    'Print minor yard markers
    For II = 10 To 67 Step 3
        For J = 1 To 2
            'Locate 11, II + J
            Locate 13, II + J
            Print Chr$(34);
            'Locate 16, II + J
            Locate 18, II + J
            Print Chr$(34);
        Next
    Next

    'Print major yard numbers
    For II = 1 To 9
        'For J = 9 To 17 Step 8
        For J = 9 To (5 + fieldHeight) Step 12
            Locate J, II * 6 + 9
            Print Using "#" + Chr$(179) + "0"; II + 2 * (II - 5) * (II > 5);
        Next
    Next

    'Print play-by-play box
    pbpRow = 24
    'Locate pbpRow, 1: Print Tab(79)

    Color 14 - 7 * BW, 1 - BW
    'Locate pbpRow, 1: Print String$(80, 32);
    Locate pbpRow, 1: Print Chr$(219); String$(78, 223); Chr$(219);
    Locate pbpRow + 1, 1: Print Chr$(219) + " "; String$(76, 46); " " + Chr$(219);
    Locate pbpRow + 2, 1: Print Chr$(219) + " "; String$(76, 46); " " + Chr$(219);
    Locate pbpRow + 3, 1: Print Chr$(219) + " "; String$(76, 46); " " + Chr$(219);
    Locate pbpRow + 4, 1: Print Chr$(219) + " "; String$(76, 46); " " + Chr$(219);
    Locate pbpRow + 5, 1: Print Chr$(219); String$(78, 220); Chr$(219);

End Sub


'----------------------------------------
'          YARDLINE Subroutine
'----------------------------------------
'This subroutine calculates the yardline
'for the ball. This is needed because our
'variables for tracking position only use
'yards to endzone.
Sub YARDLINE ()

    If ydsToScore > 50 Then
        ydLineTeam = 100 - ydsToScore
    Else
        ydLineTeam = ydsToScore
    End If

End Sub


'----------------------------------------
'       GetValidRunner Subroutine
'----------------------------------------
'This subroutine works with the team's
'list of runners to get a random RB
'for contributions to the current play.
'Checks are done to ensure a QB is NOT
'chosen, including one on the bench
'(unless they have rec's, which typically
'indicates a multipurpose player.
Sub GetValidRunner (teamIdx, rbIdx, checkPass, runnerStatus)

    'Pick random ball carrier based on contribution %
    Call Rolld100(carrContrib)

    For I = 9 To 0 Step -1
        If carrContrib <= rbRushContrib(teamIdx, I) Then
            rbIdx = I
        End If
    Next I

    runnerStatus = 0

    Do

        doneChecking = 0

        If IsOffensePC And rbacks$(teamIdx, rbIdx) = qbacks$(teamIdx, qbNumber(teamIdx)) And checkPass = 1 Then

            'QB was chosen as a runner on a run play.
            'More mobile QBs keep the designed run most of the time
            'The rest of the time, choose a pass play instead.
            'These passing scenarios will generate scrambles / etc.
            Call Rolld100(keepRoll)

            If ruleOptType = 0 Then
                'College: keep chance follows how much of the QB's carries are designed runs
                'keepShare = rbRushContrib(teamIdx, rbIdx)
                'If rbIdx > 0 Then
                    'keepShare = keepShare - rbRushContrib(teamIdx, rbIdx - 1)
                'End If
                keepShare = GetQBGroupShare%(teamIdx)
                keepChance = GetQBKeepPctColl%(qbMobility(teamIdx), keepShare, leagRat_GAME(teamIdx, 7), leagRat_GAME(teamIdx, 5))
            Else
                keepChance = GetQBKeepPctPro%(qbMobility(teamIdx))
            End If

            If keepRoll <= keepChance Then

                '-- REMOVE ME --
                qbTally(teamIdx, 1) = qbTally(teamIdx, 1) + 1

                runnerStatus = 0
                doneChecking = 1

            Else
                'A failed keep roll hands the run to a regular back
                'The QB's file carry share includes scrambles, sneaks and
                'kneels, which the game generates separately, so the call
                'stays a run instead of turning into a pass

                '-- REMOVE ME --
                qbTally(teamIdx, 2) = qbTally(teamIdx, 2) + 1


                vrReroll = 0

                vrTries = 0

                Do

                    Call Rolld100(carrContrib)
                    vrPick = 9
                    For I = 9 To 0 Step -1
                        If carrContrib <= rbRushContrib(teamIdx, I) Then
                            vrPick = I
                        End If
                    Next I

                    vrOK = 0
                    If rbacks$(teamIdx, vrPick) <> qbacks$(teamIdx, qbNumber(teamIdx)) Then
                        If vrPick <> qbRushIdx(teamIdx, 0) And vrPick <> qbRushIdx(teamIdx, 1) And vrPick <> qbRushIdx(teamIdx, 2) And vrPick <> qbRushIdx(teamIdx, 3) Then
                            vrOK = 1
                        End If
                    End If

                    vrTries = vrTries + 1

                Loop Until vrOK = 1 Or vrTries >= 10

                If vrOK = 1 Then
                    rbIdx = vrPick
                    vrReroll = 1
                End If

                If vrReroll = 0 Then

                    Call Rolld100(RN0)

                    Select Case RN0

                        Case 0 To 12
                            playCall = 10

                        Case 13 To 25
                            playCall = 13

                        Case 26 To 85
                            playCall = 11

                        Case 86 To 100
                            playCall = 12

                    End Select

                    runnerStatus = 1
                    doneChecking = 1

                End If

            End If

        Else

            If rbIdx = qbRushIdx(teamIdx, 0) Or rbIdx = qbRushIdx(teamIdx, 1) Or rbIdx = qbRushIdx(teamIdx, 2) Or rbIdx = qbRushIdx(teamIdx, 3) Then

                If rbNumRec(teamIdx, rbIdx) <= 0 Then

                    currBack = 0
                    reassigned = 0

                    Do While currBack <= 9 And reassigned = 0
                        If rbacks$(teamIdx, currBack) = qbacks$(teamIdx, qbNumber(teamIdx)) Then
                            rbIdx = currBack
                            reassigned = 1
                        End If
                        currBack = currBack + 1
                    Loop

                    If reassigned = 0 Then
                        runnerStatus = 2
                        doneChecking = 1
                    Else
                        If checkPass = 0 Then

                            If isReverse = 1 Then
                                'reverse abandoned - reassign to active QB
                                runnerStatus = 4
                            Else
                                'option run - reassign to active QB
                                runnerStatus = 0
                            End If

                            doneChecking = 1
                        Else
                            'checkPass = 1 - loop again to re-validate reassigned rbIdx
                        End If
                    End If

                Else
                    runnerStatus = 3
                    doneChecking = 1
                End If

            Else

                doneChecking = 1

            End If

        End If

    Loop Until doneChecking = 1


    '-- REMOVE ME --
    'TALLY: runner pick results per team-game (read and zeroed in the TS print)
    If runnerStatus = 0 Or runnerStatus = 1 Then
        qbTally(teamIdx, 0) = qbTally(teamIdx, 0) + 1
        If runnerStatus = 1 Then
            'qbTally(teamIdx, 2) = qbTally(teamIdx, 2) + 1
        Else
            If rbIdx = qbRushIdx(teamIdx, 0) Or rbIdx = qbRushIdx(teamIdx, 1) Or rbIdx = qbRushIdx(teamIdx, 2) Or rbIdx = qbRushIdx(teamIdx, 3) Then
                'qbTally(teamIdx, 1) = qbTally(teamIdx, 1) + 1
            End If
        End If
    End If


End Sub


'----------------------------------------
'          GOALLINE Subroutine
'----------------------------------------
'This subroutine calculates the yardage
'gained / lost from plays when close to
'the goal line.
Sub GOALLINE ()

    ' *** GOAL LINE DEFENSE ***
    Call Rolld100(RN6)

    If (rushEra = 0 And (dLine = 4 Or dLine = 7)) Then
        'This is the code as originally written
        'The game, as currently written, will never execute the Below
        'This routine only gets called if goal line is explicitly chosen

        Select Case ydLine

            'Start at 94.999
            Case Is < 95.999
                Select Case RN6
                    Case 1 To 14: ydsGained = 6
                    Case 15 To 17: ydsGained = 4
                    Case 18 To 29: ydsGained = 3
                    Case 30 To 43: ydsGained = 2
                    Case 44 To 63: ydsGained = 1
                    Case 64 To 77: ydsGained = 0
                    Case 78 To 84: ydsGained = -1
                    Case 85 To 91: ydsGained = -2
                    Case 92 To 98: ydsGained = -3
                    Case 99 To 100: ydsGained = -4
                End Select

            Case Is < 96.999
                Select Case RN6
                    Case 1 To 29: ydsGained = 5
                    Case 30 To 31: ydsGained = 3
                    Case 32 To 45: ydsGained = 2
                    Case 46 To 72: ydsGained = 1
                    Case 73 To 86: ydsGained = 0
                    Case 87 To 90: ydsGained = -1
                    Case 91: ydsGained = -2
                    Case 92 To 94: ydsGained = -3
                    Case 95 To 97: ydsGained = -4
                    Case 98 To 100: ydsGained = -5
                End Select

            Case Is < 97.999
                Select Case RN6
                    Case 1 To 24: ydsGained = 4
                    Case 25 To 28: ydsGained = 2
                    Case 29 To 69: ydsGained = 1
                    Case 70 To 85: ydsGained = 0
                    Case 86 To 88: ydsGained = -1
                    Case 89 To 93: ydsGained = -2
                    Case 94 To 100: ydsGained = -4
                End Select

            Case Is < 98.999
                Select Case RN6
                    Case 1 To 43: ydsGained = 3
                    Case 44 To 65: ydsGained = 1
                    Case 66 To 83: ydsGained = 0
                    Case 84 To 92: ydsGained = -1
                    Case 93 To 94: ydsGained = -2
                    Case 95 To 100: ydsGained = -4
                End Select

            Case Else
                Select Case RN6
                    Case 1 To 57: ydsGained = 2
                    Case 58 To 74: ydsGained = 0
                    Case 75 To 83: ydsGained = -1
                    Case 84 To 90: ydsGained = -2
                    Case 91 To 97: ydsGained = -3
                    Case 98 To 100: ydsGained = -4
                End Select

        End Select

    Else
        'These impacts are typically covered by
        'an explicit goal line defense
        Select Case ydLine

            'Start at 94.999
            Case Is < 95.999
                Select Case RN6
                    Case 1 To 17: ydsGained = 6
                    Case 18 To 22: ydsGained = 4
                    Case 23 To 35: ydsGained = 3
                    Case 36 To 52: ydsGained = 2
                    Case 53 To 76: ydsGained = 1
                    Case 77 To 93: ydsGained = 0
                    Case 94 To 100: ydsGained = -1
                End Select

            Case Is < 96.999
                Select Case RN6
                    Case 1 To 26: ydsGained = 5
                    Case 27 To 29: ydsGained = 3
                    Case 30 To 49: ydsGained = 2
                    Case 50 To 78: ydsGained = 1
                    Case 79 To 94: ydsGained = 0
                    Case 95 To 100: ydsGained = -1
                End Select

            Case Is < 97.999
                Select Case RN6
                    Case 1 To 27: ydsGained = 4
                    Case 28 To 32: ydsGained = 2
                    Case 33 To 80: ydsGained = 1
                    Case 81 To 98: ydsGained = 0
                    Case 99 To 100: ydsGained = -1
                End Select

            Case Is < 98.999
                Select Case RN6
                    Case 1 To 46: ydsGained = 3
                    Case 47 To 72: ydsGained = 1
                    Case 73 To 91: ydsGained = 0
                    Case 92 To 100: ydsGained = -1
                End Select

            Case Else
                Select Case RN6
                    Case 1 To 61: ydsGained = 2
                    Case 62 To 96: ydsGained = 0
                    Case 97 To 100: ydsGained = -1
                End Select

        End Select

    End If

    Call Rolld100(RN7)

    If rushBase <= 30 Then
        'Added this to avoid scenarios where the rushing average from
        'OTHERS was negative, therefore leading to a negative index
        If rushBase <= 0 Then
            rushBase = 1
        End If

        If RN7 <= goalLnYdAdj(rushBase, 1) Then
            ydsGained = ydsGained + goalLnYdAdj(rushBase, 2)
        End If

    Else
        If RN7 <= goalLnYdAdj(30, 1) Then
            ydsGained = ydsGained + goalLnYdAdj(30, 2)
        End If

    End If

End Sub


'----------------------------------------
'          NAMEEDIT Subroutine
'----------------------------------------
'This subroutine trims all the spaces from
'team names, mascot names and player names.
Sub NAMEEDIT ()

    For I = 0 To 1

        gameTeams$(I) = RTrim$(gameTeams$(I))
        gameMascots$(I) = RTrim$(gameMascots$(I))

        For I1 = 0 To 9:
            rbacks$(I, I1) = RTrim$(rbacks$(I, I1))
        Next I1

        For I1 = 0 To 5:
            wdRec$(I, I1) = RTrim$(wdRec$(I, I1))
        Next I1

        For I1 = 0 To 3:
            qbacks$(I, I1) = RTrim$(qbacks$(I, I1))
        Next I1

        For I1 = 0 To 2:
            kickRet$(I, I1) = RTrim$(kickRet$(I, I1))
        Next I1

        For I1 = 0 To 2:
            pret$(I, I1) = RTrim$(pret$(I, I1))
        Next I1

        punter$(I, 0) = RTrim$(punter$(I, 0))

        For I1 = 0 To 1:
            kicker$(I, I1) = RTrim$(kicker$(I, I1))
        Next I1

        For I1 = 0 To 14:
            defSackNames$(I, I1) = RTrim$(defSackNames$(I, I1))
        Next I1

        For I1 = 0 To 9
            defInts$(I, I1) = RTrim$(defInts$(I, I1))
        Next I1

    Next I

End Sub


'----------------------------------------
'          SCOUTREPT Subroutine
'----------------------------------------
'This subroutine clears the screen so it
'can print a quick scouting report
Sub SCOUTREPT ()

    Call OPTIONBOX(13)
    Locate 8, 30: Print "SCOUTING REPORT"

    Locate 10, 30
    Color teamRat_GAME(0, 2), teamRat_GAME(0, 1): Print gameTeams$(0);

    Color 0, 7
    Locate , 52
    Color teamRat_GAME(1, 2), teamRat_GAME(1, 1): Print gameTeams$(1)

    Color 0, 7
    Print
    Locate , 12
    Print "RUSH AVG.";
    Locate , 34: Print Using "#.#"; teamAverages(0, 0);
    Locate , 56: Print Using "#.#"; teamAverages(1, 0)

    Locate , 12: Print "FUM %";
    Locate , 34: Print leagRat_GAME(0, 3) + leagRat_GAME(1, 4);
    Locate , 56: Print leagRat_GAME(1, 3) + leagRat_GAME(0, 4)

    Locate , 12: Print "COMP %";
    Locate , 34: Print teamAverages(0, 1);
    Locate , 56: Print teamAverages(1, 1)

    Locate , 12: Print "INT %";
    Locate , 34: Print teamAverages(0, 2);
    Locate , 56: Print teamAverages(1, 2)

    Locate , 12: Print "YDS/COMP";
    Locate , 34: Print Using "##.#"; teamAverages(0, 3) + XD(1);
    Locate , 56: Print Using "##.#"; teamAverages(1, 3) + XD(0)

    Locate , 12: Print "PUNT AVG";
    Locate , 34: Print teamAverages(0, 4);
    Locate , 56: Print teamAverages(1, 4)

    Locate , 12: Print "FG % ";
    Locate , 34: Print teamAverages(0, 5);
    Locate , 56: Print teamAverages(1, 5)

    Locate , 12: Print "EP % ";
    Locate , 34: Print teamAverages(0, 6);
    Locate , 56: Print teamAverages(1, 6)

    Locate , 12: Print "SACKED %";
    Locate , 34: Print leagRat_GAME(0, 5) + leagRat_GAME(1, 6);
    Locate , 56: Print leagRat_GAME(1, 5) + leagRat_GAME(0, 6)

    Locate , 12: Print "RUN/PASS %";
    Locate , 34: Print leagRat_GAME(0, 7);
    Locate , 56: Print leagRat_GAME(1, 7)

    Locate 12, 38
    If teamAverages(0, 0) - (leagRat_GAME(1, 0) * .3) > 4.5 And leagRat_GAME(0, 7) < 50 Then Print "*";

    Locate 12, 60
    If teamAverages(1, 0) - (leagRat_GAME(0, 0) * .3) > 4.5 And leagRat_GAME(1, 7) < 50 Then Print "*";

    Locate 16, 38
    If teamAverages(0, 3) >= 18 Then Print "*";

    Locate 16, 60
    If teamAverages(1, 3) >= 18 Then Print "*";

    I$ = GetKeyPress$

    Screen , , 0, 0

End Sub


'----------------------------------------
'          ADDBACKS Subroutine
'----------------------------------------
'This subroutine adds quarterbacks with
'rushing attempts to the list of running
'backs
Sub ADDBACKS ()

    For I = 0 To 1

        For I1 = 0 To 9

            For I2 = 0 To 3

                If rbacks$(I, I1) = qbacks$(I, I2) Then
                    gameStatsPlayer(I, I1, 0) = gameStatsPlayer(I, I1, 0) + gameStatsPlayer(I, I2 + 10, 0)
                    gameStatsPlayer(I, I1, 1) = gameStatsPlayer(I, I1, 1) + gameStatsPlayer(I, I2 + 10, 1)
                    gameStatsPlayer(I, I1, 2) = gameStatsPlayer(I, I1, 2) + gameStatsPlayer(I, I2 + 10, 2)
                    gameStatsPlayer(I, I2 + 10, 0) = 0
                    gameStatsPlayer(I, I2 + 10, 1) = 0
                    gameStatsPlayer(I, I2 + 10, 2) = 0
                End If

            Next I2

        Next I1

    Next I

End Sub


'----------------------------------------
'           ONSIDE Subroutine
'----------------------------------------
'This subroutine handles the resolution of
'an onside kick and the associated text in
'the Play-by-Play
Sub ONSIDE ()

    pbpString$ = kicker$(P1, activeKicker(P1)) + " IS PLACING THE BALL ON THE TEE"
    Call PBP

    If d100% <= 50 Then
        pbpString$ = gameTeams$(P1) + " LINE UP FOR THE KICKOFF"
    Else
        pbpString$ = gameMascots$(P1) + " LINE UP FOR THE KICKOFF"
    End If

    Call PBP

    pbpString$ = "IT'S AN ONSIDE KICK!!"
    Call PBP

    'Kick distance 5-25 yards
    okDist = (Rnd(1) * 21) + 5

    ydLine = ydLine + okDist
    ydsGained = okDist

    Call AddPossessionTime(P1, 4, 7)

    If ruleOptType <> 0 And ruleOptPro >= 8 Then

        'Pro Football, no running start allowed
        If ruleOptPro = 8 Or ruleOptPro = 9 Then
            '5-13% chance
            onsideSuccess = (Rnd(1) * 9) + 5
        Else
            '2024+: no surprise
            '4-6%
            onsideSuccess = (Rnd(1) * 3) + 4
        End If

    Else
        'College Football / Pro before 2018
        '18-21%
        onsideSuccess = (Rnd(1) * 4) + 18
    End If

    If ydsGained < (10 - YDS_TOLERANCE!) Then

        pbpString$ = "BALL DID NOT TRAVEL 10 YDS"
        Call PBP
        ydLine = 100 - ydLine

        Call CHANGEPOSS

    Else

        If d100% <= onsideSuccess Then

            'Kicking team recovers
            pbpString$ = gameTeams$(P1) + " RECOVERS !!!"
            Call PBP

            'Update possession for OFF (kicking team) - onside kick
            If isOT = 1 And (overtimeOpt = 1 Or overtimeOpt = 2 Or overtimeOpt >= 6) Then
                nbrPossOT(P1) = 1
            End If

        Else

            'Receiving team gets it
            pbpString$ = gameTeams$(D) + " RECOVERS"
            Call PBP
            ydLine = 100 - ydLine

            Call CHANGEPOSS

        End If

    End If

End Sub


'----------------------------------------
'        OTPeriodChoices Subroutine
'----------------------------------------
'College overtime, before each period:
'   one team chooses to attack, defend,
'   or pick the end of the field; the other
'   team takes the remaining option.
'First choice:
'   toss winner in the 1st, 3rd, 5th... overtime (quarter 5, 7, 9),
'   toss loser in the 2nd, 4th... (no new coin toss).
'Both possessions in the period attack the chosen end (otEndDir).
Sub OTPeriodChoices ()

    Shared winTeam

    Dim chooser, endTeam, sideTeam, firstChoice, endChoice, sideChoice

    If quarter Mod 2 = 1 Then
        chooser = winTeam
    Else
        chooser = 1 - winTeam
    End If

    'Chooser: 1 = attack first, 2 = defend first, 3 = choose the end
    If (playerMode = 1 And compTeam = chooser) Or playerMode = 2 Then
        firstChoice = 2
    Else
        Call OPTIONBOX(9)
        Print gameTeams$(chooser); " DO YOU ELECT TO:"
        Locate 12, 14
        Locate , 14: Print "1 - ATTACK"
        Locate , 14: Print "2 - DEFEND"
        Locate , 14: Print "3 - CHOOSE THE END OF THE FIELD"

        Do
            I$ = GetKeyPress$
            firstChoice = Val(I$)
        Loop Until firstChoice >= 1 And firstChoice <= 3

        Screen , , 0, 0
    End If

    If firstChoice = 3 Then
        endTeam = chooser
        sideTeam = 1 - chooser
    Else
        endTeam = 1 - chooser
        sideTeam = chooser
        sideChoice = firstChoice
    End If

    'End of the field: 1 = offenses attack with the wind, 2 = into the wind
    If (playerMode = 1 And compTeam = endTeam) Or playerMode = 2 Then
        endChoice = 1
    Else
        Call OPTIONBOX(7)
        Print gameTeams$(endTeam); " DO YOU ELECT TO:"
        Locate 12, 14
        Locate , 14: Print "1 - BOTH TEAMS WITH WIND"
        Locate , 14: Print "2 - BOTH TEAMS AGAINST WIND"

        Do
            I$ = GetKeyPress$
            endChoice = Val(I$)
        Loop Until endChoice >= 1 And endChoice <= 2

        Screen , , 0, 0
    End If

    If endChoice = 1 Then
        otEndDir = windScreenDir
    Else
        otEndDir = 1 - windScreenDir
    End If

    'If the chooser took the end, the other team picks attack or defend
    If firstChoice = 3 Then
        If (playerMode = 1 And compTeam = sideTeam) Or playerMode = 2 Then
            sideChoice = 2
        Else
            Call OPTIONBOX(7)
            Print gameTeams$(sideTeam); " DO YOU ELECT TO:"
            Locate 12, 14
            Locate , 14: Print "1 - ATTACK"
            Locate , 14: Print "2 - DEFEND"

            Do
                I$ = GetKeyPress$
                sideChoice = Val(I$)
            Loop Until sideChoice >= 1 And sideChoice <= 2

            Screen , , 0, 0
        End If
    End If

    'Offense for the first possession of the period
    If sideChoice = 1 Then
        P1 = sideTeam
    Else
        P1 = 1 - sideTeam
    End If
    D = 1 - P1

End Sub


'----------------------------------------
'        DecideFGBlock Subroutine
'----------------------------------------
'Uses a weighted scoring system to check
'how likely a team is to attempt a block
'on the FG. A blockScore (0 to 100) is
'built up by evaluating each situational
'factor, which adds weight to the score.
'If the final BlockScore meets or exceeds
'the threshold, the team attempts a block.
Sub DecideFGBlock (fgFormation)

    Dim blockScore
    Dim scoreAfterFG, scoreDiffDef
    Dim threshold

    blockScore = 0
    fgFormation = 2

    scoreDiffDef = score(D, 0) - score(P1, 0)

    ' A made FG adds 3 to the offense, so the NEW diff would be:
    scoreAfterFG = scoreDiffDef - 3

    If ruleOptType = 0 Then
        threshold = BLOCK_THRESHOLD_COLLEGE
    Else
        threshold = BLOCK_THRESHOLD_NFL
    End If

    ' ============================================================
    ' FACTOR 1: OVERTIME LOGIC
    ' Evaluated first because OT scenarios can be near-instant decisions.
    ' ============================================================
    If isOT = 1 Then

        If ruleOptType = 0 And ((overtimeOpt = 4 Or overtimeOpt = 5)) Then

            ' College - Alternating possession OT.
            ' If offense scores here, defending team still gets
            ' their possession. A block is important but not
            ' do-or-die like NFL sudden death.
            Select Case scoreAfterFG

                Case -3 To -1
                    ' FG gives offense the lead - high
                    blockScore = blockScore + 35

                Case 0 To 2
                    ' FG ties or nearly ties - moderate
                    blockScore = blockScore + 25

                Case Is >= 3
                    ' FG still leaves def team ahead - low urgency
                    blockScore = blockScore + 10

            End Select

        Else
            ' Sudden-death style OT (later rounds).
            ' A made FG ends the game. Near-certain block attempt.
            blockScore = blockScore + 45
        End If

    End If


    ' ============================================================
    ' FACTOR 2: SCORE DIFFERENTIAL (what does this FG do to the game?)
    ' This is the heaviest factor in regular game / non-sudden-death.
    ' ScoreAfterFG is evaluated in buckets.
    ' ============================================================
    Select Case scoreAfterFG

        Case Is <= -14
            ' Blowout loss - FG changes nothing meaningful
            blockScore = blockScore + 2

        Case -13 To -7
            ' Large deficit - FG narrows it but still 2+ scores back
            blockScore = blockScore + 8

        Case -6 To -4
            ' Deficit cut to roughly 1 score (but not within 3)
            blockScore = blockScore + 22

        Case -3 To -1
            ' FG GIVES OFFENSE THE LEAD (critical)
            blockScore = blockScore + 38

        Case 0
            ' FG TIES THE GAME (very critical)
            blockScore = blockScore + 40

        Case 1 To 3
            ' Def team still leads, but lead shrinks to 1-3
            ' (FG would make it very tight)
            blockScore = blockScore + 30

        Case 4 To 7
            ' Def team leads by a comfortable margin after FG
            blockScore = blockScore + 12

        Case Is <= 8
            ' Blowout lead - FG is meaningless, don't risk it
            blockScore = blockScore + 0

    End Select

    ' ============================================================
    ' FACTOR 3: TIME REMAINING
    ' Late-game scenarios amplify urgency significantly.
    ' ============================================================
    Select Case SecondsLeft
        Case 0 To 30 ' Final 30 seconds - maximum urgency
            blockScore = blockScore + 18

        Case 31 To 120 ' Under 2 minutes - high urgency
            blockScore = blockScore + 14

        Case 121 To 300 ' 2-5 minutes left - elevated urgency
            blockScore = blockScore + 8

        Case 301 To 900 ' 5-15 minutes left - situational
            blockScore = blockScore + 3

        Case Else ' More than 15 minutes - low time-based urgency
            blockScore = blockScore + 0
    End Select

    ' ============================================================
    ' FACTOR 4: FIELD GOAL DISTANCE
    ' Longer kicks are harder and have more hang time.
    ' Teams are more willing to gamble on blocking longer attempts.
    ' ============================================================
    Select Case FieldGoalDistance%

        Case 0 To 39
            ' Short/reliable range - minimal distance incentive
            blockScore = blockScore + 0

        Case 40 To 44
            ' Mid range - slight block incentive
            blockScore = blockScore + 3

        Case 45 To 49
            ' Mid-long range - moderate block incentive
            blockScore = blockScore + 7

        Case Is >= 50
            ' 50+ yards - long kick, high block incentive
            blockScore = blockScore + 12

    End Select

    ' ============================================================
    ' FINAL DECISION
    ' If blockScore meets or exceeds the league-appropriate threshold,
    ' the defending team commits to a block formation.
    ' ============================================================
    If blockScore >= threshold Then
        fgFormation = 1
    Else
        fgFormation = 2
    End If

End Sub


'----------------------------------------
'         INCOMPLETE Subroutine
'----------------------------------------
'This subroutine develops the Play-by-play
'text string for an incomplete pass.
'Cause of the incompletion is weighted by NFL charting data
'(FTN 2022-23 incompletions: drop / defensed / throwaway / other)
Sub INCOMPLETE ()

    Select Case playCall

        Case 12, 15
            'Long passes: 5 / 25 / 6 / 64
            dropCut = 5
            defCut = 30
            throwCut = 36

        Case 13
            'Screen: 21 / 26 / 18 / 35
            dropCut = 21
            defCut = 47
            throwCut = 65

        Case Else
            'Other passes: 13 / 31 / 13 / 43
            dropCut = 13
            defCut = 44
            throwCut = 57

    End Select

    Call Rolld100(RN1)

    Select Case RN1

        Case Is <= dropCut
            ' *** DROPPED ***
            Call QBTHROW

            RN2 = Int(Rnd(1) * 10) + 1

            Select Case RN2
                Case 1: pbpString$ = targetWRName$ + " DROPS A PASS RIGHT TO HIM"
                Case 2: pbpString$ = targetWRName$ + " DROPS IT!"
                Case 3: pbpString$ = "DROPPED BY " + targetWRName$
                Case 4: pbpString$ = targetWRName$ + " CAN'T HAUL IT IN...INCOMPLETE"
                Case 5: pbpString$ = targetWRName$ + " MISHANDLES IT....INCOMPLETE"
                Case 6: pbpString$ = targetWRName$ + " JUGGLES IT....INCOMPLETE"
                Case 7: pbpString$ = targetWRName$ + " CAN'T FIND THE HANDLE....INCOMPLETE"
                Case 8: pbpString$ = targetWRName$ + " CAN'T PULL IT IN....INCOMPLETE"
                Case 9: pbpString$ = targetWRName$ + " BOBBLES IT....INCOMPLETE"
                Case 10: pbpString$ = targetWRName$ + " CAN'T HANDLE THE PASS...INCOMPLETE"
            End Select

        Case Is <= defCut
            ' *** PASS DEFENSED ***
            Call QBTHROW

            RN2 = Int(Rnd(1) * 11) + 1

            Select Case RN2
                Case 1: pbpString$ = "PASS IS BROKEN UP"
                Case 2: pbpString$ = "PASS IS TIPPED AWAY"
                Case 3: pbpString$ = "PASS IS KNOCKED AWAY"
                Case 4: pbpString$ = "PASS IS KNOCKED DOWN"
                Case 5: pbpString$ = "PASS IS DEFLECTED"
                Case 6: pbpString$ = "PASS IS BATTED AWAY"
                Case 7: pbpString$ = "BUT THE PASS IS BATTED DOWN AT THE LINE OF SCRIMMAGE"
                Case 8
                    If playCall = 13 Then
                        pbpString$ = "BUT THE SCREEN IS BROKEN UP"
                    Else
                        pbpString$ = "BUT THE PASS TO " + targetWRName$ + " IS BROKEN UP"
                    End If
                Case 9: pbpString$ = "THE PASS IS BROKEN UP AND ALMOST PICKED OFF!!"
                Case 10: pbpString$ = "PASS IS ALMOST PICKED OFF!!...INCOMPLETE"
                Case 11: pbpString$ = targetWRName$ + " IS HIT AND CAN'T HANG ON....INCOMPLETE PASS"
            End Select

            'Uses players with INTs as names for the work
            If RN2 <= 6 And defInts(D) > 0 Then
                Call FINDINT(defPlayer)
                pbpString$ = pbpString$ + " BY " + defTeam$
            End If

        Case Is <= throwCut
            ' *** THROWN AWAY ***
            RN2 = Int(Rnd(1) * 4) + 1

            Select Case RN2
                Case 1: pbpString$ = "HE THROWS THIS ONE AWAY"
                Case 2: pbpString$ = "HE JUST GETS IT OUT OF HIS HAND"
                Case 3: pbpString$ = "HE HAS TO THROW IT AWAY"
                Case 4: pbpString$ = "HE TOSSES IT TO AVOID THE SACK"
            End Select

        Case Else
            ' *** OFF TARGET / COVERED / OUT OF BOUNDS ***
            Call QBTHROW

            If playCall = 13 Then

                RN2 = Int(Rnd(1) * 3) + 1

                Select Case RN2
                    Case 1: pbpString$ = "BUT THE SCREEN FALLS INCOMPLETE"
                    Case 2: pbpString$ = "BUT THE PASS IS OVERTHROWN AND INCOMPLETE"
                    Case 3: pbpString$ = "BUT THE PASS IS THROWN BEHIND " + targetWRName$ + "...INCOMPLETE"
                End Select

            Else

                RN2 = Int(Rnd(1) * 10) + 1

                Select Case RN2
                    Case 1: pbpString$ = "BUT THE PASS FALLS INCOMPLETE"
                    Case 2: pbpString$ = "BUT THE PASS IS THROWN BEHIND " + targetWRName$ + "...INCOMPLETE"
                    Case 3: pbpString$ = "BUT THE PASS IS OVERTHROWN AND INCOMPLETE"
                    Case 4: pbpString$ = "BUT THE PASS IS OVERTHROWN"
                    Case 5: pbpString$ = "BUT " + targetWRName$ + " CAN'T GET TO THE BALL...INCOMPLETE"
                    Case 6: pbpString$ = "BUT " + targetWRName$ + " IS COVERED...INCOMPLETE"
                    Case 7: pbpString$ = "BUT " + targetWRName$ + " CAN'T REACH IT"
                    Case 8: pbpString$ = targetWRName$ + " BROKE THE WRONG WAY...INCOMPLETE"
                    Case 9: pbpString$ = targetWRName$ + " WAS OUT-OF-BOUNDS....INCOMPLETE"
                    Case 10: pbpString$ = targetWRName$ + " CAME DOWN OUT-OF-BOUNDS....INCOMPLETE"
                End Select

            End If

    End Select

    Call PBP

End Sub


'----------------------------------------
'           QBSNEAK Subroutine
'----------------------------------------
'This subroutine handles the yard gain and
'Play-by-Play text for a QB sneak.
Sub QBSNEAK ()

    ' *** QB SNEAK ***
    brotherlyShove = 0

    teamName$ = RTrim$(Right$(gameTeams$(P1), Len(gameTeams$(P1)) - 3))

    If (teamYears(P1) >= 2022 And teamYears(P1) <= 2025) And _
        (teamName$ = "PHILADELPHIA" Or teamName$ = "BUFFALO" Or teamName$ = "DENVER" Or teamName$ = "PITTSBURGH") Then

        RN0 = Int(Rnd(1) * 3) + 1

        Select Case teamName$

            Case "PHILADELPHIA"
                cityString$ = " LINES UP FOR THE BROTHERLY SHOVE!"

            Case "BUFFALO"
                cityString$ = " LINES UP FOR THE SNOW PLOW!"
            
            Case "DENVER"
                cityString$ = " LINES UP FOR THE MILE HIGH MUSH"
            
            Case "PITTSBURGH"
                cityString$ = " LINES UP FOR THE PITTSBURGH PLUNGE!"

        End Select

        If RN0 = 1 Then
            pbpString$ = gameTeams$(P1) + cityString$
        Else
            pbpString$ = gameTeams$(P1) + " IS LINING UP IN A WEDGE. THIS LOOKS LIKE A TUSH PUSH!"
        End If

        Call PBP

        brotherlyShove = 1

        pbpString$ = qbacks$(P1, qbNumber(P1)) + " PUSHES FORWARD WITH HELP FROM HIS TEAM."

    Else

        pbpString$ = qbacks$(P1, qbNumber(P1)) + " KEEPS IT ON THE SNEAK"

    End If

    Call PBP

    Call Rolld100(successRoll)

    'Inside Linebacker is blitzing
    If (coverage = 7 Or coverage = 9 Or coverage = 11) Then

        'QB sneaks succeed 80% of the time
        If successRoll > 20 Then
            ydsGained = SneakGainYds!
        Else
            '-.3 to .2
            ydsGained = (Int(Rnd(1) * 6) - 3) / 10
        End If

    Else

        'Use a variable to store each of the 4 values below
        'Then use separate logic (based on rush era) to
        'map dLine values to the variable below
        defStrategy = 1

        If rushEra > 1 Then

            Select Case dLine

                Case 1, 4
                    defStrategy = 1

                Case 2, 5, 9
                    defStrategy = 3

                Case 3, 6, 10
                    defStrategy = 4

                Case 11
                    defStrategy = 5

            End Select

        Else

            Select Case dLine

                Case 1, 2
                    defStrategy = 1

                Case 3, 4
                    defStrategy = 2

                Case 5, 6
                    defStrategy = 3

                Case 7 To 10
                    defStrategy = 4

                Case 11
                    defStrategy = 5

            End Select

        End If

        Select Case defStrategy

            Case 1
                'Read
                Select Case successRoll
                    Case 1 To 10
                        '-.3 to .2
                        ydsGained = (Int(Rnd(1) * 6) - 3) / 10

                    Case 11 To 80
                        ydsGained = SneakGainYds!

                    Case 81 To 100
                        ydsGained = SneakGainYds!

                End Select

            Case 2
                'Pinch
                If successRoll <= 30 Then
                    '-.3 to .2
                    ydsGained = (Int(Rnd(1) * 6) - 3) / 10
                Else
                    ydsGained = SneakGainYds!
                End If

            Case 3
                'Inside Stunt
                If successRoll <= 15 Then
                    '-.3 to .2
                    ydsGained = (Int(Rnd(1) * 6) - 3) / 10
                Else
                    ydsGained = SneakGainYds!
                End If

            Case 4
                'Outside Stunt / Pass Rush
                Select Case successRoll
                    Case 1 To 10
                        '-.3 to .2
                        ydsGained = (Int(Rnd(1) * 6) - 3) / 10

                    Case 11 To 80
                        ydsGained = SneakGainYds!

                    Case 81 To 100
                        ydsGained = SneakGainYds!

                End Select

            Case 5
                'Goal line
                If successRoll <= 40 Then
                    '-.3 to .2
                    ydsGained = (Int(Rnd(1) * 6) - 3) / 10
                Else
                    ydsGained = SneakGainYds!
                End If

        End Select

    End If

    'Philly converted 94% of attempts in 2022,
    'but are about 85% successful overall
    'Buffalo has converted 77% overall
    If brotherlyShove = 1 Then
        If (teamName$ = "PHILADELPHIA" And successRoll <= 85) Or (teamName$ = "BUFFALO" And successRoll <= 77) Then
            'Despite the misconceptions, yardage for these sneaks
            'is not more than a normal. It's simply a way to convert
            'more often.
            ydsGained = SneakGainYds!
        Else
            '-.3 to .2
            ydsGained = (Int(Rnd(1) * 6) - 3) / 10
        End If
    End If

    '-- FATIGUE NOT IMPLEMENTED
    'Fatigue yards - QB Sneak (increase)
    If endZone = 1 Then
        'ydsGained = ydsGained * fatigueLevel%
    End If

    If d100% < 50 Then
        pbpString$ = YardageResultStr$("HE", "JUST A LITTLE BIT", "JUST MAKES IT TO")
    Else
        pbpString$ = YardageResultStr$("HE", "JUST A LITTLE BIT", "ONLY MADE IT TO")
    End If

    Call PBP

    I1 = qback

    scoreX0 = 4
    playContext = 9
    playType = 1

End Sub


'----------------------------------------
'        OffPlayOveruse Subroutine
'----------------------------------------
'This subroutine adjusts the efficiency
'of a rushing play if the offense is using
'it more than normal
Sub OffPlayOveruse ()

    '  Team Rush Att + Team Pass Att
    If gameStatsTeam(P1, 1) + gameStatsTeam(P1, 3) <> 0 Then

        'If (team rush % < league rush %) and Y/C % > 18
        If (gameStatsTeam(P1, 1) / (gameStatsTeam(P1, 1) + gameStatsTeam(P1, 3))) < (leagRat_GAME(P1, 7) / 100) And teamAverages(P1, 3) >= 18 Then
            'Play yardage potential is ~65%)
            I4 = I4 * .65
        End If

        If I4 <= 0 Then I4 = 1

    End If

End Sub


'----------------------------------------
'        DEF_PlayOveruse Subroutine
'----------------------------------------
'This subroutine attempts to adjust the
'effectiveness of a play if the defense
'has been overusing a particular formation.
Sub DEF_PlayOveruse ()

End Sub


'----------------------------------------
'      BlitzPassLongGain Subroutine
'----------------------------------------
'This subroutine calculates longer gains
'from a play after an unsuccessful blitz
'attempt.
Sub BlitzPassLongGain (I8)

    ' *** BLITZ ***
    Select Case I8

        Case 18:
            ydsGained = Int(Rnd(1) * 21) + 10

        Case 21:
            ydsGained = Int(Rnd(1) * 31) + 10

        Case 25:
            ydsGained = Int(Rnd(1) * 41) + 10

        Case 28:
            ydsGained = Int(Rnd(1) * 51) + 10

        Case 31:
            ydsGained = Int(Rnd(1) * 41) + 20

        Case 33:
            ydsGained = Int(Rnd(1) * 71) + 10

        Case 36:
            ydsGained = Int(Rnd(1) * 91) + 10

        Case 42:
            ydsGained = Int(Rnd(1) * 71) + 30

        Case Else:
            ydsGained = ydsGained + (I4 - 4) * 3

    End Select

End Sub


'----------------------------------------
'       BlitzYardagePass Subroutine
'----------------------------------------
'This subroutine determines the yardage
'gains for a blitz defense for when a
'pass will be completed.
Sub BlitzYardagePass ()

    XE = ydsPerComp(D) / 100

    If XE <= 0.5 Then
        XE = CInt(XE * 100)
    Else
        XE = CInt((1 - XE) * 100)
    End If

    If XE > 21 Then XE = 21
    If XE < 1 Then XE = 1

    If d100% <= playActAdj(1, XE) Then
        I4 = I4 + playActAdj(2, XE)
    End If

    'Cap "Arm Rating" at -20/20
    '(there are only 20 values in the array)
    If qbArmRat(P1, qbNumber(P1)) > 20 Then
        qbArmRat(P1, qbNumber(P1)) = 20
    End If
    If qbArmRat(P1, qbNumber(P1)) < -20 Then
        qbArmRat(P1, qbNumber(P1)) = -20
    End If

    armRatIdx = qbArmRat(P1, qbNumber(P1))

    If armRatIdx <> 0 Then

        If armRatIdx < 0 Then
            'Negative values
            armRatIdx = armRatIdx * -1
        End If

        If d100% <= ydsPerCompPctAdj(armRatIdx, 1) Then

            If qbArmRat(P1, qbNumber(P1)) > 0 Then
                'Positive arm rating - add to average
                I4 = I4 + ydsPerCompPctAdj(armRatIdx, 2)
            Else
                'Negative arm rating - add to average
                I4 = I4 - ydsPerCompPctAdj(armRatIdx, 2)
            End If

        End If

    End If

    Call OffPlayOveruse
    I7 = 4

    altYdg = 0

    Select Case playCall
        Case 9
            I7 = 1

        Case 10
            I7 = 3
            If coverage = 9 Or coverage = 10 Then
                Call BlitzPassLongGain(21)
                altYdg = 1
            End If

            If coverage = 11 Then
                Call BlitzPassLongGain(25)
                altYdg = 1
            End If

        Case 11
            If coverage = 7 Or coverage = 8 Then
                Call BlitzPassLongGain(21)
                altYdg = 1
            End If

            If coverage = 9 Or coverage = 10 Then
                Call BlitzPassLongGain(25)
                altYdg = 1
            End If

            If coverage = 11 Then
                Call BlitzPassLongGain(28)
                altYdg = 1
            End If

        Case 12
            I7 = 5
            If coverage = 7 Or coverage = 8 Then
                Call BlitzPassLongGain(33)
                altYdg = 1
            End If

            If coverage >= 9 Then
                Call BlitzPassLongGain(42)
                altYdg = 1
            End If

        Case 13
            I7 = 2

        Case 14
            If coverage = 7 Or coverage = 8 Then
                Call BlitzPassLongGain(25)
                altYdg = 1
            End If

            If coverage = 9 Or coverage = 10 Then
                Call BlitzPassLongGain(28)
                altYdg = 1
            End If

            If coverage = 11 Then
                Call BlitzPassLongGain(31)
                altYdg = 1
            End If

        Case 15
            I7 = 5
            If coverage >= 7 Then
                Call BlitzPassLongGain(42)
                altYdg = 1
            End If

        Case 16
            If coverage = 7 Or coverage = 8 Then
                Call BlitzPassLongGain(18)
                altYdg = 1
            End If

            If coverage = 9 Or coverage = 10 Then
                Call BlitzPassLongGain(28)
                altYdg = 1
            End If

            If coverage = 11 Then
                Call BlitzPassLongGain(33)
                altYdg = 1
            End If

        Case 17, 18
            If coverage = 7 Or coverage = 9 Then
                Call BlitzPassLongGain(21)
                altYdg = 1
            End If

            If coverage = 8 Then
                Call BlitzPassLongGain(25)
                altYdg = 1
            End If

            If coverage >= 10 Then
                Call BlitzPassLongGain(28)
                altYdg = 1
            End If

    End Select

    'If coverage >= 7 Then
    'Call BlitzPassLongGain(I8)
    'altYdg = 1
    'End If

    If altYdg <> 1 Then

        I4 = I4 + passCovAdj(2, playCall - 8, coverage)

        If I4 > 10 Then I4 = 10
        If I4 < 1 Then I4 = 1

        Call Rolld100(RN9)

        For I = 1 To 14
            If RN9 <= blitzCovAdj(I7, I4, I) Then Exit For
        Next I

        'This calculates shorter gains after
        'an unsuccessful blitz attempt.
        ' Yardage ranges from -4 to 101
        ' 50% chance of gains under 30
        Select Case I

            Case 1:
                ydsGained = Int(Rnd(1) * 5) - 4

            Case 2:
                ydsGained = Int(Rnd(1) * 3) + 1

            Case 3:
                ydsGained = Int(Rnd(1) * 4) + 4

            Case 4:
                ydsGained = Int(Rnd(1) * 8) + 8

            Case 5:
                ydsGained = Int(Rnd(1) * 5) + 16

            Case 6:
                ydsGained = Int(Rnd(1) * 5) + 21

            Case 7:
                ydsGained = Int(Rnd(1) * 5) + 26

            Case 8:
                ydsGained = Int(Rnd(1) * 11) + 30

            Case 9:
                ydsGained = Int(Rnd(1) * 11) + 40

            Case 10:
                ydsGained = Int(Rnd(1) * 11) + 50

            Case 11:
                ydsGained = Int(Rnd(1) * 11) + 60

            Case 12:
                ydsGained = Int(Rnd(1) * 11) + 70

            Case 13:
                ydsGained = Int(Rnd(1) * 11) + 80

            Case 14:
                ydsGained = Int(Rnd(1) * 11) + 90

        End Select

    End If

End Sub


'----------------------------------------
'       BlitzYardageRun Subroutine
'----------------------------------------
'This is another routine for calculating
'blitz yardage gains.
Sub BlitzYardageRun ()

    Call Rolld100(blitzResult)

    Select Case rushBase

        Case Is <= 15

            Select Case blitzResult

                Case 1 To 15
                    ydsGained = Int(Rnd(1) * 5) - 4

                Case 16 To 60
                    ydsGained = Int(Rnd(1) * 2) + 1

                Case 61 To 100
                    ydsGained = Int(Rnd(1) * (rushBase * 2.22)) + 1

            End Select

        Case 16, 17

            Select Case blitzResult

                Case 1 To 10
                    ydsGained = Int(Rnd(1) * 5) - 4

                Case 11 To 50
                    ydsGained = Int(Rnd(1) * 2) + 1

                Case 51 To 100
                    ydsGained = Int(Rnd(1) * (rushBase * 1.78)) + 1

            End Select

        Case 18, 19

            Select Case blitzResult

                Case 1 To 10
                    ydsGained = Int(Rnd(1) * 5) - 4

                Case 11 To 40
                    ydsGained = Int(Rnd(1) * 2) + 1

                Case 41 To 100
                    ydsGained = Int(Rnd(1) * (rushBase * 1.54)) + 1

            End Select

        Case 20, 21

            Select Case blitzResult

                Case 1 To 5
                    ydsGained = Int(Rnd(1) * 5) - 4

                Case 6 To 30
                    ydsGained = Int(Rnd(1) * 2) + 1

                Case 31 To 100
                    ydsGained = Int(Rnd(1) * (rushBase * 1.32)) + 1

            End Select

        Case Else

            Select Case blitzResult

                Case 1 To 5
                    ydsGained = Int(Rnd(1) * 5) - 4

                Case 6 To 20
                    ydsGained = Int(Rnd(1) * 2) + 1

                Case 21 To 100
                    ydsGained = Int(Rnd(1) * (rushBase * 1.2)) + 1

            End Select

    End Select

End Sub


'----------------------------------------
'          COMPCHEAT Subroutine
'----------------------------------------
'This subroutine appears to help the comp-
'uter team pick a more useful defense that
'is baseds on the chosen offense.
Sub COMPCHEAT (defEra)

    coverage = 1

    RN0 = Int(Rnd(1) * 4) + 1

    If RN0 = 2 Then

        Select Case playCall

            Case 1, 2, 6, 8
                'Shot runs up middle / QB sneak
                Select Case rushEra

                    Case 1

                        Select Case defEra

                            Case 1
                                '7-2 Base
                                dLine = 1

                            Case 2, 3
                                If ydLine > 70 Then
                                    '6-2 Base
                                    dLine = 4
                                Else
                                    '6-2 Base
                                    dLine = 4
                                End If

                        End Select

                    Case 2

                        Select Case defEra

                            Case 1
                                '6-2 Base
                                dLine = 4

                            Case 2
                                '5-2 Pinch
                                dLine = 8

                            Case 3
                                If (leagRat_GAME(P1, 7) / 100 > 65) Then
                                    '6-2 Base
                                    dLine = 4
                                Else
                                    '5-2 Pinch
                                    dLine = 8
                                End If

                        End Select

                    Case 0
                        If d100% <= 50 Then
                            '4-3 Pinch
                            dLine = 3
                        Else
                            '5-2 Pinch
                            dLine = 4
                        End If

                End Select


            Case 3, 4, 5, 7
                'Wider runs / off tackle
                Select Case rushEra

                    Case 1

                        Select Case defEra

                            Case 1
                                '7-2 Outside Stunt
                                dLine = 2

                            Case 2, 3
                                If ydLine > 70 Then
                                    '7-2 Outside Stunt
                                    dLine = 2
                                Else
                                    '6-2 Outside Stunt
                                    dLine = 6
                                End If

                        End Select

                    Case 2
                        Select Case defEra

                            Case 1
                                '6-2 Outside Stunt
                                dLine = 6

                            Case 2
                                '5-2 Outside Stunt
                                dLine = 10

                        End Select

                    Case 0
                        '4-3 Pinch
                        dLine = 3

                End Select

            Case 9, 10, 13
                'Short passes
                coverage = 3

            Case 11, 14
                'Medium passes
                If d100% <= 50 Then
                    coverage = 3
                Else
                    coverage = 5
                End If

            Case 12, 15
                'Long Passes
                coverage = 1

            Case 16
                'Sideline pass
                coverage = 2

            Case Is >= 17
                'Rollout / fake
                coverage = 3

        End Select

    End If

End Sub


'----------------------------------------
'        CheckGameClock Subroutine
'----------------------------------------
'This subroutine looks to see if the clock
'has expired and adjust the play time and
'possession based on time that was left on
'the clock.
Sub CheckGameClock ()

    If gameClock! <= 0 Then

        TE = gameClock!
        timePoss(P1) = timePoss(P1) + TE
        gameClock! = 0

    End If

End Sub


'----------------------------------------
'     ApplyClockRunoff Subroutine
'----------------------------------------
'This subroutine updates the time of
'possesion for a team after a play has
'completed. The time is based on the type
'of play as well as where it ended.

'----------------------------------------------------------------------------
'HOW PLAY TIME WORKS
'The game sets play time by how the play ENDS (playSegment), not by how long
'the play was. A 2-yard run and a 40-yard run that both stay in bounds cost
'the same time.
'
'  playSegment  How the play ended                            Time charged (secs)
'  0            Start clock                                   33-37 total (Pro: baseline / set-clock rules by era)
'  1            Huddle (college first down)                   23-27
'  2            Snap (hurry-up from 0)                        18-22
'  3            Play in action (hurry-up / spike)             13-17
'  4            Stop the clock (incompletion, out-of-bounds)  8-12
'  5            Possession change (TD, TO, return, safety     3-7
'  6            End of play (whistle)                         0-2
'  7            Unknown                                       0
'  8            Assess Penalty (3900 skips this)              0
'  9            Timeout (3900 skips this)                     0

'NOTE:
' - Inside two minutes, a running-clock play's own 4-7 seconds is charged first
'(playTimeCharged!), so the total stays the same.
' - Kick returns, blocked kicks and some turnovers charge their own play time
'(AddPossessionTime) before they get here.
' - FUTURE: base play time on yardage for every play type at once, and check
'plays per game against NFL averages before and after.
'---------------------------------------------------------------------------
Sub ApplyClockRunoff ()

    If playSegment = 0 Then

        'Clock runoff time
        Call AddPossessionTime(P1, 33 - playTimeCharged!, 37 - playTimeCharged!)

        If ruleOptType <> 0 Then
            'Pro Rules
            'Baseline 4 second runoff
            If gameClock! > 40 Then
                gameClock! = gameClock! - 4
                timePoss(P1) = timePoss(P1) + 4
            End If

            'Clock must be set within 3 seconds
            If gameClock! > 43 Then

                'From 1990-1992, those 3 seconds were also runoff
                If teamYears(0) >= 1990 And teamYears(1) >= 1990 Then
                    gameClock! = gameClock! - 3
                    timePoss(P1) = timePoss(P1) + 3
                End If

                If teamYears(0) >= 1993 And teamYears(1) >= 1993 Then
                    gameClock! = gameClock! + 3
                    timePoss(P1) = timePoss(P1) - 3
                End If

            End If

        Else

            'College Rules
            'Clock must be set within 3 seconds
            If gameClock! > 43 Then

                'Restore 3 second runoff
                If (teamYears(0) = 1956 And teamYears(1) = 1956) Or _
                    (teamYears(0) = 1957 And teamYears(1) = 1957) Then
                    gameClock! = gameClock! + 3
                    timePoss(P1) = timePoss(P1) - 3
                End If

            End If

        End If

    Else

        'playSegment 1 to 3
        timeElapsed! = 27 - (playSegment * 5) + (Int(Rnd(1) * 5) + 1)

        'Out-of-bounds with the clock stopping - charge by the play's length
        '(real NFL: about 6 seconds for short plays, about 8 at 30+ yards)
        If playSegment = 5 And runOOB = 1 Then
            timeElapsed! = timeElapsed! + 1
            If ydsGained > 15 Then
                timeElapsed! = timeElapsed! + (ydsGained - 15) / 10
            End If
        End If


        timeElapsed! = timeElapsed! - playTimeCharged!
        If timeElapsed! < 0 Then timeElapsed! = 0
        gameClock! = gameClock! - timeElapsed!
        timePoss(P1) = timePoss(P1) + timeElapsed!

    End If

End Sub


'----------------------------------------
'       GetDefensiveEra Subroutine
'----------------------------------------
'This subroutine is used to determine what
'general era of football defense we are in
'to make it easier to select formations
Sub GetDefensiveEra (defEra)

    defEra = 0

    If teamYears(impactTeam) <= 1944 Then

        If teamYears(impactTeam) <= 1936 Then
            '7-2 used prior to 1936
            defEra = 1
        Else
            '1937 - 1944
            If (leagRat_GAME(P1, 7) / 100) > 65 Then
                '7-2 for heaviest rushing teams
                defEra = 2
            Else
                '6-2 against run; 5-3 against pass
                defEra = 3
            End If

        End If

    Else

        If ruleOptType = 0 Then
            'College 1945 - 1949
            If teamYears(impactTeam) <= 1949 Then
                defEra = 1
            Else
                'College 1950 - 1956
                defEra = 2
            End If
        Else
            'Pro 1945-1956
            defEra = 3
        End If

    End If

End Sub


'----------------------------------------
'       ComputerDefense Subroutine
'----------------------------------------
'This subroutine determines the defense
'to call based on siutational context, such
'as down, yardage and game clock
Sub ComputerDefense (defEra)

    Dim bigLeadClock, protectLead, preventClock
    Dim scoreDiffOff

    scoreDiffOff = score(P1, 0) - score(D, 0)

    If quarter = 4 Then

        Select Case timeouts(P1)

            Case 0:
                preventClock = 90
                bigLeadClock = 180

            Case 1:
                preventClock = 180
                bigLeadClock = 240

            Case 2:
                preventClock = 240
                bigLeadClock = 300

            Case Else:
                preventClock = 300
                bigLeadClock = 360

        End Select

        If currDown >= 3 And ydsToFirst >= 8 Then
            'Offense likely needs a longer throw; incompletions stop the clock,
            'so defense doesn't need to rush into Prevent as early
            preventClock = preventClock - 60
            If preventClock < 30 Then preventClock = 30
        End If

        If ydLine < 80 And _
            ((scoreDiffOff <= -10 And gameClock! <= preventClock) Or _
            (scoreDiffOff <= -17 And gameClock! <= bigLeadClock)) Then

            'Protect lead late in the game
            coverage = 6
            protectLead = 1
        End If

    End If

    If protectLead = 0 Then

        If teamYears(impactTeam) >= 1942 And ((quarter = 2 Or quarter >= 4) And gameClock! <= 120) Then

            '2-minute warning: implemented 1942 for NFL
            'Even without it in college, strategy will be about the same
            Call TwoMinDefense(scoreDiffOff)

        Else

            Call DEF_DownDistanceLogic

        End If

    End If

    If rushEra > 0 Then
        Call HISTDEFENSE(defEra)
    End If

End Sub


'----------------------------------------
'        TwoMinDecision Subroutine
'----------------------------------------
'This subroutine gives the user a menu of
'options for the last 2 minutes of the
'game and handles the appropriate changes
'to team variables
Sub TwoMinDecision (menuChoice)

    Dim maxPts, menuMax
    Dim scoreDiffDef, scoreDiffOff

    Call YARDLINE

    teamRushPct = leagRat_GAME(P1, 7)
    maxPts = MaxPtsPerScore%

    menuChoice = 1

    If ThrowAwaySupported% = 1 Then
        menuMax = 4
    Else
        menuMax = 3
    End If

    'If pbpDelay! > 0 Then
    If playerMode <> 2 And pbpDelay! >= 0 Then

        Call OPTIONBOX(6)

        Locate 9, 14: Print "1 - HUDDLE"
        Locate , 14: Print "2 - TIME OUT "; gameTeams$(P1); " ";
        Locate , 43: Print timeouts(P1)
        Locate , 14: Print "3 - HURRY UP OFFENSE"
        If menuMax = 4 Then
            If SpikeSupported% = 1 Then
                Locate , 14: Print "4 - SPIKE THE BALL"
            Else
                Locate , 14: Print "4 - THROW AWAY PASS"
            End If
        End If
        If Not IsDefensePC Then
            Locate , 14: Print "5 - TIME OUT "; gameTeams$(D); " ";
            Locate , 43: Print timeouts(D)
            Locate , 25: Print "- PRESS ANY OTHER KEY TO CONTINUE -"
        End If

    End If

    'We'll get to this routine even at 2 minutes
    'Therefore, you will see checks if gameClock < 120 before taking TOs
    If IsOffensePC Then

        scoreDiffOff = score(P1, 0) - score(D, 0)

        If quarter = 2 Then
            '2nd quarter
            '-----------
            'A choice only matters while the clock is running (playSegment < 4);
            'after an incompletion or out of bounds the default (huddle) stands

            'Offense is within a score, outside the 35 - Modern era
            'Offense is behind, outside the 15 (easy FG range or med/long pass)
            If (scoreDiffOff >= 0 And scoreDiffOff <= maxPts And ydLine > 65 And teamRushPct < 65) Or _
                (scoreDiffOff <= 0 And ydLine > 85) Then

                If playSegment < 4 Then
                    'Clock running but not worth timeout yet
                    If timeouts(P1) > 0 And gameClock! < 20 * (timeouts(P1) + 1) Then
                        menuChoice = 2
                    ElseIf timeouts(P1) = 0 And gameClock! < TwoMinuteStart! And _
                        currDown < 4 And scoreDiffOff >= -(3 * maxPts) And scoreDiffOff <= maxPts Then
                        If menuMax = 4 And d100% < CalcOffSpikeChance(scoreDiffOff) Then
                            menuChoice = 4
                        Else
                            menuChoice = 3
                        End If
                    Else
                        menuChoice = 3
                    End If
                End If

            Else

                'Outside the scoring range - the half is still ending,
                'so a team that can score shouldn't sit in a huddle
                If playSegment < 4 And gameClock! < TwoMinuteStart! And _
                     scoreDiffOff >= -(3 * maxPts) And scoreDiffOff <= maxPts Then

                    'A team that receives the 2nd half kickoff is happy to run
                    'out the clock when tied or ahead
                    If Not (P1 = (1 - openKickTeam) And scoreDiffOff >= 0) Then
                        If timeouts(P1) > 0 And gameClock! < 40 Then
                            'Late enough that saving clock beats saving the timeout
                            menuChoice = 2
                        ElseIf timeouts(P1) = 0 And currDown < 4 And gameClock! < 40 Then
                            If d100% < CalcOffSpikeChance(scoreDiffOff) Then
                                menuChoice = 4
                            Else
                                menuChoice = 3
                            End If
                        Else
                            menuChoice = 3
                        End If
                    End If
                End If

            End If

        Else

            '4th quarter
            '-----------
            'Offense is behind; they NEED to score fast
            'A choice only matters while the clock is running (playSegment < 4);
            'after an incompletion or out of bounds the default (huddle) stands
            If scoreDiffOff < 0 And playSegment < 4 Then
                'Clock running but not worth timeout yet
                If timeouts(P1) > 0 And gameClock! < 20 * (timeouts(P1) + 1) Then
                    menuChoice = 2
                ElseIf timeouts(P1) = 0 And gameClock! < TwoMinuteStart! And _
                    currDown < 4 And scoreDiffOff >= -(3 * maxPts) Then
                    If d100% < CalcOffSpikeChance(scoreDiffOff) Then
                        menuChoice = 4
                    Else
                        menuChoice = 3
                    End If
                Else
                    menuChoice = 3
                End If
            End If

        End If

    Else

        'Allow human player to make a choice
        Do
            I$ = GetKeyPress$
            menuChoice = Val(I$)
        Loop Until menuChoice >= 1 And menuChoice <= menuMax

        Screen , , 0, 0

    End If

    'If offense has not taken a TO or spiked the ball,
    'see if DEF has timeouts taking a TO (clock is running)
    If menuChoice <> 2 And menuChoice <> 4 And _
        playSegment <= 4 And timeouts(D) > 0 And gameClock! <= TwoMinuteStart! Then

        If IsDefensePC Then

            'Determine if we should take TO
            scoreDiffDef = score(D, 0) - score(P1, 0)

            If playSegment < 4 And timeouts(D) > 0 And gameClock! < TwoMinuteStart! Then

                If quarter = 2 Then
                    'Before halftime, a DEF timeout only helps if the offense
                    'is likely to give the ball back soon; that is, it's in
                    'its own territory and facing 3rd or 4th down, or else deep
                    'in its own territory on any down
                    If ydLine < 50 And (currDown >= 3 Or ydLine < 25) Then
                        If d100% < CalcDefTOChance(scoreDiffDef, menuChoice) Then
                            menuChoice = 5
                        End If
                    End If
                Else
                    '4th Quarter
                    'Trailing by up to 2 scores: consider a timeout
                    'Tied: only when the offense is likely to give the ball back soon
                    '(in its own territory on 3rd or 4th down, or deep in its own territory)
                    If (scoreDiffDef < 0 And scoreDiffDef >= -(2 * maxPts)) Or _
                       (scoreDiffDef = 0 And ydLine < 50 And (currDown >= 3 Or ydLine < 25)) Then
                        If d100% < CalcDefTOChance(scoreDiffDef, menuChoice) Then
                            menuChoice = 5
                        End If
                    End If
                End If

            End If

        Else

            Do
                I$ = GetKeyPress$
                defChoice = Val(I$)
            Loop Until defChoice = 5 Or Not (defChoice >= 1 And defChoice <= menuMax)

            If defChoice = 5 Then
                menuChoice = 5
            End If

            Screen , , 0, 0

        End If

    End If

    Color 0, 5 * (1 - BW)

    Call DisplayClockDown

End Sub


'----------------------------------------
'        TwoMinDefense Subroutine
'----------------------------------------
'This subroutine determines the defense
'that might be used during the last 2
'minutes of a half
Sub TwoMinDefense (scoreDiff)

    Dim requiredLead

    If scoreDiff <= 0 Then
        'Defense is leading or tied

        requiredLead = 4 + timeouts(P1)
        ' Offense w/ more timeouts can manage clock better,
        'so defense needs a bigger cushion before it's safe
        'to go full Prevent.

        If quarter = 2 And scoreDiff <= -requiredLead And ydLine < 80 Then
            'Protect lead late in 1st half
            coverage = 6
        Else

            If d100% <= 50 Then

                Select Case Int(Rnd(1) * 3)
                    Case 0: dLine = 4
                    Case 1: dLine = 7
                    Case 2: dLine = 8
                End Select

            Else
                dLine = 3
            End If

            Call Rolld100(RN0)

            Select Case RN0

                Case 1 To 33: coverage = 1

                Case 34 To 67: coverage = 2

                Case 68 To 100: coverage = 5

            End Select

        End If

    Else

        'Offense is ahead - defense needs to be aggressive
        Call Rolld100(RN1)

        Select Case RN1

            Case 1 To 50
                dLine = 1
                If d100% <= 90 Then
                    coverage = 1
                Else
                    coverage = 2
                End If

            Case 51 To 70
                dLine = 2
                If d100% <= 90 Then
                    coverage = 1
                Else
                    coverage = 2
                End If

            Case 71 To 94
                dLine = 3
                If d100% <= 90 Then
                    coverage = 1
                Else
                    coverage = 2
                End If

            Case 95
                dLine = 5
                coverage = 10

            Case 96
                dLine = 6
                coverage = 9

            Case 97 To 98
                dLine = 5

            Case Is >= 99
                dLine = 6
                coverage = 7

        End Select

    End If

End Sub


'----------------------------------------
'         HISTDEFENSE Subroutine
'----------------------------------------
'This subroutine determines the defense
'to call based on what was common for
'older eras of football
Sub HISTDEFENSE (defEra)

    'Map choices from modern defense era
    'to best equivalents for historic era
    Select Case dLine

        Case 1 To 4
            'Read / Pinch
            Select Case rushEra

                Case 1

                    Select Case defEra

                        Case 1
                            dLine = 1

                        Case 2, 3
                            If ydLine > 70 Then
                                dLine = 1
                            Else
                                dLine = 4
                            End If

                    End Select

                Case 2
                    Select Case defEra

                        Case 1
                            dLine = 1

                        Case 2
                            dLine = 7

                        Case 3
                            If (leagRat_GAME(P1, 7) / 100 > 65) Then
                                dLine = 1
                            Else
                                If dLine = 1 Then
                                    dLine = 7
                                Else
                                    dLine = 8
                                End If
                            End If

                    End Select

            End Select

        Case 5 To 8
            'Inside Stunt | Pass Rush
            Select Case rushEra

                Case 1

                    Select Case defEra

                        Case 1
                            dLine = 2

                        Case 2, 3
                            If ydLine > 70 Then
                                dLine = 2
                            Else
                                dLine = 5
                            End If

                        Case 3
                            dLine = 9

                    End Select

                Case 2
                    Select Case defEra

                        Case 1, 2
                            dLine = 5

                        Case 3
                            If (leagRat_GAME(P1, 7) / 100 > 65) Then
                                dLine = 1
                            Else
                                dLine = 5
                            End If

                    End Select

            End Select

        Case 9, 10
            'Outside Stunt
            Select Case rushEra

                Case 1

                    Select Case defEra

                        Case 1
                            dLine = 3

                        Case 2, 3
                            If ydLine > 70 Then
                                dLine = 3
                            Else
                                dLine = 6
                            End If

                    End Select

                Case 2
                    Select Case defEra

                        Case 1
                            dLine = 3

                        Case 2
                            dLine = 10

                        Case 3
                            If (leagRat_GAME(P1, 7) / 100 > 65) Then
                                dLine = 3
                            Else
                                dLine = 10
                            End If

                    End Select

            End Select

    End Select

End Sub


'----------------------------------------
'       ShowChainMarker Subroutine
'----------------------------------------
'This subroutine draws the "chain" / yard
'marker on the screen
Sub ShowChainMarker ()

    'Physical direction: college overtime uses the end chosen for the period;
    'otherwise home team moves right in odd quarters, visiting team in even quarters
    If OffenseAttacksRight% = 1 Then
        'Moving right
        markerDir = 1
        J = FindMarkerColumn(ydsToScore) - 3
    Else
        'Moving left
        markerDir = 0
        J = FindMarkerColumn(100 - ydsToScore) - 3
    End If

    midFieldRow = 15
    Locate midFieldRow, 4

    Color 15 * (1 - BW), 2 + 5 * BW

    If J < chainStart Then
        'Change in Possession
        'Arrow goes where team takes over

        'Print / restore yard lines
        Print Left$(markers$, J - 1);

        '10-yard "chains" are not moved / printed

        'Print "ball" possession arrow
        Color 0: Print Chr$(16 + markerDir);

        'Print / restore yard lines
        Color 15 * (1 - BW): Print Mid$(markers$, J + 1, chainStart - J - 1);
        Color 2 + 5 * BW, 7 * (1 - BW): Print Mid$(markers$, chainStart, 7);
        Color 15 * (1 - BW), 2 + 5 * BW: Print Right$(markers$, 67 - chainStart);

    Else

        If J > chainEnd Then

            'Moving the ball forward
            'Arrow goes in front of the "chains"

            'Print / restore yard lines
            Print Left$(markers$, chainStart - 1);

            'Clear "ball" possession arrow
            Color 2 + 5 * BW, 7 * (1 - BW): Print Mid$(markers$, chainStart, 7);

            'Print / restore yard lines
            Color 15 * (1 - BW), 2 + 5 * BW: Print Mid$(markers$, chainEnd + 1, J - chainEnd - 1);

            'Print "ball" possession arrow
            Color 0: Print Chr$(16 + markerDir);

            'Print / restore yard lines
            Color 15 * (1 - BW), 2 + 5 * BW: Print Right$(markers$, 73 - J);

        Else
            'Start of a play
            'Arrow goes at beginning of "chains"

            'Print / restore yard lines
            Print Left$(markers$, chainStart - 1);

            'Print 10 yard "chains"
            Color 2 + 5 * BW, 7 * (1 - BW): Print Mid$(markers$, chainStart, J - chainStart);

            'Print "ball" possession arrow
            Color BW * 15: Print Chr$(16 + markerDir);

            'Print / restore yard lines
            Color 2 + 5 * BW, 7 * (1 - BW): Print Mid$(markers$, J + 1, chainEnd - J);
            Color 15 * (1 - BW), 2 + 5 * BW: Print Right$(markers$, 73 - chainEnd);

        End If

    End If

End Sub


'----------------------------------------
'        SetChainMarker Subroutine
'----------------------------------------
'This subroutine determines where each of
'the elements of the "chain" / yard marker
'should be placed
Sub SetChainMarker ()

    ydsToScore = 100 - ydLine
    lineToGainOffset = -ydsToFirst

    'Calculate chain positions based on the offense's direction
    If OffenseAttacksRight% = 1 Then
        'Moving right
        chainStart = FindMarkerColumn(ydsToScore + lineToGainOffset) - 3
        chainEnd = chainStart + 6
    Else
        'Moving left
        chainEnd = FindMarkerColumn(100 - ydsToScore - lineToGainOffset) - 3
        chainStart = chainEnd - 6
    End If

    Call ShowChainMarker

End Sub


'----------------------------------------
'          MOVEBALL Subroutine
'----------------------------------------
'This subroutine handles the play-by-play
'text for after the ball has moved. With
'that also comes Play-by-Play for the
'tackle / stop.
Sub MOVEBALL ()

    Dim ydLineTemp
    Dim oobChance, isKneel

    'If pbpDelay! <> 0 Then
    If pbpDelay! >= 0 Then

        I$ = "HE'S AT "

        If endYds <= startYds Then

            For ydsToScore = startYds To endYds Step -1

                Call ShowChainMarker
                _Delay pbpDelay! / 20
                Call YARDLINE
                ydLineTemp = ydLineTeam

                If ydsToScore <= 0 Then
                    ydsToScore = endYds
                Else
                    'We need to be careful not to say someone is at the 0 yard line
                    If Int(ydLineTemp / 10) * 10 = ydLineTemp And ydLineTemp > 0 Then
                        pbpString$ = I$ + "THE" + Str$(ydLineTemp) + " YARD LINE"
                        Call PLACEPBP
                        I$ = ""
                    End If
                End If

            Next ydsToScore

        Else

            For ydsToScore = startYds To endYds

                Call ShowChainMarker
                _Delay pbpDelay! / 20
                Call YARDLINE
                ydLineTemp = ydLineTeam

                If ydsToScore <= 0 Then
                    ydsToScore = endYds
                Else
                    'We need to be careful not to say someone is at the 0 yard line
                    If Int(ydLineTemp / 10) * 10 = ydLineTemp And ydLineTemp > 0 Then
                        pbpString$ = I$ + "THE" + Str$(ydLineTemp) + " YARD LINE"
                        Call PLACEPBP
                        I$ = ""
                    End If
                End If

            Next ydsToScore

        End If

        I$ = ""

        If endYds <= 0 Then
            ydsToScore = 0
        Else

            'Where the play ended
            '(the loop leaves its counter one step past end)
            ydsToScore = endYds

            Call YARDLINE

            runOOB = 0

            'Kneel: playType 1 with playCall 9 (playCall 9 with playType 2 is a hitch)
            isKneel = (kneelPlay = 1 Or (playType = 1 And playCall = 9))

            'Out-of-bounds chance by play
            If isKneel Then
                oobChance = 0
            Else
                If playCall >= 1 And playCall <= 8 Then
                    'Designed runs
                    oobChance = 6
                Else
                    If playCall >= 9 And playCall <= 18 Then
                        If isSack = 1 Or ydsGained <= 0 Then
                            'Sacks and losses
                            oobChance = 2
                        Else
                            If playContext = 9 Then
                                'Scrambles
                                oobChance = 36
                            Else
                                'Catches
                                oobChance = 22
                            End If
                        End If
                    Else
                        'Anything else (returns, fakes): previous rate
                        oobChance = 14
                    End If
                End If
            End If

            If d100% <= oobChance Then

                runOOB = 1

                RN0 = Int(Rnd(1) * 4) + 1

                Select Case RN0
                    Case 1: I$ = "IS PUSHED OUT-OF-BOUNDS"
                    Case 2: I$ = "IS FORCED OUT"
                    Case 3: I$ = "IS PUSHED OUT"
                    Case 4: I$ = "IS KNOCKED OUT-OF-BOUNDS"
                End Select

                fumbPlayType = -1

                'Check if clock should be stopped
                If OutOfBoundsStopsClock% = 1 Then
                    playSegment = 5
                End If

            Else

                RN0 = Int(Rnd(1) * 24) + 1

                Select Case RN0
                    Case 1: I$ = "IS TACKLED"
                    Case 2: I$ = "IS HIT"
                    Case 3: I$ = "GOES DOWN"
                    Case 4: I$ = "IS GANG TACKLED"
                    Case 5: I$ = "IS STOPPED"
                    Case 6: I$ = "IS TRIPPED UP"
                    Case 7: I$ = "IS WRAPPED UP"
                    Case 8: I$ = "IS RIDDEN DOWN"
                    Case 9: I$ = "IS LEVELED"
                    Case 10: I$ = "IS PULLED DOWN"
                    Case 11: I$ = "IS HAULED DOWN"
                    Case 12: I$ = "IS SNOWED UNDER"
                    Case 13: I$ = "IS THROWN DOWN"
                    Case 14: I$ = "IS POPPED"
                    Case 15: I$ = "IS SMACKED"
                    Case 16: I$ = "IS SLAMMED"
                    Case 17: I$ = "IS BROUGHT DOWN"
                    Case 18: I$ = "IS DRAGGED DOWN"
                    Case 19: I$ = "IS TAKEN DOWN"
                    Case 20: I$ = "IS WRESTLED DOWN"
                    Case 21: I$ = "IS STOOD UP"
                    Case 22: I$ = "IS CUT DOWN"
                    Case 23: I$ = "IS SWARMED"
                    Case 24: I$ = "IS DROPPED"
                End Select

            End If

            'Dynamic PBP except for victory formation
            If Not isKneel Then

                If ydsToScore >= 100 Then

                    pbpString$ = "THE BALL CARRIER " + I$
                    displayLoss = RoundHalfUp%(ydsToScore - 100)

                    If displayLoss = 0 Then
                        pbpString$ = pbpString$ + " NEAR THE LINE OF SCRIMMAGE"
                    Else
                        pbpString$ = pbpString$ + " FOR A" + Str$(displayLoss)
                        pbpString$ = pbpString$ + " YARD LOSS"
                    End If

                Else

                    If ydsToScore > 0 Then

                        Call ShowChainMarker
                        pbpString$ = "AND HE " + I$ + " AT THE"

                        Call YARDLINE

                        'Round the field spot like the snap does,
                        'then make it a side-of-field number
                        roundedTeamYd = RoundHalfUp%(100 - ydsToScore)

                        If roundedTeamYd > 50 Then
                            roundedTeamYd = 100 - roundedTeamYd
                        End If

                        If roundedTeamYd <= 1 Then
                            pbpString$ = pbpString$ + " 1 YARD LINE"
                        Else
                            pbpString$ = pbpString$ + Str$(roundedTeamYd) + " YARD LINE"
                        End If

                    End If

                End If

                Call PBP

            End If 'Done excluding QB kneel

        End If 'Done with PBP building

    End If

End Sub


'----------------------------------------
'         StatusBoard Subroutine
'----------------------------------------
'This subroutine updates the scoreboard
'with the latest values for the clock,
'and possession location.
Sub StatusBoard ()

    Screen , , 0, 0

    If Screen(2, 1) <> 219 Then

        Call SETSCREEN
        Call SetChainMarker

    Else

        lineToGainOffset = -ydsToFirst
        ydsToScore = 100 - ydLine

        '-- The value of BW is always 0.
        Color 15 * (1 - BW), 1 + BW * 6
        Locate 4 + P1, 3

        'Print indicator of team with possession
        Print "*";: Locate 5 - P1, 3: Print " ";

        Call YARDLINE
        Call DisplayClockDown

    End If

End Sub


'----------------------------------------
'         ColorChange Subroutine
'----------------------------------------
'This routine checks to see if both teams
'have conflicting primary colors.
'If so, it will substitute the colors
'for the home team by either reversing
'them (with a slight color change) or
'otherwise using White/Grey/Black as
'an alternate color.
'In essence, it's the digital equivalent
'of assigning an alternate jersey color.
Sub ColorChange ()

    ' ** Home Team Colors **
    fg_color = teamRat_GAME(1, 2)
    bg_color = teamRat_GAME(1, 1)

    '-- Black Foreground --
    '-- Blue / Green / Cyan / Red / Magenta Background --
    If fg_color = 0 And ((bg_color >= 1 And bg_color <= 5) Or (bg_color >= 9 And bg_color <= 13)) Then
        'Change foreground to alternate version of background color
        'Change background to Black
        If bg_color < 9 Then
            teamRat_GAME(1, 2) = bg_color + 8
        Else
            teamRat_GAME(1, 2) = bg_color - 8
        End If
        teamRat_GAME(1, 1) = 0
    End If


    '-- Black Foreground --
    '-- Orange / Yellow Background --
    If (fg_color = 0) And (bg_color = 14 Or bg_color = 6) Then
        'Change foreground to background color
        'Change background to foreground color
        teamRat_GAME(1, 2) = bg_color
        teamRat_GAME(1, 1) = fg_color
    End If


    '-- Grey / White Foreground --
    '-- Blue / Green / Cyan / Red / Magenta Background --
    If (fg_color = 7 Or fg_color = 15) And ((bg_color >= 1 And bg_color <= 5) Or (bg_color >= 9 And bg_color <= 13)) Then
        'Change foreground to alternate version of background color
        'Change background to Grey | White
        If bg_color < 9 Then
            teamRat_GAME(1, 2) = bg_color + 8
        Else
            teamRat_GAME(1, 2) = bg_color - 8
        End If
        If fg_color = 7 Then
            teamRat_GAME(1, 1) = 15
        Else
            teamRat_GAME(1, 1) = 7
        End If
    End If


    '-- Grey / White Foreground --
    '-- Black Background --
    If (fg_color = 7 Or fg_color = 15) And (bg_color = 0) Then
        'Change foreground to Black
        'Change background to Grey | White
        teamRat_GAME(1, 2) = 0
        If fg_color = 7 Then
            teamRat_GAME(1, 1) = 15
        Else
            teamRat_GAME(1, 1) = 7
        End If
    End If


    '-- Blue / Green / Cyan / Red / Magenta Foreground --
    '-- Black Background --
    If ((fg_color >= 1 And fg_color <= 5) Or (fg_color >= 9 And fg_color <= 13)) And bg_color = 0 Then
        'Change foreground to Black
        'Change background to alternate version of foreground color
        teamRat_GAME(1, 2) = 0
        If fg_color < 9 Then
            teamRat_GAME(1, 1) = fg_color + 8
        Else
            teamRat_GAME(1, 1) = fg_color - 8
        End If
    End If


    '-- Blue / Green / Cyan / Red / Magenta Foreground --
    '-- White | Grey Background --
    If ((fg_color >= 1 And fg_color <= 5) Or (fg_color >= 9 And fg_color <= 13)) And (bg_color = 7 Or bg_color = 15) Then
        'Change foreground to Grey | White
        'Change background to foreground color
        If bg_color = 7 Then
            teamRat_GAME(1, 2) = 15
        Else
            teamRat_GAME(1, 2) = 7
        End If

        teamRat_GAME(1, 1) = fg_color
    End If


    '-- Blue / Green / Cyan / Red / Magenta Foreground --
    '-- Blue / Green / Cyan / Red / Magenta Background --
    If ((fg_color >= 1 And fg_color <= 5) Or (fg_color >= 9 And fg_color <= 13)) And ((bg_color >= 1 And bg_color <= 5) Or (bg_color >= 9 And bg_color <= 13)) Then
        'Change foreground to alternate version of background color
        'Change background to alternate version of foreground color
        If bg_color < 9 Then
            teamRat_GAME(1, 2) = bg_color + 8
        Else
            teamRat_GAME(1, 2) = bg_color - 8
        End If
        If fg_color < 9 Then
            teamRat_GAME(1, 1) = fg_color + 8
        Else
            teamRat_GAME(1, 1) = fg_color - 8
        End If

    End If


    '-- Orange / Yellow Foreground
    '-- Black / Blue / Green / Cyan / Red / Magenta Background --
    If (fg_color = 14 Or fg_color = 6) And ((bg_color >= 0 And bg_color <= 5) Or (bg_color >= 9 And bg_color <= 13)) Then
        'Change foreground to background color
        'Change background to foreground color
        teamRat_GAME(1, 2) = bg_color
        teamRat_GAME(1, 1) = fg_color
    End If


    '-- Orange / Yellow Foreground
    '-- Grey / White Background --
    If (fg_color = 14 Or fg_color = 6) And (bg_color = 7 Or bg_color = 15) Then
        'Change foregroundto background color
        'Change background to Grey | White
        teamRat_GAME(1, 2) = bg_color
        If fg_color = 7 Then
            teamRat_GAME(1, 1) = 15
        Else
            teamRat_GAME(1, 1) = 7
        End If
    End If


    '-- Blue / Green / Cyan / Red / Magenta Foreground --
    '-- Orange / Yellow Background
    If (((fg_color >= 1 And fg_color <= 5) Or (fg_color >= 9 And fg_color <= 13)) And (bg_color = 14 Or bg_color = 6)) Then
        'Change foregroundto background color
        'Change background to foreground color
        teamRat_GAME(1, 2) = bg_color
        teamRat_GAME(1, 1) = fg_color
    End If


    '-- Grey / White Foreground --
    '-- Orange / Yellow Background
    If (fg_color = 7 Or fg_color = 15) And (bg_color = 14 Or bg_color = 6) Then
        'Change foregroundto background color
        'Change background to Grey | White
        teamRat_GAME(1, 2) = bg_color

        'teamRat_GAME(1, 1) = 0
        If fg_color = 7 Then
            teamRat_GAME(1, 1) = 15
        Else
            teamRat_GAME(1, 1) = 7
        End If
    End If

End Sub


'----------------------------------------
'       DisplayClockDown Subroutine
'----------------------------------------
'Outputs current clock time and quarter,
'as well as down and yardage on the StatusBoard
Sub DisplayClockDown

    Color 15 * (1 - BW), 4 + BW * 3

    TI = gameClock!
    TI = TI + TI * (TI < 0)
    I = Int(TI / 60)

    Call TICKERUPDATE

    J = TI - I * 60

    qtrTime! = I + J / 100

    Locate 3, 46:
    If quarter <= 4 Then
        Print Using " TIME: ##.##     QUARTER: #  "; qtrTime!, quarter;
    Else
        'Quarter >= 5 (Aka OVERTIME)
        'Sudden Death To Win, NCAA, Mod SD Postseason
        If (overtimeOpt >= 2 And overtimeOpt <= 5) Or overtimeOpt = 8 Then
            'No Time Limit (Don't Track Clock)
            Print " TIME:  -.--     QUARTER: OT ";
        Else
            Print Using " TIME: ##.##     QUARTER: OT "; qtrTime!;
        End If

    End If

    Locate 3, 55: Print ":";
    Locate , 75: Print Tab(80); " ";

    Locate 4, 46: Print Using " DOWN: #"; currDown;
    Print Tab(62);

    If ydsToFirst >= (ydsToScore - YDS_TOLERANCE!) Then
        Print " TO GO: GOAL";
    Else
        If ydsToFirst >= 0.7 Then
            Print Using " TO GO: ##"; RoundHalfUp%(ydsToFirst);
        Else
            Print " TO GO: INCHES";
        End If
    End If

    Print Tab(80); " ";

    Locate 5, 46: Print " BALL ON ";

    Call YARDLINE
    roundedTeamYd = RoundHalfUp%(ydLineTeam)

    If ydLine < 50 Then
        Print "OWN";
    Else
        If ydLine = 50 Then
            Print "THE";
        Else
            Print "OPP";
        End If
    End If

    If roundedTeamYd <= 1 Then
        Print " 1 YD LINE ";
    Else
        Print Using " ## YD LINE "; roundedTeamYd;
    End If

    Print Tab(80); " ";

    Locate 6, 46

    Color 0, 4 + BW * 3: Print String$(35, 220);

End Sub


'----------------------------------------
'           DEFMENU Subroutine
'----------------------------------------
'This subroutine gives the user a menu for
'selecting their defensive choices.
Sub DEFMENU (defEra)

    If IsDefensePC Then

        Call ComputerDefense(defEra)
        Call DEF_CheckGoalLine

    Else

        Do

            goodSelection = 1

            'Determine Line Formation
            Call FRAMEOPTION(10, D)
            Print "SELECT DEFENSIVE LINE PLAY "; gameTeams$(D)

            'If teamYears(impactTeam) <= 1945 Then
            'Historic menu

            'The problem with this is dLine doesn't align
            'in any way with the current menu
            '    For dLine = 1 To 4:
            '        Locate 10 + dLine, 14
            '        Print dLine - 1; "- "; defFormEraA$(dLine); Tab(41); dLine - 1; "- "; defFormEraA$(dLine)
            '    Next dLine

            'Else

            For dLine = 1 To 5:
                Locate 10 + dLine, 14
                Print dLine - 1; "- "; defPlay$(dLine); Tab(41); dLine + 4; "- "; defPlay$(dLine + 5)
            Next dLine

            Print
            Locate , 27: Print "G - GOAL LINE (5 YL AND IN)"

            If playSegment < 4 And timeouts(D) > 0 Then
                Locate , 27: Print "T - CALL TIMEOUT"
            End If

            Do

                I$ = GetKeyPress$

                If UCase$(I$) = Chr$(17) Then
                    Cls
                    End
                End If

                If UCase$(I$) = "G" And ydLine >= (95 - YDS_TOLERANCE!) Then
                    dLine = 13
                    Screen , , 0, 0
                    Exit Sub
                End If

                If UCase$(I$) = "T" Then
                    Call TimeoutCalled(D, periodOver, 0)
                    Call CheckGameClock
                    If gameClock! = 0 Then Exit Sub
                    'If periodOver = 1 Then GoTo 3360
                End If

                dLine = Val(I$)

            Loop Until dLine >= 0 And dLine <= 9 And UCase$(I$) <> "G" And UCase$(I$) <> "T"

            'Adjust dLine to match
            'plays lined out from menu
            dLine = dLine + 1

            Screen , , 0, 0

            'End If

            'Determine Pass Coverage
            Call FRAMEOPTION(10, D)
            Print "SELECT PASS COVERAGE "; gameTeams$(D)

            For covChoice = 1 To 5
                Locate 10 + covChoice, 14
                Print covChoice - 1; "- "; passCov$(covChoice); Tab(41); covChoice + 4; "- "; passCov$(covChoice + 5)
            Next covChoice

            Locate , 41: Print " B - BLITZ ENGAGE"

            goodChoice = 0

            Do

                J$ = GetKeyPress$

                'Main loop condition
                If J$ <> Chr$(27) Then
                    If UCase$(I$) = "B" Then coverage = 10: Exit Do
                    coverage = Val(J$)
                End If

                If coverage >= 0 And coverage <= 9 Or I$ = Chr$(27) Then
                    goodChoice = 1
                End If

                If teamYears(D) <= 1960 And (coverage = 5 Or coverage = 6) Then
                    'These coverages would have only been used in the 1960's and on
                    pbpString$ = "THIS COVERAGE WAS FIRST USED BY TEAMS IN THE 1960's; CHOOSE AGAIN"
                    Call PBP
                    goodChoice = 0
                End If

            Loop Until goodChoice = 1

            Screen , , 0, 0

            If J$ <> Chr$(27) Then

                coverage = coverage + 1

                'More loop conditions
                '(5-2 Pass Rush Or Inside Stunt) AND (Blitz ILB or Blitz Engage)
                If (dLine = 7 Or dLine = 8) And (coverage = 7 Or coverage = 9 Or coverage = 11) Then
                    goodSelection = 0
                End If

                '(5-2 Inside Stunt Or 4-3 Outside Stunt) AND (Blitz OLB or Blitz Engage)
                If (dLine = 9 Or dLine = 10) And (coverage = 8 Or coverage = 10 Or coverage = 11) Then
                    goodSelection = 0
                End If

            End If

        Loop Until goodSelection = 1

    End If

    'Nickel coverage has it's
    'own rush effectiveness
    If coverage = 5 Then
        dLine = 11
    End If

    'Prevent coverage has it's
    'own rush effectiveness
    If coverage = 6 Then
        dLine = 12
    End If

End Sub


'----------------------------------------
'      DEF_CheckGoalLine Subroutine
'----------------------------------------
'This subroutine automatically picks a
'goal line defense when 5 yards are left.
Sub DEF_CheckGoalLine ()

    If (quarter >= 9 And overtimeOpt = 4) Then
        'Confirm we are here correctly
        'and goal line is being chosen
        'If so, make the package even
        'more effective, or make sure
        'the offense is less effective
        '-- FATIGUE not implemented --
    End If

    If ydLine > (95 - YDS_TOLERANCE!) Then
        'Jumbo Package, Man-to-Man Coverage
        dLine = 13
        coverage = 2
    End If

End Sub

'----------------------------------------
'    DEF_DownDistanceLogic Subroutine
'----------------------------------------
' This routine handles the regular logic
' for computer defense choices on down
' and distance. Special circumstances have
' already been checked for prior to this
' routine being called.
Sub DEF_DownDistanceLogic

    Dim matched, scoreDiffDef

    scoreDiffDef = score(D, 0) - score(P1, 0)

    matched = 0

    Select Case currDown

        Case 1

            If ydsToFirst > 10 Then

                matched = 1
                Call Rolld100(RN0)
                dLine = 1
                coverage = 2

                Select Case RN0

                    Case 1 To 5

                        dLine = 5
                        Call Rolld100(RN1)

                        Select Case RN1
                            Case 1 To 45: coverage = 7
                            Case 46 To 90: coverage = 8
                            Case 91 To 95: coverage = 9
                            Case 96 To 100: coverage = 10
                        End Select

                    Case 6 To 20
                        dLine = 6
                        coverage = 3

                    Case 21 To 55
                        dLine = 1
                        coverage = 5

                    Case 56 To 90
                        dLine = 2

                    Case 91 To 95
                        coverage = 1

                End Select

            End If

            If ydsToFirst < 10 Then

                matched = 1
                dLine = 1
                coverage = 1

                If d100% <= 50 Then
                    dLine = 2
                    coverage = 3
                Else
                    dLine = 4
                End If

            End If

            ' ydsToFirst = 10: unmatched, falls to shared fallback below

        Case 2

            If ydsToFirst > 8 Then

                matched = 1
                Call Rolld100(RN0)
                dLine = 1
                coverage = 2

                Select Case RN0

                    Case 1 To 5
                        dLine = 5
                        Call Rolld100(RN1)
                        Select Case RN1
                            Case 1 To 45: coverage = 7
                            Case 46 To 90: coverage = 8
                            Case 91 To 95: coverage = 9
                            Case 96 To 100: coverage = 10
                        End Select

                    Case 6 To 20
                        dLine = 6
                        coverage = 3

                    Case 21 To 55
                        dLine = 1
                        coverage = 5

                    Case 56 To 90
                        dLine = 2

                    Case 91 To 95
                        coverage = 1

                End Select

            End If

            If ydsToFirst < 5 Then

                matched = 1
                dLine = 1
                coverage = 1

                If d100% <= 50 Then
                    dLine = 2
                    coverage = 3
                Else
                    dLine = 4
                End If

            End If

            ' ydsToFirst = 5,6,7,8: unmatched, falls to shared fallback below

        Case 3

            If ydsToFirst >= 3 Then

                matched = 1
                Call Rolld100(RN0)
                dLine = 1
                coverage = 2

                Select Case RN0

                    Case 1 To 5
                        dLine = 5
                        Call Rolld100(RN1)
                        Select Case RN1
                            Case 1 To 45: coverage = 7
                            Case 46 To 90: coverage = 8
                            Case 91 To 95: coverage = 9
                            Case 96 To 100: coverage = 10
                        End Select

                    Case 6 To 20
                        dLine = 6
                        coverage = 3

                    Case 21 To 55
                        dLine = 1
                        coverage = 5

                    Case 56 To 90
                        dLine = 2

                    Case 91 To 95
                        coverage = 1

                End Select

            Else

                matched = 1
                dLine = 1
                coverage = 1
                If d100% <= 50 Then
                    dLine = 2
                    coverage = 3
                Else
                    dLine = 4
                End If

            End If

        Case 4

            If ydLine >= 68 Then

                If (quarter = 4 And scoreDiffDef > 10) Or (quarter >= 3 And scoreDiffDef > 21) Then

                    matched = 1
                    Call Rolld100(RN0)
                    dLine = 1
                    coverage = 2

                    Select Case RN0

                        Case 1 To 5

                            dLine = 5
                            Call Rolld100(RN1)

                            Select Case RN1
                                Case 1 To 45: coverage = 7
                                Case 46 To 90: coverage = 8
                                Case 91 To 95: coverage = 9
                                Case 96 To 100: coverage = 10
                            End Select

                        Case 6 To 20
                            dLine = 6
                            coverage = 3

                        Case 21 To 55
                            dLine = 1
                            coverage = 5

                        Case 56 To 90
                            dLine = 2

                        Case 91 To 95
                            coverage = 1

                    End Select

                End If

            End If

            If ydsToFirst >= 3 Then

                matched = 1
                Call Rolld100(RN0)
                dLine = 1
                coverage = 2

                Select Case RN0

                    Case 1 To 5
                        dLine = 5
                        Call Rolld100(RN1)
                        Select Case RN1
                            Case 1 To 45: coverage = 7
                            Case 46 To 90: coverage = 8
                            Case 91 To 95: coverage = 9
                            Case 96 To 100: coverage = 10
                        End Select

                    Case 6 To 20
                        dLine = 6
                        coverage = 3

                    Case 21 To 55
                        dLine = 1
                        coverage = 5

                    Case 56 To 90
                        dLine = 2

                    Case 91 To 95
                        coverage = 1

                End Select

            Else

                matched = 1
                dLine = 1
                coverage = 1

                If d100% <= 50 Then
                    dLine = 2
                    coverage = 3
                Else
                    dLine = 4
                End If

            End If

    End Select

    If matched = 0 Then

        'Fallback logic
        If d100% <= leagRat_GAME(P1, 7) Then

            dLine = 1
            coverage = 1
            If d100% <= 50 Then
                dLine = 2
                coverage = 3
            Else
                dLine = 4
            End If

        Else

            Call Rolld100(RN0)
            dLine = 1
            coverage = 2

            Select Case RN0

                Case 1 To 5
                    dLine = 5
                    Call Rolld100(RN1)
                    Select Case RN1
                        Case 1 To 45: coverage = 7
                        Case 46 To 90: coverage = 8
                        Case 91 To 95: coverage = 9
                        Case 96 To 100: coverage = 10
                    End Select

                Case 6 To 20
                    dLine = 6
                    coverage = 3

                Case 21 To 55
                    dLine = 1
                    coverage = 5

                Case 56 To 90
                    dLine = 2

                Case 91 To 95
                    coverage = 1

            End Select

        End If

    End If

    ' Downgrade Nickel to Short Zone if it's not appropriate for field position/distance
    If coverage = 5 And (ydLine >= 90 Or ydsToFirst < 7) Then
        coverage = 3
    End If

End Sub


'----------------------------------------
'         Turnover_PAT Subroutine
'----------------------------------------
'Handle return of turnover in PAT attempt
'This could either be one of the two:
'- An INT in the Endzone (2 Pt Conv)
'- A blocked kick (PAT)
Sub Turnover_PAT

    ydLine = 1
    ydsToScore = 99

    defPlayer = GetSackPlayer%

    Call CHANGEPOSS

    Call ShowChainMarker
    Call YARDLINE

    'Return blocked PAT
    If d100% <= 18 Then
        'Automatic TD
        ydsGained = 110
    Else
        ydsGained = Int(Rnd(1) * 21) + 50
    End If

    Call YARDAGE

    playContext = 12

    startYds = 100 - ydLine
    endYds = startYds - ydsGained
    Call MOVEBALL

    '2 points on return only allowed for...
    If ydsGained + ydLine > 99.99 Then

        returnYds = Int(100 - ydLine)
        If returnYds > 0 Then
            pbpString$ = "RETURNED FOR " + YardsGainedStr$(returnYds) + " YARDS"
        Else
            pbpString$ = "HE QUICKLY FALLS ON IT TO PROTECT IT."
        End If

        Call PBP

        score(P1, quarter) = score(P1, quarter) + 2
        score(P1, 0) = score(P1, 0) + 2

        pbpString$ = "THAT WILL BE WORTH 2 POINTS!!"
        Call PBP

        Call SETSCREEN
        Call SCOREUPD

    Else

        pbpString$ = "RETURNED FOR " + YardsGainedStr$(ydsGained) + " YARDS"
        Call PBP

    End If

    currDown = 1
    ydsToFirst = 10

    ydLine = ydsGained
    ydsToScore = 100 - ydLine

    endZone = 0

End Sub


'----------------------------------------
'         GetPATChoice Subroutine
'----------------------------------------
'This subroutine handles the computer's
'choice for a TD conversion, or lets
'a human user make their choice as applicable.
Sub GetPATChoice (userChoice)

    Dim scoreDiffOff
    
    'Default value (no choice made)
    userChoice = 0

    If ruleOptType = 4 Then
        'WFL = No PAT
        'Action Point is like a 2-pt conversion
        userChoice = 2
    Else

        'No 2-point try allowed
        If TwoPtTrySupported% = 0 Then

            '2 PT conversion not a rule
            userChoice = 1

        Else

            If IsOffensePC Then

                ' College Overtime
                ' Force 2-point conversion based on year
                ' 2019-2020 = 3rd OT (Q = 7)
                ' 2021+ = 2nd OT (Q = 6)
                If OTTwoPointRequired% = 1 Then

                    userChoice = 2

                Else

                    pbpString$ = "1-KICK EP 2-GO FOR TWO"
                    Call PBP

                    ' *** Computer on Offense, or PC vs. PC ***

                    'By default, go for one
                    userChoice = 1

                    'Determine score deficit
                    scoreDiffOff = score(P1, 0) - score(D, 0)

                    ' ***** When to "Go for TWO" *****

                    If ruleOptType = 1 And ruleOptPro >= 4 Then
                        'NFL, Post 1994 (when 2 pt conversion was implemented)
                        ' 4th quarter, down by 9 and 10 minutes left
                        ' 4th quarter, down by 5 and 7 minutes left
                        ' 4th quarter, down by 2 and 2 minutes left
                        If quarter = 4 And (scoreDiffOff = -9 And gameClock! < 600) Or _
                            (scoreDiffOff = -5 And gameClock! < 420) or _
                            (scoreDiffOff = -2 And gameClock! < 120) Then
                            userChoice = 2
                        End If

                        'Mod Sudden Death, Down by 1
                        'That is, 1st team scored; a 2-pt conversion is the only way to win
                        If isOT = 1 And overtimeOpt = 8 And scoreDiffOff = -1 Then
                            userChoice = 2
                        End If

                    Else

                        'College / AFL / WLAF / USFL
                        ' Decide based on down / score

                        ' 3rd / 4th quarter, down by 18
                        ' 4th quarter, down by 16
                        If (quarter >= 3 And scoreDiffOff = -18) Or (quarter = 4 And scoreDiffOff = -16) Then
                            userChoice = 2
                        Else
                            '1) down by 2
                            '2) ahead by 5 | 12
                            If scoreDiffOff = -2 Or scoreDiffOff = 1 Or scoreDiffOff = 5 Or scoreDiffOff = 12 Then
                                userChoice = 2
                            Else
                                'Anytime outside the final 2-min warning
                                If Not (quarter = 4 And gameClock! > 240 Or quarter < 4) Then
                                    'down by 1 | 4 | 5 | 8 | 10 | 13
                                    If scoreDiffOff = -1 Or scoreDiffOff = -4 Or scoreDiffOff = -5 Or scoreDiffOff = -8 Or scoreDiffOff = -10 Or scoreDiffOff = -13 Then
                                        userChoice = 2
                                    End If
                                End If

                            End If

                        End If

                    End If

                End If

            Else

                If OTTwoPointRequired% = 1 Then
                    'College overtime: 2-point try required
                    pbpString$ = "TWO-POINT TRY REQUIRED"
                    Call PBP
                    userChoice = 2
                Else
                    ' *** Human player on Offense ***
                    pbpString$ = "1-KICK EP 2-GO FOR TWO"

                    Do
                        Call PBP
                        I$ = GetKeyPress$
                        userChoice = Val(I$)
                    Loop Until userChoice = 1 Or userChoice = 2
                End If

            End If 'Done wth user choice

        End If 'Done checking if 2 pt conv possible

    End If 'Done checking WFL

End Sub


'----------------------------------------
'          LongGainPBP Subroutine
'----------------------------------------
'This subroutine chooses the play-by-play
'text for the start of a play where any
'long gain has been calculated.
Sub LongGainPBP ()

    RN0 = Int(Rnd(1) * 20) + 1

    Select Case RN0
        Case 1: pbpString$ = "HE BREAKS FREE"
        Case 2: pbpString$ = "HE DODGES A TACKLER"
        Case 3: pbpString$ = "HE STIFF ARMS A TACKLER"
        Case 4: pbpString$ = "HE SPRINTS DOWN THE SIDELINE"
        Case 5: pbpString$ = "HE'S GOT DAYLIGHT"
        Case 6: pbpString$ = "HE CUTS BACK"
        Case 7: pbpString$ = "HE CUTS UPFIELD"
        Case 8: pbpString$ = "HE DARTS THROUGH A GAPING HOLE"
        Case 9: pbpString$ = "HE HAS LOTS OF ROOM"
        Case 10: pbpString$ = "HE JUKES PAST A DEFENDER"
        Case 11: pbpString$ = "HE GOES INTO TURBO MODE"
        Case 12: pbpString$ = "HE SHIFTS INTO HIGH GEAR"
        Case 13: pbpString$ = "HE BREAKS IT BIG!!"
        Case 14: pbpString$ = "HE BURSTS INTO OPEN FIELD"
        Case 15: pbpString$ = "HE RUNS WILD"
        Case 16: pbpString$ = "HE POPS A BIG ONE"
        Case 17: pbpString$ = "HE BUSTS ONE"
        Case 18: pbpString$ = "HE FIGHTS THROUGH THE LINE"
        Case 19: pbpString$ = "HE SHAKES OFF THE DEFENSE"
        Case 20: pbpString$ = "HE SEES A BREAK"
    End Select

    Call PBP

End Sub


'----------------------------------------
'         RunForTD_PBP Subroutine
'----------------------------------------
'This subroutine generates the Play-by-Play
'for a rushing TD.
Sub RunForTD_PBP ()

    RN0 = Int(Rnd(1) * 29) + 1

    Select Case RN0
        Case 1: pbpString$ = "HE BREAKS FREE"
        Case 2: pbpString$ = "HE DODGES A TACKLER"
        Case 3: pbpString$ = "HE STIFF ARMS A TACKLER"
        Case 4: pbpString$ = "HE SPRINTS DOWN THE SIDELINE"
        Case 5: pbpString$ = "HE SEES DAYLIGHT"
        Case 6: pbpString$ = "HE'S GOT DAYLIGHT"
        Case 7: pbpString$ = "HE CUTS UPFIELD"
        Case 8: pbpString$ = "HE DARTS THROUGH A GAPING HOLE"
        Case 9: pbpString$ = "HE HAS LOTS OF ROOM"
        Case 10: pbpString$ = "HE BREAKS IT"
        Case 11: pbpString$ = "HE TURNS ON THE JETS"
        Case 12: pbpString$ = "HE SHIFTS INTO HIGH GEAR"
        Case 13: pbpString$ = "HE BREAKS IT BIG!!"
        Case 14: pbpString$ = "HE BURSTS INTO OPEN FIELD"
        Case 15: pbpString$ = "HE RUNS WILD"
        Case 16: pbpString$ = "HE POPS A BIG ONE"
        Case 17: pbpString$ = "HE BUSTS ONE"
        Case 18: pbpString$ = "HE FIGHTS THROUGH THE LINE"
        Case 19: pbpString$ = "HE SHAKES OFF THE DEFENSE"
        Case 20: pbpString$ = "HE SEES A BREAK"
        Case 21: pbpString$ = "HE'S GONE!"
        Case 22: pbpString$ = "NO ONE IS CLOSE TO CATCHING HIM"
        Case 23: pbpString$ = "SEE YOU LATER!!"
        Case 24: pbpString$ = "HE GETS THE CORNER"
        Case 25: pbpString$ = "HE COULD WALK THAT ONE IN"
        Case 26: pbpString$ = "HE'LL GO THE DISTANCE"
        Case 27: pbpString$ = "THERE HE GOES!!"
        Case 28: pbpString$ = "HE COULD..GO..ALL..THE..WAY!"
        Case 29: pbpString$ = "HE'S PAST THE SECONDARY"
    End Select

    Call PBP

End Sub


'----------------------------------------
'         SETWEATHER Subroutine
'----------------------------------------
'This subroutine presents the user a menu
'that helps set the wind and weather options
Sub SETWEATHER ()

    Call SETSCREEN

    Call OPTIONBOX(9)

    Print "WEATHER OPTIONS "
    Locate 12, 14
    Locate , 14: Print "0 - GOOD"
    Locate , 14: Print "1 - BAD (RAIN/SNOW)"
    Locate , 14: Print "2 - TERRIBLE (BLIZZARD/HEAVY RAIN)"
    Locate , 14: Print "3 - COMPUTER SELECT"

    If autoPlay = 1 Then
        'Read weather from schedule options
        choice = schedOptions(20)
    Else

        Do
            I$ = GetKeyPress$
            choice = Val(I$)
        Loop Until choice >= 1 And choice <= 3 Or I$ = "0"

    End If

    Screen , , 0, 0

    'Figure out which team to favor
    'for trends happening over decades.
    'Currently this is only for the
    'impact weather has on pass comp %.
    If gameLoc = 2 Then
        impactTeam = 0
    Else
        impactTeam = gameLoc
    End If

    lightPrecip = 0
    heavyPrecip = 0

    Select Case choice

        Case 1
            lightPrecip = 1
            heavyPrecip = 0

        Case 2
            lightPrecip = 0
            heavyPrecip = 1

        Case 3

            Call Rolld100(RN1)

            Select Case RN1

                Case 20 To 38
                    'Snow affects 7% of games
                    'Light rain affects 12% of games
                    lightPrecip = 1
                    heavyPrecip = 0

                Case 7 To 12
                    'Blizzards affect 1% of games
                    'Heavy rain affects 5% of games
                    lightPrecip = 0
                    heavyPrecip = 1

            End Select

    End Select

    If lightPrecip = 1 Then

        'Bad Weather
        climate(4) = -1
        climate(5) = 1
        Select Case teamYears(impactTeam)

            Case Is <= 1989
                climate(6) = 6

            Case 1990 To 1999
                climate(6) = 5

            Case 2000 To 2009
                climate(6) = 4

            Case Is >= 2010
                climate(6) = 3

        End Select

    End If

    If heavyPrecip = 1 Then

        climate(4) = -2
        climate(5) = 2
        Select Case teamYears(impactTeam)

            Case Is <= 1989
                climate(6) = 11

            Case 1990 To 1999
                climate(6) = 9

            Case 2000 To 2009
                climate(6) = 8

            Case Is >= 2010
                climate(6) = 6

        End Select

    End If

    Call OPTIONBOX(9)

    strongWind = 0
    lightWind = 0

    Print "WIND OPTIONS "
    Locate 12, 14
    Locate , 14: Print "0 - NONE                        "
    Locate , 14: Print "1 - LIGHT TO MODERATE (< 15 MPH)"
    Locate , 14: Print "2 - STRONG AND GUSTY (>= 15 MPH)"
    Locate , 14: Print "3 - COMPUTER SELECT             "

    If autoPlay = 1 Then
        choice = schedOptions(19)
    Else
        Do
            I$ = GetKeyPress$
            choice = Val(I$)
        Loop Until choice >= 0 And choice <= 3
    End If

    Screen , , 0, 0

    Select Case choice

        Case 1
            lightWind = 1
            strongWind = 0

        Case 2
            lightWind = 0
            strongWind = 1

        Case 3

            Call Rolld100(RN1)

            Select Case RN1

                Case 1 To 26
                    'Light wind impacts 27% of games
                    lightWind = 1
                    strongWind = 0

                Case 45 To 60
                    'Strong wind impacts 15% of games
                    lightWind = 0
                    strongWind = 1

            End Select

    End Select

    If lightWind = 1 Then

        'Light Wind
        'Distance impacted by 1-3 yards
        climate(1) = -(Int(Rnd(1) * 3) + 1)

        Select Case teamYears(impactTeam)

            Case Is <= 1989
                climate(2) = -3
                '5%-8%
                climate(3) = 0 - (Int(Rnd(1) * 4) + 5)

            Case 1990 To 1999
                climate(2) = -3
                '5%-7%
                climate(3) = 0 - (Int(Rnd(1) * 3) + 5)

            Case 2000 To 2009
                climate(2) = -3
                '4%-6%
                climate(3) = 0 - (Int(Rnd(1) * 2) + 4)

            Case Is >= 2010
                climate(2) = -2
                climate(3) = -4

        End Select

    End If

    If strongWind = 1 Then

        'Strong Wind
        'Distance impacted by 4-7 yards
        climate(1) = climate(1) = -(Int(Rnd(1) * 4) + 4)

        Select Case teamYears(impactTeam)

            Case Is <= 1989
                '7%-10%
                climate(2) = 0 - Int(Rnd(1) * 4) + 7
                '15%-20%
                climate(3) = 0 - Int(Rnd(1) * 6) + 15

            Case 1990 To 1999
                '6%-8%%
                climate(2) = -7
                '12%-18%
                climate(3) = 0 - Int(Rnd(1) * 7) + 12

            Case 2000 To 2009
                '5%-7%
                climate(2) = 0 - Int(Rnd(1) * 3) + 5
                '10-15%
                climate(3) = 0 - Int(Rnd(1) * 6) + 10

            Case Is >= 2010
                '4%-6%
                climate(2) = -5
                '8%-12%
                climate(3) = 0 - Int(Rnd(1) * 5) + 8

        End Select

    End If

End Sub


'----------------------------------------
'            FGATT Subroutine
'----------------------------------------
'This subroutine tracks and increments FG
'attempts based on yardage increments for
'the current kicker.
Sub FGATT ()

    Select Case FieldGoalDistance%

        Case 1 To 19
            playerFGA(P1, activeKicker(P1), 0) = playerFGA(P1, activeKicker(P1), 0) + 1

        Case 20 To 29
            playerFGA(P1, activeKicker(P1), 1) = playerFGA(P1, activeKicker(P1), 1) + 1

        Case 30 To 39
            playerFGA(P1, activeKicker(P1), 2) = playerFGA(P1, activeKicker(P1), 2) + 1

        Case 40 To 49
            playerFGA(P1, activeKicker(P1), 3) = playerFGA(P1, activeKicker(P1), 3) + 1

        Case Is >= 50
            playerFGA(P1, activeKicker(P1), 4) = playerFGA(P1, activeKicker(P1), 4) + 1

    End Select

End Sub


'----------------------------------------
'            FGMADE Subroutine
'----------------------------------------
'This subroutine tracks and increments FG
'made based on yardage increments for
'the current kicker.
Sub FGMADE ()

    fgAttYds = FieldGoalDistance%

    If fgAttYds > gameLongFGAtt(P1, activeKicker(P1)) Then
        gameLongFGAtt(P1, activeKicker(P1)) = fgAttYds
    End If

    Select Case fgAttYds

        Case 1 To 19
            playerFGM(P1, activeKicker(P1), 0) = playerFGM(P1, activeKicker(P1), 0) + 1

        Case 20 To 29
            playerFGM(P1, activeKicker(P1), 1) = playerFGM(P1, activeKicker(P1), 1) + 1

        Case 30 To 39
            playerFGM(P1, activeKicker(P1), 2) = playerFGM(P1, activeKicker(P1), 2) + 1

        Case 40 To 49
            playerFGM(P1, activeKicker(P1), 3) = playerFGM(P1, activeKicker(P1), 3) + 1

        Case Is >= 50
            playerFGM(P1, activeKicker(P1), 4) = playerFGM(P1, activeKicker(P1), 4) + 1

    End Select

End Sub


'----------------------------------------
'       ComputerOffense Subroutine
'----------------------------------------
'This subroutine determines the offensive
'plays to call for the computer. Decisions
'are carefully made based on several factors.
Sub ComputerOffense ()

    ' *** INITIALIZATION & CONSTANTS ***
    Dim inFGRange, inNormFGRange, maxPts
    Dim passForceBelow, teamRushPct
    Dim scoreDiffDef, scoreDiffOff

    scoreDiffDef = score(D, 0) - score(P1, 0)
    scoreDiffOff = score(P1, 0) - score(D, 0)

    fgAttLine = (117 - fgLimit% + goalPostAdj)
    inFGRange = fgAttLine - 3
    inNormFGRange = 68 + goalPostAdj 'fgAttLine + 10

    teamRushPct = leagRat_GAME(P1, 7)
    maxPts = MaxPtsPerScore%

    baseAdj! = -1

    'Increase run / pass % balance
    '  rushAdjAI - factor the AI tendency
    '    to favor passes in special scenarios
    '  passForceBelow = teams below this threshold
    '    will pass on long downs instead of run
    If ruleOptType = 0 Then

        passForceBelow = 50

        Select Case teamRushPct

            Case Is <= 44
                rushAdjAI = 8

            Case 45 To 54
                rushAdjAI = 10

            Case 55 To 57
                rushAdjAI = 17

            Case Is >= 58
                rushAdjAI = 8

        End Select

    Else

        passForceBelow = 60

        'Scale rush % to fit actual data (1999-2025)
        rushAdjAI = CInt(6.7 + 0.15 * teamRushPct)

        If teamYears(P1) < 1999 Then
            rushAdjAI = rushAdjAI + 8
        End If

        'Select Case teamRushPct

        'Case Is <= 44:
        'rushAdjAI = 20

        'Case 45 To 54:
        'rushAdjAI = 30

        'Case 55 To 57:
        'rushAdjAI = 40

        'Case Is >= 58:
        'rushAdjAI = 24

        'End Select

    End If

    'Adjust rush % to account for how QB sneaks
    'are handled in the code
    teamRushPct = CInt((teamRushPct * 0.86))

    '--------------------
    ' 2-POINT CONVERSION
    '--------------------
    If endZone = 1 Then

        Call Rolld100(RN0)

        Select Case RN0

            'Rollout Pass
            Case 1 To 25:
                playCall = 17

                ' Medium Pass
            Case 26 To 50:
                playCall = 11

                ' Short Pass
            Case 51 To 70:
                playCall = 10

                ' Option
            Case 71 To 80:
                playCall = 5

                ' Sweep
            Case 81 To 90:
                playCall = 4

                ' Off Tackle
            Case 91 To 100:
                playCall = 3

        End Select

        'OFF penalty before conversion
        If ydLine < 98 Then

            'Longer conversions shouldn't chance Run/Option/Short Pass
            If playCall = 3 Or playCall = 4 Or playCall = 5 Or playCall = 10 Then
                playCall = 11
            End If

        End If

        Exit Sub

    End If


    '--------------------
    ' 4th QUARTER
    '--------------------
    'Offense leading, Defense no timeouts,
    'Check clock limits for each down (kneelClock!)
    If quarter = 4 And timeouts(D) = 0 And score(P1, 0) > score(D, 0) Then

        If currDown < 4 Then
            'Downs 1-3: each kneel burns full clock,
            'but only if DEF can't call a timeout
            kneelClock! = 33 * (4 - currDown)
            If timeouts(D) = 0 Then
                canKneel = 1
            Else
                canKneel = 0
            End If
        Else
            '4th down: the ball is turned over and the clock stops
            'on change of possession. Only the play's own time runs
            If teamYears(P1) >= 1979 Then
                'The QB runs out the clock before going down (~8 secs time)
                kneelClock! = 8
            Else
                'Before 1979 there is no kneel; run plays are used instead (3-7 secs time)
                kneelClock! = 3
            End If
            canKneel = 1
        End If

        'Don't kneel just before the two-minute warning
        'Clock would stop at 2:00 and the down would be wasted
        If (quarter = 2 Or quarter >= 4) And warningTime = 0 And gameClock! > 120 Then
            canKneel = 0
        End If

        If canKneel = 1 And gameClock! <= kneelClock! Then

            playType = 1

            'Victory formation wasn't widely used until the 1980s
            If teamYears(P1) >= 1979 Then

                ' *** VICTORY FORMATION ***
                playCall = 9
                kneelCalled = 1

            Else

                Call Rolld100(RN1)

                Select Case RN1

                    Case 1 To 20
                        'QBSneak
                        playCall = 8

                    Case 21 To 45
                        'Blast
                        playCall = 1

                    Case 46 To 100
                        'Dive
                        playCall = 2

                End Select

            End If

            Exit Sub

        End If

    End If

    If ((quarter = 2 And ydLine > 40) Or quarter >= 4) And gameClock! <= TwoMinuteStart! Then

        ' *** TWO-MINUTE WARNING ***
        '---------------------------
        'Trailing by 4+; FG won't tie
        If scoreDiffDef > 3 Then
            If quarter >= 4 Then
                GoTo 8880
            End If
            If quarter = 2 Then
                GoTo 8885
            End If
        End If

        'Tied or trailing by 1-3 points
        If scoreDiffDef >= 0 Then
            GoTo 8885
        End If

        '2nd Qtr, Past Own 40 Yd Line
        If ydLine > 40 And quarter = 2 Then
            GoTo 8885
        End If

        If d100% <= 60 Then
            playCall = 3
        Else
            playCall = 4
        End If

        '< 22 secs to go, leading in OT quarter, in FG range
        '(2nd Qtr and ties go to 8885 first; victory formation is checked before this)
        If gameClock! <= 22 And (quarter = 2 Or quarter > 4 Or (quarter = 4 And scoreDiffOff = 0)) And _
            ydLine >= inFGRange Then
            'Field Goal
            playCall = 20
        End If

        '4th Down, In FG range, >= 3 Yds to go
        If currDown = 4 And FGCommonEra% = 1 And _
            ydLine >= inFGRange And _
            RoundHalfUp%(ydsToFirst) >= 3 Then
            'Field Goal
            playCall = 20
        End If

        '4th Down, Outside FG range
        If currDown = 4 And ydLine < inFGRange Then
            'Punt
            playCall = 19
        End If

        '4th Down, In FG range, leading late
        'A FG adds points, and the other team gets a kickoff instead of at the spot.
        If currDown = 4 And FGCommonEra% = 1 And ydLine >= inFGRange And _
            quarter = 4 And scoreDiffOff > 0 Then
            'Field Goal
            playCall = 20
            GoTo 8800
        End If

        '4th down, 4th Qtr, in the lead, 40+ yds from end zone
        If currDown = 4 And quarter = 4 And scoreDiffOff > 0 And (100 - ydLine) >= 40 Then

            ydsToGo = RoundHalfUp%(ydsToFirst)

            goForIt = 0

            'If a short conversion is available, go for it
            'to earn a fresh set of downs, run the clock
            'and force the defense to burn timeouts
            If (ydsToGo <= 1 And ydLine >= 50) Or _
               (ydsToGo <= 2 And ydLine >= 55) Or _
               (ydsToGo <= 3 And ydLine >= 60) Then
                goForIt = 1
            End If

            If goForIt = 1 Then
                'Short-yardage mix
                Call Offense_ShortYardage
            Else
                'Punt
                playCall = 19
            End If

        End If

        'End with leading team's choice
        GoTo 8800

    Else

        ' *** REGULAR STRATEGY ***
        '---------------------------
        'Safety Prevention (Inside Own 3)
        If currDown <= 3 And ydLine <= 3 Then
            Call Offense_PreventSafety
            GoTo 8880
        End If 'Done checking if in danger of safety

        '-------------------------
        ' DOWN AND DISTANCE LOGIC
        '-------------------------
        If ruleOptType = 0 Then
            'Balanced College teams run about 65%
            rushPctThreshold = 65
        Else
            'Balanced Pro teams run about 55%
            rushPctThreshold = 55
        End If

        '----------------
        '### 4TH DOWN ###
        '----------------
        If currDown = 4 Then

            'Determine if we should go for it

            ' *** Long Yardage ***
            '---------------------
            '4th Qtr+, Opponent's field, Down by more than FG + TD
            'Prioritize pass to get 1 of 2 TDs needed
            If quarter >= 4 And ydLine >= 50 And scoreDiffDef > maxPts + 3 Then
                'Most teams pass on 4th to score
                If teamRushPct < rushPctThreshold Then
                    GoTo 8833
                End If
            End If

            '3rd Qtr+, Inside Opponent's 45, Down by 2 TDs
            If quarter >= 3 And ydLine >= 55 And scoreDiffDef > (2 * maxPts) Then
                'Average teams run with only 4 yds to go
                If teamRushPct >= rushPctThreshold And ydsToFirst <= 4 Then
                    GoTo 8827
                Else
                    GoTo 8833
                End If
            End If

            '4th Qtr+, Inside Red Zone, FG won't tie
            If currDown = 4 And quarter >= 4 And ydLine >= 80 + goalPostAdj And scoreDiffDef > 3 Then
                'Average teams run with only 3 yds to go
                If teamRushPct >= rushPctThreshold And ydsToFirst <= 3 Then
                    GoTo 8827
                Else
                    GoTo 8833
                End If
            End If

            ' Trailing by 4 - 2 TD's: Default to FG while there's time to score
            If FGCommonEra% = 1 Then

                If quarter >= 3 And quarter <= 4 And ydLine >= inFGRange And _
                    scoreDiffOff <= -4 And scoreDiffOff >= -(2 * maxPts + 3) Then

                    'Bigger deficit = more time needed after the FG
                    'FG makes it a 1 score game
                    If scoreDiffOff >= -(maxPts + 3) Then
                        fgMinClock! = 240
                        fgShortKickPct = 60
                    Else
                        fgMinClock! = 480
                        fgShortKickPct = 40
                    End If

                    If quarter = 3 Or gameClock! > fgMinClock! Then

                        If RoundHalfUp%(ydsToFirst) >= 3 Then
                            'Normal 4th down distance: kick
                            playCall = 20
                            GoTo 8800
                        Else
                            'Short yardage in the short-FG zone:
                            'some coaches kick, some go for it.
                            If ydLine > 80 + goalPostAdj And d100% <= fgShortKickPct Then
                                playCall = 20
                                GoTo 8800
                            End If
                        End If

                    End If

                End If

            End If

            ' *** Short Yardage ***
            '----------------------
            '(Everyone runs)

            '1 Yd To Go, In FG range, 3 Pt. Lead
            If ydsToFirst <= 1 And ydLine >= inFGRange And scoreDiffOff <= 3 And scoreDiffOff > 0 Then
                'Go for it!
                GoTo 8827
            End If

            '<= 2 Yds to Go, Long FG range, Down by more than 2 scores
            If quarter >= 4 And ydLine >= inFGRange And ydLine < inNormFGRange And ydsToFirst <= 2 And scoreDiffDef > 2 * maxPts Then
                GoTo 8827
            End If

            '< 3 Yds to Go, Inside Opponent's 40
            If currDown = 4 And (ydsToFirst < 3 And ydLine >= 60) Or (ydsToFirst < 2 And ydLine >= 50) Then
                GoTo 8827
            End If

            ' *** Field Goal Decisions ***
            '------------------------------
            If FGCommonEra% = 1 Then

                '4th Qtr | OT
                '---------------
                'In FG range, 3 Pt. Margin,
                If quarter >= 4 And ydLine >= inFGRange And scoreDiffOff <= 3 And scoreDiffOff >= -3 Then
                    'Field Goal
                    playCall = 20
                    GoTo 8800
                End If

                'In FG range, OFF in the Lead
                If quarter >= 4 And ydLine >= inFGRange And scoreDiffDef <= 3 Then
                    'Field Goal
                    playCall = 20
                    GoTo 8800
                End If

                '<5 Minutes, Long FG range, Down by more than 1 score, but a FG makes it 1 score
                If quarter >= 4 And gameClock! < 300 And ydLine >= inFGRange And ydLine < inNormFGRange And _
                    scoreDiffDef > maxPts And scoreDiffDef <= maxPts + 3 Then
                    'Field Goal
                    playCall = 20
                    GoTo 8800
                End If

                'Any Qtr
                '---------------
                '>= 3 Yds To Go
                If currDown = 4 And ydsToFirst >= 3 Then
                    'Normal FG range: always kick (49 yds or less, modern)
                    'Long FG range: 40% (50-59 yds, modern)
                    'If (ydLine >= inNormFGRange) Or (ydLine > inFGRange And ydLine < inNormFGRange And d100% <= 40) Then
                    If (ydLine >= inNormFGRange) Or (ydLine >= 58 + goalPostAdj And ydLine < inNormFGRange And d100% <= 40) Then
                        'Field Goal
                        '-- Most field goals are done here
                        playCall = 20
                        GoTo 8800
                    End If
                End If

            End If

            ' *** Default to Punt ***
            '------------------------
            'Punt if the FG would be longer than fgLimit - 3 yds
            '(ydLine is towards the goal, so fgAttLine + 3 is a shorter kick)
            If currDown = 4 And ydLine < fgAttLine + 3 Then
                'Punt
                playCall = 19
                GoTo 8800
            End If

            ' *** Go-for-it Conditions ***
            '-----------------------------
            '4th Down
            If currDown = 4 Then
                If ydsToFirst < 2 Then
                    GoTo 8827
                End If
                If ydsToFirst >= 4 Then
                    GoTo 8833
                End If
            End If

        Else
            '----------------------
            '### 1ST - 3RD DOWN ###
            '----------------------
            'Extreme run-heavy team (74%+)
            d1Thresh = 74
            d2Thresh = 80

            If (currDown = 1 And teamRushPct >= d1Thresh) Or (currDown <= 2 And teamRushPct >= d2Thresh) Then
                GoTo 8827
            End If

            ' *** Short Yardage ***
            '----------------------
            '(Everyone runs)

            ' 2nd/3rd Down, Very Short Yardage
            d2Thresh = 3

            If (currDown = 2 And RoundHalfUp%(ydsToFirst) < d2Thresh) Or (currDown = 3 And RoundHalfUp%(ydsToFirst) < 2) Then
                GoTo 8827
            End If

            'Consolidated check for heavier rush teams
            If teamRushPct >= rushPctThreshold Then

                If ruleOptType = 0 Then
                    ' COLLEGE: Tighter windows (more plays fall through)
                    If (currDown = 2 And ydsToFirst >= 3 And ydsToFirst <= 8) Or _
                       (currDown = 3 And ydsToFirst >= 2 And ydsToFirst <= 3) Then
                        GoTo 8827
                    End If
                    ' 2nd-and-9+: Falls through
                    ' 3rd-and-4+: Falls through
                Else
                    ' NFL: Wider windows (current behavior)
                    If (currDown = 2 And ydsToFirst >= 3 And ydsToFirst <= 12) Or _
                       (currDown = 3 And ydsToFirst >= 2 And ydsToFirst <= 5) Then
                        GoTo 8827
                    End If
                    ' 2nd-and-13+: Falls through
                    ' 3rd-and-6+: Falls through
                End If

            End If

            ' *** Long Yardage ***
            '----------------------
            '1st Down, >= 11 Yds
            If (currDown = 1 And ydsToFirst > 10) And teamRushPct <= rushPctThreshold Then
                'Balanced / passing team will mostly pass
                GoTo 8833
            End If

            'Very run-heavy teams (60+) caught by earlier check
            d2Thresh = 10

            If currDown = 2 And ydsToFirst >= d2Thresh Then
                If teamRushPct > 60 And ydsToFirst <= 12 Then
                    'Run on 2nd 10-12 Yds
                    GoTo 8827
                ElseIf teamRushPct < passForceBelow Then
                    'Pass-oriented teams forced to pass
                    GoTo 8833
                End If
                '50-60% teams fall through
            End If

            '3rd Down, Medium/Long (4+)
            If currDown = 3 And ydsToFirst >= 4 Then
                'Run-heavy teams (55+) run 3rd-and-short-medium
                If teamRushPct >= rushPctThreshold And ydsToFirst <= 5 Then
                    GoTo 8827
                ElseIf teamRushPct < passForceBelow Then
                    'Pass-oriented teams forced to pass
                    GoTo 8833
                End If
                ' 50-55% teams on 3rd-and-4/5 fall through
                ' Everyone on 3rd-and-6+ falls through
            End If

        End If

        ' *** Decided Based on Rush % ***
        '--------------------------------
        '2nd-and-3 to 9
        '3rd-and-2 to 3
        'All remaining situations

        'Adjust rush % based on the recent success of
        'plays called against the opponent
        sequencingMod = GetPlaySequencingModifier%
        adjustedRushPct = teamRushPct + sequencingMod

        'Ensure adjustment stays within reasonable bounds
        If adjustedRushPct < 15 Then
            adjustedRushPct = 15
        End If
        If adjustedRushPct > 90 Then
            adjustedRushPct = 90
        End If

        'Determine rush / pass decision
        baseAdj! = adjustedRushPct + rushAdjAI
        lateGameBoost! = leagRat_GAME(P1, 7) / 2

        Call Rolld100(RN0)

        If (RN0 > baseAdj!) Or _
           (RN0 >= baseAdj! - lateGameBoost! And (quarter = 4 And gameClock! <= 480 And scoreDiffDef > maxPts)) Then
            GoTo 8833
        Else
            GoTo 8827
        End If

    End If


    '=============================
    '   PLAY SELECTION BRANCHES
    '=============================
    8827 '
    If gameStatsTeam(P1, 1) + gameStatsTeam(P1, 3) <> 0 Then
        If gameStatsTeam(P1, 1) / (gameStatsTeam(P1, 1) + gameStatsTeam(P1, 3)) > (teamRushPct + rushAdjAI) / 100 And (teamRushPct + rushAdjAI) < (passForceBelow + rushAdjAI) Then
            'Team has rushed more than normal - PASS!
            GoTo 8833
        End If
    End If

    Call Offense_ShortYardage

    GoTo 8800

    8833 '
    Call Offense_LongYardage

    ' Only adjust if we should use quick passing
    If ShouldUseQuickPassing% = 1 Then
        Call AdjustPassPlayForSequencing
    End If

    GoTo 8800


    '-------------------------------------
    ' *** DECISION MADE - FINAL CHECKS ***
    '-------------------------------------
    8880 '
    '2nd Qtr, 4th Down
    If quarter = 2 And currDown = 4 Then

        'Outside FG range
        If ydLine < inFGRange Then
            'Punt
            playCall = 19
        Else
            'In FG range
            If FGCommonEra% = 1 Then
                'Field Goal
                playCall = 20
            End If
        End If

        GoTo 8800

    End If

    'Any Qtr
    '---------------
    '< 22 secs to go, No TOs (Off) | < 12 secs to go, TOs Remaining (Off)
    If (gameClock! <= 22 And timeouts(P1) = 0) Or _ 
        (gameClock! <= 12 And timeouts(P1) > 0) Then
        'Pass
        playCall = 12
        GoTo 8800
    End If

    If ydLine > 10 Then
        Call AdjustForSituation
    End If

    GoTo 8800


    '---------------------------------------
    ' 2-Min Warning Special Teams Decisions
    '---------------------------------------
    8885 '
    'Outside FG range, 4th Down, 2nd Qtr --OR-- 4th Qtr + Ahead or Tied
    If ydLine < inFGRange And currDown = 4 And (quarter = 2 Or (quarter >= 4 And score(P1, 0) >= score(D, 0))) Then
        'Punt
        playCall = 19
        GoTo 8800
    End If

    '2nd Qtr, 4th Down, In FG range
    If quarter = 2 And currDown = 4 And _
        ydLine >= inFGRange And FGCommonEra% = 1 Then
        'Field Goal
        playCall = 20
        GoTo 8800
    End If

    'Any Qtr
    '---------------
    'Outside FG range
    '   < 37 secs to go + No TOs (Off)
    '   < 22 secs to go + TOs Remaining (Off)
    'If ydLine < inFGRange And _
    '    (gameClock! <= 37 And timeouts(P1) = 0) Or _
    '    (gameClock! <= 22 And timeouts(P1)) > 0 Then
    If ydLine < inFGRange And ((gameClock! <= 37 And timeouts(P1) = 0) Or (gameClock! <= 22 And timeouts(P1) > 0)) Then
        'Pass
        playCall = 12
        GoTo 8800
    End If

    'In FG range, < 22 secs to go, No TOs (Off)
    If ydLine >= inFGRange And gameClock! <= 22 And timeouts(P1) = 0 Then
        'Field Goal
        playCall = 20
        GoTo 8800
    End If

    'In FG range, < 12 secs to go, TOs Remaining (Off)
    If ydLine >= inFGRange And gameClock! <= 12 And timeouts(P1) > 0 Then
        'Field Goal
        playCall = 20
        GoTo 8800
    End If

    '4th Down, In FG range
    If currDown = 4 And ydLine >= inFGRange And FGCommonEra% = 1 Then
        'Field Goal
        playCall = 20
        GoTo 8800
    End If

    'If we haven't set a play by now, use two-minute drill logic
    If currDown < 4 Then
        Call AdjustForSituation ' Your two-minute play selection routine
        GoTo 8800
    End If


    '=============================
    '      FINAL ADJUSTMENTS
    '=============================
    8800 '

    If ydLine >= 80 Then
        Call AdjustForRedZone
    End If

    If coverage = 6 Then
        Call AdjustForPreventDefense
    End If

    If climate(1) <> 0 And climate(4) <> 0 Then
        Call AdjustForWeather
    End If

    Call AdjustForEra(teamYears(P1))

    '--> Make a routine here
    ' these are special teams adjustments ?!?!

    'Sudden Death OT, <= 49 yard FG attempt
    If isOT = 1 And overtimeOpt = 2 And (ydLine >= 68) And currDown <= 3 Then
        'Do run plays to setup the FG
        playCall = 1
    End If

    'College | Sudden Death Modified
    '4th Down = Prioritize Score over Punts / FG
    If isOT = 1 And overtimeOpt >= 3 And currDown = 4 Then

        'Punt, College OT - just go for it!
        If playCall = 19 And overtimeOpt >= 3 And overtimeOpt <= 5 Then
            playCall = 12
        End If

        'Punt chosen but score tied
        If playCall = 19 And score(D, 0) = score(P1, 0) Then
            playCall = 12
        End If

        'Punt chosen, Ahead 3 or less (Off)
        'Opponent could win by a FG on their possession.
        If playCall = 19 And scoreDiffDef <= 3 Then
            'If turnover on downs won't give opponent
            'a 50 yd FG attempt, we should go for it.
            'In Mod SD, just go for it because it will be
            'our last possession.
            If ((overtimeOpt = 1 Or overtimeOpt = 2) And ydLine >= 32) Or (overtimeOpt >= 6) Then
                playCall = 12
            End If
        End If

        'Punt or FG chosen, FG won't tie (Off)
        '(ie, we have to try and get a 1st or score)
        If (playCall = 19 Or playCall = 20) And scoreDiffDef > 3 Then
            playCall = 12
        End If

        'Sudden Death Postseason, <= 39 Yd FG
        'Prefer going for the score
        If overtimeOpt = 8 And (ydLine >= 78) Then
            playCall = 12
        End If

    End If

    'FG Over 40 yards, heavy winds, kicker accuracy < 80%
    kickerAvgPct = (kickerFGPct(P1, activeKicker(P1)) * 5) + 25
    If playCall = 20 And ydLine > 78 And climate(1) <= -4 And kickerAvgPct < 80 Then
        playCall = 12
    End If

End Sub


'----------------------------------------
'    Offense_PreventSafety Subroutine
'----------------------------------------
'This subroutine determines the best plays
'to call on Offense to get some breathing
'room when in danger of a safety
Sub Offense_PreventSafety

    Dim teamRushPct

    teamRushPct = leagRat_GAME(P1, 7)

    'If team has run the ball more than average...
    ranTooMuch = 0
    If gameStatsTeam(P1, 1) + gameStatsTeam(P1, 3) <> 0 Then
        If gameStatsTeam(P1, 1) / (gameStatsTeam(P1, 1) + gameStatsTeam(P1, 3)) > ((teamRushPct + rushAdjAI) / 100) And (teamRushPct + rushAdjAI) < (50 + rushAdjAI) Then
            ranTooMuch = 1
        End If
    End If

    If ranTooMuch = 1 Then

        'Check for pass
        Call Rolld100(RN1)

        Select Case RN1

            '3-Step Drop
            Case 1 To 25:
                playCall = 9

                'Short Pass
            Case 26 To 60:
                playCall = 10

                'Screen
            Case 61 To 100:
                playCall = 13

        End Select

    Else

        Call Rolld100(RN1)

        Select Case RN1

            Case 1 To 20
                'QBSneak
                playCall = 8

            Case 21 To 60
                'Blast
                playCall = 1

            Case 61 To 100
                'Dive
                playCall = 2

        End Select

    End If

End Sub


'----------------------------------------
'     Offense_ShortYardage Subroutine
'----------------------------------------
'This subroutine determines the best plays
'to call on Offense for average situations.
'The decisions are a blend of running and
'passing to keep teams guessing.
Sub Offense_ShortYardage

    Dim sneakCalled
    Dim teamRushPct

    teamRushPct = leagRat_GAME(P1, 7)

    If ydsToFirst <= 1.32 And currDown >= 3 Then

        'QB sneak on 3rd / 4th down
        If d100% <= GetSneakChance% Then
            playCall = 8
            sneakCalled = 1
        End If

    End If

    'Normal play selection
    If sneakCalled = 0 Then

        Call Rolld100(RN1)

        'After a run of 5+ yards, the defense is biting on the run:
        'favor play-action passes.
        'Run-heavy college teams skip this: their passes come from
        'ComputerOffense, so extra play-action would cut them short
        'Pro teams keep it; rushAdjAI was fitted with it in place
        If lastPlayType = 0 And lastPlayYards! >= 5 And teamRushPct >= 45 And (ruleOptType <> 0 Or teamRushPct < 70) Then

            'Last play was successful run - favor play-action
            Select Case RN1

                'Long PA Pass
                Case 1 To 10:
                    playCall = 15

                    'Medium PA Pass
                Case 11 To 25:
                    playCall = 14

                    'Option
                Case 26 To 35:
                    playCall = 5

                    'Sweep
                Case 36 To 45:
                    playCall = 4

                    'Trap
                Case 46 To 55:
                    playCall = 7

                    'Off Tackle
                Case 56 To 70:
                    playCall = 3

                    'Dive
                Case 71 To 85:
                    playCall = 2

                    'Blast
                Case 86 To 100:
                    playCall = 1

            End Select

        Else

            ' Normal play selection
            Select Case RN1

                'Long PA Pass
                Case 1 To 2:
                    If teamRushPct >= 45 Then
                        playCall = 15
                    Else
                        playCall = 12
                    End If

                    'Medium PA Pass
                Case 3 To 5:
                    If teamRushPct >= 45 Then
                        playCall = 14
                    Else
                        playCall = 11
                    End If

                    'Option
                Case 6 To 10:
                    playCall = 5

                    'Sweep
                Case 11 To 20:
                    playCall = 4

                    'Trap
                Case 21 To 30:
                    playCall = 7

                    'Off Tackle
                Case 31 To 50:
                    playCall = 3

                    'Dive
                Case 51 To 70:
                    playCall = 2

                    'Blast
                Case 71 To 100:
                    playCall = 1

            End Select

        End If

    End If

End Sub


'----------------------------------------
'     Offense_LongYardage Subroutine
'----------------------------------------
'This subroutine determines the best plays
'to call on Offense for more desparate
'scenarios. The decisions are mostly pass
'plays, with only a draw play to try and
'reset the defense at times.
Sub Offense_LongYardage

    Call Rolld100(RN1)

    Select Case RN1

        ' Draw
        Case 1 To 5:
            playCall = 6

            ' Rollout
        Case 6 To 30:
            playCall = 17

            ' 3-Step Drop
        Case 31 To 36:
            playCall = 9

            ' Screen
        Case 37 To 44:
            playCall = 13

            ' Long Pass
        Case 45 To 63:
            playCall = 12

            ' Medium Pass
        Case 64 To 89:
            playCall = 11

            ' Short Pass
        Case 90 To 100:
            playCall = 10

    End Select

    '3rd / 4th Down, >= 5 Yds To Go
    If currDown >= 3 And ydsToFirst >= 5 Then

        '-- If Draw was selected, change to Long Pass
        If playCall = 6 Then playCall = 12

        '-- If Short Pass was selected, change to Medium Pass
        If playCall = 10 Then playCall = 11

        '-- If 3-Step Drop or screen was selected, change to Rollout
        If (playCall = 13 Or playCall = 9) Then playCall = 17

    End If

    'Inside Opponent's 10 or < 7 Yds To Go
    '-- If Long Pass was selected, change to Medium Pass
    If (playCall = 12 Or playCall = 15) And (ydLine > 90 Or ydsToFirst < 7) Then
        playCall = 11
    End If

End Sub


'----------------------------------------
'      AdjustForSituation Subroutine
'----------------------------------------
'This focuses on offensive play calling
Sub AdjustForSituation ()

    Dim scoreDiffDef

    Call Rolld100(randPlay)

    ' Adjust strategy based on timeouts remaining
    Select Case timeouts(P1)

        Case 0
            ' NO TIMEOUTS - Heavily favor sideline passes (stops clock)
            Select Case randPlay

                ' Sideline Pass - 55% (most important!)
                Case 1 To 55:
                    playCall = 16

                    ' Long Pass - 15% (incompletion stops clock)
                Case 56 To 70:
                    playCall = 12

                    ' Screen - 10% (safe, quick play)
                Case 71 To 80:
                    playCall = 13

                    ' Medium Pass - 10%
                Case 81 To 90:
                    playCall = 11

                    ' Draw - 10% (defense expects pass, safe yards)
                Case 91 To 100:
                    playCall = 6
            End Select

        Case 1
            ' 1 TIMEOUT - Balanced approach
            Select Case randPlay

                ' Sideline Pass - 45%
                Case 1 To 45:
                    playCall = 16

                    ' Medium Pass - 20%
                Case 46 To 65:
                    playCall = 11

                    ' Long Pass - 15%
                Case 66 To 80:
                    playCall = 12

                    ' Screen - 12%
                Case 81 To 92:
                    playCall = 13

                    ' Draw - 8%
                Case 93 To 100:
                    playCall = 6

            End Select

        Case Is >= 2
            ' 2+ TIMEOUTS - Can use middle of field more
            Select Case randPlay

                ' Sideline Pass - 35%
                Case 1 To 35:
                    playCall = 16

                    ' Medium Pass - 25% (middle okay with TOs)
                Case 36 To 60:
                    playCall = 11

                    ' Screen - 15% (great opening play for 2-min drill)
                Case 61 To 75:
                    playCall = 13

                    ' Long Pass - 15%
                Case 76 To 90:
                    playCall = 12

                    ' Draw - 10% (keep defense honest)
                Case 91 To 100:
                    playCall = 6

            End Select

    End Select

    ' Situational Adjustments
    ' -----------------------
    'Inside Opponent's 10 = Medium Pass
    If ydLine >= 90 Then
        playCall = 11
    End If

    ' Deep in own territory (< 30 yd line) - favor safer plays
    If ydLine < 30 Then
        ' Change long passes to medium
        If playCall = 12 Then playCall = 11
        ' Change draws to screens (safer)
        If playCall = 6 Then playCall = 13
    End If
    
    ' Inside Red Zone, down by FG - run to set up scoring play
    If ydLine > 80 And Abs(scoreDiffDef) <= 3 Then
        ' 25% chance of running play (Blast/Dive/Off Tackle/Sweep)
        If d100% <= 25 Then
            playCall = Int(Rnd(1) * 4) + 1
        End If
    End If

    ' Very low clock situations (<15 seconds, no timeouts)
    ' Force sideline or incompletion-friendly plays
    If gameClock! < 15 And timeouts(P1) = 0 Then
        If playCall <> 16 And playCall <> 12 Then
            ' Switch to sideline pass
            playCall = 16
        End If
    End If

End Sub


'----------------------------------------
'       AdjustForRedZone Subroutine
'----------------------------------------
'This subroutine adjusts play calls when
'in the red zone to reflect real team
'tendencies.
Sub AdjustForRedZone ()

    Dim zoneDepth As Integer
    Dim adjustRoll As Integer

    ' Calculate how deep in red zone (0-19 yards from goal)
    zoneDepth = ydLine - 80

    ' Red Zone adjustments based on play type
    Select Case playCall

        'Power runs work BETTER in red zone - increase chance slightly
        Case 1, 2, 3, 7
            ' If close to goal (inside 5) and in obvious run situation
            ' Keep the run, but maybe change type for variety
            'If ydLine >= 95 And currDown >= 3 And ydsToFirst <= 3 Then
            ' 30% chance to change to QB Sneak
            'If d100% <= 30 And ydsToFirst <= 1.32 Then
            'QB Sneak
            'playCall = 8
            'End If
            'End If

            'Outside runs: Less room to work on perimeter
        Case 4, 5
            ' Inside the 10: 50% chance to change to power run
            If ydLine >= 90 And d100% <= 50 Then

                adjustRoll = d100%

                Select Case adjustRoll

                    Case 1 To 40
                        'Off Tackle
                        playCall = 3

                    Case 41 To 70
                        'Blast
                        playCall = 1

                    Case 71 To 100
                        'Dive
                        playCall = 2
                End Select

            End If

        Case 11, 14
            'Inside the 5: Change to short pass or rollout
            If ydLine >= 95 Then
                If d100% <= 50 Then
                    'Short Pass
                    playCall = 10
                Else
                    'Rollout
                    playCall = 17
                End If
            End If

            'Deep shots don't work in compressed field
        Case 12, 15
            'Inside the 10: Always change to medium
            If ydLine >= 90 Then
                'Medium Pass
                playCall = 11

            Else
                ' 10-20 yard line: 70% chance to change to medium
                If zoneDepth < 10 And d100% <= 70 Then
                    'Medium Pass
                    playCall = 11
                End If
            End If

            'Screens less effective in compressed field
        Case 13
            'Inside the 10: 60% chance to change
            If ydLine >= 90 And d100% <= 60 Then
                If d100% <= 50 Then
                    'Short Pass
                    playCall = 10
                Else
                    'Draw
                    playCall = 6
                End If
            End If

            'Sideline routes harder near goal line (less room)
        Case 16
            'Inside the 5: 40% chance to change to rollout or short pass
            If ydLine >= 95 And d100% <= 40 Then
                If d100% <= 50 Then
                    'Rollout
                    playCall = 17
                Else
                    'Short Pass
                    playCall = 10
                End If
            End If

    End Select

    'Additional situational red zone adjustments

    ' Goal-to-go situations: favor power football
    If ydsToFirst >= zoneDepth And playCall >= 9 And playCall <= 17 Then

        ' On goal-to-go, 25% chance to change pass to run
        If d100% <= 25 Then

            Call Rolld100(adjustRoll)

            Select Case adjustRoll

                Case 1 To 30
                    'QB Sneak only from about a yard out.
                    '12-15% sneaks at 1 yard to go, 1% or less at 2+.
                    If ydsToFirst <= 1.32 Then
                        playCall = 8
                    Else
                        'Blast
                        playCall = 1
                    End If

                Case 31 To 55
                    'Blast
                    playCall = 1

                Case 56 To 80
                    'Dive
                    playCall = 2

                Case 81 To 100
                    'Off Tackle
                    playCall = 3

            End Select

        End If

    End If

    ' 1st/2nd down and goal from about a yard out. Sneaks are on
    ' ~ 12.5% of these plays. The pass-to-run path above adds about
    ' 2%, so this adds 25/100 of the era scale (10% modern, 6% in 2019).
    ' 3rd/4th down is covered by the base short-yardage block.
    If currDown <= 2 And ydsToFirst >= zoneDepth And ydsToFirst <= 1.32 Then
        If d100% <= (GetSneakEraPct%(teamYears(P1)) * 25) / 100 Then
            'QB Sneak
            playCall = 8
        End If
    End If
    
    
End Sub


'----------------------------------------
'   AdjustForPreventDefense Subroutine
'----------------------------------------
'This subroutine adjusts offensive play calls
'when facing prevent defense (soft coverage).
Sub AdjustForPreventDefense ()

    Dim adjustRoll As Integer
    
    ' Prevent defense strategy:
    ' - Safeties playing deep (long passes won't work)
    ' - Linebackers dropping back (draws are effective)
    ' - Cornerbacks playing soft (intermediate routes open)
    ' - Goal: Take what defense gives, methodical drives
    
    Select Case playCall
        
        ' ====================================
        ' LONG PASSES - Convert to Medium
        ' ====================================
        'Long Pass
        Case 12
            '80% of time, change to medium pass
            '20% of time, keep (sometimes you catch prevent sleeping)
            If d100% <= 80 Then
                'Medium Pass
                playCall = 11
            End If
        
            'Long PA Pass
        Case 15
            'Play-action less effective vs prevent (no one biting)
            'Change to medium pass or rollout
            If d100% <= 60 Then
                'Medium Pass
                playCall = 11
            Else
                'Rollout
                playCall = 17
            End If
        
            ' ====================================
            ' SCREENS - Less Effective
            ' ====================================
            'Screen
        Case 13
            'Prevent defense plays soft, screens need hard rush
            '50% convert to draw or short pass
            If d100% <= 50 Then

                If d100% <= 60 Then
                    'Draw (better vs prevent)
                    playCall = 6
                Else
                    'Short Pass
                    playCall = 10
                End If

            End If

            ' ====================================
            ' OUTSIDE RUNS - Convert Some to Draws
            ' ====================================
            'Sweep
        Case 4
            'Outside runs okay, but draws better vs soft defense
            '30% convert to draw
            If d100% <= 30 Then
                'Draw
                playCall = 6
            End If
        
            'Option
        Case 5
            'Option less effective when LBs dropping back
            '40% convert to draw or dive
            If d100% <= 40 Then

                If d100% <= 60 Then
                    'Draw
                    playCall = 6
                Else
                    'Dive
                    playCall = 2
                End If

            End If
        
            ' ====================================
            ' POWER RUNS - Keep As-Is
            ' ====================================
        Case 1, 2, 3, 7, 8
            'Blast, Dive, Off Tackle, Trap, QB Sneak
            'These work fine vs prevent - no adjustment
        
            ' ====================================
            ' MEDIUM PASSES - Ideal vs Prevent
            ' ====================================
        Case 11, 14
            'Medium Pass, Medium PA Pass
            'Perfect for prevent - keep as-is
            'These are your bread and butter
        
            ' ====================================
            ' SHORT PASSES - Good vs Prevent
            ' ====================================
        Case 9, 10
            '3-Step Drop, Short Pass
            'Work well vs prevent - keep as-is
        
            ' ====================================
            ' ROLLOUT - Effective vs Prevent
            ' ====================================
        Case 17 ' Rollout
            'QB can read soft coverage, find holes
            'Keep as-is, very effective
        
            ' ====================================
            ' SIDELINE PASS - Situational
            ' ====================================
        Case 16 ' Sideline Pass
            'In two-minute drill, keep as-is (clock management)
            'Otherwise, 30% chance to convert to medium pass
            If gameClock! > 120 Or quarter < 2 Then

                If d100% <= 30 Then
                    'Medium Pass
                    playCall = 11
                End If

            End If
        
            ' ====================================
            ' DRAW - Perfect vs Prevent
            ' ====================================
        Case 6 ' Draw
            'Draw is ideal vs prevent - always keep
        
            ' ====================================
            ' SPECIAL TEAMS - No Adjustment
            ' ====================================
        Case 19, 20
            'Punt, Field Goal - no change

    End Select

    ' Additional strategic consideration:
    ' If in red zone vs prevent, favor runs more
    ' (Defense giving up yards but protecting end zone)
    If ydLine >= 80 Then
        'In red zone, convert some passes to runs
        Select Case playCall

            Case 10, 11 ' Short/Medium Pass
                '25% chance to run instead
                If d100% <= 25 Then

                    adjustRoll = d100%

                    Select Case adjustRoll

                        'Blast
                        Case 1 To 40: playCall = 1

                            'Dive
                        Case 41 To 70: playCall = 2

                            'Off Tackle
                        Case 71 To 90: playCall = 3

                            'Draw
                        Case 91 To 100: playCall = 6

                    End Select

                End If

        End Select

    End If

End Sub


'----------------------------------------
'       AdjustForWeather Subroutine
'----------------------------------------
'This subroutine adjusts play calls based on
'weather conditions.
Sub AdjustForWeather ()

    Dim hasLightWind, hasStrongWind
    Dim weatherSeverity

    ' Determine weather conditions
    If climate(1) <= -4 Then hasStrongWind = 1
    If climate(1) < 0 And climate(1) >= -3 Then hasLightWind = 1
    If climate(4) = -1 Then hasModPrecip = 1
    If climate(4) = -2 Then hasHeavyPrecip = 1

    ' Calculate weather severity (0-3 scale)
    ' This determines strength of adjustments
    weatherSeverity = 0
    If hasLightWind = 1 Then
        weatherSeverity = weatherSeverity + 1
    End If
    If hasStrongWind = 1 Then
        weatherSeverity = weatherSeverity + 2
    End If
    If hasModPrecip = 1 Then
        weatherSeverity = weatherSeverity + 1
    End If
    If hasHeavyPrecip = 1 Then
        weatherSeverity = weatherSeverity + 2
    End If

    ' Cap worst conditions at 3 (strong wind + heavy precip = 4)
    If weatherSeverity > 3 Then weatherSeverity = 3

    ' ========================================
    ' LONG PASSES - Most Affected by Wind
    ' ========================================
    ' Wind makes deep balls unpredictable

    Select Case playCall

        'Long Pass
        Case 12

            Select Case weatherSeverity

                Case 1
                    changeChance = 30

                Case 2
                    changeChance = 55

                Case 3
                    changeChance = 80

            End Select

            If d100% <= changeChance Then playCall = 11

            'Long PA Pass
        Case 15

            Select Case weatherSeverity

                Case 1
                    changeChance = 35

                Case 2
                    changeChance = 60

                Case 3
                    changeChance = 85

            End Select

            If d100% <= changeChance Then playCall = 14
            
    End Select
    
    ' ========================================
    ' MEDIUM PASSES - Moderately Affected
    ' ========================================
    'Challenging, but more manageable

    Select Case playCall

        'Medium Pass
        Case 11

            'Primarily affected by heavy conditions
            If weatherSeverity >= 2 Then

                If d100% <= (weatherSeverity * 12) Then

                    Call Rolld100(adjustRoll)

                    If adjustRoll <= 60 Then
                        playCall = 10 ' Short Pass
                    Else
                        playCall = 2 ' Dive
                    End If

                End If

            End If
        
            'Medium PA Pass
        Case 14

            If weatherSeverity >= 2 Then

                If d100% <= (weatherSeverity * 15) Then

                    Call Rolld100(adjustRoll)

                    If adjustRoll <= 50 Then
                        'Short Pass
                        playCall = 10
                    Else
                        'Blast
                        playCall = 1
                    End If

                End If

            End If

    End Select

    ' ========================================
    ' SCREENS - Affected by Precipitation
    ' ========================================
    ' Timing/catching issues in rain/snow

    'Screen
    If playCall = 13 Then

        'More affected by precipitation than wind
        If hasModPrecip = 1 Or hasHeavyPrecip = 1 Then

            If hasHeavyPrecip = 1 Then
                changeChance = 50
            Else
                changeChance = 30
            End If

            If d100% <= changeChance Then

                Call Rolld100(adjustRoll)

                If adjustRoll <= 50 Then
                    'Draw
                    playCall = 6
                Else
                    'Short Pass
                    playCall = 10
                End If

            End If

        End If

    End If

    ' ========================================
    ' SIDELINE PASSES - Very Affected by Wind
    ' ========================================
    ' Wind affects throws to boundary

    'Sideline Pass
    If playCall = 16 Then

        'Primarily a wind issue
        If hasStrongWind = 1 Then

            If d100% <= 45 Then

                Call Rolld100(adjustRoll)

                If adjustRoll <= 60 Then
                    'Short Pass
                    playCall = 10
                Else
                    'Rollout
                    playCall = 17
                End If

            End If

        ElseIf hasLightWind = 1 Then

            If d100% <= 25 Then
                'Short Pass
                playCall = 10
            End If

        End If

    End If
    
    ' ========================================
    ' SHORT PASSES - Slight Risk
    ' ========================================
    ' Quick passes still work but some risk

    Select Case playCall

        '3-Step Drop, Short Pass
        Case 9, 10

            'Only affected by severe conditions
            If weatherSeverity >= 3 Then

                If d100% <= 20 Then

                    Call Rolld100(adjustRoll)

                    Select Case adjustRoll

                        Case 1 To 35:
                            'Dive
                            playCall = 2

                        Case 36 To 70:
                            'Blast
                            playCall = 1

                        Case 71 To 100:
                            'Off Tackle
                            playCall = 3

                    End Select

                End If

            End If

    End Select

    ' ========================================
    ' ROLLOUT - Still Effective
    ' ========================================
    ' QB can adjust to conditions

    'Rollout
    If playCall = 17 Then
        ' No change - QB mobility helps adjust to weather
    End If

    ' ========================================
    ' OUTSIDE RUNS - Affected by Precipitation
    ' ========================================
    ' Footing issues on perimeter
    
    Select Case playCall

        'Sweep, Option
        Case 4, 5

            'Precipitation makes footing difficult
            If hasModPrecip = 1 Or hasHeavyPrecip = 1 Then

                If hasHeavyPrecip = 1 Then
                    changeChance = 35
                Else
                    changeChance = 20
                End If

                If d100% <= changeChance Then

                    adjustRoll = d100%

                    Select Case adjustRoll

                        'Blast
                        Case 1 To 40: playCall = 1

                            'Dive
                        Case 41 To 70: playCall = 2

                            'Off Tackle
                        Case 71 To 100: playCall = 3

                    End Select

                End If

            End If

    End Select

    ' ========================================
    ' POWER RUNS - Unaffected or Better
    ' ========================================
    ' Inside runs work well in any weather
    Select Case playCall

        'Blast, Dive, Off Tackle, Trap, Draw
        Case 1, 2, 3, 7, 6
            'Keep as-is - these are ideal
            'Defense has same footing issues

    End Select
    
    ' ========================================
    ' QB SNEAK - Unaffected
    ' ========================================
    If playCall = 8 Then
        ' Weather doesn't matter for sneaks
    End If

End Sub


'----------------------------------------
'         AdjustForEra Subroutine
'----------------------------------------
'This subroutine adjusts play calls based on
'the era/year of the team. Different decades had
'vastly different offensive philosophies.
Sub AdjustForEra (teamYear)
    
    ' ========================================
    ' PRE-1960: VERY RUN-HEAVY ERA
    ' ========================================
    ' Limited passing concepts, simple plays
    ' T-Formation, Single Wing dominance
    If teamYear < 1960 Then
        
        ' Complex passing plays didn't exist yet
        Select Case playCall
            
            'Screen, Rollout
            Case 13, 17
                'These plays weren't common, change to simpler passes
                If d100% <= 60 Then
                    'Short Pass
                    playCall = 10
                End If
            
                'Long Pass
            Case 12
                'Deep passing rare, change to medium
                If d100% <= 50 Then
                    'Medium Pass
                    playCall = 11
                End If

                'Medium PA, Long PA
            Case 14, 15
                'Play-action less developed
                If d100% <= 40 Then
                    If playCall = 15 Then
                        'Long PA → Medium Pass
                        playCall = 11
                    Else
                        'Medium PA → Short Pass
                        playCall = 10
                    End If
                End If

        End Select

    End If

    ' ========================================
    ' 1960-1977: TRANSITION ERA
    ' ========================================
    ' Passing game developing, more balanced
    ' AFL influence, vertical passing emerges

    If teamYear >= 1960 And teamYear < 1978 Then

        'Screens still relatively uncommon
        If playCall = 13 Then
            If d100% <= 35 Then
                'Change screen to short pass
                playCall = 10
            End If
        End If

        'Rollouts more common but not as prevalent as modern
        'No adjustment needed - they existed

    End If

    ' ========================================
    ' 1978-1994: WEST COAST OFFENSE ERA
    ' ========================================
    ' Bill Walsh revolution, short passing as extension of run
    ' Timing routes, precision passing

    If teamYear >= 1978 And teamYear < 1995 Then

        ' Short passes and screens become MORE effective
        ' No adjustments needed - this is baseline era

    End If
    
    ' ========================================
    ' 1995-2010: SPREAD OFFENSE EMERGENCE
    ' ========================================
    ' Multiple receiver sets, more complex routes
    ' Shotgun formation becomes common
    
    If teamYear >= 1995 And teamYear < 2011 Then

        ' Screens become more sophisticated
        ' No major adjustments - still within normal range
        
        'Rollouts slightly more common
        'Short Pass
        If playCall = 10 Then
            If d100% <= 8 Then
                'Some short passes become rollouts
                playCall = 17
            End If
        End If
        
    End If

    ' ========================================
    ' 2011-2019: RPO & MOBILE QB ERA
    ' ========================================
    ' Read-option concepts, mobile quarterbacks
    ' Faster pace, more pre-snap motion
    If teamYear >= 2011 And teamYear < 2020 Then
        
        'Option plays become more viable again

        'Sweep
        If playCall = 4 Then
            'Some sweeps become option plays
            If d100% <= 15 And qbMobility(P1) >= 6 Then
                'Option
                playCall = 5
            End If
        End If
        
        'QB sneaks more aggressive with mobile QBs
        '(Already handled by custom sneak logic)
        
        'Rollouts and bootlegs more common
        'Medium Pass
        If playCall = 11 Then
            If d100% <= 10 And qbMobility(P1) >= 5 Then
                'Change to rollout for mobile QB
                playCall = 17
            End If
        End If
        
    End If
    
    ' ========================================
    ' 2020+: MODERN SPREAD & ANALYTICS ERA
    ' ========================================
    ' Heavy analytics influence, aggressive 4th downs
    ' Wide zone runs, quick game passing
    
    If teamYear >= 2020 Then
        
        'More aggressive with mobile QBs
        If qbMobility(P1) >= 7 Then
            
            ' Designed QB runs more common
            'Short Pass
            If playCall = 10 Then
                If d100% <= 12 Then
                    'Some short passes become option/designed run
                    playCall = 5
                End If
            End If

            'Rollouts very common for mobile QBs
            'Medium Pass
            If playCall = 11 Then
                If d100% <= 15 Then
                    'Rollout
                    playCall = 17
                End If
            End If
            
        End If
        
        'Screens more sophisticated and common
        'Draw
        If playCall = 6 Then
            If d100% <= 10 Then
                'Some draws become screens
                playCall = 13
            End If
        End If
        
    End If

    ' ========================================
    ' COLLEGE-SPECIFIC ADJUSTMENTS
    ' ========================================
    ' College offenses historically more diverse

    'NCAA rules
    If ruleOptType = 0 Then

        'Pre-1980: College ran even more than pros
        If teamYear < 1980 Then

            'Power running more dominant
            If (playCall = 13 Or playCall = 17) And d100% <= 40 Then

                adjustRoll = d100%

                Select Case adjustRoll

                    'Blast
                    Case 1 To 50:
                        playCall = 1
                        'Dive
                    Case 51 To 100:
                        playCall = 2

                End Select

            End If
        End If
        
        '1980-2000: Option offense golden age (Nebraska, Oklahoma, etc.)
        If teamYear >= 1980 And teamYear < 2000 Then
            'Outside runs and options more common
            'Off Tackle
            If playCall = 3 And d100% <= 20 Then
                'Change to option
                playCall = 5
            End If
        End If
        
        '2000-2010: Spread offense explosion (Urban Meyer, etc.)
        If teamYear >= 2000 And teamYear < 2011 Then
            'More spread concepts, quick passes
            'Power runs
            If (playCall = 1 Or playCall = 2) And d100% <= 15 Then
                'Change some power runs to quick passes
                playCall = 10
            End If
        End If
        
        '2011+: Modern college spread/RPO dominance
        If teamYear >= 2011 Then
            'Tempo, mobile QBs, read concepts
            'Much more option/read concepts
            If (playCall = 1 Or playCall = 2) And d100% <= 20 And qbMobility(P1) >= 6 Then
                'Power runs become options
                playCall = 5
            End If
        End If

    End If

End Sub


'----------------------------------------
' AdjustPassPlayForSequencing Subroutine
'----------------------------------------
'Adjusts the pass play type, based on
'the sequencing / histort that we have
'tracked. Call this AFTER a pass play
'is selected, to evaluate and modify it.
Sub AdjustPassPlayForSequencing ()

    Dim adjustRoll As Integer

    ' Force quick/safe passes
    Select Case playCall

        'Draw
        Case 6
            'Draw is fine for pressure situations
            'Keep as-is

            'Already quick passes
        Case 9, 10, 13
            'Keep as-is - these are perfect

            'Long Pass, Long PA
        Case 12, 15
            ' Change to quick passes
            adjustRoll = d100%
            Select Case adjustRoll
                '3-Step Drop
                Case 1 To 40: playCall = 9
                    'Screen
                Case 41 To 70: playCall = 13
                    'Short Pass
                Case 71 To 100: playCall = 10
            End Select

            'Medium Pass, Medium PA
        Case 11, 14
            'Change to quick passes
            adjustRoll = d100%
            Select Case adjustRoll
                'Short Pass
                Case 1 To 50: playCall = 10
                    '3-Step Drop
                Case 51 To 80: playCall = 9
                    'Screen
                Case 81 To 100: playCall = 13
            End Select

            'Sideline Pass
        Case 16
            ' Keep sideline if in two-minute drill (clock management)
            If gameClock! > 120 Or quarter < 2 Then
                'Not two-minute, change to quick pass
                'Short Pass
                playCall = 10
            End If

            'Rollout
        Case 17
            'Change to quick pass (50% of time)
            If d100% <= 50 Then
                adjustRoll = d100%
                If adjustRoll <= 60 Then
                    '3-Step Drop
                    playCall = 9
                Else
                    'Short Pass
                    playCall = 10
                End If
            End If

    End Select

End Sub

'----------------------------------------
'      UpdatePlayHistory Subroutine
'----------------------------------------
'Track history of last few plays so that
'we can get a sense of what's working and
'what's not with the offense
'
'Parameters:
'  playCallExecuted - The playCall value that was run
'  yardsGained - Net yards gained/lost on the play
Sub UpdatePlayHistory (playCallExecuted, yardsGained)

    ' Shift history back one play
    last3PlayType = last2PlayType
    last2PlayType = lastPlayType

    ' Determine play type from playCall
    Select Case playCallExecuted
        Case 1 To 8 ' Runs (Blast through QB Sneak)
            lastPlayType = 0

        Case 9 To 17 ' Passes (3-Step through Rollout)
            lastPlayType = 1

        Case 19, 20 ' Special teams (Punt, FG)
            lastPlayType = 2

        Case Else
            ' Unknown play type, keep previous value
            ' Don't shift history
            Exit Sub
    End Select

    ' Store yards gained
    lastPlayYards = yardsGained

End Sub


'----------------------------------------
'         MEASUREMENT Subroutine
'----------------------------------------
'This subroutine handles the play-by-play
'for when a measurement is done to check
'for first down.
Sub MEASUREMENT (decimalYds!)

    'decimalYds!: distance past (+) or short of (-) the line to gain
    Dim goalToGo

    'Line to gain at the goal line: no measurement - a touchdown is
    'the ball breaking the plane, ruled on the spot
    goalToGo = IsTouchdown(ydLine - decimalYds!)

    If goalToGo Then

        pbpString$ = "THE REFS ARE CHECKING THE SPOT OF THE BALL"
        Call PBP

        If decimalYds! < 0 Then
            pbpString$ = "HE'S STOPPED JUST SHORT OF THE GOAL LINE!"
        Else
            pbpString$ = "THEY SIGNAL THE TOUCHDOWN!"
        End If
        Call PBP

    Else

        pbpString$ = "HE'S CLOSE TO A FIRST DOWN"
        Call PBP

        pbpString$ = "THE OFFICIAL CALLS FOR A MEASUREMENT"
        Call PBP
        Call DELAY

        Select Case decimalYds!

            Case Is < -0.215
                pbpString$ = "IT'S GOING TO COME UP ABOUT A FOOT SHORT"

            Case Is < -0.155
                pbpString$ = "LOOKS LIKE IT WILL BE SPOTTED ABOUT 6 INCHES SHORT"

            Case Is < 0
                pbpString$ = "THE BALL IS JUST INCHES SHY OF THE LINE"

            Case Is <= YDS_TOLERANCE!
                pbpString$ = "IT'S CLOSE, BUT LOOKS TO BE JUST ENOUGH!"

            Case Else
                pbpString$ = "THE OFFICIAL SIGNALS FIRST DOWN!"

        End Select

        Call PBP

    End If

End Sub


'----------------------------------------
'       ReceiverLossPBP Subroutine
'----------------------------------------
' Generates a PBP string for when a pass
' play loses yardage
Sub ReceiverLossPBP (yardString$)

    Call Rolld100(yardPBP)

    pbpString$ = ""

    Select Case yardPBP

        Case 1 To 20
            If d100% <= 50 Then
                pbpString$ = gameTeams$(P1) + " LOSES "
            Else
                pbpString$ = "THE " + gameMascots$(P1) + " LOSE "
            End If

            pbpString$ = pbpString$ + yardString$ + YardUnit$(yardString$) + " ON THE PLAY"

        Case 21 To 40
            pbpString$ = "THAT'S A LOSS OF " + yardString$ + " FOR "
            Call WHICHRECEIVER

        Case 41 To 60
            Call WHICHRECEIVER
            pbpString$ = pbpString$ + " WITH A " + yardString$ + " YARD LOSS."

        Case 61 To 80
            pbpString$ = "THAT'S A " + yardString$ + " YARD LOSS FOR "

            If d100% <= 50 Then
                pbpString$ = pbpString$ + gameTeams$(P1)
            Else
                pbpString$ = pbpString$ + "THE " + gameMascots$(P1)
            End If

        Case 81 To 100
            pbpString$ = "THAT CATCH BY "
            Call WHICHRECEIVER
            pbpString$ = pbpString$ + " LOST " + yardString$ + YardUnit$(yardString$)

    End Select

    Call PBP

End Sub


'----------------------------------------
'        PuntStatsSave Subroutine
'----------------------------------------
'Save all stats related to punt plays
'in the event of having to revert a play
Sub PuntStatsSave

    Dim r

    puntSaveTeam!(0) = gameStatsTeam(snapP1, 7) 'punts
    puntSaveTeam!(1) = gameStatsTeam(snapP1, 8) 'punt yards
    puntSaveTeam!(2) = gameStatsTeam(snapP1, 9) 'fumbles (bad snap)
    puntSaveTeam!(3) = gameStatsTeam(snapP1, 10) 'fumbles lost (bad snap)
    puntSaveTeam!(4) = gameStatsTeam(snapP1, 26) 'long punt
    puntSaveTeam!(5) = gameStatsTeam(snapP1, 27) 'touchbacks
    puntSaveTeam!(6) = gameStatsTeam(snapP1, 29) 'inside the 20
    puntSaveTeam!(7) = gameStatsTeam(snapP1, 28) 'blocked punts

    For r = 0 To 2
        puntSaveRet!(r, 0) = gameStatsPlayer(1 - snapP1, r + 3, 14)
        puntSaveRet!(r, 1) = gameStatsPlayer(1 - snapP1, r + 3, 15)
        puntSaveRet!(r, 2) = gameStatsPlayer(1 - snapP1, r + 3, 16)
        puntSaveLong!(r) = gameLongPRYds(1 - snapP1, r)
        puntSaveLongTD$(r) = gameLongPRTD$(1 - snapP1, r)
    Next r

    otPossBeforeSwap = nbrPossOT(1 - snapP1) 'receiving team's overtime flag
    puntSaveTimePoss! = timePoss(1 - snapP1)

End Sub


'----------------------------------------
'       PuntStatsRestore Subroutine
'----------------------------------------
'Restore all stats related to punt plays
'in the event of having to revert a play
Sub PuntStatsRestore

    Dim r

    gameStatsTeam(snapP1, 7) = puntSaveTeam!(0)
    gameStatsTeam(snapP1, 8) = puntSaveTeam!(1)
    gameStatsTeam(snapP1, 9) = puntSaveTeam!(2)
    gameStatsTeam(snapP1, 10) = puntSaveTeam!(3)
    gameStatsTeam(snapP1, 26) = puntSaveTeam!(4)
    gameStatsTeam(snapP1, 27) = puntSaveTeam!(5)
    gameStatsTeam(snapP1, 29) = puntSaveTeam!(6)
    gameStatsTeam(snapP1, 28) = puntSaveTeam!(7)

    For r = 0 To 2
        gameStatsPlayer(1 - snapP1, r + 3, 14) = puntSaveRet!(r, 0)
        gameStatsPlayer(1 - snapP1, r + 3, 15) = puntSaveRet!(r, 1)
        gameStatsPlayer(1 - snapP1, r + 3, 16) = puntSaveRet!(r, 2)
        gameLongPRYds(1 - snapP1, r) = puntSaveLong!(r)
        gameLongPRTD$(1 - snapP1, r) = puntSaveLongTD$(r)
    Next r

    If isOT = 1 And overtimeOpt >= 6 Then
        nbrPossOT(1 - snapP1) = otPossBeforeSwap
    End If

    'Time credited to the receiving team goes back to the punting team
    '(the game clock is left alone, since that time really ran)
    movedTime! = timePoss(1 - snapP1) - puntSaveTimePoss!
    timePoss(1 - snapP1) = puntSaveTimePoss!
    timePoss(snapP1) = timePoss(snapP1) + movedTime!

End Sub


'----------------------------------------
'        ResetPlayState Subroutine
'----------------------------------------
'Reset all variables related to tracking
'the state of a play so that each snap
'has no leftover flags
Sub ResetPlayState

    Shared defPenThisPlay, koPenalty
    Shared pendingFlag, prPenalty

    afterConv = 0
    ballFumbled = 0
    deferCompile = 0
    defPenThisPlay = 0
    intOnPlay = 0
    isRetBase = 0
    isSack = 0
    kickPending = 0
    kneelCalled = 0
    kneelPlay = 0
    koPenalty = 0
    pendingFlag = 0
    pendingScore = 0
    playSegment = 0
    playResultSafety = 0
    playResultTD = 0
    postPlayFoul = 0
    prPenalty = 0
    runOOB = 0
    scorePenaltyType = 0
    tdPenalty = 0

    infracOffset! = 0
    playYdLine! = ydLine
    penaltyYds! = 0

End Sub


'----------------------------------------
'        WHICHRECEIVER Subroutine
'----------------------------------------
'This subroutine determines which receiver
'to include in the Play-by-Play text
Sub WHICHRECEIVER

    If I3 > 9 Then
        pbpString$ = pbpString$ + wdRec$(P1, I3 - 10)
    Else
        pbpString$ = pbpString$ + rbacks$(P1, I3)
    End If

End Sub


'----------------------------------------
'       TurnoverOnDowns Subroutine
'----------------------------------------
'This subroutine handles assignment of
'the variables needed for a new set of downs
Sub TurnoverOnDowns

    If kneelPlay = 1 Then
        '4th-down kneel: the QB drifts back to let the clock run before going down.
        'This is time during the play; the clock then stops for the change of possession
        '(the segment-5 runoff adds 3-7 more seconds of play time)
        Call AddPossessionTime(P1, 5, 8)
    End If

    currDown = 1
    ydsToFirst = 10

    ydLine = 100 - ydLine

    If ydLine >= (90 - YDS_TOLERANCE!) Then
        ydsToFirst = 100 - ydLine
    End If

    Call CHANGEPOSS

    playSegment = 5

End Sub


'----------------------------------------
'       FreePlayPenalty Subroutine
'----------------------------------------
'This subroutine handles the yardage and
'PBP for a penalty that results in free play
Sub FreePlayPenalty (penYards!, penString$)

    penYards! = penaltyYds!
    penString$ = pbpString$

    If penaltyYds! > 0 Then
        pendingFoulTeam = D
    Else
        pendingFoulTeam = P1
    End If

    pbpChoice = Int(Rnd(1) * 3) + 1

    Select Case pbpChoice

        Case 1
            pbpString$ = "SOMEONE MAY HAVE JUMPED THE GUN...LET'S SEE HOW THINGS PLAY OUT"

        Case 2
            pbpString$ = "THERE'S SOME EARLY MOVEMENT ON THE LINE...A FLAG COMES OUT!"

        Case 3
            pbpString$ = "IT LOOKS LIKE SOMEONE JUMPED EARLY...THIS WILL BE A FREE PLAY"

    End Select

    Call PBP

End Sub


'----------------------------------------
'       PenaltyOnKickoff Subroutine
'----------------------------------------
'This subroutine handles the yardage and
'Play-by-Play for a penalty on the kick.
Sub PenaltyOnKickoff (catchYdLine!, returnYdLine!, foulYdLine, autoFD, koOffsides)

    Dim koPenaltyString$

    totalSTPenalties = totalSTPenalties + 1

    Call Rolld100(kickPenalty)

    koPenaltyString$ = "*** PENALTY - "

    Select Case kickPenalty

        Case 1 To 55
            'Kicking team
            '-- AKA Offsides; previous spot foul
            koPenaltyString$ = koPenaltyString$ + "ILLEGAL FORMATION - " + gameTeams$(D)
            penaltyYds! = 5
            koOffsides = 1
            isRetBase = 1
            kickEnforceYdLine! = returnYdLine!

        Case 56 To 57
            'Kicking team
            koPenaltyString$ = koPenaltyString$ + "PLAYER OUT-OF-BOUNDS - " + gameTeams$(D)
            penaltyYds! = 5
            isRetBase = 1
            kickEnforceYdLine! = returnYdLine!

        Case 58 To 100
            'Return team
            koPenaltyString$ = koPenaltyString$ + "HOLDING - " + gameTeams$(P1)
            penaltyYds! = GetOffHoldingPenYds%
            isRetBase = 1

            'A foul after the returner has the ball is enforced like a running play:
            'from the spot of the foul, unless the return ended behind it
            kickEnforceYdLine! = foulYdLine

            If returnYdLine! < kickEnforceYdLine! Then
                kickEnforceYdLine! = returnYdLine!
            End If

            If kickEnforceYdLine! < YDS_TOLERANCE! Then
                'Inside the end zone?
                'Evaluate from end of return
                kickEnforceYdLine! = returnYdLine!
            End If

    End Select

    If foulYdLine > 50 Then
        pbpYdLine = 100 - foulYdLine
        ydSideString$ = " OPPOSING"
    Else
        pbpYdLine = foulYdLine
        ydSideString$ = ""
    End If

    If kickPenalty >= 56 Then
        'Note the foul line for plays not at the kickoff line
        pbpString$ = "THERE'S A FLAG ON THE PLAY AT THE" + Str$(pbpYdLine) + " YARD LINE!!"
        Call PBP
    End If

    pbpString$ = koPenaltyString$
    Call AppendPenaltyYards(0)

    playSegment = 4

End Sub


'----------------------------------------
'      PenaltyOnPlaceKick Subroutine
'----------------------------------------
'This subroutine handles the yardage and
'Play-by-Play for a penalty on the placekick.
Sub PenaltyOnPlaceKick (autoFD, penYards!, penString$)

    totalSTPenalties = totalSTPenalties + 1

    Call Rolld100(kickPenalty)

    pbpString$ = "*** PENALTY - "

    Select Case kickPenalty

        Case 1 To 4
            pbpString$ = pbpString$ + "LEAPING - DEF"
            penaltyYds! = 15
            autoFD = 1

        Case 5 To 6
            pbpString$ = pbpString$ + "LEVERAGE - DEF"
            penaltyYds! = 15
            autoFD = 1

        Case 7 To 20
            pbpString$ = pbpString$ + "ROUGHING KICKER - DEF"
            penaltyYds! = 15
            autoFD = 1

        Case 21 To 29
            pbpString$ = pbpString$ + "RUNNING INTO KICKER - DEF"
            penaltyYds! = 5

        Case 30 To 100
            pbpString$ = pbpString$ + "HOLDING - DEF"
            If ruleOptType = 0 Then
                penaltyYds! = 10
            Else
                penaltyYds! = 5
            End If

            autoFD = 1

    End Select

    Call AppendPenaltyYards(autoFD)

    penYards! = penaltyYds!
    penString$ = pbpString$

    playSegment = 4

End Sub


'----------------------------------------
'      PenaltyOnPuntKick Subroutine
'----------------------------------------
'This subroutine handles the yardage and
'Play-by-Play for a penalty on the punt.
Sub PenaltyOnPuntKick (autoFD)

    scrimmageFoul = 0

    totalSTPenalties = totalSTPenalties + 1

    pbpString$ = "THERE'S A FLAG ON THE PLAY!!"
    Call PBP

    Call Rolld100(puntPenalty)

    'OFF = Punting Team
    'DEF = Return Team
    pbpString$ = "*** PENALTY - "

    Select Case puntPenalty

        Case 1 To 22
            pbpString$ = pbpString$ + "ROUGHING KICKER - DEF"
            penaltyYds! = 15
            autoFD = 1

        Case 23 To 51
            pbpString$ = pbpString$ + "RUNNING INTO KICKER - DEF"
            penaltyYds! = 15
            autoFD = 1

        Case 52 To 80
            pbpString$ = pbpString$ + "INELIGIBLE DOWNFIELD KICK - OFF"
            penaltyYds! = -5

        Case 81 To 100
            pbpString$ = pbpString$ + "PLAYER OUT-OF-BOUNDS - OFF"
            penaltyYds! = -5

    End Select

    Call AppendPenaltyYards(autoFD)

    playSegment = 4

End Sub


'----------------------------------------
'     PenaltyOnPuntReturn Subroutine
'----------------------------------------
'This subroutine determines the outcome
'for a penalty on a punt return.
Sub PenaltyOnPuntReturn (catchYdLine!, foulYdLine, autoFD)

    totalSTPenalties = totalSTPenalties + 1

    pbpString$ = "THERE'S A FLAG ON THE PLAY!!"
    Call PBP

    If foulYdLine > 50 Then
        pbpYdLine = 100 - foulYdLine
        ydSideString$ = " OPPOSING"
    Else
        pbpYdLine = foulYdLine
        ydSideString$ = ""
    End If

    'pbpString$ = "IT LOOKS LIKE IT'S BEING SPOTTED AT THE" + Str$(pbpYdLine) + " YARD LINE!!"
    'Call PBP

    Call Rolld100(puntPenalty)

    pbpString$ = "*** PENALTY - "

    Select Case puntPenalty

        Case 1 To 41
            'Holding - Return team
            pbpString$ = pbpString$ + gameTeams$(P1) + " - HOLDING ON THE RETURN"
            penaltyYds! = GetOffHoldingPenYds%

            isRetBase = 1
            kickEnforceYdLine! = foulYdLine

            'If catchYdLine! >= YDS_TOLERANCE! And catchYdLine! < kickEnforceYdLine! Then
            'Evaluate foul from less beneficial spot
            'kickEnforceYdLine! = catchYdLine!
            'End If

            'Return behind the foul
            If ydLine < kickEnforceYdLine! Then
                'Enforce from end of return
                kickEnforceYdLine! = ydLine
            End If

        Case 42 To 44
            'Holding - Kicking team
            'During return (kicking team not in possession)
            'Enforced from end of return (dead-ball spot)
            '-- NCAA: 10-2-2-c-3 (three-and-one). NFL: 14-3-6
            pbpString$ = pbpString$ + gameTeams$(D) + " - HOLDING ON THE RETURN"

            If ruleOptType = 0 Then
                penaltyYds! = 10
            Else
                autoFD = 1
                penaltyYds! = 5
            End If

        Case 45 To 100
            'Illegal Block
            If d100% <= 20 Then
                'Kicking team
                pbpString$ = pbpString$ + gameTeams$(D) + " - ILLEGAL BLOCK ON THE RETURN"
                penaltyYds! = -GetIllBlockPenYds%
            Else
                'Return team
                pbpString$ = pbpString$ + gameTeams$(P1) + " - ILLEGAL BLOCK ON THE RETURN"
                penaltyYds! = GetIllBlockPenYds%
            End If

            isRetBase = 1
            kickEnforceYdLine! = foulYdLine

            'Return behind the foul
            If ydLine < kickEnforceYdLine! Then
                'Enforce from end of return
                kickEnforceYdLine! = ydLine
            End If

    End Select

    Call AppendPenaltyYards(0)

End Sub
    

'----------------------------------------
'        PenaltyOnScore Subroutine
'----------------------------------------
'This subroutine determines if a penalty
'occurs on a TD play and, subsequently,
'how to enforce that penalty.
Sub PenaltyOnScore (enforceOnKO)

    Dim allowChoice

    allowChoice = 0

    'Penalty on DEF
    If penaltyYds! > 0 Then

        'Only major penalties are enforced
        If penaltyYds! >= 15 Then

            If ruleOptType >= 1 And ruleOptPro >= 10 Then
                'NFL 2024+: foul on TD play is enforced on the try
                'foul during a made try is offense's choice
                If convState = -2 Then
                    enforceOnKO = 0
                Else
                    allowChoice = 1
                End If

            Else

                'NCAA, before 2000 | NFL, 1941 - 2018
                'Fouls on scoring plays were assessed on KO
                 If (ruleOptType = 0 And (ruleOptColl < 7 Or (ruleOptColl = 7 And teamYears(impactTeam) <= 2000))) Or _
                     (ruleOptType >= 1 And (ruleOptPro < 8 Or (ruleOptPro = 8 And teamYears(impactTeam) <= 2018))) Then
                    enforceOnKO = 1
                Else
                    'NCAA, after 2000 | NFL, after 2019+
                    'choice for enforce on PAT became available
                    allowChoice = 1
                End If

            End If 'Done checking ruleset

        Else
            'Minor penalty on PAT
            'Nothing to do
        End If

        If allowChoice = 1 Then

            'Offense choose enforce on PAT or kickoff
            If IsOffensePC Then

                'Determine if PAT might benefit, or we already were going for 2
                If (d100% <= patEnforcementChance%) Then
                    'Enforce on PAT
                    enforceOnKO = 0
                Else
                    enforceOnKO = 1
                End If

            Else
                'Present GUI choice for user
                Call OPTIONBOX(9)
                Print gameTeams$(P1); "WHEN SHOULD THE PENALTY BE ENFORCED?"
                Locate 12, 14
                Locate , 14: Print "1 - POINT AFTER ATTEMPT"
                Locate , 14: Print "2 - ON KICKOFF"

                Do
                    I$ = GetKeyPress$
                    tdPenChoice = Val(I$)
                Loop Until tdPenChoice >= 1 And tdPenChoice <= 2

                If tdPenChoice = 1 Then
                    'Enforce on PAT
                    enforceOnKO = 0
                Else
                    'Enforce on KO
                    enforceOnKO = 1
                End If

                Screen , , 0, 0

            End If

        End If
    End If

    If enforceOnKO = 1 Then
        pbpString$ = "PENALTY WILL BE ENFORCED ON KICKOFF"
    Else
        pbpString$ = "PENALTY WILL BE ENFORCED ON CONVERSION"
    End If

    Call PBP

End Sub


'----------------------------------------
'        KickStateSave Subroutine
'----------------------------------------
Sub KickStateSave (kickType)

    Shared pendingFlag

    kickPendingType = kickType

    kickPendingAutoFirst = autoFirst
    kickPendingEnforceYdLine! = kickEnforceYdLine!
    kickPendingFoulLine = foulLine
    kickPendingIsOffsides = isOffsides
    kickPendingIsRetBase = isRetBase
    kickPendingPenString$ = pbpString$
    kickPendingPenYds! = penaltyYds!
    kickPendingRetEndYL! = ydLine
    pendingFlag = 2

End Sub


'----------------------------------------
'       KickStateRestore Subroutine
'----------------------------------------
Sub KickStateRestore ()

    Shared pendingFlag

    autoFirst = kickPendingAutoFirst
    foulLine = kickPendingFoulLine
    isOffsides = kickPendingIsOffsides
    isRetBase = kickPendingIsRetBase
    kickEnforceYdLine! = kickPendingEnforceYdLine!
    pbpString$ = kickPendingPenString$
    pendingFlag = 0
    penaltyYds! = kickPendingPenYds!

End Sub


'----------------------------------------
'        KOPenaltyChoice Function
'----------------------------------------
'Provide choices relevant to penalties
'that occur during a kickoff. This includes
'the possibility of a re-kick.
'Enforcement is considered from the spot
'of the return like a normal play.
Sub KOPenaltyChoice (decision, koOffsides)

    Dim avgReturnYds, decidingTeam, expectedKickYL
    Dim newKickSpot
    Dim posAccept!, posDecline!, posRekick!
    Dim savedYdLine!

    Shared tbLine

    ' At this point, possession has been changed
    ' Receiving team is now offense
    If penaltyYds! > 0 Then
        'kicking team fouled
        decidingTeam = receivingTeam
    Else
        'return team fouled
        decidingTeam = kickingTeam
    End If

    Call PBP

    If (playerMode = 1 And decidingTeam <> compTeam) Or playerMode = 0 Then

        ' pbpString$ = gameTeams$(decidingTeam) + " CHOOSE:"
        ' Call PBP

        'Human decision - Kicking team penalty
        If penaltyYds! > 0 Then

            If (ruleOptType > 0 And ((ruleOptPro = 3 And teamYears(impactTeam) < 1993) Or ruleOptPro <= 2)) Or _
               (ruleOptType = 0 And ((ruleOptColl = 3 And teamYears(impactTeam) < 1993) Or ruleOptColl <= 6)) Then
                '1944 - 1992: All penalties on kickoff force a re-kick
                decision = 2
            Else
                '1993 +: Teams can choose how to enfore
                If CanEnforceFromReturn(koOffsides, decidingTeam) = 1 Then
                    pbpString$ = "0-DECLINE  1-ENFORCE FROM RETURN  2-FORCE RE-KICK"
                Else
                    pbpString$ = "0-DECLINE                         2-FORCE RE-KICK"
                End If

                Do
                    I$ = GetKeyPress$
                    decision = Val(I$)

                    If decision = 1 And CanEnforceFromReturn(koOffsides, decidingTeam) = 0 Then
                        'Option 1 is not valid during eras where penalty
                        'could not be enforced from return
                        decision = -1
                    End If

                Loop Until decision >= 0 And decision <= 2

                If decision <> 2 Then koOffsides = 0

            End If

        Else

            ' Return team penalty - binary
            pbpString$ = "0-DECLINE  1-ACCEPT "
            Call PBP

            Do
                I$ = GetKeyPress$
                decision = Val(I$)
            Loop Until decision >= 0 And decision <= 1

        End If

    Else

        ' Computer decision
        If penaltyYds! > 0 Then

            ' Kicking team penalty

            'Decided based on possibilities with field position
            avgReturnYds = CInt(krYdsPerRet(receivingTeam, kickRetIdx) * 3)
            posDecline! = CInt(ydLine)
            posAccept! = CInt(ydLine + penaltyYds!)

            ' Get expected kick spot after penalty, then restore ydLine
            savedYdLine! = ydLine
            Call KickoffLine(1, 0)
            newKickSpot = ydLine
            ydLine = savedYdLine!

            If (ruleOptType > 0 And ((ruleOptPro = 3 And teamYears(impactTeam) < 1993) Or ruleOptPro <= 2)) Or _
               (ruleOptType = 0 And ((ruleOptColl = 3 And teamYears(impactTeam) < 1993) Or ruleOptColl <= 6)) Then
                '1944 - 1992: All penalties on kickoff force a re-kick
                decision = 2
            Else
                '1993 +: Teams can choose how to enfore
                If scorePenaltyType = 3 Then
                    ' TD on return? Always DECLINE to keep the touchdown
                    decision = 0
                Else
                    If ballFumbled = 2 Then
                        ' Receiving team lost the ball on a fumble: re-kick gets it back
                        decision = 2
                        penaltyYds! = 0 - penaltyYds!

                    Else

                        expectedKickYL = (100 - newKickSpot) - AVG_KICK_DIST

                        If expectedKickYL <= 0 Then
                            ' kick likely results in touchback
                            posRekick! = tbLine
                        Else
                            posRekick! = expectedKickYL + avgReturnYds
                        End If

                        If CanEnforceFromReturn(koOffsides, decidingTeam) = 1 Then
                            ' Decline, enforce from return, or re-kick
                            If posAccept! >= posRekick! Then
                                decision = 1
                            Else
                                If posRekick! > posDecline! Then
                                    decision = 2
                                    'Penalty yards will benefit return team
                                    penaltyYds! = 0 - penaltyYds!
                                Else
                                    decision = 0
                                End If
                            End If
                        Else
                            ' Enforce from return not allowed: decline or re-kick only
                            If posRekick! > posDecline! Then
                                decision = 2
                                penaltyYds! = 0 - penaltyYds!
                            Else
                                decision = 0
                            End If
                        End If

                    End If 'Done checking whether ball was fumbled

                End If 'Done checking for TD on return

            End If

        Else

            'Return team penalty
            If playResultTD = 1 Then
                'Kicking team recovered a fumble and returned for TD
                'decline to keep the score
                decision = 0
            Else
                'Always accept
                decision = 1
            End If

        End If

    End If

End Sub


'----------------------------------------
'         PenaltyChoice Function
'----------------------------------------
'Present options to accept / decline a
'penalty. For computer teams, determine
'how to handle them. Both penalty yardage
'and yards gained from the play have been
'determined.
Sub PenaltyChoice (decision, autoFD, scoringPenalty)

    Dim evalYdsGained As Single
    Dim effPenYds As Single

    Dim kickSpotIfDeclined!, spotIfAccepted!

    Dim fgAttLine, humanChose, inFGRange
    Dim playScored, scoreDiffOff

    Shared evalYdsToFirst!

    Shared autoAccept
    Shared evalDown, freePlayYdsGained
    Shared koPenalty, prPenalty
    Shared spotFoul, spotFromGain

    fgAttLine = (117 - fgLimit% + goalPostAdj)
    inFGRange = fgAttLine - 3

    'Regular Penalty decision (accept / decline)

    Call PBP

    '0 yards = unhandled penalty
    If penaltyYds! <> 0 Then

        'Determine gain yards for decision based
        'on ball spot / whether this was a free play
        If freePlayYdsGained > 0 Then
            evalYdsGained = freePlayYdsGained
        Else
            evalYdsGained = ydsGained
        End If

        'A human decides only when the deciding team is human-controlled:
        'the offense decides a foul on the defense, the defense a foul on the offense
        If (penaltyYds! > 0 And IsOffenseHuman) Or (penaltyYds! <= 0 And IsDefenseHuman) Then
            pbpString$ = "1 - ACCEPT, 2 - DECLINE"
            Call PBP
        End If

        If playerMode = 0 Then

            I$ = GetKeyPress$

        Else

            'Computer Player - default to DECLINE
            decision = 2
            humanChose = 0

            'Computer Player
            If penaltyYds! > 0 Then

                'Penalty on Defense

                'Offense gets to choose
                If (playerMode = 1 And compTeam = D) Then

                    'Human Offense
                    Do
                        I$ = GetKeyPress$
                        decision = Val(I$)
                    Loop Until decision = 1 Or decision = 2
                    humanChose = 1

                Else

                    '** Computer Offense **
                    'NOTE: currDown has already been increased from the play.
                    playScored = 0
                    If prPenalty = 0 And koPenalty = 0 And intRetPenalty = 0 Then
                        If IsTouchdown(evalYdLine! + evalYdsGained) Then
                            playScored = 1
                        End If
                    End If

                    If spotFromGain = 0 And spotFoul = 0 And koPenalty = 0 And prPenalty = 0 Then
                        effPenYds = CappedPenYds!(penaltyYds!, evalYdLine!, 0)
                    Else
                        effPenYds = penaltyYds!
                    End If

                    If spotFromGain = 1 Or spotFoul = 1 Then
                        'Always accept the penalty in situations where
                        'ydsGained isn't an accurate reflection of the scenario.
                        ' - Yards are added to the end of a gain,
                        ' - Spot is based on yardage (DPI)
                        decision = 1

                    Else

                        If playScored = 0 Then

                            If (evalYdsToFirst! - evalYdsGained) <= YDS_TOLERANCE! Then
                                'Down was already converted - accept any penalty for bonus yards
                                'Excetion - scoring plays (decline to keep the score)
                                decision = 1
                            Else
                                'Gain was short of 1st but - accept if any of the following:
                                '  - Penalty grants automatic first
                                '  - 3rd / 4th down - accept to get another down
                                '  - Penalty yards cover remaining distance
                                '  - Penalty yardage exceeds what was gained
                                '  (check within 0.05 since variales are both Single)
                                If autoFD = 1 Or evalDown >= 3 Or _
                                    (effPenYds + YDS_TOLERANCE! > evalYdsToFirst! - evalYdsGained) Or _
                                    effPenYds + YDS_TOLERANCE! > evalYdsGained Then
                                    decision = 1
                                End If
                            End If

                        End If

                    End If

                    'Decline penalty on TD / PAT made
                    'If intRetPenalty = 0 And (playScored = 1 Or playResultTD = 1 Or scoringPenalty > 0 Or (endZone = 2 And convState = 1)) Then
                    If intRetPenalty = 0 And (playScored = 1 Or playResultTD = 1 Or scoringPenalty > 0 Or (endZone = 2 And (convState = 1 Or patGood = 1))) Then
                        decision = 2
                    End If

                End If

            Else

                'Penalty on Offense

                'Defense gets to choose
                If (playerMode = 1 And compTeam = P1) Then

                    'Human Defense
                    Do
                        I$ = GetKeyPress$
                        decision = Val(I$)
                    Loop Until decision = 1 Or decision = 2
                    humanChose = 1

                Else

                    '** Computer Defense **
                    If intRetPenalty = 1 Or isRetBase = 1 Then
                        'Foul by kicking team
                        'Foul by DEF on INT return.
                        'Accepting can only help the team
                        decision = 1
                        intRetPenalty = 0

                    Else

                        lateGameLead = (quarter = 4 And gameClock! <= 240 And scoreDiffOff <= -9 And scoreDiffOff >= -14)
                        kickSpotIfDeclined! = evalYdLine! + evalYdsGained
                        spotIfAccepted! = evalYdLine! + CappedPenYds!(penaltyYds!, evalYdLine!, 0)

                        ' Offense failed to convert on 3rd / 4th
                        If evalDown >= 3 And (evalYdsToFirst! - evalYdsGained) > YDS_TOLERANCE! And _
                            scoringPenalty = 0 And prPenalty = 0 And koPenalty = 0 Then

                            ' On 3rd down (evalDown = 4): if offense is in FG range, and defense
                            'has a lead, deny the kick by pushing them out of FG range
                            If evalDown = 4 And lateGameLead And kickSpotIfDeclined! > inFGRange And spotIfAccepted! <= inFGRange + YDS_TOLERANCE! Then
                                decision = 1
                            End If

                        Else

                            penLost! = Abs(CappedPenYds!(penaltyYds!, evalYdLine!, 0))

                            'Accept if any of the following:
                            '  - 4th Down and offense got a 1st
                            '  - 3rd Down and offense has <=3 yds for 1st
                            '  - Offense converted first down (any down)
                            If ((evalDown = 4 And evalYdsGained >= evalYdsToFirst!) Or _
                                (evalDown = 3 And evalYdsToFirst! - evalYdsGained <= 3) Or _
                                evalYdsGained >= 0) Then
                                decision = 1
                            Else
                                'Loss on the play:
                                '  accept if penalty takes more ground than the loss,
                                '  by more than the value of the replayed down
                                'prPenalty = 0 And koPenalty = 0
                                If penLost! > Abs(evalYdsGained) + avgYardsPerPlay! Then
                                    decision = 1
                                End If
                            End If

                        End If

                    End If

                    If IsTouchdown(evalYdLine! + evalYdsGained) Then
                        playScored = 1
                    Else
                        playScored = 0
                    End If

                    'Accept penalty on TD
                    If playScored = 1 Or scoringPenalty > 0 Then
                        decision = 1
                    End If

                End If

            End If

            '*** DECISION OVERRIDES ***
            '- for computer only
            If humanChose = 0 Then

                'Foul after the play:
                If postPlayFoul = 1 And penaltyYds! < 0 Then
                    'Accepting only costs the offense; the play stands either way
                    decision = 1
                End If

                'Possession changed before foul decided
                '(fumble recovery, pre-snap foul on INT)
                If P1 <> snapP1 And prPenalty = 0 And (ballFumbled > 0 Or intFoulPending = 1) Then

                    If (ballFumbled = 2 Or intFoulPending = 1) And penaltyYds! < 0 Then
                        'Penalty on Defense - Accept the turnover
                        decision = 1
                    Else
                        'Penalty on Offense - Decline
                        decision = 2
                    End If
                End If

                '2-point attempt intercepted with pre-snap foul
                'DEF foul - replay; OFF foul - failure stands
                If convIntPending = 1 Or conv2PtPending = 1 Then
                    If conv2PtPending = 1 And convState = 1 Then
                        'Good try: keep the 2 on a defensive foul, wipe it out on an offensive one
                        If penaltyYds! > 0 Then
                            decision = 2
                        Else
                            decision = 1
                        End If
                    Else
                        'Failed or intercepted
                        If penaltyYds! > 0 Then
                            decision = 1
                        Else
                            decision = 2
                        End If
                    End If
                End If

                'Pending foul on kick play
                If kickPending = 1 Then
                    If penaltyYds! < 0 Then
                        'Receiving team fouled
                        'Accept if it gives a first down or wipes out a return touchdown
                        If playCall = 20 Or -penaltyYds! >= snapYdsToFirst! Or IsTouchdown(ydLine) Or ydLine >= 50 Then
                            decision = 1
                        Else
                            decision = 2
                        End If
                    Else
                        'Punting team fouled
                        'Re-kick only if the punt pinned it inside its own 20
                        If playCall <> 20 And ydLine < 20 Then
                            decision = 1
                        Else
                            decision = 2
                        End If
                    End If
                End If

                'Play would have been a safety
                'DEF scoring the safety will want to keep the result,
                'unless they committed the foul
                If playResultSafety = 1 Then
                    If penaltyYds! > 0 Then
                        decision = 1
                    Else
                        decision = 2
                    End If
                End If

            End If

            'Reset evaluation
            freePlayYdsGained = 0
            evalYdsToFirst! = 0

        End If

    End If 'Done checking for unhandled penalty

End Sub


'----------------------------------------
'     PenaltyCharge Subroutine
'----------------------------------------
'This handles tracking of penalties and
'yardage for most fouls
Sub PenaltyCharge (teamIdx, ydsCharged!)

    Shared koPenalty, prPenalty
    Shared spotFoul, spotFromGain

    If isRetBase = 1 Then
        ydLine = kickEnforceYdLine!
    End If

    ydsCharged! = CappedPenYds!(ydsCharged!, ydLine, (spotFoul = 1))
    statYds! = Abs(ydsCharged!)

    spotFoul = 0
    spotFromGain = 0
    isRetBase = 0

    'Penalty on kickoff only moves
    'the spot of the ball; down and
    'distance will be 1st and 10
    If koPenalty = 1 Or prPenalty = 1 Or (scorePenaltyType >= 3) Then
        ydsToFirst = 10
    Else
        ydsToFirst = ydsToFirst - ydsCharged!
    End If

    ydLine = ydLine + ydsCharged!

    ydsToScore = 100 - ydLine

    'Increase team penalties
    gameStatsTeam(teamIdx, 11) = gameStatsTeam(teamIdx, 11) + 1

    'Increase team penalty yardage
    gameStatsTeam(teamIdx, 12) = gameStatsTeam(teamIdx, 12) + statYds!

End Sub
'----------------------------------------
'        PreSnapCheck Subroutine
'----------------------------------------
'Pre-snap foul check.
'   A dead-ball foul sets flagOnPlay = 1,
'    and pendingFlag = 0
'   A free-play foul sets pendingFlag = 1,
'    and the play continues
Sub PreSnapCheck

    Shared autoAccept, deadBall, flagOnPlay
    Shared pendingFlag
    Shared pendingPenYds!, pendingPenString$

    flagOnPlay = 0

    Call PenaltyPreSnap(flagOnPlay, pendingFlag, autoAccept)

    If flagOnPlay = 1 Then
        playSegment = 8
        deadBall = 1
        If pendingFlag = 1 Then
            Call FreePlayPenalty(pendingPenYds!, pendingPenString$)
        End If
    End If

End Sub


'----------------------------------------
'       PenaltyPreSnap Subroutine
'----------------------------------------
'This handles tracking of penalties and
'yardage for pre-snap fouls
Sub PenaltyPreSnap (throwFlag, liveBallFoul, autoAcc)

    Dim penaltyChance As Single

    Shared pendingPenYds!

    throwFlag = 0
    liveBallFoul = 0
    autoAcc = 0

    penaltyRoll = Int(Rnd(1) * 1000) + 1

    If playCall = 20 Or endZone > 0 Then
        'Pre-snap penalties less common on
        'routine plays like FG, PAT, conversion
        penaltyChance = 5
    Else

        Select Case teamYears(impactTeam)

            Case Is <= 1975
                penaltyChance = 21

            Case 1976 To 1993
                penaltyChance = 29

            Case 1994 To 2010
                penaltyChance = 31

            Case Is >= 2011
                penaltyChance = 32

        End Select

    End If

    'Determine type of penalty
    penaltyType = Int(Rnd(1) * 42) + 1

    'Home Field Advantage - Penalties
    If penaltyTeam = gameLoc Then
        'Home: 7.5% less chance of penalty
        penaltyChance = penaltyChance * .925
    Else
        'Away: 7.5% more chance of penalty
        penaltyChance = penaltyChance * 1.075
    End If

    If penaltyRoll <= penaltyChance And playCall < 21 Then

        pbpString$ = "*** PENALTY - "

        Select Case penaltyType

            Case 1 + teamRat_GAME(P1, 0) To 6 + teamRat_GAME(P1, 0)
                pbpString$ = pbpString$ + "OFF - DELAY OF GAME"
                penaltyYds! = -5
                autoAcc = 1
                penaltyTeam = P1

            Case 7 + teamRat_GAME(P1, 0) To 27 + teamRat_GAME(P1, 0)
                pbpString$ = pbpString$ + "OFF - FALSE START"
                penaltyYds! = -5
                autoAcc = 1
                penaltyTeam = P1

            Case 28 + teamRat_GAME(P1, 0) To 31 + teamRat_GAME(P1, 0)
                pbpString$ = pbpString$ + "OFF - ILLEGAL FORMATION"
                penaltyYds! = -5
                penaltyTeam = P1
                liveBallFoul = 1

            Case 32 + teamRat_GAME(P1, 0) To 33 + teamRat_GAME(P1, 0)
                pbpString$ = pbpString$ + "OFF - ILLEGAL SHIFT"
                penaltyYds! = -5
                penaltyTeam = P1
                liveBallFoul = 1

            Case 34 + teamRat_GAME(D, 0) To 37 + teamRat_GAME(D, 0)
                pbpString$ = pbpString$ + "DEF - NEUTRAL ZONE INFRACTION"


                If ruleOptType = 0 Then
                    'College: the defense's dead-ball jump is still called offside
                    pbpString$ = pbpString$ + "DEF - OFFSIDES"
                Else
                    If teamYears(impactTeam) >= 1994 And penaltyType <= 36 + teamRat_GAME(D, 0) Then
                        'NFL from 1994: wording shift to ""neutral zone infraction"" (about 3 to 1 over encroachment)
                        pbpString$ = pbpString$ + "DEF - NEUTRAL ZONE INFRACTION"
                    Else
                        pbpString$ = pbpString$ + "DEF - ENCROACHMENT"
                    End If
                End If

                penaltyYds! = 5
                autoAcc = 1
                penaltyTeam = D

            Case Else
                pbpString$ = pbpString$ + "DEF - OFFSIDES"
                penaltyYds! = 5
                penaltyTeam = D

                'Offside is called at the snap, so it's always a free play.
                'Jumps whistled dead before the snap are neutral zone infractions or encroachment (cases above).
                liveBallFoul = 1

        End Select

        throwFlag = 1

    End If

    Call AppendPenaltyYards(0)

    If pendingPenYds! > 0 Then
        pendingFoulTeam = D
    Else
        pendingFoulTeam = P1
    End If

End Sub


'----------------------------------------
'     FirstDownAfterPlay Subroutine
'----------------------------------------
'This handles updating variables for play
'when a penalty has resulted in a first down
Sub FirstDownAfterPlay

    currDown = 1
    ydsToFirst = 10

    If ydLine >= (90 - YDS_TOLERANCE!) Then
        ydsToFirst = 100 - ydLine
    End If

    If playSegment < 1 And ruleOptType = 0 And firstDownClockOpt = 0 Then
        playSegment = 1
    End If

    'Increase first downs
    gameStatsTeam(P1, 0) = gameStatsTeam(P1, 0) + 1

    If gameClock! <= 0 Then gameClock! = 1

End Sub


'----------------------------------------
'          CHOOSEQB Subroutine
'----------------------------------------
'This subroutine gives the user a menu for
'choosing a quarterback and sets up the
'corresponding arrays for the game.
Sub CHOOSEQB (currTeam)

    Color 15, 0
    Cls

    Call TEAMBOX(12, currTeam)

    useRandomQB(currTeam) = 0

    Locate , 31
    Print "SELECT QUARTERBACK"
    Print
    Locate , 18: Print " # QB NAME     % OF  COMP  INT"
    Locate , 18: Print "               ATTS  PCT   PCT  ARM"

    For currQB = 0 To 3

        If qbacks$(currTeam, currQB) <> "XXX" And qbacks$(currTeam, currQB) <> "END" And qbacks$(currTeam, currQB) <> "" Then

            Locate , 18: Print currQB; "-             ";
            Locate , 18: Print currQB; "- "; qbacks$(currTeam, currQB);
            Locate , 33

            If currQB = 0 Then

                Print qbNumAtt(currTeam, currQB);

                Locate , 39: Print qbCompPct(currTeam, currQB);
                Locate , 45: Print qbPctInt(currTeam, currQB);
                Locate , 50: Print qbArmRat(currTeam, currQB)

            Else

                'Only print extra QB's if they
                'don't have 100% contribution
                If qbNumAtt(currTeam, currQB - 1) < 100 And qbNumAtt(currTeam, currQB - 1) > 0 Then

                    Print Int(qbNumAtt(currTeam, currQB)) - qbNumAtt(currTeam, currQB - 1);

                    Locate , 39: Print qbCompPct(currTeam, currQB);
                    Locate , 45: Print qbPctInt(currTeam, currQB);
                    Locate , 50: Print qbArmRat(currTeam, currQB)

                End If

                Locate , 1

            End If

        End If

    Next currQB

    Locate , 19: Print "4 - COMPUTER SELECT PASSER EACH PLAY"
    Print
    Locate , 19: Print "SELECT (0-4) ";
    Color 15, 0

    Do
        I$ = GetKeyPress$
        choice = Val(I$)
    Loop Until choice >= 0 And choice <= 4

    If choice <= 3 Then
        qbNumber(currTeam) = choice
    End If

    If choice = 4 Then
        useRandomQB(currTeam) = 1
        'qbNumber(currTeam) = choice
        qbContrib = GetQBRushPctGame%(qbacks$(currTeam, qbNumber(currTeam)), currTeam)
        qbMobility(currTeam) = GetQBMobility%(qbContrib)
    End If

    If choice <= 3 And useRandomQB(currTeam) = 0 Then

        qbContrib = GetQBRushPctGame%(qbacks$(currTeam, qbNumber(currTeam)), currTeam)
        suggestedMobility = GetQBMobility%(qbContrib)

        Call TEAMBOX(12, currTeam)

        Locate 8, 16: Print "ENTER "; qbacks$(currTeam, choice); " MOBILITY RATING (1-9)"
        Locate , 16: Print "(1-LOW, 9-HIGH)"
        Print
        Locate , 16: Print "THIS IS HOW OFTEN HE RUNS OUT OF THE POCKET"
        Locate , 16: Print "SOME QB'S LIKE MARINO & BRADY ALMOST NEVER DO"
        Locate , 16: Print "OTHERS LIKE MAHOMES & VICK WILL TAKE OFF"
        Locate , 16: Print "FOR AN AVERAGE QB, SIMPLY ENTER 5"
        Print
        Locate , 16: Print "THIS QB CONTRIBUTED"; qbContrib; "% OF TEAM RUNS"
        Locate , 16: Print "A SUGGESTED VALUE FOR THEM IS"; suggestedMobility

        Color 15, 0

        Do
            I$ = GetKeyPress$
            qbMobility(currTeam) = Val(I$)
        Loop Until qbMobility(currTeam) >= 1 And qbMobility(currTeam) <= 9

    End If

    'Update rusher index of each benched QB
    For I = 0 To 3:
        qbRushIdx(currTeam, I) = -1
    Next I

    'If we selected a QB
    If useRandomQB(currTeam) = 0 Then
        Call BuildQBRushIdx(currTeam)
    End If

End Sub


'----------------------------------------
'        TimeoutCalled Subroutine
'----------------------------------------
Sub TimeoutCalled (teamIdx, periodOver, prevClockStop)

    timeouts(teamIdx) = timeouts(teamIdx) - 1

    pbpString$ = "TIME OUT " + gameTeams$(teamIdx) + " - THEY HAVE" + Str$(timeouts(teamIdx)) + " REMAINING"
    Call PBP

    playSegment = 9

    If Not prevClockStop Then
        'Only subtract time if previous play did not stop the clock
        'This prevents back-to-back stoppage from wasting the clock
        If playTimeCharged! > 0 Then
            'Inside two minutes the play's own time is already charged;
            'only the moment it takes to signal the timeout is left
            Call AddPossessionTime(P1, 0, 2)
        Else
            Call AddPossessionTime(P1, 7 - playTimeCharged!, 9 - playTimeCharged!)
        End If

    End If

    Call Scoreboard

    toBeforeSnap = 1

    'Call CheckGameClock(periodOver)

End Sub


'----------------------------------------
'      KickoffChoices Subroutine
'----------------------------------------
'This subroutine gives the user choices
'to handle a pro kick off.
Sub KickoffChoices (deferOpt)

    Dim originalWinTeam

    Shared openKickTeam, winTeam

    'In all situations here, winTeam is the coin toss winner
    Call StatusBoard

    If (playerMode = 1 And compTeam = winTeam) Or playerMode = 2 Then

        If overtimeOpt >= 6 Then
            'Modified Sudden Death
            'Teams prefer to kick so they know how many
            'points they need after the other team's possession
            koChoice = 1
        Else
            'Default to receiving the kick
            koChoice = 2
        End If

    Else

        If quarter = 1 Then

            Call OPTIONBOX(9)
            Print gameTeams$(winTeam); " DO YOU ELECT TO:"
            Locate 12, 14

            Locate , 14: Print "1 - KICK OFF"
            Locate , 14: Print "2 - RECEIVE"
            Locate , 14: Print "3 - PLAY WITH WIND"
            Locate , 14: Print "4 - PLAY AGAINST WIND"
            If deferOpt = 1 Then
                Locate , 14: Print "5 - DEFER CHOICE TO 2ND HALF"
            End If

            Do
                I$ = GetKeyPress$
                koChoice = Val(I$)
            Loop Until koChoice >= 1 And koChoice <= (4 + deferOpt)

            Screen , , 0, 0

        End If

    End If

    Select Case koChoice

        Case 1, 2

            'Player chose KO / Receive
            'Computer chooses side to defend
            If (playerMode = 1 And compTeam = 1 - winTeam) Or playerMode = 2 Then
                'Computer chooses side to defend
                defChoice = 1

            Else

                'Player didn't choose to kick/receive,
                'gets to choose side to defend
                Call OPTIONBOX(7)

                Print gameTeams$(1 - winTeam); " DO YOU ELECT TO:"
                Locate 12, 14
                Locate , 14: Print "1 - PLAY WITH WIND"
                Locate , 14: Print "2 - PLAY AGAINST WIND"

                Do
                    I$ = GetKeyPress$
                    defChoice = Val(I$)
                Loop Until defChoice >= 1 And defChoice <= 2

                Screen , , 0, 0

            End If

            If defChoice = 1 Then
                climate(0) = 1 - winTeam
            Else
                climate(0) = winTeam
            End If

            windScreenDir = TeamDirection(climate(0), quarter)

            'Kicking team is always P1
            'Receiving team is always D
            If koChoice = 1 Then
                D = 1 - winTeam
                P1 = winTeam
            Else
                D = winTeam
                P1 = 1 - winTeam
            End If

            openKickTeam = P1

        Case 3, 4

            If koChoice = 3 Then
                'Having the wind in your favor
                climate(0) = winTeam
            Else
                'Working against the wind
                climate(0) = 1 - winTeam
            End If

            windScreenDir = TeamDirection(climate(0), quarter)

            'Player picked side to defend
            'Computer chooses KO/Receive
            If (playerMode = 1 And compTeam = 1 - winTeam) Or playerMode = 2 Then

                'Computer chooses to receive
                koChoice = 2

            Else

                'Player didn't choose side to defend,
                'gets to choose to kick / receive
                Call OPTIONBOX(7)
                Print gameTeams$(1 - winTeam); " DO YOU ELECT TO:"
                Locate 12, 14
                Locate , 14: Print "1 - KICK OFF"
                Locate , 14: Print "2 - RECEIVE"

                Do
                    I$ = GetKeyPress$
                    koChoice = Val(I$)
                Loop Until koChoice >= 1 And koChoice <= 2

                Screen , , 0, 0

            End If

            'Kicking team is always P1
            'Receiving team is always D
            If koChoice = 1 Then
                D = winTeam
                P1 = 1 - winTeam
            Else
                D = 1 - winTeam
                P1 = winTeam
            End If

            openKickTeam = P1

        Case 5
            originalWinTeam = winTeam
            winTeam = 1 - winTeam
            Call KickoffChoices(0)
            winTeam = originalWinTeam

    End Select

End Sub


'----------------------------------------
'           Kickoff Subroutine
'----------------------------------------
'This subroutine handles the selection
'of a returner and the type of kick
'for the kickoff
Sub Kickoff (kickChoice)

    Dim scoreDiffOff

    scoreDiffOff = score(P1, 0) - score(D, 0)

    'Determine 1st returner
    For I = 0 To 2
        If krNumRet(D, I) = 100 Then
            KN = I
            Exit For
        End If
    Next

    'Find 2nd returner by contribution
    '** this should only happen if there is one **
    Call Rolld100(krChance)

    For I = 2 To 0 Step -1
        If krChance <= krNumRet(D, I) Then
            kickRetIdx = I
        End If
    Next I

    'I1 is globally the ball carrier index
    'In context it can take on values that may
    'be outside the index of the target arrays,
    'so it needs carefully set each time someone
    'gets the ball
    I1 = kickRetIdx

    Call WINDEX
    Call CLEARPBP

    Select Case KN

        Case 0
            pbpString$ = kickRet$(D, kickRetIdx) + " (" + LTrim$(Str$(RoundHalfUp%(krYdsPerRet(D, kickRetIdx) * 3))) + " AVG) IS DEEP TO RECEIVE THE KICK"

        Case 1
            If kickRetIdx = 1 Then KN2 = 0
            If kickRetIdx = 0 Then KN2 = 1

        Case 2
            If kickRetIdx = 1 Then KN2 = 0
            If kickRetIdx = 0 Then KN2 = 1

    End Select

    If KN > 0 Then

        If d100% <= 50 Then
            pbpString$ = kickRet$(D, kickRetIdx) + " (" + LTrim$(Str$(RoundHalfUp%(krYdsPerRet(D, kickRetIdx) * 3))) + " AVG) AND " + kickRet$(D, KN2) + " (" + LTrim$(Str$(RoundHalfUp%(krYdsPerRet(D, KN2) * 3))) + " AVG) ARE DEEP"
        Else
            pbpString$ = kickRet$(D, KN2) + " (" + LTrim$(Str$(RoundHalfUp%(krYdsPerRet(D, KN2) * 3))) + " AVG) AND " + kickRet$(D, kickRetIdx) + " (" + LTrim$(Str$(RoundHalfUp%(krYdsPerRet(D, kickRetIdx) * 3))) + " AVG) ARE DEEP"
        End If
    End If

    Call PBP

    'After a TD is scored
    'Change possession back to where it should be
    'P1 = team that kicks off
    'D = team that receives

    'If human scores, P1 will be compTeam
    If IsOffensePC Then

        'Computer Choice
        kickChoice = 0

        '4th Quarter, Team is behind
        If quarter = 4 And scoreDiffOff < 0 Then
            ' Check if conditions are good for onside
            ' Also add randomness - not every team makes same decision
            If decideOnside% = 2 Or (decideOnside% = 1 And d100% < 75) Then
                'Onside Kick
                kickChoice = 2
            End If

        End If

    Else

        pbpString$ = "0-REGULAR  1-SQUIBB  2-ONSIDE KICK " + gameTeams$(P1)
        Call PBP

        Do
            I$ = GetKeyPress$
            kickChoice = Val(I$)

            If kickChoice = 2 And ruleOptType > 0 And _
                ((ruleOptPro = 10 And (quarter < 4 Or score(P1, 0) >= score(D, 0))) Or _
                (ruleOptPro = 11 And teamYears(impactTeam) <= 2025 And score(P1, 0) >= score(D, 0))) Then
                'Onside kick NOT ALLOWED
                'Tier 10 (2024): only when trailing in the 4th quarter
                'Tier 11 (2025+): 2025 only when trailing, 2026 on has no limit
                pbpString$ = "ONSIDE KICK NOT ALLOWED IN THIS SITUATION"
                Call PBP

                kickChoice = -1
            End If

        Loop Until kickChoice >= 0 And kickChoice <= 2

    End If

End Sub


'----------------------------------------
'       PuntNotReturned Subroutine
'----------------------------------------
'This subroutine factors in for all the
'possible reasons a kick would not be
'returned, and handles PBP for each.
Sub PuntNotReturned (fairCatchPossible, puntType, isPenalty)

    isTouchback = 0
    isPenalty = 0

    'Let's see where the ball landed
    ydLine = ydLine + ydsGained
    ydsToScore = ydLine
    Call YARDLINE

    'Calculating yard line for return team
    ydLine = 100 - ydLine

    'Hangtime of 4 - 5 seconds
    '-- Average is 4.2-4.4 seconds
    '-- Range is 3.7-4.7 seconds
    Call AddPossessionTime(P1, 4, 5)

    Call Rolld100(RN0)

    'Determine what happens to a punt that
    'isn't returned, by where it lands
    'ydLine is receiving team's yard line
    Select Case ydLine

        Case Is > 25:
            oobPuntPct = 27
            downPuntPct = 21

        Case Is > 20:
            oobPuntPct = 26
            downPuntPct = 15

        Case Is > 10:
            oobPuntPct = 14
            downPuntPct = 14

        Case Else:
            oobPuntPct = 13
            downPuntPct = 44

    End Select

    'Fair catch only on 4th-down punts (original game);
    'otherwise the ount is downed
    If currDown <> 4 Then
        downPuntPct = 100 - oobPuntPct
    End If

    'Quick kicks keep the legacy stat chances,
    'which were mostly accurate to the era
    If puntType = 5 Then
        oobPuntPct = 23
        downPuntPct = 77
    End If

    fairCatchPossible = 0

    If RN0 <= oobPuntPct Or puntType = 1 Then

        'Out-of-bounds (always when punted away from the return man)
        If d100% <= 50 Then
            pbpString$ = "THE BALL GOES OUT-OF-BOUNDS"
        Else
            pbpString$ = "THE KICK SOARS OUT-OF-BOUNDS"
        End If

        If ydLineTeam < 0.1 Then
            pbpString$ = pbpString$ + " AT THE END ZONE"
        Else
            pbpString$ = pbpString$ + " " + SpotPhraseStr$(ydLineTeam, 1)
        End If

        Call PBP

    Else

        If RN0 <= oobPuntPct + downPuntPct Then

            'Downed
            If ydLineTeam <= 1 Then
                yardLineString$ = Str$(1)
            Else
                yardLineString$ = Str$(RoundHalfUp%(ydLineTeam))
            End If

            If ydLine <= 10 Then

                'Inside the 10: the coverage team downs it
                pbpBall = Int(Rnd(1) * 2) + 1
                downTeam = Int(Rnd(1) * 2)
                teamName = Int(Rnd(1) * 2) + 1

                If downTeam = P1 Then
                    If teamName = 1 Then
                        recoverTeam$ = gameTeams$(P1)
                    Else
                        recoverTeam$ = gameMascots$(P1)
                    End If
                Else
                    If teamName = 1 Then
                        recoverTeam$ = gameTeams$(D)
                    Else
                        recoverTeam$ = gameMascots$(D)
                    End If
                End If

                If pbpBall = 1 Then
                    pbpString$ = "THE BALL ROLLS PAST THE RETURNER!"
                    Call PBP
                End If

                RN1 = Int(Rnd(1) * 4) + 1

                Select Case RN1
                    Case 1
                        pbpString$ = "IT IS DOWNED AT THE" + yardLineString$ + " YARD LINE"
                    Case 2
                        pbpString$ = recoverTeam$ + " DOWNS IT AT THE" + yardLineString$ + " YARD LINE"
                    Case 3
                        pbpString$ = "THE BALL IS DOWNED AT THE" + yardLineString$ + " YARD LINE"
                    Case 4
                        pbpString$ = "DOWNED BY " + recoverTeam$ + " ON THE" + yardLineString$ + " YARD LINE"
                End Select

            Else

                'Beyond the 10: the returner lets it go
                Select Case Int(Rnd(1) * 4) + 1
                    Case 1
                        pbpString$ = "IT LANDS IN FRONT OF THE RETURNER...IT'S DOWNED AT THE" + yardLineString$ + " YARD LINE"
                    Case 2
                        pbpString$ = "HE CAN'T GET UNDER IT...THE BALL IS DOWNED AT THE" + yardLineString$ + " YARD LINE"
                    Case 3
                        pbpString$ = "HE LETS IT BOUNCE...IT'S DOWNED AT THE" + yardLineString$ + " YARD LINE"
                    Case 4
                        pbpString$ = "THE COVERAGE IS ON HIM...HE LETS IT GO. DOWNED AT THE" + yardLineString$ + " YARD LINE"
                End Select

            End If

            Call PBP

        Else

            'Fair catch (the text is printed below)
            fairCatchPossible = 1

        End If

    End If

    If ydLineTeam <= 1 Then
        yardLineString$ = Str$(1)
    Else
        yardLineString$ = Str$(RoundHalfUp%(ydLineTeam))
    End If

    If fairCatchPossible = 1 And currDown = 4 Then
        pbpString$ = "A FAIR CATCH IS CALLED AT THE" + yardLineString$ + " YARD LINE"
        Call PBP
    End If

    Call CHANGEPOSS

    If d100% > 1 Or fairCatchPossible = 0 Then
        'Can't have penalty on a fair catch

        If isTouchback = 1 Then
            'Punt ended up in end zone
            Call Touchback(tbLine, 1)
        Else
            'Ball downed instead
            currDown = 1
            ydsToFirst = 10
        End If

    Else

        isPenalty = 1

    End If

    'No return = No yards
    'Important for calculating penalties
    ydsGained = 0

End Sub


'----------------------------------------
'         TAKESAFETY Subroutine
'----------------------------------------
'This subroutine handles ball position,
'variables and Play-by-play for when a
'punter takes a safety voluntarily.
Sub TAKESAFETY ()

    Call AddPossessionTime(P1, 4, 7)

    ydsGained = (ydLine * -1) - 1

    'Rush Att
    gameStatsTeam(P1, 1) = gameStatsTeam(P1, 1) + 1
    'Rush Yds
    gameStatsTeam(P1, 2) = gameStatsTeam(P1, 2) + ydsGained

    rndPbp = Int(Rnd(1) * 3) + 1

    Select Case rndPbp

        Case 1
            pbpString$ = punter$(P1, 0) + " IS HEADED OUT OF THE END ZONE"

        Case 2
            pbpString$ = punter$(P1, 0) + " MAKES HIS WAY TOWARD THE END ZONE"

        Case 3
            pbpString$ = punter$(P1, 0) + " IS GOING TO TAKE A SAFETY ON THIS ONE"

    End Select

    Call PBP

    score(D, quarter) = score(D, quarter) + 2
    score(D, 0) = score(D, 0) + 2

End Sub


'----------------------------------------
'           FINDINT Subroutine
'----------------------------------------
'This subroutine appears to determine
'something related to interceptions.
'Perhaps the player to associate with
'an interception attempt?
Sub FINDINT (defPlayIdx)

    sumInts = 0
    RN0 = Int(Rnd(1) * teamInts(D)) + 1
    currIdx = 0

    'Find player for interception based on contribution
    Do While currIdx <= 9 And RN0 > sumInts

        sumInts = sumInts + playerInts(D, currIdx)

        If RN0 > sumInts Then
            currIdx = currIdx + 1
        End If

    Loop

    'Safety check in case no player was found
    If currIdx > 9 Then

        'Pick first player with interceptions as fallback
        i = 0
        Do While i <= 9 And playerInts(D, i) = 0
            i = i + 1
        Loop

        If i <= 9 Then
            currIdx = i
        Else
            'Ultimate fallback if somehow no one has interceptions
            currIdx = 0
        End If

        Open cfgPath$ + "errlog" For Append As #10
        Print #10, "DATA MISMATCH: teamInts="; teamInts(D); " but sum of playerInts="; sumInts
        Print #10, "Choosing player at index "; currIdx
        Close #10

    End If

    If currIdx <= 9 Then
        defTeam$ = defInts$(D, currIdx)
    End If

    defPlayIdx = currIdx

End Sub


'----------------------------------------
'           YARDAGE Subroutine
'----------------------------------------
'This subroutine I believe is used to
'round off the yardage gained on a play
Sub YARDAGE ()

    ydsGained = ydsGained + (Int(Rnd(1) * 11) - 5) / 10

End Sub


'----------------------------------------
'       PuntReturnYards Subroutine
'----------------------------------------
'This subroutine handles the calculations
'for punt yardage and who receives the
'punt.
Sub PuntReturnYards (catchYardline!)

    ydLine = ydLine + ydsGained

    catchYardline! = 100 - ydLine

    ydLine = catchYardline!

    Call CHANGEPOSS

    Call SetChainMarker

    Call YARDLINE

    RN0 = Int(Rnd(1) * 1000) + 1

    Select Case prYdsPerRet(P1, puntRetIdx)

        Case 1 To 4

            Select Case RN0

                Case 1 To 50
                    '-5 to 0
                    ydsGained = Int((Rnd(1) * 6) - 5)

                Case 51 To 899
                    '-6 to 16
                    ydsGained = Int((Rnd(1) * 14)) + (prYdsPerRet(P1, puntRetIdx) - 3) * 3

                Case 900 To 995
                    If rushBase <> 1 Then
                        '6 to 53
                        ydsGained = Int((Rnd(1) * 39) + 12) + (prYdsPerRet(P1, puntRetIdx) - 3) * 3
                    End If

                Case 993 To 1000
                    '0.8% chance of TD
                    If rushBase <> 1 Then
                        ydsGained = 110
                    End If

            End Select

        Case 5

            Select Case RN0

                Case 1 To 900
                    '90% chance
                    '0 - 24
                    ydsGained = Int((Rnd(1) * 25) + 0)

                Case 901 To 960
                    '7% chance
                    '12 - 50
                    ydsGained = Int((Rnd(1) * 39) + 12)

                Case 961 To 1000
                    '4% chance of TD
                    If rushBase <> 1 Then
                        ydsGained = 110
                    End If

            End Select

        Case Is >= 6

            If RN0 > 925 And rushBase <> 1 Then
                '7.5% chance of TD; was 10%
                ydsGained = 110
            Else
                '95% chance
                '0 to 34
                ydsGained = Int((Rnd(1) * 26)) + (prYdsPerRet(P1, puntRetIdx) - 6) * 3
            End If

    End Select

    Call YARDAGE

    pbpString$ = "THE BALL IS TAKEN BY " + pret$(P1, puntRetIdx) + " " + SpotPhraseStr$(ydLineTeam, 0)
    Call PBP

    startYds = 100 - ydLine
    endYds = startYds - ydsGained
    Call MOVEBALL

End Sub


'----------------------------------------
'       PuntFakeRunPlay Subroutine
'----------------------------------------
'This subroutine handles yardage gains and
'Play-by-Play text for a fake play.
Sub PuntFakeRunPlay (choice)

    Dim successRate(0 To 2)

    'choice
    '0 - SET UP PUNT RETURN"
    '1 - GO FOR THE BLOCK"
    '2 - CALL PUNT-SAFE"

    'Short: 1-5 Yards
    'Medium: 6-15 Yards
    'Long: 16+ Yards

    Select Case ydsToFirst

        Case Is < 6
            'Short Yardage
            successRate(0) = 55
            successRate(1) = 75
            successRate(2) = 45

        Case 6 To 15
            'Medium Yardage
            successRate(0) = 45
            successRate(1) = 55
            successRate(2) = 35

        Case Is > 15
            'Long Yardage
            successRate(0) = 20
            successRate(1) = 25
            successRate(2) = 15

    End Select

    pbpString$ = "IT'S A FAKE!!! THE UPBACK IS RUNNING THE BALL"
    Call PBP

    Call Rolld100(RN0)

    Select Case choice

        Case 0
            'Should be 7-12 yards average
            '-- Current values should average 7 yards overall.
            '   7 yards (normal), 6 yards (block), 3 yards (safe)
            Select Case RN0

                Case 1 To successRate(0)
                    ydsGained = Int(Rnd(1) * 27)

                Case successRate(0) + 1 To 98
                    ydsGained = Int(Rnd(1) * 6) - 2

                Case 99 To 100
                    ydsGained = 100 - ydLine

            End Select

        Case 1
            'Should be 10-15+ yards average
            '-- Current values should average 17 yards overall.
            '   17 yards (normal), 13 yards (block), 8 yards (punt safe)
            Select Case RN0

                Case 1 To successRate(1)
                    ydsGained = Int(Rnd(1) * 21)

                Case successRate(1) + 1 To 95
                    ydsGained = Int(Rnd(1) * 11) - 4

                Case 96 To 100
                    ydsGained = 100 - ydLine

            End Select

        Case 2
            'Should be 5-10 yards average
            '-- Current values should average 3 yards overall.
            '   3 yards (normal), 1.5 yards (block), -1 yards (punt safe)
            Select Case RN0

                Case 1 To successRate(2)
                    ydsGained = Int(Rnd(1) * 21)

                Case successRate(2) + 1 To 99
                    ydsGained = Int(Rnd(1) * 7) - 7

                Case 100
                    ydsGained = 100 - ydLine

            End Select

    End Select

    Call YARDAGE

    playSegment = 1

    startYds = 100 - ydLine
    endYds = startYds - ydsGained
    Call MOVEBALL

    scoreX0 = 10
    playContext = 11

    'Whole-yard gain as the spots show it
    If IsTouchdown(ydLine + ydsGained) Then
        '(a score from inside the 1 counts as 1 yard)
        gainShown = ShownYards%(ydLine, 100 - ydLine)
        If gainShown < 1 Then gainShown = 1
    Else
        gainShown = ShownYards%(ydLine, ydsGained)
    End If

    pbpString$ = "THE UPBACK "

    If gainShown = 0 Then
        pbpString$ = "GAINED NOTHING ON THE FAKE RUN"
    Else
        yardText$ = YardsGainedStr$(Abs(gainShown))
        If gainShown < 0 Then
            pbpString$ = "LOST "
        Else
            pbpString$ = "GAINED "
        End If

        pbpString$ = pbpString$ + yardText$ + YardUnit$(yardText$) + " ON THE FAKE RUN"

    End If

    Call PBP

End Sub


'----------------------------------------
'         CheckFumble Subroutine
'----------------------------------------
'This subroutine calculates if a player
'has fumbled the ball.
Sub CheckFumble (playSitutation, fumbleOnPlay)

    Shared pendingFlag

    fumbleOnPlay = 0

    Call Rolld100(fumbleRoll)

    If checkFumbRev = 1 Then
        checkFumbRev = 0
    End If

    'Home Field Advantage: Fumbles
    '12% difference in takeaways
    'translates to ~0.2% chance per play
    'we will process this is as 1/5 chance of adjusting by 1
    If P1 = gameLoc Then
        'Home: fewer fumbles
        If d100% <= 20 Then fumbleRoll = fumbleRoll + 1
    Else
        'Away: more fumbles
        If d100% <= 20 Then fumbleRoll = fumbleRoll - 1
    End If

    Select Case playSitutation

        Case 0:
            'Run
            fumbleRoll = fumbleRoll - 2

        Case 1:
            'Sack
            '15-20% chance (10X as often)
            fumbleRoll = fumbleRoll - 20

        Case 2:
            'Pass / Scramble
            '** Consider moving rollouts to Case 0
            fumbleRoll = fumbleRoll

        Case 3, 4:
            'Kick / Punt Return
            '3-5% chance (3X as oten)
            fumbleRoll = fumbleRoll - 7

        Case 5:
            'Interception Return
            '5-10% chance (5X as often)
            fumbleRoll = fumbleRoll - 7

    End Select

    'Blast = slightly more secure run
    '1-2% of calls (2X as often)
    If playCall = 1 Then
        fumbleRoll = fumbleRoll + 1
    End If

    'Option
    '3% of calls (3X as often)
    'We've previously checked for fumble on the pitch
    If playCall = 5 Then
        'fumbleRoll = fumbleRoll
    End If

    fumbleRoll = fumbleRoll - climate(5)

    'Off Fumble % + Def Fumble%
    fumbleRating = (leagRat_GAME(P1, 3) + leagRat_GAME(D, 4))

    Select Case fumbleRating

        Case -3, -2:
            fumbleChance = -3

        Case -1 To 0:
            'Value = -2, -1
            fumbleChance = fumbleRating - 1

        Case 1:
            fumbleChance = -3

        Case 2:
            fumbleChance = -4

        Case 3:
            fumbleChance = 1

        Case 4:
            fumbleChance = 2

        Case 5:
            fumbleChance = 0

        Case Is >= 6:
            fumbleChance = -2

    End Select

    Select Case teamYears(P1)

        Case Is <= 1949
            fumbleChance = fumbleChance - 2

        Case 1949 To 1960
            fumbleChance = fumbleChance - 1

        Case 1961 To 1969
            fumbleChance = fumbleChance - 2

        Case 1970 To 1990
            fumbleChance = fumbleChance - 1

        Case 1991 To 1994
            '1991 may not be the earliest year
            'need to test 1981-1990
            fumbleChance = fumbleChance - 3

    End Select

    'fumbPlayType should have a valid (non-zero) value set by
    'the code for play types when a fumble is possible.
    'When set to -1, this means a fumble is not possible
    '(ie, a play ends up out-of-bounds)
    If (fumbleRoll <= fumbleChance And fumbPlayType >= 0) Then
        fumbleOnPlay = 1
    End If

    'Reset for standard play type
    playSitutation = 0

End Sub


'----------------------------------------
'            FLEA Subroutine
'----------------------------------------
'This subroutine handles yardage and the
'Play-by-Play text for a flea flicker.
Sub FLEA (ffChance)

    Shared hasRunFF()

    I1 = qbNumber(P1)

    catchPctSuccess = qbCompPct(P1, qbNumber(P1)) + Int(leagRat_GAME(D, 1)) - 4

    intChance = qbPctInt(P1, qbNumber(P1)) + leagRat_GAME(D, 2) + 5

    Select Case coverage

        Case 7 To 8
            ffPctSuccess = 30

        Case 9 To 10
            ffPctSuccess = 50

        Case 11
            ffPctSuccess = 70

        Case Else
            ffPctSuccess = 5

    End Select

    If d100% <= 25 Then
        ydsGained = Int(Rnd(1) * 50) + 51
    Else
        ydsGained = Int(Rnd(1) * 15) + 35
    End If

    catchYds = Int(Rnd(1) * 16) + 35

    If hasRunFF(P1) = 1 Then

        catchPctSuccess = 3

        'increase chance of INT
        intChance = intChance + 10

        If ffPctSuccess = 5 Then
            ffPctSuccess = 30
        End If

    End If

    hasRunFF(P1) = 1

    pbpString$ = rbacks$(P1, 0) + " TAKES THE HANDOFF"
    Call PBP

    pbpString$ = "HE TOSSES IT BACK TO " + qbacks$(P1, qbNumber(P1)) + " FOR A FLEA FLICKER!!!"
    Call PBP

    I3 = Int(Rnd(1) * 3)

    pbpString$ = wdRec$(P1, I3) + " IS OPEN DOWNFIELD"
    Call PBP

    Call Rolld100(ffChance)

End Sub


'----------------------------------------
'           REVGAIN Subroutine
'----------------------------------------
'This subroutine handles yardage and the
'Play-by-Play text for a reverse play.
Sub REVGAIN ()

    pbpString$ = qbacks$(P1, qbNumber(P1)) + " TAKES THE SNAP"

    pbpString$ = pbpString$ + " AND HANDS OFF TO " + rbacks$(P1, I1) + " ON THE REVERSE!!"
    Call PBP

    Call Rolld100(RN0)

    If hasRunRev(P9) = 0 Then

        Select Case RN0

            Case 1 To 20
                ydsGained = (Int(Rnd(1) * 8) + 5) * -1
                checkFumbRev = 1

            Case 21 To 80
                ydsGained = Int(Rnd(1) * 11)

            Case 81 To 100
                ydsGained = Int(Rnd(1) * 81)

        End Select

    Else
        'Team has already run a reverse
        'Play will be less effective
        Select Case RN0

            Case 1 To 5:
                ydsGained = Int(Rnd(1) * 81)

            Case 6 To 55:
                ydsGained = Int(Rnd(1) * 11)

            Case 56 To 100:
                ydsGained = (Int(Rnd(1) * 8) + 5) * -1
                checkFumbRev = 1

        End Select

    End If

    hasRunRev(P9) = 1

End Sub


'----------------------------------------
'       FGFakeRunPlay Subroutine
'----------------------------------------
'This subroutine handles yardage and the
'Play-by-Play text for a fake run on a
'kicking lineup.
Sub FGFakeRunPlay (choice)

    Select Case ydsToFirst

        Case Is < 6
            'Short Yardage
            passFakeSuccess(1) = 50
            passFakeSuccess(2) = 25

        Case 6 To 15
            'Medium Yardage
            passFakeSuccess(1) = 35
            passFakeSuccess(2) = 15

        Case Is > 15
            'Long Yardage
            passFakeSuccess(1) = 5
            passFakeSuccess(2) = 1

    End Select

    pbpString$ = "IT'S A FAKE!!! THE HOLDER IS RUNNING THE BALL"
    Call PBP

    Call Rolld100(RN0)

    Select Case choice

        Case 1
            'Block

            Select Case RN0

                Case 1 To passFakeSuccess(1):
                    ydsGained = Int(Rnd(1) * 21)

                Case passFakeSuccess(1) + 1 To 95:
                    ydsGained = Int(Rnd(1) * 11) - 4

                Case 96 To 100:
                    ydsGained = 100 - ydLine

            End Select

        Case 2
            'FG Safe

            Select Case RN0

                Case 1 To passFakeSuccess(2):
                    ydsGained = Int(Rnd(1) * 21)

                Case passFakeSuccess(2) + 1 To 99:
                    ydsGained = Int(Rnd(1) * 7) - 7

                Case 100:
                    ydsGained = 100 - ydLine

            End Select

    End Select

    Call YARDAGE

    playSegment = 1

    startYds = 100 - ydLine
    endYds = startYds - ydsGained
    Call MOVEBALL

    scoreX0 = 10
    playContext = 11

    'Whole-yard gain as the spots show it
    If IsTouchdown(ydLine + ydsGained) Then
        '(a score from inside the 1 counts as 1 yard)
        gainShown = ShownYards%(ydLine, 100 - ydLine)
        If gainShown < 1 Then gainShown = 1
    Else
        gainShown = ShownYards%(ydLine, ydsGained)
    End If

    pbpString$ = "THE HOLDER "

    If gainShown = 0 Then
        pbpString$ = pbpString$ + "GAINED NOTHING ON THE FAKE RUN"
    Else
        yardText$ = YardsGainedStr$(Abs(gainShown))
        If gainShown < 0 Then
            pbpString$ = pbpString$ + "LOST "
        Else
            pbpString$ = pbpString$ + "GAINED "
        End If
        
        pbpString$ = pbpString$ + yardText$ + YardUnit$(yardText$) + " ON THE FAKE RUN"
        
    End If

    Call PBP

End Sub


'----------------------------------------
'           HANDOFF Subroutine
'----------------------------------------
'This subroutine handles the Play-by-Play
'text for a run play.
Sub HANDOFF (runnerStatus)

    If d100% <= 25 Then
        Call DisplayDefense
    End If

    pbpString$ = qbacks$(P1, qbNumber(P1)) + " TAKES THE SNAP"

    If playCall = 4 Or playCall = 5 Then

        Call Rolld100(randSide)
        If randSide <= 58 Then
            '58% left
            fieldSide = 1
        Else
            '42% Right
            fieldSide = 0
        End If

        If runnerStatus = 4 Then
            pbpString$ = pbpString$ + " CAN'T FIND ANYONE FOR THE REVERSE AND KEEPS IT"
            Call PBP
        Else

            If rbacks$(P1, I1) = qbacks$(P1, qbNumber(P1)) Then

                pbpString$ = pbpString$ + " AND KEEPS IT ON THE " + playDesc$(chosenPlay)
                Call PBP

            Else

                If runnerStatus = 3 Then
                    'Benched QB w/ receptions, pitch/toss phrasing
                    pbpString$ = pbpString$ + " AND FLIPS IT TO " + rbacks$(P1, I1)
                    Call PBP
                Else

                    If d100% <= 50 Then
                        pbpString$ = pbpString$ + " AND TOSSES OUT TO " + rbacks$(P1, I1)
                    Else
                        pbpString$ = pbpString$ + " AND PITCHES OUT TO " + rbacks$(P1, I1)
                    End If

                    Call PBP

                End If

                pbpString$ = rbacks$(P1, I1) + " GOES AROUND THE " + direction$(fieldSide) + " END"
                Call PBP

            End If

        End If

    Else

        If rbacks$(P1, I1) = qbacks$(P1, qbNumber(P1)) Then
            pbpString$ = pbpString$ + " AND KEEPS IT ON THE " + playDesc$(chosenPlay)
        Else
            If runnerStatus = 3 Then
                'Benched QB w/ receptions; handoff phrasing is unique
                pbpString$ = pbpString$ + " AND SLIPS IT TO " + rbacks$(P1, I1) + " ON THE " + playDesc$(chosenPlay)
            Else
                pbpString$ = pbpString$ + " AND HANDS OFF TO " + rbacks$(P1, I1) + " ON THE " + playDesc$(chosenPlay)
            End If
        End If

        Call PBP

    End If

End Sub


'----------------------------------------
'        DisplayDefense Subroutine
'----------------------------------------
'Outputs current line and coverage that
'was selected by the defense
Sub DisplayDefense

    formationString = Int(Rnd(1) * 3) + 1

    Select Case formationString

        Case 1
            pbpString$ = "THE DEFENSE LINES UP IN "

        Case 2
            pbpString$ = gameTeams$(D) + " LINE UP IN "

        Case 3
            pbpString$ = gameMascots$(D) + " LOOK TO BE IN "

    End Select

    'Display defensive coverage
    If dLine < 11 Then

        Select Case rushEra

            Case 0
                pbpString$ = pbpString$ + defFormation$(dLine)

            Case 1
                pbpString$ = pbpString$ + defFormEraA$(dLine)

            Case 2
                pbpString$ = pbpString$ + defFormEraB$(dLine)

        End Select

        pbpString$ = pbpString$ + " " + passCov$(coverage)

    Else

        If dLine = 11 Then
            pbpString$ = pbpString$ + "NICKEL"
        End If

        If dLine = 12 Then
            pbpString$ = pbpString$ + "PREVENT"
        End If

        If dLine = 13 Then
            pbpString$ = pbpString$ + "JUMBO FORMATION"
        End If

    End If

    Call PBP

End Sub


'----------------------------------------
'          PASSBALL Subroutine
'----------------------------------------
'This subroutine helps setup the stage for
'a pass play, including Play-by-Play text.
'This includes determining who the ball is
'going to and where they might be.
Sub PASSBALL (direction)

    overuseAdj = 0

    I1 = qbNumber(P1)

    'Determine target WR
    Do

        Call Rolld100(recChance)

        If playCall = 13 Then
            'Bias the roll to favor running backs more
            '(0 - 85% cumulative recept contribs)
            recChance = recChance * 0.85
        End If

        If playCall = 12 Or playCall = 15 Then
            'Bias the roll to favor wide receivers more
            '(50+% cumulative recept contribs)
            recChance = recChance * 0.5 + 50
        End If

        qbChosen = 0

        For J = 15 To 10 Step -1
            If recChance <= wrNumRec(P1, J - 10) Then
                I3 = J
            End If
        Next J

        For J = 9 To 0 Step -1
            If recChance <= rbNumRec(P1, J) Then
                I3 = J
            End If
        Next J

        'Look to see if a QB was chosen
        If I3 > 9 Then
            If wdRec$(P1, I3 - 10) = qbacks$(P1, qbNumber(P1)) Then
                qbChosen = 1
            End If
        End If

        If I3 < 10 Then
            If rbacks$(P1, I3) = qbacks$(P1, qbNumber(P1)) Then
                qbChosen = 1
            End If
        End If

    Loop Until qbChosen = 0

    If d100% <= 25 Then
        Call DisplayDefense
    End If

    Call PASSPBP

    If I3 > 9 Then
        'Target WR = wide receiver / tight end
        targetWRName$ = wdRec$(P1, I3 - 10)
    Else
        'Target WR = running back
        targetWRName$ = rbacks$(P1, I3)
    End If

    RN0 = Int(Rnd(1) * 6) + 1

    Select Case RN0
        Case 1: pbpString$ = "HE'S GOT "
        Case 2: pbpString$ = "HE SPOTS "
        Case 3: pbpString$ = "HE'S LOOKING FOR "
        Case 4: pbpString$ = "HE SEES "
        Case 5: pbpString$ = "HE'S SEARCHING FOR "
        Case 6: pbpString$ = "HE FINDS "
    End Select

    Call WHICHRECEIVER

    Call Rolld100(randDir)

    Select Case randDir

        Case 1 To 22:
            'Middle (22%)
            direction = 3

        Case 23 To 60
            'Left/Sideline (38%)
            direction = 2

        Case 61 To 100
            'Right/Downfield (40%)
            direction = 4

    End Select

    ' Add depth variation for passes
    Call Rolld100(depthRoll)
    If depthRoll <= 15 Then
        'Deep (15% of passes)
        direction = 5
    End If
    If depthRoll >= 16 And depthRoll <= 23 Then
        'Wide open (8% of passes)
        direction = 1
    End If

    Select Case direction

        Case 1, 6
            pbpString$ = pbpString$ + " WIDE OPEN"

        Case 2
            pbpString$ = pbpString$ + " ON THE SIDELINE"

        Case 3
            If playCall <> 13 Then
                pbpString$ = pbpString$ + " OVER THE MIDDLE"
            End If

        Case 4
            If playCall <> 13 Then
                pbpString$ = pbpString$ + " DOWNFIELD"
            End If

        Case 5
            If playCall = 12 Or playCall = 15 Then
                pbpString$ = pbpString$ + " DEEP"
            End If

    End Select

    Call PBP

    'pbpString$ = ""

End Sub


'----------------------------------------
'      AdjustCompPct Subroutine
'----------------------------------------
'This subroutine performs adjustments to
'the QB's completion %. It shifts it based
'on the defense's overall rating), ball
'position, play type and wind (windCmpAdj)

'Passes are completed if the random # generated
' is below the sum of all these ratings

Sub AdjustCompPct ()

    'Comp %, adjusted for DEF team's rating
    expCompPct = qbCompPct(P1, I1) + Int(leagRat_GAME(D, 1))

    'Home Field Advantage for Pass Comp %
    If P1 = gameLoc Then
        'Home: +3%
        expCompPct = expCompPct + 3
    Else
        'Away (not Neutral): -3%
        If gameLoc <> 2 Then expCompPct = expCompPct - 3
    End If

    'Adjust for pass type
    passTypeCmpAdj = passCovAdj(1, playCall - 8, coverage)

    windCmpAdj = 0

    'Wind direction NOT in offense's favor
    If climate(0) = D Then

        If (playCall = 11 Or playCall = 14 Or playCall = 16 Or playCall = 17 Or playCall = 18) Then
            'Medium Pass
            windCmpAdj = climate(2)
        End If

        If (playCall = 12 Or playCall = 15) Then
            'Long Pass
            windCmpAdj = climate(3) + climate(6)
        End If

    End If

End Sub


'----------------------------------------
'          SCOREUPD Subroutine
'----------------------------------------
'This subroutine tracks variables related
'to team score and also updates the current
'score in the game.
Sub SCOREUPD ()

    'current "score" of the game
    nbrScores = nbrScores + 1

    scoreTimes(nbrScores) = gameClock!
    scoreQuarters(nbrScores) = quarter

    'Score Team
    If playContext <> 7 Then
        scoringPlays(nbrScores, 1) = P1
    Else
        scoringPlays(nbrScores, 1) = D
    End If

    scoringPlays(nbrScores, 0) = playContext

    'Score Yardage
    Select Case playContext

        Case 3
            'Kick return yards (catch spot)
            scoringPlays(nbrScores, 5) = 100 - kickYL!

        Case 4
            'Punt return yards (catch spot)
            scoringPlays(nbrScores, 5) = 100 - resultLine!

        Case 8
            'Field Goal
            scoringPlays(nbrScores, 5) = FieldGoalDistance%

        Case Else
            'Normal play
            scoringPlays(nbrScores, 5) = 100 - ydLine

    End Select

    If scoringPlays(nbrScores, 5) < 1 Then
        scoringPlays(nbrScores, 5) = 1
    End If

    'Score Player
    If playContext = 5 Or playContext = 12 Then
        scoringPlays(nbrScores, 2) = defPlayer
    Else
        scoringPlays(nbrScores, 2) = I1
    End If

    'Receiver Index
    scoringPlays(nbrScores, 3) = I3

End Sub


'----------------------------------------
'          COMPILER Subroutine
'----------------------------------------
'This subroutine is used to increase team
'and player stats for run or pass plays.
'It seems to be designed to simply let YOU
'send the right parameters and it will do
'the work to increase pass att, yards, etc.
'It was just never used for other types
'of plays.
Sub COMPILER ()

    'There are only 2 values for scoreX0 not in the range below.
    '  0 = change in possession
    '  10 = a run on a fake FG / punt
    If scoreX0 >= 1 And scoreX0 <= 4 Then

        '** Increase Team Stats **
        Select Case scoreX0

            Case 1, 4

                'Pro sacks aren't rushes (college sacks are)
                If scoreX0 = 4 And isSack = 1 And ruleOptType <> 0 Then
                    countAsRush = 0
                Else
                    countAsRush = 1
                End If

                If countAsRush = 1 Then
                    'Team Rush Att
                    gameStatsTeam(P1, 1) = gameStatsTeam(P1, 1) + 1

                    'Team Rush Yds
                    If IsTouchdown(ydsGained + ydLine) Then
                        gameStatsTeam(P1, 2) = gameStatsTeam(P1, 2) + (100 - ydLine)
                    Else
                        gameStatsTeam(P1, 2) = gameStatsTeam(P1, 2) + ydsGained
                    End If
                End If

            Case 2
                'Pass (Incomplete)
                'Increase Team Pass Att
                gameStatsTeam(P1, 3) = gameStatsTeam(P1, 3) + 1

            Case 3
                'Pass (Complete)
                'Increase Team Pass Att
                gameStatsTeam(P1, 3) = gameStatsTeam(P1, 3) + 1
                'Increase Team Pass Comp
                gameStatsTeam(P1, 4) = gameStatsTeam(P1, 4) + 1

                'Team Pass Yds
                If IsTouchdown(ydsGained + ydLine) Then
                    gameStatsTeam(P1, 6) = gameStatsTeam(P1, 6) + (100 - ydLine)
                Else
                    gameStatsTeam(P1, 6) = gameStatsTeam(P1, 6) + ydsGained
                End If

        End Select

        ' ** Increase Player Stats **
        Select Case scoreX0

            Case 1
                'Run play

                'Increase player rush att
                gameStatsPlayer(P1, I1, 0) = gameStatsPlayer(P1, I1, 0) + 1

                If IsTouchdown(ydsGained + ydLine) Then
                    'Increase RB Rush Yards
                    gameStatsPlayer(P1, I1, 1) = gameStatsPlayer(P1, I1, 1) + (100 - ydLine)
                    'Increase RB Rush TDs
                    gameStatsPlayer(P1, I1, 2) = gameStatsPlayer(P1, I1, 2) + 1

                    BG = 100 - ydLine
                    If BG > gameLongRunYds(P1, I1) Then
                        gameLongRunTD$(P1, I1) = "t"
                        gameLongRunYds(P1, I1) = BG
                    End If

                Else
                    'Increase RB Rush Yards
                    gameStatsPlayer(P1, I1, 1) = gameStatsPlayer(P1, I1, 1) + ydsGained
                    If ydsGained > gameLongRunYds(P1, I1) Then
                        gameLongRunTD$(P1, I1) = ""
                        gameLongRunYds(P1, I1) = ydsGained
                    End If

                End If

            Case 2
                'Pass Attempt (Incomplete)
                If halfbackPass = 0 Then
                    'Increase Pass Att
                    gameStatsPlayer(P1, I1, 9) = gameStatsPlayer(P1, I1, 9) + 1
                End If

            Case 3
                'Pass Attempt (Complete)
                If halfbackPass = 0 Then

                    'Increase Pass Att
                    gameStatsPlayer(P1, I1, 9) = gameStatsPlayer(P1, I1, 9) + 1
                    'Increase Pass Comp
                    gameStatsPlayer(P1, I1, 10) = gameStatsPlayer(P1, I1, 10) + 1

                    If IsTouchdown(ydsGained + ydLine) Then
                        'Pass Yards
                        gameStatsPlayer(P1, I1, 12) = gameStatsPlayer(P1, I1, 12) + (100 - ydLine)
                        'Increase Pass TDs
                        gameStatsPlayer(P1, I1, 13) = gameStatsPlayer(P1, I1, 13) + 1
                    Else
                        'Increase Pass Yards
                        gameStatsPlayer(P1, I1, 12) = gameStatsPlayer(P1, I1, 12) + ydsGained
                    End If

                End If

                If I3 > 9 Then

                    If IsTouchdown(ydsGained + ydLine) Then
                        'Increase WR Rec Yds
                        gameStatsPlayer(P1, I3 - 10, 7) = gameStatsPlayer(P1, I3 - 10, 7) + (100 - ydLine)
                        'Increase WR Rec TDs
                        gameStatsPlayer(P1, I3 - 10, 8) = gameStatsPlayer(P1, I3 - 10, 8) + 1
                    Else
                        'Increase WR Rec Yds
                        gameStatsPlayer(P1, I3 - 10, 7) = gameStatsPlayer(P1, I3 - 10, 7) + ydsGained
                    End If

                    'Increase WR Recepts
                    gameStatsPlayer(P1, I3 - 10, 6) = gameStatsPlayer(P1, I3 - 10, 6) + 1

                Else

                    If IsTouchdown(ydsGained + ydLine) Then
                        'Increase RB Rec Yds
                        gameStatsPlayer(P1, I3, 4) = gameStatsPlayer(P1, I3, 4) + (100 - ydLine)
                        'Increase RB Rec TDs
                        gameStatsPlayer(P1, I3, 5) = gameStatsPlayer(P1, I3, 5) + 1
                    Else
                        'Increase RB Rec Yds
                        gameStatsPlayer(P1, I3, 4) = gameStatsPlayer(P1, I3, 4) + ydsGained
                    End If

                    'Increase RB Recepts
                    gameStatsPlayer(P1, I3, 3) = gameStatsPlayer(P1, I3, 3) + 1

                End If

            Case 4
                'Misc. yardage (sack, scramble, QB sneak)
                If isSack = 0 Or (isSack = 1 And ruleOptType = 0) Then

                    'Increase Rush Att
                    gameStatsPlayer(P1, qbNumber(P1) + 10, 0) = gameStatsPlayer(P1, qbNumber(P1) + 10, 0) + 1

                    If IsTouchdown(ydsGained + ydLine) Then
                        'Increase Rush Yds
                        gameStatsPlayer(P1, qbNumber(P1) + 10, 1) = gameStatsPlayer(P1, qbNumber(P1) + 10, 1) + (100 - ydLine)
                        'Increase Rush TDs
                        gameStatsPlayer(P1, qbNumber(P1) + 10, 2) = gameStatsPlayer(P1, qbNumber(P1) + 10, 2) + 1

                    Else
                        'Increase Rush Yds
                        gameStatsPlayer(P1, qbNumber(P1) + 10, 1) = gameStatsPlayer(P1, qbNumber(P1) + 10, 1) + ydsGained

                    End If

                End If

                If isSack = 1 Then
                    'Increase Player Sacks

                    'Increase Team Sacks
                    sackStatsTeam(P1, 0) = sackStatsTeam(P1, 0) + 1
                    'Increase Team Sack Yds
                    sackStatsTeam(P1, 1) = sackStatsTeam(P1, 1) - ydsGained
                    'Increase Player Sacks
                    sackStatsOpp(D, defPlayer, 0) = sackStatsOpp(D, defPlayer, 0) + 1
                    'Increase Player Sack Yds
                    sackStatsOpp(D, defPlayer, 1) = sackStatsOpp(D, defPlayer, 1) - ydsGained
                End If

        End Select

    End If

    If halfbackPass = 1 Then halfbackPass = 0

    scoreX0 = 0

End Sub


'----------------------------------------
'           RUNMENU Subroutine
'----------------------------------------
'This subroutine prints the different
'options for a run play
Sub RUNMENU ()

    Call FRAMEOPTION(12, P1)

    Print "SELECT RUNNING PLAY "; gameTeams$(P1)
    Print
    Locate , 14: Print "1 - BLAST                 9 - GAP SWEEP   "
    Locate , 14: Print "2 - DIVE                 10 - QUICK PITCH "
    Locate , 14: Print "3 - OFF TACKLE           11 - QUICK TRAP  "
    Locate , 14: Print "4 - STRETCH SWEEP        12 - ISOLATION   "
    Locate , 14: Print "5 - OPTION RUN           13 - SPRINT DRAW "
    Locate , 14: Print "6 - DRAW PLAY            14 - OVER THE TOP"
    Locate , 14: Print "7 - LONG TRAP            15 - COUNTER     "
    Locate , 14: Print "8 - QB SNEAK                              "

End Sub


'----------------------------------------
'          PASSMENU Subroutine
'----------------------------------------
'This subroutine prints the different
'options for a pass play
Sub PASSMENU ()

    Call FRAMEOPTION(11, P1)

    Print "SELECT PASS PLAY "; gameTeams$(P1)
    Print
    Locate , 14: Print "1 - 3 STEP DROP           8 - SIDELINE PASS"
    Locate , 14: Print "2 - SHORT PASS            9 - ROLLOUT PASS "
    Locate , 14: Print "3 - MEDIUM PASS          10 - BOOTLEG PASS "
    Locate , 14: Print "4 - LONG PASS            11 - CROSS        "
    Locate , 14: Print "5 - SCREEN PASS          12 - CURL PASS    "
    Locate , 14: Print "6 - MED PLAY ACT PASS    13 - DEEP POST    "
    Locate , 14: Print "7 - LONG PLAY ACT PASS   14 - DEEP CORNER  "

End Sub


'----------------------------------------
'           PASSPBP Subroutine
'----------------------------------------
'This subroutine develops the Play-by-play
'string for pass play.
Sub PASSPBP ()

    defTeam$ = "THE DEFENSE"

    Call Rolld100(RN0)

    If coverage >= 7 Then
        'Defense is blitzing

        Select Case RN0

            Case 1 To 33:
                pbpString$ = "BLITZ IS COMING...!!"
                Call PBP

            Case 34 To 66:
                pbpString$ = "HERE COMES THE BLITZ...!!"
                Call PBP

            Case 67 To 109:
                pbpString$ = "BLITZ IS ON...!!"
                Call PBP

        End Select

        If defSacks(D) = 0 Then
            defTeam$ = gameTeams$(D)
        Else
            defPlayer = GetSackPlayer%
        End If

    End If

    RN0 = Int(Rnd(1) * 15) + 1
    If (coverage >= 7 Or dLine >= 9) Then

        Select Case RN0

            Case 1: pbpString$ = qbacks$(P1, I1) + " HAS TO HURRY"
            Case 2: pbpString$ = qbacks$(P1, I1) + " IS UNDER A HEAVY PASS RUSH"
            Case 3: pbpString$ = qbacks$(P1, I1) + " IS BEING RUSHED"
            Case 4: pbpString$ = qbacks$(P1, I1) + " IS BEING PRESSURED"
            Case 5: pbpString$ = qbacks$(P1, I1) + " FEELS THE HEAT"
            Case 6: pbpString$ = qbacks$(P1, I1) + " IS BEING CHASED"
            Case 7: pbpString$ = qbacks$(P1, I1) + " IS BEING HURRIED"
            Case 8: pbpString$ = qbacks$(P1, I1) + " IS FORCED OUT OF THE POCKET"
            Case 9: pbpString$ = qbacks$(P1, I1) + " IS SCRAMBLING"
            Case 10: pbpString$ = qbacks$(P1, I1) + " IS UNDER THE GUN"
            Case 11: pbpString$ = qbacks$(P1, I1) + "'S POCKET IS COLLAPSING"
            Case 12: pbpString$ = qbacks$(P1, I1) + "'S PROTECTION IS BREAKING DOWN"
            Case 13: pbpString$ = "HERE COMES " + defTeam$
            Case 14: pbpString$ = defTeam$ + " BREAKS THROUGH"
            Case 15: pbpString$ = defTeam$ + " IS COMING THROUGH"

        End Select

    Else

        Select Case playCall

            Case 9, 10
                If RN0 <= 50 Then
                    pbpString$ = qbacks$(P1, I1) + " TAKES THE SNAP AND DROPS BACK...LOOKING SHORT..."
                Else
                    pbpString$ = qbacks$(P1, I1) + " DROPS QUICKLY AND SETS..."
                End If

            Case 11, 16

                Select Case RN0

                    Case 1 To 30: pbpString$ = qbacks$(P1, I1) + " DROPS BACK AND LOOKS..."
                    Case 31 To 40: pbpString$ = qbacks$(P1, I1) + " DROPS BACK...HE'S UNDER PRESSURE..."
                    Case 41 To 60: pbpString$ = qbacks$(P1, I1) + " TO THROW...HAS TIME..."
                    Case 61 To 70: pbpString$ = qbacks$(P1, I1) + " BACK TO PASS...HAS PROTECTION..."
                    Case 71 To 80: pbpString$ = qbacks$(P1, I1) + " DROPS BACK...IS BEING CHASED!!"
                    Case 81 To 100: pbpString$ = qbacks$(P1, I1) + " HAS PLENTY OF TIME TO THROW..."

                End Select

            Case 12
                If RN0 <= 50 Then
                    pbpString$ = qbacks$(P1, I1) + " DROPS BACK...HE WANTS TO GO DEEP"
                Else
                    pbpString$ = qbacks$(P1, I1) + " TAKES A DEEP DROP...HE'S LOOKING LONG"
                End If

            Case 13
                If RN0 <= 50 Then
                    pbpString$ = qbacks$(P1, I1) + " IS DROPPING...BEING CHASED..."
                Else
                    pbpString$ = qbacks$(P1, I1) + " DROPS BACK...HE'S UNDER PRESSURE..."
                End If

            Case 14, 15
                If RN0 <= 50 Then
                    pbpString$ = qbacks$(P1, I1) + " MAKES A GOOD PLAY FAKE..."
                Else
                    pbpString$ = qbacks$(P1, I1) + " FAKES THE GIVE AND WANTS TO THROW IT..."
                End If

            Case 17
                pbpString$ = qbacks$(P1, I1) + " ROLLS OUT..."

            Case 18
                pbpString$ = qbacks$(P1, I1) + " HAS IT ON THE BOOTLEG"

        End Select

    End If

    Call PBP

End Sub


'----------------------------------------
'            SACK Subroutine
'----------------------------------------
'This subroutine develops the Play-by-play
'text for a sack.
Sub SACK ()

    pbpString$ = "BUT HE WON'T BE ABLE TO GET A PASS OFF!"
    Call PBP

    If halfbackPass = 1 Then
        pbpString$ = rbacks$(P1, I1)
    Else
        pbpString$ = qbacks$(P1, I1)
    End If

    RN0 = Int(Rnd(1) * 12) + 1

    Select Case RN0
        Case 1: pbpString$ = pbpString$ + " IS SACKED"
        Case 2: pbpString$ = pbpString$ + " IS NAILED"
        Case 3: pbpString$ = pbpString$ + " IS BURIED"
        Case 4: pbpString$ = pbpString$ + " IS DRILLED"
        Case 5: pbpString$ = pbpString$ + " IS PANCAKED"
        Case 6: pbpString$ = pbpString$ + " IS THROWN"
        Case 7: pbpString$ = pbpString$ + " IS HAMMERED"
        Case 8: pbpString$ = pbpString$ + " IS TACKLED"
        Case 9: pbpString$ = pbpString$ + " IS SWARMED UNDER"
        Case 10: pbpString$ = pbpString$ + " IS LEVELED"
        Case 11: pbpString$ = pbpString$ + " IS FLATTENED"
        Case 12: pbpString$ = pbpString$ + " IS WRAPPED UP"
    End Select

    pbpString$ = pbpString$ + " FOR AN" + Str$(RoundHalfUp%(ydsGained)) + " YARD LOSS"

    '-- No fatigue yards for sack

    'Yardage for sack is negative
    ydsGained = -ydsGained

    defPlayer = GetSackPlayer%

    If defSacks(D) <> 0 Then
        pbpString$ = pbpString$ + " BY " + defSackNames$(D, defPlayer)
    End If

    Call PBP

End Sub


'----------------------------------------
'           QBLINE Subroutine
'----------------------------------------
'This subroutine handles line of scrimmage
'Play-by-Play for when the team or QB
'approaches the line.
Sub QBLINE ()

    qback = 0

    If useRandomQB(P1) = 1 Then
        'Weighted roll against pass-attempt distribution - decides the QB
        'for this entire play (rush or pass), consumed later by PASSBALL
        Call Rolld100(qbChance)
        For J = 3 To 0 Step -1
            If qbChance <= qbNumAtt(P1, J) Then
                qbNumber(P1) = J
            End If
        Next J

        qbContrib = GetQBRushPctGame%(qbacks$(P1, qbNumber(P1)), P1)
        qbMobility(P1) = GetQBMobility%(qbContrib)

        'Rebuild the benched-QB lookup
        For I = 0 To 3
            qbRushIdx(P1, I) = -1
        Next I

        Call BuildQBRushIdx(P1)

    End If

    qback = qbNumber(P1)

    If (currDown = 3 And d100% > 80) Or currDown = 4 Then

        RN0 = Int(Rnd(1) * 10) + 1

        Select Case RN0

            Case 1:
                pbpString$ = gameTeams$(P1) + " COMES UP TO THE LINE"

            Case 2:
                pbpString$ = gameTeams$(P1) + " BREAKS THE HUDDLE TO LINE UP"

            Case 3:
                pbpString$ = "THE " + gameMascots$(P1) + " APPROACH THE LINE OF SCRIMMAGE"

            Case 4:
                pbpString$ = "THE " + gameMascots$(P1) + " LEAVE THE HUDDLE AND LINE UP"

            Case 5:
                pbpString$ = qbacks$(P1, qback) + " CALLS OUT THE SIGNALS"

            Case 6:
                pbpString$ = qbacks$(P1, qback) + " SURVEYS THE DEFENSE"

            Case 7, 8:
                pbpString$ = "HERE IS THE " + downDesc$(currDown) + " DOWN"

                If ydsToFirst >= 1 Then
                    pbpString$ = pbpString$ + " AND" + Str$(RoundHalfUp%(ydsToFirst)) + " YARD PLAY FOR "
                Else
                    pbpString$ = pbpString$ + " PLAY FOR "
                End If

                If RN0 = 7 Then
                    pbpString$ = pbpString$ + gameTeams$(P1)
                Else
                    pbpString$ = pbpString$ + "THE " + gameMascots$(P1)
                End If

            Case 9:
                pbpString$ = qbacks$(P1, qback) + " SETTLES AT THE LINE OF SCRIMMAGE"

            Case 10:
                pbpString$ = gameTeams$(P1) + " LINES UP IN FORMATION"

        End Select

        Call PBP

    End If

End Sub


'----------------------------------------
'            SQUIB Subroutine
'----------------------------------------
'This subroutine handles the yardage AND
'Play-by-Play text for a squib kick
Sub SQUIB ()

    pbpString$ = kicker$(P1, activeKicker(P1)) + " IS PLACING THE BALL ON THE TEE"
    Call PBP

    pbpString$ = gameTeams$(P1) + " LINES UP FOR THE KICKOFF"
    Call PBP

    pbpString$ = "IT'S A SQUIBBER DOWN THE FIELD!"
    Call PBP

    Call CHANGEPOSS

    scoreX0 = 0

    kickYL! = 100 - (ydLine + Int(Rnd(1) * 16) + 29)
    kickYL! = kickYL! + (Int(Rnd(1) * 11) - 5) / 10
    ydLine = kickYL!

    ydsToScore = 100 - ydLine
    Call ShowChainMarker
    Call YARDLINE

    pbpString$ = "KICK TAKEN BY AN UPMAN " + SpotPhraseStr$(kickYL!, 0)
    Call PBP

    ydsGained = Int(Rnd(1) * 7) + 9

    startYds = 100 - ydLine
    endYds = startYds - ydsGained
    Call MOVEBALL

    ydLine = kickYL! + ydsGained

End Sub


'----------------------------------------
'           PUNTPBP Subroutine
'----------------------------------------
'This subroutine creates the Play-by-play
'text for a punt.
Sub PUNTPBP ()

    pbpString$ = punter$(P1, 0) + " TAKES THE SNAP"
    Call PBP

    RN0 = Int(Rnd(1) * 12) + 1

    Select Case RN0
        Case 1: pbpString$ = "HE HITS IT"
        Case 2: pbpString$ = "HE NAILS IT"
        Case 3: pbpString$ = "HE KICKS IT"
        Case 4: pbpString$ = "HE LAUNCHES IT"
        Case 5: pbpString$ = "HE BOOTS IT"
        Case 6: pbpString$ = "HE BOOMS IT"
        Case 7: pbpString$ = "HE HITS ONE"
        Case 8: pbpString$ = "HE NAILS ONE"
        Case 9: pbpString$ = "HE KICKS ONE"
        Case 10: pbpString$ = "HE LAUNCHES ONE"
        Case 11: pbpString$ = "HE BOOTS ONE"
        Case 12: pbpString$ = "HE BOOMS ONE"
    End Select

    Call PBP

    RN0 = Int(Rnd(1) * 6) + 1

    Select Case RN0
        Case 1: pbpString$ = "IT'S A HIGH, SPIRALING KICK"
        Case 2: pbpString$ = "IT'S A HIGH FLOATER"
        Case 3: pbpString$ = "IT'S A HIGH END OVER END KICK"
        Case 4: pbpString$ = "IT'S A LOW, LINE DRIVE"
        Case 5: pbpString$ = "HE GETS IT TO TURN OVER"
        Case 6: pbpString$ = "HE DOESN'T GET IT TO TURN OVER"
    End Select

    Call PBP

End Sub


'----------------------------------------
'           STUFFED Subroutine
'----------------------------------------
'This subroutine generates a Play-by-Play
'for "stuffed" run plays / losses
Sub STUFFED ()

    RN0 = Int(Rnd(1) * 12) + 1

    Select Case RN0
        Case 1: pbpString$ = "HE'S SNOWED UNDER BY A GANG OF TACKLERS"
        Case 2: pbpString$ = "HE MEETS A WALL OF DEFENDERS"
        Case 3: pbpString$ = "HE BOUNCES OFF ONE TACKLER"
        Case 4: pbpString$ = "HE SLIPS AND FALLS"
        Case 5: pbpString$ = "THE HOLE IS CLOSED"
        Case 6: pbpString$ = "HE FIGHTS FOR EXTRA YARDAGE"
        Case 7: pbpString$ = "HE'S STOOD UP!"
        Case 8: pbpString$ = "HIS FEET GO OUT FROM UNDER HIM"
        Case 9: pbpString$ = "HE SLIPS TO THE TURF"
        Case 10: pbpString$ = "DOWN HE GOES!!"
        Case 11: pbpString$ = "HE CAN'T MAKE HIS CUT"
        Case 12: pbpString$ = "HE CAN'T KEEP HIS FOOTING"
    End Select

    Call PBP

End Sub


'----------------------------------------
'          MISSEDFG Subroutine
'----------------------------------------
'This subroutine builds the Play-by-Play
'string for a missed Field Goal.
Sub MISSEDFG

    'direction of kick (right/left)
    fieldSide = Int(Rnd(1) * 2)

    Call Rolld100(RN0)

    Select Case RN0

        Case 1 To 10: pbpString$ = "BAD SNAP! THE KICK IS WAY OFF!"

        Case 11 To 25: pbpString$ = "NO GOOD"

        Case 26 To 50: pbpString$ = "IT SAILS WIDE...NO GOOD"

        Case 51 To 70: pbpString$ = "HE MISSED IT!"

        Case 71 To 85: pbpString$ = "IT HITS THE UPRIGHTS....NO GOOD!"

        Case 86 To 90: pbpString$ = "HE HOOKS IT...NO GOOD!"

        Case 91 To 95:
            If FieldGoalDistance% > 45 Then
                pbpString$ = "IT FALLS SHORT....NO GOOD!"
            Else
                pbpString$ = "IT'S NO GOOD ... OFF TO THE " + direction$(fieldSide)
            End If

        Case 96 To 100: pbpString$ = "IT'S NO GOOD!"

    End Select

    Call PBP

End Sub


'----------------------------------------
'           ITSGOOD Subroutine
'----------------------------------------
'This subroutine builds the Play-by-Play
'string for a made Field Goal.
Sub ITSGOOD

    Call Rolld100(RN0)

    Select Case RN0

        Case 1 To 10:
            pbpString$ = "IT'S GOOD!!!"

        Case 11 To 20:
            pbpString$ = "THE KICK IS GOOD!!!"

        Case 21 To 30:
            pbpString$ = "HE PUTS IT THROUGH THE UPRIGHTS!!!"

        Case 31 To 40:
            pbpString$ = "HE SPLITS THE UPRIGHTS!!!"

        Case 41 To 50:
            pbpString$ = "IT'S GOOD!!!"

        Case 51 To 60:
            pbpString$ = "HE HAMMERS IT THROUGH!!!"

        Case 61 To 70:
            pbpString$ = "RIGHT DOWN THE MIDDLE!!!"

        Case 71 To 80:
            pbpString$ = "IT HAS THE DISTANCE...IT'S GOOD!!!"

        Case 81 To 90:
            pbpString$ = "HE NAILS IT...IT'S GOOD!!!"

        Case 91 To 100:
            pbpString$ = "IT'S GOOD!"

    End Select

    Call PBP

End Sub


'----------------------------------------
'           MISSPAT Subroutine
'----------------------------------------
'This subroutine builds the Play-by-Play
'string for a missed PAT.
Sub MISSPAT

    Call Rolld100(RN0)

    Select Case RN0

        Case 1 To 30:
            pbpString$ = "NO GOOD"

        Case 31 To 50:
            pbpString$ = "HE MISSED IT!"

        Case 51 To 65:
            pbpString$ = "THE KICK SAILS WIDE!!...NO GOOD!"

        Case 66 To 85:
            pbpString$ = "BAD SNAP FROM CENTER!! NO KICK"
            gameStatsPlayer(P1, 6 + activeKicker(P1) * 4, 17) = gameStatsPlayer(P1, 6 + activeKicker(P1) * 4, 17) - 1

        Case 86 To 100:
            pbpString$ = "IT HITS THE UPRIGHTS!!...NO GOOD!"

    End Select

    Call PBP

End Sub


'----------------------------------------
'           MADEPATSubroutine
'----------------------------------------
'This subroutine builds the Play-by-Play
'string for a made PAT.
Sub MADEPAT

    Call Rolld100(RN0)

    Select Case RN0

        Case 1 To 25:
            pbpString$ = "IT'S GOOD!!!"

        Case 26 To 50:
            pbpString$ = "THE KICK IS GOOD!!!"

        Case 51 To 60:
            pbpString$ = "HE PUTS IT THROUGH THE UPRIGHTS!!!"

        Case 61 To 70:
            pbpString$ = "HE SPLITS THE UPRIGHTS!!!"

        Case 71 To 80:
            pbpString$ = "IT'S GOOD!!!"

        Case 81 To 90:
            pbpString$ = "HE HAMMERS IT THROUGH!!!"

        Case 91 To 100:
            pbpString$ = "RIGHT DOWN THE MIDDLE!!!"

    End Select

    Call PBP

End Sub


'----------------------------------------
'        KickoffReturn Subroutine
'----------------------------------------
'This subroutine handles the outcome of
'a regular kickoff, including whether
'or not the kick is returnable
Sub KickoffReturn (fairCatchPossible, kickNotReturned, isPenalty)

    isPenalty = 0

    Call KickoffDistance
    'kickYL! represents yard line where kick lands

    'Store original kicking / return team
    'for turnover / foul purposes
    kickingTeam = P1
    receivingTeam = D

    'Initialize variables tracking ball state
    convState = -2
    endZone = 0

    'Swap defense and offense
    Call CHANGEPOSS

    fairCatchPossible = 0

    Select Case ruleOptType

        Case 0
            'College
            If ruleOptColl <= 10 Then
                fairCatchLine = 20
            Else
                fairCatchLine = 25
            End If

        Case Is >= 1
            'Pro
            If ruleOptPro <= 7 Then
                fairCatchLine = 20
            Else
                fairCatchLine = 25
            End If

    End Select

    If kickYL! <= fairCatchLine Then
        fairCatchPossible = 1
    End If

    '2018+: Newer rules allow fair catch
    If ((ruleOptType > 0 And ruleOptPro >= 8) Or (ruleOptType = 0 And ruleOptColl >= 11)) And fairCatchPossible = 1 Then

        fcChance = 0

        Select Case ruleOptType

            Case 0
                'Touchback rewarded inside the 25
                If kickYL! <= 25 Then
                    fcChance = 7
                Else
                    If teamYears(D) >= 2018 And teamYears <= 2020 Then
                        '2018 - 2020
                        fcChance = 27
                    Else
                        '2021+
                        fcChance = 33
                    End If
                End If

            Case Is >= 1
                'Pro, 2018+
                If ruleOptPro = 8 Then
                    '2018 - 2022
                    'Touchback rewarded
                    fcChance = 12
                Else
                    If ruleOptPro = 9 Then
                        '2023
                        '-- This value needs tested !!!
                        fcChance = 18
                    Else
                        '2024+
                        'Fair catch not allowed
                        fcChance = 0
                    End If

                End If

        End Select

        If d100% <= fcChance Then
            fairCatch = 1
        End If

    End If

    If fairCatch = 1 Then

        ydsToScore = 100 - kickYL!
        Call YARDLINE

        If RN0 = 1 Then
            pbpString$ = kickRet$(P1, kickRetIdx) + " SIGNALS "
        Else
            pbpString$ = kickRet$(P1, kickRetIdx) + " CALLS "
        End If

        If kickYL! < .01 Then

            pbpString$ = kickRet$(P1, kickRetIdx) + "FOR FAIR CATCH IN THE END ZONE"

        Else

            roundedTeamYd = RoundHalfUp%(ydLineTeam)

            If roundedTeamYd <= 1 Then
                yardLineString$ = "1"
            Else
                yardLineString$ = Str$(roundedTeamYd)
            End If

            RN0 = Int(Rnd(1) * 2) + 1

            pbpString$ = pbpString$ + "FOR A FAIR CATCH ON THE " + yardLineString$ + " YARD LINE"

        End If

        Call PBP

        kickNotReturned = 1

        If d100% <= 1 Then
            isPenalty = 1
        End If

        If kickYL! <= 0 Then

            'Kick in end zone
            If isPenalty = 1 Then
                'FC Interf. in End Zone is equivalent to Touchback
                'Actual penalty will be handled later
                ydLine = fairCatchLine
            Else
                Call Touchback(tbLine, 1)
            End If

        Else

            'Newer NFL / NCAA rules reward touchback on fair catch
            If kickYL! <= fairCatchLine And ((ruleOptType = 0 And ruleOptColl >= 11) Or (ruleOptType > 0 And ruleOptPro >= 10)) Then
                Call Touchback(tbLine, 0)
            Else
                ydLine = kickYL!
            End If

        End If

    Else

        If kickYL! <= -9.99 Then

            'Kicked out of endzone - automatic touchback
            Call Touchback(tbLine, 1)
            kickNotReturned = 1

        Else

            scoreX0 = 0

            If kickYL! < .01 Then

                'Kick taken in end zone
                ydLine = 100 - kickYL!
                ydsToScore = ydLine

                Call ShowChainMarker
                Call YARDLINE

                pbpString$ = "KICK TAKEN BY " + kickRet$(P1, kickRetIdx)

                If kickYL! > -1 Then
                    pbpString$ = pbpString$ + " JUST INSIDE THE END ZONE"
                Else
                    pbpString$ = pbpString$ + Str$(Abs(kickYL!)) + " YDS DEEP IN THE END ZONE"
                End If

                Call PBP

                'Computer is receiving?
                'Return it within first 2 yards of endzone
                If IsOffensePC Then

                    If kickYL! < -2 Then
                        returnChoice = 1
                    Else
                        returnChoice = 2
                    End If

                Else

                    pbpString$ = "1-DOWN IT 2-RETURN IT"
                    Call PBP

                    Do
                        I$ = GetKeyPress$
                        returnChoice = Val(I$)
                    Loop Until returnChoice = 1 Or returnChoice = 2

                End If

                If returnChoice = 1 Then

                    'Received in end zone, kneel for touchback
                    Call Touchback(tbLine, 1)
                    kickNotReturned = 1

                Else

                    kickNotReturned = 0

                End If

            Else

                'Kick outside end zone - adjust position
                kickYL! = kickYL! + (Int(Rnd(1) * 11) - 5) / 10
                ydLine = kickYL!

                ydsToScore = 100 - ydLine
                Call ShowChainMarker
                Call YARDLINE

                pbpString$ = "KICK TAKEN BY " + kickRet$(P1, kickRetIdx) + " " + SpotPhraseStr$(kickYL!, 0)
                Call PBP

            End If

        End If

    End If 'Done checking if fair catch

    If kickNotReturned = 1 Then
        'No return = No yards
        'Important for calculating penalties
        ydsGained = 0
    End If

End Sub


'----------------------------------------
'         KickoffLine Subroutine
'----------------------------------------
'This subroutine calculates where to
'place the tee for the kickoff
Sub KickoffLine (applyPenalty, afterSafety)

    If afterSafety = 1 Then

        Select Case teamYears(impactTeam)

            Case Is <= 1911
                ydLine = 25

            Case 1912 To 1920
                ydLine = 20

            Case 1921 To 1925
                ydLine = 30

            Case Is >= 1925
                ydLine = 20

        End Select

    Else

        Select Case ruleOptType

            Case 0
                'College

                Select Case ruleOptColl

                    Case 0 To 4
                        'Pre-1968
                        '1968 - 1980
                        '1981 - 1983
                        '1984 - 1985
                        ydLine = 40

                    Case 5 To 7
                        '1986 - 1990
                        '1991
                        '1992 - 2006
                        ydLine = 35

                    Case 8 To 9
                        '2007
                        '2008 - 2011
                        ydLine = 30

                    Case 10 To 11
                        '2012 - PRESENT
                        ydLine = 35

                End Select

            Case 1
                'NFL
                Select Case ruleOptPro

                    Case 0, 1
                        'Before 1974
                        ydLine = 40

                    Case 2 To 3
                        '1974-1993
                        ydLine = 35

                    Case 4 To 5
                        '1993-2010
                        ydLine = 30

                    Case Is >= 6
                        '2011+
                        ydLine = 35

                End Select

            Case 2, 3, 5
                'AFL, USFL, WLAF
                If ruleOptPro <= 1 Then
                    'Before 1974...AFL
                    ydLine = 40
                Else
                    'USFL / WLAF
                    ydLine = 35
                End If

            Case 4
                'WFL
                ydLine = 30

        End Select

    End If

    'Enforce penalty yardage on kickoff
    If applyPenalty = 1 Then
        ydLine = ydLine + penaltyYds!
        applyPenalty = 0
    End If

    ydsToScore = 100 - ydLine

End Sub


'----------------------------------------
'       KickoffDistance Subroutine
'----------------------------------------
'This subroutine handles the setup for a
'kick off by handling Play-by-Play and
'calculating the kick distance
Sub KickoffDistance ()

    pbpString$ = kicker$(P1, activeKicker(P1)) + " IS PLACING THE BALL ON THE TEE"
    Call PBP

    If d100% <= 50 Then
        pbpString$ = gameTeams$(P1) + " IS LINING UP FOR THE KICKOFF"
    Else
        pbpString$ = "THE " + gameMascots$(P1) + " ARE LINING UP FOR THE KICKOFF"
    End If

    Call PBP

    pbpString$ = "AND THE KICK IS ON ITS WAY"
    Call PBP

    'Return rates sourced from internet
    'https://theathletic.com/4552820/2023/05/25/nfl-kickoff-rules-changes/
    'https://fivethirtyeight.com/features/why-are-we-still-returning-kicks-in-college-football/

    'Determine kickoff yardage based on game "era"
    If ruleOptType = 1 Then

        Select Case ruleOptPro

            Case 0 To 1
                'Prior to 1974, the NFL had a kick line at the 40
                'They had a return rate of 75%
                returnRate = 75

            Case 3
                'In 1974, the NFL moved the kick line to the 35.
                'They had a return rate of 92%
                returnRate = 92

            Case 3
                'Rates from 1978 - 1990 are unknown
                'From 1991-1993, rates were about 76%
                returnRate = 76

            Case 4
                'In 1994, the NFL moved the kick line to the 30.
                'They had a return rate up to 88%
                returnRate = 90

            Case 5
                returnRate = 84

            Case 6
                'In 2011, the NFL moved the kick line to the 35.
                'They also eliminated running starts.
                'Return rates fell to nearly 50%
                returnRate = 51

            Case 7
                returnRate = 42

            Case 8
                returnRate = 40

            Case 9
                '2023 - Last year before dynamic kickoff
                returnRate = 27

            Case 10
                '2024 - First year of dynamic kickoff
                returnRate = 36

            Case 11
                '2025+ - Dynamic kickoff finally taken serious
                returnRate = 79

        End Select

    End If

    If ruleOptType = 0 Then

        Select Case ruleOptColl

            Case 0 To 1
                'Return rates based on NFL,
                'since there is no public data
                'that I have found
                returnRate = 75

            Case 2 To 6
                'Return rates based on NFL,
                'since there is no public data
                'that I have found
                returnRate = 88

            Case 7 To 8
                '1992 - 2007
                returnRate = 60

            Case 9
                '2008 - 2011
                returnRate = 76

            Case 10 To 11
                '2012 - 2017
                returnRate = 58

                'In between here the return rate fell to 51%

            Case 11
                '2018+
                returnRate = 40

        End Select

    End If

    If d100% <= returnRate Then

        If ruleOptType > 0 And ruleOptPro >= 11 Then
            'Dynamic kickoff - most travel 59-61 yards (return zone)
            'Outliers range from 56-64 yards
            'So here we weight our results around a bell curve
            distWeight = 0
            For i = 1 To 12
                distWeight = distWeight + Rnd(1)
            Next i
            kickDistance = Int(distWeight * 4) + 56
        Else
            'Kick travels 55 to 67 yds (returnable)
            kickDistance = Int(Rnd(1) * 13) + 55
        End If
    Else
        'that is, inside the end zone (not returnable)
        'Kick will travel 68 to 75 yds
        kickDistance = Int(Rnd(1) * 8) + 68
    End If

    'Determine where resulting yard line is after kick
    kickYL! = 100 - (ydLine + kickDistance + goalPostAdj)

    If ruleOptType = 0 And ruleOptColl = 0 Then
        'College before 1968
        kickYL! = kickYL! + 10
    End If

    'Adjust kick distance if factoring for wind
    Select Case climate(0)

        Case P1, 2
            'Wind direction favors kicking team for -3 to 3 yards
            kickYL! = kickYL! + Int(Rnd(1) * 7) - 3 + climate(1)

        Case D
            'Wind direction favors return team for 3-6 yards
            kickYL! = kickYL! - Int(Rnd(1) * 7) + 3 - climate(1)

    End Select

    'What is this here for ???
    kickDist = 100 - ydLine - kickYL!

End Sub


'----------------------------------------
'           QBTHROW Subroutine
'----------------------------------------
'This subroutine creates a play-by-play
'string for a QB pass.
Sub QBTHROW ()

    throwPBP = Int(Rnd(1) * 23) + 1

    Select Case throwPBP

        Case 1: pbpString$ = "HE PASSES IT"
        Case 2: pbpString$ = "HE FIRES IT"
        Case 3: pbpString$ = "HE FIRES THE BALL"
        Case 4: pbpString$ = "HE FIRES ONE"
        Case 5: pbpString$ = "HE FIRES A PASS"
        Case 6: pbpString$ = "HE RIFLES IT"
        Case 7: pbpString$ = "HE RIFLES THE BALL"
        Case 8: pbpString$ = "HE RIFLES ONE"
        Case 9: pbpString$ = "HE RIFLES A PASS"
        Case 10: pbpString$ = "HE THROWS"
        Case 11: pbpString$ = "HE TOSSES"
        Case 12: pbpString$ = "HE DRILLS A PASS"
        Case 13: pbpString$ = "HE FLOATS A PASS"
        Case 14: pbpString$ = "HE THREADS IT"
        Case 15: pbpString$ = "HE DRILLS THE BALL"
        Case 16: pbpString$ = "HE UNLOADS THE BALL"
        Case 17: pbpString$ = "HE UNLOADS IT"
        Case 18: pbpString$ = "HE RIPS THE BALL"
        Case 19: pbpString$ = "HE RIPS IT"
        Case 20: pbpString$ = "THROWN ON A LINE"
        Case 21: pbpString$ = "HE DRILLS IT"
        Case 22: pbpString$ = "HE FLINGS IT"
        Case 23: pbpString$ = "HE FIRES A BULLET"

    End Select

    Call PBP

End Sub


'----------------------------------------
'           RUNPBP Subroutine
'----------------------------------------
'This subroutine creates a play-by-play
'string for a run.
Sub RUNPBP ()

    If playCall <> 4 And playCall <> 5 Then

        RN0 = Int(Rnd(1) * 58) + 1

        Select Case RN0
            Case 1: pbpString$ = rbacks$(P1, I1) + " GAINS"
            Case 2: pbpString$ = rbacks$(P1, I1) + " BLASTS AHEAD FOR"
            Case 3: pbpString$ = rbacks$(P1, I1) + " BLASTS THROUGH FOR"
            Case 4: pbpString$ = rbacks$(P1, I1) + " SCOOTS OUT FOR"
            Case 5: pbpString$ = rbacks$(P1, I1) + " BURSTS AHEAD FOR"
            Case 6: pbpString$ = rbacks$(P1, I1) + " BURSTS THROUGH FOR"
            Case 7: pbpString$ = rbacks$(P1, I1) + " PLOWS AHEAD FOR"
            Case 8: pbpString$ = rbacks$(P1, I1) + " PLOWS THROUGH FOR"
            Case 9: pbpString$ = rbacks$(P1, I1) + " DASHES AHEAD FOR"
            Case 10: pbpString$ = rbacks$(P1, I1) + " DASHES OUT FOR"
            Case 11: pbpString$ = rbacks$(P1, I1) + " DRIVES AHEAD FOR"
            Case 12: pbpString$ = rbacks$(P1, I1) + " DRIVES THROUGH FOR"
            Case 13: pbpString$ = rbacks$(P1, I1) + " HAMMERS OUT"
            Case 14: pbpString$ = rbacks$(P1, I1) + " HAMMERS AHEAD FOR"
            Case 15: pbpString$ = rbacks$(P1, I1) + " HAMMERS THROUGH FOR"
            Case 16: pbpString$ = rbacks$(P1, I1) + " PUSHES AHEAD FOR"
            Case 17: pbpString$ = rbacks$(P1, I1) + " PUSHES THROUGH FOR"
            Case 18: pbpString$ = rbacks$(P1, I1) + " DASHES FOR"
            Case 19: pbpString$ = rbacks$(P1, I1) + " DASHES THROUGH FOR"
            Case 20: pbpString$ = rbacks$(P1, I1) + " RUMBLES FOR"
            Case 21: pbpString$ = rbacks$(P1, I1) + " RUMBLES AHEAD FOR"
            Case 22: pbpString$ = rbacks$(P1, I1) + " RUMBLES THROUGH FOR"
            Case 23: pbpString$ = rbacks$(P1, I1) + " SHOVES AHEAD FOR"
            Case 24: pbpString$ = rbacks$(P1, I1) + " SHOVES THROUGH FOR"
            Case 25: pbpString$ = rbacks$(P1, I1) + " DARTS FOR"
            Case 26: pbpString$ = rbacks$(P1, I1) + " DARTS AHEAD FOR"
            Case 27: pbpString$ = rbacks$(P1, I1) + " DARTS THROUGH FOR"
            Case 28: pbpString$ = rbacks$(P1, I1) + " KNIFES AHEAD FOR"
            Case 29: pbpString$ = rbacks$(P1, I1) + " KNIFES THROUGH FOR"
            Case 30: pbpString$ = rbacks$(P1, I1) + " BULLS HIS WAY FOR"
            Case 31: pbpString$ = rbacks$(P1, I1) + " BULLS AHEAD FOR"
            Case 32: pbpString$ = rbacks$(P1, I1) + " BULLS THROUGH FOR"
            Case 33: pbpString$ = rbacks$(P1, I1) + " MUSCLES AHEAD FOR"
            Case 34: pbpString$ = rbacks$(P1, I1) + " MUSCLES THROUGH FOR"
            Case 35: pbpString$ = rbacks$(P1, I1) + " POWERS AHEAD FOR"
            Case 36: pbpString$ = rbacks$(P1, I1) + " POWERS THROUGH FOR"
            Case 37: pbpString$ = rbacks$(P1, I1) + " SPRINTS FOR"
            Case 38: pbpString$ = rbacks$(P1, I1) + " SPRINTS THROUGH FOR"
            Case 39: pbpString$ = rbacks$(P1, I1) + " SPRINTS AHEAD FOR"
            Case 40: pbpString$ = rbacks$(P1, I1) + " DIVES THROUGH FOR"
            Case 41: pbpString$ = rbacks$(P1, I1) + " CHARGES AHEAD FOR"
            Case 42: pbpString$ = rbacks$(P1, I1) + " CHARGES HIS WAY FOR"
            Case 43: pbpString$ = rbacks$(P1, I1) + " CHARGES THROUGH FOR"
            Case 44: pbpString$ = rbacks$(P1, I1) + " SMASHES AHEAD FOR"
            Case 45: pbpString$ = rbacks$(P1, I1) + " SMASHES THROUGH FOR"
            Case 46: pbpString$ = rbacks$(P1, I1) + " BOLTS FOR"
            Case 47: pbpString$ = rbacks$(P1, I1) + " BOLTS AHEAD FOR"
            Case 48: pbpString$ = rbacks$(P1, I1) + " BOLTS THROUGH FOR"
            Case 49: pbpString$ = rbacks$(P1, I1) + " CUTS THROUGH FOR"
            Case 50: pbpString$ = rbacks$(P1, I1) + " WRESTLES FOR"
            Case 51: pbpString$ = rbacks$(P1, I1) + " WRESTLES AHEAD FOR"
            Case 52: pbpString$ = rbacks$(P1, I1) + " WRESTLES THROUGH FOR"
            Case 53: pbpString$ = rbacks$(P1, I1) + " SLICES THROUGH FOR"
            Case 54: pbpString$ = rbacks$(P1, I1) + " SURGES FORWARD FOR"
            Case 55: pbpString$ = rbacks$(P1, I1) + " POWERS FORWARD FOR"
            Case 56: pbpString$ = rbacks$(P1, I1) + " BURSTS FORWARD FOR"
            Case 57: pbpString$ = rbacks$(P1, I1) + " FINDS A HOLE FOR"
            Case 58: pbpString$ = rbacks$(P1, I1) + " HITS THE HOLE FOR"
        End Select

    Else

        'Sweep / Option
        RN0 = Int(Rnd(1) * 24) + 1

        Select Case RN0
            Case 1: pbpString$ = rbacks$(P1, I1) + " GALLOPS AHEAD FOR"
            Case 2: pbpString$ = rbacks$(P1, I1) + " GALLOPS FOR"
            Case 3: pbpString$ = rbacks$(P1, I1) + " BREAKS FREE FOR"
            Case 4: pbpString$ = rbacks$(P1, I1) + " DASHES AHEAD FOR"
            Case 5: pbpString$ = rbacks$(P1, I1) + " DASHES OUT FOR"
            Case 6: pbpString$ = rbacks$(P1, I1) + " DASHES TO THE EDGE FOR"
            Case 7: pbpString$ = rbacks$(P1, I1) + " SCOOTS AHEAD FOR"
            Case 8: pbpString$ = rbacks$(P1, I1) + " SCOOTS OUT FOR"
            Case 9: pbpString$ = rbacks$(P1, I1) + " SCAMPERS FOR"
            Case 10: pbpString$ = rbacks$(P1, I1) + " SCAMPERS AHEAD FOR"
            Case 11: pbpString$ = rbacks$(P1, I1) + " SLIPS OUT FOR"
            Case 12: pbpString$ = rbacks$(P1, I1) + " SLIPS AHEAD FOR"
            Case 13: pbpString$ = rbacks$(P1, I1) + " SLIPS THROUGH FOR"
            Case 14: pbpString$ = rbacks$(P1, I1) + " SKIRTS OUTSIDE FOR"
            Case 15: pbpString$ = rbacks$(P1, I1) + " SKIRTS AHEAD FOR"
            Case 16: pbpString$ = rbacks$(P1, I1) + " SKIRTS TO THE EDGE FOR"
            Case 17: pbpString$ = rbacks$(P1, I1) + " TURNS THE CORNER FOR"
            Case 18: pbpString$ = rbacks$(P1, I1) + " TURNS UPFIELD FOR"
            Case 19: pbpString$ = rbacks$(P1, I1) + " GETS THE CORNER FOR"
            Case 20: pbpString$ = rbacks$(P1, I1) + " GETS UPFIELD FOR"
            Case 21: pbpString$ = rbacks$(P1, I1) + " GETS TO THE EDGE FOR"
            Case 22: pbpString$ = rbacks$(P1, I1) + " TAKES OFF FOR"
            Case 23: pbpString$ = rbacks$(P1, I1) + " SHUFFLES OUT FOR"
            Case 24: pbpString$ = rbacks$(P1, I1) + " SHUFFLES TO THE EDGE FOR"
        End Select

    End If

End Sub


'----------------------------------------
'       PassCompletePBP Subroutine
'----------------------------------------
'This subroutine builds the play-by-play
'text for a pass completion, along with
'udpating variables for position.
Sub PassCompletePBP (direction)

    Dim hasYAC

    hasYAC = 1

    Call QBTHROW

    If fleaFlicker = 0 Then

        Select Case playCall

            Case 9, 10
                'Short Pass
                If avgRecYds < 3 Then
                    catchYds = Int(Rnd(1) * 7) - 2
                Else
                    catchYds = Int(Rnd(1) * 6) + 2
                End If

            Case 13:
                'Screen Pass
                If avgRecYds < 3 Then
                    catchYds = Int(Rnd(1) * 4) - 7
                Else
                    catchYds = (Int(Rnd(1) * 4) + 1) * -1
                End If

            Case 11, 14, 16, 17, 18:
                'Medium / Sideline / Rollout / Fake Pass
                If avgRecYds < 4 Then
                    catchYds = Int(Rnd(1) * 5) + 3
                Else
                    If avgRecYds = 4 Or avgRecYds = 5 Then
                        catchYds = Int(Rnd(1) * 9) + 6
                    Else
                        catchYds = Int(Rnd(1) * 9) + 8
                    End If
                End If

            Case 12, 15
                'Long Pass
                If avgRecYds < 3 Then
                    catchYds = Int(Rnd(1) * 5) + 3
                Else
                    If avgRecYds = 3 Or avgRecYds = 4 Then
                        catchYds = Int(Rnd(1) * 10) + 10
                    Else
                        catchYds = Int(Rnd(1) * 36) + 20
                    End If
                End If

        End Select

    End If

    If catchYds > ydsGained Then
        catchYds = ydsGained
        hasYAC = 0
    End If

    ydsToScore = 100 - ydLine - catchYds
    Call ShowChainMarker
    Call YARDLINE

    If ydsToScore <= 0 Then

        pbpString$ = targetWRName$ + " MAKES THE CATCH IN THE END ZONE!!!"
        Call PBP
        fumbPlayType = -1

    Else

        Call Rolld100(catchContext)

        Select Case playCall

            Case 9, 10
                'Short Pass
                Select Case catchContext

                    Case 1 To 33
                        pbpString$ = targetWRName$ + " HAS THE TOSS OVER THE MIDDLE"

                    Case 34 To 66
                        pbpString$ = targetWRName$ + " CATCHES IT IN THE FLAT"

                    Case 67 To 100
                        pbpString$ = "HE DUMPS IT TO " + targetWRName$

                End Select

            Case 13
                'Screen pass
                Select Case catchContext

                    Case 1 To 33
                        pbpString$ = "HE SCREENS IT TO " + targetWRName$

                    Case 34 To 66
                        pbpString$ = "HE DUMPS THE SCREEN TO " + targetWRName$

                    Case 67 To 199
                        pbpString$ = "HE HAS " + targetWRName$ + " ON THE SCREEN"

                End Select

            Case 11, 14
                'Medium Pass
                Select Case catchContext

                    Case 1 To 33
                        pbpString$ = targetWRName$ + " TAKES IT OVER THE MIDDLE"

                    Case 34 To 66
                        pbpString$ = "HE HAS " + targetWRName$ + " OPEN"

                    Case 67 To 100
                        pbpString$ = "HE COMPLETES IT TO " + targetWRName$

                End Select

            Case 12, 15
                'Long Pass
                Select Case catchContext

                    Case 1 To 20
                        pbpString$ = "HE THROWS IT DEEP TO " + targetWRName$

                    Case 21 To 40
                        pbpString$ = targetWRName$ + " MAKES A LEAPING CATCH"

                    Case 41 To 60
                        pbpString$ = "HE FLOATS IT TO " + targetWRName$

                    Case 61 To 80
                        pbpString$ = targetWRName$ + " SNATCHES IT"

                    Case 81 To 100
                        pbpString$ = targetWRName$ + " CRADLES THE DEEP BALL"

                End Select

            Case 16
                'Sideline pass
                If catchContext <= 50 Then
                    pbpString$ = "HE HAS " + targetWRName$ + " NEAR THE SIDELINE"
                Else
                    pbpString$ = "HE SPOTS " + targetWRName$
                End If

            Case 17, 18
                'Rollout / Fake Pass
                Select Case catchContext

                    Case 1 To 40
                        pbpString$ = "HE HITS " + targetWRName$

                    Case 41 To 80
                        pbpString$ = "HE FIRES IT TO " + targetWRName$

                    Case 81 To 90
                        pbpString$ = "HE LAUNCHES IT TO " + targetWRName$

                    Case 91 To 100
                        pbpString$ = targetWRName$ + " MAKES A GREAT CATCH"

                End Select

        End Select

        If fleaFlicker = 1 Then
            pbpString$ = targetWRName$ + " MAKES A GREAT CATCH"
        End If

        If ydLineTeam < 0.5 Then
            pbpString$ = pbpString$ + " INSIDE THE 1 YARD LINE"
        Else
            roundedYd = RoundHalfUp%(ydLineTeam)
            phraseStr$ = "AT THE" + Str$(roundedYd)
        End If

        Call PBP

        If hasYAC = 1 Then

            'Adjust team position
            startYds = 100 - ydLine - catchYds
            endYds = 100 - ydLine - ydsGained
            Call MOVEBALL

        End If

    End If

End Sub

'----------------------------------------
'       PassYardagePBP Subroutine
'----------------------------------------
'This subroutine builds the play-by-play
'text for reporting the yardage after
'a passing player
Sub PassYardagePBP (yardString$)

    Call Rolld100(yardPBP)

    pbpString$ = ""

    Select Case yardPBP

        Case 1 To 20
            If d100% <= 50 Then
                pbpString$ = gameTeams$(P1) + " PICKS UP "
            Else
                pbpString$ = "THE " + gameMascots$(P1) + " PICK UP "
            End If

            pbpString$ = pbpString$ + yardString$ + YardUnit$(yardString$) + " ON THE PLAY"

        Case 21 To 40
            pbpString$ = "THAT'S A " + yardString$ + " YARDER FOR "
            Call WHICHRECEIVER

        Case 41 To 60
            Call WHICHRECEIVER
            pbpString$ = pbpString$ + " WITH THE " + yardString$ + " YARD GAIN."

        Case 61 To 80
            pbpString$ = "THAT WILL BE A " + yardString$ + " YARD GAIN FOR "

            If d100% <= 50 Then
                pbpString$ = pbpString$ + gameTeams$(P1)
            Else
                pbpString$ = pbpString$ + "THE " + gameMascots$(P1)
            End If

        Case 81 To 100
            pbpString$ = "THAT CATCH BY "
            Call WHICHRECEIVER
            pbpString$ = pbpString$ + " GAINED " + yardString$ + YardUnit$(yardString$)

    End Select

    Call PBP

End Sub


'----------------------------------------
'      ResolvePlayOutcome Subroutine
'----------------------------------------
'This subroutine handles the
Sub ResolvePlayOutcome (resultYdLine!, flag, isLive)

    Shared freePlayYdsGained
    Shared evalYdsToFirst!
    Shared downYds!

    flag = 0

    If deferCompile = 0 Then
        Call COMPILER
    End If

    'No score on play - move spot of ball
    If Not IsTouchdown(resultYdLine!) Then
        ydLine = ydLine + ydsGained
    End If

    If isLive = 1 Then
        freePlayYdsGained = ydsGained
    Else
        freePlayYdsGained = 0
    End If

    downYds! = ydsToFirst
    ydsToFirst = ydsToFirst - ydsGained
    currDown = currDown + 1

    'Check for fumble (run play)
    If playSegment < 4 And fumbPlayType >= 0 Then
        Call CheckFumble(fumbPlayType, ballFumbled)
    Else
        'No fumble after clock stop / out-of-bounds
        ballFumbled = 0
    End If

End Sub



'----------------------------------------
'          Touchback Subroutine
'----------------------------------------
'This subroutine handles a touchback BY
'update the variables for down, YARDLINE
'Also calls Play-by-Play and sets the
'ball position marker.
Sub Touchback (touchbackLine, inEndZone)

    Call CHANGEPOSS

    Select Case ruleOptType

        Case 0
            'College
            Select Case ruleOptColl

                Case 0 To 2, 4 To 9
                    'Before 1984
                    '1985 - 2011
                    touchbackLine = 20

                Case 3
                    '1984 only
                    touchbackLine = 30

                Case 10 To 11
                    '2012 - PRESENT
                    touchbackLine = 25

            End Select

        Case 1
            'NFL
            Select Case ruleOptPro

                Case 0 To 7
                    'Before 2018
                    touchbackLine = 20

                Case 8 To 9
                    '2018 - 2023
                    touchbackLine = 25

                Case Is >= 10
                    '2024 - Present
                    If inEndZone = 1 Then
                        '2025 = 35 yard line ??
                        touchbackLine = 30
                    Else
                        touchbackLine = 25
                    End If

            End Select

        Case 2, 3, 5
            'USFL, AFL, WLAF
            If ruleOptPro < 1 Then
                'Before 1974...AFL
                touchbackLine = 20
            Else
                'USFL / WLAF
                touchbackLine = 20
            End If

        Case 4
            'WFL
            touchbackLine = 20

    End Select

    ydLine = touchbackLine
    ydsToScore = 100 - ydLine

    currDown = 1
    ydsToFirst = 10

    Call CHANGEPOSS

    pbpString$ = "TOUCHBACK"
    Call PBP

    Call WINDEX
    Call CLEARPBP

    Call ShowChainMarker
    Call YARDLINE

    Call StatusBoard

End Sub


'----------------------------------------
'         TouchdownPBP Subroutine
'----------------------------------------
'This subroutine announces a score on a
'play that crosses the end zone
Sub TouchdownPBP ()

    'We have 50/50 chance of seeing the team name or the mascot name
    'IE, TOUCHDOWN!!! 89 SAN FRANCISCO
    '    TOUCHDOWN!!! 49ERS

    pbpString$ = "T O U C H D O W N !!! "

    If d100% <= 50 Then
        pbpString$ = pbpString$ + gameTeams$(P1)
    Else
        pbpString$ = pbpString$ + gameMascots$(P1)
    End If

    Call PBP

End Sub


'----------------------------------------
'        ScoreUndonePBP Subroutine
'----------------------------------------
'This subroutine announces that a play
'won't count on a TD
Sub ScoreUndonePBP

    tdStr = Int(Rnd(1) * 3) + 1

    Select Case tdStr

        Case 1
            pbpString$ = "THIS ONE COULD BE COMING BACK"

        Case 2
            pbpString$ = "THEY MAY WISH THEY COULD TAKE THAT BACK"

        Case 3
            pbpString$ = "THAT SCORE LIKELY WON'T COUNT"

    End Select

    Call PBP

End Sub


'----------------------------------------
'      AddPossessionTime Subroutine
'----------------------------------------
'This subroutine updates the team's time
'of possession for the most recent play.
'The time added is between minSeconds
'and maxSeconds, determined randomly.
Sub AddPossessionTime (teamIdx, minSeconds, maxSeconds)

    secsDelta = maxSeconds - minSeconds
    timeElapsed! = Int(Rnd(1) * (secsDelta + 1)) + minSeconds
    gameClock! = gameClock! - timeElapsed!
    timePoss(teamIdx) = timePoss(teamIdx) + timeElapsed!

End Sub


'----------------------------------------
'          FumblePBP Subroutine
'----------------------------------------
'This subroutine creates the play-by-play
'text for a fumnle
Sub FumblePBP ()

    RN0 = Int(Rnd(1) * 10) + 1

    Select Case RN0

        Case 1:
            pbpString$ = "*** FUMBLE ON THE PLAY!! ***"

        Case 2:
            pbpString$ = "*** LOOSE BALL!! ***"

        Case 3:
            pbpString$ = "*** BALL IS ON THE GROUND!! ***"

        Case 4:
            pbpString$ = "*** BALL IS KNOCKED LOOSE!! ***"

        Case 5 To 8:
            pbpString$ = "*** BALL IS STRIPPED!! ***"

        Case 9:
            pbpString$ = "*** IT'S ANYONE'S BALL !! ***"

        Case 10:
            pbpString$ = "*** FREE BALL !! ***"

    End Select

    Call PBP

End Sub


'----------------------------------------
'       TryForTwoResult Subroutine
'----------------------------------------
'This subroutine makes a generic attempt
'to determine if the attempt at 2PC is
'successfull. It also gives Play-by-Play
'text for the attempt.
Sub TryForTwoResult (convYds)

    '20 = run for 2 pt conv.
    If playType = 1 Then
        scoringPlays(nbrScores, 4) = 20
    End If

    '30 = pass for 2 pt conv.
    If playType = 2 Then
        scoringPlays(nbrScores, 4) = 30
    End If

    'No longer dealing with endzone situation
    pbpString$ = "TRY FOR TWO IS "
    gameStatsTeam(P1, 35) = gameStatsTeam(P1, 35) + 1

    If ydsGained < convYds Then
        convState = 0
        pbpString$ = pbpString$ + "NO GOOD"
        Call PBP
    Else
        convState = 1
        pbpString$ = pbpString$ + "GOOD"
        Call PBP

        score(P1, 0) = score(P1, 0) + 2
        score(P1, quarter) = score(P1, quarter) + 2

        '+1 = conversion good
        scoringPlays(nbrScores, 4) = scoringPlays(nbrScores, 4) + 1

        gameStatsTeam(P1, 36) = gameStatsTeam(P1, 36) + 1

        Call SETSCREEN

    End If

    endZone = 0

End Sub


'----------------------------------------
'           OPTIONS Subroutine
'----------------------------------------
'This subroutine gives you a small menu
'for changing some of the game options
'(such as pbp delay, coaching mode) in
'the middle of game play.
Sub OPTIONS ()

    Shared playMode$()

    Color 15, 0

    Screen , , 0, 0

    Call INFO

    Do

        Color , 0
        Locate 3, 1
        Color 14: Print "(1) ";
        Color 15: Print playMode$(playerOpt)
        Color 14: Print "(2) ";
        Color 15: Print Using "PLAY-BY-PLAY DELAY: #.# "; pbpDelay!
        Print
        Color 14: Print "<ENTER> ";
        Color 15: Print "RETURN TO GAME PLAY"

        Do
            Color 7, 0
            I$ = GetKeyPress$
            I = Val(I$)
        Loop Until I >= 0 And I <= 2

        Select Case I
            Case 1
                playerOpt = playerOpt + 1
                If playerOpt > 3 Then playerOpt = 0
            Case 2
                Locate 4, 23: Input pbpDelay!
        End Select

        ' Determine computer team
        Select Case playerOpt

            Case 1:
                playerMode = 1
                compTeam = 0

            Case 2:
                playerMode = 1
                compTeam = 1

            Case 3:
                playerMode = 2

        End Select

    Loop Until I$ = Chr$(13)

    Screen , , 0, 0

End Sub


'----------------------------------------
'           EVENTS Subroutine
'----------------------------------------
'This subroutine works with another to
'look for any events that meet the limits
'for "special". If found, it will create
'a corresponding "special" box score
Sub EVENTS (specialCount, specialStat)

    Shared eventSettings()

    'Read in existing parameters if there are any
    If _FileExists(cfgPath$ + "EVENTS.BOX") Then

        Open cfgPath$ + "EVENTS.BOX" For Input As #1

        For X = 1 To 13
            Input #1, eventSettings(X)
        Next

        Close #1

        checkSpecial% = 0

        'Score / period conditions for special box score
        If quarter > eventSettings(1) Or _ 
            score(0, 0) > eventSettings(2) Or _ 
            score(1, 0) > eventSettings(2) Or _ 
            score(0, 0) < eventSettings(3) Or _
            score(1, 0) < eventSettings(3) Then
            checkSpecial% = 1
        Else

            I = 0

            Do While I <= 1 And checkSpecial% = 0

                I1 = 0

                Do While I1 <= 9 And checkSpecial% = 0

                    'Player Stat conditions for special box score
                    If gameStatsPlayer(I, I1, 1) > eventSettings(4) Or _ 
                        gameStatsPlayer(I, I1, 2) > eventSettings(5) Or _ 
                        gameStatsPlayer(I, I1, 4) > eventSettings(6) Or _
                        gameStatsPlayer(I, I1, 5) > eventSettings(7) Then
                        checkSpecial% = 1
                    End If

                    I1 = I1 + 1

                Loop

                I = I + 1

            Loop

            If checkSpecial% <> 1 Then

                I = 0

                Do While I <= 1 And checkSpecial% = 0

                    I1 = 0

                    Do While I1 <= 5 And checkSpecial% = 0

                        'Player Stat conditions for special box score
                        If gameStatsPlayer(I, I1, 7) > eventSettings(6) Or _
                            gameStatsPlayer(I, I1, 8) > eventSettings(7) Then
                            checkSpecial% = 1
                        End If

                        I1 = I1 + 1

                    Loop

                    I = I + 1

                Loop

            End If

            If checkSpecial% <> 1 Then

                I = 0

                Do While I <= 1 And checkSpecial% = 0

                    I1 = 0

                    Do While I1 <= 3 And checkSpecial% = 0

                        'Player Stat conditions for special box score
                        If gameStatsPlayer(I, I1, 12) > eventSettings(8) Or _
                            gameStatsPlayer(I, I1, 13) > eventSettings(9) Then
                            checkSpecial% = 1
                        End If

                        I1 = I1 + 1

                    Loop

                    I = I + 1

                Loop

            End If

            If checkSpecial% <> 1 Then

                I = 0

                Do While I <= 1 And checkSpecial% = 0

                    'Stat conditions for special box score
                    If gameStatsPlayer(I, 3, 17) > eventSettings(10) Or _ 
                        gameStatsPlayer(I, 7, 17) > eventSettings(10)Then
                        checkSpecial% = 1
                    End If

                    I = I + 1

                Loop

            End If

        End If

    End If 'Done checking EVENTS.BOX file

    If checkSpecial% = 1 Then
        Call FoundSpecial(specialCount, specialStat)
    End If

End Sub


'----------------------------------------
'        FoundSpecial Subroutine
'----------------------------------------
'This subroutine simply counts how many
'special boxscore files already exist, so
'that it an assign a unique number to the
'boxscore about to be created.
Sub FoundSpecial (specialCount, specialStat)

    'Get count of SPC files to determine
    'number to assign next one
    Spec$ = diskPaths$(1) + "*.BSS"
    'Spec$ = diskPaths$(1) + "*.SPC"
    specialCount = FileCount%(Spec$)
    specialCount = specialCount + 1
    specialStat = 1

End Sub


'----------------------------------------
'          POSTGAME Subroutine
'----------------------------------------
'This subroutine processes everything that
'is necessary after a game is complete.
'It checks for special events, handles a
'prompt for stats, and saving of stats.
'Records in Football are only calculated
'when stats are compiled.
Sub POSTGAME ()

    Shared scheduleFile$

    'Call CheckRecords
    Call EVENTS(specialCount, specialStat)
    gameOver = 1

    Do

        Color 15, 0
        Cls

        Locate 2

        Color 14: Print "(0) ";
        Color 15: Print "STATS TO SCREEN"
        Print

        Color 14: Print "(1) ";
        Color 15: Print "STATS TO PRINTER"
        Print

        Color 14: Print "(2) ";
        Color 15: Print "STATS TO TEXT FILE"

        If (autoPlay = 1 And playerMode = 2) Then
            choice = 2
        Else
            Do
                I$ = GetKeyPress$
                choice = Val(I$)
            Loop Until choice >= 0 And choice <= 2
        End If

        Call BOXOPTIONS(choice)
        Call TICKER

        'Reset option for next call
        If choice <> 0 Then choice = 0

        Color 15, 0
        Cls

        If Not (autoPlay = 1 And playerMode = 2) Then

            Do
                'Using Home Team's color for the box
                Call TEAMBOX(1, 1)
                pbpString$ = "DISPLAY STATS AGAIN? (Y/N)"
                Locate 7, (80 - Len(pbpString$)) / 2
                Print pbpString$
                Color 15, 0
                I$ = GetKeyPress$
            Loop Until UCase$(I$) = "Y" Or UCase$(I$) = "N"

        End If

    Loop Until UCase$(I$) = "N" Or (autoPlay = 1 And playerMode = 2)

    'If we had special events
    If specialStat = 1 Then

        boxName$ = "BOXSCORE" + Mid$(Str$(specialCount), 2, Len(Str$(specialCount))) + ".BSS"

        'Append special events
        Call BOX2SPC(boxName$)

        Call BOX2FILE(2, diskPaths$(1) + boxName$, specialStat)

    End If

    Call SAVESTATS

    gameOver = 0
    specialStat = 0

End Sub


'----------------------------------------
'         BOXOPTIONS Subroutine
'----------------------------------------
'This subroutine takes appropriate action
'for the output of the box file, which
'depends on the choice given to it.

' PARAMETER outputChoice
'    represents menu choice
'       0 = Display on screen
'       1 = Send to printer
'       2 = Save to file

'The option to send to printer will first
'create a temporary file, then loop THROUGH
'it to print each line.
Sub BOXOPTIONS (outputChoice)

    Shared scheduleFile$

    Select Case outputChoice

        Case 0
            Call BOX2SCREEN

        Case 1, 2
            If outputChoice = 1 Then
                'Printer = temporary file
                boxName$ = "TEMPBOX"
            Else
                'File = prompt | auto-create
                If autoPlay <> 1 Then
                    boxName$ = _SaveFileDialog$("Save Boxscore File", diskPaths$(1) + "\Boxscore", "*.BSS", "Special Boxscore File")

                    'Cls
                    'Print "ENTER FILENAME FOR BOXSCORE (NO SPACES OR PERIODS)";
                    'Input boxName$
                    'boxName$ = boxName$ + ".BSS"
                Else
                    'ScheduleName_GameXXX.BS
                    baseFile$ = GetFileBaseName$(scheduleFile$)
                    boxName$ = diskPaths$(1) + baseFile$ + "_GAME" + Mid$(Str$(schedGame(0) + schedGame(2)), 2, Len(Str$(schedGame(0) + schedGame(2)))) + ".BS"
                End If

            End If

            'Includes a special option to send to printer when done
            If boxName$ <> "" Then
                Call BOX2FILE(outputChoice, boxName$, 0)
            End If

    End Select

End Sub


'----------------------------------------
'          BOX2FILE Subroutine
'----------------------------------------
'This subroutine formats the boxscore for
'an output file.

' PARAMETER printChoice
'    choice to print file vs. saving it

'The option to send to printer will first
'create a temporary file, then loop THROUGH
'it to print each line.
Sub BOX2FILE (printChoice, boxName$, hasSpecial)

    Dim fSingle, fAvg0 As Double, fAvg1 As Double

    fSingle = 7

    Shared actualAttendance&

    If hasSpecial = 1 Then
        Open (boxName$) For Append As #1
    Else
        Open (boxName$) For Output As #1
    End If

    If gameLoc = 2 Then
        Print #1, "SITE: NEUTRAL"
    Else
        Print #1, "SITE: "; gameStadium$
    End If

    Print #1, Using "ATTENDANCE: ###,###"; actualAttendance&
    Print #1,

    Print #1, Tab(20); "Q1 Q2 Q3 Q4 ";

    If quarter = 5 Then
        Print #1, "OT ";
    Else
        If quarter > 5 Then
            For X = 5 To quarter
                'OT1, OT2, OT3
                Print #1, Using "OT# "; (X - 4);
            Next X
        End If
    End If

    Print #1, "- GAME"

    'Score summary
    For I = 0 To 1

        Print #1, gameTeams$(I); Tab(20);
        Print #1, Using "## ## ## ## "; score(I, 1), score(I, 2), score(I, 3), score(I, 4);

        If quarter > 4 Then
            For I1 = 5 To quarter
                Print #1, Using "## "; score(I, I1);
            Next
        End If

        Print #1, "- ";
        Print #1, Using "###"; score(I, 0)

    Next I

    Print #1,

    If nbrScores <> 0 Then

        For I = 1 To nbrScores

            Print #1, gameTeams$(scoringPlays(I, 1)); "-";

            TI = scoreTimes(I)
            TI = TI + TI * (TI < 0)
            IR% = Int(TI / 60)
            J = TI - IR% * 60

            Print #1, Tab(17);

            'Minutes
            Print #1, Using "##"; IR%;
            Print #1, ":";

            'Seconds
            If J >= 10 Then
                Print #1, Using "## "; J;
            Else
                Print #1, Using "0#"; J;
            End If

            Print #1, Tab(23);

            If scoreQuarters(I) = 1 Then Print #1, "OF 1ST -";
            If scoreQuarters(I) = 2 Then Print #1, "OF 2ND -";
            If scoreQuarters(I) = 3 Then Print #1, "OF 3RD -";
            If scoreQuarters(I) = 4 Then Print #1, "OF 4TH -";
            If scoreQuarters(I) > 4 Then Print #1, "OF OT"; scoreQuarters(I) - 4; "-";

            If scoringPlays(I, 0) <> 7 Then
                'Score play yardage
                Print #1, RoundHalfUp%(scoringPlays(I, 5));
            End If

            tryPAT = 1

            Select Case scoringPlays(I, 0)

                Case 1
                    Print #1, "RUN BY "; rbacks$(scoringPlays(I, 1), scoringPlays(I, 2))

                Case 2
                    Print #1, "PASS BY "; qbacks$(scoringPlays(I, 1), scoringPlays(I, 2));
                    Print #1, " TO ";
                    If scoringPlays(I, 3) > 9 Then
                        Print #1, wdRec$(scoringPlays(I, 1), scoringPlays(I, 3) - 10)
                    Else
                        Print #1, rbacks$(scoringPlays(I, 1), scoringPlays(I, 3))
                    End If

                Case 3
                    Print #1, "K.O. RETURN BY "; kickRet$(scoringPlays(I, 1), scoringPlays(I, 2))

                Case 4
                    Print #1, "PUNT RETURN BY "; pret$(scoringPlays(I, 1), scoringPlays(I, 2))

                Case 5
                    Print #1, "INTERCEPTION RETURN BY "; defInts$(scoringPlays(I, 1), scoringPlays(I, 2))

                Case 6
                    Print #1, " BLOCKED KICK RECOVERED IN END ZONE"

                Case 7
                    Print #1, " SAFETY"
                    tryPAT = 0

                Case 8
                    Print #1, "FG BY "; kicker$(scoringPlays(I, 1), scoringPlays(I, 2))
                    tryPAT = 0

                Case 9
                    Print #1, "RUN BY "; qbacks$(scoringPlays(I, 1), scoringPlays(I, 2))

                Case 10
                    Print #1, " FUMBLE RETURN "

                Case 11
                    Print #1, "FAKE PUNT", scoringPlays(I, 2)

                Case 12
                    Print #1, "2-PT DEFENSE RETURN BY "; defSackNames$(scoringPlays(I, 1), scoringPlays(I, 2))
                    'defInts$(scoringPlays(I, 1), scoringPlays(I, 2))
                    tryPAT = 0

            End Select

            If tryPAT = 1 Then

                Print #1, Tab(17);
                If scoringPlays(I, 4) = 10 Then Print #1, " (KICK FAILED)"
                If scoringPlays(I, 4) = 11 Then Print #1, " (KICK BY "; kicker$(scoringPlays(I, 1), scoringPlays(I, 6));: Print #1, ")"
                If scoringPlays(I, 4) = 20 Then Print #1, " (RUN FAILED)"
                If scoringPlays(I, 4) = 21 Then Print #1, " (RUN GOOD)"
                If scoringPlays(I, 4) = 30 Then Print #1, " (PASS FAILED)"
                If scoringPlays(I, 4) = 31 Then Print #1, " (PASS GOOD)"

            End If

        Next I

    End If

    Print #1,
    Print #1,

    Print #1, Tab(27); "TEAM STATISTICS"
    TeamHeaderF 1, gameTeams$(0), gameTeams$(1)

    StatRowF 1, "FIRST DOWNS", Fld$(gameStatsTeam(0, 0), fSingle), Fld$(gameStatsTeam(1, 0), fSingle)

    If ruleOptType = 0 Then
        StatRowF 1, "RUSHING YDS", Two$(gameStatsTeam(0, 1), RoundHalfUp%(gameStatsTeam(0, 2))), Two$(gameStatsTeam(1, 1), RoundHalfUp%(gameStatsTeam(1, 2)))
    Else
        StatRowF 1, "RUSHING YDS", Two$(gameStatsTeam(0, 1) - sackStatsTeam(0, 0), RoundHalfUp%(gameStatsTeam(0, 2) + sackStatsTeam(0, 1))), _
                                   Two$(gameStatsTeam(1, 1) - sackStatsTeam(1, 0), RoundHalfUp%(gameStatsTeam(1, 2) + sackStatsTeam(1, 1)))
    End If

    StatRowF 1, "PASSING YDS", Fld$(RoundHalfUp%(gameStatsTeam(0, 6)), fSingle), Fld$(RoundHalfUp%(gameStatsTeam(1, 6)), fSingle)
    StatRowF 1, "TOTAL YDS", Fld$(RoundHalfUp%(gameStatsTeam(0, 6)) + RoundHalfUp%(gameStatsTeam(0, 2)), fSingle), _
                             Fld$(RoundHalfUp%(gameStatsTeam(1, 6)) + RoundHalfUp%(gameStatsTeam(1, 2)), fSingle)

    StatRowF 1, "PASSES", Three$(gameStatsTeam(0, 4), gameStatsTeam(0, 3), gameStatsTeam(0, 5)), _
                          Three$(gameStatsTeam(1, 4), gameStatsTeam(1, 3), gameStatsTeam(1, 5))

    ' Show punts if EITHER team punted; guard divide-by-zero per team
    If gameStatsTeam(0, 7) <> 0 Or gameStatsTeam(1, 7) <> 0 Then
        fAvg0 = 0: fAvg1 = 0
        If gameStatsTeam(0, 7) <> 0 Then fAvg0 = RoundTo1!(gameStatsTeam(0, 8) / gameStatsTeam(0, 7))
        If gameStatsTeam(1, 7) <> 0 Then fAvg1 = RoundTo1!(gameStatsTeam(1, 8) / gameStatsTeam(1, 7))
        StatRowF 1, "PUNTS", Two1$(gameStatsTeam(0, 7), fAvg0), Two1$(gameStatsTeam(1, 7), fAvg1)
    End If

    StatRowF 1, "FUM/LOST", Two$(gameStatsTeam(0, 9), gameStatsTeam(0, 10)), Two$(gameStatsTeam(1, 9), gameStatsTeam(1, 10))
    StatRowF 1, "PENALTIES", Two$(gameStatsTeam(0, 11), RoundHalfUp%(gameStatsTeam(0, 12))), Two$(gameStatsTeam(1, 11), RoundHalfUp%(gameStatsTeam(1, 12)))
    StatRowF 1, "SACKED", Two$(sackStatsTeam(0, 0), RoundHalfUp%(sackStatsTeam(0, 1))), Two$(sackStatsTeam(1, 0), RoundHalfUp%(sackStatsTeam(1, 1)))
    StatRowCF 1, "TIME OF POSSESSION", Clock$(timePoss(0)), Clock$(timePoss(1))
    StatRowF 1, "THIRD DOWN EFF", Two$(thirdDownAtt(0) - thirdDownFail(0), thirdDownAtt(0)), _
                                  Two$(thirdDownAtt(1) - thirdDownFail(1), thirdDownAtt(1))
    Print #1,
    Print #1,

    Print #1, Tab(17); "RUSHING STATISTICS"
    Print #1,
    Call ADDBACKS

    For I = 0 To 1

        Print #1, gameTeams$(I); Tab(19); "TC   YDS   AVG   LG   TD"

        For I1 = 0 To 13

            If gameStatsPlayer(I, I1, 0) <> 0 Then

                If I1 <= 9 Then
                    Print #1, rbacks$(I, I1);
                Else
                    Print #1, qbacks$(I, I1 - 10);
                End If

                Print #1, Tab(18); Using "###  #### ###.#  "; gameStatsPlayer(I, I1, 0), RoundHalfUp%(gameStatsPlayer(I, I1, 1)), RoundHalfUp%(gameStatsPlayer(I, I1, 1)) / gameStatsPlayer(I, I1, 0);

                If I1 <= 9 Then
                    'Long   TD
                    Print #1, Using "###   ##"; gameLongRunYds(I, I1), gameStatsPlayer(I, I1, 2)
                Else
                    'TD
                    Print #1, Using "      ##"; gameStatsPlayer(I, I1, 2)
                End If
            End If

        Next I1

        Print #1,

    Next I

    Print #1, Tab(17); "RECEIVING"

    For I = 0 To 1

        Print #1, gameTeams$(I); Tab(19); "TC    YDS    AVG   LG    TD"

        For I1 = 0 To 5

            If gameStatsPlayer(I, I1, 6) <> 0 Then
                Print #1, wdRec$(I, I1); Tab(19);
                Print #1, Using "##    ###   ##.#  ###    ##"; gameStatsPlayer(I, I1, 6), RoundHalfUp%(gameStatsPlayer(I, I1, 7)), RoundHalfUp%(gameStatsPlayer(I, I1, 7)) / gameStatsPlayer(I, I1, 6), gameLongRec(I, I1 + 10), gameStatsPlayer(I, I1, 8)
            End If

        Next I1

        For I1 = 0 To 9

            If gameStatsPlayer(I, I1, 3) <> 0 Then
                Print #1, rbacks$(I, I1); Tab(19);
                Print #1, Using "##    ###   ##.#  ###    ##"; gameStatsPlayer(I, I1, 3), RoundHalfUp%(gameStatsPlayer(I, I1, 4)), RoundHalfUp%(gameStatsPlayer(I, I1, 4)) / gameStatsPlayer(I, I1, 3), gameLongRec(I, I1), gameStatsPlayer(I, I1, 5)
            End If

        Next I1

        Print #1,

    Next I

    Print #1, Tab(17); "PASSING"

    For I = 0 To 1

        Print #1, gameTeams$(I); Tab(19); "ATT  COM COM %  YDS  Y/A  Y/C  TD  TD%  I    I%  LG"

        For I1 = 0 To 3

            If gameStatsPlayer(I, I1, 9) <> 0 Then

                Print #1, qbacks$(I, I1); Tab(19);
                Print #1, Using "###  ### ###.#  ### ##.# "; gameStatsPlayer(I, I1, 9), gameStatsPlayer(I, I1, 10), gameStatsPlayer(I, I1, 10) / gameStatsPlayer(I, I1, 9) * 100, RoundHalfUp%(gameStatsPlayer(I, I1, 12)), RoundHalfUp%(gameStatsPlayer(I, I1, 12)) / gameStatsPlayer(I, I1, 9);

                If gameStatsPlayer(I, I1, 10) <> 0 Then
                    'Y/C, TD
                    Print #1, Using "##.#  ##"; RoundHalfUp%(gameStatsPlayer(I, I1, 12)) / gameStatsPlayer(I, I1, 10), gameStatsPlayer(I, I1, 13);
                Else
                    'TDs
                    Print #1, Using "      ##"; gameStatsPlayer(I, I1, 13);
                End If

                'TD%, Ints, Int%, Longest
                Print #1, Using "###.# ## ###.# ###"; gameStatsPlayer(I, I1, 13) / gameStatsPlayer(I, I1, 9) * 100, gameStatsPlayer(I, I1, 11), gameStatsPlayer(I, I1, 11) / gameStatsPlayer(I, I1, 9) * 100, gameLongPassYds(I, I1)

            End If

        Next I1

        Print #1,

    Next I

    Print #1, Tab(17); "KICKOFF RETURNS"

    For I = 0 To 1

        Print #1, gameTeams$(I); Tab(19); "KR   YDS   AVG   LG  TD"

        For I1 = 0 To 2
            If gameStatsPlayer(I, I1, 14) <> 0 Then
                Print #1, kickRet$(I, I1); Tab(19);
                Print #1, Using "##  ####  ##.#  ###  ##"; gameStatsPlayer(I, I1, 14), RoundHalfUp%(gameStatsPlayer(I, I1, 15)), RoundHalfUp%(gameStatsPlayer(I, I1, 15)) / gameStatsPlayer(I, I1, 14), gameLongKRYds(I, I1), gameStatsPlayer(I, I1, 16)
            End If
        Next I1

        Print #1,

    Next I

    Print #1,
    Print #1, Tab(17); "PUNT RETURNS"

    For I = 0 To 1

        Print #1, gameTeams$(I); Tab(19); "PR   YDS   AVG   LG  TD"

        For I1 = 3 To 5
            If gameStatsPlayer(I, I1, 14) <> 0 Then
                Print #1, pret$(I, I1 - 3); Tab(19);
                Print #1, Using "##  ####  ##.#  ###  ##"; gameStatsPlayer(I, I1, 14), RoundHalfUp%(gameStatsPlayer(I, I1, 15)), RoundHalfUp%(gameStatsPlayer(I, I1, 15)) / gameStatsPlayer(I, I1, 14), gameLongPRYds(I, I1 - 3), gameStatsPlayer(I, I1, 16)
            End If
        Next I1

        Print #1,

    Next I

    Print #1, Tab(17); "PUNTING"

    For I = 0 To 1

        Print #1, gameTeams$(I); Tab(19); "PNT   AVG  LG  TB  BLK  20"

        If gameStatsTeam(I, 7) <> 0 Then
            Print #1, punter$(I, 0); Tab(19);
            Print #1, Using "###  ##.#  ##  ##   ##  ##  ##  ##.#  ##.#"; gameStatsTeam(I, 7), gameStatsTeam(I, 8) / gameStatsTeam(I, 7), gameStatsTeam(I, 26), gameStatsTeam(I, 27), gameStatsTeam(I, 28), gameStatsTeam(I, 29)
        End If

        Print #1,

    Next I

    Print #1, Tab(17); "KICKING"

    For I = 0 To 1

        Print #1, gameTeams$(I); Tab(19); "EPM EPA   EP% FGM FGA   FG% LG  0-19 20-29 30-39 40-49  50+"

        If gameStatsPlayer(I, 4, 17) <> 0 Or gameStatsPlayer(I, 6, 17) <> 0 Then

            Print #1, kicker$(I, 0); Tab(19);

            If gameStatsPlayer(I, 6, 17) <> 0 Then
                Print #1, Using "### ### ###.# "; gameStatsPlayer(I, 5, 17), gameStatsPlayer(I, 6, 17), gameStatsPlayer(I, 5, 17) / gameStatsPlayer(I, 6, 17) * 100;
            End If

            If gameStatsPlayer(I, 4, 17) = 0 Then
                Print #1,
            Else
                Print #1, Tab(33); Using "### ### ###.# ##  #"; gameStatsPlayer(I, 3, 17), gameStatsPlayer(I, 4, 17), gameStatsPlayer(I, 3, 17) / gameStatsPlayer(I, 4, 17) * 100, gameLongFGAtt(I, 0), playerFGM(I, 0, 0);

                'FG's 0 - 19
                Print #1, "- ";: Print #1, Using "#  #"; playerFGA(I, 0, 0); playerFGM(I, 0, 1);
                'FG's 20 - 29
                Print #1, "- ";: Print #1, Using "#  #"; playerFGA(I, 0, 1); playerFGM(I, 0, 2);
                'FG's 30 - 39
                Print #1, "- ";: Print #1, Using "#  #"; playerFGA(I, 0, 2); playerFGM(I, 0, 3);
                'FG's 40 - 49
                Print #1, "- ";: Print #1, Using "#  #"; playerFGA(I, 0, 3); playerFGM(I, 0, 4);
                'FG's 50+
                Print #1, "- ";: Print #1, Using "#"; playerFGA(I, 0, 4)
            End If

        End If

        If gameStatsPlayer(I, 8, 17) <> 0 Or gameStatsPlayer(I, 10, 17) <> 0 Then

            Print #1, kicker$(I, 1); Tab(19);

            If gameStatsPlayer(I, 10, 17) <> 0 Then
                Print #1, Using "### ### ###.# "; gameStatsPlayer(I, 9, 17), gameStatsPlayer(I, 10, 17), gameStatsPlayer(I, 9, 17) / gameStatsPlayer(I, 10, 17) * 100;
            End If

            If gameStatsPlayer(I, 8, 17) = 0 Then
                Print #1,
            Else
                Print #1, Tab(33); Using "### ### ###.# ##  #"; gameStatsPlayer(I, 7, 17), gameStatsPlayer(I, 8, 17), gameStatsPlayer(I, 7, 17) / gameStatsPlayer(I, 8, 17) * 100, gameLongFGAtt(I, 1), playerFGM(I, 1, 0);

                'FG's 0 - 19
                Print #1, "- ";: Print #1, Using "#  #"; playerFGA(I, 1, 0); playerFGM(I, 1, 1);
                'FG's 20 - 29
                Print #1, "- ";: Print #1, Using "#  #"; playerFGA(I, 1, 1); playerFGM(I, 1, 2);
                'FG's 30 - 39
                Print #1, "- ";: Print #1, Using "#  #"; playerFGA(I, 1, 2); playerFGM(I, 1, 3);
                'FG's 40 - 49
                Print #1, "- ";: Print #1, Using "#  #"; playerFGA(I, 1, 3); playerFGM(I, 1, 4);
                'FG's 50+
                Print #1, "- ";: Print #1, Using "#"; playerFGA(I, 1, 4)
            End If

        End If

        Print #1,

    Next I

    Print #1,
    Print #1, "INTERCEPTIONS"

    For I = 0 To 1:

        Print #1, gameTeams$(I); Tab(16);
        Print #1, "IR   YDS   AVG   LG  TD"

        For I1 = 0 To 9
            If gameInts(I, I1, 0) <> 0 Then
                Print #1, defInts$(I, I1); Tab(16);
                Print #1, Using "##  ####  ##.#  ###  ##"; gameInts(I, I1, 0), RoundHalfUp%(gameInts(I, I1, 1)), RoundHalfUp%(gameInts(I, I1, 1)) / gameInts(I, I1, 0), gameLongInt(I, I1), gameInts(I, I1, 2)
            End If
        Next I1

        Print #1,

    Next I

    Print #1, "SACKS"

    For I = 0 To 1:
        Print #1, gameTeams$(I); Tab(19);
        Print #1, "NO.   YDS LOST"
        For I1 = 0 To 14
            If sackStatsOpp(I, I1, 0) <> 0 Then
                Print #1, defSackNames$(I, I1); Tab(19);
                Print #1, Using " ##       ##"; sackStatsOpp(I, I1, 0), RoundHalfUp%(sackStatsOpp(I, I1, 1))
            End If
        Next I1
        Locate , 1: Print #1,
    Next I

    Close #1

    If printChoice = 1 Then

        Open boxName$ For Input As #2

        Do While Not EOF(2)
            Line Input #2, X$
            LPrint X$
        Loop

        Close #2

        LPrint Chr$(12)

        Kill boxName$

    End If

End Sub


'----------------------------------------
'           BOX2SPC Subroutine
'----------------------------------------
'This subroutine adds any special event
'information to a boxscore file
Sub BOX2SPC (boxName$)

    Open diskPaths$(1) + boxName$ For Output As #1

    Print #1,

    'Output any special events
    Print #1,

    Close #1

End Sub


'----------------------------------------
'         BOX2SCREEN Subroutine
'----------------------------------------
'This subroutine formats the boxscore for
'output to the end user display.
Sub BOX2SCREEN ()

    Shared actualAttendance&

    Color 15, 0

    Cls

    Color 14
    Locate 2, 1
    Print "SITE: ";
    Color 15

    If gameLoc = 2 Then
        Print "NEUTRAL"
    Else
        Print gameStadium$
    End If

    Color 14
    Print "ATTENDANCE: ";
    Color 15
    Print Using "###,###"; actualAttendance&
    Print

    Call ScoreSummary

    If Not (autoPlay = 1 And playerMode = 2) Then
        Locate LAST_ROW, 27
        Color 14
        Print "PRESS ANY KEY TO CONTINUE";
        I$ = GetKeyPress$
    End If

    Call STATS2SCREEN

End Sub


'----------------------------------------
'        ScoreSummary Subroutine
'----------------------------------------
'This subroutine prints a score by period
'for each team.
Sub ScoreSummary

    Locate 5, 20
    Color 14

    'quarter has been increased prior to this call
    'So quarter = 3 represents halftime

    If quarter = 3 Then
        Print "Q1 Q2 ";
    Else
        Print "Q1 Q2 Q3 Q4 ";

        If quarter = 5 Then
            Print "OT ";
        Else
            If quarter > 5 Then
                For X = 5 To quarter
                    'OT1, OT2, OT3
                    Print Using "OT# "; (X - 4);
                Next X
            End If
        End If

    End If

    Print "- GAME"

    For I = 0 To 1:

        Color teamRat_GAME(I, 2), teamRat_GAME(I, 1)
        Print gameTeams$(I);
        Color 15, 0
        Locate , 20

        If quarter = 3 Then
            Print Using "## ## "; score(I, 1), score(I, 2);
        Else

            Print Using "## ## ## ## "; score(I, 1), score(I, 2), score(I, 3), score(I, 4);

            If quarter > 5 Then
                For I1 = 5 To quarter
                    Print Using "## "; score(I, I1);
                Next
            End If

        End If

        Print "- ";

        Print Using "###"; score(I, 0)

    Next I

    Print
    Color 15, 0

    scoreLines = 0
    maxScoreLines = 13 'for page 1

    If nbrScores <> 0 Then

        For I = 1 To nbrScores

            Locate , 1
            Print gameTeams$(scoringPlays(I, 1)); " - ";

            TI = scoreTimes(I)
            TI = TI + TI * (TI < 0)
            IR% = Int(TI / 60)
            J = TI - IR% * 60

            Locate , 17
            Print Using "##.##"; IR% + J / 100;
            Locate , 19: Print ":";

            Locate , 23

            If scoreQuarters(I) = 1 Then Print "OF 1ST -";
            If scoreQuarters(I) = 2 Then Print "OF 2ND -";
            If scoreQuarters(I) = 3 Then Print "OF 3RD -";
            If scoreQuarters(I) = 4 Then Print "OF 4TH -";
            If scoreQuarters(I) = 5 Then Print "OF OVERTIME -";

            If scoringPlays(I, 0) <> 7 Then
                'Score play yardage
                Print RoundHalfUp%(scoringPlays(I, 5));
            End If

            tryPAT = 1

            Select Case scoringPlays(I, 0)

                Case 1
                    Print "RUN BY "; rbacks$(scoringPlays(I, 1), scoringPlays(I, 2))

                Case 2
                    Print "PASS BY "; qbacks$(scoringPlays(I, 1), scoringPlays(I, 2)); " TO ";
                    If scoringPlays(I, 3) > 9 Then
                        Print wdRec$(scoringPlays(I, 1), scoringPlays(I, 3) - 10)
                    Else
                        Print rbacks$(scoringPlays(I, 1), scoringPlays(I, 3))
                    End If

                Case 3
                    Print "K.O. RETURN BY "; kickRet$(scoringPlays(I, 1), scoringPlays(I, 2))

                Case 4
                    Print "PUNT RETURN BY "; pret$(scoringPlays(I, 1), scoringPlays(I, 2))

                Case 5
                    Print "INTERCEPTION RETURN BY "; defInts$(scoringPlays(I, 1), scoringPlays(I, 2))

                Case 6
                    Print " BLOCKED KICK RECOVERED IN END ZONE"

                Case 7
                    Print " SAFETY"
                    tryPAT = 0

                Case 8
                    Print "FG BY "; kicker$(scoringPlays(I, 1), scoringPlays(I, 2))
                    tryPAT = 0

                Case 9
                    Print "RUN BY "; qbacks$(scoringPlays(I, 1), scoringPlays(I, 2))

                Case 10
                    Print " FUMBLE RETURN "

                Case 11
                    Print "FAKE PUNT ", scoringPlays(I, 2)

                Case 12
                    Print "2-PT DEFENSE RETURN BY "; defSackNames$(scoringPlays(I, 1), scoringPlays(I, 2))
                    'defInts$(scoringPlays(I, 1), scoringPlays(I, 2))
                    tryPAT = 0

            End Select

            scoreLines = scoreLines + 1

            If tryPAT = 1 Then

                Locate , 17
                If scoringPlays(I, 4) = 10 Then Print " (KICK FAILED)"
                If scoringPlays(I, 4) = 11 Then Print " (KICK BY "; kicker$(scoringPlays(I, 1), scoringPlays(I, 6));: Print ")"
                If scoringPlays(I, 4) = 20 Then Print " (RUN FAILED)"
                If scoringPlays(I, 4) = 21 Then Print " (RUN GOOD)"
                If scoringPlays(I, 4) = 30 Then Print " (PASS FAILED)"
                If scoringPlays(I, 4) = 31 Then Print " (PASS GOOD)"
                scoreLines = scoreLines + 1

            End If

            If Not (autoPlay = 1 And playerMode = 2) And scoreLines >= maxScoreLines Then
                Locate LAST_ROW, 20
                Color 14
                Print "PRESS ANY KEY FOR MORE SCORE INFORMATION";
                Call GetKeyWhenNoDelay

                Cls
                Locate 2, 27
                Print "SCORE SUMMARY (CONTINUED)"
                Color 15
                Locate 4, 1

                'We can show more lines of scores on pages 2/3
                scoreLines = 0
                maxScoreLines = 18
            End If

        Next I

    End If

End Sub


'----------------------------------------
'        STATS2SCREEN Subroutine
'----------------------------------------
'This subroutine formats the game stats
'for output to the end user display
Sub STATS2SCREEN ()

    Dim singleW
    Dim avg0 As Double, avg1 As Double

    ' width of a single value; right edge matches 3 edge
    singleW = 7

    Screen , , 0, 0

    Color , 1
    Cls

    Call OPTIONBOX(15)
    Locate LAST_ROW, 27: Print "PRESS ANY KEY TO CONTINUE";

    Locate 10, 32

    Print "TEAM STATISTICS"

    Locate , DASH_L + 1 - Len(gameTeams$(0)) \ 2
    Color teamRat_GAME(0, 2), teamRat_GAME(0, 1)
    Print gameTeams$(0);

    Color 0, 7
    Locate , DASH_R + 1 - Len(gameTeams$(1)) \ 2
    Color teamRat_GAME(1, 2), teamRat_GAME(1, 1)
    Print gameTeams$(1)

    Color 0, 7

    StatRow "FIRST DOWNS", Fld$(gameStatsTeam(0, 0), singleW), Fld$(gameStatsTeam(1, 0), singleW)

    If ruleOptType = 0 Then
        StatRow "RUSHING YDS", Two$(gameStatsTeam(0, 1), RoundHalfUp%(gameStatsTeam(0, 2))), Two$(gameStatsTeam(1, 1), RoundHalfUp%(gameStatsTeam(1, 2)))
    Else
        StatRow "RUSHING YDS", Two$(gameStatsTeam(0, 1) - sackStatsTeam(0, 0), RoundHalfUp%(gameStatsTeam(0, 2) + sackStatsTeam(0, 1))), _
                               Two$(gameStatsTeam(1, 1) - sackStatsTeam(1, 0), RoundHalfUp%(gameStatsTeam(1, 2) + sackStatsTeam(1, 1)))
    End If

    StatRow "PASSING YDS", Fld$(RoundHalfUp%(gameStatsTeam(0, 6)), singleW), Fld$(RoundHalfUp%(gameStatsTeam(1, 6)), singleW)
    StatRow "TOTAL YDS", Fld$(RoundHalfUp%(gameStatsTeam(0, 6)) + RoundHalfUp%(gameStatsTeam(0, 2)), singleW), _
                         Fld$(RoundHalfUp%(gameStatsTeam(1, 6)) + RoundHalfUp%(gameStatsTeam(1, 2)), singleW)

    StatRow "PASSES", Three$(gameStatsTeam(0, 4), gameStatsTeam(0, 3), gameStatsTeam(0, 5)), _
                      Three$(gameStatsTeam(1, 4), gameStatsTeam(1, 3), gameStatsTeam(1, 5))

    ' Show punts if EITHER team punted; guard divide-by-zero per team
    If gameStatsTeam(0, 7) <> 0 Or gameStatsTeam(1, 7) <> 0 Then
        avg0 = 0: avg1 = 0
        If gameStatsTeam(0, 7) <> 0 Then avg0 = RoundTo1!(gameStatsTeam(0, 8) / gameStatsTeam(0, 7))
        If gameStatsTeam(1, 7) <> 0 Then avg1 = RoundTo1!(gameStatsTeam(1, 8) / gameStatsTeam(1, 7))
        StatRow "PUNTS", Two1$(gameStatsTeam(0, 7), avg0), Two1$(gameStatsTeam(1, 7), avg1)
    End If

    StatRow "FUM/LOST", Two$(gameStatsTeam(0, 9), gameStatsTeam(0, 10)), Two$(gameStatsTeam(1, 9), gameStatsTeam(1, 10))
    StatRow "PENALTIES", Two$(gameStatsTeam(0, 11), RoundHalfUp%(gameStatsTeam(0, 12))), Two$(gameStatsTeam(1, 11), RoundHalfUp%(gameStatsTeam(1, 12)))
    StatRow "SACKED", Two$(sackStatsTeam(0, 0), RoundHalfUp%(sackStatsTeam(0, 1))), Two$(sackStatsTeam(1, 0), RoundHalfUp%(sackStatsTeam(1, 1)))
    StatRowC "TIME OF POSSESSION", Clock$(timePoss(0)), Clock$(timePoss(1))
    StatRow "THIRD DOWN EFF", Two$(thirdDownAtt(0) - thirdDownFail(0), thirdDownAtt(0)), _
                              Two$(thirdDownAtt(1) - thirdDownFail(1), thirdDownAtt(1))

    Call GetKeyWhenNoDelay

    Call FRAMESTATS(22)
    Locate LAST_ROW, 27
    Print "PRESS ANY KEY TO CONTINUE";

    Locate 2, 32
    Print "RUSHING STATISTICS"
    Print
    Call ADDBACKS

    For I = 0 To 1

        Locate , 20
        Color teamRat_GAME(I, 2), teamRat_GAME(I, 1): Print gameTeams$(I);
        Color 0, 7
        Locate , 36
        Print "TC   YDS   AVG   LG   TD"

        For I1 = 0 To 13

            If gameStatsPlayer(I, I1, 0) <> 0 Then

                Locate , 20
                If I1 <= 9 Then
                    Print rbacks$(I, I1);
                Else
                    Print qbacks$(I, I1 - 10);
                End If

                Locate , 35: Print Using "###  #### ###.#  "; gameStatsPlayer(I, I1, 0), RoundHalfUp%(gameStatsPlayer(I, I1, 1)), RoundHalfUp%(gameStatsPlayer(I, I1, 1)) / gameStatsPlayer(I, I1, 0);

                If I1 <= 9 Then
                    Print Using "###   ##"; gameLongRunYds(I, I1), gameStatsPlayer(I, I1, 2)
                Else
                    Print Using "      ##"; gameStatsPlayer(I, I1, 2)
                End If

            End If

        Next I1

        Print

    Next I

    Call GetKeyWhenNoDelay

    Call FRAMESTATS(22)
    Locate LAST_ROW, 27
    Print "PRESS ANY KEY TO CONTINUE";

    Locate 2, 32
    Print "RECEIVING STATISTICS"
    Print
    nbrPlayers = 0

    For I = 0 To 1

        Locate , 18
        Color teamRat_GAME(I, 2), teamRat_GAME(I, 1): Print gameTeams$(I);: Color 0, 7
        Locate , 36: Print "TC    YDS    AVG   LG    TD"

        For I1 = 0 To 5

            If gameStatsPlayer(I, I1, 6) <> 0 Then

                If (nbrPlayers > 0 And nbrPlayers Mod 16 = 0) Then
                    'Create a 2nd page only when another player needs a row
                    Call GetKeyWhenNoDelay

                    Call FRAMESTATS(22)
                    Locate LAST_ROW, 27
                    Print "PRESS ANY KEY TO CONTINUE";

                    Locate 2, 32
                    Print "RECEIVING STATISTICS"
                    Print

                    Locate , 18
                    Color teamRat_GAME(I, 2), teamRat_GAME(I, 1): Print gameTeams$(I);
                    Color 0, 7
                    Locate , 36: Print "TC    YDS    AVG   LG    TD"
                End If

                Locate , 18
                Print wdRec$(I, I1);
                Locate , 36: Print Using "##    ###   ##.#  ###    ##"; gameStatsPlayer(I, I1, 6), RoundHalfUp%(gameStatsPlayer(I, I1, 7)), RoundHalfUp%(gameStatsPlayer(I, I1, 7)) / gameStatsPlayer(I, I1, 6), gameLongRec(I, I1 + 10), gameStatsPlayer(I, I1, 8)
                nbrPlayers = nbrPlayers + 1

            End If

        Next I1

        For I1 = 0 To 9

            If gameStatsPlayer(I, I1, 3) <> 0 Then

                If (nbrPlayers > 0 And nbrPlayers Mod 16 = 0) Then
                    'Create a 2nd page only when another player needs a row
                    Call GetKeyWhenNoDelay

                    Call FRAMESTATS(22)
                    Locate LAST_ROW, 27
                    Print "PRESS ANY KEY TO CONTINUE";

                    Locate 2, 32
                    Print "RECEIVING STATISTICS"
                    Print

                    Locate , 18
                    Color teamRat_GAME(I, 2), teamRat_GAME(I, 1): Print gameTeams$(I);
                    Color 0, 7
                    Locate , 36: Print "TC    YDS    AVG   LG    TD"
                End If

                Locate , 18
                Print rbacks$(I, I1);
                Locate , 36: Print Using "##    ###   ##.#  ###    ##"; gameStatsPlayer(I, I1, 3), RoundHalfUp%(gameStatsPlayer(I, I1, 4)), RoundHalfUp%(gameStatsPlayer(I, I1, 4)) / gameStatsPlayer(I, I1, 3), gameLongRec(I, I1), gameStatsPlayer(I, I1, 5)
                nbrPlayers = nbrPlayers + 1

            End If

        Next I1

        Print

    Next I

    Call GetKeyWhenNoDelay

    Call FRAMESTATS(22)
    Locate LAST_ROW, 27
    Print "PRESS ANY KEY TO CONTINUE";

    Locate 2, 32
    Print "PASSING STATISTICS"
    Print

    For I = 0 To 1
        Locate , 6
        Color teamRat_GAME(I, 2), teamRat_GAME(I, 1): Print gameTeams$(I);
        Color 0, 7
        Locate , 22: Print "ATT  COM COM %  YDS  Y/A  Y/C  TD  TD%  I    I%  LG"

        For I1 = 0 To 3

            If gameStatsPlayer(I, I1, 9) <> 0 Then

                Locate , 6
                Print qbacks$(I, I1);
                Locate , 22: Print Using "###  ### ###.#  ### ##.# "; gameStatsPlayer(I, I1, 9), gameStatsPlayer(I, I1, 10), gameStatsPlayer(I, I1, 10) / gameStatsPlayer(I, I1, 9) * 100, RoundHalfUp%(gameStatsPlayer(I, I1, 12)), RoundHalfUp%(gameStatsPlayer(I, I1, 12)) / gameStatsPlayer(I, I1, 9);

                If gameStatsPlayer(I, I1, 10) <> 0 Then
                    'Y/C, TD
                    Print Using "##.#  ##"; RoundHalfUp%(gameStatsPlayer(I, I1, 12)) / gameStatsPlayer(I, I1, 10), gameStatsPlayer(I, I1, 13);
                Else
                    Print Using "      ##"; gameStatsPlayer(I, I1, 13);
                End If

                '             TD%, I, I%,   LG
                Print Using "###.# ## ###.# ###"; gameStatsPlayer(I, I1, 13) / gameStatsPlayer(I, I1, 9) * 100, gameStatsPlayer(I, I1, 11), gameStatsPlayer(I, I1, 11) / gameStatsPlayer(I, I1, 9) * 100, gameLongPassYds(I, I1)

            End If

        Next I1

        Print

    Next I

    Call GetKeyWhenNoDelay

    Call FRAMESTATS(22)
    Locate LAST_ROW, 27
    Print "PRESS ANY KEY TO CONTINUE";

    Locate 2, 25
    Print "KICKOFF RETURN STATISTICS"
    Print

    For I = 0 To 1
        Locate , 20
        Color teamRat_GAME(I, 2), teamRat_GAME(I, 1): Print gameTeams$(I);
        Color 0, 7
        Locate , 36: Print "KR   YDS   AVG   LG  TD"

        For I1 = 0 To 2

            If gameStatsPlayer(I, I1, 14) <> 0 Then
                Locate , 20
                Print kickRet$(I, I1);
                Locate , 36
                Print Using "##  ####  ##.#  ###  ##"; gameStatsPlayer(I, I1, 14), RoundHalfUp%(gameStatsPlayer(I, I1, 15)), RoundHalfUp%(gameStatsPlayer(I, I1, 15)) / gameStatsPlayer(I, I1, 14), gameLongKRYds(I, I1), gameStatsPlayer(I, I1, 16)

            End If

        Next I1

        Print
    Next I

    Print
    Locate , 25
    Print "PUNT RETURN STATISTICS"
    Print

    For I = 0 To 1
        Locate , 20
        Color teamRat_GAME(I, 2), teamRat_GAME(I, 1): Print gameTeams$(I);
        Color 0, 7
        Locate , 36: Print "PR   YDS   AVG   LG  TD"

        For I1 = 3 To 5
            If gameStatsPlayer(I, I1, 14) <> 0 Then
                Locate , 20
                Print pret$(I, I1 - 3);
                Locate , 36
                Print Using "##  ####  ##.#  ###  ##"; gameStatsPlayer(I, I1, 14), RoundHalfUp%(gameStatsPlayer(I, I1, 15)), RoundHalfUp%(gameStatsPlayer(I, I1, 15)) / gameStatsPlayer(I, I1, 14), gameLongPRYds(I, I1 - 3), gameStatsPlayer(I, I1, 16)
            End If
        Next I1

        Print
    Next I

    Call GetKeyWhenNoDelay

    Call FRAMESTATS(22)
    Locate LAST_ROW, 27
    Print "PRESS ANY KEY TO CONTINUE";

    Locate 2, 29
    Print "PUNTING STATISTICS"
    Print

    For I = 0 To 1
        Locate , 10
        Color teamRat_GAME(I, 2), teamRat_GAME(I, 1)
        Print gameTeams$(I);: Color 0, 7
        Locate , 26: Print "PNT   AVG  LG  TB  BLK  20"

        If gameStatsTeam(I, 7) <> 0 Then
            Locate , 10
            Print punter$(I, 0);
            Locate , 26
            Print Using "###  ##.#  ##  ##   ##  ##  ##  ##.#  ##.#"; gameStatsTeam(I, 7), gameStatsTeam(I, 8) / gameStatsTeam(I, 7), gameStatsTeam(I, 26), gameStatsTeam(I, 27), gameStatsTeam(I, 28), gameStatsTeam(I, 29)
        End If

        Print
    Next I

    Print
    Locate , 29
    Print "KICKING STATISTICS"
    Print

    For I = 0 To 1

        Locate , 3
        Color teamRat_GAME(I, 2), teamRat_GAME(I, 1): Print gameTeams$(I);: Color 0, 7
        Locate , 18: Print "EPM EPA   EP% FGM FGA   FG% LG  0-19 20-29 30-39 40-49  50+"

        If gameStatsPlayer(I, 4, 17) <> 0 Or gameStatsPlayer(I, 6, 17) <> 0 Then
            Locate , 3
            Print kicker$(I, 0);
            Locate , 18

            If gameStatsPlayer(I, 6, 17) <> 0 Then
                Print Using "### ### ###.# "; gameStatsPlayer(I, 5, 17), gameStatsPlayer(I, 6, 17), gameStatsPlayer(I, 5, 17) / gameStatsPlayer(I, 6, 17) * 100;
            End If

            If gameStatsPlayer(I, 4, 17) = 0 Then
                Print
            Else
                Locate , 32
                Print Using "### ### ###.# ##  #"; gameStatsPlayer(I, 3, 17), gameStatsPlayer(I, 4, 17), gameStatsPlayer(I, 3, 17) / gameStatsPlayer(I, 4, 17) * 100, gameLongFGAtt(I, 0), playerFGM(I, 0, 0);

                'FG's 0 - 19
                Print "- ";: Print Using "#  #"; playerFGA(I, 0, 0); playerFGM(I, 0, 1);
                'FG's 20 - 29
                Print "- ";: Print Using "#  #"; playerFGA(I, 0, 1); playerFGM(I, 0, 2);
                'FG's 30 - 39
                Print "- ";: Print Using "#  #"; playerFGA(I, 0, 2); playerFGM(I, 0, 3);
                'FG's 40 - 49
                Print "- ";: Print Using "#  #"; playerFGA(I, 0, 3); playerFGM(I, 0, 4);
                'FG's 50+
                Print "- ";: Print Using "#"; playerFGA(I, 0, 4)
            End If

        End If

        If gameStatsPlayer(I, 8, 17) <> 0 Or gameStatsPlayer(I, 10, 17) <> 0 Then

            Locate , 3
            Print kicker$(I, 1);
            Locate , 18

            If gameStatsPlayer(I, 10, 17) <> 0 Then
                Print Using "### ### ###.# "; gameStatsPlayer(I, 9, 17), gameStatsPlayer(I, 10, 17), gameStatsPlayer(I, 9, 17) / gameStatsPlayer(I, 10, 17) * 100;
            End If

            If gameStatsPlayer(I, 8, 17) = 0 Then
                Print
            Else

                Locate , 32
                Print Using "### ### ###.# ##  #"; gameStatsPlayer(I, 7, 17), gameStatsPlayer(I, 8, 17), gameStatsPlayer(I, 7, 17) / gameStatsPlayer(I, 8, 17) * 100, gameLongFGAtt(I, 1), playerFGM(I, 1, 0);

                'FG's 0 - 19
                Print "- ";: Print Using "#  #"; playerFGA(I, 1, 0); playerFGM(I, 1, 1);
                'FG's 20 - 29
                Print "- ";: Print Using "#  #"; playerFGA(I, 1, 1); playerFGM(I, 1, 2);
                'FG's 30 - 39
                Print "- ";: Print Using "#  #"; playerFGA(I, 1, 2); playerFGM(I, 1, 3);
                'FG's 40 - 49
                Print "- ";: Print Using "#  #"; playerFGA(I, 1, 3); playerFGM(I, 1, 4);
                'FG's 50+
                Print "- ";: Print Using "#"; playerFGA(I, 1, 4)

            End If

        End If

        Print

    Next I

    Call GetKeyWhenNoDelay
    Screen , , 0, 0

    Call FRAMESTATS(22)
    Locate LAST_ROW, 27
    Print "PRESS ANY KEY TO CONTINUE";

    Locate 2, 35
    Print "INTERCEPTIONS"
    Print

    For I = 0 To 1:
        Locate , 20
        Color teamRat_GAME(I, 2), teamRat_GAME(I, 1): Print gameTeams$(I);
        Color 0, 7
        Locate , 36
        Print "IR   YDS   AVG   LG  TD"

        For I1 = 0 To 9
            If gameInts(I, I1, 0) <> 0 Then
                Locate , 20: Print defInts$(I, I1);
                Locate , 36: Print Using "##  ####  ##.#  ###  ##"; gameInts(I, I1, 0), RoundHalfUp%(gameInts(I, I1, 1)), RoundHalfUp%(gameInts(I, I1, 1)) / gameInts(I, I1, 0), gameLongInt(I, I1), gameInts(I, I1, 2)
            End If
        Next I1

        Locate , 1: Print

    Next I

    Call GetKeyWhenNoDelay
    Screen , , 0, 0

    Call FRAMESTATS(22)
    Locate LAST_ROW, 27
    Print "PRESS ANY KEY TO CONTINUE";

    Locate 2, 39
    Print "SACKS"
    Print

    For I = 0 To 1
        Locate , 25
        Color teamRat_GAME(I, 2), teamRat_GAME(I, 1): Print gameTeams$(I);: Color 0, 7

        Locate , 41
        Print "NO.   YDS LOST"

        For I1 = 0 To 14
            If sackStatsOpp(I, I1, 0) <> 0 Then
                Locate , 25: Print defSackNames$(I, I1);
                Locate , 41: Print Using " ##       ##"; sackStatsOpp(I, I1, 0), RoundHalfUp%(sackStatsOpp(I, I1, 1))
            End If
        Next I1

        Locate , 1
        Print

    Next I

    Call GetKeyWhenNoDelay

End Sub


'----------------------------------------
'          SAVESTATS Subroutine
'----------------------------------------
'This subroutine prompts the user in ORDER
'to determine which teams to save satts For
'(autoplay will always save both teams).
'It also updates the GAME82 progress file,
'since at this point only can the game be
'considered fully complete.
Sub SAVESTATS ()

    Shared scheduleFile$

    Cls

    If autoPlay <> 1 Then

        Do
            Call TEAMBOX(1, 1)
            pbpString$ = "SAVE STATISTICS? (Y/N)"
            Locate , (80 - Len(pbpString$)) / 2
            Print pbpString$
            Color 15, 0

            I$ = GetKeyPress$
        Loop Until UCase$(I$) = "Y" Or UCase$(I$) = "N"

    End If

    If UCase$(I$) = "Y" Or autoPlay = 1 Then

        Cls

        ' Update schedule, ticker, etc.
        'If autoPlay = 1 Then
        If _FileExists(cfgPath$ + "GAME82") Then

            Call UpdateSchedule

            If schedGame(1) < schedGame(0) + schedGame(2) Then
                Kill cfgPath$ + "GAME82"
                endAllGames = 1
            Else

                Open cfgPath$ + "GAME82" For Output As #1

                Print #1, scheduleFile$

                For I = 0 To 2:
                    Print #1, schedGame(I)
                Next

                Close #1

            End If

        End If

        Cls

        periodNbr = quarter

        For idx = 0 To 1

            skipCompile% = 0

            Color 15, 0
            Cls

            Call FRAMEOPTION(1, idx)

            pbpString$ = "COMPILE STATS FOR " + gameTeams$(idx) + "? (Y/N)"
            Locate , (80 - Len(pbpString$)) / 2
            Print pbpString$
            Color 15, 0

            If autoPlay <> 1 Then

                Do
                    I$ = GetKeyPress$
                Loop Until UCase$(I$) = "Y" Or UCase$(I$) = "N"

                If UCase$(I$) = "N" Then skipCompile% = 1

            End If

            If skipCompile% <> 1 Then

                Call COMPILESTATFILES(idx)

            End If

        Next idx

    End If

End Sub


'----------------------------------------
'      CompileFumbleStats Subroutine
'----------------------------------------
'This subroutine updates the various stats
'associated specifically with a fumble.
'It also ensures that COMPILER tracks the
'play's stats for the right team
Sub CompileFumbleStats ()

    Dim saveYdLine!, saveP1, saveD

    saveYdLine! = ydLine
    saveP1 = P1
    saveD = D

    ydLine = evalYdLine!
    P1 = snapP1
    D = snapD
    Call COMPILER

    ydLine = saveYdLine!
    P1 = saveP1
    D = saveD

End Sub


'----------------------------------------
'      COMPILESTATFILES Subroutine
'----------------------------------------
'This subroutine updates the various stat
'files for the corresponding team based on
'the stats generated for a completed game.
Sub COMPILESTATFILES (teamIdx)

    Shared actualAttendance&

    Shared oppScore(), powerRating()
    Shared teamScore()

    Shared gameAttendance&()

    Shared gameSite$()
    Shared locIndicator$(), oppName$()

    Shared recLongRecTxt$(), recLongRushTxt$()
    Shared recLongFGTxt$(), recLongIntTxt$(), recLongKRTxt$()
    Shared recLongPassTxt$(), recLongPRTxt$()

    'Determine stat file name
    statFile$ = nameStatFile$(gameTeams$(teamIdx))

    'Read existing stats from the file
    If _FileExists(diskPaths$(1) + statFile$) Then

        Open diskPaths$(1) + statFile$ For Input As #1

        Input #1, gameTeams$(teamIdx)

        For I = 0 To 9:
            Input #1, rbacks$(teamIdx, I)
        Next

        For I = 0 To 5:
            Input #1, wdRec$(teamIdx, I)
        Next

        For I = 0 To 3:
            Input #1, qbacks$(teamIdx, I)
        Next

        For I = 0 To 2:
            Input #1, kickRet$(teamIdx, I)
        Next

        For I = 0 To 2:
            Input #1, pret$(teamIdx, I)
        Next

        Input #1, punter$(teamIdx, 0)

        For I = 0 To 1:
            Input #1, kicker$(teamIdx, I)
        Next

        For J = 0 To 13:
            For K = 0 To 17:
                Input #1, gamePlayerStat!(J, K)
            Next
        Next

        For L = 0 To 38:
            Input #1, gameTeamStat!(L)
        Next

        For L = 0 To 38:
            Input #1, gameOppStat!(L)
        Next

        For J = 0 To 9
            Input #1, defInts$(teamIdx, J)
            For J1 = 0 To 2
                Input #1, totalInts(teamIdx, J, J1)
            Next
        Next

        For J = 0 To 14
            Input #1, defSackNames$(teamIdx, J)
            For J1 = 0 To 1
                Input #1, totalSacks(teamIdx, J, J1)
            Next
        Next

        For I = 0 To 9:
            Input #1, recLongRush!(teamIdx, I)
            Input #1, recLongRushTxt$(teamIdx, I, 0)
            Input #1, recLongRushTxt$(teamIdx, I, 1)
        Next

        For I = 0 To 15:
            Input #1, recLongRec!(teamIdx, I)
            Input #1, recLongRecTxt$(teamIdx, I, 0)
            Input #1, recLongRecTxt$(teamIdx, I, 1)
        Next

        For I = 0 To 3:
            Input #1, recLongPass!(teamIdx, I)
            Input #1, recLongPassTxt$(teamIdx, I, 0)
            Input #1, recLongPassTxt$(teamIdx, I, 1)
        Next

        For I = 0 To 2:
            Input #1, recLongKR!(teamIdx, I)
            Input #1, recLongKRTxt$(teamIdx, I, 0)
            Input #1, recLongKRTxt$(teamIdx, I, 1)
        Next

        For I = 0 To 2:
            Input #1, recLongPR!(teamIdx, I)
            Input #1, recLongPRTxt$(teamIdx, I, 0)
            Input #1, recLongPRTxt$(teamIdx, I, 1)
        Next

        For I = 0 To 1:
            Input #1, recLongFG!(teamIdx, I)
            Input #1, recLongFGTxt$(teamIdx, I)
            For I1 = 0 To 4:
                Input #1, gameFGM!(teamIdx, I, I1)
                Input #1, gameFGA!(teamIdx, I, I1)
            Next
        Next

        For I = 0 To 9:
            Input #1, recLongInt!(teamIdx, I)
            Input #1, recLongIntTxt$(teamIdx, I, 0)
            Input #1, recLongIntTxt$(teamIdx, I, 1)
        Next

        Close #1

    End If

    ' Look for records
    For I = 0 To 9
        If gameLongRunYds(teamIdx, I) > recLongRush!(teamIdx, I) Then
            recLongRush!(teamIdx, I) = gameLongRunYds(teamIdx, I)
            recLongRushTxt$(teamIdx, I, 0) = gameLongRunTD$(teamIdx, I)
            recLongRushTxt$(teamIdx, I, 1) = gameTeams$(1 - teamIdx)
        End If

        If gameLongInt(teamIdx, I) > recLongInt!(teamIdx, I) Then
            recLongInt!(teamIdx, I) = gameLongInt(teamIdx, I)
            recLongIntTxt$(teamIdx, I, 0) = gameLongIntTD$(teamIdx, I)
            recLongIntTxt$(teamIdx, I, 1) = gameTeams$(1 - teamIdx)
        End If
    Next

    For I = 0 To 15
        If gameLongRec(teamIdx, I) > recLongRec!(teamIdx, I) Then
            recLongRec!(teamIdx, I) = gameLongRec(teamIdx, I)
            recLongRecTxt$(teamIdx, I, 0) = gameLongRecTD$(teamIdx, I)
            recLongRecTxt$(teamIdx, I, 1) = gameTeams$(1 - teamIdx)
        End If
    Next

    For I = 0 To 3
        If gameLongPassYds(teamIdx, I) > recLongPass!(teamIdx, I) Then
            recLongPass!(teamIdx, I) = gameLongPassYds(teamIdx, I)
            recLongPassTxt$(teamIdx, I, 0) = gameLongPassTD$(teamIdx, I)
            recLongPassTxt$(teamIdx, I, 1) = gameTeams$(1 - teamIdx)
        End If
    Next

    For I = 0 To 2
        If gameLongKRYds(teamIdx, I) > recLongKR!(teamIdx, I) Then
            recLongKR!(teamIdx, I) = gameLongKRYds(teamIdx, I)
            recLongKRTxt$(teamIdx, I, 0) = gameLongKRTD$(teamIdx, I)
            recLongKRTxt$(teamIdx, I, 1) = gameTeams$(1 - teamIdx)
        End If

        If gameLongPRYds(teamIdx, I) > recLongPR!(teamIdx, I) Then
            recLongPR!(teamIdx, I) = gameLongPRYds(teamIdx, I)
            recLongPRTxt$(teamIdx, I, 0) = gameLongPRTD$(teamIdx, I)
            recLongPRTxt$(teamIdx, I, 1) = gameTeams$(1 - teamIdx)
        End If
    Next

    If gameStatsTeam(teamIdx, 26) > gameTeamStat!(28) Then
        gameTeamStat!(28) = gameStatsTeam(teamIdx, 26)
    End If

    For I = 0 To 1

        If gameLongFGAtt(teamIdx, I) > recLongFG!(teamIdx, I) Then
            recLongFG!(teamIdx, I) = gameLongFGAtt(teamIdx, I)
            recLongFGTxt$(teamIdx, 1) = gameTeams$(1 - teamIdx)
        End If

        For I1 = 0 To 4
            gameFGM!(teamIdx, I, I1) = gameFGM!(teamIdx, I, I1) + playerFGM(teamIdx, I, I1)
            gameFGA!(teamIdx, I, I1) = gameFGA!(teamIdx, I, I1) + playerFGA(teamIdx, I, I1)
        Next

    Next

    For J = 0 To 13
        For K = 0 To 17:
            gamePlayerStat!(J, K) = gamePlayerStat!(J, K) + CInt(gameStatsPlayer(teamIdx, J, K))
        Next
    Next

    gameTeamStat!(32) = gameTeamStat!(32) + score(teamIdx, 1)
    gameTeamStat!(33) = gameTeamStat!(33) + score(teamIdx, 2)
    gameTeamStat!(34) = gameTeamStat!(34) + score(teamIdx, 3)
    gameTeamStat!(35) = gameTeamStat!(35) + score(teamIdx, 4)

    For K = 5 To periodNbr
        gameTeamStat!(36) = gameTeamStat!(36) + score(teamIdx, K)
    Next

    gameOppStat!(32) = gameOppStat!(32) + score(1 - teamIdx, 1)
    gameOppStat!(33) = gameOppStat!(33) + score(1 - teamIdx, 2)
    gameOppStat!(34) = gameOppStat!(34) + score(1 - teamIdx, 3)
    gameOppStat!(35) = gameOppStat!(35) + score(1 - teamIdx, 4)

    For K = 5 To periodNbr
        gameOppStat!(36) = gameOppStat!(36) + score(1 - teamIdx, K)
    Next

    For J = 0 To 3
        gameTeamStat!(17) = gameTeamStat!(17) + gameStatsPlayer(teamIdx, J, 13)
        gameOppStat!(17) = gameOppStat!(17) + gameStatsPlayer(1 - teamIdx, J, 13)
    Next

    For J = 0 To 13
        gameTeamStat!(15) = gameTeamStat!(15) + gameStatsPlayer(teamIdx, J, 2)
        gameOppStat!(15) = gameOppStat!(15) + gameStatsPlayer(1 - teamIdx, J, 2)
    Next

    For J = 0 To 2
        gameTeamStat!(18) = gameTeamStat!(18) + gameStatsPlayer(teamIdx, J, 16)
        gameOppStat!(18) = gameOppStat!(18) + gameStatsPlayer(1 - teamIdx, J, 16)
        gameTeamStat!(22) = gameTeamStat!(22) + gameStatsPlayer(teamIdx, J, 14)
        gameOppStat!(22) = gameOppStat!(22) + gameStatsPlayer(1 - teamIdx, J, 14)
        gameTeamStat!(23) = gameTeamStat!(23) + gameStatsPlayer(teamIdx, J, 15)
        gameOppStat!(23) = gameOppStat!(23) + gameStatsPlayer(1 - teamIdx, J, 15)
        gameTeamStat!(19) = gameTeamStat!(19) + gameStatsPlayer(teamIdx, J + 3, 16)
        gameOppStat!(18) = gameOppStat!(19) + gameStatsPlayer(1 - teamIdx, J + 3, 16)
        gameTeamStat!(24) = gameTeamStat!(24) + gameStatsPlayer(teamIdx, J + 3, 14)
        gameOppStat!(24) = gameOppStat!(24) + gameStatsPlayer(1 - teamIdx, J + 3, 14)
        gameTeamStat!(25) = gameTeamStat!(25) + gameStatsPlayer(teamIdx, J + 3, 15)
        gameOppStat!(25) = gameOppStat!(25) + gameStatsPlayer(1 - teamIdx, J + 3, 15)
    Next

    For J = 0 To 9
        gameTeamStat!(20) = gameTeamStat!(20) + gameInts(teamIdx, J, 2)
        gameOppStat!(20) = gameOppStat!(20) + gameInts(1 - teamIdx, J, 2)
        gameTeamStat!(26) = gameTeamStat!(26) + gameInts(teamIdx, J, 0)
        gameOppStat!(26) = gameOppStat!(26) + gameInts(1 - teamIdx, J, 0)
        gameTeamStat!(27) = gameTeamStat!(27) + gameInts(teamIdx, J, 1)
        gameOppStat!(27) = gameOppStat!(27) + gameInts(1 - teamIdx, J, 1)
    Next

    gameTeamStat!(21) = gameTeamStat!(21) + gameStatsTeam(teamIdx, 19)
    gameOppStat!(21) = gameOppStat!(21) + gameStatsTeam(1 - teamIdx, 19)
    gameTeamStat!(37) = gameTeamStat!(37) + gameStatsTeam(teamIdx, 35)
    gameOppStat!(37) = gameOppStat!(37) + gameStatsTeam(1 - teamIdx, 35)
    gameTeamStat!(38) = gameTeamStat!(38) + gameStatsTeam(teamIdx, 36)
    gameOppStat!(38) = gameOppStat!(38) + gameStatsTeam(1 - teamIdx, 36)
    gameTeamStat!(30) = gameTeamStat!(30) + gameStatsTeam(teamIdx, 28)
    gameOppStat!(30) = gameOppStat!(30) + gameStatsTeam(1 - teamIdx, 28)
    gameTeamStat!(29) = gameTeamStat!(29) + gameStatsTeam(teamIdx, 27)
    gameOppStat!(29) = gameOppStat!(29) + gameStatsTeam(1 - teamIdx, 27)
    gameTeamStat!(31) = gameTeamStat!(31) + gameStatsTeam(teamIdx, 29)
    gameOppStat!(31) = gameOppStat!(31) + gameStatsTeam(1 - teamIdx, 29)

    For L = 0 To 12:
        gameTeamStat!(L) = gameTeamStat!(L) + gameStatsTeam(teamIdx, L)
        gameOppStat!(L) = gameOppStat!(L) + gameStatsTeam(1 - teamIdx, L)
    Next

    gameTeamStat!(13) = gameTeamStat!(13) + sackStatsTeam(teamIdx, 0)
    gameTeamStat!(14) = gameTeamStat!(14) + sackStatsTeam(teamIdx, 1)
    gameOppStat!(13) = gameOppStat!(13) + sackStatsTeam(1 - teamIdx, 0)
    gameOppStat!(14) = gameOppStat!(14) + sackStatsTeam(1 - teamIdx, 1)

    For J = 0 To 9
        For J1 = 0 To 2
            totalInts(teamIdx, J, J1) = totalInts(teamIdx, J, J1) + gameInts(teamIdx, J, J1)
        Next
    Next

    For J = 0 To 14
        For J1 = 0 To 1
            totalSacks(teamIdx, J, J1) = totalSacks(teamIdx, J, J1) + sackStatsOpp(teamIdx, J, J1)
        Next
    Next

    Cls

    Print ">>>>>"
    Print " THE STATS ARE BEING SAVED UNDER"
    Print "THE FOLLOWING NAME::: ";
    Color teamRat_GAME(teamIdx, 2), teamRat_GAME(teamIdx, 1): Print statFile$
    Color 15, 0

    Open diskPaths$(1) + statFile$ For Output As #2

    Print #2, gameTeams$(teamIdx)

    For I = 0 To 9:
        Print #2, rbacks$(teamIdx, I)
    Next

    For I = 0 To 5:
        Print #2, wdRec$(teamIdx, I)
    Next

    For I = 0 To 3:
        Print #2, qbacks$(teamIdx, I)
    Next

    For I = 0 To 2:
        Print #2, kickRet$(teamIdx, I)
    Next

    For I = 0 To 2:
        Print #2, pret$(teamIdx, I)
    Next

    Print #2, punter$(teamIdx, 0)

    For I = 0 To 1:
        Print #2, kicker$(teamIdx, I)
    Next

    For J = 0 To 13
        For K = 0 To 17:
            Print #2, gamePlayerStat!(J, K)
        Next
    Next

    For L = 0 To 38:
        Print #2, gameTeamStat!(L)
    Next

    For L = 0 To 38:
        Print #2, gameOppStat!(L)
    Next

    For J = 0 To 9
        Print #2, defInts$(teamIdx, J)
        For J1 = 0 To 2
            Print #2, totalInts(teamIdx, J, J1)
        Next
    Next

    For J = 0 To 14
        Print #2, defSackNames$(teamIdx, J)
        For J1 = 0 To 1
            Print #2, totalSacks(teamIdx, J, J1)
        Next
    Next

    For I = 0 To 9:
        Print #2, recLongRush!(teamIdx, I)
        Print #2, recLongRushTxt$(teamIdx, I, 0)
        Print #2, recLongRushTxt$(teamIdx, I, 1)
    Next

    For I = 0 To 15:
        Print #2, recLongRec!(teamIdx, I)
        Print #2, recLongRecTxt$(teamIdx, I, 0)
        Print #2, recLongRecTxt$(teamIdx, I, 1)
    Next

    For I = 0 To 3:
        Print #2, recLongPass!(teamIdx, I)
        Print #2, recLongPassTxt$(teamIdx, I, 0)
        Print #2, recLongPassTxt$(teamIdx, I, 1)
    Next

    For I = 0 To 2:
        Print #2, recLongKR!(teamIdx, I)
        Print #2, recLongKRTxt$(teamIdx, I, 0)
        Print #2, recLongKRTxt$(teamIdx, I, 1)
    Next

    For I = 0 To 2:
        Print #2, recLongPR!(teamIdx, I)
        Print #2, recLongPRTxt$(teamIdx, I, 0)
        Print #2, recLongPRTxt$(teamIdx, I, 1)
    Next

    For I = 0 To 1:
        Print #2, recLongFG!(teamIdx, I)
        Print #2, recLongFGTxt$(teamIdx, I)
        For I1 = 0 To 4:
            Print #2, gameFGM!(teamIdx, I, I1)
            Print #2, gameFGA!(teamIdx, I, I1)
        Next
    Next

    For I = 0 To 9:
        Print #2, recLongInt!(teamIdx, I)
        Print #2, recLongIntTxt$(teamIdx, I, 0)
        Print #2, recLongIntTxt$(teamIdx, I, 1)
    Next

    Close #2

    Print "<<<<<"
    Print
    Print

    numberGames = 0

    'Read stats in from file
    If _FileExists(diskPaths$(1) + statFile$ + "S") Then
        Call ReadScheduleStats(statFile$, null, numberGames)
    End If

    If numberGames < MAX_SCHED_STATS Then
        numberGames = numberGames + 1
    End If

    Select Case gameLoc

        Case 2
            If periodNbr > 4 Then
                locIndicator$(numberGames) = "X-" + Str$(periodNbr - 4) + " OT"
            Else
                locIndicator$(numberGames) = "X"
            End If

        Case teamIdx
            If periodNbr > 4 Then
                locIndicator$(numberGames) = "H-" + Str$(periodNbr - 4) + " OT"
            Else
                locIndicator$(numberGames) = "H"
            End If

        Case (1 - teamIdx)
            If periodNbr > 4 Then
                locIndicator$(numberGames) = "A-" + Str$(periodNbr - 4) + " OT"
            Else
                locIndicator$(numberGames) = "A"
            End If

    End Select

    teamScore(numberGames) = score(teamIdx, 0)
    oppName$(numberGames) = gameTeams$(1 - teamIdx)
    oppScore(numberGames) = score(1 - teamIdx, 0)
    gameAttendance&(numberGames) = actualAttendance&
    gameSite$(numberGames) = gameStadium$
    powerRating(0, numberGames) = teamRat_GAME(teamIdx, 4)
    powerRating(1, numberGames) = teamRat_GAME(1 - teamIdx, 4)

    Call SaveScheduleStats(statFile$, numberGames)

    Erase oppScore, powerRating
    Erase teamScore
    Erase gameAttendance&
    Erase locIndicator$, oppName$, gameSite$
    Erase gameTeamStat!, gameOppStat!, gamePlayerStat!

End Sub


'----------------------------------------
'            pbplog Routine
'----------------------------------------
'This subroutine is designed to help me
'print information about where the game
'is at during the code. The general idea
'was originally to be called everywhere
'there is PBP. This helps me debug where
'issues are happening in a game.
Sub pbplog (lineNumber)

    'Print #11, "Called from line "; lineNumber
    'Print #11, gameTeams$(0); " vs "; gameTeams$(1)
    'Print #11, gameTeams$(P1), playCall
    'Print #11, penaltyYds!
    'Print #11, gameTeams$(P1)
    'Print #11, qbacks$(P1, qbNumber(P1)), qbMobility(P1)
    'Print #11, pbpString$
    'Print #11,

End Sub


'----------------------------------------
'       ChooseGameTeam Subroutine
'----------------------------------------
'This subroutine provides interface for
'choosing a team for the game
Sub ChooseGameTeam (yearNumber$, numberTeams, chosenIdx, teamName$, gameIdx)

    Shared previousYear$

    Shared teamIndicator$()

    Do

        chosenIdx = 0

        Color 15, 0
        Cls

        Call MenuBox(6, 8, 61, 7, 15, 4)

        Locate 7, 32

        Locate , 12: Print teamIndicator$(gameIdx)
        Locate , 12: Print "ENTER DISK ID: "
        Print
        Locate , 12: Print "THE DISK ID IS USUALLY THE 4-DIGIT YEAR FOR THE"
        Locate , 12: Print "SEASON YOU WANT TO PLAY (IE. 1967, 1989, 2010)."
        Print
        Locate , 12: Print "HIT <ENTER> TO USE PREVIOUS ID:"
        Locate 8,

        If numberTeams > 0 Then
            yearToShow$ = _IIf(previousYear$ <> "", previousYear$, yearNumber$)
            Locate 13, 44
            Color 14, 4: Print yearToShow$
            Color 15, 4
        End If

        I$ = GetKeyPress$

        If I$ <> Chr$(27) Then

            If I$ <> Chr$(13) Then

                Locate 8, 27: Print I$;

                NY$ = ""

                Do Until NY$ = Chr$(13)

                    NY$ = GetKeyPress$

                    If NY$ = Chr$(8) And Len(I$) >= 1 Then
                        col% = Pos(0)
                        I$ = Left$(I$, (Len(I$) - 1))
                        Locate , col% - 1
                        Print " ";
                        Locate , col% - 1
                    Else
                        I$ = I$ + NY$
                        Print NY$;
                    End If

                Loop

                I$ = Left$(I$, (Len(I$) - 1))

                If Not (I$ = "" And yearNumber$ <> "") Then

                    yearNumber$ = RTrim$(I$)
                    Erase teamNames$
                    numberTeams = 0

                    Cls

                    If Not _FileExists(diskPaths$(0) + TEAM_FILE_NAME$ + "." + yearNumber$) Then

                        MsgText$ = "NO TEAMS WERE FOUND MATCHING THAT ID... PRESS ANY KEY TO SELECT ANOTHER ID"
                        BoxWidth = 20
                        BoxHeight = (Len(MsgText$) / BoxWidth) + 3 'top and box lines + 1 extra
                        Locate ((LAST_ROW - BoxHeight) / 2), (80 - ((BoxWidth + 2) / 2))
                        Call CSMsgBox(MsgText$, BoxWidth, Pass)
                        I$ = GetKeyPress$
                        Call CSMsgBox("", 0, Pass)
                        chosenIdx = 0
                        Exit Sub

                    Else

                        Open diskPaths$(0) + TEAM_FILE_NAME$ + "." + yearNumber$ For Random As #1 Len = TEAM_SIZE_BYTES

                        fileLength& = LOF(1)

                        Field #1, 15 As Q$(0)

                        numberTeams = fileLength& / TEAM_SIZE_BYTES

                        For teamIdx = 1 To numberTeams
                            Get #1, teamIdx
                            'numberTeams = numberTeams + 1
                            teamNames$(teamIdx) = Q$(0)
                            teamIndex%(teamIdx) = teamIdx
                        Next teamIdx

                        Close #1

                    End If 'Done checking if file exists

                End If 'Done checking for blank year number

                previousYear$ = yearNumber$

            Else

                yearNumber$ = previousYear$

            End If 'Done checking for ENTER key

            chosenIdx = 1

            Do

                Call SelectGameTeam(numberTeams, yearNumber$, chosenIdx, teamName$, ExitCode%, gameIdx)
                'teamGender$(gameIdx) = GetTeamGender$(yearNumber$)

                If ExitCode% <> 27 And numberTeams <> 0 And chosenIdx > 0 Then

                    Do

                        YCoord = Int((80 - Len(teamName$)) / 2)
                        Locate 2, YCoord
                        Color teamRat_GAME(gameIdx, 2), teamRat_GAME(gameIdx, 1): Print teamName$

                        Color 15, 4
                        Locate 3, 32: Print "ANY CHANGE? (Y/N)";

                        J$ = GetKeyPress$

                    Loop Until J$ = Chr$(27) Or UCase$(J$) = "Y" Or UCase$(J$) = "N"

                End If

                'chosenIdx = -1 means there was invalid data
            Loop Until ExitCode% = 27 Or J$ = Chr$(27) Or UCase$(J$) = "N" Or chosenIdx = -1

        End If 'Done checking for ESC

    Loop Until UCase$(J$) = "N" Or I$ = Chr$(27) 'Or J$ = Chr$(27)

    'If I$ = Chr$(27) Or J$ = Chr$(27) Then chosenIdx = 0

End Sub


'----------------------------------------
'       SelectGameTeam Subroutine
'----------------------------------------
'This subroutine provides an interface for
'selecting a team from the list loaded by
'the disk ID.
Sub SelectGameTeam (numberTeams, yearNumber$, selectedIdx, teamName$, ExitCode%, gameIdx)

    ExitCode% = -1
    validData = 0

    If numberTeams > 0 And CheckString%(teamNames$(numberTeams)) = 0 Then

        SELECTION% = selectedIdx
        Count% = numberTeams
        Start% = 1
        FileFGColor = 15: FileBGColor = 4
        HiLiteFGColor = 0: HiLiteBGColor = 7
        Rows% = LAST_ROW - 6
        Columns% = 4
        Spacing% = 6
        Row% = 5
        Column% = 1

        Color , 4
        Cls

        Color 14
        Locate , 33: Print "TEAM SELECTION"
        Locate LAST_ROW, 1
        Color 14
        Print Tab(3); "PG DN";
        Print Tab(18); "ENTER";
        Color 15: Print "-SELECTS TEAM";
        Color 14
        Print Tab(39); "ESC";
        Color 15: Print "-SELECT NEW ID";
        Color 14
        Print Tab(72); "PG UP";

        _MouseShow "DEFAULT"
        MAMenu teamNames$(), SELECTION%, Start%, Count%, ExitCode%, FileFGColor, FileBGColor, HiLiteFGColor, HiLiteBGColor, Rows%, Columns%, Spacing%, Row%, Column%
        _MouseHide

        If ExitCode% <> 27 Then

            selectedIdx = teamIndex%(SELECTION%)

            'Locate 2, 33
            'Color 31: Print "LOADING..."

            Call ReadGameTeam(yearNumber$, teamName$, selectedIdx, gameIdx, validData)

        End If

    End If

    If validData = 0 And ExitCode% <> 27 Then

        selectedIdx = -1
        Locate 9,
        Call CSMsgBox("THERE WAS AN ISSUE READING TEAM DATA.... PRESS ANY KEY AND TRY ANOTHER DISK ID", 20, PASS)
        K$ = GetKeyPress$
        Call CSMsgBox("", 0, PASS)

    End If

End Sub


'----------------------------------------
'        ReadGameTeam Subroutine
'----------------------------------------
'This subroutine reads in the data for the
'selected tema into each of the data arrays
'needed by the game.
Sub ReadGameTeam (teamYear$, targetTeam$, teamIdx, gameIdx, dataOK)

    Open diskPaths$(0) + TEAM_FILE_NAME$ + "." + teamYear$ For Random As #1 Len = TEAM_SIZE_BYTES

    Field #1, 15 As Q$(1), 15 As Q$(2), 2 As Q$(3), 2 As Q$(4), 2 As Q$(5), 2 As Q$(6), 2 As Q$(7), 2 As Q$(8), 2 As Q$(9), 2 As Q$(10), 2 As Q$(11), 2 As Q$(12), 2 As Q$(13), 2 As Q$(14), 2 As Q$(15), 200 As Q$(0), 200 As Q$(199), 200 As Q$, 200 As Q$, 78 As Q$(0)

    Field #1, 56 As Q$(0), 12 As Q$(16), 2 As Q$(17), 2 As Q$(18), 2 As Q$(19), 2 As Q$(20), 12 As Q$(21), 2 As Q$(22), 2 As Q$(23), 2 As Q$(24), 2 As Q$(25), 200 As Q$, 200 As Q$(200), 238 As Q$(201), 200 As Q$

    Field #1, 96 As Q$(0), 12 As Q$(26), 2 As Q$(27), 2 As Q$(28), 2 As Q$(29), 2 As Q$(30), 12 As Q$(31), 2 As Q$(32), 2 As Q$(33), 2 As Q$(34), 2 As Q$(35), 200 As Q$(199), 200 As Q$(200), 198 As Q$(201), 200 As Q$

    Field #1, 136 As Q$(0), 12 As Q$(36), 2 As Q$(37), 2 As Q$(38), 2 As Q$(39), 2 As Q$(40), 12 As Q$(41), 2 As Q$(42), 2 As Q$(43), 2 As Q$(44), 2 As Q$(45), 200 As Q$(199), 200 As Q$(200), 158 As Q$(201), 200 As Q$

    Field #1, 176 As Q$(0), 12 As Q$(46), 2 As Q$(47), 2 As Q$(48), 2 As Q$(49), 2 As Q$(50), 12 As Q$(51), 2 As Q$(52), 2 As Q$(53), 2 As Q$(54), 2 As Q$(55), 200 As Q$(199), 200 As Q$(200), 118 As Q$(201), 200 As Q$

    Field #1, 216 As Q$(0), 12 As Q$(56), 2 As Q$(57), 2 As Q$(58), 2 As Q$(59), 2 As Q$(60), 12 As Q$(61), 2 As Q$(62), 2 As Q$(63), 2 As Q$(64), 2 As Q$(65), 200 As Q$(199), 200 As Q$(200), 78 As Q$(201), 200 As Q$

    Field #1, 200 As Q$(0), 56 As Q$, 12 As Q$(66), 2 As Q$(67), 2 As Q$(68), 12 As Q$(69), 2 As Q$(70), 2 As Q$(71), 12 As Q$(72), 2 As Q$(73), 2 As Q$(74), 200 As Q$(99), 200 As Q$(200), 200 As Q$, 30 As Q$

    Field #1, 200 As Q$(0), 100 As Q$, 4 As Q$(201), 12 As Q$(75), 2 As Q$(76), 2 As Q$(77), 12 As Q$(78), 2 As Q$(79), 2 As Q$(80), 12 As Q$(81), 2 As Q$(82), 2 As Q$(83), 200 As Q$(199), 182 As Q$(200), 200 As Q$

    Field #1, 200 As Q$(0), 152 As Q$(201), 12 As Q$(84), 2 As Q$(85), 2 As Q$(86), 2 As Q$(87), 2 As Q$(88), 12 As Q$(89), 2 As Q$(90), 2 As Q$(91), 2 As Q$(92), 2 As Q$(93), 200 As Q$(199), 200 As Q$(200), 142 As Q$(202)

    Field #1, 200 As Q$(0), 192 As Q$(201), 12 As Q$(94), 2 As Q$(95), 2 As Q$(96), 2 As Q$(97), 2 As Q$(98), 12 As Q$(99), 2 As Q$(100), 2 As Q$(101), 2 As Q$(102), 2 As Q$(103), 200 As Q$(199), 200 As Q$(200), 102 As Q$(202)

    Field #1, 200 As Q$(0), 200 As Q$(199), 32 As Q$(200), 12 As Q$(104), 2 As Q$(105), 2 As Q$(106), 12 As Q$(107), 2 As Q$(108), 2 As Q$(109), 12 As Q$(110), 2 As Q$(111), 2 As Q$(112), 200 As Q$(201), 200 As Q$(202), 54 As Q$(203)

    Field #1, 200 As Q$(0), 200 As Q$(199), 80 As Q$(200), 12 As Q$(113), 2 As Q$(114), 2 As Q$(115), 12 As Q$(116), 2 As Q$(117), 2 As Q$(118), 12 As Q$(119), 2 As Q$(120), 2 As Q$(121), 200 As Q$(201), 200 As Q$(202), 6 As Q$(203)

    Field #1, 200 As Q$, 200 As Q$, 128 As Q$, 12 As Q$(122), 2 As Q$(123), 12 As Q$(124), 2 As Q$(125), 2 As Q$(126), 2 As Q$(127), 2 As Q$(128), 12 As Q$(129), 2 As Q$(130), 2 As Q$(131), 2 As Q$(132), 2 As Q$(133), 2 As Q$(134), 200 As Q$, 150 As Q$

    Field #1, 200 As Q$(0), 200 As Q$(199), 184 As Q$(200), 12 As Q$(135), 2 As Q$(136), 12 As Q$(137), 2 As Q$(138), 12 As Q$(139), 2 As Q$(140), 12 As Q$(141), 2 As Q$(142), 12 As Q$(143), 2 As Q$(144), 200 As Q$(201), 80 As Q$(202)

    Field #1, 200 As Q$(0), 100 As Q$, 200 As Q$(199), 154 As Q$(200), 12 As Q$(145), 2 As Q$(146), 12 As Q$(147), 2 As Q$(148), 12 As Q$(149), 2 As Q$(150), 12 As Q$(151), 2 As Q$(152), 12 As Q$(153), 2 As Q$(154), 200 As Q$(201), 10 As Q$(202)

    Field #1, 200 As Q$(0), 100 As Q$, 200 As Q$(199), 224 As Q$(200), 12 As Q$(155), 2 As Q$(156), 12 As Q$(157), 2 As Q$(158), 12 As Q$(159), 2 As Q$(160), 12 As Q$(161), 2 As Q$(162), 12 As Q$(163), 2 As Q$(164), 140 As Q$(201)

    Field #1, 200 As Q$(0), 200 As Q$, 200 As Q$(199), 194 As Q$(200), 12 As Q$(165), 2 As Q$(166), 12 As Q$(167), 2 As Q$(168), 12 As Q$(169), 2 As Q$(170), 12 As Q$(171), 2 As Q$(172), 12 As Q$(173), 2 As Q$(174), 70 As Q$(201)

    Field #1, 232 As Q$(0), 200 As Q$, 200 As Q$(199), 232 As Q$(200), 12 As Q$(175), 2 As Q$(176), 12 As Q$(177), 2 As Q$(178), 12 As Q$(179), 2 As Q$(180), 12 As Q$(181), 2 As Q$(182), 12 As Q$(183), 2 As Q$(184)

    Get #1, teamIdx

    targetTeam$ = RTrim$(Q$(1))
    gameMascots$(gameIdx) = RTrim$(Q$(2))

    For I1 = 0 To 7
        leagRat_GAME(gameIdx, I1) = CVI(Q$(I1 + 3))
    Next I1

    For I1 = 0 To 4
        teamRat_GAME(gameIdx, I1) = CVI(Q$(I1 + 11))
    Next I1

    For I1 = 0 To 9
        rbacks$(gameIdx, I1) = RTrim$(Q$(I1 * 5 + 16))
        rbRushContrib(gameIdx, I1) = CVI(Q$(I1 * 5 + 17))
        rbRushAvg(gameIdx, I1) = CVI(Q$(I1 * 5 + 18))
        rbNumRec(gameIdx, I1) = CVI(Q$(I1 * 5 + 19))
        rbYdsPerC(gameIdx, I1) = CVI(Q$(I1 * 5 + 20))
    Next I1

    For I1 = 0 To 5
        wdRec$(gameIdx, I1) = RTrim$(Q$(I1 * 3 + 66))
        wrNumRec(gameIdx, I1) = CVI(Q$(I1 * 3 + 67))
        wrYdsPerC(gameIdx, I1) = CVI(Q$(I1 * 3 + 68))
    Next I1

    For I1 = 0 To 3
        qbacks$(gameIdx, I1) = RTrim$(Q$(I1 * 5 + 84))
        qbNumAtt(gameIdx, I1) = CVI(Q$(I1 * 5 + 85))
        qbCompPct(gameIdx, I1) = CVI(Q$(I1 * 5 + 86))
        qbPctInt(gameIdx, I1) = CVI(Q$(I1 * 5 + 87))
        qbArmRat(gameIdx, I1) = CVI(Q$(I1 * 5 + 88))
    Next I1

    For I1 = 0 To 2
        kickRet$(gameIdx, I1) = RTrim$(Q$(I1 * 3 + 104))
        krNumRet(gameIdx, I1) = CVI(Q$(I1 * 3 + 105))
        krYdsPerRet(gameIdx, I1) = CVI(Q$(I1 * 3 + 106))
    Next I1

    For I1 = 0 To 2
        pret$(gameIdx, I1) = RTrim$(Q$(I1 * 3 + 113))
        prNumRet(gameIdx, I1) = CVI(Q$(I1 * 3 + 114))
        prYdsPerRet(gameIdx, I1) = CVI(Q$(I1 * 3 + 115))
    Next I1

    punter$(gameIdx, 0) = RTrim$(Q$(122))
    ydsPerPunt(gameIdx, 0) = CVI(Q$(123))

    kicker$(gameIdx, 0) = RTrim$(Q$(124))
    kickerFGPct(gameIdx, 0) = CVI(Q$(125))
    kickerFGContrib(gameIdx, 0) = CVI(Q$(126))
    kickerPATPct(gameIdx, 0) = CVI(Q$(127))
    kickerPATContrib(gameIdx, 0) = CVI(Q$(128))

    kicker$(gameIdx, 1) = Q$(129)
    kickerFGPct(gameIdx, 1) = CVI(Q$(130))
    kickerFGContrib(gameIdx, 1) = CVI(Q$(131))
    kickerPATPct(gameIdx, 1) = CVI(Q$(132))
    kickerPATContrib(gameIdx, 1) = CVI(Q$(133))

    ydsPerComp(gameIdx) = CVI(Q$(134))

    For I1 = 0 To 14
        defSackNames$(gameIdx, I1) = Q$(I1 * 2 + 135)
        playerSacks(gameIdx, I1) = CVI(Q$(I1 * 2 + 136))
    Next I1

    For I1 = 0 To 9
        defInts$(gameIdx, I1) = Q$(I1 * 2 + 165)
        playerInts(gameIdx, I1) = CVI(Q$(I1 * 2 + 166))
    Next I1

    Close #1

    If CheckString%(targetTeam$) = 1 Then

        dataOK = 0

    Else

        If Left$(gameMascots$(gameIdx), 1) = " " Or gameMascots$(gameIdx) = "" Then
            gameMascots$(gameIdx) = gameTeams$(gameIdx)
        End If

        indRushPct(gameIdx, 0) = rbRushContrib(gameIdx, 0)

        For currBack = 9 To 1 Step -1
            If rbRushContrib(gameIdx, currBack) <> 0 Then
                indRushPct(gameIdx, currBack) = rbRushContrib(gameIdx, currBack) - rbRushContrib(gameIdx, currBack - 1)
            End If
        Next

        teamSacks(gameIdx) = 0
        teamInts(gameIdx) = 0

        For I1 = 0 To 14
            teamSacks(gameIdx) = teamSacks(gameIdx) + playerSacks(gameIdx, I1)
            If playerSacks(gameIdx, 0) > 0 Then
                defSacks(gameIdx) = 1
            End If
        Next I1

        For I1 = 0 To 9
            teamInts(gameIdx) = teamInts(gameIdx) + playerInts(gameIdx, I1)
            If playerInts(gameIdx, 0) > 0 Then
                defInts(gameIdx) = 1
            End If
        Next I1



        'DEBUG - remove later: dump raw team-file values for the college QB fix
        dbgFile = FreeFile
        Open "TEAMDBG.TXT" For Append As #dbgFile
        Print #dbgFile, "TEAM="; targetTeam$; " YEAR="; teamYear$
        Print #dbgFile, "leagRat:";
        For I1 = 0 To 7
            Print #dbgFile, leagRat_GAME(gameIdx, I1);
        Next I1
        Print #dbgFile, ""
        Print #dbgFile, "teamRat:";
        For I1 = 0 To 4
            Print #dbgFile, teamRat_GAME(gameIdx, I1);
        Next I1
        Print #dbgFile, ""
        For I1 = 0 To 3
            If qbacks$(gameIdx, I1) <> "" Then
                Print #dbgFile, "QB "; I1; " "; qbacks$(gameIdx, I1); " numAtt="; qbNumAtt(gameIdx, I1); " comp="; qbCompPct(gameIdx, I1); " int="; qbPctInt(gameIdx, I1); " arm="; qbArmRat(gameIdx, I1)
            End If
        Next I1
        For I1 = 0 To 9
            If rbacks$(gameIdx, I1) <> "" Then
                Print #dbgFile, "RB "; I1; " "; rbacks$(gameIdx, I1); " contrib="; rbRushContrib(gameIdx, I1); " avg="; rbRushAvg(gameIdx, I1); " rec="; rbNumRec(gameIdx, I1); " ypc="; rbYdsPerC(gameIdx, I1)
            End If
        Next I1

        Close #dbgFile



        Call AdjustCollegeQBRushAvg(gameIdx)
        
        dataOK = 1

    End If

End Sub


'----------------------------------------
'      GetKeyWhenNoDelay Subroutine
'----------------------------------------
'Allows user to silently press a key
'(no prompt) when the game is not autoplay
Sub GetKeyWhenNoDelay ()

    'If we're not in autoplay
    If Not (autoPlay = 1 And playerMode = 2) Then
        I$ = GetKeyPress$
    End If

End Sub


'----------------------------------------
'          EndOfGame Subroutine
'----------------------------------------
'This subroutine serves as the final portion
'of a post game routine. At this point,
'stats have been saved and we are simply
'looking to determine whether a new game
'should be started.
Sub EndOfGame

    '-- REMOVE ME --
    'For tsT = 0 To 1
        'Print #11, "TS team="; gameTeams$(tsT); " ra="; gameStatsTeam(tsT, 1); " ry="; gameStatsTeam(tsT, 2); " pa="; gameStatsTeam(tsT, 3); " sk="; sackStatsTeam(tsT, 0); " sy="; sackStatsTeam(tsT, 1); " pk="; qbTally(tsT, 0); " qk="; qbTally(tsT, 1); " qc="; qbTally(tsT, 2)
        'qbTally(tsT, 0) = 0
        'qbTally(tsT, 1) = 0
        'qbTally(tsT, 2) = 0
    'Next tsT

    Close #11
    Call POSTGAME

    Cls

    ' Prompt to play another game
    If autoPlay <> 1 Then

        'Using Home Team's color for the box
        Call TEAMBOX(1, 1)

        pbpString$ = "PLAY ANOTHER GAME? (Y/N)"
        Locate 7, (80 - Len(pbpString$)) / 2
        Print pbpString$

        Color 15, 0

        Do
            I$ = GetKeyPress$
        Loop Until UCase$(I$) = "Y" Or UCase$(I$) = "N"

    End If

    If UCase$(I$) = "Y" Or (autoPlay = 1 And endAllGames <> 1) Then
        Cls
        Locate LAST_ROW / 2, 33
        Print "PLEASE WAIT ..."
    End If

End Sub


'----------------------------------------
'       BallPosCmpFactor! Function
'----------------------------------------
'This routine determines the adjustment
'(by %) to factor a pass play's completion
'chances based on ball position
Function BallPosCmpFactor! ()

    'Completion rate by field position, relative to the overall rate
    '(nflverse 2018-2023 regular seasons: 64.7% overall)
    Select Case ydLine

        Case Is < 40.072
            'Own goal line to own 40: 67.2%
            BallPosCmpFactor! = 1.04

        Case Is < 80.072
            'Own 40 to Opp 20: 64.4%
            BallPosCmpFactor! = 1

        Case Is < 85.072
            'Opp 20 to Opp 15: 60.8%
            BallPosCmpFactor! = .94

        Case Is < 90.072
            'Opp 15 to Opp 10: 57.4%
            BallPosCmpFactor! = .89

        Case Is < 95.072
            'Opp 10 to Opp 5: 51.7%
            BallPosCmpFactor! = .8

        Case Else
            'Opp 5 to goal: 53.6%
            BallPosCmpFactor! = .83

    End Select

End Function


'----------------------------------------
'         BuildQBRushIdx Function
'----------------------------------------
'Populates qbRushIdx(teamIdx, 0..3) with the row index
'from the rusher list for each BENCHED QB.
'-1 = no such QB, not in the rusher list, or the active QB.
Sub BuildQBRushIdx (teamIdx)

    Dim currQB, currBack, found

    For currQB = 0 To 3

        If qbacks$(teamIdx, currQB) <> "" And currQB <> qbNumber(teamIdx) Then

            currBack = 0
            found = 0

            Do
                If rbacks$(teamIdx, currBack) = qbacks$(teamIdx, currQB) Then
                    qbRushIdx(teamIdx, currQB) = currBack
                    found = 1
                End If
                currBack = currBack + 1
            Loop Until found = 1 Or currBack > 9

        End If

    Next currQB

End Sub


'----------------------------------------
'        CalcDefTOChance Function
'----------------------------------------
'This routine determines the chance that
'a team on Defense will take a TIMEOUT.
'It is based on several factors related
'to ball position, score, downs remaining
Function CalcDefTOChance (scoreDiffDef, menuChoice)

    Dim maxPts, fgAttLine, inFGRange

    maxPts = MaxPtsPerScore%
    fgAttLine = (117 - fgLimit% + goalPostAdj)
    inFGRange = fgAttLine - 3

    If quarter = 2 And scoreDiffDef > maxPts Then
        'Leading defense by more than 1 score - only worth a TO if there's time for
        'one more shot before half
        If gameClock! >= 25 Then
            callChance = 100
        Else
            callChance = 0
        End If
    Else

        downsRemaining = 4 - (currDown - 1)
        expectedYards! = downsRemaining * avgTmYdsPerPlay!(P1)
        convertRatio! = expectedYards! / ydsToFirst

        If scoreDiffDef < -maxPts Then
            'Down two scores - higher baseline urgency
            Select Case convertRatio!
                Case Is >= 1.5
                    callChance = 30
                Case Is >= 1.0
                    callChance = 65
                Case Else
                    callChance = 90
            End Select
        Else
            'Within one score - standard baseline
            Select Case convertRatio!
                Case Is >= 1.5
                    callChance = 15
                Case Is >= 1.0
                    callChance = 50
                Case Else
                    callChance = 85
            End Select
        End If

        'Time-remaining modifier - less time left, more urgency
        timeUrgency = Int((120 - gameClock!) / 6)

        'Scoring-threat modifier - only if offense's likely score would threaten D's lead
        threatBonus = 0
        estPlaysNeeded = Int(ydsToScore / 7.5) + 1
        If (ydLine >= inFGRange And scoreDiffDef <= 3) Or (estPlaysNeeded <= 2 And scoreDiffDef <= maxPts) Then
            threatBonus = Int(30 / estPlaysNeeded)
        End If

        huddleBonus = 0
        If menuChoice = 1 Then
            'Huddle = offense is taking time
            huddleBonus = 10
        End If

        'Cap combined modifiers based on down - discourage early-down TOs when convertRatio! is favorable
        modifierTotal = timeUrgency + threatBonus + huddleBonus
        Select Case currDown
            Case 1, 2
                If modifierTotal > 25 Then modifierTotal = 25
            Case 3, 4
                If modifierTotal > 50 Then modifierTotal = 50
        End Select
        callChance = callChance + modifierTotal

        If quarter = 2 And D = (1 - openKickTeam) Then
            'Defense is receiving next half - less urgent
            callChance = callChance - 15
        End If

        If callChance > 100 Then callChance = 100
        If callChance < 0 Then callChance = 0

    End If

    CalcDefTOChance = callChance

End Function


'----------------------------------------
'       CalcOffSpikeChance Function
'----------------------------------------
'This routine determines the chance the
'offense needs to stop the clock before
'they would call a timeout
Function CalcOffSpikeChance (scoreDiffOff)

    Dim fgAttLine, inFGRange

    fgAttLine = (117 - fgLimit% + goalPostAdj)
    inFGRange = fgAttLine - 3

    If ydLine >= inFGRange And scoreDiffOff >= -3 Then
        'Spike the ball to give time for a FG - unconditional
        CalcOffSpikeChance = 100
        Exit Function
    End If

    If scoreDiffOff >= -3 Then
        'FG would help - target is getting into range, not the endzone
        ydsNeeded! = inFGRange - ydLine
    Else
        'FG doesn't help - need the actual TD
        ydsNeeded! = ydsToScore
    End If

    estPlaysAvailable = Int(gameClock! / 20)
    estPlaysNeeded = Int(ydsNeeded! / 7.5) + 1
    urgencyRatio! = estPlaysAvailable / estPlaysNeeded

    Select Case urgencyRatio!
        Case Is >= 1.25
            callChance = 15
        Case Is >= 1.0
            callChance = 50
        Case Else
            callChance = 85
    End Select

    CalcOffSpikeChance = callChance

End Function


'----------------------------------------
'      CanEnforceFromReturn Function
'----------------------------------------
'This function lets you know if the option
'to enforce a penalty on KO return should
'be available / possible
Function CanEnforceFromReturn (offsidesPenalty, decidingTeam)

    'The option to enforce on return was allowed
    'in 2004 for both the NFL and NCAA, but only
    'for when the penalty was Offsides.

    'All penalties could be enfored from
    'the return in 2006+ for NFL;
    'In NCAA, the option was added in 2008

    If ballFumbled = 2 Then
        'Receiving team lost the ball on the fumble
        'no dead-ball-spot option (previous spot / re-kick only)
        CanEnforceFromReturn = 0
    Else
        If (ruleOptType > 0 And teamYears(decidingTeam) >= 2006) Or _
           (ruleOptType = 0 And teamYears(decidingTeam) >= 2008) Or _
           (offsidesPenalty = 1 And _
              ((ruleOptType = 1 And (teamYears(decidingTeam) = 2004 Or teamYears(decidingTeam) = 2005)) Or _
               (ruleOptType = 0 And teamYears(decidingTeam) >= 2004 And teamYears(decidingTeam) <= 2007))) Then
            CanEnforceFromReturn = 1
        Else
            CanEnforceFromReturn = 0
        End If
    End If

End Function


'----------------------------------------
'         CappedPenYds! Function
'----------------------------------------
'This function determines how many yards
'to charge for a penalty, based on
'ball position and penalty Yardage
Function CappedPenYds! (penYds As Single, fromYdLine As Single, goalLineCap)

    If goalLineCap Then

        'Spot foul (DPI etc.): enforced at the spot, stopping only at the 1-yard line
        If penYds > 0 Then
            If fromYdLine + penYds > 99 Then
                CappedPenYds! = 99 - fromYdLine
            Else
                CappedPenYds! = penYds
            End If
        Else
            If fromYdLine + penYds < 1 Then
                CappedPenYds! = -(fromYdLine - 1)
            Else
                CappedPenYds! = penYds
            End If
        End If

    Else

        If penYds > 0 Then
            'Penalty on defense - moving toward 100
            If penYds > (100 - fromYdLine) / 2 Then
                '1/2 the distance ot the goal
                CappedPenYds! = (100 - fromYdLine) / 2
            Else
                CappedPenYds! = penYds
            End If
        Else
            'Penalty on offense - moving toward 1
            If Abs(penYds) > fromYdLine / 2 Then
                '1/2 the distance ot the goal
                CappedPenYds! = -(fromYdLine / 2)
            Else
                CappedPenYds! = penYds
            End If
        End If

    End If

End Function


'----------------------------------------
'         decideOnside% Function
'----------------------------------------
'This function determines a team's chances
'that an onside kick would benefit them
Function decideOnside%

    Dim maxPts, scoreDiffDef, shouldTryOnside

    shouldTryOnside = 0

    scoreDiffDef = score(D, 0) - score(P1, 0)
    maxPts = MaxPtsPerScore%

    If ruleOptType <> 0 And ruleOptPro >= 8 Then

        Select Case ruleOptPro

            Case 8 To 9 ' 2018-2023 rules
                ' Down 1 score with under 60 seconds
                If scoreDiffDef <= maxPts And gameClock! <= 60 Then
                    shouldTryOnside = 1
                    ' Down 2 scores with under 2 minutes
                ElseIf scoreDiffDef > maxPts And scoreDiffDef <= 2 * maxPts And gameClock! <= 120 Then
                    shouldTryOnside = 1
                    ' Down 3+ scores with under 4 minutes
                ElseIf scoreDiffDef > 2 * maxPts And gameClock! <= 240 Then
                    shouldTryOnside = 1
                End If

            Case Is >= 10 ' 2024+ rules
                ' Down 1 score with under 45 seconds
                If scoreDiffDef <= maxPts And gameClock! <= 45 Then
                    shouldTryOnside = 1
                    ' Down 2 scores with under 90 seconds
                ElseIf scoreDiffDef > maxPts And scoreDiffDef <= 2 * maxPts And gameClock! <= 90 Then
                    shouldTryOnside = 1
                    ' Down 3+ scores with under 3 minutes
                ElseIf scoreDiffDef > 2 * maxPts And gameClock! <= 180 Then
                    shouldTryOnside = 1
                End If

        End Select

    Else

        ' Down 1 score with under 90 seconds
        If scoreDiffDef <= maxPts And gameClock! <= 90 Then
            shouldTryOnside = 1
            ' Down 2 scores with under 3 minutes
        ElseIf scoreDiffDef > maxPts And scoreDiffDef <= 2 * maxPts And gameClock! <= 180 Then
            shouldTryOnside = 1
            ' Down 3+ scores with under 5 minutes
        ElseIf scoreDiffDef > 2 * maxPts And gameClock! <= 300 Then
            shouldTryOnside = 1
        End If

    End If


    '2 = always: the other team could kneel out the clock,
    'or we're down two scores with 1:30 or less
    If scoreDiffDef > 0 And (gameClock! <= 35 * (3 - timeouts(P1)) Or (scoreDiffDef > maxPts And gameClock! <= 90)) Then
        shouldTryOnside = 2
    End If

    decideOnside% = shouldTryOnside

End Function


'----------------------------------------
'      EnforceFromFoulSpot% Function
'----------------------------------------
'This functio nis used to determine the
' foul spot for penalties such as 
'offensive holding / illegal block
'
'NFL (2026 Official Playing Rules):
'  - Running play: three-and-one method (14-3-6). Offensive foul behind the basic spot
'    (the dead-ball spot) = spot of the foul.
'    Exceptions: foul behind the line of scrimmage = previous spot (14-3-6, Exc. 1);
'    foul beyond the line when the run ends behind it = previous spot (14-3-6, Exc. 3).
'  - Passing play: any foul from the snap until the pass ends = previous spot (14-4-5).
'    A sack is a running play (no pass thrown), so the exceptions above apply.
'  - Spot of the foul behind the line: Pro pre-1975 (unverified)
'        the only documented 1974 change was defensive fouls behind the line
'       moved to the previous spot
'  - Run fouls beyond the line: spot of the foul in all eras (no documented change)
'
'NCAA (Rule 2-25-10 basic spots; 10-2-2-c and d):
'  - Offensive fouls behind the basic spot are spot fouls (2-25-10). Basic spot: run ending
'    beyond the neutral zone = end of the run; run ending behind it, or a pass play = previous spot.
'  - Holding behind the neutral zone, on a pass or a run ending behind it: previous spot
'    from 1999 (9-3-3-b PENALTY). Spot of the foul through 1998.
'  - Illegal block (and facemask, illegal use of hands, personal fouls) behind the neutral zone:
'    previous spot from 2001 (2-25-10-a, b and d, Exc. 4). Spot of the foul through 2000.
Function EnforceFromFoulSpot% (isHolding, isIllegalBlock, behindLine)
    '1 = enforce from the spot of the foul
    '0 = enforce from the previous spot

    Dim enforceFoulLine

    enforceFoulLine = 0

    If behindLine Then
        'Foul behind the line (pass play or sack)
        'spot of the foul only (older eras)
        If ruleOptType = 0 Then
            'NCAA
            If ruleOptColl <= 6 Then
                'Before 1991
                enforceFoulLine = 1
            End If
            If ruleOptColl = 7 And isHolding = 1 And teamYears(impactTeam) < 1999 Then
                '1992 - 1998
                enforceFoulLine = 1
            End If
            If ruleOptColl = 7 And isIllegalBlock = 1 And teamYears(impactTeam) < 2001 Then
                '1999-2000
                enforceFoulLine = 1
            End If
        Else
            'NFL
            If ruleOptPro <= 1 Or (ruleOptPro = 2 And teamYears(impactTeam) = 1974) Then
                enforceFoulLine = 1
            End If
        End If
    Else
        'Foul beyond the line on a run
        'spot of the foul (clamped to the end of the run),
        'NFL and NCAA, all eras (basic spot / three-and-one principle)
        enforceFoulLine = 1
    End If

    EnforceFromFoulSpot% = enforceFoulLine

End Function



'----------------------------------------
'         fatigueLevel% Function
'----------------------------------------
'This function determines a team fatigue
'level that can be used to impact plays
'the more a game goes on. This level can
'is then used as an integer multiplier
'to increase yardage gains on offense due
'to a fatigued defense.

'Considering several impacts such as:
'- Increase Q4 chance of explosive play (run/pass):
'     chanceScale = 10
'- Increase fumble chance:
'     fumbleChance = fumbleChance * (2.0 - fatigueLevel)
Function fatigueLevel%

    ' Calculate fatigue (7% per OT period)
    fatigue = 1.0 + ((quarter - 4) * 0.07)

    ' Floor at 50% performance
    If fatigue < 0.5 Then
        fatigue = 0.5
    End If

    fatigueLevel% = fatigue

End Function


'----------------------------------------
'          FGCommonEra% Function
'----------------------------------------
'College field goals were uncommon before 1961
Function FGCommonEra% ()

    If ruleOptType = 0 And ruleOptColl = 0 And teamYears(impactTeam) <= 1960 Then
        FGCommonEra% = 0
    Else
        FGCommonEra% = 1
    End If

End Function


'----------------------------------------
'           fgLimit Function
'----------------------------------------
'This function returns the distance at
'which the average kicker is likely to
'limit their attempts
Function fgLimit%

    Dim kickLimit As Integer

    If ruleOptType = 0 Then

        Select Case ruleOptColl

            Case 0 To 1
                'Up to 1980
                kickLimit = 40

            Case 2 To 6
                '1981 - 1991
                kickLimit = 50

            Case 7 To 8
                '1992 - 2007
                kickLimit = 55

            Case Is >= 9
                '2008+
                kickLimit = 60

        End Select

    Else

        Select Case ruleOptPro

            Case 0 To 1
                'Up to 1973
                kickLimit = 39

            Case 2 To 3
                '1974 - 1993
                kickLimit = 49

            Case 4
                '1994-2007
                kickLimit = 55

            Case Is >= 5
                '2008+
                kickLimit = 60

        End Select

    End If

    fgLimit% = kickLimit

End Function


'----------------------------------------
'       FieldGoalChance Subroutine
'----------------------------------------
'This function calculcates the chance that
'a kicker has for making a FG
Function FieldGoalChance%

    Dim fgBracket

    Dim effLine As Single
    Dim windMult As Single 'distance scaling by bracket
    Dim windPct As Single '% accuracy impact (relative)
    Dim windFactor As Single 'chance multiplier

    'Only goal posts shift the effective distance now
    effLine = ydLine - goalPostAdj

    'Increase average FG% chance for newer eras
    Select Case teamYears(P1)

        Case 1970 To 1978
            adjFGPct(0) = 85
            adjFGPct(1) = 63
            adjFGPct(2) = 43
            '20% for 50+
            adjFGPct(3) = 23
            adjFGPct(4) = 18

        Case 1979 To 1991
            adjFGPct(0) = 92
            adjFGPct(1) = 75
            adjFGPct(2) = 56
            '36% for 50+
            adjFGPct(3) = 39
            adjFGPct(4) = 34

        Case 1992 To 2011
            adjFGPct(0) = 97
            adjFGPct(1) = 84
            adjFGPct(2) = 68
            '52% for 50+
            adjFGPct(3) = 55
            adjFGPct(4) = 50

        Case Is >= 2012
            adjFGPct(0) = 99
            adjFGPct(1) = 92
            adjFGPct(2) = 78
            '65% for 50+
            adjFGPct(3) = 68
            adjFGPct(4) = 62

    End Select

    'Assign base success chance based on it's range within a distance bracket
    For I = 4 To 0 Step -1:

        If effLine >= adjFGLine(I) Then

            fgBracket = I
            successChance = adjFGPct(I) - ((9 - kickerFGPct(P1, activeKicker(P1))) * 5)

            '51+ yard FG's impacted differently
            If effLine >= 68 Then
                successChance = successChance + (effLine - adjFGLine(I)) - 4
            End If
        End If

    Next I

    windPct = 0

    If climate(1) < 0 And climate(1) >= -3 Then
        '1-3% accuracy impact
        windPct = Abs(climate(1))
    End If
    If climate(1) <= -4 Then
        '8-12% accuracy impact
        windPct = 8 + ((Abs(climate(1)) - 4) * 4 / 3)
    End If

    'Impact of wind on FG distance
    Select Case fgBracket

        Case 0: windMult = 0

        Case 1: windMult = .5

        Case 2: windMult = 1

        Case Else: windMult = 1.5 'brackets 3 and 4 (50+)

    End Select

    'Impact of wind on FG chance
    Select Case climate(0)

        Case P1 'Tailwind
            successChance = successChance + (windPct * windMult)

        Case D 'Headwind
            successChance = successChance - (windPct * windMult)

        Case 2 'Crosswind
            successChance = successChance - (windPct * windMult * .5)

    End Select

    'Home Field Advantage - Field Goal Chance
    If P1 = gameLoc Then
        'Home: +1%
        successChance = successChance + 1
    Else
        'Away (not Neutral): -1%
        successChance = successChance - 1
    End If

    If successChance <= 0 Then
        'Always a 5% chance success
        'Data backs this up since even the worst league years,
        'kickers made 5% of kicks over 50+
        successChance = 5
    End If

    If successChance >= 100 Then
        'Always a 5% chance failure
        successChance = 95
    End If

    FieldGoalChance% = successChance

End Function


'----------------------------------------
'       FieldGoalDistance% Function
'----------------------------------------
'This function returns the FG distance
'as most people would understand it
Function FieldGoalDistance%

    FieldGoalDistance% = CInt(117 + goalPostAdj - ydLine)

End Function


'----------------------------------------
'        FindMarkerColumn Function
'----------------------------------------
'This function determines which column
'to place the ball/arrow marker in
Function FindMarkerColumn (X)

    FindMarkerColumn = 11 + Int((X + Int(X / 5) - 1) / 2)

End Function


'----------------------------------------
'       GetIllBlockPenYds% Function
'----------------------------------------
'Illegal block (block in the back) by the team with the ball
'Before the split, any block from behind was clipping: 15 yards
'(25 before 1940; the scrimmage callers substitute another foul before 1940)
'After the split, a block in the back above the waist is its own 10-yard foul;
'clipping (at or below the waist) stays 15
'  NCAA: 1992 (1992 rulebook Rule 2-3-4; the 1991 Rule 2-4-1 still calls it clipping)
'  NFL: 1992 ASSUMED - sources only say "during the 1990s"; year not yet confirmed
Function GetIllBlockPenYds% ()

    If ruleOptType = 0 Then
        If ruleOptColl >= 7 Then
            blockPenYds = -10
        Else
            blockPenYds = -15
        End If
    Else
        Select Case ruleOptPro

            Case 0
                If teamYears(impactTeam) < 1940 Then
                    blockPenYds = -25
                Else
                    blockPenYds = -15
                End If

            Case 1 To 2
                blockPenYds = -15

            Case 3
                If teamYears(impactTeam) >= 1992 Then
                    blockPenYds = -10
                Else
                    blockPenYds = -15
                End If

            Case Is >= 4
                blockPenYds = -10

        End Select

    End If

    GetIllBlockPenYds% = blockPenYds

End Function

'----------------------------------------
'      GetOffHoldingPenYds% Function
'----------------------------------------
'This function returns the number of yards
'a holding penalty is worth. Several diff.
'scenarios are taken into account, and all
'apply regardless of the context of the call.
'DEFAULTS to using negative (-) values since
'the majority of calls are against the OFF.
Function GetOffHoldingPenYds%

    'WFL Rules
    If ruleOptType = 4 Then
        GetOffHoldingPenYds% = -10
    Else
        'Pro Rules before 1974 | College Rules before 1981
        If (ruleOptType > 0 And ruleOptPro <= 1) Or (ruleOptType = 0 And ruleOptColl <= 1) Then
            GetOffHoldingPenYds% = -15
        Else
            GetOffHoldingPenYds% = -10
        End If

    End If

End Function


'----------------------------------------
'        GetRushYardage Subroutine
'----------------------------------------
'This subroutine calculates the yards
'that would be gained on a rushing play.
'Several modifiers are used to return
'results on a bell curve, and account
'for each rusher's actual effectiveness.
Function GetRushYardage%

    Dim adjBrkawayChance, breakawayRoll
    Dim mainRoll, modRoll, playYds, tierRoll

    Call Rolld100(mainRoll)
    Call Rolld100(breakawayRoll)
    Call Rolld100(tierRoll)
    Call Rolld100(modRoll)

    'Adjust rush yds for Def Formation
    Select Case rushEra

        Case 0
            If dLine > 12 Then
                'Print #11, "WARNING!!! playCall="; playCall; ", dLine="; dLine
            End If
            rushBase = rushBase + defYdAdj(playCall, dLine)

        Case 1
            rushBase = rushBase + defYdAdjEraA(playCall, dLine)

        Case 2
            rushBase = rushBase + defYdAdjEraB(playCall, dLine)

    End Select

    overuseAdj = 0

    '  Rush Att + Pass Att
    If gameStatsTeam(P1, 1) + gameStatsTeam(P1, 3) <> 0 Then
        'If rush % > team average
        If (gameStatsTeam(P1, 1) / (gameStatsTeam(P1, 1) + gameStatsTeam(P1, 3))) > (leagRat_GAME(P1, 7) / 100) And _
            teamAverages(P1, 0) - (leagRat_GAME(D, 0) * .3) > 4.5 And _
            (leagRat_GAME(D, 0) * .3) > 4.5 And _
            leagRat_GAME(P1, 7) < 50 Then
            overuseAdj = CInt(((teamAverages(P1, 0) - 3.6) / .3)) * -1
        End If
    End If

    rushBase = rushBase + overuseAdj

    'Home Field Advantage - Rushing Yds
    If P1 = gameLoc Then
        'Home: +0.3
        rushBase = rushBase + 1
    Else
        'Away (not Neutral): -0.3
        If gameLoc <> 2 Then rushBase = rushBase - 1
    End If

    'rushBase +1 adds about 0.3 yards
    '   here we fudge with a number that
    '   closes any simulation gaps.
    If ruleOptType = 0 Then
        'NCAA replays are consistently .55 yds / carry under
        rushFudge = 2
    Else
        If teamYears(P1) < 1999 Then
            rushFudge = 0
        Else
            'Modern NFL replays are consistently over
            rushFudge = -1
        End If
    End If

    rushBase = rushBase + rushFudge

    If rushBase < 1 Then rushBase = 1

    'rushBase = 1 to 38
    If rushBase <= 38 Then

        If (((playCall <= 2 Or playCall >= 6) And (dLine = 7 Or dLine = 8)) Or ((playCall = 3 Or playCall = 4) And (dLine = 9 Or dLine = 10))) Then

            ' *** STUNTS ***
            Call Rolld100(mainRoll)

            Select Case rushBase

                Case Is <= 15
                    Select Case mainRoll
                        Case 1 To 15:
                            playYds = Int(Rnd(1) * 3) - 2
                        Case 16 To 60:
                            playYds = Int(Rnd(1) * 2) + 1
                        Case 61 To 100:
                            playYds = Int(Rnd(1) * (rushBase * 2.13)) + 1
                    End Select

                Case 16, 17
                    Select Case mainRoll
                        Case 1 To 10:
                            playYds = Int(Rnd(1) * 3) - 2
                        Case 11 To 50:
                            playYds = Int(Rnd(1) * 2) + 1
                        Case 51 To 100:
                            playYds = Int(Rnd(1) * (rushBase * 1.73)) + 1
                    End Select

                Case 18, 19
                    Select Case mainRoll
                        Case 1 To 10:
                            playYds = Int(Rnd(1) * 3) - 2
                        Case 11 To 40:
                            playYds = Int(Rnd(1) * 2) + 1
                        Case 41 To 100:
                            playYds = Int(Rnd(1) * (rushBase * 1.5)) + 1
                    End Select

                Case 20, 21
                    Select Case mainRoll
                        Case 1 To 5:
                            playYds = Int(Rnd(1) * 3) - 2
                        Case 6 To 30:
                            playYds = Int(Rnd(1) * 2) + 1
                        Case 31 To 100:
                            playYds = Int(Rnd(1) * (rushBase * 1.3)) + 1
                    End Select

                Case Is >= 22
                    Select Case mainRoll
                        Case 1 To 5:
                            playYds = Int(Rnd(1) * 3) - 2
                        Case 6 To 20:
                            playYds = Int(Rnd(1) * 2) + 1
                        Case 21 To 100:
                            playYds = Int(Rnd(1) * (rushBase * 1.2)) + 1
                    End Select

            End Select

            GetRushYardage% = playYds

        Else
        
            ' *** REGULAR DEFENSE ***
            
            Call Rolld100(mainRoll)

            If ((playCall <= 2 Or playCall >= 6) And mainRoll <= 50 And (coverage = 7 Or coverage = 9)) Or _
               ((playCall >= 3 And playCall <= 5) And (coverage = 8 And mainRoll <= 50) Or coverage = 10) Or _
               coverage = 11 Then

                Call BlitzYardageRun
                playYds = ydsGained

            Else

                If rushBase > 17 Then

                    playYds = Int(Rnd(1) * 48) + 1

                    Select Case playYds

                        Case 1 To 44
                            playYds = (Int(Rnd(1) * 11) - 1) - (((18 - rushBase) * 2) / 10)

                        Case 45
                            playYds = Int(Rnd(1) * 2 * rushBase) + 1

                        Case 46 To 47
                            playYds = Int(Rnd(1) * rushBase) + 1

                        Case 48
                            playYds = Int(Rnd(1) * 5 * rushBase) + 1

                    End Select

                Else

                    baseBrkawayChance = 10

                    '-- FATIGUE NOT IMPLEMENTED
                    'Increase chance based on defensive fatigue
                    fatigueBonus = 0
                    'fatigueBonus = CInt((1.0 - fatigueLevel%) * chanceScale)

                    adjBrkawayChance = baseBrkawayChance + fatigueBonus

                    If d100% > (100 - Int(Rnd(1) * adjBrkawayChance)) Then

                        ' *** BREAKAWAY ***

                        'Chance of breakaway based on rusher's avg / skill
                        If d100% <= 50 Then
                            'Smaller yardage intervals
                            playYds = Int(Rnd(1) * brkawayYds(rushBase, 1)) + brkawayYds(rushBase, 2)
                        Else
                            'Bigger gains
                            playYds = Int(Rnd(1) * brkawayYds(rushBase, 3)) + brkawayYds(rushBase, 4)
                        End If

                    Else

                        If playCall = 4 Or playCall = 5 Then
                            'Sweep / Option
                            I5 = 1
                        Else
                            I5 = 0
                        End If

                        Call Rolld100(runRoll)

                        'Find index for assigning yardage
                        I6 = 0
                        Do Until I6 > 13 Or runRoll <= stdRunYds(I5, I6)
                            I6 = I6 + 1
                        Loop

                        ' Safeguard in case d100% exceeds the maximum cumulative value in the row
                        If I6 > 14 Then I6 = 14

                        ' Map the final index to yards gained
                        playYds = I6 - 5

                        'Adjust gain based on rusher's avg / skill
                        If d100% <= rushModifier(0, rushBase) Then
                            playYds = playYds + rushModifier(1, rushBase)
                        End If

                    End If

                End If ' Done with non-blitz yardage

            End If 'Done with regular yardage

        End If 'Done with rushBase 38+

    Else

        'rushBase = 39 +
        playYds = Int(Rnd(1) * 48) + 1

        Select Case playYds

            Case 1 To 44
                playYds = (Int(Rnd(1) * 11) - 1) - (((18 - rushBase) * 2) / 10)

            Case 45
                playYds = Int(Rnd(1) * 2 * rushBase) + 1

            Case 46 To 47
                playYds = Int(Rnd(1) * rushBase) + 1

            Case 48
                playYds = Int(Rnd(1) * 5 * rushBase) + 1

        End Select

    End If

    GetRushYardage% = playYds

End Function


'----------------------------------------
'   GetPlaySequencingModifier Function
'----------------------------------------
'Returns an adjustment value for a team's
'run/pass balance, based on the success of
'the most recent plays executed.
'
'Returns:
'  Positive number = Favor runs more
'  Negative number = Favor passes more
'  0 = No adjustment
Function GetPlaySequencingModifier% ()

    Dim modifier As Integer
    modifier = 0

    ' ==============================
    ' RULE 1: STAY HOT
    ' ==============================
    ' If last play had big success, favor that type

    If lastPlayType = 0 And lastPlayYards >= 8 Then
        ' Last RUN gained 8+ yards - stay with running
        modifier = modifier + 15
    End If

    If lastPlayType = 0 And lastPlayYards >= 12 Then
        ' Last RUN gained 12+ yards - REALLY stay with it
        modifier = modifier + 10 ' Total +25
    End If

    If lastPlayType = 1 And lastPlayYards >= 12 Then
        ' Last PASS gained 12+ yards - keep passing
        modifier = modifier - 15
    End If

    If lastPlayType = 1 And lastPlayYards >= 20 Then
        ' Last PASS gained 20+ yards - REALLY keep passing
        modifier = modifier - 10 ' Total -25
    End If

    ' ==============================
    ' RULE 2: MIX IT UP
    ' ==============================
    ' If running same play type repeatedly, switch it up

    ' Two plays in a row of same type
    If lastPlayType = last2PlayType And lastPlayType <> 2 Then
        ' Been running/passing twice, defense adjusts
        If lastPlayType = 0 Then
            ' Two runs in a row, favor pass
            modifier = modifier - 18
        Else
            ' Two passes in a row, favor run
            modifier = modifier + 18
        End If
    End If

    ' Three plays in a row of same type (very predictable!)
    If lastPlayType = last2PlayType And lastPlayType = last3PlayType And lastPlayType <> 2 Then
        ' Been doing same thing 3 times, REALLY switch it up
        If lastPlayType = 0 Then
            ' Three runs, strongly favor pass
            modifier = modifier - 15 ' Total -33 with above
        Else
            ' Three passes, strongly favor run
            modifier = modifier + 15 ' Total +33 with above
        End If
    End If

    ' ==============================
    ' RULE 3: STOP THE BLEEDING
    ' ==============================
    ' After losses, get conservative

    If lastPlayYards < -5 Then
        ' Big loss (sack, TFL), get conservative
        ' Handled separately below for pass-specific logic
        ' But slightly favor runs for safety
        modifier = modifier + 8
    End If

    ' Multiple bad plays in a row - very conservative
    If lastPlayYards < 0 And lastPlayType = 1 And last2PlayType = 1 Then
        ' Two incomplete/negative passes in a row
        ' Get the ball in playmakers' hands safely
        modifier = modifier + 12
    End If

    'Reduce likelihood for heavier run teams
    Select Case teamRushPct

        Case Is >= 65
            'Run-heavy team
            modifier = CInt(modifier * 0.6)

        Case 55 To 64
            'Slightly run heavy
            modifier = CInt(modifier * 0.8)

    End Select

    ' ==============================
    ' RULE 4: MOMENTUM SHIFT
    ' ==============================
    ' *** Not implemented here - needs additional tracking ***
    ' After turnover or change of possession, teams often run first
    ' (This would require tracking "just got ball back")

    GetPlaySequencingModifier% = modifier

End Function


'----------------------------------------
'         GetSackEraAdj% Function
'----------------------------------------
'Era constant added to the sack chance. League sack % (mean of team slot 5)
'moves by era, and the sack roll already carries about 2 x league % - 8
'from the offense and defense numbers, so the constant is about
'K = 15 - 1.5 x league sack % (college), 15.7 - 1.5 x league % (pro).
'League sack % by year comes from the sack table file.
Function GetSackEraAdj% (isPro, eraYear)

    Dim sackAdj
    
    sackAdj = 4

    If isPro = 0 Then
        'College
        Select Case eraYear

            Case Is < 1956: 
                sackAdj = 3 'no data; design baseline 8%
            Case 1956 To 1958: 
                sackAdj = 2 'league 9.0 to 9.2%
            Case 1959 To 1969: 
                sackAdj = 3 'league 7.1 to 8.4%
            Case 1970 To 1971: 
                sackAdj = 2 'league 8.2 to 8.8%
            Case 1972 To 1973: 
                sackAdj = 1 'league 9.4 to 9.5%
            Case 1974 To 1977: 
                sackAdj = 0 'league 9.1 to 10.8%
            Case 1978 To 1980: 
                sackAdj = 1 'league 8.9 to 10.0%
            Case 1981 To 1982: 
                sackAdj = 2 'league 8.3 to 9.1%
            Case 1983 To 1987: 
                sackAdj = 3 'league 7.6 to 8.2%
            Case 1988 To 2001: 
                sackAdj = 4 'league 6.9 to 8.1%
            Case 2002 To 2006: 
                sackAdj = 5 'league 6.6 to 7.2%
            Case 2007 To 2015: 
                sackAdj = 6 'league 5.7 to 6.3%
            Case Else: 
                sackAdj = 5 '2016 on, league 6.2 to 6.8%

        End Select

    Else

        'Pro
        Select Case eraYear
            Case Is < 1928: 
                sackAdj = 1 'league 9 to 11.5%, small noisy league
            Case 1928 To 1987: 
                sackAdj = 4 'league 7.2 to 9.3% (8.0 where no data)
            Case 1988 To 2006: 
                sackAdj = 5 'league 6.2 to 8.0%
            Case 2007 To 2021: 
                sackAdj = 6 'league 5.8 to 6.8%
            Case Else: 
                sackAdj = 5 '2022 on, league 6.8 to 7.2%
        End Select

    End If

    GetSackEraAdj% = sackAdj

End Function


'----------------------------------------
'         GetSackPlayer% Function
'----------------------------------------
'This function determines which defensive
'player should be credited with a sack.
'It determines this based on random chance
'against the cumulative player distribution.
Function GetSackPlayer%

    Dim cumulatieSacks, found
    Dim tgtPlayer, tgtSacks

    cumulativeSacks = 0
    tgtSacks = Int(Rnd(1) * teamSacks(D)) + 1
    tgtPlayer = 0
    found = 0

    Do While tgtPlayer <= 14 And found = 0
        'Find player for sack based on contribution
        cumulativeSacks = cumulativeSacks + playerSacks(D, tgtPlayer)
        If tgtSacks <= cumulativeSacks Then
            found = 1
        Else
            tgtPlayer = tgtPlayer + 1
        End If
    Loop

    'Fallback: dataset didn't add up; force a player
    If found = 0 Then
        tgtPlayer = 0
    End If

    GetSackPlayer% = tgtPlayer

End Function


'----------------------------------------
'        GetSackYardsAdd% Function
'----------------------------------------
'This function determines extra yards lost 
'per sack by era (pro only). 
'Real NFL yards per sack:
'   8.2 (1970), 8.35 (1977), 7.9 (1980), 
'   7.6 (1985), 7.0 (1990), 6.6 (1995 on);
'Sack yardage lines are fitted to the modern 
'value of 6.65, so these are the gaps.
Function GetSackYardsAdd% (isPro, eraYear)

    extra! = 0

    If isPro <> 0 Then

        Select Case eraYear

            Case Is <= 1980: 
                extra! = 1.5

            Case 1981 To 1987: 
                extra! = 1

            Case 1988 To 1992: 
                extra! = .5

            Case Else: 
                extra! = 0

        End Select

    End If

    wholeYds = Int(extra!)

    'A fraction is applied by a random draw so the average matches
    If Rnd(1) < extra! - wholeYds Then 
        wholeYds = wholeYds + 1
    End If

    GetSackYardsAdd% = wholeYds

End Function


'----------------------------------------
'        GetSneakChance% Function
'----------------------------------------
'This function returns the chance that
'the active team QB is going to run a
'sneak play (based on mobility)
Function GetSneakChance%

    Select Case qbMobility(P1)

        Case 1 To 2
            '16%, 22%
            sneakChance = (qbMobility(P1) * 6) + 10

        Case 3 To 4
            '36%, 43
            sneakChance = (qbMobility(P1) * 7) + 15

        Case 5 To 6
            '50%, 58%
            sneakChance = (qbMobility(P1) * 8) + 10

        Case 7 To 8
            '66%, 74%
            sneakChance = (qbMobility(P1) * 8) + 10

        Case 9
            '86%
            sneakChance = (qbMobility(P1) * 9) + 5

    End Select

    sneakChance = (sneakChance * GetSneakEraPct%(teamYears(P1))) / 100

    'Set chance for callign sneak plays in the "tush push"
    'era. Data covers 2022-25 only, so earlier years keep
    'the scaled table. Team names must match the file exactly.
    If (teamYears(P1) >= 2022 And teamYears(P1) <= 2025) Then

        teamName$ = RTrim$(Right$(gameTeams$(P1), Len(gameTeams$(P1)) - 3))

        Select Case teamName$

            Case "PHILADELPHIA"
                sneakChance = 65

            Case "BUFFALO"
                sneakChance = 39

            Case "PITTSBURGH"
                If teamYears(P1) = 2025 Then
                    'Most calls of the "tush push" were taken
                    'by TE (Heyward), not the QB
                    sneakChance = 6
                Else
                    sneakChance = 36
                End If

            Case "DENVER"
                sneakChance = 36

        End Select

    End If

    'Sneak on 17.4% of 3rd-and-1 plays (127% of average)
    'and 24.7% of 4th-and-1 (90% of average)
    If currDown = 4 Then
        sneakChance = (sneakChance * 127) / 100
    Else
        sneakChance = (sneakChance * 90) / 100
    End If

    If sneakChance > 95 Then sneakChance = 95

    GetSneakChance% = sneakChance

End Function



'----------------------------------------
'        GetSneakEraPct% Function
'----------------------------------------
'This functions scales the chance for a
'Before 2001 and 2017-21 are assumptions:
'   no data found to back this up.
'The same also applies college.
Function GetSneakEraPct% (yr)

    Select Case yr

        Case Is <= 2001
            GetSneakEraPct% = 26

        Case 2002 To 2016
            GetSneakEraPct% = 26 - (((yr - 2001) * 16) / 15)

        Case 2017 To 2021
            GetSneakEraPct% = 10 + ((yr - 2016) * 5)

        Case Else
            'Data says 40% but 3% are not
            'carried by the QB
            GetSneakEraPct% = 37

    End Select

End Function


'----------------------------------------
'          GetTeamYear Function
'----------------------------------------
'This function determines the 4-digit
'team year from the team loaded by the
'file. It uses the 2 digit year to make
'assumptions. (00 to 24 are year 2000.)
'The earliest years of pro football began
'in 1925, so years 00 to 24 are safe to
'be considered as 2000's
Function GetTeamYear% (yearFromName$)

    teamYear% = Val(RTrim$(yearFromName$))

    'For 2-digit years
    If teamYear% >= 0 And teamYear% < 25 Then
        GetTeamYear% = 2000 + teamYear%
    End If

    If teamYear% >= 25 And teamYear% <= 99 Then
        GetTeamYear% = 1900 + teamYear%
    End If

End Function


'--------------------------------------------
'          IsOffensePC Function
'--------------------------------------------
'This function returns TRUE if the computer
'is on offense
Function IsOffensePC
    
    IsOffensePC = (playerMode = 1 And compTeam = P1) Or playerMode = 2

End Function


'--------------------------------------------
'          IsDefensePC Function
'--------------------------------------------
'This function returns TRUE if the computer
'is on defense
Function IsDefensePC

    IsDefensePC = (playerMode = 1 And compTeam = D) Or playerMode = 2

End Function


'--------------------------------------------
'          IsOffenseHuman Function
'--------------------------------------------
'This function returns TRUE if a human player
'is on offense
Function IsOffenseHuman

    IsOffenseHuman = Not IsOffensePC

End Function


'--------------------------------------------
'          IsDefenseHuman Function
'--------------------------------------------
'This function returns TRUE if a human player
'is on defense
Function IsDefenseHuman

    IsDefenseHuman = Not IsDefensePC

End Function


'----------------------------------------
'         IsTouchdown Function
'----------------------------------------
'This function checks the yard line against
'our tolerance level to see if the ball
'is close to enough 1o 100 to allow a TD
Function IsTouchdown (checkYdLine As Single)

    IsTouchdown = (checkYdLine >= 100 - YDS_TOLERANCE!)

End Function


'----------------------------------------
'           IsSafety Function
'----------------------------------------
'This function checks the yard line against
'our tolerance level to see if the ball
'is close to enough 1o 0 to allow a safety
Function IsSafety (checkYdLine As Single)

    IsSafety = (checkYdLine < YDS_TOLERANCE!)

End Function


'----------------------------------------
'     KOTouchedOOBFraction# Function
'----------------------------------------
' A kickoff out of bounds after being
' touched ONLY by the receiving team is
' a flat spot foul - receivers take the
' ball at the inbounds spot where it
' crossed. No relative offset yards apply
' here, unlike later eras (1987+).
' Calculation is a triangular distribution
' of the average kick distance. This models
' a kick drifting out sideways mid-flight.
' This does not apply for an intentional
' squib (too short) or a near-full-distance
' kick (too long).
Function KOTouchedOOBFraction# ()

    Const KO_OOB_LO# = 0.5
    Const KO_OOB_PEAK# = 0.75
    Const KO_OOB_HI# = 0.95

    Dim u As Double
    Dim splitPoint As Double
    u = Rnd
    splitPoint = (KO_OOB_PEAK# - KO_OOB_LO#) / (KO_OOB_HI# - KO_OOB_LO#)

    If u < splitPoint Then
        KOTouchedOOBFraction# = KO_OOB_LO# + Sqr(u * (KO_OOB_HI# - KO_OOB_LO#) * (KO_OOB_PEAK# - KO_OOB_LO#))
    Else
        KOTouchedOOBFraction# = KO_OOB_HI# - Sqr((1 - u) * (KO_OOB_HI# - KO_OOB_LO#) * (KO_OOB_HI# - KO_OOB_PEAK#))
    End If

End Function



'----------------------------------------
'      kickReturnFoulSpot% Function
'----------------------------------------
'This determines where in the path of a
'special teams return that a foul may
'have occurred. It always after the spot
'of the return - never in the backfield.
Function kickReturnFoulSpot% (catchYard!, returnDistance)

    ' Divide return into four zones with different probabilities
    Dim foulSpot, zoneRoll, zoneSize

    'Each zone is 1/4 of the return
    zoneSize = returnDistance / 4

    Call Rolld100(zoneRoll)

    Select Case zoneRoll

        Case Is <= 10
            ' Zone 1: Early return (low probability - finding space)
            foulSpot = catchYard! + Int(Rnd * zoneSize)

        Case 11 To 60
            ' Zone 2: Heavy blocking zone (high probability)
            foulSpot = catchYard! + zoneSize + Int(Rnd * zoneSize)

        Case 61 To 90
            ' Zone 3: Downfield pursuit blocks (medium probability)
            foulSpot = catchYard! + (zoneSize * 2) + Int(Rnd * zoneSize)

        Case 91 To 100
            ' Zone 4: Deep return (low probability - broken play)
            foulSpot = catchYard! + (zoneSize * 3) + Int(Rnd * zoneSize)

    End Select

    ' Bounds check
    If foulSpot < 1 Then foulSpot = 1
    If foulSpot > 99 Then foulSpot = 99

    kickReturnFoulSpot% = foulSpot

End Function


'----------------------------------------
'           MinValue! Function
'----------------------------------------
'This functions returns the smallest of
'2 values sent for comparison.
Function MinValue! (valueA As Single, valueB As Single)

    If valueA < valueB Then
        MinValue! = valueA
    Else
        MinValue! = valueB
    End If

End Function


'----------------------------------------
'      OffenseAttacksRight% Function
'----------------------------------------
Function OffenseAttacksRight% ()

    'Which way the offense (P1) is moving on the field display: 1 = right, 0 = left
    If isOT = 1 And overtimeOpt >= 3 And overtimeOpt <= 5 Then
        'College overtime: both possessions attack the end chosen for the period
        OffenseAttacksRight% = otEndDir
    Else
        'Home team moves right in odd quarters, visiting team in even quarters
        OffenseAttacksRight% = TeamDirection(P1, quarter)
    End If

End Function


'----------------------------------------
'     OutOfBoundsStopsClock% Function
'----------------------------------------
'NFL / Pro
'   clock stops until the snap in the last 2:00
' of the 1st half and last 5:00 of the 2nd half
'College
'   clock stops in last 2:00 of each half
'Otherwise, the clock restarts on the ready signal
Function OutOfBoundsStopsClock% ()

    Dim stopsClock

    stopsClock = 0

    If ruleOptType <> 0 Then
        If ruleOptPro < 3 Or (ruleOptPro = 3 And teamYears(impactTeam) < 1990) Then
            stopsClock = 1
        Else
            If (quarter = 2 And gameClock! <= 120) Or (quarter >= 4 And gameClock! <= 300) Then
                stopsClock = 1
            End If
        End If
    Else
        If (quarter = 2 Or quarter >= 4) And gameClock! <= 120 Then
            stopsClock = 1
        End If
    End If

    OutOfBoundsStopsClock% = stopsClock

End Function


'----------------------------------------
'      OTTwoPointRequired% Function
'----------------------------------------
Function OTTwoPointRequired% ()
    'College overtime: after a touchdown only a 2-point try is allowed
    '(this also covers the alternating 2-point rounds, which start later)
    '  Option 3 (1996-2018): from the 3rd OT (quarter 7); rule adopted for 1997
    '  Option 4 (2019-2020): from the 3rd OT (quarter 7); alternating from the 5th
    '  Option 5 (2021+):     from the 2nd OT (quarter 6); alternating from the 3rd
    OTTwoPointRequired% = 0

    If isOT = 1 Then
        If (overtimeOpt = 3 And quarter >= 7 And teamYears(impactTeam) >= 1997) Or _
           (overtimeOpt = 4 And quarter >= 7) Or _
           (overtimeOpt = 5 And quarter >= 6) Then
            OTTwoPointRequired% = 1
        End If
    End If

End Function


'----------------------------------------
'     patEnforcementChance% Function
'----------------------------------------
'This function performs a series of checks
'to determine if a team would be likely
'to enforce a scoring penalty on the PAT,
'as opposed to the kickoff (which usually
'is seen as having the better value)
Function patEnforcementChance%

    Dim scoreDiffOff

    scoreDiffOff = score(P1, 0) - score(D, 0)

    If convChoice = 2 Then
        If Abs(scoreDiffOff) > 17 Then
            'Blowout scenario - field position
            'could be more helpful
            patChoicePct = 70
        Else
            'Already were trying for 2
            'Let's do it closer up
            patChoicePct = 100
        End If
    Else
        'Default to primarily enforcing on kickoff
        'Field position is usually more valuable
        '15 yds on a kickoff = opponent starts ~10 yards further back
        '  Kickoff = ~0.5 points expected value
        '  PAT = ~0.03 points expected value
        patChoicePct = 10
    End If

    If (convChoice = 1 And quarter = 4 And Abs(scoreDiffOff) <= 8 And gameClock! < 480) Then

        '1-3 pt deficit: Really need this point
        If (scoreDiffOff >= -3 And scoreDiffOff < 0) Then
            '40% PAT | 60% Kickoff
            patChoicePct = 40
        End If

        '7-8 pt deficit: Might want better field position on next possession
        If (scoreDiffOff >= -8 And scoreDiffOff <= -7) Then
            '20% PAT | 80% Kickoff
            patChoicePct = 20
        End If

        'Tied or up slightly: Field position more valuable
        If (scoreDiffOff >= 0 And scoreDiffOff <= 3) Then
            '15% PAT | 85% Kickoff
            patChoicePct = 15
        End If
    End If

    'Heavy Wind | heavy rain
    '------------------------------
    If (convChoice = 1 And climate(2) < -3 Or climate(5) = 2) Then
        'Kicking is harder, closer is better
        '35% PAT | 65% Kickoff
        patChoicePct = 35
    End If

    'Inaccurate kicker
    kickerAvgPct = (kickerFGPct(P1, activeKicker(P1)) * 5) + 25
    If (convChoice = 1 And kickerAvgPct < 85) Then
        '30% PAT | 70% Kickoff
        patChoicePct = 30
    End If

    patEnforcementChance% = patChoicePct

End Function


'----------------------------------------
'         PuntDistance% Function
'----------------------------------------
'This functions calculates the distance
'for a punt, based on the punter's stored
'value (which is calculated on a scale from
'their original raw average.
Function PuntDistance% (puntType)

    Dim adjDistance, baseDistance, punterBase
    Dim rollAvg As Single

    punterBase = ydsPerPunt(P1, 0)

    ' Bell curve: average of 3 rolls gives normal-ish distribution
    rollAvg = (Rnd(1) + Rnd(1) + Rnd(1)) / 3

    ' Base reflects punter skill, small scaling
    baseDistance = punterBase + 20 + Int(rollAvg * (28 + punterBase))

    If puntType = 5 Then
        'Add 10 yds to account for the punt rolling without a returner,
        'along with a very likely flat trajectory
        baseDistance = baseDistance + 10
    Else
        'puntType = 1
        'If an average punt would reach the end zone, the punter is trying
        'to pin the opponent inside the 5 instead of booming it for a touchback.
        'The end result is roughly (distance to goal - 3), plus the usual random noise.
        If (100 - ydLine) <= ((punterBase * 2) + 28) Then
            baseDistance = baseDistance + (100 - ydLine) - (31 + punterBase * 2)
        End If
    End If

    If climate(1) <> 0 Then

        Select Case climate(0)

            Case P1 'Tailwind
                adjDistance = Int(Rnd(1) * 7) - 3 - climate(1)

            Case D 'Headwind
                adjDistance = Int(Rnd(1) * 7) - 3 + climate(1)

            Case 2 'Crosswind
                adjDistance = Int(Rnd(1) * 7) - 3 + (climate(1) * .5)

        End Select

    End If

    PuntDistance% = baseDistance + adjDistance

End Function


'----------------------------------------
'        PuntNoReturnPct% Function
'----------------------------------------
'This function determines the chance (%)
'that a punt is NOT returned, by where it
'lands (receiving team's yard line)
'Shaped by NFL 2022-23 data; scaled to each
'era's return rate
'College uses the same data
Function PuntNoReturnPct% (recvYdLine!)

    Dim era, pct0, pct1, pct2, pct3

    'Era: 0 = to 1961, 1 = 1962-73, 2 = 1974-93, 3 = 1994-2007, 4 = 2008-22, 5 = 2023+
    If ruleOptType = 0 Then
        Select Case ruleOptColl
            Case 0: era = 1
            Case 1 To 6: era = 2
            Case 7 To 8: era = 3
            Case Else: era = 4
        End Select
    Else
        Select Case ruleOptPro
            Case 0: era = 0
            Case 1: era = 1
            Case 2 To 3: era = 2
            Case 4: era = 3
            Case 5 To 8: era = 4
            Case Else: era = 5
        End Select
    End If

    'Not returned (%): beyond the 25 / 21-25 / 11-20 / inside the 10
    Select Case era
        Case 0: pct0 = 28: pct1 = 25: pct2 = 34: pct3 = 53 'returned 60%
        Case 1: pct0 = 43: pct1 = 40: pct2 = 47: pct3 = 62 'returned 48%
        Case 2: pct0 = 37: pct1 = 34: pct2 = 42: pct3 = 59 'returned 53%
        Case 3: pct0 = 43: pct1 = 40: pct2 = 47: pct3 = 62 'returned 48%
        Case 4: pct0 = 47: pct1 = 45: pct2 = 51: pct3 = 65 'returned 44%
        Case 5: pct0 = 49: pct1 = 47: pct2 = 53: pct3 = 67 'returned 43%
    End Select

    Select Case recvYdLine!
        Case Is > 25: PuntNoReturnPct% = pct0
        Case Is > 20: PuntNoReturnPct% = pct1
        Case Is > 10: PuntNoReturnPct% = pct2
        Case Else: PuntNoReturnPct% = pct3
    End Select

End Function



'----------------------------------------
'          RoundHalfUp% Function
'----------------------------------------
Function RoundHalfUp% (decimal!)

    'Have to take floating point precision into account
    RoundHalfUp% = Int(decimal! + 0.5001)

    'To handle negatives more symettrically:
    'RoundHalfUp% = Sgn(x!) * Int(Abs(x!) + 0.5001)

End Function


'----------------------------------------
'            RoundTo1 Function
'----------------------------------------
'Rounds the target float to 1 place
'Useful for storing a fixed # of decimal
'places in a float
Function RoundTo1! (decimal!)

    RoundTo1! = Fix(decimal! * 10 + Sgn(decimal!) * .5) / 10

End Function


'----------------------------------------
'            RoundTo2 Function
'----------------------------------------
'Rounds the target float to 2 places
'Useful for storing a fixed # of decimal
'places in a float
Function RoundTo2! (decimal!)

    RoundTo2! = Fix(decimal! * 100 + Sgn(decimal!) * .5) / 100

End Function


'----------------------------------------
'          RunnerIsQB% Function
'----------------------------------------
'This function determines if the current
'chosen runner is a QB.
'Returns 1 when the rusher index from the
'list is a quarterback, else 0.
Function RunnerIsQB% (teamIdx, rowIdx)

    Dim isQB

    isQB = 0

    If rowIdx = qbRushIdx(teamIdx, 0) Or rowIdx = qbRushIdx(teamIdx, 1) Or rowIdx = qbRushIdx(teamIdx, 2) Or rowIdx = qbRushIdx(teamIdx, 3) Then
        isQB = 1
    End If

    If rbacks$(teamIdx, rowIdx) = qbacks$(teamIdx, qbNumber(teamIdx)) Then
        isQB = 1
    End If

    RunnerIsQB% = isQB

End Function


'----------------------------------------
'        runnerOverused% Function
'----------------------------------------
'This determines if the target RB has
'been overused. This is to help ensure
'the game can handle things such as the
'"wishbone" factor, or a user spamming
'rushers with high average but little
'real-world use
Function runnerOverused% (rbIdx)

    Dim RBAvgContrib, RBCurrContrib

    RBCurrContrib = gameStatsPlayer(P1, rbIdx, 0) / gameStatsTeam(P1, 1)
    RBAvgContrib = indRushPct(P1, rbIdx) / 100 + .1
    
    'Check if rusher has more than 20 attempts, and they've contributed
    'more than their average share
    If gameStatsTeam(P1, 1) >= 20 And RBCurrContrib > RBAvgContrib Then
        runnerOverused% = 1
    Else
        runnerOverused% = 0
    End If

End Function


'----------------------------------------
'        scrambleChance Function
'----------------------------------------
'Chance (%) that a dropback becomes a scramble.
'Base rates are tied to mobility rating
'Data used is NFL 2016-23 scrambles per 1000 dropbacks (smoothed)
'Pass-type weights (% of the average) are assumptions (no data to match)
'   ratePer1000 = scramble rate per 1000 dropbacks
Function scrambleChance% (qbContrib)

    Dim ratePer1000, typeWeight, whole
    Dim chance!

    Select Case qbMobility(P1)

        Case 1: ratePer1000 = 18

        Case 2: ratePer1000 = 35

        Case 3: ratePer1000 = 45

        Case 4: ratePer1000 = 60

        Case 5: ratePer1000 = 70

        Case 6: ratePer1000 = 75

        Case 7: ratePer1000 = 80

        Case 8: ratePer1000 = 90

        Case 9: ratePer1000 = 100

        Case Else: ratePer1000 = 0

    End Select

    typeWeight = 0

    Select Case playCall

        Case 9, 10, 13
            'short pass
            typeWeight = 80

        Case 11, 14, 16, 17
            'medium / sideline / rollout
            typeWeight = 105

        Case 12, 15
            'long pass
            typeWeight = 130

        Case 18
            'pass on fake kick
            typeWeight = 150

    End Select

    chance! = ratePer1000 * typeWeight / 1000

    'College: stats are recorded as reduced by 15% (your number, kept as is)
    If ruleOptType = 0 Then
        chance! = chance! * 1.15
    End If

    '3rd/4th and 20+ to go
    'real scramble rate is about 30% lower (3.6% vs 5.3%)
    If currDown >= 3 And ydsToFirst >= 20 Then
        chance! = chance! * 0.7
    End If

    'Round up or down by the leftover fraction, so the average stays exact
    whole = Int(chance!)
    If Rnd(1) < chance! - whole Then
        whole = whole + 1
    End If

    scrambleChance = whole

End Function


'----------------------------------------
'     ShouldUseQuickPassing Function
'----------------------------------------
'Returns TRUE if recent plays suggest we should
'use quick/safe passing (screens, 3-step drops).
'
'Call this AFTER determining we're passing, to
'decide WHAT TYPE of pass to call.
Function ShouldUseQuickPassing% ()

    ShouldUseQuickPassing% = 0

    ' ========================================
    ' POST-SACK RECOVERY
    ' ========================================
    ' Just got sacked - get ball out quick

    If lastPlayType = 1 And lastPlayYards <= -5 Then
        ' Sacked on last play, go quick
        ShouldUseQuickPassing% = True
        Exit Function
    End If

    ' ========================================
    ' PRESSURE BUILDING
    ' ========================================
    ' Multiple passes with minimal/negative yards

    If lastPlayType = 1 And last2PlayType = 1 Then
        If lastPlayYards <= 2 Then
            ' Last two plays were passes with little success
            ' Simplify and get ball out quick
            ShouldUseQuickPassing% = 1
            Exit Function
        End If
    End If

    ' ========================================
    ' THIRD-AND-LONG AFTER SACK
    ' ========================================
    ' Got sacked, now facing 3rd-and-long
    ' Sometimes better to throw quick and punt than risk another sack

    If currDown = 3 And ydsToFirst >= 12 And lastPlayYards < -3 Then
        ' 3rd-and-long after loss, 40% chance of quick pass
        If d100% <= 40 Then
            ShouldUseQuickPassing% = 1
            Exit Function
        End If
    End If

End Function


'----------------------------------------
'          ShownYards% Function
'----------------------------------------
' Displays a whole-yard gain for any
' play-by-play. Uses the difference between
' the spots as the field display rounds them
' (how official scorers count yardage)
Function ShownYards% (startYL!, gain!)

    ShownYards% = RoundHalfUp%(startYL! + gain!) - RoundHalfUp%(startYL!)

End Function


'----------------------------------------
'         SneakGainYds! Function
'----------------------------------------
'This function determines the gain on a
'SUCCESSFUL QB sneak, in whole yards.
'   Of sneaks that gain 1+ yard:
'       34% gain 1
'       47% gain 2
'       15% gain 3
'       4% gain 4+
'       (mean 1.9)
'Failures (-.3 to .2) are handled by the
'defense logic in the calling routine
'Source: NFL 2022-25 (1,180 sneaks, nflverse + FTN charting):
Function SneakGainYds!

    Dim roll

    Call Rolld100(roll)

    Select Case roll

        Case 1 To 34
            SneakGainYds! = 1

        Case 35 To 81
            SneakGainYds! = 2

        Case 82 To 96
            SneakGainYds! = 3

        Case Else
            '4 to 6
            SneakGainYds! = Int(Rnd(1) * 3) + 4

    End Select

End Function


'----------------------------------------
'         SpotPhraseStr$ Function
'----------------------------------------
'This functions converts the current ball
'position / yard line to a phrase that
'best represents a user-friendly value
Function SpotPhraseStr$ (rawYd As Single, includeYardLine As Integer)

    Dim distToGoal As Single, roundedYd As Integer

    Dim phraseStr$

    If rawYd > 50 Then
        'This should always arrive <= 50, but guard just in case
        distToGoal = 100 - rawYd
    Else
        distToGoal = rawYd
    End If

    If distToGoal < 0 Then distToGoal = 0

    If distToGoal < 0.5 Then
        phraseStr$ = "INSIDE THE 1"
    Else
        roundedYd = RoundHalfUp%(distToGoal)
        phraseStr$ = "AT THE" + Str$(roundedYd)
    End If

    If includeYardLine = 1 Then
        phraseStr$ = phraseStr$ + " YARD LINE"
    End If

    SpotPhraseStr$ = phraseStr$

End Function


'----------------------------------------
'        SpikeSupported% Function
'----------------------------------------
'Determine if the rules set allows for
'spiking the ball to stop the clock
'Legal from 1990 (college and pro)
Function SpikeSupported% ()

    Dim canSpike

    canSpike = 1

    If ruleOptType = 0 Then

        If ruleOptColl < 5 Then
            canSpike = 0
        End If
        If ruleOptColl = 5 And teamYears(impactTeam) < 1990 Then
            canSpike = 0
        End If

    Else

        If ruleOptPro < 3 Then
            canSpike = 0
        End If
        If ruleOptPro = 3 And teamYears(impactTeam) < 1990 Then
            canSpike = 0
        End If

    End If

    SpikeSupported% = canSpike

End Function


'----------------------------------------
'         TeamDirection Function
'----------------------------------------
'This function determiens which physical
'direction (1=right, 0=left) the given team
'(1=home, 0=visiting) is attacking for
'this quarter.
Function TeamDirection (team, quarter)
    homeDir = quarter Mod 2

    If team = 1 Then
        TeamDirection = homeDir
    Else
        TeamDirection = 1 - homeDir
    End If

End Function


'----------------------------------------
'      ThrowAwaySupported% Function
'----------------------------------------
'This function determines if the rules
'allow throwing the ball out of bounds
'to stop the clock
'(previously it was considered int'l grounding
Function ThrowAwaySupported% ()

    Dim canThrowaway
    canThrowaway = 1

    If ruleOptType = 0 Then
        If ruleOptColl < 2 Then
            ThrowAwaySupported% = 0
        End If
        If ruleOptColl = 2 And teamYears(impactTeam) < 1982 Then
            ThrowAwaySupported% = 0
        End If
    End If

    ThrowAwaySupported% = canThrowaway

End Function


'----------------------------------------
'          TickerTime Function
'----------------------------------------
'This subroutine determines which of the
'pre-determined time intervals the ticker
'display should be using.
Function TickerTime% (timeInterval, X)

    Shared tickerStart

    tickerIdx = timeInterval + (tickerStart - ST%(X)) * 3

    If tickerIdx < 0 Then tickerIdx = 0
    If tickerIdx > 14 Then tickerIdx = 14
    If gameOver = 1 Then tickerIdx = 14

    TickerTime% = tickerIdx

End Function


'----------------------------------------
'        TwoMinSupported% Function
'----------------------------------------
'This functions returns a value based on
'whether the current feature set supports
'a 2-minute warning
Function TwoMinSupported%

    'Pro rules from 1942 (commonly cited start; unverified),
    'College from 2024 (the two-minute timeout)
    If (ruleOptType <> 0 And ((ruleOptPro = 0 And teamYears(impactTeam) >= 1942) Or (ruleOptPro > 0))) Or _
        (ruleOptType = 0 And ruleOptColl >= 11 And teamYears(impactTeam) >= 2024) Then
        TwoMinSupported% = 1
    Else
        TwoMinSupported% = 0
    End If

End Function


'----------------------------------------
'        TwoMinuteStart! Function
'----------------------------------------
'Deternines when end-of-half clock management
'should begins
'If there is a 2-minute warning, start then.
'Otherwise, start one play earlier
' (a running-clock play takes 33-37 seconds)
Function TwoMinuteStart! ()

    If TwoMinSupported% = 1 Then
        TwoMinuteStart! = 120
    Else
        TwoMinuteStart! = 155
    End If

End Function


'----------------------------------------
'       TwoPtTrySupported% Function
'----------------------------------------
'NFL: from 1994
'College: from 1958
'WFL action point
'AFL, USFL: always
Function TwoPtTrySupported% ()

    TwoPtTrySupported% = 1

    If ruleOptType = 1 And ruleOptPro < 4 Then
        TwoPtTrySupported% = 0
    End If

    If ruleOptType = 0 And ruleOptColl = 0 And teamYears(impactTeam) < 1958 Then
        TwoPtTrySupported% = 0
    End If

    If OTTwoPointRequired% = 1 Then
        TwoPtTrySupported% = 1
    End If

End Function


'----------------------------------------
'        MaxPtsPerScore% Function
'----------------------------------------
'This functions returns the most points
'one possession is worth:
'TD + 2-point try (or the WFL action point) = 8,
'TD + PAT = 7
Function MaxPtsPerScore% ()

    If TwoPtTrySupported% = 1 Then
        MaxPtsPerScore% = 7
    Else
        MaxPtsPerScore% = 8
    End If

End Function

'----------------------------------------
'        WindFavoredTeam Function
'----------------------------------------
'This function determines which team
'(1=home, 0=visiting) currently has wind,
'given a fixed screen dir. and quarter.
Function WindFavoredTeam (windScreenDir, quarter)

    homeDir = quarter Mod 2

    If windScreenDir = homeDir Then
        WindFavoredTeam = 1
    Else
        WindFavoredTeam = 0
    End If

End Function


'----------------------------------------
'       YardageResultStr$ Function
'----------------------------------------
'This functions converts the play yardage
'gained into unique PBP based on gains.
Function YardageResultStr$ (prefix$, zeroLittlePhrase$, zeroLinePhrase$)

    Dim shownGain
    Dim gainVerb$, loseVerb$, resultStr$, yardText$

    If d100% < 50 Then
        gainVerb$ = "GAINS"
        loseVerb$ = "LOSES"
    Else
        gainVerb$ = "GAINED"
        loseVerb$ = "LOST"
    End If

    'Whole-yard gain as the spots show it
    If IsTouchdown(ydsGained + ydLine) Then
        'Touchdown is only worth yards left on the field
        '(a score from inside the 1 counts as 1 yard)
        shownGain = ShownYards%(ydLine, 100 - ydLine)
        If shownGain < 1 Then shownGain = 1
    Else
        shownGain = ShownYards%(ydLine, ydsGained)
    End If

    If shownGain = 0 Then

        '"Gains a little" only when he actually moved forward
        If ydsGained > 0 And d100% > 50 Then
            resultStr$ = prefix$ + " " + gainVerb$ + " " + zeroLittlePhrase$
        Else
            resultStr$ = prefix$ + " " + zeroLinePhrase$ + " THE LINE OF SCRIMMAGE"
        End If

    Else

        yardText$ = YardsGainedStr$(Abs(shownGain))

        If shownGain < 0 Then
            resultStr$ = prefix$ + " " + loseVerb$
        Else
            resultStr$ = prefix$ + " " + gainVerb$
        End If
        
        resultStr$ = resultStr$ + " " + yardText$ + YardUnit$(yardText$)

    End If

    YardageResultStr$ = resultStr$

End Function


'----------------------------------------
'          YardLineStr$ Function
'----------------------------------------
'This functions converts the current ball
'position / yard line to a string that
'best represents a user-friendly value
Function YardLineStr$ (rawYd As Single)

    Dim distToGoal As Single, roundedYd As Integer

    If rawYd < 0 Then rawYd = 0
    If rawYd > 100 Then rawYd = 100

    If distToGoal > 50 Then
        distToGoal = 100 - rawYd
    Else
        distToGoal = rawYd
    End If

    If distToGoal <= 1 Then
        YardLineStr$ = "1"
    Else
        roundedYd = RoundHalfUp%(rawYd)
        If roundedYd <= 50 Then
            YardLineStr$ = Str$(roundedYd)
        Else
            YardLineStr$ = Str$(100 - roundedYd)
        End If
    End If

End Function


'----------------------------------------
'       YardsGainedStr$ Function
'----------------------------------------
'This functions converts a yardage value
'(ie, from a play gain / loss) to print-
'able string vaues. This will also force
'the output to 1 decimal place.
Function YardsGainedStr$ (sourceYds!)

    Dim tenths As Long, absTenths As Long
    Dim wholePart As Long, decPart As Long
    Dim decStr As String

    tenths = Fix(sourceYds! * 10 + Sgn(sourceYds!) * .5)
    wholePart = Abs(tenths) \ 10
    decPart = Abs(tenths) Mod 10

    If decPart = 0 Then
        decStr = LTrim$(Str$(wholePart))
    Else
        decStr = LTrim$(Str$(wholePart)) + "." + LTrim$(Str$(decPart))
    End If

    If tenths < 0 Then decStr = "-" + decStr

    YardsGainedStr$ = decStr

End Function


'----------------------------------------
'           YardUnit$ Function
'----------------------------------------
'This function prints the word "yard" as
'either singular or plural for a whole-yard
'string
Function YardUnit$ (yardString$)

    If yardString$ = "1" Then
        YardUnit$ = " YARD"
    Else
        YardUnit$ = " YARDS"
    End If

End Function


Sub CountGames ()

    Shared teamRatings()

    Shared previousYear$

    Shared scheduleAP%(), scheduleNG%()

    Shared scheduleYN$()

    'Read Schedule Data
    scheduleFile$ = _OpenFileDialog$("Choose Schedule file", diskPaths$(3), "*.SCD", "Schedule files [.SCD]")

    'Choose Team File
    Color 15, 0
    Cls

    Call MenuBox(6, 8, 61, 7, 15, 4)

    Locate 7, 32

    Locate , 12: Print "ENTER DISK ID: "
    Print
    Locate , 12: Print "THE DISK ID IS USUALLY THE LAST TWO DIGITS OF THE"
    Locate , 12: Print "SEASON DISK YOU ARE PLAYING FROM (IE. 89, 76, 67)."
    Print
    Locate , 12: Print "HIT <ENTER> TO USE PREVIOUS ID"

    I$ = GetKeyPress$

    If I$ <> Chr$(27) Then

        If I$ <> Chr$(13) Then

            Locate 7, 27: Print I$;

            NY$ = ""

            Do Until NY$ = Chr$(13)

                NY$ = GetKeyPress$

                If NY$ = Chr$(8) And Len(I$) >= 1 Then
                    col% = Pos(0)
                    I$ = Left$(I$, (Len(I$) - 1))
                    Locate , col% - 1
                    Print " ";
                    Locate , col% - 1
                Else
                    I$ = I$ + NY$
                    Print NY$;
                End If

            Loop

            I$ = Left$(I$, (Len(I$) - 1))

            If Not (I$ = "" And yearNumber$ <> "") Then

                yearNumber$ = RTrim$(I$)
                Erase teamNames$
                numberTeams = 0

                Cls

                If Not _FileExists(diskPaths$(0) + TEAM_FILE_NAME$ + "." + yearNumber$) Then

                    MsgText$ = "NO TEAMS WERE FOUND MATCHING THAT ID... PRESS ANY KEY TO SELECT ANOTHER ID"
                    BoxWidth = 20
                    BoxHeight = (Len(MsgText$) / BoxWidth) + 3 'top and box lines + 1 extra
                    Locate ((LAST_ROW - BoxHeight) / 2), (80 - ((BoxWidth + 2) / 2))
                    Call CSMsgBox(MsgText$, BoxWidth, Pass)
                    I$ = GetKeyPress$
                    Call CSMsgBox("", 0, Pass)
                    Exit Sub

                Else

                    Open diskPaths$(0) + TEAM_FILE_NAME$ + "." + yearNumber$ For Random As #1 Len = TEAM_SIZE_BYTES

                    fileLength& = LOF(1)

                    Field #1, 15 As Q$(0)

                    numberTeams = fileLength& / TEAM_SIZE_BYTES

                    For teamIdx = 1 To numberTeams
                        Get #1, teamIdx
                        'numberTeams = numberTeams + 1
                        teamNames$(teamIdx) = Q$(0)
                        teamIndex%(teamIdx) = teamIdx
                    Next teamIdx

                    Close #1

                End If 'Done checking if file exists

            End If 'Done checking for blank year number

            previousYear$ = yearNumber$

        Else

            yearNumber$ = previousYear$

        End If 'Done checking for ENTER key

    End If 'Done checking for ESC

    'Process schedule file
    If scheduleFile$ <> "" And numberTeams > 0 Then

        Call LoadScheduleInfo(scheduleFile$)

        Open "GamesCount" For Append As #3
        Print #3, "TeamName,NumberGames"

        'Loop through each team
        For currTeam = 1 To numberTeams

            totalGames = 0

            'Process each game in schedule
            For I = 1 To scheduleAP%(0)

                scheduleYN$(I, 0) = RTrim$(scheduleYN$(I, 0))
                scheduleYN$(I, 1) = RTrim$(scheduleYN$(I, 1))

                If currTeam = scheduleNG%(I, 0) And yearNumber$ = scheduleYN$(I, 0) Or currTeam = scheduleNG%(I, 1) And yearNumber$ = scheduleYN$(I, 1) Then
                    totalGames = totalGames + 1
                End If

            Next 'Done looping through games

            'Write matching games
            Print #3, teamNames$(currTeam); ","; totalGames

        Next

        Close #3

    End If

End Sub

