

; philslib.asm - assemble with RMAC

;********************** PHILS EXTRA PLI/80 COMMANDS ********************

        PUBLIC SETUP            ; Initial call to set up ports,speed,etc
        PUBLIC GRDR     ;\
        PUBLIC DELAY    ; \     used as pl/i library commands as
        PUBLIC PEEK     ;  \    shown below...
        PUBLIC POKE     ;   \
        PUBLIC INP      ;   /
        PUBLIC OUTP     ;  /
        PUBLIC WRPUN    ; /
        PUBLIC WRLIST   ;/
        PUBLIC DELETE           ; Delete a file
        PUBLIC GECO             ; Get char from RDR:, echo to PUN: & CON:
        PUBLIC PORT5            ; Pseudo 5th serial port
        PUBLIC DIR              ; Returns directory of required drive ...\
        PUBLIC TERM             ; Modem talks to PUN   \...one file at a time.

BDOS    EQU     5               
CR      EQU     0DH                     ; CARRIAGE RETURN
LF      EQU     0AH                     ; LINE FEED
EOT     EQU     24H                     ; END OF TEXT
ESC     EQU     1BH                     ; ESCAPE CHAR

;***********************************************************************

;       GET A CHAR FROM READER            to use:  C=GRDR();
;       Returns type CHAR(1)

GRDR:   CALL HI
        MVI C,3         ; BDOS FUNC NUM
        CALL BDOS       ;
CSTK:   POP H           ; HL=RETURN ADDR
        PUSH PSW        ; CHAR TO STACK
        INX SP          ; STEP OVER FLAGS
        MVI A,1         ; NUM OF CHARS
        PCHL            ; RETURN

;***********************************************************************

;       PUNCH A CHARACTER                 to use:  CALL WRPUN(c);
;       Call with type CHAR(1)
;       or FIXED BIN(7)

WRPUN:  CALL HI
        MVI C,4         ; PUN: BDOS CODE
        CALL GETP       ; GET CHAR INTO E
        JMP BDOS        ; SEND & RETURN

;***********************************************************************
;       DELETE A FILE
;       CALL WITH CHAR(12)              to use:  CALL DELETE(@NAME    TYP');
;       drive ID is 1st control char,   i.e. @=default, A=A:, B=B: drive
;       length must be full char(12), i.e. no short names or dot separator.

DELETE: CALL HI         ; IT PAYS TO ADVERTISE...
        MOV E,M         ; GET STRING ADDR TO DE
        INX H
        MOV D,M         ; DE = .FCB
        PUSH D          ; MOV HL,DE PSEUDO
        POP H           ; MAKE DRIVE NUM FROM LETTER
        MOV A,M         ; GET DRIVE IDENTIFIER
        ANI 7           ; ONLY A - H DRIVE
        MOV M,A         ; WRITE BACK
        MVI C,19        ; BDOS DELETE FUNCTION
        JMP BDOS        ; RET VIA BDOS

;***********************************************************************
;       GET A CHAR FROM RDR:, ECHO TO PUN: & CON:
;       Returns CHAR(1)                 to use: C=GECO();

GECO:   CALL HI         ; IT PAYS TO ADVERTISE...
        MVI C,3
        CALL BDOS       ; CHAR FROM RDR: INTO 'A'
        MVI C,4         ; BDOS PUNCH CODE
        MOV E,A         ; E=CHAR
        PUSH PSW        ; SAVE CHAR
        CALL BDOS       ; ECHO TO PUN:
        POP PSW
        ANI 7FH         ; STRIP PARITY
        MVI C,2
        MOV E,A
        PUSH PSW        ; SAVE CHAR
        CALL BDOS
        POP PSW         ; RESTORE CHAR &
        CPI LF          ; IGNORE LINE FEED
        JZ GECO
        JMP CSTK        ; RETURN IT ON STACK

;***********************************************************************
;       LIST A CHARACTER                  to use:  CALL WRLIST(c);
;       Call with type CHAR(1)
;       or FIXED BIN(7)

WRLIST: CALL HI
        MVI C,5         ; LST: BDOS CODE
        CALL GETP       ; GET CHAR INTO E
        JMP BDOS        ; SEND & RETURN

;***********************************************************************


;       LONG DELAY, 'n' SECS              to use:  CALL DELAY(n);  [0-255]
;       Call with n as FIXED BIN(7 or 15)

DELAY:  CALL HI
        CALL GETP       ; GET BYTE INTO E
DEL2:   CALL SDELAY     ; CALL 1 SEC... 
        DCR E           ;  'n' TIMES...
        JNZ DEL2
        RET

;***********************************************************************

;       PEEK function (as in BASIC)       to use:  C=PEEK(ADDR);
;       Returns FIXED BIN(7 or 15)

PEEK:   CALL HI
        CALL GETP       ; GET ADDR TO DE
        XCHG            ; TO HL
        MOV L,M         ; BYTE @ (HL) TO L
        MVI H,0         ; USE ONLY 1 BYTE       
        MOV A,L         ; FIXED 7/15 COMPATIBLE
        RET             ; WITH HL=FIXED BIN(15)

;***********************************************************************

;       POKE function (as in BASIC)       to use:  CALL POKE(ADDR,DATA);
;       Call with data as FIXED
;       (7 or 15)

POKE:   CALL HI
        CALL GETP       ; GET ADDR TO DE
        PUSH D          ; SAVE ADDR
        CALL GETP       ; GET DATA BYTE
        POP H           ; HL=POKE ADDR
        MOV M,E         ; TO MEMORY
        RET             ; DONE.

;***********************************************************************

;       OUT function (as in BASIC)        to use:  CALL OUT(PORT,DATA);
;       Call with data as FIXED
;       (7 or 15)

OUTP:   CALL HI
        CALL GETP       ; GET ADDR TO DE
        PUSH D          ; SAVE ADDR
        CALL GETP       ; GET DATA BYTE
        POP H           ; HL=POKE ADDR
        MOV A,L         ; GET PORT ADDR
        STA O1+1        ; MODIFY CODE   
        MOV A,E         ; GET DATA TO OUT
O1:     OUT 0FFH        ; PORT ADDR=????
        RET             ; DONE.

;***********************************************************************

;       INP function (as in BASIC)        to use:  C=INP(PORT);
;       Call with addr as FIXED

INP:    CALL HI
        CALL GETP       ; GET ADDR TO DE
        MOV A,E         ; GET PORT ADDR
        STA I1+1        ; MODIFY CODE   
I1:     IN 0FFH         ; PORT ADDR=????
        MVI H,0         ; USE ONLY 1 BYTE       
        MOV L,A         ; FIXED 7/15 COMPATIBLE
        RET             ; WITH HL=FIXED BIN(15)

;***********************************************************************

HI:     MOV C,A         ; SAVE A
        LDA FLAG        ; DONE ONCE?
        ORA A           ; CHECK 0 OR -1
        MOV A,C         ; RESTORE A
        RZ              ; YES
        PUSH H          ; SAVE POINTER
        PUSH PSW
        XRA A
        STA FLAG        ; FLAG AS DONE
        LXI D,MSG       ; SAY HELLO
        MVI C,9
        CALL BDOS
        POP PSW         ; RESTORE PL/I INFO
        POP H
        RET

;***********************************************************************

; SETUP - to use, CALL SETUP(300) or CALL SETUP(1200) or CALL SETUP(4800)
; used to set up the pseudo 5th serial port, on the DTR line of port 1.

SETUP:  CALL HI         ;
        CALL GETP       ; RETURNS DE=300/1200/4800
        MOV A,D         ; GET MS BYTE 01/ 04 / 12
        CPI 12H         ; 12C0=4800
        JNZ S1
        LXI H,29        ; BIT DELAY FOR 4800 BD
        JMP S9
S1:     CPI 4           ; 04B0=1200
        JNZ S2
        LXI H,133       ; BIT DELAY FOR 1200 BD
        JMP S9
S2:     LXI H,550       ; DEFAULT 300
S9:     SHLD BDEL       ; SAVE BIT TIME VALUE
        CALL MARK       ; SET DTR TO MARK COND'N
        CALL SDELAY     ; WAIT A SEC...
        RET

; *************************************
; * Serial O/P to DTR line of port 1  *
; * comes out on pin 8 of 25 D-type.  *
; * For use where 4 ports aren't enuf.*
; *************************************

SIO     EQU 1           ; SIO PORT ADDRESS TOP SOCKET
BDEL:   DB 2BH,02H      ; FOR DEFAULT 300 BAUD

PORT5:  MOV E,M         ; GET STRING ADDRESS
        INX H
        MOV D,M         ; 1ST BYTE OF STR=LEN
        XCHG            ; HL=.LENGTH(STRING)
        MOV B,M         ; LENGTH
ALOOP:  INX H
        MOV A,M         ; NEXT CHAR
        PUSH H
        PUSH B
        CALL SERX       ; SEND TO PORT 5
        POP B
        POP H
        DCR B
        JNZ ALOOP       ; DO 'B' CHARS
        RET

SERX:   ORA A           ; CLEAR CARRY FOR START BIT
        JPE EVEN        ; PARITY TIME...
        XRI 80H
EVEN:   MVI B,9         ; START + 8 DATA
RS1:    PUSH PSW        ; SAVE CHAR
        CNC SPACE       ; O/P ACCORDING TO CARRY
        CC  MARK        ; KEEPING SYMETRY
        POP PSW         ; RESTORE
        RAR             ; NEXT BIT TO CARRY
        DCR B           ; BIT COUNTER
        JNZ RS1         ; DO 8 ELSE FALL THRO TO DO 2...
        CALL MARK       ; ... STOP BITS.

MARK:   MVI A,5         ; SIO REGISTER 5
        OUT (SIO)
        MVI A,02AH      ; DTR -12V
        OUT (SIO)
        JMP BITDEL      ; WAIT 1 BIT TIME

SPACE:  MVI A,5         ; SIO REGISTER 5
        OUT (SIO)
        MVI A,0AAH      ; DTR +12V
        OUT (SIO)
        JMP BITDEL      ; KEEP TIMING SYMETRICAL

BITDEL: LHLD BDEL       ; SUITABLE FOR RATE USED
BD1:    DCX H
        MOV A,H
        ORA L
        JNZ BD1         ; TILL HL=0
        RET             ; (n*24) + 20 T states

;***********************************************************************

; DIR(A), DIR(B), etc. to DIR(P) or DIR(@) for default drive.

; Call with type CHAR(1), upper case letter A to P or @.
; Returns file names in the directory of the required drive, one at
; a time, until none left, then name is '%%%%%%%%%%%%'.
; Load into a PL/I array (65 by char(11)) using
; DO WHILE (VAR^='%%%%%%%%%%%'). Read all 64 directory entries,
; plus the %%%%%%%%%%% (or 128 if appropriate.)

DIR:    CALL HI         ; IT PAYS TO ADVERTISE
        CALL GETP       ; DRIVE CODE INTO E
        MOV A,E         ; AND INTO A
        CPI 'A'-1       ; ONLY A-P ALLOWED
        RC              ; OR '@' AS DEFAULT
        CPI 'P'+1       ; .. OR >P
        RNC             ;
        ORA A           ; CLEAR FLAGS
        SUI '@'         ; A=1, B=2, ETC
        STA DIRFCB      ; DRIVE SELECT BYTE
        LXI D,DIRFCB    ; AMBIGUOUS *.*
FIRST:  MVI C,11H       ; FIRST CALL
        MVI A,12H       ; MODIFY SUBSEQUENT
        STA FIRST+1     ; TO 12 HEX
        CALL BDOS       ; FIND IT IN DIR
        INR A           ; FF=NOT FOUND
        JZ LAST         ; SO SIGNAL PLI
        DCR A           ; RESTORE DIR CODE
        ANI 03          ; CLEAR ANY RUBBISH
        ADD A           ; MULTIPLY ...
        ADD A
        ADD A           ; ... BY ...
        ADD A
        ADD A           ; ...32
        MVI E,0BH       ; ADD FILE LENGTH
        ADD E           ; PLI NEEDS...
        MOV E,A         ; ...NAME BACKWARDS
        MVI D,0
        LXI H,80H       ; POINT TO DIR INFO
        DAD D           ; ADD OFFSET
        POP D           ; GET RETURN ADDRESS
        MVI B,0BH       ; FILENAME LENGTH
DCHAR:  MOV A,M         ; START PUSHING...
        ANI 7FH         ; ...CHARS TO STACK
        PUSH PSW        ; REMEMBERING THAT...
        INX SP          ; PUSH SENDS FLAGS TOO
        DCR B           ; LOOP COUNTER
        DCX H           ; HL= .NEXT CHAR
        JNZ DCHAR       ; TILL 11 CHARS DONE
        MVI A,0BH       ; TELL PLI LENGTH
        MOV H,D         ; RET ADDR TO HL
        MOV L,E
        PCHL            ; GO FOR IT...

LAST:   POP H           ; HL=RETURN ADDR
        MVI B,0BH       ; SIMILAR CODE...
        MVI A,'%'       ; BUT STRING IS ...
LAST2:  PUSH PSW        ; '%%%%%%%%%%%'
        INX SP          ; NO FLAGS AS B4
        DCR B           ; AGAIN
        JNZ LAST2
        MVI A,11H       ; SET TO FIND FIRST
        STA FIRST+1
        MVI A,0BH       ; TELL PLI LENGTH
        PCHL            ; AND RETURN.

DIRFCB: DB 0,'????????????'
        DB 0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0

;***********************************************************************

; Used to allow port 3 (modem) to talk to port 4 (pun/rdr) on a character
; by character basis. Escape with control/C or ESC key.
; This allows the modem to become a terminal off a computer attached to
; the punch and reader port.

TERM:   IN 11H                  ; CHECK MODEM IN
        ANI 1                   ; CHAR READY?
        JZ TERM2                ; SKIP IF NO CHAR
        IN 10H                  ; ELSE GET CHAR
        ANI 7FH                 ; STRIP PARITY BIT
        CPI 3                   ; CONT C IS ESCAPE
        JZ TEND                 ; SO RESTORE MODEM & GO
        CPI ESC                 ; OR ESCAPE WILL DO
        JZ TEND                 ; ... EITHER

        CPI LF                  ; IGNORE LINE FEEDS
        JZ TERM2
        JPE TERM1               ; SET EVEN PARITY
        XRI 80H                 ; BY FLIPPING BIT 7
TERM1:  LXI H,0303H             ; SET PUN/RDR PORT 4
        SHLD 0F249H
        PUSH PSW                ; SAVE CHAR
        MVI C,4                 ; USE BDOS FUNC 4
        MOV E,A
        CALL BDOS               ; SEND CHAR TO PUN
        POP PSW
        CPI CR+80H              ; WAS IT CR?
        JNZ TERM2               ; NO, CONTINUE
        MVI A,LF                ; ELSE SEND LF TOO
        JMP TERM1               ; & DO SEND LOOP AGAIN 
TERM2:  IN 13H                  ; CHECK RDR IN
        ANI 1                   ; CHAR READY?
        JZ TERM                 ; LOOP IF NOT
        IN 12H                  ; GET CHAR
        ORA A                   ; SET EVEN PARITY
        JPE TERM3
        XRI 80H
TERM3:  LXI H,0202H             ; SET PUN/RDR PORT 3
        SHLD 0F249H
        MVI C,4
        MOV E,A
        CALL BDOS               ; SEND CHAR IN A TO P3
        JMP TERM                ; USING PUN: CALL
TEND:   LXI H,0202H             ; SET PUN/RDR PORT 3
        SHLD 0F249H             ; TO RESTORE THEN
        RET                     ; FINITO.

; **************************************************
; * Start of general routines used by above.       *
; * Short delay is 1 second at a clock freqency    *
; * of 4 Mhz. Not available globally, use delay(1).*
; **************************************************


SDELAY: LXI B,0ECB0H    ; COUNT
DEL1:   DCX B
        PUSH PSW        ; WASTE...
        POP  PSW        ;  SOME...
        PUSH PSW        ;   MICRO-
        POP  PSW        ;    CYCLES...
        MOV A,B
        ORA C           ; TILL BC=0
        JNZ DEL1        ; TOTAL LOOP 66 CYCLES
        RET             ; DONE.


; **************************************************
; * Get a fixed bin(15) word into 'DE' register.   *
; * HL -> param addr list. Exits with DE=parameter *
; * if FIXED (15) [or E=parameter if FIXED (7)]    *
; * preserve HL contents between consecutive calls *
; **************************************************

GETP:   MOV E,M         ; LOW ADDR
        INX H           ; BUMP
        MOV D,M         ; HI ADDR
        INX H
        PUSH H          ; SAVE FOR NEXT PARAM
        XCHG            ; HL ---> BYTE
        MOV E,M         ; E=BYTE 1
        INX H
        MOV D,M         ; D=BYTE 2
        POP H           ; RESTORE PARAM PTR
        RET


MSG:    DB CR,LF,'PHILSLIB (C) PTG 1985',CR,LF,EOT

FLAG:   DB 0FFH         ; FOR TITLE

        END

A>
      R