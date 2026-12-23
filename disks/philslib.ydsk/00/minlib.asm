
; minlib.asm - assemble with RMAC

;********************** PHILS EXTRA PLI/80 COMMANDS ********************

	PUBLIC DELAY
	PUBLIC PEEK
	PUBLIC POKE
	PUBLIC INP
	PUBLIC OUTP
	PUBLIC DIR
	PUBLIC RND

BDOS	EQU	5		
CR	EQU	0DH			; CARRIAGE RETURN
LF	EQU	0AH			; LINE FEED
EOT	EQU	24H			; END OF TEXT
ESC	EQU	1BH			; ESCAPE CHAR
LDAR	EQU	5FEDH			; Z80 INSTRUCTION

;***********************************************************************

;	LONG DELAY, 'n' * 100 MILLISECS to use:  CALL DELAY(n);  [0-255]
;	Call with n as FIXED BIN(7 or 15)

DELAY:	CALL GETP	; GET BYTE INTO E
DEL2:	CALL SDELAY	; CALL 100 MS...
	DCR E		;  'n' TIMES...
	JNZ DEL2
	RET

;***********************************************************************

;	PEEK function (as in BASIC)	  to use:  C=PEEK(ADDR);
;	Returns FIXED BIN(7 or 15)

PEEK:	CALL GETP	; GET ADDR TO DE
	XCHG		; TO HL
	MOV L,M		; BYTE @ (HL) TO L
	MVI H,0		; USE ONLY 1 BYTE	
	MOV A,L		; FIXED 7/15 COMPATIBLE
	RET		; WITH HL=FIXED BIN(15)

;***********************************************************************

;	POKE function (as in BASIC)	  to use:  CALL POKE(ADDR,DATA);
;	Call with data as FIXED
;	(7 or 15)

POKE:	CALL GETP	; GET ADDR TO DE
	PUSH D		; SAVE ADDR
	CALL GETP	; GET DATA BYTE
	POP H		; HL=POKE ADDR
	MOV M,E		; TO MEMORY
	RET		; DONE.

;***********************************************************************

;	OUT function (as in BASIC)	  to use:  CALL OUT(PORT,DATA);
;	Call with data as FIXED
;	(7 or 15)

OUTP:	CALL GETP	; GET ADDR TO DE
	PUSH D		; SAVE ADDR
	CALL GETP	; GET DATA BYTE
	POP H		; HL=POKE ADDR
	MOV A,L		; GET PORT ADDR
	STA O1+1	; MODIFY CODE	
	MOV A,E		; GET DATA TO OUT
O1:	OUT 0FFH	; PORT ADDR=????
	RET		; DONE.

;***********************************************************************

;	INP function (as in BASIC)	  to use:  C=INP(PORT);
;	Call with addr as FIXED

INP:	CALL GETP	; GET ADDR TO DE
	MOV A,E		; GET PORT ADDR
	STA I1+1	; MODIFY CODE	
I1:	IN 0FFH		; PORT ADDR=????
I2:	MVI H,0		; USE ONLY 1 BYTE	
	MOV L,A		; FIXED 7/15 COMPATIBLE
	RET		; WITH HL=FIXED BIN(15)

;***********************************************************************

;	RND returns a random number between 0 and 127

RND:	DW LDAR		; READ REFRESH REG
	JMP I2		; CONTINUTE AS ABOVE
;***********************************************************************

; DIR(A), DIR(B), etc. to DIR(P) or DIR(@) for default drive.

; Call with type CHAR(1), upper case letter A to P or @.
; Returns file names in the directory of the required drive, one at
; a time, until none left, then name is '%%%%%%%%%%%%'.
; Load into a PL/I array (65 by char(11)) using
; DO WHILE (VAR^='%%%%%%%%%%%'). Read all 64 directory entries,
; plus the %%%%%%%%%%% (or 128 if appropriate.)

DIR:	CALL GETP	; DRIVE CODE INTO E
	MOV A,E		; AND INTO A
	CPI 'A'-1	; ONLY A-P ALLOWED
	RC		; OR '@' AS DEFAULT
	CPI 'P'+1	; .. OR >P
	RNC		;
	ORA A		; CLEAR FLAGS
	SUI '@'		; A=1, B=2, ETC
	STA DIRFCB	; DRIVE SELECT BYTE
	LXI D,DIRFCB	; AMBIGUOUS *.*
FIRST:	MVI C,11H	; FIRST CALL
	MVI A,12H	; MODIFY SUBSEQUENT
	STA FIRST+1	; TO 12 HEX
	CALL BDOS	; FIND IT IN DIR
	INR A		; FF=NOT FOUND
	JZ LAST		; SO SIGNAL PLI
	DCR A		; RESTORE DIR CODE
	ANI 03		; CLEAR ANY RUBBISH
	ADD A		; MULTIPLY ...
	ADD A
	ADD A		; ... BY ...
	ADD A
	ADD A		; ...32
	MVI E,0BH	; ADD FILE LENGTH
	ADD E		; PLI NEEDS...
	MOV E,A		; ...NAME BACKWARDS
	MVI D,0
	LXI H,80H	; POINT TO DIR INFO
	DAD D		; ADD OFFSET
	POP D		; GET RETURN ADDRESS
	MVI B,0BH	; FILENAME LENGTH
DCHAR:	MOV A,M		; START PUSHING...
	ANI 7FH		; ...CHARS TO STACK
	PUSH PSW	; REMEMBERING THAT...
	INX SP		; PUSH SENDS FLAGS TOO
	DCR B		; LOOP COUNTER
	DCX H		; HL= .NEXT CHAR
	JNZ DCHAR	; TILL 11 CHARS DONE
	MVI A,0BH	; TELL PLI LENGTH
	MOV H,D		; RET ADDR TO HL
	MOV L,E
	PCHL		; GO FOR IT...

LAST:	POP H		; HL=RETURN ADDR
	MVI B,0BH	; SIMILAR CODE...
	MVI A,'%'	; BUT STRING IS ...
LAST2:	PUSH PSW	; '%%%%%%%%%%%'
	INX SP		; NO FLAGS AS B4
	DCR B		; AGAIN
	JNZ LAST2
	MVI A,11H	; SET TO FIND FIRST
	STA FIRST+1
	MVI A,0BH	; TELL PLI LENGTH
	PCHL		; AND RETURN.

DIRFCB:	DB 0,'????????????'
	DB 0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0

;***********************************************************************

; **************************************************
; * Start of general routines used by above.       *
; * Short delay is 100 Ms  at a clock  freqency    *
; * of 4 Mhz. Not available globally, use delay(1).*
; **************************************************


SDELAY:	LXI B,17ABH	; COUNT
DEL1:	DCX B
	PUSH PSW	; WASTE...
	POP  PSW	;  SOME...
	PUSH PSW	;   MICRO-
	POP  PSW	;    CYCLES...
	MOV A,B
	ORA C		; TILL BC=0
	JNZ DEL1	; TOTAL LOOP 66 CYCLES
	RET		; DONE.


; **************************************************
; * Get a fixed bin(15) word into 'DE' register.   *
; * HL -> param addr list. Exits with DE=parameter *
; * if FIXED (15) [or E=parameter if FIXED (7)]    *
; * preserve HL contents between consecutive calls *
; **************************************************

GETP:	MOV E,M		; LOW ADDR
	INX H		; BUMP
	MOV D,M		; HI ADDR
	INX H
	PUSH H		; SAVE FOR NEXT PARAM
	XCHG		; HL ---> BYTE
	MOV E,M		; E=BYTE 1
	INX H
	MOV D,M		; D=BYTE 2
	POP H		; RESTORE PARAM PTR
	RET

	END
