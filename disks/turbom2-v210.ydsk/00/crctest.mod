MODULE CRCTest;

FROM SYSTEM	IMPORT FILL, ADR, ADDRESS, BYTE, WORD;
FROM Strings	IMPORT Length;
FROM ComLine	IMPORT PromptFor;
FROM FILES	IMPORT FILE, Open, Close, ReadBytes, NoTrailer, FileSize, EOF;
FROM InOut	IMPORT WriteHex;
(* ------------------------------------------------------------------------- *)
(* CRC16 and CRC32 over the .DEF files for the Z80-Assembler routines *)

(* This CRC3216 Z80 Assembler Module generates CRC32 and CRC16 in one step *)
FROM CRC3216 IMPORT

	Pcrc32,	 (* TYPE definition: Of a Z80 pointer (Z80 address) for a CRC32
		    variable (4 BYTE, 32 Bit)
		 *)

	Pcrc16,	 (* TYPE definition: Of a Z80 pointer (Z80 address) for a CRC16
		    variable (WORD (2 BYTE), 16 Bit)
		 *)

	GPCRC32, (* Routine: Gives back a Z80 pointer to the CRC32 variable *)
	GPCRC16, (* Routine: Gives back a Z80 Pointer to the CRC16 variable *)

	InitCRC, (* Routine: Initialise the CRC32 and CRC16 variables. It's not
		    necessary to complement the CRC32 variable!
		 *)

	mkCRC,	 (* Routine: Makes in one step a CRC32 and a CRC16 genaration
		    over the buffer (first parameter). The second parameter are
		    the count of the bytes which will be processed (maximum
		    16 KByte).

		    This routine processes a maximum of 16 KByte and is called
		    repeatedly until an entire file has been processed in the
		    corresponding 16 KByte chunks, or correspondingly less when
		    the last chunk of the file is reached.
		 *)

	CPLCRC3; (* Complements the value of CRC32 variable. This is necessary
		    after the repated generation of the CRC32 value with the
		    routine mkCRC to get a final value of the CRC32.
		 *)

(*---------------------------------------------------------------------------*)
(* This Z80 routine generates only CRC16 *)
FROM CRC16 IMPORT

	xPcrc16, (* TYPE definition: Of a Z80 pointer (Z80 address) for a CRC16
		    variable (WORD (2 BYTE), 16 Bit)
		 *)

	xGPCRC1, (* Routine: Gives back a Z80 Pointer to the CRC16 variable *)

	xInitCR, (* Routine: Initialize the CRC16 variables. *)

	xmkCRC;	 (* Routine: Makes a CRC16 genaration over the buffer (first
		    parameter). The second parameter are the count of the bytes
		    which will be processed.

		    This routine processes a maximum of 16 KByte and is called
		    repeatedly until an entire file has been processed in the
		    corresponding 16 KByte chunks, or correspondingly less when
		    the last chunk of the file is reached.
		 *)

(*---------------------------------------------------------------------------*)
(* Interface for the CRC32 routines in YAZE-AG. It is calling the YBIOS over
   the module YBIOS.DEF/YBIOS.Z80. *)

IMPORT YAZEAG;   (* FROM YAZEAG IMPORT SetBufferPointer, InitCRC32Pointer,
		    computeCRC32; *)

(*---------------------------------------------------------------------------*)

CONST
    BufferSize = 128 * 128;	(* BufferSize is 16 KByte *)
    BufferTop  = BufferSize - 1;
    CR = 13; TAB = 9;

TYPE
    TFName = ARRAY [0..20] OF CHAR;

VAR crc32	: Pcrc32;	(* Pointer to crc32 / crc16 *)
    crc16	: Pcrc16;
    fetched,i	: CARDINAL;
    buffer	: ARRAY [0..BufferTop] OF CHAR;
    BufferP,xxxP: ADDRESS;
    f		: FILE;
    FName	: TFName;

PROCEDURE PrCRCByte( crc : BYTE );
BEGIN
    IF INTEGER(crc) <= 0FH THEN
	WRITE(' 0');
	WriteHex(CARD(INTEGER(crc)),1);
    ELSE
	WriteHex(CARD(INTEGER(crc)),3);
    END;
END PrCRCByte;

PROCEDURE PrCRC32( crc32 : Pcrc32 );
BEGIN
  WITH crc32^ DO
    PrCRCByte((crc[3]));
    PrCRCByte((crc[2]));
    PrCRCByte((crc[1]));
    PrCRCByte((crc[0]));
  END;
END PrCRC32;

PROCEDURE PrCRC16( crc16 : Pcrc16 );
BEGIN
  WITH crc16^ DO
    PrCRCByte((crc[1]));
    PrCRCByte((crc[0]));
  END;
END PrCRC16;

PROCEDURE xPrCRC16( crc16 : xPcrc16 );
BEGIN
  WITH crc16^ DO
    PrCRCByte((crc[1]));
    PrCRCByte((crc[0]));
  END;
END xPrCRC16;

PROCEDURE yazeGenCRC(FName : TFName);
BEGIN
  WRITE(FName,' ');
  IF (FName[0] # 0C) AND Open(f, FName) THEN
	NoTrailer(f);

	YAZEAG.InitCRC32Pointer(crc32);
	xInitCR;  (* fuer CRC16 Generierung *)
	REPEAT
	  fetched := ReadBytes(f, ADR(buffer), BufferSize);
	  (* WRITELN("fetched: ",fetched); *)
	  WRITE(".");
	  YAZEAG.computeCRC32(fetched); (* over YAZE-AG.YBIOS *)
	  xmkCRC(ADR(buffer), fetched);
	UNTIL EOF(f) (* OR (fetched < BufferSize) *) ;

	WRITE(CHR(CR),FName);
	FOR fetched := 1 TO 17-Length(FName) DO WRITE(' ') END;
	PrCRC32(crc32);
	WRITE('  ');
	xPrCRC16( xGPCRC1() );
	WRITELN(FileSize(f));
	Close(f);
  ELSE
	WRITELN(" not found!")
  END;
END yazeGenCRC;

PROCEDURE GenCRC(FName : TFName);
BEGIN
  WRITE(FName,' ');
  IF (FName[0] # 0C) AND Open(f, FName) THEN
	NoTrailer(f);

	InitCRC;
	REPEAT
	  fetched := ReadBytes(f, ADR(buffer), BufferSize);
	  (* WRITELN("fetched: ",fetched);*)
	  WRITE(".");
	  mkCRC(ADR(buffer), fetched);
	UNTIL EOF(f) (* OR (fetched < BufferSize) *) ;
	CPLCRC3;

	WRITE(CHR(CR),FName);
	FOR fetched := 1 TO 17-Length(FName) DO WRITE(' ') END;
	PrCRC32(crc32);
	WRITE('  ');
	PrCRC16(crc16);
	WRITELN(FileSize(f));
	Close(f);
  ELSE
	WRITELN(" not found!")
  END;
END GenCRC;

BEGIN
  crc32 := GPCRC32();	(* Get the pointer to the crc32 *)
			(* This is nessasary only one time *)

  crc16 := GPCRC16();	(* Get the pointer to the crc16 *)
			(* This is nessasary only one time *)

  WRITELN("BufferSize =",BufferSize," Byte =",(BufferSize DIV 1024):3," KByte");
  BufferP := ADR(buffer);
  WRITE("BufferP ="); WriteHex(BufferP,5); WRITELN(" Hexadezimal Adresse");
  xxxP := BufferP + BufferSize;
  WRITE("BufferP + BufferSize ="); WriteHex(xxxP,5);
  WRITELN(" Hexadezimal Adresse");
  WRITELN;

  FILL(ADR(buffer), SIZE(buffer), 00H);

  YAZEAG.SetBufferPointer(BufferP, xxxP - 1, BufferSize);

(*
  PromptFor("Filename: ", FName);
  GenCRC(FName);
*)

  WRITELN("Filename          CRC32         CRC16    Filelength");
  FOR i:= 1 TO 48 DO WRITE("="); END;
  WRITELN(" CRC32/CRC16 over CRC3216.Z80");
(* *)
  FName := 'COMPILE.MCD';	GenCRC(FName);
  FName := 'ERRMSGS.OVR';	GenCRC(FName);
  FName := 'GENZ80.MCD';	GenCRC(FName);
  FName := 'HELLO.MOD';		GenCRC(FName);
  FName := 'INSTM2.COM';	GenCRC(FName);
  FName := 'INSTM2.DTA';	GenCRC(FName);
  FName := 'INSTM2.MSG';	GenCRC(FName);
  FName := 'library.mcd';	GenCRC(FName);
  FName := 'LINK.MCD';		GenCRC(FName);
  FName := 'M2.COM';		GenCRC(FName);
  FName := 'M2.OVR';		GenCRC(FName);
  FName := 'PRIME.MOD';		GenCRC(FName);
  FName := 'PROFILE.MCD';	GenCRC(FName);
  FName := 'READ.ME';		GenCRC(FName);
  FName := 'REL.MCD';		GenCRC(FName);
  FName := 'SHELL.MCD';		GenCRC(FName);
  FName := 'STRTEXTS.MOD';	GenCRC(FName);
  FName := 'SYSLIB.LIB';	GenCRC(FName);
  FName := 'a:cpm3.com';	GenCRC(FName);
  FName := 'a:cpm3.sys';	GenCRC(FName);
  FName := 'p:cpm3.sys';	GenCRC(FName);
  FName := 'p:bdos3.spr';	GenCRC(FName);
  FName := 'p:bnkbdos3.spr';	GenCRC(FName);
  FName := 'p:bnkbios3.spr';	GenCRC(FName);
  FName := 'p:resbdos3.spr';	GenCRC(FName);
  FName := 'O:INITDIR.PLI';	GenCRC(FName);
  FName := 'O:PLILIB.IRL';	GenCRC(FName);
  FName := 'C:EX.Z80';		GenCRC(FName);
  FName := 'O:XXX.X';		GenCRC(FName);
(* *)
  FOR i:= 1 TO 48 DO WRITE("="); END; WRITELN("  CRC32 over YAZEAG + CRC16.Z80");
(* *)
  FName := 'COMPILE.MCD';	yazeGenCRC(FName);
  FName := 'ERRMSGS.OVR';	yazeGenCRC(FName);
  FName := 'GENZ80.MCD';	yazeGenCRC(FName);
  FName := 'HELLO.MOD';		yazeGenCRC(FName);
  FName := 'INSTM2.COM';	yazeGenCRC(FName);
  FName := 'INSTM2.DTA';	yazeGenCRC(FName);
  FName := 'INSTM2.MSG';	yazeGenCRC(FName);
  FName := 'library.mcd';	yazeGenCRC(FName);
  FName := 'LINK.MCD';		yazeGenCRC(FName);
  FName := 'M2.COM';		yazeGenCRC(FName);
  FName := 'M2.OVR';		yazeGenCRC(FName);
  FName := 'PRIME.MOD';		yazeGenCRC(FName);
  FName := 'PROFILE.MCD';	yazeGenCRC(FName);
  FName := 'READ.ME';		yazeGenCRC(FName);
  FName := 'REL.MCD';		yazeGenCRC(FName);
  FName := 'SHELL.MCD';		yazeGenCRC(FName);
  FName := 'STRTEXTS.MOD';	yazeGenCRC(FName);
  FName := 'SYSLIB.LIB';	yazeGenCRC(FName);
  FName := 'a:cpm3.com';	yazeGenCRC(FName);
  FName := 'a:cpm3.sys';	yazeGenCRC(FName);
  FName := 'p:cpm3.sys';	yazeGenCRC(FName);
  FName := 'p:bdos3.spr';	yazeGenCRC(FName);
  FName := 'p:bnkbdos3.spr';	yazeGenCRC(FName);
  FName := 'p:bnkbios3.spr';	yazeGenCRC(FName);
  FName := 'p:resbdos3.spr';	yazeGenCRC(FName);
  FName := 'O:INITDIR.PLI';	yazeGenCRC(FName);
  FName := 'O:PLILIB.IRL';	yazeGenCRC(FName);
  FName := 'C:EX.Z80';		yazeGenCRC(FName);
  FName := 'O:XXX.X';		yazeGenCRC(FName);
(* *)
  FOR i:= 1 TO 48 DO WRITE("="); END;
END CRCTest.
                                                                