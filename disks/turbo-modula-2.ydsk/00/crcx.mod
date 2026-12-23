MODULE CRCX; (* CRCextended *)

FROM SYSTEM  IMPORT BYTE, ADR, ADDRESS, BDOS, IORESULT, HLRESULT;
FROM STORAGE IMPORT ALLOCATE, DEALLOCATE;
FROM Texts   IMPORT TEXT, ReadLine, OpenText, CreateText, EOT, CloseText;
FROM Strings IMPORT String, Length;
FROM InOut   IMPORT WriteString, WriteLn, Write, WriteInt, WriteHex;
FROM Files   IMPORT FILE, Open, Delete;
FROM CRC3216 IMPORT Tcrc32, Tcrc16, AND07FC;
				(* AND 07FH mit CHAR, Rueckgabewert als CHAR *)
FROM CRCBUILD IMPORT outputFile, TFName, PFileElement, TFileElement, Filelist,
		     PrTCRC32,PrTCRC32OF, PrTCRC16,PrTCRC16OF, GenCRC,
		     HexcharsInByte;

CONST
  maxDrives = 16;  (* Laufwerke A–P *)
  maxUsers  = 16;  (* Userbereiche 0–15 *)

TYPE
  CmdLineBuffer = ARRAY [0..127] OF CHAR;
  TFCB		= ARRAY [0..35] OF CHAR;
  TLoginVector	= RECORD
		    CASE DSK: BOOLEAN OF
		       TRUE: Disk   : BITSET;
		     |FALSE: Vector : CARDINAL;
		    END;
		  END;
VAR
  CmdLine[0080H] : CmdLineBuffer;
  readonlyVector : TLoginVector;
  searchfcb: TFCB;
  f : FILE;
  inputFile : TEXT;
  outputEnabled,Patternpresent: BOOLEAN;
  dma: ARRAY [0..3], [0..31] OF CHAR;
  FilelistLast : PFileElement;
  NoFiles : BOOLEAN;
  b: BYTE;
  c: CHAR;
  i,j, len, currentDisk,currentUser : CARDINAL;
  Help, All : BOOLEAN;

PROCEDURE SetDMA(addr: ADDRESS);
BEGIN
  BDOS(26, addr);
END SetDMA;

PROCEDURE SetUser(user: INTEGER);
BEGIN
  BDOS(32, user);
END SetUser;

PROCEDURE SelectDrive(d: INTEGER): BOOLEAN;
BEGIN
  BDOS(14, d);
  RETURN IORESULT # 255;
END SelectDrive;

PROCEDURE PrepareFCBandParameter(pattern: ARRAY OF CHAR);
VAR i,j,k,l,dotPos : CARDINAL;
    Punktgesucht, Punktgefunden, Nameprocessed : BOOLEAN;
BEGIN

(*
WRITELN("===============================================================");
WRITELN("PrepareFCB... betreten");
*)

  FOR i := 0 TO 35 DO searchfcb[i] := 0C END; (* Ganzen FCB mit 0 belegen *)
  FOR i := 1 TO 11 DO searchfcb[i] := ' ' END;(* Name + EXT mit ' ' auffllen *)

  len := ORD(pattern[0]);		(* Laenge der uebergebenen Parameter
  					   ist in Position 0.
  					   Len muss um eins erhoeht werden
  					   wegen dem Vergleich mit der letzen
  					   Position *)

  (* Die Position von dem Begin des ersten Parameters bestimmen: *)
  l := len +1;				(* l = steht damit auf dem 0C von
  					   pattern *)
  i := 1;				(* Begin mit Position 1 vom pattern *)
  j := 1;				(* Begin mit Position 1 im FCB *)
  Punktgesucht := FALSE;		(* Noch nach keinem Punkt gesucht *)
  Punktgefunden := FALSE;		(* Noch kein Punkt gefunden *)
  dotPos := 0;				(* Null bedeutet kein Punkt bisher
					   gefunden *)
  Nameprocessed := FALSE;		(* Noch kein Name verarbeitet *)

  WHILE (i < l)				(* Solange die Laenge von den
  					   Parametern nicht ueberschritten
  					   wird *)
	AND (pattern[i] # 0C)		(* und kein NULL Zeichen (Ende) ist *)

  DO					(* tue *)
(*
WRITELN("Beginne mit While-Schleife ===================================");
*)
	WHILE	(pattern[i] = ' ')	(* Solange ein Blank an der Position i
					   ist *)
		AND (pattern[i] # 0C)	(* und nicht das ENDE der Parameter-
					   liste erreicht ist *)
 		AND (i < l)		(* und die Laenge von den Parametern
 					   nicht ueberschritten wird *)
	 DO
	  INC(i);			(* tue die Posoition um 1 erhoehen *)
	  Punktgesucht := FALSE;	(* Noch nach keinem Punkt gesucht *)
	  Punktgefunden := FALSE;	(* Noch kein Punkt gefunden *)
	  Nameprocessed := FALSE;	(* Noch kein Name verarbeitet *)
	  dotPos := 0;			(* Null bedeutet kein Punkt bisher
					   gefunden *)
	  j:= 1;			(* Pointer auf FCB wieder auf Anfang *)
	END;

	(* Damit steht i auf einem Zeichen das nicht ' ' ist und damit auf dem
	   ersten oder naechsten Parameter *)
(*
WRITELN("Position von i nach der Suche von einem Blank = ",i);
*)
	c := pattern[i];
	IF (c >= 'a') AND (c <= 'z') THEN
	  c := CHR(ORD(c) - ORD('a') + ORD('A'));
	  pattern[i] := c;
	END;

	IF c = '/' THEN
(*
WRITELN("IF von '/' betreten.");
*)
	  IF (pattern[i+1] = 'H') OR (pattern[i+1] = '?') THEN
	    Help := TRUE;
(*
WRITELN("HELP eingeschaltet");
*)
	  ELSIF (pattern[i+1] = 'G') THEN
	    outputEnabled := TRUE;
(*
WRITELN("'Output in File' eingeschaltet");
*)
	  ELSIF (pattern[i+1] = 'A') THEN
		All := TRUE;
	  END;

	  WHILE	(pattern[i] # ' ')	(* Solange KEIN Blank an der Position i
					   ist *)
		AND (pattern[i] # 0C)	(* und KEIN ENDE der Parameterliste
					   erreicht ist *)
 		AND (i < l)		(* und die Laenge von den Parametern
 					   nicht ueberschritten wird *)
	   DO
	    INC(i);			(* tue die Position um 1 erhoehen *)
	  END;
(*
WRITELN("Position von i nach Suche von einem NICHT-Blank = ",i);
*)
	ELSIF NOT Punktgesucht THEN  (* Wenn noch nicht nach einem Punkt
					gesucht wurd dann versuche die Pos. von
					einem zu bestimmen *)
(*
WRITELN("NOT PUNKT GEsucht betreten...");
*)
	  k := i;
	  WHILE (pattern[k] # '.') AND (pattern[k] # ' ')
	  	AND (pattern[k] # 0C)
 		AND (k < l)
	  	AND ((k - i) <9)
	   DO
	    INC(k)
	  END;
	  IF (pattern[k] = '.') THEN
	    Punktgefunden := TRUE;
	    dotPos := k;
(*
WRITELN("Punktgefunden auf TRUE gesetzt. dotPOS = ",dotPos);
*)
	  END;
	  Punktgesucht := TRUE;
(*
WRITELN("Festlegen dass schon nach einem Punkt gesucht wurd!");
*)
	ELSIF (c = '*') AND (c # 0C) AND (j < 12) THEN
	  IF NOT Nameprocessed THEN  (* Ist der Name im searchfcb noch nicht
					verarbeitet *)
	    WHILE (j < 9) DO
		searchfcb[j] := '?';
		INC(j);
	    END;
	    INC(i);
	    Nameprocessed := TRUE;
(*
WRITELN("STERNCHEN: Nach NOT Nameprocesse: i = ",i," j = ",j);
*)
	  ELSE (* EXT verarbeiten *)
	    WHILE (j < 12) DO
		searchfcb[j] := '?';
		INC(j);
	    END;
	    INC(i);
	    Nameprocessed := FALSE;
(*
WRITELN("STERNCHEN: Im ELSE-Zweig von NOT Nameprocesse: i = ",i," j = ",j);
*)
	  END;
	  Patternpresent := TRUE;
	ELSIF (c = '.') THEN
	  INC(i);
	  j := 9;
(*
WRITELN("Punkt processed i= ",i," j = ",j);
*)
	ELSE
	  searchfcb[j] := c;
	  INC(j);
	  INC(i);
	  Patternpresent := TRUE;
(*
WRITELN("Zeichen ganz normal searchfcb zugewiesen, i = ",i," j = ",j," c = ",c);
*)
	END;
  END; (* of WHILE *)

(*
WRITELN("dotPos =",dotPos:3);
WriteString("PrepareFCB: searchfcb[1..11] CHAR = '");
FOR i:=1 TO 11 DO Write(searchfcb[i]); END; Write("'");
WriteLn;
WriteString("PrepareFCB: searchfcb[1..11] BYTE = ");
FOR i:=1 TO 11 DO WriteHex(ORD(searchfcb[i]),3); END; Write("'");
WriteLn;
*)

END PrepareFCBandParameter;

PROCEDURE PrepareDirectoryEntry(entry: ARRAY OF CHAR; VAR FN: TFName );
VAR i,j: INTEGER;
    c: CHAR;
BEGIN
  FN := ''; j := 0;
  FOR i := 1 TO 8 DO
	c := AND07FC( entry[i] );
	IF c # ' ' THEN
	  FN[j] := c; INC(j); FN[j] := 0C;
	END;
  END;

  IF AND07FC( entry[9] ) # ' ' THEN
    FN[j] := '.'; INC(j); FN[j] := 0C;
    FOR i := 9 TO 11 DO
	c := AND07FC( entry[i] );
	IF c # ' ' THEN
	  FN[j] := c; INC(j); FN[j] := 0C;
	END;
    END;
  END;
END PrepareDirectoryEntry;

PROCEDURE ReportDriveError(prefix: ARRAY OF CHAR; driveChar: CHAR);
VAR errorCode: CARDINAL;
BEGIN
  WriteString(prefix); WriteString('Laufwerk '); Write(driveChar);
  errorCode := HLRESULT DIV 256;
  CASE errorCode OF
    1: WriteString(': Disk I/O Error.');
    | 4: WriteString(': Ungültiges Laufwerk.');
    ELSE
      WriteString(': Unbekannter Fehler (H = '); WriteHex(errorCode, 2);
      WriteString('H)');
  END;
  WriteLn;
END ReportDriveError;

PROCEDURE GenCRCXListElement(FLE : PFileElement);
VAR i : CARDINAL;
BEGIN
  WITH FLE^ DO
	WRITE(outputFile,FName);
	FOR i := 1 TO 13-Length(FName) DO WRITE(outputFile,' ') END;
	PrTCRC32OF(crc32);
	WRITE(outputFile,' ');
	PrTCRC16OF(crc16);
	WRITELN(outputFile);
  END;
END GenCRCXListElement;

PROCEDURE GenCRCXList;
VAR FLE : PFileElement;
BEGIN
  WRITELN;
  WRITELN('CRC file "CRCX-LST.CRC" erzeugen...');
  CreateText(outputFile, 'CRCX-LST.CRC');

  FLE := Filelist;
  GenCRCXListElement(FLE);
  WHILE NOT FLE^.lastelement DO
    FLE := FLE^.next;
    GenCRCXListElement(FLE);
  END;

  CloseText(outputFile);
  WRITELN('CRC file "CRCX-LST.CRC" erzeugt!');
END GenCRCXList;

PROCEDURE printFilelistElement(FLE : PFileElement);
VAR i : CARDINAL;
BEGIN
  WITH FLE^ DO
	WRITE('   ', FName);
	FOR i := 1 TO 17-Length(FName) DO WRITE(' ') END;
	PrTCRC32(crc32);
	WRITE('  ');
	PrTCRC16(crc16);
	WRITELN;
  END;
END printFilelistElement;

PROCEDURE printFilelist;
VAR FLE : PFileElement;
BEGIN
  FLE := Filelist;
  printFilelistElement(FLE);
  WHILE NOT FLE^.lastelement DO
    FLE := FLE^.next;
    printFilelistElement(FLE);
  END;
END printFilelist;

PROCEDURE GENCRCofFilelist;
VAR FLE : PFileElement;
    b	: BOOLEAN;
    i	: CARDINAL;
BEGIN
  FLE := Filelist;
  b := GenCRC(FLE);
  WITH FLE^ DO
    WRITE(15C,FName);
    FOR i := 1 TO 17-Length(FName) DO WRITE(' ') END;
    PrTCRC32(crc32);
    WRITE('  ');
    PrTCRC16(crc16);
  END;
  WHILE NOT FLE^.lastelement DO
    WRITELN;
    FLE := FLE^.next;
    b := GenCRC(FLE);
    WITH FLE^ DO
      WRITE(15C,FName);
      FOR i := 1 TO 17-Length(FName) DO WRITE(' ') END;
      PrTCRC32(crc32);
      WRITE('  ');
      PrTCRC16(crc16);
    END;
  END;
END GENCRCofFilelist;

PROCEDURE SearchFiles(VAR searchfcb: TFCB; VAR NoFiles : BOOLEAN ) : BOOLEAN;
VAR FName : TFName;
    FLE : PFileElement;
BEGIN
  FLE := NIL;
  NoFiles := TRUE;
  SetDMA(ADR(dma));
  BDOS(17, ADR(searchfcb));	(* first search *)
  WHILE IORESULT <= 3 DO
    PrepareDirectoryEntry(dma[IORESULT],FName);
    (* WRITELN('  ',FName); *)
    IF Filelist = NIL THEN
	NEW(Filelist);
	Filelist^.next := NIL;
	FilelistLast := Filelist;
	FLE := Filelist;
    ELSIF FLE = NIL THEN
	FLE := Filelist;
    ELSIF FLE^.next = NIL THEN
	FLE^.lastelement := FALSE;
	(***)
	NEW(FLE^.next);
	FLE := FLE^.next;
	FilelistLast := FLE;
	FLE^.next := NIL;
    ELSE
	FLE^.lastelement := FALSE;
	(***)
	FLE := FLE^.next;
    END;
    FLE^.FName := FName;
    FLE^.lastelement := TRUE;
    NoFiles:= FALSE;
    (* SetDMA(ADR(dma)); *)
    BDOS(18, 0);	(* next search *)
  END;
  RETURN (IORESULT = 255) AND ((HLRESULT DIV 256) = 0);
END SearchFiles;

PROCEDURE SearchAndGenCRC(disk,user:CARDINAL);
BEGIN
  WriteString("================================================");
  WriteLn;
  Write(CHR(ORD('A') + disk)); WriteString(': User ');
  WriteInt(user, 2); WriteLn;
  IF NOT SearchFiles(searchfcb,NoFiles) THEN
    ReportDriveError('Search files', CHR(ORD('A') + disk));
  ELSIF NOT NoFiles THEN
    GENCRCofFilelist;
    (* printFilelist; *)
  END;
END SearchAndGenCRC;

PROCEDURE copyFName (VAR s: String; VAR FName : TFName);
VAR i : INTEGER;
BEGIN
  FName := ''; i := 0;
  WHILE (i < 12) AND (s[i] # ' ') DO
    FName[i] := s[i];
    INC(i);
    FName[i] := 0C;
  END;
END copyFName;

PROCEDURE ScanCRCXList;
VAR FLE : PFileElement;
    s	: String;
    b	: BYTE;
BEGIN
  (* Datei inputFile ist geoeffnet. *)
  (* WRITELN('012345678901234567890123456789012345'); *)
  WRITE('Scan CRCX-LST.CRC ');
  FLE := NIL;
  ReadLine(inputFile,s);
  WHILE NOT EOT(inputFile) DO
    (* WRITELN(s,'-',Length(s)); *)
    IF Filelist = NIL THEN
	NEW(Filelist);
	Filelist^.next := NIL;
	FilelistLast := Filelist;
	FLE := Filelist;
    ELSIF FLE = NIL THEN
	FLE := Filelist;
    ELSIF FLE^.next = NIL THEN
	FLE^.lastelement := FALSE;
	(***)
	NEW(FLE^.next);
	FLE := FLE^.next;
	FilelistLast := FLE;
	FLE^.next := NIL;
    ELSE
	FLE^.lastelement := FALSE;
	(***)
	FLE := FLE^.next;
    END;

    WITH FLE^ DO
      lastelement := TRUE;
      copyFName(s,FName);

      IF HexcharsInByte(s[14],s[15],b) THEN
	crc32.crc[3] := b;
      ELSE
	WRITELN('HEXCHARS invalid');
      END;

      IF HexcharsInByte(s[17],s[18],b) THEN
	crc32.crc[2] := b;
      ELSE
	WRITELN('HEXCHARS invalid');
      END;

      IF HexcharsInByte(s[20],s[21],b) THEN
	crc32.crc[1] := b;
      ELSE
	WRITELN('HEXCHARS invalid');
      END;

      IF HexcharsInByte(s[23],s[24],b) THEN
	crc32.crc[0] := b;
      ELSE
	WRITELN('HEXCHARS invalid');
      END;


      IF HexcharsInByte(s[27],s[28],b) THEN
	crc16.crc[1] := b;
      ELSE
	WRITELN('HEXCHARS invalid');
      END;

      IF HexcharsInByte(s[30],s[31],b) THEN
	crc16.crc[0] := b;
      ELSE
	WRITELN('HEXCHARS invalid');
      END;
    END;
    WRITE('.');
    ReadLine(inputFile,s);
  END;
  WRITELN;
END ScanCRCXList;

PROCEDURE TestFilelist;
VAR FLE,TE : PFileElement;
    i,match,notmatch,notfound	: CARDINAL;
BEGIN
  FLE := Filelist;
  match := 0; notmatch := 0; notfound :=0;
  NEW(TE);
  WRITELN('Filename          CRC32         CRC16  Comment');

  TE^.FName := FLE^.FName;
  IF GenCRC(TE) THEN
    WRITE(15C,TE^.FName);
    FOR i := 1 TO 17-Length(TE^.FName) DO WRITE(' ') END;
    PrTCRC32(TE^.crc32);
    WRITE('  ');
    PrTCRC16(TE^.crc16);
    WRITE('  ');
    IF	(TE^.crc32.Wert # FLE^.crc32.Wert) OR
	(TE^.crc16.Wert # FLE^.crc16.Wert)
    THEN
      WRITE('<-- is, was --> '); PrTCRC32(FLE^.crc32);
      WRITE('  '); PrTCRC16(FLE^.crc16);
      INC(notmatch);
    ELSE
      WRITE('*Match*');
      INC(match);
    END;
  ELSE
    WRITE(' File not found');
    INC(notfound);
  END;
  WRITELN;
  WHILE NOT FLE^.lastelement DO
    FLE := FLE^.next;
    TE^.FName := FLE^.FName;
    IF GenCRC(TE) THEN
      WRITE(15C,TE^.FName);
      FOR i := 1 TO 17-Length(TE^.FName) DO WRITE(' ') END;
      PrTCRC32(TE^.crc32);
      WRITE('  ');
      PrTCRC16(TE^.crc16);
      WRITE('  ');
      IF (TE^.crc32.Wert # FLE^.crc32.Wert) OR
	 (TE^.crc16.Wert # FLE^.crc16.Wert)
      THEN
	WRITE('<-- is, was --> '); PrTCRC32(FLE^.crc32);
	WRITE('  '); PrTCRC16(FLE^.crc16);
	INC(notmatch);
      ELSE
	WRITE('*Match*');
	INC(match);
      END;
    ELSE
      WRITE(' File not found');
      INC(notfound);
    END;
    WRITELN;
  END;
  DISPOSE(TE);
  WRITELN;
  IF match # 0 THEN
    WRITELN('Quantity of file CRC that matched -',match);
  END;
  IF notmatch # 0 THEN
    WRITELN('Quantity of file CRC that did not match -',notmatch);
  END;
  IF notfound # 0 THEN
    WRITELN('Quantity of file(s) not found -',notfound);
  END;
END TestFilelist;

BEGIN
  (* Filelist := NIL; *) FilelistLast := NIL;
  Help := FALSE;
  outputEnabled := FALSE;
  Patternpresent := FALSE;
  All := FALSE;
  len := ORD(CmdLine[0]);

  BDOS(25, 0); (* func. 25 give back in Reg. A the current disk *)
  currentDisk := IORESULT;

  BDOS(32,255); (* func. 32 set/get user code *)
  currentUser := IORESULT;

  BDOS(29,0); (* func. 29 give back in Reg. HL the R/O Vactor *)
  readonlyVector.Vector := HLRESULT;
  (* WRITE('readonlyVector:');WriteHex(readonlyVector.Vector,5);WRITELN('H');*)
  FOR i := 0 TO maxDrives - 1 DO
    IF i IN readonlyVector.Disk THEN
      WRITELN('Disk ',CHR(ORD('A') + i),': is readonly');
    END;
  END;

  IF len # 0 THEN
    PrepareFCBandParameter(CmdLine);
  END;

  IF NOT Help THEN
    IF NOT Patternpresent THEN
	FOR i := 1 TO 11 DO
	  searchfcb[i] := '?';
	END;
	(* WRITELN("NO pattern present! --> set pattern *.*"); *)
    END;

    BDOS(45, 255); (* 255 = Im Fehlerfall Keine Fehlermeldung ausgeben und
    			    Programm nicht bennden --> Fehler wird vom Programm
    			    untersucht/behandelt *)
    IF outputEnabled THEN
     IF All THEN
      FOR i := 0 TO maxDrives - 1 DO
	IF SelectDrive(i) THEN
	  FOR j := 0 TO maxUsers - 1 DO
	    SetUser(j);
	    IF outputEnabled AND NOT (i IN readonlyVector.Disk) AND
	       Open(f,'CRCX-LST.CRC')
	    THEN
		Delete(f);
	    END;
	    SearchAndGenCRC(i,j);
	    IF NOT NoFiles AND outputEnabled THEN
		IF NOT (i IN readonlyVector.Disk) THEN
		  GenCRCXList;
		ELSE
		  WRITELN;
		  WRITELN('Cannot write CRCX-LST.CRC, disk ',
	  		   CHR(ORD('A') + i),': is readonly!');
		END;
	    END;
	  END; (* FOR j := ... *)
	ELSE
	  WriteString("================================================");
	  WriteLn;
	  ReportDriveError('select Drive Error', CHR(ORD('A') + i));
	END;
      END; (* For i := ... *)
      IF NOT SelectDrive(currentDisk) THEN
	ReportDriveError('Not selectable default drive ',
				CHR(ORD('A') + currentDisk));
      END;
     ELSE (* IF ALL ... *)
      IF outputEnabled AND NOT (currentDisk IN readonlyVector.Disk) AND
         Open(f,'CRCX-LST.CRC')
      THEN
	Delete(f);
      END;
      SearchAndGenCRC(currentDisk,currentUser);
      IF NOT NoFiles AND outputEnabled THEN
	IF NOT (currentDisk IN readonlyVector.Disk) THEN
	  GenCRCXList;
	ELSE
	  WRITELN('Cannot write CRCX-LST.CRC, disk ',
	  	  CHR(ORD('A') + currentDisk),': is readonly!');
	END;
      END;
     END; (* IF ALL ... ELSE *)
    ELSE (* IF outputEnabled ... *)
     IF All THEN
      FOR i := 0 TO maxDrives - 1 DO
	IF SelectDrive(i) THEN
	  FOR j := 0 TO maxUsers - 1 DO
	    SetUser(j);
	    WriteString("================================================");
	    WriteLn;
	    Write(CHR(ORD('A') + i)); WriteString(': User ');
	    WriteInt(j, 2); WriteLn;
	    IF OpenText(inputFile,'CRCX-LST.CRC') THEN
	      ScanCRCXList;
              CloseText(inputFile);
	      TestFilelist;
(*
	    ELSE
	      WRITELN('No CRCX-LST.CRC present! Use the flag /H or /? for help.');
*)
	    END;
	  END; (* FOR j := ... *)
	ELSE
	  WriteString("================================================");
	  WriteLn;
	  ReportDriveError('select Drive Error', CHR(ORD('A') + i));
	END;
      END; (* For i := ... *)
      IF NOT SelectDrive(currentDisk) THEN
	ReportDriveError('Not selectable default drive ',
				CHR(ORD('A') + currentDisk));
      END;
     ELSE (* IF ALL ... *)
      IF OpenText(inputFile,'CRCX-LST.CRC') THEN
	ScanCRCXList;
        CloseText(inputFile);
	TestFilelist;
      ELSE
	WRITELN('No CRCX-LST.CRC present! Use the flag /H or /? for help.');
      END;
     END;
    END;
  ELSE
    WRITELN("Help:");
    WRITELN;
    WRITELN('crcx <pattern> /flag1 /flag2 ...');
    WRITELN;
    WRITELN('/h or /? --> get this help');
    WRITELN('/g --> generate a CRCX-LST.CRC file which contents the CRC32/CRC16');
    WRITELN('/a --> searches on all disks and user 1..15');
(*    WRITELN('/f --> Full output'); *)
    WRITELN("If there is no flag '/g' CRCX searches for CRCX-LST.CRC");
    WRITELN("and test all files which are in it.");
  END; (* of NOT Help *)

  WriteString('Done');
END CRCX.
                         