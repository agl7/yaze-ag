MODULE FileSearchAll;

FROM SYSTEM IMPORT ADR, ADDRESS, BDOS, IORESULT, HLRESULT;
FROM InOut  IMPORT WriteString, WriteLn, Write, WriteInt, WriteHex;
FROM Files  IMPORT FILE, Open, Delete;
IMPORT Texts;
FROM CRC3216 IMPORT AND07FC, (* AND 07FH mit CHAR, Rueckgabewert als CHAR *)
		    AND07FB; (* AND 07FH mit BYTE, Rueckgabewert als BYTE *)

CONST
  maxDrives = 16;  (* Laufwerke A–P *)
  maxUsers  = 16;  (* Userbereiche 0–15 *)
  EOT	    = 32C; (* End of Text (^Z) *)

TYPE
  CmdLineBuffer = ARRAY [0..127] OF CHAR;

VAR
  CmdLine[0080H] : CmdLineBuffer;
  fcb: ARRAY [0..36] OF CHAR;
  f : FILE;
  outputFile: Texts.TEXT;
  outputEnabled,Patternvorhanden: BOOLEAN;
  dma: ARRAY [0..3], [0..31] OF CHAR;
  c: CHAR;
  i,j, len, currentDisk : CARDINAL;
  Help : BOOLEAN;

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

  FOR i := 0 TO 35 DO fcb[i] := 0C END; (* Ganzen FCB mit 0 belegen *)
  FOR i := 1 TO 11 DO fcb[i] := ' ' END;(* Name + EXT mit ' ' auffllen *)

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

	IF (c = '/') THEN
(*
WRITELN("IF von '/' betreten.");
*)
	  IF ( (pattern[i+1] = 'H') OR (pattern[i+1] = '?') ) THEN
	    Help := TRUE;
(*
WRITELN("HELP eingeschaltet");
*)
	  ELSIF (c = '/') AND (pattern[i+1] = 'F') THEN
	    outputEnabled := TRUE;
(*
WRITELN("'Output in File' eingeschaltet");
*)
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
	  IF NOT Nameprocessed THEN  (* Ist der Name im fcb noch nicht
					verarbeitet *)
	    WHILE (j < 9) DO
		fcb[j] := '?';
		INC(j);
	    END;
	    INC(i);
	    Nameprocessed := TRUE;
(*
WRITELN("STERNCHEN: Nach NOT Nameprocesse: i = ",i," j = ",j);
*)
	  ELSE (* EXT verarbeiten *)
	    WHILE (j < 12) DO
		fcb[j] := '?';
		INC(j);
	    END;
	    INC(i);
	    Nameprocessed := FALSE;
(*
WRITELN("STERNCHEN: Im ELSE-Zweig von NOT Nameprocesse: i = ",i," j = ",j);
*)
	  END;
	  Patternvorhanden := TRUE;
	ELSIF (c = '.') THEN
	  INC(i);
	  j := 9;
(*
WRITELN("Punkt processed i= ",i," j = ",j);
*)
	ELSE
	  fcb[j] := c;
	  INC(j);
	  INC(i);
	  Patternvorhanden := TRUE;
(*
WRITELN("Zeichen ganz normal fcb zugewiesen, i = ",i," j = ",j," c = ",c);
*)
	END;
  END; (* of WHILE *)

(*
WRITELN("dotPos =",dotPos:3);
WriteString("PrepareFCB: fcb[1..11] CHAR = '");
FOR i:=1 TO 11 DO Write(fcb[i]); END; Write("'");
WriteLn;
WriteString("PrepareFCB: fcb[1..11] BYTE = ");
FOR i:=1 TO 11 DO WriteHex(ORD(fcb[i]),3); END; Write("'");
WriteLn;
*)

END PrepareFCBandParameter;

PROCEDURE PrintDirectoryEntry(disk,user : CARDINAL; entry: ARRAY OF CHAR);
VAR i: INTEGER;
BEGIN
  WriteString('  ');
  IF outputEnabled THEN
	WRITE(outputFile,CHR(ORD('A') + disk),":",user:1,":");
  END;
  FOR i := 1 TO 8 DO
    (* IF entry[i] # ' ' THEN *)
	Write(AND07FC( entry[i]) );
	IF outputEnabled THEN WRITE(outputFile, AND07FC(entry[i])); END;
    (* END; *)
  END;
  Write('.');
  IF outputEnabled THEN WRITE(outputFile, '.'); END;
  FOR i := 9 TO 11 DO
    (* IF entry[i] # ' ' THEN *)
	Write(AND07FC( entry[i]) );
	IF outputEnabled THEN WRITE(outputFile, AND07FC(entry[i])); END;
    (* END; *)
  END;
  WriteLn;
  IF outputEnabled THEN WRITELN(outputFile); END;
END PrintDirectoryEntry;

PROCEDURE ReportDriveError(prefix: ARRAY OF CHAR; driveChar: CHAR);
VAR errorCode: CARDINAL;
BEGIN
  WriteString(prefix); WriteString('Laufwerk '); Write(driveChar);
  errorCode := HLRESULT DIV 256;
  CASE errorCode OF
    1: WriteString(': Disk I/O Error.');
    | 4: WriteString(': Ungültiges Laufwerk.');
    ELSE
      WriteString(': Unbekannter Fehler (H = '); WriteHex(errorCode, 2); WriteString('H)');
  END;
  WriteLn;
END ReportDriveError;

PROCEDURE SearchAndList(disk,user : CARDINAL) : BOOLEAN;
BEGIN
  SetDMA(ADR(dma));
  BDOS(17, ADR(fcb));	(* first search *)
  WHILE IORESULT <= 3 DO
    PrintDirectoryEntry(disk,user,dma[IORESULT]);
    BDOS(18, 0);	(* next search *)
  END;
  RETURN (IORESULT = 255) AND ((HLRESULT DIV 256) = 0);
END SearchAndList;

BEGIN
  Help := FALSE;
  outputEnabled := FALSE;
  Patternvorhanden := FALSE;
  len := ORD(CmdLine[0]);
WriteString('MAIN: Anzahl von Zeichen fuer die Parameter:');
WriteHex(len,3); WriteLn;

  c := AND07FC(206C);
  WriteString("MAIN: c ="); WriteHex(ORD(c),5); WriteLn;
  BDOS(25, 0); (* func. 25 give back in Reg. A the current disk *)
  currentDisk := IORESULT;

  PrepareFCBandParameter(CmdLine);

  IF NOT Help THEN

    IF NOT Patternvorhanden THEN
	FOR i := 1 TO 11 DO
	  fcb[i] := '?';
	END;
WRITELN("MAIN: in NOT Patternvorhanden --> fcb bit '?' aufgefuellt!");
    END;

WriteString("MAIN: fcb[1..11] CHAR = '");
FOR i:=1 TO 11 DO Write(fcb[i]); END; Write("'");
WriteLn;
WriteString("MAIN: fcb[1..11] BYTE = ");
FOR i:=1 TO 11 DO WriteHex(ORD(fcb[i]),3); END; Write("'");
WriteLn;

    IF outputEnabled THEN
      IF Open(f,'FILELIST.TXT') THEN
	Delete(f);
      END;
      Texts.CreateText(outputFile, 'FILELIST.TXT');
    END;
    BDOS(45, 255); (* 255 = Im Fehlerfall Keine Fehlermeldung ausgeben und
    			    Programm nicht bennden --> Fehler wird vom Programm
    			    untersucht/behandelt *)

    WriteString('Suche auf allen Laufwerken und Userbereichen...'); WriteLn;

    FOR i := 0 TO maxDrives - 1 DO
      IF SelectDrive(i) THEN
        FOR j := 0 TO maxUsers - 1 DO
          SetUser(j);
	  WriteString("==========================================="); WriteLn;
          Write(CHR(ORD('A') + i)); WriteString(': User ');
          WriteInt(j, 2); WriteLn;
          IF NOT SearchAndList(i,j) THEN
            ReportDriveError('  ', CHR(ORD('A') + i));
          END;
        END;
      ELSE
	WriteString("==========================================="); WriteLn;
        ReportDriveError('', CHR(ORD('A') + i));
      END;
    END;
  ELSE
    WRITELN("Hilfetext ...");
  END; (* of NOT Help *)

  WriteString('Fertig.'); WriteLn;
  IF outputEnabled THEN
		  WRITE(outputFile,EOT);
		  Texts.CloseText(outputFile);
		END;
  IF NOT SelectDrive(currentDisk) THEN
    ReportDriveError('Nicht selektierbases Default ',
			CHR(ORD('A') + currentDisk));
  END;
END FileSearchAll.
                                                               