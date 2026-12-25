# Source und destination disk
#
# Sourcdisk is the disk on which are the source files of the project
SOURCEdsk= D:
# DESTdsk is the disk on which will residents the compiled and linked files
DESTdsk = E:
#
CCC	= cc
CFLAGS	= -v -o
CFLAGSC = -c	# nur obj-Datei erzeugen
CFLAGSS = -s
LEER	=

OBJ	= disk1.obj disk2.obj disk3.obj disk4.obj disksort.obj

disksort.com: $(OBJ)
	3erase disksort.msg
	pip $(DESTdsk)=$(SOURCEdsk)disksort.msg
	mera
	l80 xxxmain,disksort,disk1,disk2,disk3,disk4,mylib/s,disksort/n/y/e
	crc disksort.com
	; crc of disksort.com (english version) must be 1A 80
	; crc of disksort.com (german version) must be 9d cc
	;

$(OBJ): disk.h

disk1.obj: $(SOURCEdsk)disk1.c
	era disk1.obj
	era disk1.c
	pip $(DESTdsk)=$(SOURCEdsk)disk1.c
	$(CCC) $(CFLAGS) $(CFLAGSC) disk1.c
	; era disk1.c

disk2.obj: $(SOURCEdsk)disk2.c
	pip $(DESTdsk)=$(SOURCEdsk)disk2.c
	era disk2.z80
	$(CCC) $(CFLAGS) disk2
	era disk2.c
	ren disk2.z80=disk2.asm
	$(ASM) disk2$(ASMFLAGS)
	era disk2.z80

disk3.obj: $(SOURCEdsk)disk3.c
	pip $(DESTdsk)=$(SOURCEdsk)disk3.c
	era disk3.z80
	$(CCC) $(CFLAGS) disk3
	era disk3.c
	ren disk3.z80=disk3.asm
	$(ASM) disk3$(ASMFLAGS)
	era disk3.z80

disk4.obj: $(SOURCEdsk)disk4.c
	pip $(DESTdsk)=$(SOURCEdsk)disk4.c
	era disk4.z80
	$(CCC) $(CFLAGS) disk4
	era disk4.c
	ren disk4.z80=disk4.asm
	$(ASM) disk4$(ASMFLAGS)
	era disk4.z80

disksort.obj: $(SOURCEdsk)disksort.c
	pip $(DESTdsk)=$(SOURCEdsk)disksort.c
	era disksort.z80
	$(CCC) $(CFLAGS) disksort
	era disksort.c
	ren disksort.z80=disksort.asm
	$(ASM) disksort$(ASMFLAGS)
	# era disksort.z80

disk.h: $(SOURCEdsk)disk.h
	era disk.h
	pip $(DESTdsk)=$(SOURCEdsk)disk.h

clean:
	3erase disk?.rel disksort.rel
	3erase disk?.z80 disksort.z80
	3erase disk?.asm disksort.asm
	3erase disk?.prn disksort.prn
	3erase *.sym
	3erase *.lst
	3erase disk?.c disk.h disksort.c disksort.com disksort.msg
