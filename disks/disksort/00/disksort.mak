# Source und destination disk
#
# Sourcdisk is the disk on which are the source files of the project
SOURCEdsk= D:
# DESTdsk is the disk on which will residents the compiled and linked files
DESTdsk = E:
#
CCC	= ccz
CFLAGS	= /08sd
ASM	= Z80ASM
ASMFLAGS= /M6
LEER	=

OBJ	= disk1.rel disk2.rel disk3.rel disk4.rel disksort.rel

disksort.com: $(OBJ)
	3erase disksort.msg
	pip $(DESTdsk)=$(SOURCEdsk)disksort.msg
	mera
	l80 xxxmain,disksort,disk1,disk2,disk3,disk4,mylib/s,disksort/n/y/e
	crc disksort.com
	; crc of disksort.com (english version) must be E0 76
	; crc of disksort.com (german version) must be 9d cc
	;

$(OBJ): disk.h

disk1.rel: $(SOURCEdsk)disk1.c
	pip $(DESTdsk)=$(SOURCEdsk)disk1.c
	era disk1.z80
	$(CCC) $(CFLAGS) disk1
	era disk1.c
	ren disk1.z80=disk1.asm
	$(ASM) disk1$(ASMFLAGS)
	era disk1.z80

disk2.rel: $(SOURCEdsk)disk2.c
	pip $(DESTdsk)=$(SOURCEdsk)disk2.c
	era disk2.z80
	$(CCC) $(CFLAGS) disk2
	era disk2.c
	ren disk2.z80=disk2.asm
	$(ASM) disk2$(ASMFLAGS)
	era disk2.z80

disk3.rel: $(SOURCEdsk)disk3.c
	pip $(DESTdsk)=$(SOURCEdsk)disk3.c
	era disk3.z80
	$(CCC) $(CFLAGS) disk3
	era disk3.c
	ren disk3.z80=disk3.asm
	$(ASM) disk3$(ASMFLAGS)
	era disk3.z80

disk4.rel: $(SOURCEdsk)disk4.c
	pip $(DESTdsk)=$(SOURCEdsk)disk4.c
	era disk4.z80
	$(CCC) $(CFLAGS) disk4
	era disk4.c
	ren disk4.z80=disk4.asm
	$(ASM) disk4$(ASMFLAGS)
	era disk4.z80

disksort.rel: $(SOURCEdsk)disksort.c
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
