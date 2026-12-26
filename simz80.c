/* Z80 instruction set simulator.
   Copyright (C) 1995  Frank D. Cringle.

This file is part of yaze - yet another Z80 emulator.

Yaze is free software; you can redistribute it and/or modify it under
the terms of the GNU General Public License as published by the Free
Software Foundation; either version 2 of the License, or (at your
option) any later version.

This program is distributed in the hope that it will be useful, but
WITHOUT ANY WARRANTY; without even the implied warranty of
MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
General Public License for more details.

You should have received a copy of the GNU General Public License
along with this program; if not, write to the Free Software
Foundation, Inc., 59 Temple Place - Suite 330, Boston, MA 02111-1307, USA. */

/* This file was generated from simz80.pl
   with the following choice of options */
char *perl_params =
    "combine=0,"
    "optab=0,"
    "cb_inline=1,"
    "dfd_inline=1,"
    "ed_inline=1";

#include <stddef.h>
#include <stdint.h>
#include "mem_mmu.h"
#include "simz80.h"

static const unsigned char partab[256] = {
	4,0,0,4,0,4,4,0,0,4,4,0,4,0,0,4,
	0,4,4,0,4,0,0,4,4,0,0,4,0,4,4,0,
	0,4,4,0,4,0,0,4,4,0,0,4,0,4,4,0,
	4,0,0,4,0,4,4,0,0,4,4,0,4,0,0,4,
	0,4,4,0,4,0,0,4,4,0,0,4,0,4,4,0,
	4,0,0,4,0,4,4,0,0,4,4,0,4,0,0,4,
	4,0,0,4,0,4,4,0,0,4,4,0,4,0,0,4,
	0,4,4,0,4,0,0,4,4,0,0,4,0,4,4,0,
	0,4,4,0,4,0,0,4,4,0,0,4,0,4,4,0,
	4,0,0,4,0,4,4,0,0,4,4,0,4,0,0,4,
	4,0,0,4,0,4,4,0,0,4,4,0,4,0,0,4,
	0,4,4,0,4,0,0,4,4,0,0,4,0,4,4,0,
	4,0,0,4,0,4,4,0,0,4,4,0,4,0,0,4,
	0,4,4,0,4,0,0,4,4,0,0,4,0,4,4,0,
	0,4,4,0,4,0,0,4,4,0,0,4,0,4,4,0,
	4,0,0,4,0,4,4,0,0,4,4,0,4,0,0,4,
};

#define parity(x)	partab[(x)&0xff]

/* Flag tables.  The compiler computes them from the formulas below.

   Indexes of 9 bits are a result with its carry/borrow in bit 8.  'cbits' is
   operand1 ^ operand2 ^ result, the carries into each bit position.  */
#define TAB4(f,i)	f(i), f((i)+1), f((i)+2), f((i)+3)
#define TAB16(f,i)	TAB4(f,i), TAB4(f,(i)+4), TAB4(f,(i)+8), TAB4(f,(i)+12)
#define TAB64(f,i)	TAB16(f,i), TAB16(f,(i)+16), TAB16(f,(i)+32), TAB16(f,(i)+48)
#define TAB256(f,i)	TAB64(f,i), TAB64(f,(i)+64), TAB64(f,(i)+128), TAB64(f,(i)+192)

#define T_SZ(i)		(((i) & 0xa8) | ((((i) & 0xff) == 0) << 6))
#define T_PAR(i)	((~((i) ^ ((i)>>1) ^ ((i)>>2) ^ ((i)>>3) ^ ((i)>>4) ^ \
			    ((i)>>5) ^ ((i)>>6) ^ ((i)>>7)) & 1) << 2)
#define T_LOGIC(i)	(((i) << 8) | T_SZ(i) | T_PAR(i))
#define T_ARITH(i)	((((i) & 0xff) << 8) | T_SZ(i) | ((i) >> 8))
#define T_HV(i)		(((i) & 0x10) | ((((i) >> 6) ^ ((i) >> 5)) & 4))
#define T_INC(i)	(T_SZ(i) | ((((i) & 0xf) == 0) << 4) | (((i) == 0x80) << 2))
#define T_DEC(i)	(T_SZ(i) | ((((i) & 0xf) == 0xf) << 4) | \
			    (((i) == 0x7f) << 2) | 2)

/* A and S,Z,5,3,P of a logical result */
static const WORD logictab[256] = { TAB256(T_LOGIC,0) };
/* A and S,Z,5,3,C of an 8 bit addition or subtraction */
static const WORD arithtab[512] = { TAB256(T_ARITH,0), TAB256(T_ARITH,256) };
/* H and V of an 8 bit addition or subtraction, from cbits */
static const BYTE hvtab[512] = { TAB256(T_HV,0), TAB256(T_HV,256) };
/* all flags but C of INC and DEC, from the result */
static const BYTE inctab[256] = { TAB256(T_INC,0) };
static const BYTE dectab[256] = { TAB256(T_DEC,0) };

#define AF_LOGIC(sum)		logictab[sum]		/* sum: 0..255 */
#define AF_ADD(sum, cbits)	(arithtab[(sum) & 0x1ff] | hvtab[(cbits) & 0x1ff])
#define AF_SUB(sum, cbits)	(AF_ADD(sum, cbits) | 2)
#define FLAGS_CP(sum, cbits, temp)	/* 5 and 3 come from the operand */ \
	((arithtab[(sum) & 0x1ff] & 0xd7) | ((temp) & 0x28) | \
	 hvtab[(cbits) & 0x1ff] | 2)
#define FLAGS_INC(temp)		inctab[(temp) & 0xff]
#define FLAGS_DEC(temp)		dectab[(temp) & 0xff]
#define FLAGS_SZP(temp)		(logictab[(temp) & 0xff] & 0xff)


/* rotateShiftTable[i] = (i & 0xa8) | (((i & 0xff) == 0) << 6) | parityTable[i & 0xff], i = 0..255 */
/*
static const BYTE rotateShiftTable[256] = {
     68,  0,  0,  4,  0,  4,  4,  0,  8, 12, 12,  8, 12,  8,  8, 12,
      0,  4,  4,  0,  4,  0,  0,  4, 12,  8,  8, 12,  8, 12, 12,  8,
     32, 36, 36, 32, 36, 32, 32, 36, 44, 40, 40, 44, 40, 44, 44, 40,
     36, 32, 32, 36, 32, 36, 36, 32, 40, 44, 44, 40, 44, 40, 40, 44,
      0,  4,  4,  0,  4,  0,  0,  4, 12,  8,  8, 12,  8, 12, 12,  8,
      4,  0,  0,  4,  0,  4,  4,  0,  8, 12, 12,  8, 12,  8,  8, 12,
     36, 32, 32, 36, 32, 36, 36, 32, 40, 44, 44, 40, 44, 40, 40, 44,
     32, 36, 36, 32, 36, 32, 32, 36, 44, 40, 40, 44, 40, 44, 44, 40,
    128,132,132,128,132,128,128,132,140,136,136,140,136,140,140,136,
    132,128,128,132,128,132,132,128,136,140,140,136,140,136,136,140,
    164,160,160,164,160,164,164,160,168,172,172,168,172,168,168,172,
    160,164,164,160,164,160,160,164,172,168,168,172,168,172,172,168,
    132,128,128,132,128,132,132,128,136,140,140,136,140,136,136,140,
    128,132,132,128,132,128,128,132,140,136,136,140,136,140,140,136,
    160,164,164,160,164,160,160,164,172,168,168,172,168,172,172,168,
    164,160,160,164,160,164,164,160,168,172,172,168,172,168,168,172,
};
 * This Table is for test. It's not used in simz80.c
*/


#ifdef DEBUG
volatile int stopsim;
#endif

/*  Macros for the IN/OUT instructions INI/INIR/IND/INDR/OUTI/OTIR/OUTD/OTDR
 *  (c) Peter Schorn, Switzerland (https://schorn.ch)

    Pre condition
        temp == value of register B at entry of the instruction
        acu == value of transferred byte (IN or OUT)
    Post condition
        F is set correctly

    Use INOUTFLAGS_ZERO(x) for INIR/INDR/OTIR/OTDR where
        x == (C + 1) & 0xff for INIR
        x == L              for OTIR and OTDR
        x == (C - 1) & 0xff for INDR
    Use INOUTFLAGS_NONZERO(x) for INI/IND/OUTI/OUTD where
        x == (C + 1) & 0xff for INI
        x == L              for OUTI and OUTD
        x == (C - 1) & 0xff for IND
*/
#define INOUTFLAGS(syxz, x)                                             \
    AF = (AF & 0xff00) | (syxz) |               /* SF, YF, XF, ZF   */  \
        ((acu & 0x80) >> 6) |                           /* NF       */  \
        ((acu + (x)) > 0xff ? (FLAG_C | FLAG_H) : 0) |  /* CF, HF   */  \
        partab[((acu + (x)) & 7) ^ hreg(BC)]                /* PF       */

#define INOUTFLAGS_ZERO(x)						\
    AF = (AF & 0xff00) | (FLAG_Z) |             /* SF, YF, XF, ZF   */  \
        ((acu & 0x80) >> 6) |                           /* NF       */  \
        ((acu + (x)) > 0xff ? (FLAG_C | FLAG_H) : 0) |  /* CF, HF   */  \
        partab[((acu + (x)) & 7)]			/* PF       */

#define INOUTFLAGS_NONZERO(x)                                           \
    INOUTFLAGS((hreg(BC) & 0xa8) | ((hreg(BC) == 0) << 6), x)


#define POP(x)	do {							\
	FASTREG y = RAM_pp(SP);						\
	x = y + (RAM_pp(SP) << 8);					\
} while (0)

#define PUSH(x) do {							\
	mm_RAM(SP) = (x) >> 8;						\
	mm_RAM(SP) = x;							\
} while (0)

#define JPC(cond) pp = cond ? HOSTPC(PEEK16()) : pp+2

#define CALLC(cond) {							\
    if (cond) {								\
	FASTREG adrr = PEEK16();					\
	FASTREG ret = Z80PC() + 2;					\
	PUSH(ret);							\
	pp = HOSTPC(adrr);						\
    }									\
    else								\
	pp += 2;							\
}

/* load Z80 registers into (we hope) host registers */
#define LOAD_STATE()							\
    PC = pc;								\
    AF = af[af_sel];							\
    BC = regs[regs_sel].bc;						\
    DE = regs[regs_sel].de;						\
    HL = regs[regs_sel].hl;						\
    IX = ix;								\
    IY = iy;								\
    SP = sp

/* load Z80 registers into (we hope) host registers */
#define DECLARE_STATE()							\
    FASTREG PC = pc;							\
    FASTREG AF = af[af_sel];						\
    FASTREG BC = regs[regs_sel].bc;					\
    FASTREG DE = regs[regs_sel].de;					\
    FASTREG HL = regs[regs_sel].hl;					\
    FASTREG IX = ix;							\
    FASTREG IY = iy;							\
    FASTREG SP = sp

/* save Z80 registers back into memory */
#define SAVE_STATE()							\
    pc = PC;								\
    af[af_sel] = AF;							\
    regs[regs_sel].bc = BC;						\
    regs[regs_sel].de = DE;						\
    regs[regs_sel].hl = HL;						\
    ix = IX;								\
    iy = IY;								\
    sp = SP

/* Threaded dispatch (GNU C labels-as-values) is used with gcc/clang unless
   DEBUG or NO_THREADED_DISPATCH is defined; otherwise a plain switch. */
#if defined(__GNUC__) && !defined(DEBUG) && !defined(NO_THREADED_DISPATCH)
#define SIMZ80_THREADED 1
#pragma GCC diagnostic push
#pragma GCC diagnostic ignored "-Wpedantic"
#ifdef __clang__
#pragma clang diagnostic ignored "-Wgnu-label-as-value"
#endif
#endif

/* The program counter is kept as the host pointer 'pp'.

   Host memory behind the Z80 address space is contiguous only in runs of
   pages (with banked CP/M 3.1 e.g. the TPA bank and the common memory), so
   pp is valid inside the run it points into:

	pcoff		pp - pcoff is the Z80 address
	pcstart		host address of the start of the run
	pcend		first address where an instruction of 4 bytes (the
			longest one) would not fit into the run any more
	pclen		pcend - pcstart

   An opcode that is not a jump can only leave the run at the end, so
   NEXT_OP needs one compare.  A jump can go anywhere: NEXT_JUMP checks
   both ends.  Outside of the run 'refill' looks up the run of the new
   address.  An instruction in the last 3 bytes of a run is executed from
   a copy (pcbuf), with pcstart == pcend so that refill is always taken
   after it.  */
#define Z80PC()		((FASTREG)((uintptr_t)pp - pcoff))
#define HOSTPC(a)	((BYTE *)(pcoff + ((a) & 0xffff)))
#define FETCH8()	(*pp++)
#define PEEK8()		(*pp)
#define PEEK16()	(pp[0] | (pp[1] << 8))
#define PC_PAST_END()	((uintptr_t)pp >= pcend)
#define PC_OUTSIDE()	((uintptr_t)pp - pcstart >= pclen)

FASTWORK
simz80(FASTREG PC)
{
    FASTREG AF = af[af_sel];
    FASTREG BC = regs[regs_sel].bc;
    FASTREG DE = regs[regs_sel].de;
    FASTREG HL = regs[regs_sel].hl;
    FASTREG SP = sp;
    FASTREG IX = ix;
    FASTREG IY = iy;
    FASTWORK temp, acu, sum, cbits;
    FASTWORK op, adr;
    BYTE *pp = NULL;			/* refill is taken at the start */
    uintptr_t pcoff = (uintptr_t)0 - PC, pcstart = 0, pcend = 0, pclen = 0;
    BYTE pcbuf[4];
#ifdef MMU
    FASTREG tmp2;
    /* The MMU page table cannot change while simz80() runs: MMU switching
       is only done by bios(), which is reached after simz80() has returned
       (HALT).  Work on a private copy of the active table.  Otherwise every
       emulated byte store (through a BYTE*, which may alias any global)
       forces the compiler to reload the global 'mmu' and its page pointers
       before the next memory access, including every opcode fetch. */
    pagetab_struct mmu_local = *mmu;
#define mmu (&mmu_local)
#endif

#ifdef SIMZ80_THREADED
    /* Threaded dispatch: every instruction ends with its own indirect jump
       to the next handler, instead of all 256 handlers sharing the single
       jump of a switch.  That lets the host's branch predictor learn which
       handler tends to follow which. */
    static void *const optab[256] = {
	&&op_00, &&op_01, &&op_02, &&op_03, &&op_04, &&op_05, &&op_06, &&op_07,
	&&op_08, &&op_09, &&op_0A, &&op_0B, &&op_0C, &&op_0D, &&op_0E, &&op_0F,
	&&op_10, &&op_11, &&op_12, &&op_13, &&op_14, &&op_15, &&op_16, &&op_17,
	&&op_18, &&op_19, &&op_1A, &&op_1B, &&op_1C, &&op_1D, &&op_1E, &&op_1F,
	&&op_20, &&op_21, &&op_22, &&op_23, &&op_24, &&op_25, &&op_26, &&op_27,
	&&op_28, &&op_29, &&op_2A, &&op_2B, &&op_2C, &&op_2D, &&op_2E, &&op_2F,
	&&op_30, &&op_31, &&op_32, &&op_33, &&op_34, &&op_35, &&op_36, &&op_37,
	&&op_38, &&op_39, &&op_3A, &&op_3B, &&op_3C, &&op_3D, &&op_3E, &&op_3F,
	&&op_40, &&op_41, &&op_42, &&op_43, &&op_44, &&op_45, &&op_46, &&op_47,
	&&op_48, &&op_49, &&op_4A, &&op_4B, &&op_4C, &&op_4D, &&op_4E, &&op_4F,
	&&op_50, &&op_51, &&op_52, &&op_53, &&op_54, &&op_55, &&op_56, &&op_57,
	&&op_58, &&op_59, &&op_5A, &&op_5B, &&op_5C, &&op_5D, &&op_5E, &&op_5F,
	&&op_60, &&op_61, &&op_62, &&op_63, &&op_64, &&op_65, &&op_66, &&op_67,
	&&op_68, &&op_69, &&op_6A, &&op_6B, &&op_6C, &&op_6D, &&op_6E, &&op_6F,
	&&op_70, &&op_71, &&op_72, &&op_73, &&op_74, &&op_75, &&op_76, &&op_77,
	&&op_78, &&op_79, &&op_7A, &&op_7B, &&op_7C, &&op_7D, &&op_7E, &&op_7F,
	&&op_80, &&op_81, &&op_82, &&op_83, &&op_84, &&op_85, &&op_86, &&op_87,
	&&op_88, &&op_89, &&op_8A, &&op_8B, &&op_8C, &&op_8D, &&op_8E, &&op_8F,
	&&op_90, &&op_91, &&op_92, &&op_93, &&op_94, &&op_95, &&op_96, &&op_97,
	&&op_98, &&op_99, &&op_9A, &&op_9B, &&op_9C, &&op_9D, &&op_9E, &&op_9F,
	&&op_A0, &&op_A1, &&op_A2, &&op_A3, &&op_A4, &&op_A5, &&op_A6, &&op_A7,
	&&op_A8, &&op_A9, &&op_AA, &&op_AB, &&op_AC, &&op_AD, &&op_AE, &&op_AF,
	&&op_B0, &&op_B1, &&op_B2, &&op_B3, &&op_B4, &&op_B5, &&op_B6, &&op_B7,
	&&op_B8, &&op_B9, &&op_BA, &&op_BB, &&op_BC, &&op_BD, &&op_BE, &&op_BF,
	&&op_C0, &&op_C1, &&op_C2, &&op_C3, &&op_C4, &&op_C5, &&op_C6, &&op_C7,
	&&op_C8, &&op_C9, &&op_CA, &&op_CB, &&op_CC, &&op_CD, &&op_CE, &&op_CF,
	&&op_D0, &&op_D1, &&op_D2, &&op_D3, &&op_D4, &&op_D5, &&op_D6, &&op_D7,
	&&op_D8, &&op_D9, &&op_DA, &&op_DB, &&op_DC, &&op_DD, &&op_DE, &&op_DF,
	&&op_E0, &&op_E1, &&op_E2, &&op_E3, &&op_E4, &&op_E5, &&op_E6, &&op_E7,
	&&op_E8, &&op_E9, &&op_EA, &&op_EB, &&op_EC, &&op_ED, &&op_EE, &&op_EF,
	&&op_F0, &&op_F1, &&op_F2, &&op_F3, &&op_F4, &&op_F5, &&op_F6, &&op_F7,
	&&op_F8, &&op_F9, &&op_FA, &&op_FB, &&op_FC, &&op_FD, &&op_FE, &&op_FF
    };
#define OP(n)		op_##n
/* clang would merge the identical ends of the handlers, and with them the
   indirect jumps (on ARM into a single one).  An empty asm with a different
   operand in each of them, between the load of the address and the jump,
   prevents that; it generates no code. */
#ifdef __clang__
#define GOTO_NEXT()	do {						\
			    void *next = optab[FETCH8()];		\
			    __asm__ volatile ("" : "+r" (next)		\
						 : "i" (__COUNTER__));	\
			    goto *next;					\
			} while (0)
#else
#define GOTO_NEXT()	goto *optab[FETCH8()]
#endif
#define NEXT_OP		do {						\
			    if (__builtin_expect(PC_PAST_END(), 0))	\
				goto refill;				\
			    GOTO_NEXT();				\
			} while (0)
#define NEXT_JUMP	do {						\
			    if (__builtin_expect(PC_OUTSIDE(), 0))	\
				goto refill;				\
			    GOTO_NEXT();				\
			} while (0)
#define DISPATCH	GOTO_NEXT();
#else
#define OP(n)		case 0x##n
#define NEXT_OP		break
#define NEXT_JUMP	break
#define DISPATCH	switch(FETCH8())
#endif

#ifdef DEBUG
    while (!stopsim) {
#else
    while (1) {
#endif
    if (PC_OUTSIDE()) {
	FASTREG first, last;
#ifdef SIMZ80_THREADED
    refill:
#endif
	PC = Z80PC() & 0xffff;
	first = last = PC >> 12;
	while (first > 0 &&
	       RAMPointer(first << 12) == RAMPointer((first-1) << 12) + 0x1000)
	    --first;
	while (last < 15 &&
	       RAMPointer((last+1) << 12) == RAMPointer(last << 12) + 0x1000)
	    ++last;
	if (PC + 4 <= (last+1) << 12) {
	    pp = RAMPointer(PC);
	    pcoff = (uintptr_t)pp - PC;
	    pcstart = pcoff + (first << 12);
	    pcend = pcoff + ((last+1) << 12) - 3;
	    pclen = pcend - pcstart;
	} else {
	    pcbuf[0] = RAM(PC);
	    pcbuf[1] = RAM(PC+1);
	    pcbuf[2] = RAM(PC+2);
	    pcbuf[3] = RAM(PC+3);
	    pp = pcbuf;
	    pcoff = (uintptr_t)pp - PC;
	    pcstart = pcend = (uintptr_t)pp;
	    pclen = 0;
	}
    }
    DISPATCH {
	OP(00):			/* NOP */
		NEXT_OP;
	OP(01):			/* LD BC,nnnn */
		BC = PEEK16();
		pp += 2;
		NEXT_OP;
	OP(02):			/* LD (BC),A */
		PutBYTE(BC, hreg(AF));
		NEXT_OP;
	OP(03):			/* INC BC */
		++BC;
		NEXT_OP;
	OP(04):			/* INC B */
		BC += 0x100;
		temp = hreg(BC);
		AF = (AF & ~0xfe) | FLAGS_INC(temp);
		NEXT_OP;
	OP(05):			/* DEC B */
		BC -= 0x100;
		temp = hreg(BC);
		AF = (AF & ~0xfe) | FLAGS_DEC(temp);
		NEXT_OP;
	OP(06):			/* LD B,nn */
		Sethreg(BC, FETCH8());
		NEXT_OP;
	OP(07):			/* RLCA */
		AF = ((AF >> 7) & 0x0128) | ((AF << 1) & ~0x1ff) |
			(AF & 0xc4) | ((AF >> 15) & 1);
		NEXT_OP;
	OP(08):			/* EX AF,AF' */
		af[af_sel] = AF;
		af_sel = 1 - af_sel;
		AF = af[af_sel];
		NEXT_OP;
	OP(09):			/* ADD HL,BC */
		HL &= 0xffff;
		BC &= 0xffff;
		sum = HL + BC;
		cbits = (HL ^ BC ^ sum) >> 8;
		HL = sum;
		AF = (AF & ~0x3b) | ((sum >> 8) & 0x28) |
			(cbits & 0x10) | ((cbits >> 8) & 1);
		NEXT_OP;
	OP(0A):			/* LD A,(BC) */
		Sethreg(AF, GetBYTE(BC));
		NEXT_OP;
	OP(0B):			/* DEC BC */
		--BC;
		NEXT_OP;
	OP(0C):			/* INC C */
		temp = lreg(BC)+1;
		Setlreg(BC, temp);
		AF = (AF & ~0xfe) | FLAGS_INC(temp);
		NEXT_OP;
	OP(0D):			/* DEC C */
		temp = lreg(BC)-1;
		Setlreg(BC, temp);
		AF = (AF & ~0xfe) | FLAGS_DEC(temp);
		NEXT_OP;
	OP(0E):			/* LD C,nn */
		Setlreg(BC, FETCH8());
		NEXT_OP;
	OP(0F):			/* RRCA */
		temp = hreg(AF);
		sum = temp >> 1;
		AF = ((temp & 1) << 15) | (sum << 8) |
			(sum & 0x28) | (AF & 0xc4) | (temp & 1);
		NEXT_OP;
	OP(10):			/* DJNZ dd */
		pp += ((BC -= 0x100) & 0xff00) ? (signed char) PEEK8() + 1 : 1;
		NEXT_JUMP;
	OP(11):			/* LD DE,nnnn */
		DE = PEEK16();
		pp += 2;
		NEXT_OP;
	OP(12):			/* LD (DE),A */
		PutBYTE(DE, hreg(AF));
		NEXT_OP;
	OP(13):			/* INC DE */
		++DE;
		NEXT_OP;
	OP(14):			/* INC D */
		DE += 0x100;
		temp = hreg(DE);
		AF = (AF & ~0xfe) | FLAGS_INC(temp);
		NEXT_OP;
	OP(15):			/* DEC D */
		DE -= 0x100;
		temp = hreg(DE);
		AF = (AF & ~0xfe) | FLAGS_DEC(temp);
		NEXT_OP;
	OP(16):			/* LD D,nn */
		Sethreg(DE, FETCH8());
		NEXT_OP;
	OP(17):			/* RLA */
		AF = ((AF << 8) & 0x0100) | ((AF >> 7) & 0x28) | ((AF << 1) & ~0x01ff) |
			(AF & 0xc4) | ((AF >> 15) & 1);
		NEXT_OP;
	OP(18):			/* JR dd */
		pp += (1) ? (signed char) PEEK8() + 1 : 1;
		NEXT_JUMP;
	OP(19):			/* ADD HL,DE */
		HL &= 0xffff;
		DE &= 0xffff;
		sum = HL + DE;
		cbits = (HL ^ DE ^ sum) >> 8;
		HL = sum;
		AF = (AF & ~0x3b) | ((sum >> 8) & 0x28) |
			(cbits & 0x10) | ((cbits >> 8) & 1);
		NEXT_OP;
	OP(1A):			/* LD A,(DE) */
		Sethreg(AF, GetBYTE(DE));
		NEXT_OP;
	OP(1B):			/* DEC DE */
		--DE;
		NEXT_OP;
	OP(1C):			/* INC E */
		temp = lreg(DE)+1;
		Setlreg(DE, temp);
		AF = (AF & ~0xfe) | FLAGS_INC(temp);
		NEXT_OP;
	OP(1D):			/* DEC E */
		temp = lreg(DE)-1;
		Setlreg(DE, temp);
		AF = (AF & ~0xfe) | FLAGS_DEC(temp);
		NEXT_OP;
	OP(1E):			/* LD E,nn */
		Setlreg(DE, FETCH8());
		NEXT_OP;
	OP(1F):			/* RRA */
		temp = hreg(AF);
		sum = temp >> 1;
		AF = ((AF & 1) << 15) | (sum << 8) |
			(sum & 0x28) | (AF & 0xc4) | (temp & 1);
		NEXT_OP;
	OP(20):			/* JR NZ,dd */
		pp += (!TSTFLAG(Z)) ? (signed char) PEEK8() + 1 : 1;
		NEXT_JUMP;
	OP(21):			/* LD HL,nnnn */
		HL = PEEK16();
		pp += 2;
		NEXT_OP;
	OP(22):			/* LD (nnnn),HL */
		temp = PEEK16();
		PutWORD(temp, HL);
		pp += 2;
		NEXT_OP;
	OP(23):			/* INC HL */
		++HL;
		NEXT_OP;
	OP(24):			/* INC H */
		HL += 0x100;
		temp = hreg(HL);
		AF = (AF & ~0xfe) | FLAGS_INC(temp);
		NEXT_OP;
	OP(25):			/* DEC H */
		HL -= 0x100;
		temp = hreg(HL);
		AF = (AF & ~0xfe) | FLAGS_DEC(temp);
		NEXT_OP;
	OP(26):			/* LD H,nn */
		Sethreg(HL, FETCH8());
		NEXT_OP;
	OP(27):			/* DAA */
		acu = hreg(AF);
		temp = ldig(acu);
		cbits = TSTFLAG(C);
		if (TSTFLAG(N)) {	/* last operation was a subtract */
			int hd = cbits || acu > 0x99;
			if (TSTFLAG(H) || (temp > 9)) { /* adjust low digit */
				if (temp > 5)
					SETFLAG(H, 0);
				acu -= 6;
				acu &= 0xff;
			}
			if (hd)		/* adjust high digit */
				acu -= 0x160;
		}
		else {			/* last operation was an add */
			if (TSTFLAG(H) || (temp > 9)) { /* adjust low digit */
				SETFLAG(H, (temp > 9));
				acu += 6;
			}
			if (cbits || ((acu & 0x1f0) > 0x90)) /* adjust high digit */
				acu += 0x60;
		}
		cbits |= (acu >> 8) & 1;
		acu &= 0xff;
		AF = (acu << 8) | (acu & 0xa8) | ((acu == 0) << 6) |
			(AF & 0x12) | partab[acu] | cbits;
		NEXT_OP;
	OP(28):			/* JR Z,dd */
		pp += (TSTFLAG(Z)) ? (signed char) PEEK8() + 1 : 1;
		NEXT_JUMP;
	OP(29):			/* ADD HL,HL */
		HL &= 0xffff;
		sum = HL + HL;
		cbits = (HL ^ HL ^ sum) >> 8;
		HL = sum;
		AF = (AF & ~0x3b) | ((sum >> 8) & 0x28) |
			(cbits & 0x10) | ((cbits >> 8) & 1);
		NEXT_OP;
	OP(2A):			/* LD HL,(nnnn) */
		temp = PEEK16();
		HL = GetWORD(temp);
		pp += 2;
		NEXT_OP;
	OP(2B):			/* DEC HL */
		--HL;
		NEXT_OP;
	OP(2C):			/* INC L */
		temp = lreg(HL)+1;
		Setlreg(HL, temp);
		AF = (AF & ~0xfe) | FLAGS_INC(temp);
		NEXT_OP;
	OP(2D):			/* DEC L */
		temp = lreg(HL)-1;
		Setlreg(HL, temp);
		AF = (AF & ~0xfe) | FLAGS_DEC(temp);
		NEXT_OP;
	OP(2E):			/* LD L,nn */
		Setlreg(HL, FETCH8());
		NEXT_OP;
	OP(2F):			/* CPL */
		AF = (~AF & ~0xff) | (AF & 0xc5) | ((~AF >> 8) & 0x28) | 0x12;
		NEXT_OP;
	OP(30):			/* JR NC,dd */
		pp += (!TSTFLAG(C)) ? (signed char) PEEK8() + 1 : 1;
		NEXT_JUMP;
	OP(31):			/* LD SP,nnnn */
		SP = PEEK16();
		pp += 2;
		NEXT_OP;
	OP(32):			/* LD (nnnn),A */
		temp = PEEK16();
		PutBYTE(temp, hreg(AF));
		pp += 2;
		NEXT_OP;
	OP(33):			/* INC SP */
		++SP;
		NEXT_OP;
	OP(34):			/* INC (HL) */
		temp = GetBYTE(HL)+1;
		PutBYTE(HL, temp);
		AF = (AF & ~0xfe) | FLAGS_INC(temp);
		NEXT_OP;
	OP(35):			/* DEC (HL) */
		temp = GetBYTE(HL)-1;
		PutBYTE(HL, temp);
		AF = (AF & ~0xfe) | FLAGS_DEC(temp);
		NEXT_OP;
	OP(36):			/* LD (HL),nn */
		PutBYTE(HL, FETCH8());
		NEXT_OP;
	OP(37):			/* SCF */
		AF = (AF&~0x3b)|((AF>>8)&0x28)|1;
		NEXT_OP;
	OP(38):			/* JR C,dd */
		pp += (TSTFLAG(C)) ? (signed char) PEEK8() + 1 : 1;
		NEXT_JUMP;
	OP(39):			/* ADD HL,SP */
		HL &= 0xffff;
		SP &= 0xffff;
		sum = HL + SP;
		cbits = (HL ^ SP ^ sum) >> 8;
		HL = sum;
		AF = (AF & ~0x3b) | ((sum >> 8) & 0x28) |
			(cbits & 0x10) | ((cbits >> 8) & 1);
		NEXT_OP;
	OP(3A):			/* LD A,(nnnn) */
		temp = PEEK16();
		Sethreg(AF, GetBYTE(temp));
		pp += 2;
		NEXT_OP;
	OP(3B):			/* DEC SP */
		--SP;
		NEXT_OP;
	OP(3C):			/* INC A */
		AF += 0x100;
		temp = hreg(AF);
		AF = (AF & ~0xfe) | FLAGS_INC(temp);
		NEXT_OP;
	OP(3D):			/* DEC A */
		AF -= 0x100;
		temp = hreg(AF);
		AF = (AF & ~0xfe) | FLAGS_DEC(temp);
		NEXT_OP;
	OP(3E):			/* LD A,nn */
		Sethreg(AF, FETCH8());
		NEXT_OP;
	OP(3F):			/* CCF */
		AF = (AF&~0x3b)|((AF>>8)&0x28)|((AF&1)<<4)|(~AF&1);
		NEXT_OP;
	OP(40):			/* LD B,B */
		/* nop */
		NEXT_OP;
	OP(41):			/* LD B,C */
		BC = (BC & 255) | ((BC & 255) << 8);
		NEXT_OP;
	OP(42):			/* LD B,D */
		BC = (BC & 255) | (DE & ~255);
		NEXT_OP;
	OP(43):			/* LD B,E */
		BC = (BC & 255) | ((DE & 255) << 8);
		NEXT_OP;
	OP(44):			/* LD B,H */
		BC = (BC & 255) | (HL & ~255);
		NEXT_OP;
	OP(45):			/* LD B,L */
		BC = (BC & 255) | ((HL & 255) << 8);
		NEXT_OP;
	OP(46):			/* LD B,(HL) */
		Sethreg(BC, GetBYTE(HL));
		NEXT_OP;
	OP(47):			/* LD B,A */
		BC = (BC & 255) | (AF & ~255);
		NEXT_OP;
	OP(48):			/* LD C,B */
		BC = (BC & ~255) | ((BC >> 8) & 255);
		NEXT_OP;
	OP(49):			/* LD C,C */
		/* nop */
		NEXT_OP;
	OP(4A):			/* LD C,D */
		BC = (BC & ~255) | ((DE >> 8) & 255);
		NEXT_OP;
	OP(4B):			/* LD C,E */
		BC = (BC & ~255) | (DE & 255);
		NEXT_OP;
	OP(4C):			/* LD C,H */
		BC = (BC & ~255) | ((HL >> 8) & 255);
		NEXT_OP;
	OP(4D):			/* LD C,L */
		BC = (BC & ~255) | (HL & 255);
		NEXT_OP;
	OP(4E):			/* LD C,(HL) */
		Setlreg(BC, GetBYTE(HL));
		NEXT_OP;
	OP(4F):			/* LD C,A */
		BC = (BC & ~255) | ((AF >> 8) & 255);
		NEXT_OP;
	OP(50):			/* LD D,B */
		DE = (DE & 255) | (BC & ~255);
		NEXT_OP;
	OP(51):			/* LD D,C */
		DE = (DE & 255) | ((BC & 255) << 8);
		NEXT_OP;
	OP(52):			/* LD D,D */
		/* nop */
		NEXT_OP;
	OP(53):			/* LD D,E */
		DE = (DE & 255) | ((DE & 255) << 8);
		NEXT_OP;
	OP(54):			/* LD D,H */
		DE = (DE & 255) | (HL & ~255);
		NEXT_OP;
	OP(55):			/* LD D,L */
		DE = (DE & 255) | ((HL & 255) << 8);
		NEXT_OP;
	OP(56):			/* LD D,(HL) */
		Sethreg(DE, GetBYTE(HL));
		NEXT_OP;
	OP(57):			/* LD D,A */
		DE = (DE & 255) | (AF & ~255);
		NEXT_OP;
	OP(58):			/* LD E,B */
		DE = (DE & ~255) | ((BC >> 8) & 255);
		NEXT_OP;
	OP(59):			/* LD E,C */
		DE = (DE & ~255) | (BC & 255);
		NEXT_OP;
	OP(5A):			/* LD E,D */
		DE = (DE & ~255) | ((DE >> 8) & 255);
		NEXT_OP;
	OP(5B):			/* LD E,E */
		/* nop */
		NEXT_OP;
	OP(5C):			/* LD E,H */
		DE = (DE & ~255) | ((HL >> 8) & 255);
		NEXT_OP;
	OP(5D):			/* LD E,L */
		DE = (DE & ~255) | (HL & 255);
		NEXT_OP;
	OP(5E):			/* LD E,(HL) */
		Setlreg(DE, GetBYTE(HL));
		NEXT_OP;
	OP(5F):			/* LD E,A */
		DE = (DE & ~255) | ((AF >> 8) & 255);
		NEXT_OP;
	OP(60):			/* LD H,B */
		HL = (HL & 255) | (BC & ~255);
		NEXT_OP;
	OP(61):			/* LD H,C */
		HL = (HL & 255) | ((BC & 255) << 8);
		NEXT_OP;
	OP(62):			/* LD H,D */
		HL = (HL & 255) | (DE & ~255);
		NEXT_OP;
	OP(63):			/* LD H,E */
		HL = (HL & 255) | ((DE & 255) << 8);
		NEXT_OP;
	OP(64):			/* LD H,H */
		/* nop */
		NEXT_OP;
	OP(65):			/* LD H,L */
		HL = (HL & 255) | ((HL & 255) << 8);
		NEXT_OP;
	OP(66):			/* LD H,(HL) */
		Sethreg(HL, GetBYTE(HL));
		NEXT_OP;
	OP(67):			/* LD H,A */
		HL = (HL & 255) | (AF & ~255);
		NEXT_OP;
	OP(68):			/* LD L,B */
		HL = (HL & ~255) | ((BC >> 8) & 255);
		NEXT_OP;
	OP(69):			/* LD L,C */
		HL = (HL & ~255) | (BC & 255);
		NEXT_OP;
	OP(6A):			/* LD L,D */
		HL = (HL & ~255) | ((DE >> 8) & 255);
		NEXT_OP;
	OP(6B):			/* LD L,E */
		HL = (HL & ~255) | (DE & 255);
		NEXT_OP;
	OP(6C):			/* LD L,H */
		HL = (HL & ~255) | ((HL >> 8) & 255);
		NEXT_OP;
	OP(6D):			/* LD L,L */
		/* nop */
		NEXT_OP;
	OP(6E):			/* LD L,(HL) */
		Setlreg(HL, GetBYTE(HL));
		NEXT_OP;
	OP(6F):			/* LD L,A */
		HL = (HL & ~255) | ((AF >> 8) & 255);
		NEXT_OP;
	OP(70):			/* LD (HL),B */
		PutBYTE(HL, hreg(BC));
		NEXT_OP;
	OP(71):			/* LD (HL),C */
		PutBYTE(HL, lreg(BC));
		NEXT_OP;
	OP(72):			/* LD (HL),D */
		PutBYTE(HL, hreg(DE));
		NEXT_OP;
	OP(73):			/* LD (HL),E */
		PutBYTE(HL, lreg(DE));
		NEXT_OP;
	OP(74):			/* LD (HL),H */
		PutBYTE(HL, hreg(HL));
		NEXT_OP;
	OP(75):			/* LD (HL),L */
		PutBYTE(HL, lreg(HL));
		NEXT_OP;
	OP(76):			/* HALT */
		PC = Z80PC();
		SAVE_STATE();
		return PC&0xffff;
	OP(77):			/* LD (HL),A */
		PutBYTE(HL, hreg(AF));
		NEXT_OP;
	OP(78):			/* LD A,B */
		AF = (AF & 255) | (BC & ~255);
		NEXT_OP;
	OP(79):			/* LD A,C */
		AF = (AF & 255) | ((BC & 255) << 8);
		NEXT_OP;
	OP(7A):			/* LD A,D */
		AF = (AF & 255) | (DE & ~255);
		NEXT_OP;
	OP(7B):			/* LD A,E */
		AF = (AF & 255) | ((DE & 255) << 8);
		NEXT_OP;
	OP(7C):			/* LD A,H */
		AF = (AF & 255) | (HL & ~255);
		NEXT_OP;
	OP(7D):			/* LD A,L */
		AF = (AF & 255) | ((HL & 255) << 8);
		NEXT_OP;
	OP(7E):			/* LD A,(HL) */
		Sethreg(AF, GetBYTE(HL));
		NEXT_OP;
	OP(7F):			/* LD A,A */
		/* nop */
		NEXT_OP;
	OP(80):			/* ADD A,B */
		temp = hreg(BC);
		acu = hreg(AF);
		sum = acu + temp;
		cbits = acu ^ temp ^ sum;
		AF = AF_ADD(sum, cbits);
		NEXT_OP;
	OP(81):			/* ADD A,C */
		temp = lreg(BC);
		acu = hreg(AF);
		sum = acu + temp;
		cbits = acu ^ temp ^ sum;
		AF = AF_ADD(sum, cbits);
		NEXT_OP;
	OP(82):			/* ADD A,D */
		temp = hreg(DE);
		acu = hreg(AF);
		sum = acu + temp;
		cbits = acu ^ temp ^ sum;
		AF = AF_ADD(sum, cbits);
		NEXT_OP;
	OP(83):			/* ADD A,E */
		temp = lreg(DE);
		acu = hreg(AF);
		sum = acu + temp;
		cbits = acu ^ temp ^ sum;
		AF = AF_ADD(sum, cbits);
		NEXT_OP;
	OP(84):			/* ADD A,H */
		temp = hreg(HL);
		acu = hreg(AF);
		sum = acu + temp;
		cbits = acu ^ temp ^ sum;
		AF = AF_ADD(sum, cbits);
		NEXT_OP;
	OP(85):			/* ADD A,L */
		temp = lreg(HL);
		acu = hreg(AF);
		sum = acu + temp;
		cbits = acu ^ temp ^ sum;
		AF = AF_ADD(sum, cbits);
		NEXT_OP;
	OP(86):			/* ADD A,(HL) */
		temp = GetBYTE(HL);
		acu = hreg(AF);
		sum = acu + temp;
		cbits = acu ^ temp ^ sum;
		AF = AF_ADD(sum, cbits);
		NEXT_OP;
	OP(87):			/* ADD A,A */
		temp = hreg(AF);
		acu = hreg(AF);
		sum = acu + temp;
		cbits = acu ^ temp ^ sum;
		AF = AF_ADD(sum, cbits);
		NEXT_OP;
	OP(88):			/* ADC A,B */
		temp = hreg(BC);
		acu = hreg(AF);
		sum = acu + temp + TSTFLAG(C);
		cbits = acu ^ temp ^ sum;
		AF = AF_ADD(sum, cbits);
		NEXT_OP;
	OP(89):			/* ADC A,C */
		temp = lreg(BC);
		acu = hreg(AF);
		sum = acu + temp + TSTFLAG(C);
		cbits = acu ^ temp ^ sum;
		AF = AF_ADD(sum, cbits);
		NEXT_OP;
	OP(8A):			/* ADC A,D */
		temp = hreg(DE);
		acu = hreg(AF);
		sum = acu + temp + TSTFLAG(C);
		cbits = acu ^ temp ^ sum;
		AF = AF_ADD(sum, cbits);
		NEXT_OP;
	OP(8B):			/* ADC A,E */
		temp = lreg(DE);
		acu = hreg(AF);
		sum = acu + temp + TSTFLAG(C);
		cbits = acu ^ temp ^ sum;
		AF = AF_ADD(sum, cbits);
		NEXT_OP;
	OP(8C):			/* ADC A,H */
		temp = hreg(HL);
		acu = hreg(AF);
		sum = acu + temp + TSTFLAG(C);
		cbits = acu ^ temp ^ sum;
		AF = AF_ADD(sum, cbits);
		NEXT_OP;
	OP(8D):			/* ADC A,L */
		temp = lreg(HL);
		acu = hreg(AF);
		sum = acu + temp + TSTFLAG(C);
		cbits = acu ^ temp ^ sum;
		AF = AF_ADD(sum, cbits);
		NEXT_OP;
	OP(8E):			/* ADC A,(HL) */
		temp = GetBYTE(HL);
		acu = hreg(AF);
		sum = acu + temp + TSTFLAG(C);
		cbits = acu ^ temp ^ sum;
		AF = AF_ADD(sum, cbits);
		NEXT_OP;
	OP(8F):			/* ADC A,A */
		temp = hreg(AF);
		acu = hreg(AF);
		sum = acu + temp + TSTFLAG(C);
		cbits = acu ^ temp ^ sum;
		AF = AF_ADD(sum, cbits);
		NEXT_OP;
	OP(90):			/* SUB B */
		temp = hreg(BC);
		acu = hreg(AF);
		sum = acu - temp;
		cbits = acu ^ temp ^ sum;
		AF = AF_SUB(sum, cbits);
		NEXT_OP;
	OP(91):			/* SUB C */
		temp = lreg(BC);
		acu = hreg(AF);
		sum = acu - temp;
		cbits = acu ^ temp ^ sum;
		AF = AF_SUB(sum, cbits);
		NEXT_OP;
	OP(92):			/* SUB D */
		temp = hreg(DE);
		acu = hreg(AF);
		sum = acu - temp;
		cbits = acu ^ temp ^ sum;
		AF = AF_SUB(sum, cbits);
		NEXT_OP;
	OP(93):			/* SUB E */
		temp = lreg(DE);
		acu = hreg(AF);
		sum = acu - temp;
		cbits = acu ^ temp ^ sum;
		AF = AF_SUB(sum, cbits);
		NEXT_OP;
	OP(94):			/* SUB H */
		temp = hreg(HL);
		acu = hreg(AF);
		sum = acu - temp;
		cbits = acu ^ temp ^ sum;
		AF = AF_SUB(sum, cbits);
		NEXT_OP;
	OP(95):			/* SUB L */
		temp = lreg(HL);
		acu = hreg(AF);
		sum = acu - temp;
		cbits = acu ^ temp ^ sum;
		AF = AF_SUB(sum, cbits);
		NEXT_OP;
	OP(96):			/* SUB (HL) */
		temp = GetBYTE(HL);
		acu = hreg(AF);
		sum = acu - temp;
		cbits = acu ^ temp ^ sum;
		AF = AF_SUB(sum, cbits);
		NEXT_OP;
	OP(97):			/* SUB A */
		temp = hreg(AF);
		acu = hreg(AF);
		sum = acu - temp;
		cbits = acu ^ temp ^ sum;
		AF = AF_SUB(sum, cbits);
		NEXT_OP;
	OP(98):			/* SBC A,B */
		temp = hreg(BC);
		acu = hreg(AF);
		sum = acu - temp - TSTFLAG(C);
		cbits = acu ^ temp ^ sum;
		AF = AF_SUB(sum, cbits);
		NEXT_OP;
	OP(99):			/* SBC A,C */
		temp = lreg(BC);
		acu = hreg(AF);
		sum = acu - temp - TSTFLAG(C);
		cbits = acu ^ temp ^ sum;
		AF = AF_SUB(sum, cbits);
		NEXT_OP;
	OP(9A):			/* SBC A,D */
		temp = hreg(DE);
		acu = hreg(AF);
		sum = acu - temp - TSTFLAG(C);
		cbits = acu ^ temp ^ sum;
		AF = AF_SUB(sum, cbits);
		NEXT_OP;
	OP(9B):			/* SBC A,E */
		temp = lreg(DE);
		acu = hreg(AF);
		sum = acu - temp - TSTFLAG(C);
		cbits = acu ^ temp ^ sum;
		AF = AF_SUB(sum, cbits);
		NEXT_OP;
	OP(9C):			/* SBC A,H */
		temp = hreg(HL);
		acu = hreg(AF);
		sum = acu - temp - TSTFLAG(C);
		cbits = acu ^ temp ^ sum;
		AF = AF_SUB(sum, cbits);
		NEXT_OP;
	OP(9D):			/* SBC A,L */
		temp = lreg(HL);
		acu = hreg(AF);
		sum = acu - temp - TSTFLAG(C);
		cbits = acu ^ temp ^ sum;
		AF = AF_SUB(sum, cbits);
		NEXT_OP;
	OP(9E):			/* SBC A,(HL) */
		temp = GetBYTE(HL);
		acu = hreg(AF);
		sum = acu - temp - TSTFLAG(C);
		cbits = acu ^ temp ^ sum;
		AF = AF_SUB(sum, cbits);
		NEXT_OP;
	OP(9F):			/* SBC A,A */
		temp = hreg(AF);
		acu = hreg(AF);
		sum = acu - temp - TSTFLAG(C);
		cbits = acu ^ temp ^ sum;
		AF = AF_SUB(sum, cbits);
		NEXT_OP;
	OP(A0):			/* AND B */
		sum = ((AF & (BC)) >> 8) & 0xff;
		AF = AF_LOGIC(sum) | 0x10;
		NEXT_OP;
	OP(A1):			/* AND C */
		sum = ((AF >> 8) & BC) & 0xff;
		AF = AF_LOGIC(sum) | 0x10;
		NEXT_OP;
	OP(A2):			/* AND D */
		sum = ((AF & (DE)) >> 8) & 0xff;
		AF = AF_LOGIC(sum) | 0x10;
		NEXT_OP;
	OP(A3):			/* AND E */
		sum = ((AF >> 8) & DE) & 0xff;
		AF = AF_LOGIC(sum) | 0x10;
		NEXT_OP;
	OP(A4):			/* AND H */
		sum = ((AF & (HL)) >> 8) & 0xff;
		AF = AF_LOGIC(sum) | 0x10;
		NEXT_OP;
	OP(A5):			/* AND L */
		sum = ((AF >> 8) & HL) & 0xff;
		AF = AF_LOGIC(sum) | 0x10;
		NEXT_OP;
	OP(A6):			/* AND (HL) */
		sum = ((AF >> 8) & GetBYTE(HL)) & 0xff;
		AF = AF_LOGIC(sum) | 0x10;
		NEXT_OP;
	OP(A7):			/* AND A */
		sum = ((AF & (AF)) >> 8) & 0xff;
		AF = AF_LOGIC(sum) | 0x10;
		NEXT_OP;
	OP(A8):			/* XOR B */
		sum = ((AF ^ (BC)) >> 8) & 0xff;
		AF = AF_LOGIC(sum);
		NEXT_OP;
	OP(A9):			/* XOR C */
		sum = ((AF >> 8) ^ BC) & 0xff;
		AF = AF_LOGIC(sum);
		NEXT_OP;
	OP(AA):			/* XOR D */
		sum = ((AF ^ (DE)) >> 8) & 0xff;
		AF = AF_LOGIC(sum);
		NEXT_OP;
	OP(AB):			/* XOR E */
		sum = ((AF >> 8) ^ DE) & 0xff;
		AF = AF_LOGIC(sum);
		NEXT_OP;
	OP(AC):			/* XOR H */
		sum = ((AF ^ (HL)) >> 8) & 0xff;
		AF = AF_LOGIC(sum);
		NEXT_OP;
	OP(AD):			/* XOR L */
		sum = ((AF >> 8) ^ HL) & 0xff;
		AF = AF_LOGIC(sum);
		NEXT_OP;
	OP(AE):			/* XOR (HL) */
		sum = ((AF >> 8) ^ GetBYTE(HL)) & 0xff;
		AF = AF_LOGIC(sum);
		NEXT_OP;
	OP(AF):			/* XOR A */
		sum = ((AF ^ (AF)) >> 8) & 0xff;
		AF = AF_LOGIC(sum);
		NEXT_OP;
	OP(B0):			/* OR B */
		sum = ((AF | (BC)) >> 8) & 0xff;
		AF = AF_LOGIC(sum);
		NEXT_OP;
	OP(B1):			/* OR C */
		sum = ((AF >> 8) | BC) & 0xff;
		AF = AF_LOGIC(sum);
		NEXT_OP;
	OP(B2):			/* OR D */
		sum = ((AF | (DE)) >> 8) & 0xff;
		AF = AF_LOGIC(sum);
		NEXT_OP;
	OP(B3):			/* OR E */
		sum = ((AF >> 8) | DE) & 0xff;
		AF = AF_LOGIC(sum);
		NEXT_OP;
	OP(B4):			/* OR H */
		sum = ((AF | (HL)) >> 8) & 0xff;
		AF = AF_LOGIC(sum);
		NEXT_OP;
	OP(B5):			/* OR L */
		sum = ((AF >> 8) | HL) & 0xff;
		AF = AF_LOGIC(sum);
		NEXT_OP;
	OP(B6):			/* OR (HL) */
		sum = ((AF >> 8) | GetBYTE(HL)) & 0xff;
		AF = AF_LOGIC(sum);
		NEXT_OP;
	OP(B7):			/* OR A */
		sum = ((AF | (AF)) >> 8) & 0xff;
		AF = AF_LOGIC(sum);
		NEXT_OP;
	OP(B8):			/* CP B */
		temp = hreg(BC);
		acu = hreg(AF);
		sum = acu - temp;
		cbits = acu ^ temp ^ sum;
		AF = (AF & ~0xff) | FLAGS_CP(sum, cbits, temp);
		NEXT_OP;
	OP(B9):			/* CP C */
		temp = lreg(BC);
		acu = hreg(AF);
		sum = acu - temp;
		cbits = acu ^ temp ^ sum;
		AF = (AF & ~0xff) | FLAGS_CP(sum, cbits, temp);
		NEXT_OP;
	OP(BA):			/* CP D */
		temp = hreg(DE);
		acu = hreg(AF);
		sum = acu - temp;
		cbits = acu ^ temp ^ sum;
		AF = (AF & ~0xff) | FLAGS_CP(sum, cbits, temp);
		NEXT_OP;
	OP(BB):			/* CP E */
		temp = lreg(DE);
		acu = hreg(AF);
		sum = acu - temp;
		cbits = acu ^ temp ^ sum;
		AF = (AF & ~0xff) | FLAGS_CP(sum, cbits, temp);
		NEXT_OP;
	OP(BC):			/* CP H */
		temp = hreg(HL);
		acu = hreg(AF);
		sum = acu - temp;
		cbits = acu ^ temp ^ sum;
		AF = (AF & ~0xff) | FLAGS_CP(sum, cbits, temp);
		NEXT_OP;
	OP(BD):			/* CP L */
		temp = lreg(HL);
		acu = hreg(AF);
		sum = acu - temp;
		cbits = acu ^ temp ^ sum;
		AF = (AF & ~0xff) | FLAGS_CP(sum, cbits, temp);
		NEXT_OP;
	OP(BE):			/* CP (HL) */
		temp = GetBYTE(HL);
		acu = hreg(AF);
		sum = acu - temp;
		cbits = acu ^ temp ^ sum;
		AF = (AF & ~0xff) | FLAGS_CP(sum, cbits, temp);
		NEXT_OP;
	OP(BF):			/* CP A */
		temp = hreg(AF);
		acu = hreg(AF);
		sum = acu - temp;
		cbits = acu ^ temp ^ sum;
		AF = (AF & ~0xff) | FLAGS_CP(sum, cbits, temp);
		NEXT_OP;
	OP(C0):			/* RET NZ */
		if (!TSTFLAG(Z)) { POP(temp); pp = HOSTPC(temp); }
		NEXT_JUMP;
	OP(C1):			/* POP BC */
		POP(BC);
		NEXT_OP;
	OP(C2):			/* JP NZ,nnnn */
		JPC(!TSTFLAG(Z));
		NEXT_JUMP;
	OP(C3):			/* JP nnnn */
		JPC(1);
		NEXT_JUMP;
	OP(C4):			/* CALL NZ,nnnn */
		CALLC(!TSTFLAG(Z));
		NEXT_JUMP;
	OP(C5):			/* PUSH BC */
		PUSH(BC);
		NEXT_OP;
	OP(C6):			/* ADD A,nn */
		temp = FETCH8();
		acu = hreg(AF);
		sum = acu + temp;
		cbits = acu ^ temp ^ sum;
		AF = AF_ADD(sum, cbits);
		NEXT_OP;
	OP(C7):			/* RST 0 */
		PUSH(Z80PC()); pp = HOSTPC(0);
		NEXT_JUMP;
	OP(C8):			/* RET Z */
		if (TSTFLAG(Z)) { POP(temp); pp = HOSTPC(temp); }
		NEXT_JUMP;
	OP(C9):			/* RET */
		POP(temp); pp = HOSTPC(temp);
		NEXT_JUMP;
	OP(CA):			/* JP Z,nnnn */
		JPC(TSTFLAG(Z));
		NEXT_JUMP;
	OP(CB):			/* CB prefix */
		adr = HL;
		switch ((op = PEEK8()) & 7) {
		    /*
		     * Use default to supress compiler warning: "warning:
		     * 'acu' may be used uninitialized in this function"
		     */
		default:
		case 0: pp++; acu = hreg(BC); break;
		case 1: pp++; acu = lreg(BC); break;
		case 2: pp++; acu = hreg(DE); break;
		case 3: pp++; acu = lreg(DE); break;
		case 4: pp++; acu = hreg(HL); break;
		case 5: pp++; acu = lreg(HL); break;
		case 6: pp++; acu = GetBYTE(adr);  break;
		case 7: pp++; acu = hreg(AF); break;
		}
		switch (op & 0xc0) {
		    /*
		     * Use default to supress compiler warning: "warning:
		     * 'temp' may be used uninitialized in this function"
		     */
		default:
		case 0x00:		/* shift/rotate */
			switch (op & 0x38) {
			/*
			 * Use default to supress compiler warning: "warning:
			 * 'temp' may be used uninitialized in this function"
			 */
			default:
			case 0x00:	/* RLC */
				temp = (acu << 1) | (acu >> 7);
				cbits = temp & 1;
				goto cbshflg1;
			case 0x08:	/* RRC */
				temp = (acu >> 1) | (acu << 7);
				cbits = temp & 0x80;
				goto cbshflg1;
			case 0x10:	/* RL */
				temp = (acu << 1) | TSTFLAG(C);
				cbits = acu & 0x80;
				goto cbshflg1;
			case 0x18:	/* RR */
				temp = (acu >> 1) | (TSTFLAG(C) << 7);
				cbits = acu & 1;
				goto cbshflg1;
			case 0x20:	/* SLA */
				temp = acu << 1;
				cbits = acu & 0x80;
				goto cbshflg1;
			case 0x28:	/* SRA */
				temp = (acu >> 1) | (acu & 0x80);
				cbits = acu & 1;
				goto cbshflg1;
			case 0x30:	/* SLIA */
				temp = (acu << 1) | 1;
				cbits = acu & 0x80;
				goto cbshflg1;
			case 0x38:	/* SRL */
				temp = acu >> 1;
				cbits = acu & 1;
			cbshflg1:
				AF = (AF & ~0xff) | FLAGS_SZP(temp) | !!cbits;
			}
			break;
		case 0x40:		/* BIT */
			if (acu & (1 << ((op >> 3) & 7)))
				AF = (AF & ~0xfe) | 0x10 |
				(((op & 0x38) == 0x38) << 7);
			else
				AF = (AF & ~0xfe) | 0x54;
			if ((op&7) != 6)
				AF |= (acu & 0x28);
			temp = acu;
			break;
		case 0x80:		/* RES */
			temp = acu & ~(1 << ((op >> 3) & 7));
			break;
		case 0xc0:		/* SET */
			temp = acu | (1 << ((op >> 3) & 7));
			break;
		}
		switch (op & 7) {
		case 0: Sethreg(BC, temp); break;
		case 1: Setlreg(BC, temp); break;
		case 2: Sethreg(DE, temp); break;
		case 3: Setlreg(DE, temp); break;
		case 4: Sethreg(HL, temp); break;
		case 5: Setlreg(HL, temp); break;
		case 6: PutBYTE(adr, temp);  break;
		case 7: Sethreg(AF, temp); break;
		}
		NEXT_OP;
	OP(CC):			/* CALL Z,nnnn */
		CALLC(TSTFLAG(Z));
		NEXT_JUMP;
	OP(CD):			/* CALL nnnn */
		CALLC(1);
		NEXT_JUMP;
	OP(CE):			/* ADC A,nn */
		temp = FETCH8();
		acu = hreg(AF);
		sum = acu + temp + TSTFLAG(C);
		cbits = acu ^ temp ^ sum;
		AF = AF_ADD(sum, cbits);
		NEXT_OP;
	OP(CF):			/* RST 8 */
		PUSH(Z80PC()); pp = HOSTPC(8);
		NEXT_JUMP;
	OP(D0):			/* RET NC */
		if (!TSTFLAG(C)) { POP(temp); pp = HOSTPC(temp); }
		NEXT_JUMP;
	OP(D1):			/* POP DE */
		POP(DE);
		NEXT_OP;
	OP(D2):			/* JP NC,nnnn */
		JPC(!TSTFLAG(C));
		NEXT_JUMP;
	OP(D3):			/* OUT (nn),A */
		Output(FETCH8(), hreg(AF));
		NEXT_OP;
	OP(D4):			/* CALL NC,nnnn */
		CALLC(!TSTFLAG(C));
		NEXT_JUMP;
	OP(D5):			/* PUSH DE */
		PUSH(DE);
		NEXT_OP;
	OP(D6):			/* SUB nn */
		temp = FETCH8();
		acu = hreg(AF);
		sum = acu - temp;
		cbits = acu ^ temp ^ sum;
		AF = AF_SUB(sum, cbits);
		NEXT_OP;
	OP(D7):			/* RST 10H */
		PUSH(Z80PC()); pp = HOSTPC(0x10);
		NEXT_JUMP;
	OP(D8):			/* RET C */
		if (TSTFLAG(C)) { POP(temp); pp = HOSTPC(temp); }
		NEXT_JUMP;
	OP(D9):			/* EXX */
		regs[regs_sel].bc = BC;
		regs[regs_sel].de = DE;
		regs[regs_sel].hl = HL;
		regs_sel = 1 - regs_sel;
		BC = regs[regs_sel].bc;
		DE = regs[regs_sel].de;
		HL = regs[regs_sel].hl;
		NEXT_OP;
	OP(DA):			/* JP C,nnnn */
		JPC(TSTFLAG(C));
		NEXT_JUMP;
	OP(DB):			/* IN A,(nn) */
		Sethreg(AF, Input(FETCH8()));
		NEXT_OP;
	OP(DC):			/* CALL C,nnnn */
		CALLC(TSTFLAG(C));
		NEXT_JUMP;
	OP(DD):			/* DD prefix */
		switch (op = FETCH8()) {
		case 0x09:			/* ADD IX,BC */
			IX &= 0xffff;
			BC &= 0xffff;
			sum = IX + BC;
			cbits = (IX ^ BC ^ sum) >> 8;
			IX = sum;
			AF = (AF & ~0x3b) | ((sum >> 8) & 0x28) |
				(cbits & 0x10) | ((cbits >> 8) & 1);
			break;
		case 0x19:			/* ADD IX,DE */
			IX &= 0xffff;
			DE &= 0xffff;
			sum = IX + DE;
			cbits = (IX ^ DE ^ sum) >> 8;
			IX = sum;
			AF = (AF & ~0x3b) | ((sum >> 8) & 0x28) |
				(cbits & 0x10) | ((cbits >> 8) & 1);
			break;
		case 0x21:			/* LD IX,nnnn */
			IX = PEEK16();
			pp += 2;
			break;
		case 0x22:			/* LD (nnnn),IX */
			temp = PEEK16();
			PutWORD(temp, IX);
			pp += 2;
			break;
		case 0x23:			/* INC IX */
			++IX;
			break;
		case 0x24:			/* INC IXH */
			IX += 0x100;
			temp = hreg(IX);
			AF = (AF & ~0xfe) | FLAGS_INC(temp);
			break;
		case 0x25:			/* DEC IXH */
			IX -= 0x100;
			temp = hreg(IX);
			AF = (AF & ~0xfe) | FLAGS_DEC(temp);
			break;
		case 0x26:			/* LD IXH,nn */
			Sethreg(IX, FETCH8());
			break;
		case 0x29:			/* ADD IX,IX */
			IX &= 0xffff;
			sum = IX + IX;
			cbits = (IX ^ IX ^ sum) >> 8;
			IX = sum;
			AF = (AF & ~0x3b) | ((sum >> 8) & 0x28) |
				(cbits & 0x10) | ((cbits >> 8) & 1);
			break;
		case 0x2A:			/* LD IX,(nnnn) */
			temp = PEEK16();
			IX = GetWORD(temp);
			pp += 2;
			break;
		case 0x2B:			/* DEC IX */
			--IX;
			break;
		case 0x2C:			/* INC IXL */
			temp = lreg(IX)+1;
			Setlreg(IX, temp);
			AF = (AF & ~0xfe) | FLAGS_INC(temp);
			break;
		case 0x2D:			/* DEC IXL */
			temp = lreg(IX)-1;
			Setlreg(IX, temp);
			AF = (AF & ~0xfe) | FLAGS_DEC(temp);
			break;
		case 0x2E:			/* LD IXL,nn */
			Setlreg(IX, FETCH8());
			break;
		case 0x34:			/* INC (IX+dd) */
			adr = IX + (signed char) FETCH8();
			temp = GetBYTE(adr)+1;
			PutBYTE(adr, temp);
			AF = (AF & ~0xfe) | FLAGS_INC(temp);
			break;
		case 0x35:			/* DEC (IX+dd) */
			adr = IX + (signed char) FETCH8();
			temp = GetBYTE(adr)-1;
			PutBYTE(adr, temp);
			AF = (AF & ~0xfe) | FLAGS_DEC(temp);
			break;
		case 0x36:			/* LD (IX+dd),nn */
			adr = IX + (signed char) FETCH8();
			PutBYTE(adr, FETCH8());
			break;
		case 0x39:			/* ADD IX,SP */
			IX &= 0xffff;
			SP &= 0xffff;
			sum = IX + SP;
			cbits = (IX ^ SP ^ sum) >> 8;
			IX = sum;
			AF = (AF & ~0x3b) | ((sum >> 8) & 0x28) |
				(cbits & 0x10) | ((cbits >> 8) & 1);
			break;
		case 0x44:			/* LD B,IXH */
			Sethreg(BC, hreg(IX));
			break;
		case 0x45:			/* LD B,IXL */
			Sethreg(BC, lreg(IX));
			break;
		case 0x46:			/* LD B,(IX+dd) */
			adr = IX + (signed char) FETCH8();
			Sethreg(BC, GetBYTE(adr));
			break;
		case 0x4C:			/* LD C,IXH */
			Setlreg(BC, hreg(IX));
			break;
		case 0x4D:			/* LD C,IXL */
			Setlreg(BC, lreg(IX));
			break;
		case 0x4E:			/* LD C,(IX+dd) */
			adr = IX + (signed char) FETCH8();
			Setlreg(BC, GetBYTE(adr));
			break;
		case 0x54:			/* LD D,IXH */
			Sethreg(DE, hreg(IX));
			break;
		case 0x55:			/* LD D,IXL */
			Sethreg(DE, lreg(IX));
			break;
		case 0x56:			/* LD D,(IX+dd) */
			adr = IX + (signed char) FETCH8();
			Sethreg(DE, GetBYTE(adr));
			break;
		case 0x5C:			/* LD E,H */
			Setlreg(DE, hreg(IX));
			break;
		case 0x5D:			/* LD E,L */
			Setlreg(DE, lreg(IX));
			break;
		case 0x5E:			/* LD E,(IX+dd) */
			adr = IX + (signed char) FETCH8();
			Setlreg(DE, GetBYTE(adr));
			break;
		case 0x60:			/* LD IXH,B */
			Sethreg(IX, hreg(BC));
			break;
		case 0x61:			/* LD IXH,C */
			Sethreg(IX, lreg(BC));
			break;
		case 0x62:			/* LD IXH,D */
			Sethreg(IX, hreg(DE));
			break;
		case 0x63:			/* LD IXH,E */
			Sethreg(IX, lreg(DE));
			break;
		case 0x64:			/* LD IXH,IXH */
			/* nop */
			break;
		case 0x65:			/* LD IXH,IXL */
			Sethreg(IX, lreg(IX));
			break;
		case 0x66:			/* LD H,(IX+dd) */
			adr = IX + (signed char) FETCH8();
			Sethreg(HL, GetBYTE(adr));
			break;
		case 0x67:			/* LD IXH,A */
			Sethreg(IX, hreg(AF));
			break;
		case 0x68:			/* LD IXL,B */
			Setlreg(IX, hreg(BC));
			break;
		case 0x69:			/* LD IXL,C */
			Setlreg(IX, lreg(BC));
			break;
		case 0x6A:			/* LD IXL,D */
			Setlreg(IX, hreg(DE));
			break;
		case 0x6B:			/* LD IXL,E */
			Setlreg(IX, lreg(DE));
			break;
		case 0x6C:			/* LD IXL,IXH */
			Setlreg(IX, hreg(IX));
			break;
		case 0x6D:			/* LD IXL,IXL */
			/* nop */
			break;
		case 0x6E:			/* LD L,(IX+dd) */
			adr = IX + (signed char) FETCH8();
			Setlreg(HL, GetBYTE(adr));
			break;
		case 0x6F:			/* LD IXL,A */
			Setlreg(IX, hreg(AF));
			break;
		case 0x70:			/* LD (IX+dd),B */
			adr = IX + (signed char) FETCH8();
			PutBYTE(adr, hreg(BC));
			break;
		case 0x71:			/* LD (IX+dd),C */
			adr = IX + (signed char) FETCH8();
			PutBYTE(adr, lreg(BC));
			break;
		case 0x72:			/* LD (IX+dd),D */
			adr = IX + (signed char) FETCH8();
			PutBYTE(adr, hreg(DE));
			break;
		case 0x73:			/* LD (IX+dd),E */
			adr = IX + (signed char) FETCH8();
			PutBYTE(adr, lreg(DE));
			break;
		case 0x74:			/* LD (IX+dd),H */
			adr = IX + (signed char) FETCH8();
			PutBYTE(adr, hreg(HL));
			break;
		case 0x75:			/* LD (IX+dd),L */
			adr = IX + (signed char) FETCH8();
			PutBYTE(adr, lreg(HL));
			break;
		case 0x77:			/* LD (IX+dd),A */
			adr = IX + (signed char) FETCH8();
			PutBYTE(adr, hreg(AF));
			break;
		case 0x7C:			/* LD A,IXH */
			Sethreg(AF, hreg(IX));
			break;
		case 0x7D:			/* LD A,IXL */
			Sethreg(AF, lreg(IX));
			break;
		case 0x7E:			/* LD A,(IX+dd) */
			adr = IX + (signed char) FETCH8();
			Sethreg(AF, GetBYTE(adr));
			break;
		case 0x84:			/* ADD A,IXH */
			temp = hreg(IX);
			acu = hreg(AF);
			sum = acu + temp;
			cbits = acu ^ temp ^ sum;
			AF = AF_ADD(sum, cbits);
			break;
		case 0x85:			/* ADD A,IXL */
			temp = lreg(IX);
			acu = hreg(AF);
			sum = acu + temp;
			cbits = acu ^ temp ^ sum;
			AF = AF_ADD(sum, cbits);
			break;
		case 0x86:			/* ADD A,(IX+dd) */
			adr = IX + (signed char) FETCH8();
			temp = GetBYTE(adr);
			acu = hreg(AF);
			sum = acu + temp;
			cbits = acu ^ temp ^ sum;
			AF = AF_ADD(sum, cbits);
			break;
		case 0x8C:			/* ADC A,IXH */
			temp = hreg(IX);
			acu = hreg(AF);
			sum = acu + temp + TSTFLAG(C);
			cbits = acu ^ temp ^ sum;
			AF = AF_ADD(sum, cbits);
			break;
		case 0x8D:			/* ADC A,IXL */
			temp = lreg(IX);
			acu = hreg(AF);
			sum = acu + temp + TSTFLAG(C);
			cbits = acu ^ temp ^ sum;
			AF = AF_ADD(sum, cbits);
			break;
		case 0x8E:			/* ADC A,(IX+dd) */
			adr = IX + (signed char) FETCH8();
			temp = GetBYTE(adr);
			acu = hreg(AF);
			sum = acu + temp + TSTFLAG(C);
			cbits = acu ^ temp ^ sum;
			AF = AF_ADD(sum, cbits);
			break;
		case 0x94:			/* SUB IXH */
			temp = hreg(IX);
			acu = hreg(AF);
			sum = acu - temp;
			cbits = acu ^ temp ^ sum;
			AF = AF_SUB(sum, cbits);
			break;
		case 0x95:			/* SUB IXL */
			temp = lreg(IX);
			acu = hreg(AF);
			sum = acu - temp;
			cbits = acu ^ temp ^ sum;
			AF = AF_SUB(sum, cbits);
			break;
		case 0x96:			/* SUB (IX+dd) */
			adr = IX + (signed char) FETCH8();
			temp = GetBYTE(adr);
			acu = hreg(AF);
			sum = acu - temp;
			cbits = acu ^ temp ^ sum;
			AF = AF_SUB(sum, cbits);
			break;
		case 0x9C:			/* SBC A,IXH */
			temp = hreg(IX);
			acu = hreg(AF);
			sum = acu - temp - TSTFLAG(C);
			cbits = acu ^ temp ^ sum;
			AF = AF_SUB(sum, cbits);
			break;
		case 0x9D:			/* SBC A,IXL */
			temp = lreg(IX);
			acu = hreg(AF);
			sum = acu - temp - TSTFLAG(C);
			cbits = acu ^ temp ^ sum;
			AF = AF_SUB(sum, cbits);
			break;
		case 0x9E:			/* SBC A,(IX+dd) */
			adr = IX + (signed char) FETCH8();
			temp = GetBYTE(adr);
			acu = hreg(AF);
			sum = acu - temp - TSTFLAG(C);
			cbits = acu ^ temp ^ sum;
			AF = AF_SUB(sum, cbits);
			break;
		case 0xA4:			/* AND IXH */
			sum = ((AF & (IX)) >> 8) & 0xff;
			AF = AF_LOGIC(sum) | 0x10;
			break;
		case 0xA5:			/* AND IXL */
			sum = ((AF >> 8) & IX) & 0xff;
			AF = AF_LOGIC(sum) | 0x10;
			break;
		case 0xA6:			/* AND (IX+dd) */
			adr = IX + (signed char) FETCH8();
			sum = ((AF >> 8) & GetBYTE(adr)) & 0xff;
			AF = AF_LOGIC(sum) | 0x10;
			break;
		case 0xAC:			/* XOR IXH */
			sum = ((AF ^ (IX)) >> 8) & 0xff;
			AF = AF_LOGIC(sum);
			break;
		case 0xAD:			/* XOR IXL */
			sum = ((AF >> 8) ^ IX) & 0xff;
			AF = AF_LOGIC(sum);
			break;
		case 0xAE:			/* XOR (IX+dd) */
			adr = IX + (signed char) FETCH8();
			sum = ((AF >> 8) ^ GetBYTE(adr)) & 0xff;
			AF = AF_LOGIC(sum);
			break;
		case 0xB4:			/* OR IXH */
			sum = ((AF | (IX)) >> 8) & 0xff;
			AF = AF_LOGIC(sum);
			break;
		case 0xB5:			/* OR IXL */
			sum = ((AF >> 8) | IX) & 0xff;
			AF = AF_LOGIC(sum);
			break;
		case 0xB6:			/* OR (IX+dd) */
			adr = IX + (signed char) FETCH8();
			sum = ((AF >> 8) | GetBYTE(adr)) & 0xff;
			AF = AF_LOGIC(sum);
			break;
		case 0xBC:			/* CP IXH */
			temp = hreg(IX);
			acu = hreg(AF);
			sum = acu - temp;
			cbits = acu ^ temp ^ sum;
			AF = (AF & ~0xff) | FLAGS_CP(sum, cbits, temp);
			break;
		case 0xBD:			/* CP IXL */
			temp = lreg(IX);
			acu = hreg(AF);
			sum = acu - temp;
			cbits = acu ^ temp ^ sum;
			AF = (AF & ~0xff) | FLAGS_CP(sum, cbits, temp);
			break;
		case 0xBE:			/* CP (IX+dd) */
			adr = IX + (signed char) FETCH8();
			temp = GetBYTE(adr);
			acu = hreg(AF);
			sum = acu - temp;
			cbits = acu ^ temp ^ sum;
			AF = (AF & ~0xff) | FLAGS_CP(sum, cbits, temp);
			break;
		case 0xCB:			/* CB prefix */
			adr = IX + (signed char) FETCH8();
			switch ((op = PEEK8()) & 7) {
			    /*
			     * default: supresses compiler warning: "warning:
			     * 'acu' may be used uninitialized in this function"
			     */
			default:
			case 0: pp++; acu = hreg(BC); break;
			case 1: pp++; acu = lreg(BC); break;
			case 2: pp++; acu = hreg(DE); break;
			case 3: pp++; acu = lreg(DE); break;
			case 4: pp++; acu = hreg(HL); break;
			case 5: pp++; acu = lreg(HL); break;
			case 6: pp++; acu = GetBYTE(adr);  break;
			case 7: pp++; acu = hreg(AF); break;
			}
			switch (op & 0xc0) {
			/*
			 * Use default to supress compiler warning: "warning:
			 * 'temp' may be used uninitialized in this function"
			 */
			default:
			case 0x00:		/* shift/rotate */
				switch (op & 0x38) {
				/*
				 * Use default: to supress compiler warning
				 * about 'temp' being used uninitialized
				 */
				default:
				case 0x00:	/* RLC */
					temp = (acu << 1) | (acu >> 7);
					cbits = temp & 1;
					goto cbshflg2;
				case 0x08:	/* RRC */
					temp = (acu >> 1) | (acu << 7);
					cbits = temp & 0x80;
					goto cbshflg2;
				case 0x10:	/* RL */
					temp = (acu << 1) | TSTFLAG(C);
					cbits = acu & 0x80;
					goto cbshflg2;
				case 0x18:	/* RR */
					temp = (acu >> 1) | (TSTFLAG(C) << 7);
					cbits = acu & 1;
					goto cbshflg2;
				case 0x20:	/* SLA */
					temp = acu << 1;
					cbits = acu & 0x80;
					goto cbshflg2;
				case 0x28:	/* SRA */
					temp = (acu >> 1) | (acu & 0x80);
					cbits = acu & 1;
					goto cbshflg2;
				case 0x30:	/* SLIA */
					temp = (acu << 1) | 1;
					cbits = acu & 0x80;
					goto cbshflg2;
				case 0x38:	/* SRL */
					temp = acu >> 1;
					cbits = acu & 1;
				cbshflg2:
					AF = (AF & ~0xff) | FLAGS_SZP(temp) | !!cbits;
				}
				break;
			case 0x40:		/* BIT */
				if (acu & (1 << ((op >> 3) & 7)))
					AF = (AF & ~0xfe) | 0x10 |
					(((op & 0x38) == 0x38) << 7);
				else
					AF = (AF & ~0xfe) | 0x54;
				if ((op&7) != 6)
					AF |= (acu & 0x28);
				temp = acu;
				break;
			case 0x80:		/* RES */
				temp = acu & ~(1 << ((op >> 3) & 7));
				break;
			case 0xc0:		/* SET */
				temp = acu | (1 << ((op >> 3) & 7));
				break;
			}
			switch (op & 7) {
			case 0: Sethreg(BC, temp); break;
			case 1: Setlreg(BC, temp); break;
			case 2: Sethreg(DE, temp); break;
			case 3: Setlreg(DE, temp); break;
			case 4: Sethreg(HL, temp); break;
			case 5: Setlreg(HL, temp); break;
			case 6: PutBYTE(adr, temp);  break;
			case 7: Sethreg(AF, temp); break;
			}
			break;
		case 0xE1:			/* POP IX */
			POP(IX);
			break;
		case 0xE3:			/* EX (SP),IX */
			temp = IX; POP(IX); PUSH(temp);
			break;
		case 0xE5:			/* PUSH IX */
			PUSH(IX);
			break;
		case 0xE9:			/* JP (IX) */
			pp = HOSTPC(IX);
			NEXT_JUMP;
		case 0xF9:			/* LD SP,IX */
			SP = IX;
			break;
		default: pp--;		/* ignore DD */
		}
		NEXT_OP;
	OP(DE):			/* SBC A,nn */
		temp = FETCH8();
		acu = hreg(AF);
		sum = acu - temp - TSTFLAG(C);
		cbits = acu ^ temp ^ sum;
		AF = AF_SUB(sum, cbits);
		NEXT_OP;
	OP(DF):			/* RST 18H */
		PUSH(Z80PC()); pp = HOSTPC(0x18);
		NEXT_JUMP;
	OP(E0):			/* RET PO */
		if (!TSTFLAG(P)) { POP(temp); pp = HOSTPC(temp); }
		NEXT_JUMP;
	OP(E1):			/* POP HL */
		POP(HL);
		NEXT_OP;
	OP(E2):			/* JP PO,nnnn */
		JPC(!TSTFLAG(P));
		NEXT_JUMP;
	OP(E3):			/* EX (SP),HL */
		temp = HL; POP(HL); PUSH(temp);
		NEXT_OP;
	OP(E4):			/* CALL PO,nnnn */
		CALLC(!TSTFLAG(P));
		NEXT_JUMP;
	OP(E5):			/* PUSH HL */
		PUSH(HL);
		NEXT_OP;
	OP(E6):			/* AND nn */
		sum = ((AF >> 8) & FETCH8()) & 0xff;
		AF = AF_LOGIC(sum) | 0x10;
		NEXT_OP;
	OP(E7):			/* RST 20H */
		PUSH(Z80PC()); pp = HOSTPC(0x20);
		NEXT_JUMP;
	OP(E8):			/* RET PE */
		if (TSTFLAG(P)) { POP(temp); pp = HOSTPC(temp); }
		NEXT_JUMP;
	OP(E9):			/* JP (HL) */
		pp = HOSTPC(HL);
		NEXT_JUMP;
	OP(EA):			/* JP PE,nnnn */
		JPC(TSTFLAG(P));
		NEXT_JUMP;
	OP(EB):			/* EX DE,HL */
		temp = HL; HL = DE; DE = temp;
		NEXT_OP;
	OP(EC):			/* CALL PE,nnnn */
		CALLC(TSTFLAG(P));
		NEXT_JUMP;
	OP(ED):			/* ED prefix */
		switch (op = FETCH8()) {
		case 0x40:			/* IN B,(C) */
			temp = Input(lreg(BC));
			Sethreg(BC, temp);
			AF = (AF & ~0xfe) | FLAGS_SZP(temp);
			/*
			 * this for test
			 *
			AF = (AF & ~0xfe) | rotateShiftTable[temp & 0xff]; 
			*/
			break;
		case 0x41:			/* OUT (C),B */
			Output(lreg(BC), hreg(BC));
			break;
		case 0x42:			/* SBC HL,BC */
			HL &= 0xffff;
			BC &= 0xffff;
			sum = HL - BC - TSTFLAG(C);
			cbits = (HL ^ BC ^ sum) >> 8;
			HL = sum;
			AF = (AF & ~0xff) | ((sum >> 8) & 0xa8) |
				(((sum & 0xffff) == 0) << 6) |
				(((cbits >> 6) ^ (cbits >> 5)) & 4) |
				(cbits & 0x10) | 2 | ((cbits >> 8) & 1);
			break;
		case 0x43:			/* LD (nnnn),BC */
			temp = PEEK16();
			PutWORD(temp, BC);
			pp += 2;
			break;
		case 0x44:			/* NEG */
			temp = hreg(AF);
			AF = (-(AF & 0xff00) & 0xff00);
			AF |= ((AF >> 8) & 0xa8) | (((AF & 0xff00) == 0) << 6) |
				(((temp & 0x0f) != 0) << 4) | ((temp == 0x80) << 2) |
				2 | (temp != 0);
			break;
		case 0x45:			/* RETN */
			IFF |= IFF >> 1;
			POP(temp); pp = HOSTPC(temp);
			NEXT_JUMP;
		case 0x46:			/* IM 0 */
			/* interrupt mode 0 */
			break;
		case 0x47:			/* LD I,A */
			ir = (ir & 255) | (AF & ~255);
			break;
		case 0x48:			/* IN C,(C) */
			temp = Input(lreg(BC));
			Setlreg(BC, temp);
			AF = (AF & ~0xfe) | FLAGS_SZP(temp);
			break;
		case 0x49:			/* OUT (C),C */
			Output(lreg(BC), lreg(BC));
			break;
		case 0x4A:			/* ADC HL,BC */
			HL &= 0xffff;
			BC &= 0xffff;
			sum = HL + BC + TSTFLAG(C);
			cbits = (HL ^ BC ^ sum) >> 8;
			HL = sum;
			AF = (AF & ~0xff) | ((sum >> 8) & 0xa8) |
				(((sum & 0xffff) == 0) << 6) |
				(((cbits >> 6) ^ (cbits >> 5)) & 4) |
				(cbits & 0x10) | ((cbits >> 8) & 1);
			break;
		case 0x4B:			/* LD BC,(nnnn) */
			temp = PEEK16();
			BC = GetWORD(temp);
			pp += 2;
			break;
		case 0x4D:			/* RETI */
			IFF |= IFF >> 1;
			POP(temp); pp = HOSTPC(temp);
			NEXT_JUMP;
		case 0x4F:			/* LD R,A */
			ir = (ir & ~255) | ((AF >> 8) & 255);
			break;
		case 0x50:			/* IN D,(C) */
			temp = Input(lreg(BC));
			Sethreg(DE, temp);
			AF = (AF & ~0xfe) | FLAGS_SZP(temp);
			break;
		case 0x51:			/* OUT (C),D */
			Output(lreg(BC), hreg(DE));
			break;
		case 0x52:			/* SBC HL,DE */
			HL &= 0xffff;
			DE &= 0xffff;
			sum = HL - DE - TSTFLAG(C);
			cbits = (HL ^ DE ^ sum) >> 8;
			HL = sum;
			AF = (AF & ~0xff) | ((sum >> 8) & 0xa8) |
				(((sum & 0xffff) == 0) << 6) |
				(((cbits >> 6) ^ (cbits >> 5)) & 4) |
				(cbits & 0x10) | 2 | ((cbits >> 8) & 1);
			break;
		case 0x53:			/* LD (nnnn),DE */
			temp = PEEK16();
			PutWORD(temp, DE);
			pp += 2;
			break;
		case 0x56:			/* IM 1 */
			/* interrupt mode 1 */
			break;
		case 0x57:			/* LD A,I */
			AF = (AF & 0x29) | (ir & ~255) | ((ir >> 8) & 0x80) | (((ir & ~255) == 0) << 6) | ((IFF & 2) << 1);
			break;
		case 0x58:			/* IN E,(C) */
			temp = Input(lreg(BC));
			Setlreg(DE, temp);
			AF = (AF & ~0xfe) | FLAGS_SZP(temp);
			break;
		case 0x59:			/* OUT (C),E */
			Output(lreg(BC), lreg(DE));
			break;
		case 0x5A:			/* ADC HL,DE */
			HL &= 0xffff;
			DE &= 0xffff;
			sum = HL + DE + TSTFLAG(C);
			cbits = (HL ^ DE ^ sum) >> 8;
			HL = sum;
			AF = (AF & ~0xff) | ((sum >> 8) & 0xa8) |
				(((sum & 0xffff) == 0) << 6) |
				(((cbits >> 6) ^ (cbits >> 5)) & 4) |
				(cbits & 0x10) | ((cbits >> 8) & 1);
			break;
		case 0x5B:			/* LD DE,(nnnn) */
			temp = PEEK16();
			DE = GetWORD(temp);
			pp += 2;
			break;
		case 0x5E:			/* IM 2 */
			/* interrupt mode 2 */
			break;
		case 0x5F:			/* LD A,R */
			AF = (AF & 0x29) | ((ir & 255) << 8) | (ir & 0x80) | (((ir & 255) == 0) << 6) | ((IFF & 2) << 1);
			break;
		case 0x60:			/* IN H,(C) */
			temp = Input(lreg(BC));
			Sethreg(HL, temp);
			AF = (AF & ~0xfe) | FLAGS_SZP(temp);
			break;
		case 0x61:			/* OUT (C),H */
			Output(lreg(BC), hreg(HL));
			break;
		case 0x62:			/* SBC HL,HL */
			HL &= 0xffff;
			sum = HL - HL - TSTFLAG(C);
			cbits = (HL ^ HL ^ sum) >> 8;
			HL = sum;
			AF = (AF & ~0xff) | ((sum >> 8) & 0xa8) |
				(((sum & 0xffff) == 0) << 6) |
				(((cbits >> 6) ^ (cbits >> 5)) & 4) |
				(cbits & 0x10) | 2 | ((cbits >> 8) & 1);
			break;
		case 0x63:			/* LD (nnnn),HL */
			temp = PEEK16();
			PutWORD(temp, HL);
			pp += 2;
			break;
		case 0x67:			/* RRD */
			temp = GetBYTE(HL);
			acu = hreg(AF);
			PutBYTE(HL, hdig(temp) | (ldig(acu) << 4));
			acu = (acu & 0xf0) | ldig(temp);
			AF = (acu << 8) | (acu & 0xa8) | (((acu & 0xff) == 0) << 6) |
				partab[acu] | (AF & 1);
			break;
		case 0x68:			/* IN L,(C) */
			temp = Input(lreg(BC));
			Setlreg(HL, temp);
			AF = (AF & ~0xfe) | FLAGS_SZP(temp);
			break;
		case 0x69:			/* OUT (C),L */
			Output(lreg(BC), lreg(HL));
			break;
		case 0x6A:			/* ADC HL,HL */
			HL &= 0xffff;
			sum = HL + HL + TSTFLAG(C);
			cbits = (HL ^ HL ^ sum) >> 8;
			HL = sum;
			AF = (AF & ~0xff) | ((sum >> 8) & 0xa8) |
				(((sum & 0xffff) == 0) << 6) |
				(((cbits >> 6) ^ (cbits >> 5)) & 4) |
				(cbits & 0x10) | ((cbits >> 8) & 1);
			break;
		case 0x6B:			/* LD HL,(nnnn) */
			temp = PEEK16();
			HL = GetWORD(temp);
			pp += 2;
			break;
		case 0x6F:			/* RLD */
			temp = GetBYTE(HL);
			acu = hreg(AF);
			PutBYTE(HL, (ldig(temp) << 4) | ldig(acu));
			acu = (acu & 0xf0) | hdig(temp);
			AF = (acu << 8) | (acu & 0xa8) | (((acu & 0xff) == 0) << 6) |
				partab[acu] | (AF & 1);
			break;
		case 0x70:			/* IN (C) */
			temp = Input(lreg(BC));
			Setlreg(temp, temp);
			AF = (AF & ~0xfe) | FLAGS_SZP(temp);
			break;
		case 0x71:			/* OUT (C),0 */
			Output(lreg(BC), 0);
			break;
		case 0x72:			/* SBC HL,SP */
			HL &= 0xffff;
			SP &= 0xffff;
			sum = HL - SP - TSTFLAG(C);
			cbits = (HL ^ SP ^ sum) >> 8;
			HL = sum;
			AF = (AF & ~0xff) | ((sum >> 8) & 0xa8) |
				(((sum & 0xffff) == 0) << 6) |
				(((cbits >> 6) ^ (cbits >> 5)) & 4) |
				(cbits & 0x10) | 2 | ((cbits >> 8) & 1);
			break;
		case 0x73:			/* LD (nnnn),SP */
			temp = PEEK16();
			PutWORD(temp, SP);
			pp += 2;
			break;
		case 0x78:			/* IN A,(C) */
			temp = Input(lreg(BC));
			Sethreg(AF, temp);
			AF = (AF & ~0xfe) | FLAGS_SZP(temp);
			break;
		case 0x79:			/* OUT (C),A */
			Output(lreg(BC), hreg(AF));
			break;
		case 0x7A:			/* ADC HL,SP */
			HL &= 0xffff;
			SP &= 0xffff;
			sum = HL + SP + TSTFLAG(C);
			cbits = (HL ^ SP ^ sum) >> 8;
			HL = sum;
			AF = (AF & ~0xff) | ((sum >> 8) & 0xa8) |
				(((sum & 0xffff) == 0) << 6) |
				(((cbits >> 6) ^ (cbits >> 5)) & 4) |
				(cbits & 0x10) | ((cbits >> 8) & 1);
			break;
		case 0x7B:			/* LD SP,(nnnn) */
			temp = PEEK16();
			SP = GetWORD(temp);
			pp += 2;
			break;
		case 0xA0:			/* LDI */
			acu = GetBYTE_pp(HL);
			PutBYTE_pp(DE, acu);
			acu += hreg(AF);
			AF = (AF & ~0x3e) | (acu & 8) | ((acu & 2) << 4) |
				(((--BC & 0xffff) != 0) << 2);
			break;
		case 0xA1:			/* CPI */
			acu = hreg(AF);
			temp = GetBYTE_pp(HL);
			sum = acu - temp;
			cbits = acu ^ temp ^ sum;
			AF = (AF & ~0xfe) | (sum & 0x80) | (!(sum & 0xff) << 6) |
				(((sum - ((cbits&16)>>4))&2) << 4) | (cbits & 16) |
				((sum - ((cbits >> 4) & 1)) & 8) |
				((--BC & 0xffff) != 0) << 2 | 2;
			if ((sum & 15) == 8 && (cbits & 16) != 0)
				AF &= ~8;
			break;

/*  SF, ZF, YF, XF flags are affected by decreasing register B, as in DEC B.
    NF flag A is copy of bit 7 of the value read from or written to an I/O port.
    INI/INIR/IND/INDR use the C flag in stead of the L register. There is a
    catch though, because not the value of C is used, but C + 1 if it's INI/INIR
 or
    C - 1 if it's IND/INDR. So, first of all INI/INIR:
        HF and CF Both set if ((HL) + ((C + 1) & 255) > 255)
        PF The parity of (((HL) + ((C + 1) & 255)) & 7) xor B)                  
    */

		case 0xA2:			/* INI */ /* by Peter Schorn */
			acu = InputFF(lreg(BC));
			PutBYTE(HL, acu);
			++HL;
			Sethreg(BC, hreg(BC) - 1);
			INOUTFLAGS_NONZERO((lreg(BC) + 1) & 0xff);
			break;

/* Original-Routine
		case 0xA2:			\* INI *\
			PutBYTE(HL, Input(lreg(BC))); ++HL;
			SETFLAG(N, 1);
			Sethreg(BC, hreg(BC) - 1);
			SETFLAG(Z, hreg(BC) == 0);
			break;
*/

/*  SF, ZF, YF, XF flags are affected by decreasing register B, as in DEC B.
    NF flag A is copy of bit 7 of the value read from or written to an I/O port.
    And now the for OUTI/OTIR/OUTD/OTDR instructions. Take state of the L
    after the increment or decrement of HL; add the value written to the I/O port
    to; call that k for now. If k > 255, then the CF and HF flags are set. The PF
    flags is set like the parity of k bitwise and'ed with 7, bitwise xor'ed with B.
    HF and CF Both set if ((HL) + L > 255)
    PF The parity of ((((HL) + L) & 7) xor B)                                       */


		case 0xA3:			/* OUTI */
			acu = GetBYTE(HL);	/* by Peter Schorn */
			Output(lreg(BC), acu);
			++HL;
			Sethreg(BC, hreg(BC) - 1);
			INOUTFLAGS_NONZERO(lreg(HL));
			break;

/* Original Routine
		case 0xA3:			\* OUTI *\
			Output(lreg(BC), GetBYTE(HL)); ++HL;
			SETFLAG(N, 1);
			Sethreg(BC, hreg(BC) - 1);
			SETFLAG(Z, hreg(BC) == 0);
			break;
*/

		case 0xA8:			/* LDD */
			acu = GetBYTE_mm(HL);
			PutBYTE_mm(DE, acu);
			acu += hreg(AF);
			AF = (AF & ~0x3e) | (acu & 8) | ((acu & 2) << 4) |
				(((--BC & 0xffff) != 0) << 2);
			break;
		case 0xA9:			/* CPD */
			acu = hreg(AF);
			temp = GetBYTE_mm(HL);
			sum = acu - temp;
			cbits = acu ^ temp ^ sum;
			AF = (AF & ~0xfe) | (sum & 0x80) | (!(sum & 0xff) << 6) |
				(((sum - ((cbits&16)>>4))&2) << 4) | (cbits & 16) |
				((sum - ((cbits >> 4) & 1)) & 8) |
				((--BC & 0xffff) != 0) << 2 | 2;
			if ((sum & 15) == 8 && (cbits & 16) != 0)
				AF &= ~8;
			break;

/*  SF, ZF, YF, XF flags are affected by decreasing register B, as in DEC B.
    NF flag A is copy of bit 7 of the value read from or written to an I/O port.
    INI/INIR/IND/INDR use the C flag in stead of the L register. There is a
    catch though, because not the value of C is used, but C + 1 if it's INI/INIR
 or
    C - 1 if it's IND/INDR. And last IND/INDR:
        HF and CF Both set if ((HL) + ((C - 1) & 255) > 255)
        PF The parity of (((HL) + ((C - 1) & 255)) & 7) xor B)                  
    */

		case 0xAA:			/* IND */ /* by Peter Schorn */
			acu = InputFF(lreg(BC));
			PutBYTE(HL, acu);
			--HL;
			Sethreg(BC, hreg(BC) - 1);
			INOUTFLAGS_NONZERO((lreg(BC) - 1) & 0xff);
			break;

/* Original Routine
		case 0xAA:			\* IND *\
			PutBYTE(HL, Input(lreg(BC))); --HL;
			SETFLAG(N, 1);
			Sethreg(BC, hreg(BC) - 1);
			SETFLAG(Z, hreg(BC) == 0);
			break;
*/

		case 0xAB:			/* OUTD */
			acu = GetBYTE(HL);	/* by Peter Schorn */
			Output(lreg(BC), acu);
			--HL;
			Sethreg(BC, hreg(BC) - 1);
			INOUTFLAGS_NONZERO(lreg(HL));
			break;
/* Original Routine
		case 0xAB:			\* OUTD *\
			Output(lreg(BC), GetBYTE(HL)); --HL;
			SETFLAG(N, 1);
			Sethreg(BC, hreg(BC) - 1);
			SETFLAG(Z, hreg(BC) == 0);
			break;
*/

		case 0xB0:			/* LDIR */
			acu = hreg(AF);
			BC &= 0xffff;
			if (BC == 0)
			    BC = 0x10000;
			do {
				acu = GetBYTE_pp(HL);
				PutBYTE_pp(DE, acu);
			} while (--BC);
			acu += hreg(AF);
			AF = (AF & ~0x3e) | (acu & 8) | ((acu & 2) << 4);
			break;
		case 0xB1:			/* CPIR */
			acu = hreg(AF);
			BC &= 0xffff;
			if (BC == 0)
			    BC = 0x10000;
			do {
				temp = GetBYTE_pp(HL);
				op = --BC != 0;
				sum = acu - temp;
			} while (op && sum != 0);
			cbits = acu ^ temp ^ sum;
			AF = (AF & ~0xfe) | (sum & 0x80) | (!(sum & 0xff) << 6) |
				(((sum - ((cbits&16)>>4))&2) << 4) |
				(cbits & 16) | ((sum - ((cbits >> 4) & 1)) & 8) |
				op << 2 | 2;
			if ((sum & 15) == 8 && (cbits & 16) != 0)
				AF &= ~8;
			break;

		case 0xB2:			/* INIR */
			temp = hreg(BC);	/* by Peter Schorn */
			if (temp == 0)
				temp = 0x100;
			do {
				acu = InputFF(lreg(BC));
				PutBYTE(HL, acu);
				++HL;
			} while (--temp);
			Sethreg(BC, 0);
			INOUTFLAGS_ZERO((lreg(BC) + 1) & 0xff);
			break;

/* Original Routine
		case 0xB2:			\* INIR *\
			temp = hreg(BC);
			if (temp == 0)
				temp = 0x100;
			do {
				PutBYTE(HL, Input(lreg(BC))); ++HL;
			} while (--temp);
			Sethreg(BC, 0);
			SETFLAG(N, 1);
			SETFLAG(Z, 1);
			break;
*/

		case 0xB3:			/* OTIR */
			temp = hreg(BC);	/* by Peter Schorn */
			if (temp == 0)
				temp = 0x100;
			do {
				acu = GetBYTE(HL);
				Output(lreg(BC), acu);
				++HL;
			} while (--temp);
			Sethreg(BC, 0);
			INOUTFLAGS_ZERO(lreg(HL));
			break;
/* Original Routine
		case 0xB3:			\* OTIR *\
			temp = hreg(BC);
			if (temp == 0)
				temp = 0x100;
			do {
				Output(lreg(BC), GetBYTE(HL)); ++HL;
			} while (--temp);
			Sethreg(BC, 0);
			SETFLAG(N, 1);
			SETFLAG(Z, 1);
			break;
*/

		case 0xB8:			/* LDDR */
			BC &= 0xffff;
			if (BC == 0)
			    BC = 0x10000;
			do {
				acu = GetBYTE_mm(HL);
				PutBYTE_mm(DE, acu);
			} while (--BC);
			acu += hreg(AF);
			AF = (AF & ~0x3e) | (acu & 8) | ((acu & 2) << 4);
			break;
		case 0xB9:			/* CPDR */
			acu = hreg(AF);
			BC &= 0xffff;
			if (BC == 0)
			    BC = 0x10000;
			do {
				temp = GetBYTE_mm(HL);
				op = --BC != 0;
				sum = acu - temp;
			} while (op && sum != 0);
			cbits = acu ^ temp ^ sum;
			AF = (AF & ~0xfe) | (sum & 0x80) | (!(sum & 0xff) << 6) |
				(((sum - ((cbits&16)>>4))&2) << 4) |
				(cbits & 16) | ((sum - ((cbits >> 4) & 1)) & 8) |
				op << 2 | 2;
			if ((sum & 15) == 8 && (cbits & 16) != 0)
				AF &= ~8;
			break;
		case 0xBA:			/* INDR */
			temp = hreg(BC);	/* by Peter Schorn */
			if (temp == 0)
				temp = 0x100;
			do {
				acu = InputFF(lreg(BC));
				PutBYTE(HL, acu);
				--HL;
			} while (--temp);
			Sethreg(BC, 0);
			INOUTFLAGS_ZERO((lreg(BC) - 1) & 0xff);
			break;
/* Original Routine
		case 0xBA:			\* INDR *\
			temp = hreg(BC);
			if (temp == 0)
				temp = 0x100;
			do {
				PutBYTE(HL, Input(lreg(BC))); --HL;
			} while (--temp);
			Sethreg(BC, 0);
			SETFLAG(N, 1);
			SETFLAG(Z, 1);
			break;
*/
		case 0xBB:			/* OTDR */
			temp = hreg(BC);	/* by Peter Schorn */
			if (temp == 0)
				temp = 0x100;
			do {
				acu = GetBYTE(HL);
				Output(lreg(BC), acu);
				--HL;
			} while (--temp);
			Sethreg(BC, 0);
			INOUTFLAGS_ZERO(lreg(HL));
			break;
/* Original Rutine
		case 0xBB:			\* OTDR *\
			temp = hreg(BC);
			if (temp == 0)
				temp = 0x100;
			do {
				Output(lreg(BC), GetBYTE(HL)); --HL;
			} while (--temp);
			Sethreg(BC, 0);
			SETFLAG(N, 1);
			SETFLAG(Z, 1);
			break;
*/
		default: if (0x40 <= op && op <= 0x7f) pp--;		/* ignore ED */
		}
		NEXT_OP;
	OP(EE):			/* XOR nn */
		sum = ((AF >> 8) ^ FETCH8()) & 0xff;
		AF = AF_LOGIC(sum);
		NEXT_OP;
	OP(EF):			/* RST 28H */
		PUSH(Z80PC()); pp = HOSTPC(0x28);
		NEXT_JUMP;
	OP(F0):			/* RET P */
		if (!TSTFLAG(S)) { POP(temp); pp = HOSTPC(temp); }
		NEXT_JUMP;
	OP(F1):			/* POP AF */
		POP(AF);
		NEXT_OP;
	OP(F2):			/* JP P,nnnn */
		JPC(!TSTFLAG(S));
		NEXT_JUMP;
	OP(F3):			/* DI */
		IFF = 0;
		NEXT_OP;
	OP(F4):			/* CALL P,nnnn */
		CALLC(!TSTFLAG(S));
		NEXT_JUMP;
	OP(F5):			/* PUSH AF */
		PUSH(AF);
		NEXT_OP;
	OP(F6):			/* OR nn */
		sum = ((AF >> 8) | FETCH8()) & 0xff;
		AF = AF_LOGIC(sum);
		NEXT_OP;
	OP(F7):			/* RST 30H */
		PUSH(Z80PC()); pp = HOSTPC(0x30);
		NEXT_JUMP;
	OP(F8):			/* RET M */
		if (TSTFLAG(S)) { POP(temp); pp = HOSTPC(temp); }
		NEXT_JUMP;
	OP(F9):			/* LD SP,HL */
		SP = HL;
		NEXT_OP;
	OP(FA):			/* JP M,nnnn */
		JPC(TSTFLAG(S));
		NEXT_JUMP;
	OP(FB):			/* EI */
		IFF = 3;
		NEXT_OP;
	OP(FC):			/* CALL M,nnnn */
		CALLC(TSTFLAG(S));
		NEXT_JUMP;
	OP(FD):			/* FD prefix */
		switch (op = FETCH8()) {
		case 0x09:			/* ADD IY,BC */
			IY &= 0xffff;
			BC &= 0xffff;
			sum = IY + BC;
			cbits = (IY ^ BC ^ sum) >> 8;
			IY = sum;
			AF = (AF & ~0x3b) | ((sum >> 8) & 0x28) |
				(cbits & 0x10) | ((cbits >> 8) & 1);
			break;
		case 0x19:			/* ADD IY,DE */
			IY &= 0xffff;
			DE &= 0xffff;
			sum = IY + DE;
			cbits = (IY ^ DE ^ sum) >> 8;
			IY = sum;
			AF = (AF & ~0x3b) | ((sum >> 8) & 0x28) |
				(cbits & 0x10) | ((cbits >> 8) & 1);
			break;
		case 0x21:			/* LD IY,nnnn */
			IY = PEEK16();
			pp += 2;
			break;
		case 0x22:			/* LD (nnnn),IY */
			temp = PEEK16();
			PutWORD(temp, IY);
			pp += 2;
			break;
		case 0x23:			/* INC IY */
			++IY;
			break;
		case 0x24:			/* INC IYH */
			IY += 0x100;
			temp = hreg(IY);
			AF = (AF & ~0xfe) | FLAGS_INC(temp);
			break;
		case 0x25:			/* DEC IYH */
			IY -= 0x100;
			temp = hreg(IY);
			AF = (AF & ~0xfe) | FLAGS_DEC(temp);
			break;
		case 0x26:			/* LD IYH,nn */
			Sethreg(IY, FETCH8());
			break;
		case 0x29:			/* ADD IY,IY */
			IY &= 0xffff;
			sum = IY + IY;
			cbits = (IY ^ IY ^ sum) >> 8;
			IY = sum;
			AF = (AF & ~0x3b) | ((sum >> 8) & 0x28) |
				(cbits & 0x10) | ((cbits >> 8) & 1);
			break;
		case 0x2A:			/* LD IY,(nnnn) */
			temp = PEEK16();
			IY = GetWORD(temp);
			pp += 2;
			break;
		case 0x2B:			/* DEC IY */
			--IY;
			break;
		case 0x2C:			/* INC IYL */
			temp = lreg(IY)+1;
			Setlreg(IY, temp);
			AF = (AF & ~0xfe) | FLAGS_INC(temp);
			break;
		case 0x2D:			/* DEC IYL */
			temp = lreg(IY)-1;
			Setlreg(IY, temp);
			AF = (AF & ~0xfe) | FLAGS_DEC(temp);
			break;
		case 0x2E:			/* LD IYL,nn */
			Setlreg(IY, FETCH8());
			break;
		case 0x34:			/* INC (IY+dd) */
			adr = IY + (signed char) FETCH8();
			temp = GetBYTE(adr)+1;
			PutBYTE(adr, temp);
			AF = (AF & ~0xfe) | FLAGS_INC(temp);
			break;
		case 0x35:			/* DEC (IY+dd) */
			adr = IY + (signed char) FETCH8();
			temp = GetBYTE(adr)-1;
			PutBYTE(adr, temp);
			AF = (AF & ~0xfe) | FLAGS_DEC(temp);
			break;
		case 0x36:			/* LD (IY+dd),nn */
			adr = IY + (signed char) FETCH8();
			PutBYTE(adr, FETCH8());
			break;
		case 0x39:			/* ADD IY,SP */
			IY &= 0xffff;
			SP &= 0xffff;
			sum = IY + SP;
			cbits = (IY ^ SP ^ sum) >> 8;
			IY = sum;
			AF = (AF & ~0x3b) | ((sum >> 8) & 0x28) |
				(cbits & 0x10) | ((cbits >> 8) & 1);
			break;
		case 0x44:			/* LD B,IYH */
			Sethreg(BC, hreg(IY));
			break;
		case 0x45:			/* LD B,IYL */
			Sethreg(BC, lreg(IY));
			break;
		case 0x46:			/* LD B,(IY+dd) */
			adr = IY + (signed char) FETCH8();
			Sethreg(BC, GetBYTE(adr));
			break;
		case 0x4C:			/* LD C,IYH */
			Setlreg(BC, hreg(IY));
			break;
		case 0x4D:			/* LD C,IYL */
			Setlreg(BC, lreg(IY));
			break;
		case 0x4E:			/* LD C,(IY+dd) */
			adr = IY + (signed char) FETCH8();
			Setlreg(BC, GetBYTE(adr));
			break;
		case 0x54:			/* LD D,IYH */
			Sethreg(DE, hreg(IY));
			break;
		case 0x55:			/* LD D,IYL */
			Sethreg(DE, lreg(IY));
			break;
		case 0x56:			/* LD D,(IY+dd) */
			adr = IY + (signed char) FETCH8();
			Sethreg(DE, GetBYTE(adr));
			break;
		case 0x5C:			/* LD E,H */
			Setlreg(DE, hreg(IY));
			break;
		case 0x5D:			/* LD E,L */
			Setlreg(DE, lreg(IY));
			break;
		case 0x5E:			/* LD E,(IY+dd) */
			adr = IY + (signed char) FETCH8();
			Setlreg(DE, GetBYTE(adr));
			break;
		case 0x60:			/* LD IYH,B */
			Sethreg(IY, hreg(BC));
			break;
		case 0x61:			/* LD IYH,C */
			Sethreg(IY, lreg(BC));
			break;
		case 0x62:			/* LD IYH,D */
			Sethreg(IY, hreg(DE));
			break;
		case 0x63:			/* LD IYH,E */
			Sethreg(IY, lreg(DE));
			break;
		case 0x64:			/* LD IYH,IYH */
			/* nop */
			break;
		case 0x65:			/* LD IYH,IYL */
			Sethreg(IY, lreg(IY));
			break;
		case 0x66:			/* LD H,(IY+dd) */
			adr = IY + (signed char) FETCH8();
			Sethreg(HL, GetBYTE(adr));
			break;
		case 0x67:			/* LD IYH,A */
			Sethreg(IY, hreg(AF));
			break;
		case 0x68:			/* LD IYL,B */
			Setlreg(IY, hreg(BC));
			break;
		case 0x69:			/* LD IYL,C */
			Setlreg(IY, lreg(BC));
			break;
		case 0x6A:			/* LD IYL,D */
			Setlreg(IY, hreg(DE));
			break;
		case 0x6B:			/* LD IYL,E */
			Setlreg(IY, lreg(DE));
			break;
		case 0x6C:			/* LD IYL,IYH */
			Setlreg(IY, hreg(IY));
			break;
		case 0x6D:			/* LD IYL,IYL */
			/* nop */
			break;
		case 0x6E:			/* LD L,(IY+dd) */
			adr = IY + (signed char) FETCH8();
			Setlreg(HL, GetBYTE(adr));
			break;
		case 0x6F:			/* LD IYL,A */
			Setlreg(IY, hreg(AF));
			break;
		case 0x70:			/* LD (IY+dd),B */
			adr = IY + (signed char) FETCH8();
			PutBYTE(adr, hreg(BC));
			break;
		case 0x71:			/* LD (IY+dd),C */
			adr = IY + (signed char) FETCH8();
			PutBYTE(adr, lreg(BC));
			break;
		case 0x72:			/* LD (IY+dd),D */
			adr = IY + (signed char) FETCH8();
			PutBYTE(adr, hreg(DE));
			break;
		case 0x73:			/* LD (IY+dd),E */
			adr = IY + (signed char) FETCH8();
			PutBYTE(adr, lreg(DE));
			break;
		case 0x74:			/* LD (IY+dd),H */
			adr = IY + (signed char) FETCH8();
			PutBYTE(adr, hreg(HL));
			break;
		case 0x75:			/* LD (IY+dd),L */
			adr = IY + (signed char) FETCH8();
			PutBYTE(adr, lreg(HL));
			break;
		case 0x77:			/* LD (IY+dd),A */
			adr = IY + (signed char) FETCH8();
			PutBYTE(adr, hreg(AF));
			break;
		case 0x7C:			/* LD A,IYH */
			Sethreg(AF, hreg(IY));
			break;
		case 0x7D:			/* LD A,IYL */
			Sethreg(AF, lreg(IY));
			break;
		case 0x7E:			/* LD A,(IY+dd) */
			adr = IY + (signed char) FETCH8();
			Sethreg(AF, GetBYTE(adr));
			break;
		case 0x84:			/* ADD A,IYH */
			temp = hreg(IY);
			acu = hreg(AF);
			sum = acu + temp;
			cbits = acu ^ temp ^ sum;
			AF = AF_ADD(sum, cbits);
			break;
		case 0x85:			/* ADD A,IYL */
			temp = lreg(IY);
			acu = hreg(AF);
			sum = acu + temp;
			cbits = acu ^ temp ^ sum;
			AF = AF_ADD(sum, cbits);
			break;
		case 0x86:			/* ADD A,(IY+dd) */
			adr = IY + (signed char) FETCH8();
			temp = GetBYTE(adr);
			acu = hreg(AF);
			sum = acu + temp;
			cbits = acu ^ temp ^ sum;
			AF = AF_ADD(sum, cbits);
			break;
		case 0x8C:			/* ADC A,IYH */
			temp = hreg(IY);
			acu = hreg(AF);
			sum = acu + temp + TSTFLAG(C);
			cbits = acu ^ temp ^ sum;
			AF = AF_ADD(sum, cbits);
			break;
		case 0x8D:			/* ADC A,IYL */
			temp = lreg(IY);
			acu = hreg(AF);
			sum = acu + temp + TSTFLAG(C);
			cbits = acu ^ temp ^ sum;
			AF = AF_ADD(sum, cbits);
			break;
		case 0x8E:			/* ADC A,(IY+dd) */
			adr = IY + (signed char) FETCH8();
			temp = GetBYTE(adr);
			acu = hreg(AF);
			sum = acu + temp + TSTFLAG(C);
			cbits = acu ^ temp ^ sum;
			AF = AF_ADD(sum, cbits);
			break;
		case 0x94:			/* SUB IYH */
			temp = hreg(IY);
			acu = hreg(AF);
			sum = acu - temp;
			cbits = acu ^ temp ^ sum;
			AF = AF_SUB(sum, cbits);
			break;
		case 0x95:			/* SUB IYL */
			temp = lreg(IY);
			acu = hreg(AF);
			sum = acu - temp;
			cbits = acu ^ temp ^ sum;
			AF = AF_SUB(sum, cbits);
			break;
		case 0x96:			/* SUB (IY+dd) */
			adr = IY + (signed char) FETCH8();
			temp = GetBYTE(adr);
			acu = hreg(AF);
			sum = acu - temp;
			cbits = acu ^ temp ^ sum;
			AF = AF_SUB(sum, cbits);
			break;
		case 0x9C:			/* SBC A,IYH */
			temp = hreg(IY);
			acu = hreg(AF);
			sum = acu - temp - TSTFLAG(C);
			cbits = acu ^ temp ^ sum;
			AF = AF_SUB(sum, cbits);
			break;
		case 0x9D:			/* SBC A,IYL */
			temp = lreg(IY);
			acu = hreg(AF);
			sum = acu - temp - TSTFLAG(C);
			cbits = acu ^ temp ^ sum;
			AF = AF_SUB(sum, cbits);
			break;
		case 0x9E:			/* SBC A,(IY+dd) */
			adr = IY + (signed char) FETCH8();
			temp = GetBYTE(adr);
			acu = hreg(AF);
			sum = acu - temp - TSTFLAG(C);
			cbits = acu ^ temp ^ sum;
			AF = AF_SUB(sum, cbits);
			break;
		case 0xA4:			/* AND IYH */
			sum = ((AF & (IY)) >> 8) & 0xff;
			AF = AF_LOGIC(sum) | 0x10;
			break;
		case 0xA5:			/* AND IYL */
			sum = ((AF >> 8) & IY) & 0xff;
			AF = AF_LOGIC(sum) | 0x10;
			break;
		case 0xA6:			/* AND (IY+dd) */
			adr = IY + (signed char) FETCH8();
			sum = ((AF >> 8) & GetBYTE(adr)) & 0xff;
			AF = AF_LOGIC(sum) | 0x10;
			break;
		case 0xAC:			/* XOR IYH */
			sum = ((AF ^ (IY)) >> 8) & 0xff;
			AF = AF_LOGIC(sum);
			break;
		case 0xAD:			/* XOR IYL */
			sum = ((AF >> 8) ^ IY) & 0xff;
			AF = AF_LOGIC(sum);
			break;
		case 0xAE:			/* XOR (IY+dd) */
			adr = IY + (signed char) FETCH8();
			sum = ((AF >> 8) ^ GetBYTE(adr)) & 0xff;
			AF = AF_LOGIC(sum);
			break;
		case 0xB4:			/* OR IYH */
			sum = ((AF | (IY)) >> 8) & 0xff;
			AF = AF_LOGIC(sum);
			break;
		case 0xB5:			/* OR IYL */
			sum = ((AF >> 8) | IY) & 0xff;
			AF = AF_LOGIC(sum);
			break;
		case 0xB6:			/* OR (IY+dd) */
			adr = IY + (signed char) FETCH8();
			sum = ((AF >> 8) | GetBYTE(adr)) & 0xff;
			AF = AF_LOGIC(sum);
			break;
		case 0xBC:			/* CP IYH */
			temp = hreg(IY);
			acu = hreg(AF);
			sum = acu - temp;
			cbits = acu ^ temp ^ sum;
			AF = (AF & ~0xff) | FLAGS_CP(sum, cbits, temp);
			break;
		case 0xBD:			/* CP IYL */
			temp = lreg(IY);
			acu = hreg(AF);
			sum = acu - temp;
			cbits = acu ^ temp ^ sum;
			AF = (AF & ~0xff) | FLAGS_CP(sum, cbits, temp);
			break;
		case 0xBE:			/* CP (IY+dd) */
			adr = IY + (signed char) FETCH8();
			temp = GetBYTE(adr);
			acu = hreg(AF);
			sum = acu - temp;
			cbits = acu ^ temp ^ sum;
			AF = (AF & ~0xff) | FLAGS_CP(sum, cbits, temp);
			break;
		case 0xCB:			/* CB prefix */
			adr = IY + (signed char) FETCH8();
			switch ((op = PEEK8()) & 7) {
			    /*
			     * default: supresses compiler warning: "warning:
			     * 'acu' may be used uninitialized in this function"
			     */
			default:
			case 0: pp++; acu = hreg(BC); break;
			case 1: pp++; acu = lreg(BC); break;
			case 2: pp++; acu = hreg(DE); break;
			case 3: pp++; acu = lreg(DE); break;
			case 4: pp++; acu = hreg(HL); break;
			case 5: pp++; acu = lreg(HL); break;
			case 6: pp++; acu = GetBYTE(adr);  break;
			case 7: pp++; acu = hreg(AF); break;
			}
			switch (op & 0xc0) {
			/*
			 * Use default to supress compiler warning: "warning:
			 * 'temp' may be used uninitialized in this function"
			 */
			default:
			case 0x00:		/* shift/rotate */
				switch (op & 0x38) {
				/*
				 * Use default to supress compiler warning:
				 * "warning: 'temp' may be used uninitialized
				 * in this function"
				 */
				default:
				case 0x00:	/* RLC */
					temp = (acu << 1) | (acu >> 7);
					cbits = temp & 1;
					goto cbshflg3;
				case 0x08:	/* RRC */
					temp = (acu >> 1) | (acu << 7);
					cbits = temp & 0x80;
					goto cbshflg3;
				case 0x10:	/* RL */
					temp = (acu << 1) | TSTFLAG(C);
					cbits = acu & 0x80;
					goto cbshflg3;
				case 0x18:	/* RR */
					temp = (acu >> 1) | (TSTFLAG(C) << 7);
					cbits = acu & 1;
					goto cbshflg3;
				case 0x20:	/* SLA */
					temp = acu << 1;
					cbits = acu & 0x80;
					goto cbshflg3;
				case 0x28:	/* SRA */
					temp = (acu >> 1) | (acu & 0x80);
					cbits = acu & 1;
					goto cbshflg3;
				case 0x30:	/* SLIA */
					temp = (acu << 1) | 1;
					cbits = acu & 0x80;
					goto cbshflg3;
				case 0x38:	/* SRL */
					temp = acu >> 1;
					cbits = acu & 1;
				cbshflg3:
					AF = (AF & ~0xff) | FLAGS_SZP(temp) | !!cbits;
				}
				break;
			case 0x40:		/* BIT */
				if (acu & (1 << ((op >> 3) & 7)))
					AF = (AF & ~0xfe) | 0x10 |
					(((op & 0x38) == 0x38) << 7);
				else
					AF = (AF & ~0xfe) | 0x54;
				if ((op&7) != 6)
					AF |= (acu & 0x28);
				temp = acu;
				break;
			case 0x80:		/* RES */
				temp = acu & ~(1 << ((op >> 3) & 7));
				break;
			case 0xc0:		/* SET */
				temp = acu | (1 << ((op >> 3) & 7));
				break;
			}
			switch (op & 7) {
			case 0: Sethreg(BC, temp); break;
			case 1: Setlreg(BC, temp); break;
			case 2: Sethreg(DE, temp); break;
			case 3: Setlreg(DE, temp); break;
			case 4: Sethreg(HL, temp); break;
			case 5: Setlreg(HL, temp); break;
			case 6: PutBYTE(adr, temp);  break;
			case 7: Sethreg(AF, temp); break;
			}
			break;
		case 0xE1:			/* POP IY */
			POP(IY);
			break;
		case 0xE3:			/* EX (SP),IY */
			temp = IY; POP(IY); PUSH(temp);
			break;
		case 0xE5:			/* PUSH IY */
			PUSH(IY);
			break;
		case 0xE9:			/* JP (IY) */
			pp = HOSTPC(IY);
			NEXT_JUMP;
		case 0xF9:			/* LD SP,IY */
			SP = IY;
			break;
		default: pp--;		/* ignore DD */
		}
		NEXT_OP;
	OP(FE):			/* CP nn */
		temp = FETCH8();
		acu = hreg(AF);
		sum = acu - temp;
		cbits = acu ^ temp ^ sum;
		AF = (AF & ~0xff) | FLAGS_CP(sum, cbits, temp);
		NEXT_OP;
	OP(FF):			/* RST 38H */
		PUSH(Z80PC()); pp = HOSTPC(0x38);
		NEXT_JUMP;
    }
    }
/* make registers visible for debugging if interrupted */
    PC = Z80PC();
    SAVE_STATE();
    return (PC&0xffff)|0x10000;	/* flag non-bios stop */
#undef OP
#undef NEXT_OP
#undef NEXT_JUMP
#undef GOTO_NEXT
#undef DISPATCH
#ifdef MMU
#undef mmu
#endif
}

#ifdef SIMZ80_THREADED
#pragma GCC diagnostic pop
#undef SIMZ80_THREADED
#endif
