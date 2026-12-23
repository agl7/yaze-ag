#include <stdio.h>
#include <ctype.h>
#include <string.h>
#include <stdlib.h>
#if CPM
#  include <unixio.h>
#  include <ctype.h>
#  define O_CREAT	1
#  define S_IRUSR	0
#  define S_IWUSR	0
#  define S_IWGRP	0
#  define S_IRGRP	0
#  define S_IROTH	0
#else
#include <fcntl.h>
#endif

char *sbrk();
char *getmem();

/*----------------------------------------------------------------------*\
 |	T. Jennings 13 Jan 84						|
 |									|
 | LU Library Utility for all MSDOS, PC DOS and UNIX/linux  machines.	|
 | Can be used to pack multiple files into a single LBR file, extract	|
 | files from the LBR, delete or update files within a LBR file and	|
 | reorganize one.							|
 |									|
 | NOTE: Reorganizing is desirable after deleting, adding, or updating	|
 | a file in the library.  This is because deleting a file from a LBR	|
 | merely marks the space occupied by the file as inactive and does not	|
 | reclaim that space.  The LBR will become much more compact after a	|
 | reorganization.							|
 |----------------------------------------------------------------------|
 | 2014-07-04 Jon Saxton						|
 |  .	Assigned a value to bufsize.  It never had one!  This change	|
 |	made extractions and other operations work!			|
 |  .	In the original Hi-Tech C distribution toupper() and tolower()	|
 |	are macros which apply an adjustment to a character without	|
 |	first checking to see if one was necessary, an indiscriminate	|
 |	action which caused all sorts of problems on the CP/M version	|
 |	of this program.  The Hi-Tech C headers have been fixed and are |
 |	publicly available on volume 91 of the Tesseract RCPM+ software |
 |	collection: 	http://triton.vg/TesseractRCPM+Catalog.html	|
 |  .	Names are stored in UPPER case inside a LBR but now the program |
 |	translates names to lower case when extracting on systems other |
 |	than CP/M.  (This change meant another change to the Hi-Tech C	|
 |	library to implement a strcasecmp() function.)			|
\*----------------------------------------------------------------------*/

#define ACTIVE 0		/* active, non-deleted file, */
#define UNUSED 0xff		/* never used slot, */
#define DELETED 0xfe		/* deleted file slot, */

#define MAXNAMES 20		/* maximum number of names in command line, */
#define MAXFILES 256		/* max files per LBR file, */

char names[30][MAXNAMES];	/* list of names from command line, */
int num_names;			/* number of names in above list, */

/* Fix some annoyances in the Lattice Library. */

long lseek();			/* not an annoyance, */
#define tell(f) lseek(f,0L,1)	/* wierd */
#define seek lseek		/* wrong name, */

int
    getstring(char []),
    get_directory(),
    new_directory(),
    add_file(char *),
    find(char *);
void
    reorg(),
    delete(),
    update(),
    unpack(),
    list(),
    extract(),
    kill(char *),
    put_directory(),
    str_upper(char *),
    str_lower(char *),
    link(),
    cvt_from_fcb(char *, char *),
    cvt_to_fcb(char *, char *);

/* This is the structure of the LBR file directory. One per slot.
   THIS MUST BE COMPILED ON LATTICE WITH THE -B OPTION!!!! */

struct _ludir
{
    unsigned char stat;		/* file status, */
    char name[11];		/* FCB type filename, */
    unsigned short off;		/* offset to data, (sectors) */
    unsigned short len;		/* length (sectors) of data, */
    short int fill[8];		/* fill out to 32 bytes */
} ludir;			/* (dummy ludir so we can sizeof() it) */

struct _ludir
    ldir[MAXFILES];
int
    num_slots;			/* number of slots in LBR file, */

char lbrname[14];		/* LBR file name, */
int  lbr;			/* LBR file handle, */
char *buf;			/* buffer from DOS, */
int  bufsize = 128;		/* size of buffer, */

int main(int argc, char *argv[])
{
    int i;
    char command;

    ++argv;
    --argc;
    if (argc < 2)
    {
	puts("LU 1.1 -- T. Jennings 15 Jan 84, J. Saxton 04 Jul 14\n\n"
	     "  LU <cmd> lbrfile file file file ...   where <cmd> is:\n"
	     "\tT\tList of files in LBR file,\n"
	     "\tL\tSame as T,\n"
	     "\tA\tExtract all files from the LBR file,\n"
	     "\tX\tSame as A,\n"
	     "\tE\tExtract specific file(s) from LBR file,\n"
	     "\tU\tAdd to or create LBR file,\n"
	     "\tD\tDelete a file from LBR file,\n"
	     "\tR\tReorganize the LBR file.");
	exit(1);
    }
    command = *argv[0];		/* get command char, */
    strcpy(lbrname, argv[1]);	/* blindly get LBR name, */
    for (i = 0; i < argc - 2; i++)
    {
	strcpy(names[i], argv[i + 2]);
#if !CPM
	str_upper(names[i]);
#endif
    }
    num_names = i;
    buf = malloc(bufsize);

    switch (tolower(command))
    {
    case 'a':
    case 'x':
	unpack();
	break;
    case 't':
    case 'l':
	list();
	break;
    case 'e':
	extract();
	break;
    case 'u':
	update();
	break;
    case 'd':
	delete();
	break;
    case 'r':
	reorg();
	break;
    default:
	printf("Not a command.\n");
	break;
    }
}

/* Update: add or change a file. If the library file does not exist, then
create it and ask for the number of slots. Delete any file of the same
name first, then add it in. */

void update()
{
    int i;

    if (get_directory() == -1)
    {				/* open or create, */
	if (new_directory() == -1)
	{
	    printf("Error: cant create new directory\n");
	    return;		/* error! */
	}
    }
    for (i = 0; i < num_names; i++)
    {					/* add each file, */
	if (find(names[i]) != -1)
	    printf("Updating existing file %s\n", names[i]);
	else
	    printf("Adding new file %s\n", names[i]);
	kill(names[i]);			/* delete first, */
	if (add_file(names[i]) == 0)	/* add in, if error, */
	    break;
    }
    put_directory();			/* close LBR file, */
}

/* Delete all the specified names from the directory. */

void delete()
{
    int i;
    if (get_directory() == -1)
    {
	printf("Error: LBR file not found\n");
	return;
    }
    for (i = 0; i < num_names; i++)
    {
	if (find(names[i]) != -1)
	    printf("Deleting %s\n", names[i]);
	else
	    printf("%s not in library\n", names[i]);
	kill(names[i]);
    }
    put_directory();
}

/* List all the files in the LBR file. */

void list()
{
    int i;
    long size;
    char name[14];
    int active, deleted, empty;

    size = 0L;
    active = deleted = empty = 0;

    if (get_directory() == -1)
    {
	printf("Error: LBR file not found\n");
	return;
    }
    for (i = 0; i < num_slots; i++)
    {
	if (ldir[i].stat == ACTIVE)
	{
	    cvt_from_fcb(ldir[i].name, name);
	    printf("%-16s %8lu %8u\n", name,
		   (long) ldir[i].len * 128L, ldir[i].off);
	    size += (long) ldir[i].len * 128L;
	    ++active;
	}
	if (ldir[i].stat == DELETED)
	    ++deleted;
	if (ldir[i].stat == UNUSED)
	    ++empty;
    }
    printf("%-16s %8lu total bytes\n", "", size);
    printf("%u active files, %u deleted files, %u empty slots.\n",
	   active, deleted, empty);
}

/* Unpack all files from the library. */

void unpack()
{
    int slot;
    long pos, size;
    unsigned count;
    int file;
    char name[14];

    if (get_directory() == -1)
    {
	printf("Error: LBR file not found\n");
	return;
    }
    for (slot = 1; slot < num_slots; slot++)
    {
	if (ldir[slot].stat == ACTIVE)
	{
	    cvt_from_fcb(ldir[slot].name, name);
	    printf("Extracting %s", name);
#if CPM
	    putchar('\n');
#else
	    str_lower(name);
	    printf(" as %s\n", name);
#endif
	    file = creat(name, O_CREAT | S_IRUSR | S_IWUSR
			     | S_IWGRP | S_IRGRP | S_IROTH); /* new file, */
	    if (file == -1)
	    {						/* check error, */
		printf("Error: cant create %s\n", name);
		break;
	    }
	    pos =  (long) ldir[slot].off * 128L;	/* find offset, */
	    size = (long) ldir[slot].len * 128L;	/* and file size, */

	    seek(lbr, pos, 0);				/* go there, */
	    while (size > 0L)
	    {						/* copy out data, */
		count = (size > bufsize ? bufsize : size);
		read(lbr, buf, count);			/* read data, */
		write(file, buf, count);		/* write it, */
		size -= count;				/* update count, */
	    }
	    close(file);
	}
    }
    close(lbr);
}

/* Extract all specified files. */

void extract()
{
    int
	file,
	i,
	slot;
    unsigned int
	count;
    long
	pos,
	size;
    char
	lcname[14];
    if (get_directory() == -1)
    {
	printf("Error: LBR file not found\n");
	return;
    }
    for (i = 0; i < num_names; i++)
    {
	slot = find(names[i]);
	if (slot != -1)
	{
	    printf("Extracting %s", names[i]);
	    strcpy(lcname, names[i]);
#if CPM
	    putchar('\n');
#else
	    str_lower(lcname);
	    printf(" as %s\n", lcname);
#endif
	    file = creat(lcname, O_CREAT | S_IRUSR | S_IWUSR
			       | S_IWGRP | S_IRGRP | S_IROTH); /* new file */
	    if (file == -1)
	    {						/* check error, */
		printf("Error: can't create %s\n", lcname);
		break;
	    }
	    pos =  (long) ldir[slot].off * 128L;	/* find offset, */
	    size = (long) ldir[slot].len * 128L;	/* and file size, */
	    seek(lbr, pos, 0);				/* go there, */
	    while (size > 0L)
	    {						/* copy out data, */
		count = (size > bufsize ? bufsize : size);
		read(lbr, buf, count);			/* read data, */
		write(file, buf, count);		/* write it, */
		size -= count;				/* update count */
		pos += count;
	    }
	    close(file);
	}
	else
	    printf("%s not in library\n", names[i]);
    }
    close(lbr);
}

/* Find the specified file in the directory, return its slot number
or -1 if not found. */

int find(char *name)
{
    /* 2014-07-05 jrs: Made search case-insensitive. */
    int i;
    char fname[14];

    for (i = 0; i < num_slots; i++)
    {						/* search all slots, */
	cvt_from_fcb(ldir[i].name, fname);	/* convert for compare */
	if (strcasecmp(name, fname) == 0)	/* if found, */
	    return i;				/* return slot number, */
    }
    return -1;					/* not found, */
}

/* Delete the specified file. No error return. */

void kill(char *name)
{
    int slot;

    slot = find(name);				/* find it, */
    if (slot != -1)
	ldir[slot].stat = DELETED;		/* delete it, */
}

/* Find a free slot in the directory. Return -1 if none. */

int free_slot()
{

    int i;

    for (i = 0; i < num_slots; i++)
    {
	if (ldir[i].stat == UNUSED)
	    return (i);
	if (ldir[i].stat == DELETED)
	    return (i);
    }
    return (-1);
}

/* Add a file to the library. All files get added to the end. Returns 0
if couldn't add; either file not found or no room. No check is made that the
file might exist already, etc. */

int add_file(char *name)
{
    int i, file, slot;
    unsigned count;
    long size, pos;

    slot = free_slot();			/* find a free slot, */
    if (slot == -1)
    {					/* if none, return 0 */
	printf("No room in directory\n");
	return 0;
    }
    file = open(name, 0x8000);		/* get file, */
    if (file == -1)
    {
	printf("Can't find %s\n", name);
	return 0;
    }

    seek(lbr, 0L, 2);			/* seek to end of file, */
    pos = tell(lbr);			/* save position, */
    size = 0L;				/* init file size, */
    while (count = read(file, buf, bufsize))
    {					/* copy data, */
	size += count;			/* get file size, */
	write(lbr, buf, count);		/* write to library, */
    }

    for (i = 0; i < 128; i++)
	buf[i] = 0x1a;			/* clear dummy data, */
    count = 128 - (size % 128L);	/* make LBR file a */
    if (count > 0)
	write(lbr, buf, count);		/* multiple of 128, */
    cvt_to_fcb(name, ldir[slot].name);	/* install name, */
    str_upper(ldir[slot].name);
    ldir[slot].off = pos / 128L;	/* position, (sectors) */
    ldir[slot].len = (size + 127L) / 128L;	/* size, (sectors) */
    ldir[slot].stat = ACTIVE;

    close(file);
    return 1;
}

/* Reorganize a LBR file. This means creating a new LBR and copying all
   entries to it. This removes any space comsumed by deleted files, etc. */

void reorg()
{
    int old, i, count;
    long size, pos;
    int old_slots, slot;
    char *p, *s;
    struct _ludir odir[MAXFILES];
    char oldname[14], tempname[14], buff[512];

    if (get_directory() == -1)
    {
	printf("Error: can't find library\n");
	return;
    }
    p = (char *) &ldir[0];		/* copy old directory, */
    s = (char *) &odir[0];
    for (i = (num_slots * sizeof(ludir)); i; i--)
	*s++ = *p++;
    old = lbr;				/* old LBR handle, */
    old_slots = num_slots;
    strcpy(oldname, lbrname);		/* old LBR name, */
    printf("Old library has %u slots\n", old_slots);
    strcpy(lbrname, "lu$$$$$$.tmp");	/* make temp file, */
    new_directory();			/* create new one, */

    slot = 0;
    for (i = 1; i < old_slots; ++i)
    {
	if (odir[i].stat == ACTIVE)
	{
	    if (++slot >= num_slots)
	    {
		printf("Not enough room in new directory\n");
		break;
	    }
	    cvt_from_fcb(odir[i].name, tempname);
	    printf("Copying %s\n", tempname);
	    seek(old, (long) odir[i].off * 128L, 0);	/* seek to old data, */
	    seek(lbr, 0L, 2);	/* EOF on new file, */
	    pos = tell(lbr);	/* current position, */
	    size = odir[i].len * 128L;
	    while (size > 0L)
	    {
		count = (size > sizeof(buff) ? sizeof(buff) : size);
		read(old, buff, count);
		write(lbr, buff, count);
		size -= count;
	    }
	    ldir[slot].stat = ACTIVE;		/* update new */
	    ldir[slot].len = odir[i].len;	/* directory, */
	    cvt_to_fcb(tempname, ldir[slot].name);
	    ldir[slot].off = (pos + 127L) / 128L;
	}
    }
    put_directory();			/* close new directory, */
    close(old);				/* close old, */
    unlink(oldname);			/* delete old one, */
    rename("lu$$$$$$.tmp", oldname);	/* back to original name */
}

/* Read the directory. */

int get_directory()
{
    unsigned size;

    lbr = open(lbrname, 0x8002);
    if (lbr == -1)
    {
	size = strlen(lbrname);
	strcpy(lbrname+size, ".lbr");
	lbr = open(lbrname, 0x8002);
    }
#if !CPM
    if (lbr == -1)
    {
	strcpy(lbrname+size, ".LBR");
	lbr = open(lbrname, 0x8002);
    }
#endif
    if (lbr == -1)
	return -1;

    if (read(lbr, &ldir[0], sizeof(ludir)) != sizeof(ludir))
	return -1;

    num_slots = (ldir[0].len * 128) / sizeof(ludir);
    size = (num_slots - 1) * sizeof(ludir);	/* already read one */

    if (num_slots > MAXFILES)
    {
	printf("Directory error: %s is bad or not a LBR file\n", lbrname);
	return -1;
    }
    if (read(lbr, &ldir[1], size) != size)
    {
	printf("Directory error: is %s a LBR file?\n", lbrname);
	return -1;
    }
    return 1;
}

/* Create a new directory. When we request the number of slots, always round it
up to the nearest 128 bytes, i.e. 4 slots. Since everything is a multiple
of 128 anyways, all we're doing is making otherwise wasted space available. */

int new_directory()
{
    int i;

    num_slots = 0;
    do
    {
	printf("Number of slots (4 - 256, 0 to abort): ");
	getstring(buf);
	putchar('\n');
	num_slots = atoi(buf);
    }
    while (num_slots > 256);
    if (num_slots == 0)
	return -1;
    num_slots += num_slots % (128 / sizeof(ludir));

    lbr = creat(lbrname, 0x8002);
    if (lbr == -1)
	return -1;
    cvt_to_fcb(".", ldir[0].name);
    ldir[0].len = (num_slots * sizeof(ludir)) / 128;
    ldir[0].stat = ACTIVE;
    for (i = 1; i < MAXFILES; i++)
    {				/* clear ALL slots, */
	cvt_to_fcb(".", ldir[i].name);
	ldir[i].len = 0;
	ldir[i].off = 0;
	ldir[i].stat = UNUSED;
    }
    put_directory();		/* write to disk, */
    return (get_directory());	/* read in new directory, */
}

/* Write the directory out.  */

void put_directory()
{
    int count;

    count = ldir[0].len * 128;
    seek(lbr, 0L, 0);		/* to start of file, */
    if (write(lbr, &ldir[0], count) != count)
	printf("LBR close error: library may be trashed\n");
    close(lbr);
}


/* Convert a normal asciiz string to MSDOS/CPM FCB format. Make the filename
portion 8 characters, extention 3 maximum. */

void cvt_to_fcb(char *inname, char outname[])
{
    int i;

    if (inname[1] == ':')	/* if a drive spec, */
	inname = &inname[2];	/* lop it off, */

    for (i = 0; i < 11; i++)
	outname[i] = ' ';	/* clear out name, */
    outname[i] = '\0';		/* null terminate, */
    for (i = 0; i < 11; i++)
    {
	if (*inname == '\0')	/* if null, */
	    outname[i] = ' ';	/* pad with blanks, */
	else if (*inname == '.')
	{			/* if a dot, */
	    ++inname;		/* skip it, */
	    i = 7;		/* skip to extention, */
	}
	else
	{
	    outname[i] = toupper(*inname);
	    ++inname;
	}
    }
    return;
}

/* Convert a CP/M like filename to a normal ASCIZ name. Filter out characters
undesireble on MSDOS. */

void cvt_from_fcb(char *inname, char *outname)
{
    int i;
    char c;

    for (i = 8; i != 0; --i)
    {				/* do name portion, */
	/* c = tolower(*inname); */
	c = *inname;
	++inname;
	if (c != ' ')		/* if not space, */
	    *outname++ = c;	/* set it, */
    }				/* do all 8 chars, */

    if (*inname != ' ')
    {				/* if there is an extention, */
	*outname++ = '.';	/* add the dot, */
	for (i = 3; i != 0; --i)
	{			/* do extention, */
	    /* c = tolower(*inname); */
	    c = *inname;
	    ++inname;
	    if (c == ' ')
		break;
	    *outname++ = c;
	}
    }
    *outname = '\0';		/* terminate it, */
    return;
}

/* Get an input string; return NULL if error or empty line. Provide the
usual minimum editing capabilities.  */

int getstring(char string[])
{
    int count = 0;
    char c;

    for (;;)
    {
	c = getchar();		/* get a character, */
	switch (c)
	{
	case 0x0d:		/* process it, */
	case 0x0a:
	case 0x1b:
	    string[count] = 0x00;	/* terminate string, */
	    return (count);	/* return string length */
	case 0x08:
	case 0x7f:		/* delete character */
	case 0x13:
	    if (count)
	    {
		--count;	/* one less char, */
		putchar('\010');
		putchar(' ');
		putchar('\010');
	    }
	    break;
	case 0x18:
	case 0x15:		/* delete line */
	case 0x19:
	case 0x03:
	    while (count)
	    {
		--count;
		putchar('\010');
		putchar(' ');
		putchar('\010');
	    }
	    break;
	case 0x04:		/* retype character, */
	    if (string[count])
		putchar(string[count++]);
	    break;
	case 0x12:		/* retype line, */
	    while (string[count])
	    {
		putchar(string[count++]);
	    }
	    break;

	default:		/* insert character */
	    if ((c > 0x1f) && (c < 0x7f) && (count < 80))
	    {
		string[count++] = toupper(c);
		string[count] = 0x00;
		putchar(c);
	    }
	    else
		putchar(0x07);
	    break;
	}
    }
}

/* Convert a string to all upper/lower case. */

void str_upper(char *s)
{
    while (*s)
    {
	*s = toupper(*s);
	++s;
    }
}

void str_lower(char *s)
{
    while (*s)
    {
	*s = tolower(*s);
	++s;
    }
}
