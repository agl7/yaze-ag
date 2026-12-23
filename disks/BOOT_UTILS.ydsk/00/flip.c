/*--------------------------------------------------------------------------*\
 | flip                                                                     |
 |                                                                          |
 | Flip between UNIX and CP/M line endings.                                 |
 |                                                                          |
\*--------------------------------------------------------------------------*/

#include <stdio.h>
#include <string.h>
#if CPM
#  include <sys.h>
#endif

enum _mode
{
    unix_to_cpm,
    cpm_to_unix
};

char
    temp_name[]    = "$$conv$$.$$$",
    read_binary[]  = "rb",
    read_text[]    = "r",
    write_binary[] = "wb",
    write_text[]   = "w",
    *read_mode,
    *write_mode;
FILE
    *original,
    *converted;

void usage();

int main(int argc, char **argv)
{
    int
        mode,
        files,
        chr;
    char
        **argp;

#ifdef CPM
    extern char **_getargs();
    extern int _argc_;
    argv = _getargs(0x81, 0);
    argc = _argc_;
#endif

    if (argc < 3 || argv[1][0] != '-' || strlen(argv[1]) < 2)
    {
        usage();
        return -1;
    }

    switch (argv[1][1])
    {
    case 'u':
    case 'U':
        mode = cpm_to_unix;
        read_mode = read_text;
        write_mode = write_binary;
        break;
    case 'd':
    case 'D':
    case 'c':
    case 'C':
        mode = unix_to_cpm;
        read_mode = read_text;
        write_mode = write_text;
        break;
    default:
        usage();
        return -1;
    }

    for (files = argc-1, argp = argv+2; --files; ++argp)
    {
        original = fopen(*argp, read_mode);
        if (original == NULL)
        {
            printf("Could not open '%s' for input\n", *argp);
            continue;
        }
        converted = fopen(temp_name, write_mode);
        for (;;)
        {
            chr = fgetc(original);
            if (feof(original))
            {
                fclose(converted);
                fclose(original);
                unlink(*argp);
                rename(temp_name, *argp);
                printf("'%s' converted\n", *argp);
                break;
            }

#if 0
	+++ Check this.  Extra carriage returns should be dropped but what
	    about isolated ones?  Could they be legitimate?

	    The answer might be to drop the 2nd and later of CONSECUTIVE
	    carriage returns.
#endif
            if (chr != '\r')
                fputc(chr, converted);
        }
    }
}

void usage()
{
    puts("flip -[u|c|d] file ...\n\n"
         "-u    means convert to UNIX-style line endings\n"
         "-c    means convert to CP/M-style line endings\n"
         "-d    is the same as -c\n");
}
