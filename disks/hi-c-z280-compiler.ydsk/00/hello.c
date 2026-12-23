/* #define ARGS */
#ifdef ARGS
#include <sys.h>
#endif

#ifdef ARGS
void main(int argc, char **argv)
#else
void main()
#endif
{
#ifdef ARGS
	int i;
	extern char ** _getargs();
	extern int  _argc_;

	if(argc == 1) {/* no arguments */
		argv = _getargs(0, "hello");
		argc = _argc_;
	}

	for (i=0; i<argc; i++)
		printf("%d. arg: %s\n",i,*argv++);
#endif

	printf("Hello world!\n");
}
