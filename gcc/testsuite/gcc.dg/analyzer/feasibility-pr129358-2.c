/* Verify that feasibility-checking suppresses warnings even if
   we hit the "analyzer-max-constraints" limit during egraph
   exploration.  */

/* { dg-require-effective-target int32plus } */
/* { dg-additional-options "--param analyzer-max-constraints=20" } */

void do_stuff(const unsigned char *p) {
	unsigned char *malloced = 0;
	const unsigned char *cursor = p + 1;

	while (cursor < p + 100) { /* { dg-bogus "leak" "PR analyzer/129358" } */
		(void)( (cursor[0] << 24) | (cursor[1] << 16) |
					(cursor[2] << 8) | cursor[3]);
		cursor += 4;
		int n = cursor[0];
		(void)n;
		cursor += 4;
		if (cursor >= p + 100) {
			__builtin_free(malloced);
			return;
		}

		(void)  ((cursor[0] << 24) | (cursor[1] << 16) |
			      (cursor[2] << 8) | cursor[3]) ;
		cursor += 4;
		(void) ((cursor[0] << 24) | (cursor[1] << 16) |
			       (cursor[2] << 8) | cursor[3]);
		cursor += 4;
		unsigned char a = *cursor++;
		unsigned char b = *cursor++;
		unsigned char c = *cursor++;
		unsigned char d = *cursor++;
		(void)a, (void)b, (void)c, (void)d;
		if (malloced) __builtin_exit(1);
		malloced = __builtin_malloc(1);
		if (!malloced) __builtin_exit(1);
	}
	__builtin_free(malloced);
}

