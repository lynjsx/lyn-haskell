#ifndef LYN_LANG_H
#define LYN_LANG_H

/* What differs between the languages that share this core: the two ends of their file names (both mean the same; new files
 * get the first unless lyn.json says "extension"), the command. */
#define LYN_EXT_NAME       "lynh"           /* as "extension" in lyn.json has them: without the dot */
#define LYN_EXT_SHORT_NAME "lhas"
#define LYN_EXT            "." LYN_EXT_NAME
#define LYN_EXT_SHORT      "." LYN_EXT_SHORT_NAME
#define LYN_TOOL           "lynh"
/* What the compiler writes in the cache folder (lyn_clear.c says how to read it). A new name there belongs in this list:
 * `clear` deletes nothing else in a folder that the app shares with others. */
#define LYN_CACHE_NAMES "dev/app", "dev/app.new", "dev/app.json", "dev/app.json.new", "dev/main.c\n/* Starts the server; the app in it is Haskell */", "dev/main.o", "dev/lyn-stamp", "dev/lyn-errors.json", "dev/lyn-errors.json.new", "dev/js/", "dev/o/", "dev/src/", \
    "release/app", "release/app.new", "release/app.json", "release/app.json.new", "release/main.c\n/* Starts the server; the app in it is Haskell */", "release/main.o", "release/js/", "release/o/", "release/src/"

#endif
