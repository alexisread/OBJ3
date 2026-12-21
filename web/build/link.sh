cd /home/claude/build
emcc -O2 -fwasm-exceptions $(ls obj/*.o oobj/*.o rt/*.o) -o web/obj3.js \
 -sMODULARIZE=1 -sEXPORT_NAME=createObj3 -sENVIRONMENT=worker,node -sALLOW_MEMORY_GROWTH=1 -sINITIAL_MEMORY=64MB -sMAXIMUM_MEMORY=2GB -sSTACK_SIZE=32MB \
 -sEXPORTED_RUNTIME_METHODS=ccall -sEXPORTED_FUNCTIONS=_w_start,_w_init,_w_add,_w_source,_w_step,_malloc,_free -sERROR_ON_UNDEFINED_SYMBOLS=0 -sFILESYSTEM=0 -Wl,--gc-sections -sASSERTIONS=0 --no-entry 2>&1
