TRGT = libidrarray.so

default : all

all : $(TRGT)

lib%.so : %.c
	$(CC) -shared -o $@ $^

clean :
	$(RM) *.idr~ $(TRGT) *.o *.s *.ll *.bc -r build/

install : $(TRGT)
	install -d $(PREFIX)/lib
	install libidrarray.so $(PREFIX)/lib

.PHONY : default all clean install
