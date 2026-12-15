CFLAGS ?= -O2 -Wall
CXXFLAGS ?= -O2 -Wall -std=c++17
OUT ?= .

all: $(OUT)/avprobe $(OUT)/tagprobe $(OUT)/evict

$(OUT)/avprobe: avprobe.c jsonl.h
	$(CC) $(CFLAGS) -o $@ avprobe.c $$(pkg-config --cflags --libs libavformat libavcodec libavutil)

$(OUT)/tagprobe: tagprobe.cpp jsonl.h
	$(CXX) $(CXXFLAGS) -o $@ tagprobe.cpp $$(pkg-config --cflags --libs taglib)

$(OUT)/evict: evict.c jsonl.h
	$(CC) $(CFLAGS) -o $@ evict.c

.PHONY: all
