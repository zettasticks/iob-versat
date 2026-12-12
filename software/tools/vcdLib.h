//
// This file is a single header VCD library
// Define VCD_LIB_IMPL before including the header file inside a compilation unit.
// Something like:
//
// ...
// #define VCD_LIB_IMPL
// #include "vcdLib.h"
//

// ======================================
//  Header part

#ifndef VCD_LIB_INCLUDED
#define VCD_LIB_INCLUDED

enum VCD_ParserState{
  VCD_ParserState_WAITING_FOR_HEADER,
  
};

typedef struct VCD_ParserRequestTag VCD_ParserRequest;
struct VCD_ParserRequestTag{
  int readOffset;
  int minAmountToRead;
  int minMemoryToAlloc;

  int lastError;
};

typedef struct VCD_ParserTag VCD_Parser;
struct VCD_ParserTag{
};

VCD_ParserRequest VCD_Parser_GetRequest(VCD_Parser* parser);

void VCD_Consume(VCD_Parser* parser,void* memory,int memorySize,void* content,int contentSize);

int VCD_ParserNotDone(VCD_Parser* parser);
const char* VCD_StringFromError(int error);

#endif

// ======================================
// Implementation

#ifdef VCD_LIB_IMPL

VCD_ParserRequest VCD_Parser_GetRequest(VCD_Parser* parser){
}

void VCD_Consume(VCD_Parser* parser,void* memory,int memorySize,void* content,int contentSize){
}

int VCD_ParserDone(VCD_Parser* parser){
  return 1;
}
const char* VCD_StringFromError(int error){
}

#endif

// ======================================
// Testing

#ifdef VCD_TEST_IMPL

// Compile with '  gcc -DVCD_LIB_IMPL -DVCD_TEST_IMPL -x c vcdLib.h  '
// To run the test

#include <stdlib.h>
#include <stdio.h>

#include <unistd.h>
#include <sys/types.h>
#include <sys/stat.h>
#include <fcntl.h>

int main(int argc,const char* argv[]){
  int file = open("test.vcd",O_RDONLY);
  if(file == -1){
    printf("Error opening file\n");
    return -1;
  }

  char buffer[4096];

  VCD_Parser parserInst = {};
  VCD_Parser* parser = &parserInst;
  int anyError = 0;

  while(!VCD_ParserDone(parser)){
    VCD_ParserRequest req = VCD_Parser_GetRequest(parser);

    if(req.lastError){
      const char* error = VCD_StringFromError(req.lastError);
      printf("%s\n",error);
      anyError = 1;
      break;
    }

    void* allocMemory = 0;
    int memoryAllocated = 0;
    ssize_t contentRead = 0;

    if(req.minAmountToRead){
      ssize_t offset = req.readOffset;
      contentRead = read(file,buffer,4096);
      if(contentRead == -1){
        printf("Error reading file content\n");
        break;
      }

      //ssize_

      //ssize_t read(int fd, void *buf, size_t count);
    }
    if(req.minMemoryToAlloc){

    }

    VCD_Consume(parser,allocMemory,memoryAllocated,buffer,contentRead);
  }

  if(anyError){
    return -1;
  }

  return 0;
}
#endif
