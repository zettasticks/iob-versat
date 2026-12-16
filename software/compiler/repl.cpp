#include "repl.hpp"

#include "parser.hpp"
#include "declaration.hpp"

#include <unistd.h>

#define PFLUSH(...) printf(__VA_ARGS__); fflush(stdout)

void REPL_Loop(FUDeclaration* topType){
  TEMP_REGION(temp,nullptr);

  auto TokenizeFunction = [](const char* start,const char* end) -> Token{
    Token res = {};
    
    if(start >= end){
      res.type = TokenType_EOF;
    }

    if(IsNil(res)) res |= ParseWhitespace(start,end);

    // Command codes
    if(IsNil(res)){
      if(*start < 32 || *start == 127){
        res.type = TokenType_INVALID;
        res.val = "[ERROR] Detected an ASCII control characters. Only use valid ASCII\n";
      }
    }

    if(IsNil(res)) res |= ParseSymbols(start,end);
    if(IsNil(res)) res |= ParseNumber(start,end);
    if(IsNil(res)) res |= ParseIdentifier(start,end,PARSE_IdentifierOptions_INCLUDE_DASH);

    if(IsNil(res)){
      Assert(false);
    }
    return res;
  };


  PFLUSH("[DONE] Entering REPL mode\n");

  int fd = fileno(stdin);
  bool done = 0;
  bool readError = 0;
  ssize_t maxLineSize = Kilobyte(16);

  char* buffer = (char*) PushBytes(temp,maxLineSize);
  ssize_t readAmount = 0;
  while(!done){
    bool haveFullLine = 0;

    // Read until we get a full line to process ===================================
    while(!haveFullLine){
      ssize_t maxAmountToRead = maxLineSize - readAmount;

      if(maxAmountToRead == 0){
        done = 1;
        fprintf(stderr,"REPL mode reached max command size of 16 KBs. This is most likely a bug. Terminating REPL mode\n");
        break;
      }
        
      ssize_t res = read(fd,&buffer[readAmount],maxAmountToRead);

      if(res == -1){
        if(errno == EAGAIN || errno == EWOULDBLOCK){
          continue;
        } else {
          done = 1;
          fprintf(stderr,"There was an error reading the input. Exiting REPL mode\n");
          break;
        }
      }

      if(res == 0){
        done = 1;
        break; 
      }

      if(res > 0){
        for(int i = 0; i < res; i++){
          if(buffer[readAmount + i] == '\n'){
            haveFullLine = 1;
            break;
          }
        }
      }

      readAmount += res;
    }

    // At this point we might actually have multiple lines inside the buffer ======
    int lineStart = 0;
    int amountOfLinesProcessed = 0;
    for(int i = 0; i < readAmount; i++){
      if(buffer[i] == '\n'){
        int newlineIndex = i;
        int beforeNewline = newlineIndex - 1;
          
        String fullLine = String(&buffer[lineStart],beforeNewline - lineStart + 1);

        // Process full line ==========================================================
        //fprintf(stderr,"GOT: %.*s %d %d\n",UN(fullLine),lineStart,readAmount);
          
        FREE_ARENA(parserArena);
        Parser* parser = StartParsing(TokenizeFunction,fullLine,parserArena);

        Token commandName = parser->ExpectNext(TokenType_IDENTIFIER);

        fprintf(stderr,"CommandName: %.*s\n",UN(commandName.val));
          
        bool found = 0;
        if(commandName.val == "quit" || commandName.val == "q"){
          found = 1;
          PFLUSH("[DONE]\n");
          done = 1;
          break;
        }

        if(commandName.val == "get-size"){
          found = 1;

          Token functionToken = parser->ExpectNext(TokenType_IDENTIFIER);

          struct ValPair{
            Token name;
            Token first;
            Token second;
          };

          auto l = PushList<ValPair>(temp);
            
          while(!parser->Done()){
            Token varName = parser->ExpectNext(TokenType_IDENTIFIER);
            parser->ExpectNext(TOK_TYPE('='));
              
            Token firstNumber = {};
            Token secondNumber = {};
              
            if(parser->IfPeekToken(TOK_TYPE('['))){
              parser->NextToken();
                
              if(parser->IfPeekToken(TokenType_NUMBER)){
                firstNumber = parser->NextToken();
              }
              parser->ExpectNext(TOK_TYPE(','));
              if(parser->IfPeekToken(TokenType_NUMBER)){
                secondNumber = parser->NextToken();
              }
              parser->ExpectNext(TOK_TYPE(']'));
            } else {
              firstNumber = secondNumber = parser->ExpectNext(TokenType_NUMBER);
            }

            ValPair* p = l->PushElem();
            p->name = varName;
            p->first = firstNumber;
            p->second = secondNumber;
          }
          Array<ValPair> values = PushArray(temp,l);

          bool parserGood = Empty(parser->errors);

          if(!parserGood){
            for(String str : parser->errors){
              PFLUSH("[ERROR] %.*s\n",UN(str));
            }
          }

          if(parserGood){
            String functionName = functionToken.val;
              
            COM_FunctionNode* exists = 0;
            LL_Find(topType->funcs,next,exists,it->v.name == functionName);

            if(!exists){
              PFLUSH("[ERROR] Did not find function with name %.*s\n",UN(functionName));
              done = 1;
            }

            if(exists){
              COM_Function f = exists->v;

              // Set environment ============================================================
              struct ParamInfo{
                COM_FuncParam p;
                SYM_Expr minVal;
                SYM_Expr maxVal;
                bool defined;
              };
              auto l = PushList<ParamInfo>(temp);
              for(COM_FuncParam p : f.params){
                if(p.type != COM_ArgType_ADDR){
                  ParamInfo* info = l->PushElem();
                  info->p = p;
                }
              }
              Array<ParamInfo> validParams = PushArray(temp,l);

              // Check if we have proper values to proceed ==================================
              bool error = 0;
              for(ValPair val : values){
                String name = val.name.val;

                for(ParamInfo& info : validParams){
                  if(info.p.name == name){
                    info.defined = 1;
                    info.minVal = SYM_Parse(val.first.val);
                    info.maxVal = SYM_Parse(val.second.val);

                    if(IsNil(info.minVal)){
                      PFLUSH("[ERROR] Size value must be a decimal number: '%.*s'\n",UN(val.first.val));
                      error = 1;
                    }
                    if(IsNil(info.minVal)){
                      PFLUSH("[ERROR] Size value must be a decimal number: '%.*s'\n",UN(val.second.val));
                      error = 1;
                    }

                    Assert(SYM_Equal(info.minVal,info.maxVal)); // We are not handling ranges for now.
                  }
                }
              }

              for(ParamInfo info : validParams){
                if(!info.defined){
                  PFLUSH("[ERROR] Missing value for paramater '%.*s' of function '%.*s\n",UN(info.p.name),UN(functionName));
                  error = 1;
                }
              }

              if(!error){
                auto l = PushList<SYM_Pair>(temp);
                for(ParamInfo info : validParams){
                  SYM_Pair* p = l->PushElem();

                  p->name = info.p.name;
                  p->val = info.minVal;
                }
                Array<SYM_Pair> packedValues = PushArray(temp,l);

                bool fits = 1;
                int fitMemory = 0;
                int unfitExtraMem = 0;
                for(COM_Stmt* stmt = f.stmts; !error && stmt; stmt = stmt->next){
                  if(stmt->type == COM_StmtType_ADDR_GEN){
                    AddressAccess* access = stmt->asAddr.access.access;
                    
                    SYM_EvaluateResult val = SYM_ConstantEvaluate(stmt->asAddr.maxMemoryBitSize);
                    if(val.Error()){
                      PFLUSH("[ERROR] Memory is not fully defined and depends on parameters. Cannot proceed\n");
                      error = 1;
                      break;
                    }
                    int maxMemoryByteSize = (1 << val.result) / 2; // Divided by two because of pingpong

                    AddressAccess* singleLoop = ConvertAccessTo1External(access,temp);
                    AddressAccess* doubleLoop = singleLoop; //ConvertAccessTo2External(access,temp);

                    SYM_Expr maxSingle = GetLoopLinearSumTotalSize(singleLoop->internal);
                    SYM_Expr maxDouble = GetLoopLinearSumTotalSize(doubleLoop->internal);
                    //SYM_Expr maxInternal = GetLoopLinearSumTotalSize(access->internal);
                    //SYM_Expr maxExternal = GetLoopLinearSumTotalSize(access->external);

                    SYM_EvaluateResult valSingle = SYM_ConstantEvaluate(maxSingle,packedValues);
                    SYM_EvaluateResult valDouble = SYM_ConstantEvaluate(maxDouble,packedValues);
                    //SYM_EvaluateResult valInternal = SYM_ConstantEvaluate(maxInternal,packedValues);
                    //SYM_EvaluateResult valExternal = SYM_ConstantEvaluate(maxExternal,packedValues);
                      
                    int trueSize = INT_MAX;
                    if(!valSingle.Error()) trueSize = MIN(trueSize,valSingle.result);
                    if(!valDouble.Error()) trueSize = MIN(trueSize,valDouble.result);

                    if(trueSize == INT_MAX){
                      PFLUSH("[ERROR] Memory size calculations had an unexpected error and had to terminate\n");
                      error = 1;
                      break;
                    }

                    // NOTE: We are calculating in amount of units but now we need byte size.
                    // TODO-4
                    int trueByteSize = trueSize * 4;

                    if(trueByteSize < maxMemoryByteSize){
                      fitMemory = MAX(fitMemory,trueByteSize);
                    } else {
                      fits = 0;
                      unfitExtraMem = MAX(unfitExtraMem,trueByteSize - maxMemoryByteSize);
                    }
                  }
                }

                if(fits){
                  PFLUSH("[DONE] FIT TOTAL_MEM:%d\n",fitMemory);
                } else {
                  PFLUSH("[DONE] UNFIT EXTRA_MEM:%d\n",unfitExtraMem);
                }
              }
            }
          }
        }

        if(!found){
          PFLUSH("[ERROR] Command not found. Ignoring\n");
        }

        // Next loop ==================================================================
        lineStart = newlineIndex + 1;
        amountOfLinesProcessed += 1;
      }
    }

    // Before looping need to save any leftover ===================================
    int lastLineStart = lineStart;
    int amountLeftover = readAmount - lastLineStart;

    if(amountLeftover > 0){
      memmove(buffer,&buffer[lastLineStart],amountLeftover);
      readAmount = amountLeftover;
    } else {
      readAmount = 0;
    }
  }
}

#undef PFLUSH
