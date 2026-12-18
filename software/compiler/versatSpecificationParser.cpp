#include "versatSpecificationParser.hpp"

#include "accelerator.hpp"
#include "debug.hpp"
#include "declaration.hpp"
#include "globals.hpp"
#include "symbolic.hpp"
#include "templateEngine.hpp"
#include "utils.hpp"
#include "userConfigs.hpp"

#include "parser.hpp"

#include "compiler.hpp"

// ======================================
// Constants

readonly SP_Node SP_Node_Nil = {};

// ======================================
// Type

bool IsNil(SP_Node* node){
  bool res = (node == nullptr || node->type == SP_Type_NIL);
  return res;
}

bool SP_Type_IsLoop(SP_Type in){
  bool res = (in == SP_Type_GEN_LOOP ||
              in == SP_Type_FOR_LOOP);
  return res;
}

bool SP_Type_IsOperation(SP_Type in){
  bool res = (SP_Type_IsExpr(in) && SP_Type_OpCount(in) > 0);
  return res;
}

SP_Node* SP_PushNode(Arena* out,SP_Type type,Token token,SP_Node* childs){
  SP_Node* node = PushStruct<SP_Node>(out);
  node->type = type;
  node->token = token;
  node->childs = childs;
  return node;
}

String SP_Repr(SP_Node* top,Arena* out){
  TEMP_REGION(temp,out);

  auto b = StartString(temp);

  auto Recurse = [b](auto Recurse,SP_Node* node,int level) -> void {
    if(!node){
      return;
    }

    String name = SP_Type_Name(node->type);
    b->PushSpaces(level * 2);

    b->PushString("T: %.*s ",UN(name));
    if(!Empty(node->token.val)){
      b->PushString("%.*s",UN(node->token.val));
    }
    b->PushString("\n");

    for(SP_Node* ptr = node->childs; ptr; ptr = ptr->next){
      Recurse(Recurse,ptr,level + 1);
    }
  };

  Recurse(Recurse,top,0);
  String res = PushString(out,b);

  return res;
}

SP_Node* SP_ParseExpression(Parser* parser,Arena* out,int bindingPower){
  TEMP_REGION(temp,out);

  SP_Node* bottomUnary = nullptr;
  SP_Node* topUnary = nullptr;
  
  // Parse unaries that can repeat ==============================================
  while(!parser->Done()){
    SP_Node* parsed = nullptr;
    if(!parsed && parser->IfNextToken('~')){
      parsed = PushStruct<SP_Node>(out);
      parsed->type = SP_Type_NOT;
    }
    if(!parsed && parser->IfNextToken('-')){
      parsed = PushStruct<SP_Node>(out);
      parsed->type = SP_Type_SUB;
    }

    if(parsed && !topUnary){
      bottomUnary = parsed;
      topUnary = parsed;
      continue;
    }

    if(parsed){
      parsed->childs = topUnary;
      continue;
    }

    break;
  }

  // Parse atom =================================================================
  SP_Node* atom = nullptr;
  Token peek = parser->PeekToken();

  if(peek.type == '('){
    parser->ExpectNext('(');

    atom = SP_ParseExpression(parser,out,99);

    parser->ExpectNext(')');
  } else if(peek.type == TokenType_NUMBER){
    Token number = parser->ExpectNext(TokenType_NUMBER);
    atom = SP_PushNode(out,SP_Type_LITERAL,number,0);
  } else if(peek.type == TokenType_IDENTIFIER){
    Token name = parser->ExpectNext(TokenType_IDENTIFIER);

    SP_Node* var = 0;
    if(parser->IfNextToken('(')){
      SP_Node* argHead = 0;
      SP_Node* argTail = 0;

      while(!parser->Done()){
        if(parser->IfPeekToken(')')){
          break;
        }

        SP_Node* arg = SP_ParseExpression(parser,out,99);
        SP_Append(argHead,argTail,arg);

        if(parser->IfNextToken(',')){
          continue;
        }
        
        break;
      }

      parser->ExpectNext(')');
      var = SP_PushNode(out,SP_Type_FUNC_CALL,name,argHead);
   } else {
      var = SP_PushNode(out,SP_Type_VAR,name,0);
    }

    while(!parser->Done()){
      if(parser->IfNextToken('.')){
        Token access = parser->ExpectNext(TokenType_IDENTIFIER);

        if(parser->IfNextToken('(')){
          SP_Node* argHead = 0;
          SP_Node* argTail = 0;

          while(!parser->Done()){
            if(parser->IfPeekToken(')')){
              break;
            }

            SP_Node* arg = SP_ParseExpression(parser,out,99);
            SP_Append(argHead,argTail,arg);

            if(parser->IfNextToken(',')){
              continue;
            }
        
            break;
          }

          SP_Node* nameNode = SP_PushNode(out,SP_Type_VAR,name,0);
          nameNode->next = argHead;

          parser->ExpectNext(')');
          var = SP_PushNode(out,SP_Type_FUNC_CALL,access,nameNode);
        } else {
          var = SP_PushNode(out,SP_Type_HIER_ACCESS,access,var);
        }

        continue;
      }
    
      if(parser->IfNextToken('[')){
        SP_Node* range = SP_ParseExpression(parser,out);

        var->next = range;
        var = SP_PushNode(out,SP_Type_ARRAY_ACCESS,{},var);

        parser->ExpectNext(']');

        continue;
      }

      break;
    }

    if(parser->IfNextToken(':')){
      SP_Node* port = SP_ParseRange(parser,out);
    
      var->next = port;
      var = SP_PushNode(out,SP_Type_PORT_ACCESS,{},var);
    }
    
    atom = var;
  } else {
    // TODO: Better error reporting
    parser->ReportUnexpectedToken(parser->NextToken(),{});
  }

  if(topUnary){
    bottomUnary->childs = atom;
    atom = topUnary;
  }

  if(parser->IfNextToken(TokenType_DELAY_START)){
    SP_Node* delay = SP_ParseRange(parser,out);
    
    SP_Node* access = SP_PushNode(out,SP_Type_DELAY_ACCESS,{},atom);
    atom = access;

    parser->ExpectNext(TokenType_DELAY_END);
  }

  if(parser->IfNextToken(TokenType_DOUBLE_DOT)){
    atom->next = SP_ParseExpression(parser,out,99);

    SP_Node* range = SP_PushNode(out,SP_Type_RANGE,{},atom);
    atom = range;
  }

  struct OpInfo{
    TokenType type;
    int bindingPower;
    SP_Type op;
  };

  // TODO: This should be outside the function itself.
  auto infos = PushArray<OpInfo>(temp,11);

  // TODO: Need to double check binding power
  infos[0] = {TOK_TYPE('&'),0,SP_Type_AND};
  infos[1] = {TOK_TYPE('|'),0,SP_Type_OR};
  infos[2] = {TOK_TYPE('^'),0,SP_Type_XOR};

  infos[3] = {TokenType_ROTATE_LEFT,1,SP_Type_RHL};
  infos[4] = {TokenType_ROTATE_RIGHT,1,SP_Type_RHR};
  infos[5] = {TokenType_SHIFT_LEFT,1,SP_Type_SHL};
  infos[6] = {TokenType_SHIFT_RIGHT,1,SP_Type_SHR};

  infos[7] = {TOK_TYPE('*'),2,SP_Type_MUL};
  infos[8] = {TOK_TYPE('/'),2,SP_Type_DIV};

  infos[9] = {TOK_TYPE('+'),3,SP_Type_ADD};
  infos[10] = {TOK_TYPE('-'),3,SP_Type_SUB};
  
  // Parse binary ops.
  while(!parser->Done()){
    Token peek = parser->PeekToken();

    bool continueOuter = false;
    for(OpInfo info : infos){
      if(peek.type == info.type){
        if(info.bindingPower < bindingPower){
          parser->NextToken();

          SP_Node* right = SP_ParseExpression(parser,out,info.bindingPower);
          atom->next = right;
      
          atom = SP_PushNode(out,info.op,{},atom);
          continueOuter = true;
          break;
        }
      }
    }

    if(continueOuter){
      continue;
    }

    break;
  }

  return atom;
}

SP_Node* SP_ParseRange(Parser* parser,Arena* out){
  SP_Node* res = SP_ParseExpression(parser,out);
  return res;
}

SP_Node* SP_ParseVar(Parser* parser,Arena* out){
  Token name = parser->ExpectNext(TokenType_IDENTIFIER);

  SP_Node* var = SP_PushNode(out,SP_Type_VAR,name,0);

  while(parser->IfNextToken('.')){
    Token access = parser->ExpectNext(TokenType_IDENTIFIER);
    
    var = SP_PushNode(out,SP_Type_HIER_ACCESS,access,var);
  }

  while(parser->IfNextToken('[')){
    SP_Node* range = SP_ParseRange(parser,out);

    var->next = range;
    var = SP_PushNode(out,SP_Type_ARRAY_ACCESS,{},var);

    parser->ExpectNext(']');
  }

  if(parser->IfNextToken(TokenType_DELAY_START)){
    SP_Node* delay = SP_ParseRange(parser,out);
    
    var->next = delay;
    var = SP_PushNode(out,SP_Type_DELAY_ACCESS,{},var);

    parser->ExpectNext(TokenType_DELAY_END);
  }

  if(parser->IfNextToken(':')){
    SP_Node* port = SP_ParseRange(parser,out);
    
    var->next = port;
    var = SP_PushNode(out,SP_Type_PORT_ACCESS,{},var);
  }

  return var;
}

SP_Node* SP_ParseVarDeclaration(Parser* parser,Arena* out){
  Token name = parser->ExpectNext(TokenType_IDENTIFIER);

  SP_Node* var = SP_PushNode(out,SP_Type_VAR_DECL,name,0);
  
  while(parser->IfNextToken('[')){
    SP_Node* range = SP_ParseRange(parser,out);

    var->next = range;
    var = SP_PushNode(out,SP_Type_ARRAY_ACCESS,{},var);
    
    parser->ExpectNext(']');
  }

  return var;
}

SP_Node* SP_ParseModuleInputDeclaration(Parser* parser,Arena* out){
  parser->ExpectNext('(');

  SP_Node* head = 0;
  SP_Node* tail = 0;
  
  while(!parser->Done()){
    if(parser->IfPeekToken(')')){
      break;
    }

    SP_Node* var = SP_ParseVarDeclaration(parser,out);
    SP_Append(head,tail,var);
    
    if(parser->IfNextToken(',')){
      continue;
    } else {
      break;
    }
  }

  parser->ExpectNext(')');

  SP_Node* res = SP_PushNode(out,SP_Type_MODULE_INPUTS,{},head);
  return res;
}

SP_Node* SP_ParseInstanceDeclaration(Parser* parser,Arena* out){
  SP_Node* head = 0;
  SP_Node* tail = 0;

  bool isShareGroup = 0;
  while(1){
    Token peek = parser->PeekToken();
    
    SP_Node* mod = 0;
    if(peek.type == TokenType_KEYWORD_DEBUG){
      parser->NextToken();
      mod = SP_PushNode(out,SP_Type_MODIFIER_DEBUG,{},0);
    }
    if(peek.type == TokenType_KEYWORD_STATIC){
      parser->NextToken();
      mod = SP_PushNode(out,SP_Type_MODIFIER_STATIC,{},0);
    }
    if(peek.type == TokenType_KEYWORD_SHARE){
      parser->NextToken();
      parser->ExpectNext('(');
      parser->ExpectNext(TokenType_KEYWORD_CONFIG);
      parser->ExpectNext(')');

      isShareGroup = 1;
    }

    if(mod){
      SP_Append(head,tail,mod);
      continue;
    }

    break;
  }

  Token typeName = parser->ExpectNext(TokenType_IDENTIFIER);

  if(parser->IfNextToken('#')){
    parser->ExpectNext('(');
    while(!parser->Done()){
      if(parser->IfPeekToken(')')){
        break;
      }

      parser->ExpectNext('.');
      Token parameterName = parser->ExpectNext(TokenType_IDENTIFIER);
      parser->ExpectNext('(');
      SP_Node* expr = SP_ParseExpression(parser,out);
      parser->ExpectNext(')');

      SP_Node* param = SP_PushNode(out,SP_Type_PARAM,parameterName,expr);
      SP_Append(head,tail,param);

      if(parser->IfNextToken(',')){
        continue;
      } else {
        break;
      }
    }

    parser->ExpectNext(')');
  }

  if(isShareGroup){
    SP_Node* shareHead = 0;
    SP_Node* shareTail = 0;

    if(parser->IfNextToken('(')){
      while(!parser->Done()){
        if(parser->IfPeekToken(')')){
          break;
        }

        Token name = parser->ExpectNext(TokenType_IDENTIFIER);
        SP_Node* node = SP_PushNode(out,SP_Type_VAR,name,0);
        SP_Append(shareHead,shareTail,node);

        if(parser->IfNextToken(',')){
          continue;
        } else {
          break;
        }
      }
      parser->ExpectNext(')');

      SP_Node* mod = SP_PushNode(out,SP_Type_MODIFIER_SHARE,{},shareHead);
      SP_Append(head,tail,mod);
    }

    parser->ExpectNext('{');

    while(!parser->Done()){
      if(parser->IfPeekToken('}')){
        break;
      }
    
      SP_Node* varDecl = SP_ParseVarDeclaration(parser,out);
      SP_Append(head,tail,varDecl);

      parser->ExpectNext(';');
    }

    parser->ExpectNext('}');
  } else {
    SP_Node* decl = SP_ParseVarDeclaration(parser,out);
    SP_Append(head,tail,decl);

    parser->ExpectNext(';');
  }

  SP_Node* res = SP_PushNode(out,SP_Type_VAR_DECL,typeName,head);
  return res;
}

SP_Node* SP_ParseVarGroup(Parser* parser,Arena* out){
  SP_Node* varHead = 0;
  SP_Node* varTail = 0;

  if(parser->IfNextToken('{')){
    while(!parser->Done()){
      if(parser->IfPeekToken('}')){
        break;
      }
      
      SP_Node* var = SP_ParseVar(parser,out);
      SP_Append(varHead,varTail,var);

      if(parser->IfNextToken(',')){
        continue;
      }

      break;
    }
    parser->ExpectNext('}');
  } else {
    varHead = SP_ParseVar(parser,out);
  }

  SP_Node* varGroup = SP_PushNode(out,SP_Type_VAR_GROUP,{},varHead);
  return varGroup;
}

SP_Node* SP_ParseConnection(Parser* parser,Arena* out){
  SP_Node* res = 0;

  if(parser->IfNextToken(TokenType_KEYWORD_FOR)){
    Token loopVar = parser->ExpectNext(TokenType_IDENTIFIER);

    SP_Node* range = SP_ParseRange(parser,out);

    parser->ExpectNext('{');

    SP_Node* conHead = 0;
    SP_Node* conTail = 0;
    
    while(!parser->Done()){
      if(parser->IfPeekToken('}')){
        break;
      }

      SP_Node* node = SP_ParseConnection(parser,out);
      SP_Append(conHead,conTail,node);
    }

    parser->ExpectNext('}');
    
    range->next = conHead;

    res = SP_PushNode(out,SP_Type_FOR_LOOP,loopVar,range);
  } else {
    SP_Node* outPart = SP_ParseVarGroup(parser,out);
    
    SP_Type type = SP_Type_NIL;
    if(parser->IfNextToken('=')){
      type = SP_Type_EQUALITY;
    } else if(parser->IfNextToken(TokenType_ARROW)){
      type = SP_Type_CONNECTION;
    } else {
      parser->ReportUnexpectedToken(parser->NextToken(),{TOK_TYPE('='),TokenType_ARROW});
    }

    SP_Node* inPart = {};

    if(type == SP_Type_EQUALITY){
      inPart = SP_ParseExpression(parser,out);
    } else {
      inPart = SP_ParseVarGroup(parser,out);
    }
    parser->ExpectNext(';');

    outPart->next = inPart;
    res = SP_PushNode(out,type,{},outPart);
  }

  return res;
}

SP_Node* SP_ParseConfigStatements(Parser* parser,Arena* out){
  SP_Node* stmtsHead = 0;
  SP_Node* stmtsTail = 0;
  
  parser->ExpectNext('{');

  while(!parser->Done()){
    if(parser->IfPeekToken('}')){
      break;
    }

    bool found = false;
    bool isVar = false;
    bool isFor = false;
    bool isGen = false;
    if(!found && parser->IfNextToken(TokenType_KEYWORD_GEN)){
      found = 1;
      isGen = 1;
    }
    if(!isFor && parser->IfNextToken(TokenType_KEYWORD_FOR)){
      found = 1;
      isFor = 1;
    }
    if(!isFor && parser->IfNextToken(TokenType_KEYWORD_VAR)){
      found = 1;
      isVar = 1;
    }

    if(found && (isFor || isGen)){
      Token loopVariable = parser->ExpectNext(TokenType_IDENTIFIER);

      // TODO: Not being set, need to figure out how to proceed for this case
      SP_Node* range = SP_ParseRange(parser,out);
      SP_Node* childs = SP_ParseConfigStatements(parser,out);

      SP_Type type = {};
      if(isGen){
        type = SP_Type_GEN_LOOP;
      } else {
        type = SP_Type_FOR_LOOP;
      }

      range->next = childs;
      SP_Node* loopNode = SP_PushNode(out,type,loopVariable,range);
      SP_Append(stmtsHead,stmtsTail,loopNode);
    }

    if(found && isVar){
      Token varName = parser->ExpectNext(TokenType_IDENTIFIER);
      parser->ExpectNext(TOK_TYPE('='));
      
      SP_Node* expr = SP_ParseExpression(parser,out);

      parser->ExpectNext(';');
      
      SP_Node* varNode = SP_PushNode(out,SP_Type_FUNC_VAR,varName,expr);
      SP_Append(stmtsHead,stmtsTail,varNode);
    }

    if(!found){
      SP_Node* lhs = SP_ParseExpression(parser,out);

      SP_Type type = {};
      if(parser->IfNextToken('=')){
        SP_Node* rhs = SP_ParseExpression(parser,out);
        lhs->next = rhs;
        parser->ExpectNext(';');
        type = SP_Type_EQUALITY;
      } else if(parser->IfNextToken(';')){
        type = SP_Type_FUNC_CALL;
      }

      SP_Node* stmt = SP_PushNode(out,type,{},lhs);
      SP_Append(stmtsHead,stmtsTail,stmt);
    }
  }
  parser->ExpectNext('}');

  SP_Node* res = SP_PushNode(out,SP_Type_STMT_LIST,{},stmtsHead);

  return res;
}

SP_Node* SP_ParseConfigFunction(Parser* parser,Arena* out){
  TEMP_REGION(temp,out);

  SP_Node* head = 0;
  SP_Node* tail = 0;

  SP_Type type = SP_Type_NIL;
  if(parser->IfNextToken(TokenType_KEYWORD_CONFIG)){
    type = SP_Type_FUNC_CONFIG;
  } else if(parser->IfNextToken(TokenType_KEYWORD_MEM)){
    type = SP_Type_FUNC_MEM;
  } else if(parser->IfNextToken(TokenType_KEYWORD_STATE)){
    type = SP_Type_FUNC_STATE;
  }

  if(type == SP_Type_NIL){
    return &SP_Node_Nil;
  }

  while(!parser->Done()){
    if(parser->IfNextToken(TokenType_KEYWORD_DEBUG)){
      SP_Node* mod = SP_PushNode(out,SP_Type_MODIFIER_DEBUG,{},0);
      SP_Append(head,tail,mod);
      continue;
    } else if(parser->IfNextToken(TokenType_KEYWORD_SIM)){
      SP_Node* mod = SP_PushNode(out,SP_Type_MODIFIER_SIM,{},0);
      SP_Append(head,tail,mod);
      continue;
    }
    
    break;
  }

  Token funcName = parser->ExpectNext(TokenType_IDENTIFIER);

  // Parse function inputs ======================================================
  bool isInherit = 0;
  if(parser->IfNextToken('=')){
    bool found = 0;
    if(!found && parser->IfNextToken(TokenType_KEYWORD_INHERIT)){
      SP_Node* atom = SP_ParseExpression(parser,out);
      SP_Node* node = SP_PushNode(out,SP_Type_INHERIT,{},atom);
      SP_Append(head,tail,node);

      isInherit = 1;
      found = 1;
    }

    if(found){
      parser->ExpectNext(';');
    }

    if(!found){
      parser->ReportError("Expected a keyword");
    }
  }

  if(!isInherit){
    parser->ExpectNext('(');
  
    while(!parser->Done()){
      if(parser->IfPeekToken(')')){
        break;
      }

      Token name = parser->ExpectNext(TokenType_IDENTIFIER);

      SP_Node* arraySize = 0;
      if(parser->IfNextToken('[')){
        arraySize = SP_ParseExpression(parser,out);
        parser->ExpectNext(']');
      }

      SP_Type type = SP_Type_FUNC_TYPE_NONE;
      if(parser->IfNextToken(':')){
        Token typeName = parser->ExpectNext(TokenType_IDENTIFIER);
        
        if(typeName.val == "Buffer"){
          type = SP_Type_FUNC_TYPE_BUFFER;
        }
        if(typeName.val == "Dyn"){
          type = SP_Type_FUNC_TYPE_DYN;
        }
        if(typeName.val == "Fixed"){
          type = SP_Type_FUNC_TYPE_FIXED;
        }
      }

      SP_Node* var = SP_PushNode(out,type,name,arraySize);
      SP_Append(head,tail,var);
    
      if(parser->IfNextToken(',')){
        continue;
      } else {
        break;
      }
    }

    parser->ExpectNext(')');
  }

  if(!isInherit){
    SP_Node* configs = SP_ParseConfigStatements(parser,out);
    SP_Append(head,tail,configs);
  }  

  SP_Node* func = SP_PushNode(out,type,funcName,head);

  return func;
}

SP_Node* SP_ParseModuleDef(Parser* parser,Arena* out){
  parser->ExpectNext(TokenType_KEYWORD_MODULE);

  Token name = parser->ExpectNext(TokenType_IDENTIFIER);

  SP_Node* head = 0;
  SP_Node* tail = 0;

  if(parser->IfNextToken('#')){
    parser->ExpectNext('(');
    
    while(!parser->Done()){
      if(parser->IfPeekToken(')')){
        break;
      }

      Token name = parser->ExpectNext(TokenType_IDENTIFIER);

      SP_Node* defaultVal = nullptr;
      if(parser->IfNextToken('=')){
        defaultVal = SP_ParseExpression(parser,out);
      }  

      SP_Node* param = SP_PushNode(out,SP_Type_PARAM_DECL,name,defaultVal);
      SP_Append(head,tail,param);
      
      if(parser->IfNextToken(',')){
        continue;
      } else {
        break;
      }
    }

    parser->ExpectNext(')');
  }

  parser->ExpectNext('(');
  
  while(!parser->Done()){
    if(parser->IfPeekToken(')')){
      break;
    }

    SP_Node* var = SP_ParseVarDeclaration(parser,out);
    var->type = SP_Type_INPUT_DECL;
    SP_Append(head,tail,var);
    
    if(parser->IfNextToken(',')){
      continue;
    } else {
      break;
    }
  }

  parser->ExpectNext(')');

  if(parser->IfNextToken(TokenType_ARROW)){
    parser->ExpectNext(TokenType_NUMBER);
  }

  parser->ExpectNext('{');
  int state = 0;
  while(!parser->Done()){
    // TODO: We currently ignore hashtag since we can just check the start of functions
    parser->IfNextToken(TokenType_DOUBLE_HASHTAG);

    if(parser->IfPeekToken('}')){
      break;
    }

    if(state == 0){
      if(parser->IfNextToken('#')){
        state = 1;
        continue;
      }

      // Parse variable declarations only ===========================================
      SP_Node* var = SP_ParseInstanceDeclaration(parser,out);
      SP_Append(head,tail,var);
    } else {
      // Parser connections and function definitions ================================
      
      // TODO: We currently ignore hashtag since we can just check the start of functions
      parser->IfNextToken(TokenType_DOUBLE_HASHTAG);
      
      Token peek = parser->PeekToken(0);
      bool isFunction = 0;
      if(peek.type == TokenType_KEYWORD_CONFIG ||
         peek.type == TokenType_KEYWORD_STATE ||
         peek.type == TokenType_KEYWORD_MEM){
        isFunction = 1;
      }

      SP_Node* node = 0;
      if(isFunction){
        node = SP_ParseConfigFunction(parser,out);
      } else {
        node = SP_ParseConnection(parser,out);
      }

      SP_Append(head,tail,node);
    }
  }

  parser->ExpectNext('}');

  SP_Node* res = SP_PushNode(out,SP_Type_MODULE_DECL,name,head);
  return res;
}

// ======================================
// Parsing

SP_Node* SP_ParseSpec(String content,Arena* out){
  TEMP_REGION(temp,out);

  auto TokenizeFunction = [](const char* start,const char* end) -> Token{
    Token res = {};
    res |= ParseWhitespace(start,end);
    res |= ParseComments(start,end);

    res |= ParseMultiSymbol(start,end,">><",TokenType_ROTATE_RIGHT);
    res |= ParseMultiSymbol(start,end,"><<",TokenType_ROTATE_LEFT);

    res |= ParseMultiSymbol(start,end,"..",TokenType_DOUBLE_DOT);
    res |= ParseMultiSymbol(start,end,"##",TokenType_DOUBLE_HASHTAG);
    res |= ParseMultiSymbol(start,end,"->",TokenType_ARROW);
    res |= ParseMultiSymbol(start,end,">>",TokenType_SHIFT_RIGHT);
    res |= ParseMultiSymbol(start,end,"<<",TokenType_SHIFT_LEFT);
    res |= ParseMultiSymbol(start,end,"^=",TokenType_XOR_EQUAL);
    res |= ParseMultiSymbol(start,end,"{{",TokenType_DELAY_START);
    res |= ParseMultiSymbol(start,end,"}}",TokenType_DELAY_END);

    res |= ParseSymbols(start,end);
    res |= ParseNumber(start,end);

    res |= ParseIdentifier(start,end);

    if(res.type == TokenType_IDENTIFIER){
      String id = res.val;
      
      TokenType type = TokenType_NIL;

      if(id == "module")     type = TokenType_KEYWORD_MODULE;
      if(id == "merge")      type = TokenType_KEYWORD_MERGE;
      if(id == "share")      type = TokenType_KEYWORD_SHARE;
      if(id == "static")     type = TokenType_KEYWORD_STATIC;
      if(id == "debug")      type = TokenType_KEYWORD_DEBUG;
      if(id == "sim")        type = TokenType_KEYWORD_SIM;
      if(id == "config")     type = TokenType_KEYWORD_CONFIG;
      if(id == "state")      type = TokenType_KEYWORD_STATE;
      if(id == "mem")        type = TokenType_KEYWORD_MEM;
      if(id == "gen")        type = TokenType_KEYWORD_GEN;
      if(id == "for")        type = TokenType_KEYWORD_FOR;
      if(id == "var")        type = TokenType_KEYWORD_VAR;
      if(id == "inherit")    type = TokenType_KEYWORD_INHERIT;

      if(type != TokenType_NIL){
        res.type = type;
      }
    }

    return res;
  };

  FREE_ARENA(parseArena);
  Parser* parser = StartParsing(TokenizeFunction,content,parseArena,{});
  parser->debug = 0;

  SP_Node *modulesHead = 0,*modulesTail = 0;
  while(!parser->Done()){
    Token tok = parser->PeekToken();

    SP_Node* node = 0;
    if(tok.type == TokenType_KEYWORD_MODULE){
      node = SP_ParseModuleDef(parser,out);
    } else if(tok.type == TokenType_KEYWORD_MERGE){
      parser->Advance(tok);
      Token name = parser->NextToken();

      SP_Node* head = 0;
      SP_Node* tail = 0;

      if(parser->IfNextToken('#')){
        parser->ExpectNext('(');
    
        while(!parser->Done()){
          if(parser->IfPeekToken(')')){
            break;
          }

          Token name = parser->ExpectNext(TokenType_IDENTIFIER);

          SP_Node* defaultVal = nullptr;
          if(parser->IfNextToken('=')){
            defaultVal = SP_ParseExpression(parser,out);
          }  

          SP_Node* param = SP_PushNode(out,SP_Type_PARAM_DECL,name,defaultVal);
          SP_Append(head,tail,param);
      
          if(parser->IfNextToken(',')){
            continue;
          } else {
            break;
          }
        }

        parser->ExpectNext(')');
      }

      Token peek = parser->PeekToken();

      if(peek.type == TOK_TYPE('=')){
        parser->Advance(peek);

        SP_Node* typeHead = 0;
        SP_Node* typeTail = 0;

        while(!parser->Done()){
          Token type = parser->NextToken();

          SP_Node* node = SP_PushNode(out,SP_Type_VAR_DECL,type,0);
          LL_Append(typeHead,typeTail,next,node);

          if(parser->IfNextToken('|')){
            continue;
          } else {
            break;
          }
        }

        parser->ExpectNext(';');

        node = SP_PushNode(out,SP_Type_MERGE_DECL,name,typeHead);
      } else if(peek.type == TOK_TYPE('(')){
        parser->Advance(peek);
        parser->ExpectNext(')');

        parser->ExpectNext('{');
        int state = 0;
        while(!parser->Done()){
          if(parser->IfPeekToken('}')){
            break;
          }

          Token peek = parser->PeekToken(0);
          bool isFunction = 0;
          if(peek.type == TokenType_KEYWORD_CONFIG ||
             peek.type == TokenType_KEYWORD_STATE ||
             peek.type == TokenType_KEYWORD_MEM){
            isFunction = 1;
          }

          SP_Node* node = 0;
          if(isFunction){
            node = SP_ParseConfigFunction(parser,out);
          } else {
            Token typeName = parser->ExpectNext(TokenType_IDENTIFIER);

            SP_Node* paramHead = 0;
            SP_Node* paramTail = 0;

            if(parser->IfNextToken('#')){
              parser->ExpectNext('(');
              while(!parser->Done()){
                if(parser->IfPeekToken(')')){
                  break;
                }

                parser->ExpectNext('.');
                Token parameterName = parser->ExpectNext(TokenType_IDENTIFIER);
                parser->ExpectNext('(');
                SP_Node* expr = SP_ParseExpression(parser,out);
                parser->ExpectNext(')');

                SP_Node* param = SP_PushNode(out,SP_Type_PARAM,parameterName,expr);
                SP_Append(paramHead,paramTail,param);

                if(parser->IfNextToken(',')){
                  continue;
                } else {
                  break;
                }
              }

              parser->ExpectNext(')');
            }

            Token name = parser->ExpectNext(TokenType_IDENTIFIER);

            SP_Node* nameNode = SP_PushNode(out,SP_Type_VAR,name,0);
            SP_Append(paramHead,paramTail,nameNode);
             
            node = SP_PushNode(out,SP_Type_VAR_DECL,typeName,paramHead);

            parser->ExpectNext(';');
          }

          LL_Append(head,tail,next,node);
        }

        parser->ExpectNext('}');

        node = SP_PushNode(out,SP_Type_MERGE_DECL,name,head);
      } else {
        parser->ReportUnexpectedToken(peek,{TOK_TYPE('='),TOK_TYPE('(')});
        parser->Advance(peek);
      }
    } else {
      parser->ReportUnexpectedToken(tok,{TokenType_KEYWORD_MODULE,TokenType_KEYWORD_MERGE});
      parser->Synch({TokenType_KEYWORD_MODULE,TokenType_KEYWORD_MERGE});
    }

    LL_Append(modulesHead,modulesTail,next,node);
  }

  if(!Empty(parser->errors)){
    for(String str : parser->errors){
      printf("%.*s\n",UN(str));
    }

    return &SP_Node_Nil;
  }

  SP_Node* top = PushStruct<SP_Node>(out);
  top->type = SP_Type_TOP;
  top->childs = modulesHead;

  return top;
}

// ======================================
// Helpers

SP_NodeList SP_Flatten(SP_Node* top,Arena* out){
  SP_NodeNode* head = 0;
  SP_NodeNode* tail = 0;
  
  auto Recurse = [&](auto Recurse,SP_Node* node) -> void{
    if(!node){
      return;
    }

    SP_NodeNode* toAdd = PushStruct<SP_NodeNode>(out);
    toAdd->node = node;
    LL_Append(head,tail,next,toAdd);

    for(SP_Node* ptr = node->childs; ptr; ptr = ptr->next){
      Recurse(Recurse,ptr);
    }
  };

  Recurse(Recurse,top);
  
  return {.head = head,.tail = tail};
}

SP_Node* SP_GetRangeExpression(SP_Node* node){
  SP_Node* expr = &SP_Node_Nil;

  if(node && node->type == SP_Type_ARRAY_ACCESS){
    expr = node->childs->next;
  }
  if(node && node->type == SP_Type_DELAY_ACCESS){
    expr = node->childs->next;
  }
  if(node && node->type == SP_Type_PORT_ACCESS){
    expr = node->childs->next;
  }

  return expr;
}
